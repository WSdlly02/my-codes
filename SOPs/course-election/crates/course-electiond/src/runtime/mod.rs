//! Daemon runtime: one serial event loop owning `Board` + `Session`, dispatching concurrent
//! network I/O on `JoinSet`s and publishing `BoardView` snapshots for non-blocking read RPCs.
mod board;

use crate::{
    CACHE,
    http::{self, Session},
    parser::{self, SelectionOutcome},
    session_cache,
};
use anyhow::{Context as _, Result, anyhow, ensure};
use board::{
    Board, BoardView, CacheIndex, Effect, ExpectedRound, GONE, SubmitEvent, SubmitOutcome,
};
use course_election_core::{
    model::{LessonCountSnapshot, SelectedSnapshot},
    protocol::{
        CatalogSnapshot, Command, IntentView, Maintenance, Response, RoundsSnapshot, Spec, Trigger,
    },
    time::now_ms,
};
use std::{
    net::SocketAddr,
    path::PathBuf,
    sync::Arc,
    time::{Duration, SystemTime, UNIX_EPOCH},
};
use tokio::{
    sync::{mpsc, oneshot, watch},
    task::JoinSet,
    time::Instant,
};

const STOPPED: &str = "daemon 已停止";

enum LoopCmd {
    Add {
        spec: Spec,
        expected: Option<ExpectedRound>,
        wait: bool,
        reply: oneshot::Sender<Result<(IntentView, Option<oneshot::Receiver<IntentView>>)>>,
    },
    Wait {
        id: u64,
        reply: oneshot::Sender<Result<oneshot::Receiver<IntentView>>>,
    },
    Cancel {
        id: u64,
        reply: oneshot::Sender<Result<IntentView>>,
    },
    Shutdown(oneshot::Sender<()>),
}

struct MaintenanceRequest {
    op: Maintenance,
    reply: oneshot::Sender<Result<Response>>,
}

enum IoDone {
    Prewarm {
        epoch: u64,
        login_lost: bool,
    },
    PageLoaded {
        epoch: u64,
        profile: String,
        result: Result<String>,
    },
    ReadDone {
        epoch: u64,
        page_gen: u64,
        result: Result<LessonCountSnapshot>,
    },
    SubmitDone {
        id: u64,
        epoch: u64,
        page_gen: u64,
        result: Result<SelectionOutcome>,
    },
}

pub(crate) struct Runtime {
    cmd_tx: mpsc::Sender<LoopCmd>,
    maintenance_tx: mpsc::Sender<MaintenanceRequest>,
    view: watch::Receiver<BoardView>,
}

impl Runtime {
    pub(crate) fn start(
        poll: Duration,
        credentials: PathBuf,
        bound: SocketAddr,
    ) -> Result<Arc<Self>> {
        let session = match session_cache::load_saved_cookies() {
            Ok(saved) => Session::new(saved.cookies)?,
            Err(_) => Session::empty()?,
        };
        let instance_id = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_nanos() as u64)
            .unwrap_or(1)
            .max(1);
        let cache_index = CacheIndex::load_from(&CACHE);
        let mut board = Board::new(
            instance_id,
            poll,
            session_cache::load_login_time(),
            cache_index,
        );
        board.log(
            now_ms(),
            format!("daemon 已启动，监听 http://{bound}；请选择并进入选课轮次"),
        );
        Ok(Self::spawn(board, session, credentials))
    }

    fn spawn(board: Board, session: Session, credentials: PathBuf) -> Arc<Self> {
        let (view_tx, view) = watch::channel(board.view());
        let (cmd_tx, cmd_rx) = mpsc::channel(64);
        let (maintenance_tx, maintenance_rx) = mpsc::channel(64);
        let engine = Engine {
            board,
            session,
            credentials,
            view_tx,
            submits: JoinSet::new(),
            aux: JoinSet::new(),
            exports: JoinSet::new(),
        };
        tokio::spawn(engine.run(cmd_rx, maintenance_rx));
        Arc::new(Self {
            cmd_tx,
            maintenance_tx,
            view,
        })
    }

    /// Stops all waiting, drains already-sent POSTs, and flushes cookies.
    pub(crate) async fn shutdown(&self) {
        let (tx, rx) = oneshot::channel();
        if self.cmd_tx.send(LoopCmd::Shutdown(tx)).await.is_ok() {
            let _ = rx.await;
        }
    }

    pub(crate) async fn handle(self: &Arc<Self>, command: Command) -> Result<Response> {
        match command {
            Command::Status => Ok(Response::Status(self.view.borrow().status.clone())),
            Command::Jobs => Ok(Response::Jobs(self.view.borrow().jobs.clone())),
            Command::Job { id } => Ok(Response::Job(self.view.borrow().job(id).context(GONE)?)),
            Command::Logs => {
                let view = self.view.borrow();
                Ok(Response::Logs {
                    events: view.logs.iter().cloned().collect(),
                    latest: view.latest_log,
                })
            }
            Command::Poll {
                since_instance,
                since_log,
                view_profile,
            } => Ok(Response::Poll(self.view.borrow().poll(
                since_instance,
                since_log,
                view_profile.as_deref(),
            ))),
            Command::Rounds => {
                // Reuse BoardView's cached_profiles so `Rounds` and `Poll.versions` never diverge.
                let cached = self.view.borrow().cache.cached_profiles.clone();
                let snapshot = tokio::task::spawn_blocking(move || read_rounds_snapshot(cached))
                    .await
                    .context("读取轮次缓存任务异常")?;
                Ok(Response::Rounds(snapshot))
            }
            Command::Catalog {
                profile,
                since_mapping_ms,
                since_counts_ms,
                since_selected_ms,
            } => {
                ensure!(
                    !profile.is_empty() && profile.bytes().all(|b| b.is_ascii_digit()),
                    "profile 必须是数字 ID"
                );
                let snapshot = tokio::task::spawn_blocking(move || {
                    read_catalog_snapshot(
                        profile,
                        since_mapping_ms,
                        since_counts_ms,
                        since_selected_ms,
                    )
                })
                .await
                .context("读取课程缓存任务异常")??;
                Ok(Response::Catalog(snapshot))
            }
            Command::Wait { id } => {
                let (reply, rx) = oneshot::channel();
                self.cmd_tx
                    .send(LoopCmd::Wait { id, reply })
                    .await
                    .map_err(|_| anyhow!(STOPPED))?;
                let waiter = rx.await.map_err(|_| anyhow!(STOPPED))??;
                let ended = waiter.await.map_err(|_| anyhow!(STOPPED))?;
                Ok(Response::Job(ended))
            }
            Command::Add {
                mut spec,
                wait,
                profile,
            } => {
                spec.lesson = spec.lesson.trim().to_owned();
                ensure!(!spec.lesson.is_empty(), "请指定教学班 ID 或完整课程名");
                if let Trigger::Fire { attempts, .. } = spec.trigger {
                    ensure!(attempts >= 1, "attempts 至少为 1");
                }
                let expected = self.resolve_lesson(&mut spec, profile).await?;
                let (reply, rx) = oneshot::channel();
                self.cmd_tx
                    .send(LoopCmd::Add {
                        spec,
                        expected,
                        wait,
                        reply,
                    })
                    .await
                    .map_err(|_| anyhow!(STOPPED))?;
                let (view, waiter) = rx.await.map_err(|_| anyhow!(STOPPED))??;
                if let Some(waiter) = waiter {
                    let ended = waiter.await.map_err(|_| anyhow!(STOPPED))?;
                    return Ok(Response::Job(ended));
                }
                Ok(Response::Job(view))
            }
            Command::Cancel { id } => {
                let (reply, rx) = oneshot::channel();
                self.cmd_tx
                    .send(LoopCmd::Cancel { id, reply })
                    .await
                    .map_err(|_| anyhow!(STOPPED))?;
                rx.await.map_err(|_| anyhow!(STOPPED))?.map(Response::Job)
            }
            Command::Maintenance(maintenance) => {
                if let Maintenance::UseProfile { id } = &maintenance {
                    ensure!(
                        !id.is_empty() && id.bytes().all(|b| b.is_ascii_digit()),
                        "profile 必须是数字 ID"
                    );
                }
                let (reply, rx) = oneshot::channel();
                self.maintenance_tx
                    .send(MaintenanceRequest {
                        op: maintenance,
                        reply,
                    })
                    .await
                    .map_err(|_| anyhow!(STOPPED))?;
                rx.await.map_err(|_| anyhow!(STOPPED))?
            }
        }
    }

    async fn resolve_lesson(
        &self,
        spec: &mut Spec,
        profile: Option<String>,
    ) -> Result<Option<ExpectedRound>> {
        if spec.lesson.bytes().all(|b| b.is_ascii_digit()) {
            return Ok(profile.map(ExpectedRound::Profile));
        }

        // Capture both facts under one watch borrow, before yielding to disk I/O.
        let (active, epoch) = {
            let view = self.view.borrow();
            let active = view
                .status
                .profile
                .clone()
                .filter(|_| view.status.context_ready)
                .context("请先进入选课轮次")?;
            (active, view.epoch)
        };
        ensure!(
            profile.as_deref().is_none_or(|id| id == active),
            "当前轮次已切换至 {active}，请核对后重新提交"
        );
        let name = spec.lesson.clone();
        spec.lesson = tokio::task::spawn_blocking(move || {
            let mapping = CACHE.load_mapping_cache(&active)?;
            ensure!(
                mapping.profile_id == active,
                "课程目录与当前轮次不符，请重新同步"
            );
            parser::resolve_lesson_id_by_name(&mapping, &name)
        })
        .await
        .context("解析课程名任务异常")??;
        Ok(Some(ExpectedRound::Epoch(epoch)))
    }
}

struct Engine {
    board: Board,
    session: Session,
    credentials: PathBuf,
    view_tx: watch::Sender<BoardView>,
    /// Already-sent `batchOperator` POSTs: never aborted, always drained on shutdown.
    submits: JoinSet<IoDone>,
    /// Auxiliary read/prewarm/page-open I/O: aborted on round switch or shutdown.
    aux: JoinSet<IoDone>,
    /// At most one schedule export, so slow exports don't block cancellation or timed fires.
    exports: JoinSet<(MaintenanceRequest, Result<Response>)>,
}

impl Engine {
    async fn run(
        mut self,
        mut cmd_rx: mpsc::Receiver<LoopCmd>,
        mut maintenance_rx: mpsc::Receiver<MaintenanceRequest>,
    ) {
        let mut wakeup = None;
        loop {
            let previous_counts = self.board.counts_seq;
            let mut first_cmd = None;
            tokio::select! {
                biased;
                Some(done) = self.submits.join_next(), if !self.submits.is_empty() => {
                    match done {
                        Ok(done) => self.on_io_done(done),
                        Err(err) => tracing::warn!("提交任务异常：{err}"),
                    }
                }
                Some(done) = self.aux.join_next(), if !self.aux.is_empty() => {
                    match done {
                        Ok(done) => self.on_io_done(done),
                        Err(err) if err.is_cancelled() => {}
                        Err(err) => tracing::warn!("后台读取任务异常：{err}"),
                    }
                }
                Some(done) = self.exports.join_next(), if !self.exports.is_empty() => {
                    match done {
                        Ok((request, result)) => self.finish_maintenance(request, result),
                        Err(e) => tracing::warn!("导出课表任务异常：{e}"),
                    }
                }
                cmd = cmd_rx.recv() => {
                    let Some(cmd) = cmd else { break };
                    first_cmd = Some(cmd);
                }
                // Serialize maintenance without blocking intent commands during export.
                Some(request) = maintenance_rx.recv(), if self.exports.is_empty() => {
                    self.maintain(request).await;
                }
                () = sleep_until_opt(wakeup), if wakeup.is_some() => {}
            }
            // A completion or slow maintenance call may have crossed a timer deadline.
            // Honor already queued cancellations before handing off any new POST.
            let queued = (0..cmd_rx.len()).map_while(|_| cmd_rx.try_recv().ok());
            for cmd in first_cmd.into_iter().chain(queued) {
                if let Some(done) = self.on_cmd(cmd) {
                    self.shutdown_drain().await;
                    let _ = done.send(());
                    return;
                }
            }
            wakeup = self.step(previous_counts);
        }
    }

    async fn shutdown_drain(&mut self) {
        self.board.on_shutdown(now_ms());
        self.exports.abort_all();
        self.abort_aux();
        self.publish();
        while let Some(done) = self.submits.join_next().await {
            match done {
                Ok(done) => self.on_io_done(done),
                Err(err) => tracing::warn!("关停等待提交任务异常：{err}"),
            }
            self.publish();
        }
        if let Err(e) = self.session.persist_cookies() {
            tracing::warn!("关停时保存 Cookie 失败：{e:#}");
        }
    }

    fn abort_aux(&mut self) {
        self.aux.abort_all();
        self.board.clear_aux_in_flight();
    }

    fn publish(&self) {
        self.view_tx.send_replace(self.board.view());
    }

    fn step(&mut self, previous_counts: u64) -> Option<Instant> {
        let plan = self.board.schedule(Instant::now(), now_ms());
        for effect in plan.effects {
            self.spawn_effect(effect);
        }
        // Dispatch any newly eligible POSTs before writing the local snapshot.
        if self.board.counts_seq != previous_counts
            && let Some(snapshot) = &self.board.counts
        {
            if let Err(e) = CACHE.save_count_snapshot(&snapshot.profile_id, snapshot) {
                tracing::warn!("保存名额快照失败：{e:#}");
            }
            self.board
                .cache
                .record_counts(&snapshot.profile_id, snapshot.fetched_at.timestamp_millis());
        }
        self.publish();
        if let Err(e) = self.session.persist_cookies() {
            tracing::warn!("保存 Cookie 失败：{e:#}");
        }
        plan.wakeup
    }

    fn spawn_effect(&mut self, effect: Effect) {
        match effect {
            Effect::Prewarm { epoch } => {
                let client = self.session.client().clone();
                self.aux.spawn(async move {
                    let login_lost = http::prewarm(&client, 2)
                        .await
                        .err()
                        .is_some_and(|e| http::login_lost(&e));
                    IoDone::Prewarm { epoch, login_lost }
                });
            }
            Effect::EnsurePage { epoch, profile } => {
                let client = self.session.client().clone();
                self.aux.spawn(async move {
                    let result = http::fetch_election_token(&client, &profile).await;
                    IoDone::PageLoaded {
                        epoch,
                        profile,
                        result,
                    }
                });
            }
            Effect::FetchCounts {
                epoch,
                page_gen,
                profile,
            } => {
                let reader = self.session.count_reader(&profile);
                self.aux.spawn(async move {
                    let result = reader
                        .fetch()
                        .await
                        .map(|counts| parser::build_lesson_count_snapshot(&profile, counts));
                    IoDone::ReadDone {
                        epoch,
                        page_gen,
                        result,
                    }
                });
            }
            Effect::Submit {
                id,
                epoch,
                profile,
                lesson,
                select,
            } => {
                let submitter = self.session.submitter(&profile);
                self.submits.spawn(async move {
                    // Even a local rejection must trigger a fresh scheduling pass.
                    let Some(submitter) = submitter else {
                        return IoDone::SubmitDone {
                            id,
                            epoch,
                            page_gen: 0,
                            result: Ok(SelectionOutcome::Rejected("选课上下文未就绪".into())),
                        };
                    };
                    let page_gen = submitter.generation();
                    let result = submitter
                        .submit(&profile, &lesson, select)
                        .await
                        .map(|body| parser::classify_selection_response(&body));
                    IoDone::SubmitDone {
                        id,
                        epoch,
                        page_gen,
                        result,
                    }
                });
            }
        }
    }

    fn on_io_done(&mut self, done: IoDone) {
        let now = Instant::now();
        let ts = now_ms();
        match done {
            IoDone::Prewarm { epoch, login_lost } => {
                self.board.on_prewarm_done(epoch, login_lost, ts);
            }
            IoDone::PageLoaded {
                epoch,
                profile,
                result,
            } => {
                if epoch != self.board.epoch || self.board.profile.as_deref() != Some(&profile) {
                    return;
                }
                match result {
                    Ok(token) => {
                        let page_gen = self.session.commit_election_token(&profile, token);
                        self.board
                            .on_page_loaded(epoch, Ok(page_gen), false, now, ts);
                    }
                    Err(e) => {
                        let lost = http::login_lost(&e);
                        self.board
                            .on_page_loaded(epoch, Err(format!("{e:#}")), lost, now, ts);
                    }
                }
            }
            IoDone::ReadDone {
                epoch,
                page_gen,
                result,
            } => {
                if result.as_ref().is_err_and(http::login_lost) {
                    self.board.on_login_lost(epoch, ts);
                }
                self.board.on_read_done(epoch, page_gen, result, now, ts);
            }
            IoDone::SubmitDone {
                id,
                epoch,
                page_gen,
                result,
            } => {
                let (outcome, login_lost) = match result {
                    Ok(SelectionOutcome::Succeeded(msg)) => (SubmitOutcome::Succeeded(msg), false),
                    Ok(SelectionOutcome::SessionExpired(msg)) => {
                        (SubmitOutcome::SessionExpired(msg), false)
                    }
                    Ok(SelectionOutcome::Rejected(msg)) => (SubmitOutcome::Rejected(msg), false),
                    Ok(SelectionOutcome::Unknown(msg)) => (
                        SubmitOutcome::Unknown(format!("未识别的提交响应：{msg}")),
                        false,
                    ),
                    Err(e) => (
                        SubmitOutcome::Unknown(format!("提交结果未知：{e:#}")),
                        http::login_lost(&e),
                    ),
                };
                if let Some(stale_page) = self.board.on_submit_done(
                    SubmitEvent {
                        id,
                        epoch,
                        page_gen,
                        outcome,
                        login_lost,
                    },
                    now,
                    ts,
                ) {
                    self.session.invalidate_if_generation(stale_page);
                }
            }
        }
    }

    fn on_cmd(&mut self, cmd: LoopCmd) -> Option<oneshot::Sender<()>> {
        match cmd {
            LoopCmd::Shutdown(done) => return Some(done),
            LoopCmd::Add {
                spec,
                expected,
                wait,
                reply,
            } => {
                let res = self
                    .board
                    .add_intent(spec, expected, wait, Instant::now(), now_ms());
                let _ = reply.send(res);
            }
            LoopCmd::Wait { id, reply } => {
                let _ = reply.send(self.board.add_waiter(id));
            }
            LoopCmd::Cancel { id, reply } => {
                let _ = reply.send(self.board.cancel_intent(id, now_ms()));
            }
        }
        None
    }

    fn finish_maintenance(&mut self, request: MaintenanceRequest, result: Result<Response>) {
        let what = &request.op;
        match &result {
            Ok(_) => self.board.log(now_ms(), format!("{what}：完成")),
            Err(e) => {
                self.board.log(now_ms(), format!("{what}：失败，{e:#}"));
                // A failed fresh login never had an active session to lose.
                if !matches!(what, Maintenance::Login {}) && http::login_lost(e) {
                    self.board.on_login_lost(self.board.epoch, now_ms());
                }
            }
        }
        self.publish();
        let _ = request.reply.send(result);
    }

    fn sync_page(&mut self) {
        let profile = self.board.profile.clone();
        let page_gen = profile
            .as_deref()
            .and_then(|p| self.session.page_generation(p));
        self.board.on_page_synced(profile, page_gen);
    }

    fn clear_session(&mut self) -> Result<()> {
        self.session = Session::empty()?;
        self.abort_aux();
        self.board.on_clear_session(now_ms());
        self.publish();
        session_cache::clear_login_state()
    }

    async fn maintain(&mut self, request: MaintenanceRequest) {
        let result = match &request.op {
            Maintenance::Login {} => self.login().await,
            Maintenance::Logout => self.clear_session().map(|()| Response::LoggedOut),
            Maintenance::SyncProfiles => self.sync_profiles().await,
            Maintenance::UseProfile { id } => self.use_profile(id).await,
            Maintenance::SyncCourses => self.sync_courses().await,
            Maintenance::SyncSelected => self.sync_selected().await,
            Maintenance::ExportSchedule { semester } => {
                let web = self.session.web();
                let semester = semester.clone();
                self.exports.spawn(async move {
                    let result = http::query_class_schedule_html(&web, &semester)
                        .await
                        .map(|html| Response::Schedule { semester, html });
                    (request, result)
                });
                return;
            }
        };
        self.sync_page();
        self.finish_maintenance(request, result);
    }

    async fn login(&mut self) -> Result<Response> {
        // Bad local configuration must leave the running session intact.
        let credentials = course_election_login::Credentials::read(&self.credentials)?;
        self.clear_session()?;
        self.session = Session::login(credentials).await?;
        let at = now_ms();
        self.board.on_logged_in(at);
        if let Err(e) = session_cache::save_login_time(at) {
            tracing::warn!("保存登录时间失败：{e:#}");
        }
        Ok(Response::LoggedIn)
    }

    async fn sync_profiles(&mut self) -> Result<Response> {
        let cache = http::fetch_and_cache_channels(&self.session.web()).await?;
        self.board
            .cache
            .record_channels(cache.fetched_at.timestamp_millis());
        Ok(Response::Profiles(cache.channels))
    }

    async fn use_profile(&mut self, id: &str) -> Result<Response> {
        self.abort_aux();
        self.board.on_leave_round(now_ms());
        self.publish();
        self.session.select_profile(id).await?;
        self.board.profile = Some(id.to_owned());
        Ok(Response::ProfileInUse {
            profile: id.to_owned(),
        })
    }

    async fn sync_courses(&mut self) -> Result<Response> {
        let profile = self.board.profile.clone().context("未进入 profile")?;
        self.abort_aux();
        let data = http::refresh_course_data(&mut self.session, &profile).await?;
        self.board
            .cache
            .record_mapping(&profile, data.mapping.fetched_at.timestamp_millis());
        if let Some(counts) = &data.counts {
            self.board
                .cache
                .record_counts(&profile, counts.fetched_at.timestamp_millis());
        }
        Ok(Response::CoursesSynced {
            courses: data.mapping.lessons.len(),
            counts: data.counts.as_ref().map(|c| c.counts.len()),
            counts_from_cache: data.counts_from_cache,
        })
    }

    async fn sync_selected(&mut self) -> Result<Response> {
        let profile = self.board.profile.clone().context("未进入 profile")?;
        self.abort_aux();
        let snapshot = SelectedSnapshot {
            profile: profile.clone(),
            at_ms: now_ms(),
            selected: http::fetch_elected_lesson_ids(&mut self.session, &profile).await?,
        };
        CACHE.save_selected_snapshot(&snapshot)?;
        self.board.cache.record_selected(&profile, snapshot.at_ms);
        Ok(Response::Selected(snapshot))
    }
}

async fn sleep_until_opt(deadline: Option<Instant>) {
    match deadline {
        Some(at) => tokio::time::sleep_until(at).await,
        None => std::future::pending().await,
    }
}

fn read_rounds_snapshot(cached: Vec<String>) -> RoundsSnapshot {
    let loaded = CACHE.load_channel_cache().ok();
    RoundsSnapshot {
        channels_at_ms: loaded.as_ref().map(|c| c.fetched_at.timestamp_millis()),
        channels: loaded.map(|c| c.channels).unwrap_or_default(),
        cached,
    }
}

fn optional_cache<T>(result: Result<T>) -> Result<Option<T>> {
    match result {
        Ok(value) => Ok(Some(value)),
        Err(err)
            if err
                .downcast_ref::<std::io::Error>()
                .is_some_and(|e| e.kind() == std::io::ErrorKind::NotFound) =>
        {
            Ok(None)
        }
        Err(err) => Err(err),
    }
}

fn read_catalog_snapshot(
    profile: String,
    since_mapping_ms: Option<i64>,
    since_counts_ms: Option<i64>,
    since_selected_ms: Option<i64>,
) -> Result<CatalogSnapshot> {
    let mapping = optional_cache(CACHE.load_mapping_cache(&profile))?;
    let counts = optional_cache(CACHE.load_count_snapshot(&profile))?;
    let selected = optional_cache(CACHE.load_selected_snapshot(&profile))?;

    let mapping_at_ms = mapping.as_ref().map(|m| m.fetched_at.timestamp_millis());
    let counts_at_ms = counts.as_ref().map(|c| c.fetched_at.timestamp_millis());
    let selected_at_ms = selected.as_ref().map(|s| s.at_ms);

    Ok(CatalogSnapshot {
        profile,
        mapping_at_ms,
        counts_at_ms,
        selected_at_ms,
        mapping: mapping.filter(|_| mapping_at_ms != since_mapping_ms),
        counts: counts.filter(|_| counts_at_ms != since_counts_ms),
        selected: selected.filter(|_| selected_at_ms != since_selected_ms),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use course_election_core::protocol::Phase;

    // Board sees a ready page, but the empty session can never send a real POST.
    fn pending_fire(attempts: u32) -> (Arc<Runtime>, u64) {
        let mut board = Board::new(1, Duration::from_secs(1), None, CacheIndex::default());
        board.on_page_synced(Some("3112".into()), Some(1));
        let spec = Spec {
            lesson: "105".into(),
            trigger: Trigger::Fire {
                select: true,
                at_ms: None,
                attempts,
                interval_ms: 300,
            },
        };
        let (job, _) = board
            .add_intent(spec, None, false, Instant::now(), now_ms())
            .unwrap();
        let runtime = Runtime::spawn(board, Session::empty().unwrap(), PathBuf::new());

        (runtime, job.id)
    }

    #[tokio::test(start_paused = true)]
    async fn local_rejection_schedules_retry_without_an_external_event() {
        let (runtime, id) = pending_fire(2);
        let result =
            tokio::time::timeout(Duration::from_secs(1), runtime.handle(Command::Wait { id }))
                .await
                .expect("retry timer must wake the loop")
                .unwrap();
        let Response::Job(job) = result else {
            panic!("expected job")
        };
        assert_eq!(
            (job.progress.phase, job.progress.attempts),
            (Phase::Failed, 2)
        );
        runtime.shutdown().await;
    }

    #[tokio::test]
    async fn queued_cancel_beats_submission_even_when_another_command_is_first() {
        let (runtime, id) = pending_fire(1);
        // On the current-thread runtime both commands are queued before the first await.
        let (reply, waiter) = oneshot::channel();
        runtime
            .cmd_tx
            .try_send(LoopCmd::Wait { id, reply })
            .unwrap();
        let (reply, cancelled) = oneshot::channel();
        runtime
            .cmd_tx
            .try_send(LoopCmd::Cancel { id, reply })
            .unwrap();

        let progress = cancelled.await.unwrap().unwrap().progress;
        assert_eq!((progress.phase, progress.attempts), (Phase::Cancelled, 0));
        let end = waiter.await.unwrap().unwrap().await.unwrap();
        assert_eq!(end.progress, progress);
        runtime.shutdown().await;
    }
}
