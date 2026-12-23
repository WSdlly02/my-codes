//! Daemon runtime: a registry of running intent tasks, one Executor actor that owns the
//! Session, and one capacity poller shared by all watches.
mod executor;
mod intent;

use crate::{
    http::{self, CountReader},
    parser, session_cache,
};
use anyhow::{Context as _, Result, bail, ensure};
use course_election_core::{
    cache,
    model::LessonCount,
    protocol::{
        CatalogSnapshot, Command, IntentView, LogEvent, Maintenance, PollSnapshot, Progress,
        Response, RoundsSnapshot, Spec, Status, Trigger,
    },
    time::{format_age, now_ms},
};
use executor::Executor;
use std::{
    collections::{BTreeMap, HashMap, VecDeque},
    net::SocketAddr,
    path::PathBuf,
    sync::{Arc, Mutex},
    time::Duration,
};
use tokio::{
    sync::watch,
    time::{MissedTickBehavior, interval},
};
use tokio_util::{sync::CancellationToken, task::TaskTracker};

const LOG_CAPACITY: usize = 512;

/// The Executor's page context. `reader` is present only while the page is open.
/// An intent lives only as long as `profile` is its own.
#[derive(Clone, Default)]
struct Context {
    generation: u64,
    profile: Option<String>,
    reader: Option<CountReader>,
}

/// One capacity read.
pub(super) struct Capacity {
    profile: String,
    at_ms: i64,
    result: Result<HashMap<String, LessonCount>, String>,
}

impl Capacity {
    fn vacant(&self, lesson: &str) -> bool {
        self.result
            .as_ref()
            .is_ok_and(|counts| counts.get(lesson).is_some_and(|c| c.vacancies() > 0))
    }
}

struct Handle {
    view: IntentView,
    stop: CancellationToken,
    progress: watch::Receiver<Progress>,
}

impl Handle {
    fn view(&self) -> IntentView {
        IntentView {
            progress: self.progress.borrow().clone(),
            ..self.view.clone()
        }
    }
}

#[derive(Clone, Copy, Default)]
struct Login {
    at_ms: Option<i64>,
    lost_at_ms: Option<i64>,
}

#[derive(Default)]
struct State {
    next_id: u64,
    intents: BTreeMap<u64, Handle>,
}

/// The actor and poller record session changes even when a client disconnects.
#[derive(Default)]
struct Journal {
    login: Login,
    logs: VecDeque<LogEvent>,
    sequence: u64,
}

pub(crate) struct Runtime {
    exec: Executor,
    context: watch::Receiver<Context>,
    capacity: watch::Sender<Option<Capacity>>,
    poll: Duration,
    /// Never held across an await.
    state: Mutex<State>,
    journal: Arc<Mutex<Journal>>,
    /// Parent of every intent's token; cancelled on shutdown.
    shutdown: CancellationToken,
    tasks: TaskTracker,
}

impl Journal {
    fn log(&mut self, message: impl Into<String>) {
        let message = message.into();
        tracing::info!("{message}");
        self.sequence += 1;
        let event = LogEvent {
            sequence: self.sequence,
            at_ms: now_ms(),
            message,
        };
        if self.logs.len() == LOG_CAPACITY {
            self.logs.pop_front();
        }
        self.logs.push_back(event);
    }

    /// Records the first sign that the login is gone, with how long it lasted.
    fn note_error(&mut self, error: &anyhow::Error) {
        if !http::login_lost(error) {
            return;
        }
        let now = now_ms();
        if self.login.lost_at_ms.is_some() {
            return;
        }
        self.login.lost_at_ms = Some(now);
        self.log(match self.login.at_ms {
            Some(at) => format!(
                "登录已失效：登录后约 {} 发现被重定向到登录页",
                format_age(now - at)
            ),
            None => "登录已失效：被重定向到登录页（登录时间未知）".into(),
        });
    }
}

impl Runtime {
    pub(crate) fn start(
        poll: Duration,
        credentials: PathBuf,
        bound: SocketAddr,
    ) -> Result<Arc<Self>> {
        let (context_tx, context) = watch::channel(Context::default());
        let journal = Arc::new(Mutex::new(Journal {
            login: Login {
                at_ms: session_cache::load_login_time(),
                lost_at_ms: None,
            },
            ..Journal::default()
        }));
        let runtime = Arc::new(Self {
            exec: executor::spawn(context_tx, credentials, journal.clone())?,
            context,
            capacity: watch::channel(None).0,
            poll,
            state: Mutex::default(),
            journal,
            shutdown: CancellationToken::new(),
            tasks: TaskTracker::new(),
        });
        tokio::spawn(runtime.clone().poll_capacity());
        runtime.log(format!(
            "daemon 已启动，监听 http://{bound}；请选择并进入选课轮次"
        ));
        Ok(runtime)
    }

    /// Stops all waiting, then waits for submissions already handed to the Executor.
    pub(crate) async fn shutdown(&self) {
        self.log("正在关停：取消全部意图，等待已提交的请求收尾");
        self.shutdown.cancel();
        self.tasks.close();
        self.tasks.wait().await;
    }

    fn log(&self, message: impl Into<String>) {
        self.journal.lock().unwrap().log(message);
    }

    pub(crate) async fn handle(self: &Arc<Self>, command: Command) -> Result<Response> {
        match command {
            Command::Status => Ok(Response::Status(self.status())),
            Command::Jobs => Ok(Response::Jobs(self.jobs())),
            Command::Job { id } => {
                let state = self.state.lock().unwrap();
                Ok(Response::Job(state.intents.get(&id).context(GONE)?.view()))
            }
            Command::Wait { id } => {
                let (view, progress) = {
                    let state = self.state.lock().unwrap();
                    let handle = state.intents.get(&id).context(GONE)?;
                    (handle.view.clone(), handle.progress.clone())
                };
                Ok(Response::Job(wait_end(view, progress).await))
            }
            Command::Logs => {
                let journal = self.journal.lock().unwrap();
                Ok(Response::Logs {
                    events: journal.logs.iter().cloned().collect(),
                    latest: journal.sequence,
                })
            }
            Command::Poll { since_log } => {
                let status = self.status();
                let jobs = self.jobs();
                let (logs, latest_log) = {
                    let journal = self.journal.lock().unwrap();
                    let events = journal
                        .logs
                        .iter()
                        .filter(|e| e.sequence > since_log)
                        .cloned()
                        .collect();
                    (events, journal.sequence)
                };
                Ok(Response::Poll(PollSnapshot {
                    status,
                    jobs,
                    logs,
                    latest_log,
                }))
            }
            Command::Rounds => {
                let snapshot = tokio::task::spawn_blocking(read_rounds_snapshot)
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
            Command::Add {
                spec,
                wait,
                profile,
            } => {
                let (view, progress) = self.add(spec, profile.as_deref())?;
                if wait {
                    return Ok(Response::Job(wait_end(view, progress).await));
                }
                Ok(Response::Job(IntentView {
                    progress: progress.borrow().clone(),
                    ..view
                }))
            }
            Command::Cancel { id } => {
                let view = {
                    let state = self.state.lock().unwrap();
                    let handle = state.intents.get(&id).context(GONE)?;
                    handle.stop.cancel();
                    handle.view()
                };
                self.log(format!("意图 {id} 已取消等待"));
                Ok(Response::Job(view))
            }
            Command::Maintenance(maintenance) => {
                ensure!(!self.shutdown.is_cancelled(), "正在关停");
                if let Maintenance::UseProfile { id } = &maintenance {
                    ensure!(
                        !id.is_empty() && id.bytes().all(|b| b.is_ascii_digit()),
                        "profile 必须是数字 ID"
                    );
                }
                // Intents of a replaced context end by themselves once it is published.
                self.exec.maintain(maintenance).await
            }
        }
    }

    fn jobs(&self) -> Vec<IntentView> {
        let state = self.state.lock().unwrap();
        state.intents.values().map(Handle::view).collect()
    }

    fn status(&self) -> Status {
        let intents = self.state.lock().unwrap().intents.len();
        let login = self.journal.lock().unwrap().login;
        let context = self.context.borrow();
        let capacity = self.capacity.borrow();
        Status {
            logged_in_at_ms: login.at_ms,
            login_lost_at_ms: login.lost_at_ms,
            profile: context.profile.clone(),
            context_ready: context.reader.is_some(),
            stopping: self.shutdown.is_cancelled(),
            poll_ms: self.poll.as_millis() as u64,
            counts_at_ms: capacity.as_ref().map(|c| c.at_ms),
            read_error: capacity
                .as_ref()
                .and_then(|c| c.result.as_ref().err().cloned()),
            intents,
        }
    }

    fn add(
        self: &Arc<Self>,
        mut spec: Spec,
        expected: Option<&str>,
    ) -> Result<(IntentView, watch::Receiver<Progress>)> {
        ensure!(!self.shutdown.is_cancelled(), "正在关停");
        let context = self.context.borrow().clone();
        let profile = context
            .profile
            .filter(|_| context.reader.is_some())
            .context("请先进入选课轮次")?;
        ensure!(
            expected.is_none_or(|id| id == profile),
            "当前轮次已切换至 {profile}，请核对后重新提交"
        );
        ensure!(
            !spec.lesson.trim().is_empty(),
            "请指定教学班 ID 或完整课程名"
        );
        if let Trigger::Fire { attempts, .. } = spec.trigger {
            ensure!(attempts >= 1, "attempts 至少为 1");
        }
        if !spec.lesson.bytes().all(|b| b.is_ascii_digit()) {
            spec.lesson = parser::resolve_lesson_id_by_name(
                &cache::load_mapping_cache(&profile)?,
                &spec.lesson,
            )?;
        }
        let (progress_tx, progress) = watch::channel(Progress::default());
        let stop = self.shutdown.child_token();
        let view = {
            let mut state = self.state.lock().unwrap();
            if state
                .intents
                .values()
                .any(|h| h.view.profile == profile && h.view.spec.lesson == spec.lesson)
            {
                bail!("该课程已有运行中的意图");
            }
            state.next_id += 1;
            let view = IntentView {
                id: state.next_id,
                profile: profile.clone(),
                spec: spec.clone(),
                progress: Progress::default(),
            };
            state.intents.insert(
                view.id,
                Handle {
                    view: view.clone(),
                    stop: stop.clone(),
                    progress: progress.clone(),
                },
            );
            view
        };
        let task = intent::Intent {
            profile,
            lesson: spec.lesson,
            trigger: spec.trigger,
            exec: self.exec.clone(),
            context: self.context.clone(),
            capacity: self.capacity.subscribe(),
            poll: self.poll,
            stop,
            progress: progress_tx,
        };
        let id = view.id;
        let runtime = self.clone();
        let ended = progress.clone();
        self.tasks.spawn(async move {
            task.run().await;
            runtime.state.lock().unwrap().intents.remove(&id);
            let end = ended.borrow().clone();
            let detail = if end.last_result.is_empty() {
                String::new()
            } else {
                format!("（{}）", end.last_result)
            };
            runtime.log(format!("意图 {id} 结束：{}{detail}", end.phase));
        });
        self.log(format!("意图 {id} 已接受"));
        Ok((view, progress))
    }

    fn watching(&self) -> bool {
        let state = self.state.lock().unwrap();
        state
            .intents
            .values()
            .any(|h| matches!(h.view.spec.trigger, Trigger::Watch { .. }))
    }

    /// Reads capacity for all watches at one shared interval, and only while one runs.
    /// Uses context generation checks instead of locking across network I/O.
    async fn poll_capacity(self: Arc<Self>) {
        let mut tick = interval(self.poll);
        tick.set_missed_tick_behavior(MissedTickBehavior::Delay);
        loop {
            tokio::select! {
                () = self.shutdown.cancelled() => return,
                _ = tick.tick() => {}
            }
            if !self.watching() {
                continue;
            }
            let Context {
                generation,
                profile: Some(profile),
                reader: Some(reader),
            } = self.context.borrow().clone()
            else {
                continue;
            };
            let result = reader.fetch().await;
            // Discard results that raced with a profile switch, logout, or page reload.
            if self.context.borrow().generation != generation {
                continue;
            }
            match &result {
                Ok(counts) => {
                    let snapshot = parser::build_lesson_count_snapshot(&profile, counts.clone());
                    let _ = cache::save_count_snapshot(&profile, &snapshot);
                }
                Err(e) => {
                    tracing::warn!("名额读取失败：{e:#}");
                    self.journal.lock().unwrap().note_error(e);
                }
            }
            self.capacity.send_replace(Some(Capacity {
                profile,
                at_ms: now_ms(),
                result: result.map_err(|e| format!("{e:#}")),
            }));
        }
    }
}

fn read_rounds_snapshot() -> RoundsSnapshot {
    RoundsSnapshot {
        channels: cache::load_channel_cache()
            .map(|c| c.channels)
            .unwrap_or_default(),
        cached: cache::cached_profiles(),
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
    let mapping =
        optional_cache(cache::load_mapping_cache(&profile))?.filter(|m| m.profile_id == profile);
    let counts =
        optional_cache(cache::load_count_snapshot(&profile))?.filter(|c| c.profile_id == profile);
    let selected =
        optional_cache(cache::load_selected_snapshot(&profile))?.filter(|s| s.profile == profile);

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

const GONE: &str = "意图不存在或已结束；结果见 logs";

async fn wait_end(view: IntentView, mut progress: watch::Receiver<Progress>) -> IntentView {
    // The task's final value stays readable after its sender is dropped.
    let _ = progress.wait_for(|p| p.phase.ended()).await;
    let progress = progress.borrow().clone();
    IntentView { progress, ..view }
}
