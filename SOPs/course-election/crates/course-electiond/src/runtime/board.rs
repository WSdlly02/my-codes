//! The event loop owns the board. Network results and user commands update it,
//! then one scheduling pass chooses the next requests and timer.
use anyhow::{Context as _, Result, bail, ensure};
use course_election_core::{
    cache::Cache,
    model::LessonCountSnapshot,
    protocol::{
        CacheVersions, IntentView, LogEvent, Phase, PollSnapshot, Progress, Spec, Status, Trigger,
    },
    time::format_age,
};
use std::{
    collections::{BTreeMap, HashMap, VecDeque},
    time::Duration,
};
use tokio::{sync::oneshot, time::Instant};

/// How early a timed fire warms the connection and ensures the election page is open.
pub(super) const LEAD: Duration = Duration::from_secs(5);
const LOG_CAPACITY: usize = 512;
pub(super) const GONE: &str = "意图不存在或已结束；结果见 logs";

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(super) struct ProfileVersions {
    pub(super) mapping_at_ms: Option<i64>,
    pub(super) counts_at_ms: Option<i64>,
    pub(super) selected_at_ms: Option<i64>,
}

/// In-memory mirror of cache file timestamps so 2s `Poll` requests perform zero disk I/O.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(super) struct CacheIndex {
    pub(super) channels_at_ms: Option<i64>,
    pub(super) cached_profiles: Vec<String>,
    pub(super) profiles: HashMap<String, ProfileVersions>,
}

impl CacheIndex {
    pub(super) fn load_from(cache: &Cache) -> Self {
        let channels_at_ms = cache
            .load_channel_cache()
            .ok()
            .map(|c| c.fetched_at.timestamp_millis());
        let cached_profiles = cache.cached_profiles();
        let mut profiles = HashMap::new();
        for id in &cached_profiles {
            profiles.insert(
                id.clone(),
                ProfileVersions {
                    mapping_at_ms: cache
                        .load_mapping_cache(id)
                        .ok()
                        .map(|m| m.fetched_at.timestamp_millis()),
                    counts_at_ms: cache
                        .load_count_snapshot(id)
                        .ok()
                        .map(|c| c.fetched_at.timestamp_millis()),
                    selected_at_ms: cache.load_selected_snapshot(id).ok().map(|s| s.at_ms),
                },
            );
        }
        Self {
            channels_at_ms,
            cached_profiles,
            profiles,
        }
    }

    pub(super) fn record_channels(&mut self, at_ms: i64) {
        self.channels_at_ms = Some(at_ms);
    }

    pub(super) fn record_mapping(&mut self, profile: &str, at_ms: i64) {
        self.profiles
            .entry(profile.to_owned())
            .or_default()
            .mapping_at_ms = Some(at_ms);
        self.touch_cached_profile(profile);
    }

    pub(super) fn record_counts(&mut self, profile: &str, at_ms: i64) {
        self.profiles
            .entry(profile.to_owned())
            .or_default()
            .counts_at_ms = Some(at_ms);
    }

    pub(super) fn record_selected(&mut self, profile: &str, at_ms: i64) {
        self.profiles
            .entry(profile.to_owned())
            .or_default()
            .selected_at_ms = Some(at_ms);
        self.touch_cached_profile(profile);
    }

    fn touch_cached_profile(&mut self, profile: &str) {
        if let Some(pos) = self.cached_profiles.iter().position(|p| p == profile) {
            self.cached_profiles.remove(pos);
        }
        self.cached_profiles.insert(0, profile.to_owned());
    }

    pub(super) fn versions_for(
        &self,
        view_profile: Option<&str>,
        active_profile: Option<&str>,
    ) -> CacheVersions {
        let target = view_profile
            .filter(|p| !p.is_empty())
            .map(str::to_owned)
            .or_else(|| active_profile.map(str::to_owned))
            .or_else(|| self.cached_profiles.first().cloned());
        let pv = target
            .as_deref()
            .and_then(|p| self.profiles.get(p))
            .cloned()
            .unwrap_or_default();
        CacheVersions {
            channels_at_ms: self.channels_at_ms,
            cached_profiles: self.cached_profiles.clone(),
            view_profile: target,
            mapping_at_ms: pv.mapping_at_ms,
            counts_at_ms: pv.counts_at_ms,
            selected_at_ms: pv.selected_at_ms,
        }
    }
}

/// Read-only snapshot published over one `watch` channel so read RPCs never wait on slow I/O.
#[derive(Clone, Debug)]
pub(super) struct BoardView {
    pub(super) epoch: u64,
    pub(super) instance_id: u64,
    pub(super) status: Status,
    pub(super) jobs: Vec<IntentView>,
    pub(super) logs: VecDeque<LogEvent>,
    pub(super) latest_log: u64,
    pub(super) cache: CacheIndex,
}

impl BoardView {
    pub(super) fn job(&self, id: u64) -> Option<IntentView> {
        self.jobs.iter().find(|j| j.id == id).cloned()
    }

    pub(super) fn poll(
        &self,
        since_instance: u64,
        since_log: u64,
        view_profile: Option<&str>,
    ) -> PollSnapshot {
        let logs_reset = (since_instance != 0 && since_instance != self.instance_id)
            || since_log > self.latest_log;
        let logs = if logs_reset {
            self.logs.iter().cloned().collect()
        } else {
            self.logs
                .iter()
                .filter(|e| e.sequence > since_log)
                .cloned()
                .collect()
        };
        PollSnapshot {
            instance_id: self.instance_id,
            status: self.status.clone(),
            jobs: self.jobs.clone(),
            logs,
            logs_reset,
            latest_log: self.latest_log,
            versions: self
                .cache
                .versions_for(view_profile, self.status.profile.as_deref()),
        }
    }
}

#[derive(Default)]
pub(super) struct Schedule {
    pub(super) effects: Vec<Effect>,
    pub(super) wakeup: Option<Instant>,
}

impl Schedule {
    /// A future deadline needs a timer. A due one must be handled in this pass.
    fn due(&mut self, now: Instant, at: Instant) -> bool {
        if at <= now {
            return true;
        }
        self.wake_at(at);
        false
    }

    fn wake_at(&mut self, at: Instant) {
        self.wakeup = Some(self.wakeup.map_or(at, |prev| prev.min(at)));
    }
}

/// Pure network I/O effects requested by `Board::schedule(now)`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum Effect {
    Prewarm {
        epoch: u64,
    },
    EnsurePage {
        epoch: u64,
        profile: String,
    },
    FetchCounts {
        epoch: u64,
        page_gen: u64,
        profile: String,
    },
    Submit {
        id: u64,
        epoch: u64,
        profile: String,
        lesson: String,
        select: bool,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum SubmitOutcome {
    Succeeded(String),
    Rejected(String),
    SessionExpired(String),
    Unknown(String),
}

pub(super) struct SubmitEvent {
    pub(super) id: u64,
    pub(super) epoch: u64,
    pub(super) page_gen: u64,
    pub(super) outcome: SubmitOutcome,
    pub(super) login_lost: bool,
}

/// A name lookup binds the resolved lesson to the exact round that supplied its mapping.
pub(super) enum ExpectedRound {
    Profile(String),
    Epoch(u64),
}

enum IntentState {
    Fire {
        select: bool,
        prewarm_at: Option<Instant>,
        max_attempts: u32,
        interval: Duration,
        next_at: Instant,
    },
    Watch {
        deadline: Option<Instant>,
        dry_run: bool,
        seen_counts_seq: u64,
    },
}

struct IntentRow {
    id: u64,
    epoch: u64,
    profile: String,
    spec: Spec,
    progress: Progress,
    state: IntentState,
    cancelled: bool,
    waiters: Vec<oneshot::Sender<IntentView>>,
}

impl IntentRow {
    fn start_submit(&mut self, select: bool) -> Effect {
        self.progress.phase = Phase::Submitting;
        self.progress.attempts += 1;
        Effect::Submit {
            id: self.id,
            epoch: self.epoch,
            profile: self.profile.clone(),
            lesson: self.spec.lesson.clone(),
            select,
        }
    }

    /// A rejection ends the job or puts it back in the waiting phase.
    fn record_failure(&mut self, msg: String, stale: bool, now: Instant) -> Option<Phase> {
        self.progress.last_result = msg;
        match &mut self.state {
            IntentState::Fire { max_attempts, .. } if self.progress.attempts >= *max_attempts => {
                return Some(Phase::Failed);
            }
            _ if stale => return Some(Phase::Cancelled),
            IntentState::Fire {
                interval, next_at, ..
            } => *next_at = now + *interval,
            IntentState::Watch { deadline, .. } if deadline.is_some_and(|d| now >= d) => {
                return Some(Phase::Expired);
            }
            IntentState::Watch { .. } => {}
        }
        self.progress.phase = Phase::Waiting;
        None
    }

    fn view(&self) -> IntentView {
        IntentView {
            id: self.id,
            profile: self.profile.clone(),
            spec: self.spec.clone(),
            progress: self.progress.clone(),
        }
    }
}

/// The single authoritative Blackboard of the daemon.
pub(super) struct Board {
    pub(super) instance_id: u64,
    pub(super) poll: Duration,
    pub(super) stopping: bool,

    // Session & active round facts
    pub(super) login_at_ms: Option<i64>,
    pub(super) login_lost_at_ms: Option<i64>,
    pub(super) epoch: u64,
    pub(super) profile: Option<String>,
    pub(super) page_gen: Option<u64>,
    page_loading: bool,
    page_retry_at: Option<Instant>,

    // Capacity facts
    counts_at_ms: Option<i64>,
    pub(super) counts_seq: u64,
    pub(super) counts: Option<LessonCountSnapshot>,
    read_error: Option<String>,
    poll_in_flight: bool,
    next_poll_at: Option<Instant>,

    // Cache timestamp index
    pub(super) cache: CacheIndex,

    // Active intents & ring-buffer journal
    next_intent_id: u64,
    intents: BTreeMap<u64, IntentRow>,
    logs: VecDeque<LogEvent>,
    log_seq: u64,
}

impl Board {
    pub(super) fn new(
        instance_id: u64,
        poll: Duration,
        login_at_ms: Option<i64>,
        cache: CacheIndex,
    ) -> Self {
        Self {
            instance_id,
            poll,
            stopping: false,
            login_at_ms,
            login_lost_at_ms: None,
            epoch: 0,
            profile: None,
            page_gen: None,
            page_loading: false,
            page_retry_at: None,
            counts_at_ms: None,
            counts_seq: 0,
            counts: None,
            read_error: None,
            poll_in_flight: false,
            next_poll_at: None,
            cache,
            next_intent_id: 0,
            intents: BTreeMap::new(),
            logs: VecDeque::new(),
            log_seq: 0,
        }
    }

    pub(super) fn page_ready(&self) -> bool {
        self.profile.is_some() && self.page_gen.is_some()
    }

    pub(super) fn log(&mut self, at_ms: i64, message: impl Into<String>) {
        let message = message.into();
        tracing::info!("{message}");
        self.log_seq += 1;
        if self.logs.len() == LOG_CAPACITY {
            self.logs.pop_front();
        }
        self.logs.push_back(LogEvent {
            sequence: self.log_seq,
            at_ms,
            message,
        });
    }

    pub(super) fn clear_aux_in_flight(&mut self) {
        self.page_loading = false;
        self.poll_in_flight = false;
    }

    // Lifecycle & Round Transitions

    pub(super) fn on_shutdown(&mut self, now_ms: i64) {
        self.stopping = true;
        self.log(now_ms, "正在关停：取消全部意图，等待已提交的请求收尾");
        self.cancel_waiting_intents(None, now_ms);
    }

    pub(super) fn on_leave_round(&mut self, now_ms: i64) {
        self.epoch += 1;
        self.profile = None;
        self.page_gen = None;
        self.page_loading = false;
        self.page_retry_at = None;
        self.counts_at_ms = None;
        self.counts = None;
        self.read_error = None;
        self.poll_in_flight = false;
        self.next_poll_at = None;
        self.cancel_waiting_intents(Some("上下文已切换"), now_ms);
    }

    pub(super) fn on_clear_session(&mut self, now_ms: i64) {
        self.on_leave_round(now_ms);
        self.login_at_ms = None;
        self.login_lost_at_ms = None;
    }

    pub(super) fn on_logged_in(&mut self, at_ms: i64) {
        self.login_at_ms = Some(at_ms);
        self.login_lost_at_ms = None;
    }

    pub(super) fn on_page_synced(&mut self, profile: Option<String>, page_gen: Option<u64>) {
        self.profile = profile;
        self.page_gen = self.profile.as_ref().and(page_gen);
        self.page_loading = false;
        self.page_retry_at = None;
    }

    pub(super) fn on_login_lost(&mut self, epoch: u64, now_ms: i64) {
        if epoch != self.epoch || self.login_lost_at_ms.is_some() {
            return;
        }
        self.login_lost_at_ms = Some(now_ms);
        let msg = match self.login_at_ms {
            Some(at) => format!(
                "登录已失效：登录后约 {} 发现被重定向到登录页",
                format_age(now_ms - at)
            ),
            None => "登录已失效：被重定向到登录页（登录时间未知）".into(),
        };
        self.log(now_ms, msg);
    }

    // Network Completions

    pub(super) fn on_prewarm_done(&mut self, epoch: u64, login_lost: bool, now_ms: i64) {
        if login_lost {
            self.on_login_lost(epoch, now_ms);
        }
    }

    pub(super) fn on_page_loaded(
        &mut self,
        epoch: u64,
        outcome: Result<u64, String>,
        login_lost: bool,
        now: Instant,
        now_ms: i64,
    ) {
        if epoch != self.epoch {
            return;
        }
        self.page_loading = false;
        if login_lost {
            self.on_login_lost(epoch, now_ms);
        }
        match outcome {
            Ok(page_gen) => {
                self.page_gen = self.profile.as_ref().map(|_| page_gen);
                self.page_retry_at = None;
            }
            Err(err) => {
                self.page_retry_at = Some(now + self.poll);
                let mut finished = Vec::new();
                for row in self.intents.values_mut() {
                    if row.epoch != self.epoch || row.progress.phase != Phase::Waiting {
                        continue;
                    }
                    match row.state {
                        IntentState::Watch { .. } => {
                            row.progress.last_result = format!("准备选课页面失败：{err}");
                        }
                        IntentState::Fire { next_at, .. } if now >= next_at => {
                            row.progress.attempts += 1;
                            if let Some(phase) = row.record_failure(err.clone(), false, now) {
                                finished.push((row.id, phase));
                            }
                        }
                        IntentState::Fire { .. } => {
                            row.progress.last_result = format!("预热失败，到点时重试：{err}");
                        }
                    }
                }
                for (id, phase) in finished {
                    self.finish_intent(id, phase, now_ms);
                }
            }
        }
    }

    /// Settles one finished `batchOperator` POST. Returns `Some(page_gen)` if the caller
    /// should also invalidate `Session`'s cached election page for that generation.
    pub(super) fn on_submit_done(
        &mut self,
        event: SubmitEvent,
        now: Instant,
        now_ms: i64,
    ) -> Option<u64> {
        let SubmitEvent {
            id,
            epoch,
            page_gen,
            outcome,
            login_lost,
        } = event;
        if login_lost {
            self.on_login_lost(epoch, now_ms);
        }
        let mut invalidate_page = None;
        if matches!(outcome, SubmitOutcome::SessionExpired(_))
            && epoch == self.epoch
            && self.page_gen == Some(page_gen)
        {
            self.page_gen = None;
            self.page_retry_at = None;
            invalidate_page = Some(page_gen);
        }

        let Some(row) = self.intents.get_mut(&id) else {
            return invalidate_page;
        };
        let end = match outcome {
            SubmitOutcome::Succeeded(msg) => {
                row.progress.last_result = msg;
                Some(Phase::Succeeded)
            }
            SubmitOutcome::Unknown(msg) => {
                row.progress.last_result = msg;
                Some(Phase::Unknown)
            }
            SubmitOutcome::Rejected(msg) | SubmitOutcome::SessionExpired(msg) => {
                let stale = row.cancelled || self.stopping || row.epoch != self.epoch;
                row.record_failure(msg, stale, now)
            }
        };
        if let Some(phase) = end {
            self.finish_intent(id, phase, now_ms);
        }
        invalidate_page
    }

    /// Only a reading from the current page may drive watches or be cached.
    pub(super) fn on_read_done(
        &mut self,
        epoch: u64,
        page_gen: u64,
        result: Result<LessonCountSnapshot>,
        now: Instant,
        now_ms: i64,
    ) {
        if epoch != self.epoch {
            return;
        }
        self.poll_in_flight = false;
        self.next_poll_at = Some(now + self.poll);
        if self.page_gen != Some(page_gen) {
            return;
        }
        match result {
            Ok(snapshot) => {
                self.counts_at_ms = Some(snapshot.fetched_at.timestamp_millis());
                self.read_error = None;
                self.counts_seq += 1;
                self.counts = Some(snapshot);
            }
            Err(err) => {
                self.counts_at_ms = Some(now_ms);
                self.read_error = Some(format!("{err:#}"));
            }
        }
    }

    // User Intent Commands

    pub(super) fn add_intent(
        &mut self,
        spec: Spec,
        expected: Option<ExpectedRound>,
        wait: bool,
        now: Instant,
        now_ms: i64,
    ) -> Result<(IntentView, Option<oneshot::Receiver<IntentView>>)> {
        ensure!(!self.stopping, "正在关停");
        let profile = self
            .profile
            .clone()
            .filter(|_| self.page_gen.is_some())
            .context("请先进入选课轮次")?;
        ensure!(
            expected.is_none_or(|guard| match guard {
                ExpectedRound::Profile(id) => id == profile,
                ExpectedRound::Epoch(epoch) => epoch == self.epoch,
            }),
            "当前轮次已切换至 {profile}，请核对后重新提交"
        );
        if self
            .intents
            .values()
            .any(|r| r.profile == profile && r.spec.lesson == spec.lesson)
        {
            bail!("该课程已有运行中的意图");
        }
        let state = match spec.trigger {
            Trigger::Fire {
                select,
                at_ms,
                attempts,
                interval_ms,
            } => {
                ensure!(attempts >= 1, "attempts 至少为 1");
                let at = at_ms.map(|ms| instant_at(now, now_ms, ms));
                IntentState::Fire {
                    select,
                    prewarm_at: at.map(|t| t.checked_sub(LEAD).unwrap_or(t)),
                    max_attempts: attempts,
                    interval: Duration::from_millis(interval_ms),
                    next_at: at.unwrap_or(now),
                }
            }
            Trigger::Watch {
                timeout_ms,
                dry_run,
            } => IntentState::Watch {
                deadline: (timeout_ms != 0).then(|| now + Duration::from_millis(timeout_ms)),
                dry_run,
                seen_counts_seq: self.counts_seq,
            },
        };
        self.next_intent_id += 1;
        let id = self.next_intent_id;
        let mut waiters = Vec::new();
        let waiter_rx = if wait {
            let (tx, rx) = oneshot::channel();
            waiters.push(tx);
            Some(rx)
        } else {
            None
        };
        let row = IntentRow {
            id,
            epoch: self.epoch,
            profile,
            spec,
            progress: Progress::default(),
            state,
            cancelled: false,
            waiters,
        };
        let view = row.view();
        self.intents.insert(id, row);
        self.log(now_ms, format!("意图 {id} 已接受"));
        Ok((view, waiter_rx))
    }

    pub(super) fn add_waiter(&mut self, id: u64) -> Result<oneshot::Receiver<IntentView>> {
        let row = self.intents.get_mut(&id).context(GONE)?;
        let (tx, rx) = oneshot::channel();
        row.waiters.push(tx);
        Ok(rx)
    }

    pub(super) fn cancel_intent(&mut self, id: u64, now_ms: i64) -> Result<IntentView> {
        let waiting = {
            let row = self.intents.get_mut(&id).context(GONE)?;
            row.cancelled = true;
            row.progress.phase == Phase::Waiting
        };
        self.log(now_ms, format!("意图 {id} 已取消等待"));
        if waiting {
            Ok(self.finish_intent(id, Phase::Cancelled, now_ms))
        } else {
            Ok(self.intents.get(&id).expect("submitting intent").view())
        }
    }

    // Downstream Reactive Systems

    /// Decide what to start and when to run again in the same pass over the intents.
    pub(super) fn schedule(&mut self, now: Instant, now_ms: i64) -> Schedule {
        let mut plan = Schedule::default();
        if self.stopping {
            return plan;
        }

        let mut expired = Vec::new();
        let mut prewarm = false;
        let mut needs_page = false;
        let mut retry_at = self.page_retry_at;
        let mut watching = false;
        let page_ready = self.page_ready();

        for row in self.intents.values_mut() {
            if row.epoch != self.epoch || row.cancelled {
                continue;
            }
            if row.progress.phase != Phase::Waiting {
                // Keep the shared poller alive while a watch awaits its POST result.
                watching |= matches!(row.state, IntentState::Watch { .. });
                continue;
            }

            let select = match &mut row.state {
                IntentState::Fire {
                    select,
                    prewarm_at,
                    next_at,
                    ..
                } => {
                    if let Some(at) = *prewarm_at {
                        if !plan.due(now, at) {
                            continue;
                        }
                        *prewarm_at = None;
                        prewarm = true;
                    }
                    needs_page = true;
                    // A watch's poll interval must never delay a scheduled fire.
                    if !page_ready {
                        retry_at = retry_at.map(|at| at.min(*next_at));
                        continue;
                    }
                    if !plan.due(now, *next_at) {
                        continue;
                    }
                    *select
                }
                IntentState::Watch {
                    deadline,
                    dry_run,
                    seen_counts_seq,
                } => {
                    if deadline.is_some_and(|at| at <= now) {
                        expired.push(row.id);
                        continue;
                    }
                    watching = true;
                    needs_page = true;
                    let fresh = self.counts_seq > *seen_counts_seq;
                    *seen_counts_seq = self.counts_seq;
                    let vacant = fresh
                        && self
                            .counts
                            .as_ref()
                            .and_then(|s| s.counts.get(&row.spec.lesson))
                            .is_some_and(|c| c.vacancies() > 0);
                    if vacant && *dry_run {
                        row.progress.last_result = "有空位（dry-run，未提交）".into();
                    }
                    if !vacant || *dry_run || !page_ready {
                        if let Some(at) = *deadline {
                            plan.wake_at(at);
                        }
                        continue;
                    }
                    true
                }
            };
            plan.effects.push(row.start_submit(select));
        }

        for id in expired {
            self.finish_intent(id, Phase::Expired, now_ms);
        }
        if prewarm {
            plan.effects.push(Effect::Prewarm { epoch: self.epoch });
        }
        let Some(profile) = &self.profile else {
            return plan;
        };
        if let Some(page_gen) = self.page_gen {
            if watching
                && !self.poll_in_flight
                && self.next_poll_at.is_none_or(|at| plan.due(now, at))
            {
                self.poll_in_flight = true;
                plan.effects.push(Effect::FetchCounts {
                    epoch: self.epoch,
                    page_gen,
                    profile: profile.clone(),
                });
            }
        } else if needs_page && !self.page_loading && retry_at.is_none_or(|at| plan.due(now, at)) {
            self.page_loading = true;
            plan.effects.push(Effect::EnsurePage {
                epoch: self.epoch,
                profile: profile.clone(),
            });
        }
        plan
    }

    // ---- Queries & Snapshot ----

    pub(super) fn status(&self) -> Status {
        Status {
            logged_in_at_ms: self.login_at_ms,
            login_lost_at_ms: self.login_lost_at_ms,
            profile: self.profile.clone(),
            context_ready: self.page_ready(),
            stopping: self.stopping,
            poll_ms: self.poll.as_millis() as u64,
            counts_at_ms: self.counts_at_ms,
            read_error: self.read_error.clone(),
            intents: self.intents.len(),
        }
    }

    pub(super) fn view(&self) -> BoardView {
        BoardView {
            epoch: self.epoch,
            instance_id: self.instance_id,
            status: self.status(),
            jobs: self.intents.values().map(IntentRow::view).collect(),
            logs: self.logs.clone(),
            latest_log: self.log_seq,
            cache: self.cache.clone(),
        }
    }

    // ---- Helpers ----

    fn cancel_waiting_intents(&mut self, note: Option<&str>, now_ms: i64) {
        let ids: Vec<u64> = self
            .intents
            .values()
            .filter(|r| r.progress.phase == Phase::Waiting)
            .map(|r| r.id)
            .collect();
        for id in ids {
            if let Some(msg) = note
                && let Some(row) = self.intents.get_mut(&id)
            {
                row.progress.last_result = msg.to_owned();
            }
            self.finish_intent(id, Phase::Cancelled, now_ms);
        }
    }

    fn finish_intent(&mut self, id: u64, phase: Phase, now_ms: i64) -> IntentView {
        let mut row = self.intents.remove(&id).expect("intent must exist");
        row.progress.phase = phase;
        let view = row.view();
        let detail = if view.progress.last_result.is_empty() {
            String::new()
        } else {
            format!("（{}）", view.progress.last_result)
        };
        self.log(now_ms, format!("意图 {id} 结束：{}{detail}", phase));
        for waiter in row.waiters {
            let _ = waiter.send(view.clone());
        }
        view
    }
}

fn instant_at(now: Instant, now_ms: i64, at_ms: i64) -> Instant {
    now + Duration::from_millis(at_ms.saturating_sub(now_ms).max(0) as u64)
}

#[cfg(test)]
mod tests {
    use super::*;
    use course_election_core::model::LessonCount;

    fn board_ready() -> (Board, Instant, i64) {
        let now = Instant::now();
        let now_ms = 1_700_000_000_000i64;
        let mut board = Board::new(
            42,
            Duration::from_secs(1),
            Some(now_ms),
            CacheIndex::default(),
        );
        board.on_leave_round(now_ms);
        board.on_page_synced(Some("1".into()), Some(1));
        (board, now, now_ms)
    }

    fn fire_spec(at_ms: Option<i64>, attempts: u32) -> Spec {
        Spec {
            lesson: "7".into(),
            trigger: Trigger::Fire {
                select: true,
                at_ms,
                attempts,
                interval_ms: 300,
            },
        }
    }

    fn watch_spec(timeout_ms: u64, dry_run: bool) -> Spec {
        Spec {
            lesson: "7".into(),
            trigger: Trigger::Watch {
                timeout_ms,
                dry_run,
            },
        }
    }

    fn counts_map(vacant: bool) -> HashMap<String, LessonCount> {
        [(
            "7".to_string(),
            LessonCount {
                selected: if vacant { 59 } else { 60 },
                limit: 60,
                reserved: 0,
            },
        )]
        .into()
    }

    fn snapshot(vacant: bool) -> LessonCountSnapshot {
        crate::parser::build_lesson_count_snapshot("1", counts_map(vacant))
    }

    #[test]
    fn old_page_vacancies_cannot_trigger_a_watch_or_replace_the_cache() {
        let (mut board, now, ms) = board_ready();
        board
            .add_intent(watch_spec(0, false), None, false, now, ms)
            .unwrap();
        board.schedule(now, ms);
        board.on_page_synced(Some("1".into()), Some(2));
        board.on_read_done(1, 1, Ok(snapshot(true)), now, ms);
        assert!(board.counts.is_none());
        assert_eq!(board.status().counts_at_ms, None);
        assert!(board.schedule(now, ms).effects.is_empty());
    }

    #[test]
    fn reentering_the_same_round_discards_old_readings_and_login_errors() {
        let (mut board, now, ms) = board_ready();
        board.on_read_done(1, 1, Ok(snapshot(true)), now, ms);
        board.on_leave_round(ms);
        board.on_page_synced(Some("1".into()), Some(1));
        board.on_login_lost(1, ms);
        board.on_read_done(1, 1, Ok(snapshot(true)), now, ms);
        assert!(board.counts.is_none());
        assert_eq!(board.status().counts_at_ms, None);
        assert_eq!(board.status().login_lost_at_ms, None);
    }

    #[test]
    fn failed_prewarm_reopens_the_page_by_fire_time() {
        let (mut board, now, ms) = board_ready();
        board.poll = Duration::from_secs(5);
        board
            .add_intent(fire_spec(Some(ms + 1200), 1), None, false, now, ms)
            .unwrap();
        board.on_page_synced(Some("1".into()), None);
        board.schedule(now, ms);
        board.on_page_loaded(1, Err("not open yet".into()), false, now, ms);
        let due = now + Duration::from_millis(1200);
        assert_eq!(board.schedule(now, ms).wakeup, Some(due));
        assert!(matches!(
            board.schedule(due, ms + 1200).effects.as_slice(),
            [Effect::EnsurePage { .. }]
        ));
        board.on_page_loaded(1, Ok(2), false, due, ms + 1200);
        assert!(matches!(
            board.schedule(due, ms + 1200).effects.as_slice(),
            [Effect::Submit { .. }]
        ));
    }

    #[test]
    fn timed_fire_prewarms_early_and_submits_on_time() {
        let (mut board, t0, ms0) = board_ready();
        let (view, rx) = board
            .add_intent(fire_spec(Some(ms0 + 60_000), 1), None, true, t0, ms0)
            .unwrap();
        let mut rx = rx.unwrap();

        let plan = board.schedule(t0, ms0);
        assert!(plan.effects.is_empty());
        assert_eq!(plan.wakeup, Some(t0 + Duration::from_secs(55)));

        let t55 = t0 + Duration::from_secs(55);
        let plan = board.schedule(t55, ms0 + 55_000);
        assert_eq!(plan.effects, vec![Effect::Prewarm { epoch: 1 }]);
        assert_eq!(plan.wakeup, Some(t0 + Duration::from_secs(60)));

        let t60 = t0 + Duration::from_secs(60);
        assert_eq!(
            board.schedule(t60, ms0 + 60_000).effects,
            vec![Effect::Submit {
                id: view.id,
                epoch: 1,
                profile: "1".into(),
                lesson: "7".into(),
                select: true,
            }]
        );
        board.on_submit_done(
            SubmitEvent {
                id: view.id,
                epoch: 1,
                page_gen: 1,
                outcome: SubmitOutcome::Succeeded("选课成功".into()),
                login_lost: false,
            },
            t60,
            ms0 + 60_000,
        );
        assert_eq!(rx.try_recv().unwrap().progress.phase, Phase::Succeeded);
    }

    #[test]
    fn watch_expiry_beats_page_retry_and_leaves_the_fire_timer_intact() {
        let (mut board, now, ms) = board_ready();
        let mut fire = fire_spec(Some(ms + 10_000), 1);
        fire.lesson = "8".into();
        board.add_intent(fire, None, false, now, ms).unwrap();
        let (_, waiter) = board
            .add_intent(watch_spec(500, false), None, true, now, ms)
            .unwrap();

        board.on_page_synced(Some("1".into()), None);
        let plan = board.schedule(now, ms);
        assert!(matches!(
            plan.effects.as_slice(),
            [Effect::EnsurePage { .. }]
        ));
        assert_eq!(plan.wakeup, Some(now + Duration::from_millis(500)));

        board.on_page_loaded(1, Err("offline".into()), false, now, ms);
        let plan = board.schedule(now, ms);
        assert!(plan.effects.is_empty());
        assert_eq!(plan.wakeup, Some(now + Duration::from_millis(500)));

        // The last watch expires before the one-second page retry. The remaining
        // timed fire needs neither a page nor a poll until its own prewarm.
        let plan = board.schedule(now + Duration::from_millis(500), ms + 500);
        assert_eq!(
            waiter.unwrap().try_recv().unwrap().progress.phase,
            Phase::Expired
        );
        assert!(plan.effects.is_empty());
        assert_eq!(plan.wakeup, Some(now + Duration::from_secs(5)));
        let plan = board.schedule(now + Duration::from_secs(5), ms + 5000);
        assert!(matches!(
            plan.effects.as_slice(),
            [Effect::Prewarm { .. }, Effect::EnsurePage { .. }]
        ));
        assert_eq!(plan.wakeup, None);
    }

    #[test]
    fn watch_keeps_polling_during_submit_until_cancelled() {
        let (mut board, now, ms) = board_ready();
        let (job, _) = board
            .add_intent(watch_spec(500, false), None, false, now, ms)
            .unwrap();
        board.on_read_done(1, 1, Ok(snapshot(true)), now, ms);

        let plan = board.schedule(now, ms);
        assert!(matches!(
            plan.effects.as_slice(),
            [Effect::Submit { select: true, .. }]
        ));
        assert_eq!(plan.wakeup, Some(now + board.poll));
        let progress = board.cancel_intent(job.id, ms).unwrap().progress;
        assert_eq!((progress.phase, progress.attempts), (Phase::Submitting, 1));
        let plan = board.schedule(now, ms);
        assert!(plan.effects.is_empty());
        assert_eq!(plan.wakeup, None);
    }

    #[test]
    fn cancelling_before_hand_off_sends_nothing() {
        let (mut board, t0, ms0) = board_ready();
        let (view, rx) = board
            .add_intent(fire_spec(Some(ms0 + 60_000), 1), None, true, t0, ms0)
            .unwrap();
        let mut rx = rx.unwrap();
        board.cancel_intent(view.id, ms0).unwrap();
        let plan = board.schedule(t0, ms0);
        assert!(plan.effects.is_empty());
        assert_eq!(plan.wakeup, None);
        assert_eq!(rx.try_recv().unwrap().progress.phase, Phase::Cancelled);
    }

    #[test]
    fn cancelling_after_hand_off_keeps_result_or_stops_retries() {
        let (mut board, t0, ms0) = board_ready();
        let (view, rx) = board
            .add_intent(fire_spec(None, 3), None, true, t0, ms0)
            .unwrap();
        let mut rx = rx.unwrap();
        assert_eq!(board.schedule(t0, ms0).effects.len(), 1);
        let cancelled = board.cancel_intent(view.id, ms0).unwrap();
        assert_eq!(cancelled.progress.phase, Phase::Submitting);

        board.on_submit_done(
            SubmitEvent {
                id: view.id,
                epoch: 1,
                page_gen: 1,
                outcome: SubmitOutcome::Rejected("名额已满".into()),
                login_lost: false,
            },
            t0,
            ms0,
        );
        let end = rx.try_recv().unwrap();
        assert_eq!(
            (end.progress.phase, end.progress.attempts),
            (Phase::Cancelled, 1)
        );
    }

    #[test]
    fn rejections_retry_until_attempts_run_out_and_unknown_never_retries() {
        let (mut board, t0, ms0) = board_ready();
        let (view, rx) = board
            .add_intent(fire_spec(None, 3), None, true, t0, ms0)
            .unwrap();
        let mut rx = rx.unwrap();
        let mut now = t0;
        for attempt in 1..=3 {
            assert_eq!(board.schedule(now, ms0).effects.len(), 1);
            board.on_submit_done(
                SubmitEvent {
                    id: view.id,
                    epoch: 1,
                    page_gen: 1,
                    outcome: SubmitOutcome::Rejected("未开放".into()),
                    login_lost: false,
                },
                now,
                ms0,
            );
            if attempt < 3 {
                assert_eq!(
                    board.schedule(now, ms0).wakeup,
                    Some(now + Duration::from_millis(300))
                );
                now += Duration::from_millis(300);
            }
        }
        let end = rx.try_recv().unwrap();
        assert_eq!(
            (end.progress.phase, end.progress.attempts),
            (Phase::Failed, 3)
        );

        // Unknown never retries
        let (v2, rx2) = board
            .add_intent(fire_spec(None, 3), None, true, now, ms0)
            .unwrap();
        let mut rx2 = rx2.unwrap();
        assert_eq!(board.schedule(now, ms0).effects.len(), 1);
        board.on_submit_done(
            SubmitEvent {
                id: v2.id,
                epoch: 1,
                page_gen: 1,
                outcome: SubmitOutcome::Unknown("timeout".into()),
                login_lost: false,
            },
            now,
            ms0,
        );
        assert!(board.schedule(now, ms0).effects.is_empty());
        assert_eq!(rx2.try_recv().unwrap().progress.phase, Phase::Unknown);
    }

    #[test]
    fn watch_submits_only_on_fresh_vacancy_and_expires() {
        let (mut board, t0, ms0) = board_ready();
        // Pre-existing vacant read before watch starts must NOT trigger the watch.
        board.on_read_done(1, 1, Ok(snapshot(true)), t0, ms0);
        let (view, rx) = board
            .add_intent(watch_spec(0, false), None, true, t0, ms0)
            .unwrap();
        let mut rx = rx.unwrap();
        assert!(board.schedule(t0, ms0).effects.is_empty());

        // Full read does not submit.
        let t1 = t0 + Duration::from_secs(1);
        assert_eq!(
            board.schedule(t1, ms0 + 1000).effects,
            vec![Effect::FetchCounts {
                epoch: 1,
                page_gen: 1,
                profile: "1".into(),
            }]
        );
        board.on_read_done(1, 1, Ok(snapshot(false)), t1, ms0 + 1000);
        assert!(board.schedule(t1, ms0 + 1000).effects.is_empty());

        // Fresh vacant read submits.
        let t2 = t1 + Duration::from_secs(1);
        assert_eq!(board.schedule(t2, ms0 + 2000).effects.len(), 1);
        board.on_read_done(1, 1, Ok(snapshot(true)), t2, ms0 + 2000);
        assert_eq!(
            board.schedule(t2, ms0 + 2000).effects,
            vec![Effect::Submit {
                id: view.id,
                epoch: 1,
                profile: "1".into(),
                lesson: "7".into(),
                select: true,
            }]
        );
        board.on_submit_done(
            SubmitEvent {
                id: view.id,
                epoch: 1,
                page_gen: 1,
                outcome: SubmitOutcome::Succeeded("选课成功".into()),
                login_lost: false,
            },
            t2,
            ms0 + 2000,
        );
        assert_eq!(rx.try_recv().unwrap().progress.phase, Phase::Succeeded);

        // Watch expiry at deadline
        let (v2, rx2) = board
            .add_intent(watch_spec(10_000, false), None, true, t2, ms0 + 2000)
            .unwrap();
        let mut rx2 = rx2.unwrap();
        let t12 = t2 + Duration::from_secs(10);
        let plan = board.schedule(t12, ms0 + 12_000);
        assert!(plan.effects.is_empty());
        assert_eq!(plan.wakeup, None);
        assert_eq!(rx2.try_recv().unwrap().progress.phase, Phase::Expired);
        assert!(!board.intents.contains_key(&v2.id));
    }

    #[test]
    fn poll_resets_logs_on_instance_mismatch_and_exposes_cache_versions() {
        let (mut board, _t0, ms0) = board_ready();
        board.cache.record_channels(100);
        board.cache.record_mapping("1", 200);
        board.cache.record_counts("1", 300);
        board.cache.record_selected("1", 400);
        board.log(ms0, "one");
        board.log(ms0 + 1, "two");

        let view = board.view();
        let same = view.poll(42, 1, Some("1"));
        assert!(!same.logs_reset);
        assert_eq!(same.logs.len(), 1);
        assert_eq!(same.versions.channels_at_ms, Some(100));
        assert_eq!(same.versions.mapping_at_ms, Some(200));
        assert_eq!(same.versions.counts_at_ms, Some(300));
        assert_eq!(same.versions.selected_at_ms, Some(400));

        // Different instance_id resets logs in a single response even if since_log == latest_log.
        let restarted = view.poll(99, 2, Some("1"));
        assert!(restarted.logs_reset);
        assert_eq!(restarted.logs.len(), 2);
    }
}
