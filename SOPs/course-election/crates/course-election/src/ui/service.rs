//! Asynchronous boundaries between GPUI, the local cache, and the remote/local daemon.
use super::{Catalog, Desk, Rounds, dialogs::Dialog};
use crate::{client, plan::Action};
use course_election_core::{
    cache,
    model::ChannelCache,
    protocol::{
        CatalogSnapshot, Command, Maintenance, Phase, PollSnapshot, Response, Spec, Trigger,
    },
    time::now_fixed,
};
use gpui_kit::{Context, prelude::*};
use std::{path::PathBuf, time::Duration};

const MAX_LOGS: usize = 512;

impl Desk {
    pub(super) fn load_cache(&mut self, profile: Option<String>, cx: &mut Context<Self>) {
        self.browser.generation += 1;
        self.browser.loading = true;
        let generation = self.browser.generation;

        if self.service.online() {
            let client = self.client.clone();
            let active_profile = self.service.profile().map(str::to_owned);
            let current_profile = self.browser.catalog.profile.clone();
            let current_mapping = self.browser.catalog.updated;
            let current_counts = self.browser.catalog.counts_at_ms();
            let current_selected = self.browser.catalog.selected_at_ms();
            let this = cx.weak_entity();
            self.window
                .spawn(async move |cx| {
                    let remote = async {
                        let rounds_snap = client.rounds().await?;
                        let rounds = Rounds::from_snapshot(rounds_snap.clone());
                        let target = profile
                            .clone()
                            .filter(|s| !s.is_empty())
                            .or(active_profile)
                            .or_else(|| rounds.cached.first().cloned())
                            .or_else(|| rounds.channels.first().map(|c| c.profile_id.clone()));
                        let catalog = match target {
                            Some(id) => {
                                let same = id == current_profile;
                                let snap = client
                                    .catalog(
                                        id,
                                        same.then_some(current_mapping).flatten(),
                                        same.then_some(current_counts).flatten(),
                                        same.then_some(current_selected).flatten(),
                                    )
                                    .await?;
                                Some(snap)
                            }
                            None => None,
                        };
                        Ok::<_, anyhow::Error>((rounds, rounds_snap.channels, catalog))
                    }
                    .await;

                    match remote {
                        Ok((rounds, channels, catalog_snap)) => {
                            let mirror_snap = catalog_snap.clone();
                            cx.background_spawn(async move {
                                mirror_local_cache(channels, mirror_snap);
                            })
                            .detach();
                            let _ = this.update_in(cx, |this, window, cx| {
                                if generation != this.browser.generation {
                                    return;
                                }
                                this.browser.loading = false;
                                let current = this.browser.current_id();
                                this.browser.rounds = rounds;
                                let changed = match catalog_snap {
                                    Some(snap) => {
                                        let changed = this.browser.catalog.profile != snap.profile;
                                        this.browser.catalog.apply_remote(snap);
                                        changed
                                    }
                                    None => {
                                        let changed = !this.browser.catalog.profile.is_empty();
                                        this.browser.catalog = Catalog::default();
                                        changed
                                    }
                                };
                                if changed {
                                    this.week = None;
                                    this.reset_filters(window, cx);
                                } else {
                                    this.browser.filter(current);
                                }
                                cx.notify();
                            });
                            return;
                        }
                        Err(_) => {
                            // Fall back to local offline cache if remote fetch fails transiently.
                        }
                    }

                    let local = cx
                        .background_spawn(async move { load_local(profile) })
                        .await;
                    let _ = this.update_in(cx, |this, window, cx| {
                        this.apply_local_cache(generation, local, window, cx);
                    });
                })
                .detach();
            cx.notify();
            return;
        }

        let load = cx.background_spawn(async move { load_local(profile) });
        let this = cx.weak_entity();
        self.window
            .spawn(async move |cx| {
                let local = load.await;
                let _ = this.update_in(cx, |this, window, cx| {
                    this.apply_local_cache(generation, local, window, cx);
                });
            })
            .detach();
        cx.notify();
    }

    fn apply_local_cache(
        &mut self,
        generation: u64,
        (rounds, data): (Rounds, Catalog),
        window: &mut gpui_kit::Window,
        cx: &mut Context<Self>,
    ) {
        if generation != self.browser.generation {
            return;
        }
        self.browser.loading = false;
        let changed = self.browser.catalog.profile != data.profile;
        let current = self.browser.current_id();
        self.browser.rounds = rounds;
        self.browser.catalog = data;
        if changed {
            self.week = None;
            self.reset_filters(window, cx);
        } else {
            self.browser.filter(current);
        }
        cx.notify();
    }

    pub(super) fn reload(&mut self, cx: &mut Context<Self>) {
        self.load_cache(Some(self.browser.catalog.profile.clone()), cx);
        self.poll(cx);
    }

    // A watch publishes a new counts snapshot without changing the course mapping.
    fn load_counts(&mut self, cx: &mut Context<Self>) {
        let profile = self.browser.catalog.profile.clone();
        if profile.is_empty() {
            return;
        }
        let generation = self.browser.generation;
        if self.service.online() {
            let client = self.client.clone();
            let since_mapping = self.browser.catalog.updated;
            let since_counts = self.browser.catalog.counts_at_ms();
            let since_selected = self.browser.catalog.selected_at_ms();
            cx.spawn(async move |this, cx| {
                let Ok(snap) = client
                    .catalog(profile, since_mapping, since_counts, since_selected)
                    .await
                else {
                    return;
                };
                let Some(counts) = snap.counts else { return };
                let mirror = counts.clone();
                cx.background_spawn(async move {
                    let _ = cache::save_count_snapshot(&mirror.profile_id, &mirror);
                })
                .detach();
                let _ = this.update(cx, |this, cx| {
                    let browser = &mut this.browser;
                    if generation != browser.generation
                        || counts.profile_id != browser.catalog.profile
                    {
                        return;
                    }
                    if browser
                        .catalog
                        .counts
                        .as_ref()
                        .is_some_and(|old| old.fetched_at >= counts.fetched_at)
                    {
                        return;
                    }
                    browser.catalog.counts = Some(counts);
                    if browser.filter == super::Filter::Available {
                        browser.filter(browser.current_id());
                    }
                    cx.notify();
                });
            })
            .detach();
            return;
        }

        let load = cx.background_spawn(async move { cache::load_count_snapshot(&profile) });
        cx.spawn(async move |this, cx| {
            let Ok(counts) = load.await else { return };
            let _ = this.update(cx, |this, cx| {
                let browser = &mut this.browser;
                if generation != browser.generation || counts.profile_id != browser.catalog.profile
                {
                    return;
                }
                if browser
                    .catalog
                    .counts
                    .as_ref()
                    .is_some_and(|old| old.fetched_at >= counts.fetched_at)
                {
                    return;
                }
                browser.catalog.counts = Some(counts);
                if browser.filter == super::Filter::Available {
                    browser.filter(browser.current_id());
                }
                cx.notify();
            });
        })
        .detach();
    }

    pub(super) fn start_polling(&mut self, cx: &mut Context<Self>) {
        self.poll(cx);
        cx.spawn(async |this, cx| {
            loop {
                cx.background_executor().timer(Duration::from_secs(2)).await;
                if this
                    .update(cx, |this, cx| {
                        if this.notice.as_ref().is_some_and(|n| {
                            !n.error && n.shown_at.elapsed() > Duration::from_secs(8)
                        }) {
                            this.notice = None;
                            cx.notify();
                        }
                        // A slow response must still publish its timeout instead of being
                        // discarded every time the periodic timer ticks.
                        if !this.service.polling {
                            this.poll(cx);
                        }
                    })
                    .is_err()
                {
                    break;
                }
            }
        })
        .detach();
    }

    pub(super) fn poll(&mut self, cx: &mut Context<Self>) {
        if self.service.polling {
            self.service.poll_again = true;
            return;
        }
        self.service.polling = true;
        let client = self.client.clone();
        let since_log = self.service.latest_log;
        cx.spawn(async move |this, cx| {
            let result = client.poll(since_log).await;
            let _ = this.update(cx, |this, cx| {
                this.service.polling = false;
                if std::mem::take(&mut this.service.poll_again) {
                    this.poll(cx);
                    return;
                }
                match result {
                    Ok(snapshot) => {
                        // Daemon restarted: log sequence rewound. Re-fetch full log ring once.
                        if snapshot.latest_log < this.service.latest_log {
                            this.service.logs.clear();
                            this.service.latest_log = 0;
                            this.poll(cx);
                            return;
                        }
                        if this.service.status.as_ref() == Some(&snapshot.status)
                            && this.service.jobs == snapshot.jobs
                            && snapshot.logs.is_empty()
                        {
                            // Keep the relative login time current only while it is visible.
                            if matches!(this.dialog, Some(Dialog::Service)) {
                                cx.notify();
                            }
                            return;
                        }
                        this.apply_snapshot(snapshot, cx)
                    }
                    Err(err) => {
                        let reason = format!("{err:#}");
                        if this.service.disconnected.as_ref() == Some(&reason) {
                            return;
                        }
                        this.service.disconnected = Some(reason);
                        this.service.status = None;
                        this.service.jobs.clear();
                        this.service.logs.clear();
                        this.service.latest_log = 0;
                    }
                }
                cx.notify();
            });
        })
        .detach();
    }

    fn apply_snapshot(&mut self, snapshot: PollSnapshot, cx: &mut Context<Self>) {
        let PollSnapshot {
            status,
            jobs,
            logs,
            latest_log,
        } = snapshot;
        let just_connected = self.service.status.is_none();
        let last_read = self.service.status.as_ref().and_then(|s| s.counts_at_ms);

        self.service.disconnected = None;
        self.service.status = Some(status.clone());
        self.service.jobs = jobs;
        if !logs.is_empty() {
            self.service.logs.extend(logs);
            if self.service.logs.len() > MAX_LOGS {
                let drop = self.service.logs.len() - MAX_LOGS;
                self.service.logs.drain(..drop);
            }
        }
        self.service.latest_log = latest_log;

        if just_connected {
            let target = status.profile.clone().or_else(|| {
                (!self.browser.catalog.profile.is_empty())
                    .then(|| self.browser.catalog.profile.clone())
            });
            self.load_cache(target, cx);
        } else if let Some(profile) = &status.profile
            && *profile == self.browser.catalog.profile
            && status.counts_at_ms != last_read
            && status.read_error.is_none()
        {
            self.load_counts(cx);
        }
    }

    pub(super) fn maintain(&mut self, operation: Maintenance, cx: &mut Context<Self>) {
        if self.service.busy.is_some() {
            return;
        }
        let label = operation.to_string();
        self.service.busy = Some(label.clone());
        self.notice = None;
        let request = self.client.send(operation.into());
        cx.spawn(async move |this, cx| {
            let result = request.await;
            let _ = this.update(cx, |this, cx| {
                this.service.busy = None;
                match result {
                    Ok(response) => this.maintenance_done(response, cx),
                    Err(e) => this.inform(format!("{label}失败 · {e:#}"), true, cx),
                }
                this.poll(cx);
            });
        })
        .detach();
        cx.notify();
    }

    pub(super) fn export(&mut self, semester: String, path: PathBuf, cx: &mut Context<Self>) {
        if self.service.busy.is_some() {
            return;
        }
        let op = Maintenance::ExportSchedule { semester };
        self.service.busy = Some(op.to_string());
        self.notice = None;
        let request = self.client.send(op.into());
        cx.spawn(async move |this, cx| {
            let result = match request.await {
                Ok(Response::Schedule { html, .. }) => {
                    cx.background_spawn(async move {
                        client::save_schedule(&path, &html)?;
                        Ok(path)
                    })
                    .await
                }
                Ok(_) => Err(anyhow::anyhow!("服务未返回课表")),
                Err(err) => Err(err),
            };
            let _ = this.update(cx, |this, cx| {
                this.service.busy = None;
                match result {
                    Ok(path) => this.inform(format!("课表已保存至 {}", path.display()), false, cx),
                    Err(e) => this.inform(format!("导出失败 · {e:#}"), true, cx),
                }
                this.poll(cx);
            });
        })
        .detach();
        cx.notify();
    }

    fn maintenance_done(&mut self, response: Response, cx: &mut Context<Self>) {
        let mut profile = self.browser.catalog.profile.clone();
        let text = match response {
            Response::LoggedIn => "登录成功，请打开轮次列表并同步轮次".into(),
            Response::LoggedOut => "已退出登录，仍可浏览本地缓存".into(),
            Response::Profiles(channels) => format!("已同步 {} 个选课轮次", channels.len()),
            Response::ProfileInUse { profile: id } => {
                profile = id;
                format!("已进入轮次 {profile}，可同步课程和已选记录")
            }
            Response::CoursesSynced {
                courses,
                counts,
                counts_from_cache,
            } => {
                let note = if counts_from_cache {
                    "（名额沿用缓存）"
                } else if counts.is_none() {
                    "（暂无名额数据）"
                } else {
                    ""
                };
                format!("已同步 {courses} 个教学班{note}")
            }
            Response::Selected(data) => format!(
                "已同步轮次 {} 的 {} 门已选课程",
                data.profile,
                data.selected.values().filter(|&&v| v).count()
            ),
            _ => {
                self.inform("服务返回了意外的响应", true, cx);
                return;
            }
        };
        self.inform(text, false, cx);
        self.load_cache(Some(profile), cx);
    }

    pub(super) fn submit(
        &mut self,
        profile: String,
        id: i64,
        action: Action,
        trigger: Trigger,
        cx: &mut Context<Self>,
    ) {
        let key = (profile.clone(), id);
        if !self.service.pending.insert(key.clone()) {
            return;
        }
        let spec = Spec {
            lesson: id.to_string(),
            trigger,
        };
        let request = self.client.send(Command::Add {
            spec,
            wait: true,
            profile: Some(profile),
        });
        self.inform(
            format!("{} · 教学班 {id} · 正在等待服务结果", action.label()),
            false,
            cx,
        );
        self.poll(cx);
        cx.spawn(async move |this, cx| {
            let result = request.await;
            let _ = this.update(cx, |this, cx| {
                this.service.pending.remove(&key);
                match result {
                    Ok(Response::Job(job)) => {
                        let phase = job.progress.phase;
                        let tip = match phase {
                            Phase::Unknown => "结果未知，请先同步已选，勿重复提交",
                            Phase::Succeeded => "成功，请同步已选确认",
                            _ => &phase.to_string(),
                        };
                        this.inform(
                            format!(
                                "教学班 {id} · {}{tip}  {}",
                                action.label(),
                                job.progress.last_result
                            ),
                            matches!(phase, Phase::Failed | Phase::Unknown),
                            cx,
                        );
                        this.service.completed.push_front(job);
                        this.service.completed.truncate(100);
                    }
                    Ok(_) => this.inform("响应异常，请检查任务和已选记录", true, cx),
                    Err(e) => this.inform(
                        format!("教学班 {id} · {e:#} · 请核对任务和已选记录"),
                        true,
                        cx,
                    ),
                }
                this.poll(cx);
            });
        })
        .detach();
    }

    pub(super) fn cancel(&mut self, id: u64, cx: &mut Context<Self>) {
        let request = self.client.send(Command::Cancel { id });
        cx.spawn(async move |this, cx| {
            let result = request.await;
            let _ = this.update(cx, |this, cx| {
                match result {
                    Ok(Response::Job(_)) => {
                        this.inform(format!("已请求停止任务 #{id} 的等待"), false, cx)
                    }
                    Ok(_) => this.inform("取消请求返回异常", true, cx),
                    Err(err) => this.inform(format!("取消失败 · {err:#}"), true, cx),
                }
                this.poll(cx);
            });
        })
        .detach();
    }
}

fn load_local(profile: Option<String>) -> (Rounds, Catalog) {
    let rounds = Rounds::read();
    let data = profile
        .filter(|s| !s.is_empty())
        .or_else(|| rounds.cached.first().cloned())
        .or_else(|| rounds.channels.first().map(|c| c.profile_id.clone()))
        .map(Catalog::read)
        .unwrap_or_default();
    (rounds, data)
}

fn mirror_local_cache(
    channels: Vec<course_election_core::model::ChannelEntry>,
    catalog: Option<CatalogSnapshot>,
) {
    if !channels.is_empty() {
        let _ = cache::save_channel_cache(&ChannelCache {
            fetched_at: now_fixed(),
            source_url: String::new(),
            channels,
        });
    }
    let Some(snap) = catalog else { return };
    if let Some(mapping) = snap.mapping {
        let _ = cache::save_mapping_cache(&snap.profile, &mapping);
    }
    if let Some(counts) = snap.counts {
        let _ = cache::save_count_snapshot(&snap.profile, &counts);
    }
    if let Some(selected) = snap.selected {
        let _ = cache::save_selected_snapshot(&selected);
    }
}
