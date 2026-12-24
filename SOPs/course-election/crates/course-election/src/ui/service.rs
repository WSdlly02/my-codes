//! Asynchronous boundaries between GPUI, the local cache, and the remote/local daemon.
use super::{Desk, Rounds, dialogs::Dialog};
use crate::{client, plan::Action};
use course_election_core::protocol::{
    Command, Maintenance, Phase, PollSnapshot, Response, Spec, Trigger,
};
use gpui_kit::{Context, prelude::*};
use std::{path::PathBuf, time::Duration};

const MAX_LOGS: usize = 512;

impl Desk {
    /// Explicit profile switch, `Ctrl+R`, or offline startup load.
    pub(super) fn load_cache(&mut self, profile: Option<String>, cx: &mut Context<Self>) {
        self.browser.generation += 1;
        self.browser.loading = true;
        let generation = self.browser.generation;

        let target = profile.clone().filter(|s| !s.is_empty());
        let remote = self.service.online().then_some(target).flatten().map(|id| {
            let client = self.client.clone();
            let catalog = &self.browser.catalog;
            let (mapping, counts, selected) = if id == catalog.profile {
                (
                    catalog.updated,
                    catalog.counts_at_ms(),
                    catalog.selected_at_ms(),
                )
            } else {
                Default::default()
            };
            async move { client.catalog(id, mapping, counts, selected).await }
        });
        let this = cx.weak_entity();
        self.window
            .spawn(async move |cx| {
                let mut error = None;
                if let Some(remote) = remote {
                    match remote.await {
                        Ok(snap) => {
                            let _ = this.update_in(cx, |this, window, cx| {
                                if generation != this.browser.generation {
                                    return;
                                }
                                this.mirror.save_catalog(snap.clone());
                                let current = this.browser.current_id();
                                let old_profile = this.browser.catalog.profile.clone();
                                this.browser.catalog.apply_remote(snap);
                                this.finish_load(None, old_profile, current, window, cx);
                            });
                            return;
                        }
                        Err(e) => error = Some(format!("远程目录读取失败，显示离线缓存：{e:#}")),
                    }
                }
                let Ok(load) = this.update_in(cx, |this, _, _| this.mirror.load(profile)) else {
                    return;
                };
                let (rounds, mut data) = load.await;
                if let Some(message) = error {
                    data.errors.push(message);
                }
                let _ = this.update_in(cx, |this, window, cx| {
                    if generation != this.browser.generation {
                        return;
                    }
                    let current = this.browser.current_id();
                    let old_profile = std::mem::replace(&mut this.browser.catalog, data).profile;
                    this.finish_load(Some(rounds), old_profile, current, window, cx);
                });
            })
            .detach();
        cx.notify();
    }

    fn finish_load(
        &mut self,
        rounds: Option<Rounds>,
        old_profile: String,
        current: Option<i64>,
        window: &mut gpui_kit::Window,
        cx: &mut Context<Self>,
    ) {
        self.browser.loading = false;
        if let Some(rounds) = rounds {
            self.browser.rounds = rounds;
        }
        if old_profile != self.browser.catalog.profile {
            self.week = None;
            self.reset_filters(window, cx);
        } else {
            self.browser.filter(current);
        }
        cx.notify();
    }

    pub(super) fn reload(&mut self, cx: &mut Context<Self>) {
        if self.service.online() {
            self.sync_rounds(cx);
        }
        let current = (!self.browser.catalog.profile.is_empty())
            .then(|| self.browser.catalog.profile.clone());
        if current.is_some() || !self.service.online() {
            self.load_cache(current, cx);
        }
        self.poll(cx);
    }

    fn sync_rounds(&mut self, cx: &mut Context<Self>) {
        if self.browser.syncing_rounds {
            return;
        }
        self.browser.syncing_rounds = true;
        let client = self.client.clone();
        cx.spawn(async move |this, cx| {
            let result = client.rounds().await;
            let _ = this.update(cx, |this, cx| {
                this.browser.syncing_rounds = false;
                if let Ok(snapshot) = result {
                    this.mirror.save_rounds(snapshot.clone());
                    this.browser.rounds = Rounds::from_snapshot(snapshot);
                    cx.notify();
                }
            });
        })
        .detach();
    }

    /// Silent level-triggered delta sync for the currently viewed profile (no button flicker).
    fn sync_catalog(&mut self, profile: String, cx: &mut Context<Self>) {
        self.browser.syncing_catalog = true;
        let generation = self.browser.generation;
        let client = self.client.clone();
        let catalog = &self.browser.catalog;
        let mapping = catalog.updated;
        let counts = catalog.counts_at_ms();
        let selected = catalog.selected_at_ms();
        cx.spawn(async move |this, cx| {
            let result = client.catalog(profile, mapping, counts, selected).await;
            let _ = this.update(cx, |this, cx| {
                this.browser.syncing_catalog = false;
                let Ok(snap) = result else {
                    return;
                };
                let browser = &mut this.browser;
                if generation != browser.generation || browser.catalog.profile != snap.profile {
                    return;
                }
                let current = browser.current_id();
                let refilter = browser.filter == super::Filter::Available
                    || snap.mapping_at_ms != browser.catalog.updated
                    || snap.selected_at_ms != browser.catalog.selected_at_ms();
                this.mirror.save_catalog(snap.clone());
                browser.catalog.apply_remote(snap);
                if refilter {
                    browser.filter(current);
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
        let since_instance = self.service.instance_id.unwrap_or(0);
        let since_log = self.service.latest_log;
        let view_profile = (!self.browser.catalog.profile.is_empty())
            .then(|| self.browser.catalog.profile.clone());
        cx.spawn(async move |this, cx| {
            let result = client.poll(since_instance, since_log, view_profile).await;
            let _ = this.update(cx, |this, cx| {
                this.service.polling = false;
                if std::mem::take(&mut this.service.poll_again) {
                    this.poll(cx);
                    return;
                }
                match result {
                    Ok(snapshot) => this.reconcile(snapshot, cx),
                    Err(err) => {
                        let reason = format!("{err:#}");
                        if this.service.disconnected.as_ref() == Some(&reason) {
                            return;
                        }
                        this.service.instance_id = None;
                        this.service.disconnected = Some(reason);
                        this.service.status = None;
                        this.service.jobs.clear();
                        this.service.logs.clear();
                        this.service.latest_log = 0;
                        cx.notify();
                    }
                }
            });
        })
        .detach();
    }

    /// Level-triggered Blackboard reconciliation: align local view with daemon snapshot & versions.
    fn reconcile(&mut self, snapshot: PollSnapshot, cx: &mut Context<Self>) {
        let PollSnapshot {
            instance_id,
            status,
            jobs,
            logs,
            logs_reset,
            latest_log,
            versions,
        } = snapshot;

        let changed = self.service.instance_id != Some(instance_id)
            || self.service.disconnected.is_some()
            || self.service.status.as_ref() != Some(&status)
            || self.service.jobs != jobs
            || logs_reset
            || !logs.is_empty()
            || self.service.latest_log != latest_log;

        self.service.instance_id = Some(instance_id);
        self.service.disconnected = None;
        self.service.status = Some(status);
        self.service.jobs = jobs;
        if logs_reset {
            self.service.logs = logs;
        } else if !logs.is_empty() {
            self.service.logs.extend(logs);
            if self.service.logs.len() > MAX_LOGS {
                let drop = self.service.logs.len() - MAX_LOGS;
                self.service.logs.drain(..drop);
            }
        }
        self.service.latest_log = latest_log;

        let rounds_stale = self.browser.rounds.channels_at_ms != versions.channels_at_ms
            || self.browser.rounds.cached != versions.cached_profiles;
        if rounds_stale {
            self.sync_rounds(cx);
        }

        if let Some(target) = versions.view_profile {
            let same_profile = self.browser.catalog.profile == target;
            let catalog_stale = !same_profile
                || self.browser.catalog.updated != versions.mapping_at_ms
                || self.browser.catalog.counts_at_ms() != versions.counts_at_ms
                || self.browser.catalog.selected_at_ms() != versions.selected_at_ms;
            if catalog_stale && !self.browser.loading && !self.browser.syncing_catalog {
                if same_profile {
                    self.sync_catalog(target, cx);
                } else {
                    self.load_cache(Some(target), cx);
                }
            }
        }

        if changed || matches!(self.dialog, Some(Dialog::Service)) {
            cx.notify();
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
        let mut switch_to = None;
        let text = match response {
            Response::LoggedIn => "登录成功，请打开轮次列表并同步轮次".into(),
            Response::LoggedOut => "已退出登录，仍可浏览本地缓存".into(),
            Response::Profiles(channels) => format!("已同步 {} 个选课轮次", channels.len()),
            Response::ProfileInUse { profile: id } => {
                let msg = format!("已进入轮次 {id}，可同步课程和已选记录");
                switch_to = Some(id);
                msg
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
        if let Some(profile) = switch_to {
            self.load_cache(Some(profile), cx);
        }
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
