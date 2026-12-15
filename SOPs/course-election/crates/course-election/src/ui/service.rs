//! Asynchronous boundaries between GPUI, the local cache, and the daemon.
use super::{Catalog, Desk, Rounds, Snapshot, dialogs::Dialog};
use crate::{client, plan::Action};
use course_election_core::{
    cache,
    protocol::{Command, Maintenance, Phase, Response, Spec, Trigger},
};
use gpui_kit::{Context, prelude::*};
use std::{path::PathBuf, time::Duration};

impl Desk {
    pub(super) fn load_cache(&mut self, profile: Option<String>, cx: &mut Context<Self>) {
        self.browser.generation += 1;
        self.browser.loading = true;
        let generation = self.browser.generation;
        let load = cx.background_spawn(async move {
            let rounds = Rounds::read();
            let data = profile
                .filter(|s| !s.is_empty())
                .or_else(|| rounds.cached.first().cloned())
                .or_else(|| rounds.channels.first().map(|c| c.profile_id.clone()))
                .map(Catalog::read)
                .unwrap_or_default();
            (rounds, data)
        });
        let this = cx.weak_entity();
        self.window
            .spawn(async move |cx| {
                let (rounds, data) = load.await;
                let _ = this.update_in(cx, |this, window, cx| {
                    if generation != this.browser.generation {
                        return;
                    }
                    this.browser.loading = false;
                    let changed = this.browser.catalog.profile != data.profile;
                    let current = this.browser.current_id();
                    this.browser.rounds = rounds;
                    this.browser.catalog = data;
                    if changed {
                        this.week = None;
                        this.reset_filters(window, cx);
                    } else {
                        this.browser.filter(current);
                    }
                    cx.notify();
                });
            })
            .detach();
        cx.notify();
    }

    pub(super) fn reload(&mut self, cx: &mut Context<Self>) {
        self.load_cache(Some(self.browser.catalog.profile.clone()), cx);
        self.poll(cx);
    }

    // A watch publishes a new counts file without changing the course mapping.
    fn load_counts(&mut self, cx: &mut Context<Self>) {
        let profile = self.browser.catalog.profile.clone();
        let generation = self.browser.generation;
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
        cx.spawn(async move |this, cx| {
            let result = client.snapshot().await;
            let _ = this.update(cx, |this, cx| {
                this.service.polling = false;
                if std::mem::take(&mut this.service.poll_again) {
                    this.poll(cx);
                    return;
                }
                match result {
                    Ok(snapshot) => {
                        if this.service.status.as_ref() == Some(&snapshot.status)
                            && this.service.jobs == snapshot.jobs
                            && this.service.logs == snapshot.logs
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
                    }
                }
                cx.notify();
            });
        })
        .detach();
    }

    fn apply_snapshot(&mut self, snapshot: Snapshot, cx: &mut Context<Self>) {
        let Snapshot { status, jobs, logs } = snapshot;
        let initial = self.browser.catalog.profile.is_empty()
            || (self.service.status.is_none() && self.service.disconnected.is_none());
        let last_read = self.service.status.as_ref().and_then(|s| s.counts_at_ms);
        if let Some(profile) = &status.profile {
            if initial && self.browser.catalog.profile != *profile {
                self.load_cache(Some(profile.clone()), cx);
            } else if *profile == self.browser.catalog.profile
                && status.counts_at_ms != last_read
                && status.read_error.is_none()
            {
                self.load_counts(cx);
            }
        }
        self.service.disconnected = None;
        self.service.status = Some(status);
        self.service.jobs = jobs;
        self.service.logs = logs;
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
