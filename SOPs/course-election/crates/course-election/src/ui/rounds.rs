use super::{Desk, dialogs::Dialog, style::*};
use course_election_core::{
    protocol::{Maintenance, Status},
    time::{format_age, now_ms},
};
use gpui_kit::component::input::InputState;
use gpui_kit::{Context, Div, Entity, Window, prelude::*, px, rgb};

impl Desk {
    pub(super) fn service_panel(&self, cx: &Context<Self>) -> Div {
        let service = &self.service;
        let server = self.client.server();
        let directory = std::env::current_dir()
            .unwrap_or_default()
            .display()
            .to_string();
        let mut body = col()
            .gap(px(16.))
            .child(
                col()
                    .gap(px(4.))
                    .child(label("服务地址", 13., MUTED))
                    .child(label(server.to_owned(), 14., INK)),
            )
            .child(
                col()
                    .gap(px(4.))
                    .child(label("离线缓存", 13., MUTED))
                    .child(label(
                        self.mirror.files.root.display().to_string(),
                        14.,
                        INK,
                    )),
            )
            .child(
                col()
                    .gap(px(4.))
                    .child(label("课表导出目录", 13., MUTED))
                    .child(label(directory.clone(), 14., INK)),
            );
        if !service.online() {
            body = body.child(bold("正在离线浏览", 19., INK));
            let command = crate::client::local_listener(server).map(|listen| {
                let binary = std::env::current_exe()
                    .ok()
                    .map(|path| path.with_file_name("course-electiond"))
                    .filter(|path| path.is_file())
                    .map_or_else(
                        || "course-electiond".into(),
                        |path| shell_quote(&path.display().to_string()),
                    );
                format!(
                    "{binary} --listen {listen} --data-dir {}",
                    shell_quote(&directory)
                )
            });
            if let Some(command) = &command {
                body = body
                    .child(label(
                        "请启动本机选课服务。客户端会自动重连，凭据仅由服务端读取。",
                        15.,
                        MUTED,
                    ))
                    .child(mono(command.clone(), 13., INK).bg(rgb(TINT)).p(px(12.)));
            } else {
                body = body.child(label(
                    "请检查服务地址、网络连接及服务端运行状态。客户端会自动重连。",
                    15.,
                    MUTED,
                ));
            }
            return body
                .when_some(service.disconnected.as_ref(), |p, reason| {
                    p.child(label(reason.clone(), 13., MUTED))
                })
                .child(
                    row()
                        .gap(px(12.))
                        .when_some(command, |row, command| {
                            row.child(action("copy-start", "复制命令", Tone::Outline).on_click(
                                cx.listener(move |this, _, _, cx| this.copy(&command, cx)),
                            ))
                        })
                        .child(
                            action("reconnect", "重新连接", Tone::Primary)
                                .flex_1()
                                .on_click(cx.listener(|this, _, _, cx| this.poll(cx))),
                        ),
                );
        }
        let Some(status) = &service.status else {
            return body;
        };
        let logged = status.logged_in_at_ms.is_some();
        let profile = match &status.profile {
            None => "尚未进入".into(),
            Some(id) if status.context_ready => format!("{id}  ·  页面已就绪"),
            Some(id) => format!("{id}  ·  页面未就绪"),
        };
        body = body
            .child(
                col()
                    .gap(px(8.))
                    .border_y_1()
                    .border_color(rgb(LINE))
                    .py(px(14.))
                    .children(
                        [
                            ("最近登录", login_summary(status)),
                            ("当前轮次", profile),
                            (
                                "空位检查间隔",
                                format!("{} 秒", status.poll_ms as f64 / 1000.),
                            ),
                            ("最近检查", timestamp(status.counts_at_ms)),
                        ]
                        .into_iter()
                        .map(|(key, value)| {
                            row()
                                .justify_between()
                                .child(label(key, 14., MUTED))
                                .child(label(value, 14., INK))
                        }),
                    ),
            )
            .when_some(status.login_lost_at_ms, |p, lost| {
                let at = timestamp(Some(lost));
                p.child(bold(format!("{at} 发现登录失效，请重新登录。"), 15., RED))
            })
            .when_some(status.read_error.as_ref(), |p, err| {
                p.child(label(err.clone(), 14., RED))
            })
            .child(label(
                "登录由选课服务使用已配置的凭据完成。最近登录时间不代表会话仍然有效。",
                14.,
                MUTED,
            ));
        if let Some(op) = &service.busy {
            return body.child(label(format!("正在{op}…"), 15., BLUE));
        }
        body.child(
            row()
                .gap(px(12.))
                .child(
                    action(
                        "login",
                        if logged {
                            "重新登录"
                        } else {
                            "登录教务系统"
                        },
                        Tone::Primary,
                    )
                    .flex_1()
                    .on_click(cx.listener(|this, _, window, cx| {
                        if this.service.status.as_ref().is_some_and(|s| {
                            s.logged_in_at_ms.is_some() || s.profile.is_some() || s.intents > 0
                        }) {
                            this.show(Dialog::Confirm(Maintenance::Login {}), window, cx);
                        } else {
                            this.maintain(Maintenance::Login {}, cx);
                            this.close(window, cx);
                        }
                    })),
                )
                .child(
                    action("logout", "退出登录", Tone::Outline).on_click(cx.listener(
                        |this, _, window, cx| {
                            this.show(Dialog::Confirm(Maintenance::Logout), window, cx)
                        },
                    )),
                ),
        )
    }

    pub(super) fn confirm_panel(&self, op: &Maintenance, cx: &Context<Self>) -> Div {
        let title = match op {
            Maintenance::UseProfile { id } => {
                format!("进入轮次 {id} · {}", display(self.browser.rounds.name(id)))
            }
            Maintenance::Login {} => "重新登录教务系统".into(),
            _ => "退出教务系统".into(),
        };
        let hint = if matches!(op, Maintenance::UseProfile { .. }) {
            "切换服务轮次会结束旧轮次中等待的任务。只想查看本地课程时，请选择「浏览缓存」。"
        } else {
            "此操作会清除当前会话、退出轮次，并结束等待中的任务。已交出的请求仍会完成。"
        };
        let available = self.service.online() && self.service.busy.is_none();
        col()
            .gap(px(16.))
            .child(bold(title, 19., INK))
            .child(label(hint, 15., MUTED))
            .when(!self.service.jobs.is_empty(), |b| {
                b.child(bold(
                    format!("当前有 {} 个运行中的任务", self.service.jobs.len()),
                    15.,
                    RED,
                ))
            })
            .child(
                action(
                    "confirm-operation",
                    "确认继续",
                    if available {
                        Tone::Primary
                    } else {
                        Tone::Disabled
                    },
                )
                .when(available, |b| {
                    b.on_click(cx.listener(|this, _, window, cx| {
                        if let Some(Dialog::Confirm(op)) = this.dialog.take() {
                            this.maintain(op, cx);
                            this.close(window, cx);
                        }
                    }))
                }),
            )
    }

    pub(super) fn rounds_panel(&self, input: &Entity<InputState>, cx: &Context<Self>) -> Div {
        let rounds = &self.browser.rounds;
        let online =
            self.service.online() && !self.service.lost_login() && self.service.busy.is_none();
        let tone = if online {
            Tone::Primary
        } else {
            Tone::Disabled
        };
        col()
            .gap(px(16.))
            .child(
                row()
                    .gap(px(14.))
                    .child(label("浏览缓存不会切换服务正在使用的轮次。", 14., MUTED).flex_1())
                    .child(
                        button("sync-profiles", tone)
                            .child(icon(Icon::RefreshCw, 16.))
                            .child("同步轮次")
                            .when(online, |b| {
                                b.on_click(cx.listener(|this, _, _, cx| {
                                    this.maintain(Maintenance::SyncProfiles, cx)
                                }))
                            }),
                    ),
            )
            .when_some(self.service.busy.as_ref(), |p, op| {
                p.child(label(format!("正在{op}…"), 14., BLUE))
            })
            .when_some(self.notice.as_ref().filter(|n| n.error), |p, n| {
                p.child(label(n.text.clone(), 14., RED))
            })
            .when(!self.service.online() || self.service.needs_login(), |p| {
                p.child(
                    action("round-login", "查看服务与登录状态", Tone::Outline).on_click(
                        cx.listener(|this, _, window, cx| this.show(Dialog::Service, window, cx)),
                    ),
                )
            })
            .child(
                col()
                    .id("round-list")
                    .max_h(px(290.))
                    .overflow_y_scroll()
                    .border_y_1()
                    .border_color(rgb(INK))
                    .when(rounds.channels.is_empty(), |p| {
                        p.child(
                            label("暂无轮次，请登录后同步或输入已知的轮次 ID。", 15., MUTED)
                                .py(px(24.)),
                        )
                    })
                    .children(rounds.channels.iter().enumerate().map(|(i, c)| {
                        let id = c.profile_id.clone();
                        let browse = id.clone();
                        let active = self.service.ready(&id);
                        let cached = rounds.cached.contains(&id);
                        let state = if active {
                            "服务当前轮次".to_owned()
                        } else if c.opened {
                            "上次同步时已开放".to_owned()
                        } else if let Some(start) = c.begin_at {
                            format!("预计 {} 开放", timestamp(Some(start.timestamp_millis())))
                        } else {
                            String::new()
                        };
                        let details = [state.as_str(), &c.open_time, &c.notice]
                            .into_iter()
                            .map(str::trim)
                            .filter(|s| !s.is_empty() && *s != "&nbsp;")
                            .collect::<Vec<_>>()
                            .join("  ·  ");
                        row()
                            .gap(px(12.))
                            .flex_none()
                            .py(px(14.))
                            .px(px(6.))
                            .border_b_1()
                            .border_color(rgb(LINE))
                            .child(mono(id.clone(), 14., INK).px(px(6.)).bg(rgb(if active {
                                YELLOW
                            } else {
                                TINT
                            })))
                            .child(
                                col()
                                    .flex_1()
                                    .min_w_0()
                                    .gap(px(4.))
                                    .child(bold(display(&c.name), 15., INK))
                                    .when(!details.is_empty(), |t| {
                                        t.child(label(display(&details), 13., MUTED))
                                    }),
                            )
                            .when(cached, |r| {
                                r.child(action(("browse", i), "浏览缓存", Tone::Outline).on_click(
                                    cx.listener(move |this, _, window, cx| {
                                        this.load_cache(Some(browse.clone()), cx);
                                        this.close(window, cx);
                                    }),
                                ))
                            })
                            .child(
                                action(
                                    ("use-profile", i),
                                    if active { "查看" } else { "进入" },
                                    if active { Tone::Ink } else { tone },
                                )
                                .when(online || active, |b| {
                                    b.on_click(cx.listener(move |this, _, window, cx| {
                                        this.choose_round(id.clone(), window, cx)
                                    }))
                                }),
                            )
                    })),
            )
            .child(row().gap(px(12.)).child(field(input)).child(
                action("enter-id", "进入轮次", tone).when(online, |b| {
                    b.on_click(cx.listener(|this, _, window, cx| {
                        if let Some(Dialog::Rounds(input)) = &this.dialog {
                            let id = input.read(cx).value().trim().to_owned();
                            this.choose_round(id, window, cx);
                        }
                    }))
                }),
            ))
    }

    fn choose_round(&mut self, id: String, window: &mut Window, cx: &mut Context<Self>) {
        if id.is_empty() || !id.bytes().all(|b| b.is_ascii_digit()) {
            self.validation = Some("请填写数字轮次 ID".into());
            cx.notify();
        } else if self.service.ready(&id) {
            self.load_cache(Some(id), cx);
            self.close(window, cx);
        } else {
            self.show(Dialog::Confirm(Maintenance::UseProfile { id }), window, cx);
        }
    }
}

fn shell_quote(value: &str) -> String {
    format!("'{}'", value.replace('\'', r#"'"'"'"#))
}

fn login_summary(status: &Status) -> String {
    let Some(login) = status.logged_in_at_ms else {
        return "暂无记录".into();
    };
    let at = timestamp(Some(login));
    if let Some(lost) = status.login_lost_at_ms {
        format!(
            "{at}  ·  约 {} 后发现失效",
            format_age(lost.saturating_sub(login))
        )
    } else {
        format!("{at}  ·  {} 前", format_age(now_ms().saturating_sub(login)))
    }
}
