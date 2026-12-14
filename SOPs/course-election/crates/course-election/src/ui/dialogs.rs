use super::{Desk, style::*};
use crate::{catalog::DAYS, client::schedule_path, plan::Action, semester};
use course_election_core::protocol::{IntentView, Maintenance};
use gpui::{Context, Div, Entity, Window, div, prelude::*, px, relative, rgb, rgba};
use gpui_widgets::TextInput;

pub(super) enum Dialog {
    Service,
    Rounds(Entity<TextInput>),
    Day,
    Week(usize),
    Plan(Plan),
    Confirm(Maintenance),
    Cancel(IntentView),
    Export {
        term: Entity<TextInput>,
        path: Entity<TextInput>,
    },
    Message(String),
}

pub(super) struct Plan {
    profile: String,
    id: i64,
    action: Action,
    at: Entity<TextInput>,
    attempts: Entity<TextInput>,
    interval: Entity<TextInput>,
    timeout: Entity<TextInput>,
    dry_run: bool,
}

fn input(initial: &str, hint: &'static str, cx: &mut Context<Desk>) -> Entity<TextInput> {
    cx.new(|cx| {
        let mut input = TextInput::new(cx)
            .bare(true)
            .font_size(15.)
            .placeholder(hint);
        input.set_text_silent(initial.to_owned(), cx);
        input
    })
}

fn form_field(title: &'static str, text: &Entity<TextInput>) -> Div {
    col()
        .gap(px(6.))
        .flex_1()
        .min_w_0()
        .child(bold(title, 14., INK))
        .child(field(text).flex_none())
}

impl Desk {
    pub(super) fn open_rounds(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let id = input("", "手动输入轮次 ID", cx);
        self.show(Dialog::Rounds(id), window, cx);
    }

    pub(super) fn open_plan(
        &mut self,
        action: Action,
        id: i64,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) {
        let plan = Plan {
            profile: self.browser.catalog.profile.clone(),
            id,
            action,
            at: input("", "留空立即提交，或填写 14:30:00", cx),
            attempts: input("1", "尝试次数", cx),
            interval: input("500ms", "500ms", cx),
            timeout: input("30m", "30m", cx),
            dry_run: true,
        };
        self.show(Dialog::Plan(plan), window, cx);
    }

    pub(super) fn open_export(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let default = semester::resolve_semester_id(None);
        let term = input(default.as_deref().unwrap_or(""), "数字学期 ID", cx);
        let path = input("", "默认保存为 class-schedule-学期ID.html", cx);
        self.show(Dialog::Export { term, path }, window, cx);
        self.validation = default.err().map(|e| e.to_string());
    }

    pub(super) fn render_dialog(&self, dialog: &Dialog, cx: &Context<Self>) -> Div {
        let (title, body) = match dialog {
            Dialog::Service => ("选课服务", self.service_panel(cx)),
            Dialog::Rounds(id) => ("选课轮次", self.rounds_panel(id, cx)),
            Dialog::Day => ("上课日期", self.days_panel(cx)),
            Dialog::Week(last) => ("选择教学周", self.week_panel(*last, cx)),
            Dialog::Plan(plan) => (plan.action.label(), self.plan_panel(plan, cx)),
            Dialog::Confirm(op) => ("确认操作", self.confirm_panel(op, cx)),
            Dialog::Cancel(job) => ("停止等待", self.cancel_panel(job, cx)),
            Dialog::Export { term, path } => ("导出教务课表", self.export_panel(term, path, cx)),
            Dialog::Message(text) => {
                let text = text.clone();
                (
                    "详细信息",
                    col()
                        .gap(px(20.))
                        .child(label(text.clone(), 15., INK))
                        .child(action("copy-message", "复制内容", Tone::Outline).on_click(
                            cx.listener(move |this, _, window, cx| {
                                this.copy(&text, cx);
                                this.close(window, cx)
                            }),
                        )),
                )
            }
        };
        let width = if matches!(dialog, Dialog::Rounds(_)) {
            770.
        } else {
            544.
        };
        row()
            .absolute()
            .inset_0()
            .occlude()
            .justify_center()
            .bg(rgba(0x1719147a))
            .child(
                col()
                    .id("dialog")
                    .tab_group()
                    .track_focus(&self.overlay)
                    .w(px(width))
                    .max_h(relative(0.90))
                    .overflow_y_scroll()
                    .bg(rgb(PAPER))
                    .border_2()
                    .border_color(rgb(INK))
                    .child(
                        row()
                            .h(px(68.))
                            .px(px(26.))
                            .flex_none()
                            .justify_between()
                            .border_b_1()
                            .border_color(rgb(INK))
                            .child(
                                row()
                                    .gap(px(13.))
                                    .child(div().size(px(17.)).bg(rgb(BLUE)))
                                    .child(bold(title, 22., INK)),
                            )
                            .child(
                                button("close-dialog", Tone::Plain)
                                    .size(px(34.))
                                    .p_0()
                                    .child(icon(Icon::Close, 20.))
                                    .on_click(
                                        cx.listener(|this, _, window, cx| this.close(window, cx)),
                                    ),
                            ),
                    )
                    .child(
                        col()
                            .p(px(26.))
                            .flex_none()
                            .gap(px(14.))
                            .child(body)
                            .when_some(self.validation.as_ref(), |content, err| {
                                content.child(bold(err.clone(), 14., RED))
                            }),
                    ),
            )
    }

    fn days_panel(&self, cx: &Context<Self>) -> Div {
        row().flex_wrap().gap(px(10.)).children(
            std::iter::once("全部日期")
                .chain(DAYS)
                .enumerate()
                .map(|(i, title)| {
                    let day = (i > 0).then_some(i as i64);
                    let tone = if self.browser.day == day {
                        Tone::Ink
                    } else {
                        Tone::Outline
                    };
                    action(("day", i), title, tone)
                        .w(px(110.))
                        .on_click(cx.listener(move |this, _, window, cx| {
                            this.browser.day = day;
                            this.browser.filter(None);
                            this.close(window, cx);
                        }))
                }),
        )
    }

    fn plan_panel(&self, plan: &Plan, cx: &Context<Self>) -> Div {
        let lesson = self.browser.catalog.find(plan.id);
        let name = lesson.map_or("本地目录中无此教学班", |l| l.name.as_str());
        let available = self.service.ready(&plan.profile) && self.service.busy.is_none();
        let mut body = col().gap(px(16.)).child(
            col()
                .gap(px(4.))
                .child(bold(name.to_owned(), 19., INK))
                .child(label(
                    format!(
                        "轮次 {}   /   教学班 ID {}   /   {}",
                        plan.profile,
                        plan.id,
                        lesson.map_or("教师待定", |l| &l.teachers)
                    ),
                    14.,
                    MUTED,
                )),
        );
        if plan.action != Action::Drop
            && let Some(lesson) = lesson
        {
            let count = self.browser.catalog.conflicts(lesson).len();
            if count > 0 {
                body = body.child(bold(
                    format!("与 {count} 个已选教学班时间冲突，请核对上课安排。"),
                    14.,
                    RED,
                ));
            }
        }
        if plan.action == Action::Watch {
            body = body
                .child(form_field("最长监控时间 · 0s 表示不限时", &plan.timeout))
                .child(
                    button("dry-run", Tone::Plain)
                        .justify_start()
                        .px_0()
                        .child(
                            row()
                                .size(px(20.))
                                .justify_center()
                                .border_1()
                                .border_color(rgb(INK))
                                .when(plan.dry_run, |b| {
                                    b.bg(rgb(BLUE))
                                        .text_color(rgb(WHITE))
                                        .child(icon(Icon::Check, 16.))
                                }),
                        )
                        .child("仅观察，不提交选课")
                        .on_click(cx.listener(|this, _, _, cx| {
                            if let Some(Dialog::Plan(plan)) = &mut this.dialog {
                                plan.dry_run = !plan.dry_run;
                            }
                            cx.notify();
                        })),
                );
        } else {
            body = body
                .child(form_field("提交时间 · 北京时间", &plan.at))
                .child(label(
                    "跨天请用带时区的完整时间，如 2027-03-01T09:00:00+08:00",
                    13.,
                    MUTED,
                ))
                .child(
                    row()
                        .gap(px(16.))
                        .child(form_field("最多尝试次数", &plan.attempts))
                        .child(form_field("重试间隔", &plan.interval)),
                );
        }
        let (description, cta, tone) = match plan.action {
            Action::Select => (
                "提交后将尝试选入该教学班，不等待空位。",
                "确认选课",
                Tone::Primary,
            ),
            Action::Drop => (
                "将向教务系统提交退课，释放的名额可能无法恢复。",
                "确认退课",
                Tone::Danger,
            ),
            Action::Watch if plan.dry_run => (
                "发现空位会记录在任务中，持续观察到超时或手动停止。",
                "开始观察",
                Tone::Ink,
            ),
            Action::Watch => (
                "发现空位将自动提交选课，关闭窗口后任务仍会继续。",
                "监控并自动选课",
                Tone::Primary,
            ),
        };
        body.child(label(
            description,
            14.,
            if plan.action == Action::Drop {
                RED
            } else {
                MUTED
            },
        ))
        .when(!available, |b| {
            b.child(bold("服务或轮次已变化，请重新核对。", 14., RED))
        })
        .child(
            action(
                "commit-plan",
                cta,
                if available { tone } else { Tone::Disabled },
            )
            .h(px(46.))
            .when(available, |b| {
                b.on_click(cx.listener(|this, _, window, cx| this.commit_plan(window, cx)))
            }),
        )
    }

    fn commit_plan(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let Some(Dialog::Plan(plan)) = &self.dialog else {
            return;
        };
        if !self.service.ready(&plan.profile) || self.service.busy.is_some() {
            return;
        }
        match plan.action.trigger(
            plan.at.read(cx).text(),
            plan.attempts.read(cx).text(),
            plan.interval.read(cx).text(),
            plan.timeout.read(cx).text(),
            plan.dry_run,
        ) {
            Ok(trigger) => {
                self.submit(plan.profile.clone(), plan.id, plan.action, trigger, cx);
                self.close(window, cx);
            }
            Err(err) => {
                self.validation = Some(err.to_string());
                cx.notify()
            }
        }
    }

    fn cancel_panel(&self, job: &IntentView, cx: &Context<Self>) -> Div {
        let id = job.id;
        if !self.service.jobs.iter().any(|active| {
            active.id == id && active.profile == job.profile && active.spec == job.spec
        }) {
            return col().child(label(
                "该任务已结束或服务已断开，请重新核对任务列表。",
                15.,
                MUTED,
            ));
        }
        col()
            .gap(px(18.))
            .child(bold(
                format!("停止任务 #{id} · 教学班 {} 的等待？", job.spec.lesson),
                18.,
                INK,
            ))
            .child(label(
                "已经交给教务系统的请求仍会完成。停止等待不会退掉已选课程。",
                15.,
                MUTED,
            ))
            .child(
                action("cancel-job", "确认停止等待", Tone::Danger).on_click(cx.listener(
                    move |this, _, window, cx| {
                        this.cancel(id, cx);
                        this.close(window, cx)
                    },
                )),
            )
    }

    fn export_panel(
        &self,
        term: &Entity<TextInput>,
        path: &Entity<TextInput>,
        cx: &Context<Self>,
    ) -> Div {
        let available =
            self.service.online() && !self.service.lost_login() && self.service.busy.is_none();
        col()
            .gap(px(16.))
            .child(label(
                "使用登录会话获取教务系统的原始 HTML 课表，学期 ID 与选课轮次相互独立。",
                15.,
                MUTED,
            ))
            .child(form_field("学期 ID", term))
            .child(
                row()
                    .items_end()
                    .gap(px(10.))
                    .child(form_field("保存路径 · 相对路径从数据目录起算", path))
                    .child(
                        action("choose-path", "浏览…", Tone::Outline)
                            .h(px(40.))
                            .on_click(cx.listener(|this, _, _, cx| this.pick_export_path(cx))),
                    ),
            )
            .child(label(
                "省略扩展名时使用 .html，不会覆盖已有文件。",
                13.,
                MUTED,
            ))
            .when(!available, |p| {
                p.child(bold("请检查服务与登录状态，等待其他操作完成。", 14., RED))
            })
            .child(
                action(
                    "export-go",
                    "获取并保存课表",
                    if available {
                        Tone::Primary
                    } else {
                        Tone::Disabled
                    },
                )
                .when(available, |b| {
                    b.on_click(cx.listener(|this, _, window, cx| this.commit_export(window, cx)))
                }),
            )
    }

    fn pick_export_path(&mut self, cx: &mut Context<Self>) {
        let Some(Dialog::Export { term, path }) = &self.dialog else {
            return;
        };
        let Ok(directory) = std::env::current_dir() else {
            return;
        };
        let name = format!("class-schedule-{}.html", term.read(cx).text().trim());
        let choose = cx.prompt_for_new_path(&directory, Some(&name));
        let field = path.clone();
        cx.spawn(async move |this, cx| {
            let choice = choose.await;
            let _ = this.update(cx, |this, cx| {
                let Some(Dialog::Export { path, .. }) = &this.dialog else {
                    return;
                };
                if *path != field {
                    return;
                }
                match choice {
                    Ok(Ok(Some(selected))) => {
                        field.update(cx, |input, cx| {
                            input.set_text_silent(selected.display().to_string(), cx)
                        });
                        this.validation = None;
                    }
                    Ok(Ok(None)) => return,
                    _ => this.validation = Some("无法打开系统文件对话框，请手动填写路径。".into()),
                }
                cx.notify();
            });
        })
        .detach();
    }

    fn commit_export(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let Some(Dialog::Export { term, path }) = &self.dialog else {
            return;
        };
        let result =
            semester::resolve_semester_id(Some(term.read(cx).text())).and_then(|semester| {
                let output = schedule_path(&semester, path.read(cx).text())?;
                Ok((semester, output))
            });
        match result {
            Ok((semester, output)) => {
                self.export(semester, output, cx);
                self.close(window, cx);
            }
            Err(e) => {
                self.validation = Some(e.to_string());
                cx.notify();
            }
        }
    }
}
