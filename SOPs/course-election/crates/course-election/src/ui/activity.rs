use super::{Desk, dialogs::Dialog, style::*};
use course_election_core::protocol::{IntentView, Phase, Trigger};
use gpui_kit::{Context, Div, div, prelude::*, px, rgb};
use std::time::Duration;

impl Desk {
    pub(super) fn tasks(&self, cx: &Context<Self>) -> Div {
        let service = &self.service;
        let count = service.jobs.len();
        let content = activity_header("任务中心", "关闭窗口后，选课服务会继续执行任务。");
        if count == 0 && service.completed.is_empty() {
            return content.child(empty_activity(
                if service.online() {
                    "暂无任务"
                } else {
                    "无法读取运行中的任务"
                },
                "在课程目录选择教学班，可立即提交、定时提交或监控空位。",
            ));
        }
        let rows = col()
            .when(count > 0 || !service.online(), |list| {
                list.child(section(if service.online() {
                    format!("进行中   {count}")
                } else {
                    "选课服务已断开".into()
                }))
            })
            .children(service.jobs.iter().map(|job| self.job_row(job, true, cx)))
            .when(!service.completed.is_empty(), |list| {
                list.child(section("本窗口的最近结果".into())).children(
                    service
                        .completed
                        .iter()
                        .map(|job| self.job_row(job, false, cx)),
                )
            });
        content.child(scroll("tasks", rows))
    }

    fn job_row(&self, job: &IntentView, active: bool, cx: &Context<Self>) -> Div {
        let lesson = &job.spec.lesson;
        let data = &self.browser.catalog;
        let name = lesson
            .parse()
            .ok()
            .and_then(|id| data.find(id))
            .filter(|_| data.profile == job.profile)
            .map_or_else(|| format!("教学班 {lesson}"), |l| display(&l.name));
        let (kind, details) = match job.spec.trigger {
            Trigger::Fire {
                select,
                at_ms,
                attempts,
                interval_ms,
            } => {
                let when = if at_ms.is_some() {
                    timestamp(at_ms)
                } else {
                    "立即".into()
                };
                (
                    if select { "选课" } else { "退课" },
                    format!("{when} · 最多 {attempts} 次 · 间隔 {interval_ms}ms"),
                )
            }
            Trigger::Watch {
                dry_run,
                timeout_ms,
            } => {
                let duration = if timeout_ms == 0 {
                    "不限时".into()
                } else {
                    humantime::format_duration(Duration::from_millis(timeout_ms)).to_string()
                };
                (
                    if dry_run { "仅观察" } else { "自动选课" },
                    format!("监控空位 · {duration}"),
                )
            }
        };
        let progress = &job.progress;
        let color = match progress.phase {
            Phase::Unknown | Phase::Failed => RED,
            Phase::Cancelled | Phase::Expired => MUTED,
            _ => BLUE,
        };
        let cancel = job.clone();
        row()
            .flex_none()
            .gap(px(16.))
            .py(px(18.))
            .border_b_1()
            .border_color(rgb(LINE))
            .child(mono(format!("#{:03}", job.id), 14., MUTED).w(px(64.)))
            .child(bold(kind, 15., INK).w(px(82.)))
            .child(
                col()
                    .flex_1()
                    .min_w_0()
                    .gap(px(4.))
                    .child(bold(name, 17., INK))
                    .child(label(
                        format!("轮次 {}  /  ID {lesson}  ·  {details}", job.profile),
                        13.,
                        MUTED,
                    ))
                    .when(!progress.last_result.is_empty(), |body| {
                        body.child(label(progress.last_result.clone(), 14., color))
                    })
                    .when(progress.phase == Phase::Unknown, |body| {
                        body.child(bold("请先同步已选记录，勿重复提交。", 14., RED))
                    }),
            )
            .child(
                col()
                    .w(px(104.))
                    .gap(px(4.))
                    .child(bold(progress.phase.to_string(), 16., color))
                    .child(label(format!("尝试 {} 次", progress.attempts), 13., MUTED)),
            )
            .child(
                div()
                    .w(px(100.))
                    .when(active && progress.phase == Phase::Waiting, |buttons| {
                        buttons.child(
                            action(("stop", job.id), "停止等待", Tone::Outline).on_click(
                                cx.listener(move |this, _, window, cx| {
                                    this.show(Dialog::Cancel(cancel.clone()), window, cx)
                                }),
                            ),
                        )
                    }),
            )
    }

    pub(super) fn logs(&self, cx: &Context<Self>) -> Div {
        let content = activity_header("运行日志", "选课服务的近期事件，最新记录在前。");
        if self.service.logs.is_empty() {
            return content.child(empty_activity(
                "暂无服务记录",
                "连接选课服务后，这里会显示会话、轮次和任务事件。",
            ));
        }
        let rows = col().children(self.service.logs.iter().rev().map(|e| {
            let text = format!("{}  {}", timestamp(Some(e.at_ms)), e.message);
            row()
                .flex_none()
                .gap(px(22.))
                .py(px(13.))
                .border_b_1()
                .border_color(rgb(LINE))
                .child(mono(format!("{:04}", e.sequence), 13., BLUE).w(px(58.)))
                .child(mono(timestamp(Some(e.at_ms)), 13., MUTED))
                .child(label(e.message.clone(), 15., INK).flex_1().min_w_0())
                .child(
                    button(("copy", e.sequence as usize), Tone::Plain)
                        .size(px(32.))
                        .p_0()
                        .child(icon(Icon::Copy, 16.))
                        .on_click(cx.listener(move |this, _, _, cx| this.copy(&text, cx))),
                )
        }));
        content.child(scroll("events", rows))
    }
}

fn activity_header(title: &'static str, hint: &'static str) -> Div {
    col().size_full().px(px(36.)).pt(px(28.)).child(
        row()
            .gap(px(24.))
            .flex_none()
            .pb(px(20.))
            .border_b_2()
            .border_color(rgb(INK))
            .child(bold(title, 28., INK))
            .child(label(hint, 14., MUTED)),
    )
}

fn section(title: String) -> Div {
    bold(title, 15., INK)
        .flex_none()
        .bg(rgb(TINT))
        .px(px(16.))
        .py(px(11.))
}

fn empty_activity(title: &'static str, description: &'static str) -> Div {
    col()
        .flex_1()
        .justify_center()
        .items_center()
        .gap(px(12.))
        .pb(px(32.))
        .child(div().w(px(310.)).h(px(113.)).mb(px(10.)).child(harbor()))
        .child(bold(title, 23., INK))
        .child(label(description, 15., MUTED))
}
