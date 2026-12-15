use super::{Desk, Page, dialogs::Dialog, style::*};
use crate::{
    catalog::{day_time, weeks},
    plan::Action,
};
use course_election_core::{model::Lesson, protocol::Maintenance};
use gpui_kit::{Context, Div, div, prelude::*, px, relative, rgb};

impl Desk {
    pub(super) fn inspector(&self, compact: bool, cx: &Context<Self>) -> Div {
        let data = &self.browser.catalog;
        let id = self
            .browser
            .current_id()
            .or_else(|| self.browser.manual_id());
        let side = col()
            .w(px(if compact { 344. } else { 398. }))
            .h_full()
            .flex_none()
            .border_l_2()
            .border_color(rgb(INK))
            .bg(rgb(WHITE))
            .child(
                div()
                    .flex_none()
                    .h(px(if compact { 114. } else { 144. }))
                    .w_full()
                    .overflow_hidden()
                    .child(harbor()),
            );
        let inset = if compact { 20. } else { 26. };
        let body = col().p(px(inset)).gap(px(14.)).flex_none();
        let content = match id {
            Some(id) => {
                let lesson = data.find(id);
                let title = lesson.map_or_else(|| format!("教学班 {id}"), |l| display(&l.name));
                let mut body = body
                    .child(
                        row()
                            .gap(px(8.))
                            .child(mono(format!("ID  {id}"), 13., MUTED))
                            .child(
                                button("copy-id", Tone::Plain)
                                    .size(px(24.))
                                    .p_0()
                                    .child(icon(Icon::Copy, 14.))
                                    .on_click(cx.listener(move |this, _, _, cx| {
                                        this.copy(&id.to_string(), cx)
                                    })),
                            )
                            .child(div().flex_1())
                            .when(data.is_selected(id), |bar| {
                                bar.child(bold("已选", 13., INK).px(px(8.)).bg(rgb(YELLOW)))
                            }),
                    )
                    .child(bold(title, 25., INK).line_height(px(34.)));
                if let Some(lesson) = lesson.filter(|_| data.has_details(id)) {
                    body = body
                        .child(
                            row()
                                .gap(px(9.))
                                .child(icon(Icon::User, 17.))
                                .child(label(display(&lesson.teachers), 15., INK).flex_1())
                                .child(bold(format!("{} 学分", lesson.credits), 14., INK)),
                        )
                        .child(self.capacity(id))
                        .child(self.meetings(lesson));
                } else if data.is_selected(id) {
                    body = body.child(label(
                        "已选记录中有这个教学班，课程目录中暂缺详情。请同步课程后核对时间和学分。",
                        15.,
                        MUTED,
                    ));
                } else {
                    body = body.child(label(
                        "本地目录中没有这个教学班。直接提交前，请核对轮次和教学班 ID。",
                        15.,
                        RED,
                    ));
                }
                body
            }
            None => body.child(bold("课程详情", 25., INK)).child(label(
                "选择左侧教学班，查看名额、上课安排与时间冲突。",
                15.,
                MUTED,
            )),
        };
        side.child(scroll(
            ("inspector", id.unwrap_or_default() as usize),
            content,
        ))
        .child(self.course_controls(id, cx))
    }

    fn capacity(&self, id: i64) -> Div {
        let Some(count) = self.browser.catalog.count(id) else {
            return label("尚无名额快照", 14., MUTED)
                .py(px(10.))
                .border_y_1()
                .border_color(rgb(LINE));
        };
        let left = count.vacancies();
        let ratio = (left as f32 / count.limit.max(1) as f32).clamp(0., 1.);
        col()
            .gap(px(7.))
            .py(px(12.))
            .border_y_1()
            .border_color(rgb(INK))
            .child(
                row()
                    .gap(px(8.))
                    .child(bold("剩余名额", 14., INK))
                    .child(bold(
                        left.to_string(),
                        23.,
                        if left > 0 { BLUE } else { RED },
                    ))
                    .child(div().flex_1())
                    .child(label(
                        format!("已选 {}  /  容量 {}", count.selected, count.limit),
                        13.,
                        MUTED,
                    )),
            )
            .child(
                div()
                    .bg(rgb(TINT))
                    .h(px(7.))
                    .w_full()
                    .child(div().bg(rgb(BLUE)).h_full().w(relative(ratio))),
            )
            .when(count.reserved > 0, |c| {
                c.child(label(
                    format!("另有 {} 个预留名额", count.reserved),
                    13.,
                    MUTED,
                ))
            })
    }

    fn meetings(&self, lesson: &Lesson) -> Div {
        let issues = self.browser.catalog.conflicts(lesson);
        let hours = if lesson.period > 0 {
            lesson.period.to_string()
        } else {
            String::new()
        };
        let meta = [
            ("课程序号", &lesson.no),
            ("课程号", &lesson.code),
            ("开课院系", &lesson.teach_depart_name),
            ("课程类型", &lesson.course_type_name),
            ("课程类别", &lesson.course_category_name),
            ("总学时", &hours),
            ("行政班", &lesson.admin_class),
            ("校区", &lesson.campus_name),
            ("考核方式", &lesson.exam_mode_name),
            ("备注", &lesson.remark),
        ];
        col()
            .gap(px(12.))
            .children(
                issues
                    .into_iter()
                    .map(|other| bold(format!("与已选「{}」时间冲突", other.name), 14., RED)),
            )
            .when(lesson.arrange_info.is_empty(), |c| {
                c.child(label("上课时间待定", 14., MUTED))
            })
            .children(lesson.arrange_info.iter().map(|a| {
                col()
                    .gap(px(4.))
                    .child(
                        row()
                            .gap(px(9.))
                            .child(icon(Icon::Clock, 16.))
                            .child(bold(day_time(a), 15., INK))
                            .child(
                                label(weeks(&a.week_state), 13., MUTED)
                                    .flex_1()
                                    .text_right(),
                            ),
                    )
                    .child(
                        row()
                            .gap(px(9.))
                            .text_color(rgb(MUTED))
                            .child(icon(Icon::MapPin, 16.))
                            .child(label(display(&a.rooms), 14., MUTED).flex_1()),
                    )
            }))
            .child(
                col()
                    .pt(px(11.))
                    .border_t_1()
                    .border_color(rgb(LINE))
                    .gap(px(7.))
                    .children(
                        meta.into_iter()
                            .filter(|(_, s)| !s.is_empty() && s.as_str() != "&nbsp;")
                            .map(|(k, v)| {
                                row()
                                    .items_start()
                                    .child(label(k, 13., MUTED).w(px(80.)))
                                    .child(label(display(v), 14., INK).flex_1())
                            }),
                    ),
            )
    }

    pub(super) fn connection_button(&self, cx: &Context<Self>) -> gpui_kit::Stateful<Div> {
        let profile = self.browser.catalog.profile.clone();
        let service = &self.service;
        let title = if !service.online() {
            "连接选课服务"
        } else if service.lost_login() {
            "重新登录"
        } else if service.needs_login() {
            "登录教务系统"
        } else if profile.is_empty() {
            "选择轮次"
        } else {
            "进入此轮次"
        };
        button("connect", Tone::Primary)
            .flex_1()
            .h(px(44.))
            .child(title)
            .child(icon(Icon::ArrowRight, 18.))
            .on_click(cx.listener(move |this, _, window, cx| {
                if !this.service.online() || this.service.needs_login() {
                    this.show(Dialog::Service, window, cx);
                } else if profile.is_empty() {
                    this.open_rounds(window, cx);
                } else {
                    this.show(
                        Dialog::Confirm(Maintenance::UseProfile {
                            id: profile.clone(),
                        }),
                        window,
                        cx,
                    );
                }
            }))
    }

    fn course_controls(&self, id: Option<i64>, cx: &Context<Self>) -> Div {
        let bar = row()
            .gap(px(9.))
            .flex_none()
            .border_t_1()
            .border_color(rgb(INK))
            .p(px(18.));
        let profile = &self.browser.catalog.profile;
        if self.service.busy.is_some() || self.browser.loading {
            return bar.child(
                action("busy", "正在更新…", Tone::Disabled)
                    .flex_1()
                    .h(px(44.)),
            );
        }
        if !self.service.ready(profile) {
            return bar.child(self.connection_button(cx));
        }
        let Some(id) = id else { return div() };
        if self.service.pending.contains(&(profile.clone(), id))
            || self
                .service
                .jobs
                .iter()
                .any(|j| j.profile == *profile && j.spec.lesson == id.to_string())
        {
            return bar.child(
                action("show-jobs", "查看进行中的任务", Tone::Ink)
                    .h(px(44.))
                    .flex_1()
                    .on_click(
                        cx.listener(|this, _, window, cx| this.navigate(Page::Tasks, window, cx)),
                    ),
            );
        }
        let selected = self.browser.catalog.is_selected(id);
        let submit =
            |kind| cx.listener(move |this, _, window, cx| this.open_plan(kind, id, window, cx));
        bar.when(!selected, |b| {
            b.child(
                button("select", Tone::Primary)
                    .flex_1()
                    .h(px(44.))
                    .child(icon(Icon::Plus, 17.))
                    .child("选课")
                    .on_click(submit(Action::Select)),
            )
            .child(
                button("watch", Tone::Outline)
                    .flex_1()
                    .h(px(44.))
                    .px(px(10.))
                    .child(icon(Icon::Eye, 17.))
                    .child("监控空位")
                    .on_click(submit(Action::Watch)),
            )
        })
        .when(selected, |b| {
            b.child(label("本地记录为已选", 14., MUTED).flex_1())
        })
        .child(
            action("drop", "退课", Tone::Plain)
                .text_color(rgb(RED))
                .h(px(44.))
                .px(px(12.))
                .on_click(submit(Action::Drop)),
        )
    }
}
