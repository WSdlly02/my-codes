use super::{Desk, Filter, dialogs::Dialog, style::*};
use crate::catalog::{DAYS, day_time};
use course_election_core::protocol::Maintenance;
use gpui::{Context, Div, Focusable, Stateful, div, prelude::*, px, rgb, uniform_list};
use gpui_widgets::Scrollbar;

impl Desk {
    pub(super) fn courses(&self, compact: bool, cx: &Context<Self>) -> Div {
        let browser = &self.browser;
        let scroll = browser.scroll.0.borrow().base_handle.clone();
        let mut left = col()
            .flex_1()
            .min_w_0()
            .h_full()
            .pt(px(22.))
            .px(px(if compact { 20. } else { 32. }))
            .child(self.round_bar(browser.filter == Filter::Selected, cx))
            .child(self.search_bar(cx))
            .child(self.filter_bar(cx))
            .child(table_header(compact));
        if browser.visible.is_empty() {
            left = left.child(self.no_matches(cx));
        } else {
            left = left.child(
                row()
                    .flex_1()
                    .min_h_0()
                    .child(
                        uniform_list(
                            "course-list",
                            browser.visible.len(),
                            cx.processor(move |this, range: std::ops::Range<usize>, _, cx| {
                                range
                                    .map(|index| this.course_row(index, compact, cx))
                                    .collect()
                            }),
                        )
                        .track_scroll(&browser.scroll)
                        .flex_1()
                        .h_full(),
                    )
                    .child(Scrollbar::vertical("course-scroll", scroll).thumb_color(rgb(MUTED))),
            );
        }

        row()
            .size_full()
            .child(left)
            .child(self.inspector(compact, cx))
    }

    pub(super) fn round_bar(&self, selected: bool, cx: &Context<Self>) -> Div {
        let browser = &self.browser;
        let id = &browser.catalog.profile;
        let title = if id.is_empty() {
            "选择选课轮次".into()
        } else {
            display(browser.rounds.name(id))
        };
        let active = self.service.profile() == Some(id.as_str())
            && self.service.online()
            && !self.service.lost_login();
        let show_sync = active && self.service.busy.is_none();
        row()
            .flex_none()
            .gap(px(16.))
            .child(
                row()
                    .id("rounds")
                    .min_w_0()
                    .flex_1()
                    .h(px(40.))
                    .gap(px(12.))
                    .focusable()
                    .tab_stop(true)
                    .cursor_pointer()
                    .hover(|s| s.bg(rgb(TINT)))
                    .focus_visible(|s| s.bg(rgb(SKY)))
                    .child(
                        bold(
                            if id.is_empty() {
                                "轮次".to_owned()
                            } else {
                                format!("# {id}")
                            },
                            14.,
                            INK,
                        )
                        .bg(rgb(YELLOW))
                        .px(px(9.))
                        .py(px(4.))
                        .flex_none(),
                    )
                    .child(bold(title, 18., INK).min_w_0().truncate())
                    .child(icon(Icon::Down, 18.))
                    .on_click(cx.listener(|this, _, window, cx| this.open_rounds(window, cx))),
            )
            .when(active, |bar| {
                bar.child(
                    button(
                        "sync",
                        if show_sync {
                            Tone::Outline
                        } else {
                            Tone::Disabled
                        },
                    )
                    .child(icon(Icon::Refresh, 16.))
                    .child(if selected {
                        "同步已选"
                    } else {
                        "同步课程"
                    })
                    .when(show_sync, |b| {
                        b.on_click(cx.listener(move |this, _, _, cx| {
                            let operation = if selected {
                                Maintenance::SyncSelected
                            } else {
                                Maintenance::SyncCourses
                            };
                            this.maintain(operation, cx)
                        }))
                    }),
                )
            })
            .when(!active && !id.is_empty(), |bar| {
                bar.child(label("本地缓存", 13., MUTED))
            })
    }

    fn search_bar(&self, cx: &Context<Self>) -> Div {
        row()
            .h(px(48.))
            .flex_none()
            .mt(px(18.))
            .px(px(14.))
            .gap(px(12.))
            .bg(rgb(WHITE))
            .border_1()
            .border_color(rgb(INK))
            .child(icon(Icon::Search, 21.))
            .child(Editor(self.search.clone()))
            .when(self.browser.query.is_empty(), |bar| {
                bar.child(
                    mono("Ctrl F", 12., MUTED)
                        .border_1()
                        .border_color(rgb(LINE))
                        .px(px(6.))
                        .py(px(2.)),
                )
            })
            .when(!self.browser.query.is_empty(), |bar| {
                bar.child(
                    button("clear-search", Tone::Plain)
                        .size(px(28.))
                        .p_0()
                        .child(icon(Icon::Close, 16.))
                        .on_click(cx.listener(|this, _, window, cx| {
                            this.search
                                .update(cx, |text, cx| text.set_text_silent("", cx));
                            this.browser.query.clear();
                            this.browser.filter(None);
                            this.search.focus_handle(cx).focus(window, cx);
                            cx.notify();
                        })),
                )
            })
    }

    fn filter_bar(&self, cx: &Context<Self>) -> Div {
        let browser = &self.browser;
        let filters = [
            (Filter::All, "全部"),
            (Filter::Available, "有余量"),
            (Filter::Selected, "已选"),
        ];
        row()
            .flex_none()
            .py(px(16.))
            .gap(px(12.))
            .child(
                row().children(filters.iter().enumerate().map(|(i, &(filter, title))| {
                    let tone = if browser.filter == filter {
                        Tone::Ink
                    } else {
                        Tone::Plain
                    };
                    action(("filter", i), title, tone)
                        .h(px(32.))
                        .px(px(16.))
                        .on_click(cx.listener(move |this, _, _, cx| {
                            this.browser.filter = filter;
                            this.browser.filter(None);
                            cx.notify();
                        }))
                })),
            )
            .child(div().w(px(1.)).h(px(20.)).bg(rgb(LINE)))
            .child(
                button("week-day", Tone::Plain)
                    .h(px(32.))
                    .px(px(8.))
                    .child(browser.day.map_or("全部日期", |day| DAYS[day as usize - 1]))
                    .child(icon(Icon::Down, 15.))
                    .on_click(
                        cx.listener(|this, _, window, cx| this.show(Dialog::Day, window, cx)),
                    ),
            )
            .child(div().flex_1())
            .child(label(
                format!("{} 个教学班", browser.visible.len()),
                13.,
                MUTED,
            ))
    }

    fn course_row(&self, index: usize, compact: bool, cx: &Context<Self>) -> Stateful<Div> {
        let data = &self.browser.catalog;
        let lesson = &data.lessons[self.browser.visible[index]];
        let current = index == self.browser.cursor;
        let (fg, sub) = if current {
            (WHITE, 0xdce5ff)
        } else {
            (INK, MUTED)
        };
        let count = data.count(lesson.id);
        let seats = count.map(|c| c.vacancies());
        let color = match seats {
            Some(0) if current => YELLOW,
            Some(0) => MUTED,
            Some(_) if !current => BLUE,
            _ => fg,
        };
        let when = lesson
            .arrange_info
            .first()
            .map(day_time)
            .unwrap_or_else(|| "时间待定".into());
        let mapped = data.has_details(lesson.id);
        let details = if lesson.no.is_empty() {
            format!("ID {}", lesson.id)
        } else {
            lesson.no.clone()
        };
        let credits = if mapped {
            lesson.credits.to_string()
        } else {
            "—".into()
        };
        let selected = data.is_selected(lesson.id);
        row()
            .id(("course", index))
            .h(px(72.))
            .w_full()
            .px(px(14.))
            .gap(px(10.))
            .cursor_pointer()
            .border_b_1()
            .border_color(rgb(if current { BLUE } else { LINE }))
            .bg(rgb(if current { BLUE } else { PAPER }))
            .when(!current, |r| r.hover(|s| s.bg(rgb(TINT))))
            .child(
                col()
                    .gap(px(3.))
                    .flex_1()
                    .min_w_0()
                    .child(
                        row()
                            .gap(px(7.))
                            .child(bold(display(&lesson.name), 16., fg).min_w_0().truncate())
                            .when(selected, |r| {
                                r.child(
                                    bold("已选", 11., INK)
                                        .bg(rgb(YELLOW))
                                        .px(px(5.))
                                        .flex_none(),
                                )
                            }),
                    )
                    .child(if mapped {
                        row()
                            .gap(px(10.))
                            .child(mono(details, 12., sub).truncate())
                            .child(label(display(&lesson.teachers), 13., sub).truncate())
                    } else {
                        label("缺少课程资料", 13., sub)
                    }),
            )
            .child(
                col()
                    .w(time_width(compact))
                    .gap(px(3.))
                    .child(label(when, 14., fg).truncate())
                    .when(mapped, |c| {
                        let location = match lesson.arrange_info.len() {
                            0 => display(&lesson.campus_name),
                            1 => display(&lesson.arrange_info[0].rooms),
                            n => format!("另有 {} 个时段", n - 1),
                        };
                        c.child(label(location, 13., sub).truncate())
                    }),
            )
            .child(mono(credits, 14., fg).w(px(48.)).text_center())
            .child(
                col()
                    .w(px(70.))
                    .items_end()
                    .gap(px(3.))
                    .child(bold(
                        seats.map_or("—".into(), |n| n.to_string()),
                        18.,
                        color,
                    ))
                    .child(label(
                        count.map_or("未同步".into(), |c| format!("共 {} 人", c.limit)),
                        12.,
                        sub,
                    )),
            )
            .on_click(cx.listener(move |this, _, window, cx| {
                this.browser.cursor = index;
                this.focus.focus(window, cx);
                cx.notify();
            }))
    }

    fn no_matches(&self, cx: &Context<Self>) -> Div {
        let data = &self.browser.catalog;
        let (title, description) = if self.browser.loading {
            ("正在读取课程…", "")
        } else if self.browser.manual_id().is_some() {
            (
                "本地目录中没有此教学班",
                "确认轮次和教学班 ID 后，可从右侧直接提交。",
            )
        } else if self.browser.filter == Filter::Selected && data.selected.is_none() {
            ("暂无已选记录", "点击「同步已选」获取本轮已选课程。")
        } else if data.lessons.is_empty() {
            (
                "尚未同步课程",
                "进入本轮次并同步课程，或输入 # 加教学班 ID 直接查找。",
            )
        } else if self.browser.filter == Filter::Available && data.counts.is_none() {
            ("暂无名额数据", "同步课程后可以筛选有余量的教学班。")
        } else {
            ("没有符合条件的教学班", "试试更短的关键词，或更换上课日期。")
        };
        col()
            .flex_1()
            .items_center()
            .justify_center()
            .gap(px(12.))
            .child(bold(title, 21., INK))
            .child(label(description, 14., MUTED).text_center())
            .when(
                !self.browser.query.is_empty()
                    || self.browser.day.is_some()
                    || self.browser.filter != Filter::All,
                |body| {
                    body.child(
                        action("reset", "清除筛选", Tone::Outline)
                            .on_click(cx.listener(|this, _, _, cx| this.reset_filters(cx))),
                    )
                },
            )
    }
}

fn time_width(compact: bool) -> gpui::Pixels {
    px(if compact { 110. } else { 154. })
}

fn table_header(compact: bool) -> Div {
    row()
        .h(px(37.))
        .flex_none()
        .pl(px(14.))
        .pr(px(22.))
        .gap(px(10.))
        .border_t_2()
        .border_b_1()
        .border_color(rgb(INK))
        .child(bold("课程 / 教师", 13., MUTED).flex_1())
        .child(bold("时间 / 地点", 13., MUTED).w(time_width(compact)))
        .child(bold("学分", 13., MUTED).w(px(48.)).text_center())
        .child(bold("余量", 13., MUTED).w(px(70.)).text_right())
}
