use super::{Desk, Page, dialogs::Dialog, style::*};
use crate::catalog::{DAYS, weeks};
use course_election_core::model::{ArrangeInfo, Lesson};
use gpui_kit::{Context, Div, div, prelude::*, px, rgb};
use std::collections::BTreeMap;

type Slot<'a> = (&'a Lesson, &'a ArrangeInfo);
type Week<'a> = BTreeMap<(i64, i64), [Vec<Slot<'a>>; 7]>;

fn scheduled(a: &ArrangeInfo) -> bool {
    (1..=7).contains(&a.week_day) && a.start_unit > 0 && a.end_unit >= a.start_unit
}

/// Group equal periods across days, retaining every overlapping or alternating class.
fn grid<'a>(courses: &[&'a Lesson], week: Option<usize>) -> Week<'a> {
    let mut rows = Week::new();
    for &lesson in courses {
        for a in &lesson.arrange_info {
            if scheduled(a) && week.is_none_or(|w| a.week_state.as_bytes().get(w) == Some(&b'1')) {
                let row = rows.entry((a.start_unit, a.end_unit)).or_default();
                row[a.week_day as usize - 1].push((lesson, a));
            }
        }
    }
    rows
}

impl Desk {
    pub(super) fn timetable(&self, compact: bool, cx: &Context<Self>) -> Div {
        let data = &self.browser.catalog;
        let courses = data.selected_lessons();
        let mut body = col()
            .size_full()
            .pt(px(22.))
            .px(px(if compact { 20. } else { 32. }))
            .child(
                row()
                    .gap(px(14.))
                    .flex_none()
                    .child(div().flex_1().min_w_0().child(self.round_bar(true, cx)))
                    .child(
                        button("export", Tone::Ink)
                            .child(icon(Icon::Download, 17.))
                            .child("导出教务课表")
                            .on_click(
                                cx.listener(|this, _, window, cx| this.open_export(window, cx)),
                            ),
                    ),
            );
        if courses.is_empty() {
            let title = if data.selected.is_some() {
                "本轮暂无已选课程"
            } else {
                "还没有本轮的已选记录"
            };
            return body.child(
                col()
                    .flex_1()
                    .items_center()
                    .justify_center()
                    .gap(px(14.))
                    .child(div().w(px(336.)).h(px(123.)).mb(px(12.)).child(harbor()))
                    .child(bold(title, 24., INK))
                    .child(label(
                        "同步已选课程以查看周课表。导出教务课表只需要登录和学期 ID。",
                        15.,
                        MUTED,
                    ))
                    .when(!self.service.ready(&data.profile), |p| {
                        p.child(
                            row()
                                .w(px(190.))
                                .mt(px(12.))
                                .child(self.connection_button(cx)),
                        )
                    }),
            );
        }
        let missing = courses.iter().filter(|l| !data.has_details(l.id)).count();
        let credits = if missing == 0 {
            let total: f64 = courses.iter().map(|l| l.credits).sum();
            format!("合计 {total} 学分")
        } else {
            format!("{missing} 门缺少课程资料，学分合计待核对")
        };
        let last = courses
            .iter()
            .flat_map(|l| &l.arrange_info)
            .filter_map(|a| a.week_state.rfind('1'))
            .max()
            .unwrap_or(0);
        let week = self.week.filter(|&w| w <= last);
        let rows = grid(&courses, week);
        let unscheduled = courses
            .iter()
            .filter(|l| !l.arrange_info.iter().any(scheduled))
            .map(|l| display(&l.name))
            .collect::<Vec<_>>();
        body = body
            .child(
                row()
                    .gap(px(14.))
                    .flex_none()
                    .py(px(18.))
                    .child(bold(format!("已选 {} 门", courses.len()), 22., INK))
                    .child(label(credits, 15., MUTED))
                    .child(div().flex_1())
                    .when(last > 0, |r| r.child(week_controls(week, last, cx))),
            )
            .child(
                row()
                    .border_y_2()
                    .border_color(rgb(INK))
                    .flex_none()
                    .h(px(44.))
                    .pr(px(8.))
                    .child(bold("节次", 14., MUTED).w(px(66.)).text_center())
                    .children(
                        DAYS.iter()
                            .map(|&day| bold(day, 15., INK).flex_1().text_center()),
                    ),
            );
        let cells = col()
            .when(rows.is_empty() && week.is_some(), |c| {
                c.child(
                    label("本周没有已排课的教学班", 16., MUTED)
                        .py(px(36.))
                        .text_center(),
                )
            })
            .children(
                rows.into_iter()
                    .enumerate()
                    .map(|(i, ((start, end), days))| {
                        row()
                            .id(("period", i))
                            .items_stretch()
                            .border_b_1()
                            .border_color(rgb(LINE))
                            .child(
                                bold(format!("{start}–{end}"), 15., INK)
                                    .pt(px(14.))
                                    .text_center()
                                    .w(px(66.)),
                            )
                            .children(days.into_iter().enumerate().map(|(day, slots)| {
                                col()
                                    .id(("weekday", day))
                                    .flex_1()
                                    .min_w_0()
                                    .border_l_1()
                                    .border_color(rgb(LINE))
                                    .gap(px(5.))
                                    .p(px(5.))
                                    .children(
                                        slots
                                            .into_iter()
                                            .enumerate()
                                            .map(|(index, (l, a))| meeting(index, l, a, cx)),
                                    )
                            }))
                    }),
            )
            .when(!unscheduled.is_empty(), |c| {
                c.child(
                    label(
                        format!("时间待定  ·  {}", unscheduled.join("、")),
                        14.,
                        MUTED,
                    )
                    .py(px(16.)),
                )
            });
        body.child(scroll("calendar", cells))
    }

    pub(super) fn week_panel(&self, last: usize, cx: &Context<Self>) -> Div {
        row()
            .flex_wrap()
            .gap(px(9.))
            .children((0..=last).map(|index| {
                let week = (index > 0).then_some(index);
                let name = week.map_or_else(|| "全部".into(), |w| format!("第 {w} 周"));
                action(
                    ("week", index),
                    name,
                    if self.week == week {
                        Tone::Ink
                    } else {
                        Tone::Outline
                    },
                )
                .w(px(90.))
                .on_click(cx.listener(move |this, _, window, cx| {
                    this.week = week;
                    this.close(window, cx);
                }))
            }))
    }
}

fn week_controls(week: Option<usize>, last: usize, cx: &Context<Desk>) -> Div {
    let current = week.unwrap_or_default();
    let step = |id, arrow, enabled, target: usize| {
        button(
            id,
            if enabled {
                Tone::Outline
            } else {
                Tone::Disabled
            },
        )
        .px(px(10.))
        .child(icon(arrow, 16.))
        .when(enabled, |b| {
            b.on_click(cx.listener(move |this, _, _, cx| {
                this.week = (target > 0).then_some(target);
                cx.notify()
            }))
        })
    };
    row()
        .gap(px(8.))
        .child(step(
            "prev-week",
            Icon::ChevronLeft,
            current > 0,
            current.saturating_sub(1),
        ))
        .child(
            button("week", Tone::Ink)
                .w(px(126.))
                .child(week.map_or_else(|| "全部周次".into(), |w| format!("第 {w} 周")))
                .child(icon(Icon::ChevronDown, 15.))
                .on_click(cx.listener(move |this, _, window, cx| {
                    this.show(Dialog::Week(last), window, cx)
                })),
        )
        .child(step(
            "next-week",
            Icon::ChevronRight,
            current < last,
            current + 1,
        ))
}

fn meeting(
    index: usize,
    lesson: &Lesson,
    a: &ArrangeInfo,
    cx: &Context<Desk>,
) -> gpui_kit::Stateful<Div> {
    let id = lesson.id;
    let color = [BLUE, INK, RED][id.unsigned_abs() as usize % 3];
    col()
        .id(("slot", index))
        .gap(px(3.))
        .bg(rgb(WHITE))
        .border_l_4()
        .border_color(rgb(color))
        .p(px(9.))
        .cursor_pointer()
        .hover(|s| s.bg(rgb(SKY)))
        .focusable()
        .tab_stop(true)
        .focus_visible(|s| s.bg(rgb(SKY)))
        .child(bold(display(&lesson.name), 15., INK))
        .child(label(display(&a.rooms), 13., INK))
        .child(label(
            format!("{} · {}", display(&lesson.teachers), weeks(&a.week_state)),
            13.,
            MUTED,
        ))
        .on_click(cx.listener(move |this, _, window, cx| {
            this.navigate(Page::Courses, window, cx);
            this.reset_filters(window, cx);
            this.browser.filter(Some(id));
        }))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn alternating_weeks_share_a_cell_without_overwriting() {
        let slot = |day, mask: &str| ArrangeInfo {
            week_day: day,
            start_unit: 3,
            end_unit: 4,
            week_state: mask.into(),
            ..Default::default()
        };
        let a = Lesson {
            id: 1,
            arrange_info: vec![slot(1, "010"), slot(7, "011")],
            ..Default::default()
        };
        let b = Lesson {
            id: 2,
            arrange_info: vec![slot(1, "001"), slot(0, "011")],
            ..Default::default()
        };
        let lessons = [&a, &b];
        assert_eq!(grid(&lessons, None)[&(3, 4)][0].len(), 2);
        assert_eq!(grid(&lessons, Some(2))[&(3, 4)][0][0].0.id, 2);
        assert_eq!(grid(&lessons, Some(1))[&(3, 4)][6][0].0.id, 1);
        assert!(grid(&lessons, Some(3)).is_empty());
    }
}
