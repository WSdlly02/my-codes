use super::{Desk, Page, dialogs::Dialog, style::*};
use gpui::{Context, Div, Focusable, KeyDownEvent, Window, div, prelude::*, px, rgb};

const TABS: [(Page, Icon, &str); 4] = [
    (Page::Courses, Icon::Book, "课程目录"),
    (Page::Timetable, Icon::Calendar, "我的课表"),
    (Page::Tasks, Icon::Tasks, "任务中心"),
    (Page::Logs, Icon::Logs, "运行日志"),
];

impl Desk {
    fn key_down(&mut self, event: &KeyDownEvent, window: &mut Window, cx: &mut Context<Self>) {
        let key = &event.keystroke;
        match key.key.as_str() {
            "q" if key.modifiers.control => window.remove_window(),
            "tab" => {
                if key.modifiers.shift {
                    window.focus_prev(cx)
                } else {
                    window.focus_next(cx)
                }
                if self.dialog.is_some() && !self.overlay.contains_focused(window, cx) {
                    self.overlay.focus(window, cx);
                    window.focus_next(cx);
                }
            }
            "escape" if self.dialog.is_some() => self.close(window, cx),
            _ if self.dialog.is_some() => return,
            "1" | "2" | "3" | "4" if key.modifiers.control => {
                let tab = (key.key.as_bytes()[0] - b'1') as usize;
                self.navigate(TABS[tab].0, window, cx);
            }
            "f" if key.modifiers.control => {
                self.page = Page::Courses;
                if self.browser.catalog.profile.is_empty() {
                    self.focus.focus(window, cx);
                } else {
                    self.search.focus_handle(cx).focus(window, cx);
                }
            }
            "r" if key.modifiers.control => self.reload(cx),
            "escape" if self.page == Page::Courses => {
                self.reset_filters(cx);
                self.focus.focus(window, cx);
            }
            "down" | "up" if self.page == Page::Courses => {
                self.browser.move_by(if key.key == "down" { 1 } else { -1 })
            }
            _ => return,
        }
        cx.stop_propagation();
        cx.notify();
    }

    fn header(&self, compact: bool, cx: &Context<Self>) -> Div {
        let service = &self.service;
        let (status, tone) = match &service.status {
            None if service.disconnected.is_none() => ("正在连接", MUTED),
            None => ("离线浏览", MUTED),
            Some(s) if s.stopping => ("正在关闭", RED),
            Some(_) if service.lost_login() => ("登录失效", RED),
            Some(s) if s.logged_in_at_ms.is_none() && !s.context_ready => {
                ("服务已连接 · 登录", BLUE)
            }
            Some(_) => ("服务在线", BLUE),
        };
        row()
            .h(px(76.))
            .flex_none()
            .px(px(if compact { 20. } else { 32. }))
            .border_b_2()
            .border_color(rgb(INK))
            .child(
                row()
                    .gap(px(12.))
                    .child(mark())
                    .child(bold("海大选课", 24., INK)),
            )
            .child(
                row()
                    .h_full()
                    .ml(px(if compact { 26. } else { 56. }))
                    .gap(px(if compact { 6. } else { 20. }))
                    .children(TABS.iter().enumerate().map(|(i, &(page, symbol, title))| {
                        let active = self.page == page;
                        let color = if active { BLUE } else { INK };
                        row()
                            .id(("page", i))
                            .h_full()
                            .pt(px(4.))
                            .px(px(10.))
                            .gap(px(9.))
                            .focusable()
                            .tab_stop(true)
                            .cursor_pointer()
                            .text_color(rgb(color))
                            .border_b_4()
                            .border_color(rgb(if active { BLUE } else { PAPER }))
                            .hover(|s| s.bg(rgb(TINT)))
                            .focus_visible(|s| s.bg(rgb(SKY)))
                            .child(icon(symbol, 19.))
                            .child(bold(title, 16., color))
                            .when(page == Page::Tasks && !service.jobs.is_empty(), |tab| {
                                tab.child(
                                    bold(service.jobs.len().to_string(), 12., INK)
                                        .px(px(5.))
                                        .bg(rgb(YELLOW)),
                                )
                            })
                            .on_click(cx.listener(move |this, _, window, cx| {
                                this.navigate(page, window, cx)
                            }))
                    })),
            )
            .child(div().flex_1())
            .child(
                button("service", Tone::Plain)
                    .gap(px(9.))
                    .px(px(10.))
                    .child(dot(tone))
                    .child(status)
                    .child(icon(Icon::Down, 15.))
                    .on_click(
                        cx.listener(|this, _, window, cx| this.show(Dialog::Service, window, cx)),
                    ),
            )
    }

    fn footer(&self, cx: &Context<Self>) -> Div {
        let data = &self.browser.catalog;
        let status = &self.service.status;
        let error = data
            .errors
            .first()
            .or_else(|| status.as_ref().and_then(|s| s.read_error.as_ref()));
        let (text, color) = if let Some(op) = &self.service.busy {
            (format!("正在{op}…"), BLUE)
        } else if let Some(n) = &self.notice {
            (n.text.clone(), if n.error { RED } else { BLUE })
        } else if let Some(err) = error {
            (err.clone(), RED)
        } else if self.browser.loading {
            ("正在读取本地课程…".to_owned(), MUTED)
        } else {
            let info = match self.page {
                Page::Courses if data.profile.is_empty() => format!(
                    "数据目录  {}",
                    std::env::current_dir().unwrap_or_default().display()
                ),
                Page::Courses => format!(
                    "课程更新  {}      名额更新  {}",
                    timestamp(data.updated),
                    timestamp(
                        data.counts
                            .as_ref()
                            .map(|v| v.fetched_at.timestamp_millis())
                    )
                ),
                Page::Timetable => format!(
                    "已选更新  {}",
                    timestamp(data.selected.as_ref().map(|s| s.at_ms))
                ),
                Page::Tasks => "关闭窗口后，运行中的任务仍由服务执行".into(),
                Page::Logs => "仅保留本次服务启动以来的近期日志".into(),
            };
            (info, MUTED)
        };
        let note = text.clone();
        row()
            .h(px(38.))
            .flex_none()
            .px(px(26.))
            .gap(px(12.))
            .border_t_1()
            .border_color(rgb(INK))
            .child(
                row()
                    .id("feedback")
                    .flex_1()
                    .min_w_0()
                    .gap(px(9.))
                    .cursor_pointer()
                    .text_color(rgb(color))
                    .child(icon(
                        if color == BLUE {
                            Icon::Link
                        } else {
                            Icon::Clock
                        },
                        15.,
                    ))
                    .child(label(text, 13., color).truncate().flex_1())
                    .on_click(cx.listener(move |this, _, window, cx| {
                        this.show(Dialog::Message(note.clone()), window, cx)
                    })),
            )
            .when(self.notice.is_some(), |bar| {
                bar.child(
                    button("dismiss", Tone::Plain)
                        .size(px(26.))
                        .p_0()
                        .child(icon(Icon::Close, 14.))
                        .on_click(cx.listener(|this, _, _, cx| {
                            this.notice = None;
                            cx.notify()
                        })),
                )
            })
            .child(div().h(px(14.)).w(px(1.)).bg(rgb(LINE)))
            .child(
                row()
                    .id("local-reload")
                    .gap(px(8.))
                    .cursor_pointer()
                    .text_color(rgb(MUTED))
                    .hover(|s| s.text_color(rgb(BLUE)))
                    .text_size(px(12.))
                    .child(icon(Icon::Refresh, 14.))
                    .child("重读缓存")
                    .child(mono("Ctrl R", 11., MUTED))
                    .on_click(cx.listener(|this, _, _, cx| this.reload(cx))),
            )
    }
}

impl Render for Desk {
    fn render(&mut self, window: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        let compact = window.viewport_size().width < px(1130.);
        let page = match self.page {
            Page::Courses if self.browser.catalog.profile.is_empty() && !self.browser.loading => {
                self.start_page(compact, cx)
            }
            Page::Courses => self.courses(compact, cx),
            Page::Timetable => self.timetable(compact, cx),
            Page::Tasks => self.tasks(cx),
            Page::Logs => self.logs(cx),
        };
        col()
            .track_focus(&self.focus)
            .tab_group()
            .relative()
            .size_full()
            .overflow_hidden()
            .font_family("Sarasa UI SC")
            .text_size(px(15.))
            .text_color(rgb(INK))
            .bg(rgb(PAPER))
            .on_key_down(cx.listener(Self::key_down))
            .child(self.header(compact, cx))
            .child(div().flex_1().min_h_0().child(page))
            .child(self.footer(cx))
            .when_some(self.dialog.as_ref(), |root, dialog| {
                root.child(self.render_dialog(dialog, cx))
            })
    }
}
