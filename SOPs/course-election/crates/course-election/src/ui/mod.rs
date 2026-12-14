//! The window owns only view state. School sessions and every submission live in the daemon.
mod activity;
mod courses;
mod dialogs;
mod inspector;
mod rounds;
mod service;
mod shell;
mod start;
mod style;
mod timetable;

use crate::{
    catalog::{Catalog, Filter, Rounds},
    client::{Client, Snapshot},
};
use course_election_core::protocol::{IntentView, LogEvent, Status};
use dialogs::Dialog;
use gpui::{
    ClipboardItem, Context, Entity, FocusHandle, ScrollStrategy, UniformListScrollHandle, Window,
    prelude::*, rgb,
};
use gpui_widgets::TextInput;
use std::collections::{HashSet, VecDeque};

pub fn init_theme() {
    gpui_widgets::theme::set_theme(gpui_widgets::Theme::light());
    gpui_widgets::theme::set_accent(rgb(style::BLUE));
    gpui_widgets::theme::update(|tokens| tokens.color_text_placeholder = rgb(style::MUTED).into());
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Page {
    Courses,
    Timetable,
    Tasks,
    Logs,
}

struct Notice {
    text: String,
    error: bool,
    shown_at: std::time::Instant,
}

#[derive(Default)]
struct Browser {
    rounds: Rounds,
    catalog: Catalog,
    query: String,
    day: Option<i64>,
    filter: Filter,
    visible: Vec<usize>,
    cursor: usize,
    scroll: UniformListScrollHandle,
    generation: u64,
    loading: bool,
}

impl Browser {
    fn current_id(&self) -> Option<i64> {
        let index = *self.visible.get(self.cursor)?;
        self.catalog.lessons.get(index).map(|lesson| lesson.id)
    }

    /// Unmapped IDs are opt-in. A filter must never turn a hidden course into a manual action.
    fn manual_id(&self) -> Option<i64> {
        if self.filter != Filter::All
            || self.day.is_some()
            || !self.visible.is_empty()
            || self.catalog.profile.is_empty()
        {
            return None;
        }
        crate::catalog::lesson_id(&self.query).filter(|&id| self.catalog.find(id).is_none())
    }

    fn filter(&mut self, keep: Option<i64>) {
        let matches = self.catalog.filter(&self.query, self.filter, self.day);
        if keep.is_some() && keep == self.current_id() && matches == self.visible {
            return;
        }
        self.visible = matches;
        self.cursor = keep
            .and_then(|id| {
                self.visible
                    .iter()
                    .position(|&i| self.catalog.lessons[i].id == id)
            })
            .unwrap_or(0);
        if !self.visible.is_empty() {
            self.scroll
                .scroll_to_item(self.cursor, ScrollStrategy::Nearest);
        }
    }

    fn move_by(&mut self, offset: isize) {
        let Some(last) = self.visible.len().checked_sub(1) else {
            return;
        };
        self.cursor = self.cursor.saturating_add_signed(offset).min(last);
        self.scroll
            .scroll_to_item(self.cursor, ScrollStrategy::Nearest);
    }
}

#[derive(Default)]
struct Service {
    status: Option<Status>,
    disconnected: Option<String>,
    jobs: Vec<IntentView>,
    logs: Vec<LogEvent>,
    // The daemon keeps only active intents. Retain this window's wait results separately.
    completed: VecDeque<IntentView>,
    pending: HashSet<(String, i64)>,
    busy: Option<String>,
    polling: bool,
    poll_again: bool,
}

impl Service {
    fn online(&self) -> bool {
        self.status.as_ref().is_some_and(|s| !s.stopping)
    }

    fn profile(&self) -> Option<&str> {
        self.status.as_ref()?.profile.as_deref()
    }

    fn lost_login(&self) -> bool {
        self.status
            .as_ref()
            .is_some_and(|s| s.login_lost_at_ms.is_some())
    }

    fn needs_login(&self) -> bool {
        self.lost_login()
            || self
                .status
                .as_ref()
                .is_some_and(|s| s.logged_in_at_ms.is_none() && s.profile.is_none())
    }

    fn ready(&self, profile: &str) -> bool {
        self.online()
            && !self.lost_login()
            && self.profile() == Some(profile)
            && self.status.as_ref().is_some_and(|s| s.context_ready)
    }
}

pub struct Desk {
    client: Client,
    focus: FocusHandle,
    overlay: FocusHandle,
    page: Page,
    dialog: Option<Dialog>,
    validation: Option<String>,
    notice: Option<Notice>,
    search: Entity<TextInput>,
    browser: Browser,
    service: Service,
    week: Option<usize>,
}

impl Desk {
    pub fn new(client: Client, window: &mut Window, cx: &mut Context<Self>) -> Self {
        let changed = cx.listener(|this, text: &str, _, cx| {
            this.browser.query = text.to_owned();
            this.browser.filter(None);
            cx.notify();
        });
        let search = cx.new(|cx| {
            TextInput::new(cx)
                .bare(true)
                .font_size(15.)
                .placeholder("搜索课程、课程序号、教师或教学班 ID")
                .on_change(changed)
        });
        let focus = cx.focus_handle();
        focus.focus(window, cx);
        let mut desk = Self {
            client,
            focus,
            overlay: cx.focus_handle(),
            search,
            page: Page::Courses,
            dialog: None,
            validation: None,
            notice: None,
            browser: Browser::default(),
            service: Service::default(),
            week: None,
        };
        desk.load_cache(None, cx);
        desk.start_polling(cx);
        desk
    }

    fn reset_filters(&mut self, cx: &mut Context<Self>) {
        self.search
            .update(cx, |input, cx| input.set_text_silent("", cx));
        self.browser.query.clear();
        self.browser.filter = Filter::All;
        self.browser.day = None;
        self.browser.filter(None);
        cx.notify();
    }

    fn show(&mut self, dialog: Dialog, window: &mut Window, cx: &mut Context<Self>) {
        self.validation = None;
        self.dialog = Some(dialog);
        self.overlay.focus(window, cx);
        cx.notify();
    }

    fn close(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        self.validation = None;
        self.dialog = None;
        self.focus.focus(window, cx);
        cx.notify();
    }

    fn navigate(&mut self, page: Page, window: &mut Window, cx: &mut Context<Self>) {
        self.page = page;
        self.close(window, cx);
    }

    fn inform(&mut self, text: impl Into<String>, error: bool, cx: &mut Context<Self>) {
        self.notice = Some(Notice {
            shown_at: std::time::Instant::now(),
            text: text.into(),
            error,
        });
        cx.notify();
    }

    fn copy(&mut self, text: &str, cx: &mut Context<Self>) {
        cx.write_to_clipboard(ClipboardItem::new_string(text.to_string()));
        self.inform("已复制到剪贴板", false, cx);
    }
}
