//! Shared visual vocabulary. Layouts use explicit pixel dimensions for the type and rule grid.
use gpui::{
    Div, ElementId, Entity, Focusable, FontWeight, Image, ImageFormat, ObjectFit, SharedString,
    Stateful, StyledImage, div, img, prelude::*, px, rgb, svg,
};
use gpui_widgets::TextInput;
use std::sync::{Arc, LazyLock};

pub const PAPER: u32 = 0xf8f6ef;
pub const WHITE: u32 = 0xfffef9;
pub const INK: u32 = 0x191b18;
pub const MUTED: u32 = 0x62655e;
pub const LINE: u32 = 0xd7d6cd;
pub const TINT: u32 = 0xecebe3;
pub const BLUE: u32 = 0x1646d0;
pub const SKY: u32 = 0xe4ecff;
pub const RED: u32 = 0xd73921;
pub const YELLOW: u32 = 0xffc321;

pub fn row() -> Div {
    div().flex().flex_row().items_center()
}

pub fn col() -> Div {
    div().flex().flex_col()
}

pub fn label(text: impl Into<SharedString>, size: f32, color: u32) -> Div {
    div()
        .text_color(rgb(color))
        .text_size(px(size))
        .line_height(px(size * 1.5))
        .child(text.into())
}

pub fn bold(text: impl Into<SharedString>, size: f32, color: u32) -> Div {
    label(text, size, color).font_weight(FontWeight::BOLD)
}

pub fn mono(text: impl Into<SharedString>, size: f32, color: u32) -> Div {
    label(text, size, color).font_family("DejaVu Sans Mono")
}

pub fn dot(color: u32) -> Div {
    div().flex_none().size(px(9.)).rounded_full().bg(rgb(color))
}

pub fn field(text: &Entity<TextInput>) -> Div {
    row()
        .flex_1()
        .min_w_0()
        .h(px(40.))
        .px(px(11.))
        .bg(rgb(WHITE))
        .border_1()
        .border_color(rgb(INK))
        .child(Editor(text.clone()))
}

/// A bare TextInput handles IME and editing but doesn't register as a tab stop.
/// Forward keyboard focus to it, skipping the wrapper while the editor itself is active.
#[derive(IntoElement)]
pub struct Editor(pub Entity<TextInput>);

impl RenderOnce for Editor {
    fn render(self, window: &mut gpui::Window, cx: &mut gpui::App) -> impl IntoElement {
        let editor = self.0.focus_handle(cx);
        let tab = window.use_keyed_state(("input", self.0.entity_id()), cx, |window, cx| {
            let target = editor.clone();
            let tab = cx.focus_handle();
            cx.on_focus(&tab, window, move |_, window, cx| target.focus(window, cx))
                .detach();
            tab
        });
        let focused = editor.is_focused(window);
        row()
            .flex_1()
            .min_w_0()
            .h_full()
            .cursor_text()
            .track_focus(&tab.read(cx).clone().tab_stop(!focused))
            .on_mouse_down(gpui::MouseButton::Left, move |_, window, cx| {
                editor.focus(window, cx)
            })
            .child(self.0)
    }
}

#[derive(Clone, Copy)]
pub enum Tone {
    Primary,
    Ink,
    Outline,
    Plain,
    Danger,
    Disabled,
}

pub fn button(id: impl Into<ElementId>, tone: Tone) -> Stateful<Div> {
    use Tone::*;
    let (bg, fg, border, hover) = match tone {
        Primary => (BLUE, WHITE, BLUE, 0x1033a4),
        Ink => (INK, WHITE, INK, 0x353833),
        Outline => (WHITE, INK, INK, TINT),
        Plain => (PAPER, INK, PAPER, TINT),
        Danger => (RED, WHITE, RED, 0xb62512),
        Disabled => (TINT, MUTED, LINE, TINT),
    };
    row()
        .id(id)
        .flex_none()
        .justify_center()
        .gap(px(8.))
        .px(px(14.))
        .h(px(38.))
        .text_size(px(14.))
        .font_weight(FontWeight::SEMIBOLD)
        .whitespace_nowrap()
        .border_1()
        .border_color(rgb(border))
        .bg(rgb(bg))
        .text_color(rgb(fg))
        .when(!matches!(tone, Disabled), |b| {
            b.focusable()
                .tab_stop(true)
                .focus_visible(|s| s.border_color(rgb(YELLOW)).border_2())
                .cursor_pointer()
                .hover(|s| s.bg(rgb(hover)))
                .active(|s| s.bg(rgb(YELLOW)).text_color(rgb(INK)))
        })
}

pub fn action(
    id: impl Into<ElementId>,
    text: impl Into<SharedString>,
    tone: Tone,
) -> Stateful<Div> {
    button(id, tone).child(text.into())
}

pub fn mark() -> impl IntoElement {
    static ART: LazyLock<Arc<Image>> = LazyLock::new(|| {
        Arc::new(Image::from_bytes(
            ImageFormat::Svg,
            include_bytes!("../../assets/mark.svg").to_vec(),
        ))
    });
    img(ART.clone()).size(px(42.)).flex_none()
}

pub fn port() -> impl IntoElement {
    static ART: LazyLock<Arc<Image>> = LazyLock::new(|| {
        Arc::new(Image::from_bytes(
            ImageFormat::Svg,
            include_bytes!("../../assets/port.svg").to_vec(),
        ))
    });
    img(ART.clone()).size_full().object_fit(ObjectFit::Cover)
}

pub fn harbor() -> impl IntoElement {
    static ART: LazyLock<Arc<Image>> = LazyLock::new(|| {
        Arc::new(Image::from_bytes(
            ImageFormat::Svg,
            include_bytes!("../../assets/harbor.svg").to_vec(),
        ))
    });
    img(ART.clone()).size_full().object_fit(ObjectFit::Cover)
}

// Monochrome icons inherit their parent's text color, including keyboard/hover states.
#[derive(Clone, Copy)]
pub enum Icon {
    Book,
    Calendar,
    Tasks,
    Logs,
    Search,
    Refresh,
    Down,
    Right,
    Left,
    Close,
    Copy,
    Clock,
    Plus,
    Download,
    Arrow,
    Check,
    Link,
    Pin,
    User,
    Eye,
}

pub fn icon(symbol: Icon, size: f32) -> impl IntoElement {
    Glyph { symbol, size }
}

#[derive(IntoElement)]
struct Glyph {
    symbol: Icon,
    size: f32,
}

impl RenderOnce for Glyph {
    fn render(self, window: &mut gpui::Window, _: &mut gpui::App) -> impl IntoElement {
        let Self { symbol, size } = self;
        use Icon::*;
        let path = match symbol {
            Book => "M12 6Q6 2 2 4v15q4-2 10 2 6-4 10-2V4q-4-2-10 2v15",
            Calendar => "M3 5h18v16H3zM7 2v6M17 2v6M3 10h18M7 14h2M12 14h2M7 17h2M12 17h2",
            Tasks => "M3 5l2 2 4-4M12 5h9M3 12l2 2 4-4M12 12h9M3 19l2 2 4-4M12 19h9",
            Logs => "M4 3h16v18H4zM8 8h8M8 12h8M8 16h5",
            Search => "M18 10.5a7.5 7.5 0 1 1-15 0 7.5 7.5 0 1 1 15 0M16 16l5 5",
            Refresh => "M20 10a8 8 0 0 0-14-4L3 9m0-5v5h5M4 14a8 8 0 0 0 14 4l3-3m0 5v-5h-5",
            Down => "M6 9l6 6 6-6",
            Left => "M15 5l-7 7 7 7",
            Right => "M9 5l7 7-7 7",
            Close => "M5 5l14 14M19 5 5 19",
            Copy => "M9 9h12v12H9zM5 15H3V3h12v2",
            Clock => "M21 12a9 9 0 1 1-18 0 9 9 0 1 1 18 0M12 7v5l4 2",
            Plus => "M12 4v16M4 12h16",
            Download => "M12 3v12m-5-5 5 5 5-5M3 15v6h18v-6",
            Arrow => "M3 12h17m-6-6 6 6-6 6",
            Check => "m4 12 5 5 11-11",
            Link => "M9 15l6-6M7 11 4 14a4.2 4.2 0 0 0 6 6l3-3m-2-10 3-3a4.2 4.2 0 0 1 6 6l-3 3",
            Pin => {
                "M20 10c0 5-8 12-8 12S4 15 4 10a8 8 0 0 1 16 0M15 10a3 3 0 1 1-6 0 3 3 0 1 1 6 0"
            }
            User => "M16 7a4 4 0 1 1-8 0 4 4 0 1 1 8 0M4 21v-2a8 6 0 0 1 16 0v2",
            Eye => "M2 12Q12-3 22 12 12 27 2 12M15 12a3 3 0 1 1-6 0 3 3 0 1 1 6 0",
        };
        let data = format!(
            r#"<svg xmlns="http://www.w3.org/2000/svg" width="24" height="24" viewBox="0 0 24 24"><path d="{path}" fill="none" stroke="black" stroke-width="1.9" stroke-linejoin="round" stroke-linecap="round"/></svg>"#
        );
        svg()
            .data(data.as_bytes())
            .size(px(size))
            .text_color(window.text_style().color)
            .flex_none()
    }
}

pub fn timestamp(ms: Option<i64>) -> String {
    ms.and_then(chrono::DateTime::from_timestamp_millis)
        .map(|d| {
            d.with_timezone(&chrono_tz::Asia::Shanghai)
                .format("%m-%d %H:%M:%S")
                .to_string()
        })
        .unwrap_or_else(|| "暂无".into())
}

pub fn display(text: &str) -> String {
    let text = text.trim();
    match text {
        "" | "&nbsp;" => "待定".into(),
        other => other.replace("&nbsp;", " "),
    }
}

/// Keep scroll position between repaints, scoped to the content being displayed.
pub fn scroll(id: impl Into<ElementId>, contents: impl IntoElement) -> impl IntoElement {
    ScrollPane {
        id: id.into(),
        contents: contents.into_any_element(),
    }
}

#[derive(IntoElement)]
struct ScrollPane {
    id: ElementId,
    contents: gpui::AnyElement,
}

impl RenderOnce for ScrollPane {
    fn render(self, window: &mut gpui::Window, cx: &mut gpui::App) -> impl IntoElement {
        let handle = window
            .use_keyed_state(self.id.clone(), cx, |_, _| gpui::ScrollHandle::new())
            .read(cx)
            .clone();
        row()
            .id(self.id)
            .flex_1()
            .min_h_0()
            .child(
                div()
                    .id("viewport")
                    .flex_1()
                    .h_full()
                    .min_w_0()
                    .overflow_y_scroll()
                    .track_scroll(&handle)
                    .child(self.contents),
            )
            .child(gpui_widgets::Scrollbar::vertical("scrollbar", handle).thumb_color(rgb(MUTED)))
    }
}
