//! Shared visual vocabulary. Layouts use explicit pixel dimensions for the type and rule grid.
use gpui_kit::component::{
    Sizable, Theme,
    input::{Input, InputState},
    scroll::ScrollableElement,
};
use gpui_kit::{
    App, Div, ElementId, Entity, FontWeight, Image, ImageFormat, ObjectFit, SharedString, Stateful,
    StyledImage, div, img, prelude::*, px, rgb,
};
pub use gpui_kit::{
    assets::IconName as Icon,
    component::{h_flex as row, v_flex as col},
};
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

pub fn init_theme(cx: &mut App) {
    Theme::update(cx, |theme| {
        theme.font_family = "Sarasa UI SC".into();
        theme.radius = px(0.);
        theme.radius_lg = px(0.);
        theme.shadow = false;
        theme.foreground = rgb(INK).into();
        theme.muted_foreground = rgb(MUTED).into();
        theme.input = rgb(INK).into();
        theme.primary = rgb(BLUE).into();
        theme.ring = rgb(BLUE).into();
    });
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

pub fn field(text: &Entity<InputState>) -> Input {
    Input::new(text)
        .flex_1()
        .min_w_0()
        .min_h(px(40.))
        .bg(rgb(WHITE))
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

fn artwork(svg: &'static [u8]) -> Arc<Image> {
    Arc::new(Image::from_bytes(ImageFormat::Svg, svg.to_vec()))
}

pub fn mark() -> impl IntoElement {
    static MARK: LazyLock<Arc<Image>> =
        LazyLock::new(|| artwork(include_bytes!("../../assets/mark.svg")));
    img(MARK.clone()).size(px(42.)).flex_none()
}

pub fn port() -> impl IntoElement {
    static PORT: LazyLock<Arc<Image>> =
        LazyLock::new(|| artwork(include_bytes!("../../assets/port.svg")));
    img(PORT.clone()).size_full().object_fit(ObjectFit::Cover)
}

pub fn harbor() -> impl IntoElement {
    static HARBOR: LazyLock<Arc<Image>> =
        LazyLock::new(|| artwork(include_bytes!("../../assets/harbor.svg")));
    img(HARBOR.clone()).size_full().object_fit(ObjectFit::Cover)
}

pub fn icon(symbol: Icon, size: f32) -> impl IntoElement {
    gpui_kit::component::Icon::new(symbol)
        .with_size(px(size))
        .flex_none()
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
    div()
        .flex_1()
        .min_h_0()
        .child(contents)
        .overflow_y_scrollbar()
        .id(id)
}
