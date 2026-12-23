//! First use, before there is a local catalog or an active election round.
use super::{Desk, dialogs::Dialog, style::*};
use gpui_kit::{Context, Div, div, prelude::*, px, relative, rgb};

impl Desk {
    pub(super) fn start_page(&self, compact: bool, cx: &Context<Self>) -> Div {
        let service = &self.service;
        let step = if !service.online() {
            0
        } else if service.needs_login() {
            1
        } else {
            2
        };
        let steps = [
            (
                "连接选课服务",
                "启动 course-electiond，或用 --server 指向远程服务地址。",
            ),
            ("登录教务系统", "使用服务配置的凭据完成统一身份认证。"),
            ("选择轮次", "同步可选轮次，进入后即可获取课程和名额。"),
        ];
        let title = ["查看连接方式", "登录教务系统", "选择选课轮次"][step];
        let available = service.busy.is_none();
        let left = col()
            .flex_1()
            .min_w_0()
            .h_full()
            .justify_center()
            .px(px(if compact { 38. } else { 64. }))
            .child(bold("开始选课", if compact { 33. } else { 42. }, INK))
            .child(label("首次使用时，在这里连接服务并加载课程。", 16., MUTED).mt(px(8.)))
            .child(
                col()
                    .mt(px(if compact { 22. } else { 34. }))
                    .border_t_2()
                    .border_color(rgb(INK))
                    .children(
                        steps
                            .into_iter()
                            .enumerate()
                            .map(|(i, (name, description))| {
                                let current = i == step;
                                let color = if current { BLUE } else { INK };
                                row()
                                    .gap(px(18.))
                                    .py(px(if compact { 13. } else { 19. }))
                                    .border_b_1()
                                    .border_color(rgb(LINE))
                                    .child(
                                        row()
                                            .size(px(40.))
                                            .justify_center()
                                            .flex_none()
                                            .bg(rgb(if current {
                                                BLUE
                                            } else if i < step {
                                                YELLOW
                                            } else {
                                                TINT
                                            }))
                                            .when(i < step, |num| num.child(icon(Icon::Check, 20.)))
                                            .when(i >= step, |num| {
                                                num.child(bold(
                                                    format!("{:02}", i + 1),
                                                    16.,
                                                    if current { WHITE } else { MUTED },
                                                ))
                                            }),
                                    )
                                    .child(
                                        col()
                                            .flex_1()
                                            .gap(px(3.))
                                            .child(bold(name, 17., color))
                                            .child(label(description, 14., MUTED)),
                                    )
                            }),
                    ),
            )
            .child(
                row()
                    .mt(px(if compact { 22. } else { 34. }))
                    .gap(px(12.))
                    .child(
                        button(
                            "next-step",
                            if available {
                                Tone::Primary
                            } else {
                                Tone::Disabled
                            },
                        )
                        .h(px(46.))
                        .px(px(20.))
                        .child(title)
                        .child(icon(Icon::ArrowRight, 18.))
                        .when(available, |b| {
                            b.on_click(cx.listener(move |this, _, window, cx| {
                                if step == 2 {
                                    this.open_rounds(window, cx)
                                } else {
                                    this.show(Dialog::Service, window, cx)
                                }
                            }))
                        }),
                    )
                    .when(step != 2, |r| {
                        r.child(action("start-rounds", "选择轮次", Tone::Plain).on_click(
                            cx.listener(|this, _, window, cx| this.open_rounds(window, cx)),
                        ))
                    }),
            );
        row().size_full().child(left).child(
            div()
                .w(relative(0.43))
                .h_full()
                .overflow_hidden()
                .border_l_2()
                .border_color(rgb(INK))
                .child(port()),
        )
    }
}
