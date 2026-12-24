mod catalog;
mod client;
mod mirror;
mod plan;
mod semester;
mod ui;

use anyhow::{Context as _, Result};
use clap::Parser;
use course_election_core::protocol::DEFAULT_SERVER;
use gpui_kit::{
    App, AppContext, Bounds, TaskExt, TitlebarOptions, WindowBounds, WindowOptions, px, size,
};
use std::path::PathBuf;

/// 上海海事大学选课桌面客户端
#[derive(Parser)]
#[command(version)]
struct Args {
    /// 选课服务地址，如 http://127.0.0.1:4150 或 100.64.0.10:4150（未指定时读 COURSE_ELECTION_SERVER）
    #[arg(long)]
    server: Option<String>,
    /// 默认课表导出目录（离线缓存独立存放于 XDG 缓存目录）
    #[arg(long, default_value = ".")]
    data_dir: PathBuf,
}

fn main() -> Result<()> {
    let args = Args::parse();
    let raw_server = args
        .server
        .or_else(|| std::env::var("COURSE_ELECTION_SERVER").ok())
        .unwrap_or_else(|| DEFAULT_SERVER.to_owned());
    std::env::set_current_dir(&args.data_dir)
        .with_context(|| format!("无法打开数据目录 {}", args.data_dir.display()))?;
    #[cfg(target_os = "linux")]
    anyhow::ensure!(
        ["DISPLAY", "WAYLAND_DISPLAY"]
            .iter()
            .any(|key| std::env::var_os(key).is_some_and(|s| !s.is_empty())),
        "请在图形桌面中运行 course-election，脚本请直接访问 course-electiond 的 HTTP 接口"
    );

    let runtime = tokio::runtime::Builder::new_multi_thread()
        .worker_threads(2)
        .enable_all()
        .build()?;
    let client = client::Client::new(runtime.handle().clone(), raw_server)?;
    let mirror = mirror::Mirror::new(client.server())?;
    gpui_kit::application()
        .with_assets(gpui_kit::assets::AllAssets)
        .run(move |cx: &mut App| {
            gpui_kit::init(cx);
            gpui_kit::component::set_locale("zh-CN");
            ui::init_theme(cx);
            cx.on_window_closed(|cx, _| {
                if cx.windows().is_empty() {
                    cx.quit();
                }
            })
            .detach();
            let bounds = Bounds::centered(None, size(px(1280.), px(820.)), cx);
            gpui_kit::open_window(
                WindowOptions {
                    window_bounds: Some(WindowBounds::Windowed(bounds)),
                    window_min_size: Some(size(px(960.), px(640.))),
                    titlebar: Some(TitlebarOptions {
                        title: Some("海大选课".into()),
                        ..Default::default()
                    }),
                    app_id: Some("course-election".into()),
                    ..Default::default()
                },
                cx,
                move |window, cx| cx.new(|cx| ui::Desk::new(client, mirror, window, cx)),
            )
            .detach_and_log_err(cx);
            cx.activate(true);
        });
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn desktop_only_accepts_launch_options() {
        let parse = |args: &[&str]| Args::try_parse_from(["course-election"].iter().chain(args));
        let default = parse(&[]).unwrap();
        assert_eq!(default.data_dir, PathBuf::from("."));
        assert_eq!(default.server, None);
        let custom = parse(&["--data-dir", "local", "--server", "10.0.0.2:4150"]).unwrap();
        assert_eq!(custom.data_dir, PathBuf::from("local"));
        assert_eq!(custom.server.as_deref(), Some("10.0.0.2:4150"));
        for args in [
            &["status"][..],
            &["login"],
            &["--json"],
            &["course", "find"],
            &["--credentials", "test.env"],
        ] {
            assert!(parse(args).is_err());
        }
    }
}
