use crate::{api, runtime::Runtime};
use anyhow::{Context, Result, ensure};
use clap::Parser;
use course_election_core::protocol::{DEFAULT_LISTEN, RUNTIME_DIR};
use std::{
    fs, future::IntoFuture, net::SocketAddr, os::unix::fs::PermissionsExt, path::PathBuf,
    time::Duration,
};
use tokio::{
    net::TcpListener,
    signal::unix::{SignalKind, signal},
    sync::watch,
};

/// 选课后台：持有登录会话并执行意图。前台运行，Ctrl-C 或 SIGTERM 优雅退出。
///
/// 通过 TCP HTTP 接口接收 course-election 或脚本指令；同一数据目录只能运行一个实例。
#[derive(Parser)]
#[command(name = "course-electiond", version)]
struct Args {
    /// 数据目录（存放 Cookie、课程缓存和进程锁），须已存在
    #[arg(long, default_value = ".")]
    data_dir: PathBuf,
    /// HTTP 监听地址（默认仅监听本机回环；跨机访问请绑定内网/组网地址并由防火墙保护）
    #[arg(long, default_value = DEFAULT_LISTEN)]
    listen: SocketAddr,
    /// 登录凭据文件，相对路径以 daemon 启动目录为准；每次 login 重新读取
    #[arg(long, default_value = ".env")]
    credentials: PathBuf,
    /// 所有 watch 共享的名额读取间隔，至少 1s；越短越早发现空位，对服务器的压力也越大
    #[arg(long, default_value = "5s", value_parser = humantime::parse_duration)]
    poll: Duration,
}

pub(crate) async fn run() -> Result<()> {
    let args = Args::parse();
    ensure!(args.poll >= Duration::from_secs(1), "--poll 至少 1s");
    let credentials = std::path::absolute(&args.credentials)?;
    std::env::set_current_dir(&args.data_dir).context("打开数据目录失败")?;
    tracing_subscriber::fmt()
        .with_env_filter(
            tracing_subscriber::EnvFilter::try_from_default_env().unwrap_or_else(|_| "info".into()),
        )
        .with_writer(std::io::stderr)
        .init();

    fs::create_dir_all(RUNTIME_DIR)?;
    fs::set_permissions(RUNTIME_DIR, fs::Permissions::from_mode(0o700))?;
    let lock = fs::File::create(format!("{RUNTIME_DIR}/daemon.lock"))?;
    lock.try_lock().context("该数据目录已有 daemon 正在运行")?;
    let listener = TcpListener::bind(args.listen)
        .await
        .with_context(|| format!("监听 {} 失败", args.listen))?;
    let bound = listener.local_addr()?;

    let (shutdown_tx, mut shutdown_rx) = watch::channel(false);
    let mut terminate = signal(SignalKind::terminate())?;
    tokio::spawn(async move {
        tokio::select! {
            _ = tokio::signal::ctrl_c() => {}
            _ = terminate.recv() => {}
        }
        let _ = shutdown_tx.send(true);
    });

    let runtime = Runtime::start(args.poll, credentials, bound)?;
    let mut server_shutdown = shutdown_rx.clone();
    let server = tokio::spawn(
        axum::serve(listener, api::router(runtime.clone()))
            .with_graceful_shutdown(async move {
                let _ = server_shutdown.wait_for(|&stop| stop).await;
            })
            .into_future(),
    );
    let _ = shutdown_rx.wait_for(|&stop| stop).await;
    // Ends intents first, so requests waiting on them can answer before the server stops.
    runtime.shutdown().await;
    server.await??;
    Ok(())
}
