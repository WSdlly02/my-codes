//! HTTP RPC client over TCP/IP. All I/O runs outside the GPUI event loop.
use anyhow::{Context, Result, bail, ensure};
use course_election_core::protocol::{
    CatalogSnapshot, Command, PollSnapshot, Response, RoundsSnapshot,
};
use std::{
    io::Write,
    net::{IpAddr, Ipv4Addr, SocketAddr},
    path::{Path, PathBuf},
    time::Duration,
};
use tokio::runtime::Handle;

#[derive(Clone)]
pub struct Client {
    http: reqwest::Client,
    server: String,
    endpoint: String,
    runtime: Handle,
}

pub fn normalize_server(input: &str) -> Result<String> {
    let trimmed = input.trim().trim_end_matches('/');
    ensure!(!trimmed.is_empty(), "服务地址不能为空");
    let candidate = if trimmed.contains("://") {
        trimmed.to_string()
    } else {
        format!("http://{trimmed}")
    };
    let url =
        reqwest::Url::parse(&candidate).with_context(|| format!("无效的服务地址: {input}"))?;
    ensure!(
        matches!(url.scheme(), "http" | "https") && url.host().is_some(),
        "服务地址必须是 http:// 或 https:// 地址"
    );
    ensure!(
        url.username().is_empty()
            && url.password().is_none()
            && url.query().is_none()
            && url.fragment().is_none(),
        "服务地址不能包含凭据、查询参数或片段"
    );
    Ok(url.as_str().trim_end_matches('/').to_string())
}

/// Only a plain HTTP loopback endpoint can be started with a local daemon command.
pub fn local_listener(server: &str) -> Option<SocketAddr> {
    let url = reqwest::Url::parse(server).ok()?;
    if url.scheme() != "http" || url.path() != "/" {
        return None;
    }
    let host = url.host_str()?;
    let ip = match host {
        "localhost" => IpAddr::V4(Ipv4Addr::LOCALHOST),
        _ => host.trim_matches(['[', ']']).parse().ok()?,
    };
    let port = url.port_or_known_default()?;
    (ip.is_loopback() && port != 0).then(|| SocketAddr::new(ip, port))
}

impl Client {
    pub fn new(runtime: Handle, server: String) -> Result<Self> {
        let server = normalize_server(&server)?;
        let endpoint = format!("{server}/v1/command");
        let http = reqwest::Client::builder()
            .no_proxy()
            .tcp_nodelay(true)
            .tcp_keepalive(Duration::from_secs(15))
            .redirect(reqwest::redirect::Policy::none())
            .retry(reqwest::retry::never())
            .build()?;
        Ok(Self {
            http,
            server,
            endpoint,
            runtime,
        })
    }

    pub fn server(&self) -> &str {
        &self.server
    }

    pub fn send(&self, command: Command) -> impl Future<Output = Result<Response>> + use<> {
        let http = self.http.clone();
        let endpoint = self.endpoint.clone();
        let server = self.server.clone();
        let task = self.runtime.spawn(async move {
            // A waiting intent can outlive the window. Never replay a write after disconnect.
            let mut request = http.post(&endpoint).json(&command);
            match command {
                Command::Status
                | Command::Jobs
                | Command::Logs
                | Command::Poll { .. }
                | Command::Rounds => {
                    request = request.timeout(Duration::from_secs(4));
                }
                Command::Catalog { .. } => {
                    request = request.timeout(Duration::from_secs(15));
                }
                _ => {}
            }
            let response = request.send().await.with_context(|| {
                format!("无法连接选课服务 {server}，请检查网络和 course-electiond")
            })?;
            if !response.status().is_success() {
                bail!("{}", response.text().await?);
            }
            response
                .json()
                .await
                .context("选课服务返回了无法识别的结果")
        });
        async move { task.await.context("后台请求意外终止")? }
    }

    pub async fn poll(
        &self,
        since_instance: u64,
        since_log: u64,
        view_profile: Option<String>,
    ) -> Result<PollSnapshot> {
        let Response::Poll(snapshot) = self
            .send(Command::Poll {
                since_instance,
                since_log,
                view_profile,
            })
            .await?
        else {
            bail!("无法读取服务状态");
        };
        Ok(snapshot)
    }

    pub async fn rounds(&self) -> Result<RoundsSnapshot> {
        let Response::Rounds(snapshot) = self.send(Command::Rounds).await? else {
            bail!("无法读取轮次列表");
        };
        Ok(snapshot)
    }

    pub async fn catalog(
        &self,
        profile: String,
        since_mapping_ms: Option<i64>,
        since_counts_ms: Option<i64>,
        since_selected_ms: Option<i64>,
    ) -> Result<CatalogSnapshot> {
        let Response::Catalog(snapshot) = self
            .send(Command::Catalog {
                profile,
                since_mapping_ms,
                since_counts_ms,
                since_selected_ms,
            })
            .await?
        else {
            bail!("无法读取课程快照");
        };
        Ok(snapshot)
    }
}

pub fn schedule_path(semester: &str, input: &str) -> Result<PathBuf> {
    let name = input.trim();
    let mut path = if name.is_empty() {
        PathBuf::from(format!("class-schedule-{semester}.html"))
    } else {
        PathBuf::from(name)
    };
    if path.extension().is_none() {
        path.set_extension("html");
    }
    ensure!(
        path.extension()
            .is_some_and(|s| s.eq_ignore_ascii_case("html") || s.eq_ignore_ascii_case("htm")),
        "请使用 .html 或 .htm 文件名"
    );
    Ok(std::path::absolute(path)?)
}

/// Publish only a complete, private export. Never replace an existing file or follow a symlink.
pub fn save_schedule(path: &Path, html: &str) -> Result<()> {
    let dir = path.parent().context("无效的导出目录")?;
    let mut file = tempfile::NamedTempFile::new_in(dir)
        .with_context(|| format!("无法写入目录 {}", dir.display()))?;
    file.write_all(html.as_bytes()).context("课表写入失败")?;
    if let Err(err) = file.persist_noclobber(path) {
        if err.error.kind() == std::io::ErrorKind::AlreadyExists {
            bail!("文件已存在，请选择其他文件名 · {}", path.display());
        }
        return Err(err.error).with_context(|| format!("无法保存 {}", path.display()));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::fs::{PermissionsExt, symlink};

    #[test]
    fn normalizes_server_addresses() {
        assert_eq!(
            normalize_server("100.64.0.10:4150").unwrap(),
            "http://100.64.0.10:4150"
        );
        assert_eq!(
            normalize_server("http://127.0.0.1:4150/").unwrap(),
            "http://127.0.0.1:4150"
        );
        assert_eq!(
            normalize_server("https://elect.internal/").unwrap(),
            "https://elect.internal"
        );
        assert!(normalize_server("").is_err());
        assert!(normalize_server("ftp://127.0.0.1:4150").is_err());
        for invalid in [
            "http://user@localhost",
            "localhost:4150?x",
            "localhost:4150#section",
        ] {
            assert!(normalize_server(invalid).is_err());
        }
    }

    #[test]
    fn start_command_is_only_available_for_compatible_loopback_servers() {
        for (address, expected) in [
            ("localhost:5200", "127.0.0.1:5200"),
            ("127.0.0.2:4151", "127.0.0.2:4151"),
            ("[::1]:5000", "[::1]:5000"),
        ] {
            assert_eq!(
                local_listener(&normalize_server(address).unwrap())
                    .unwrap()
                    .to_string(),
                expected
            );
        }
        for address in [
            "https://localhost",
            "http://localhost/proxy",
            "http://100.64.0.1",
            "http://0.0.0.0:4150",
        ] {
            assert_eq!(local_listener(address), None);
        }
    }

    #[tokio::test]
    async fn standalone_client_initiates_tls_for_https() {
        use tokio::{io::AsyncReadExt, net::TcpListener, time::timeout};
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let server = format!("https://{}", listener.local_addr().unwrap());
        let client = Client::new(Handle::current(), server).unwrap();
        let poll = client.send(Command::Poll {
            since_instance: 0,
            since_log: 0,
            view_profile: None,
        });
        let (mut socket, _) = timeout(Duration::from_secs(3), listener.accept())
            .await
            .unwrap()
            .unwrap();
        let mut first_byte = [0];
        socket.read_exact(&mut first_byte).await.unwrap();
        assert_eq!(first_byte, [0x16]); // TLS handshake record
        drop(socket);
        assert!(poll.await.is_err());
    }

    #[test]
    fn exports_are_private_and_never_clobber_prior_work() {
        let tmp = tempfile::tempdir().unwrap();
        let path = tmp.path().join("schedule.html");
        let link = tmp.path().join("other.html");
        save_schedule(&path, "<table>课表</table>").unwrap();
        assert_eq!(path.metadata().unwrap().permissions().mode() & 0o077, 0);
        symlink(&path, &link).unwrap();
        assert!(save_schedule(&link, "replaced").is_err());
        assert!(save_schedule(&path, "replaced").is_err());
        assert_eq!(
            std::fs::read_to_string(&path).unwrap(),
            "<table>课表</table>"
        );
        assert_eq!(tmp.path().read_dir().unwrap().count(), 2);
    }

    #[test]
    fn defaults_relative_schedule_names_to_the_data_directory() {
        let cwd = std::env::current_dir().unwrap();
        assert_eq!(
            schedule_path("415", "").unwrap(),
            cwd.join("class-schedule-415.html")
        );
        assert_eq!(
            schedule_path("415", "spring").unwrap(),
            cwd.join("spring.html")
        );
        assert!(schedule_path("415", "courses.HTM").is_ok());
        assert!(schedule_path("415", "courses.csv").is_err());
    }
}
