//! HTTP over the daemon's Unix socket. All I/O runs outside the GPUI event loop.
use anyhow::{Context, Result, bail, ensure};
use course_election_core::protocol::{
    Command, IntentView, LogEvent, Response, SOCKET_FILE, Status,
};
use std::{
    io::Write,
    path::{Path, PathBuf},
    time::Duration,
};
use tokio::runtime::Handle;

#[derive(Clone)]
pub struct Client {
    http: reqwest::Client,
    runtime: Handle,
}

pub struct Snapshot {
    pub status: Status,
    pub jobs: Vec<IntentView>,
    pub logs: Vec<LogEvent>,
}

impl Client {
    pub fn new(runtime: Handle) -> Result<Self> {
        let http = reqwest::Client::builder()
            .unix_socket(SOCKET_FILE)
            .no_proxy()
            .retry(reqwest::retry::never())
            .build()?;
        Ok(Self { http, runtime })
    }

    pub fn send(&self, command: Command) -> impl Future<Output = Result<Response>> + use<> {
        let http = self.http.clone();
        let task = self.runtime.spawn(async move {
            // A waiting intent can outlive the window. Never replay a write after disconnect.
            let mut request = http.post("http://daemon/v1/command").json(&command);
            if matches!(command, Command::Status | Command::Jobs | Command::Logs) {
                request = request.timeout(Duration::from_secs(3));
            }
            let response = request
                .send()
                .await
                .context("无法连接选课服务，请检查数据目录和 course-electiond")?;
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

    pub async fn snapshot(&self) -> Result<Snapshot> {
        let Response::Status(status) = self.send(Command::Status).await? else {
            bail!("无法读取服务状态");
        };
        let Response::Jobs(jobs) = self.send(Command::Jobs).await? else {
            bail!("无法读取任务");
        };
        let Response::Logs { events: logs, .. } = self.send(Command::Logs).await? else {
            bail!("无法读取日志");
        };
        Ok(Snapshot { status, jobs, logs })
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
