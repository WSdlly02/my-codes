use crate::model::{ChannelEntry, LessonCountSnapshot, LessonMappingCache, SelectedSnapshot};
use serde::{Deserialize, Serialize};

pub const RUNTIME_DIR: &str = "cache/runtime";
pub const DEFAULT_LISTEN: &str = "127.0.0.1:4150";
pub const DEFAULT_SERVER: &str = "http://127.0.0.1:4150";

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq, Eq)]
pub struct Spec {
    pub lesson: String,
    #[serde(flatten)]
    pub trigger: Trigger,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq, Eq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum Trigger {
    /// Submit at `at_ms` (or right away) regardless of capacity. `select: false` drops.
    Fire {
        select: bool,
        at_ms: Option<i64>,
        attempts: u32,
        interval_ms: u64,
    },
    /// Select whenever a capacity read shows a vacancy. `timeout_ms` zero = no deadline.
    Watch { timeout_ms: u64, dry_run: bool },
}

#[derive(Clone, Copy, Debug, Default, Serialize, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Phase {
    #[default]
    Waiting,
    /// Handed off for submission. Cancellation now only stops retries.
    Submitting,
    Succeeded,
    Failed,
    Cancelled,
    Expired,
    /// A POST may have been executed; never retried.
    Unknown,
}

impl Phase {
    pub fn ended(self) -> bool {
        !matches!(self, Phase::Waiting | Phase::Submitting)
    }
}

impl std::fmt::Display for Phase {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Phase::Waiting => "等待中",
            Phase::Submitting => "提交中",
            Phase::Succeeded => "成功",
            Phase::Failed => "失败",
            Phase::Cancelled => "已取消",
            Phase::Expired => "已过期",
            Phase::Unknown => "结果未知",
        })
    }
}

#[derive(Clone, Debug, Default, Serialize, Deserialize, PartialEq, Eq)]
pub struct Progress {
    pub phase: Phase,
    pub attempts: u32,
    pub last_result: String,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq, Eq)]
pub struct IntentView {
    pub id: u64,
    pub profile: String,
    pub spec: Spec,
    pub progress: Progress,
}

/// Login is a signal. Credentials never cross the network.
#[derive(Serialize, Deserialize)]
#[serde(tag = "command", rename_all = "snake_case")]
pub enum Command {
    Status,
    Jobs,
    Job {
        id: u64,
    },
    /// Blocks until the intent ends.
    Wait {
        id: u64,
    },
    Logs,
    /// Authoritative Blackboard snapshot: status + jobs + incremental/reset logs + cache versions.
    Poll {
        #[serde(default)]
        since_instance: u64,
        #[serde(default)]
        since_log: u64,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        view_profile: Option<String>,
    },
    /// Cached election rounds known to the daemon.
    Rounds,
    /// Conditional fetch of one profile's cached mapping, counts, and selected snapshots.
    Catalog {
        profile: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        since_mapping_ms: Option<i64>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        since_counts_ms: Option<i64>,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        since_selected_ms: Option<i64>,
    },
    /// With `wait`, blocks until the new intent ends.
    Add {
        spec: Spec,
        wait: bool,
        /// Reject a stale form if another client changed the active round.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        profile: Option<String>,
    },
    /// Stops the intent's waiting; a submission already handed off still completes.
    Cancel {
        id: u64,
    },
    Maintenance(Maintenance),
}

/// Maintenance operations run one at a time. An export can overlap intent processing.
#[derive(Serialize, Deserialize)]
#[serde(tag = "op", rename_all = "snake_case", deny_unknown_fields)]
pub enum Maintenance {
    Login {},
    Logout,
    /// Fetches the list of election rounds (profiles) into the cache.
    SyncProfiles,
    /// Opens the election page of this profile, obtaining its token.
    UseProfile {
        id: String,
    },
    /// Reopens the page and caches the current profile's courses and capacity.
    SyncCourses,
    /// Caches the current profile's selected courses.
    SyncSelected,
    ExportSchedule {
        semester: String,
    },
}

impl std::fmt::Display for Maintenance {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Maintenance::Login {} => f.write_str("登录"),
            Maintenance::Logout => f.write_str("退出登录"),
            Maintenance::SyncProfiles => f.write_str("同步轮次列表"),
            Maintenance::UseProfile { id } => write!(f, "进入 profile {id}"),
            Maintenance::SyncCourses => f.write_str("同步课程目录"),
            Maintenance::SyncSelected => f.write_str("同步已选课程"),
            Maintenance::ExportSchedule { semester } => write!(f, "导出学期 {semester} 的课表"),
        }
    }
}

impl From<Maintenance> for Command {
    fn from(maintenance: Maintenance) -> Self {
        Command::Maintenance(maintenance)
    }
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq, Eq)]
pub struct Status {
    pub logged_in_at_ms: Option<i64>,
    /// First time a request was redirected to a login page after `logged_in_at_ms`.
    pub login_lost_at_ms: Option<i64>,
    pub profile: Option<String>,
    pub context_ready: bool,
    pub stopping: bool,
    pub poll_ms: u64,
    pub counts_at_ms: Option<i64>,
    pub read_error: Option<String>,
    pub intents: usize,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq, Eq)]
pub struct LogEvent {
    pub sequence: u64,
    pub at_ms: i64,
    pub message: String,
}

#[derive(Clone, Debug, Default, Serialize, Deserialize, PartialEq, Eq)]
pub struct CacheVersions {
    pub channels_at_ms: Option<i64>,
    #[serde(default)]
    pub cached_profiles: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub view_profile: Option<String>,
    pub mapping_at_ms: Option<i64>,
    pub counts_at_ms: Option<i64>,
    pub selected_at_ms: Option<i64>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct PollSnapshot {
    #[serde(default)]
    pub instance_id: u64,
    pub status: Status,
    pub jobs: Vec<IntentView>,
    pub logs: Vec<LogEvent>,
    #[serde(default)]
    pub logs_reset: bool,
    pub latest_log: u64,
    #[serde(default)]
    pub versions: CacheVersions,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct RoundsSnapshot {
    #[serde(default)]
    pub channels_at_ms: Option<i64>,
    pub channels: Vec<ChannelEntry>,
    pub cached: Vec<String>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct CatalogSnapshot {
    pub profile: String,
    pub mapping_at_ms: Option<i64>,
    pub counts_at_ms: Option<i64>,
    pub selected_at_ms: Option<i64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mapping: Option<LessonMappingCache>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub counts: Option<LessonCountSnapshot>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub selected: Option<SelectedSnapshot>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(tag = "type", content = "data", rename_all = "snake_case")]
pub enum Response {
    Status(Status),
    Jobs(Vec<IntentView>),
    Job(IntentView),
    Poll(PollSnapshot),
    Rounds(RoundsSnapshot),
    Catalog(CatalogSnapshot),
    LoggedIn,
    LoggedOut,
    Profiles(Vec<ChannelEntry>),
    ProfileInUse {
        profile: String,
    },
    CoursesSynced {
        courses: usize,
        counts: Option<usize>,
        counts_from_cache: bool,
    },
    Selected(SelectedSnapshot),
    Schedule {
        html: String,
        semester: String,
    },
    Logs {
        events: Vec<LogEvent>,
        latest: u64,
    },
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn login_has_no_credentials() {
        let message = serde_json::to_value(Command::from(Maintenance::Login {})).unwrap();
        assert_eq!(
            message,
            serde_json::json!({"command": "maintenance", "op": "login"})
        );
        assert!(serde_json::from_value::<Command>(message.clone()).is_ok());
        for field in [
            "credentials",
            "username",
            "password",
            "totp_base32",
            "api_key",
        ] {
            let mut legacy = message.clone();
            legacy[field] = serde_json::json!("unused");
            assert!(serde_json::from_value::<Command>(legacy).is_err());
        }
    }

    #[test]
    fn wire_format() {
        let json =
            serde_json::to_value(Command::from(Maintenance::UseProfile { id: "3112".into() }))
                .unwrap();
        assert_eq!(
            json,
            serde_json::json!({"command": "maintenance", "op": "use_profile", "id": "3112"})
        );
        let spec = Spec {
            lesson: "1".into(),
            trigger: Trigger::Watch {
                timeout_ms: 0,
                dry_run: false,
            },
        };
        assert_eq!(
            serde_json::to_value(&spec).unwrap(),
            serde_json::json!({"lesson": "1", "kind": "watch", "timeout_ms": 0, "dry_run": false})
        );
    }
}
