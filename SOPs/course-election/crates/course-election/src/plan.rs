//! Validation shared by immediate, scheduled and vacancy-triggered actions.
use anyhow::{Context, Result, ensure};
use chrono::{DateTime, NaiveTime, TimeZone};
use chrono_tz::Asia::Shanghai;
use course_election_core::{protocol::Trigger, time};
use std::time::Duration;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Action {
    Select,
    Drop,
    Watch,
}

impl Action {
    pub fn label(self) -> &'static str {
        match self {
            Self::Select => "选课",
            Self::Drop => "退课",
            Self::Watch => "监控空位",
        }
    }

    pub fn trigger(
        self,
        at: &str,
        attempts: &str,
        interval: &str,
        timeout: &str,
        dry_run: bool,
    ) -> Result<Trigger> {
        if self == Self::Watch {
            return Ok(Trigger::Watch {
                timeout_ms: duration_ms(timeout).context("监控时长无效")?,
                dry_run,
            });
        }
        let attempts = attempts
            .trim()
            .parse::<u32>()
            .context("尝试次数应为正整数")?;
        ensure!(attempts > 0, "至少尝试一次");
        Ok(Trigger::Fire {
            select: self == Self::Select,
            at_ms: parse_at(at)?,
            attempts,
            interval_ms: duration_ms(interval).context("重试间隔无效")?,
        })
    }
}

fn duration_ms(input: &str) -> Result<u64> {
    let duration =
        humantime::parse_duration(input.trim()).context("请带上单位，如 500ms、2s 或 30m")?;
    ensure!(
        duration.is_zero() || duration >= Duration::from_millis(1),
        "最小单位为毫秒"
    );
    duration.as_millis().try_into().context("时长超出范围")
}

fn parse_at(input: &str) -> Result<Option<i64>> {
    let text = input.trim();
    if text.is_empty() {
        return Ok(None);
    }
    let at = if let Ok(at) = DateTime::parse_from_rfc3339(text) {
        at.timestamp_millis()
    } else {
        let clock = NaiveTime::parse_from_str(text, "%H:%M:%S")
            .or_else(|_| NaiveTime::parse_from_str(text, "%H:%M"))
            .context("请填写 HH:MM、HH:MM:SS 或 RFC 3339 时间")?;
        Shanghai
            .from_local_datetime(&time::now_fixed().date_naive().and_time(clock))
            .single()
            .context("无效的北京时间")?
            .timestamp_millis()
    };
    ensure!(
        at > time::now_ms(),
        "指定时刻已过，跨天请填写含日期和时区的时间"
    );
    Ok(Some(at))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn keeps_fire_and_drop_distinct() {
        let drop = Action::Drop.trigger("", "2", "500ms", "", false).unwrap();
        assert!(matches!(
            drop,
            Trigger::Fire {
                select: false,
                at_ms: None,
                attempts: 2,
                interval_ms: 500
            }
        ));
        assert!(Action::Select.trigger("", "0", "1s", "", false).is_err());
        assert!(
            Action::Select
                .trigger("", "1", "tomorrow", "", false)
                .is_err()
        );
        assert_eq!(
            parse_at("2099-01-01T13:00:00+08:00").unwrap(),
            Some(4_070_926_800_000)
        );
        assert!(parse_at("2000-01-01T00:00:00Z").is_err());
        assert!(parse_at("25:00").is_err());
    }

    #[test]
    fn only_an_explicit_zero_removes_the_deadline() {
        let watch = |time| Action::Watch.trigger("", "", "", time, true);
        assert!(matches!(
            watch("0s").unwrap(),
            Trigger::Watch {
                timeout_ms: 0,
                dry_run: true
            }
        ));
        assert!(matches!(
            watch("30m").unwrap(),
            Trigger::Watch {
                timeout_ms: 1_800_000,
                ..
            }
        ));
        assert!(watch("1us").is_err());
        assert!(watch("").is_err());
    }
}
