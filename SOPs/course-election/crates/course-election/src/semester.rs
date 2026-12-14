use anyhow::{Result, bail};
use chrono::{DateTime, Datelike, FixedOffset};
use course_election_core::time::now_fixed;
use std::env;

const SEMESTER_ID_ENV: &str = "COURSE_ELECTION_SEMESTER_ID";
const SEMESTER_ID_OF_AUTUMN_SEMESTER_OF_2025_ACADEMIC_YEAR: i32 = 395;

pub(crate) fn resolve_semester_id(manual: Option<&str>) -> Result<String> {
    if let Some(value) = manual {
        return normalize_semester_id(value, "--semester");
    }
    if let Ok(value) = env::var(SEMESTER_ID_ENV) {
        return normalize_semester_id(&value, SEMESTER_ID_ENV);
    }
    Ok(semester_id_for_date(now_fixed()).to_string())
}

fn normalize_semester_id(value: &str, source: &str) -> Result<String> {
    let value = value.trim();
    if value.is_empty() || !value.bytes().all(|byte| byte.is_ascii_digit()) {
        bail!("{source} 必须是数字学期 ID");
    }
    Ok(value.to_string())
}

fn semester_id_for_date(now: DateTime<FixedOffset>) -> i32 {
    let academic_year = if now.month() >= 9 {
        now.year()
    } else {
        now.year() - 1
    };
    let autumn = SEMESTER_ID_OF_AUTUMN_SEMESTER_OF_2025_ACADEMIC_YEAR + (academic_year - 2025) * 20;
    autumn + i32::from((2..=8).contains(&now.month()))
}

#[cfg(test)]
mod tests {
    use super::semester_id_for_date;
    use chrono::TimeZone;
    use chrono_tz::Asia::Shanghai;

    #[test]
    fn semester_id_rolls_between_autumn_and_spring() {
        let spring = Shanghai
            .with_ymd_and_hms(2026, 2, 1, 0, 0, 0)
            .single()
            .unwrap()
            .fixed_offset();
        let next_autumn = Shanghai
            .with_ymd_and_hms(2026, 9, 1, 0, 0, 0)
            .single()
            .unwrap()
            .fixed_offset();
        let january = Shanghai
            .with_ymd_and_hms(2027, 1, 31, 23, 59, 59)
            .single()
            .unwrap()
            .fixed_offset();
        assert_eq!(semester_id_for_date(spring), 396);
        assert_eq!(semester_id_for_date(next_autumn), 415);
        assert_eq!(semester_id_for_date(january), 415);
    }
}
