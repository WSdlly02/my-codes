use chrono::{DateTime, FixedOffset, TimeZone, Utc};
use chrono_tz::Asia::Shanghai;

pub fn now_ms() -> i64 {
    Utc::now().timestamp_millis()
}

/// `8h09m`, `12m`: coarse on purpose, for humans.
pub fn format_age(ms: i64) -> String {
    let minutes = ms.max(0) / 60_000;
    match minutes / 60 {
        0 => format!("{minutes}m"),
        hours => format!("{hours}h{:02}m", minutes % 60),
    }
}

pub fn now_fixed() -> DateTime<FixedOffset> {
    Shanghai
        .from_utc_datetime(&Utc::now().naive_utc())
        .fixed_offset()
}

#[cfg(test)]
mod tests {
    use super::format_age;
    #[test]
    fn ages_are_hours_and_minutes() {
        assert_eq!(format_age(0), "0m");
        assert_eq!(format_age(59 * 60_000 + 59_999), "59m");
        assert_eq!(format_age((8 * 60 + 9) * 60_000), "8h09m");
    }
}
