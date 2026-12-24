use anyhow::{Context, Result, bail};
use chrono::TimeZone;
use chrono_tz::Asia::Shanghai;
use course_election_core::time::now_fixed;
use regex::Regex;
use std::collections::{BTreeSet, HashMap};
use std::sync::LazyLock;

use course_election_core::model::{
    ChannelEntry, Lesson, LessonCount, LessonCountSnapshot, LessonMappingCache,
};
use course_election_login::JWXT_BASE as BASE_URL;

static ROW_RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"(?s)<tr>(.*?)</tr>").unwrap());
static CELL_RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"(?s)<td[^>]*>(.*?)</td>").unwrap());
static PROFILE_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"electionProfile\.id=(\d+)").unwrap());
static BEGIN_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"new Date\((\d+),(\d+)-1,(\d+),(\d+),(\d+),(\d+)\)").unwrap());
static STD_ID_RE: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
        r##"(?s)if\(jQuery\("#courseTableType"\)\.val\(\)=="std"\)\s*\{\s*bg\.form\.addInput\(form,"ids","(\d+)"\);"##,
    )
    .unwrap()
});
static ELECTED_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"electedIds\["l(\d+)"\]\s*=\s*true"#).unwrap());
static RESPONSE_DIV_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"(?s)margin:auto;">\s*(.*?)\s*</br>"#).unwrap());
static INPUT_RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"(?is)<input\b[^>]*>").unwrap());
static ATTR_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"(?is)\s(name|value)\s*=\s*(?:"([^"]*)"|'([^']*)')"#).unwrap());
static TAG_RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"<[^>]+>").unwrap());
static COMMENT_RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"(?s)/\*.*?\*/").unwrap());
static LESSON_PREFIX_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^\s*var\s+lessonJSONs\s*=").unwrap());
static COUNT_PREFIX_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^\s*window\.lessonId2Counts\s*=").unwrap());
static BARE_KEY_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"([\{\[,]\s*)([A-Za-z_][A-Za-z0-9_]*)(\s*:)"#).unwrap());

#[derive(Debug, PartialEq, Eq)]
pub(crate) enum SelectionOutcome {
    Succeeded(String),
    SessionExpired(String),
    Rejected(String),
    Unknown(String),
}

pub(crate) fn parse_channels(html: &str) -> Result<Vec<ChannelEntry>> {
    let discovered_at = now_fixed();
    let mut channels = Vec::new();
    for row_caps in ROW_RE.captures_iter(html) {
        let row = row_caps.get(1).map(|m| m.as_str()).unwrap_or_default();
        let cells: Vec<_> = CELL_RE
            .captures_iter(row)
            .filter_map(|caps| caps.get(1).map(|m| m.as_str().to_string()))
            .collect();
        if cells.len() < 5 {
            continue;
        }
        let Some(profile_caps) = PROFILE_RE.captures(row) else {
            continue;
        };
        let profile_id = profile_caps.get(1).unwrap().as_str().to_string();
        let begin_at = BEGIN_RE.captures(&cells[4]).and_then(|caps| {
            let year = caps.get(1)?.as_str().parse::<i32>().ok()?;
            let month = caps.get(2)?.as_str().parse::<u32>().ok()?;
            let day = caps.get(3)?.as_str().parse::<u32>().ok()?;
            let hour = caps.get(4)?.as_str().parse::<u32>().ok()?;
            let minute = caps.get(5)?.as_str().parse::<u32>().ok()?;
            let second = caps.get(6)?.as_str().parse::<u32>().ok()?;
            Shanghai
                .with_ymd_and_hms(year, month, day, hour, minute, second)
                .single()
                .map(|dt| dt.fixed_offset())
        });

        channels.push(ChannelEntry {
            round_no: clean_html(&cells[0]),
            name: clean_html(&cells[1]),
            open_time: clean_html(&cells[2]),
            notice: clean_html(&cells[3]),
            profile_id,
            opened: !cells[4].contains("setInterval"),
            begin_at,
            discovered_at,
        });
    }

    if channels.is_empty() {
        bail!("未能从 stdElectCourse.action 解析出任何通道");
    }
    Ok(channels)
}

pub(crate) fn parse_lesson_payload(raw: &str) -> Result<Vec<Lesson>> {
    let normalized = normalize_js_literal(raw, &LESSON_PREFIX_RE)?;
    serde_json::from_str::<Vec<Lesson>>(&normalized).context("解析课程数据失败")
}

pub(crate) fn parse_count_payload(raw: &str) -> Result<HashMap<String, LessonCount>> {
    let normalized = normalize_js_literal(raw, &COUNT_PREFIX_RE)?;
    serde_json::from_str::<HashMap<String, LessonCount>>(&normalized).context("解析容量数据失败")
}

pub(crate) fn build_lesson_mapping_cache(
    profile_id: &str,
    lessons: Vec<Lesson>,
) -> LessonMappingCache {
    LessonMappingCache {
        profile_id: profile_id.to_string(),
        fetched_at: now_fixed(),
        source_url: format!("{BASE_URL}/stdElectCourse!data.action?profileId={profile_id}"),
        lessons,
    }
}

pub(crate) fn build_lesson_count_snapshot(
    profile_id: &str,
    counts: HashMap<String, LessonCount>,
) -> LessonCountSnapshot {
    LessonCountSnapshot {
        profile_id: profile_id.to_string(),
        fetched_at: now_fixed(),
        source_url: format!(
            "{BASE_URL}/stdElectCourse!queryStdCount.action?profileId={profile_id}"
        ),
        counts,
    }
}

pub(crate) fn parse_unique_std_id(html: &str) -> Result<String> {
    let ids: BTreeSet<_> = STD_ID_RE
        .captures_iter(html)
        .filter_map(|captures| captures.get(1).map(|value| value.as_str().to_string()))
        .collect();
    if ids.len() != 1 {
        bail!("无法从课表入口页提取唯一学号，匹配到 {} 个候选", ids.len());
    }
    Ok(ids.into_iter().next().unwrap())
}

pub(crate) fn parse_elected_ids(html: &str) -> HashMap<String, bool> {
    ELECTED_RE
        .captures_iter(html)
        .filter_map(|captures| {
            captures
                .get(1)
                .map(|value| (value.as_str().to_string(), true))
        })
        .collect()
}

fn normalize_index_key(input: &str) -> String {
    input.trim().to_lowercase()
}

pub(crate) fn resolve_lesson_id_by_name(
    mapping: &LessonMappingCache,
    course_name: &str,
) -> Result<String> {
    let key = normalize_index_key(course_name);
    let mut ids: Vec<String> = mapping
        .lessons
        .iter()
        .filter(|lesson| normalize_index_key(&lesson.name) == key)
        .map(|lesson| lesson.id.to_string())
        .collect();
    ids.sort();
    ids.dedup();
    match ids.as_slice() {
        [] => bail!("课程映射缓存中找不到课程名: {course_name}"),
        [id] => Ok(id.clone()),
        many => bail!(
            "课程名 {course_name} 对应多个 lessonID，请使用数字 ID，候选: {}",
            many.join(",")
        ),
    }
}

pub(crate) fn summarize_selection_response(body: &str) -> String {
    let trimmed = body.trim();
    if trimmed.is_empty() {
        return "空响应".to_string();
    }
    if let Some(caps) = RESPONSE_DIV_RE.captures(trimmed)
        && let Some(matched) = caps.get(1)
    {
        let msg = clean_html(matched.as_str());
        if !msg.is_empty() {
            return msg;
        }
    }
    clean_html(trimmed)
}

/// Classify a batchOperator response in one pass so hot-path submissions never re-parse HTML.
pub(crate) fn classify_selection_response(body: &str) -> SelectionOutcome {
    let message = summarize_selection_response(body);
    if message.contains("成功") {
        SelectionOutcome::Succeeded(message)
    } else if message.contains("同时打开多个选课页面，请至最新页面进行操作") {
        SelectionOutcome::SessionExpired(message)
    } else if message.contains("失败") {
        SelectionOutcome::Rejected(message)
    } else {
        SelectionOutcome::Unknown(message)
    }
}

pub(crate) fn parse_elec_session_time(html: &str) -> Result<String> {
    let mut token = None;
    for input in INPUT_RE.find_iter(html) {
        let mut name = None;
        let mut value = None;
        for attr in ATTR_RE.captures_iter(input.as_str()) {
            let text = attr.get(2).or_else(|| attr.get(3)).unwrap().as_str();
            if attr[1].eq_ignore_ascii_case("name") {
                name = Some(text);
            } else {
                value = Some(text);
            }
        }
        if name != Some("elecSessionTime") {
            continue;
        }
        let value = value.context("defaultPage 的 elecSessionTime 缺少 value")?;
        if value.len() != 14 || !value.bytes().all(|byte| byte.is_ascii_digit()) {
            bail!("defaultPage 的 elecSessionTime 格式异常，拒绝猜测选课 token");
        }
        if token.replace(value.to_owned()).is_some() {
            bail!("defaultPage 含重复 elecSessionTime，拒绝提交");
        }
    }
    token.context("defaultPage 缺少 elecSessionTime，可能未开放、登录失效或返回错误页")
}

pub(crate) fn clean_html(input: &str) -> String {
    let mut text = input.replace("<br/>", "\n").replace("<br>", "\n");
    text = text.replace("&nbsp;", " ");
    text = TAG_RE.replace_all(&text, " ").to_string();
    text.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn normalize_js_literal(raw: &str, prefix_re: &Regex) -> Result<String> {
    let trimmed = raw.trim();
    let lower = trimmed.to_ascii_lowercase();
    if lower.starts_with("<!doctype html") || lower.starts_with("<html") {
        bail!(
            "接口返回了 HTML 页面而不是课程数据，通常表示当前 profile 尚未建立上下文、未开放，或服务端返回了错误页"
        );
    }

    let mut text = COMMENT_RE.replace_all(trimmed, "").to_string();
    text = prefix_re.replace(&text, "").to_string();
    text = text.trim().trim_end_matches(';').trim().to_string();
    if text.is_empty() {
        bail!("空响应体");
    }

    let mut quoted = js_single_quote_to_json(&text)?;
    loop {
        let next = BARE_KEY_RE.replace_all(&quoted, r#"$1"$2"$3"#).to_string();
        if next == quoted {
            break;
        }
        quoted = next;
    }
    Ok(quoted)
}

fn js_single_quote_to_json(input: &str) -> Result<String> {
    let mut out = String::with_capacity(input.len());
    let mut in_single = false;
    let mut in_double = false;
    let mut escape = false;

    for ch in input.chars() {
        if in_single {
            if escape {
                match ch {
                    '\\' | '\'' => out.push(ch),
                    'n' => out.push('\n'),
                    'r' => out.push('\r'),
                    't' => out.push('\t'),
                    other => {
                        out.push('\\');
                        out.push(other);
                    }
                }
                escape = false;
                continue;
            }
            match ch {
                '\\' => escape = true,
                '\'' => {
                    in_single = false;
                    out.push('"');
                }
                '"' => out.push_str("\\\""),
                _ => out.push(ch),
            }
            continue;
        }

        if in_double {
            out.push(ch);
            if escape {
                escape = false;
                continue;
            }
            match ch {
                '\\' => escape = true,
                '"' => in_double = false,
                _ => {}
            }
            continue;
        }

        match ch {
            '\'' => {
                in_single = true;
                out.push('"');
            }
            '"' => {
                in_double = true;
                out.push('"');
            }
            _ => out.push(ch),
        }
    }

    if in_single {
        bail!("单引号字符串未闭合");
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::{
        SelectionOutcome, build_lesson_mapping_cache, classify_selection_response,
        parse_count_payload, parse_lesson_payload, resolve_lesson_id_by_name,
        summarize_selection_response,
    };
    use course_election_core::model::Lesson;

    #[test]
    fn election_token_comes_from_input_value() {
        for html in [
            r#"<input type="hidden" id="elecSessionTime" name="elecSessionTime" value="20260922125615" />"#,
            "<INPUT VALUE = '20260922125615'\n NAME = 'elecSessionTime'>",
        ] {
            assert_eq!(
                super::parse_elec_session_time(html).unwrap(),
                "20260922125615"
            );
        }
    }

    #[test]
    fn election_token_rejects_missing_malformed_or_ambiguous_fields() {
        for html in [
            "<html>登录失效</html>",
            "<input name='elecSessionTime'>",
            "<input name='elecSessionTime' value=''>",
            "<input name='elecSessionTime' value='undefined'>",
            "<input name='elecSessionTime' value='2026092212561x'>",
            "<input data-name='elecSessionTime' value='20260922125615'>",
            "<input name='elecSessionTime' value='20260922125615'><input name='elecSessionTime' value='20260922125616'>",
        ] {
            assert!(super::parse_elec_session_time(html).is_err(), "{html}");
        }
    }

    #[test]
    fn classifies_selection_outcomes_in_one_pass() {
        assert!(matches!(
            classify_selection_response(
                r#"<div style="margin:auto;">选课失败:同时打开多个选课页面，请至最新页面进行操作</br></div>"#
            ),
            SelectionOutcome::SessionExpired(_)
        ));
        assert!(matches!(
            classify_selection_response("选课失败:人数已满"),
            SelectionOutcome::Rejected(_)
        ));
        assert!(matches!(
            classify_selection_response("选课成功"),
            SelectionOutcome::Succeeded(_)
        ));
        for body in ["", "Internal Server Error", "server error"] {
            assert!(matches!(
                classify_selection_response(body),
                SelectionOutcome::Unknown(_)
            ));
        }
    }

    #[test]
    fn single_quote_js_is_normalized() {
        let raw = "var lessonJSONs = [{id: 1, name: '刑法学', code: 'FX110010'}];";
        let lessons = parse_lesson_payload(raw).expect("parse lessons");
        assert_eq!(lessons.len(), 1);
        assert_eq!(lessons[0].name, "刑法学");
        assert_eq!(lessons[0].code, "FX110010");
    }

    #[test]
    fn count_payload_is_normalized() {
        let raw = "window.lessonId2Counts = {'244758': {sc: 12, lc: 60, wc: 1}};";
        let counts = parse_count_payload(raw).expect("parse counts");
        assert_eq!(counts["244758"].limit, 60);
        assert_eq!(counts["244758"].selected, 12);
    }

    #[test]
    fn resolves_lesson_id_directly_from_lessons() {
        let cache = build_lesson_mapping_cache(
            "2936",
            vec![Lesson {
                id: 244433,
                name: "刑法学".to_string(),
                code: "FX110010".to_string(),
                teachers: "张宜培".to_string(),
                ..Lesson::default()
            }],
        );
        assert_eq!(cache.profile_id, "2936");
        assert_eq!(
            resolve_lesson_id_by_name(&cache, " 刑法学 ").unwrap(),
            "244433"
        );
        assert!(resolve_lesson_id_by_name(&cache, "不存在").is_err());
    }

    #[test]
    fn summarize_selection_response_extracts_message() {
        let body = r#"<html><body><div style="margin:auto;"> 选课成功 </br></div></body></html>"#;
        assert_eq!(summarize_selection_response(body), "选课成功");
    }

    #[test]
    fn extracts_unique_schedule_student_id() {
        let html = r##"if(jQuery("#courseTableType").val()=="std") { bg.form.addInput(form,"ids","123456"); }"##;
        assert_eq!(super::parse_unique_std_id(html).unwrap(), "123456");
    }

    #[test]
    fn extracts_elected_lesson_ids() {
        let ids = super::parse_elected_ids(
            r#"electedIds["l244433"] = true; electedIds["l244434"]=true;"#,
        );
        assert_eq!(ids.len(), 2);
        assert!(ids["244433"]);
    }
}
