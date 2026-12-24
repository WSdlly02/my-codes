//! A browser can inspect any local round without changing the daemon's active profile.
use course_election_core::{
    cache::Cache,
    model::{
        ArrangeInfo, ChannelEntry, Lesson, LessonCount, LessonCountSnapshot, LessonMappingCache,
        SelectedSnapshot,
    },
    protocol::{CatalogSnapshot, RoundsSnapshot},
};
use std::collections::HashMap;

pub const DAYS: [&str; 7] = ["周一", "周二", "周三", "周四", "周五", "周六", "周日"];

#[derive(Default)]
pub struct Rounds {
    pub channels_at_ms: Option<i64>,
    pub channels: Vec<ChannelEntry>,
    pub cached: Vec<String>,
}

impl Rounds {
    pub fn read(cache: &Cache) -> Self {
        let loaded = cache.load_channel_cache().ok();
        Self::from_snapshot(RoundsSnapshot {
            channels_at_ms: loaded.as_ref().map(|c| c.fetched_at.timestamp_millis()),
            channels: loaded.map(|c| c.channels).unwrap_or_default(),
            cached: cache.cached_profiles(),
        })
    }

    pub fn from_snapshot(snapshot: RoundsSnapshot) -> Self {
        let channels_at_ms = snapshot.channels_at_ms;
        let mut channels = snapshot.channels;
        let cached = snapshot.cached;
        // Old rounds may no longer be listed by the school.
        for id in &cached {
            if !channels.iter().any(|c| c.profile_id == *id) {
                channels.push(ChannelEntry {
                    profile_id: id.clone(),
                    name: "本地缓存".into(),
                    ..Default::default()
                });
            }
        }
        Self {
            channels_at_ms,
            channels,
            cached,
        }
    }

    pub fn name(&self, id: &str) -> &str {
        self.channels
            .iter()
            .find(|c| c.profile_id == id)
            .map_or("未命名轮次", |c| c.name.as_str())
    }
}

#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub enum Filter {
    #[default]
    All,
    Available,
    Selected,
}

#[derive(Default)]
pub struct Catalog {
    pub profile: String,
    pub updated: Option<i64>,
    pub lessons: Vec<Lesson>,
    pub counts: Option<LessonCountSnapshot>,
    pub selected: Option<SelectedSnapshot>,
    pub errors: Vec<String>,
    // Snapshot-only IDs are appended after the real catalog entries.
    mapped_len: usize,
    search: Vec<String>,
    by_id: HashMap<i64, usize>,
}

fn optional<T>(result: anyhow::Result<T>, errors: &mut Vec<String>) -> Option<T> {
    match result {
        Ok(value) => Some(value),
        Err(e) => {
            if !e
                .downcast_ref::<std::io::Error>()
                .is_some_and(|e| e.kind() == std::io::ErrorKind::NotFound)
            {
                errors.push(format!("{e:#}"));
            }
            None
        }
    }
}

impl Catalog {
    pub fn from_parts(
        profile: String,
        mapping: Option<LessonMappingCache>,
        counts: Option<LessonCountSnapshot>,
        selected: Option<SelectedSnapshot>,
    ) -> Self {
        let mut data = Self {
            profile,
            updated: mapping.as_ref().map(|m| m.fetched_at.timestamp_millis()),
            lessons: mapping.map(|m| m.lessons).unwrap_or_default(),
            counts,
            selected,
            ..Self::default()
        };
        data.index();
        data
    }

    pub fn apply_remote(&mut self, snapshot: CatalogSnapshot) {
        if self.profile != snapshot.profile {
            *self = Self::from_parts(
                snapshot.profile,
                snapshot.mapping,
                snapshot.counts,
                snapshot.selected,
            );
            return;
        }
        // A missing payload with a timestamp means unchanged, without one it means deleted.
        let mapping_changed = snapshot.mapping.is_some()
            || (snapshot.mapping_at_ms.is_none() && self.updated.is_some());
        let selected_changed = snapshot.selected.is_some()
            || (snapshot.selected_at_ms.is_none() && self.selected.is_some());
        if mapping_changed {
            self.updated = snapshot.mapping_at_ms;
            self.lessons = snapshot.mapping.map(|m| m.lessons).unwrap_or_default();
        } else if selected_changed {
            // Only the old mapping has selected-only placeholders to strip.
            self.lessons.truncate(self.mapped_len);
        }
        if snapshot.counts.is_some() || snapshot.counts_at_ms.is_none() {
            self.counts = snapshot.counts;
        }
        if selected_changed {
            self.selected = snapshot.selected;
        }
        self.errors.clear();
        if mapping_changed || selected_changed {
            self.index();
        }
    }

    pub fn counts_at_ms(&self) -> Option<i64> {
        self.counts
            .as_ref()
            .map(|c| c.fetched_at.timestamp_millis())
    }

    pub fn selected_at_ms(&self) -> Option<i64> {
        self.selected.as_ref().map(|s| s.at_ms)
    }

    pub fn read(cache: &Cache, profile: String) -> Self {
        let mut errors = vec![];
        let mapping = optional(cache.load_mapping_cache(&profile), &mut errors);
        let selected = optional(cache.load_selected_snapshot(&profile), &mut errors);
        let counts = optional(cache.load_count_snapshot(&profile), &mut errors);
        let mut data = Self::from_parts(profile, mapping, counts, selected);
        data.errors = errors;
        data
    }

    fn index(&mut self) {
        self.mapped_len = self.lessons.len();
        self.by_id = self
            .lessons
            .iter()
            .enumerate()
            .map(|(i, l)| (l.id, i))
            .collect();
        // Retain selected IDs even when the catalog was never fetched or no longer includes them.
        if let Some(selected) = &self.selected {
            let mut ids: Vec<i64> = selected
                .selected
                .iter()
                .filter_map(|(k, v)| if *v { k.parse().ok() } else { None })
                .collect();
            ids.sort_unstable();
            for id in ids {
                if self.by_id.contains_key(&id) {
                    continue;
                }
                self.by_id.insert(id, self.lessons.len());
                self.lessons.push(Lesson {
                    id,
                    name: format!("教学班 {id}"),
                    ..Default::default()
                });
            }
        }
        self.search = self
            .lessons
            .iter()
            .map(|l| {
                format!(
                    "{} {} {} {} {} {} {}",
                    l.id, l.code, l.no, l.name, l.teachers, l.teach_depart_name, l.campus_name
                )
                .to_lowercase()
            })
            .collect();
    }

    pub fn find(&self, id: i64) -> Option<&Lesson> {
        self.by_id.get(&id).map(|i| &self.lessons[*i])
    }

    /// An ID can be selected even when we don't know its credits or schedule.
    pub fn has_details(&self, id: i64) -> bool {
        self.by_id.get(&id).is_some_and(|&i| i < self.mapped_len)
    }

    pub fn count(&self, id: i64) -> Option<&LessonCount> {
        self.counts.as_ref()?.counts.get(&id.to_string())
    }

    pub fn is_selected(&self, id: i64) -> bool {
        self.selected
            .as_ref()
            .and_then(|s| s.selected.get(&id.to_string()))
            .copied()
            .unwrap_or(false)
    }

    pub fn selected_lessons(&self) -> Vec<&Lesson> {
        let Some(snapshot) = &self.selected else {
            return Vec::new();
        };
        let mut lessons: Vec<_> = snapshot
            .selected
            .iter()
            .filter(|(_, selected)| **selected)
            .filter_map(|(id, _)| self.find(id.parse().ok()?))
            .collect();
        lessons.sort_by_key(|l| l.id);
        lessons
    }

    pub fn filter(&self, query: &str, filter: Filter, day: Option<i64>) -> Vec<usize> {
        let query = query.to_lowercase();
        // An exact teaching-class ID takes precedence over other numbers in a course code.
        let exact = lesson_id(&query)
            .filter(|id| query.trim().starts_with('#') || self.by_id.contains_key(id));
        let words = query.split_whitespace().collect::<Vec<_>>();
        self.lessons
            .iter()
            .enumerate()
            .filter_map(|(i, l)| {
                let include = match filter {
                    Filter::All => true,
                    Filter::Available => self.count(l.id).is_some_and(|c| c.vacancies() > 0),
                    Filter::Selected => self.is_selected(l.id),
                };
                (include
                    && day.is_none_or(|d| l.arrange_info.iter().any(|a| a.week_day == d))
                    && match exact {
                        Some(id) => l.id == id,
                        None => words.iter().all(|s| self.search[i].contains(s)),
                    })
                .then_some(i)
            })
            .collect()
    }

    pub fn conflicts(&self, lesson: &Lesson) -> Vec<&Lesson> {
        self.selected_lessons()
            .into_iter()
            .filter(|other| {
                other.id != lesson.id
                    && other
                        .arrange_info
                        .iter()
                        .any(|a| lesson.arrange_info.iter().any(|b| overlaps(a, b)))
            })
            .collect()
    }
}

pub fn lesson_id(query: &str) -> Option<i64> {
    let query = query.trim();
    let digits = query.strip_prefix('#').unwrap_or(query);
    if !digits.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    digits.parse().ok().filter(|&n| n > 0)
}

fn overlaps(a: &ArrangeInfo, b: &ArrangeInfo) -> bool {
    (1..=7).contains(&a.week_day)
        && a.week_day == b.week_day
        && a.start_unit > 0
        && b.start_unit > 0
        && a.start_unit <= b.end_unit
        && b.start_unit <= a.end_unit
        && a.week_state
            .bytes()
            .zip(b.week_state.bytes())
            .skip(1)
            .any(|pair| pair == (b'1', b'1'))
}

pub fn day_time(a: &ArrangeInfo) -> String {
    let day = DAYS
        .get(a.week_day.saturating_sub(1) as usize)
        .copied()
        .unwrap_or("待定");
    format!("{day} {}–{} 节", a.start_unit, a.end_unit)
}

/// Index zero is unused in the school's week bitmap.
pub fn weeks(state: &str) -> String {
    let mut spans = Vec::new();
    let mut first = None;
    for (week, bit) in state
        .bytes()
        .chain(std::iter::once(b'0'))
        .enumerate()
        .skip(1)
    {
        if bit == b'1' {
            first.get_or_insert(week);
        } else if let Some(start) = first.take() {
            spans.push(if start + 1 == week {
                start.to_string()
            } else {
                format!("{start}–{}", week - 1)
            });
        }
    }
    if spans.is_empty() {
        "周次待定".into()
    } else {
        format!("{} 周", spans.join("、"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn remote_mapping_grows_from_empty_and_replaces_placeholders() {
        let mut data = Catalog::from_parts("1".into(), None, None, None);
        let snapshot = |n: i64| CatalogSnapshot {
            profile: "1".into(),
            mapping_at_ms: Some(n),
            counts_at_ms: None,
            selected_at_ms: Some(1),
            mapping: Some(LessonMappingCache {
                profile_id: "1".into(),
                lessons: (1..=n)
                    .map(|id| Lesson {
                        id,
                        ..Default::default()
                    })
                    .collect(),
                ..Default::default()
            }),
            counts: None,
            selected: Some(SelectedSnapshot {
                profile: "1".into(),
                at_ms: 1,
                selected: HashMap::from([("2".into(), true)]),
            }),
        };
        data.apply_remote(snapshot(1));
        assert!(data.has_details(1));
        assert!(!data.has_details(2));
        data.apply_remote(snapshot(3));
        assert_eq!(data.lessons.len(), 3);
        assert!(data.has_details(2) && data.has_details(3));
        let mut delta = snapshot(3);
        delta.mapping = None;
        delta.selected.as_mut().unwrap().selected = HashMap::from([("4".into(), true)]);
        data.apply_remote(delta.clone());
        assert_eq!(data.lessons.len(), 4);
        delta.selected = None;
        delta.selected_at_ms = None;
        data.apply_remote(delta);
        assert_eq!(data.lessons.len(), 3);
        assert!(data.find(4).is_none());
    }

    #[test]
    fn exact_id_is_distinct_from_a_partial_course_number() {
        let mut data = Catalog {
            lessons: vec![
                Lesson {
                    id: 77,
                    code: "ABC421".into(),
                    ..Default::default()
                },
                Lesson {
                    id: 42,
                    code: "XYZ".into(),
                    ..Default::default()
                },
            ],
            ..Default::default()
        };
        data.index();
        assert_eq!(data.filter("42", Filter::All, None), [1]);
        assert_eq!(data.filter("#42", Filter::All, None), [1]);
        assert_eq!(data.filter("421", Filter::All, None), [0]);
        assert!(data.filter("#421", Filter::All, None).is_empty());
        assert_eq!(lesson_id("#421"), Some(421));
        assert!(lesson_id("-42").is_none());
        assert!(lesson_id("#0").is_none());
    }

    #[test]
    fn weeks_and_conflicts_use_real_intersection() {
        assert_eq!(weeks("01110011"), "1–3、6–7 周");
        assert_eq!(weeks("1001"), "3 周");
        let a = ArrangeInfo {
            week_day: 1,
            start_unit: 1,
            end_unit: 2,
            week_state: "1101".into(),
            ..Default::default()
        };
        let mut b = ArrangeInfo {
            start_unit: 2,
            end_unit: 3,
            ..a.clone()
        };
        assert!(overlaps(&a, &b));
        b.week_state = "1010".into();
        assert!(!overlaps(&a, &b));
        b.week_state = "0101".into();
        b.week_day = 2;
        assert!(!overlaps(&a, &b));
    }

    #[test]
    fn filters_handle_stale_and_partial_snapshots() {
        let mut data = Catalog {
            lessons: vec![Lesson {
                id: 42,
                code: "AB".into(),
                no: "AB_002".into(),
                teachers: "王老师".into(),
                name: "海洋法".into(),
                arrange_info: vec![ArrangeInfo {
                    week_day: 3,
                    ..Default::default()
                }],
                ..Default::default()
            }],
            selected: Some(SelectedSnapshot {
                profile: "1".into(),
                at_ms: 0,
                selected: HashMap::from([("77".into(), true)]),
            }),
            counts: Some(LessonCountSnapshot {
                counts: HashMap::from([(
                    "42".into(),
                    LessonCount {
                        limit: 10,
                        selected: 9,
                        reserved: 1,
                    },
                )]),
                ..Default::default()
            }),
            ..Default::default()
        };
        data.index();
        for word in ["42", "海洋 王", "ab_002", "AB"] {
            assert_eq!(data.filter(word, Filter::All, Some(3)), [0]);
        }
        assert!(data.filter("", Filter::Available, None).is_empty());
        assert_eq!(data.filter("", Filter::Selected, None), [1]);
        assert_eq!(data.find(77).unwrap().id, 77);
        assert!(data.has_details(42));
        assert!(!data.has_details(77));
        assert!(!data.has_details(999));
    }
}
