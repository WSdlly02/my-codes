use anyhow::{Context, Result};
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};

use crate::model::{ChannelCache, LessonCountSnapshot, LessonMappingCache, SelectedSnapshot};

/// The daemon and each remote GUI mirror have distinct cache roots.
#[derive(Clone)]
pub struct Cache {
    pub root: PathBuf,
}

impl Cache {
    pub fn new(root: impl Into<PathBuf>) -> Self {
        Self { root: root.into() }
    }

    pub fn save_channel_cache(&self, cache: &ChannelCache) -> Result<()> {
        save_json(&self.channels_cache_path(), cache)
    }

    pub fn load_channel_cache(&self) -> Result<ChannelCache> {
        load_json(&self.channels_cache_path())
    }

    pub fn load_mapping_cache(&self, profile_id: &str) -> Result<LessonMappingCache> {
        load_json(&self.mapping_cache_path(profile_id))
    }

    pub fn save_mapping_cache(&self, profile_id: &str, cache: &LessonMappingCache) -> Result<()> {
        save_json(&self.mapping_cache_path(profile_id), cache)
    }

    pub fn load_count_snapshot(&self, profile_id: &str) -> Result<LessonCountSnapshot> {
        load_json(&self.counts_cache_path(profile_id))
    }

    pub fn save_count_snapshot(
        &self,
        profile_id: &str,
        snapshot: &LessonCountSnapshot,
    ) -> Result<()> {
        save_json(&self.counts_cache_path(profile_id), snapshot)
    }

    pub fn load_selected_snapshot(&self, profile_id: &str) -> Result<SelectedSnapshot> {
        load_json(&self.selected_cache_path(profile_id))
    }

    pub fn save_selected_snapshot(&self, snapshot: &SelectedSnapshot) -> Result<()> {
        save_json(&self.selected_cache_path(&snapshot.profile), snapshot)
    }

    pub fn channels_cache_path(&self) -> PathBuf {
        self.root.join("channels.json")
    }

    pub fn mapping_cache_path(&self, profile_id: &str) -> PathBuf {
        self.root.join(format!("mapping_{profile_id}.json"))
    }

    pub fn counts_cache_path(&self, profile_id: &str) -> PathBuf {
        self.root.join(format!("counts_{profile_id}.json"))
    }

    pub fn selected_cache_path(&self, profile_id: &str) -> PathBuf {
        self.root.join(format!("selected_{profile_id}.json"))
    }

    /// Local catalogs and selected snapshots, newest first. Browsing does not open an election page.
    pub fn cached_profiles(&self) -> Vec<String> {
        let Ok(entries) = fs::read_dir(&self.root) else {
            return vec![];
        };
        let mut files = entries
            .flatten()
            .filter_map(|entry| {
                let name = entry.file_name().into_string().ok()?;
                let (kind, profile) = name.strip_suffix(".json")?.split_once('_')?;
                if !matches!(kind, "mapping" | "selected")
                    || profile.is_empty()
                    || !profile.bytes().all(|b| b.is_ascii_digit())
                {
                    return None;
                }
                Some((entry.metadata().ok()?.modified().ok()?, profile.to_owned()))
            })
            .collect::<Vec<_>>();
        files.sort_unstable_by(|a, b| b.cmp(a));
        let mut ids = vec![];
        for (_, id) in files {
            if !ids.contains(&id) {
                ids.push(id)
            }
        }
        ids
    }
}

pub fn load_json<T>(path: &Path) -> Result<T>
where
    T: for<'de> serde::Deserialize<'de>,
{
    let text = fs::read_to_string(path).with_context(|| format!("读取失败: {}", path.display()))?;
    serde_json::from_str(&text).with_context(|| format!("解析失败: {}", path.display()))
}

pub fn save_json<T>(path: &Path, value: &T) -> Result<()>
where
    T: serde::Serialize,
{
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)
            .with_context(|| format!("创建目录失败: {}", parent.display()))?;
    }
    let mut file = tempfile::NamedTempFile::new_in(path.parent().unwrap_or(Path::new(".")))
        .with_context(|| format!("创建临时文件失败: {}", path.display()))?;
    file.write_all(&serde_json::to_vec_pretty(value)?)?;
    file.persist(path)
        .with_context(|| format!("替换失败: {}", path.display()))?;
    Ok(())
}
