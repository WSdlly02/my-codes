use anyhow::{Context, Result};
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};

use crate::model::{ChannelCache, LessonCountSnapshot, LessonMappingCache, SelectedSnapshot};

pub fn save_channel_cache(cache: &ChannelCache) -> Result<()> {
    save_json(&channels_cache_path(), cache)
}

pub fn load_channel_cache() -> Result<ChannelCache> {
    load_json(&channels_cache_path())
}

pub fn load_mapping_cache(profile_id: &str) -> Result<LessonMappingCache> {
    load_json(&mapping_cache_path(profile_id))
}

pub fn save_mapping_cache(profile_id: &str, cache: &LessonMappingCache) -> Result<()> {
    save_json(&mapping_cache_path(profile_id), cache)
}

pub fn load_count_snapshot(profile_id: &str) -> Result<LessonCountSnapshot> {
    load_json(&counts_cache_path(profile_id))
}

pub fn save_count_snapshot(profile_id: &str, snapshot: &LessonCountSnapshot) -> Result<()> {
    save_json(&counts_cache_path(profile_id), snapshot)
}

pub fn load_selected_snapshot(profile_id: &str) -> Result<SelectedSnapshot> {
    load_json(&selected_cache_path(profile_id))
}

pub fn save_selected_snapshot(snapshot: &SelectedSnapshot) -> Result<()> {
    save_json(&selected_cache_path(&snapshot.profile), snapshot)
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
    let body = serde_json::to_string_pretty(value).context("序列化 JSON 失败")?;
    let temporary = path.with_extension(format!("tmp.{}", std::process::id()));
    let mut options = fs::OpenOptions::new();
    options.create(true).truncate(true).write(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut file = options
        .open(&temporary)
        .with_context(|| format!("创建临时文件失败: {}", temporary.display()))?;
    file.write_all(body.as_bytes())?;
    file.sync_all()?;
    drop(file);
    fs::rename(&temporary, path).with_context(|| format!("替换失败: {}", path.display()))
}

const CACHE_DIR: &str = "cache";

fn channels_cache_path() -> PathBuf {
    Path::new(CACHE_DIR).join("channels.json")
}

fn mapping_cache_path(profile_id: &str) -> PathBuf {
    Path::new(CACHE_DIR).join(format!("mapping_{profile_id}.json"))
}

fn counts_cache_path(profile_id: &str) -> PathBuf {
    Path::new(CACHE_DIR).join(format!("counts_{profile_id}.json"))
}

fn selected_cache_path(profile_id: &str) -> PathBuf {
    Path::new(CACHE_DIR).join(format!("selected_{profile_id}.json"))
}

/// Local catalogs and selected snapshots, newest first. Browsing does not open an election page.
pub fn cached_profiles() -> Vec<String> {
    let Ok(entries) = fs::read_dir(CACHE_DIR) else {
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
