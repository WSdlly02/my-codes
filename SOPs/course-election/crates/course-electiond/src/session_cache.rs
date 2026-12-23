//! Only the daemon persists and restores login state.
use anyhow::{Context, Result};
use chrono::{DateTime, FixedOffset};
use course_election_core::cache::{load_json, save_json};
use serde::{Deserialize, Serialize};
use std::{fs, path::Path};

const COOKIES: &str = "cache/cookies.json";
const LOGIN_TIME: &str = "cache/login.json";

#[derive(Clone, Serialize, Deserialize, Default)]
pub(crate) struct SavedCookies {
    #[serde(default)]
    pub(crate) cookies: Vec<SavedCookie>,
}

#[derive(Clone, Serialize, Deserialize, Default, PartialEq, Eq)]
pub(crate) struct SavedCookie {
    #[serde(default)]
    pub(crate) name: String,
    #[serde(default)]
    pub(crate) value: String,
    #[serde(default)]
    pub(crate) domain: String,
    #[serde(default)]
    pub(crate) path: String,
    #[serde(default)]
    pub(crate) expires: Option<DateTime<FixedOffset>>,
    #[serde(default, rename = "httpOnly")]
    pub(crate) http_only: bool,
    #[serde(default)]
    pub(crate) secure: bool,
}

pub(crate) fn load_saved_cookies() -> Result<SavedCookies> {
    load_json(Path::new(COOKIES))
}

pub(crate) fn save_cookies(cookies: Vec<SavedCookie>) -> Result<()> {
    save_json(Path::new(COOKIES), &SavedCookies { cookies })
}

pub(crate) fn clear_login_state() -> Result<()> {
    remove_if_present(Path::new(COOKIES))?;
    remove_if_present(Path::new(LOGIN_TIME))
}

pub(crate) fn save_login_time(at_ms: i64) -> Result<()> {
    save_json(Path::new(LOGIN_TIME), &at_ms)
}

/// `None` when unknown, e.g. for cookies saved before login times were recorded.
pub(crate) fn load_login_time() -> Option<i64> {
    load_json(Path::new(LOGIN_TIME)).ok()
}

fn remove_if_present(path: &Path) -> Result<()> {
    match fs::remove_file(path) {
        Ok(()) => Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(()),
        Err(error) => Err(error).with_context(|| format!("删除失败: {}", path.display())),
    }
}
