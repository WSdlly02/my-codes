//! Per-server offline snapshots on a single serialized I/O worker.
//! Every offline read waits behind earlier enqueued writes, and pending writes flush on drop.
use crate::catalog::{Catalog, Rounds};
use anyhow::{Context as _, Result};
use chrono::DateTime;
use course_election_core::{
    cache::Cache,
    model::ChannelCache,
    protocol::{CatalogSnapshot, RoundsSnapshot},
};
use percent_encoding::{AsciiSet, NON_ALPHANUMERIC, utf8_percent_encode};
use std::{fs, path::PathBuf, sync::mpsc, thread};
use tokio::sync::oneshot;

enum Job {
    Rounds(RoundsSnapshot),
    Catalog(Box<CatalogSnapshot>),
    Load {
        profile: Option<String>,
        reply: oneshot::Sender<(Rounds, Catalog)>,
    },
}

pub struct Mirror {
    pub files: Cache,
    tx: Option<mpsc::Sender<Job>>,
    worker: Option<thread::JoinHandle<()>>,
}

impl Drop for Mirror {
    fn drop(&mut self) {
        drop(self.tx.take());
        if let Some(worker) = self.worker.take() {
            let _ = worker.join();
        }
    }
}

fn mirror_dir(base: PathBuf, server: &str) -> PathBuf {
    const ESCAPE: &AsciiSet = &NON_ALPHANUMERIC.remove(b'.').remove(b'-').remove(b':');
    let key = server.replacen("://", "-", 1);
    base.join("course-election")
        .join(utf8_percent_encode(&key, ESCAPE).to_string())
}

impl Mirror {
    pub fn new(server: &str) -> Result<Self> {
        let base = std::env::var_os("XDG_CACHE_DIR")
            .map(PathBuf::from)
            .filter(|path| path.is_absolute())
            .or_else(dirs::cache_dir)
            .context("无法确定离线缓存目录，请设置 XDG_CACHE_DIR")?;
        Self::at(Cache::new(mirror_dir(base, server)))
    }

    fn at(files: Cache) -> Result<Self> {
        let (tx, rx) = mpsc::channel::<Job>();
        let worker_files = files.clone();
        let worker = thread::Builder::new()
            .name("mirror-io".into())
            .spawn(move || {
                while let Ok(job) = rx.recv() {
                    let result = match job {
                        Job::Rounds(rounds) => store_rounds(&worker_files, rounds),
                        Job::Catalog(snapshot) => store_catalog(&worker_files, *snapshot),
                        Job::Load { profile, reply } => {
                            let _ = reply.send(load_local(&worker_files, profile));
                            continue;
                        }
                    };
                    if let Err(err) = result {
                        eprintln!("写入离线缓存失败：{err:#}");
                    }
                }
            })
            .context("启动离线缓存写入线程失败")?;
        Ok(Self {
            files,
            tx: Some(tx),
            worker: Some(worker),
        })
    }

    pub fn save_rounds(&self, rounds: RoundsSnapshot) {
        if let Some(tx) = &self.tx {
            let _ = tx.send(Job::Rounds(rounds));
        }
    }

    pub fn save_catalog(&self, snapshot: CatalogSnapshot) {
        if let Some(tx) = &self.tx {
            let _ = tx.send(Job::Catalog(Box::new(snapshot)));
        }
    }

    pub fn load(&self, profile: Option<String>) -> impl Future<Output = (Rounds, Catalog)> + use<> {
        let (reply, rx) = oneshot::channel();
        if let Some(tx) = &self.tx {
            let _ = tx.send(Job::Load { profile, reply });
        }
        async move { rx.await.unwrap_or_default() }
    }
}

fn load_local(files: &Cache, profile: Option<String>) -> (Rounds, Catalog) {
    let rounds = Rounds::read(files);
    let target = profile
        .filter(|s| !s.is_empty())
        .or_else(|| rounds.cached.first().cloned())
        .or_else(|| rounds.channels.first().map(|c| c.profile_id.clone()));
    let data = target
        .map(|id| Catalog::read(files, id))
        .unwrap_or_default();
    (rounds, data)
}

fn store_rounds(files: &Cache, rounds: RoundsSnapshot) -> Result<()> {
    let Some(ms) = rounds.channels_at_ms else {
        return remove(files.channels_cache_path());
    };
    files.save_channel_cache(&ChannelCache {
        fetched_at: DateTime::from_timestamp_millis(ms)
            .context("轮次时间无效")?
            .fixed_offset(),
        channels: rounds.channels,
        ..Default::default()
    })
}

fn store_catalog(files: &Cache, snap: CatalogSnapshot) -> Result<()> {
    let id = &snap.profile;
    // An absent payload with a timestamp is unchanged. No timestamp means deleted.
    if let Some(mapping) = snap.mapping {
        files.save_mapping_cache(id, &mapping)?;
    } else if snap.mapping_at_ms.is_none() {
        remove(files.mapping_cache_path(id))?;
    }
    if let Some(counts) = snap.counts {
        files.save_count_snapshot(id, &counts)?;
    } else if snap.counts_at_ms.is_none() {
        remove(files.counts_cache_path(id))?;
    }
    if let Some(selected) = snap.selected {
        files.save_selected_snapshot(&selected)?;
    } else if snap.selected_at_ms.is_none() {
        remove(files.selected_cache_path(id))?;
    }
    Ok(())
}

fn remove(path: PathBuf) -> Result<()> {
    match fs::remove_file(path) {
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => Ok(()),
        result => Ok(result?),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use course_election_core::model::{Lesson, LessonMappingCache};

    #[test]
    fn servers_are_isolated_and_deltas_distinguish_unchanged_from_deleted() {
        let tmp = tempfile::tempdir().unwrap();
        let files = |server| Cache::new(mirror_dir(tmp.path().to_owned(), server));
        let a = files("http://localhost:4150");
        let b = files("http://localhost:5200");
        let mut snap = CatalogSnapshot {
            profile: "1".into(),
            mapping_at_ms: Some(1),
            mapping: Some(LessonMappingCache {
                profile_id: "1".into(),
                ..Default::default()
            }),
            selected_at_ms: None,
            selected: None,
            counts_at_ms: None,
            counts: None,
        };
        store_catalog(&a, snap.clone()).unwrap();
        assert_eq!(a.cached_profiles(), ["1"]);
        assert!(b.cached_profiles().is_empty());
        snap.mapping = None;
        store_catalog(&a, snap.clone()).unwrap();
        assert!(a.load_mapping_cache("1").is_ok());
        snap.mapping_at_ms = None;
        store_catalog(&a, snap).unwrap();
        assert!(a.cached_profiles().is_empty());
    }

    #[tokio::test]
    async fn local_reads_observe_prior_enqueued_writes_and_drop_flushes() {
        let tmp = tempfile::tempdir().unwrap();
        let cache = Cache::new(tmp.path().join("mirror"));
        let mirror = Mirror::at(cache.clone()).unwrap();
        let snap = CatalogSnapshot {
            profile: "3112".into(),
            mapping_at_ms: Some(10),
            mapping: Some(LessonMappingCache {
                profile_id: "3112".into(),
                lessons: vec![Lesson {
                    id: 99,
                    name: "海商法".into(),
                    ..Default::default()
                }],
                ..Default::default()
            }),
            counts_at_ms: None,
            counts: None,
            selected_at_ms: None,
            selected: None,
        };
        let rounds_at = |channels_at_ms| RoundsSnapshot {
            channels_at_ms,
            channels: vec![],
            cached: vec![],
        };
        mirror.save_rounds(rounds_at(Some(10)));
        mirror.save_catalog(snap);
        let (rounds, catalog) = mirror.load(Some("3112".into())).await;
        assert_eq!(rounds.cached, ["3112"]);
        assert_eq!(rounds.channels_at_ms, Some(10));
        mirror.save_rounds(rounds_at(None));
        assert_eq!(mirror.load(None).await.0.channels_at_ms, None);
        assert_eq!(catalog.find(99).unwrap().name, "海商法");
        drop(mirror);
        assert_eq!(cache.load_mapping_cache("3112").unwrap().lessons.len(), 1);
    }
}
