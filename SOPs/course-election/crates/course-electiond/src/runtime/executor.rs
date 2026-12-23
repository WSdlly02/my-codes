//! The only Session owner: an actor that serializes page/session mutations while letting
//! verified `batchOperator` POSTs fly concurrently over pooled HTTP/1.1 sockets.
//!
//! No `RwLock` gate: each published `Context` carries a monotonic `generation` so capacity
//! reads from before a context change are discarded cleanly without ever blocking mutations.
use super::{Context, Journal, Login};
use crate::{
    http::{self, Session},
    parser::{self, SelectionOutcome},
    session_cache,
};
use anyhow::{Context as _, Result, anyhow};
use course_election_core::{
    cache,
    model::SelectedSnapshot,
    protocol::{Maintenance, Response},
    time::now_ms,
};
use std::{
    path::PathBuf,
    sync::{Arc, Mutex},
};
use tokio::sync::{mpsc, oneshot, watch};

pub(super) enum Submitted {
    Succeeded(String),
    /// The server refused (full, not open yet, ...); retrying is safe.
    Rejected(String),
    /// Nothing was sent.
    NotSent(String),
    /// A POST may have been executed; never retried.
    Unknown(String),
}

pub(super) enum Request {
    Prepare {
        profile: String,
        prewarm: bool,
        reply: oneshot::Sender<Result<()>>,
    },
    Submit {
        profile: String,
        lesson: String,
        select: bool,
        reply: oneshot::Sender<Submitted>,
    },
    Maintain {
        maintenance: Maintenance,
        reply: oneshot::Sender<Result<Response>>,
    },
    InvalidatePage {
        generation: u64,
    },
}

#[derive(Clone)]
pub(super) struct Executor(mpsc::Sender<Request>);

const STOPPED: &str = "Executor 已停止";

/// An Executor whose requests the test answers by hand.
#[cfg(test)]
pub(super) fn fake() -> (Executor, mpsc::Receiver<Request>) {
    let (sender, requests) = mpsc::channel(8);
    (Executor(sender), requests)
}

impl Executor {
    /// Opens the election page unless it is already open; never rotates a valid token.
    pub(super) async fn prepare(&self, profile: &str, prewarm: bool) -> Result<()> {
        let (reply, result) = oneshot::channel();
        let profile = profile.into();
        self.0
            .send(Request::Prepare {
                profile,
                prewarm,
                reply,
            })
            .await
            .map_err(|_| anyhow!(STOPPED))?;
        result.await.map_err(|_| anyhow!(STOPPED))?
    }

    /// Exactly one POST (after opening the page if needed). Once sent, it always completes.
    pub(super) async fn submit(&self, profile: &str, lesson: &str, select: bool) -> Submitted {
        let (reply, result) = oneshot::channel();
        let request = Request::Submit {
            profile: profile.into(),
            lesson: lesson.into(),
            select,
            reply,
        };
        if self.0.send(request).await.is_err() {
            return Submitted::NotSent(STOPPED.into());
        }
        result
            .await
            .unwrap_or_else(|_| Submitted::Unknown(format!("{STOPPED}，提交结果未知")))
    }

    pub(super) async fn maintain(&self, maintenance: Maintenance) -> Result<Response> {
        let (reply, result) = oneshot::channel();
        self.0
            .send(Request::Maintain { maintenance, reply })
            .await
            .map_err(|_| anyhow!(STOPPED))?;
        result.await.map_err(|_| anyhow!(STOPPED))?
    }
}

pub(super) fn spawn(
    context: watch::Sender<Context>,
    credentials: PathBuf,
    journal: Arc<Mutex<Journal>>,
) -> Result<Executor> {
    let session = match session_cache::load_saved_cookies() {
        Ok(saved) => Session::new(saved.cookies)?,
        Err(_) => Session::empty()?,
    };
    let (sender, requests) = mpsc::channel(64);
    let actor = Actor {
        session,
        credentials,
        journal,
        profile: None,
        generation: 0,
        context,
        self_tx: sender.clone(),
    };
    tokio::spawn(actor.run(requests));
    Ok(Executor(sender))
}

struct Actor {
    credentials: PathBuf,
    journal: Arc<Mutex<Journal>>,
    session: Session,
    profile: Option<String>,
    generation: u64,
    context: watch::Sender<Context>,
    self_tx: mpsc::Sender<Request>,
}

impl Actor {
    async fn run(mut self, mut requests: mpsc::Receiver<Request>) {
        while let Some(request) = requests.recv().await {
            match request {
                Request::Prepare {
                    profile,
                    prewarm,
                    reply,
                } => {
                    if self.profile.as_deref() != Some(profile.as_str()) {
                        let _ = reply.send(Err(anyhow!("profile 已改变")));
                        continue;
                    }
                    if !self.session.election_ready(&profile)
                        && let Err(e) = self.ensure_page(&profile).await
                    {
                        let _ = reply.send(Err(e));
                        continue;
                    }
                    if prewarm {
                        // Warm parallel TCP+TLS sockets without blocking the actor loop.
                        let client = self.session.client().clone();
                        let journal = self.journal.clone();
                        tokio::spawn(async move {
                            if let Err(e) = http::prewarm(&client, 2).await {
                                journal.lock().unwrap().note_error(&e);
                            }
                            let _ = reply.send(Ok(()));
                        });
                    } else {
                        let _ = reply.send(Ok(()));
                    }
                }
                Request::Submit {
                    profile,
                    lesson,
                    select,
                    reply,
                } => {
                    self.spawn_submit(profile, lesson, select, reply).await;
                }
                Request::Maintain { maintenance, reply } => {
                    let what = maintenance.to_string();
                    let result = self.maintain(maintenance).await;
                    self.publish();
                    let mut journal = self.journal.lock().unwrap();
                    match &result {
                        Ok(_) => journal.log(format!("{what}：完成")),
                        Err(e) => {
                            journal.log(format!("{what}：失败，{e:#}"));
                            journal.note_error(e);
                        }
                    }
                    let _ = reply.send(result);
                }
                Request::InvalidatePage { generation } => {
                    if self.session.invalidate_if_generation(generation) {
                        self.publish();
                    }
                }
            }
            if let Err(e) = self.session.persist_cookies() {
                tracing::warn!("保存 Cookie 失败：{e:#}");
            }
        }
    }

    fn publish(&mut self) {
        self.generation += 1;
        let reader = self
            .profile
            .as_deref()
            .filter(|p| self.session.election_ready(p))
            .map(|p| self.session.count_reader(p));
        self.context.send_replace(Context {
            generation: self.generation,
            profile: self.profile.clone(),
            reader,
        });
    }

    async fn ensure_page(&mut self, profile: &str) -> Result<()> {
        anyhow::ensure!(self.profile.as_deref() == Some(profile), "profile 已改变");
        if !self.session.election_ready(profile) {
            let result = self.session.prepare_election(profile).await;
            self.publish();
            result.inspect_err(|e| self.journal.lock().unwrap().note_error(e))?;
        }
        Ok(())
    }

    /// Acquires (or reuses) the current page token synchronously, then spawns the HTTP POST so
    /// multiple intents scheduled at the same millisecond enter Tomcat's FIFO queue together.
    async fn spawn_submit(
        &mut self,
        profile: String,
        lesson: String,
        select: bool,
        reply: oneshot::Sender<Submitted>,
    ) {
        if let Err(e) = self.ensure_page(&profile).await {
            let _ = reply.send(Submitted::NotSent(format!("{e:#}")));
            return;
        }
        let Some(submitter) = self.session.submitter(&profile) else {
            let _ = reply.send(Submitted::NotSent("选课上下文未就绪".into()));
            return;
        };
        let journal = self.journal.clone();
        let self_tx = self.self_tx.clone();
        tokio::spawn(async move {
            let result = submitter.submit(&profile, &lesson, select).await;
            let outcome = match result {
                Ok(body) => match parser::classify_selection_response(&body) {
                    SelectionOutcome::Succeeded(msg) => Submitted::Succeeded(msg),
                    SelectionOutcome::SessionExpired(msg) => {
                        let _ = self_tx
                            .send(Request::InvalidatePage {
                                generation: submitter.generation(),
                            })
                            .await;
                        Submitted::Rejected(msg)
                    }
                    SelectionOutcome::Rejected(msg) => Submitted::Rejected(msg),
                    SelectionOutcome::Unknown(msg) => {
                        Submitted::Unknown(format!("未识别的提交响应：{msg}"))
                    }
                },
                Err(e) => {
                    journal.lock().unwrap().note_error(&e);
                    Submitted::Unknown(format!("提交结果未知：{e:#}"))
                }
            };
            let _ = reply.send(outcome);
        });
    }

    fn clear_session(&mut self) -> Result<()> {
        self.session = Session::empty()?;
        self.profile = None;
        self.journal.lock().unwrap().login = Login::default();
        session_cache::clear_login_state()
    }

    async fn maintain(&mut self, maintenance: Maintenance) -> Result<Response> {
        match maintenance {
            Maintenance::Login {} => {
                // Bad local configuration must leave the running session intact.
                let credentials = course_election_login::Credentials::read(&self.credentials)?;
                self.clear_session()?;
                self.session = Session::login(credentials).await?;
                let at = now_ms();
                self.journal.lock().unwrap().login.at_ms = Some(at);
                if let Err(e) = session_cache::save_login_time(at) {
                    tracing::warn!("保存登录时间失败：{e:#}");
                }
                Ok(Response::LoggedIn)
            }
            Maintenance::Logout => {
                self.clear_session()?;
                Ok(Response::LoggedOut)
            }
            Maintenance::SyncProfiles => Ok(Response::Profiles(
                http::fetch_and_cache_channels(&self.session).await?,
            )),
            Maintenance::UseProfile { id } => {
                self.profile = None;
                self.session.select_profile(&id).await?;
                self.profile = Some(id.clone());
                Ok(Response::ProfileInUse { profile: id })
            }
            Maintenance::SyncCourses => {
                let profile = self.profile.as_deref().context("未进入 profile")?;
                let data = http::refresh_course_data(&mut self.session, profile).await?;
                Ok(Response::CoursesSynced {
                    courses: data.mapping.lessons.len(),
                    counts: data.counts.as_ref().map(|c| c.counts.len()),
                    counts_from_cache: data.counts_from_cache,
                })
            }
            Maintenance::SyncSelected => {
                let profile = self.profile.as_deref().context("未进入 profile")?;
                let snapshot = SelectedSnapshot {
                    profile: profile.into(),
                    at_ms: now_ms(),
                    selected: http::fetch_elected_lesson_ids(&mut self.session, profile).await?,
                };
                cache::save_selected_snapshot(&snapshot)?;
                Ok(Response::Selected(snapshot))
            }
            Maintenance::ExportSchedule { semester } => Ok(Response::Schedule {
                html: http::query_class_schedule_html(&self.session, &semester).await?,
                semester,
            }),
        }
    }
}
