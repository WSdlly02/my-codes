//! The only Session owner: an actor that runs one request at a time, in arrival order.
//!
//! Page context changes (reloading defaultPage, login, profile switch) happen under the
//! write side of `gate`; capacity reads hold the read side. So no read overlaps a change,
//! and the reader published in `context` always matches the server-side page.
use super::{Context, Journal, Login};
use crate::{
    http::{self, Session},
    parser, session_cache,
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
use tokio::sync::{RwLock, mpsc, oneshot, watch};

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
    gate: Arc<RwLock<()>>,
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
        context,
        gate,
    };
    tokio::spawn(actor.run(requests));
    Ok(Executor(sender))
}

struct Actor {
    credentials: PathBuf,
    journal: Arc<Mutex<Journal>>,
    session: Session,
    profile: Option<String>,
    context: watch::Sender<Context>,
    gate: Arc<RwLock<()>>,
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
                    let result = self.ensure_page(&profile, prewarm).await;
                    let _ = reply.send(result);
                }
                Request::Submit {
                    profile,
                    lesson,
                    select,
                    reply,
                } => {
                    let submitted = self.submit(&profile, &lesson, select).await;
                    let _ = reply.send(submitted);
                }
                Request::Maintain { maintenance, reply } => {
                    let gate = self.gate.clone();
                    let _changing = gate.write().await;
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
            }
            if let Err(e) = self.session.persist_cookies() {
                tracing::warn!("保存 Cookie 失败：{e:#}");
            }
        }
    }

    fn publish(&self) {
        let reader = self
            .profile
            .as_deref()
            .filter(|p| self.session.election_ready(p))
            .map(|p| self.session.count_reader(p));
        self.context.send_replace(Context {
            profile: self.profile.clone(),
            reader,
        });
    }

    async fn ensure_page(&mut self, profile: &str, prewarm: bool) -> Result<()> {
        anyhow::ensure!(self.profile.as_deref() == Some(profile), "profile 已改变");
        if prewarm && let Err(e) = http::prewarm(&self.session).await {
            self.journal.lock().unwrap().note_error(&e);
        }
        if !self.session.election_ready(profile) {
            let gate = self.gate.clone();
            let _changing = gate.write().await;
            let result = self.session.prepare_election(profile).await;
            self.publish();
            result.inspect_err(|e| self.journal.lock().unwrap().note_error(e))?;
        }
        Ok(())
    }

    async fn submit(&mut self, profile: &str, lesson: &str, select: bool) -> Submitted {
        if let Err(e) = self.ensure_page(profile, false).await {
            return Submitted::NotSent(format!("{e:#}"));
        }
        let result = self.session.submit_ready(profile, lesson, select).await;
        if !self.session.election_ready(profile) {
            self.publish(); // the server invalidated the page
        }
        match result {
            Ok(body) => {
                let message = parser::summarize_selection_response(&body);
                if parser::selection_succeeded(&body) {
                    Submitted::Succeeded(message)
                } else if parser::selection_response_recognized(&body) {
                    Submitted::Rejected(message)
                } else {
                    Submitted::Unknown(format!("未识别的提交响应：{message}"))
                }
            }
            Err(e) => {
                self.journal.lock().unwrap().note_error(&e);
                Submitted::Unknown(format!("提交结果未知：{e:#}"))
            }
        }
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
