use anyhow::{Context, Result, anyhow, bail};
use chrono::DateTime;
use course_election_core::time::now_fixed;
use reqwest::cookie::{CookieStore, Jar};
use reqwest::header::{ACCEPT, ACCEPT_LANGUAGE, HeaderMap, HeaderValue, LOCATION, ORIGIN, REFERER};
use reqwest::{Client, Method, Response, StatusCode, Url};
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use crate::parser::{
    build_lesson_count_snapshot, build_lesson_mapping_cache, parse_channels, parse_count_payload,
    parse_elec_session_time, parse_elected_ids, parse_lesson_payload, parse_unique_std_id,
};
use crate::session_cache::{SavedCookie, save_cookies};
use crate::support::{BASE_URL, RETRY_ATTEMPTS, should_retry_status};
use course_election_core::cache::{
    load_count_snapshot, save_channel_cache, save_count_snapshot, save_mapping_cache,
};
use course_election_core::model::{
    ChannelCache, ChannelEntry, Lesson, LessonCount, LessonCountSnapshot, LessonMappingCache,
};
use course_election_login::{Credentials, is_login_redirect};

const USER_AGENT: &str = "Mozilla/5.0 (X11; Linux x86_64; rv:154.0) Gecko/20100101 Firefox/154.0";
/// Static edge asset served with 0-byte HEAD responses so prewarm warms TCP+TLS without hitting Tomcat.
pub(crate) const PREWARM_PATH: &str = "/static/scripts/history/json2.js";

pub(crate) struct CourseData {
    pub(crate) mapping: LessonMappingCache,
    pub(crate) counts: Option<LessonCountSnapshot>,
    pub(crate) counts_from_cache: bool,
}

struct PersistedCookieJar {
    inner: Jar,
    store: Mutex<HashMap<String, SavedCookie>>,
    dirty: AtomicBool,
}

impl PersistedCookieJar {
    fn new(cookies: &[SavedCookie]) -> Result<Self> {
        let inner = Jar::default();
        let mut store = HashMap::new();
        for cookie in cookies {
            let mut cookie = cookie.clone();
            if cookie.domain.is_empty() {
                cookie.domain = "jwxt.shmtu.edu.cn".into();
            }
            if cookie.path.is_empty() {
                cookie.path = "/".into();
            }
            let host = cookie.domain.trim_start_matches('.');
            let url = Url::parse(&format!("https://{host}{}", cookie.path))?;
            if let Some(value) = cookie_header_value(&cookie) {
                inner.add_cookie_str(&value, &url);
            }
            store.insert(
                cookie_key(&cookie.name, &cookie.domain, &cookie.path),
                cookie,
            );
        }
        Ok(Self {
            inner,
            store: Mutex::new(store),
            dirty: AtomicBool::new(false),
        })
    }

    fn add_cookie_str(&self, cookie: &str, url: &Url) {
        self.inner.add_cookie_str(cookie, url);
        if let Some(update) = parse_set_cookie(cookie, url) {
            self.apply(update);
        }
    }

    fn apply(&self, update: CookieUpdate) {
        let mut store = self.store.lock().expect("cookie store poisoned");
        let changed = match update {
            CookieUpdate::Upsert(cookie) => {
                let key = cookie_key(&cookie.name, &cookie.domain, &cookie.path);
                if store.get(&key) == Some(&cookie) {
                    false
                } else {
                    store.insert(key, cookie);
                    true
                }
            }
            CookieUpdate::Delete { name, domain, path } => {
                store.remove(&cookie_key(&name, &domain, &path)).is_some()
            }
        };
        if changed {
            self.dirty.store(true, Ordering::Release);
        }
    }

    fn jwxt_cookies(&self) -> Vec<SavedCookie> {
        self.store
            .lock()
            .expect("cookie store poisoned")
            .values()
            .filter(|cookie| {
                cookie
                    .domain
                    .trim_start_matches('.')
                    .eq_ignore_ascii_case("jwxt.shmtu.edu.cn")
            })
            .cloned()
            .collect()
    }
}

impl CookieStore for PersistedCookieJar {
    fn set_cookies(&self, headers: &mut dyn Iterator<Item = &HeaderValue>, url: &Url) {
        let headers = headers.cloned().collect::<Vec<_>>();
        self.inner.set_cookies(&mut headers.iter(), url);
        // The in-memory jar enforces cookie scope. Only JWXT may write its disk snapshot.
        if url.host_str() != Some("jwxt.shmtu.edu.cn") {
            return;
        }
        for header in headers {
            if let Ok(value) = header.to_str()
                && let Some(update) = parse_set_cookie(value, url)
            {
                self.apply(update);
            }
        }
    }

    fn cookies(&self, url: &Url) -> Option<HeaderValue> {
        self.inner.cookies(url)
    }
}

enum CookieUpdate {
    Upsert(SavedCookie),
    Delete {
        name: String,
        domain: String,
        path: String,
    },
}

pub(crate) struct Session {
    client: Client,
    jar: Arc<PersistedCookieJar>,
    election: Option<ElectionPage>,
    generation: u64,
}

impl Session {
    pub(crate) fn new(cookies: Vec<SavedCookie>) -> Result<Self> {
        let jar = Arc::new(PersistedCookieJar::new(&cookies)?);
        let client = Self::client_builder(jar.clone())
            .build()
            .context("构建 HTTP 客户端失败")?;
        Ok(Self {
            client,
            jar,
            election: None,
            generation: 0,
        })
    }

    pub(crate) async fn login(credentials: Credentials) -> Result<Self> {
        let jar = Arc::new(PersistedCookieJar::new(&[])?);
        let client =
            course_election_login::authenticate(credentials, Self::client_builder(jar.clone()))
                .await?;
        let session = Self {
            client,
            jar,
            election: None,
            generation: 0,
        };
        session
            .verify_login()
            .await
            .context("教务系统登录态验证失败")?;
        session.persist_cookies()?;
        Ok(session)
    }

    fn client_builder(jar: Arc<PersistedCookieJar>) -> reqwest::ClientBuilder {
        Client::builder()
            .user_agent(USER_AGENT)
            .tcp_nodelay(true)
            // Direct JWXT currently negotiates HTTP/1.1; OS TCP keep-alive keeps pooled sockets alive.
            .tcp_keepalive(Duration::from_secs(15))
            // CAS and JWXT share this budget per request, including the response body.
            .connect_timeout(Duration::from_secs(30))
            .timeout(Duration::from_secs(60))
            .pool_idle_timeout(Duration::from_secs(60))
            // HTTP/1.1 cannot multiplex: keep enough warm sockets for concurrent peak submissions.
            .pool_max_idle_per_host(8)
            // Keep HTTP/2 PING enabled for HTTP/2 proxies or if the server re-enables h2.
            .http2_keep_alive_interval(Duration::from_secs(10))
            .http2_keep_alive_timeout(Duration::from_secs(30))
            .http2_keep_alive_while_idle(true)
            .redirect(reqwest::redirect::Policy::none())
            .cookie_provider(jar)
    }

    pub(crate) fn empty() -> Result<Self> {
        Self::new(Vec::new())
    }

    pub(crate) fn client(&self) -> &Client {
        &self.client
    }

    pub(crate) fn cookies(&self) -> Vec<SavedCookie> {
        self.jar.jwxt_cookies()
    }

    /// Persist cookies only when JWXT actually changed them, avoiding fsync on hot-path submits.
    pub(crate) fn persist_cookies(&self) -> Result<()> {
        if !self.jar.dirty.swap(false, Ordering::AcqRel) {
            return Ok(());
        }
        let cookies = self.cookies();
        if cookies.is_empty() {
            return Ok(());
        }
        if let Err(err) = save_cookies(cookies) {
            self.jar.dirty.store(true, Ordering::Release);
            return Err(err);
        }
        Ok(())
    }

    // Probe a protected page directly, without following another authentication cycle.
    // A successful login need not have any open election rounds.
    async fn verify_login(&self) -> Result<()> {
        let response = self
            .get_with_retry(
                &format!("{BASE_URL}/stdElectCourse.action"),
                HeaderMap::new(),
                None,
            )
            .await?;
        reject_redirect(&response, "访问选课通道")?;
        if response.status() != StatusCode::OK {
            bail!("选课通道返回 HTTP {}", response.status());
        }
        let body = response.text().await?;
        let password =
            scraper::Selector::parse("form input[type=password]").expect("constant selector");
        if scraper::Html::parse_document(&body)
            .select(&password)
            .next()
            .is_some()
        {
            bail!("选课通道仍返回密码表单");
        }
        Ok(())
    }

    pub(crate) async fn get_with_retry(
        &self,
        url: &str,
        headers: HeaderMap,
        extra_cookies: Option<&[(&str, &str)]>,
    ) -> Result<Response> {
        let mut last_error = None;
        for attempt in 0..RETRY_ATTEMPTS {
            match self
                .request(Method::GET, url, headers.clone(), extra_cookies)
                .send()
                .await
            {
                Ok(response) if !should_retry_status(response.status().as_u16()) => {
                    return Ok(response);
                }
                Ok(response) => last_error = response.error_for_status().err().map(Into::into),
                Err(error) => last_error = Some(error.into()),
            }
            if attempt + 1 < RETRY_ATTEMPTS {
                tokio::time::sleep(Duration::from_millis(200 * (1 << attempt))).await;
            }
        }
        Err(last_error.unwrap_or_else(|| anyhow!("请求失败")))
    }

    pub(crate) fn request(
        &self,
        method: Method,
        url: &str,
        headers: HeaderMap,
        extra_cookies: Option<&[(&str, &str)]>,
    ) -> reqwest::RequestBuilder {
        if let Some(extra) = extra_cookies
            && let Ok(url) = Url::parse(url)
        {
            for (name, value) in extra {
                self.jar
                    .add_cookie_str(&format!("{name}={value}; Path=/"), &url);
            }
        }
        self.client.request(method, url).headers(headers)
    }
}

pub(crate) async fn fetch_and_cache_channels(session: &Session) -> Result<Vec<ChannelEntry>> {
    let response = session
        .get_with_retry(
            &format!("{BASE_URL}/stdElectCourse.action"),
            HeaderMap::new(),
            None,
        )
        .await?;
    reject_redirect(&response, "选课通道")?;
    let body = response.text().await.context("读取通道列表失败")?;
    let channels = parse_channels(&body)?;
    save_channel_cache(&ChannelCache {
        fetched_at: now_fixed(),
        source_url: format!("{BASE_URL}/stdElectCourse.action"),
        channels: channels.clone(),
    })?;
    session.persist_cookies()?;
    Ok(channels)
}

pub(crate) async fn refresh_course_data(
    session: &mut Session,
    profile_id: &str,
) -> Result<CourseData> {
    // Commit the new page before any subsequent data/cache operation can fail.
    session.reload_page(profile_id).await?;

    let (lessons, counts) = tokio::join!(
        fetch_lesson_mapping(session, profile_id),
        fetch_lesson_counts(session, profile_id)
    );
    let mapping = build_lesson_mapping_cache(profile_id, lessons?);
    save_mapping_cache(profile_id, &mapping)?;

    let mut snapshot = None;
    if let Ok(counts) = counts {
        let value = build_lesson_count_snapshot(profile_id, counts);
        if save_count_snapshot(profile_id, &value).is_ok() {
            snapshot = Some(value);
        }
    }
    let mut from_cache = false;
    if snapshot.is_none()
        && let Ok(value) = load_count_snapshot(profile_id)
    {
        snapshot = Some(value);
        from_cache = true;
    }
    session.persist_cookies()?;
    Ok(CourseData {
        mapping,
        counts: snapshot,
        counts_from_cache: from_cache,
    })
}

/// Warm `connections` parallel TCP+TLS sockets via lightweight static HEAD requests.
/// Does not touch defaultPage (no token rotation) or Struts2/Tomcat business actions.
pub(crate) async fn prewarm(client: &Client, connections: usize) -> Result<()> {
    let url = format!("{BASE_URL}{PREWARM_PATH}");
    let count = connections.clamp(1, 4);
    let mut set = tokio::task::JoinSet::new();
    for _ in 0..count {
        let client = client.clone();
        let url = url.clone();
        set.spawn(async move {
            let response = client
                .head(&url)
                .timeout(Duration::from_secs(2))
                .send()
                .await?;
            reject_redirect(&response, "连接预热")?;
            response
                .error_for_status()?
                .bytes()
                .await
                .context("排空预热响应失败")?;
            Ok::<(), anyhow::Error>(())
        });
    }
    let mut first_err = None;
    let mut any_ok = false;
    while let Some(res) = set.join_next().await {
        match res {
            Ok(Ok(())) => any_ok = true,
            Ok(Err(e)) => {
                if first_err.is_none() {
                    first_err = Some(e);
                }
            }
            Err(e) => {
                if first_err.is_none() {
                    first_err = Some(e.into());
                }
            }
        }
    }
    if any_ok {
        Ok(())
    } else {
        Err(first_err.unwrap_or_else(|| anyhow!("预热失败")))
    }
}

/// 一个"已打开的选课页面"，对应浏览器里的 `defaultPage` 标签页。
///
/// 2026-12 实测确认：`elecSessionTime` 在服务端 `HttpSession` 中为全局单槽位存储；
/// 同会话的多个 `batchOperator` POST 可并行执行且互不冲突。
struct ElectionPage {
    profile_id: String,
    token: String,
    opened_at: Instant,
    generation: u64,
}

/// Immutable, cloneable submission capability bound to one `elecSessionTime` generation.
/// Allows multiple intents to send concurrent HTTP POSTs without blocking the Executor actor.
#[derive(Clone)]
pub(crate) struct Submitter {
    client: Client,
    token: String,
    generation: u64,
}

impl Submitter {
    pub(crate) fn generation(&self) -> u64 {
        self.generation
    }

    pub(crate) async fn submit(&self, profile: &str, lesson: &str, select: bool) -> Result<String> {
        let token = if select {
            self.token.as_str()
        } else {
            "undefined"
        };
        batch_operate(&self.client, profile, lesson, token, select).await
    }
}

impl Session {
    pub(crate) fn invalidate_election(&mut self) {
        self.election = None;
        self.generation += 1;
    }

    pub(crate) fn invalidate_if_generation(&mut self, generation: u64) -> bool {
        if self
            .election
            .as_ref()
            .is_some_and(|page| page.generation == generation)
        {
            self.invalidate_election();
            true
        } else {
            false
        }
    }

    pub(crate) fn election_ready(&self, profile: &str) -> bool {
        self.election
            .as_ref()
            .is_some_and(|page| page.profile_id == profile)
    }

    pub(crate) fn submitter(&self, profile: &str) -> Option<Submitter> {
        self.election
            .as_ref()
            .filter(|page| page.profile_id == profile)
            .map(|page| Submitter {
                client: self.client.clone(),
                token: page.token.clone(),
                generation: page.generation,
            })
    }

    /// Restricted read capability: shared login/connection pool, no page or write methods.
    pub(crate) fn count_reader(&self, profile: &str) -> CountReader {
        CountReader {
            client: self.client.clone(),
            profile: profile.into(),
        }
    }

    /// Always opens a fresh page, even for the current profile.
    pub(crate) async fn select_profile(&mut self, profile: &str) -> Result<()> {
        self.reload_page(profile).await?;
        Ok(())
    }

    // The sole defaultPage request + state transition. Invalid before the first await,
    // so errors and cancellation cannot leave a locally stale page behind.
    async fn reload_page(&mut self, profile_id: &str) -> Result<String> {
        self.invalidate_election();
        let started = Instant::now();
        let mut url = Url::parse(&format!("{BASE_URL}/stdElectCourse!defaultPage.action"))?;
        url.query_pairs_mut()
            .append_pair("electionProfile.id", profile_id);
        let response = self
            .get_with_retry(url.as_str(), HeaderMap::new(), None)
            .await?;
        reject_redirect(&response, "defaultPage")?;
        let body = response
            .error_for_status()?
            .text()
            .await
            .context("读取 defaultPage 失败")?;
        let token = parse_elec_session_time(&body)?;
        self.generation += 1;
        self.election = Some(ElectionPage {
            profile_id: profile_id.into(),
            token,
            opened_at: Instant::now(),
            generation: self.generation,
        });
        eprintln!(
            "计时：打开选课页面 {}ms（含 GET 重试）",
            started.elapsed().as_millis()
        );
        Ok(body)
    }

    pub(crate) async fn prepare_election(&mut self, profile_id: &str) -> Result<()> {
        if let Some(page) = &self.election
            && page.profile_id == profile_id
        {
            eprintln!(
                "复用已打开的选课页面（age {:.1}s）",
                page.opened_at.elapsed().as_secs_f64()
            );
            return Ok(());
        }
        self.reload_page(profile_id).await?;
        Ok(())
    }
}

#[derive(Clone)]
pub(crate) struct CountReader {
    client: Client,
    profile: String,
}

impl CountReader {
    pub(crate) async fn fetch(&self) -> Result<HashMap<String, LessonCount>> {
        let mut url = Url::parse(&format!("{BASE_URL}/stdElectCourse!queryStdCount.action"))?;
        url.query_pairs_mut()
            .append_pair("profileId", &self.profile);
        let response = self
            .client
            .get(url)
            .timeout(Duration::from_secs(10))
            .send()
            .await?;
        reject_redirect(&response, "名额查询")?;
        let body = response.error_for_status()?.text().await?;
        parse_count_payload(&body)
    }
}

pub(crate) async fn query_class_schedule_html(
    session: &Session,
    semester_id: &str,
) -> Result<String> {
    let entry = fetch_class_schedule_entry_html(session, semester_id).await?;
    let student_id = parse_unique_std_id(&entry)?;
    let html = fetch_class_schedule_table_html(session, semester_id, &student_id).await?;
    session.persist_cookies()?;
    Ok(html)
}

/// 页面生命周期由 Session 内部更新，不向调用方暴露 token。
pub(crate) async fn fetch_elected_lesson_ids(
    session: &mut Session,
    profile_id: &str,
) -> Result<HashMap<String, bool>> {
    let body = session.reload_page(profile_id).await?;
    Ok(parse_elected_ids(&body))
}

async fn fetch_lesson_mapping(session: &Session, profile_id: &str) -> Result<Vec<Lesson>> {
    let mut url = Url::parse(&format!("{BASE_URL}/stdElectCourse!data.action"))?;
    url.query_pairs_mut().append_pair("profileId", profile_id);
    let raw = fetch_payload(session, url.as_str()).await?;
    tokio::task::spawn_blocking(move || parse_lesson_payload(&raw))
        .await
        .context("课程映射解析任务异常")?
}

async fn fetch_lesson_counts(
    session: &Session,
    profile_id: &str,
) -> Result<HashMap<String, LessonCount>> {
    let mut url = Url::parse(&format!("{BASE_URL}/stdElectCourse!queryStdCount.action"))?;
    url.query_pairs_mut().append_pair("profileId", profile_id);
    let raw = fetch_payload(session, url.as_str()).await?;
    tokio::task::spawn_blocking(move || parse_count_payload(&raw))
        .await
        .context("容量解析任务异常")?
}

async fn fetch_payload(session: &Session, url: &str) -> Result<String> {
    let response = session.get_with_retry(url, HeaderMap::new(), None).await?;
    reject_redirect(&response, "接口")?;
    response
        .error_for_status()?
        .text()
        .await
        .context("读取接口响应失败")
}

async fn batch_operate(
    client: &Client,
    profile_id: &str,
    lesson_id: &str,
    elec_session_time: &str,
    select_mode: bool,
) -> Result<String> {
    let operator = if select_mode {
        format!("{lesson_id}:true:0")
    } else {
        format!("{lesson_id}:false")
    };
    let mut referer_url = Url::parse(&format!("{BASE_URL}/stdElectCourse!defaultPage.action"))?;
    referer_url
        .query_pairs_mut()
        .append_pair("electionProfile.id", profile_id);
    let mut headers = HeaderMap::new();
    headers.insert(
        "x-requested-with",
        HeaderValue::from_static("XMLHttpRequest"),
    );
    headers.insert(REFERER, HeaderValue::from_str(referer_url.as_str())?);
    let mut url = Url::parse(&format!("{BASE_URL}/stdElectCourse!batchOperator.action"))?;
    url.query_pairs_mut()
        .append_pair("profileId", profile_id)
        .append_pair("elecSessionTime", elec_session_time);
    let started = Instant::now();
    let result = async {
        let response = client
            .post(url)
            .headers(headers)
            .form(&[("operator0", operator.as_str())])
            .send()
            .await
            .map_err(reqwest::Error::without_url)
            .context("发送选课请求失败")?;
        reject_redirect(&response, "选课提交")?;
        response
            .error_for_status()
            .map_err(reqwest::Error::without_url)?
            .text()
            .await
            .map_err(reqwest::Error::without_url)
            .context("读取选课响应失败")
    }
    .await;
    eprintln!(
        "计时：POST 完整响应 {}ms{}",
        started.elapsed().as_millis(),
        if result.is_err() { "（失败）" } else { "" }
    );
    result
}

async fn fetch_class_schedule_entry_html(session: &Session, semester_id: &str) -> Result<String> {
    let mut headers = HeaderMap::new();
    headers.insert(ACCEPT, HeaderValue::from_static("text/html, */*; q=0.01"));
    headers.insert(
        ACCEPT_LANGUAGE,
        HeaderValue::from_static("en,zh-CN;q=0.9,zh;q=0.8"),
    );
    headers.insert(
        "x-requested-with",
        HeaderValue::from_static("XMLHttpRequest"),
    );
    headers.insert(
        REFERER,
        HeaderValue::from_static(
            "https://jwxt.shmtu.edu.cn/shmtu/home!childmenus.action?menu.id=10841&security.categoryId=1",
        ),
    );
    let response = session
        .get_with_retry(
            &format!("{BASE_URL}/courseTableForStd.action"),
            headers,
            Some(&[("semester.id", semester_id)]),
        )
        .await?;
    reject_redirect(&response, "课表入口")?;
    response
        .error_for_status()?
        .text()
        .await
        .context("读取课表入口页失败")
}

async fn fetch_class_schedule_table_html(
    session: &Session,
    semester_id: &str,
    student_id: &str,
) -> Result<String> {
    let mut headers = HeaderMap::new();
    headers.insert(ACCEPT, HeaderValue::from_static("*/*"));
    headers.insert(
        ACCEPT_LANGUAGE,
        HeaderValue::from_static("en,zh-CN;q=0.9,zh;q=0.8"),
    );
    headers.insert(
        ORIGIN,
        HeaderValue::from_static("https://jwxt.shmtu.edu.cn"),
    );
    headers.insert(
        REFERER,
        HeaderValue::from_static("https://jwxt.shmtu.edu.cn/shmtu/courseTableForStd.action"),
    );
    headers.insert(
        "x-requested-with",
        HeaderValue::from_static("XMLHttpRequest"),
    );
    let response = session
        .request(
            Method::POST,
            &format!("{BASE_URL}/courseTableForStd!courseTable.action"),
            headers,
            Some(&[("semester.id", semester_id)]),
        )
        .form(&[
            ("ignoreHead", "1"),
            ("setting.kind", "std"),
            ("startWeek", "1"),
            ("semester.id", semester_id),
            ("ids", student_id),
        ])
        .send()
        .await
        .context("请求课表详情失败")?;
    reject_redirect(&response, "课表详情")?;
    response
        .error_for_status()?
        .text()
        .await
        .context("读取课表详情失败")
}

/// A protected request returned to CAS or the authentication gateway.
#[derive(Debug)]
pub(crate) struct LoginLost;

impl std::fmt::Display for LoginLost {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("登录已失效：被重定向到登录页")
    }
}

impl std::error::Error for LoginLost {}

pub(crate) fn login_lost(error: &anyhow::Error) -> bool {
    error.chain().any(|cause| cause.is::<LoginLost>())
}

fn reject_redirect(response: &Response, operation: &str) -> Result<()> {
    if !response.status().is_redirection() {
        return Ok(());
    }
    let location = response
        .headers()
        .get(LOCATION)
        .and_then(|v| v.to_str().ok());
    Err(redirect_error(operation, location))
}

fn redirect_error(operation: &str, location: Option<&str>) -> anyhow::Error {
    let to_login = location
        .and_then(|location| Url::parse(location).ok())
        .is_some_and(|url| is_login_redirect(&url));
    if to_login {
        anyhow::Error::new(LoginLost).context(format!("{operation}失败"))
    } else {
        anyhow!("{operation} 被重定向，登录态或通道状态可能无效")
    }
}

fn parse_set_cookie(value: &str, url: &Url) -> Option<CookieUpdate> {
    let mut parts = value.split(';').map(str::trim);
    let (name, value) = parts.next()?.split_once('=')?;
    if name.is_empty() {
        return None;
    }
    let mut cookie = SavedCookie {
        name: name.to_string(),
        value: value.to_string(),
        domain: url.host_str().unwrap_or_default().to_string(),
        path: default_cookie_path(url),
        ..SavedCookie::default()
    };
    let mut max_age = None;
    for part in parts {
        if part.eq_ignore_ascii_case("httponly") {
            cookie.http_only = true;
        } else if part.eq_ignore_ascii_case("secure") {
            cookie.secure = true;
        } else if let Some((name, value)) = part.split_once('=') {
            match name.trim().to_ascii_lowercase().as_str() {
                "domain" => cookie.domain = value.trim().to_string(),
                "path" => cookie.path = value.trim().to_string(),
                "expires" => cookie.expires = DateTime::parse_from_rfc2822(value.trim()).ok(),
                "max-age" => max_age = value.trim().parse::<i64>().ok(),
                _ => {}
            }
        }
    }
    if max_age.is_some_and(|age| age <= 0)
        || cookie
            .expires
            .as_ref()
            .is_some_and(|expires| *expires <= now_fixed())
    {
        return Some(CookieUpdate::Delete {
            name: cookie.name,
            domain: cookie.domain,
            path: cookie.path,
        });
    }
    Some(CookieUpdate::Upsert(cookie))
}

fn cookie_key(name: &str, domain: &str, path: &str) -> String {
    format!("{name}\0{}\0{path}", domain.trim_start_matches('.'))
}

fn default_cookie_path(url: &Url) -> String {
    url.path()
        .rsplit_once('/')
        .map(|(parent, _)| if parent.is_empty() { "/" } else { parent })
        .unwrap_or("/")
        .to_string()
}

fn cookie_header_value(cookie: &SavedCookie) -> Option<String> {
    if cookie.name.is_empty() || cookie.value.is_empty() {
        return None;
    }
    let mut parts = vec![format!("{}={}", cookie.name, cookie.value)];
    if !cookie.domain.is_empty() {
        parts.push(format!("Domain={}", cookie.domain));
    }
    if !cookie.path.is_empty() {
        parts.push(format!("Path={}", cookie.path));
    }
    if cookie.secure {
        parts.push("Secure".into());
    }
    if cookie.http_only {
        parts.push("HttpOnly".into());
    }
    if let Some(expires) = cookie.expires {
        parts.push(format!(
            "Expires={}",
            expires
                .with_timezone(&chrono::Utc)
                .format("%a, %d %b %Y %H:%M:%S GMT")
        ));
    }
    Some(parts.join("; "))
}

#[cfg(test)]
mod tests {
    use super::{Session, login_lost, parse_set_cookie, redirect_error};
    use course_election_login::Credentials;
    use reqwest::Url;

    #[test]
    fn only_redirects_to_a_login_page_mean_the_login_is_lost() {
        let cas = "https://sso.shmtu.edu.cn/cas/login?service=x";
        assert!(login_lost(&redirect_error("选课提交", Some(cas))));
        let gateway = "https://ng.shmtu.edu.cn/wengine-auth/login?from=x";
        assert!(login_lost(&redirect_error("名额查询", Some(gateway))));
        assert!(!login_lost(&redirect_error(
            "名额查询",
            Some("/shmtu/home.action")
        )));
        assert!(!login_lost(&redirect_error("名额查询", None)));
        assert!(!login_lost(&anyhow::anyhow!("operation timed out")));
    }

    #[test]
    fn host_only_cookie_keeps_response_host() {
        let url = Url::parse("https://jwxt.shmtu.edu.cn/shmtu/home.action").unwrap();
        let update = parse_set_cookie("JSESSIONID=value; Path=/shmtu; HttpOnly", &url).unwrap();
        let super::CookieUpdate::Upsert(cookie) = update else {
            panic!("unexpected deletion")
        };
        assert_eq!(cookie.domain, "jwxt.shmtu.edu.cn");
        assert_eq!(cookie.path, "/shmtu");
        assert!(cookie.http_only);
    }

    #[tokio::test]
    #[ignore = "requires a real credentials file and isolated working directory"]
    async fn live_cas_login_and_cookie_restore() {
        let path = std::env::var_os("COURSE_ELECTION_TEST_CREDENTIALS").unwrap();
        let session = Session::login(Credentials::read(std::path::Path::new(&path)).unwrap())
            .await
            .unwrap();
        assert!(session.cookies().iter().any(|c| c.name == "JSESSIONID"));
        let saved = crate::session_cache::load_saved_cookies().unwrap();
        assert!(
            saved
                .cookies
                .iter()
                .all(|c| c.domain.trim_start_matches('.') == "jwxt.shmtu.edu.cn")
        );
        Session::new(saved.cookies)
            .unwrap()
            .verify_login()
            .await
            .unwrap();
    }
}
