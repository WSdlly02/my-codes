//! Shanghai Maritime University CAS authentication. Intermediate gateways may change.
//! Only the CAS login page is allowed to request credentials.
mod captcha;
mod credentials;
mod form;
mod navigation;

pub use credentials::Credentials;
pub use navigation::is_login_redirect;

use anyhow::{Context, Result, bail, ensure};
use captcha::CaptchaSolver;
use chrono::Utc;
use form::{LoginStep, parse_form, totp, totp_answer};
use navigation::{Navigation, safe_url};
use reqwest::header::{ORIGIN, REFERER};
use reqwest::{Client, ClientBuilder, Url};
use serde::Deserialize;
use std::fs::OpenOptions;
use std::io::Write;
use std::path::PathBuf;
use std::time::{SystemTime, UNIX_EPOCH};

pub const JWXT_BASE: &str = "https://jwxt.shmtu.edu.cn/shmtu";
const CAS_HOST: &str = "sso.shmtu.edu.cn";
const CAPTCHA_ATTEMPTS: usize = 3;

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct CaptchaChallenge {
    image: String,
    token: String,
    expires_at: i64,
}

/// Complete the CAS flow with a fresh cookie provider supplied by the caller.
/// The caller must verify access to the protected service before saving cookies.
pub async fn authenticate(credentials: Credentials, builder: ClientBuilder) -> Result<Client> {
    let generator = totp(&credentials.totp_base32)?;
    let solver = CaptchaSolver::new(credentials.api_key)?;
    let mut navigation = Navigation::new(builder)?;
    let mut response = navigation.entry().await?;
    let mut captcha_attempts = 0;
    let mut totp_attempts = 0;
    let mut previous_step = None;

    for _ in 0..12 {
        let url = response.url().clone();
        let status = response.status();
        if status == reqwest::StatusCode::UNAUTHORIZED && url.host_str() == Some(CAS_HOST) {
            bail!("CAS 拒绝认证（HTTP 401）");
        }
        let page = response.text().await.map_err(reqwest::Error::without_url)?;
        if let Some(reason) = login_page_error(status, &page) {
            let path = write_temp_file("login-error", "html", page.as_bytes())?;
            bail!(
                "{reason}: {status} {}，响应已保存到 {}",
                safe_url(&url),
                path.display()
            );
        }

        // A gateway may consume the ticket itself. A landing page is not proof of login.
        if captcha_attempts > 0 && url.host_str() != Some(CAS_HOST) {
            return Ok(navigation.client);
        }
        let mut form = parse_form(&url, &page)?;
        ensure!(
            captcha_attempts > 0 || form.step == LoginStep::Password,
            "未找到预期的 CAS 账号密码表单"
        );
        match form.step {
            LoginStep::Password => {
                if captcha_attempts > 0 && !is_captcha_rejection(&url) {
                    bail!("CAS 拒绝用户名或密码");
                }
                if captcha_attempts == CAPTCHA_ATTEMPTS {
                    bail!("验证码连续 {CAPTCHA_ATTEMPTS} 次识别错误");
                }
                captcha_attempts += 1;
                let challenge = fetch_captcha(&navigation.client, &url).await?;
                let answer = solver.solve(&challenge.image).await?;
                if Utc::now().timestamp_millis() >= challenge.expires_at {
                    bail!("验证码在提交前已过期");
                }
                form.fields.extend([
                    ("username".into(), credentials.username.clone()),
                    ("password".into(), credentials.password.clone()),
                    ("validateCode".into(), answer),
                    ("captchaToken".into(), challenge.token),
                ]);
            }
            LoginStep::Totp => {
                if totp_attempts == 2 {
                    bail!("CAS 连续两次拒绝动态口令，请检查 TOTP_BASE32 与系统时间");
                }
                totp_attempts += 1;
                form.fields.insert(
                    "token".into(),
                    totp_answer(&generator, &mut previous_step).await?,
                );
            }
            LoginStep::SelectTotp | LoginStep::TrustDevice => {}
        }
        let submitted = navigation
            .client
            .post(form.action)
            .header(ORIGIN, url.origin().ascii_serialization())
            .header(REFERER, url.as_str())
            .form(&form.fields)
            .send()
            .await
            .map_err(reqwest::Error::without_url)
            .context("提交 CAS 表单失败")?;
        response = navigation.follow(submitted).await?;
    }
    bail!("CAS 认证步骤过多")
}

fn login_page_error(status: reqwest::StatusCode, body: &str) -> Option<&'static str> {
    if body.contains("SSLHandshakeException") {
        Some(
            "服务端认证链路 TLS 握手失败（教务回调阶段为校验 CAS 失败），非本地密码或 TLS 配置错误",
        )
    } else if !status.is_success()
        || body.contains("服务器内部错误")
        || body.contains("class=\"actionError\"")
    {
        Some("登录页面返回服务端错误")
    } else {
        None
    }
}

async fn fetch_captcha(client: &Client, page_url: &Url) -> Result<CaptchaChallenge> {
    let url = page_url.join(&format!("captcha?_={}", Utc::now().timestamp_millis()))?;
    client
        .get(url)
        .header(REFERER, page_url.as_str())
        .send()
        .await
        .context("请求验证码失败")?
        .error_for_status()?
        .json()
        .await
        .context("解析验证码响应失败")
}

fn write_temp_file(kind: &str, extension: &str, body: &[u8]) -> Result<PathBuf> {
    let nonce = SystemTime::now().duration_since(UNIX_EPOCH)?.as_nanos();
    let path = std::env::temp_dir().join(format!(
        "course-election-{kind}-{}-{nonce}.{extension}",
        std::process::id()
    ));
    let mut options = OpenOptions::new();
    options.create_new(true).write(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut file = options
        .open(&path)
        .with_context(|| format!("创建临时文件失败: {}", path.display()))?;
    file.write_all(body)?;
    Ok(path)
}

fn is_captcha_rejection(url: &Url) -> bool {
    url.host_str() == Some(CAS_HOST)
        && url.path() == "/cas/login"
        && url.query_pairs().any(|(key, _)| key == "captchaError")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn detects_server_tls_failure_even_with_http_200() {
        for status in [
            reqwest::StatusCode::OK,
            reqwest::StatusCode::INTERNAL_SERVER_ERROR,
        ] {
            assert!(
                login_page_error(
                    status,
                    "javax.net.ssl.SSLHandshakeException: Received fatal alert: handshake_failure"
                )
                .unwrap()
                .contains("TLS")
            );
        }
        assert!(login_page_error(reqwest::StatusCode::OK, "服务器内部错误").is_some());
        assert!(login_page_error(reqwest::StatusCode::OK, "normal page").is_none());
        assert_eq!(
            safe_url(
                &Url::parse(
                    "https://jwxt.shmtu.edu.cn/shmtu/home.action;jsessionid=secret?ticket=secret"
                )
                .unwrap()
            ),
            "https://jwxt.shmtu.edu.cn/shmtu/home.action"
        );
    }

    #[tokio::test]
    #[ignore = "fetches the public sign-in page without credentials"]
    async fn live_login_form() {
        let mut navigation = Navigation::new(Client::builder().cookie_store(true)).unwrap();
        let response = navigation.entry().await.unwrap();
        let url = response.url().clone();
        let html = response.text().await.unwrap();
        let form = parse_form(&url, &html).unwrap();
        assert_eq!(form.step, LoginStep::Password);
    }
}
