//! Only navigation follows redirects. Never forward a form body, even on 307/308.
use super::{CAS_HOST, JWXT_BASE};
use anyhow::{Context, Result, ensure};
use reqwest::{Client, ClientBuilder, Response, Url, header::LOCATION, redirect::Policy};

const MAX_REDIRECTS: usize = 20;

pub(super) struct Navigation {
    pub client: Client,
    hops: usize,
}

impl Navigation {
    pub fn new(builder: ClientBuilder) -> Result<Self> {
        Ok(Self {
            client: builder.redirect(Policy::none()).build()?,
            hops: 0,
        })
    }

    pub async fn entry(&mut self) -> Result<Response> {
        let response = self
            .client
            .get(format!("{JWXT_BASE}/home.action"))
            .send()
            .await
            .map_err(reqwest::Error::without_url)
            .context("请求教务登录入口失败")?;
        self.follow(response).await
    }

    pub async fn follow(&mut self, mut response: Response) -> Result<Response> {
        while response.status().is_redirection() {
            self.hops += 1;
            ensure!(
                self.hops <= MAX_REDIRECTS,
                "登录跳转超过 {MAX_REDIRECTS} 次"
            );
            let location = response
                .headers()
                .get(LOCATION)
                .context("登录跳转缺少 Location")?
                .to_str()?;
            let next = destination(response.url(), location)?;
            response = self
                .client
                .get(next)
                .send()
                .await
                .map_err(reqwest::Error::without_url)
                .context("请求登录跳转页面失败")?;
        }
        Ok(response)
    }
}

fn destination(base: &Url, location: &str) -> Result<Url> {
    let mut url = base.join(location)?;
    url.set_fragment(None);
    // Some school callbacks still advertise HTTP. Never send the ticket in clear text.
    let school = url
        .host_str()
        .is_some_and(|h| h == "shmtu.edu.cn" || h.ends_with(".shmtu.edu.cn"));
    if school && url.scheme() == "http" {
        url.set_scheme("https")
            .map_err(|_| anyhow::anyhow!("无法升级登录跳转到 HTTPS"))?;
    }
    ensure!(
        url.scheme() == "https"
            && url.host().is_some()
            && url.username().is_empty()
            && url.password().is_none(),
        "登录跳转必须使用不含凭据的 HTTPS 地址"
    );
    // No assumption about the gateway, path, order, or the CAS service parameter.
    let mut tickets = url.query_pairs().filter(|(key, _)| key == "ticket");
    if let Some((_, ticket)) = tickets.next() {
        ensure!(
            school && url.port().is_none(),
            "拒绝将 CAS ticket 发送到校外地址或非标准端口"
        );
        ensure!(
            !ticket.is_empty() && tickets.next().is_none(),
            "CAS ticket 为空或重复"
        );
    }
    Ok(url)
}

/// Detect known login entrances on protected requests. This does not constrain navigation.
pub fn is_login_redirect(url: &Url) -> bool {
    url.host_str() == Some(CAS_HOST)
        || (url.host_str() == Some("ng.shmtu.edu.cn") && url.path() == "/wengine-auth/login")
}

pub(super) fn safe_url(url: &Url) -> String {
    format!(
        "{}{}",
        url.origin().ascii_serialization(),
        url.path().split(';').next().unwrap_or_default()
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn routes_are_not_tied_to_a_gateway_or_service_path() {
        let base = Url::parse("https://jwxt.shmtu.edu.cn/shmtu/home.action").unwrap();
        for path in [
            "https://ng.shmtu.edu.cn/wengine-auth/login?from=x&id=y&path=z",
            "https://relay.example.org/connect?service=opaque",
            "/another/login#section",
            "https://ng.shmtu.edu.cn/wengine-auth/login?cas_login=true&ticket=opaque",
            "http://jwxt.shmtu.edu.cn/shmtu/home.action;jsessionid=x?ticket=opaque",
        ] {
            let next = destination(&base, path).unwrap();
            assert_eq!(next.scheme(), "https");
            assert!(next.fragment().is_none());
        }
    }

    #[test]
    fn no_cleartext_userinfo_or_untrusted_ticket_destination() {
        let base = Url::parse("https://sso.shmtu.edu.cn/cas/login").unwrap();
        for path in [
            "file:///tmp/local",
            "http://relay.example.org/",
            "https://user:pass@ng.shmtu.edu.cn/",
            "https://notshmtu.edu.cn/?ticket=secret",
            "https://ng.shmtu.edu.cn:8443/?ticket=secret",
            "/?ticket=",
            "/?ticket=a&ticket=b",
        ] {
            assert!(destination(&base, path).is_err());
        }
    }
}
