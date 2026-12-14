pub(crate) const BASE_URL: &str = "https://jwxt.shmtu.edu.cn/shmtu";
pub(crate) const RETRY_ATTEMPTS: usize = 3;
pub(crate) const DEFAULT_TIMEOUT_SECS: u64 = 10;

pub(crate) fn should_retry_status(status: u16) -> bool {
    matches!(status, 408 | 429 | 500 | 502 | 503 | 504)
}

pub(crate) fn normalize_index_key(input: &str) -> String {
    input.trim().to_lowercase()
}

pub(crate) fn split_teachers(input: &str) -> Vec<String> {
    input
        .split([',', '，'])
        .map(str::trim)
        .filter(|item| !item.is_empty())
        .map(ToOwned::to_owned)
        .collect()
}

pub(crate) fn urlencoding(input: &str) -> String {
    let mut out = String::new();
    for byte in input.bytes() {
        match byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'_' | b'.' | b'~' => {
                out.push(byte as char)
            }
            b' ' => out.push('+'),
            _ => out.push_str(&format!("%{byte:02X}")),
        }
    }
    out
}
