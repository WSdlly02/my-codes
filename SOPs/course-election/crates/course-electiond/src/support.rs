pub(crate) use course_election_login::JWXT_BASE as BASE_URL;
pub(crate) const RETRY_ATTEMPTS: usize = 3;

pub(crate) fn should_retry_status(status: u16) -> bool {
    matches!(status, 408 | 429 | 500 | 502 | 503 | 504)
}

pub(crate) fn normalize_index_key(input: &str) -> String {
    input.trim().to_lowercase()
}
