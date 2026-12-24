mod api;
mod daemon;
mod http;
mod parser;
mod runtime;
mod session_cache;

use course_election_core::cache::Cache;
use std::{process::ExitCode, sync::LazyLock};

static CACHE: LazyLock<Cache> = LazyLock::new(|| Cache::new("cache"));

#[tokio::main]
async fn main() -> ExitCode {
    match daemon::run().await {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("{error:#}");
            ExitCode::FAILURE
        }
    }
}
