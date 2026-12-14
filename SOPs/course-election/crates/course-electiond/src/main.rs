mod api;
mod daemon;
mod http;
mod login;
mod parser;
mod runtime;
mod session_cache;
mod support;

use std::process::ExitCode;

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
