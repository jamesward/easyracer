use std::io::Write;
use std::time::Duration;

mod scenarios;
use scenarios::*;

// URL assembly: the scenario's URL from the base URL and the scenario number, plus a query string.
pub fn url(base: &str, scenario: u32, query: &str) -> String {
    if query.is_empty() {
        format!("{}/{}", base, scenario)
    } else {
        format!("{}/{}?{}", base, scenario, query)
    }
}

fn usage() -> ! {
    eprintln!("usage: rust_futures <scenario 1-15> <base url>");
    std::process::exit(2)
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    if args.len() != 3 {
        usage()
    }
    let scenario: u32 = args[1].parse().unwrap_or_else(|_| usage());
    if !(1..=15).contains(&scenario) {
        usage()
    }
    let base = args[2].trim_end_matches('/').to_string();

    // Tokio is only the executor (and timer) that reqwest needs; the scenarios use the futures crate's combinators.
    let runtime = tokio::runtime::Builder::new_multi_thread().enable_all().build().unwrap();

    let result = runtime.block_on(async move {
        // One HTTP client for the run, configured with library settings only. Scenario 3 opens 10,000 connections
        // at once, so idle connections aren't kept.
        let client = reqwest::Client::builder()
            .pool_max_idle_per_host(0)
            .connect_timeout(Duration::from_secs(30))
            .build()
            .unwrap();

        match scenario {
            1 => scenario_1(&client, &base).await,
            2 => scenario_2(&client, &base).await,
            3 => scenario_3(&client, &base).await,
            4 => scenario_4(&client, &base).await,
            5 => scenario_5(&client, &base).await,
            6 => scenario_6(&client, &base).await,
            7 => scenario_7(&client, &base).await,
            8 => scenario_8(&client, &base).await,
            9 => scenario_9(&client, &base).await,
            10 => scenario_10(&client, &base).await,
            11 => scenario_11(&client, &base).await,
            12 => scenario_12(&client, &base).await,
            13 => scenario_13(&client, &base).await,
            14 => scenario_14(&client, &base).await,
            _ => scenario_15(&client, &base).await,
        }
    });

    println!("{}", result);
    std::io::stdout().flush().unwrap();
    // Exit without waiting for tasks, threads or connections that are still around (for example scenario 10's workers).
    std::process::exit(0)
}
