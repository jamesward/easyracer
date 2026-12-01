use crate::url;
use reqwest::Client;

// Race 2 concurrent requests
pub async fn scenario_1(client: &Client, base: &str) -> String {
    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 1, "")).send().await?.error_for_status()?.text().await
    }

    tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = req(client, base) => result,
        else => "all failed".to_string(),
    }
}

// Race 2 concurrent requests, where one produces a connection error
pub async fn scenario_2(client: &Client, base: &str) -> String {
    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 2, "")).send().await?.error_for_status()?.text().await
    }

    tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = req(client, base) => result,
        else => "all failed".to_string(),
    }
}

// Race 10,000 concurrent requests, where one produces a connection error
pub async fn scenario_3(client: &Client, base: &str) -> String {
    use tokio::task::JoinSet;

    async fn req(client: Client, url: String) -> Result<String, reqwest::Error> {
        client.get(url).send().await?.error_for_status()?.text().await
    }

    let mut set = JoinSet::new();
    for _ in 0..10_000 {
        set.spawn(req(client.clone(), url(base, 3, "")));
    }

    // returning drops the JoinSet, which aborts the losing tasks
    while let Some(result) = set.join_next().await {
        if let Ok(Ok(text)) = result {
            return text;
        }
    }

    "all failed".to_string()
}

// Race 2 concurrent requests but 1 of them should have a 1 second timeout
pub async fn scenario_4(client: &Client, base: &str) -> String {
    use std::time::Duration;
    use tokio::time::{timeout, Instant};

    let start = Instant::now();

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 4, "")).send().await?.error_for_status()?.text().await
    }

    async fn req_with_timeout(client: &Client, base: &str, start: Instant) -> Result<String, ()> {
        match timeout(Duration::from_secs(1), req(client, base)).await {
            Ok(result) => result.map_err(|e| eprintln!("scenario 4: request with timeout failed after {:?}: {}", start.elapsed(), e)),
            Err(_) => {
                eprintln!("scenario 4: request with timeout timed out after {:?}", start.elapsed());
                Err(())
            }
        }
    }

    let result = tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = req_with_timeout(client, base, start) => result,
        else => "all failed".to_string(),
    };
    eprintln!("scenario 4: won after {:?}", start.elapsed());
    result
}

// Race 2 concurrent requests where a non-200 response is a loser
pub async fn scenario_5(client: &Client, base: &str) -> String {
    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 5, "")).send().await?.error_for_status()?.text().await
    }

    tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = req(client, base) => result,
        else => "all failed".to_string(),
    }
}

// Race 3 concurrent requests where a non-200 response is a loser
pub async fn scenario_6(client: &Client, base: &str) -> String {
    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 6, "")).send().await?.error_for_status()?.text().await
    }

    tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = req(client, base) => result,
        Ok(result) = req(client, base) => result,
        else => "all failed".to_string(),
    }
}

// Start a request, wait at least 3 seconds then start a second request (hedging)
pub async fn scenario_7(client: &Client, base: &str) -> String {
    use std::time::Duration;
    use tokio::time::sleep;

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 7, "")).send().await?.error_for_status()?.text().await
    }

    async fn hedge_req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        sleep(Duration::from_secs(3)).await;
        req(client, base).await
    }

    tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = hedge_req(client, base) => result,
        else => "all failed".to_string(),
    }
}

// Race 2 concurrent requests that "use" a resource which is obtained and released through other requests
pub async fn scenario_8(client: &Client, base: &str) -> String {
    async fn get(client: &Client, base: &str, query: String) -> Result<String, reqwest::Error> {
        client.get(url(base, 8, &query)).send().await?.error_for_status()?.text().await
    }

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        let id = get(client, base, "open".to_string()).await?;
        let result = get(client, base, format!("use={}", id)).await;
        let _ = get(client, base, format!("close={}", id)).await;
        result
    }

    tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = req(client, base) => result,
        else => "all failed".to_string(),
    }
}

// Make 10 concurrent requests where some return a 200 response with part of the answer
pub async fn scenario_9(client: &Client, base: &str) -> String {
    use tokio::task::JoinSet;
    use tokio::time::Instant;

    async fn req(client: Client, url: String) -> Result<(String, Instant), reqwest::Error> {
        let text = client.get(url).send().await?.error_for_status()?.text().await?;
        Ok((text, Instant::now()))
    }

    let mut set = JoinSet::new();
    for _ in 0..10 {
        set.spawn(req(client.clone(), url(base, 9, "")));
    }

    let mut parts: Vec<(String, Instant)> = set.join_all().await.into_iter().filter_map(|r| r.ok()).collect();
    parts.sort_by_key(|(_, at)| *at);
    parts.into_iter().map(|(text, _)| text).collect()
}

// A computationally heavy task run in parallel to another task, and then cancelled
pub async fn scenario_10(client: &Client, base: &str) -> String {
    use rand::distr::{Alphanumeric, SampleString};
    use sha2::{Digest, Sha512};
    use std::time::Duration;
    use tokio::time::{sleep, Instant};
    use tokio_util::sync::CancellationToken;

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);
    let cores = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(1);

    // Part 1: while the request is open, keep every core busy; stop when its connection closes.
    let blocker = async {
        let token = CancellationToken::new();
        // cancels the workers when this future ends or is dropped
        let _guard = token.clone().drop_guard();
        for _ in 0..cores {
            let token = token.clone();
            tokio::task::spawn_blocking(move || {
                let mut bytes = [0u8; 64];
                while !token.is_cancelled() {
                    let digest = Sha512::digest(bytes);
                    bytes.copy_from_slice(&digest);
                }
            });
        }
        let _ = client.get(url(base, 10, &id)).send().await;
    };

    // Part 2: every second, report the process load (0 to 1 across all cores) until a 20x response.
    let reporter = async {
        fn cpu_seconds() -> f64 {
            let stat = procfs::process::Process::myself().and_then(|p| p.stat()).unwrap();
            (stat.utime + stat.stime) as f64 / procfs::ticks_per_second() as f64
        }

        let mut last_cpu = cpu_seconds();
        let mut last_at = Instant::now();
        loop {
            sleep(Duration::from_secs(1)).await;
            let cpu = cpu_seconds();
            let at = Instant::now();
            let load = ((cpu - last_cpu) / (at - last_at).as_secs_f64() / cores as f64).clamp(0.0, 1.0);
            eprintln!("scenario 10: load {:.3} over {:?} ({} cores)", load, at - last_at, cores);
            last_cpu = cpu;
            last_at = at;

            let response = match client.get(url(base, 10, &format!("{}={}", id, load))).send().await {
                Ok(response) => response,
                Err(e) => return format!("load report failed: {}", e),
            };
            let status = response.status();
            if status.is_success() {
                return response.text().await.unwrap_or_else(|e| e.to_string());
            } else if !status.is_redirection() {
                return format!("{}: {}", status, response.text().await.unwrap_or_default());
            }
        }
    };

    let (_, result) = tokio::join!(blocker, reporter);
    result
}

// Race a request with another race of 2 requests
pub async fn scenario_11(client: &Client, base: &str) -> String {
    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 11, "")).send().await?.error_for_status()?.text().await
    }

    async fn inner_race(client: &Client, base: &str) -> Result<String, ()> {
        tokio::select! {
            Ok(result) = req(client, base) => Ok(result),
            Ok(result) = req(client, base) => Ok(result),
            else => Err(()),
        }
    }

    tokio::select! {
        Ok(result) = req(client, base) => result,
        Ok(result) = inner_race(client, base) => result,
        else => "all failed".to_string(),
    }
}

// A racer is cancelled while it waits to retry, and the code after the race waits for the loser's cleanup
pub async fn scenario_12(client: &Client, base: &str) -> String {
    use rand::distr::{Alphanumeric, SampleString};
    use reqwest::header::RETRY_AFTER;
    use reqwest::StatusCode;
    use std::time::Duration;
    use tokio::time::sleep;
    use tokio_util::sync::CancellationToken;

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);

    // Racer 1: retries after Retry-After until it gets a 200; when it stops, including when it's cancelled, its
    // cleanup makes the release request, and it hasn't stopped until that response arrives.
    async fn racer_1(client: &Client, base: &str, id: &str, cancelled: CancellationToken) -> Option<String> {
        let attempts = async {
            loop {
                let response = client.get(url(base, 12, &format!("attempt={}", id))).send().await.ok()?;
                if response.status() == StatusCode::SERVICE_UNAVAILABLE {
                    let seconds = response.headers().get(RETRY_AFTER)
                        .and_then(|v| v.to_str().ok())
                        .and_then(|v| v.trim().parse::<u64>().ok())
                        .unwrap_or(1);
                    sleep(Duration::from_secs(seconds)).await;
                } else if response.status().is_success() {
                    return response.text().await.ok();
                } else {
                    return None;
                }
            }
        };
        let result = tokio::select! {
            _ = cancelled.cancelled() => None,
            result = attempts => result,
        };
        // cleanup
        if let Ok(response) = client.get(url(base, 12, &format!("release={}", id))).send().await {
            let _ = response.text().await;
        }
        result
    }

    async fn racer_2(client: &Client, base: &str, id: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 12, id)).send().await?.error_for_status()?.text().await
    }

    let cancel_racer_1 = CancellationToken::new();
    let racer_1 = racer_1(client, base, &id, cancel_racer_1.clone());
    let racer_2 = racer_2(client, base, &id);
    tokio::pin!(racer_1);
    tokio::pin!(racer_2);

    enum First {
        Racer1(Option<String>),
        Racer2(Result<String, reqwest::Error>),
    }
    let first = tokio::select! {
        result = &mut racer_1 => First::Racer1(result),
        result = &mut racer_2 => First::Racer2(result),
    };
    // The race is over once the loser has stopped, including its cleanup.
    let _winner = match first {
        First::Racer2(Ok(text)) => {
            cancel_racer_1.cancel();
            racer_1.await;
            Some(text)
        }
        First::Racer2(Err(_)) => racer_1.await,
        First::Racer1(result) => result,
    };

    match client.get(url(base, 12, &format!("after={}", id))).send().await {
        Ok(response) => response.text().await.unwrap_or_else(|e| e.to_string()),
        Err(e) => format!("after request failed: {}", e),
    }
}

// Bounded concurrency: 200 requests, at most 10 open at a time
pub async fn scenario_13(client: &Client, base: &str) -> String {
    use rand::distr::{Alphanumeric, SampleString};
    use std::sync::Arc;
    use tokio::sync::Semaphore;
    use tokio::task::JoinSet;

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);
    let open = Arc::new(Semaphore::new(10));
    let mut set = JoinSet::new();

    for _ in 0..200 {
        let permit = open.clone().acquire_owned().await.unwrap();
        let client = client.clone();
        let url = url(base, 13, &id);
        set.spawn(async move {
            let result = async { client.get(url).send().await?.error_for_status()?.text().await }.await;
            drop(permit);
            result
        });
    }

    while let Some(result) = set.join_next().await {
        match result {
            Ok(Ok(_)) => {}
            Ok(Err(e)) => return format!("request failed: {}", e),
            Err(e) => return format!("task failed: {}", e),
        }
    }

    match client.get(url(base, 13, &format!("result={}", id))).send().await {
        Ok(response) => response.text().await.unwrap_or_else(|e| e.to_string()),
        Err(e) => format!("result request failed: {}", e),
    }
}

// Bounded concurrency with timeouts: items 0 to 99, at most 10 open at a time, each request with a 1 second timeout
pub async fn scenario_14(client: &Client, base: &str) -> String {
    use rand::distr::{Alphanumeric, SampleString};
    use std::sync::Arc;
    use std::time::Duration;
    use tokio::sync::Semaphore;
    use tokio::task::JoinSet;
    use tokio::time::timeout;

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);
    let open = Arc::new(Semaphore::new(10));
    let mut set = JoinSet::new();

    for item in 0..100 {
        let open = open.clone();
        let client = client.clone();
        let url = url(base, 14, &format!("{}={}", id, item));
        set.spawn(async move {
            loop {
                let permit = open.acquire().await.unwrap();
                // a timeout drops (cancels) the request before its permit is released
                let result = timeout(Duration::from_secs(1), async {
                    client.get(url.as_str()).send().await?.error_for_status()?.text().await
                }).await;
                drop(permit);
                match result {
                    Ok(result) => return result,
                    Err(_) => continue,
                }
            }
        });
    }

    while let Some(result) = set.join_next().await {
        match result {
            Ok(Ok(_)) => {}
            Ok(Err(e)) => return format!("request failed: {}", e),
            Err(e) => return format!("task failed: {}", e),
        }
    }

    match client.get(url(base, 14, &format!("result={}", id))).send().await {
        Ok(response) => response.text().await.unwrap_or_else(|e| e.to_string()),
        Err(e) => format!("result request failed: {}", e),
    }
}

// 5 concurrent requests that all need to succeed: a failure cancels the others and ends the group
pub async fn scenario_15(client: &Client, base: &str) -> String {
    use rand::distr::{Alphanumeric, SampleString};
    use tokio::task::JoinSet;

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);
    let mut set = JoinSet::new();

    for _ in 0..5 {
        let client = client.clone();
        let url = url(base, 15, &id);
        set.spawn(async move { client.get(url).send().await?.error_for_status()?.text().await });
    }

    while let Some(result) = set.join_next().await {
        if !matches!(result, Ok(Ok(_))) {
            set.abort_all();
            break;
        }
    }
    // wait until every cancelled request has stopped
    while set.join_next().await.is_some() {}

    match client.get(url(base, 15, &format!("result={}", id))).send().await {
        Ok(response) => response.text().await.unwrap_or_else(|e| e.to_string()),
        Err(e) => format!("result request failed: {}", e),
    }
}
