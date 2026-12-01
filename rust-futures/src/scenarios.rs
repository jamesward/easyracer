use crate::url;
use reqwest::Client;

// Race 2 concurrent requests
pub async fn scenario_1(client: &Client, base: &str) -> String {
    use futures::future::{select_ok, FutureExt};

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 1, "")).send().await?.error_for_status()?.text().await
    }

    // select_ok resolves with the first success and drops (cancels) the other racers
    match select_ok([req(client, base).boxed(), req(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// Race 2 concurrent requests, where one produces a connection error
pub async fn scenario_2(client: &Client, base: &str) -> String {
    use futures::future::{select_ok, FutureExt};

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 2, "")).send().await?.error_for_status()?.text().await
    }

    match select_ok([req(client, base).boxed(), req(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// Race 10,000 concurrent requests, where one produces a connection error
pub async fn scenario_3(client: &Client, base: &str) -> String {
    use futures::stream::{FuturesUnordered, StreamExt};

    async fn req(client: &Client, url: &str) -> Result<String, reqwest::Error> {
        client.get(url).send().await?.error_for_status()?.text().await
    }

    let url = url(base, 3, "");
    let mut reqs: FuturesUnordered<_> = (0..10_000).map(|_| req(client, &url)).collect();

    // returning drops `reqs`, which cancels the losing requests
    let mut last_error = None;
    while let Some(result) = reqs.next().await {
        match result {
            Ok(text) => return text,
            Err(e) => last_error = Some(e),
        }
    }

    format!("all failed: {:?}", last_error)
}

// Race 2 concurrent requests but 1 of them should have a 1 second timeout
pub async fn scenario_4(client: &Client, base: &str) -> String {
    use futures::future::{select, select_ok, Either, FutureExt};
    use std::time::Duration;

    async fn req(client: &Client, base: &str) -> Result<String, String> {
        async { client.get(url(base, 4, "")).send().await?.error_for_status()?.text().await }
            .await
            .map_err(|e| e.to_string())
    }

    async fn req_with_timeout(client: &Client, base: &str) -> Result<String, String> {
        let request = req(client, base).boxed();
        let timeout = tokio::time::sleep(Duration::from_secs(1)).boxed();
        match select(request, timeout).await {
            Either::Left((result, _timeout)) => result,
            Either::Right(((), request)) => {
                // cancel the timed-out request
                drop(request);
                Err("timed out".to_string())
            }
        }
    }

    match select_ok([req(client, base).boxed(), req_with_timeout(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// Race 2 concurrent requests where a non-200 response is a loser
pub async fn scenario_5(client: &Client, base: &str) -> String {
    use futures::future::{select_ok, FutureExt};

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 5, "")).send().await?.error_for_status()?.text().await
    }

    match select_ok([req(client, base).boxed(), req(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// Race 3 concurrent requests where a non-200 response is a loser
pub async fn scenario_6(client: &Client, base: &str) -> String {
    use futures::future::{select_ok, FutureExt};

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 6, "")).send().await?.error_for_status()?.text().await
    }

    match select_ok([req(client, base).boxed(), req(client, base).boxed(), req(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// Start a request, wait at least 3 seconds then start a second request (hedging)
pub async fn scenario_7(client: &Client, base: &str) -> String {
    use futures::future::{select_ok, FutureExt};
    use std::time::Duration;

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 7, "")).send().await?.error_for_status()?.text().await
    }

    async fn hedge_req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        tokio::time::sleep(Duration::from_secs(3)).await;
        req(client, base).await
    }

    match select_ok([req(client, base).boxed(), hedge_req(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// Race 2 concurrent requests that "use" a resource which is obtained and released through other requests
pub async fn scenario_8(client: &Client, base: &str) -> String {
    use futures::future::{select_ok, FutureExt};

    async fn get(client: &Client, base: &str, query: String) -> Result<String, reqwest::Error> {
        client.get(url(base, 8, &query)).send().await?.error_for_status()?.text().await
    }

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        let id = get(client, base, "open".to_string()).await?;
        let result = get(client, base, format!("use={}", id)).await;
        if let Err(e) = get(client, base, format!("close={}", id)).await {
            eprintln!("scenario 8: close failed: {}", e);
        }
        result
    }

    match select_ok([req(client, base).boxed(), req(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// Make 10 concurrent requests where some return a 200 response with part of the answer
pub async fn scenario_9(client: &Client, base: &str) -> String {
    use futures::stream::{FuturesUnordered, StreamExt};

    async fn req(client: &Client, url: &str) -> Result<String, reqwest::Error> {
        client.get(url).send().await?.error_for_status()?.text().await
    }

    let url = url(base, 9, "");
    let reqs: FuturesUnordered<_> = (0..10).map(|_| req(client, &url)).collect();

    // FuturesUnordered yields results in the order the requests completed
    reqs.filter_map(|result| async move { result.ok() }).collect::<Vec<String>>().await.concat()
}

// A computationally heavy task run in parallel to another task, and then cancelled
pub async fn scenario_10(client: &Client, base: &str) -> String {
    use futures::future::join;
    use rand::distr::{Alphanumeric, SampleString};
    use sha2::{Digest, Sha512};
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Arc;
    use std::time::{Duration, Instant};

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);
    let cores = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(1);

    // Part 1: while the request is open, keep every core busy; stop when its connection closes.
    let blocker = async {
        // stops the workers when this future ends or is dropped
        struct StopOnDrop(Arc<AtomicBool>);
        impl Drop for StopOnDrop {
            fn drop(&mut self) {
                self.0.store(true, Ordering::Relaxed);
            }
        }

        let stop = Arc::new(AtomicBool::new(false));
        let _stop_on_drop = StopOnDrop(stop.clone());
        for _ in 0..cores {
            let stop = stop.clone();
            std::thread::spawn(move || {
                let mut bytes = [0u8; 64];
                while !stop.load(Ordering::Relaxed) {
                    let digest = Sha512::digest(bytes);
                    bytes.copy_from_slice(&digest);
                }
            });
        }
        match client.get(url(base, 10, &id)).send().await {
            Ok(response) if !response.status().is_success() => {
                eprintln!("scenario 10: blocking request: {}", response.status())
            }
            Ok(_) => {}
            Err(e) => eprintln!("scenario 10: blocking request: {}", e),
        }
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
            tokio::time::sleep(Duration::from_secs(1)).await;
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

    let (_, result) = join(blocker, reporter).await;
    result
}

// Race a request with another race of 2 requests
pub async fn scenario_11(client: &Client, base: &str) -> String {
    use futures::future::{select_ok, FutureExt};

    async fn req(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 11, "")).send().await?.error_for_status()?.text().await
    }

    async fn inner_race(client: &Client, base: &str) -> Result<String, reqwest::Error> {
        select_ok([req(client, base).boxed(), req(client, base).boxed()]).await.map(|(text, _losers)| text)
    }

    match select_ok([req(client, base).boxed(), inner_race(client, base).boxed()]).await {
        Ok((text, _losers)) => text,
        Err(e) => format!("all failed: {}", e),
    }
}

// A racer is cancelled while it waits to retry, and the code after the race waits for the loser's cleanup
pub async fn scenario_12(client: &Client, base: &str) -> String {
    use futures::channel::oneshot;
    use futures::future::{select, Either, FutureExt};
    use rand::distr::{Alphanumeric, SampleString};
    use reqwest::header::RETRY_AFTER;
    use reqwest::StatusCode;
    use std::time::Duration;

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);

    // Racer 1: retries after Retry-After until it gets a 200; when it stops, including when it's cancelled, its
    // cleanup makes the release request, and it hasn't stopped until that response arrives.
    async fn racer_1(client: &Client, base: &str, id: &str, cancelled: oneshot::Receiver<()>) -> Result<String, String> {
        let attempts = async {
            loop {
                let response = client
                    .get(url(base, 12, &format!("attempt={}", id)))
                    .send()
                    .await
                    .map_err(|e| e.to_string())?;
                let status = response.status();
                if status == StatusCode::SERVICE_UNAVAILABLE {
                    let seconds = response
                        .headers()
                        .get(RETRY_AFTER)
                        .and_then(|v| v.to_str().ok())
                        .and_then(|v| v.trim().parse::<u64>().ok())
                        .unwrap_or(1);
                    tokio::time::sleep(Duration::from_secs(seconds)).await;
                } else if status.is_success() {
                    return response.text().await.map_err(|e| e.to_string());
                } else {
                    return Err(format!("attempt: {}", status));
                }
            }
        };
        // a cancel signal (or its sender being dropped) drops the attempts
        let result = match select(attempts.boxed(), cancelled).await {
            Either::Left((result, _)) => result,
            Either::Right((_, attempts)) => {
                drop(attempts);
                Err("cancelled".to_string())
            }
        };
        // cleanup
        match client.get(url(base, 12, &format!("release={}", id))).send().await {
            Ok(response) => {
                if !response.status().is_success() {
                    eprintln!("scenario 12: release: {}", response.status());
                }
                let _ = response.text().await;
            }
            Err(e) => eprintln!("scenario 12: release failed: {}", e),
        }
        result
    }

    async fn racer_2(client: &Client, base: &str, id: &str) -> Result<String, reqwest::Error> {
        client.get(url(base, 12, id)).send().await?.error_for_status()?.text().await
    }

    let (cancel_racer_1, cancelled) = oneshot::channel();
    let racer_1 = racer_1(client, base, &id, cancelled).boxed();
    let racer_2 = racer_2(client, base, &id).boxed();

    // The race is over once the loser has stopped, including its cleanup.
    let winner = match select(racer_1, racer_2).await {
        Either::Right((Ok(text), racer_1)) => {
            let _ = cancel_racer_1.send(());
            let _ = racer_1.await;
            Ok(text)
        }
        Either::Right((Err(_), racer_1)) => racer_1.await,
        Either::Left((Ok(text), racer_2)) => {
            drop(racer_2);
            Ok(text)
        }
        Either::Left((Err(_), racer_2)) => racer_2.await.map_err(|e| e.to_string()),
    };
    if let Err(e) = winner {
        eprintln!("scenario 12: no winner: {}", e);
    }

    match client.get(url(base, 12, &format!("after={}", id))).send().await {
        Ok(response) => {
            let status = response.status();
            let text = response.text().await.unwrap_or_else(|e| e.to_string());
            if status.is_success() { text } else { format!("{}: {}", status, text) }
        }
        Err(e) => format!("after request failed: {}", e),
    }
}

// Bounded concurrency: 200 requests, at most 10 open at a time
pub async fn scenario_13(client: &Client, base: &str) -> String {
    use futures::stream::{self, StreamExt};
    use rand::distr::{Alphanumeric, SampleString};

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);
    let url_13 = url(base, 13, &id);

    // buffer_unordered keeps at most 10 requests open, and opens the next as soon as one completes
    let results: Vec<Result<String, reqwest::Error>> = stream::iter(0..200)
        .map(|_| async { client.get(url_13.as_str()).send().await?.error_for_status()?.text().await })
        .buffer_unordered(10)
        .collect()
        .await;
    if let Some(Err(e)) = results.into_iter().find(|r| r.is_err()) {
        return format!("request failed: {}", e);
    }

    match client.get(url(base, 13, &format!("result={}", id))).send().await {
        Ok(response) => {
            let status = response.status();
            let text = response.text().await.unwrap_or_else(|e| e.to_string());
            if status.is_success() { text } else { format!("{}: {}", status, text) }
        }
        Err(e) => format!("result request failed: {}", e),
    }
}

// Bounded concurrency with timeouts: items 0 to 99, at most 10 open at a time, each request with a 1 second timeout
pub async fn scenario_14(client: &Client, base: &str) -> String {
    use futures::future::{select, Either, FutureExt};
    use futures::stream::{self, StreamExt};
    use rand::distr::{Alphanumeric, SampleString};
    use std::time::Duration;

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);

    // each item makes one request at a time, so buffer_unordered(10) keeps at most 10 requests open
    let item = |item: u32| {
        let url = url(base, 14, &format!("{}={}", id, item));
        async move {
            loop {
                let request = async { client.get(url.as_str()).send().await?.error_for_status()?.text().await }.boxed();
                let timeout = tokio::time::sleep(Duration::from_secs(1)).boxed();
                match select(request, timeout).await {
                    Either::Left((result, _timeout)) => return result,
                    // a timeout drops (cancels) the request, then the item is requested again
                    Either::Right(((), request)) => drop(request),
                }
            }
        }
    };

    let results: Vec<Result<String, reqwest::Error>> =
        stream::iter(0..100).map(item).buffer_unordered(10).collect().await;
    if let Some(Err(e)) = results.into_iter().find(|r| r.is_err()) {
        return format!("request failed: {}", e);
    }

    match client.get(url(base, 14, &format!("result={}", id))).send().await {
        Ok(response) => {
            let status = response.status();
            let text = response.text().await.unwrap_or_else(|e| e.to_string());
            if status.is_success() { text } else { format!("{}: {}", status, text) }
        }
        Err(e) => format!("result request failed: {}", e),
    }
}

// 5 concurrent requests that all need to succeed: a failure cancels the others and ends the group
pub async fn scenario_15(client: &Client, base: &str) -> String {
    use futures::future::try_join_all;
    use rand::distr::{Alphanumeric, SampleString};

    let id = Alphanumeric.sample_string(&mut rand::rng(), 8);
    let url_15 = url(base, 15, &id);

    // try_join_all ends with the first failure, dropping (cancelling) the other requests
    let reqs = (0..5).map(|_| async { client.get(url_15.as_str()).send().await?.error_for_status()?.text().await });
    if let Err(e) = try_join_all(reqs).await {
        eprintln!("scenario 15: group failed: {}", e);
    }

    match client.get(url(base, 15, &format!("result={}", id))).send().await {
        Ok(response) => {
            let status = response.status();
            let text = response.text().await.unwrap_or_else(|e| e.to_string());
            if status.is_success() { text } else { format!("{}: {}", status, text) }
        }
        Err(e) => format!("result request failed: {}", e),
    }
}
