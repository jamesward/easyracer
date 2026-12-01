Use Rust 1.99 (edition 2021) with the `futures` crate 0.3 for concurrency, and `reqwest` 0.13 for HTTP. Use `tokio` 1.45
(with the `rt-multi-thread` and `time` features) only as the async runtime and timer that `reqwest` needs, not for its
concurrency utilities. Build and run it as a Cargo binary package with `cargo run --release`.
