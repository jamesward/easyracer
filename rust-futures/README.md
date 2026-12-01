Rust + futures
--------------

Rust implementation that uses the `futures` crate's combinators (`select_ok`, `select`, `join`, `try_join_all`,
`FuturesUnordered`, `buffer_unordered`) for concurrency, `reqwest` for HTTP, and Tokio only as the executor and timer.

Build:
```
cargo build --release
```

Run one scenario against a scenario server (scenario 3 opens 10,000 connections, so raise the open file limit first,
for example `ulimit -n 16000`):
```
./target/release/rust_futures 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh ./target/release/rust_futures
```
