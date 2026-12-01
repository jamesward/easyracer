Rust + Tokio
------------

Build:
```
cargo build --release
```

Run one scenario against a scenario server (scenario 3 opens 10,000 connections, so raise the open file limit first,
for example `ulimit -n 16000`):
```
./target/release/rust_tokio 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh ./target/release/rust_tokio
```
