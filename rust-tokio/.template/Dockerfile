# Rust 1.99.0 (rustc and cargo) only; crates are fetched by cargo into a per-user, initially empty CARGO_HOME.
ARG BASE
FROM rust:1.99.0-slim-trixie AS rust
FROM ${BASE}
USER root
COPY --from=rust /usr/local/rustup /usr/local/rustup
COPY --from=rust /usr/local/cargo /usr/local/cargo
RUN chmod -R a+rX /usr/local/rustup /usr/local/cargo
ENV RUSTUP_HOME=/usr/local/rustup
ENV PATH=/home/agent/.cargo/bin:/usr/local/cargo/bin:$PATH
USER agent
# Per-user CARGO_HOME, so the crate registry and cache start empty.
ENV CARGO_HOME=/home/agent/.cargo
RUN rustc --version && cargo --version
