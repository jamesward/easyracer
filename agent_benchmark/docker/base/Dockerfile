# Shared base for every arm: system tools + Claude Code, nothing project
# specific. Arm images add only a language toolchain on top (each client's .template/Dockerfile).
FROM debian:trixie-slim

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      ca-certificates curl wget git jq unzip zip xz-utils procps less file \
      build-essential pkg-config libssl-dev python3 \
 && rm -rf /var/lib/apt/lists/*

# Docker CLI only (the daemon is the host's, reached through the mounted socket).
ARG DOCKER_VERSION=29.8.1
RUN curl -fsSL "https://download.docker.com/linux/static/stable/x86_64/docker-${DOCKER_VERSION}.tgz" \
  | tar -xz -C /usr/local/bin --strip-components=1 docker/docker

# scc: lines of code + cyclomatic complexity estimate, used by the harness to
# measure the finished workspace (not part of the agent's task).
ARG SCC_VERSION=4.1.0
RUN curl -fsSL "https://github.com/boyter/scc/releases/download/v${SCC_VERSION}/scc_Linux_x86_64.tar.gz" \
  | tar -xz -C /usr/local/bin scc

# The repository's .github/scripts/verify.sh (the harness adds it to the build
# context), for the agent to check its work with.
COPY verify.sh /usr/local/bin/easyracer-verify
RUN chmod 755 /usr/local/bin/easyracer-verify

RUN useradd --create-home --uid 1000 --shell /bin/bash agent \
 && mkdir -p /workspace && chown agent:agent /workspace
USER agent
ENV PATH=/home/agent/.local/bin:$PATH

ARG CLAUDE_VERSION=2.1.285
RUN curl -fsSL https://claude.ai/install.sh | bash -s "${CLAUDE_VERSION}" \
 && claude --version

WORKDIR /workspace
