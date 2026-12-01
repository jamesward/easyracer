# Swift 6.4 from swift.org's Debian 13 toolchain (checked against a pinned SHA-256), unpacked under
# /opt/swift, with the runtime and build libraries swift.org's Debian 13 image installs. SwiftPM's caches are per
# user (under the agent's home), so they start empty.
ARG BASE
FROM ${BASE}
USER root
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      binutils-gold libicu-dev libcurl4-openssl-dev libedit-dev libsqlite3-dev libncurses-dev libpython3-dev \
      libxml2-dev uuid-dev tzdata libstdc++-14-dev \
 && rm -rf /var/lib/apt/lists/*
ARG SWIFT_VERSION=6.4.3
ARG SWIFT_SHA256=a0b8191b1e2b9ba4b4a610094f7b62624b1e67f2b85d2e55f2de2e801201fdd1
RUN curl -fsSL -o /tmp/swift.tar.gz \
      "https://download.swift.org/swift-${SWIFT_VERSION}-release/debian13/swift-${SWIFT_VERSION}-RELEASE/swift-${SWIFT_VERSION}-RELEASE-debian13.tar.gz" \
 && echo "${SWIFT_SHA256}  /tmp/swift.tar.gz" | sha256sum -c - \
 && mkdir -p /opt/swift && tar -xzf /tmp/swift.tar.gz -C /opt/swift --strip-components=1 \
 && chmod -R a+rX /opt/swift && rm /tmp/swift.tar.gz
ENV PATH=/opt/swift/usr/bin:$PATH
USER agent
RUN swift --version
