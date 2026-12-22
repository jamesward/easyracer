# Blood 0.0.19 (the blood command and its precompiled standard library), with the Clang and lld it links with.
# Packages such as http are fetched by blood into a per-user, initially empty cache.
ARG BASE
FROM ${BASE}
USER root
RUN apt-get update \
 && apt-get install -y --no-install-recommends clang lld \
 && rm -rf /var/lib/apt/lists/*
USER agent
ARG BLOOD_VERSION=0.0.19
# install.sh verifies the release archive against its SHA256SUMS.txt before extracting it.
RUN curl -fsSL -o /tmp/install.sh "https://raw.githubusercontent.com/anomalyco/blood/v${BLOOD_VERSION}/tools/install/install.sh" \
 && sh /tmp/install.sh --version "${BLOOD_VERSION}" && rm /tmp/install.sh
ENV PATH=/home/agent/.blood/bin:$PATH
RUN blood --version && clang --version
