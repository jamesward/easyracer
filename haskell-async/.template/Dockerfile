# GHC 9.6 and cabal-install, installed with ghcup under /opt. The cabal package index and store are per user
# (under the agent's home), so they start empty; the agent runs `cabal update` itself.
ARG BASE
FROM ${BASE}
USER root
RUN apt-get update \
 && apt-get install -y --no-install-recommends libgmp-dev libffi-dev libncurses-dev \
 && rm -rf /var/lib/apt/lists/*
ARG GHCUP_VERSION=0.2.7.0
ARG GHC_VERSION=9.6.7
ARG CABAL_VERSION=3.16.1.0
ENV GHCUP_INSTALL_BASE_PREFIX=/opt
RUN mkdir -p /opt/.ghcup/bin \
 && curl -fsSL -o /opt/.ghcup/bin/ghcup "https://downloads.haskell.org/~ghcup/${GHCUP_VERSION}/x86_64-linux-ghcup-${GHCUP_VERSION}" \
 && chmod 755 /opt/.ghcup/bin/ghcup \
 && /opt/.ghcup/bin/ghcup install ghc "${GHC_VERSION}" --set \
 && /opt/.ghcup/bin/ghcup install cabal "${CABAL_VERSION}" --set \
 && rm -rf /opt/.ghcup/cache /opt/.ghcup/tmp /opt/.ghcup/logs /root/.cabal /root/.cache /root/.config/cabal /root/.local/state/cabal \
 && chmod -R a+rX /opt/.ghcup
ENV PATH=/opt/.ghcup/bin:$PATH
USER agent
RUN ghc --version && cabal --version
