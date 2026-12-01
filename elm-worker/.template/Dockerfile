# Elm 0.19.1 (the official Linux binary) and Node.js 22 with npm, which runs the compiled Elm workers.
ARG BASE
FROM node:22.21.1-trixie-slim AS node
FROM ${BASE}
USER root
COPY --from=node /usr/local/bin/node /usr/local/bin/node
COPY --from=node /usr/local/lib/node_modules /usr/local/lib/node_modules
RUN ln -s ../lib/node_modules/npm/bin/npm-cli.js /usr/local/bin/npm \
 && ln -s ../lib/node_modules/npm/bin/npx-cli.js /usr/local/bin/npx
ARG ELM_VERSION=0.19.1
RUN curl -fsSL "https://github.com/elm/compiler/releases/download/${ELM_VERSION}/binary-for-linux-64-bit.gz" \
  | gunzip > /usr/local/bin/elm \
 && chmod 755 /usr/local/bin/elm
USER agent
ENV NPM_CONFIG_PREFIX=/home/agent/.npm-global
ENV PATH=/home/agent/.npm-global/bin:$PATH
RUN node --version && npm --version && elm --version
