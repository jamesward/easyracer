# Erlang/OTP 27 and Elixir 1.18 from Debian trixie's packages; the client needs nothing else.
ARG BASE
FROM ${BASE}
USER root
ARG ERLANG_VERSION=1:27.3.4.1+dfsg-1+deb13u4
ARG ELIXIR_VERSION=1.18.3.dfsg-1
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      erlang-base=${ERLANG_VERSION} erlang-crypto=${ERLANG_VERSION} erlang-inets=${ERLANG_VERSION} \
      erlang-parsetools=${ERLANG_VERSION} erlang-public-key=${ERLANG_VERSION} erlang-tools=${ERLANG_VERSION} \
      elixir=${ELIXIR_VERSION} \
 && rm -rf /var/lib/apt/lists/*
ENV LANG=C.UTF-8
USER agent
RUN elixir --version && mix --version
