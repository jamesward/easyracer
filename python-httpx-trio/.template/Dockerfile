# Debian trixie's Python 3.13 (from the base image) and uv, which creates a venv and installs packages into it per user.
ARG BASE
FROM ghcr.io/astral-sh/uv:0.13.10 AS uv
FROM ${BASE}
USER root
COPY --from=uv /uv /uvx /usr/local/bin/
# Use the system Python; don't download a uv-managed one.
ENV UV_PYTHON_DOWNLOADS=never
USER agent
RUN python3 --version && uv --version
