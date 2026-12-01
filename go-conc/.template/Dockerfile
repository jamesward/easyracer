# Go 1.26 only: the client builds with the go command, with no other build tool.
ARG BASE
FROM ${BASE}
USER root
ARG GO_VERSION=1.26.11
ARG GO_SHA256=9849f4e04ee35303714e34fbc3ac8ab44ea3e448a95aa182f91e3b9b79c710ec
RUN curl -fsSL -o /tmp/go.tar.gz "https://go.dev/dl/go${GO_VERSION}.linux-amd64.tar.gz" \
 && echo "${GO_SHA256}  /tmp/go.tar.gz" | sha256sum -c - \
 && tar -xzf /tmp/go.tar.gz -C /usr/local && rm /tmp/go.tar.gz
ENV PATH=/usr/local/go/bin:/home/agent/go/bin:$PATH
# Use the installed Go; don't download a newer toolchain.
ENV GOTOOLCHAIN=local
USER agent
RUN go version
