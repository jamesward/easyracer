# .NET 9 SDK (with F# and `dotnet fsi`) and the .NET 8 runtime, installed with dotnet-install.sh.
# The same Dockerfile serves the dotnet (C#, net8.0) and fsharp-reactive (F#, net9.0) clients.
ARG BASE
FROM ${BASE}
USER root
ARG DOTNET_SDK_VERSION=9.0.321
ARG DOTNET_RUNTIME_VERSION=8.0.34
RUN apt-get update && apt-get install -y --no-install-recommends libicu76 && rm -rf /var/lib/apt/lists/* \
 && curl -fsSL -o /tmp/dotnet-install.sh https://builds.dotnet.microsoft.com/dotnet/scripts/v1/dotnet-install.sh \
 && bash /tmp/dotnet-install.sh --version "${DOTNET_SDK_VERSION}" --install-dir /usr/share/dotnet --no-path \
 && bash /tmp/dotnet-install.sh --runtime dotnet --version "${DOTNET_RUNTIME_VERSION}" --install-dir /usr/share/dotnet --no-path \
 && rm /tmp/dotnet-install.sh \
 && ln -s /usr/share/dotnet/dotnet /usr/local/bin/dotnet
ENV DOTNET_ROOT=/usr/share/dotnet
ENV DOTNET_CLI_TELEMETRY_OPTOUT=1
ENV DOTNET_NOLOGO=1
ENV DOTNET_SKIP_FIRST_TIME_EXPERIENCE=1
USER agent
RUN dotnet --info && dotnet --list-sdks && dotnet --list-runtimes
