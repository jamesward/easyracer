# JDK 21 and scala-cli, which runs single-file Scala programs that declare their Scala version and dependencies in
# //> using directives. The Scala compiler and libraries are downloaded by the first run (part of the run).
ARG BASE
FROM eclipse-temurin:21-jdk AS jdk
FROM ${BASE}
USER root
COPY --from=jdk /opt/java/openjdk /opt/java/openjdk
ARG SCALA_CLI_VERSION=1.19.0
RUN curl -fsSL "https://github.com/VirtusLab/scala-cli/releases/download/v${SCALA_CLI_VERSION}/scala-cli-x86_64-pc-linux.gz" \
  | gzip -d > /usr/local/bin/scala-cli \
 && chmod +x /usr/local/bin/scala-cli
ENV JAVA_HOME=/opt/java/openjdk
ENV PATH=/opt/java/openjdk/bin:$PATH
USER agent
RUN java -version && scala-cli version --cli-version
