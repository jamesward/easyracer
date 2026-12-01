# JDK 25 and JBang, which runs single-file Java programs that declare their dependencies in //DEPS comments.
ARG BASE
FROM eclipse-temurin:25-jdk AS jdk
FROM ${BASE}
USER root
COPY --from=jdk /opt/java/openjdk /opt/java/openjdk
ARG JBANG_VERSION=0.143.0
RUN curl -fsSL -o /tmp/jbang.zip "https://github.com/jbangdev/jbang/releases/download/v${JBANG_VERSION}/jbang-${JBANG_VERSION}.zip" \
 && unzip -q /tmp/jbang.zip -d /opt && rm /tmp/jbang.zip \
 && ln -s /opt/jbang-${JBANG_VERSION}/bin/jbang /usr/local/bin/jbang
ENV JAVA_HOME=/opt/java/openjdk
ENV PATH=/opt/java/openjdk/bin:$PATH
# Use the installed JDK; don't check for JBang updates.
ENV JBANG_NO_VERSION_CHECK=true
USER agent
RUN java -version && jbang version
