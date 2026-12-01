# JDK 25 only: the client runs as a single source file, with no build tool.
ARG BASE
FROM eclipse-temurin:25-jdk AS jdk
FROM ${BASE}
USER root
COPY --from=jdk /opt/java/openjdk /opt/java/openjdk
ENV JAVA_HOME=/opt/java/openjdk
ENV PATH=/opt/java/openjdk/bin:$PATH
USER agent
RUN java -version
