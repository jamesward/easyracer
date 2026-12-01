# JDK 21 and the Clojure CLI, which runs programs from source with dependencies declared in deps.edn.
ARG BASE
FROM eclipse-temurin:21-jdk AS jdk
FROM ${BASE}
USER root
COPY --from=jdk /opt/java/openjdk /opt/java/openjdk
ENV JAVA_HOME=/opt/java/openjdk
ENV PATH=/opt/java/openjdk/bin:$PATH
ARG CLOJURE_VERSION=1.12.7.1681
RUN curl -fsSL -o /tmp/linux-install.sh "https://github.com/clojure/brew-install/releases/download/${CLOJURE_VERSION}/linux-install.sh" \
 && bash /tmp/linux-install.sh && rm /tmp/linux-install.sh
USER agent
RUN java -version && clojure --version
