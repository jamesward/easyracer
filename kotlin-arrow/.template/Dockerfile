# JDK 17 and the Kotlin compiler, whose `kotlin` runner runs single-file `.main.kts` scripts that declare their
# dependencies in @file:DependsOn annotations.
ARG BASE
FROM eclipse-temurin:17-jdk AS jdk
FROM ${BASE}
USER root
COPY --from=jdk /opt/java/openjdk /opt/java/openjdk
ARG KOTLIN_VERSION=2.4.21
RUN curl -fsSL -o /tmp/kotlin.zip "https://github.com/JetBrains/kotlin/releases/download/v${KOTLIN_VERSION}/kotlin-compiler-${KOTLIN_VERSION}.zip" \
 && unzip -q /tmp/kotlin.zip -d /opt && rm /tmp/kotlin.zip \
 && mv /opt/kotlinc /opt/kotlinc-${KOTLIN_VERSION} \
 && ln -s /opt/kotlinc-${KOTLIN_VERSION}/bin/kotlin /usr/local/bin/kotlin \
 && ln -s /opt/kotlinc-${KOTLIN_VERSION}/bin/kotlinc /usr/local/bin/kotlinc
ENV JAVA_HOME=/opt/java/openjdk
ENV PATH=/opt/java/openjdk/bin:$PATH
USER agent
RUN java -version && kotlin -version
