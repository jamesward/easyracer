# JDK 25 and JRuby (the official binary tarball). Gems install into the agent user's home.
ARG BASE
FROM eclipse-temurin:25-jdk AS jdk
FROM ${BASE}
USER root
COPY --from=jdk /opt/java/openjdk /opt/java/openjdk
ARG JRUBY_VERSION=10.1.3.0
ARG JRUBY_SHA256=3d76fe1fce6aa9f56fd7efb1015a9db95a0aa6f95fe9ec868f9e75d9ddc1871c
RUN curl -fsSL -o /tmp/jruby.tar.gz "https://repo1.maven.org/maven2/org/jruby/jruby-dist/${JRUBY_VERSION}/jruby-dist-${JRUBY_VERSION}-bin.tar.gz" \
 && echo "${JRUBY_SHA256}  /tmp/jruby.tar.gz" | sha256sum -c - \
 && tar -xzf /tmp/jruby.tar.gz -C /opt && rm /tmp/jruby.tar.gz \
 && ln -s /opt/jruby-${JRUBY_VERSION} /opt/jruby
ENV JAVA_HOME=/opt/java/openjdk
# The JRuby install is root-owned, so `gem install` and `bundle install` go to the agent's home.
ENV GEM_HOME=/home/agent/.gem/jruby
# Likewise for JRuby's startup class-data archive (AppCDS), which it writes on first run.
ENV JRUBY_JSA_HOME=/home/agent/.cache/jruby
ENV PATH=/home/agent/.gem/jruby/bin:/opt/jruby/bin:/opt/java/openjdk/bin:$PATH
USER agent
RUN java -version && jruby -v && jruby -S gem -v && jruby -S bundle -v
