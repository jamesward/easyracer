Use Scala 3.10.1 on JDK 21, with Pekko Streams for concurrency (`org.apache.pekko::pekko-stream:2.0.0` on Maven
Central), the pekko-http model for requests and responses (`org.apache.pekko::pekko-http:2.0.1`), and async-http-client
for HTTP (`org.asynchttpclient:async-http-client:3.0.14`). Use Scala CLI to avoid build tool overhead: declare the
Scala version and dependencies with `//> using scala 3.10.1` and `//> using dep ...` directives in the source file, and
run it with `scala-cli run`.
