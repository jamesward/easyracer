Use Scala 3.10.1 on JDK 21, with Gears for structured concurrency (`ch.epfl.lamp::gears:0.3.1` on Maven Central) and
async-http-client for HTTP (`org.asynchttpclient:async-http-client:3.0.15`). Use Scala CLI to avoid build tool
overhead: declare the Scala version and dependencies with `//> using scala 3.10.1` and `//> using dep ...` directives
in the source file, and run it with `scala-cli run`.
