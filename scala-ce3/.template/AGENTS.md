Use Scala 3.10.1 on JDK 21 with Cats Effect 3 for concurrency and the http4s Ember client for HTTP
(`org.http4s::http4s-ember-client:0.23.39` on Maven Central, which brings in Cats Effect), plus
`ch.qos.logback:logback-classic:1.6.8` for logging. Use Scala CLI to avoid build tool overhead: declare the Scala
version and dependencies with `//> using scala 3.10.1` and `//> using dep ...` directives in the source file, and run it
with `scala-cli run`.
