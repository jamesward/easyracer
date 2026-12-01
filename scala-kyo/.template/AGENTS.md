Use Scala 3.10.1 on JDK 25 with Kyo 1.0.0-RC7 for concurrency and its HTTP client (`io.getkyo::kyo-core:1.0.0-RC7`,
`io.getkyo::kyo-direct:1.0.0-RC7` and `io.getkyo::kyo-http:1.0.0-RC7` on Maven Central), plus
`io.getkyo::kyo-logging-slf4j:1.0.0-RC7` and `org.slf4j:slf4j-simple:2.0.20` for logging. Use Scala CLI to avoid build
tool overhead: declare the Scala version and dependencies with `//> using scala 3.10.1` and `//> using dep ...`
directives in the source file, and run it with `scala-cli run`.
