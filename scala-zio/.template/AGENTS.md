Use Scala 3.10.1 on JDK 25 with ZIO 2 (`dev.zio::zio:2.1.26`) for concurrency, zio-http (`dev.zio::zio-http:3.12.0`)
for HTTP, and zio-direct (`dev.zio::zio-direct:1.0.0-RC7`) for direct-style ZIO code, all on Maven Central. Use
scala-cli to avoid build tool overhead: declare the Scala version and dependencies with `//> using scala 3.10.1` and
`//> using dep dev.zio::zio:2.1.26` (and so on) directives in the source file, and run it with `scala-cli run` (or
build a launcher with `scala-cli --power package`).
