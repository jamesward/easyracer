Use Scala 3.10.1 on JDK 25 with Ox (`com.softwaremill.ox::core:1.1.1`) for structured concurrency and sttp client 3
(`com.softwaremill.sttp.client3::core:3.11.0`) for HTTP, both on Maven Central. Use scala-cli to avoid build tool
overhead: declare the Scala version and dependencies with `//> using scala 3.10.1` and
`//> using dep com.softwaremill.ox::core:1.1.1` (and so on) directives in the source file, and run it with
`scala-cli run` (or build a launcher with `scala-cli --power package`).
