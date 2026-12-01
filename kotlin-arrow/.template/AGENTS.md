Use Kotlin 2.4.21 on JDK 17, with Arrow Fx Coroutines (`io.arrow-kt:arrow-fx-coroutines-jvm:2.3.0.1` on Maven Central)
and kotlinx.coroutines (`org.jetbrains.kotlinx:kotlinx-coroutines-core-jvm:1.11.0`) for concurrency, and the Ktor
client with the Java engine (`io.ktor:ktor-client-core-jvm:3.6.1` and `io.ktor:ktor-client-java-jvm:3.6.1`, with
`org.slf4j:slf4j-simple:2.0.20` for logging) for HTTP. No build tool: write the client as a single Kotlin script,
`main.main.kts`, that declares its dependencies with `@file:DependsOn("group:artifact:version")`, and run it with
`kotlin main.main.kts`.
