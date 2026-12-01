Use Kotlin 2.4.21 on JDK 17, with kotlinx.coroutines (`org.jetbrains.kotlinx:kotlinx-coroutines-core-jvm:1.11.0` on
Maven Central) and Splitties Coroutines (`com.louiscad.splitties:splitties-coroutines-jvm:3.0.0`) for concurrency, and
the Ktor client with the Java engine (`io.ktor:ktor-client-java-jvm:3.6.1`) for HTTP. No build tool: write the client
as a single Kotlin script, `main.main.kts`, that declares its dependencies with
`@file:DependsOn("group:artifact:version")`, and run it with `kotlin main.main.kts`.
