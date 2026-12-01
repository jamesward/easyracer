Use Kotlin 2.4.21 on JDK 17, with Kotlin Flow from kotlinx.coroutines
(`org.jetbrains.kotlinx:kotlinx-coroutines-core:1.11.0` on Maven Central) for concurrency and the Ktor client with
the CIO engine (`io.ktor:ktor-client-cio-jvm:3.6.1`) for HTTP. No build tool: write the client as a single Kotlin
script, `main.main.kts`, that declares its dependencies with `@file:DependsOn("group:artifact:version")`, and run it
with `kotlin main.main.kts`.
