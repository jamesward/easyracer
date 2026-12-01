Use Kotlin 2.4.21 on JDK 17 with kotlinx.coroutines for concurrency (`org.jetbrains.kotlinx:kotlinx-coroutines-core:1.11.0`
on Maven Central) and the Ktor client with its Java engine for HTTP (`io.ktor:ktor-client-core:3.6.1` and
`io.ktor:ktor-client-java:3.6.1`, with `org.slf4j:slf4j-simple:2.0.20` for logging). Use a Kotlin script to avoid build
tool overhead: write the client as a single `.main.kts` file that declares its dependencies with `@file:DependsOn`, and
run it with `kotlin <name>.main.kts`. Script dependency resolution reads only Maven POMs, so depend on the JVM artifacts
of these multiplatform libraries (`kotlinx-coroutines-core-jvm`, `ktor-client-core-jvm`, `ktor-client-java-jvm`).
