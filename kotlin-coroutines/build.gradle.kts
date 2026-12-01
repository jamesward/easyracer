plugins {
    application
    kotlin("jvm") version "2.4.21"
}

repositories {
    mavenCentral()
}

kotlin {
    jvmToolchain(17)
}

application {
    mainClass.set("MainKt")
}

dependencies {
    implementation("org.jetbrains.kotlinx:kotlinx-coroutines-core:1.11.0")
    implementation("io.ktor:ktor-client-core:3.6.2")
    implementation("io.ktor:ktor-client-java:3.6.2")
    runtimeOnly("org.slf4j:slf4j-simple:2.0.20")
}
