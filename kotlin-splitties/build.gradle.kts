plugins {
    application
    kotlin("jvm") version "2.4.21"
}

java {
    toolchain {
        languageVersion.set(JavaLanguageVersion.of(17))
    }
}

repositories {
    mavenCentral()
}

application {
    mainClass.set("MainKt")
}

dependencies {
    implementation("org.jetbrains.kotlinx:kotlinx-coroutines-core:1.11.0")
    implementation("io.ktor:ktor-client-core:3.6.1")
    implementation("io.ktor:ktor-client-java:3.6.1")
    implementation("com.louiscad.splitties:splitties-coroutines:3.0.0")
    runtimeOnly("org.slf4j:slf4j-simple:2.0.20")
}
