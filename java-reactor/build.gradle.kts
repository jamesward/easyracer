plugins {
    application
}

java {
    toolchain {
        languageVersion = JavaLanguageVersion.of(25)
    }
}

dependencies {
    implementation("io.projectreactor.netty:reactor-netty-http:1.4.0")
}

application {
    mainClass.set("Main")
}
