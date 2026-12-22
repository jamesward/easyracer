plugins {
    application
}

java {
    toolchain {
        languageVersion = JavaLanguageVersion.of(25)
    }
}

dependencies {
    implementation("io.projectreactor.netty:reactor-netty-http:1.4.1")
}

application {
    mainClass.set("Main")
}
