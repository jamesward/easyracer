Use JDK 25 and Jox for structured concurrency (`com.softwaremill.jox:structured:0.6.0` on Maven Central, which needs
`--enable-preview`), with the JDK's `java.net.http.HttpClient` for HTTP. Use JBang to avoid build tool overhead:
declare the dependency with `//DEPS com.softwaremill.jox:structured:0.6.0` and enable preview features with
`//JAVA_OPTIONS --enable-preview` and `//COMPILE_OPTIONS --enable-preview --release 25` in the source file, and run it
with `jbang`.
