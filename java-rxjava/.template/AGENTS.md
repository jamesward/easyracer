Use JDK 25 and RxJava 4 for concurrency (`io.reactivex.rxjava4:rxjava:4.0.0-alpha-10` on Maven Central), with the
JDK's `java.net.http.HttpClient` for HTTP. Use JBang to avoid build tool overhead: declare the dependency with
`//DEPS io.reactivex.rxjava4:rxjava:4.0.0-alpha-10` in the source file, and run it with `jbang`.
