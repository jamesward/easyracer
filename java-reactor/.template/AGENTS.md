Use JDK 25 and Project Reactor for concurrency, with Reactor Netty's HTTP client for HTTP
(`io.projectreactor.netty:reactor-netty-http:1.4.0` on Maven Central, which brings in
`io.projectreactor:reactor-core:3.9.0`). Use JBang to avoid build tool overhead: declare the dependency with
`//DEPS io.projectreactor.netty:reactor-netty-http:1.4.0` in the source file, and run it with `jbang`.
