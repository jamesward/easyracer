Use JDK 25 and Diesel (`com.github.tonivade:diesel:0.14` on Maven Central), a library that composes programs from
effect interfaces annotated with `@Diesel`, with an annotation processor in the same artifact that generates the DSL;
use the JDK's `java.net.http.HttpClient` for HTTP. Use JBang to avoid build tool overhead: declare the dependency with
`//DEPS com.github.tonivade:diesel:0.14` and turn on annotation processing, which JDK 25 doesn't run by default, with
`//COMPILE_OPTIONS -proc:full` in the source file, and run it with `jbang`.
