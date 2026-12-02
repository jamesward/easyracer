Use JDK 25 with only the JDK: `java.util.concurrent` (for example `ExecutorService`, `Future`, `invokeAny`,
`invokeAll`, virtual threads) for concurrency, and `java.net.http.HttpClient` for HTTP. Don't use Structured
Concurrency (`StructuredTaskScope`) or `--enable-preview`. No build tool: run the client as a single source file
with plain `java Main.java`.
