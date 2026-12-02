Java
----

Only the JDK: `java.util.concurrent` executors (`invokeAny`, `invokeAll`, virtual threads) and
`java.net.http.HttpClient`, without Structured Concurrency (`StructuredTaskScope`) or preview features. Each scenario
opens an `ExecutorService` in try-with-resources: `invokeAny` races tasks and cancels the losers, and `close()` waits
until every task has stopped.

Requires JDK 21 or later. There's no build step.

Run one scenario:
```
java Main.java 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh java Main.java
```
