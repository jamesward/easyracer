# Easy Racer --- Java Diesel

A Java implementation of the [Easy
Racer](https://github.com/tonivade/easyracer) concurrency scenarios
using [Diesel](https://github.com/tonivade/diesel), a Java library for
composing and interpreting programs with structured-concurrency-style
operations.

Easy Racer exercises concurrent request racing, loser cancellation,
resource management, hedged requests, error handling, and CPU-bound work
cancellation. This module implements the scenarios against the Easy
Racer HTTP server.

## Requirements

-   **JDK 25**
-   **Docker**, to run the scenario server
-   The Gradle wrapper included in this directory

The build resolves Diesel from the Maven repositories configured in
`build.gradle`, using the Diesel version set in `gradle.properties`.

## Project layout

``` text
java-diesel/
├── build.gradle
├── gradle.properties
├── gradlew
├── gradlew.bat
├── settings.gradle
└── src/
    └── main/java/es/tonivade/racer/
        ├── Http.java
        ├── HttpImpl.java
        ├── Main.java
        └── Scenarios.java
```

-   **`Http`** declares the HTTP effect used by Diesel programs. The
    `@Diesel` annotation is processed to generate the DSL used by the
    scenarios.
-   **`HttpImpl`** interprets that effect using Java's `HttpClient` and
    `sendAsync`. Redirects are not followed automatically, and
    connection establishment has a five-second timeout. Individual
    requests do not have a global request timeout.
-   **`Scenarios`** defines the fifteen scenario programs using Diesel
    combinators.
-   **`Main`** runs one scenario, given its number and the scenario
    server's base URL, and prints its result. With no arguments it runs
    all the scenarios against `http://localhost:8080`.

## Implementation approach

The scenarios are expressed as `Program` values rather than as separate
blocking workflows. Diesel combinators describe how those programs are
composed and run.

The implementation uses:

-   **`parAny`** to race concurrent programs and return the first
    successful result, cancelling losing work according to Diesel's
    concurrency semantics.
-   **`parZip`** to run two programs concurrently and combine their
    results.
-   **`parSequence`** to execute a collection of programs and collect
    their results.
-   **`delayed`** to introduce a delay before starting work, as required
    by the hedging scenario.
-   **`bracket`** to acquire a resource, use it, and release it.
-   **`recursive`** and **`catchAll`** to implement the polling loop and
    handle unsuccessful requests.
-   **`interruptibleTask`** for the CPU-intensive SHA-512 loop in
    scenario 10, which must stop when it loses the race.
-   **`ensuring`** for the release request that the retrying racer of
    scenario 12 makes when it stops.
-   **`parAll`** to run programs in parallel, failing fast and cancelling
    the rest when one fails, and **`Semaphore`** to bound how many run at
    once.
-   **`timeout`** and **`retryWhile`** to cancel and retry a request
    that takes too long.

### Scenario-specific details

-   **Scenario 3** races 10,000 requests.
-   **Scenario 4** applies a one-second timeout to the designated
    request, rather than imposing a timeout on every HTTP request.
-   **Scenario 7** starts a second request after a three-second delay.
-   **Scenario 8** uses `bracket` to associate resource release with the
    resource's use.
-   **Scenario 9** records a timestamp with each response, discards the
    non-200 responses, and assembles the response values in
    completion-time order.
-   **Scenario 10** races the initial HTTP request against the
    interruptible CPU task. In parallel, it polls the server with the
    current process CPU load until the server reports success or a
    failure occurs.
-   **Scenario 11** races one request against a nested race of two
    requests.
-   **Scenario 12** races a request that is retried after its
    `Retry-After` delay against a plain request. The retry wait uses
    `delayed`, which is cancelable, so the retrying racer stops when the
    plain request wins. Its `ensuring` finalizer, which can't be
    cancelled, makes the release request, and `parAny` completes only
    after the loser has stopped and run its finalizers, so the `after`
    request follows the release response.
-   **Scenario 13** makes 200 requests with `parAll`, each holding a
    permit of a ten-permit `Semaphore` while it is open.
-   **Scenario 14** requests 100 items with `parAll` and a ten-permit
    `Semaphore`. Each attempt has a one-second `timeout`, which cancels
    the request; Diesel cancels the `HttpClient.sendAsync` future, which
    closes its connection. `retryWhile` requests the item again after a
    timeout.
-   **Scenario 15** runs five requests with `parAll`, which is
    fail-fast: the failed request cancels the others, and `parAll`
    completes once they have stopped.

## Build

Run these commands from the `java-diesel` directory.

``` bash
./gradlew installDist
```

This creates the launcher `build/install/java-diesel/bin/java-diesel`.

## Run

Start a scenario server:

``` bash
docker run --rm -it -p 8080:8080 ghcr.io/jamesward/easyracer --debug
```

Run one scenario:

``` bash
build/install/java-diesel/bin/java-diesel 4 http://localhost:8080
```

Run all scenarios against `http://localhost:8080`:

``` bash
build/install/java-diesel/bin/java-diesel
```

## Verify

Verify all scenarios against a scenario server started with a random
seed:

``` bash
../.github/scripts/verify.sh build/install/java-diesel/bin/java-diesel
```

## Notes

-   The HTTP client disables automatic redirect following because some
    scenarios use redirect status codes as part of their protocol.
-   Request timeouts should be applied where a scenario requires them; a
    global per-request timeout can interfere with scenarios that
    intentionally keep a request open.
