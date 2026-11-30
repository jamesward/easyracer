Easy Racer
----------

A series of obstacle courses as a way to compare how different languages and frameworks handle structured concurrency, including:
 - loser cancellation
 - resource management
 - efficient thread utilization (i.e. reactive, non-blocking)
 - explicit timeouts
 - errors causing a race loss

A scenario server validates the implementations of 12 scenarios:

1. Race 2 concurrent requests
    ```
    GET /1
    ```
    The winner returns a 200 response with a body containing `right`

2. Race 2 concurrent requests, where one produces a connection error
    ```
    GET /2
    ```
    The winner returns a 200 response with a body containing `right`

3. Race 10,000 concurrent requests, where one produces a connection error
    ```
    GET /3
    ```
    The winner returns a 200 response with a body containing `right`

4. Race 2 concurrent requests but 1 of them should have a 1 second timeout
    ```
    GET /4
    ```
    The winner returns a 200 response with a body containing `right`

5. Race 2 concurrent requests where a non-200 response is a loser
    ```
    GET /5
    ```
    The winner returns a 200 response with a body containing `right`

6. Race 3 concurrent requests where a non-200 response is a loser
    ```
    GET /6
    ```
    The winner returns a 200 response with a body containing `right`

7. Start a request, wait at least 3 seconds then start a second request (hedging)
    ```
    GET /7
    ```
    The winner returns a 200 response with a body containing `right`

8. Race 2 concurrent requests that "use" a resource which is obtained and released through other requests. The "use" request can return a non-20x request, in which case it is not a winner.
    ```
    GET /8?open
    GET /8?use=<id obtained from open request>
    GET /8?close=<id obtained from open request>
    ```
    The winner returns a 200 response with a body containing `right`

9. Make 10 concurrent requests where some return a 200 response with part of the answer, and the others don't
    ```
    GET /9
    ```
    Discard the non-200 responses. The bodies of the 200 responses, assembled in the order they responded, form the "right" answer. Don't assume how many 200 responses there are: with a seed, it's not 5

10. This scenario validates that a computationally heavy task can be run in parallel to another task, and then cancelled.

    **Part 1)** Make a request and while the connection is open, perform something computationally heavy (e.g. repeated SHA calculation), then cancel the task when the connection closes
    ```
    GET /10?{some_id}
    ```

    **Part 2)** In parallel to **Part 1**, every 1 second, make a request with the current process load (0 to 1)
    ```
    GET /10?{same_id_as_part_1}={load}
    ```

    The request in **Part 2** will respond with a 20x response if it looks like **Part 1** was done correctly (in which case you can stop sending load values), otherwise it will respond with a 30x response if you should continue sending values, or with a 40x response if something has gone wrong.

11. This scenario validates that a race where all racers fail, is handled correctly.  Race a request with another race of 2 requests.
    ```
    GET /11
    ```
    The winner returns a 200 response with a body containing `right`

12. This scenario validates that a racer is cancelled while it waits to reconnect, and that the race doesn't finish until the loser has stopped. Race a Server-Sent Events (SSE) client that reconnects with a plain request.

    **Racer 1)** Connect to the event stream with an `Accept: text/event-stream` header and read events. When the server closes the stream, wait for the most recently received `retry` delay (in milliseconds), then reconnect with a `Last-Event-ID` header set to the `id` of the last event received. Keep reconnecting until the stream sends an event with `data` of `right`.
    ```
    GET /12?events={some_id}
    ```

    When **Racer 1** stops for any reason, including being cancelled, it must make a check request itself (e.g. in a `finally` block), not the code that started the race
    ```
    GET /12?check={same_id_as_racer_1}
    ```

    **Racer 2)** In parallel to **Racer 1**, make a request
    ```
    GET /12?{same_id_as_racer_1}
    ```

    **Racer 2** wins with a 200 response while **Racer 1** is waiting to reconnect. **Racer 1** must then be cancelled promptly: it must not reconnect, and its check request must arrive within 500ms of the winning response. The server varies the number of reconnects, the `retry` delays, and the event ids, and rejects reconnects that come too early or with the wrong `Last-Event-ID`.

    The check request's response is the result of this scenario, with a body containing `right` if the race was handled correctly, or a description of what went wrong otherwise.

The scenario server has a public container `ghcr.io/jamesward/easyracer`. For local dev you can spin up the server via Docker:
```
docker run -it -p8080:8080 ghcr.io/jamesward/easyracer --debug
```

By default, each scenario's answer is `right`. When the server is started with a seed (`--seed <seed>` or the `EASYRACER_SEED` environment variable), each scenario's answer is instead the first 10 hex characters of the SHA-256 of `<seed>:<scenario number>`, so a client can't hard-code its answers. For scenario 9, the answer is split into between 2 and 9 parts, but never 5.

### Verifying a client

A client provides a command that runs one scenario: it's called with the scenario number and the scenario server's base URL (e.g. `4 http://localhost:8080`), and prints the scenario's result as the last line of its output. [`.github/scripts/verify.sh`](.github/scripts/verify.sh) starts a scenario server with a random seed, runs all 12 scenarios, and checks each result. From the client's directory:
```
../.github/scripts/verify.sh <run command>
```

In CI, each client's build and run commands are in [`.github/workflows/clients.pkl`](.github/workflows/clients.pkl), and all 12 scenarios must pass. If you contribute a client, add its `build` and `run` commands there, then regenerate its workflow with `pkl eval --multiple-file-output-path . clients.pkl` (in `.github/workflows`).

## Clients
| Source                                                   | Scenario Coverage                                                                                                | Author(s)                                                                                                                                 | Notes                                 |
|----------------------------------------------------------|------------------------------------------------------------------------------------------------------------------|-------------------------------------------------------------------------------------------------------------------------------------------|---------------------------------------|
| [Scala 3 + ZIO](scala-zio)                               | 12/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-zio.yaml/badge.svg)                | [James Ward](https://github.com/jamesward)                                                                                                |                                       |
| [Scala 3 + Ox](scala-ox)                                 | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-ox.yaml/badge.svg)                 | [Adam Warski](https://github.com/adamw)                                                                                                   | Needs Scenario 12                     |
| [Scala 3 + Kyo](scala-kyo)                               | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-kyo.yaml/badge.svg)                | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenario 12                     |
| [Scala 3 + Gears](scala-gears)                           | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-gears.yaml/badge.svg)              | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Scala 3 + Pekko](scala-pekko)                           | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-pekko.yaml/badge.svg)              | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Scala + Cats Effects 3](scala-ce3)                      | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-ce3.yaml/badge.svg)                | [Paul Snively](https://github.com/paul-snively) [Kamil Kloch](https://github.com/kamilkloch)                                              | Needs Scenario 12                     |
| [Scala 3 + Soundness](scala-soundness)                   | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-soundness.yaml/badge.svg)          | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Kotlin + Coroutines](kotlin-coroutines)                 | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-coroutines.yaml/badge.svg)        | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Kotlin + Flow](kotlin-flow)                             | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-flow.yaml/badge.svg)              | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Kotlin + Splitties](kotlin-splitties)                   | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-splitties.yaml/badge.svg)         | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenario 12                     |
| [Kotlin + Arrow](kotlin-arrow)                           | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-arrow.yaml/badge.svg)             | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenario 12                     |
| [Java + Loom](java-loom)                                 | 12/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/java-loom.yaml/badge.svg)                | [James Ward](https://github.com/jamesward)                                                                                                |                                       |
| [Java + Jox](java-jox)                                   | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/java-jox.yaml/badge.svg)                 | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenario 12                     |
| [Java + CompletableFuture](java-cf)                      | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/java-cf.yaml/badge.svg)                  | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                    | Needs Scenario 12                     |
| [Java + Reactor](java-reactor)                           | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/java-reactor.yaml/badge.svg)             | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenario 12                     |
| [Java + RxJava](java-rxjava)                    | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/java-rxjava.yaml/badge.svg)            | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                    | Needs Scenario 12                     |
| [Clojure + core.async](clojure-async)                    | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/clojure-async.yaml/badge.svg)            | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                    | Needs Scenario 12                     |
| [Elixir + Task (async)](elixir-async)                    | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/elixir-async.yaml/badge.svg)            | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                    | Needs Scenario 12                     |
| [JRuby + concurrent](jruby-concurrent)                    | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/jruby-concurrent.yaml/badge.svg)            | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                    | Needs Scenario 12                     |
| [Rust + Tokio](rust-tokio)                               | 10/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/rust-tokio.yaml/badge.svg)               | [James Ward](https://github.com/jamesward) and Rust Developer Retreat Participants                                                        | Needs Scenarios 11, 12                |
| [Rust + futures](rust-futures)                           | 3/12  ![tests](https://github.com/jamesward/easyracer/actions/workflows/rust-futures.yaml/badge.svg)             | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenarios 4-12                  |
| [C#](dotnet)                                             | 9/12  ![tests](https://github.com/jamesward/easyracer/actions/workflows/dotnet.yaml/badge.svg)                   | [Jason De Lorme](https://github.com/delormej)                                                                                             | Scenario 10: CPU Not Pegged, Needs 11, 12 |
| [F# + Reactive Extensions](fsharp-reactive)              | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/fsharp-reactive.yaml/badge.svg)          | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [OCaml + Lwt + Cohttp](ocaml-cohttp-lwt)                 | 10/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/ocaml-cohttp-lwt.yaml/badge.svg)         | [Puneeth Chaganti](https://github.com/punchagan)                                                                                          | Needs Scenarios 11, 12                |
| [OCaml + Eio + Cohttp](ocaml-cohttp-eio)                 | 10/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/ocaml-cohttp-eio.yaml/badge.svg)         | [Puneeth Chaganti](https://github.com/punchagan)                                                                                          | Needs Scenarios 11, 12                |
| [Python + AIOHTTP + TaskGroup](python-aiohttp-taskgroup) | 9/12  ![tests](https://github.com/jamesward/easyracer/actions/workflows/python-aiohttp-taskgroup.yaml/badge.svg) | [James Ward](https://github.com/jamesward) [Bruce Eckel](https://github.com/BruceEckel)                                                   | Needs Scenarios 10, 11, 12            |
| [Python + RxPy](python-rxpy)                             | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/python-rxpy.yaml/badge.svg)              | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Go](go-stdlib)                                          | 12/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/go-stdlib.yaml/badge.svg)                | [Jack Leow](https://github.com/jackgene)                                                                                                  |                                       |
| [Go conc](go-conc)                                       | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/go-conc.yaml/badge.svg)                  | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Swift + Grand Central Dispatch](swift-dispatch)         | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/swift-dispatch.yaml/badge.svg)           | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Swift + async/await](swift-async)                       | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/swift-async.yaml/badge.svg)              | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Swift + Combine](swift-combine)                         | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/swift-combine.yaml/badge.svg)            | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [Elm](elm-worker)                                        | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/elm-worker.yaml/badge.svg)               | [Jack Leow](https://github.com/jackgene)                                                                                                  | Needs Scenario 12                     |
| [JavaScript](javascript-stdlib)                          | 9/12  ![tests](https://github.com/jamesward/easyracer/actions/workflows/javascript-stdlib.yaml/badge.svg)        | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenarios 10, 11, 12            |
| [TypeScript + Effect](typescript-effect)                 | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/typescript-effect.yaml/badge.svg)        | [James Ward](https://github.com/jamesward) [Michael Arnaldi](https://github.com/mikearnaldi) [Sebastian Lorenz](https://github.com/fubhy) | Needs Scenario 12                     |
| [Python + HTTPX + Trio](python-httpx-trio)               | 8/12  ![tests](https://github.com/jamesward/easyracer/actions/workflows/python-httpx-trio.yaml/badge.svg)        | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenarios 3, 10, 11, 12         |
| [Python + AIOHTTP](python-aiohttp)                       | 6/12  ![tests](https://github.com/jamesward/easyracer/actions/workflows/python-aiohttp.yaml/badge.svg)           | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenarios 3, 4, 8, 10, 11, 12   |
| [Python + HTTPX + asyncio](python-httpx-asyncio)         | 2/12  ![tests](https://github.com/jamesward/easyracer/actions/workflows/python-httpx-asyncio.yaml/badge.svg)     | [James Ward](https://github.com/jamesward)                                                                                                | Needs Scenarios 3-12                  |
| [Haskell + async](haskell-async)                         | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/haskell-async.yaml/badge.svg)            | [Benjamin Maurer](https://github.com/cptwunderlich)                                                                                       | Needs Scenario 12                     |
| [Java + diesel](java-diesel)                             | 11/12 ![tests](https://github.com/jamesward/easyracer/actions/workflows/java-diesel.yaml/badge.svg)        | [Antonio Muñoz](https://github.com/tonivade)                                                                                       | Needs Scenario 12                     |
