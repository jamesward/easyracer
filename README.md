Easy Racer
----------

A series of obstacle courses as a way to compare how different languages and frameworks handle structured concurrency, including:
 - loser cancellation
 - resource management
 - efficient thread utilization (i.e. reactive, non-blocking)
 - explicit timeouts
 - errors causing a race loss

A scenario server validates the implementations of 15 scenarios:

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

12. This scenario validates that a racer is cancelled while it waits to retry, and that the code after a race doesn't run until the loser has stopped and finished its cleanup. Race a request that is retried after a delay with a plain request.

    **Racer 1)** Make a request. Its response is a 503 with a `Retry-After` header (in seconds): wait that long, then make the request again.
    ```
    GET /12?attempt={some_id}
    ```

    When **Racer 1** stops for any reason, including being cancelled, its own cleanup (e.g. a `finally` block) makes a release request, which takes a while to respond. **Racer 1** hasn't stopped until that response arrives.
    ```
    GET /12?release={same_id_as_racer_1}
    ```

    **Racer 2)** In parallel to **Racer 1**, make a request
    ```
    GET /12?{same_id_as_racer_1}
    ```

    **Racer 2** wins with a 200 response while **Racer 1** is waiting to retry. **Racer 1** must then be cancelled promptly: it must not retry, and its release request must arrive within 500ms of the winning response.

    **After the race)** Once the race is over, including the loser's cleanup, make a request
    ```
    GET /12?after={same_id_as_racer_1}
    ```
    Its response is the result of this scenario, with a body containing `right` if the race was handled correctly, or a description of what went wrong otherwise. It must be made after the release response arrived, and within 500ms of it.

13. This scenario validates bounded concurrency. Make 200 requests, with at most 10 open at a time: as soon as one completes, open the next, so that 10 are open until the last ones complete.
    ```
    GET /13?{some_id}
    ```
    Each returns a 200 response. More than 10 open at once fails the scenario, and so does using fewer than 10 at a time. Then make a request
    ```
    GET /13?result={same_id}
    ```
    Its response is the result of this scenario, with a body containing `right` if the requests were handled correctly, or a description of what went wrong otherwise.

14. This scenario validates bounded concurrency with timeouts. Make one request for each item from 0 to 99, with at most 10 open at a time, like scenario 13.
    ```
    GET /14?{some_id}={item}
    ```
    The first request for some items never gets a response. Give each request a 1 second timeout, and when one times out, cancel it and request that item again, until every item has a 200 response. A request counts as open until it's cancelled, so a timeout that doesn't cancel the request overruns the limit of 10. Then make a request
    ```
    GET /14?result={same_id}
    ```
    Its response is the result of this scenario, with a body containing `right` if the requests were handled correctly, or a description of what went wrong otherwise.

15. This scenario validates that when one of several tasks that must all succeed fails, the others are cancelled and the failure ends the group. Make 5 concurrent requests that all need to succeed:
    ```
    GET /15?{some_id}
    ```
    Once all 5 are open, one returns a 500 response and the others never respond. The failure must cancel the other 4 requests within 500ms. After they've all been cancelled, make a request
    ```
    GET /15?result={same_id}
    ```
    Its response is the result of this scenario, with a body containing `right` if the failure was handled correctly, or a description of what went wrong otherwise.

### Client rules

Each scenario implementation is a standalone code example, so a reader can see everything one scenario does in one place. Every client follows these rules:

1. **Everything a scenario uses is inside its scenario function.** Requests, response handling, parsing, retries, timeouts, the race itself, cancellation and cleanup all live in the function for that scenario (for example `scenario4`). Helpers, types and classes that only that scenario needs are defined inside the function, as nested functions, local classes, closures or `let`/`where` bindings. If the language can't define something inside a function, put it in a file or module that holds only that scenario and is named after it (for example `Scenario12.elm`).
2. **Scenarios don't share code.** A scenario doesn't call helpers, use types, or depend on extensions that another scenario also uses. Repeating code across scenarios is expected: copy it into each scenario that needs it, and don't factor it out. The only shared code allowed is:
   - **URL assembly:** building a scenario's URL from the base URL and the scenario number, plus a query string where the scenario needs one.
   - **The entry point:** reading the arguments, running the chosen scenario, printing its result, and exiting.
   - **A client or runtime that the entry point creates and passes in**, such as an HTTP client instance, an actor system or an effect runtime, configured with library settings only. It can't contain scenario logic, such as racing, retrying, timing out or checking status codes.
3. **Shared libraries are dependencies, not shared code.** A scenario can use any library the client depends on. A wrapper, adapter or extension that the client defines on top of a library is the client's own code, so rules 1 and 2 apply to it.

The scenario server has a public container `ghcr.io/jamesward/easyracer`. For local dev you can spin up the server via Docker:
```
docker run -it -p8080:8080 ghcr.io/jamesward/easyracer --debug
```

By default, each scenario's answer is `right`. When the server is started with a seed (`--seed <seed>` or the `EASYRACER_SEED` environment variable), each scenario's answer is instead the first 10 hex characters of the SHA-256 of `<seed>:<scenario number>`, so a client can't hard-code its answers. For scenario 9, the answer is split into between 2 and 9 parts, but never 5.

### Verifying a client

A client provides a command that runs one scenario: it's called with the scenario number and the scenario server's base URL (e.g. `4 http://localhost:8080`), and prints the scenario's result as the last line of its output. [`.github/scripts/verify.sh`](.github/scripts/verify.sh) starts a scenario server with a random seed, runs all 15 scenarios, and checks each result. From the client's directory:
```
../.github/scripts/verify.sh <run command>
```

In CI, each client's build and run commands are in [`.github/workflows/clients.pkl`](.github/workflows/clients.pkl), and all 15 scenarios must pass. If you contribute a client, add its `build` and `run` commands there, then regenerate its workflow with `pkl eval --multiple-file-output-path . clients.pkl` (in `.github/workflows`).

## Clients
| Source                                                                                                                                                                 | Author(s)                                                                                                                                       | Agent Experience |
|------------------------------------------------------------------------------------------------------------------------------------------------------------------------|-------------------------------------------------------------------------------------------------------------------------------------------------|------------------|
| [C#](dotnet)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/dotnet.yaml/badge.svg)                                                               | [Jason De Lorme](https://github.com/delormej)                                                                                                   |                  |
| [Clojure + core.async](clojure-async)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/clojure-async.yaml/badge.svg)                               | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                          |                  |
| [Elixir + Task (async)](elixir-async)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/elixir-async.yaml/badge.svg)                                | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                          |                  |
| [Elm](elm-worker)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/elm-worker.yaml/badge.svg)                                                      | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [F# + Reactive Extensions](fsharp-reactive)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/fsharp-reactive.yaml/badge.svg)                       | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Go](go-stdlib)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/go-stdlib.yaml/badge.svg)                                                         | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Go conc](go-conc)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/go-conc.yaml/badge.svg)                                                        | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Haskell + async](haskell-async)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/haskell-async.yaml/badge.svg)                                    | [Benjamin Maurer](https://github.com/cptwunderlich)                                                                                             |                  |
| [Java + CompletableFuture](java-cf)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/java-cf.yaml/badge.svg)                                       | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                          |                  |
| [Java + diesel](java-diesel)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/java-diesel.yaml/badge.svg)                                          | [Antonio Muñoz](https://github.com/tonivade)                                                                                                    |                  |
| [Java + Jox](java-jox)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/java-jox.yaml/badge.svg)                                                   | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Java + Loom](java-loom)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/java-loom.yaml/badge.svg)                                                | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Java + Reactor](java-reactor)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/java-reactor.yaml/badge.svg)                                       | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Java + RxJava](java-rxjava)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/java-rxjava.yaml/badge.svg)                                          | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                          |                  |
| [JavaScript](javascript-stdlib)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/javascript-stdlib.yaml/badge.svg)                                 | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [JRuby + concurrent](jruby-concurrent)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/jruby-concurrent.yaml/badge.svg)                           | [Juan Antonio Breña Moral](https://github.com/jabrena)                                                                                          |                  |
| [Kotlin + Arrow](kotlin-arrow)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-arrow.yaml/badge.svg)                                       | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Kotlin + Coroutines](kotlin-coroutines)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-coroutines.yaml/badge.svg)                        | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Kotlin + Flow](kotlin-flow)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-flow.yaml/badge.svg)                                          | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Kotlin + Splitties](kotlin-splitties)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/kotlin-splitties.yaml/badge.svg)                           | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [OCaml + Eio + Cohttp](ocaml-cohttp-eio)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/ocaml-cohttp-eio.yaml/badge.svg)                         | [Puneeth Chaganti](https://github.com/punchagan)                                                                                                |                  |
| [OCaml + Lwt + Cohttp](ocaml-cohttp-lwt)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/ocaml-cohttp-lwt.yaml/badge.svg)                         | [Puneeth Chaganti](https://github.com/punchagan)                                                                                                |                  |
| [Python + AIOHTTP](python-aiohttp)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/python-aiohttp.yaml/badge.svg)                                 | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Python + AIOHTTP + TaskGroup](python-aiohttp-taskgroup)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/python-aiohttp-taskgroup.yaml/badge.svg) | [James Ward](https://github.com/jamesward)<br>[Bruce Eckel](https://github.com/BruceEckel)                                                      |                  |
| [Python + HTTPX + asyncio](python-httpx-asyncio)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/python-httpx-asyncio.yaml/badge.svg)             | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Python + HTTPX + Trio](python-httpx-trio)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/python-httpx-trio.yaml/badge.svg)                      | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Python + RxPy](python-rxpy)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/python-rxpy.yaml/badge.svg)                                          | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Rust + futures](rust-futures)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/rust-futures.yaml/badge.svg)                                       | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Rust + Tokio](rust-tokio)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/rust-tokio.yaml/badge.svg)                                             | [James Ward](https://github.com/jamesward)<br>Rust Developer Retreat Participants                                                               |                  |
| [Scala + Cats Effects 3](scala-ce3)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-ce3.yaml/badge.svg)                                     | [Paul Snively](https://github.com/paul-snively)<br>[Kamil Kloch](https://github.com/kamilkloch)                                                 |                  |
| [Scala 3 + Gears](scala-gears)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-gears.yaml/badge.svg)                                        | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Scala 3 + Kyo](scala-kyo)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-kyo.yaml/badge.svg)                                              | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Scala 3 + Ox](scala-ox)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-ox.yaml/badge.svg)                                                 | [Adam Warski](https://github.com/adamw)                                                                                                         |                  |
| [Scala 3 + Pekko](scala-pekko)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-pekko.yaml/badge.svg)                                        | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Scala 3 + Soundness](scala-soundness)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-soundness.yaml/badge.svg)                            | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Scala 3 + ZIO](scala-zio)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/scala-zio.yaml/badge.svg)                                              | [James Ward](https://github.com/jamesward)                                                                                                      |                  |
| [Swift + async/await](swift-async)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/swift-async.yaml/badge.svg)                                    | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Swift + Combine](swift-combine)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/swift-combine.yaml/badge.svg)                                    | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [Swift + Grand Central Dispatch](swift-dispatch)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/swift-dispatch.yaml/badge.svg)                   | [Jack Leow](https://github.com/jackgene)                                                                                                        |                  |
| [TypeScript + Effect](typescript-effect)<br>![tests](https://github.com/jamesward/easyracer/actions/workflows/typescript-effect.yaml/badge.svg)                        | [James Ward](https://github.com/jamesward)<br>[Michael Arnaldi](https://github.com/mikearnaldi)<br>[Sebastian Lorenz](https://github.com/fubhy) |                  |
