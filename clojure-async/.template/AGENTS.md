Use JDK 21 and Clojure 1.12.0 (`org.clojure/clojure {:mvn/version "1.12.0"}`) with core.async for concurrency
(`org.clojure/core.async {:mvn/version "1.9.865"}`), and the JDK's `java.net.http.HttpClient` for HTTP (directly or
through `org.babashka/http-client {:mvn/version "0.4.23"}`, a thin wrapper over it). Use the Clojure CLI to avoid build
tool overhead: declare the dependencies in a `deps.edn` and run the client with `clojure -M -m <namespace>` (or
`clojure -M main.clj`). No uberjar or AOT compilation is needed.
