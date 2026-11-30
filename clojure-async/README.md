Clojure + core.async
---------------------

Build an AOT-compiled uberjar (needs the Clojure CLI and Java 21, e.g. `sdk env install`):
```bash
clojure -T:build uber
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```bash
java -jar target/easyracer.jar
```

Run one scenario:
```bash
java -jar target/easyracer.jar 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```bash
../.github/scripts/verify.sh java -jar target/easyracer.jar
```

Without building, `clojure -M:easyracer 4 http://localhost:8080` also runs one scenario.

## Interesting links

- [Requirements to implement the scenarios](../README.md)
- https://github.com/clojure/core.async
- https://github.com/babashka/http-client
