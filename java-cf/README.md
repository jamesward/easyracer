Java + CompletableFuture
-----------------------

## How to run in local

```bash
sdk env install
```

Build (compiles to `target/classes` and copies the runtime dependencies to `target/lib`):
```bash
./mvnw package
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```bash
./run.sh
```

Run one scenario:
```bash
./run.sh 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```bash
../.github/scripts/verify.sh ./run.sh
```

Other Maven commands:
```bash
./mvnw dependency:tree
./mvnw versions:display-dependency-updates
./mvnw versions:display-plugin-updates
```

## Work in progress

```
sysctl kern.maxfiles 
sysctl kern.maxfilesperproc
ulimit
lsof -t -i:55023 | xargs kill
```

## Interesting links

- [Requirements to implement the scenarios](../README.md)
- https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/util/concurrent/CompletableFuture.html
- https://docs.oracle.com/en/java/javase/21/docs/api/java.net.http/java/net/http/HttpClient.html
