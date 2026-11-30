Java + RxJava4
-----------------------

Build (produces `target/java-rxjava.jar`, with its dependencies in `target/lib`):
```bash
sdk env install
./mvnw package
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```bash
java -jar target/java-rxjava.jar
```

Run one scenario:
```bash
java -jar target/java-rxjava.jar 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```bash
../.github/scripts/verify.sh java -jar target/java-rxjava.jar
```

Other useful commands:
```bash
./mvnw dependency:tree
./mvnw versions:display-dependency-updates
./mvnw versions:display-plugin-updates
```

## Interesting links

- [Requirements to implement the scenarios](../README.md)
- https://reactivex.io/documentation
- https://javadoc.io/doc/io.reactivex.rxjava4/rxjava
