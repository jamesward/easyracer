Kotlin + Flow
-------------

Build:
```
./gradlew installDist
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
./gradlew run
```

Run one scenario:
```
build/install/kotlin-flow/bin/kotlin-flow 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh build/install/kotlin-flow/bin/kotlin-flow
```
