Kotlin + Coroutines
-------------------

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
build/install/kotlin-coroutines/bin/kotlin-coroutines 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh build/install/kotlin-coroutines/bin/kotlin-coroutines
```
