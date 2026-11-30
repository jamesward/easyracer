Scala 3 + Soundness
-------------------

Build:
```
./sbt stage
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
./sbt run
```

Run one scenario:
```
universal/stage/bin/scala-soundness 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh universal/stage/bin/scala-soundness
```
