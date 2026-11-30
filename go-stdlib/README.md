Pure Go
-------

Go implementation that uses only Go primitives and the standard library.

Build:
```
go build -o easyracer .
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
./easyracer
```

Run one scenario:
```
./easyracer 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh ./easyracer
```
