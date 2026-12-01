Easy Racer Python HTTPX Trio
----------------------------

Python implementation that uses Trio for structured concurrency and HTTPX (its `AsyncClient` on Trio) for HTTP.
Scenario 10 runs its CPU work in one process per core, because the GIL keeps threads from using more than one core.

Build (fetches the dependencies with nix):
```
nix-shell --run true
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
nix-shell --run "ulimit -n 16000; python main.py"
```

Run one scenario:
```
nix-shell --run "ulimit -n 16000; python main.py 4 http://localhost:8080"
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh sh -c 'ulimit -n 16000; exec nix-shell --run "python main.py $1 $2"' sh
```
