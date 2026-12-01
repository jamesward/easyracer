Easy Racer Python HTTPX asyncio
-------------------------------

Python implementation that uses the standard library's asyncio for concurrency and HTTPX (its `AsyncClient`) for HTTP.
Scenario 10 runs its CPU work in a process pool, because the GIL keeps threads from using more than one core.

Build (fetches the dependencies with nix):
```
nix-shell --run true
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
nix-shell --run "ulimit -n "$(ulimit -Hn)"; python main.py"
```

Run one scenario:
```
nix-shell --run "ulimit -n "$(ulimit -Hn)"; python main.py 4 http://localhost:8080"
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh sh -c 'ulimit -n "$(ulimit -Hn)"; exec nix-shell --run "python main.py $1 $2"' sh
```
