EasyRacer Python AIOHTTP TaskGroup
----------------------------------

Python implementation that uses asyncio's `TaskGroup` for structured concurrency and aiohttp for HTTP. In each race,
the first racer that succeeds cancels the others, and the task group waits until they've stopped. Scenario 10 uses
worker processes (multiprocessing) to keep every core busy, and psutil to read their CPU time.

Build (downloads the dependencies):
```
nix-shell --run true
```

Setup:
```
nix-shell
ulimit -n "$(ulimit -Hn)"
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
python main.py
```

Run one scenario:
```
python main.py 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh sh -c 'ulimit -n "$(ulimit -Hn)"; exec nix-shell --run "python main.py $1 $2"' sh
```
