OCaml + Lwt + Cohttp
--------------------

OCaml 5.1 implementation that uses Lwt for concurrency, cohttp-lwt-unix for HTTP, and OCaml 5 domains for the CPU-heavy
work of scenario 10.

Lwt needs libev (e.g. `sudo apt install libev-dev`) so that it can wait on scenario 3's 10,000 connections, and
cohttp-lwt-unix needs GMP (`libgmp-dev`).

Build:
```
opam install . --deps-only -y
opam exec -- dune build
```

Run one scenario against a scenario server on `localhost:8080`:
```
./_build/default/bin/main.exe 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh ./_build/default/bin/main.exe
```
