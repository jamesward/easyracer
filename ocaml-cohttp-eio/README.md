OCaml + Eio + Cohttp
--------------------

OCaml 5.1 implementation that uses Eio for structured concurrency (fibers, switches, `Fiber.any`, `Fiber.all`,
`Fiber.List.iter ~max_fibers`), cohttp-eio for HTTP, and Eio's domain manager for the CPU-heavy work of scenario 10.

Build:
```
opam install . --deps-only -y
opam exec -- dune build
```

Run one scenario against a scenario server (scenario 3 opens 10,000 connections, so raise the open file limit first,
for example `ulimit -n 16000`):
```
./_build/default/bin/main.exe 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh ./_build/default/bin/main.exe
```
