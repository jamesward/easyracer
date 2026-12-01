Use OCaml 5.1 (the opam switch `5.1.1` is already set up) with Eio for structured concurrency (`eio` and `eio_main`
1.2) and Cohttp for HTTP (`cohttp-eio` 6.3.0), installed with `opam install eio.1.2 eio_main.1.2 cohttp-eio.6.3.0`.
Build it as a dune project with `dune build` (dune 3.25 is installed).
