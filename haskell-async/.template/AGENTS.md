Use Haskell with GHC 9.6 (`base ^>=4.18.3.0`) and the `async` package (`async ^>=2.2.5`) for concurrency, with the
`HTTP` package (`HTTP ^>=4000.4.1`) for HTTP, plus `network ^>=3.2`, `network-uri >=2.6 && <2.7`,
`bytestring ^>=0.12.0.0`, `cryptohash-sha512 ^>=0.11.102.0` and `random ^>=1.3.1` from Hackage as needed. Build with
cabal: run `cabal update` first, then write the client as a single-file cabal script whose `{- cabal: ... -}` header
lists its `build-depends` and `ghc-options: -threaded`, and run it with `cabal run Main.hs -- <args>`.
