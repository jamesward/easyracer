Haskell + async
---------------

Haskell implementation that uses the [async](https://hackage.haskell.org/package/async) library, built with cabal and GHC 9.6.

Build (copies the executable to `./easyracer`):
```
cabal build && cp "$(cabal list-bin haskell-async)" easyracer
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

On NixOS, GHC and cabal are available with `nix-shell -p haskell.compiler.ghc96 cabal-install`.
