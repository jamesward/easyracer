Elixir + Task (async)
-----------------------

Requires Elixir and Erlang/OTP (e.g. `nix-shell -p beam27Packages.elixir_1_18 beam27Packages.erlang`).

Build the `easy_racer` escript:
```
MIX_ENV=prod mix escript.build
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
./easy_racer
```

Run one scenario:
```
./easy_racer 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh ./easy_racer
```

## Interesting links

- [Requirements to implement the scenarios](../README.md)
- https://elixir-lang.org/docs.html
- https://hexdocs.pm/elixir/Task.html
