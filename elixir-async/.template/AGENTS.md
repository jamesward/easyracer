Use Elixir 1.18.3 on Erlang/OTP 27 (27.3), and only what ships with them: OTP processes and Elixir's `Task` for
concurrency, and `:gen_tcp` for HTTP. No Hex dependencies. Avoid build tool overhead: write the client as an `.exs`
script and run it with `elixir` (or, if you prefer a project, build an escript with `mix escript.build`).
