defmodule EasyRacer.CLI do
  @moduledoc """
  Command line entry point (escript).

  - `easy_racer <scenario number> <base url>` runs one scenario against `<base url>/<n>` and
    prints its result as the last line of stdout.
  - `easy_racer` with no arguments runs all scenarios against `http://localhost:8080`.
  """

  @scenarios 1..15

  def main([n, base_url]) do
    case Integer.parse(n) do
      {n, ""} when n in @scenarios ->
        IO.puts(run(n, base_url))

      _ ->
        usage()
    end
  end

  def main([]) do
    for n <- @scenarios do
      IO.puts("Scenario #{n}: #{run(n, "http://localhost:8080")}")
    end
  end

  def main(_args), do: usage()

  defp run(n, base_url), do: apply(EasyRacer.Scenarios, :"scenario#{n}", [base_url])

  defp usage do
    IO.puts(:stderr, "Usage: easy_racer [<scenario number 1-15> <scenario server base url>]")
    System.halt(2)
  end
end
