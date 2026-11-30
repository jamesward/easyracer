defmodule EasyRacer.MixProject do
  use Mix.Project

  def project do
    [
      app: :easy_racer,
      version: "0.1.0",
      elixir: "~> 1.15",
      start_permanent: Mix.env() == :prod,
      escript: [main_module: EasyRacer.CLI],
      deps: deps()
    ]
  end

  def application do
    [extra_applications: [:logger, :crypto]]
  end

  defp deps do
    []
  end
end
