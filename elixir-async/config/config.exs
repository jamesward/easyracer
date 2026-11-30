import Config

config :logger, :console,
  format: {EasyRacer.LogFormat, :format},
  metadata: [:pid, :mfa]

# Log to stderr, so stdout only has the scenario results
config :logger, :default_handler, config: [type: :standard_error]
