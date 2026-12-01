Use JRuby 10.1.3.0 on JDK 25, with the concurrent-ruby gem (`concurrent-ruby` 1.3.5 on RubyGems) for concurrency and
Ruby's standard `Net::HTTP` for HTTP. No build tool: run the client with plain `jruby main.rb`, installing the gem with
Bundler (a `Gemfile` and `bundle install`) or with `gem install --user-install`.
