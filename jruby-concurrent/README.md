# JRuby + concurrent-ruby

Scenarios live in `src/main/ruby/info/jab/easyracer/scenarios.rb`, and the entry point is `src/main/ruby/main.rb`.
Each scenario runs its tasks as **concurrent-ruby** futures on a virtual-thread executor, and makes its requests with
Ruby's standard `Net::HTTP`. A racer is cancelled by raising in its thread, which interrupts its blocked request or
wait, and `Net::HTTP.start` then closes its connection.

Requires JRuby 10.1.3.0 on JDK 25 or later. On JDK 21, blocking socket I/O pins virtual threads to at most 256 carrier
threads, so scenario 3 can't open its 10,000 connections. `shell.nix` provides JRuby on JDK 25 (`nix-shell`).

Build (install the gems):
```
bundle config set --local path vendor/bundle
bundle install
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
jruby src/main/ruby/main.rb
```

Run one scenario:
```
jruby src/main/ruby/main.rb 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh jruby src/main/ruby/main.rb
```

## References

- https://www.ruby-lang.org/en/
- https://github.com/ruby-concurrency/concurrent-ruby
- https://guides.rubygems.org/gemfile/
- https://www.jruby.org/
