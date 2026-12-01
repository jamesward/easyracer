# frozen_string_literal: true

# With no arguments, runs all scenarios against http://localhost:8080 and prints their results.
# With a scenario number and a base URL, runs that scenario and prints its result.

abort "jruby-concurrent requires JRuby (detected #{RUBY_ENGINE})" unless RUBY_ENGINE == "jruby"

$LOAD_PATH.unshift(__dir__)

# load the Gemfile's gems in this JVM, instead of starting another one with `bundle exec`
ENV["BUNDLE_GEMFILE"] ||= File.expand_path("../../../Gemfile", __dir__)
require "bundler/setup"
require "concurrent"
require "rjack-logback"

RJack::Logback.configure do
  RJack::Logback.load_xml_config(File.expand_path("../resources/logback.xml", __dir__))
end

require "info/jab/easyracer/scenarios"

# The executor that the scenarios run their tasks on: concurrent-ruby's executor API over the JDK's
# virtual-thread-per-task executor, so that scenario 3 can block 10,000 threads on requests.
class VirtualThreadExecutor < Concurrent::JavaExecutorService
  private

  def ns_initialize(_opts)
    @fallback_policy = :abort
    @executor = java.util.concurrent.Executors.new_virtual_thread_per_task_executor
  end
end

case ARGV.size
when 0
  scenarios = Scenarios.new("http://localhost:8080")
  (1..15).each { |number| puts scenarios.public_send(:"scenario#{number}", VirtualThreadExecutor.new) }
when 2
  number = Integer(ARGV[0], exception: false)
  unless number&.between?(1, 15)
    warn "usage: jruby src/main/ruby/main.rb [<scenario 1-15> <base url>]"
    exit 2
  end
  puts Scenarios.new(ARGV[1]).public_send(:"scenario#{number}", VirtualThreadExecutor.new)
else
  warn "usage: jruby src/main/ruby/main.rb [<scenario 1-15> <base url>]"
  exit 2
end

# exit right away, even if losing racers still hold threads or sockets
$stdout.flush
$stderr.flush
exit!(0)
