# frozen_string_literal: true

require "concurrent"
require "digest"
require "monitor"
require "net/http"
# Net::HTTP's error handling refers to OpenSSL::SSL::SSLError, which loads jruby-openssl the first time a request
# fails with another error, such as a cancellation. Load it up front, so that it doesn't delay the first cancellation.
require "openssl"
require "securerandom"
require "rjack-logback"
require "timeout"
require "uri"

# Each scenario is self-contained: code is intentionally NOT shared across scenarios.
# A scenario gets the executor that the entry point creates, and builds its URL with `url`.
#
# A racer is cancelled by raising Concurrent::CancelledOperationError in its thread, which interrupts a blocked
# request or sleep; Net::HTTP.start then closes the racer's connection in its own ensure.
class Scenarios
  LOG = RJack::SLF4J["info.jab.easyracer.Scenarios"]

  def initialize(base_url)
    @base = base_url.to_s.chomp("/")
  end

  # URL assembly: the scenario's URL, with a query string where the scenario needs one
  def url(number, query = nil)
    URI("#{@base}/#{number}#{query.nil? ? "" : "?#{query}"}")
  end

  # Race 2 concurrent requests: the first successful response wins, and the loser is cancelled.
  def scenario1(executor)
    uri = url(1)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          raise "unexpected status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = [racer.call, racer.call]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      # cancel the losers, and wait until they've stopped
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Race 2 concurrent requests, where one produces a connection error.
  def scenario2(executor)
    uri = url(2)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          raise "unexpected status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = [racer.call, racer.call]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Race 10,000 concurrent requests, where one produces a connection error.
  def scenario3(executor)
    uri = url(3)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          raise "unexpected status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = Array.new(10_000) { racer.call }
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Race 2 concurrent requests, one of them with a 1 second timeout.
  def scenario4(executor)
    uri = url(4)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do |timeout|
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          request = lambda do
            Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          end
          # the timeout raises in this thread, which stops the request and closes its connection
          response = timeout.nil? ? request.call : Timeout.timeout(timeout) { request.call }
          raise "unexpected status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = [racer.call(1), racer.call(nil)]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Race 2 concurrent requests, where a non-200 response is a loser.
  def scenario5(executor)
    uri = url(5)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          raise "unexpected status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = [racer.call, racer.call]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Race 3 concurrent requests, where a non-200 response is a loser.
  def scenario6(executor)
    uri = url(6)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          raise "unexpected status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = [racer.call, racer.call, racer.call]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Start a request, and if it hasn't won after 3 seconds, race it with a second one (hedging).
  def scenario7(executor)
    uri = url(7)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do |delay|
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          # cancelling the racer interrupts the sleep
          sleep(delay)
          response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          raise "unexpected status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = [racer.call(0), racer.call(3)]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Race 2 concurrent open, use and close sequences, where a non-20x "use" response is a loser.
  def scenario8(executor)
    lock = Monitor.new
    cancelled = false
    running = {}

    racer = lambda do
      Concurrent::Promises.future_on(executor) do
        id = nil
        begin
          # only opening and using can be cancelled: closing happens even when the racer is cancelled
          lock.synchronize do
            raise Concurrent::CancelledOperationError, "cancelled" if cancelled

            running[Thread.current] = true
          end
          begin
            open_uri = url(8, "open")
            open = Net::HTTP.start(open_uri.host, open_uri.port, max_retries: 0) { |http| http.request_get(open_uri) }
            raise "unexpected open status #{open.code}" unless open.code == "200"

            id = open.body
            use_uri = url(8, "use=#{id}")
            use = Net::HTTP.start(use_uri.host, use_uri.port, max_retries: 0) { |http| http.request_get(use_uri) }
            raise "unexpected use status #{use.code}" unless use.code.start_with?("2")

            use.body
          ensure
            lock.synchronize { running.delete(Thread.current) }
          end
        ensure
          unless id.nil?
            LOG.info("Scenario 8: closing resource #{id}")
            close_uri = url(8, "close=#{id}")
            Net::HTTP.start(close_uri.host, close_uri.port, max_retries: 0) { |http| http.request_get(close_uri) }
          end
        end
      end
    end

    racers = [racer.call, racer.call]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Make 10 concurrent requests, and assemble the bodies of the 200 responses in the order they responded.
  def scenario9(executor)
    uri = url(9)
    parts = Concurrent::Array.new

    requests = Array.new(10) do
      Concurrent::Promises.future_on(executor) do
        response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
        # a non-200 response isn't part of the answer
        parts << response.body if response.code == "200"
      end
    end
    Concurrent::Promises.zip_futures(*requests).value!
    parts.join
  end

  # Keep every core busy while a request is open, and report the process load every second.
  def scenario10(executor)
    id = SecureRandom.uuid
    # cgroup and affinity aware
    cores = java.lang.Runtime.runtime.available_processors
    blocker_done = Concurrent::AtomicBoolean.new(false)

    # Part 1: the blocking request; when its connection closes, the computation is cancelled
    blocker_thread = Concurrent::Promises.resolvable_future
    blocker = Concurrent::Promises.future_on(executor) do
      blocker_thread.fulfill(Thread.current)
      blocker_uri = url(10, id)
      response = Net::HTTP.start(blocker_uri.host, blocker_uri.port, max_retries: 0, read_timeout: nil) do |http|
        http.request_get(blocker_uri)
      end
      LOG.info("Scenario 10: blocker responded #{response.code}")
    ensure
      blocker_done.make_true
    end

    # platform threads, one per core, so the virtual threads' carriers stay free for the requests
    cpu_pool = Concurrent::FixedThreadPool.new(cores)
    workers = Array.new(cores) do
      Concurrent::Promises.future_on(cpu_pool) do
        hash = SecureRandom.random_bytes(32)
        hash = Digest::SHA256.digest(hash) until blocker_done.true?
      end
    end

    # Part 2: every second, report the process load: CPU time / (wall time × cores)
    begin
      os = java.lang.management.ManagementFactory.operating_system_mx_bean
      last_cpu = os.process_cpu_time
      last_wall = java.lang.System.nano_time
      loop do
        sleep(1)
        cpu = os.process_cpu_time
        wall = java.lang.System.nano_time
        load = (cpu - last_cpu).to_f / ((wall - last_wall) * cores)
        last_cpu = cpu
        last_wall = wall

        report_uri = url(10, "#{id}=#{format("%.3f", load)}")
        response = Net::HTTP.start(report_uri.host, report_uri.port, max_retries: 0) { |http| http.request_get(report_uri) }
        status = response.code.to_i
        LOG.info("Scenario 10: reported load #{format("%.3f", load)}, status #{status}")
        break response.body if (200...300).cover?(status)
        break "load report failed with status #{status}: #{response.body}" unless (300...400).cover?(status)
        # 30x: keep reporting
      end
    ensure
      # cancel the blocker if it's still open, stop the computation, and wait until everything has stopped
      blocker_thread.value.raise(Concurrent::CancelledOperationError, "scenario 10 is over") unless blocker.resolved?
      blocker.wait
      blocker_done.make_true
      workers.each(&:wait)
      cpu_pool.shutdown
    end
  end

  # Race a request with a race of 2 requests, where all the racers can fail.
  def scenario11(executor)
    uri = url(11)
    lock = Monitor.new
    cancelled = false
    running = {}

    request = lambda do
      response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
      raise "unexpected status #{response.code}" unless response.code == "200"

      response.body
    end

    inner_race = lambda do
      inner_lock = Monitor.new
      inner_cancelled = false
      inner_running = {}
      inner_racer = lambda do
        Concurrent::Promises.future_on(executor) do
          inner_lock.synchronize do
            raise Concurrent::CancelledOperationError, "cancelled" if inner_cancelled

            inner_running[Thread.current] = true
          end
          begin
            request.call
          ensure
            inner_lock.synchronize { inner_running.delete(Thread.current) }
          end
        end
      end

      inner_racers = [inner_racer.call, inner_racer.call]
      begin
        Concurrent::Promises.any_fulfilled_future(*inner_racers).value!
      ensure
        # runs when the inner race is over, and when the outer race cancels it
        inner_lock.synchronize do
          inner_cancelled = true
          inner_running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
        end
        inner_racers.each(&:wait)
      end
    end

    racer = lambda do |body|
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          body.call
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    racers = [racer.call(request), racer.call(inner_race)]
    begin
      Concurrent::Promises.any_fulfilled_future(*racers).value!
    ensure
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end
  end

  # Race a request that's retried after the server's Retry-After delay with a plain request. The retrying racer
  # releases its resource in its ensure when it stops, and the race isn't over until it has.
  def scenario12(executor)
    id = SecureRandom.uuid
    lock = Monitor.new
    cancelled = false
    running = {}

    retrying = lambda do
      begin
        # only the attempts and the waits between them can be cancelled: the release happens even when cancelled
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          attempt_uri = url(12, "attempt=#{id}")
          loop do
            response = Net::HTTP.start(attempt_uri.host, attempt_uri.port, max_retries: 0) do |http|
              http.request_get(attempt_uri)
            end
            break response.body if response.code == "200"
            raise "unexpected attempt status #{response.code}" unless response.code == "503" && response["Retry-After"]

            # cancelling the racer interrupts the wait, so it doesn't retry
            sleep(Integer(response["Retry-After"]))
          end
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      ensure
        # the racer hasn't stopped until the release response arrives
        LOG.info("Scenario 12: retrying racer stopped, releasing")
        release_uri = url(12, "release=#{id}")
        Net::HTTP.start(release_uri.host, release_uri.port, max_retries: 0) { |http| http.request_get(release_uri) }
      end
    end

    plain = lambda do
      lock.synchronize do
        raise Concurrent::CancelledOperationError, "cancelled" if cancelled

        running[Thread.current] = true
      end
      begin
        plain_uri = url(12, id)
        response = Net::HTTP.start(plain_uri.host, plain_uri.port, max_retries: 0) { |http| http.request_get(plain_uri) }
        raise "unexpected status #{response.code}" unless response.code == "200"

        response.body
      ensure
        lock.synchronize { running.delete(Thread.current) }
      end
    end

    racers = [Concurrent::Promises.future_on(executor, &retrying), Concurrent::Promises.future_on(executor, &plain)]
    begin
      # the winner's body isn't used: the result comes from the after request
      Concurrent::Promises.any_fulfilled_future(*racers).wait
    ensure
      # cancel the loser, and wait until it, including its cleanup, has stopped
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "lost the race") }
      end
      racers.each(&:wait)
    end

    after_uri = url(12, "after=#{id}")
    Net::HTTP.start(after_uri.host, after_uri.port, max_retries: 0) { |http| http.request_get(after_uri) }.body
  end

  # Make 200 requests, with a semaphore keeping at most 10 open: the next starts as soon as one completes.
  def scenario13(executor)
    id = SecureRandom.uuid
    uri = url(13, id)
    permits = Concurrent::Semaphore.new(10)

    requests = Array.new(200) do
      # wait until fewer than 10 requests are open
      permits.acquire
      Concurrent::Promises.future_on(executor) do
        response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
        raise "scenario 13: unexpected status #{response.code}" unless response.code == "200"

        response.body
      ensure
        permits.release
      end
    end
    Concurrent::Promises.zip_futures(*requests).value!

    result_uri = url(13, "result=#{id}")
    Net::HTTP.start(result_uri.host, result_uri.port, max_retries: 0) { |http| http.request_get(result_uri) }.body
  end

  # Request each item from 0 to 99, with at most 10 requests open at a time and a 1 second timeout for each. A
  # timeout raises in the attempt's thread, so the blocked request stops and Net::HTTP.start's ensure closes its
  # connection before the permit is released. Then the item is requested again.
  def scenario14(executor)
    id = SecureRandom.uuid
    permits = Concurrent::Semaphore.new(10)

    items = Array.new(100) do |item|
      Concurrent::Promises.future_on(executor) do
        uri = url(14, "#{id}=#{item}")
        loop do
          permits.acquire
          begin
            response = Timeout.timeout(1) do
              Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
            end
            raise "scenario 14: unexpected status #{response.code}" unless response.code == "200"

            break response.body
          rescue Timeout::Error
            LOG.info("Scenario 14: item #{item} timed out, requesting it again")
          ensure
            permits.release
          end
        end
      end
    end
    Concurrent::Promises.zip_futures(*items).value!

    result_uri = url(14, "result=#{id}")
    Net::HTTP.start(result_uri.host, result_uri.port, max_retries: 0) { |http| http.request_get(result_uri) }.body
  end

  # Make 5 concurrent requests that must all succeed: the first failure cancels the others, and the result
  # request waits until they've all stopped.
  def scenario15(executor)
    id = SecureRandom.uuid
    uri = url(15, id)
    lock = Monitor.new
    cancelled = false
    running = {}

    requests = Array.new(5) do
      Concurrent::Promises.future_on(executor) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "cancelled" if cancelled

          running[Thread.current] = true
        end
        begin
          response = Net::HTTP.start(uri.host, uri.port, max_retries: 0) { |http| http.request_get(uri) }
          raise "scenario 15: request failed with status #{response.code}" unless response.code == "200"

          response.body
        ensure
          lock.synchronize { running.delete(Thread.current) }
        end
      end
    end

    # fail-fast "all": rejected by the first failed request, fulfilled when every request succeeds
    group = Concurrent::Promises.resolvable_future
    requests.each { |request| request.on_rejection! { |reason| group.reject(reason, false) } }
    Concurrent::Promises.zip_futures(*requests).on_fulfillment! { |*bodies| group.fulfill(bodies, false) }

    begin
      group.value!
    rescue StandardError => e
      # expected: one of the requests fails
      LOG.info("Scenario 15: group failed: #{e.message}")
    ensure
      # cancel the other requests, and wait until they've all stopped
      lock.synchronize do
        cancelled = true
        running.each_key { |thread| thread.raise(Concurrent::CancelledOperationError, "cancelled by the failure") }
      end
      requests.each(&:wait)
    end

    result_uri = url(15, "result=#{id}")
    Net::HTTP.start(result_uri.host, result_uri.port, max_retries: 0) { |http| http.request_get(result_uri) }.body
  end
end
