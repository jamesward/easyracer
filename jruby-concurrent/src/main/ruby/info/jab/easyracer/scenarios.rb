# frozen_string_literal: true

require "concurrent"
require "digest"
require "monitor"
require "net/http"
require "securerandom"
require "rjack-logback"
require "timeout"
require "uri"

java_import java.lang.management.ManagementFactory
java_import com.sun.management.OperatingSystemMXBean

class Scenarios
  LOG = RJack::SLF4J["info.jab.easyracer.Scenarios"]

  # JDK 21+ virtual-thread-per-task executor exposed as concurrent-ruby's ExecutorService.
  # JDK 25+ only exposes Executors.newVirtualThreadPerTaskExecutor() (no ThreadFactory overload in this JVM),
  # so we assign a distinct thread name per submitted task so log patterns like %thread stay readable.
  class VirtualThreadExecutorService < Concurrent::JavaExecutorService
    TASK_NAME_SEQ = java.util.concurrent.atomic.AtomicLong.new(0)

    def post(*args, &task)
      raise ArgumentError, "no block given" unless block_given?

      wrapped = proc do
        thr = java.lang.Thread.current_thread
        prior = thr.name
        thr.name = "easyracer-vt-#{TASK_NAME_SEQ.get_and_increment}"
        begin
          task.call(*args)
        ensure
          thr.name = prior
        end
      end
      super(*args, &wrapped)
    end

    private

    def ns_initialize(opts = {})
      @fallback_policy = opts.fetch(:fallback_policy, :abort)
      @executor = java.util.concurrent.Executors.newVirtualThreadPerTaskExecutor
    end
  end

  class << self
    # Prefer virtual threads for blocking HTTP racers (e.g. scenario 3); falls back on older JDKs.
    def async_executor
      @async_executor ||= begin
        VirtualThreadExecutorService.new(auto_terminate: false)
      rescue StandardError
        Concurrent.global_io_executor
      end
    end
  end

  private

  def join_uri(path)
    suffix = path.delete_prefix("/")
    URI.join("#{@base}/", suffix)
  end

  def sleep(seconds)
    Kernel.sleep(seconds)
  end

  def fetch_response(path, read_timeout: nil)
    uri = join_uri(path)
    limit = read_timeout.nil? ? 300 : read_timeout
    Net::HTTP.start(
      uri.hostname,
      uri.port,
      open_timeout: 5,
      read_timeout: limit,
      use_ssl: uri.scheme == "https"
    ) do |http|
      http.request(Net::HTTP::Get.new(uri))
    end
  end

  # A 200 response's body is a result; anything else is a loser (nil).
  def response_to_result(response)
    return nil unless response.code.to_i == 200

    response.body.to_s.strip
  end

  def request(path, read_timeout: nil)
    response_to_result(fetch_response(path, read_timeout: read_timeout))
  rescue StandardError
    nil
  end

  # First non-nil result wins. Stop publishing late losing (nil) results once a winner is observed.
  def race(builders)
    completion = Queue.new
    winner = Concurrent::AtomicBoolean.new(false)
    futures = builders.map do |builder|
      Concurrent::Future.execute(executor: self.class.async_executor) do
        result = begin
          builder.call
        rescue StandardError
          nil
        end
        completion.push(result) if !result.nil? || !winner.true?
      end
    end

    builders.size.times do
      result = completion.pop
      unless result.nil?
        winner.make_true
        return result
      end
    end
    nil
  ensure
    winner&.make_true
    futures&.each do |future|
      begin
        future.cancel
      rescue StandardError
        nil
      end
    end
  end

  def scenario8_flow
    open_res = fetch_response("/8?open")
    return nil unless open_res.code.to_i == 200

    resource_id = open_res.body.to_s.strip
    LOG.info("Scenario 8: opened resource id=#{resource_id}")
    verdict = nil
    begin
      use_res = fetch_response("/8?use=#{resource_id}")
      verdict = response_to_result(use_res)
    ensure
      begin
        LOG.info("Scenario 8: closing resource id=#{resource_id}")
        fetch_response("/8?close=#{resource_id}")
      rescue StandardError
        nil
      end
    end
    verdict
  rescue StandardError
    nil
  end

  def scenario10_poll_loop(id, cancelled)
    os_bean = ManagementFactory.get_platform_mx_bean(OperatingSystemMXBean.java_class)
    processors = Java::java.lang.Runtime.get_runtime.available_processors
    loop do
      load = os_bean.get_process_cpu_load
      load = 0.0 if load.negative?
      sample = load * processors
      response = fetch_response("/10?#{id}=#{sample}")
      code = response.code.to_i
      if code >= 200 && code < 300
        cancelled.make_true
        return response_to_result(response)
      elsif code >= 300 && code < 400
        sleep(1)
      else
        cancelled.make_true
        return nil
      end
    end
  end

  public

  # Analogous concept of Constructor in Java
  def initialize(base_url)
    @base = base_url.to_s.chomp("/")
  end

  def scenario1
    LOG.info("Scenario 1")
    race([
      -> { request("/1") },
      -> { request("/1") }
    ])
  end

  def scenario2
    LOG.info("Scenario 2")
    race([
      -> { request("/2") },
      -> { request("/2") }
    ])
  end

  def scenario3
    LOG.info("Scenario 3")
    race(
      Array.new(10_000) { 
        -> { request("/3") 
      } 
    })
  end

  def scenario4
    LOG.info("Scenario 4")
    race([
      -> { request("/4", read_timeout: 1) },
      -> { request("/4") }
    ])
  end

  def scenario5
    LOG.info("Scenario 5")
    race([
      -> { request("/5") },
      -> { request("/5") }
    ])
  end

  def scenario6
    LOG.info("Scenario 6")
    race([
      -> { request("/6") },
      -> { request("/6") },
      -> { request("/6") }
    ])
  end

  # Hedging: primary GET immediately, duplicate GET after ≥3s (server checks ~2s gap).
  def scenario7
    LOG.info("Scenario 7")
    race([
      -> { request("/7") },
      -> { sleep(3); request("/7") }
    ])
  end

  # Race two open→use→close pipelines; always close in ensure (server couples winner to close id).
  def scenario8
    LOG.info("Scenario 8")
    race([-> { scenario8_flow }, -> { scenario8_flow }])
  end

  def scenario9
    LOG.info("Scenario 9")
    observations = Concurrent::Array.new
    futures = Array.new(10) do
      Concurrent::Future.execute(executor: self.class.async_executor) do
        resp = fetch_response("/9")
        observations << { at: Time.now, resp: resp }
      rescue StandardError
        observations << { at: Time.now, resp: nil }
      end
    end
    futures.each do |f|
      raise "scenario 9 timeout" unless f.wait(120)
    end
    pieces = observations.sort_by { |row| row[:at] }
      .filter_map { |row| row[:resp] }
      .select { |r| r.code.to_i == 200 }
      .map { |r| r.body.to_s.strip }
    pieces.join
  end

  # Blocker connection + CPU digest loop + load polling (server checks mean load during block).
  def scenario10
    LOG.info("Scenario 10")
    id = SecureRandom.uuid.to_s
    cancelled = Concurrent::AtomicBoolean.new(false)

    cpu_future = Concurrent::Future.execute(executor: self.class.async_executor) do
      buf = SecureRandom.random_bytes(512)
      buf = Digest::SHA512.digest(buf) until cancelled.true?
    end

    blocker_future = Concurrent::Future.execute(executor: self.class.async_executor) do
      begin
        fetch_response("/10?#{id}")
      rescue StandardError
        nil
      ensure
        cancelled.make_true
      end
    end

    verdict = scenario10_poll_loop(id, cancelled)
    blocker_future.wait(120)
    begin
      cpu_future.cancel
    rescue StandardError
      nil
    end
    verdict
  end

  # Triple concurrent GET: third arrival wins (README: nested race semantics).
  def scenario11
    LOG.info("Scenario 11")
    race(Array.new(3) { -> { request("/11") } })
  end

  # Race a request that's retried after the server's Retry-After delay with a plain request. The retrying racer
  # waits on the `cancelled` event, so cancelling it wakes it up instead of letting it retry, and it makes the
  # release request in its own `ensure`. The race only finishes once both racers have stopped.
  def scenario12
    LOG.info("Scenario 12")
    id = SecureRandom.uuid.to_s
    executor = self.class.async_executor
    cancelled = Concurrent::Event.new

    retrying = Concurrent::Promises.future_on(executor) do
      loop do
        response = Net::HTTP.get_response(join_uri("/12?attempt=#{id}"))
        retry_after = response["Retry-After"]
        if response.code.to_i == 200
          break response.body.to_s
        elsif response.code.to_i == 503 && !retry_after.nil?
          # Event#wait returns true when the event is set before the delay is over
          raise Concurrent::CancelledOperationError, "scenario 12 retrying racer cancelled" if cancelled.wait(Integer(retry_after))
        else
          raise "scenario 12 attempt: unexpected status #{response.code}"
        end
      end
    ensure
      # the racer hasn't stopped until the release response arrives
      LOG.info("Scenario 12: retrying racer stopped, releasing")
      Net::HTTP.get_response(join_uri("/12?release=#{id}"))
    end

    plain = Concurrent::Promises.future_on(executor) do
      response = Net::HTTP.get_response(join_uri("/12?#{id}"))
      raise "scenario 12 plain: unexpected status #{response.code}" unless response.code.to_i == 200

      response.body.to_s
    end

    begin
      Concurrent::Promises.any_fulfilled_future(retrying, plain).wait
    ensure
      # cancel the loser, then wait for both racers, including the loser's cleanup, to stop
      cancelled.set
      [retrying, plain].each(&:wait)
    end
    Net::HTTP.get_response(join_uri("/12?after=#{id}")).body.to_s.strip
  end

  # 200 requests, with a semaphore keeping at most 10 open: the next starts as soon as one completes.
  def scenario13
    LOG.info("Scenario 13")
    id = SecureRandom.uuid.to_s
    executor = self.class.async_executor
    uri = join_uri("/13?#{id}")
    permits = Concurrent::Semaphore.new(10)

    requests = Array.new(200) do
      # wait until fewer than 10 requests are open
      permits.acquire
      Concurrent::Promises.future_on(executor) do
        response = Net::HTTP.get_response(uri)
        raise "scenario 13: unexpected status #{response.code}" unless response.code.to_i == 200

        response.body.to_s
      ensure
        permits.release
      end
    end
    Concurrent::Promises.zip_futures(*requests).value!

    Net::HTTP.get_response(join_uri("/13?result=#{id}")).body.to_s.strip
  end

  # One request per item, at most 10 open at a time. Each attempt runs in Timeout.timeout(1), which raises in the
  # attempt's thread when it expires, so the blocked request stops and Net::HTTP.start's ensure closes its
  # connection before the permit is released. Then the item is requested again.
  def scenario14
    LOG.info("Scenario 14")
    id = SecureRandom.uuid.to_s
    executor = self.class.async_executor
    permits = Concurrent::Semaphore.new(10)

    items = Array.new(100) do |item|
      Concurrent::Promises.future_on(executor) do
        uri = join_uri("/14?#{id}=#{item}")
        loop do
          permits.acquire
          begin
            response = Timeout.timeout(1) do
              # no automatic retry, so a request is only made again after its timeout
              Net::HTTP.start(uri.hostname, uri.port, max_retries: 0) do |http|
                http.request(Net::HTTP::Get.new(uri))
              end
            end
            raise "scenario 14: unexpected status #{response.code}" unless response.code.to_i == 200

            break response.body.to_s
          rescue Timeout::Error
            LOG.info("Scenario 14: item #{item} timed out, retrying")
          ensure
            permits.release
          end
        end
      end
    end
    Concurrent::Promises.zip_futures(*items).value!

    Net::HTTP.get_response(join_uri("/14?result=#{id}")).body.to_s.strip
  end

  # 5 requests that must all succeed. The group fails as soon as one request fails; then the other requests are
  # cancelled by closing their connections from this thread, which wakes their blocked reads, and the result
  # request waits until they've all stopped.
  def scenario15
    LOG.info("Scenario 15")
    id = SecureRandom.uuid.to_s
    executor = self.class.async_executor
    uri = join_uri("/15?#{id}")
    # guards opening and closing the connections, so cancelling can't miss a connection that's being opened
    lock = Monitor.new
    cancelled = false
    connections = Array.new(5) do
      http = Net::HTTP.new(uri.hostname, uri.port)
      # no automatic retry: a request whose connection is closed by the cancellation fails
      http.max_retries = 0
      # Net::HTTP#request reconnects if the connection was closed before it started, so refuse to once cancelled
      http.define_singleton_method(:connect) do
        lock.synchronize do
          raise Concurrent::CancelledOperationError, "scenario 15 request cancelled" if cancelled

          super()
        end
      end
      http
    end

    requests = connections.map do |http|
      Concurrent::Promises.future_on(executor) do
        lock.synchronize { http.start }
        response = http.request(Net::HTTP::Get.new(uri))
        raise "scenario 15: request failed with status #{response.code}" unless response.code.to_i == 200

        response.body.to_s
      ensure
        lock.synchronize { http.finish if http.started? }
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
      # cancel the other requests, then wait for them all to stop
      lock.synchronize do
        cancelled = true
        connections.each { |http| http.finish if http.started? }
      end
      requests.each(&:wait)
    end

    Net::HTTP.get_response(join_uri("/15?result=#{id}")).body.to_s.strip
  end

  def scenario(number)
    case number
    when 1 then scenario1
    when 2 then scenario2
    when 3 then scenario3
    when 4 then scenario4
    when 5 then scenario5
    when 6 then scenario6
    when 7 then scenario7
    when 8 then scenario8
    when 9 then scenario9
    when 10 then scenario10
    when 11 then scenario11
    when 12 then scenario12
    when 13 then scenario13
    when 14 then scenario14
    when 15 then scenario15
    else raise ArgumentError, "unknown scenario: #{number}"
    end
  end
end
