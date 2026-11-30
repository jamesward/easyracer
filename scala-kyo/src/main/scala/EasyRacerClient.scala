import com.sun.management.OperatingSystemMXBean
import kyo.*

import scala.collection.immutable.SortedMap

import java.lang.management.ManagementFactory
import java.security.MessageDigest


object EasyRacerClient extends KyoApp:

  // The default HttpClient config has a 5s request timeout and follows redirects, neither of which works
  // for these scenarios: scenarios 7 and 10 hold the connection open for many seconds, and scenario 10
  // relies on observing 3xx responses from the reporter without auto-following them.
  private inline def withClient[A, S](v: A < (Async & Abort[HttpException] & S)): A < (Async & Abort[HttpException] & S) =
    HttpClient.withConfig(_.timeout(Duration.Infinity).followRedirects(false))(v)

  def scenario1(scenarioUrl: Int => String) =
    val url = scenarioUrl(1)
    val req = HttpClient.getText(url)
    Async.race(req, req)

  def scenario2(scenarioUrl: Int => String) =
    val url = scenarioUrl(2)
    val req = HttpClient.getText(url)
    Async.race(req, req)

  def scenario3(scenarioUrl: Int => String) =
    val url = scenarioUrl(3)
    val reqs = Seq.fill(10000):
      HttpClient.getText(url)
    Async.race(reqs)

  def scenario4(scenarioUrl: Int => String) =
    val url = scenarioUrl(4)
    val req = HttpClient.getText(url)
    val reqWithTimeout = Async.timeout(1.seconds)(req)
    Async.race(req, reqWithTimeout)

  def scenario5(scenarioUrl: Int => String) =
    val url = scenarioUrl(5)
    val req = HttpClient.getText(url)
    Async.race(req, req)

  def scenario6(scenarioUrl: Int => String) =
    val url = scenarioUrl(6)
    val req = HttpClient.getText(url)
    Async.race(req, req, req)

  def scenario7(scenarioUrl: Int => String) =
    val url = scenarioUrl(7)
    val req = HttpClient.getText(url)
    val delayedReq = Async.delay(4.seconds)(req)
    Async.race(req, delayedReq)

  def scenario8(scenarioUrl: Int => String): String < (Abort[HttpException] & Async) =
    val baseUrl = scenarioUrl(8)
    case class MyResource(id: String):
      def close: Unit < Async =
        Abort.run(HttpClient.getText(s"$baseUrl?close=$id")).unit

    val myResource = direct:
      val id = HttpClient.getText(s"$baseUrl?open").now
      Scope.acquireRelease(MyResource(id))(_.close).now

    val reqRes =
      Scope.run:
        direct:
          val resource: MyResource = myResource.now
          HttpClient.getText(s"$baseUrl?use=${resource.id}").now

    Async.race(reqRes, reqRes)

  def scenario9(scenarioUrl: Int => String) =
    val url = scenarioUrl(9)

    val req =
        direct:
          val body = HttpClient.getText(url).now
          val now = Clock.now.now
          now -> body

    val reqs = Seq.fill(10)(req)

    direct:
      val successes = SortedMap.from(Async.gather(reqs).now)
      successes.values.mkString

  def scenario10(scenarioUrl: Int => String) =
    val baseUrl = scenarioUrl(10)
    val messageDigest = MessageDigest.getInstance("SHA-512")

    // recursive digesting
    def blocking(bytesEffect: Seq[Byte] < (Abort[HttpException] & Async)): Seq[Byte] < (Abort[HttpException] & Async) =
      Sync.defer:
        bytesEffect.map: bytes =>
          blocking(messageDigest.digest(bytes.toArray).toSeq)

    // runs blocking code while the request is open
    def blocker(id: String): String < (Abort[HttpException] & Async) =
      Async.race(
        HttpClient.getText(s"$baseUrl?$id"),
        blocking(Random.nextBytes(512)).map(_ => ""),
      )

    // sends CPU usage every second until the server says to stop
    def reporter(id: String): String < (Abort[HttpException] & Async) =
      val osBean = ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean])
      val load = osBean.getProcessCpuLoad * osBean.getAvailableProcessors

      direct:
        val resp = HttpClient.getTextResponse(s"$baseUrl?$id=$load", failOnError = false).now
        val status = resp.status
        val body = resp.fields.body

        if status.isRedirect then
          Async.delay(1.seconds)(reporter(id)).now
        else if status.isSuccess then
          body
        else
          Abort.fail(HttpStatusException(status, "GET", baseUrl, body)).now

    direct:
      val id = Random.nextStringAlphanumeric(8).now
      val (_, result) = Async.zip(blocker(id), reporter(id)).now
      result

  def scenario11(scenarioUrl: Int => String) =
    val url = scenarioUrl(11)
    val req = HttpClient.getText(url)
    Async.race(Async.race(req, req), req)

  def scenario12(scenarioUrl: Int => String): String < (Abort[HttpException] & Async) =
    val url = scenarioUrl(12)

    // retries after each 503's Retry-After delay; the delay is interrupted when this racer loses
    def attempt(id: String): String < (Abort[HttpException] & Async) =
      direct:
        val resp = HttpClient.getTextResponse(s"$url?attempt=$id", failOnError = false).now
        val retryAfter = resp.headers.get("Retry-After").flatMap(s => Maybe.fromOption(s.toIntOption))
        if resp.status.isSuccess then
          resp.fields.body
        else if resp.status == HttpStatus.ServiceUnavailable && retryAfter.nonEmpty then
          Async.delay(retryAfter.get.seconds)(attempt(id)).now
        else
          Abort.fail(HttpStatusException(resp.status, "GET", url, resp.fields.body)).now

    // when this racer stops for any reason, including being interrupted, its finalizer makes the release request
    // and then completes `released`, so the code after the race can wait for the loser's cleanup
    def retrying(id: String, released: Promise[Unit, Any]): String < (Abort[HttpException] & Async) =
      val release = Abort.run(HttpClient.getText(s"$url?release=$id")).andThen(released.completeUnitDiscard)
      Scope.run:
        Scope.ensure(release).andThen(attempt(id))

    direct:
      val id = Random.nextStringAlphanumeric(16).now
      val released = Promise.init[Unit, Any].now
      Async.race(retrying(id, released), HttpClient.getText(s"$url?$id")).unit.now
      // the race interrupts the loser without waiting for it, so wait for its cleanup to finish
      released.get.now
      HttpClient.getText(s"$url?after=$id").now

  def scenario13(scenarioUrl: Int => String): String < (Abort[HttpException] & Async) =
    val url = scenarioUrl(13)

    direct:
      val id = Random.nextStringAlphanumeric(16).now
      // 200 requests, with at most 10 running at a time: each finished request starts the next
      Async.fill(200, concurrency = 10)(HttpClient.getText(s"$url?$id")).unit.now
      HttpClient.getText(s"$url?result=$id").now

  def scenario14(scenarioUrl: Int => String): String < (Abort[HttpException] & Async) =
    val url = scenarioUrl(14)

    // the timeout interrupts the request, which closes its connection, and then the item is requested again
    def item(id: String, n: Int): String < (Abort[HttpException] & Async) =
      Abort.recover[Timeout](_ => item(id, n)):
        Async.timeout(1.seconds)(HttpClient.getText(s"$url?$id=$n"))

    direct:
      val id = Random.nextStringAlphanumeric(16).now
      // one request per item, with at most 10 running at a time
      Async.foreach(0 until 100, concurrency = 10)(n => item(id, n)).unit.now
      HttpClient.getText(s"$url?result=$id").now

  def scenario15(scenarioUrl: Int => String): String < (Abort[HttpException] & Async) =
    val url = scenarioUrl(15)

    // each request counts down `stopped` when it stops for any reason, including being interrupted
    def req(id: String, stopped: Latch): String < (Abort[HttpException] & Async) =
      Scope.run:
        Scope.ensure(stopped.release).andThen(HttpClient.getText(s"$url?$id"))

    direct:
      val id = Random.nextStringAlphanumeric(16).now
      val stopped = Latch.init(5).now
      // all 5 must succeed: the first failure interrupts the others and fails the group, which is expected here
      Abort.run[HttpException](Async.fill(5, concurrency = 5)(req(id, stopped))).unit.now
      // the failure doesn't wait for the interrupted requests, so wait for them to stop
      stopped.await.now
      HttpClient.getText(s"$url?result=$id").now

  def scenarios = Seq(scenario1, scenario2, scenario3, scenario4, scenario5, scenario6, scenario7, scenario8, scenario9, scenario10, scenario11, scenario12, scenario13, scenario14, scenario15)

  // Each run gets its own HttpClient with a pool large enough for scenario 3's 10k racers
  private def withScenarioClient[A, S](v: A < (Async & Abort[HttpException] & S)): A < (Async & Abort[HttpException] & Scope & S) =
    HttpClient.init(maxConnectionsPerHost = 10_100).map: client =>
      HttpClient.let(client):
        withClient(v)

  // With no arguments, runs all scenarios against http://localhost:8080
  // With a scenario number and a base URL, runs that scenario, prints its result, and exits
  run:
    args.toSeq match
      case Seq(num, baseUrl) =>
        def scenarioUrl(scenario: Int) = s"${baseUrl.stripSuffix("/")}/$scenario"
        num.toIntOption.filter(n => n >= 1 && n <= scenarios.size) match
          case Some(n) =>
            direct:
              val result = withScenarioClient(scenarios(n - 1)(scenarioUrl)).now
              Console.printLine(result).now
              // don't wait for leftover fibers or connections
              Sync.defer(java.lang.System.exit(0)).now
          case None =>
            Abort.fail(s"Unknown scenario: $num")
      case Seq() =>
        def scenarioUrl(scenario: Int) = s"http://localhost:8080/$scenario"
        withScenarioClient(Kyo.collectAll(scenarios.map(s => s(scenarioUrl))))
      case _ =>
        Abort.fail("usage: scala-kyo [<scenario 1-15> <base url>]")
