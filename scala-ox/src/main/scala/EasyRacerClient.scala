import com.sun.management.OperatingSystemMXBean

import scala.concurrent.duration.*
import sttp.client3.*
import sttp.model.Uri
import ox.*
import sttp.model.Uri.QuerySegment

import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.util.UUID
import scala.annotation.tailrec
import scala.util.Random


object EasyRacerClient extends OxApp:
  private val backend = HttpClientSyncBackend()
  private def scenarioRequest(uri: Uri): Request[String, Any] = basicRequest.get(uri).response(asStringAlways)

  def scenario1(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(1)
    def req = scenarioRequest(url).send(backend).body
    raceSuccess(req, req)

  def scenario2(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(2)
    def req = scenarioRequest(url).send(backend)
    raceSuccess(req, req).body

  def scenario3(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(3)
    val reqs = Seq.fill(10000): () =>
      scenarioRequest(url).send(backend)
    raceSuccess(reqs).body

  def scenario4(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(4)
    def req = scenarioRequest(url).send(backend).body
    raceSuccess(timeout(1.second)(req), req)

  def scenario5(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(5)
    def req = basicRequest.get(url).response(asString.getRight).send(backend).body
    raceSuccess(req, req)

  def scenario6(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(6)
    def req = basicRequest.get(url).response(asString.getRight).send(backend).body
    raceSuccess(req, req, req)

  def scenario7(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(7)
    def req = scenarioRequest(url).send(backend).body
    def delayedReq =
      Thread.sleep(4000)
      req
    raceSuccess(req, delayedReq)

  def scenario8(scenarioUrl: Int => Uri): String =
    def req(url: Uri) = basicRequest.get(url).response(asString.getRight).send(backend).body

    def open = req(uri"${scenarioUrl(8)}?open")
    def use(id: String) = req(uri"${scenarioUrl(8)}?use=$id")
    def close(id: String) = req(uri"${scenarioUrl(8)}?close=$id")

    def reqRes = supervised:
      val id = useInScope(open)(close)
      use(id)

    raceSuccess(reqRes, reqRes)

  def scenario9(scenarioUrl: Int => Uri): String =
    def req =
      val body = basicRequest.get(scenarioUrl(9)).response(asString.getRight).send(backend).body
      val now = System.nanoTime
      now -> body

    unsupervised:
      val forks = Seq.fill(10)(forkUnsupervised(req))
      forks.map(_.joinEither()).collect:
        case Right(v) => v
      .sortBy(_._1).map(_._2).mkString

  def scenario10(scenarioUrl: Int => Uri): String =
    val id = Random.nextString(8)

    def req(url: Uri) =
      basicRequest.get(url).response(asStringAlways).send(backend)

    val messageDigest = MessageDigest.getInstance("SHA-512")

    def blocking(): Unit =
      var result = Random.nextBytes(512)
      while (!Thread.interrupted())
        result = messageDigest.digest(result)

    def blocker =
      val url = scenarioUrl(10).addQuerySegment(QuerySegment.Plain(id))
      raceSuccess(req(url), blocking())

    @tailrec
    def reporter: String =
      val osBean = ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean])
      val load = osBean.getProcessCpuLoad * osBean.getAvailableProcessors
      val resp = req(scenarioUrl(10).addQuerySegment(QuerySegment.KeyValue(id, load.toString)))
      if resp.code.isRedirect then
        Thread.sleep(1000)
        reporter
      else if resp.code.isSuccess then
        resp.body
      else
        throw Error(resp.body)

    val (_, result) = par(blocker, reporter)
    result

  def scenario11(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(11)
    def req = scenarioRequest(url).send(backend).body
    raceSuccess(raceSuccess(req, req), req)


  def scenario12(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(12)
    val id = UUID.randomUUID().toString

    // requests until it gets a 200, waiting the Retry-After delay after each 503; the wait is interrupted when this racer loses
    @tailrec
    def attempt(): String =
      val resp = basicRequest.get(uri"$url?attempt=$id").response(asStringAlways).send(backend)
      val retryAfter = resp.header("Retry-After").flatMap(_.toLongOption)
      if resp.code.code == 200 then resp.body
      else if resp.code.code == 503 && retryAfter.isDefined then
        sleep(retryAfter.get.seconds)
        attempt()
      else throw Exception(s"invalid response: ${resp.code}")

    // the cleanup runs however the racer stops, and the racer hasn't stopped until the release response arrives
    def retrying =
      try attempt()
      finally basicRequest.get(uri"$url?release=$id").response(asStringAlways).send(backend)

    def plain = basicRequest.get(url.addQuerySegment(QuerySegment.Plain(id))).response(asString.getRight).send(backend).body

    // the race only returns once the loser, including its cleanup, has stopped
    raceSuccess(retrying, plain)

    basicRequest.get(uri"$url?after=$id").response(asStringAlways).send(backend).body

  def scenario13(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(13)
    val id = UUID.randomUUID().toString

    def req = basicRequest.get(url.addQuerySegment(QuerySegment.Plain(id))).response(asString.getRight).send(backend).body

    // at most 10 requests run at once; the next starts as soon as one completes
    (1 to 200).mapPar(10)(_ => req)

    basicRequest.get(uri"$url?result=$id").response(asStringAlways).send(backend).body

  def scenario14(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(14)
    val id = UUID.randomUUID().toString

    def req(item: Int) =
      basicRequest.get(url.addQuerySegment(QuerySegment.KeyValue(id, item.toString))).response(asString.getRight).send(backend).body

    // the timeout interrupts the request, which closes its connection, then the item is requested again
    @tailrec
    def fetch(item: Int): String =
      timeoutOption(1.second)(req(item)) match
        case Some(body) => body
        case None => fetch(item)

    // at most 10 items are requested at once
    (0 until 100).mapPar(10)(fetch)

    basicRequest.get(uri"$url?result=$id").response(asStringAlways).send(backend).body

  def scenario15(scenarioUrl: Int => Uri): String =
    val url = scenarioUrl(15)
    val id = UUID.randomUUID().toString

    class RequestFailed extends Exception("request failed")

    def req =
      val resp = basicRequest.get(url.addQuerySegment(QuerySegment.Plain(id))).response(asStringAlways).send(backend)
      if resp.code.isSuccess then resp.body else throw RequestFailed()

    // par fails fast: the failed request interrupts the others, and par only returns or throws after they've all stopped
    try par(Seq.fill(5)(() => req))
    catch case _: RequestFailed => () // expected: one of the requests fails

    basicRequest.get(uri"$url?result=$id").response(asStringAlways).send(backend).body

  def scenarios(scenarioUrl: Int => Uri): Seq[() => String] = Seq(
    () => scenario1(scenarioUrl),
    () => scenario2(scenarioUrl),
    () => scenario3(scenarioUrl),
    () => scenario4(scenarioUrl),
    () => scenario5(scenarioUrl),
    () => scenario6(scenarioUrl),
    () => scenario7(scenarioUrl),
    () => scenario8(scenarioUrl),
    () => scenario9(scenarioUrl),
    () => scenario10(scenarioUrl),
    () => scenario11(scenarioUrl),
    () => scenario12(scenarioUrl),
    () => scenario13(scenarioUrl),
    () => scenario14(scenarioUrl),
    () => scenario15(scenarioUrl),
  )

  // With no arguments, runs all scenarios against http://localhost:8080
  // With a scenario number and a base URL, runs that scenario and prints its result
  def run(args: Vector[String])(using Ox): ExitCode =
    args match
      case Vector(num, baseUrl) =>
        val all = scenarios(scenario => Uri.unsafeParse(s"${baseUrl.stripSuffix("/")}/$scenario"))
        num.toIntOption.filter(n => n >= 1 && n <= all.size) match
          case Some(n) =>
            println(all(n - 1)())
            ExitCode.Success
          case None =>
            Console.err.println(s"Unknown scenario: $num")
            ExitCode.Failure(2)
      case Vector() =>
        def scenarioUrl(scenario: Int) = uri"http://localhost:8080/$scenario"
        scenarios(scenarioUrl).foreach: s =>
          println(s())
        ExitCode.Success
      case _ =>
        Console.err.println("usage: scala-ox [<scenario 1-15> <base url>]")
        ExitCode.Failure(2)
