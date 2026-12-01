import com.sun.management.OperatingSystemMXBean
import zio.{Schedule, *}
import zio.http.*
import zio.direct.*
import zio.http.netty.NettyConfig

import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.util.concurrent.TimeoutException
import scala.collection.immutable.SortedMap
import scala.annotation.tailrec

// Note that code is intentionally NOT shared across different scenarios, except for the url / config handling
object EasyRacerClient extends ZIOAppDefault:

  def scenario1(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(1)
      val req = Client.batched(Request.get(url))
      val winner = req.race(req).run
      winner.body.asString.run


  def scenario2(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(2)
      val req = Client.batched(Request.get(url))
      val winner = req.race(req).run
      winner.body.asString.run


  def scenario3(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(3)
      val reqs = Seq.fill(10000)(Client.batched(Request.get(url)))
      val winner = ZIO.raceAll(reqs.head, reqs.tail).run
      winner.body.asString.run


  def scenario4(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(4)
      val req = Client.batched(Request.get(url))
      val winner = req.timeoutFail(TimeoutException())(1.seconds).race(req).run
      winner.body.asString.run


  def scenario5(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(5)
      val req = Client.batched(Request.get(url)).filterOrFail(_.status.isSuccess)(Error())
      val winner = req.race(req).run
      winner.body.asString.run


  def scenario6(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(6)
      val req = Client.batched(Request.get(url)).filterOrFail(_.status.isSuccess)(Error())
      val winner = ZIO.raceAll(req, Seq(req, req)).run
      winner.body.asString.run


  def scenario7(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(7)
      val req = Client.batched(Request.get(url))
      val winner = req.race(req.delay(4.seconds)).run
      winner.body.asString.run


  def scenario8(scenarioUrl: Int => String) =
    def req(url: String) =
      defer:
        val resp = Client.batched(Request.get(url)).filterOrFail(_.status.isSuccess)(Error()).run
        resp.body.asString.run

    val open = req(scenarioUrl(8) + "?open")
    def use(id: String) = req(scenarioUrl(8) + s"?use=$id")
    def close(id: String) = req(scenarioUrl(8) + s"?close=$id")

    val reqRes = ZIO.acquireReleaseWith(open)(close(_).orDie)(use)

    reqRes.race(reqRes)


  def scenario9(scenarioUrl: Int => String) =
    val req =
      defer:
        val url = scenarioUrl(9)
        val resp = Client.batched(Request.get(url)).filterOrFail(_.status.isSuccess)(Error()).run
        val body = resp.body.asString.run
        val now = Clock.nanoTime.run
        now -> body

    defer(Use.withParallelEval):
      val responses = Queue.unbounded[(Long, String)].run
      for _ <- 1 to 10 do
        req.option.run match
          case Some(resp) => responses.offer(resp).run
          case None => ()

      responses.takeAll.run.to(SortedMap).values.mkString


  def scenario10(scenarioUrl: Int => String) =

    def reporter(id: String): ZIO[Client & Scope, Throwable, String] =
      val osBean = ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean])
      val load = osBean.getProcessCpuLoad * osBean.getAvailableProcessors
      defer:
        val resp = Client.batched(Request.get(scenarioUrl(10) + s"?$id=$load")).run
        if resp.status.isRedirection then
          reporter(id).delay(1.second).run
        else if resp.status.isSuccess then
          resp.body.asString.run
        else
          val body = resp.body.asString.run
          ZIO.fail(Error(body)).run

    defer:
      val id = Random.nextString(8).run
      val messageDigest = MessageDigest.getInstance("SHA-512")
      val seed = Random.nextBytes(512).run

      val blocking = ZIO.attemptBlockingInterrupt:
        var result = seed.toArray
        while (!Thread.interrupted())
          result = messageDigest.digest(result)

      val blocker =
        Client.batched(Request.get(scenarioUrl(10) + s"?$id")).race(blocking) *> ZIO.never

      blocker.fork.run
      reporter(id).run

  def scenario11(scenarioUrl: Int => String) =
    defer:
      val url = scenarioUrl(11)
      val req = Client.batched(Request.get(url))
      val winner = req.race(req).race(req).run
      winner.body.asString.run

  def scenario12(scenarioUrl: Int => String) =
    def req(query: String) = Client.batched(Request.get(scenarioUrl(12) + s"?$query"))

    // retries after each 503's Retry-After delay; the delay is interrupted when this racer loses
    def attempt(id: String): ZIO[Client, Throwable, String] =
      req(s"attempt=$id").flatMap: resp =>
        resp.rawHeader("Retry-After").flatMap(_.toIntOption) match
          case _ if resp.status.isSuccess => resp.body.asString
          case Some(seconds) if resp.status == Status.ServiceUnavailable => attempt(id).delay(seconds.seconds)
          case _ => ZIO.fail(Error("invalid response"))

    defer:
      val id = Random.nextUUID.run.toString
      val plain = req(id).filterOrFail(_.status.isSuccess)(Error())
      // race waits for the interrupted loser, including its release finalizer, to stop
      attempt(id).ensuring(req(s"release=$id").orDie).race(plain).run
      req(s"after=$id").flatMap(_.body.asString).run


  def scenario13(scenarioUrl: Int => String) =
    defer:
      val id = Random.nextUUID.run.toString
      val req = Client.batched(Request.get(scenarioUrl(13) + s"?$id")).filterOrFail(_.status.isSuccess)(Error())
      ZIO.foreachParDiscard(1 to 200)(_ => req).withParallelism(10).run
      Client.batched(Request.get(scenarioUrl(13) + s"?result=$id")).flatMap(_.body.asString).run


  def scenario14(scenarioUrl: Int => String) =
    defer:
      val id = Random.nextUUID.run.toString
      val req = (item: Int) =>
        Client.batched(Request.get(scenarioUrl(14) + s"?$id=$item")).filterOrFail(_.status.isSuccess)(Error())
      // a timeout interrupts the request, closing its connection, and the item is requested again
      ZIO.foreachParDiscard(0 until 100)(req(_).timeout(1.second).repeatUntil(_.isDefined)).withParallelism(10).run
      Client.batched(Request.get(scenarioUrl(14) + s"?result=$id")).flatMap(_.body.asString).run


  def scenario15(scenarioUrl: Int => String) =
    defer:
      val id = Random.nextUUID.run.toString
      val req = Client.batched(Request.get(scenarioUrl(15) + s"?$id")).filterOrFail(_.status.isSuccess)(Error())
      // the first failure interrupts the other requests and waits for them to stop
      val t0 = java.lang.System.nanoTime()
      val ms = () => (java.lang.System.nanoTime() - t0) / 1000000
      val timed = (ZIO.succeed(java.lang.System.err.println(s"scenario 15: request starting at ${ms()}ms")) *> req).tapBoth(e => ZIO.succeed(java.lang.System.err.println(s"scenario 15: request failed at ${ms()}ms: $e")), _ => ZIO.unit)
        .onInterrupt(ZIO.succeed(java.lang.System.err.println(s"scenario 15: request interrupted at ${ms()}ms")))
      ZIO.collectAllParDiscard(List.fill(5)(timed)).ignore.run
      ZIO.succeed(java.lang.System.err.println(s"scenario 15: group done at ${ms()}ms (JVM: ${java.lang.management.ManagementFactory.getRuntimeMXBean.getInputArguments}, cores ${java.lang.Runtime.getRuntime.availableProcessors})")).run
      Client.batched(Request.get(scenarioUrl(15) + s"?result=$id")).flatMap(_.body.asString).run

  def scenarios(scenarioUrl: Int => String) = Seq(
    scenario1,
    scenario2,
    scenario3,
    scenario4,
    scenario5,
    scenario6,
    scenario7,
    scenario8,
    scenario9,
    scenario10,
    scenario11,
    scenario12,
    scenario13,
    scenario14,
    scenario15,
  ).map(_.apply(scenarioUrl))

//  def scenarios(scenarioUrl: Int => String) = Seq(scenario11).map(_.apply(scenarioUrl))

  def all(scenarioUrl: Int => String) = ZIO.collectAll(scenarios(scenarioUrl))

  val clientConfig = Client.Config.default.disabledConnectionPool

  // With no arguments, runs all scenarios against http://localhost:8080
  // With a scenario number and a base URL, runs that scenario and prints its result
  override val run =
    val program =
      getArgs.flatMap:
        case Chunk(num, baseUrl) =>
          val all = scenarios(scenario => s"${baseUrl.stripSuffix("/")}/$scenario")
          num.toIntOption.filter(n => n >= 1 && n <= all.size) match
            case Some(n) => all(n - 1).flatMap(result => Console.printLine(result))
            case None => ZIO.fail(Error(s"Unknown scenario: $num"))
        case Chunk() =>
          def scenarioUrl(scenario: Int) = s"http://localhost:8080/$scenario"
          all(scenarioUrl).debug.filterOrDie(_.forall(_ == "right"))(Error("not all right"))
        case _ =>
          ZIO.fail(Error("usage: scala-zio [<scenario 1-15> <base url>]"))

    program.provideSome[ZIOAppArgs](
      ZLayer.succeed(clientConfig),
      Client.live,
      ZLayer.succeed(NettyConfig.default),
      DnsResolver.default,
      Scope.default,
    )
