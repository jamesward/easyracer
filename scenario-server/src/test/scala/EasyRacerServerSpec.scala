import zio.*
import zio.direct.*
import zio.http.netty.NettyConfig
import zio.http.*
import zio.test.*
import zio.test.Assertion.*

object EasyRacerServerSpec extends ZIOSpecDefault:

  def spec = suite("EasyRacerServer")(
    test("Scenario1") {
      defer:
        val session = EasyRacerServer.Session.make[Unit]().run
        val req = EasyRacerServer.scenario1("right", session)(Request.get(URL.empty))
        val winner = req.race(req).run
        val body = winner.body.asString.run
        assertTrue(body == "right")
    },

    test("Scenario1 - Actual Server") {
      defer:
        val session = EasyRacerServer.Session.make[Unit]().run
        Server.serve(Handler.fromFunctionZIO(EasyRacerServer.scenario1("right", session)).toRoutes).forkScoped.run
        val server = ZIO.service[Server].run
        val port = server.port.run
        val url = ZIO.fromEither(URL.decode(s"http://localhost:$port/1")).run
        val req = Client.batched(Request.get(url))
        val winner = req.race(req).run
        val body = winner.body.asString.run
        assertTrue(body == "right")
    }.provide(
      Server.defaultWithPort(0),
      Client.default,
      Scope.default,
    ),

    test("Scenario9 parts") {
      val default = EasyRacerServer.scenario9Parts(None)
      val seeded = (1 to 200).map(i => s"seed-$i").map(seed => seed -> EasyRacerServer.scenario9Parts(Some(seed)))
      assertTrue(
        default == Seq("r", "i", "g", "h", "t"),
        seeded.forall((seed, parts) => parts.mkString == EasyRacerServer.answer(Some(seed), 9)),
        seeded.forall((_, parts) => parts.size >= 2 && parts.size <= 9 && parts.size != 5 && parts.forall(_.nonEmpty)),
        seeded.map(_._2.size).toSet == Set(2, 3, 4, 6, 7, 8, 9),
      )
    },

    test("Scenario3 - Actual Server") {
      defer:
        val session = EasyRacerServer.Session.make[Unit]().run
        Server.serve(Handler.fromFunctionZIO(EasyRacerServer.scenario3("right", session)).toRoutes).forkScoped.run
        val server = ZIO.service[Server].run
        val port = server.port.run
        val url = ZIO.fromEither(URL.decode(s"http://localhost:$port/3")).run
        val failures = Ref.make(0).run
        val req = Client.batched(Request.get(url)).catchAll(_ => failures.update(_ + 1) *> ZIO.never)
        val reqs = Seq.fill(10000)(req)
        val winner = ZIO.raceAll(reqs.head, reqs.tail).run
        val body = winner.body.asString.run
        val numFailures = failures.get.run
        assertTrue(body == "right", numFailures == 1)
    }.provide(
      Server.defaultWithPort(0),
      ZLayer.succeed(Client.Config.default.disabledConnectionPool),
      Client.live,
      ZLayer.succeed(NettyConfig.default),
      DnsResolver.default,
      Scope.default,
    ) @@ TestAspect.withLiveClock,
  ).provideLayer(Runtime.removeDefaultLoggers)
