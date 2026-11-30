import zio.*
import zio.direct.*
import zio.http.*
import zio.concurrent.{ConcurrentMap, ReentrantLock}
import zio.logging.{ConsoleLoggerConfig, LogFilter, LogFormat, consoleLogger}

import java.time.Instant
import scala.annotation.unused

object EasyRacerServer extends ZIOAppDefault:

  private val wrong = Response(Status.InternalServerError, body = Body.fromString("wrong"))

  private type SessionPromise[T] = Promise[Nothing, T]

  case class Session[T](private val locker: ReentrantLock, private val numRequestsRef: Ref[Int], private val raceCoordinatorRef: Ref[SessionPromise[T]]):
    def get(): ZIO[Any, Nothing, (Int, SessionPromise[T])] =
      defer:
        locker.lock.run
        val numRequests = numRequestsRef.get.run
        val raceCoordinator = raceCoordinatorRef.get.run
        locker.unlock.run
        (numRequests, raceCoordinator)

    def add(): ZIO[Any, Nothing, (Int, SessionPromise[T])] =
      defer:
        locker.lock.run
        val numRequests = numRequestsRef.updateAndGet(_ + 1).run
        ZIO.log(s"Num concurrent connections = $numRequests").run
        val raceCoordinator = raceCoordinatorRef.get.run
        locker.unlock.run
        (numRequests, raceCoordinator)

    def remove(): ZIO[Any, Nothing, Unit] =
      defer:
        locker.lock.run
        val numRequests = numRequestsRef.updateAndGet(_ - 1).run
        ZIO.log(s"Num concurrent connections = $numRequests").run
        ZIO.when(numRequests == 0)(Promise.make.flatMap(raceCoordinatorRef.set)).run
        locker.unlock.run

  object Session:
    def make[T](): ZIO[Any, Nothing, Session[T]] =
      defer:
        val locker = ReentrantLock.make().run
        val numRequestsRef = Ref.make[Int](0).run
        val sessionPromise = Promise.make[Nothing, T].run
        val raceCoordinatorRef = Ref.make(sessionPromise).run
        Session(locker, numRequestsRef, raceCoordinatorRef)


  /*
  Once two concurrent requests have come in, the first request returns the right response before the second one which takes a long time
  */
  def scenario1(answer: String, session: Session[Unit])(@unused request: Request): ZIO[Any, Nothing, Response] =
    defer:
      val (num, promise) = session.add().run
      if num == 1 then
        promise.await.as(Response.text(answer)).run
      else
        promise.succeed(()).run
        ZIO.never.run

    .onExit: _ =>
      session.remove()


  /*
  Once two concurrent requests have come in, the first request returns the right response while the second closes the connection
  */
  def scenario2(answer: String, session: Session[Unit])(@unused request: Request): ZIO[Any, Nothing, Response] =
    defer:
      val (num, promise) = session.add().run
      if num == 1 then
        promise.await.run
        ZIO.sleep(1.second).run
        Response.text(answer)
      else
        promise.succeed(()).run
        ZIO.interrupt.run

    .onExit: _ =>
        session.remove()


  /*
  Once 10000 concurrent requests have come in, the first one closes the connection, while a later one is right
  */
  def scenario3(answer: String, session: Session[Unit])(@unused request: Request): ZIO[Any, Nothing, Response] =
    defer:
      val (num, promise) = session.add().run
      if num == 1 then
        promise.await.run
        ZIO.interrupt.run
      else if num < 10_000 then
        promise.await.run
        ZIO.never.run
      else
        promise.succeed(()).run
        ZIO.sleep(1.second).run // insure that the failure comes before the right response
        Response.text(answer)

    .onExit: _ =>
      session.remove()


  /*
  Once a request is cancelled by its timeout, other pending requests return a right response.
  A request that is cancelled before the timeout could have happened makes the other pending requests wrong.
  */
  private val scenario4MinTimeout = 500.millis

  def scenario4(answer: String, session: Session[Boolean])(@unused request: Request): ZIO[Any, Nothing, Response] =
    Clock.instant.flatMap: start =>
      defer:
        val (_, promise) = session.add().run
        val timedOut = promise.await.run
        if timedOut then Response.text(answer) else wrong

      .onExit: exit =>
        defer:
          if exit.isFailure then
            val openFor = Duration.fromInterval(start, Clock.instant.run)
            val timedOut = openFor >= scenario4MinTimeout
            ZIO.log(s"Request was cancelled after ${openFor.toMillis}ms (timed out = $timedOut)").run
            val (_ , promise) = session.get().run
            promise.succeed(timedOut).run

          session.remove().run


  /*
  Once two requests have come in, the first one returns a 500, while a later one is right
  */
  def scenario5(answer: String, session: Session[Unit])(@unused request: Request): ZIO[Any, Nothing, Response] =
    defer:
      val (num, promise) = session.add().run
      if num == 1 then
        promise.await.run
        wrong
      else
        promise.succeed(()).run
        ZIO.sleep(1.second).run // insure that the wrong response comes before the right one
        Response.text(answer)

    .onExit: _ =>
      session.remove()


  /*
  Once three requests have come in, the first one returns a 500, while a later one is right
  */
  def scenario6(answer: String, session: Session[Unit])(@unused request: Request): ZIO[Any, Nothing, Response] =
    defer:
      val (num, promise) = session.add().run
      if num == 1 then
        promise.await.run
        wrong
      else if num == 2 then
        promise.await.run
        ZIO.sleep(1.second).run // insure that the wrong response comes before the right one
        Response.text(answer)
      else
        promise.succeed(()).run
        ZIO.never.run

    .onExit: _ =>
      session.remove()


  /*
  The first request is right when a second "hedge" request starts after two seconds
  */
  def scenario7(answer: String, session: Session[Instant])(@unused request: Request): ZIO[Any, Nothing, Response] =
    defer:
      val (num, promise) = session.add().run
      if num == 1 then
        val first = Clock.instant.run
        val second = promise.await.run
        if second.minusSeconds(2).isAfter(first) then
          Response.text(answer)
        else
          Response.text("wrong")
      else
        val now = Clock.instant.run
        promise.succeed(now).run
        ZIO.never.run

    .onExit: _ =>
      session.remove()


  /*
  Two "open" requests are made which return unique ids.
  Two "use" requests are made; one returns an error, the other waits.
  A "close" request is made using the id from the failed "use" request.
  After that "close" request, the other "use" request's response is returned as the "right" response.
  Ids must come from an "open" request, each id can only be used once and closed once,
  and only closing the failed "use" request's id makes the other "use" request right.
  */
  enum Scenario8State:
    case Opened, Used, Closed

  def scenario8(answer: String, session: Session[Promise[Nothing, String]], resources: ConcurrentMap[String, Scenario8State])(request: Request): ZIO[Any, Nothing, Response] =
    enum Cmd:
      case Open
      case Use(id: String)
      case Close(id: String)

    val maybeCmd: Option[Cmd] = request.url.queryParam("open").map(_ => Cmd.Open)
      .orElse(request.url.queryParam("use").map(Cmd.Use(_)))
      .orElse(request.url.queryParam("close").map(Cmd.Close(_)))

    // moves an id from one of the `from` states to `to`, returning the previous state if it was one of the `from` states
    def transition(id: String, from: Set[Scenario8State], to: Scenario8State): ZIO[Any, Nothing, Option[Scenario8State]] =
      resources.get(id).flatMap:
        case Some(state) if from.contains(state) => resources.replace(id, state, to).map(Option.when(_)(state))
        case _ => ZIO.none

    def badRequest(message: String): ZIO[Any, Nothing, Response] =
      ZIO.log(message).as(Response(Status.BadRequest, body = Body.fromString(message)))

    maybeCmd match
      case Some(Cmd.Open) =>
        defer:
          val id = Random.nextUUID.run.toString
          resources.put(id, Scenario8State.Opened).run
          Response.text(id)

      case Some(Cmd.Use(id)) =>
        transition(id, Set(Scenario8State.Opened), Scenario8State.Used).flatMap: previous =>
          if previous.isEmpty then
            badRequest(s"Use of an id that was not opened, or was already used: $id")
          else
            defer:
              val (num, promise) = session.add().run
              if num == 1 then
                promise.await.run
                wrong
              else
                val nextPromise = Promise.make[Nothing, String].run
                promise.succeed(nextPromise).run
                // only closing a used id completes this, so a different id is the failed use's id
                val pId = nextPromise.await.run
                if id != pId then Response.text(answer) else Response.text("wrong")

            .onExit: _ =>
              session.remove()

      case Some(Cmd.Close(id)) =>
        transition(id, Set(Scenario8State.Opened, Scenario8State.Used), Scenario8State.Closed).flatMap: previous =>
          if previous.isEmpty then
            badRequest(s"Close of an id that was not opened, or was already closed: $id")
          else
            defer:
              val (num, promise) = session.get().run
              // closing an id that was opened but never used doesn't release the other "use" request
              if num == 1 && previous.contains(Scenario8State.Used) then
                val sessionData = promise.await.run
                sessionData.succeed(id).run
              Response.ok

      case None =>
        ZIO.succeed(Response.status(Status.NotAcceptable))

  /*
  Ten concurrent requests, some return the parts of the answer in order, and the others return errors.
  With the default answer, 5 return the letters "r", "i", "g", "h", and "t".
  With a seed, the number of parts is not 5, so clients can't assume it.
  */
  def scenario9(parts: Seq[String], session: Session[Queue[Option[(String, Int)]]])(@unused request: Request): ZIO[Any, Nothing, Response] =
    def letterOrFail(chars: Queue[Option[(String, Int)]]): ZIO[Any, Nothing, Response] =
      defer:
        chars.take.run match
          case None =>
            wrong
          case Some(part, seconds) =>
            ZIO.sleep(seconds.seconds).run
            Response.text(part)

    val indexedParts = parts.zipWithIndex

    defer:
      val (num, promise) = session.add().run
      if num < 10 then
        val sessionData = promise.await.run
        letterOrFail(sessionData).run
      else
        // create a queue with randomly dispersed chars
        val queue = Queue.bounded[Option[(String, Int)]](10).run
        val all = List.fill(10 - parts.size)(None) ++ indexedParts.map(Some(_))
        val allMixed = Random.shuffle(all).run
        queue.offerAll(allMixed).run
        promise.succeed(queue).run
        letterOrFail(queue).run

    .onExit: _ =>
      session.remove()


  case class Scenario10Data(readings: Seq[Double], duration: Duration, startTime: Instant):
    def isInBlocking(instant: Instant): Boolean =
      instant.isBefore(startTime.plusSeconds(duration.getSeconds))

  def scenario10(answer: String, sessions: ConcurrentMap[String, Scenario10Data])(request: Request): ZIO[Any, Nothing, Response] =
    defer:
      request.url.queryParams.map.keys.headOption match
        case None =>
          Response(Status.BadRequest, body = Body.fromString("You need to specify a query parameter"))
        case Some(id) =>
          val now = Clock.instant.run

          request.url.queryParam(id).filterNot(_.isEmpty) match
            case None =>
              // the blocker
              val duration = Random.nextIntBetween(5, 10).run.seconds
              sessions.put(id, Scenario10Data(Seq.empty, duration, now)).run
              ZIO.log(s"Starting blocker for $duration").run
              ZIO.sleep(duration).run
              Response.ok
            case Some(loadString) =>
              loadString.toDoubleOption match
                case None =>
                  Response(Status.BadRequest, body = Body.fromString("load was not a double"))
                case Some(load) =>
                  sessions.get(id).run match
                    case None =>
                      // blocker hasn't started yet
                      Response.status(Status.Found)
                    case Some(data) =>
                      if data.isInBlocking(now) then
                        ZIO.log(s"Load while blocking: $load").run
                        val newData = data.copy(readings = data.readings :+ load)
                        sessions.put(id, newData).run
                        Response.status(Status.Found)
                      else
                        if data.readings.size < data.duration.getSeconds - 1 then
                          Response(Status.BadRequest, body = Body.fromString("Not enough readings"))
                        else
                          val meanLoad = data.readings.sum / data.readings.size
                          ZIO.log(s"Mean load while connected to blocker = $meanLoad, Current load = $load").run
                          if load > 0.3 then
                            Response(Status.Found, body = Body.fromString(s"Load was still too high: $load"))
                          else if meanLoad < 0.8 then
                            Response(Status.BadRequest, body = Body.fromString(s"A CPU was not near fully loaded - mean load = $meanLoad"))
                          else
                            Response.text(answer)

  /*
  Race 2 requests with a third request
  */
  def scenario11(answer: String, session: Session[Unit])(@unused request: Request): ZIO[Any, Nothing, Response] =
    defer:
      val (num, promise) = session.add().run
      if num == 3 then
        promise.succeed(()).run
        Response.text(answer)
      else
        promise.await.run
        ZIO.interrupt.run

    .onExit: _ =>
      session.remove()

  /*
  Race an SSE client that reconnects with a plain request.
  The event stream drops a random number of times, each time with a random retry delay and random event ids.
  After the last drop, while the SSE client is waiting to reconnect, the plain request wins.
  When the SSE client stops, it makes a check request, which is right only if the SSE client stopped promptly
  after the winner responded, i.e. its reconnect wait was cancelled instead of running out.
  The check response is the scenario's result, so a client must wait for the loser to stop before it has a result.
  */
  case class Scenario12Data(
    connections: Int = 0,
    streamOpen: Boolean = false,
    lastEventId: Option[String] = None,
    lastClose: Option[Instant] = None,
    lastRetry: Duration = Duration.Zero,
    plainSeen: Boolean = false,
    failure: Option[String] = None,
  )

  case class Scenario12Session(
    drops: Int,
    plainArrived: Promise[Nothing, Unit],
    finalClosed: Promise[Nothing, Unit],
    winnerSent: Promise[Nothing, Instant],
    data: Ref[Scenario12Data],
  )

  private val scenario12RetryTolerance = 100.millis
  private val scenario12CheckWithin = 500.millis

  def scenario12(answer: String, sessions: ConcurrentMap[String, Scenario12Session])(request: Request): ZIO[Any, Nothing, Response] =
    def badRequest(message: String): Response =
      Response(Status.BadRequest, body = Body.fromString(message))

    def getOrCreate(id: String): ZIO[Any, Nothing, Scenario12Session] =
      defer:
        val fresh = Scenario12Session(
          Random.nextIntBetween(2, 4).run,
          Promise.make[Nothing, Unit].run,
          Promise.make[Nothing, Unit].run,
          Promise.make[Nothing, Instant].run,
          Ref.make(Scenario12Data()).run,
        )
        sessions.putIfAbsent(id, fresh).run.getOrElse(fresh)

    def fail(session: Scenario12Session, message: String): ZIO[Any, Nothing, Response] =
      ZIO.log(message) *>
        session.data.update(d => d.copy(failure = d.failure.orElse(Some(message)))).as(badRequest(message))

    def validateConnection(now: Instant, accepts: Boolean, lastEventId: Option[String])(d: Scenario12Data): Option[String] =
      if !accepts then
        Some("The Accept header must include text/event-stream")
      else if d.streamOpen then
        Some("Only one event stream connection is allowed at a time")
      else if d.connections == 0 then
        None
      else if lastEventId != d.lastEventId then
        Some(s"Last-Event-ID was ${lastEventId.getOrElse("missing")}, expected ${d.lastEventId.getOrElse("none")}")
      else if d.lastClose.exists(closed => now.isBefore(closed.plus(d.lastRetry.minus(scenario12RetryTolerance)))) then
        Some(s"Reconnected before the retry delay of ${d.lastRetry.toMillis}ms")
      else
        None

    def events(session: Scenario12Session): ZIO[Any, Nothing, Response] =
      defer:
        val now = Clock.instant.run
        if session.winnerSent.isDone.run then
          fail(session, "The event stream reconnected after the race was over").run
        else
          val accepts = request.rawHeader("Accept").exists(_.contains("text/event-stream"))
          val lastEventId = request.rawHeader("Last-Event-ID")
          val validation = session.data.modify: d =>
            validateConnection(now, accepts, lastEventId)(d) match
              case Some(error) => (Left(error), d)
              case None => (Right(d.connections), d.copy(connections = d.connections + 1, streamOpen = true))
          .run

          validation match
            case Left(error) =>
              fail(session, error).run
            case Right(connectionNum) =>
              // the first stream only starts once the other racer is in flight
              val plainInFlight =
                if connectionNum == 0 then session.plainArrived.await.timeout(10.seconds).map(_.isDefined).run
                else true

              if !plainInFlight then
                session.data.update(_.copy(streamOpen = false)).run
                fail(session, "The other racer did not start").run
              else
                val retry = Random.nextIntBetween(1000, 2001).run.millis
                val ids = ZIO.collectAll(Chunk.fill(3)(Random.nextUUID.map(_.toString))).run
                ZIO.log(s"Event stream connection ${connectionNum + 1} of ${session.drops}, retry = ${retry.toMillis}ms").run
                Response(
                  Status.Ok,
                  Headers(Header.ContentType(MediaType.text.`event-stream`), Header.CacheControl.NoCache),
                  Body.fromCharSequenceStreamChunked(eventStream(session, ids, retry)),
                )

    def eventStream(session: Scenario12Session, ids: Chunk[String], retry: Duration): zio.stream.ZStream[Any, Throwable, CharSequence] =
      val sendEvents = zio.stream.ZStream.fromChunk(ids.zipWithIndex).mapZIO: (id, index) =>
        val retryField = if index == 0 then s"retry: ${retry.toMillis}\n" else ""
        ZIO.sleep(100.millis).as(s"${retryField}id: $id\ndata: not yet\n\n")

      val closeStream = zio.stream.ZStream.fromZIO:
        defer:
          val closedAt = Clock.instant.run
          val connections = session.data.modify: d =>
            (d.connections, d.copy(streamOpen = false, lastEventId = ids.lastOption, lastClose = Some(closedAt), lastRetry = retry))
          .run
          if connections >= session.drops then session.finalClosed.succeed(()).unit.run
      .drain

      (sendEvents ++ closeStream).ensuring(session.data.update(_.copy(streamOpen = false)))

    def plain(session: Scenario12Session): ZIO[Any, Nothing, Response] =
      defer:
        val isFirst = session.data.modify(d => (!d.plainSeen, d.copy(plainSeen = true))).run
        if !isFirst then
          fail(session, "Only one plain request is allowed").run
        else
          session.plainArrived.succeed(()).run
          val streamDone = session.finalClosed.await.timeout(30.seconds).run
          if streamDone.isEmpty then
            wrong
          else
            // the event stream client is now waiting to reconnect
            ZIO.sleep(300.millis).run
            val failed = session.data.get.run.failure.isDefined
            if failed then
              wrong
            else
              val winnerAt = Clock.instant.run
              session.winnerSent.succeed(winnerAt).run
              // not the answer: the scenario's result is the losing racer's check response
              Response.text("winner")

    def check(id: String): ZIO[Any, Nothing, Response] =
      sessions.remove(id).flatMap:
        case None =>
          ZIO.succeed(Response(Status.NotFound, body = Body.fromString("Unknown id")))
        case Some(session) =>
          defer:
            val checkedAt = Clock.instant.run
            val maybeWinnerAt = session.winnerSent.poll.flatMap(ZIO.foreach(_)(identity)).run
            if maybeWinnerAt.isEmpty then
              fail(session, "The event stream racer stopped before the race was over").run
            else
              val stoppedIn = Duration.fromInterval(maybeWinnerAt.get, checkedAt)
              ZIO.log(s"The event stream racer stopped ${stoppedIn.toMillis}ms after the winner responded").run
              if stoppedIn > scenario12CheckWithin then
                fail(session, s"The event stream racer stopped ${stoppedIn.toMillis}ms after the winner responded, so it was not cancelled promptly").run
              else
                ZIO.unit.run
              val failure = session.data.get.run.failure
              failure.fold(Response.text(answer))(badRequest)

    request.url.queryParam("events") match
      case Some(id) if id.nonEmpty =>
        getOrCreate(id).flatMap(events)
      case _ =>
        request.url.queryParam("check") match
          case Some(id) if id.nonEmpty =>
            check(id)
          case _ =>
            request.url.queryParams.map.keys.headOption.filterNot(_.isEmpty) match
              case Some(id) =>
                getOrCreate(id).flatMap(plain)
              case None =>
                ZIO.succeed(badRequest("You need to specify a query parameter"))

  def app(scenarios: Seq[Request => ZIO[Any, Nothing, Response]]): Routes[Any, Nothing] =
    val index = Routes:
      Method.GET / "" ->
        Handler.ok

    val scenarioRoutes: Routes[Any, Nothing] =
      scenarios.zipWithIndex.foldLeft(Routes.empty): (routes, scenarioWithIndex) =>
        val (scenario, index) = scenarioWithIndex
        val scenarioNum = (index + 1).toString
        val route = Routes:
          Method.GET / scenarioNum ->
            Handler.fromFunctionZIO[Request]: request =>
              ZIO.logAnnotate("scenario", scenarioNum):
                scenario(request)
        routes ++ route

    index ++ scenarioRoutes


  /*
  Without a seed, every scenario's answer is "right".
  With a seed, each scenario's answer is the first 10 hex characters of the SHA-256 of "<seed>:<scenario number>",
  so a client can't hard-code an answer, or reuse one scenario's answer for another.
  */
  def answer(seed: Option[String], scenario: Int): String =
    seed.fold("right"): seed =>
      val digest = java.security.MessageDigest.getInstance("SHA-256").digest(s"$seed:$scenario".getBytes("UTF-8"))
      digest.map(b => f"$b%02x").mkString.take(10)

  /*
  Scenario 9's answer split into parts, one per successful response.
  Without a seed, the 5 letters of "right".
  With a seed, between 2 and 9 parts, but never 5, of the answer.
  */
  def scenario9Parts(seed: Option[String]): Seq[String] =
    val answer9 = answer(seed, 9)
    seed.fold(answer9.map(_.toString)): seed =>
      val digest = java.security.MessageDigest.getInstance("SHA-256").digest(s"$seed:9:parts".getBytes("UTF-8"))
      val numParts = Seq(2, 3, 4, 6, 7, 8, 9)(java.lang.Byte.toUnsignedInt(digest.head) % 7)
      // the first `answer9.length % numParts` parts are one character longer
      val (base, extra) = (answer9.length / numParts, answer9.length % numParts)
      val sizes = Seq.tabulate(numParts)(i => if i < extra then base + 1 else base)
      sizes.scanLeft(0)(_ + _).sliding(2).map { case Seq(from, until) => answer9.substring(from, until) }.toSeq

  private def seedArg(args: Chunk[String]): Option[String] =
    args.toList.sliding(2).collectFirst { case "--seed" :: value :: Nil => value }

  private val seed =
    defer:
      val fromArgs = seedArg(ZIOAppArgs.getArgs.run)
      val fromEnv = System.env("EASYRACER_SEED").run
      fromArgs.orElse(fromEnv).filter(_.nonEmpty)

  private val isDebug =
    defer:
      val args = ZIOAppArgs.getArgs.run
      args.contains("--debug")


  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] =
    ZLayer.fromZIO:
      defer:
        if isDebug.run then
          val consoleLoggerConfig = ConsoleLoggerConfig(LogFormat.annotations |-| LogFormat.line, LogFilter.LogLevelByNameConfig.default)
          Runtime.removeDefaultLoggers >>> consoleLogger(consoleLoggerConfig)
        else
          Runtime.removeDefaultLoggers
    .flatten


  override def run =
    def scenariosBuilder(seed: Option[String]) =
      defer:
        Seq(
          scenario1(answer(seed, 1), Session.make().run),
          scenario2(answer(seed, 2), Session.make().run),
          scenario3(answer(seed, 3), Session.make().run),
          scenario4(answer(seed, 4), Session.make().run),
          scenario5(answer(seed, 5), Session.make().run),
          scenario6(answer(seed, 6), Session.make().run),
          scenario7(answer(seed, 7), Session.make().run),
          scenario8(answer(seed, 8), Session.make().run, ConcurrentMap.empty.run),
          scenario9(scenario9Parts(seed), Session.make().run),
          scenario10(answer(seed, 10), ConcurrentMap.empty.run),
          scenario11(answer(seed, 11), Session.make().run),
          scenario12(answer(seed, 12), ConcurrentMap.empty.run),
        )

    val server =
      defer:
        val maybeSeed = seed.run
        val scenarios = scenariosBuilder(maybeSeed).run
        val port = Server.install(app(scenarios)).run
        val debug = isDebug.run
        Console.printLine(s"Started server on port: $port (debug=$debug, seeded=${maybeSeed.isDefined})").run

    (server *> ZIO.never).provideSomeLayer(Server.default)
