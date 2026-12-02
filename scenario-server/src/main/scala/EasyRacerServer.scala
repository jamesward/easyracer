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

  // A client's first load reading is often 0: it's measured over an interval that started before its CPU work did
  // (e.g. Java's first `OperatingSystemMXBean.getProcessCpuLoad`). Don't let that one reading fail an otherwise fully
  // loaded run: a leading zero isn't counted in the mean. The minimum number of readings still counts it, so a client
  // can't send fewer reports.
  def scenario10MeanLoad(readings: Seq[Double]): Double =
    val counted = if readings.headOption.contains(0.0) then readings.tail else readings
    if counted.isEmpty then 0.0 else counted.sum / counted.size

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
                          val meanLoad = scenario10MeanLoad(data.readings)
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
  Race a request that is retried after a Retry-After delay with a plain request.
  The retried racer's first attempt gets a 503 with Retry-After, and the plain request wins while it waits to retry.
  The losing racer must then stop promptly, and its own cleanup makes a release request, which the server holds for
  a random time. The request after the race gets the answer only if it was made after the release response, and soon
  after it, so the race didn't finish before the loser's cleanup completed.
  */
  case class Scenario12Data(
    plainSeen: Boolean = false,
    attempts: Int = 0,
    rejected: Option[(Instant, Duration)] = None,
    winnerAt: Option[Instant] = None,
    releaseArrivedAt: Option[Instant] = None,
    releaseDoneAt: Option[Instant] = None,
    failure: Option[String] = None,
  )

  case class Scenario12Session(plainArrived: Promise[Nothing, Unit], attemptRejected: Promise[Nothing, Unit], data: Ref[Scenario12Data])

  private val scenario12Within = 500.millis
  private val scenario12RetryTolerance = 100.millis

  def scenario12(answer: String, sessions: ConcurrentMap[String, Scenario12Session])(request: Request): ZIO[Any, Nothing, Response] =
    def badRequest(message: String): Response =
      Response(Status.BadRequest, body = Body.fromString(message))

    def getOrCreate(id: String): ZIO[Any, Nothing, Scenario12Session] =
      for
        plainArrived <- Promise.make[Nothing, Unit]
        attemptRejected <- Promise.make[Nothing, Unit]
        data <- Ref.make(Scenario12Data())
        fresh = Scenario12Session(plainArrived, attemptRejected, data)
        existing <- sessions.putIfAbsent(id, fresh)
      yield existing.getOrElse(fresh)

    def fail(session: Scenario12Session, message: String): ZIO[Any, Nothing, Response] =
      ZIO.log(message) *>
        session.data.update(d => d.copy(failure = d.failure.orElse(Some(message)))).as(badRequest(message))

    def plain(session: Scenario12Session): ZIO[Any, Nothing, Response] =
      session.data.modify(d => (!d.plainSeen, d.copy(plainSeen = true))).flatMap: isFirst =>
        if !isFirst then fail(session, "Only one plain request is allowed")
        else
          for
            _ <- session.plainArrived.succeed(())
            rejected <- session.attemptRejected.await.timeout(30.seconds)
            response <-
              if rejected.isEmpty then ZIO.succeed(wrong)
              else
                // the other racer is now waiting to retry
                for
                  _ <- ZIO.sleep(300.millis)
                  now <- Clock.instant
                  failed <- session.data.modify(d => (d.failure.isDefined, if d.failure.isDefined then d else d.copy(winnerAt = Some(now))))
                yield if failed then wrong else Response.text("winner") // not the answer: that comes from the request after the race
          yield response

    def attempt(session: Scenario12Session): ZIO[Any, Nothing, Response] =
      Clock.instant.flatMap: now =>
        session.data.modify(d => (d, d.copy(attempts = d.attempts + 1))).flatMap: before =>
          if before.attempts == 0 then
            for
              plainInFlight <- session.plainArrived.await.timeout(10.seconds).map(_.isDefined)
              response <-
                if !plainInFlight then fail(session, "The other racer did not start")
                else
                  for
                    seconds <- Random.nextIntBetween(1, 4)
                    rejectedAt <- Clock.instant
                    _ <- session.data.update(_.copy(rejected = Some(rejectedAt -> seconds.seconds)))
                    _ <- session.attemptRejected.succeed(())
                  yield Response(Status.ServiceUnavailable, Headers(Header.Custom("Retry-After", seconds.toString)), Body.fromString("try again later"))
            yield response
          else if before.winnerAt.isDefined then
            fail(session, "The losing racer retried after the race was over").map(_.status(Status.Conflict))
          else if before.rejected.exists((at, after) => now.isBefore(at.plus(after.minus(scenario12RetryTolerance)))) then
            fail(session, s"Retried before the Retry-After delay of ${before.rejected.map(_._2.getSeconds).getOrElse(0)}s")
          else
            fail(session, "Retried before the race was over")

    def release(session: Scenario12Session): ZIO[Any, Nothing, Response] =
      Clock.instant.flatMap: now =>
        session.data.modify(d => (d, if d.releaseArrivedAt.isEmpty then d.copy(releaseArrivedAt = Some(now)) else d)).flatMap: before =>
          if before.releaseArrivedAt.isDefined then fail(session, "Only one release request is allowed")
          else
            before.winnerAt match
              case None =>
                fail(session, "The losing racer stopped before the race was over")
              case Some(winnerAt) =>
                val stoppedIn = Duration.fromInterval(winnerAt, now)
                val tooSlow =
                  if stoppedIn > scenario12Within then
                    fail(session, s"The losing racer stopped ${stoppedIn.toMillis}ms after the winner responded, so it was not cancelled promptly").unit
                  else ZIO.log(s"The losing racer stopped ${stoppedIn.toMillis}ms after the winner responded")
                for
                  _ <- tooSlow
                  hold <- Random.nextIntBetween(500, 2001)
                  _ <- ZIO.sleep(hold.millis)
                  doneAt <- Clock.instant
                  _ <- session.data.update(_.copy(releaseDoneAt = Some(doneAt)))
                yield Response.text("released")
      .onExit: exit =>
        ZIO.when(exit.isFailure)(fail(session, "The release request was cancelled before it completed"))

    def after(id: String): ZIO[Any, Nothing, Response] =
      sessions.remove(id).flatMap:
        case None =>
          ZIO.succeed(Response(Status.NotFound, body = Body.fromString("Unknown id")))
        case Some(session) =>
          for
            now <- Clock.instant
            d <- session.data.get
            response <-
              if d.winnerAt.isEmpty then fail(session, "The request after the race was made before the race was over")
              else if d.releaseArrivedAt.isEmpty then fail(session, "The losing racer's cleanup didn't make a release request before the race finished")
              else
                d.releaseDoneAt match
                  case None =>
                    fail(session, "The race finished before the losing racer's cleanup completed")
                  case Some(doneAt) =>
                    val waited = Duration.fromInterval(doneAt, now)
                    if waited > scenario12Within then
                      fail(session, s"The request after the race came ${waited.toMillis}ms after the release completed, not right after it")
                    else
                      ZIO.log(s"The request after the race came ${waited.toMillis}ms after the release completed") *>
                        ZIO.succeed(d.failure.fold(Response.text(answer))(badRequest))
          yield response

    (request.url.queryParam("attempt"), request.url.queryParam("release"), request.url.queryParam("after")) match
      case (Some(id), _, _) if id.nonEmpty => getOrCreate(id).flatMap(attempt)
      case (_, Some(id), _) if id.nonEmpty => getOrCreate(id).flatMap(release)
      case (_, _, Some(id)) if id.nonEmpty => after(id)
      case _ =>
        request.url.queryParams.map.keys.headOption.filterNot(_.isEmpty) match
          case Some(id) => getOrCreate(id).flatMap(plain)
          case None => ZIO.succeed(badRequest("You need to specify a query parameter"))


  /*
  Make 200 requests with at most 10 open at a time, opening a new one as soon as one completes.
  The result request gets the answer only if all 200 completed, 10 were open at once, no more than 10 were ever open,
  and the whole run took about as long as a window of 10 would.
  */
  case class Scenario13Data(
    open: Int = 0,
    peak: Int = 0,
    completed: Int = 0,
    firstAt: Option[Instant] = None,
    lastDoneAt: Option[Instant] = None,
    failure: Option[String] = None,
  )

  private val scenarioWindowGrace = 100.millis
  private val scenario13Requests = 200
  private val scenario13Window = 10
  private val scenario13MaxDuration = 4.seconds

  def scenario13(answer: String, sessions: ConcurrentMap[String, Ref[Scenario13Data]])(request: Request): ZIO[Any, Nothing, Response] =
    def badRequest(message: String): Response =
      Response(Status.BadRequest, body = Body.fromString(message))

    def fail(data: Ref[Scenario13Data], message: String): ZIO[Any, Nothing, Unit] =
      ZIO.log(message) *> data.update(d => d.copy(failure = d.failure.orElse(Some(message))))

    // a request can arrive before the server sees the close of the one it replaces, so only an overrun that lasts counts
    def overrun(data: Ref[Scenario13Data]): ZIO[Any, Nothing, Unit] =
      (ZIO.sleep(scenarioWindowGrace) *> data.get.flatMap: d =>
        ZIO.when(d.open > scenario13Window)(fail(data, s"${d.open} requests were open at once, more than $scenario13Window"))
      ).forkDaemon.unit

    def item(id: String): ZIO[Any, Nothing, Response] =
      for
        fresh <- Ref.make(Scenario13Data())
        existing <- sessions.putIfAbsent(id, fresh)
        data = existing.getOrElse(fresh)
        now <- Clock.instant
        open <- data.modify: d =>
          val open = d.open + 1
          (open, d.copy(open = open, peak = d.peak.max(open), firstAt = d.firstAt.orElse(Some(now))))
        _ <- ZIO.when(open > scenario13Window)(overrun(data))
        response <-
          (for
            latency <- Random.nextIntBetween(50, 151)
            _ <- ZIO.sleep(latency.millis)
            doneAt <- Clock.instant
            completed <- data.modify(d => (d.completed + 1, d.copy(completed = d.completed + 1, lastDoneAt = Some(doneAt))))
            _ <- ZIO.when(completed > scenario13Requests)(fail(data, s"More than $scenario13Requests requests were made"))
          yield Response.text("ok"))
            .onExit(_ => data.update(d => d.copy(open = d.open - 1)))
      yield response

    def result(id: String): ZIO[Any, Nothing, Response] =
      sessions.remove(id).flatMap:
        case None =>
          ZIO.succeed(Response(Status.NotFound, body = Body.fromString("Unknown id")))
        case Some(data) =>
          data.get.flatMap: d =>
            val duration = (for first <- d.firstAt; last <- d.lastDoneAt yield Duration.fromInterval(first, last)).getOrElse(Duration.Zero)
            val failure = d.failure
              .orElse(Option.when(d.completed != scenario13Requests)(s"${d.completed} of $scenario13Requests requests completed"))
              .orElse(Option.when(d.peak < scenario13Window)(s"At most ${d.peak} requests were open at once, not $scenario13Window"))
              .orElse(Option.when(duration > scenario13MaxDuration)(s"The requests took ${duration.toMillis}ms, too long for $scenario13Window open at a time"))
            ZIO.log(s"$scenario13Requests requests took ${duration.toMillis}ms, at most ${d.peak} open at once") *>
              ZIO.succeed(failure.fold(Response.text(answer))(badRequest))

    request.url.queryParam("result") match
      case Some(id) if id.nonEmpty => result(id)
      case _ =>
        request.url.queryParams.map.keys.headOption.filterNot(_.isEmpty) match
          case Some(id) => item(id)
          case None => ZIO.succeed(badRequest("You need to specify a query parameter"))


  /*
  Like scenario 13, but for 100 numbered items, and the first request for some items never gets a response.
  Each request has a 1 second timeout, and an item whose request timed out is requested again.
  A request counts as open until its connection closes, so a timeout that doesn't cancel the request overruns the window.
  The result request gets the answer only if every item succeeded, the window was used and never overrun,
  and every timed-out request was cancelled close to its timeout.
  */
  case class Scenario14Data(
    open: Int = 0,
    peak: Int = 0,
    attempts: Map[Int, Int] = Map.empty,
    succeeded: Set[Int] = Set.empty,
    firstAt: Option[Instant] = None,
    lastDoneAt: Option[Instant] = None,
    failure: Option[String] = None,
  )

  case class Scenario14Session(hanging: Set[Int], data: Ref[Scenario14Data])

  private val scenario14Items = 100
  private val scenario14Hanging = 20
  private val scenario14Window = 10
  private val scenario14MinTimeout = 500.millis
  private val scenario14MaxTimeout = 2.seconds
  private val scenario14MaxDuration = 8.seconds

  def scenario14(answer: String, sessions: ConcurrentMap[String, Scenario14Session])(request: Request): ZIO[Any, Nothing, Response] =
    def badRequest(message: String): Response =
      Response(Status.BadRequest, body = Body.fromString(message))

    def fail(data: Ref[Scenario14Data], message: String): ZIO[Any, Nothing, Unit] =
      ZIO.log(message) *> data.update(d => d.copy(failure = d.failure.orElse(Some(message))))

    def getOrCreate(id: String): ZIO[Any, Nothing, Scenario14Session] =
      for
        shuffled <- Random.shuffle((0 until scenario14Items).toList)
        data <- Ref.make(Scenario14Data())
        fresh = Scenario14Session(shuffled.take(scenario14Hanging).toSet, data)
        existing <- sessions.putIfAbsent(id, fresh)
      yield existing.getOrElse(fresh)

    // a request can arrive before the server sees the close of the one it replaces, so only an overrun that lasts counts
    def overrun(data: Ref[Scenario14Data]): ZIO[Any, Nothing, Unit] =
      (ZIO.sleep(scenarioWindowGrace) *> data.get.flatMap: d =>
        ZIO.when(d.open > scenario14Window)(fail(data, s"${d.open} requests were open at once, more than $scenario14Window"))
      ).forkDaemon.unit

    def item(session: Scenario14Session, n: Int): ZIO[Any, Nothing, Response] =
      val data = session.data
      for
        start <- Clock.instant
        before <- data.modify: d =>
          val open = d.open + 1
          (d, d.copy(open = open, peak = d.peak.max(open), attempts = d.attempts.updated(n, d.attempts.getOrElse(n, 0) + 1), firstAt = d.firstAt.orElse(Some(start))))
        _ <- ZIO.when(before.open + 1 > scenario14Window)(overrun(data))
        hangs = session.hanging.contains(n) && before.attempts.getOrElse(n, 0) == 0
        response <-
          // an item can be requested again after it succeeded, when the response came just after the client's timeout
          (if hangs then
            // never responds; the client has to time out and cancel this request
            (ZIO.sleep(scenario14MaxTimeout) *> fail(data, s"The request for item $n wasn't cancelled within ${scenario14MaxTimeout.toMillis}ms") *> ZIO.never)
              .onExit: _ =>
                Clock.instant.flatMap: end =>
                  val openFor = Duration.fromInterval(start, end)
                  ZIO.when(openFor < scenario14MinTimeout)(fail(data, s"The request for item $n was cancelled after ${openFor.toMillis}ms, before its 1s timeout"))
          else
            for
              latency <- Random.nextIntBetween(50, 151)
              _ <- ZIO.sleep(latency.millis)
              doneAt <- Clock.instant
              _ <- data.update(d => d.copy(succeeded = d.succeeded + n, lastDoneAt = Some(doneAt)))
            yield Response.text("ok"))
            .onExit(_ => data.update(d => d.copy(open = d.open - 1)))
      yield response

    def result(id: String): ZIO[Any, Nothing, Response] =
      sessions.remove(id).flatMap:
        case None =>
          ZIO.succeed(Response(Status.NotFound, body = Body.fromString("Unknown id")))
        case Some(session) =>
          session.data.get.flatMap: d =>
            val missing = (0 until scenario14Items).filterNot(d.succeeded.contains)
            val duration = (for first <- d.firstAt; last <- d.lastDoneAt yield Duration.fromInterval(first, last)).getOrElse(Duration.Zero)
            val failure = d.failure
              .orElse(Option.when(missing.nonEmpty)(s"${missing.size} of $scenario14Items items didn't succeed, for example item ${missing.head}"))
              .orElse(Option.when(d.peak < scenario14Window)(s"At most ${d.peak} requests were open at once, not $scenario14Window"))
              .orElse(Option.when(duration > scenario14MaxDuration)(s"The requests took ${duration.toMillis}ms, too long for $scenario14Window open at a time"))
            ZIO.log(s"$scenario14Items items took ${duration.toMillis}ms, at most ${d.peak} open at once") *>
              ZIO.succeed(failure.fold(Response.text(answer))(badRequest))

    request.url.queryParam("result") match
      case Some(id) if id.nonEmpty => result(id)
      case _ =>
        request.url.queryParams.map.headOption match
          case Some((id, values)) if id.nonEmpty =>
            values.headOption.flatMap(_.toIntOption).filter(n => n >= 0 && n < scenario14Items) match
              case Some(n) => getOrCreate(id).flatMap(item(_, n))
              case None => ZIO.succeed(badRequest(s"The item must be a number from 0 to ${scenario14Items - 1}"))
          case _ =>
            ZIO.succeed(badRequest("You need to specify a query parameter"))

  /*
  Make 5 concurrent requests that must all succeed. Once all 5 are open, one of them fails and the others never respond.
  The failure must cancel the other requests promptly, and the result request must come after they're all closed.
  */
  case class Scenario15Data(arrived: Int = 0, open: Int = 0, failure: Option[String] = None)

  case class Scenario15Session(failing: Int, allArrived: Promise[Nothing, Unit], failed: Promise[Nothing, Instant], data: Ref[Scenario15Data])

  private val scenario15Requests = 5
  private val scenario15Within = 500.millis

  def scenario15(answer: String, sessions: ConcurrentMap[String, Scenario15Session])(request: Request): ZIO[Any, Nothing, Response] =
    def badRequest(message: String): Response =
      Response(Status.BadRequest, body = Body.fromString(message))

    def fail(data: Ref[Scenario15Data], message: String): ZIO[Any, Nothing, Unit] =
      ZIO.log(message) *> data.update(d => d.copy(failure = d.failure.orElse(Some(message))))

    def getOrCreate(id: String): ZIO[Any, Nothing, Scenario15Session] =
      for
        failing <- Random.nextIntBetween(1, scenario15Requests + 1)
        allArrived <- Promise.make[Nothing, Unit]
        failed <- Promise.make[Nothing, Instant]
        data <- Ref.make(Scenario15Data())
        fresh = Scenario15Session(failing, allArrived, failed, data)
        existing <- sessions.putIfAbsent(id, fresh)
      yield existing.getOrElse(fresh)

    def item(session: Scenario15Session): ZIO[Any, Nothing, Response] =
      val data = session.data
      data.modify(d => (d.arrived + 1, d.copy(arrived = d.arrived + 1, open = d.open + 1))).flatMap: num =>
        val handle =
          if num > scenario15Requests then
            fail(data, s"More than $scenario15Requests requests were made").as(Response.status(Status.Conflict))
          else
            for
              _ <- ZIO.when(num == scenario15Requests)(session.allArrived.succeed(()))
              all <- session.allArrived.await.timeout(10.seconds)
              response <-
                if all.isEmpty then
                  fail(data, s"Only ${num} requests were open at once, not $scenario15Requests").as(wrong)
                else if num == session.failing then
                  for
                    _ <- ZIO.sleep(100.millis) // the other requests are now waiting
                    now <- Clock.instant
                    _ <- session.failed.succeed(now)
                  yield Response(Status.InternalServerError, body = Body.fromString("failed"))
                else
                  // never responds; the failure has to cancel this request
                  (session.failed.await *> ZIO.sleep(scenario15Within) *>
                    fail(data, s"A request was still open ${scenario15Within.toMillis}ms after another one failed, so it wasn't cancelled") *>
                    ZIO.never)
                    .onExit: exit =>
                      ZIO.when(exit.isFailure)(session.failed.isDone.flatMap: hasFailed =>
                        ZIO.unless(hasFailed)(fail(data, "A request was cancelled before any request failed")))
            yield response
        handle.onExit(_ => data.update(d => d.copy(open = d.open - 1)))

    def result(id: String): ZIO[Any, Nothing, Response] =
      sessions.remove(id).flatMap:
        case None =>
          ZIO.succeed(Response(Status.NotFound, body = Body.fromString("Unknown id")))
        case Some(session) =>
          // a close can reach the server just after the request that follows it, so allow a moment for it
          val allClosed = session.data.get.repeatUntil(_.open <= 0).timeout(100.millis).map(_.isDefined)
          for
            failed <- session.failed.isDone
            closed <- allClosed
            d <- session.data.get
          yield
            val failure = d.failure
              .orElse(Option.when(!failed)("The result request was made before any request failed"))
              .orElse(Option.when(!closed)(s"The result request was made while ${d.open} requests were still open"))
            failure.fold(Response.text(answer))(badRequest)

    request.url.queryParam("result") match
      case Some(id) if id.nonEmpty => result(id)
      case _ =>
        request.url.queryParams.map.keys.headOption.filterNot(_.isEmpty) match
          case Some(id) => getOrCreate(id).flatMap(item)
          case None => ZIO.succeed(badRequest("You need to specify a query parameter"))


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
          scenario13(answer(seed, 13), ConcurrentMap.empty.run),
          scenario14(answer(seed, 14), ConcurrentMap.empty.run),
          scenario15(answer(seed, 15), ConcurrentMap.empty.run),
        )

    val server =
      defer:
        val maybeSeed = seed.run
        val scenarios = scenariosBuilder(maybeSeed).run
        val port = Server.install(app(scenarios)).run
        val debug = isDebug.run
        Console.printLine(s"Started server on port: $port (debug=$debug, seeded=${maybeSeed.isDefined})").run

    (server *> ZIO.never).provideSomeLayer(Server.default)
