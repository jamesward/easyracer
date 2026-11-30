import capricious.RandomSize
import com.sun.management.OperatingSystemMXBean
import soundness.*
import soundness.AsyncError.Reason.Cancelled
import soundness.backstops.stackTrace
import soundness.codicils.cancel
import soundness.executives.direct
import soundness.internetAccess.enabled
import soundness.interpreters.posix
import soundness.logging.silent
import soundness.stdioSources.virtualMachine.ansi
import soundness.threading.virtual

import java.lang.management.ManagementFactory
import java.lang.System as JavaSystem
import java.security.MessageDigest
import java.util.concurrent as juc
import scala.annotation.tailrec

def scenario1(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"1").fetch().receive[Text]
  supervise:
    Seq(async(req), async(req)).raceAndCancelLosers()

def scenario2(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"2").fetch().receive[Text]
  supervise:
    Seq(async(req), async(req)).raceAndCancelLosers()

def scenario3(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"3").fetch().receive[Text]
  supervise:
    Seq.fill(10_000)(async(req)).raceAndCancelLosers()

def scenario4(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"4").fetch().receive[Text]
  supervise:
    Seq(
      async(req),
      async:
        Seq(
          async(req),
          async:
            snooze(1*Second)
            t"1 second delay",
        ).raceAndCancelLosers()
    ).sequence.await().head
  // TODO Does not work:
//  supervise:
//    Seq(
//      async(req),
//      async:
//        async(req).await(1*Second),
//    ).raceAndCancelLosers()

def scenario5(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"5").fetch().receive[Text]
  supervise:
    Seq(async(req), async(req)).raceAndCancelLosers()

def scenario6(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"6").fetch().receive[Text]
  supervise:
    Seq(async(req), async(req), async(req)).raceAndCancelLosers()

def scenario7(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"7").fetch().receive[Text]
  supervise:
    Seq(
      async(req),
      async:
        snooze(4*Second)
        req,
    ).raceAndCancelLosers()

def scenario8(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def open = scenarioUrl(t"8").withQuery(t"open").fetch().receive[Text]
  def use(id: Text) = scenarioUrl(t"8").withQuery(t"use=$id").fetch().receive[Text]
  def close(id: Text) = scenarioUrl(t"8").withQuery(t"close=$id").fetch().receive[Text]

  def reqRes: Text =
    val id = open
    try use(id)
    finally close(id)

  supervise:
    Seq(async(reqRes), async(reqRes)).raceAndCancelLosers()

def scenario9(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  // Explicitly specify type so that it doesn't fetch inferred as `Text`
  def req: Text raises ConnectError raises HttpError = scenarioUrl(t"9").fetch().receive[Text]
  supervise:
    Seq.fill(10):
      async:
        recover:
          case HttpError(_, _) => t""
        .within(req)
      .map(JavaSystem.nanoTime() -> _)
    .sequence
    .map(_.sortBy(_._1).map(_._2).reduce(_ + _))
    .await()

def scenario10(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  val id = random[Int]()
  val messageDigest = MessageDigest.getInstance("SHA-512")

  def blocking: Text =
    given RandomSize = (_: Random) => 512
    @tailrec def digest(bytes: Array[Byte]): Text raises AsyncError =
      // TODO Does not work
      // relent()
      // digest(messageDigest.digest(bytes))
      if Thread.interrupted() then abort(AsyncError(Cancelled))
      else digest(messageDigest.digest(bytes))

    digest(IArray.genericWrapArray(random[IArray[Byte]]()).toArray)

  def blocker(using Monitor) =
    Seq(
      async:
        scenarioUrl(t"10").withQuery(t"$id").fetch().receive[Text],
      async:
        blocking
    ).raceAndCancelLosers()

  @tailrec def reporter(using Monitor): Text =
    val osBean = ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean])
    val load = osBean.getProcessCpuLoad * osBean.getAvailableProcessors
    val resp = scenarioUrl(t"10").withQuery(t"$id=${load.toString}").fetch()
    if resp.status == Http.Found then
      snooze(1*Second)
      reporter
    else
      resp.receive[Text]

  supervise:
    val result = async(reporter)
    async(blocker).await()
    result.await()

def scenario11(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  def req = scenarioUrl(t"11").fetch().receive[Text]
  supervise:
    Seq(
      async(Seq(async(req), async(req)).raceAndCancelLosers()),
      async(req),
    ).raceAndCancelLosers()

def scenario12(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  val id = random[Int]()
  val url = scenarioUrl(t"12")

  // each 503 response says how long to wait before retrying
  @tailrec def attempt()(using Monitor): Text =
    val response = url.withQuery(t"attempt=$id").fetch()
    if response.status == Http.ServiceUnavailable then
      snooze(response.headers.retryAfter.head.s.toDouble*Second)
      // snooze returns early, rather than throwing, when this task is cancelled
      if Thread.interrupted() then abort(AsyncError(Cancelled))
      attempt()
    else response.receive[Text]

  // when the retrying racer stops for any reason, its cleanup makes a release request
  def retrying(using Monitor): Text =
    try attempt()
    finally
      // a cancelled task can't make requests while it's still marked as interrupted
      Thread.interrupted()
      url.withQuery(t"release=$id").fetch().receive[Text]

  def plain = url.withQuery(t"$id").fetch().receive[Text]

  supervise:
    val racers = Seq(async(retrying), async(plain))
    val finished: juc.LinkedBlockingQueue[Task[Text]] = juc.LinkedBlockingQueue()
    racers.each: racer =>
      async:
        racer.attend()
        finished.put(racer)

    // the first racer to finish wins; cancelling the loser waits until it, including its cleanup, has stopped
    try finished.take().nn.await()
    finally racers.each(_.cancel())

  url.withQuery(t"after=$id").fetch().receive[Text]

def scenario13(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  val id = random[Int]()
  val url = scenarioUrl(t"13")
  val permits = juc.Semaphore(10)

  supervise:
    val requests = Seq.fill(200):
      // wait until fewer than 10 requests are open
      permits.acquire()
      async:
        try url.withQuery(t"$id").fetch().receive[Text]
        finally permits.release()

    requests.each(_.await())

  url.withQuery(t"result=$id").fetch().receive[Text]

def scenario14(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  val id = random[Int]()
  val url = scenarioUrl(t"14")
  val permits = juc.Semaphore(10)

  // requests the item again until a request gets a response within 1 second
  @tailrec def fetchItem(item: Int)(using Monitor): Text =
    permits.acquire()
    val response: Optional[Text] =
      try
        val finished = juc.CountDownLatch(1)
        val request = async:
          try url.withQuery(t"$id=$item").fetch().receive[Text]
          finally finished.countDown()

        // cancelling the request closes its connection, and waits until it has stopped
        if !finished.await(1, juc.TimeUnit.SECONDS) then request.cancel()

        recover:
          case AsyncError(_) => Unset
        .within(request.await())
      finally permits.release()

    response.or(fetchItem(item))

  supervise:
    val items = (0 until 100).map(item => async(fetchItem(item)))
    items.each(_.await())

  url.withQuery(t"result=$id").fetch().receive[Text]

def scenario15(scenarioUrl: Text => HttpUrl): Text raises ConnectError raises HttpError raises AsyncError =
  val id = random[Int]()
  val url = scenarioUrl(t"15")
  // the explicit type makes a request raise its errors where it's called
  def req: Text raises ConnectError raises HttpError = url.withQuery(t"$id").fetch().receive[Text]

  // all the requests must succeed: the first one to fail cancels the others, and waits until they have stopped
  def all(using Monitor): Seq[Text] raises ConnectError raises HttpError =
    val requests = Seq.fill(5)(async(req))
    val finished: juc.LinkedBlockingQueue[Task[Text]] = juc.LinkedBlockingQueue()
    requests.each: request =>
      async:
        request.attend()
        finished.put(request)

    try requests.map(_ => finished.take().nn.await())
    finally requests.each(_.cancel())

  supervise:
    recover:
      case HttpError(_, _) => Nil
    .within(all)

  url.withQuery(t"result=$id").fetch().receive[Text]

val scenarios: Seq[(Text => HttpUrl) => Text raises ConnectError raises HttpError raises AsyncError] =
  Seq(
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
  )

def runScenario(scenario: (Text => HttpUrl) => Text raises ConnectError raises HttpError raises AsyncError)
  ( scenarioUrl: Text => HttpUrl )
: Text =
  recover:
    case ConnectError(reason) => t"wrong: connect error $reason"
    case HttpError(status, _) => t"wrong: HTTP error ${status.code}"
    case AsyncError(reason)   => t"wrong: async error $reason"
  .within(scenario(scenarioUrl))

// With no arguments, runs all scenarios against http://localhost:8080
// With a scenario number and a base URL, runs that scenario and prints its result
@main def easyRacerClient(args: String*): Unit = application(args.map(_.tt)):
  arguments.map(_()) match
    case Nil =>
      def scenarioUrl(scenario: Text): HttpUrl = url"http://localhost:8080/$scenario"
      scenarios.each: scenario =>
        Out.println(runScenario(scenario)(scenarioUrl))
      Exit.Ok

    case List(number, baseUrl) =>
      def scenarioUrl(scenario: Text): HttpUrl = unsafely(t"${baseUrl.s.stripSuffix("/")}/$scenario".decode[HttpUrl])
      number.s.toIntOption.filter(n => n >= 1 && n <= scenarios.size) match
        case Some(n) =>
          Out.println(runScenario(scenarios(n - 1))(scenarioUrl))
          Exit.Ok
        case None =>
          Err.println(t"Unknown scenario: $number")
          Exit(2)

    case _ =>
      Err.println(t"usage: scala-soundness [<scenario 1-15> <base url>]")
      Exit(2)
