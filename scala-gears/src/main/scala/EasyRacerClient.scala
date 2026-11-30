import com.sun.management.OperatingSystemMXBean
import gears.async.*
import gears.async.Future.*
import gears.async.default.given
import io.netty.channel.nio.NioEventLoopGroup
import org.asynchttpclient
import org.asynchttpclient.Dsl.*

import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.util.UUID
import java.util.concurrent.ExecutionException
import java.util.concurrent.atomic.AtomicBoolean
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.Random


extension [T](ahcFuture: asynchttpclient.ListenableFuture[T])
  def asyncGet(using Async): T = Future
    .withResolver[T]: resolver =>
      ahcFuture.addListener(
        () =>
          try
            resolver.resolve(ahcFuture.get)
          catch
            case e: ExecutionException => resolver.reject(e.getCause)
            case other => resolver.reject(other),
        null
      )
      resolver.onCancel(() => ahcFuture.cancel(true))
    .link()
    .await


object EasyRacerClient:
  private val httpClient = asyncHttpClient(
    config()
      .setEventLoopGroup(NioEventLoopGroup(1))
      .setMaxConnections(10_000)
      .setMaxConnectionsPerHost(10_000)
      .setMaxRequestRetry(0)
  )

  private def scenarioRequest(url: String)(using Async) =
    httpClient.prepareGet(url).execute()

  def scenario1(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(1)
    def req = Future(scenarioRequest(url).asyncGet.getResponseBody)
    Seq(req, req).awaitFirstWithCancel
    // Or:
//    req.orWithCancel(req).await
    // Or:
//    Async.race(req, req).await

  def scenario2(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(2)
    def req = Future(scenarioRequest(url).asyncGet.getResponseBody)
    Seq(req, req).awaitFirstWithCancel
    // Or:
//    req.orWithCancel(req).await
    // Does not work (Async.race returns first to _complete_ - even if it completes with a failure):
//    Async.race(req, req).await

  def scenario3(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(3)
    val reqs = (0 until 10_000)
      .map: idx =>
        Future:
          // Uncomment on macOS
//          AsyncOperations.sleep((idx / 2).milliseconds)
          scenarioRequest(url).asyncGet.getResponseBody
    reqs.awaitFirstWithCancel

  def scenario4(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(4)
    def req(using Async) = scenarioRequest(url).asyncGet.getResponseBody
    Seq(Future(withTimeout(1.second)(req)), Future(req)).awaitFirstWithCancel


  def scenario5(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(5)
    def req = Future:
      val resp = scenarioRequest(url).asyncGet
      require(200 until 400 contains resp.getStatusCode)
      resp.getResponseBody
    Seq(req, req).awaitFirstWithCancel

  def scenario6(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(6)
    def req = Future:
      val resp = scenarioRequest(url).asyncGet
      require(200 until 400 contains resp.getStatusCode)
      resp.getResponseBody
    Seq(req, req, req).awaitFirstWithCancel

  def scenario7(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(7)
    def req = Future(scenarioRequest(url).asyncGet.getResponseBody)
    def delayedReq =
      AsyncOperations.sleep(3.seconds)
      req
    Seq(req, delayedReq).awaitFirstWithCancel

  def scenario8(scenarioUrl: Int => String)(using Async.Spawn): String =
    def req(url: String) =
      val resp = scenarioRequest(url).asyncGet
      require(200 until 400 contains resp.getStatusCode)
      resp.getResponseBody

    def open = req(s"${scenarioUrl(8)}?open")
    def use(id: String) = req(s"${scenarioUrl(8)}?use=$id")
    def close(id: String) = req(s"${scenarioUrl(8)}?close=$id")

    def reqRes = Future:
      val id = open
      try use(id)
      finally uninterruptible(close(id))

    Seq(reqRes, reqRes).awaitFirstWithCancel

  def scenario9(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(9)
    def req = Future:
      val resp = scenarioRequest(url).asyncGet
      if !(200 until 400 contains resp.getStatusCode) then 0L -> ""
      else System.nanoTime -> resp.getResponseBody

    Seq.fill(10)(req).awaitAllOrCancel
      .sortBy(_._1).map(_._2).mkString

  def scenario10(scenarioUrl: Int => String)(using Async.Spawn): String =
    val id = Random.nextString(8)
    val messageDigest = MessageDigest.getInstance("SHA-512")

    def req(url: String) = Future(scenarioRequest(url).asyncGet)

    def blocking = Future:
      class BlockingCancellable extends Cancellable:
        private val cancelled = AtomicBoolean(false)

        override def cancel(): Unit =
          cancelled.compareAndSet(false, true)
          unlink()

        def start(): Unit =
           @tailrec def digest(bytes: Array[Byte]): Unit =
             if !cancelled.get then digest(messageDigest.digest(bytes))
           digest(Random.nextBytes(512))
      new BlockingCancellable().link().start()
    // Or:
    // def blocking = Future:
    //   @tailrec def digest(bytes: Array[Byte]): Unit =
    //     // 0-time sleep introduces a suspension point for cancellation
    //     AsyncOperations.sleep(0.nanosecond)
    //     digest(messageDigest.digest(bytes))
    //   digest(Random.nextBytes(512))

    def blocker =
      val url = s"${scenarioUrl(10)}?$id"
      Seq(req(url), blocking)

    @tailrec
    def reporter: String =
      val osBean = ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean])
      val load = osBean.getProcessCpuLoad * osBean.getAvailableProcessors
      val resp = req(s"${scenarioUrl(10)}?$id=$load").await
      if resp.getStatusCode == 302 then
        AsyncOperations.sleep(1.second)
        reporter
      else
        require(200 until 400 contains resp.getStatusCode)
        resp.getResponseBody

    val result = Future(reporter)
    blocker.awaitFirstWithCancel
    result.await

  def scenario11(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(11)

    def req = Future(scenarioRequest(url).asyncGet.getResponseBody)

      req.orWithCancel(req).orWithCancel(req).await
  // Or:
//      Async.race(Async.race(req, req), req).await

  def scenario12(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(12)
    val id = UUID.randomUUID().toString

    // a request that is cancelled (its connection closed) when the calling future is cancelled
    def get(url: String)(using Async): asynchttpclient.Response =
      val ahcFuture = httpClient.prepareGet(url).execute()
      Future
        .withResolver[asynchttpclient.Response]: resolver =>
          ahcFuture.addListener(
            () =>
              try resolver.resolve(ahcFuture.get)
              catch
                case e: ExecutionException => resolver.reject(e.getCause)
                case other => resolver.reject(other),
            null
          )
          resolver.onCancel(() => ahcFuture.cancel(true))
        .link()
        .await

    // retries after the Retry-After delay (a cancellable sleep) until it gets a 200
    @tailrec
    def attempt(using Async): String =
      val resp = get(s"$url?attempt=$id")
      val retryAfter = Option(resp.getHeader("Retry-After")).flatMap(_.toLongOption)
      (resp.getStatusCode, retryAfter) match
        case (200, _) => resp.getResponseBody
        case (503, Some(seconds)) =>
          AsyncOperations.sleep(seconds.seconds)
          attempt
        case _ => throw IllegalStateException("invalid response")

    def retrying(using Async) =
      try attempt
      // uninterruptible lets the release request do I/O after cancellation (it rethrows the cancellation once its body
      // finishes), so this racer hasn't stopped until the release response arrives
      finally uninterruptible(get(s"$url?release=$id"))

    def plain(using Async) =
      val resp = get(s"$url?$id")
      require(resp.getStatusCode == 200)
      resp.getResponseBody

    // awaitFirstWithCancel only signals cancellation to the loser; leaving the group waits for it to stop, including
    // its cleanup
    Async.group:
      Seq(Future(retrying), Future(plain)).awaitFirstWithCancel

    get(s"$url?after=$id").getResponseBody

  def scenario13(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(13)
    val id = UUID.randomUUID().toString

    // a request that is cancelled (its connection closed) when the calling future is cancelled
    def get(url: String)(using Async): asynchttpclient.Response =
      val ahcFuture = httpClient.prepareGet(url).execute()
      Future
        .withResolver[asynchttpclient.Response]: resolver =>
          ahcFuture.addListener(
            () =>
              try resolver.resolve(ahcFuture.get)
              catch
                case e: ExecutionException => resolver.reject(e.getCause)
                case other => resolver.reject(other),
            null
          )
          resolver.onCancel(() => ahcFuture.cancel(true))
        .link()
        .await

    val permits = Semaphore(10)
    Async.group:
      val reqs = (1 to 200).map: _ =>
        // wait until fewer than 10 requests are open
        val permit = permits.acquire()
        Future:
          try
            val resp = get(s"$url?$id")
            require(resp.getStatusCode == 200)
          finally permit.release()
      reqs.awaitAllOrCancel

    get(s"$url?result=$id").getResponseBody

  def scenario14(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(14)
    val id = UUID.randomUUID().toString

    // a request that is cancelled (its connection closed) when the calling future is cancelled
    def get(url: String)(using Async): asynchttpclient.Response =
      val ahcFuture = httpClient.prepareGet(url).execute()
      Future
        .withResolver[asynchttpclient.Response]: resolver =>
          ahcFuture.addListener(
            () =>
              try resolver.resolve(ahcFuture.get)
              catch
                case e: ExecutionException => resolver.reject(e.getCause)
                case other => resolver.reject(other),
            null
          )
          resolver.onCancel(() => ahcFuture.cancel(true))
        .link()
        .await

    val permits = Semaphore(10)

    // each attempt holds a permit; withTimeout cancels the request (closing its connection) before the permit is released
    @tailrec
    def item(n: Int)(using Async): String =
      val permit = permits.acquire()
      val body =
        try
          withTimeoutOption(1.second):
            val resp = get(s"$url?$id=$n")
            require(resp.getStatusCode == 200)
            resp.getResponseBody
        finally permit.release()
      body match
        case Some(value) => value
        case None => item(n) // timed out: request the item again

    Async.group:
      (0 until 100).map(n => Future(item(n))).awaitAllOrCancel

    get(s"$url?result=$id").getResponseBody

  def scenario15(scenarioUrl: Int => String)(using Async.Spawn): String =
    val url = scenarioUrl(15)
    val id = UUID.randomUUID().toString

    // a request that is cancelled (its connection closed) when the calling future is cancelled
    def get(url: String)(using Async): asynchttpclient.Response =
      val ahcFuture = httpClient.prepareGet(url).execute()
      Future
        .withResolver[asynchttpclient.Response]: resolver =>
          ahcFuture.addListener(
            () =>
              try resolver.resolve(ahcFuture.get)
              catch
                case e: ExecutionException => resolver.reject(e.getCause)
                case other => resolver.reject(other),
            null
          )
          resolver.onCancel(() => ahcFuture.cancel(true))
        .link()
        .await

    def req(using Async) =
      val resp = get(s"$url?$id")
      if resp.getStatusCode != 200 then throw IllegalStateException("request failed")
      resp.getResponseBody

    // awaitAllOrCancel cancels the other requests as soon as one fails; leaving the group waits for them to stop
    try
      Async.group:
        Seq.fill(5)(Future(req)).awaitAllOrCancel
    catch
      case _: IllegalStateException => () // expected: one of the requests fails

    get(s"$url?result=$id").getResponseBody

  def scenarios: Seq[(Int => String) => Async.Spawn ?=> String] = Seq(
    scenario1, scenario2, scenario3, scenario4, scenario5, scenario6, scenario7, scenario8, scenario9, scenario10, scenario11,
    scenario12, scenario13, scenario14, scenario15
  )

// With no arguments, runs all scenarios against http://localhost:8080
// With a scenario number and a base URL, runs that scenario and prints its result
@main def run(args: String*): Unit =
  import EasyRacerClient.*
  val status = args match
    case Seq(num, baseUrl) =>
      num.toIntOption.filter(n => n >= 1 && n <= scenarios.size) match
        case Some(n) =>
          def scenarioUrl(scenario: Int) = s"${baseUrl.stripSuffix("/")}/$scenario"
          try
            println(Async.blocking(scenarios(n - 1)(scenarioUrl)))
            0
          catch
            case e: Exception =>
              e.printStackTrace()
              1
        case None =>
          Console.err.println(s"Unknown scenario: $num")
          2
    case Seq() =>
      def scenarioUrl(scenario: Int) = s"http://localhost:8080/$scenario"
      scenarios.foreach: s =>
        Async.blocking:
          println(s(scenarioUrl))
      0
    case _ =>
      Console.err.println("usage: scala-gears [<scenario 1-15> <base url>]")
      2
  // exit even if leftover tasks or connections remain (the HTTP client's threads aren't daemon threads)
  sys.exit(status)
