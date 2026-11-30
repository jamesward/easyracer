import org.apache.pekko.{Done, NotUsed}
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.http.scaladsl.model.Uri.Query
import org.apache.pekko.http.scaladsl.model.{HttpResponse, StatusCode, StatusCodes}
import org.apache.pekko.stream.scaladsl.{Keep, Sink}
import com.sun.management.OperatingSystemMXBean
import io.netty.channel.nio.NioEventLoopGroup
import org.asynchttpclient.Dsl.*

import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.util.UUID
import java.util.concurrent.{ExecutorService, Executors, TimeoutException}
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.Random
//import org.apache.pekko.http.scaladsl.Http
import org.apache.pekko.http.scaladsl.model.{HttpRequest, Uri}
import org.apache.pekko.stream.scaladsl.{Flow, Source}
import org.apache.pekko.util.ByteString

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.{Failure, Success, Try}


object EasyRacerClient:
  type HttpFlow = Flow[HttpRequest, HttpResponse, NotUsed]
  val es: ExecutorService = Executors.newWorkStealingPool()
  implicit val system: ActorSystem = ActorSystem("easyracer", defaultExecutionContext = Some(ExecutionContext.fromExecutorService(es)))
  implicit val ec: ExecutionContext = system.dispatcher

  private def scenarioRequestFlow(
    httpFlow: Flow[HttpRequest, HttpResponse, ?]
  ): Flow[Uri, Try[(StatusCode, String)], ?] = Flow[Uri]
    .map(uri => HttpRequest(uri = uri))
    .via(
      httpFlow
        .flatMapConcat: resp =>
          resp.entity.dataBytes
            .fold(ByteString.empty)(_ ++ _)
            .map:
              dataBytes => (resp.status, dataBytes.utf8String)
        .map(Success(_))
        .recover(Failure(_))
    )

  val scenario1: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/1")
      val req = Source.single(path).via(scenarioReq).collect:
        case Success((_, body)) => body

      req.merge(req).take(1)

  val scenario2: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/2")
      val req = Source.single(path).via(scenarioReq).collect:
        case Success((_, body)) => body

      req.merge(req).take(1)

  val scenario3: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/3")
      val req = Source.single(path).via(scenarioReq).collect:
        case Success((_, body)) => body

      Seq.fill(10_000)(req)
        // Uncomment on macOS
//        .zipWithIndex.map: (req, idx) =>
//          Source.single(()).delay((idx * 0.5).milliseconds).flatMapConcat(_ => req)
        .reduce(_ merge _).take(1)

  val scenario4: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/4")
      val req = Source.single(path).via(scenarioReq)
      val reqWithTimeout = req.idleTimeout(1.second).recover(Failure(_))

      req.merge(reqWithTimeout)
        .collect:
          case Success((_, body)) => body
        .take(1)

  val scenario5: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/5")
      val req = Source.single(path).via(scenarioReq).collect:
        case Success((status, body)) if status.isSuccess => body

      req.merge(req).take(1)

  val scenario6: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/6")
      val req = Source.single(path).via(scenarioReq).collect:
        case Success((status, body)) if status.isSuccess => body

      Seq(req, req, req).reduce(_ merge _).take(1)

  val scenario7: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/7")
      val req = Source.single(path).via(scenarioReq).collect:
        case Success((status, body)) if status.isSuccess => body
      val reqWithDelay = Source.single(()).delay(3.seconds).flatMapConcat(_ => req)

      req.merge(reqWithDelay).take(1)

  val scenario8: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/8")
      val req = scenarioReq.map:
        _.collect:
          case (status, body) if status.isSuccess => body

      val open = Source.single(path.withQuery(Query("open" -> Query.EmptyValue))).via(req).collect:
        case Success(body) => body
      val use = Flow[String].map(id => path.withQuery(Query("use" -> id))).via(req).map(_.toOption)
      val close = Flow[String].map(id => path.withQuery(Query("close" -> id))).via(req)

      val reqRes = Source
        .unfoldResourceAsync(
          create = () => open.runFold("")(_ + _).map((_, Iterator(()))),
          read = (id, one) => one.nextOption().fold(Future.successful(None))(_ => Source.single(id).via(use).runFold(None)(Keep.right)),
          close = (id, _) => Source.single(id).via(close).run()
        )

      reqRes.merge(reqRes).take(1)

  val scenario9: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/9")
      val req = Source.single(path).via(scenarioReq)
        .collect:
          case Success((status, body)) if status.isSuccess => body

      Seq.fill(10)(req).reduce(_ merge _).fold("")(_ + _)

  val scenario10: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/10")
      val id = Random.nextString(8)
      val messageDigest = MessageDigest.getInstance("SHA-512")

      val blocking = Source.repeat(())
        .scan(Random.nextBytes(512)): (bytes, unit) =>
          messageDigest.digest(bytes)
        .map(Left[Array[Byte], String])

      val blocker: Source[Either[Array[Byte], String], NotUsed] =
        Source.single(path.withQuery(Query(id -> Query.EmptyValue)))
          .via(scenarioReq)
          .collect:
            case Success(status, body) if status.isSuccess => body
          .map(Right[Array[Byte], String])

      def reporter: Source[String, NotUsed] =
        val osBean = ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean])
        val load = osBean.getProcessCpuLoad * osBean.getAvailableProcessors
        Source.single(path.withQuery(Query(id -> load.toString)))
          .via(scenarioReq)
          .flatMapConcat:
            case Success((StatusCodes.Found, _)) =>
              Source.single(()).delay(1.second).flatMapConcat(_ => reporter)
            case Success((StatusCodes.OK, body)) =>
              Source.single(body)
            case Failure(e) => Source.failed(e)
            case _ => Source.failed(RuntimeException())

      blocking.merge(blocker)
        .collect:
          case Right(text) => text
        .take(1)
        .merge(reporter)
        .dropWhile(_ == "")
        .take(1)

  val scenario11: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].map(scenarioRequestFlow).flatMapConcat: scenarioReq =>
      val path = Uri("/11")
      val req = Source.single(path).via(scenarioReq).collect:
        case Success((_, body)) => body

      req.merge(req).merge(req).take(1)

  val scenario12: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].flatMapConcat: httpFlow =>
      val path = Uri("/12")
      val id = UUID.randomUUID().toString

      def req(query: Query): Source[HttpResponse, NotUsed] =
        Source.single(HttpRequest(uri = path.withQuery(query))).via(httpFlow)

      def body(resp: HttpResponse): Source[String, ?] =
        resp.entity.dataBytes.fold(ByteString.empty)(_ ++ _).map(_.utf8String)

      // on a 503, waits the Retry-After delay (cancelled with the stream), then makes the request again
      def attempt: Source[String, NotUsed] =
        req(Query("attempt" -> id)).flatMapConcat: resp =>
          resp.status match
            case StatusCodes.ServiceUnavailable =>
              resp.discardEntityBytes()
              val retryAfter = resp.headers.find(_.is("retry-after")).flatMap(_.value.trim.toIntOption).getOrElse(1)
              Source.single(()).delay(retryAfter.seconds).flatMapConcat(_ => attempt)
            case status if status.isSuccess => body(resp)
            case status => Source.failed(RuntimeException(s"unexpected status $status"))

      // when racer 1 stops for any reason, including cancellation, it makes the release request;
      // racer 1 hasn't stopped until the release response arrives
      val released = Promise[Done]()
      val racer1 = attempt
        .watchTermination: (_, done) =>
          done.onComplete: _ =>
            released.completeWith(req(Query("release" -> id)).flatMapConcat(body).runWith(Sink.ignore))
          NotUsed

      val racer2 = req(Query(id -> Query.EmptyValue)).flatMapConcat: resp =>
        if resp.status.isSuccess then body(resp) else Source.empty

      // the winner's body is not the result: after the race, including the loser's release, the after request is the result
      racer1.merge(racer2).take(1)
        .flatMapConcat(_ => Source.future(released.future))
        .flatMapConcat(_ => req(Query("after" -> id)).flatMapConcat(body))

  val scenario13: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].flatMapConcat: httpFlow =>
      val path = Uri("/13")
      val id = UUID.randomUUID().toString

      def req(query: Query): Source[String, NotUsed] =
        Source.single(HttpRequest(uri = path.withQuery(query))).via(httpFlow).flatMapConcat: resp =>
          if resp.status.isSuccess then resp.entity.dataBytes.fold(ByteString.empty)(_ ++ _).map(_.utf8String)
          else Source.failed(RuntimeException(s"unexpected status ${resp.status}"))

      // at most 10 requests open at a time, the next one opens as soon as one completes
      Source(1 to 200)
        .mapAsyncUnordered(10)(_ => req(Query(id -> Query.EmptyValue)).runWith(Sink.ignore))
        .fold(Done)((done, _) => done)
        .flatMapConcat(_ => req(Query("result" -> id)))

  val scenario14: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].flatMapConcat: httpFlow =>
      val path = Uri("/14")
      val id = UUID.randomUUID().toString

      def req(query: Query): Source[String, NotUsed] =
        Source.single(HttpRequest(uri = path.withQuery(query))).via(httpFlow).flatMapConcat: resp =>
          if resp.status.isSuccess then resp.entity.dataBytes.fold(ByteString.empty)(_ ++ _).map(_.utf8String)
          else Source.failed(RuntimeException(s"unexpected status ${resp.status}"))

      // the timeout fails the stream, which cancels the request (closing its connection), then the item is requested again
      def item(i: Int): Source[String, NotUsed] =
        val attempt = req(Query(id -> i.toString)).completionTimeout(1.second)
        attempt.recoverWithRetries(-1, { case _: TimeoutException => attempt })

      // at most 10 items open at a time
      Source(0 until 100)
        .mapAsyncUnordered(10)(i => item(i).runWith(Sink.ignore))
        .fold(Done)((done, _) => done)
        .flatMapConcat(_ => req(Query("result" -> id)))

  val scenario15: Flow[HttpFlow, String, NotUsed] =
    Flow[HttpFlow].flatMapConcat: httpFlow =>
      val path = Uri("/15")
      val id = UUID.randomUUID().toString

      def req(query: Query): Source[String, NotUsed] =
        Source.single(HttpRequest(uri = path.withQuery(query))).via(httpFlow).flatMapConcat: resp =>
          if resp.status.isSuccess then resp.entity.dataBytes.fold(ByteString.empty)(_ ++ _).map(_.utf8String)
          else Source.failed(RuntimeException(s"unexpected status ${resp.status}"))

      // each task signals when it has stopped, whether it completed, failed or was cancelled
      val stopped = Seq.fill(5)(Promise[Done]())
      val tasks = stopped.map: stop =>
        req(Query(id -> Query.EmptyValue))
          .watchTermination: (_, done) =>
            stop.completeWith(done.recover(_ => Done))
            NotUsed

      // merge fails as soon as one task fails, cancelling the others; once they've all stopped, the result request
      tasks.reduce(_ merge _)
        .fold(Done)((done, _) => done)
        .recover(_ => Done)
        .flatMapConcat(_ => Source.future(Future.sequence(stopped.map(_.future))))
        .flatMapConcat(_ => req(Query("result" -> id)))

  val scenarios: Seq[Flow[HttpFlow, String, NotUsed]] =
    Seq(scenario1, scenario2, scenario3, scenario4, scenario5, scenario6, scenario7, scenario8, scenario9, scenario10, scenario11, scenario12,
        scenario13, scenario14, scenario15)

// With no arguments, runs all scenarios against http://localhost:8080
// With a scenario number and a base URL, runs that scenario and prints its result
@main def run(args: String*): Unit =
  import EasyRacerClient.*
  val (selected, host, port) = args match
    case Seq() =>
      (scenarios, "localhost", 8080)
    case Seq(num, baseUrl) if num.toIntOption.exists(n => n >= 1 && n <= scenarios.size) =>
      val uri = Uri(baseUrl)
      (Seq(scenarios(num.toInt - 1)), uri.authority.host.address, uri.effectivePort)
    case _ =>
      Console.err.println("usage: scala-pekko [<scenario 1-15> <base url>]")
      sys.exit(2)
  // Pekko HTTP does not handle request cancellation, hence using AsyncHttpClient adapted to Pekko Streams
  val ahc = asyncHttpClient(
    config()
      .setEventLoopGroup(NioEventLoopGroup(1, es))
      .setMaxConnections(10_000)
      .setMaxConnectionsPerHost(10_000)
      .setMaxRequestRetry(0)
  )
  val httpFlow =
//    Http().outgoingConnection("localhost", 8080)
    ahc.outgoingConnection(host, port)
  try
    Await.ready(
      Source(selected)
        .flatMapConcat(Source.single(httpFlow).via(_))
        .runForeach(println),
      Duration.Inf
    )
  finally
    ahc.close()
    system.terminate()
