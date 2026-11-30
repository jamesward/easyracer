import cats._
import cats.data.Chain
import cats.effect._
import cats.effect.implicits._
import cats.effect.kernel.Outcome.Succeeded
import cats.effect.std.CountDownLatch
import cats.implicits._
import com.sun.management.OperatingSystemMXBean
import org.http4s.Method._
import org.http4s.Status.Redirection
import org.http4s._
import org.http4s.client.Client
import org.http4s.client.dsl.io._
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.`Retry-After`

import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.util.UUID
import scala.concurrent.duration._
import scala.util.Random

object EasyRacerClient extends IOApp {
  val cr = EmberClientBuilder.default[IO]
    .withMaxTotal(12000)
    .build

  // Questionable semantics: throws away errors!
  implicit class RaceSuccess[A](left: IO[A]) {
    private def cascade(outcome: OutcomeIO[A], fiber: FiberIO[A]): IO[A] = {
      outcome match {
        case Succeeded(fa) => fiber.cancel *> fa
        case _             => fiber.join.flatMap(_.embed(
          IO.raiseError(new java.util.concurrent.CancellationException("Outcome was Canceled"))
        ))
      }
    }

    def raceSuccess(right: IO[A]): IO[A] = {
      IO.uncancelable { poll =>
        poll {
          left.racePair(right).flatMap { _ match {
            case Left((outcome, fiber))  => cascade(outcome, fiber)
            case Right((fiber, outcome)) => cascade(outcome, fiber)
          }}
        }
      }
    }
  }

  // raceSuccessAll thanks to Daniel Spiewak at <https://twitter.com/djspiewak/status/1609609781517639680>
  def raceSuccessAll[F[_], G[_], E, A](
      fas: G[F[A]])(
      implicit F: GenConcurrent[F, E],
      G: Traverse[G])
      : F[Either[Chain[E], A]] = {

    val permits = fas.size.toInt

    F uncancelable { poll =>
      for {
        complete <- CountDownLatch[F](permits)

        success <- F.deferred[A]
        errors <- F.ref[Chain[E]](Chain.nil)

        fibers <- fas traverse { fa =>
          val staged = fa guaranteeCase { oc =>
            complete.release *> (oc match {
              case Outcome.Succeeded(ifa) =>
                ifa.flatMap(success.complete).void

              case Outcome.Errored(e) =>
                errors.update(_ :+ e)

              case Outcome.Canceled() =>
                F.unit
            })
          }

          staged.start
        }

        // wait for either the first success, or all fibers to complete
        // regardless of which case we end up in, cancel everything when we're done
        _ <- poll(F.race(complete.await, success.get).guarantee(fibers.parTraverse_(_.cancel)))
        maybeA <- success.tryGet
        result <- maybeA match {
          case Some(a) => a.asRight[Chain[E]].pure[F]
          case None => errors.get.map(_.asLeft[A])
        }
      } yield result
    }
  }

  // Fabio Labella's multiRace, at <https://gitter.im/typelevel/cats-effect?at=5f479a3e89cf2d584b7c65cf>
  def multiRace[F[_] : Concurrent, A](fas: List[F[A]]): F[A] = {
    def spawn[B](fa: F[B]): Resource[F, Unit] =
      Resource.make(fa.start)(_.cancel).void

    def finish(fa: F[A], d: Deferred[F, Either[Throwable, A]]): F[Unit] =
      fa.attempt.flatMap(d.complete).void

    Deferred[F, Either[Throwable, A]]
      .flatMap { result =>
        fas
          .traverse(fa => spawn(finish(fa, result)))
          .use(_ => result.get.rethrow)
      }
  }

  def scenario1(client: Client[IO], scenarioUrl: Int => Uri) = {
    val url = scenarioUrl(1)
    val req = client.expect[String](GET(url))

    req.raceSuccess(req)
  }

  def scenario2(client: Client[IO], scenarioUrl: Int => Uri) = {
    val url = scenarioUrl(2)
    val req = client.expect[String](GET(url))

    req.raceSuccess(req)
  }

  def scenario3(client: Client[IO], scenarioUrl: Int => Uri) = {
    val url = scenarioUrl(3)
    val reqs = List.fill(10000)(client.expect[String](GET(url)))

    // One request gets a connection error, so race to the first SUCCESSFUL completion (see scenario6)
    raceSuccessAll(reqs).flatMap(_.fold(
      c => IO.raiseError[String](new RuntimeException(c.toString)),
      IO.pure
    ))
  }

  def scenario4(client: Client[IO], scenarioUrl: Int => Uri) = {
    val url = scenarioUrl(4)
    val req = client.expect[String](GET(url))

    req.timeout(1.seconds).raceSuccess(req)
  }

  def scenario5(client: Client[IO], scenarioUrl: Int => Uri) = {
    val url = scenarioUrl(5)
    // This captures the "require success and get theh body as a String" constraint
    val req = client.expect[String](GET(url))

    req.raceSuccess(req)
  }

  def scenario6(client: Client[IO], scenarioUrl: Int => Uri) = {
    val url = scenarioUrl(6)
    // This captures the "require success and get theh body as a String" constraint
    val req = client.expect[String](GET(url))

   /* multiRace(List(req, req, req)) fails here, because multiRace races to completion,
    * and the expectation is that we race to the first SUCCESSFUL completion. Daniel
    * Spiewak's raceSuccessAll captures this, whereas Fabio Labella' multiRace captures
    * the race-to-first-completion case.
    */
    raceSuccessAll(List(req, req, req)).flatMap(_.fold(
      c => IO.raiseError[String](new RuntimeException(c.toString)),
      IO.pure
    ))
  }

  def scenario7(client: Client[IO], scenarioUrl: Int => Uri) = {
    val url = scenarioUrl(7)
    val req = client.expect[String](GET(url))

    // todo: sometimes the first req can take a second or 2 to start which can break the hedge check which verifies the second request starts 2 seconds after the first one
    //   but it isn't clear how to resolve that as there isn't a way to know when the req is connected, then send the second one
    req.raceSuccess(IO.sleep(4.seconds) *> req)
  }

  def scenario8(client: Client[IO], scenarioUrl: Int => Uri) = {
    def req(client: Client[IO], url: Uri) = client.expect[String](GET(url))

    val open = req(client, scenarioUrl(8) +? "open")
    def use(id: String) = req(client, scenarioUrl(8) +? ("use" -> id))
    def close(id: String) = req(client, scenarioUrl(8) +? ("close" -> id))

    val reqRes = Resource.make(open)(close(_).void).use(use)

    reqRes.raceSuccess(reqRes)
  }

  def scenario9(client: Client[IO], scenarioUrl: Int => Uri) = {
    val req = for {
      body <- client.expect[String](scenarioUrl(9))
      _ <- IO.consoleForIO.errorln(body)
      now <- Clock[IO].realTimeInstant
    } yield
      now -> body

    List.fill(10)(req)
      .parTraverseFilter(_.option)
      .map(_.sortBy(_._1).map(_._2).mkString)
  }

  def scenario10(client: Client[IO], scenarioUrl: Int => Uri): IO[String] = {
    val id = Random.nextString(8)
    val messageDigest = MessageDigest.getInstance("SHA-512")

    def req(url: Uri): IO[Response[IO]] = client.toHttpApp(GET(url))

    def reporter: IO[String] = {
      val osBean = ManagementFactory.getPlatformMXBean(classOf[OperatingSystemMXBean])
      val load = osBean.getProcessCpuLoad * osBean.getAvailableProcessors

      req(scenarioUrl(10) +? (id -> load.toString)).flatMap {
        case Redirection(_) => reporter.delayBy(1.second)
        case r =>
          EntityDecoder[IO, String].decode(r, strict = false)
            .leftWiden[Throwable].rethrowT.flatMap(body =>
              if (r.status.isSuccess) IO.pure(body) else IO.raiseError(new java.lang.Error(body))
            )
      }
    }

    def blocking: IO[Unit] = IO.interruptibleMany {
      var result = Random.nextBytes(512)
      while (!Thread.interrupted()) result = messageDigest.digest(result)
    }

    def blocker: IO[Unit] = client.expect[String](GET(scenarioUrl(10) +? id)).void.raceSuccess(blocking)

    blocker.background.surround(reporter)
  }

  def scenario11(client: Client[IO], scenarioUrl: Int => Uri): IO[String] = {
    val url = scenarioUrl(11)
    val req = client.expect[String](GET(url))
    req.raceSuccess(req.raceSuccess(req))
  }

  def scenario12(client: Client[IO], scenarioUrl: Int => Uri): IO[String] = {
    val url = scenarioUrl(12)
    val id = UUID.randomUUID().toString

    // on a 503, IO.sleep waits the Retry-After delay; the sleep is cancelled when this racer loses
    def attempt: IO[String] =
      client.run(GET(url +? ("attempt" -> id))).use { r =>
        (r.status, r.headers.get[`Retry-After`].flatMap(_.retry.toOption)) match {
          case (Status.Ok, _)                         => r.as[String].map(_.asRight[FiniteDuration])
          case (Status.ServiceUnavailable, Some(secs)) => IO.pure(secs.seconds.asLeft[String])
          case (status, _)                            => IO.raiseError(new RuntimeException(s"attempt: $status"))
        }
      }.flatMap {
        case Right(body) => IO.pure(body)
        case Left(delay) => IO.sleep(delay) *> attempt
      }

    // finalizers are uncancelable, so the release request can still be made after the racer is cancelled
    val release = client.expect[String](GET(url +? ("release" -> id))).void
    val retrying = attempt.guarantee(release)

    val plain = client.expect[String](GET(url +? id))

    // IO.race cancels the loser and waits for its finalizers, so the release response has arrived when it returns
    IO.race(retrying, plain) *> client.expect[String](GET(url +? ("after" -> id)))
  }

  def scenario13(client: Client[IO], scenarioUrl: Int => Uri): IO[String] = {
    val url = scenarioUrl(13)
    val id = UUID.randomUUID().toString
    val req = client.expect[String](GET(url +? id))

    // at most 10 requests run at a time, and the next one starts as soon as one completes
    List.fill(200)(req).parSequenceN(10) *> client.expect[String](GET(url +? ("result" -> id)))
  }

  def scenario14(client: Client[IO], scenarioUrl: Int => Uri): IO[String] = {
    val url = scenarioUrl(14)
    val id = UUID.randomUUID().toString

    // timeoutTo cancels the request, which closes its connection, before requesting the item again
    def req(item: Int): IO[String] =
      client.expect[String](GET(url +? (id -> item.toString))).timeoutTo(1.second, IO.defer(req(item)))

    (0 until 100).toList.parTraverseN(10)(req) *> client.expect[String](GET(url +? ("result" -> id)))
  }

  def scenario15(client: Client[IO], scenarioUrl: Int => Uri): IO[String] = {
    val url = scenarioUrl(15)
    val id = UUID.randomUUID().toString
    val req = client.expect[String](GET(url +? id))

    // parSequence fails fast: the failed request cancels the others and waits for them to stop
    List.fill(5)(req).parSequence.attempt *> client.expect[String](GET(url +? ("result" -> id)))
  }

  def scenarios(client: Client[IO], scenarioUrl: Int => Uri): List[IO[String]] =
    List(
      scenario1 _,
      scenario2 _,
      scenario3 _,
      scenario4 _,
      scenario5 _,
      scenario6 _,
      scenario7 _,
      scenario8 _,
      scenario9 _,
      scenario10 _,
      scenario11 _,
      scenario12 _,
      scenario13 _,
      scenario14 _,
      scenario15 _,
    ).map { f =>
      f(client, scenarioUrl)
    }

  def all(client: Client[IO], scenarioUrl: Int => Uri) =
    scenarios(client, scenarioUrl).parSequence

  // With no arguments, runs all scenarios against http://localhost:8080
  // With a scenario number and a base URL, runs that scenario and prints its result
  def run(args: List[String]): IO[ExitCode] = args match {
    case List(num, baseUrl) =>
      def scenarioUrl(scenario: Int) = Uri.unsafeFromString(s"${baseUrl.stripSuffix("/")}/$scenario")
      cr.use { client =>
        val ios = scenarios(client, scenarioUrl)
        num.toIntOption.filter(n => n >= 1 && n <= ios.size) match {
          case Some(n) => ios(n - 1).flatMap(IO.println).as(ExitCode.Success)
          case None    => IO.consoleForIO.errorln(s"Unknown scenario: $num").as(ExitCode(2))
        }
      }

    case Nil =>
      val nar = new RuntimeException("not all right")
      def scenarioUrl(scenario: Int) = Uri.unsafeFromString(s"http://localhost:8080/$scenario")

      cr.use { client =>
        all(client, scenarioUrl).flatTap(IO.println).map(_.forall(_ == "right"))
          .ifM(IO.pure(ExitCode.Success), IO.raiseError(nar))
      }

    case _ =>
      IO.consoleForIO.errorln("usage: scala-ce3 [<scenario 1-15> <base url>]").as(ExitCode(2))
  }
}
