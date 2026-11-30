import arrow.core.Either
import arrow.core.merge
import arrow.fx.coroutines.*
import com.sun.management.OperatingSystemMXBean
import io.ktor.client.*
import io.ktor.client.plugins.*
import io.ktor.client.request.*
import io.ktor.client.statement.*
import io.ktor.http.*
import kotlinx.coroutines.*
import kotlinx.coroutines.selects.select
import kotlinx.coroutines.time.delay
import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.time.Duration
import java.time.Instant
import java.util.*
import kotlin.random.Random
import kotlin.system.exitProcess

suspend fun <A> ignoreException(block: suspend () -> A): A =
  Either.catch { block() }.mapLeft { awaitCancellation() }.merge()

suspend fun ResourceScope.client(): HttpClient =
  install({
    HttpClient {
      install(HttpTimeout)
      followRedirects = false
    }
  }) { client, _ -> client.close() }

// Note: Intentionally, only url handling code is shared across scenarios
suspend fun HttpClient.scenario1(url: (Int) -> String): String =
  raceN({ get(url(1)) }, { get(url(1)) }).merge().bodyAsText()

suspend fun HttpClient.scenario2(url: (Int) -> String): String {
  suspend fun req(): String =
    ignoreException { get(url(2)).bodyAsText() }

  return raceN({
    req()
  }, {
    req()
  }).merge()
}

// note: plain Kotlin, not Arrow
suspend fun HttpClient.scenario3(url: (Int) -> String): String = coroutineScope {
  val reqs = List(10_000) {
    async {
      ignoreException { get(url(3)) }
    }
  }

  val done = select {
    reqs.map { req ->
      req.onAwait.invoke {
        it.bodyAsText()
      }
    }
  }

  reqs.forEach {
    it.cancelAndJoin()
  }

  done
}


suspend fun HttpClient.scenario4(url: (Int) -> String): String =
  raceN({
    try {
      get(url(4)) {
        timeout {
          requestTimeoutMillis = 1000
        }
      }
    } catch (e: Exception) {
      awaitCancellation()
    }
  }, {
    get(url(4))
  }).merge().bodyAsText()

suspend fun HttpClient.scenario5(url: (Int) -> String): String {
  suspend fun req(): String =
    ignoreException {
      val resp = get(url(5))
      require(resp.status.isSuccess())
      resp.bodyAsText()
    }

  return raceN({
    req()
  }, {
    req()
  }).merge()
}

suspend fun HttpClient.scenario6(url: (Int) -> String): String {
  suspend fun req(): String =
    ignoreException {
      val resp = get(url(6))
      require(resp.status.isSuccess())
      resp.bodyAsText()
    }

  return raceN({
    req()
  }, {
    req()
  }, {
    req()
  }).fold({ it }, { it }, { it })
}


suspend fun HttpClient.scenario7(url: (Int) -> String): String =
  raceN({
    get(url(7))
  }, {
    delay(Duration.ofSeconds(4))
    get(url(7))
  }).merge().bodyAsText()

suspend fun HttpClient.scenario8(url: (Int) -> String): String {
  suspend fun req(): String {
    val id = get(url(8) + "?open").bodyAsText()
    try {
      val resp = get(url(8) + "?use=$id")
      require(resp.status.isSuccess())
      return resp.bodyAsText()
    } finally {
      get(url(8) + "?close=$id").bodyAsText()
    }
  }

  return raceN({
    ignoreException { req() }
  }, {
    ignoreException { req() }
  }).merge()
}

suspend fun HttpClient.scenario9(url: (Int) -> String): String {
  suspend fun req(): Pair<Instant, String>? =
    get(url(9)).takeIf { it.status.isSuccess() }
      ?.let { resp -> Instant.now() to resp.bodyAsText() }

  return (1..10)
    .parMap { req() }
    .filterNotNull()
    .sortedBy { it.first }
    .joinToString("") { it.second }
}

suspend fun HttpClient.scenario10(url: (Int) -> String): String {
  val id = UUID.randomUUID().toString()

  val messageDigest = MessageDigest.getInstance("SHA-512")

  suspend fun blocking() = coroutineScope {
    var result = Random.nextBytes(512)
    while (isActive) {
      result = messageDigest.digest(result)
    }
  }

  suspend fun blocker() =
    raceN(
      { get(url(10) + "?$id") },
      { async(Dispatchers.IO) { blocking() }.await() }
    )

  suspend fun reporter(): String = coroutineScope {
    val osBean = ManagementFactory.getPlatformMXBean(OperatingSystemMXBean::class.java)
    val load = osBean.processCpuLoad * osBean.availableProcessors
    val resp = get(url(10) + "?$id=$load")
    if (resp.status.isSuccess()) {
      resp.bodyAsText()
    }
    else if ((resp.status.value >= 300) && (resp.status.value < 400)) {
      delay(1000)
      reporter()
    }
    else {
      throw Exception(resp.bodyAsText())
    }
  }

  return parZip(
    { blocker() },
    { reporter() }
  ) { _, result -> result }
}

suspend fun HttpClient.scenario11(url: (Int) -> String): String {
  suspend fun req(): String =
    ignoreException { get(url(11)).bodyAsText() }

  return raceN({
    req()
  }, {
    raceN({
      req()
    }, {
      req()
    }).merge()
  }).merge()
}

suspend fun HttpClient.scenario12(url: (Int) -> String): String {
  val id = UUID.randomUUID().toString()

  // retries after the Retry-After delay
  suspend fun attempts(): String {
    while (true) {
      val resp = get(url(12) + "?attempt=$id")
      val retryAfter = resp.headers[HttpHeaders.RetryAfter]?.toLongOrNull()
      if (resp.status.isSuccess()) return resp.bodyAsText()
      else if (resp.status == HttpStatusCode.ServiceUnavailable && retryAfter != null)
        delay(Duration.ofSeconds(retryAfter)) // cancelled when this racer loses
      else throw Exception("invalid response")
    }
  }

  // guarantee makes the release request when the racer stops for any reason, including cancellation
  // (Arrow runs finalizers as NonCancellable, so the release can still do I/O)
  suspend fun retrying(): String =
    guarantee({ attempts() }) {
      get(url(12) + "?release=$id").bodyAsText()
    }

  suspend fun plain(): String =
    get(url(12) + "?$id").let {
      if (it.status.isSuccess()) it.bodyAsText()
      else awaitCancellation()
    }

  // raceN cancels the loser and doesn't return until it, including its finalizer, has stopped
  raceN({ retrying() }, { plain() })

  return get(url(12) + "?after=$id").bodyAsText()
}

suspend fun HttpClient.scenario13(url: (Int) -> String): String {
  val id = UUID.randomUUID().toString()

  // parMap with concurrency = 10 keeps at most 10 requests open, starting the next as soon as one completes
  (1..200).parMap(concurrency = 10) {
    get(url(13) + "?$id").bodyAsText()
  }

  return get(url(13) + "?result=$id").bodyAsText()
}

suspend fun HttpClient.scenario14(url: (Int) -> String): String {
  val id = UUID.randomUUID().toString()

  // requests the item with a 1 second timeout, and again after each timeout;
  // the timeout cancels the request, which closes its connection before the next attempt
  suspend fun item(item: Int): String =
    withTimeoutOrNull(1000) {
      get(url(14) + "?$id=$item").let {
        if (it.status.isSuccess()) it.bodyAsText()
        else throw Exception("invalid response")
      }
    } ?: item(item)

  // at most 10 items in flight; an item keeps its slot while it's retried
  (0 until 100).parMap(concurrency = 10) { item(it) }

  return get(url(14) + "?result=$id").bodyAsText()
}

suspend fun HttpClient.scenario15(url: (Int) -> String): String {
  val id = UUID.randomUUID().toString()

  // parMap is fail-fast: the first failure cancels the other requests, waits for them to stop, and rethrows
  Either.catch {
    (1..5).parMap {
      get(url(15) + "?$id").let {
        if (it.status.isSuccess()) it.bodyAsText()
        else throw Exception("request failed")
      }
    }
  } // expected: Left, one of the requests fails

  return get(url(15) + "?result=$id").bodyAsText()
}

fun HttpClient.scenarios() = listOf(
  ::scenario1,
  ::scenario2,
  ::scenario3,
  ::scenario4,
  ::scenario5,
  ::scenario6,
  ::scenario7,
  ::scenario8,
  ::scenario9,
  ::scenario10,
  ::scenario11,
  ::scenario12,
  ::scenario13,
  ::scenario14,
  ::scenario15,
)

suspend fun results(url: (Int) -> String) = resourceScope {
  client().scenarios().map { it(url) }
}

suspend fun result(scenario: Int, url: (Int) -> String) = resourceScope {
  client().scenarios()[scenario - 1](url)
}

// With no arguments, runs all scenarios against http://localhost:8080
// With a scenario number and a base URL, runs that scenario and prints its result
suspend fun main(args: Array<String>) {
  when (args.size) {
    0 -> {
      fun url(scenario: Int) = "http://localhost:8080/$scenario"
      println(results(::url))
    }
    2 -> {
      val scenario = args[0].toIntOrNull()?.takeIf { it in 1..15 }
      if (scenario == null) {
        System.err.println("Unknown scenario: ${args[0]}")
        exitProcess(2)
      }
      val baseUrl = args[1].trimEnd('/')
      fun url(scenario: Int) = "$baseUrl/$scenario"
      println(result(scenario, ::url))
    }
    else -> {
      System.err.println("usage: kotlin-arrow [<scenario 1-15> <base url>]")
      exitProcess(2)
    }
  }
  // exit even if leftover tasks or connections remain
  exitProcess(0)
}
