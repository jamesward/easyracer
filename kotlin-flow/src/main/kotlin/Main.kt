@file:OptIn(ExperimentalCoroutinesApi::class, FlowPreview::class)

import com.sun.management.OperatingSystemMXBean
import io.ktor.client.*
import io.ktor.client.engine.cio.*
import io.ktor.client.request.*
import io.ktor.client.statement.*
import io.ktor.http.*
import kotlinx.coroutines.ExperimentalCoroutinesApi
import kotlinx.coroutines.FlowPreview
import kotlinx.coroutines.NonCancellable
import kotlinx.coroutines.TimeoutCancellationException
import kotlinx.coroutines.flow.*
import kotlinx.coroutines.time.delay
import kotlinx.coroutines.withContext
import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.time.Duration
import java.util.*
import kotlin.random.Random
import kotlin.system.exitProcess
import kotlin.time.Duration.Companion.seconds

val client = HttpClient(CIO) {
    followRedirects = false
    engine {
        endpoint {
            maxConnectionsCount = 10_000
            maxConnectionsPerRoute = 10_000
        }
    }
}

fun HttpClient.getAsFlow(urlString: String): Flow<HttpResponse> =
    flow { emit(this@getAsFlow.get(urlString)) }

// Note: Intentionally, only url handling code is shared across scenarios
suspend fun scenario1(url: (Int) -> String): String {
    val req = client.getAsFlow(url(1)).map { it.bodyAsText() }

    return merge(req, req).first()
}

suspend fun scenario2(url: (Int) -> String): String {
    val req = client.getAsFlow(url(2)).catch {}.map { it.bodyAsText() }

    return merge(req, req).first()
}

suspend fun scenario3(url: (Int) -> String): String {
    val req = client.getAsFlow(url(3)).catch {}.map { it.bodyAsText() }

    return List(10_000) { req }
        // Uncomment the following on macOS
//        .mapIndexed { i, flow ->
//            { i }.asFlow().onEach { delay(Duration.ofMillis(it / 2L)) }.flatMapConcat { flow }
//        }
        .merge().first()
}

suspend fun scenario4(url: (Int) -> String): String {
    val req = client.getAsFlow(url(4)).map { it.bodyAsText() }

    return merge(req.timeout(1.seconds), req).first()
}

suspend fun scenario5(url: (Int) -> String): String {
    val req = client.getAsFlow(url(5)).filter { it.status.isSuccess() }.map { it.bodyAsText() }

    return merge(req, req).first()
}

suspend fun scenario6(url: (Int) -> String): String {
    val req = client.getAsFlow(url(6)).filter { it.status.isSuccess() }.map { it.bodyAsText() }

    return merge(req, req, req).first()
}

suspend fun scenario7(url: (Int) -> String): String {
    val req = client.getAsFlow(url(7)).filter { it.status.isSuccess() }.map { it.bodyAsText() }

    return merge(req.onStart { delay(Duration.ofSeconds(3)) }, req).first()
}

suspend fun scenario8(url: (Int) -> String): String {
    val open = client.getAsFlow(url(8) + "?open").filter { it.status.isSuccess() }.map { it.bodyAsText() }
    fun use(id: String) = client.getAsFlow(url(8) + "?use=$id")
    fun close(id: String) = client.getAsFlow(url(8) + "?close=$id")

    val reqRes = open.flatMapConcat { id ->
        use(id).flatMapConcat { result ->
            close(id)
                .filter { result.status.isSuccess() }
                .map { result.bodyAsText() }
        }
    }

    return merge(reqRes, reqRes).first()
}

suspend fun scenario9(url: (Int) -> String): String {
    val req = client.getAsFlow(url(9)).filter { it.status.isSuccess() }.map { it.bodyAsText() }

    return List(10) { req }.merge().reduce { l, r -> l + r }
}

suspend fun scenario10(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()

    val messageDigest = MessageDigest.getInstance("SHA-512")

    val blocking = flow { while (true) { emit(Unit) } }
        .runningFold(Random.nextBytes(512)) { bytes, _ ->
            messageDigest.digest(bytes)
        }
        .map { null }

    val blocker = merge(
        client.getAsFlow(url(10) + "?$id").map { it.bodyAsText() },
        blocking
    ).filterNotNull().take(1).map { null }

    fun reporter(): Flow<String> {
        val osBean = ManagementFactory.getPlatformMXBean(OperatingSystemMXBean::class.java)
        val load = osBean.processCpuLoad * osBean.availableProcessors
        return client.getAsFlow(url(10) + "?$id=$load").flatMapConcat {
            if (it.status.isSuccess()) {
                flow { emit(it.bodyAsText()) }
            } else if ((it.status.value >= 300) && (it.status.value < 400)) {
                delay(Duration.ofSeconds(1))
                reporter()
            } else {
                throw Exception(it.bodyAsText())
            }
        }
    }

    return merge(blocker, reporter()).filterNotNull().first()
}

suspend fun scenario11(url: (Int) -> String): String {
    val req = client.getAsFlow(url(11)).catch {}.map { it.bodyAsText() }

    return merge(merge(req, req), req).first()
}

suspend fun scenario12(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()

    class RetryAfter(val seconds: Long) : Exception()

    // retries after the Retry-After delay; when it stops for any reason, its cleanup makes the release request
    val retrying = flow { emit(client.get(url(12) + "?attempt=$id")) }
        .map { resp ->
            val retryAfter = resp.headers[HttpHeaders.RetryAfter]?.toLongOrNull()
            if (resp.status.isSuccess()) resp.bodyAsText()
            else if (resp.status == HttpStatusCode.ServiceUnavailable && retryAfter != null) throw RetryAfter(retryAfter)
            else throw Exception("invalid response")
        }
        .retryWhen { cause, _ ->
            if (cause is RetryAfter) {
                delay(Duration.ofSeconds(cause.seconds)) // cancelled when this racer loses
                true
            } else false
        }
        .onCompletion {
            // NonCancellable so the cleanup can still make a request after this racer was cancelled
            withContext(NonCancellable) {
                client.get(url(12) + "?release=$id").bodyAsText()
            }
        }

    val plain = flow { emit(client.get(url(12) + "?$id")) }.filter { it.status.isSuccess() }.map { it.bodyAsText() }

    // first() cancels the loser, and merge only completes once the loser, including its cleanup, has stopped
    merge(retrying, plain).first()

    return client.get(url(12) + "?after=$id").bodyAsText()
}

suspend fun scenario13(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()

    // at most 10 requests are open, and the next opens as soon as one completes
    (1..200).asFlow()
        .flatMapMerge(concurrency = 10) {
            flow { emit(client.get(url(13) + "?$id").bodyAsText()) }
        }
        .collect()

    return client.get(url(13) + "?result=$id").bodyAsText()
}

suspend fun scenario14(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()

    // at most 10 items are in flight; each request times out after 1 second and is retried
    (0 until 100).asFlow()
        .flatMapMerge(concurrency = 10) { item ->
            flow {
                val resp = client.get(url(14) + "?$id=$item")
                if (resp.status.isSuccess()) emit(resp.bodyAsText())
                else throw Exception("invalid response")
            }
                // the timeout cancels the request, which closes its connection before the retry
                .timeout(1.seconds)
                .retry { it is TimeoutCancellationException }
        }
        .collect()

    return client.get(url(14) + "?result=$id").bodyAsText()
}

suspend fun scenario15(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()

    val req = flow {
        val resp = client.get(url(15) + "?$id")
        if (resp.status.isSuccess()) emit(resp.bodyAsText())
        else error("request failed")
    }

    // a failed request fails the merge, which cancels the other requests and waits for them to stop
    List(5) { req }.merge()
        .catch { if (it !is IllegalStateException) throw it } // expected: one of the requests fails
        .collect()

    return client.get(url(15) + "?result=$id").bodyAsText()
}

val scenarios = listOf(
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

suspend fun results(url: (Int) -> String) = scenarios.map {
    it(url)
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
            val scenario = args[0].toIntOrNull()?.takeIf { it in 1..scenarios.size }
            if (scenario == null) {
                System.err.println("Unknown scenario: ${args[0]}")
                exitProcess(2)
            }
            val baseUrl = args[1].trimEnd('/')
            fun url(scenario: Int) = "$baseUrl/$scenario"
            println(scenarios[scenario - 1](::url))
        }
        else -> {
            System.err.println("usage: kotlin-flow [<scenario 1-15> <base url>]")
            exitProcess(2)
        }
    }
    client.close()
    // exit even if leftover requests are still running
    exitProcess(0)
}
