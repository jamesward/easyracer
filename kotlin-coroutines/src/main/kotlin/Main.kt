import com.sun.management.OperatingSystemMXBean
import io.ktor.client.*
import io.ktor.client.plugins.*
import io.ktor.client.request.*
import io.ktor.client.statement.*
import io.ktor.http.*
import kotlinx.coroutines.*
import kotlinx.coroutines.selects.select
import kotlinx.coroutines.sync.Semaphore
import kotlinx.coroutines.sync.withPermit
import kotlinx.coroutines.time.delay
import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.time.Duration
import java.time.Instant
import java.util.UUID
import kotlin.random.Random

val client = HttpClient {
    install(HttpTimeout)
    followRedirects = false
}

// Note: Intentionally, only url handling code is shared across scenarios
suspend fun scenario1(url: (Int) -> String): String = coroutineScope {
    try {
        select {
            async { client.get(url(1)) }.onAwait { it }
            async { client.get(url(1)) }.onAwait { it }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario2(url: (Int) -> String): String = coroutineScope {
    try {
        select {
            async {
                try {
                    client.get(url(2))
                } catch (_: Exception) {
                    awaitCancellation()
                }
            }.onAwait { it }
            async {
                try {
                    client.get(url(2))
                } catch (_: Exception) {
                    awaitCancellation()
                }
            }.onAwait { it }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario3(url: (Int) -> String): String = coroutineScope {
    try {
        select {
            List(10_000) {
                // On certain (macOS?) machines, creating 100+ concurrent connections at a time
                // results in connections being dropped due to "Connection reset by peer" error.
                //
                // If you are running on such a machine, uncomment the following line:
//                Thread.sleep(0, 500_000)
                async {
                    try {
                        client.get(url(3))
                    } catch (_: Exception) {
                        awaitCancellation()
                    }
                }.onAwait { it }
            }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario4(url: (Int) -> String): String = coroutineScope {
    try {
        select {
            async {
                try {
                    client.get(url(4)) {
                        timeout {
                            requestTimeoutMillis = 1000
                        }
                    }
                } catch (_: Exception) {
                    awaitCancellation()
                }
            }.onAwait { it }
            async { client.get(url(4)) }.onAwait { it }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario5(url: (Int) -> String): String = coroutineScope {
    suspend fun req(): HttpResponse =
        client.get(url(5)).let {
            if (it.status.isSuccess()) it
            else awaitCancellation()
        }
    try {
        select {
            async { req() }.onAwait { it }
            async { req() }.onAwait { it }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario6(url: (Int) -> String): String = coroutineScope {
    suspend fun req(): HttpResponse =
        client.get(url(6)).let {
            if (it.status.isSuccess()) it
            else awaitCancellation()
        }
    try {
        select {
            async { req() }.onAwait { it }
            async { req() }.onAwait { it }
            async { req() }.onAwait { it }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario7(url: (Int) -> String): String = coroutineScope {
    try {
        select {
            async { client.get(url(7)) }.onAwait { it }
            async {
                delay(Duration.ofSeconds(3))
                client.get(url(7))
            }.onAwait { it }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario8(url: (Int) -> String): String = coroutineScope {
    suspend fun req(): String {
        val id = client.get(url(8) + "?open").bodyAsText()
        return client.get(url(8) + "?use=$id").let {
            client.get(url(8) + "?close=$id").bodyAsText()

            if (it.status.isSuccess()) it.bodyAsText()
            else awaitCancellation()
        }
    }

    try {
        select {
            async { req() }.onAwait { it }
            async { req() }.onAwait { it }
        }
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario9(url: (Int) -> String): String = coroutineScope {
    val letters = List(10) {
        async {
            client.get(url(9)).let {
                if (it.status.isSuccess())
                    Instant.now() to it.bodyAsText()
                else null
            }
        }
    }.awaitAll()

    letters.filterNotNull().sortedBy { it.first }.joinToString("") { it.second }
}

suspend fun scenario10(url: (Int) -> String): String = coroutineScope {
    val id = UUID.randomUUID().toString()

    val messageDigest = MessageDigest.getInstance("SHA-512")

    suspend fun blocking() = coroutineScope {
        var result = Random.nextBytes(512)
        while (isActive) {
            result = messageDigest.digest(result)
        }
    }

    suspend fun blocker(): Unit = coroutineScope {
        try {
            select {
                async { client.get(url(10) + "?$id") }.onAwait { }
                async(Dispatchers.IO) { blocking() }.onAwait { }
            }
        } finally {
            coroutineContext.cancelChildren()
        }
    }

    suspend fun reporter(): String = coroutineScope {
        val osBean = ManagementFactory.getPlatformMXBean(OperatingSystemMXBean::class.java)
        val load = osBean.processCpuLoad * osBean.availableProcessors
        val resp = client.get(url(10) + "?$id=$load")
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

    launch { blocker() }
    reporter()
}

suspend fun scenario11(url: (Int) -> String): String = coroutineScope {
    suspend fun req(): HttpResponse =
        try {
            client.get(url(11))
        } catch (_: Exception) {
            awaitCancellation()
        }
    try {
        select {
            try {
                async {
                    try {
                        select {
                            async { req() }.onAwait { it }
                            async { req() }.onAwait { it }
                        }
                    } finally {
                        coroutineContext.cancelChildren()
                    }
                }.onAwait { it }
            } catch (_: Exception) {}
            async { req() }.onAwait { it }
        }.bodyAsText()
    } finally {
        coroutineContext.cancelChildren()
    }
}

suspend fun scenario12(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()

    // retries after the Retry-After delay; when it stops for any reason, its cleanup makes the release request
    suspend fun retrying(): String {
        try {
            while (true) {
                val resp = client.get(url(12) + "?attempt=$id")
                val retryAfter = resp.headers[HttpHeaders.RetryAfter]?.toLongOrNull()
                if (resp.status.isSuccess()) return resp.bodyAsText()
                else if (resp.status == HttpStatusCode.ServiceUnavailable && retryAfter != null)
                    delay(Duration.ofSeconds(retryAfter)) // cancelled when this racer loses
                else throw Exception("invalid response")
            }
        } finally {
            // NonCancellable so the cleanup can still make a request after this racer was cancelled
            withContext(NonCancellable) {
                client.get(url(12) + "?release=$id").bodyAsText()
            }
        }
    }

    suspend fun plain(): String =
        client.get(url(12) + "?$id").let {
            if (it.status.isSuccess()) it.bodyAsText()
            else awaitCancellation()
        }

    // coroutineScope doesn't return until the loser, including its cleanup, has stopped
    coroutineScope {
        try {
            select {
                async { retrying() }.onAwait { it }
                async { plain() }.onAwait { it }
            }
        } finally {
            coroutineContext.cancelChildren()
        }
    }

    return client.get(url(12) + "?after=$id").bodyAsText()
}

suspend fun scenario13(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()
    val permits = Semaphore(10)

    // each request waits for a permit, so at most 10 are open, and the next opens as soon as one completes
    coroutineScope {
        repeat(200) {
            launch {
                permits.withPermit {
                    client.get(url(13) + "?$id").bodyAsText()
                }
            }
        }
    }

    return client.get(url(13) + "?result=$id").bodyAsText()
}

suspend fun scenario14(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()
    val permits = Semaphore(10)

    coroutineScope {
        for (item in 0 until 100) {
            launch {
                while (true) {
                    // the timeout cancels the request, which closes its connection before the permit is released
                    val body = permits.withPermit {
                        withTimeoutOrNull(1000) {
                            client.get(url(14) + "?$id=$item").let {
                                if (it.status.isSuccess()) it.bodyAsText()
                                else throw Exception("invalid response")
                            }
                        }
                    }
                    if (body != null) break
                    // timed out: request the item again
                }
            }
        }
    }

    return client.get(url(14) + "?result=$id").bodyAsText()
}

suspend fun scenario15(url: (Int) -> String): String {
    val id = UUID.randomUUID().toString()

    // a failed request fails the coroutineScope, which cancels the other requests and waits for them to stop
    try {
        coroutineScope {
            List(5) {
                async {
                    client.get(url(15) + "?$id").let {
                        if (it.status.isSuccess()) it.bodyAsText()
                        else error("request failed")
                    }
                }
            }.awaitAll()
        }
    } catch (_: IllegalStateException) {
        // expected: one of the requests fails
    }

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
    coroutineScope {
        async { it(url) }
    }
}.awaitAll()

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
                kotlin.system.exitProcess(2)
            }
            val baseUrl = args[1].trimEnd('/')
            fun url(scenario: Int) = "$baseUrl/$scenario"
            println(scenarios[scenario - 1](::url))
        }
        else -> {
            System.err.println("usage: kotlin-coroutines [<scenario 1-15> <base url>]")
            kotlin.system.exitProcess(2)
        }
    }
    client.close()
}
