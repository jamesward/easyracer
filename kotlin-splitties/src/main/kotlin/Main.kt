@file:OptIn(ExperimentalSplittiesApi::class)

import com.sun.management.OperatingSystemMXBean
import io.ktor.client.*
import io.ktor.client.plugins.*
import io.ktor.client.request.*
import io.ktor.client.statement.*
import io.ktor.http.*
import kotlinx.coroutines.*
import kotlinx.coroutines.sync.Semaphore
import kotlinx.coroutines.sync.withPermit
import kotlinx.coroutines.time.delay
import splitties.coroutines.launchRacer
import splitties.coroutines.race
import splitties.coroutines.raceOf
import splitties.coroutines.repeatWhileActive
import splitties.experimental.ExperimentalSplittiesApi
import java.lang.management.ManagementFactory
import java.security.MessageDigest
import java.time.Duration
import java.time.Instant
import java.util.*
import kotlin.random.Random


val client = HttpClient {
    install(HttpTimeout)
    followRedirects = false
}


suspend fun scenario1(url: (Int) -> String) =
    raceOf({
        client.get(url(1))
    }, {
        client.get(url(1))
    }).bodyAsText()


suspend fun scenario2(url: (Int) -> String) =
    raceOf({
        try {
            client.get(url(2))
        } catch (e: Exception) {
            awaitCancellation()
        }
    }, {
        try {
            client.get(url(2))
        } catch (e: Exception) {
            awaitCancellation()
        }
    }).bodyAsText()


suspend fun scenario3(url: (Int) -> String) = coroutineScope {
    race {
        repeat(10_000) {
            launchRacer {
                try {
                    client.get(url(3))
                } catch (e: Exception) {
                    awaitCancellation()
                }
            }
        }
    }.bodyAsText()
}


suspend fun scenario4(url: (Int) -> String) =
    raceOf({
        // todo: withTimeout(Duration.ofSeconds(1)) {
        try {
            client.get(url(4)) {
                timeout {
                    requestTimeoutMillis = 1000
                }
            }.bodyAsText()
        } catch (e: Exception) {
            awaitCancellation()
        }
    }, {
        client.get(url(4)).bodyAsText()
    })


suspend fun scenario5(url: (Int) -> String): String {
    suspend fun req(): String {
        try {
            val resp = client.get(url(5))
            require(resp.status.isSuccess())
            return resp.bodyAsText()
        } catch (e: IllegalArgumentException) {
            awaitCancellation()
        }
    }

    return raceOf({
        req()
    }, {
        req()
    })
}


suspend fun scenario6(url: (Int) -> String): String {
    suspend fun req(): String {
        try {
            val resp = client.get(url(6))
            require(resp.status.isSuccess())
            return resp.bodyAsText()
        } catch (e: IllegalArgumentException) {
            awaitCancellation()
        }
    }

    return raceOf({
        req()
    }, {
        req()
    }, {
        req()
    })
}


suspend fun scenario7(url: (Int) -> String) =
    raceOf({
        client.get(url(7))
    }, {
        delay(Duration.ofSeconds(3))
        client.get(url(7))
    }).bodyAsText()


suspend fun scenario8(url: (Int) -> String): String {
    suspend fun req(): String {
        val id = client.get(url(8) + "?open").bodyAsText()
        try {
            val resp = client.get(url(8) + "?use=$id")
            require(resp.status.isSuccess())
            return resp.bodyAsText()
        } finally {
            client.get(url(8) + "?close=$id").bodyAsText()
        }
    }

    return raceOf({
        try {
            req()
        } catch (e: Exception) {
            awaitCancellation()
        }
    }, {
        try {
            req()
        } catch (e: Exception) {
            awaitCancellation()
        }
    })
}

suspend fun scenario9(url: (Int) -> String): String {
    suspend fun req(): Pair<Instant, String>? {
        val resp = client.get(url(9))
        return if (resp.status.isSuccess()) {
            Instant.now() to resp.bodyAsText()
        } else {
            null
        }
    }

    return coroutineScope {
        val letters = List(10) {
            async {
                req()
            }
        }.awaitAll()

        letters.filterNotNull().sortedBy { it.first }.joinToString("") { it.second }
    }
}


suspend fun scenario10(url: (Int) -> String): String = coroutineScope {
    val id = UUID.randomUUID().toString()

    val messageDigest = MessageDigest.getInstance("SHA-512")

    suspend fun blocking() {
        var result = Random.nextBytes(512)
        repeatWhileActive {
            result = messageDigest.digest(result)
        }
    }

    suspend fun blocker(): Unit = raceOf({
        client.get(url(10) + "?$id").bodyAsText()
    }, {
        async(Dispatchers.IO) { blocking() }.await()
    })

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


suspend fun scenario11(url: (Int) -> String) =
    raceOf({
        try {
            client.get(url(11))
        } catch (e: Exception) {
            awaitCancellation()
        }
    }, {
        raceOf(
            {
                try {
                    client.get(url(11))
                } catch (e: Exception) {
                    awaitCancellation()
                }
            }, {
                try {
                    client.get(url(11))
                } catch (e: Exception) {
                    awaitCancellation()
                }
            })
    }).bodyAsText()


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

    // raceOf cancels the loser and waits for it, including its cleanup, to complete
    raceOf({
        retrying()
    }, {
        val resp = client.get(url(12) + "?$id")
        if (resp.status.isSuccess()) resp.bodyAsText()
        else awaitCancellation()
    })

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
        repeat(100) { item ->
            launch {
                do {
                    // the timeout cancels the request, which closes its connection before the permit is released
                    val body = permits.withPermit {
                        withTimeoutOrNull(1000) {
                            val resp = client.get(url(14) + "?$id=$item")
                            require(resp.status.isSuccess())
                            resp.bodyAsText()
                        }
                    }
                } while (body == null) // timed out: request the item again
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
                    val resp = client.get(url(15) + "?$id")
                    require(resp.status.isSuccess())
                    resp.bodyAsText()
                }
            }.awaitAll()
        }
    } catch (e: IllegalArgumentException) {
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
            System.err.println("usage: kotlin-splitties [<scenario 1-15> <base url>]")
            kotlin.system.exitProcess(2)
        }
    }
    client.close()
    // exit even if leftover connections or threads remain
    kotlin.system.exitProcess(0)
}
