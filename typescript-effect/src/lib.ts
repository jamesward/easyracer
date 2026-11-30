import {Array, Cause, Duration, Effect, Queue, Random} from "effect"
import {HttpClient, HttpClientResponse} from "effect/http"
import {NodeHttpClient} from "@effect/platform-node"
import {Worker} from "node:worker_threads"


function scenarioUrl(baseUrl: string, scenario: number, query?: string): string {
    const url = `${baseUrl.replace(/\/+$/, "")}/${scenario}`
    return query === undefined ? url : `${url}?${query}`
}

export type Scenario = (baseUrl: string) => Effect.Effect<string, unknown, HttpClient.HttpClient>

export function scenario1(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 1))
        return yield* resp.text
    })

    return Effect.race(req, req)
}

export function scenario2(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 2))
        return yield* resp.text
    })

    return Effect.race(req, req)
}

export function scenario3(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 3))
        return yield* resp.text
    })

    return Effect.raceAll(Array.replicate(req, 10000))
}

export function scenario4(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 4))
        return yield* resp.text
    })

    return Effect.race(req, req.pipe(Effect.timeout("1 second")))
}

export function scenario5(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 5))
        const valid = yield* HttpClientResponse.filterStatusOk(resp)
        return yield* valid.text
    })

    return Effect.race(req, req)
}

export function scenario6(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 6))
        const valid = yield* HttpClientResponse.filterStatusOk(resp)
        return yield* valid.text
    })

    return Effect.raceAll([req, req, req])
}

export function scenario7(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 7))
        return yield* resp.text
    })

    return Effect.race(req, req.pipe(Effect.delay("3 seconds")))
}

export function scenario8(baseUrl: string) {
    const open = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 8, "open"))
        const valid = yield* HttpClientResponse.filterStatusOk(resp)
        return yield* valid.text
    })
    const use = (id: string) => Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 8, `use=${id}`))
        const valid = yield* HttpClientResponse.filterStatusOk(resp)
        return yield* valid.text
    })
    const close = (id: string) => Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 8, `close=${id}`))
        const valid = yield* HttpClientResponse.filterStatusOk(resp)
        return yield* valid.text
    }).pipe(Effect.orDie)

    const reqRes = Effect.acquireUseRelease(open, use, close)

    return Effect.race(reqRes, reqRes)
}

export function scenario9(baseUrl: string) {
    return Effect.gen(function*() {
        const responses = yield* Queue.unbounded<string>()
        const req = Effect.gen(function*() {
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 9))
            const valid = yield* HttpClientResponse.filterStatusOk(resp)
            yield* Queue.offer(responses, yield* valid.text)
        }).pipe(Effect.ignore)

        yield* Effect.all(Array.replicate(req, 10), {concurrency: "unbounded", discard: true})
        return (yield* Queue.clear(responses)).join("")
    })
}

export function scenario10(baseUrl: string) {
    const cpuLoad = (previousUsage: NodeJS.CpuUsage, previousTime: bigint): [number, NodeJS.CpuUsage, bigint] => {
        const usage = process.cpuUsage(previousUsage)
        const now = process.hrtime.bigint()
        const elapsedMicros = Number((now - previousTime) / BigInt(1000))
        const usedMicros = usage.user + usage.system
        const load = elapsedMicros === 0 ? 0 : Math.min(1, Math.max(0, usedMicros / elapsedMicros))
        return [load, process.cpuUsage(), now]
    }

    const busyWorker = Effect.acquireRelease(
        Effect.try(() => new Worker(`
            const crypto = require("node:crypto");
            let seed = crypto.randomBytes(512);
            while (true) {
                seed = crypto.createHash("sha512").update(seed).digest();
            }
        `, {eval: true})),
        (worker) => Effect.promise(() => worker.terminate())
    )

    const blocker = (id: string) =>
        Effect.scoped(Effect.gen(function*() {
            yield* busyWorker
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 10, id))
            return yield* resp.text
        }))

    const report = (id: string, previousUsage: NodeJS.CpuUsage, previousTime: bigint): Effect.Effect<string, unknown, HttpClient.HttpClient> =>
        Effect.gen(function*() {
            const [load, usage, time] = cpuLoad(previousUsage, previousTime)
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 10, `${id}=${load}`))
            if (resp.status >= 200 && resp.status < 300) {
                return yield* resp.text
            }
            if (resp.status >= 300 && resp.status < 400) {
                return yield* report(id, usage, time).pipe(Effect.delay("1 second"))
            }
            return yield* Effect.fail(new Error(yield* resp.text))
        })

    return Effect.scoped(Effect.gen(function*() {
        const id = (yield* Random.nextIntBetween(0, Number.MAX_SAFE_INTEGER)).toString(36)
        yield* Effect.forkScoped(blocker(id))
        return yield* report(id, process.cpuUsage(), process.hrtime.bigint())
    }))
}

export function scenario11(baseUrl: string) {
    const req = Effect.gen(function*() {
        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 11))
        return yield* resp.text
    })

    return Effect.race(Effect.race(req, req), req)
}

export function scenario12(baseUrl: string) {
    return Effect.gen(function*() {
        const id = (yield* Random.nextIntBetween(0, Number.MAX_SAFE_INTEGER)).toString(36)

        // retries after each 503's Retry-After delay; the sleep is interrupted when this racer loses
        const attempt = Effect.gen(function*() {
            while (true) {
                const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 12, `attempt=${id}`))
                const retryAfter = resp.headers["retry-after"]
                if (resp.status === 200) {
                    return yield* resp.text
                } else if (resp.status === 503 && retryAfter !== undefined) {
                    yield* Effect.sleep(Duration.seconds(Number(retryAfter)))
                } else {
                    return yield* Effect.fail(new Error("invalid response"))
                }
            }
        })

        // when racer 1 stops for any reason, including interruption, its finalizer releases and waits for the response
        const release = Effect.gen(function*() {
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 12, `release=${id}`))
            yield* resp.text
        }).pipe(Effect.ignore)
        const racer1 = attempt.pipe(Effect.ensuring(release))

        const racer2 = Effect.gen(function*() {
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 12, id))
            const valid = yield* HttpClientResponse.filterStatusOk(resp)
            return yield* valid.text
        })

        // the race only finishes once the loser has been interrupted and its finalizer has run
        yield* Effect.race(racer1, racer2)

        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 12, `after=${id}`))
        return yield* resp.text
    })
}

export function scenario13(baseUrl: string) {
    return Effect.gen(function*() {
        const id = (yield* Random.nextIntBetween(0, Number.MAX_SAFE_INTEGER)).toString(36)
        const req = Effect.gen(function*() {
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 13, id))
            const valid = yield* HttpClientResponse.filterStatusOk(resp)
            return yield* valid.text
        })

        // at most 10 requests run at once, and the next starts as soon as one completes
        yield* Effect.forEach(Array.range(1, 200), () => req, {concurrency: 10, discard: true})

        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 13, `result=${id}`))
        return yield* resp.text
    })
}

export function scenario14(baseUrl: string) {
    return Effect.gen(function*() {
        const id = (yield* Random.nextIntBetween(0, Number.MAX_SAFE_INTEGER)).toString(36)
        const req = (item: number) => Effect.gen(function*() {
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 14, `${id}=${item}`))
            const valid = yield* HttpClientResponse.filterStatusOk(resp)
            return yield* valid.text
        })

        // the timeout interrupts the request, which aborts it and closes its connection, then the item is requested again;
        // retrying inside the forEach worker keeps the attempt within the limit of 10
        const reqWithRetry = (item: number) => req(item).pipe(
            Effect.timeout("1 second"),
            Effect.retry({while: Cause.isTimeoutError})
        )

        yield* Effect.forEach(Array.range(0, 99), reqWithRetry, {concurrency: 10, discard: true})

        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 14, `result=${id}`))
        return yield* resp.text
    })
}

export function scenario15(baseUrl: string) {
    return Effect.gen(function*() {
        const id = (yield* Random.nextIntBetween(0, Number.MAX_SAFE_INTEGER)).toString(36)
        const req = Effect.gen(function*() {
            const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 15, id))
            const valid = yield* HttpClientResponse.filterStatusOk(resp)
            return yield* valid.text
        })

        // the first failure interrupts the other requests, and Effect.all waits for them to stop before failing;
        // the failure is expected, so it's ignored
        yield* Effect.all(Array.replicate(req, 5), {concurrency: "unbounded"}).pipe(Effect.ignore)

        const resp = yield* HttpClient.get(scenarioUrl(baseUrl, 15, `result=${id}`))
        return yield* resp.text
    })
}

export const scenarios = [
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
] satisfies ReadonlyArray<Scenario>

export function program(baseUrl: string) {
    return Effect.forEach(scenarios, (scenario) => scenario(baseUrl)).pipe(
        Effect.provide(NodeHttpClient.layerNodeHttp)
    )
}
