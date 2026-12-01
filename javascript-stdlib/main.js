import http from "node:http"
import os from "node:os"
import {randomUUID} from "node:crypto"
import {setTimeout as sleep} from "node:timers/promises"
import {Worker} from "node:worker_threads"

// Each scenario gets the http.Agent created by the entry point and its scenario's URL (e.g. http://localhost:8080/4).
// Request code is intentionally not shared across scenarios: each scenario defines everything it uses.
// Cancelling a request aborts its signal, which destroys the request and closes its connection.

async function scenario1(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        const res = await get(url, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    const controller = new AbortController()
    const racers = [req(controller.signal), req(controller.signal)]
    try {
        // the first racer that succeeds wins
        return await Promise.any(racers)
    } finally {
        // cancel the loser and wait until it has stopped
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario2(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        try {
            const res = await get(url, signal)
            if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
            return res.body
        } catch (e) {
            // the connection error is a loser
            console.error(`loser: ${e}`)
            throw e
        }
    }

    const controller = new AbortController()
    const racers = [req(controller.signal), req(controller.signal)]
    try {
        return await Promise.any(racers)
    } finally {
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario3(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        const res = await get(url, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    const controller = new AbortController()
    const racers = Array.from({length: 10_000}, () => req(controller.signal))
    try {
        return await Promise.any(racers)
    } finally {
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario4(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        const res = await get(url, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    async function reqWithTimeout(signal) {
        // the timeout cancels the request, which makes this racer a loser
        return await req(AbortSignal.any([signal, AbortSignal.timeout(1000)]))
    }

    const controller = new AbortController()
    const racers = [reqWithTimeout(controller.signal), req(controller.signal)]
    try {
        return await Promise.any(racers)
    } finally {
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario5(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        const res = await get(url, signal)
        // a non-200 response is a loser
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    const controller = new AbortController()
    const racers = [req(controller.signal), req(controller.signal)]
    try {
        return await Promise.any(racers)
    } finally {
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario6(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        const res = await get(url, signal)
        // a non-200 response is a loser
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    const controller = new AbortController()
    const racers = [req(controller.signal), req(controller.signal), req(controller.signal)]
    try {
        return await Promise.any(racers)
    } finally {
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario7(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        const res = await get(url, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    async function hedge(signal) {
        // the wait is cancelled too if the first request wins before it's over
        await sleep(3000, undefined, {signal})
        return await req(signal)
    }

    const controller = new AbortController()
    const racers = [req(controller.signal), hedge(controller.signal)]
    try {
        return await Promise.any(racers)
    } finally {
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario8(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(query, signal) {
        const res = await get(`${url}?${query}`, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    async function useResource(signal) {
        const id = await req("open", signal)
        try {
            // a non-200 use response is a loser
            return await req(`use=${id}`, signal)
        } finally {
            // the resource is closed whether the use won, lost or was cancelled, so the close isn't cancelled
            await req(`close=${id}`)
        }
    }

    const controller = new AbortController()
    const racers = [useResource(controller.signal), useResource(controller.signal)]
    try {
        return await Promise.any(racers)
    } finally {
        controller.abort()
        await Promise.allSettled(racers)
    }
}

async function scenario9(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    const parts = []

    async function req(signal) {
        const res = await get(url, signal)
        if (res.status !== 200) {
            // non-200 responses are discarded
            console.error(`discarded: ${res.status}`)
            return
        }
        // the parts are assembled in the order they responded
        parts.push(res.body)
    }

    const controller = new AbortController()
    const reqs = Array.from({length: 10}, () => req(controller.signal))
    try {
        await Promise.all(reqs)
    } finally {
        controller.abort()
        await Promise.allSettled(reqs)
    }
    return parts.join("")
}

async function scenario10(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    const id = randomUUID()
    // the cores this process may run on
    const cores = os.availableParallelism()

    // runs in a worker thread, one per core, until the worker is terminated
    const busyCode = `
        const {createHash} = require("node:crypto")
        let digest = Buffer.alloc(64)
        for (;;) digest = createHash("sha512").update(digest).digest()
    `

    async function blocker(signal) {
        const workers = Array.from({length: cores}, () => new Worker(busyCode, {eval: true}))
        try {
            // the workers are busy while the connection is open
            const res = await get(`${url}?${id}`, signal)
            if (res.status < 200 || res.status >= 300) throw new Error(`invalid response: ${res.status}`)
        } finally {
            // stop the workers when the connection closes, or when the blocker is cancelled
            await Promise.all(workers.map((worker) => worker.terminate()))
        }
    }

    async function reporter(signal) {
        let lastCpu = process.cpuUsage()
        let lastWall = process.hrtime.bigint()
        for (;;) {
            await sleep(1000, undefined, {signal})
            // CPU time of all of this process's threads, including the workers
            const cpu = process.cpuUsage(lastCpu)
            const wall = process.hrtime.bigint()
            const cpuSeconds = (cpu.user + cpu.system) / 1e6
            const wallSeconds = Number(wall - lastWall) / 1e9
            const load = Math.min(Math.max(cpuSeconds / (wallSeconds * cores), 0), 1)
            lastCpu = process.cpuUsage()
            lastWall = wall
            const res = await get(`${url}?${id}=${load}`, signal)
            console.error(`load ${load.toFixed(3)}: ${res.status}`)
            if (res.status >= 200 && res.status < 300) {
                return res.body
            } else if (res.status < 300 || res.status >= 400) {
                throw new Error(`invalid response: ${res.status} ${res.body}`)
            }
        }
    }

    const controller = new AbortController()
    const blocking = blocker(controller.signal)
    const reporting = reporter(controller.signal)
    try {
        return await reporting
    } finally {
        controller.abort()
        await Promise.allSettled([blocking, reporting])
    }
}

async function scenario11(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    async function req(signal) {
        const res = await get(url, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    // returns the first racer that succeeds, and fails if all of them fail; cancelling the race cancels its racers
    async function race(signal, ...racers) {
        const controller = new AbortController()
        const racerSignal = AbortSignal.any([signal, controller.signal])
        const running = racers.map((racer) => racer(racerSignal))
        try {
            return await Promise.any(running)
        } finally {
            controller.abort()
            await Promise.allSettled(running)
        }
    }

    const controller = new AbortController()
    return await race(controller.signal, req, (signal) => race(signal, req, req))
}

async function scenario12(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, headers: res.headers, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    const id = randomUUID()

    async function retryingRacer(signal) {
        try {
            for (;;) {
                const res = await get(`${url}?attempt=${id}`, signal)
                if (res.status === 200) {
                    return res.body
                } else if (res.status === 503 && res.headers["retry-after"] !== undefined) {
                    // being cancelled while waiting stops the retry
                    await sleep(Number(res.headers["retry-after"]) * 1000, undefined, {signal})
                } else {
                    throw new Error(`invalid response: ${res.status}`)
                }
            }
        } finally {
            // this racer hasn't stopped until the release response arrives, so the release isn't cancelled
            const res = await get(`${url}?release=${id}`)
            if (res.status < 200 || res.status >= 300) console.error(`release failed: ${res.status}`)
        }
    }

    async function plainRacer(signal) {
        const res = await get(`${url}?${id}`, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    const controller = new AbortController()
    const racers = [retryingRacer(controller.signal), plainRacer(controller.signal)]
    try {
        await Promise.any(racers)
    } finally {
        // cancel the loser, and wait until its cleanup is done
        controller.abort()
        await Promise.allSettled(racers)
    }

    const res = await get(`${url}?after=${id}`)
    if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
    return res.body
}

async function scenario13(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    const id = randomUUID()
    let started = 0

    // 10 workers, each of which opens the next request as soon as its previous one completes
    async function worker(signal) {
        while (started < 200) {
            started++
            const res = await get(`${url}?${id}`, signal)
            if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        }
    }

    const controller = new AbortController()
    const workers = Array.from({length: 10}, () => worker(controller.signal))
    try {
        await Promise.all(workers)
    } finally {
        // if one fails, cancel the others and wait until they've stopped
        controller.abort()
        await Promise.allSettled(workers)
    }

    const res = await get(`${url}?result=${id}`)
    if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
    return res.body
}

async function scenario14(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    const id = randomUUID()
    let nextItem = 0

    // requests one item until it has a 200 response; the timeout cancels the request, which closes its connection
    async function requestItem(item, signal) {
        for (;;) {
            const timeout = AbortSignal.timeout(1000)
            try {
                const res = await get(`${url}?${id}=${item}`, AbortSignal.any([signal, timeout]))
                if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
                return
            } catch (e) {
                if (!timeout.aborted || signal.aborted) throw e
                console.error(`item ${item} timed out, retrying`)
            }
        }
    }

    // 10 workers, each of which requests the next item as soon as its previous one is done
    async function worker(signal) {
        while (nextItem < 100) {
            await requestItem(nextItem++, signal)
        }
    }

    const controller = new AbortController()
    const workers = Array.from({length: 10}, () => worker(controller.signal))
    try {
        await Promise.all(workers)
    } finally {
        controller.abort()
        await Promise.allSettled(workers)
    }

    const res = await get(`${url}?result=${id}`)
    if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
    return res.body
}

async function scenario15(agent, url) {
    function get(url, signal) {
        return new Promise((resolve, reject) => {
            const req = http.get(url, {agent, signal}, (res) => {
                let body = ""
                res.setEncoding("utf8")
                res.on("data", (chunk) => body += chunk)
                res.on("end", () => resolve({status: res.statusCode, body}))
                res.on("error", reject)
                res.on("close", () => res.complete || reject(new Error("response aborted")))
            })
            req.on("error", reject)
        })
    }

    const id = randomUUID()

    async function req(signal) {
        const res = await get(`${url}?${id}`, signal)
        if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
        return res.body
    }

    const controller = new AbortController()
    const reqs = Array.from({length: 5}, () => req(controller.signal))
    try {
        // all 5 need to succeed, so the first failure ends the group
        await Promise.all(reqs)
    } catch (e) {
        console.error(`failed: ${e}`)
    } finally {
        // cancel the others, and wait until they've stopped
        controller.abort()
        await Promise.allSettled(reqs)
    }

    const res = await get(`${url}?result=${id}`)
    if (res.status !== 200) throw new Error(`invalid response: ${res.status}`)
    return res.body
}

const scenarios = [
    scenario1, scenario2, scenario3, scenario4, scenario5,
    scenario6, scenario7, scenario8, scenario9, scenario10,
    scenario11, scenario12, scenario13, scenario14, scenario15,
]

// a new connection for every request, and no limit on open connections (scenario 3 opens 10,000)
function agent() {
    return new http.Agent({keepAlive: false, maxSockets: Infinity})
}

const args = process.argv.slice(2)
if (args.length === 0) {
    // runs all scenarios against http://localhost:8080
    for (const [i, scenario] of scenarios.entries()) {
        console.log(`scenario${i + 1}: ${await scenario(agent(), `http://localhost:8080/${i + 1}`)}`)
    }
    process.exit(0)
} else if (args.length === 2 && /^\d+$/.test(args[0]) && args[0] >= 1 && args[0] <= scenarios.length) {
    // runs one scenario, prints its result, and exits even if some of its connections or workers are still around
    const num = Number(args[0])
    try {
        const result = await scenarios[num - 1](agent(), `${args[1].replace(/\/+$/, "")}/${num}`)
        process.stdout.write(`${result}\n`)
        process.exit(0)
    } catch (e) {
        console.error(e)
        process.exit(1)
    }
} else {
    console.error(`usage: node main.js [<scenario 1-${scenarios.length}> <base url>]`)
    process.exit(2)
}
