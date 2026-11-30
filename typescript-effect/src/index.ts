import {program, scenarios} from "./lib.js"
import {Console, Effect, Runtime} from "effect"
import {NodeHttpClient, NodeRuntime} from "@effect/platform-node"

// With no arguments, runs all scenarios against http://localhost:8080
// With a scenario number and a base URL, runs that scenario and prints its result
const main = Effect.gen(function*() {
    const args = process.argv.slice(2)
    if (args.length === 0) {
        yield* Console.log(yield* program("http://localhost:8080"))
    } else if (args.length === 2 && /^\d+$/.test(args[0]) && Number(args[0]) >= 1 && Number(args[0]) <= scenarios.length) {
        const scenario = scenarios[Number(args[0]) - 1]
        const result = yield* scenario(args[1]).pipe(Effect.provide(NodeHttpClient.layerNodeHttp))
        yield* Console.log(result)
    } else {
        return yield* Effect.fail(new Error(`usage: easyracer [<scenario 1-${scenarios.length}> <base url>]`))
    }
})

// exit when done, even if sockets or timers from losing racers are still open
NodeRuntime.runMain(main, {teardown: (exit) => Runtime.defaultTeardown(exit, (code) => process.exit(code))})
