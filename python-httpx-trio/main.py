import os
import ssl
import sys
import time
import uuid
from functools import partial
from typing import Any, Awaitable, Callable

import httpx
import psutil
import trio


# Each scenario is a standalone example: the code it needs, including its race, is inside its function and isn't
# shared with the other scenarios. The entry point creates the HTTP client and passes it in.


async def scenario1(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # the first racer to succeed cancels the nursery, which cancels the others, and the nursery exits once they've
    # all stopped
    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(req, req)


async def scenario2(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # a racer whose connection fails raises, which makes it a loser
    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(req, req)


async def scenario3(client: httpx.AsyncClient, url: str) -> str:
    # httpx's connection pool does work proportional to its number of queued requests for each request, which is too
    # slow for 10,000 of them, so each request has its own client and its own pool, configured like the shared client
    ssl_context = ssl.create_default_context()

    async def req() -> str:
        async with httpx.AsyncClient(timeout=None, verify=ssl_context) as own_client:
            response = await own_client.get(url)
            if response.status_code != 200:
                raise Exception(f"status {response.status_code}")
            return response.text

    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(*[req for _ in range(10_000)])


async def scenario4(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # the timeout cancels the request, and its TooSlowError makes the racer a loser
    async def req_with_timeout() -> str:
        with trio.fail_after(1):
            return await req()

    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(req_with_timeout, req)


async def scenario5(client: httpx.AsyncClient, url: str) -> str:
    # a non-200 response raises, which makes the racer a loser
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(req, req)


async def scenario6(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(req, req, req)


async def scenario7(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    async def hedge() -> str:
        await trio.sleep(3)
        return await req()

    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(req, hedge)


async def scenario8(client: httpx.AsyncClient, url: str) -> str:
    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # the resource is closed however the use ends; the close is shielded so that it's still made when the racer is
    # cancelled
    async def use_resource() -> str:
        resource_id = await req("open")
        try:
            return await req(f"use={resource_id}")
        finally:
            with trio.CancelScope(shield=True):
                await req(f"close={resource_id}")

    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(use_resource, use_resource)


async def scenario9(client: httpx.AsyncClient, url: str) -> str:
    parts: list[str] = []

    # each 200 response's body is added when it arrives, so the parts are in the order they responded
    async def req() -> None:
        response = await client.get(url)
        if response.status_code == 200:
            parts.append(response.text)
        else:
            print(f"discarded status {response.status_code}", file=sys.stderr)

    async with trio.open_nursery() as nursery:
        for _ in range(10):
            nursery.start_soon(req)

    return "".join(parts)


async def scenario10(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()
    # the GIL keeps threads from using more than one core, so the work runs in one process per usable core
    cores = os.process_cpu_count() if hasattr(os, "process_cpu_count") else len(os.sched_getaffinity(0))
    this_process = psutil.Process()
    # repeated SHA-256 calculations, until the process is terminated
    hash_forever = "import hashlib, os\ndigest = os.urandom(64)\nwhile True:\n    digest = hashlib.sha256(digest).digest()"

    # CPU time used so far by this process and its child processes, including the ones that have exited
    def cpu_seconds() -> float:
        # child processes that have exited and been waited for count in this process's children_user and children_system
        times = this_process.cpu_times()
        total = times.user + times.system + times.children_user + times.children_system
        for process in this_process.children(recursive=True):
            try:
                times = process.cpu_times()
                total += times.user + times.system
            except psutil.NoSuchProcess:
                pass
        return total

    # cancelling trio.run_process terminates its process and waits for it to exit
    async def keep_cores_busy() -> None:
        async with trio.open_nursery() as nursery:
            for _ in range(cores):
                nursery.start_soon(partial(trio.run_process, [sys.executable, "-c", hash_forever]))

    # Part 1: the work runs while the request's connection is open, and is cancelled when it closes
    async def busy_while_open() -> None:
        async with trio.open_nursery() as nursery:
            nursery.start_soon(keep_cores_busy)
            try:
                response = await client.get(f"{url}?{request_id}")
                print(f"blocking request ended with status {response.status_code}", file=sys.stderr)
            except httpx.HTTPError as e:
                print(f"blocking request ended: {e!r}", file=sys.stderr)
            nursery.cancel_scope.cancel()

    # Part 2: every second, reports the load since the previous report, until the server accepts it
    async def report_load() -> str:
        last_cpu, last_time = cpu_seconds(), time.monotonic()
        while True:
            await trio.sleep(1)
            cpu, now = cpu_seconds(), time.monotonic()
            load = min(1.0, (cpu - last_cpu) / ((now - last_time) * cores))
            last_cpu, last_time = cpu, now
            response = await client.get(f"{url}?{request_id}={load:.3f}")
            print(f"load {load:.3f}: status {response.status_code}", file=sys.stderr)
            if 200 <= response.status_code < 300:
                return response.text
            elif not 300 <= response.status_code < 400:
                raise Exception(f"load {load:.3f}: status {response.status_code}: {response.text}")

    async with trio.open_nursery() as nursery:
        nursery.start_soon(busy_while_open)
        result = await report_load()
        nursery.cancel_scope.cancel()
    return result


async def scenario11(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # when every racer fails, the race raises, so an inner race that fails is a loser of the outer race
    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    return await race(req, partial(race, req, req))


async def scenario12(client: httpx.AsyncClient, url: str) -> str:
    racer_id = uuid.uuid4()

    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # retries after the Retry-After delay; cancelling it while it sleeps stops it before the next attempt, and its
    # cleanup makes the release request, shielded from the cancellation, so it has stopped only once the release
    # response has arrived
    async def retrying_racer() -> str:
        try:
            while True:
                response = await client.get(f"{url}?attempt={racer_id}")
                if response.status_code == 200:
                    return response.text
                elif response.status_code == 503 and "Retry-After" in response.headers:
                    await trio.sleep(float(response.headers["Retry-After"]))
                else:
                    raise Exception(f"attempt: status {response.status_code}")
        finally:
            with trio.CancelScope(shield=True):
                await req(f"release={racer_id}")

    async def plain_racer() -> str:
        return await req(str(racer_id))

    # the nursery exits only once the loser has stopped, so the race returns after the loser's cleanup has finished
    async def race(*racers: Callable[[], Awaitable[str]]) -> str:
        winner: list[str] = []

        async with trio.open_nursery() as nursery:
            async def run(racer: Callable[[], Awaitable[str]]) -> None:
                try:
                    result = await racer()
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
                    return
                if not winner:
                    winner.append(result)
                    nursery.cancel_scope.cancel()

            for racer in racers:
                nursery.start_soon(run, racer)

        if not winner:
            raise Exception("all racers failed")
        return winner[0]

    await race(retrying_racer, plain_racer)
    return await req(f"after={racer_id}")


async def scenario13(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()
    open_requests = trio.Semaphore(10)

    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # at most 10 requests hold the semaphore, and the next one starts as soon as one releases it
    async def limited_req() -> None:
        async with open_requests:
            await req(str(request_id))

    async with trio.open_nursery() as nursery:
        for _ in range(200):
            nursery.start_soon(limited_req)

    return await req(f"result={request_id}")


async def scenario14(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()
    open_requests = trio.Semaphore(10)

    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # the timeout cancels the request, which closes its connection, before the item is requested again,
    # and the item holds its place in the semaphore until it has a 200 response
    async def item_req(item: int) -> None:
        async with open_requests:
            while True:
                with trio.move_on_after(1) as timeout:
                    await req(f"{request_id}={item}")
                if not timeout.cancelled_caught:
                    return
                print(f"item {item} timed out, retrying", file=sys.stderr)

    async with trio.open_nursery() as nursery:
        for item in range(100):
            nursery.start_soon(item_req, item)

    return await req(f"result={request_id}")


async def scenario15(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()

    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # the first failure cancels the nursery's other tasks, and the nursery raises it once they've all stopped
    try:
        async with trio.open_nursery() as nursery:
            for _ in range(5):
                nursery.start_soon(req, str(request_id))
    except* Exception as eg:
        print(f"the group failed: {eg.exceptions!r}", file=sys.stderr)

    return await req(f"result={request_id}")


scenarios: list[Callable[[httpx.AsyncClient, str], Awaitable[Any]]] = [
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
]


def new_client() -> httpx.AsyncClient:
    # no request timeouts (the scenarios set their own) and no limit on concurrent connections
    return httpx.AsyncClient(timeout=None, limits=httpx.Limits(max_connections=None))


async def run_one(number: int, base_url: str) -> str:
    async with new_client() as client:
        return await scenarios[number - 1](client, f"{base_url.rstrip('/')}/{number}")


async def run_all() -> None:
    for number in range(1, len(scenarios) + 1):
        async with new_client() as client:
            print(f"scenario{number}: {await scenarios[number - 1](client, f'http://localhost:8080/{number}')}")


if __name__ == "__main__":
    # With no arguments, runs all scenarios against http://localhost:8080
    if len(sys.argv) == 1:
        trio.run(run_all)
    # With a scenario number and a base URL, runs that scenario and prints its result
    elif len(sys.argv) == 3 and sys.argv[1].isdigit() and 1 <= int(sys.argv[1]) <= len(scenarios):
        print(trio.run(run_one, int(sys.argv[1]), sys.argv[2]), flush=True)
    else:
        print(f"usage: {sys.argv[0]} [<scenario 1-{len(scenarios)}> <base url>]", file=sys.stderr)
        sys.exit(2)
