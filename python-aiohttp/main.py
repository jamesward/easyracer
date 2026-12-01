import asyncio
import hashlib
import multiprocessing
import os
import sys
import time
import uuid

import aiohttp
import psutil


# Note: Request creation code is intentionally not shared across scenarios.
# Each scenario gets the base URL of its scenario (e.g. http://localhost:8080/4) and the session created by the
# entry point.


async def scenario1(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            response.raise_for_status()
            return await response.text()

    racers = [asyncio.create_task(req()), asyncio.create_task(req())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        # cancel the loser and wait until it has stopped
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario2(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            response.raise_for_status()
            return await response.text()

    racers = [asyncio.create_task(req()), asyncio.create_task(req())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                # the connection error is a loser
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario3(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            response.raise_for_status()
            return await response.text()

    racers = [asyncio.create_task(req()) for _ in range(10_000)]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario4(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            response.raise_for_status()
            return await response.text()

    async def req_with_timeout():
        # the timeout cancels the request, and raises TimeoutError, which makes this racer a loser
        async with asyncio.timeout(1):
            return await req()

    racers = [asyncio.create_task(req_with_timeout()), asyncio.create_task(req())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario5(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            # a non-200 response is a loser
            if response.status != 200:
                raise Exception(f"invalid response: {response.status}")
            return await response.text()

    racers = [asyncio.create_task(req()), asyncio.create_task(req())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario6(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            # a non-200 response is a loser
            if response.status != 200:
                raise Exception(f"invalid response: {response.status}")
            return await response.text()

    racers = [asyncio.create_task(req()), asyncio.create_task(req()), asyncio.create_task(req())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario7(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            response.raise_for_status()
            return await response.text()

    async def hedge():
        await asyncio.sleep(3)
        return await req()

    racers = [asyncio.create_task(req()), asyncio.create_task(hedge())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario8(session: aiohttp.ClientSession, url: str) -> str:
    async def req(query: str):
        async with session.get(f"{url}?{query}") as response:
            if response.status != 200:
                raise Exception(f"invalid response: {response.status}")
            return await response.text()

    async def use_resource():
        resource_id = await req("open")
        try:
            # a non-200 use response is a loser
            return await req(f"use={resource_id}")
        finally:
            # the resource is closed whether the use won, lost or was cancelled
            await req(f"close={resource_id}")

    racers = [asyncio.create_task(use_resource()), asyncio.create_task(use_resource())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                return await next_done
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        raise Exception("all racers failed")
    finally:
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)


async def scenario9(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            if response.status != 200:
                raise Exception(f"invalid response: {response.status}")
            return await response.text()

    reqs = [asyncio.create_task(req()) for _ in range(10)]
    parts = []
    try:
        # as_completed yields the requests in the order they responded
        for next_done in asyncio.as_completed(reqs):
            try:
                parts.append(await next_done)
            except Exception as e:
                # non-200 responses are discarded
                print(f"discarded: {e!r}", file=sys.stderr)
    finally:
        for r in reqs:
            r.cancel()
        await asyncio.gather(*reqs, return_exceptions=True)
    return "".join(parts)


async def scenario10(session: aiohttp.ClientSession, url: str) -> str:
    request_id = uuid.uuid4()
    cores = os.process_cpu_count() if hasattr(os, "process_cpu_count") else len(os.sched_getaffinity(0))

    # runs in a worker process, because the GIL keeps threads from using more than one core
    def busy(stop):
        digest = os.urandom(64)
        while not stop.is_set():
            for _ in range(10_000):
                digest = hashlib.sha512(digest).digest()

    async def blocker():
        # "fork" so that the nested busy function doesn't need to be pickled. The session's resolver thread already
        # runs, so Python warns about forking a multi-threaded process; the workers only hash and check the Event.
        context = multiprocessing.get_context("fork")
        stop = context.Event()
        workers = [context.Process(target=busy, args=(stop,), daemon=True) for _ in range(cores)]
        for worker in workers:
            worker.start()
        try:
            # the workers are busy while the connection is open
            async with session.get(f"{url}?{request_id}") as response:
                await response.read()
        finally:
            # stop the workers when the connection closes, or when the blocker is cancelled
            stop.set()
            for worker in workers:
                await asyncio.to_thread(worker.join)

    async def reporter():
        process = psutil.Process()

        def cpu_time():
            # CPU time of this process and its worker processes
            total = 0.0
            for p in [process, *process.children(recursive=True)]:
                try:
                    times = p.cpu_times()
                    total += times.user + times.system
                except psutil.NoSuchProcess:
                    pass
            return total

        last_cpu, last_wall = cpu_time(), time.monotonic()
        while True:
            await asyncio.sleep(1)
            cpu, wall = cpu_time(), time.monotonic()
            load = min(max((cpu - last_cpu) / ((wall - last_wall) * cores), 0.0), 1.0)
            last_cpu, last_wall = cpu, wall
            async with session.get(f"{url}?{request_id}={load}", allow_redirects=False) as response:
                print(f"load {load:.3f}: {response.status}", file=sys.stderr)
                if 200 <= response.status < 300:
                    return await response.text()
                elif 300 <= response.status < 400:
                    continue
                else:
                    raise Exception(f"invalid response: {response.status} {await response.text()}")

    blocker_task = asyncio.create_task(blocker())
    try:
        return await reporter()
    finally:
        blocker_task.cancel()
        await asyncio.gather(blocker_task, return_exceptions=True)


async def scenario11(session: aiohttp.ClientSession, url: str) -> str:
    async def req():
        async with session.get(url) as response:
            if response.status != 200:
                raise Exception(f"invalid response: {response.status}")
            return await response.text()

    # returns the first racer that succeeds, and fails if all of them fail
    async def race(*coroutines):
        racers = [asyncio.create_task(c) for c in coroutines]
        try:
            for next_done in asyncio.as_completed(racers):
                try:
                    return await next_done
                except Exception as e:
                    print(f"loser: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for racer in racers:
                racer.cancel()
            await asyncio.gather(*racers, return_exceptions=True)

    return await race(req(), race(req(), req()))


async def scenario12(session: aiohttp.ClientSession, url: str) -> str:
    request_id = uuid.uuid4()

    async def retrying_racer():
        try:
            while True:
                async with session.get(f"{url}?attempt={request_id}") as response:
                    if response.status == 200:
                        return await response.text()
                    elif response.status == 503 and "Retry-After" in response.headers:
                        delay = float(response.headers["Retry-After"])
                    else:
                        raise Exception(f"invalid response: {response.status}")
                # being cancelled while waiting stops the retry
                await asyncio.sleep(delay)
        finally:
            # this racer hasn't stopped until the release response arrives
            async with session.get(f"{url}?release={request_id}") as response:
                await response.read()

    async def plain_racer():
        async with session.get(f"{url}?{request_id}") as response:
            if response.status != 200:
                raise Exception(f"invalid response: {response.status}")
            return await response.text()

    racers = [asyncio.create_task(retrying_racer()), asyncio.create_task(plain_racer())]
    try:
        for next_done in asyncio.as_completed(racers):
            try:
                await next_done
                break
            except Exception as e:
                print(f"loser: {e!r}", file=sys.stderr)
        else:
            raise Exception("all racers failed")
    finally:
        # cancel the loser, and wait until its cleanup is done
        for racer in racers:
            racer.cancel()
        await asyncio.gather(*racers, return_exceptions=True)

    async with session.get(f"{url}?after={request_id}") as response:
        response.raise_for_status()
        return await response.text()


async def scenario13(session: aiohttp.ClientSession, url: str) -> str:
    request_id = uuid.uuid4()
    open_requests = asyncio.Semaphore(10)

    async def req():
        async with open_requests:
            async with session.get(f"{url}?{request_id}") as response:
                if response.status != 200:
                    raise Exception(f"invalid response: {response.status}")
                await response.read()

    async with asyncio.TaskGroup() as group:
        for _ in range(200):
            group.create_task(req())

    async with session.get(f"{url}?result={request_id}") as response:
        response.raise_for_status()
        return await response.text()


async def scenario14(session: aiohttp.ClientSession, url: str) -> str:
    request_id = uuid.uuid4()
    open_requests = asyncio.Semaphore(10)

    async def req(item: int):
        async with open_requests:
            while True:
                try:
                    # the timeout cancels the request, which closes its connection
                    async with asyncio.timeout(1):
                        async with session.get(f"{url}?{request_id}={item}") as response:
                            if response.status != 200:
                                raise Exception(f"invalid response: {response.status}")
                            await response.read()
                            return
                except TimeoutError:
                    print(f"item {item} timed out, retrying", file=sys.stderr)

    async with asyncio.TaskGroup() as group:
        for item in range(100):
            group.create_task(req(item))

    async with session.get(f"{url}?result={request_id}") as response:
        response.raise_for_status()
        return await response.text()


async def scenario15(session: aiohttp.ClientSession, url: str) -> str:
    request_id = uuid.uuid4()

    async def req():
        async with session.get(f"{url}?{request_id}") as response:
            if response.status != 200:
                raise Exception(f"invalid response: {response.status}")
            return await response.text()

    try:
        # when one request fails, the task group cancels the others, and waits until they've stopped
        async with asyncio.TaskGroup() as group:
            for _ in range(5):
                group.create_task(req())
    except* Exception as e:
        print(f"failed: {e.exceptions!r}", file=sys.stderr)

    async with session.get(f"{url}?result={request_id}") as response:
        response.raise_for_status()
        return await response.text()


scenarios = [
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


def session() -> aiohttp.ClientSession:
    # no limit on open connections (scenario 3 opens 10,000), and no overall request timeout
    return aiohttp.ClientSession(
        connector=aiohttp.TCPConnector(limit=0),
        timeout=aiohttp.ClientTimeout(total=None),
    )


# With no arguments, runs all scenarios against http://localhost:8080
async def run_all():
    async with session() as s:
        for num, scenario in enumerate(scenarios, start=1):
            print(f"scenario{num}: {await scenario(s, f'http://localhost:8080/{num}')}")


# With a scenario number and a base URL, runs that scenario and prints its result
async def run_one(num: int, base_url: str):
    async with session() as s:
        result = await scenarios[num - 1](s, f"{base_url.rstrip('/')}/{num}")
        print(result, flush=True)


if __name__ == "__main__":
    if len(sys.argv) == 1:
        asyncio.run(run_all())
    elif len(sys.argv) == 3 and sys.argv[1].isdigit() and 1 <= int(sys.argv[1]) <= len(scenarios):
        asyncio.run(run_one(int(sys.argv[1]), sys.argv[2]))
    else:
        print(f"usage: {sys.argv[0]} [<scenario 1-{len(scenarios)}> <base url>]", file=sys.stderr)
        sys.exit(2)
