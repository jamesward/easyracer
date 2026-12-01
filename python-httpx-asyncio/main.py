import asyncio
import ssl
import sys
import uuid
from typing import Any, Awaitable, Callable

import httpx

from scenario10 import scenario10


# Each scenario is a standalone example: the code it needs, including its race, is inside its function and isn't
# shared with the other scenarios. The entry point creates the HTTP client and passes it in.


async def scenario1(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # the first racer to succeed wins, and the others are cancelled and awaited, so they've stopped when it returns
    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(req(), req())


async def scenario2(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # a racer whose connection fails raises, which makes it a loser
    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(req(), req())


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

    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    # the underlying OS errors, which httpx's "All connection attempts failed" hides
                    causes = []
                    c = e.__cause__ or e.__context__
                    while c is not None and len(causes) < 6:
                        if isinstance(c, BaseExceptionGroup):
                            causes += [repr(x) for x in c.exceptions]
                        else:
                            causes.append(repr(c))
                        c = c.__cause__ or c.__context__
                    print(f"racer lost: {e!r} caused by {causes}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(*[req() for _ in range(10_000)])


async def scenario4(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # the timeout cancels the request, and its TimeoutError makes the racer a loser
    async def req_with_timeout() -> str:
        async with asyncio.timeout(1):
            return await req()

    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(req_with_timeout(), req())


async def scenario5(client: httpx.AsyncClient, url: str) -> str:
    # a non-200 response raises, which makes the racer a loser
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(req(), req())


async def scenario6(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(req(), req(), req())


async def scenario7(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    async def hedge() -> str:
        await asyncio.sleep(3)
        return await req()

    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(req(), hedge())


async def scenario8(client: httpx.AsyncClient, url: str) -> str:
    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # the resource is closed however the use ends, including when the racer is cancelled
    async def use_resource() -> str:
        resource_id = await req("open")
        try:
            return await req(f"use={resource_id}")
        finally:
            await req(f"close={resource_id}")

    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(use_resource(), use_resource())


async def scenario9(client: httpx.AsyncClient, url: str) -> str:
    parts: list[str] = []

    # each 200 response's body is added when it arrives, so the parts are in the order they responded
    async def req() -> None:
        response = await client.get(url)
        if response.status_code == 200:
            parts.append(response.text)
        else:
            print(f"discarded status {response.status_code}", file=sys.stderr)

    async with asyncio.TaskGroup() as tg:
        for _ in range(10):
            tg.create_task(req())

    return "".join(parts)


async def scenario11(client: httpx.AsyncClient, url: str) -> str:
    async def req() -> str:
        response = await client.get(url)
        if response.status_code != 200:
            raise Exception(f"status {response.status_code}")
        return response.text

    # when every racer fails, the race raises, so an inner race that fails is a loser of the outer race
    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    return await race(req(), race(req(), req()))


async def scenario12(client: httpx.AsyncClient, url: str) -> str:
    racer_id = uuid.uuid4()

    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # retries after the Retry-After delay; cancelling it while it sleeps stops it before the next attempt, and its
    # cleanup makes the release request, so it has stopped only once the release response has arrived
    async def retrying_racer() -> str:
        try:
            while True:
                response = await client.get(f"{url}?attempt={racer_id}")
                if response.status_code == 200:
                    return response.text
                elif response.status_code == 503 and "Retry-After" in response.headers:
                    await asyncio.sleep(float(response.headers["Retry-After"]))
                else:
                    raise Exception(f"attempt: status {response.status_code}")
        finally:
            await req(f"release={racer_id}")

    async def plain_racer() -> str:
        return await req(str(racer_id))

    # the losers are cancelled and awaited, so the race returns after the loser's cleanup has finished
    async def race(*racers: Awaitable[str]) -> str:
        tasks = [asyncio.create_task(racer) for racer in racers]
        try:
            for next_done in asyncio.as_completed(tasks):
                try:
                    return await next_done
                except Exception as e:
                    print(f"racer lost: {e!r}", file=sys.stderr)
            raise Exception("all racers failed")
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)

    await race(retrying_racer(), plain_racer())
    return await req(f"after={racer_id}")


async def scenario13(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()
    open_requests = asyncio.Semaphore(10)

    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # at most 10 requests hold the semaphore, and the next one starts as soon as one releases it
    async def limited_req() -> None:
        async with open_requests:
            await req(str(request_id))

    async with asyncio.TaskGroup() as tg:
        for _ in range(200):
            tg.create_task(limited_req())

    return await req(f"result={request_id}")


async def scenario14(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()
    open_requests = asyncio.Semaphore(10)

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
                try:
                    async with asyncio.timeout(1):
                        await req(f"{request_id}={item}")
                    return
                except TimeoutError:
                    print(f"item {item} timed out, retrying", file=sys.stderr)

    async with asyncio.TaskGroup() as tg:
        for item in range(100):
            tg.create_task(item_req(item))

    return await req(f"result={request_id}")


async def scenario15(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()

    async def req(query: str) -> str:
        response = await client.get(f"{url}?{query}")
        if response.status_code != 200:
            raise Exception(f"{query}: status {response.status_code}")
        return response.text

    # the first failure cancels the task group's other tasks, and the group raises it once they've all stopped
    try:
        async with asyncio.TaskGroup() as tg:
            for _ in range(5):
                tg.create_task(req(str(request_id)))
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
        asyncio.run(run_all())
    # With a scenario number and a base URL, runs that scenario and prints its result
    elif len(sys.argv) == 3 and sys.argv[1].isdigit() and 1 <= int(sys.argv[1]) <= len(scenarios):
        print(asyncio.run(run_one(int(sys.argv[1]), sys.argv[2])), flush=True)
    else:
        print(f"usage: {sys.argv[0]} [<scenario 1-{len(scenarios)}> <base url>]", file=sys.stderr)
        sys.exit(2)
