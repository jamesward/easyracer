import asyncio
import datetime
import hashlib
import random
import sys
import uuid
from collections import namedtuple
from typing import Callable, Coroutine, Any

import aiohttp
import psutil
import reactivex as rx
from reactivex import operators as ops
from reactivex.subject import AsyncSubject


# Add >> to reactivex.Observable
rx.Observable.__rshift__ = lambda self, op: self.pipe(op)


# Note: Request creation code is intentionally not shared across scenarios
def scenario1(url: str) -> rx.Observable[str]:
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req()))

    return rx.merge(req(), req()) >> ops.first()
    # Or:
    # return rx.merge(req(), req()).pipe(ops.first())


def scenario2(url: str):
    async def http_get():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(http_get())) >> ops.catch(rx.empty())

    return rx.merge(req(), req()) >> ops.first()
    # Or:
    # def req(): return rx.from_future(asyncio.ensure_future(http_get())).pipe(ops.catch(rx.empty()))
    #
    # return rx.merge(req(), req()).pipe(ops.first())


def scenario3(url: str):
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req())) >> ops.catch(rx.empty())

    return rx.merge(*[req() for req in [req] * 10_000]) >> ops.first()
    # Or:
    # return rx.merge(*[req() for req in [req] * 10_000]).pipe(ops.first())


def scenario4(url: str):
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req()))

    return rx.merge(
        req() >> ops.timeout(datetime.timedelta(seconds=1)) >> ops.catch(rx.empty()),
        req()
    ) >> ops.first()
    # Or:
    # return rx.merge(
    #     req().pipe(
    #         ops.timeout(datetime.timedelta(seconds=1)),
    #         ops.catch(rx.empty())
    #     ),
    #     req()
    # ).pipe(ops.first())


def scenario5(url: str):
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req())) >> ops.catch(rx.empty())

    return rx.merge(req(), req()) >> ops.first()
    # Or:
    # def req(): return rx.from_future(asyncio.ensure_future(_req())).pipe(ops.catch(rx.empty()))
    # 
    # return rx.merge(req(), req()).pipe(ops.first())


def scenario6(url: str):
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req())) >> ops.catch(rx.empty())

    return rx.merge(req(), req(), req()) >> ops.first()
    # Or:
    # def req(): return rx.from_future(asyncio.ensure_future(_req())).pipe(ops.catch(rx.empty()))
    # 
    # return rx.merge(req(), req(), req()).pipe(ops.first())


def scenario7(url: str) -> rx.Observable[str]:
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req()))
    hedge_req = rx.of(()) >> ops.delay(datetime.timedelta(seconds=3)) >> ops.flat_map(lambda _: req())

    return rx.merge(req(), hedge_req) >> ops.first()
    # Or:
    # hedge_req = rx.of(()).pipe(
    #     ops.delay(datetime.timedelta(seconds=3)),
    #     ops.flat_map(lambda _: req())
    # )
    # 
    # return rx.merge(req(), hedge_req).pipe(ops.first())


def scenario8(base_url: str) -> rx.Observable[str]:
    async def _req(url: str):
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    def open_req(): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?open")))

    def use_req(res: str): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?use={res}")))

    def close_req(res: str): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?close={res}")))

    def res_req():
        return open_req() >> ops.flat_map(
            lambda res: use_req(res) >> ops.catch(rx.of(None)) >> ops.flat_map(
                lambda result: close_req(res) >> ops.flat_map(
                    lambda _: rx.empty() if result is None else rx.of(result)
                )
            )
        )

    return rx.merge(res_req(), res_req()) >> ops.first()
    # Or:
    # def res_req():
    #     return open_req().pipe(
    #         ops.flat_map(
    #             lambda res: use_req(res).pipe(
    #                 ops.catch(rx.of(None)),
    #                 ops.flat_map(
    #                     lambda result: close_req(res).pipe(
    #                         ops.flat_map(
    #                             lambda _: rx.empty() if result is None else rx.of(result)
    #                         )
    #                     )
    #                 )
    #             )
    #         )
    #     )
    # 
    # return rx.merge(res_req(), res_req()).pipe(ops.first())


def scenario9(url: str):
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req())) >> ops.catch(rx.empty())

    return rx.merge(*[req() for req in [req] * 10]) >> ops.reduce(lambda x, y: x + y)
    # Or:
    # def req(): return rx.from_future(asyncio.ensure_future(_req())).pipe(ops.catch(rx.empty()))
    # 
    # return rx.merge(*[req() for req in [req] * 10]).pipe(
    #     ops.reduce(lambda x, y: x + y)
    # )


def scenario10(base_url: str) -> rx.Observable[str]:
    req_id = uuid.uuid4()
    p = psutil.Process()
    Response = namedtuple("Response", ["status", "body_text"])

    async def _req(url: str):
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return Response(response.status, await response.text())

    def _busy(bs: bytes) -> bytes:
        m = hashlib.sha512()
        m.update(bs)
        return m.digest()

    def blocking(): return rx.repeat_value(()) \
        >> ops.scan(lambda accum, _: _busy(accum), seed=random.randbytes(512)) \
        >> ops.map(lambda _: None)
    # Or:
    # def blocking(): return rx.repeat_value(()).pipe(
    #     ops.scan(lambda accum, _: _busy(accum), seed=random.randbytes(512)),
    #     ops.map(lambda _: None)
    # )

    def blocker(): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?{req_id}")))

    def reporter():
        def handle_response(response: Response):
            match response.status:
                case 200:
                    return rx.of(response.body_text)
                case 302:
                    return rx.of(()) >> ops.delay(datetime.timedelta(seconds=1)) >> ops.flat_map(reporter())
                    # Or:
                    # return rx.of(()).pipe(
                    #     ops.delay(datetime.timedelta(seconds=1)),
                    #     ops.flat_map(reporter())
                    # )

        with p.oneshot():
            load = p.cpu_percent()
            return rx.from_future(
                asyncio.ensure_future(_req(f"{base_url}?{req_id}={load}"))
            ) >> ops.flat_map(handle_response)
            # Or:
            # return rx.from_future(
            #     asyncio.ensure_future(_req(f"{base_url}?{req_id}={load}"))
            # ).pipe(
            #     ops.flat_map(handle_response)
            # )

    return rx.merge(
        rx.merge(
            blocking(), blocker()
        ) >> ops.first(lambda value: value is not None) >> ops.map(lambda _: None),
        reporter()
    ) >> ops.first(lambda value: value is not None)
    # Or:
    # return rx.merge(
    #     rx.merge(blocking(), blocker()).pipe(
    #         ops.first(lambda value: value is not None),
    #         ops.map(lambda _: None)
    #     ),
    #     reporter()
    # ).pipe(
    #     ops.first(lambda value: value is not None),
    # )


def scenario11(url: str) -> rx.Observable[str]:
    async def _req():
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req()))

    return rx.merge(rx.merge(req(), req()), req()) >> ops.first()
    # Or:
    # return rx.merge(rx.merge(req(), req()), req()).pipe(ops.first())


def scenario12(base_url: str) -> rx.Observable[str]:
    req_id = uuid.uuid4()
    Response = namedtuple("Response", ["status", "retry_after", "body_text"])

    async def _attempt_req():
        async with aiohttp.ClientSession() as session:
            async with session.get(f"{base_url}?attempt={req_id}") as response:
                return Response(response.status, response.headers.get("Retry-After"), await response.text())

    async def _req(url: str):
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    # makes the request, and on a 503 waits the Retry-After delay (cancelled on disposal) and makes it again
    def attempt() -> rx.Observable[str]:
        def handle_response(response: Response):
            if response.status == 200:
                return rx.of(response.body_text)
            elif response.status == 503 and response.retry_after is not None:
                return rx.timer(datetime.timedelta(seconds=int(response.retry_after))) >> ops.flat_map(lambda _: attempt())
                # Or:
                # return rx.timer(datetime.timedelta(seconds=int(response.retry_after))).pipe(
                #     ops.flat_map(lambda _: attempt())
                # )
            else:
                return rx.throw(Exception("invalid response"))

        return rx.defer(lambda _: rx.from_future(asyncio.ensure_future(_attempt_req()))) >> ops.flat_map(handle_response)

    # when the retrying racer stops for any reason, including disposal, its cleanup makes the release request;
    # the racer has stopped when the release response arrives
    released: AsyncSubject[str] = AsyncSubject()

    def release():
        rx.from_future(asyncio.ensure_future(_req(f"{base_url}?release={req_id}"))).subscribe(released)

    retrying_racer = attempt() >> ops.catch(rx.empty()) >> ops.finally_action(release)
    plain_racer = rx.from_future(asyncio.ensure_future(_req(f"{base_url}?{req_id}"))) >> ops.catch(rx.empty())

    def after_req(): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?after={req_id}")))

    # the winner is discarded, and the after request waits for the loser's release response
    return rx.merge(retrying_racer, plain_racer) >> ops.first() >> ops.flat_map(lambda _: released) \
        >> ops.flat_map(lambda _: after_req())
    # Or:
    # return rx.merge(retrying_racer, plain_racer).pipe(
    #     ops.first(),
    #     ops.flat_map(lambda _: released),
    #     ops.flat_map(lambda _: after_req())
    # )


def scenario13(base_url: str) -> rx.Observable[str]:
    req_id = uuid.uuid4()

    async def _req(url: str):
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    # deferred, so that each request starts only when merge subscribes to it
    def req(): return rx.defer(lambda _: rx.from_future(asyncio.ensure_future(_req(f"{base_url}?{req_id}"))))

    def result_req(): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?result={req_id}")))

    # at most 10 requests are subscribed at once, and the next one starts when one completes
    return rx.range(200) >> ops.map(lambda _: req()) >> ops.merge(max_concurrent=10) >> ops.to_list() \
        >> ops.flat_map(lambda _: result_req())
    # Or:
    # return rx.range(200).pipe(
    #     ops.map(lambda _: req()),
    #     ops.merge(max_concurrent=10),
    #     ops.to_list(),
    #     ops.flat_map(lambda _: result_req())
    # )


def scenario14(base_url: str) -> rx.Observable[str]:
    req_id = uuid.uuid4()

    async def _req(url: str):
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    # the timeout disposes the request, which cancels its task and closes its connection,
    # and retry resubscribes, which makes a new request for the item
    def item_req(item: int):
        return rx.defer(lambda _: rx.from_future(asyncio.ensure_future(_req(f"{base_url}?{req_id}={item}")))) \
            >> ops.timeout(datetime.timedelta(seconds=1)) >> ops.retry()
        # Or:
        # return rx.defer(lambda _: rx.from_future(asyncio.ensure_future(_req(f"{base_url}?{req_id}={item}")))).pipe(
        #     ops.timeout(datetime.timedelta(seconds=1)),
        #     ops.retry()
        # )

    def result_req(): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?result={req_id}")))

    # at most 10 items are in flight at once, and the next one starts when one has its 200 response
    return rx.range(100) >> ops.map(item_req) >> ops.merge(max_concurrent=10) >> ops.to_list() \
        >> ops.flat_map(lambda _: result_req())
    # Or:
    # return rx.range(100).pipe(
    #     ops.map(item_req),
    #     ops.merge(max_concurrent=10),
    #     ops.to_list(),
    #     ops.flat_map(lambda _: result_req())
    # )


def scenario15(base_url: str) -> rx.Observable[str]:
    req_id = uuid.uuid4()

    async def _req(url: str):
        async with aiohttp.ClientSession() as session:
            async with session.get(url) as response:
                response.raise_for_status()
                return await response.text()

    def req(): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?{req_id}")))

    def result_req(): return rx.from_future(asyncio.ensure_future(_req(f"{base_url}?result={req_id}")))

    # merge fails as soon as one request fails, and disposes the others, which cancels their tasks;
    # the failure is expected, so it's replaced with an empty list of results
    return rx.merge(*[req() for req in [req] * 5]) >> ops.to_list() >> ops.catch(rx.of([])) \
        >> ops.flat_map(lambda _: result_req())
    # Or:
    # return rx.merge(*[req() for req in [req] * 5]).pipe(
    #     ops.to_list(),
    #     ops.catch(rx.of([])),
    #     ops.flat_map(lambda _: result_req())
    # )


scenarios: list[Callable[[str], Coroutine[Any, Any, rx.Observable[str]]]] = [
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


async def main():
    for scenario in scenarios:
        num = scenario.__name__[8:]
        url = f"http://localhost:8080/{num}"
        printer = scenario(url) >> ops.do_action(
            lambda value: print(f"{scenario.__name__}: {value}")
        )
        await printer


# With a scenario number and a base URL, runs that scenario and prints its result
async def run_one(num: int, base_url: str):
    result = await scenarios[num - 1](f"{base_url.rstrip('/')}/{num}")
    print(result)


if __name__ == "__main__":
    # With no arguments, runs all scenarios against http://localhost:8080
    if len(sys.argv) == 1:
        asyncio.run(main())
    elif len(sys.argv) == 3 and sys.argv[1].isdigit() and 1 <= int(sys.argv[1]) <= len(scenarios):
        asyncio.run(run_one(int(sys.argv[1]), sys.argv[2]))
    else:
        print(f"usage: {sys.argv[0]} [<scenario 1-{len(scenarios)}> <base url>]", file=sys.stderr)
        sys.exit(2)
