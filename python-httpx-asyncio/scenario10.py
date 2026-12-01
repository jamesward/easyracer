# Scenario 10 is in its own module because its worker-process function has to be importable by name (a nested
# function can't be sent to a worker process). Everything else the scenario uses is inside scenario10.
import asyncio
import hashlib
import os
import sys
import time
import uuid
from concurrent.futures import ProcessPoolExecutor

import httpx
import psutil


# Runs in a worker process: repeated SHA-256 calculations for about the given time
def hash_for(seconds: float) -> None:
    deadline = time.monotonic() + seconds
    digest = os.urandom(64)
    while time.monotonic() < deadline:
        for _ in range(1000):
            digest = hashlib.sha256(digest).digest()


async def scenario10(client: httpx.AsyncClient, url: str) -> str:
    request_id = uuid.uuid4()
    # the GIL keeps threads from using more than one core, so the work runs in one worker process per usable core
    cores = os.process_cpu_count() if hasattr(os, "process_cpu_count") else len(os.sched_getaffinity(0))
    this_process = psutil.Process()

    # CPU time used so far by this process and its worker processes, including the ones that have exited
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

    # keeps every worker process busy with short chunks of work, so that cancelling it stops the work within a chunk
    async def keep_cores_busy(pool: ProcessPoolExecutor) -> None:
        loop = asyncio.get_running_loop()

        async def keep_one_core_busy() -> None:
            while True:
                await loop.run_in_executor(pool, hash_for, 0.1)

        async with asyncio.TaskGroup() as tg:
            for _ in range(cores):
                tg.create_task(keep_one_core_busy())

    # Part 1: the work runs while the request's connection is open, and is cancelled when it closes
    async def busy_while_open(pool: ProcessPoolExecutor) -> None:
        busy = asyncio.create_task(keep_cores_busy(pool))
        try:
            response = await client.get(f"{url}?{request_id}")
            print(f"blocking request ended with status {response.status_code}", file=sys.stderr)
        except httpx.HTTPError as e:
            print(f"blocking request ended: {e!r}", file=sys.stderr)
        finally:
            busy.cancel()
            await asyncio.gather(busy, return_exceptions=True)

    # Part 2: every second, reports the load since the previous report, until the server accepts it
    async def report_load() -> str:
        last_cpu, last_time = cpu_seconds(), time.monotonic()
        while True:
            await asyncio.sleep(1)
            cpu, now = cpu_seconds(), time.monotonic()
            load = min(1.0, (cpu - last_cpu) / ((now - last_time) * cores))
            last_cpu, last_time = cpu, now
            response = await client.get(f"{url}?{request_id}={load:.3f}")
            print(f"load {load:.3f}: status {response.status_code}", file=sys.stderr)
            if 200 <= response.status_code < 300:
                return response.text
            elif not 300 <= response.status_code < 400:
                raise Exception(f"load {load:.3f}: status {response.status_code}: {response.text}")

    pool = ProcessPoolExecutor(max_workers=cores)
    try:
        async with asyncio.TaskGroup() as tg:
            blocker = tg.create_task(busy_while_open(pool))
            result = await report_load()
            blocker.cancel()
        return result
    finally:
        # waits for the worker processes to finish their current chunk and exit
        await asyncio.to_thread(pool.shutdown, wait=True, cancel_futures=True)
