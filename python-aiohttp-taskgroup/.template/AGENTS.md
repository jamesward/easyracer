Use Python 3.13 (the system `python3`) with the standard library's asyncio, using `asyncio.TaskGroup` for
structured concurrency, and aiohttp (`aiohttp==3.14.5` on PyPI) for HTTP. Install the package into a virtual environment
with uv: `uv venv`, then `uv pip install aiohttp==3.14.5`. No other build tool: run the client as a single file with
`.venv/bin/python main.py`.
