Use Python 3.13 (the system `python3`) with RxPY (`reactivex==6.1.1` on PyPI) on asyncio for concurrency,
aiohttp (`aiohttp==3.14.5`) for HTTP, and psutil (`psutil==7.2.2`) for reading CPU usage. Install the packages into a
virtual environment with uv: `uv venv`, then `uv pip install reactivex==6.1.1 aiohttp==3.14.5 psutil==7.2.2`. No other
build tool: run the client as a single file with `.venv/bin/python main.py`.
