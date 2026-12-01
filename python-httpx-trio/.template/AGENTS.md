Use Python 3.13 (the system `python3`) with Trio (`trio==0.35.0` on PyPI) for structured concurrency and
HTTPX (`httpx==0.29.0`, its `AsyncClient` on Trio) for HTTP. Install the packages into a virtual environment with uv:
`uv venv`, then `uv pip install trio==0.35.0 httpx==0.29.0`. No other build tool: run the client as a single file with
`.venv/bin/python main.py`.
