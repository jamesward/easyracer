Use Python 3.13 (the system `python3`) with the standard library's asyncio for concurrency and HTTPX
(`httpx==0.29.0` on PyPI, its `AsyncClient`) for HTTP. Install the package into a virtual environment with uv: `uv venv`,
then `uv pip install httpx==0.29.0`. No other build tool: run the client as a single file with `.venv/bin/python main.py`.
