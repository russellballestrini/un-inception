#!/usr/bin/env python3
# This is free software for the public good of a permacomputer hosted at
# permacomputer.com, an always-on computer by the people, for the people.
# One which is durable, easy to repair, & distributed like tap water
# for machine learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around
# four values:
#
#   TRUTH      First principles, math & science, open source code freely distributed
#   FREEDOM    Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY    Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE       Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across 42+ programming languages through a unified interface, accessible to all.
# Code is seeds to sprout on any abandoned technology.
"""
Concurrent execution example - async SDK (real API calls)

This example shows how to:
1. Execute multiple code snippets concurrently with un_async.execute_code()
2. Use asyncio.gather() to wait for all results
3. Verify every job exited 0 with our expected output

To run:
    export UNSANDBOX_PUBLIC_KEY="your-public-key"
    export UNSANDBOX_SECRET_KEY="your-secret-key"
    python3 concurrent_execution.py
"""

import asyncio
import os
import sys

# Add src to path for development
sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))

try:
    from un_async import execute_code, CredentialsError
except ImportError as e:
    print(f"Error: cannot import un_async SDK: {e}", file=sys.stderr)
    print("Install with: pip install aiohttp", file=sys.stderr)
    sys.exit(1)

JOBS = [
    ("python_hello", "python", 'print("Hello from Python")', "Hello from Python"),
    ("js_hello", "javascript", 'console.log("Hello from JavaScript")', "Hello from JavaScript"),
    ("bash_hello", "bash", 'echo "Hello from Bash"', "Hello from Bash"),
    ("python_math", "python", 'import math; print(f"pi = {math.pi:.4f}")', "pi = 3.1416"),
]


async def run_code(name: str, language: str, code: str, expected: str) -> dict:
    """Execute code in unsandbox & check its output."""
    print(f"[{name}] Starting execution...")
    try:
        result = await execute_code(language, code)
    except CredentialsError:
        raise
    except Exception as e:
        print(f"[{name}] Error: {e}", file=sys.stderr)
        return {"name": name, "ok": False}
    stdout = (result.get("stdout") or "").strip()
    ok = result.get("exit_code") == 0 and stdout == expected
    print(f"[{name}] Result: {stdout}")
    if not ok:
        print(f"[{name}] Unexpected result: {result}", file=sys.stderr)
    return {"name": name, "ok": ok}


async def main() -> int:
    """Execute multiple code snippets concurrently."""
    print(f"Running {len(JOBS)} concurrent code executions...\n")
    try:
        results = await asyncio.gather(*(run_code(*job) for job in JOBS))
    except CredentialsError as e:
        print(f"Error: missing credentials: {e}", file=sys.stderr)
        return 1

    print("\n=== Execution Summary ===")
    for r in results:
        print(f"{r['name']}: {'OK' if r['ok'] else 'FAILED'}")
    return 0 if all(r["ok"] for r in results) else 1


if __name__ == "__main__":
    sys.exit(asyncio.run(main()))
