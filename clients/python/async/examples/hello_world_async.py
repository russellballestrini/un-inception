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
Hello World example - async SDK (real API call)

Executes Python code in unsandbox via un_async.execute_code() and verifies
our output. Exits 1 when our SDK can't be imported, credentials are missing,
or our output doesn't match.

To run:
    export UNSANDBOX_PUBLIC_KEY="your-public-key"
    export UNSANDBOX_SECRET_KEY="your-secret-key"
    python3 hello_world_async.py
"""
# Expected output: Hello from async unsandbox!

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

EXPECTED = "Hello from async unsandbox!"


async def main() -> int:
    """Execute hello world code asynchronously & verify it."""
    print("Executing code asynchronously...")
    try:
        result = await execute_code("python", f'print("{EXPECTED}")')
    except CredentialsError as e:
        print(f"Error: missing credentials: {e}", file=sys.stderr)
        return 1
    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1

    stdout = (result.get("stdout") or "").strip()
    print(f"Result status: {result.get('status')}")
    print(f"Output: {stdout}")
    if result.get("exit_code") != 0 or stdout != EXPECTED:
        print(f"Error: unexpected result: {result}", file=sys.stderr)
        return 1
    print(EXPECTED)
    return 0


if __name__ == "__main__":
    sys.exit(asyncio.run(main()))
