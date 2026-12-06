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
Fibonacci client example - sync SDK (real API call)

Runs a fibonacci calculation in unsandbox via un.execute_code() and checks
it against our local fib(). Exits 1 on import, credential, or result errors.

To run:
    export UNSANDBOX_PUBLIC_KEY="your-public-key"
    export UNSANDBOX_SECRET_KEY="your-secret-key"
    python3 fibonacci_client.py
"""
# Expected output: fib(10) = 55

import os
import sys

# Add src to path for development
sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))

try:
    from un import execute_code, CredentialsError
except ImportError as e:
    print(f"Error: cannot import un SDK: {e}", file=sys.stderr)
    print("Install with: pip install requests", file=sys.stderr)
    sys.exit(1)

N = 10

REMOTE_CODE = f"""
def fib(n):
    if n <= 1:
        return n
    return fib(n - 1) + fib(n - 2)

print(f"fib({N}) = {{fib({N})}}")
"""


def fib(n: int) -> int:
    """Calculate fibonacci number locally (our reference answer)."""
    if n <= 1:
        return n
    return fib(n - 1) + fib(n - 2)


def main() -> int:
    """Execute fibonacci remotely & verify against our local result."""
    print(f"Calculating fibonacci({N})...")
    try:
        result = execute_code("python", REMOTE_CODE)
    except CredentialsError as e:
        print(f"Error: missing credentials: {e}", file=sys.stderr)
        return 1
    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1

    stdout = (result.get("stdout") or "").strip()
    expected = f"fib({N}) = {fib(N)}"
    print(f"Result status: {result.get('status')}")
    print(f"Output: {stdout}")
    if result.get("exit_code") != 0 or stdout != expected:
        print(f"Error: expected {expected!r}, got {result}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
