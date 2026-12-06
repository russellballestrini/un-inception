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
Sync helpers + async calls with our async SDK (real API call)

detect_language() is a plain (non-async) helper in un_async: call it without
await. API calls such as execute_code() are coroutines: await them. We detect
a language from a filename, then run code in that language through unsandbox.

To run:
    export UNSANDBOX_PUBLIC_KEY="your-public-key"
    export UNSANDBOX_SECRET_KEY="your-secret-key"
    python3 sync_blocking_usage.py
"""

import asyncio
import os
import sys

# Add src to path for development
sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))

try:
    from un_async import detect_language, execute_code, CredentialsError
except ImportError as e:
    print(f"Error: cannot import un_async SDK: {e}", file=sys.stderr)
    print("Install with: pip install aiohttp", file=sys.stderr)
    sys.exit(1)

CASES = {
    "script.py": "python",
    "app.js": "javascript",
    "main.go": "go",
    "lib.rs": "rust",
    "Main.java": "java",
    "run.sh": "bash",
    "query.awk": "awk",
    "build.ps1": "powershell",
    "noext": None,
}


async def main() -> int:
    ok = True
    print("=== Language Detection (sync helper, no await) ===")
    for filename, expected in CASES.items():
        got = detect_language(filename)
        print(f"{filename} -> {got}")
        if got != expected:
            print(f"Error: expected {expected}", file=sys.stderr)
            ok = False

    print("\n=== Async API call (await) ===")
    language = detect_language("hello.py")
    try:
        result = await execute_code(language, 'print("detected and executed")')
    except CredentialsError as e:
        print(f"Error: missing credentials: {e}", file=sys.stderr)
        return 1
    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1
    stdout = (result.get("stdout") or "").strip()
    print(f"{language}: {stdout}")
    if result.get("exit_code") != 0 or stdout != "detected and executed":
        print(f"Error: unexpected result: {result}", file=sys.stderr)
        ok = False
    print("Demo complete!" if ok else "Demo FAILED")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(asyncio.run(main()))
