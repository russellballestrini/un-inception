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
Stream processing example - async SDK (real API calls)

Runs three stream-processing jobs concurrently in unsandbox. Each job sums
a range through a Python generator (stream_generator) & prints its total;
we verify every total against our local computation.

To run:
    export UNSANDBOX_PUBLIC_KEY="your-public-key"
    export UNSANDBOX_SECRET_KEY="your-secret-key"
    python3 stream_processing.py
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

STREAM_CODE = """
def stream_generator(start, count):
    for i in range(start, start + count):
        yield i

total = 0
items = 0
for item in stream_generator({start}, {count}):
    total += item
    items += 1
print(items, total)
"""


async def run_stream_task(task_num: int, start: int, count: int) -> bool:
    """Process one stream inside unsandbox & verify its sum."""
    result = await execute_code("python", STREAM_CODE.format(start=start, count=count))
    stdout = (result.get("stdout") or "").strip()
    expected = f"{count} {sum(range(start, start + count))}"
    ok = result.get("exit_code") == 0 and stdout == expected
    items, _, total = stdout.partition(" ")
    print(f"[stream-task-{task_num}] Processed {items} items, sum: {total}")
    if not ok:
        print(f"[stream-task-{task_num}] expected {expected!r}, got {result}", file=sys.stderr)
    return ok


async def main() -> int:
    """Execute multiple stream processing tasks concurrently."""
    print("Processing stream of data...")
    try:
        results = await asyncio.gather(
            run_stream_task(1, 0, 10),
            run_stream_task(2, 10, 10),
            run_stream_task(3, 20, 10),
        )
    except CredentialsError as e:
        print(f"Error: missing credentials: {e}", file=sys.stderr)
        return 1
    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1
    if not all(results):
        return 1
    print("Stream processing completed!")
    return 0


if __name__ == "__main__":
    sys.exit(asyncio.run(main()))
