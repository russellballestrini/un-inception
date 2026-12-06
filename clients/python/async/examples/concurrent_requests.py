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
Concurrent API requests example - async SDK (real API calls)

Makes several signed requests to our unsandbox API at once with
asyncio.gather(): a get_languages() lookup plus three execute_code() jobs.
Each job parses a canned httpbin.org-style JSON response inside its sandbox
(jobs run zerotrust, so they have no outbound network of their own).

To run:
    export UNSANDBOX_PUBLIC_KEY="your-public-key"
    export UNSANDBOX_SECRET_KEY="your-secret-key"
    python3 concurrent_requests.py
"""

import asyncio
import json
import os
import sys

# Add src to path for development
sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))

try:
    from un_async import execute_code, get_languages, CredentialsError
except ImportError as e:
    print(f"Error: cannot import un_async SDK: {e}", file=sys.stderr)
    print("Install with: pip install aiohttp", file=sys.stderr)
    sys.exit(1)

# Canned bodies shaped like https://httpbin.org responses
RESPONSES = {
    "https://httpbin.org/ip": {"origin": "1.2.3.4"},
    "https://httpbin.org/user-agent": {"user-agent": "un-async"},
    "https://httpbin.org/headers": {"headers": {"Host": "httpbin.org"}},
}


async def run_request(num: int, url: str, body: dict) -> bool:
    """Parse a JSON response inside unsandbox & echo one key back."""
    key = next(iter(body))
    code = (
        "import json\n"
        f"data = json.loads({json.dumps(json.dumps(body))})\n"
        f"print({url!r}, json.dumps(data[{key!r}]))\n"
    )
    result = await execute_code("python", code)
    stdout = (result.get("stdout") or "").strip()
    print(f"[request-{num}] exit_code={result.get('exit_code')} {stdout}")
    return result.get("exit_code") == 0 and stdout == f"{url} {json.dumps(body[key])}"


async def main() -> int:
    """Execute several API requests concurrently."""
    print(f"Starting {len(RESPONSES) + 1} concurrent API requests...")
    try:
        langs, *checks = await asyncio.gather(
            get_languages(),
            *(run_request(i, url, body) for i, (url, body) in enumerate(RESPONSES.items(), 1)),
        )
    except CredentialsError as e:
        print(f"Error: missing credentials: {e}", file=sys.stderr)
        return 1
    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1

    print(f"[languages] {len(langs)} languages available")
    if "python" not in langs or not all(checks):
        print("Error: one or more requests returned unexpected results", file=sys.stderr)
        return 1
    print("All requests completed successfully!")
    return 0


if __name__ == "__main__":
    sys.exit(asyncio.run(main()))
