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
HTTP request example - sync SDK (real API calls)

Our sync SDK speaks HTTP through the `requests` library. This example makes
real requests to our unsandbox API:
1. health_check()   - unauthenticated GET /health
2. get_languages()  - HMAC-signed GET /languages
3. execute_code()   - HMAC-signed POST /execute, parsing a JSON body in a sandbox

Exits 1 on import, credential, or verification errors.

To run:
    export UNSANDBOX_PUBLIC_KEY="your-public-key"
    export UNSANDBOX_SECRET_KEY="your-secret-key"
    python3 http_request.py
"""

import os
import sys

# Add src to path for development
sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))

try:
    import requests  # noqa: F401  (our sync SDK's HTTP transport)
    from un import execute_code, get_languages, health_check, last_error, CredentialsError
except ImportError as e:
    print(f"Error: cannot import un SDK / requests: {e}", file=sys.stderr)
    print("Install with: pip install requests", file=sys.stderr)
    sys.exit(1)

PARSE_CODE = """
import json
response = '{"origin": "1.2.3.4", "status": 200}'
data = json.loads(response)
print(f"Status Code: {data['status']}")
print(f"Origin: {data['origin']}")
"""


def main() -> int:
    print("Executing HTTP requests against our API...")
    if not health_check():
        print(f"Error: {last_error()}", file=sys.stderr)
        return 1
    print("GET /health: OK")

    try:
        languages = get_languages()
        print(f"GET /languages: {len(languages)} languages")
        if "python" not in languages:
            print("Error: python missing from /languages", file=sys.stderr)
            return 1
        result = execute_code("python", PARSE_CODE)
    except CredentialsError as e:
        print(f"Error: missing credentials: {e}", file=sys.stderr)
        return 1
    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1

    stdout = (result.get("stdout") or "").strip()
    print("\n=== STDOUT ===")
    print(stdout)
    if result.get("exit_code") != 0 or "Status Code: 200" not in stdout:
        print(f"Error: unexpected result: {result}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
