#!/bin/bash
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

# Validate all SDK examples by executing them through unsandbox.
#
# Thin wrapper around scripts/validate-examples.sh, which is the single source
# of truth: it routes each example to its real language, signs requests with
# HMAC (UNSANDBOX_PUBLIC_KEY/UNSANDBOX_SECRET_KEY, secret never in argv),
# retries transient errors (honoring Retry-After on 429), and writes
# science-results.xml / science-results/. A duplicate implementation here used
# to send Python code to py/js/rb with the legacy API key and was always wrong.

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
exec bash "$SCRIPT_DIR/../validate-examples.sh" "$@"
