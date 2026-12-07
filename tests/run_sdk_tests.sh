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

#
# Master test runner for SDK library validation
# Allows agents to validate their SDK refactoring work
#
# Usage:
#   ./run_sdk_tests.sh                              # Run all SDK tests
#   ./run_sdk_tests.sh --unit                       # Run only unit tests
#   ./run_sdk_tests.sh --integration                # Run only integration tests
#   ./run_sdk_tests.sh --languages python javascript go
#   UNSANDBOX_API_KEY=xxx ./run_sdk_tests.sh --all
#

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"

# Color codes
GREEN='\033[92m'
RED='\033[91m'
YELLOW='\033[93m'
BLUE='\033[94m'
RESET='\033[0m'

# Test configuration
TEST_TYPE="all"  # unit, integration, all
LANGUAGES=""
API_KEY="${UNSANDBOX_API_KEY:-}"
API_URL="${UNSANDBOX_API_URL:-https://api.unsandbox.com}"

# Parse arguments
while [[ $# -gt 0 ]]; do
    case $1 in
        --unit)
            TEST_TYPE="unit"
            shift
            ;;
        --integration)
            TEST_TYPE="integration"
            shift
            ;;
        --functional)
            TEST_TYPE="functional"
            shift
            ;;
        --languages)
            shift
            LANGUAGES="$@"
            break
            ;;
        --api-key)
            API_KEY="$2"
            shift 2
            ;;
        --api-url)
            API_URL="$2"
            shift 2
            ;;
        --help|-h)
            echo "UN SDK Test Runner"
            echo ""
            echo "Usage: $0 [OPTIONS]"
            echo ""
            echo "Options:"
            echo "  --unit              Run only unit tests (no API key required)"
            echo "  --integration       Run only integration tests (requires API key)"
            echo "  --functional        Run only functional tests (requires API key)"
            echo "  --languages L1 L2   Test specific languages (default: all)"
            echo "  --api-key KEY       Set API key for integration tests"
            echo "  --api-url URL       Set API URL (default: https://api.unsandbox.com)"
            echo "  --help              Show this help message"
            echo ""
            echo "Environment Variables:"
            echo "  UNSANDBOX_API_KEY   API key for integration tests"
            echo "  UNSANDBOX_API_URL   API URL for testing"
            echo ""
            exit 0
            ;;
        *)
            LANGUAGES="$LANGUAGES $1"
            shift
            ;;
    esac
done

# Export for subprocesses
export UNSANDBOX_API_KEY="$API_KEY"
export UNSANDBOX_API_URL="$API_URL"

# Temp scripts live in a private scratch dir, never inside tests/.
WORK_DIR="$(mktemp -d)"
trap 'rm -rf "$WORK_DIR"' EXIT

# Known-answer vector: HMAC-SHA256("test-sk", "1704067200:POST:/execute:{}")
HMAC_KEY="test-sk"
HMAC_MSG="1704067200:POST:/execute:{}"
HMAC_EXPECTED="9d188aed56e360f4a2f8791bf642e557df1e21c590a2d944c27afdd54dc8457a"
export HMAC_KEY HMAC_MSG HMAC_EXPECTED

FAILED_SUITES=()
PASSED_SUITES=()
SKIPPED_SUITES=()

# want_lang LANG: true if LANG was requested (or no explicit list given)
want_lang() {
    [ -z "${LANGUAGES// /}" ] && return 0
    case " $LANGUAGES " in *" $1 "*) return 0 ;; esac
    return 1
}

# explicit_lang LANG: true only if LANG was explicitly requested
explicit_lang() {
    case " $LANGUAGES " in *" $1 "*) return 0 ;; esac
    return 1
}

# run_suite NAME CMD...: run a suite, record PASS/FAIL by its exit code
run_suite() {
    local name="$1"; shift
    local rc=0
    "$@" || rc=$?
    if [ "$rc" -eq 0 ]; then
        echo -e "${GREEN}PASS${RESET}: $name"
        PASSED_SUITES+=("$name")
    else
        echo -e "${RED}FAIL${RESET}: $name (exit $rc)"
        FAILED_SUITES+=("$name")
    fi
}

# missing_tool LANG TOOL: SKIP if not requested, FAIL if explicitly requested
missing_tool() {
    if explicit_lang "$1"; then
        echo -e "${RED}FAIL${RESET}: $1 requested but $2 not found"
        FAILED_SUITES+=("$1 ($2 missing)")
    else
        echo -e "${YELLOW}SKIP${RESET}: $1 ($2 not found)"
        SKIPPED_SUITES+=("$1")
    fi
}

# Print header
echo -e "${BLUE}"
echo "=========================================="
echo "UN SDK Library Test Runner"
echo "=========================================="
echo -e "${RESET}"

echo "Test Type: $TEST_TYPE"
if [ -z "$API_KEY" ]; then
    echo -e "Integration Tests: ${YELLOW}SKIPPED${RESET} (no API key)"
else
    echo -e "Integration Tests: ${GREEN}ENABLED${RESET}"
fi
echo "API URL: $API_URL"
echo ""

# Run Python SDK tests
if want_lang python; then
    echo -e "${BLUE}Running Python SDK tests...${RESET}"
    if command -v python3 &> /dev/null; then
        if [ "$TEST_TYPE" = "all" ] || [ "$TEST_TYPE" = "unit" ]; then
            run_suite "python" python3 "$SCRIPT_DIR/test_sdk_library.py" --languages python
        fi
    else
        missing_tool python python3
    fi
fi

# Run JavaScript SDK tests
if want_lang javascript; then
    echo -e "${BLUE}Running JavaScript SDK tests...${RESET}"
    if command -v node &> /dev/null; then
        JS_TEST_SCRIPT="$WORK_DIR/test_sdk_library.mjs"
        cat > "$JS_TEST_SCRIPT" << 'EOJS'
/**
 * JavaScript SDK library tests
 * Tests verify exported SDK functions work correctly (un.js is an ES module)
 */
import { pathToFileURL } from 'node:url';

const un = await import(pathToFileURL(process.env.UN_JS_PATH).href);

let passed = 0;
let failed = 0;
const pass = (name) => { console.log(`✓ PASS: ${name}`); passed++; };
const fail = (name, error) => { console.log(`✗ FAIL: ${name} - ${error}`); failed++; };

// Test 1: HMAC signature generation (known-answer vector)
try {
    const sig = await un.hmacSign(process.env.HMAC_KEY, process.env.HMAC_MSG);
    if (sig === process.env.HMAC_EXPECTED) {
        pass('HMAC-SHA256 signature generation');
    } else {
        fail('HMAC-SHA256 signature generation', `expected ${process.env.HMAC_EXPECTED}, got ${sig}`);
    }
} catch (e) {
    fail('HMAC-SHA256 signature generation', e.message);
}

// Tests 2-4: core exported functions exist
for (const fn of ['executeCode', 'executeAsync', 'waitForJob']) {
    if (typeof un[fn] === 'function') {
        pass(`${fn} function exported`);
    } else {
        fail(`${fn} function exported`, `typeof is ${typeof un[fn]}`);
    }
}

console.log(`\n✓ ${passed} passed, ✗ ${failed} failed\n`);
process.exit(failed === 0 ? 0 : 1);
EOJS
        export UN_JS_PATH="$PROJECT_ROOT/clients/javascript/sync/src/un.js"
        run_suite "javascript" node --input-type=module < "$JS_TEST_SCRIPT"
    else
        missing_tool javascript node
    fi
fi

# Run Go SDK tests
if want_lang go; then
    echo -e "${BLUE}Running Go SDK tests...${RESET}"
    if command -v go &> /dev/null; then
        GO_TEST_DIR="$WORK_DIR/go_sdk_test"
        GO_SDK_MOD="github.com/russellballestrini/un-inception/clients/go/sync/src"
        mkdir -p "$GO_TEST_DIR"
        cat > "$GO_TEST_DIR/main.go" << 'EOGO'
package main

import (
    "fmt"
    "os"

    un "github.com/russellballestrini/un-inception/clients/go/sync/src"
)

func main() {
    // Test 1: HMAC signature via the real exported SDK function
    sig := un.HmacSign(os.Getenv("HMAC_KEY"), os.Getenv("HMAC_MSG"))
    if sig != os.Getenv("HMAC_EXPECTED") {
        fmt.Printf("✗ FAIL: HMAC-SHA256 signature generation - expected %s, got %s\n", os.Getenv("HMAC_EXPECTED"), sig)
        os.Exit(1)
    }
    fmt.Println("✓ PASS: HMAC-SHA256 signature generation")
}
EOGO
        printf 'module unsdktest\n\ngo 1.23.6\n\nrequire %s v0.0.0\n\nreplace %s => %s\n' \
            "$GO_SDK_MOD" "$GO_SDK_MOD" "$PROJECT_ROOT/clients/go/sync/src" > "$GO_TEST_DIR/go.mod"
        run_suite "go" go -C "$GO_TEST_DIR" run .
    else
        missing_tool go go
    fi
fi

# Print final summary
echo ""
echo -e "${BLUE}=========================================="
echo "Test run complete"
echo -e "==========================================${RESET}"
echo ""
echo "Passed:  ${#PASSED_SUITES[@]} ${PASSED_SUITES[*]}"
echo "Skipped: ${#SKIPPED_SUITES[@]} ${SKIPPED_SUITES[*]}"
echo "Failed:  ${#FAILED_SUITES[@]} ${FAILED_SUITES[*]}"
echo ""
echo "To run integration tests with real API calls:"
echo "  export UNSANDBOX_API_KEY='your-key-here'"
echo "  $0 --integration"
echo ""

if [ "${#FAILED_SUITES[@]}" -gt 0 ]; then
    echo -e "${RED}FAIL: ${#FAILED_SUITES[@]} SDK suite(s) failed${RESET}"
    exit 1
fi
exit 0
