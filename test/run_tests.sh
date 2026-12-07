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

# Test runner for the 'un' CLI client
# Runs all Fibonacci test programs and verifies output
# Automatically delays between tests to respect API rate limits (7 req/min)

set -e

cd "$(dirname "$0")"

# Expected output for fib(0) through fib(10)
EXPECTED="fib(0) = 0
fib(1) = 1
fib(2) = 1
fib(3) = 2
fib(4) = 3
fib(5) = 5
fib(6) = 8
fib(7) = 13
fib(8) = 21
fib(9) = 34
fib(10) = 55"

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# Check if UNSANDBOX auth keys are set (HMAC or legacy)
if [ -z "$UNSANDBOX_PUBLIC_KEY" ] || [ -z "$UNSANDBOX_SECRET_KEY" ]; then
    # Fall back to legacy API key
    if [ -z "$UNSANDBOX_API_KEY" ]; then
        echo -e "${RED}Error: UNSANDBOX authentication not configured${NC}"
        echo "Please set HMAC auth keys:"
        echo "  export UNSANDBOX_PUBLIC_KEY=usk_pub_your_key_here"
        echo "  export UNSANDBOX_SECRET_KEY=usk_sec_your_key_here"
        echo ""
        echo "Or use legacy authentication:"
        echo "  export UNSANDBOX_API_KEY=usk_your_key_here"
        exit 1
    fi
fi

# Locate the un binary: prefer ../build/un (what the root Makefile and
# scripts/test-sdk.sh build and use), then legacy ../un, then un in PATH.
if [ -x "../build/un" ]; then
    UN="../build/un"
elif [ -x "../un" ]; then
    UN="../un"
elif command -v un >/dev/null 2>&1; then
    UN="$(command -v un)"
else
    echo -e "${RED}Error: 'un' binary not found (looked for ../build/un, ../un, and un in PATH)${NC}"
    echo "Please build it first with: scripts/build-clients.sh"
    exit 1
fi

echo "Starting test suite for 'un' CLI client..."
echo ""

TOTAL=0
PASSED=0
FAILED=0
SKIPPED=0
RATE_LIMITED=0
TOTAL_RETRIES=0
REQUEST_COUNT=0
DELAY_SECONDS=9  # 7 requests/minute = ~8.6s between requests, use 9s to be safe
MAX_RETRIES=10

# Arrays to store timing data
declare -a TIMINGS
declare -a LANGUAGES
declare -a STATUSES

# Test all fib.* files
for file in fib.*; do
    TOTAL=$((TOTAL + 1))
    ext="${file##*.}"

    # fib.deno.ts / fib.dotnet.cs auto-detect as typescript / csharp; force the
    # real runtime under test by passing contents inline with -s (mirrors
    # scripts/test-sdk.sh QR dispatch).
    FORCE_LANG=""
    case "$file" in
        fib.deno.ts)   FORCE_LANG="deno" ;;
        fib.dotnet.cs) FORCE_LANG="dotnet" ;;
    esac
    if [ -n "$FORCE_LANG" ]; then
        ext="$FORCE_LANG"
    fi

    echo -n "Testing $file ($ext)... "

    # Add delay after every request (except the first)
    if [ $REQUEST_COUNT -gt 0 ]; then
        echo -n "(waiting ${DELAY_SECONDS}s) "
        sleep $DELAY_SECONDS
    fi
    REQUEST_COUNT=$((REQUEST_COUNT + 1))

    # Run the test with exponential backoff retries on transient/rate-limit errors
    ATTEMPT=0
    RETRY_DELAY=2
    CMD_EXIT=0
    OUTPUT=""
    EXEC_TIME=0
    LAST_WAS_RATE_LIMIT=false

    while [ $ATTEMPT -lt $MAX_RETRIES ]; do
        START_TIME=$(date +%s%N)
        CMD_EXIT=0
        if [ -n "$FORCE_LANG" ]; then
            OUTPUT=$("$UN" -s "$FORCE_LANG" "$(cat "$file")" 2>&1) || CMD_EXIT=$?
        else
            OUTPUT=$("$UN" "$file" 2>&1) || CMD_EXIT=$?
        fi
        END_TIME=$(date +%s%N)
        EXEC_TIME=$(( (END_TIME - START_TIME) / 1000000 ))

        if [ $CMD_EXIT -eq 0 ] && echo "$OUTPUT" | grep -qF "$EXPECTED"; then
            LAST_WAS_RATE_LIMIT=false
            break
        fi

        IS_TRANSIENT=false
        if echo "$OUTPUT" | grep -qiE "rate_limit_exceeded|HTTP 429|concurrency_limit|too many.*concurrent|rate.limit"; then
            IS_TRANSIENT=true
            LAST_WAS_RATE_LIMIT=true
        elif echo "$OUTPUT" | grep -qiE "HTTP 5[0-9][0-9]|server error|internal error|bad gateway|service unavailable|gateway timeout|timeout|timed out|ETIMEDOUT|connection refused|connection reset|ECONNREFUSED"; then
            IS_TRANSIENT=true
            LAST_WAS_RATE_LIMIT=false
        else
            LAST_WAS_RATE_LIMIT=false
        fi

        if [ "$IS_TRANSIENT" = true ]; then
            ATTEMPT=$((ATTEMPT + 1))
            TOTAL_RETRIES=$((TOTAL_RETRIES + 1))
            if [ $ATTEMPT -lt $MAX_RETRIES ]; then
                echo -n "(retry $ATTEMPT/$MAX_RETRIES in ${RETRY_DELAY}s)... "
                sleep $RETRY_DELAY
                RETRY_DELAY=$((RETRY_DELAY * 2))
                if [ $RETRY_DELAY -gt 60 ]; then
                    RETRY_DELAY=60
                fi
                continue
            fi
        fi
        break
    done

    # Verify output matches expected (no soft passes; errors and exhausted rate limits FAIL)
    if [ $CMD_EXIT -eq 0 ] && echo "$OUTPUT" | grep -qF "$EXPECTED"; then
        if [ $ATTEMPT -gt 0 ]; then
            echo -e "${GREEN}PASS${NC} (${EXEC_TIME}ms, after $ATTEMPT retries)"
        else
            echo -e "${GREEN}PASS${NC} (${EXEC_TIME}ms)"
        fi
        PASSED=$((PASSED + 1))
        TIMINGS+=("$EXEC_TIME")
        LANGUAGES+=("$ext")
        STATUSES+=("passed")
    elif [ "$LAST_WAS_RATE_LIMIT" = true ]; then
        echo -e "${RED}FAIL (rate limited after $ATTEMPT retries)${NC} (${EXEC_TIME}ms)"
        echo "  Output: $OUTPUT"
        RATE_LIMITED=$((RATE_LIMITED + 1))
        FAILED=$((FAILED + 1))
        TIMINGS+=("$EXEC_TIME")
        LANGUAGES+=("$ext")
        STATUSES+=("rate_limited")
    else
        echo -e "${RED}FAIL${NC} (${EXEC_TIME}ms, exit=$CMD_EXIT)"
        echo "  Expected:"
        echo "$EXPECTED" | sed 's/^/    /'
        echo "  Got:"
        echo "$OUTPUT" | sed 's/^/    /'
        FAILED=$((FAILED + 1))
        TIMINGS+=("$EXEC_TIME")
        LANGUAGES+=("$ext")
        STATUSES+=("failed")
    fi
done

echo ""
echo "=========================="
echo "Test Results:"
echo "  Total:        $TOTAL"
echo -e "  ${GREEN}Passed:       $PASSED${NC}"
echo -e "  ${RED}Failed:       $FAILED${NC}"
echo -e "  ${YELLOW}Skipped:      $SKIPPED${NC}"
echo -e "  ${YELLOW}Rate Limited: $RATE_LIMITED${NC}"
echo "  Retries:      $TOTAL_RETRIES"
echo "=========================="

if [ $RATE_LIMITED -gt 0 ]; then
    echo ""
    echo -e "${YELLOW}Note: $RATE_LIMITED tests were still rate limited despite delays.${NC}"
    echo "Consider using a higher tier API key for faster testing."
fi

# Generate DOT file for visualization BEFORE exiting
echo ""
echo "Generating timing chart..."

DOT_FILE="timing_chart.dot"
# Unquoted heredoc so $TOTAL expands; this block contains no other $ or backticks.
cat > "$DOT_FILE" << EOF
digraph TimingChart {
    rankdir=LR;
    node [shape=plaintext];

    graph [fontname="monospace", fontsize=10];
    node [fontname="monospace", fontsize=9];

    title [label=<<TABLE BORDER="0" CELLBORDER="0" CELLSPACING="0">
        <TR><TD COLSPAN="2"><B>Unsandbox Language Execution Times</B></TD></TR>
        <TR><TD COLSPAN="2">Fibonacci(10) benchmark across $TOTAL languages</TD></TR>
    </TABLE>>];

    chart [label=<
    <TABLE BORDER="1" CELLBORDER="0" CELLSPACING="0" CELLPADDING="4">
        <TR>
            <TD ALIGN="LEFT"><B>Language</B></TD>
            <TD ALIGN="LEFT"><B>Time (ms)</B></TD>
            <TD ALIGN="LEFT" WIDTH="400"><B>Bar Chart</B></TD>
            <TD ALIGN="LEFT"><B>Status</B></TD>
        </TR>
EOF

# Find max time for scaling
MAX_TIME=0
for time in "${TIMINGS[@]}"; do
    if [ "$time" -gt "$MAX_TIME" ]; then
        MAX_TIME=$time
    fi
done

# Add each language's data
for i in "${!LANGUAGES[@]}"; do
    lang="${LANGUAGES[$i]}"
    time="${TIMINGS[$i]}"
    status="${STATUSES[$i]}"

    # Calculate bar width (max 400 pixels)
    if [ "$MAX_TIME" -gt 0 ]; then
        bar_width=$(( time * 400 / MAX_TIME ))
    else
        bar_width=0
    fi

    # Color based on status
    case "$status" in
        "passed")
            color="#4CAF50"
            status_text="✓ PASS"
            ;;
        "failed")
            color="#F44336"
            status_text="✗ FAIL"
            ;;
        "rate_limited")
            color="#FFC107"
            status_text="⚠ RATE"
            ;;
        "skipped")
            color="#9E9E9E"
            status_text="○ SKIP"
            ;;
    esac

    cat >> "$DOT_FILE" << EOF
        <TR>
            <TD ALIGN="LEFT"><B>$lang</B></TD>
            <TD ALIGN="RIGHT">${time}</TD>
            <TD ALIGN="LEFT"><TABLE BORDER="0" CELLBORDER="0" CELLSPACING="0" CELLPADDING="0"><TR><TD WIDTH="$bar_width" HEIGHT="12" BGCOLOR="$color"></TD></TR></TABLE></TD>
            <TD ALIGN="LEFT"><FONT COLOR="$color">$status_text</FONT></TD>
        </TR>
EOF
done

cat >> "$DOT_FILE" << 'EOF'
    </TABLE>
    >];

    title -> chart [style=invis];
}
EOF

echo "DOT file generated: $DOT_FILE"
echo ""
echo "To generate PNG:"
echo "  dot -Tpng $DOT_FILE -o timing_chart.png"
echo ""
echo "To generate SVG:"
echo "  dot -Tsvg $DOT_FILE -o timing_chart.svg"
echo ""

# Now exit with appropriate status (must pass all tests; zero soft passes)
if [ $FAILED -eq 0 ] && [ $PASSED -eq $TOTAL ] && [ $TOTAL -gt 0 ]; then
    echo -e "${GREEN}All $PASSED/$TOTAL tests passed!${NC}"
    exit 0
else
    echo -e "${RED}Tests failed ($PASSED/$TOTAL passed, $FAILED failed, $RATE_LIMITED rate limited)${NC}"
    exit 1
fi
