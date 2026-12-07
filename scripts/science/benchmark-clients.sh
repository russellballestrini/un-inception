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

# Benchmark execution latency across languages (science job: burns idle pool
# capacity with real work). Each language computes fib(30) recursively through
# build/un (HMAC-signed C CLI, credentials from env/accounts.csv - never argv)
# and MUST print 832040. Wrong/missing output is a FAILURE, counted honestly in
# benchmark-results.xml. Transient API errors (429/5xx/timeouts) are retried
# with exponential backoff (2s..60s, max 10 attempts), then FAIL.
#
# test/fib.* only print fib(0..10), too light to benchmark and without 832040,
# so the fib(30) workloads live here.

set -o pipefail

RESULTS_DIR="benchmark-results"
REPORT="benchmark-results.xml"
EXPECTED="832040"
LANGS=(python javascript ruby go rust java)

mkdir -p "$RESULTS_DIR"

xml_escape() {
    sed -e 's/&/\&amp;/g' -e 's/</\&lt;/g' -e 's/>/\&gt;/g' -e 's/"/\&quot;/g'
}

if [ ! -x build/un ]; then
    echo "SKIP: build/un not found (run build-clients.sh first); no benchmark run"
    cat > "$REPORT" << EOF
<?xml version="1.0" encoding="UTF-8"?>
<testsuites>
  <testsuite name="Client Benchmarks" tests="1" failures="0" skipped="1">
    <testcase name="Parallel Execution" classname="science.benchmark">
      <skipped message="build/un not found; benchmark not run"/>
    </testcase>
  </testsuite>
</testsuites>
EOF
    exit 0
fi

fib30_code() {
    case "$1" in
        python)     printf '%s\n' 'def fib(n):' '    return n if n <= 1 else fib(n-1) + fib(n-2)' 'print(fib(30))' ;;
        javascript) printf '%s\n' 'function fib(n) { return n <= 1 ? n : fib(n-1) + fib(n-2); }' 'console.log(fib(30));' ;;
        ruby)       printf '%s\n' 'def fib(n)' '  n <= 1 ? n : fib(n-1) + fib(n-2)' 'end' 'puts fib(30)' ;;
        go)         printf '%s\n' 'package main' 'import "fmt"' 'func fib(n int) int { if n <= 1 { return n }; return fib(n-1) + fib(n-2) }' 'func main() { fmt.Println(fib(30)) }' ;;
        rust)       printf '%s\n' 'fn fib(n: u32) -> u32 { if n <= 1 { n } else { fib(n-1) + fib(n-2) } }' 'fn main() { println!("{}", fib(30)); }' ;;
        java)       printf '%s\n' 'public class Main {' '    static int fib(int n) { return n <= 1 ? n : fib(n-1) + fib(n-2); }' '    public static void main(String[] a) { System.out.println(fib(30)); }' '}' ;;
    esac
}

# Writes $RESULTS_DIR/$LANG.{out,time,status,attempts}
bench_lang() {
    local lang="$1"
    local code out="$RESULTS_DIR/$lang.out"
    local attempt=0 max_retries=10 delay=2 start end
    code=$(fib30_code "$lang")
    while :; do
        start=$(date +%s%N)
        NO_COLOR=1 build/un -s "$lang" "$code" > "$out" 2>&1
        end=$(date +%s%N)
        if sed 's/\x1b\[[0-9;]*m//g' "$out" | grep -qE "^${EXPECTED}[[:space:]]*$"; then
            echo $(( (end - start) / 1000000 )) > "$RESULTS_DIR/$lang.time"
            echo pass > "$RESULTS_DIR/$lang.status"
            break
        fi
        if grep -qiE 'HTTP (429|5[0-9][0-9])|concurrency_limit|rate.limit|bad gateway|service unavailable|gateway timeout|no execution capacity|timed out|ETIMEDOUT|connection (refused|reset)|request failed' "$out" \
           && [ $((attempt + 1)) -lt $max_retries ]; then
            attempt=$((attempt + 1))
            sleep "$delay"
            delay=$((delay * 2)); [ "$delay" -gt 60 ] && delay=60
            continue
        fi
        echo fail > "$RESULTS_DIR/$lang.status"
        break
    done
    echo "$attempt" > "$RESULTS_DIR/$lang.attempts"
}

echo "Benchmarking fib(30) across ${#LANGS[@]} languages in parallel via build/un..."
PIDS=()
for LANG in "${LANGS[@]}"; do
    rm -f "$RESULTS_DIR/$LANG".{out,time,status,attempts}
    bench_lang "$LANG" &
    PIDS+=($!)
done
wait "${PIDS[@]}"

TOTAL_TIME=0
PASSED=0
FAILURES=0
CASES=""
for LANG in "${LANGS[@]}"; do
    STATUS=$(cat "$RESULTS_DIR/$LANG.status" 2>/dev/null || echo fail)
    RETRIES=$(cat "$RESULTS_DIR/$LANG.attempts" 2>/dev/null || echo 0)
    if [ "$STATUS" = "pass" ]; then
        MS=$(cat "$RESULTS_DIR/$LANG.time")
        TOTAL_TIME=$((TOTAL_TIME + MS))
        PASSED=$((PASSED + 1))
        echo "PASS $LANG: ${MS}ms (retries: $RETRIES)"
        CASES="$CASES    <testcase name=\"fib30_$LANG\" classname=\"science.benchmark\" time=\"$(awk "BEGIN{printf \"%.3f\", $MS/1000}")\">
      <system-out>$LANG fib(30)=$EXPECTED in ${MS}ms (retries: $RETRIES)</system-out>
    </testcase>
"
    else
        FAILURES=$((FAILURES + 1))
        echo "FAIL $LANG: expected $EXPECTED (retries: $RETRIES)"
        echo "  --- output ($LANG) ---"
        head -10 "$RESULTS_DIR/$LANG.out" 2>/dev/null || echo "  (no output)"
        DETAIL=$(head -c 2000 "$RESULTS_DIR/$LANG.out" 2>/dev/null | xml_escape)
        CASES="$CASES    <testcase name=\"fib30_$LANG\" classname=\"science.benchmark\">
      <failure message=\"expected $EXPECTED (retries: $RETRIES)\">$DETAIL</failure>
    </testcase>
"
    fi
done

AVG_TIME=0
[ "$PASSED" -gt 0 ] && AVG_TIME=$((TOTAL_TIME / PASSED))

{
    echo '<?xml version="1.0" encoding="UTF-8"?>'
    echo '<testsuites>'
    echo "  <testsuite name=\"Client Benchmarks\" tests=\"${#LANGS[@]}\" failures=\"$FAILURES\">"
    printf '%s' "$CASES"
    echo "    <system-out>Average latency: ${AVG_TIME}ms across $PASSED passing languages</system-out>"
    echo '  </testsuite>'
    echo '</testsuites>'
} > "$REPORT"

echo "Benchmarking complete: $PASSED/${#LANGS[@]} passed, $FAILURES failed, avg ${AVG_TIME}ms"
[ "$FAILURES" -eq 0 ]
