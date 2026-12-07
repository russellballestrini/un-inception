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
# This software contributes to that vision by enabling code execution across all supported languages (44) through a unified interface, accessible to all.
# Code is seeds to sprout on any abandoned technology.

# Inception test: Use un (C CLI) to test SDKs AND API endpoints through unsandbox
#
# Pattern: build/un → unsandbox API → SDK/code → unsandbox API → result
#
# Tests:
#   1. SDK loads and runs in sandbox
#   2. Execute endpoint with various flags
#   3. Languages endpoint
#   4. Sessions lifecycle (create, list, execute, destroy)
#   5. Services lifecycle (create, list, info, logs, destroy)
#   6. Snapshots endpoint
#   7. Images endpoint
#   8. Key validation
#   9. QR code generation (native library)
#
# Usage:
#   test-sdk.sh LANGUAGE   Language-specific tests only (exec_basic,
#                          languages_contains_LANG, sdk_exists,
#                          exec_sdk_inception, qr_generate). Creates no services.
#   test-sdk.sh --shared   Language-independent tests, run ONCE per pipeline
#                          (exec_env, exec_file, exec_network, languages_list,
#                          session_list/info, service lifecycle, snapshot_list,
#                          image_list, key_validate). Results: test-results-shared/
#
# Language-independent tests used to run in every language job, which meant
# 46 jobs each holding a service open at once against a single CI key and
# hitting HTTP 429 concurrency_limit_reached. They exercise build/un (C), not
# the SDK under test, so running them once loses no coverage.

# Don't use set -e - we need to continue on test failures to generate report
# set -e

MODE="lang"
if [ "$1" = "--shared" ] || [ "$1" = "shared" ]; then
    MODE="shared"
    LANG="shared"
else
    LANG=${1:-python}
fi
RESULTS_DIR="test-results-$LANG"
mkdir -p "$RESULTS_DIR"

# Service created by the shared lifecycle test. The EXIT trap destroys it if
# we exit early (job timeout, cancel, crash) so it doesn't hold a slot.
SERVICE_ID=""
cleanup_service() {
    if [ -n "$SERVICE_ID" ] && [ -x build/un ]; then
        echo "Cleanup: destroying service $SERVICE_ID"
        timeout 60 build/un service --destroy "$SERVICE_ID" >/dev/null 2>&1 || true
        SERVICE_ID=""
    fi
}
trap cleanup_service EXIT
# Turn INT/TERM (GitLab cancel/timeout) into a normal exit so the EXIT trap runs
trap 'exit 130' INT
trap 'exit 143' TERM

# Jittered exponential backoff that honors server "Retry after N" hints.
# Sleeps 50-100% of the current delay (so parallel jobs fall out of lockstep),
# but never less than the server's retry-after, plus up to 50% jitter on top.
#   backoff_sleep DELAY OUTPUT_FILE
backoff_sleep() {
    local delay="$1"
    local output_file="$2"
    local sleep_for=$(( delay / 2 + RANDOM % (delay / 2 + 1) ))
    local retry_after
    retry_after=$(grep -oiE 'retry[ _-]after"?[: ]*[0-9]+' "$output_file" 2>/dev/null \
        | grep -oE '[0-9]+' | head -1)
    if [ -n "$retry_after" ] && [ "$retry_after" -gt 0 ] 2>/dev/null; then
        # Bound absurd hints so a bad header can't stall a job forever
        [ "$retry_after" -gt 300 ] && retry_after=300
        local hinted=$(( retry_after + RANDOM % (retry_after / 2 + 1) ))
        [ "$hinted" -gt "$sleep_for" ] && sleep_for=$hinted
    fi
    [ "$sleep_for" -lt 1 ] && sleep_for=1
    echo -n "(sleep ${sleep_for}s)... "
    sleep "$sleep_for"
}

# Next exponential backoff delay: double, cap at 60s
next_delay() {
    local d=$(( $1 * 2 ))
    [ "$d" -gt 60 ] && d=60
    echo "$d"
}

# Map API language name to SDK file path
get_sdk_file() {
    case "$1" in
        python)      echo "clients/python/sync/src/un.py" ;;
        javascript)  echo "clients/javascript/sync/src/un.js" ;;
        typescript)  echo "clients/typescript/sync/src/un.ts" ;;
        ruby)        echo "clients/ruby/sync/src/un.rb" ;;
        php)         echo "clients/php/sync/src/un.php" ;;
        perl)        echo "clients/perl/sync/src/un.pl" ;;
        lua)         echo "clients/lua/sync/src/un.lua" ;;
        bash)        echo "clients/bash/sync/src/un.sh" ;;
        r)           echo "clients/r/sync/src/un.r" ;;
        awk)         echo "clients/awk/sync/src/un.awk" ;;
        tcl)         echo "clients/tcl/sync/src/un.tcl" ;;
        scheme)      echo "clients/scheme/sync/src/un.scm" ;;
        commonlisp)  echo "clients/lisp/sync/src/un.lisp" ;;
        lisp)        echo "clients/lisp/sync/src/un.lisp" ;;
        clojure)     echo "clients/clojure/sync/src/un.clj" ;;
        elixir)      echo "clients/elixir/sync/src/un.ex" ;;
        erlang)      echo "clients/erlang/sync/src/un.erl" ;;
        groovy)      echo "clients/groovy/sync/src/un.groovy" ;;
        raku)        echo "clients/raku/sync/src/un.raku" ;;
        julia)       echo "clients/julia/sync/src/un.jl" ;;
        dart)        echo "clients/dart/sync/src/un.dart" ;;
        prolog)      echo "clients/prolog/sync/src/un.pro" ;;
        forth)       echo "clients/forth/sync/src/un.forth" ;;
        powershell)  echo "clients/powershell/sync/src/un.ps1" ;;
        objc)        echo "clients/objective-c/sync/src/un.m" ;;
        v)           echo "clients/v/sync/src/un.v" ;;
        go)          echo "clients/go/sync/src/un.go" ;;
        rust)        echo "clients/rust/sync/src/lib.rs" ;;
        c)           echo "clients/c/src/un.c" ;;
        cpp)         echo "clients/cpp/sync/src/un.cpp" ;;
        java)        echo "clients/java/sync/src/Un.java" ;;
        kotlin)      echo "clients/kotlin/sync/src/un.kt" ;;
        swift)       echo "clients/swift/sync/src/un.swift" ;;
        csharp)      echo "clients/csharp/sync/src/Un.cs" ;;
        dotnet)      echo "clients/dotnet/sync/src/Un.cs" ;;
        fsharp)      echo "clients/fsharp/sync/src/un.fs" ;;
        haskell)     echo "clients/haskell/sync/src/un.hs" ;;
        ocaml)       echo "clients/ocaml/sync/src/un.ml" ;;
        d)           echo "clients/d/sync/src/un.d" ;;
        nim)         echo "clients/nim/sync/src/un.nim" ;;
        zig)         echo "clients/zig/sync/src/un.zig" ;;
        crystal)     echo "clients/crystal/sync/src/un.cr" ;;
        fortran)     echo "clients/fortran/sync/src/un.f90" ;;
        cobol)       echo "clients/cobol/sync/src/un.cob" ;;
        deno)        echo "clients/typescript/sync/src/un.ts" ;;
        *)           echo "clients/$1/sync/src/un.NOTFOUND" ;;
    esac
}

# Language-specific "hello world" commands
get_hello_code() {
    case "$1" in
        python|python3)   echo 'print("test-ok")' ;;
        javascript|typescript|deno) echo 'console.log("test-ok")' ;;
        ruby)             echo 'puts "test-ok"' ;;
        php)              echo '<?php echo "test-ok";' ;;
        perl|raku)        echo 'print "test-ok\n";' ;;
        lua)              echo 'print("test-ok")' ;;
        bash)             echo 'echo "test-ok"' ;;
        r)                echo 'cat("test-ok\n")' ;;
        awk)              echo 'BEGIN { print "test-ok" }' ;;
        tcl)              echo 'puts "test-ok"' ;;
        scheme)           echo '(display "test-ok") (newline)' ;;
        lumbda)           echo '(display "test-ok") (newline)' ;;
        commonlisp|lisp)  echo '(format t "test-ok~%")' ;;
        clojure)          echo '(println "test-ok")' ;;
        elixir)           echo 'IO.puts "test-ok"' ;;
        # escript runs main/1; leading comment line: escript reads line 1 as a
        # header, and un would take a leading "-module" for an option.
        erlang)           echo '%% hello
main(_) -> io:format("test-ok~n").' ;;
        groovy)           echo 'println "test-ok"' ;;
        julia)            echo 'println("test-ok")' ;;
        prolog)           echo ':- write("test-ok"), nl, halt.' ;;
        forth)            echo '.( test-ok) cr bye' ;;
        powershell)       echo 'Write-Output "test-ok"' ;;
        go)               echo 'package main; import "fmt"; func main() { fmt.Println("test-ok") }' ;;
        rust)             echo 'fn main() { println!("test-ok"); }' ;;
        c)                echo '#include <stdio.h>
int main() { printf("test-ok\n"); return 0; }' ;;
        cpp)              echo '#include <iostream>
int main() { std::cout << "test-ok" << std::endl; return 0; }' ;;
        java)             echo 'public class Main { public static void main(String[] args) { System.out.println("test-ok"); } }' ;;
        kotlin)           echo 'fun main() { println("test-ok") }' ;;
        swift)            echo 'print("test-ok")' ;;
        csharp)           echo 'class P{static void Main(){System.Console.WriteLine("test-ok");}}' ;;
        dotnet)           echo 'Console.WriteLine("test-ok");' ;;
        fsharp)           echo 'printfn "test-ok"' ;;
        haskell)          echo 'main = putStrLn "test-ok"' ;;
        ocaml)            echo 'print_endline "test-ok"' ;;
        d)                echo 'import std.stdio; void main() { writeln("test-ok"); }' ;;
        nim)              echo 'echo "test-ok"' ;;
        zig)              echo 'const std = @import("std"); pub fn main() void { std.debug.print("test-ok\n", .{}); }' ;;
        crystal)          echo 'puts "test-ok"' ;;
        fortran)          echo 'program main
      print *, "test-ok"
      end program main' ;;
        cobol)            echo 'IDENTIFICATION DIVISION. PROGRAM-ID. HELLO. PROCEDURE DIVISION. DISPLAY "test-ok". STOP RUN.' ;;
        objc)             echo '#import <Foundation/Foundation.h>
int main() { NSLog(@"test-ok"); return 0; }' ;;
        dart)             echo 'void main() { print("test-ok"); }' ;;
        v)                echo 'fn main() { println("test-ok") }' ;;
        # No guessed fallback: an unknown language gets no snippet and
        # exec_basic FAILS loudly instead of running Python-ish code.
        *)                echo '' ;;
    esac
}

# Map language to QR code test file
get_qr_file() {
    case "$1" in
        python)      echo "test/qr.py" ;;
        javascript)  echo "test/qr.js" ;;
        typescript)  echo "test/qr.ts" ;;
        ruby)        echo "test/qr.rb" ;;
        php)         echo "test/qr.php" ;;
        perl)        echo "test/qr.pl" ;;
        lua)         echo "test/qr.lua" ;;
        bash)        echo "test/qr.sh" ;;
        r)           echo "test/qr.r" ;;
        awk)         echo "test/qr.awk" ;;
        tcl)         echo "test/qr.tcl" ;;
        scheme)      echo "test/qr.scm" ;;
        commonlisp)  echo "test/qr.lisp" ;;
        lisp)        echo "test/qr.lisp" ;;
        clojure)     echo "test/qr.clj" ;;
        elixir)      echo "test/qr.ex" ;;
        erlang)      echo "test/qr.erl" ;;
        groovy)      echo "test/qr.groovy" ;;
        raku)        echo "test/qr.raku" ;;
        julia)       echo "test/qr.jl" ;;
        dart)        echo "test/qr.dart" ;;
        prolog)      echo "test/qr.pro" ;;
        forth)       echo "test/qr.forth" ;;
        powershell)  echo "test/qr.ps1" ;;
        objc)        echo "test/qr.m" ;;
        v)           echo "test/qr.v" ;;
        go)          echo "test/qr.go" ;;
        rust)        echo "test/qr.rs" ;;
        c)           echo "test/qr.c" ;;
        cpp)         echo "test/qr.cpp" ;;
        java)        echo "test/qr.java" ;;
        kotlin)      echo "test/qr.kt" ;;
        csharp)      echo "test/qr.cs" ;;
        dotnet)      echo "test/qr.dotnet.cs" ;;
        fsharp)      echo "test/qr.fs" ;;
        haskell)     echo "test/qr.hs" ;;
        ocaml)       echo "test/qr.ml" ;;
        d)           echo "test/qr.d" ;;
        nim)         echo "test/qr.nim" ;;
        zig)         echo "test/qr.zig" ;;
        crystal)     echo "test/qr.cr" ;;
        fortran)     echo "test/qr.f90" ;;
        cobol)       echo "test/qr.cob" ;;
        lumbda)      echo "test/qr.lsp" ;;
        deno)        echo "test/qr.deno.ts" ;;
        *)           echo "" ;;
    esac
}

if [ "$MODE" = "shared" ]; then
    SDK_FILE=""
    echo "=== Functional Tests: shared (language-independent) ==="
else
    SDK_FILE=$(get_sdk_file "$LANG")
    echo "=== Functional Tests: $LANG ==="
    echo "SDK: $SDK_FILE"
fi
echo ""

# Check if un CLI exists
if [ ! -x "build/un" ]; then
    echo "ERROR: build/un not found. Run build-clients.sh first."
    exit 1
fi

# Runtime tests (exec_basic, languages_contains_$LANG, qr_generate) run for
# every API language whether or not an SDK exists in clients/. Only sdk_exists
# and exec_sdk_inception need an SDK file; without one they are SKIPPED (not
# applicable), never passed.
SDK_PRESENT=false
if [ "$MODE" = "lang" ]; then
    if [ -f "$SDK_FILE" ]; then
        SDK_PRESENT=true
    else
        echo "NOTE: no SDK file for $LANG ($SDK_FILE) - runtime tests only"
    fi
fi

START_TIME=$(date +%s.%N)

# Track test results
declare -A TEST_RESULTS
declare -A TEST_SKIP_REASONS
TOTAL_TESTS=0
FAILURES=0
SKIPPED=0

# Track transient errors for API health monitoring
# SCIENTIFIC INTEGRITY: We track these to understand API reliability over time
TOTAL_RETRIES=0
RETRIES_429=0      # Rate limiting
RETRIES_5XX=0      # Server errors
RETRIES_TIMEOUT=0  # Timeouts
RETRIES_CONN=0     # Connection issues
declare -A TEST_RETRIES  # Track retries per test

# Helper to run test and record result
# Retries on ALL transient errors (429, 5xx, timeouts) with exponential backoff
# SCIENTIFIC INTEGRITY: Tests must PASS, FAIL, or SKIP - never lie with soft passes
run_test() {
    local test_name="$1"
    local test_cmd="$2"
    local success_pattern="$3"
    local output_file="$RESULTS_DIR/${test_name}.txt"
    local max_retries=10
    local retry_delay=2
    local attempt=0
    local retried=false

    echo -n "Test: $test_name... "
    TOTAL_TESTS=$((TOTAL_TESTS + 1))

    while [ $attempt -lt $max_retries ]; do
        if eval "$test_cmd" > "$output_file" 2>&1; then
            if [ -n "$success_pattern" ]; then
                if grep -qiE "$success_pattern" "$output_file"; then
                    TEST_RESULTS["$test_name"]="pass"
                    [ $attempt -gt 0 ] && TEST_RETRIES["$test_name"]=$attempt
                    if [ "$retried" = true ]; then
                        echo "PASS (after $attempt retries)"
                    else
                        echo "PASS"
                    fi
                    return 0
                fi
            else
                # No pattern required, just check non-empty output
                if [ -s "$output_file" ]; then
                    TEST_RESULTS["$test_name"]="pass"
                    [ $attempt -gt 0 ] && TEST_RETRIES["$test_name"]=$attempt
                    if [ "$retried" = true ]; then
                        echo "PASS (after $attempt retries)"
                    else
                        echo "PASS"
                    fi
                    return 0
                fi
            fi
        fi

        # Check for transient errors that should trigger retry
        # Track error type for API health monitoring
        local error_type=""
        if grep -qiE "HTTP 429|concurrency_limit|too many.*concurrent|rate.limit" "$output_file" 2>/dev/null; then
            error_type="429"
            RETRIES_429=$((RETRIES_429 + 1))
        elif grep -qiE "HTTP 5[0-9][0-9]|server error|internal error|bad gateway|service unavailable|gateway timeout|no execution capacity" "$output_file" 2>/dev/null; then
            error_type="5xx"
            RETRIES_5XX=$((RETRIES_5XX + 1))
        elif grep -qiE "timeout|timed out|ETIMEDOUT" "$output_file" 2>/dev/null; then
            error_type="timeout"
            RETRIES_TIMEOUT=$((RETRIES_TIMEOUT + 1))
        elif grep -qiE "connection refused|connection reset|ECONNREFUSED|request failed" "$output_file" 2>/dev/null; then
            error_type="connection"
            RETRIES_CONN=$((RETRIES_CONN + 1))
        fi

        if [ -n "$error_type" ]; then
            attempt=$((attempt + 1))
            retried=true
            TOTAL_RETRIES=$((TOTAL_RETRIES + 1))
            if [ $attempt -lt $max_retries ]; then
                echo -n "($error_type retry $attempt/$max_retries)... "
                backoff_sleep "$retry_delay" "$output_file"
                retry_delay=$(next_delay "$retry_delay")
                continue
            fi
        else
            # No error detected, but output didn't match expected pattern
            # This can happen when API returns 200 but service isn't ready yet
            # Retry a few times for service operations
            if [ $attempt -lt 5 ]; then
                attempt=$((attempt + 1))
                retried=true
                echo -n "(no-match retry $attempt/5)... "
                sleep 3
                continue
            fi
        fi

        # Exhausted retries, break out of loop
        break
    done

    # If we exhausted retries on transient errors, that's still a FAIL
    # We don't lie about test results - if we couldn't verify, it failed
    TEST_RESULTS["$test_name"]="fail"
    [ $attempt -gt 0 ] && TEST_RETRIES["$test_name"]=$attempt
    FAILURES=$((FAILURES + 1))
    if [ "$retried" = true ]; then
        echo "FAIL (after $attempt retries)"
    else
        echo "FAIL"
    fi
    # Show full error context: HTTP status, error messages, and first lines of output
    echo "  --- Failure output ($test_name) ---"
    grep -iE "HTTP [0-9]{3}|error|Error|status|failed|refused|timeout" "$output_file" 2>/dev/null | head -5 || true
    echo "  --- First 5 lines ---"
    head -5 "$output_file" 2>/dev/null || echo "(no output)"
    echo "  ---"
    return 0  # Always return success to continue test execution
}

# Record a test as SKIPPED (not applicable). Reported as <skipped/> in JUnit;
# never counted as a pass.
skip_test() {
    local test_name="$1"
    local reason="$2"
    echo "Test: $test_name... SKIP ($reason)"
    TOTAL_TESTS=$((TOTAL_TESTS + 1))
    SKIPPED=$((SKIPPED + 1))
    TEST_RESULTS["$test_name"]="skip"
    TEST_SKIP_REASONS["$test_name"]="$reason"
}

# Output signatures of a broken SDK run (syntax/load/compile/runtime errors,
# argv limits, API errors). Any of these fails exec_sdk_inception even if a
# usage banner also appears.
INCEPTION_ERROR_PATTERN='SyntaxError|Argument list too long|not package main|Traceback \(most recent|NameError|LoadError|compilation failed|[Ee]rror:|panic:|Unhandled exception|uncaught|can.t find package|cannot find|HTTP [45][0-9][0-9]'

# Run the SDK file inside unsandbox with no arguments (the /execute API takes
# no argv). A CLI given no arguments prints its usage banner and, by
# convention, may exit 0, 1, or 2 (argparse uses 2). Exit status alone cannot
# tell "printed usage" from "crashed", so we check the output:
#   PASS: exit 0-2 AND usage/help text present AND no error signature.
#   Anything else (exit >2, error signature, no banner) is retried on
#   transient API errors and otherwise FAILS.
run_inception_test() {
    local test_name="$1"
    local test_cmd="$2"
    local output_file="$RESULTS_DIR/${test_name}.txt"
    local max_retries=10
    local retry_delay=2
    local attempt=0
    local rc

    echo -n "Test: $test_name... "
    TOTAL_TESTS=$((TOTAL_TESTS + 1))

    while :; do
        eval "$test_cmd" > "$output_file" 2>&1
        rc=$?
        if ! grep -qE "$INCEPTION_ERROR_PATTERN" "$output_file"; then
            if { [ "$rc" -eq 0 ] && grep -qiE "usage|help|unsandbox|version" "$output_file"; } || \
               { [ "$rc" -ge 1 ] && [ "$rc" -le 2 ] && grep -qiE "usage" "$output_file"; }; then
                TEST_RESULTS["$test_name"]="pass"
                [ $attempt -gt 0 ] && TEST_RETRIES["$test_name"]=$attempt
                if [ "$rc" -eq 0 ]; then echo -n "PASS"; else echo -n "PASS (usage banner, exit $rc)"; fi
                [ $attempt -gt 0 ] && echo " (after $attempt retries)" || echo ""
                return 0
            fi
        fi

        local error_type=""
        if grep -qiE "HTTP 429|concurrency_limit|too many.*concurrent|rate.limit" "$output_file"; then
            error_type="429"; RETRIES_429=$((RETRIES_429 + 1))
        elif grep -qiE "HTTP 5[0-9][0-9]|bad gateway|service unavailable|gateway timeout|no execution capacity" "$output_file"; then
            error_type="5xx"; RETRIES_5XX=$((RETRIES_5XX + 1))
        elif grep -qiE "timed out|ETIMEDOUT|Operation timed out" "$output_file"; then
            error_type="timeout"; RETRIES_TIMEOUT=$((RETRIES_TIMEOUT + 1))
        elif grep -qiE "connection refused|connection reset|ECONNREFUSED|request failed" "$output_file"; then
            error_type="connection"; RETRIES_CONN=$((RETRIES_CONN + 1))
        fi
        if [ -z "$error_type" ]; then
            break  # Deterministic SDK result: retrying won't change it
        fi
        attempt=$((attempt + 1))
        TOTAL_RETRIES=$((TOTAL_RETRIES + 1))
        [ $attempt -ge $max_retries ] && break
        echo -n "($error_type retry $attempt/$max_retries)... "
        backoff_sleep "$retry_delay" "$output_file"
        retry_delay=$(next_delay "$retry_delay")
    done

    TEST_RESULTS["$test_name"]="fail"
    [ $attempt -gt 0 ] && TEST_RETRIES["$test_name"]=$attempt
    FAILURES=$((FAILURES + 1))
    if [ $attempt -gt 0 ]; then
        echo "FAIL (exit $rc, after $attempt retries)"
    else
        echo "FAIL (exit $rc)"
    fi
    echo "  --- Failure output ($test_name) ---"
    grep -E "$INCEPTION_ERROR_PATTERN" "$output_file" 2>/dev/null | head -5 || true
    echo "  --- First 5 lines ---"
    head -5 "$output_file" 2>/dev/null || echo "(no output)"
    echo "  ---"
    return 0
}

# File to execute for exec_sdk_inception. Go's SDK is a library (package un)
# whose CLI entry point is CliMain(); the Go Makefile builds a throwaway main
# around it. Do the same here: the real SDK source, unmodified apart from the
# package clause, plus a one-line main. Every other SDK runs as-is.
get_inception_file() {
    case "$1" in
        go)
            local wrapped="$RESULTS_DIR/inception/un.go"
            if grep -q '^package un$' "$SDK_FILE" && grep -q '^func CliMain()' "$SDK_FILE"; then
                mkdir -p "$RESULTS_DIR/inception"
                sed '0,/^package un$/s//package main/' "$SDK_FILE" > "$wrapped"
                printf '\nfunc main() { CliMain() }\n' >> "$wrapped"
                echo "$wrapped"
            else
                echo "$SDK_FILE"  # Layout changed: run as-is and let it fail loudly
            fi
            ;;
        *) echo "$SDK_FILE" ;;
    esac
}

echo "Running functional tests (mode: $MODE)..."
echo ""

HELLO_CODE=$(get_hello_code "$LANG")

if [ "$MODE" = "shared" ]; then
# ----------------------------------------------------------------------------
# SHARED MODE: language-independent tests, run once per pipeline (test-shared)
# ----------------------------------------------------------------------------

# ============================================================================
# SECTION 1: Execute Endpoint Tests
# ============================================================================
echo "--- Execute Endpoint ---"

# Test 1.2: Execute with environment variable
run_test "exec_env" \
    "build/un -s python -e TEST_VAR=hello123 'import os; print(os.environ.get(\"TEST_VAR\", \"missing\"))'" \
    "hello123"

# Test 1.3: Execute with file upload (files go to /tmp/input/)
run_test "exec_file" \
    "build/un -s python -f test/fib.py 'import os; print(os.listdir(\"/tmp/input\"))'" \
    "fib"

# Test 1.4: Execute with network access (semitrusted)
run_test "exec_network" \
    "build/un -n semitrusted -s python 'import socket; print(\"network-ok\")'" \
    "network-ok"

echo ""

# ============================================================================
# SECTION 2: Languages Endpoint Tests
# ============================================================================
echo "--- Languages Endpoint ---"

# Test 2.1: List all languages (one per line)
run_test "languages_list" \
    "build/un languages" \
    "python"

echo ""

# ============================================================================
# SECTION 3: Session Lifecycle Tests
# ============================================================================
echo "--- Session Lifecycle ---"

# Test 3.1: List sessions (might be empty, that's ok)
# Note: Session creation is interactive, so we can only test listing
run_test "session_list" \
    "build/un session --list" \
    "unsb-session|no.*session|\[\]|sessions|Session"

# If there are existing sessions, test session info on first one
SESSION_ID=$(build/un session --list 2>/dev/null | grep -oE "unsb-session-[a-z0-9-]+" | head -1 || true)
if [ -n "$SESSION_ID" ]; then
    # Test 3.2: Get session info
    run_test "session_info" \
        "build/un session --info '$SESSION_ID'" \
        "$SESSION_ID|status|created"
fi

echo ""

# ============================================================================
# SECTION 4: Service Lifecycle Tests
# ============================================================================
echo "--- Service Lifecycle ---"

# Test 4.1: List services
run_test "service_list" \
    "build/un service --list" \
    "unsb-service|no.*service|\[\]|services"

# Test 4.2: Create a service with retry logic (note: syntax is --name not --create)
# SCIENTIFIC INTEGRITY: Retry on transient errors, fail if we can't create
# Use a single name per test run - if 5xx hides a successful create, we detect via 409
SERVICE_NAME="test-$LANG-$$"
SERVICE_ID=""
service_attempt=0
service_max_retries=10
service_retry_delay=2

echo -n "Test: service_create... "
TOTAL_TESTS=$((TOTAL_TESTS + 1))

while [ $service_attempt -lt $service_max_retries ]; do
    SERVICE_OUTPUT=$(build/un service --name "$SERVICE_NAME" --bootstrap "echo service-started" 2>&1 || true)
    echo "$SERVICE_OUTPUT" > "$RESULTS_DIR/service_create.txt"
    SERVICE_ID=$(echo "$SERVICE_OUTPUT" | grep -oE "unsb-service-[a-z0-9-]+" | head -1 || true)

    if [ -n "$SERVICE_ID" ]; then
        break
    fi

    # Check for transient errors that should trigger retry
    # Track error type for API health monitoring
    svc_error_type=""
    if grep -qiE "HTTP 429|concurrency_limit|rate.limit" "$RESULTS_DIR/service_create.txt" 2>/dev/null; then
        svc_error_type="429"
        RETRIES_429=$((RETRIES_429 + 1))
    elif grep -qiE "HTTP 409|already taken|already exists" "$RESULTS_DIR/service_create.txt" 2>/dev/null; then
        # 409 means a previous attempt actually created it - look up the ID
        svc_error_type="409"
        echo -n "(409 - looking up existing)... "
        SVC_LOOKUP=$(build/un service --list 2>/dev/null | grep "$SERVICE_NAME" || true)
        SERVICE_ID=$(echo "$SVC_LOOKUP" | grep -oE "unsb-service-[a-z0-9-]+" | head -1 || true)
        if [ -n "$SERVICE_ID" ]; then
            break
        fi
    elif grep -qiE "HTTP 5[0-9][0-9]|server error|internal error" "$RESULTS_DIR/service_create.txt" 2>/dev/null; then
        svc_error_type="5xx"
        RETRIES_5XX=$((RETRIES_5XX + 1))
    elif grep -qiE "timeout|timed out|ETIMEDOUT" "$RESULTS_DIR/service_create.txt" 2>/dev/null; then
        svc_error_type="timeout"
        RETRIES_TIMEOUT=$((RETRIES_TIMEOUT + 1))
    elif grep -qiE "connection|ECONNREFUSED|limit|quota|no_pool" "$RESULTS_DIR/service_create.txt" 2>/dev/null; then
        svc_error_type="connection"
        RETRIES_CONN=$((RETRIES_CONN + 1))
    fi

    if [ -n "$svc_error_type" ]; then
        service_attempt=$((service_attempt + 1))
        TOTAL_RETRIES=$((TOTAL_RETRIES + 1))
        if [ $service_attempt -lt $service_max_retries ]; then
            echo -n "($svc_error_type retry $service_attempt/$service_max_retries)... "
            backoff_sleep "$service_retry_delay" "$RESULTS_DIR/service_create.txt"
            service_retry_delay=$(next_delay "$service_retry_delay")
            continue
        fi
    fi
    break
done

if [ -n "$SERVICE_ID" ]; then
    TEST_RESULTS["service_create"]="pass"
    [ $service_attempt -gt 0 ] && TEST_RETRIES["service_create"]=$service_attempt
    if [ $service_attempt -gt 0 ]; then
        echo "PASS (created $SERVICE_ID after $service_attempt retries)"
    else
        echo "PASS (created $SERVICE_ID)"
    fi

    # Test 4.3: Get service info
    run_test "service_info" \
        "build/un service --info '$SERVICE_ID'" \
        "$SERVICE_ID|status|name"

    # Test 4.4: Execute command in service
    run_test "service_exec" \
        "build/un service --execute '$SERVICE_ID' 'echo service-exec-ok'" \
        "service-exec-ok"

    # Test 4.5: Get service logs
    run_test "service_logs" \
        "build/un service --logs '$SERVICE_ID'" \
        "log|output|service|$SERVICE_ID"

    # Test 4.6: Destroy service (cleanup)
    # "not found" counts as success - service was already destroyed (e.g., by a 5xx that hid success)
    run_test "service_destroy" \
        "build/un service --destroy '$SERVICE_ID'" \
        "destroy|deleted|success|not found|Not found|$SERVICE_ID"
    # Destroy verified - nothing left for the EXIT trap. If it failed, keep
    # SERVICE_ID so the trap makes one more attempt.
    [ "${TEST_RESULTS[service_destroy]}" = "pass" ] && SERVICE_ID=""
else
    # SCIENTIFIC INTEGRITY: If we couldn't create a service after retries, that's a FAIL
    TEST_RESULTS["service_create"]="fail"
    FAILURES=$((FAILURES + 1))
    if [ $service_attempt -gt 0 ]; then
        echo "FAIL (after $service_attempt retries)"
    else
        echo "FAIL"
    fi
    head -5 "$RESULTS_DIR/service_create.txt"
fi

echo ""

# ============================================================================
# SECTION 5: Snapshot Endpoint Tests
# ============================================================================
echo "--- Snapshot Endpoint ---"

# Test 5.1: List snapshots
run_test "snapshot_list" \
    "build/un snapshot --list" \
    "unsb-snapshot|no.*snapshot|\[\]|snapshots"

echo ""

# ============================================================================
# SECTION 6: Image Endpoint Tests
# ============================================================================
echo "--- Image Endpoint ---"

# Test 6.1: List images
run_test "image_list" \
    "build/un image --list" \
    "unsb-image|no.*image|\[\]|images|name"

echo ""

# ============================================================================
# SECTION 7: Key Validation Tests
# ============================================================================
echo "--- Key Validation ---"

# Test 7.1: Validate API key
run_test "key_validate" \
    "build/un key" \
    "valid|key|account|unsb-pk"

echo ""

else
# ----------------------------------------------------------------------------
# LANGUAGE MODE: tests that depend on $LANG / the SDK under test. No services.
# sdk_runs was removed: it ran the exact same command and pattern as
# exec_sdk_inception, costing a second semitrusted execution per language.
# ----------------------------------------------------------------------------

# ============================================================================
# SECTION 1: Execute Endpoint Tests
# ============================================================================
echo "--- Execute Endpoint ---"

# Test 1.1: Basic code execution (runtime test: runs for every API language)
if [ -z "$HELLO_CODE" ]; then
    echo "Test: exec_basic... FAIL (no HELLO_CODE snippet for $LANG in get_hello_code)"
    TOTAL_TESTS=$((TOTAL_TESTS + 1))
    FAILURES=$((FAILURES + 1))
    TEST_RESULTS["exec_basic"]="fail"
else
    # Pass the snippet via a variable reference, not interpolated into the
    # eval string, so quotes inside snippets (e.g. Fortran's print *, "x")
    # survive intact.
    run_test "exec_basic" \
        'build/un -s "$LANG" "$HELLO_CODE"' \
        "test-ok"
fi

# Test 1.5: Execute SDK file in sandbox (inception)
# Runs the SDK file inside unsandbox with no args; must print a clean usage
# banner with no error signature (see run_inception_test).
if [ "$SDK_PRESENT" = true ] && [ "$LANG" = "rust" ]; then
    # clients/rust/sync/src/lib.rs is a Cargo library crate (no fn main) that
    # depends on 9 external crates. /execute compiles one file with bare
    # rustc, so it can never build there. It is not run here; it is built and
    # tested with `cargo test` in the Rust SDK job. Not applicable != pass.
    skip_test "exec_sdk_inception" "rust SDK is a multi-crate Cargo library (no fn main); tested via cargo test, not single-file rustc"
elif [ "$SDK_PRESENT" = true ]; then
    INCEPTION_FILE=$(get_inception_file "$LANG")
    if [ "$LANG" = "dotnet" ] || [ "$LANG" = "deno" ]; then
        # Extension/shebang detection maps .cs -> csharp (Mono) and un.ts
        # (#!/usr/bin/env ts-node) -> typescript (Node). Send the contents
        # inline with -s so the code really runs under dotnet / deno.
        run_inception_test "exec_sdk_inception" \
            'build/un -n semitrusted -s "$LANG" "$(cat "$INCEPTION_FILE")"'
    else
        run_inception_test "exec_sdk_inception" \
            "build/un -n semitrusted '$INCEPTION_FILE'"
    fi
else
    skip_test "exec_sdk_inception" "no SDK in clients/ for $LANG"
fi

echo ""

# ============================================================================
# SECTION 2: Languages Endpoint Tests
# ============================================================================
echo "--- Languages Endpoint ---"

# Test 2.2: Verify our language is in the list. Anchored to a whole line:
# unanchored, "c", "d", "r", "v", "go" matched any language containing them.
run_test "languages_contains_$LANG" \
    "build/un languages" \
    "^${LANG}[[:space:]]*\$"

echo ""

# ============================================================================
# SECTION 8: SDK-Specific Inception Tests
# ============================================================================
echo "--- SDK Inception ($LANG) ---"

# Test 8.1: SDK file exists and is readable
if [ "$SDK_PRESENT" = true ]; then
    run_test "sdk_exists" \
        "test -f '$SDK_FILE' && wc -l < '$SDK_FILE'" \
        "[0-9]+"
else
    skip_test "sdk_exists" "no SDK in clients/ for $LANG"
fi

echo ""

# ============================================================================
# SECTION 9: QR Code Generation Tests
# ============================================================================
echo "--- QR Code Generation ---"

QR_FILE=$(get_qr_file "$LANG")
if [ -n "$QR_FILE" ] && [ -f "$QR_FILE" ]; then
    # Test 9.1: QR code generation produces structured output
    # Pass file path without -s: un CLI reads the file and auto-detects language
    # (with -s, the positional arg is treated as inline code, not a file path)
    # QR tests use native language libraries - if the library isn't in the sandbox,
    # the test FAILS honestly. Fix the sandbox image, don't mask the failure.
    if [ "$LANG" = "dotnet" ] || [ "$LANG" = "deno" ]; then
        # qr.dotnet.cs / qr.deno.ts auto-detect as csharp / typescript; force the real
        # runtime under test by passing contents inline with -s.
        run_test "qr_generate" \
            'build/un -s "$LANG" "$(cat "$QR_FILE")"' \
            "QR:unsandbox-qr-ok:ROWS:[0-9]+"
    else
        run_test "qr_generate" \
            "build/un '$QR_FILE'" \
            "QR:unsandbox-qr-ok:ROWS:[0-9]+"
    fi
else
    skip_test "qr_generate" "no QR test file for $LANG"
fi

echo ""

fi

# ============================================================================
# Results Summary
# ============================================================================
END_TIME=$(date +%s.%N)
DURATION=$(echo "$END_TIME - $START_TIME" | bc 2>/dev/null || echo "0")

PASSED=$((TOTAL_TESTS - FAILURES - SKIPPED))
if [ "$FAILURES" -eq 0 ]; then
    STATUS="PASS"
else
    STATUS="FAIL"
fi

echo "============================================"
echo "=== Result: $STATUS ($PASSED/$TOTAL_TESTS passed, $SKIPPED skipped, ${DURATION}s) ==="
echo "============================================"

# ============================================================================
# API Health Report - Track transient errors for monitoring
# ============================================================================
TESTS_WITH_RETRIES=${#TEST_RETRIES[@]}

echo ""
echo "--- API Health Report ---"
echo "Total retries: $TOTAL_RETRIES"
echo "  Rate limit (429): $RETRIES_429"
echo "  Server error (5xx): $RETRIES_5XX"
echo "  Timeout: $RETRIES_TIMEOUT"
echo "  Connection: $RETRIES_CONN"
echo "Tests that needed retries: $TESTS_WITH_RETRIES"

if [ $TESTS_WITH_RETRIES -gt 0 ]; then
    echo "Tests with retries:"
    for test_name in "${!TEST_RETRIES[@]}"; do
        retries="${TEST_RETRIES[$test_name]}"
        result="${TEST_RESULTS[$test_name]}"
        echo "  - $test_name: $retries retries ($result)"
    done
fi

# Write JSON report for aggregation across all SDKs
TIMESTAMP=$(date -u +"%Y-%m-%dT%H:%M:%SZ")
cat > "$RESULTS_DIR/api-health.json" << EOF
{
  "timestamp": "$TIMESTAMP",
  "language": "$LANG",
  "duration_seconds": $DURATION,
  "tests": {
    "total": $TOTAL_TESTS,
    "passed": $PASSED,
    "failed": $FAILURES,
    "skipped": $SKIPPED
  },
  "retries": {
    "total": $TOTAL_RETRIES,
    "rate_limit_429": $RETRIES_429,
    "server_error_5xx": $RETRIES_5XX,
    "timeout": $RETRIES_TIMEOUT,
    "connection": $RETRIES_CONN
  },
  "tests_with_retries": $TESTS_WITH_RETRIES,
  "api_health_score": $(echo "scale=2; 100 - ($TOTAL_RETRIES * 5)" | bc 2>/dev/null || echo "100")
}
EOF

echo ""

# Generate JUnit XML
cat > "$RESULTS_DIR/test-results.xml" << EOF
<?xml version="1.0" encoding="UTF-8"?>
<testsuites>
  <testsuite name="Functional Test - $LANG" tests="$TOTAL_TESTS" failures="$FAILURES" skipped="$SKIPPED" time="$DURATION">
EOF

for test_name in "${!TEST_RESULTS[@]}"; do
    result="${TEST_RESULTS[$test_name]}"
    cat >> "$RESULTS_DIR/test-results.xml" << EOF
    <testcase name="$test_name" classname="un.$LANG">
EOF
    if [ "$result" = "pass" ]; then
        echo "      <system-out>Test passed</system-out>" >> "$RESULTS_DIR/test-results.xml"
    elif [ "$result" = "skip" ]; then
        echo "      <skipped message=\"${TEST_SKIP_REASONS[$test_name]}\"/>" >> "$RESULTS_DIR/test-results.xml"
    else
        echo "      <failure message=\"Test failed\">See ${test_name}.txt for details</failure>" >> "$RESULTS_DIR/test-results.xml"
    fi
    echo "    </testcase>" >> "$RESULTS_DIR/test-results.xml"
done

cat >> "$RESULTS_DIR/test-results.xml" << EOF
  </testsuite>
</testsuites>
EOF

# Exit with appropriate code
[ "$STATUS" = "PASS" ] && exit 0 || exit 1
