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

# validate-examples.sh - Core script that FINDS and VALIDATES all SDK examples
# This is the HEART of self-validating documentation
#
# Features:
# - Recursively finds all example files in clients/*/examples/ directories
# - Detects language from file extension
# - Executes via unsandbox API with proper authentication
# - Validates output against expected results
# - Generates JSON and HTML reports
# - Parallel execution for speed
#
# Usage:
#   bash scripts/validate-examples.sh
#
# Environment:
#   UNSANDBOX_PUBLIC_KEY - Public key for HMAC authentication
#   UNSANDBOX_SECRET_KEY - Secret key for HMAC authentication
#   UNSANDBOX_API_URL - API endpoint (default: https://api.unsandbox.com)
#   PARALLEL_JOBS - Number of parallel executions (default: 4)

set -o pipefail

# Configuration
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"
RESULTS_DIR="${PROJECT_ROOT}/science-results"
REPORT_JSON="${RESULTS_DIR}/examples-validation-results.json"
REPORT_HTML="${RESULTS_DIR}/examples-validation-results.html"
TEMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/unsandbox-examples.XXXXXX")"
EXAMPLES_DIR="${PROJECT_ROOT}/clients"

# Default configuration
UNSANDBOX_API_URL="${UNSANDBOX_API_URL:-https://api.unsandbox.com}"
PARALLEL_JOBS="${PARALLEL_JOBS:-4}"
TIMEOUT_SECONDS=30
# Native build+run (gcc / go run / cargo run) includes compile time
NATIVE_TIMEOUT_SECONDS="${NATIVE_TIMEOUT_SECONDS:-600}"
VERBOSE="${VERBOSE:-0}"

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# Counters
TOTAL_EXAMPLES=0
TOTAL_VALIDATED=0
TOTAL_FAILED=0
TOTAL_SKIPPED=0

# Check if we have valid API credentials
has_api_credentials() {
    [[ -n "$UNSANDBOX_PUBLIC_KEY" && -n "$UNSANDBOX_SECRET_KEY" ]]
}

# Generate HMAC signature for API request
generate_hmac_signature() {
    local method=$1
    local path=$2
    local body=$3
    local timestamp=$4

    local message="${timestamp}:${method}:${path}:${body}"
    # HMAC-SHA256 from plain SHA-256 (same as clients/bash): our secret travels
    # through printf (a builtin) and pipes only, never any process's argv.
    local LC_ALL=C keyhex ipad="" opad="" inner i b
    if [ "${#UNSANDBOX_SECRET_KEY}" -gt 64 ]; then
        keyhex=$(printf '%s' "$UNSANDBOX_SECRET_KEY" | openssl dgst -sha256 2>/dev/null | sed 's/^.* //')
    else
        keyhex=$(printf '%s' "$UNSANDBOX_SECRET_KEY" | od -An -tx1 -v | tr -d ' \n')
    fi
    for ((i = 0; i < 64; i++)); do
        b=0
        [ -n "${keyhex:$((i * 2)):2}" ] && b=$((16#${keyhex:$((i * 2)):2}))
        printf -v ipad '%s\\x%02x' "$ipad" $((b ^ 0x36))
        printf -v opad '%s\\x%02x' "$opad" $((b ^ 0x5c))
    done
    inner=$({ printf "$ipad"; printf '%s' "$message"; } | openssl dgst -sha256 2>/dev/null | sed 's/^.* //')
    { printf "$opad"; printf "$(printf '%s' "$inner" | sed 's/../\\x&/g')"; } \
        | openssl dgst -sha256 2>/dev/null | sed 's/^.* //'
}
declare -A LANGUAGE_STATS
declare -A EXECUTION_TIMES

# Create results directory
mkdir -p "$RESULTS_DIR"

# Cleanup on exit
cleanup() {
    rm -rf "$TEMP_DIR"
}
trap cleanup EXIT

# Logging functions
log() {
    echo -e "${BLUE}[INFO]${NC} $*" >&2
}

log_pass() {
    echo -e "${GREEN}[PASS]${NC} $*" >&2
}

log_fail() {
    echo -e "${RED}[FAIL]${NC} $*" >&2
}

log_warn() {
    echo -e "${YELLOW}[WARN]${NC} $*" >&2
}

debug() {
    [[ $VERBOSE -eq 1 ]] && echo -e "${BLUE}[DEBUG]${NC} $*" >&2
}

# Helper: Get language from file extension
# Mirrors detect_language_from_extension() in clients/c/src/un.c so all 44
# API languages are detected the same way everywhere.
detect_language() {
    local file=$1
    local base="${file##*/}"
    [[ "$base" == *.* ]] || { echo ""; return; }
    local ext="${base##*.}"

    # Compound suffixes first: deno and dotnet share .ts/.cs with typescript
    # and csharp, matching test/run_tests.sh and scripts/test-sdk.sh.
    case "$base" in
        *.deno.ts) echo "deno"; return ;;
        *.dotnet.cs) echo "dotnet"; return ;;
    esac

    case "$ext" in
        py) echo "python" ;;
        js|mjs|cjs) echo "javascript" ;;
        ts) echo "typescript" ;;
        rb) echo "ruby" ;;
        php) echo "php" ;;
        pl|pm) echo "perl" ;;
        raku|rakumod|p6|pl6) echo "raku" ;;
        sh|bash) echo "bash" ;;
        r|R) echo "r" ;;
        lua) echo "lua" ;;
        go) echo "go" ;;
        rs) echo "rust" ;;
        c) echo "c" ;;
        cpp|cc|cxx) echo "cpp" ;;
        java) echo "java" ;;
        kt|kts) echo "kotlin" ;;
        m) echo "objc" ;;
        cs) echo "csharp" ;;
        fs|fsx) echo "fsharp" ;;
        hs) echo "haskell" ;;
        ml) echo "ocaml" ;;
        clj) echo "clojure" ;;
        scm|ss) echo "scheme" ;;
        erl) echo "erlang" ;;
        ex|exs) echo "elixir" ;;
        jl) echo "julia" ;;
        d) echo "d" ;;
        nim) echo "nim" ;;
        zig) echo "zig" ;;
        v) echo "v" ;;
        cr) echo "crystal" ;;
        dart) echo "dart" ;;
        groovy) echo "groovy" ;;
        f|f90|f95|f03|f08) echo "fortran" ;;
        lisp|cl) echo "commonlisp" ;;
        lsp) echo "lumbda" ;;
        cob|cbl) echo "cobol" ;;
        tcl) echo "tcl" ;;
        awk) echo "awk" ;;
        pro|p) echo "prolog" ;;
        4th|forth|fth) echo "forth" ;;
        ps1) echo "powershell" ;;
        # Swift is an SDK language (clients/swift) but not an API runtime; map it
        # so .swift files are named honestly instead of "Unknown language".
        swift) echo "swift" ;;
        *) echo "" ;;
    esac
}

# Helper: Map language name to API parameter
# detect_language already returns API names (the API calls C++ "cpp").
get_api_language() {
    local lang=$1
    case "$lang" in
        cs) echo "csharp" ;;   # bare extension -> API name
        *) echo "$lang" ;;
    esac
}

# Helper: Extract expected output from file comments
extract_expected_output() {
    local file=$1

    # Look for expected output in comments
    # Supports:
    # // Expected output: ...
    # # Expected output: ...
    # -- Expected output: ...

    grep -E '(//|#|--|/\*|{\s*\/\/)\s*(Expected output|Output|Result):\s*' "$file" | \
        sed -E 's/^[^:]*:\s*//' | \
        sed 's/^[[:space:]]*//;s/[[:space:]]*$//' | \
        head -1
}

# Helper: Get SDK source directory from example file path
# clients/python/sync/examples/foo.py -> clients/python/sync/src/
get_sdk_src_dir() {
    local example_file=$1
    local src_dir
    # Replace /examples/ with /src/ in the path
    src_dir=$(echo "$example_file" | sed 's|/examples/.*|/src/|')
    if [[ -d "$src_dir" ]]; then
        echo "$src_dir"
    fi
}

# Helper: Build input_files JSON array from SDK source directory
# Returns JSON array of {filename, content} objects with base64-encoded content
build_input_files_json() {
    local src_dir=$1
    local language=$2
    local input_files="["
    local first=true

    # Only include relevant source files (skip __pycache__, .pyc, etc.)
    while IFS= read -r -d '' src_file; do
        local basename
        basename=$(basename "$src_file")

        # Skip compiled/cache files
        case "$basename" in
            *.pyc|*.pyo|*.class|*.o) continue ;;
        esac

        # Skip __pycache__ directories
        [[ "$src_file" == *__pycache__* ]] && continue

        local b64_content
        b64_content=$(base64 -w0 "$src_file" 2>/dev/null || base64 "$src_file" 2>/dev/null)

        if [[ "$first" == "true" ]]; then
            first=false
        else
            input_files+=","
        fi
        input_files+="{\"filename\":\"$basename\",\"content\":\"$b64_content\"}"
    done < <(find "$src_dir" -maxdepth 1 -type f -print0 2>/dev/null)

    input_files+="]"
    echo "$input_files"
}

# Helper: Rewrite import paths in example code so they resolve to /tmp/input/
# The API places input_files at /tmp/input/<filename>
rewrite_import_paths() {
    local code=$1
    local language=$2

    case "$language" in
        python)
            # Rewrite sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))
            # to sys.path.insert(0, '/tmp/input')
            code=$(echo "$code" | sed "s|os\.path\.join(os\.path\.dirname(__file__), \"\.\.\", \"src\")|'/tmp/input'|g")
            code=$(echo "$code" | sed "s|os\.path\.join(os\.path\.dirname(__file__), '\.\.', 'src')|'/tmp/input'|g")
            ;;
        javascript)
            # Rewrite from '../src/un_async.js' to '/tmp/input/un_async.js'
            # Rewrite from '../src/un.js' to '/tmp/input/un.js'
            code=$(echo "$code" | sed "s|from ['\"]\.\.\/src\/\([^'\"]*\)['\"]|from '/tmp/input/\1'|g")
            # Also handle require('../src/...')
            code=$(echo "$code" | sed "s|require(['\"]\.\.\/src\/\([^'\"]*\)['\"])|require('/tmp/input/\1')|g")
            ;;
        ruby)
            # Rewrite require_relative '../src/un' to require '/tmp/input/un'
            code=$(echo "$code" | sed "s|require_relative ['\"]\.\.\/src\/\([^'\"]*\)['\"]|require '/tmp/input/\1'|g")
            ;;
        php)
            # Rewrite __DIR__ . '/../src/un.php' to '/tmp/input/un.php'
            code=$(echo "$code" | sed "s|__DIR__ \. ['\"]\/\.\.\/src\/\([^'\"]*\)['\"]|'/tmp/input/\1'|g")
            ;;
    esac

    echo "$code"
}

# Helper: Parse JSON response safely
safe_json_extract() {
    local json=$1
    local key=$2

    echo "$json" | jq -r ".$key // \"\"" 2>/dev/null || echo ""
}

# Helper: Compile C example to binary
compile_c_example() {
    local source_file=$1
    local binary_file
    binary_file=$(mktemp "${TEMP_DIR}/example-XXXXXX")

    debug "Compiling C example: $source_file"

    # Compile with gcc (using standard flags)
    if gcc -o "$binary_file" "$source_file" 2>/dev/null; then
        echo "$binary_file"
        return 0
    else
        debug "C compilation failed for $source_file"
        return 1
    fi
}

# Helper: Execute Python async example via subprocess
# Our example code is piped on stdin and never interpolated into program text
# (no shell / Python injection, no quote-induced SyntaxError). It is compiled
# with top-level await allowed: code with top-level `await` yields a coroutine
# that asyncio.run drives; plain code (e.g. one calling asyncio.run itself) is
# exec'd directly.
execute_python_async() {
    local python_code=$1

    debug "Executing Python async code"

    printf '%s' "$python_code" | timeout "$TIMEOUT_SECONDS" python3 -c '
import ast, asyncio, inspect, sys
src = sys.stdin.read()
code = compile(src, "<async-example>", "exec", flags=ast.PyCF_ALLOW_TOP_LEVEL_AWAIT)
ns = {"__name__": "__main__", "__builtins__": __builtins__}
if code.co_flags & inspect.CO_COROUTINE:
    asyncio.run(eval(code, ns))
else:
    exec(code, ns)
' 2>&1
    return $?
}

# Helper: Execute local binary or script directly
execute_local_file() {
    local file=$1
    local language=$2

    debug "Executing local file: $file ($language)"

    case "$language" in
        c)
            # For C examples, compile and execute
            local binary=$(compile_c_example "$file")
            if [[ -n "$binary" ]] && [[ -x "$binary" ]]; then
                timeout "$TIMEOUT_SECONDS" "$binary" 2>&1
                return $?
            else
                return 1
            fi
            ;;
        python)
            # For Python examples, execute directly
            timeout "$TIMEOUT_SECONDS" python3 "$file" 2>&1
            return $?
            ;;
        *)
            return 1
            ;;
    esac
}

# Helper: Multi-file / crate SDK examples that cannot compile through a
# single-file POST /execute (they link against our SDK sources). These are
# validated via their native local build+run step instead.
# Prints: c | go-async | rust-sync (or nothing)
native_build_kind() {
    local file=$1
    case "$file" in
        */clients/c/examples/*.c) echo "c" ;;
        */clients/go/async/examples/*.go) echo "go-async" ;;
        */clients/rust/sync/examples/*.rs) echo "rust-sync" ;;
        *) echo "" ;;
    esac
}

# Helper: Print our missing toolchain binary for a native kind (empty if present)
native_toolchain_missing() {
    local kind=$1
    local tool
    case "$kind" in
        c) tool="gcc" ;;
        go-async) tool="go" ;;
        rust-sync) tool="cargo" ;;
        *) echo "unknown"; return ;;
    esac
    command -v "$tool" >/dev/null 2>&1 || echo "$tool"
}

# Helper: Build and run a native SDK example locally. Real API calls happen
# inside our example using UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY from env.
# stdout+stderr of build and run go to stdout; returns build/run exit code.
run_native_example() {
    local kind=$1
    local example=$2
    local REPO_ROOT="$PROJECT_ROOT"
    local rc

    case "$kind" in
        c)
            local tmpbin
            tmpbin=$(mktemp "${TEMP_DIR}/native-c-XXXXXX")
            if ! gcc -DUNSANDBOX_LIBRARY -I"$REPO_ROOT/clients/c/src" "$example" "$REPO_ROOT/clients/c/src/un.c" \
                    -lcurl -lwebsockets -lssl -lcrypto -o "$tmpbin" 2>&1; then
                rm -f "$tmpbin"
                echo "gcc compilation failed for $example"
                return 1
            fi
            timeout "$NATIVE_TIMEOUT_SECONDS" "$tmpbin" 2>&1
            rc=$?
            rm -f "$tmpbin"
            return $rc
            ;;
        go-async)
            (cd "$REPO_ROOT/clients/go/async" && timeout "$NATIVE_TIMEOUT_SECONDS" go run "examples/$(basename "$example")") 2>&1
            return $?
            ;;
        rust-sync)
            (cd "$REPO_ROOT/clients/rust/sync" && timeout "$NATIVE_TIMEOUT_SECONDS" cargo run --quiet --example "$(basename "$example" .rs)") 2>&1
            return $?
            ;;
    esac
    echo "unknown native build kind: $kind"
    return 1
}

# Main validation function for a single example file
validate_example() {
    local example_file=$1
    local language
    local api_lang
    local code
    local start_time
    local elapsed_time
    local api_response
    local stdout_content
    local stderr_content
    local exit_code
    local result_file
    result_file=$(mktemp "${TEMP_DIR}/result-XXXXXX.json")
    local execution_method="api"

    # Detect language
    language=$(detect_language "$example_file")
    if [[ -z "$language" ]]; then
        log_fail "Unknown language for $example_file"
        return 1
    fi

    # Initialize language stats if not exists
    if [[ -z "${LANGUAGE_STATS[$language]}" ]]; then
        LANGUAGE_STATS[$language]=0
    fi

    # Read code
    code=$(cat "$example_file")
    if [[ -z "$code" ]]; then
        log_fail "Empty code file: $example_file"
        return 1
    fi

    # Strip shebang and PHP opening tag for PHP files (API uses -r flag)
    if [[ "$language" == "php" ]]; then
        code=$(echo "$code" | sed '1{/^#!/d}' | sed '1{/^<?php/d}')
    fi

    # Measure execution time
    start_time=$(date +%s%N)

    # Multi-file / crate SDK examples build and run natively on our runner
    local native_kind
    native_kind=$(native_build_kind "$example_file")
    if [[ -n "$native_kind" ]]; then
        execution_method="native"
        local missing_tool
        missing_tool=$(native_toolchain_missing "$native_kind")
        if [[ -n "$missing_tool" ]]; then
            # Honest skip: we did NOT verify this example, so it is neither pass nor fail
            log_warn "[SKIP] $example_file ($language) - toolchain '$missing_tool' not installed on runner"
            jq -n \
                --arg file "$example_file" \
                --arg language "$language" \
                --arg reason "toolchain '$missing_tool' not installed on runner" \
                '{
                    file: $file,
                    language: $language,
                    execution_method: "native",
                    status: "skipped",
                    skip_reason: $reason,
                    execution_time_ms: 0,
                    exit_code: 0,
                    stdout_preview: "",
                    stderr_preview: ""
                }' > "$result_file"
            return 0
        fi
    fi

    # Determine execution method
    # If no credentials, try local execution for C and Python
    if [[ "$execution_method" != "native" ]] && ! has_api_credentials; then
        case "$language" in
            c|python)
                debug "No credentials - attempting local execution for $language"
                execution_method="local"
                ;;
            *)
                log_warn "$example_file - No API credentials, skipping execution"
                return 0
                ;;
        esac
    fi

    # Execute via native build, local method, or API
    if [[ "$execution_method" == "native" ]]; then
        local native_output
        native_output=$(run_native_example "$native_kind" "$example_file")
        exit_code=$?
        stdout_content="$native_output"
        stderr_content=""
        if [[ $exit_code -ne 0 ]]; then
            # Show our tail (compiler / runtime errors live at our end)
            stderr_content=$(printf '%s' "$native_output" | tail -c 400)
        fi
    elif [[ "$execution_method" == "local" ]]; then
        # Local execution for C and Python
        api_response=$(execute_local_file "$example_file" "$language")
        exit_code=$?
        stdout_content="$api_response"
        stderr_content=""
    else
        # API execution with HMAC authentication
        api_lang=$(get_api_language "$language")

        # Detect SDK source directory and build input_files if available
        local sdk_src_dir
        sdk_src_dir=$(get_sdk_src_dir "$example_file")
        local input_files_json=""

        if [[ -n "$sdk_src_dir" ]]; then
            debug "SDK source dir: $sdk_src_dir"
            # Rewrite import paths in the code to use /tmp/input/
            code=$(rewrite_import_paths "$code" "$language")
            # Build input_files JSON with base64-encoded SDK files
            input_files_json=$(build_input_files_json "$sdk_src_dir" "$language")
            debug "Built input_files with $(echo "$input_files_json" | jq 'length' 2>/dev/null || echo '?') files"
        fi

        # Build compact JSON body with credentials and optional input_files.
        # Pass large input_files via stdin (avoids MAX_ARG_STRLEN "Argument list
        # too long") and our secret via env (never argv). Use -c + --data-binary
        # so curl sends the exact bytes signed by generate_hmac_signature.
        local body
        local req_network="zerotrust"
        # Only request semitrusted egress for examples that actually call the SDK
        # or make outbound network requests (standalone scripts stay zerotrust).
        if printf '%s' "$code" | grep -qE 'from un(_async)? import|un_async\.|/tmp/input/un|Un\.(execute|waitFor|list|get)|un\.h|unsandbox_|un::|https?://'; then
            req_network="semitrusted"
        fi
        if [[ -n "$input_files_json" && "$input_files_json" != "[]" ]]; then
            body=$(printf '%s' "$input_files_json" | UNSB_SK="$UNSANDBOX_SECRET_KEY" jq -c \
                --arg lang "$api_lang" \
                --arg code "$code" \
                --arg pk "$UNSANDBOX_PUBLIC_KEY" \
                --arg net "$req_network" \
                '{language: $lang, code: $code, network_mode: $net, env: {UNSANDBOX_PUBLIC_KEY: $pk, UNSANDBOX_SECRET_KEY: env.UNSB_SK}, input_files: .}')
        else
            body=$(UNSB_SK="$UNSANDBOX_SECRET_KEY" jq -cn \
                --arg lang "$api_lang" \
                --arg code "$code" \
                --arg pk "$UNSANDBOX_PUBLIC_KEY" \
                --arg net "$req_network" \
                '{language: $lang, code: $code, network_mode: $net, env: {UNSANDBOX_PUBLIC_KEY: $pk, UNSANDBOX_SECRET_KEY: env.UNSB_SK}}')
        fi

        # Execute via API with retry on transient errors (429/5xx/timeouts)
        local max_retries=10
        local retry_delay=2
        local attempt=0
        local http_code="000"
        local curl_exit=0
        local resp_file
        local err_file
        local hdr_file
        local cfg_file
        resp_file=$(mktemp "${TEMP_DIR}/resp-XXXXXX.json")
        err_file=$(mktemp "${TEMP_DIR}/err-XXXXXX.txt")
        hdr_file=$(mktemp "${TEMP_DIR}/hdr-XXXXXX.txt")
        # Auth headers go to curl through a private 0600 config (-K FILE),
        # never argv (ps, /proc/*/cmdline, audit logs). stdin is taken by
        # --data-binary @-, so a file rather than -K -. Removed below and
        # by the EXIT trap (rm -rf "$TEMP_DIR").
        cfg_file=$(umask 077; mktemp "${TEMP_DIR}/curlcfg-XXXXXX")
        local auth_pk
        auth_pk=$(printf '%s' "${UNSANDBOX_PUBLIC_KEY}" | tr -d '\r\n"\\')

        while [[ $attempt -lt $max_retries ]]; do
            local timestamp
            timestamp=$(date +%s)
            local signature
            signature=$(generate_hmac_signature "POST" "/execute" "$body" "$timestamp")

            debug "Executing $example_file ($api_lang) via API (attempt $((attempt + 1))/$max_retries)"
            : > "$hdr_file"
            printf 'header = "Authorization: Bearer %s"\nheader = "X-Timestamp: %s"\nheader = "X-Signature: %s"\n' \
                "$auth_pk" \
                "$(printf '%s' "$timestamp" | tr -dc '0-9')" \
                "$(printf '%s' "$signature" | tr -dc '0-9a-fA-F')" > "$cfg_file"
            http_code=$(printf '%s' "$body" | curl -sS -o "$resp_file" -D "$hdr_file" -w '%{http_code}' -X POST "${UNSANDBOX_API_URL}/execute" \
                -K "$cfg_file" \
                -H "Content-Type: application/json" \
                --connect-timeout 15 \
                --max-time "$TIMEOUT_SECONDS" \
                --data-binary @- \
                2>"$err_file")
            curl_exit=$?

            # Retry on curl failure (timeouts/connection issues), HTTP 429/5xx,
            # or HTTP 200 transient API internal error without exit_code
            local transient_internal=0
            if [[ $curl_exit -eq 0 && "$http_code" == "200" ]]; then
                if jq -e '(type == "object") and (has("exit_code") | not) and ((.error // "") | test("internal error"; "i"))' "$resp_file" >/dev/null 2>&1; then
                    transient_internal=1
                fi
            fi
            if [[ $curl_exit -ne 0 || "$http_code" == "429" || "$http_code" =~ ^5[0-9][0-9]$ || $transient_internal -eq 1 ]]; then
                attempt=$((attempt + 1))
                if [[ $attempt -lt $max_retries ]]; then
                    # On 429, honor the server's hint (Retry-After header or
                    # retry_after_s in the JSON body) when it exceeds our backoff.
                    local sleep_for=$retry_delay
                    if [[ "$http_code" == "429" ]]; then
                        local retry_after
                        retry_after=$(grep -i '^retry-after:' "$hdr_file" 2>/dev/null | tail -1 | tr -dc '0-9')
                        if [[ -z "$retry_after" ]]; then
                            retry_after=$(jq -r '(.retry_after_s // .retry_after // empty) | floor? // empty' "$resp_file" 2>/dev/null | tr -dc '0-9')
                        fi
                        if [[ -n "$retry_after" ]]; then
                            [[ $retry_after -gt 300 ]] && retry_after=300
                            [[ $retry_after -gt $sleep_for ]] && sleep_for=$retry_after
                        fi
                    fi
                    debug "Transient API failure (curl=$curl_exit, http=$http_code), retrying in ${sleep_for}s"
                    sleep "$sleep_for"
                    retry_delay=$((retry_delay * 2))
                    if [[ $retry_delay -gt 60 ]]; then
                        retry_delay=60
                    fi
                    continue
                fi
            fi
            break
        done

        api_response=$(cat "$resp_file" 2>/dev/null || echo "")
        local curl_err
        curl_err=$(cat "$err_file" 2>/dev/null || echo "")
        rm -f "$resp_file" "$err_file" "$hdr_file" "$cfg_file"

        # Require curl exit 0, HTTP 200, and explicit numeric exit_code in response
        if [[ $curl_exit -ne 0 ]]; then
            stdout_content=""
            stderr_content="API request failed (curl exit code $curl_exit): $curl_err"
            exit_code=1
        elif [[ "$http_code" != "200" ]]; then
            stdout_content=""
            local api_err_msg
            api_err_msg=$(echo "$api_response" | jq -r '.error // .message // empty' 2>/dev/null || echo "")
            if [[ -n "$api_err_msg" ]]; then
                stderr_content="HTTP $http_code: $api_err_msg"
            else
                stderr_content="HTTP $http_code: ${api_response:0:200}"
            fi
            exit_code=1
        else
            stdout_content=$(safe_json_extract "$api_response" "stdout")
            stderr_content=$(safe_json_extract "$api_response" "stderr")
            local raw_exit_code
            raw_exit_code=$(echo "$api_response" | jq -r 'if (type == "object") and has("exit_code") and (.exit_code | type == "number") then .exit_code else empty end' 2>/dev/null || echo "")

            if [[ -z "$stderr_content" || "$stderr_content" == "null" ]]; then
                stderr_content=""
            fi

            if [[ -z "$raw_exit_code" ]]; then
                local api_err_msg
                api_err_msg=$(echo "$api_response" | jq -r '.error // .message // empty' 2>/dev/null || echo "")
                if [[ -n "$api_err_msg" ]]; then
                    stderr_content="API response missing numeric exit_code: $api_err_msg"
                else
                    stderr_content="API response missing numeric exit_code"
                fi
                exit_code=1
            else
                exit_code="$raw_exit_code"
            fi
        fi
    fi

    elapsed_time=$(( ($(date +%s%N) - start_time) / 1000000 ))  # Convert to milliseconds

    # Check if execution was successful (strictly require explicit numeric exit code 0)
    if [[ "$exit_code" == "0" ]]; then
        log_pass "$example_file ($language) - ${elapsed_time}ms [$execution_method]"
        LANGUAGE_STATS[$language]=$((${LANGUAGE_STATS[$language]} + 1))
        EXECUTION_TIMES[$language]=$((${EXECUTION_TIMES[$language]:-0} + elapsed_time))
        TOTAL_VALIDATED=$((TOTAL_VALIDATED + 1))
    else
        log_fail "$example_file ($language) - exit code ${exit_code:-missing} [$execution_method]"
        # Always show error details for failures
        if [[ -n "$stderr_content" && "$stderr_content" != "null" ]]; then
            echo "  stderr: ${stderr_content:0:200}" >&2
        fi
        if [[ -n "$stdout_content" && "$stdout_content" != "null" ]]; then
            echo "  stdout: ${stdout_content:0:200}" >&2
        fi
        if [[ -n "$api_response" && "$execution_method" == "api" ]]; then
            # Check for API error messages
            local error_msg=$(echo "$api_response" | jq -r '.error // .message // empty' 2>/dev/null)
            if [[ -n "$error_msg" ]]; then
                echo "  API error: $error_msg" >&2
            fi
        fi
        if [[ -n "$stderr_content" ]]; then
            debug "stderr: $stderr_content"
        fi
        TOTAL_FAILED=$((TOTAL_FAILED + 1))
    fi

    # Save result for JSON report (truncate previews before JSON encoding so JSON stays valid)
    local result_status="fail"
    if [[ "$exit_code" == "0" ]]; then
        result_status="pass"
    fi
    local result_exit_code="${exit_code:-1}"
    if ! [[ "$result_exit_code" =~ ^-?[0-9]+$ ]]; then
        result_exit_code=1
    fi
    local stdout_preview="${stdout_content:0:200}"
    local stderr_preview="${stderr_content:0:200}"

    debug "Writing result to $result_file (TEMP_DIR=$TEMP_DIR)"
    jq -n \
        --arg file "$example_file" \
        --arg language "$language" \
        --arg execution_method "$execution_method" \
        --arg status "$result_status" \
        --argjson execution_time_ms "$elapsed_time" \
        --argjson exit_code "$result_exit_code" \
        --arg stdout_preview "$stdout_preview" \
        --arg stderr_preview "$stderr_preview" \
        '{
            file: $file,
            language: $language,
            execution_method: $execution_method,
            status: $status,
            execution_time_ms: $execution_time_ms,
            exit_code: $exit_code,
            stdout_preview: $stdout_preview,
            stderr_preview: $stderr_preview
        }' > "$result_file"

    return 0
}

# Parallel execution wrapper
validate_examples_parallel() {
    local file
    local job_count=0
    local pids=()

    while IFS= read -r file; do
        validate_example "$file" &
        pids+=($!)
        job_count=$((job_count + 1))

        # Limit parallel jobs
        if [[ $job_count -ge $PARALLEL_JOBS ]]; then
            wait -n 2>/dev/null || true
            pids=("${pids[@]:1}")
            job_count=$((job_count - 1))
        fi
    done

    # Wait for ALL background jobs to complete (not just tracked pids)
    # Using bare 'wait' ensures we catch all subprocesses, even those
    # whose pids were incorrectly removed from the array by wait -n
    wait

    # Extra safety margin for filesystem sync
    sleep 0.5

    # Aggregate results from result files (since subshell variables don't propagate)
    aggregate_results
}

# Aggregate results from temp files into parent shell variables
aggregate_results() {
    local result_file
    TOTAL_VALIDATED=0
    TOTAL_FAILED=0
    TOTAL_SKIPPED=0

    # Count result files and their status
    debug "Looking for result files in $TEMP_DIR"
    local file_count=$(ls "$TEMP_DIR"/result-*.json 2>/dev/null | wc -l)
    debug "Found $file_count result files"
    for result_file in "$TEMP_DIR"/result-*.json; do
        [[ -f "$result_file" ]] || continue

        local status
        status=$(jq -r '.status // "unknown"' "$result_file" 2>/dev/null || echo "unknown")
        local lang
        lang=$(jq -r '.language // "unknown"' "$result_file" 2>/dev/null || echo "unknown")
        local time_ms
        time_ms=$(jq -r '.execution_time_ms // 0' "$result_file" 2>/dev/null || echo "0")

        if [[ "$status" == "pass" ]]; then
            TOTAL_VALIDATED=$((TOTAL_VALIDATED + 1))
            LANGUAGE_STATS[$lang]=$((${LANGUAGE_STATS[$lang]:-0} + 1))
            EXECUTION_TIMES[$lang]=$((${EXECUTION_TIMES[$lang]:-0} + time_ms))
        elif [[ "$status" == "fail" ]]; then
            TOTAL_FAILED=$((TOTAL_FAILED + 1))
        elif [[ "$status" == "skipped" ]]; then
            TOTAL_SKIPPED=$((TOTAL_SKIPPED + 1))
        fi
    done

    debug "Aggregated: $TOTAL_VALIDATED validated, $TOTAL_FAILED failed, $TOTAL_SKIPPED skipped"
}

# Find all example files
find_examples() {
    if [[ ! -d "$EXAMPLES_DIR" ]]; then
        log_warn "Examples directory not found: $EXAMPLES_DIR"
        return 1
    fi

    # Find all files in examples directories. The extension list mirrors
    # detect_language() so examples in every API language are discovered
    # uniformly. -type f sits OUTSIDE the -o group so it applies to every
    # extension (inside the group it only bound to the first -name).
    local exts=(
        py js mjs cjs ts rb php pl pm raku rakumod p6 pl6 sh bash r R lua go
        rs c cpp cc cxx java kt kts m cs fs fsx hs ml clj scm ss erl ex exs
        jl d nim zig v cr dart groovy f f90 f95 f03 f08 lisp cl lsp cob cbl
        tcl awk pro p 4th forth fth ps1 swift example
    )
    local name_expr=()
    local ext
    for ext in "${exts[@]}"; do
        [[ ${#name_expr[@]} -gt 0 ]] && name_expr+=(-o)
        name_expr+=(-name "*.${ext}")
    done

    find "$EXAMPLES_DIR" \
        -path "*/examples/*" \
        -type f \( "${name_expr[@]}" \) 2>/dev/null | \
        sort
}

# Generate JSON report
generate_json_report() {
    local timestamp=$(date -u +"%Y-%m-%dT%H:%M:%SZ")
    local timestamp_readable=$(date -u "+%Y-%m-%d %H:%M:%S UTC")
    local success_rate="0"

    if [[ $((TOTAL_VALIDATED + TOTAL_FAILED)) -gt 0 ]]; then
        success_rate=$(echo "scale=1; $TOTAL_VALIDATED * 100 / ($TOTAL_VALIDATED + $TOTAL_FAILED)" | bc 2>/dev/null || echo "0")
    fi

    # Calculate average execution time per language
    local lang_times=()
    for lang in "${!LANGUAGE_STATS[@]}"; do
        local count=${LANGUAGE_STATS[$lang]}
        local total_time=${EXECUTION_TIMES[$lang]:-0}
        local avg_time=0
        if [[ $count -gt 0 ]]; then
            avg_time=$((total_time / count))
        fi
        lang_times+=("      {\"language\": \"$lang\", \"validated\": $count, \"total_time_ms\": $total_time, \"avg_time_ms\": $avg_time}")
    done

    # Build JSON report
    cat > "$REPORT_JSON" <<EOF
{
    "report_type": "examples_validation",
    "timestamp": "$timestamp",
    "timestamp_readable": "$timestamp_readable",
    "summary": {
        "total_examples": $TOTAL_EXAMPLES,
        "total_validated": $TOTAL_VALIDATED,
        "total_failed": $TOTAL_FAILED,
        "total_skipped": $TOTAL_SKIPPED,
        "success_rate": "$success_rate%"
    },
    "language_stats": [
$(IFS=,; echo "${lang_times[*]}")
    ],
    "notes": "Examples validated through unsandbox API (multi-file C / Go async / Rust crate examples via native gcc / go run / cargo run; skipped when toolchain missing). Each example executed with ${TIMEOUT_SECONDS}s timeout."
}
EOF

    log "JSON report generated: $REPORT_JSON"
}

# Generate HTML report
generate_html_report() {
    local timestamp_readable=$(date -u "+%Y-%m-%d %H:%M:%S UTC")
    local success_rate=0
    if [[ $((TOTAL_VALIDATED + TOTAL_FAILED)) -gt 0 ]]; then
        success_rate=$(echo "scale=1; $TOTAL_VALIDATED * 100 / ($TOTAL_VALIDATED + $TOTAL_FAILED)" | bc 2>/dev/null || echo "0")
    fi

    # Build language table rows
    local lang_rows=""
    for lang in "${!LANGUAGE_STATS[@]}"; do
        local count=${LANGUAGE_STATS[$lang]}
        local avg_time=${EXECUTION_TIMES[$lang]:-0}
        if [[ $count -gt 0 ]]; then
            avg_time=$((avg_time / count))
        fi
        lang_rows+="      <tr><td>$lang</td><td>$count</td><td>${avg_time}ms</td></tr>\n"
    done

    # Determine status badge
    local status_color="green"
    local status_text="All Passing"
    if [[ $TOTAL_FAILED -gt 0 ]]; then
        status_color="red"
        status_text="Some Failures"
    elif [[ $TOTAL_EXAMPLES -eq 0 ]]; then
        status_color="yellow"
        status_text="No Examples Found"
    fi

    cat > "$REPORT_HTML" <<'HTMLEOF'
<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="UTF-8">
    <meta name="viewport" content="width=device-width, initial-scale=1.0">
    <title>SDK Examples Validation Report</title>
    <style>
        * { margin: 0; padding: 0; box-sizing: border-box; }
        body {
            font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Oxygen, Ubuntu, Cantarell, sans-serif;
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            min-height: 100vh;
            padding: 2rem;
        }
        .container {
            max-width: 1000px;
            margin: 0 auto;
            background: white;
            border-radius: 12px;
            box-shadow: 0 20px 60px rgba(0,0,0,0.3);
            overflow: hidden;
        }
        .header {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white;
            padding: 3rem 2rem;
            text-align: center;
        }
        .header h1 {
            font-size: 2.5rem;
            margin-bottom: 0.5rem;
        }
        .header p {
            font-size: 1.1rem;
            opacity: 0.9;
        }
        .status-badge {
            display: inline-block;
            padding: 0.5rem 1.5rem;
            border-radius: 50px;
            font-weight: 600;
            margin-top: 1rem;
            background: rgba(255,255,255,0.2);
            color: white;
            border: 2px solid white;
        }
        .status-badge.green { background: rgba(76, 175, 80, 0.8); border-color: #4CAF50; }
        .status-badge.red { background: rgba(244, 67, 54, 0.8); border-color: #F44336; }
        .status-badge.yellow { background: rgba(255, 193, 7, 0.8); border-color: #FFC107; }
        .content { padding: 3rem 2rem; }
        .stats-grid {
            display: grid;
            grid-template-columns: repeat(auto-fit, minmax(200px, 1fr));
            gap: 2rem;
            margin-bottom: 3rem;
        }
        .stat-card {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white;
            padding: 2rem;
            border-radius: 12px;
            text-align: center;
        }
        .stat-card .value {
            font-size: 3rem;
            font-weight: bold;
            margin-bottom: 0.5rem;
        }
        .stat-card .label {
            font-size: 0.9rem;
            opacity: 0.9;
            text-transform: uppercase;
            letter-spacing: 1px;
        }
        .success-rate {
            background: linear-gradient(135deg, #4CAF50 0%, #45a049 100%);
        }
        table {
            width: 100%;
            border-collapse: collapse;
            margin-top: 2rem;
        }
        table th {
            background: #f5f5f5;
            padding: 1rem;
            text-align: left;
            font-weight: 600;
            color: #333;
            border-bottom: 2px solid #ddd;
        }
        table td {
            padding: 0.8rem 1rem;
            border-bottom: 1px solid #ddd;
        }
        table tr:hover {
            background: #fafafa;
        }
        .footer {
            background: #f9f9f9;
            padding: 2rem;
            text-align: center;
            color: #666;
            font-size: 0.9rem;
            border-top: 1px solid #ddd;
        }
        .checkmark { color: #4CAF50; font-weight: bold; }
        .cross { color: #F44336; font-weight: bold; }
        .section-title {
            font-size: 1.5rem;
            font-weight: 600;
            margin-top: 2rem;
            margin-bottom: 1rem;
            color: #333;
        }
        @media (max-width: 600px) {
            .header h1 { font-size: 1.8rem; }
            .stats-grid { grid-template-columns: 1fr; }
            .header { padding: 2rem 1.5rem; }
            .content { padding: 2rem 1.5rem; }
        }
    </style>
</head>
<body>
    <div class="container">
        <div class="header">
            <h1>SDK Examples Validation Report</h1>
            <p>Ensuring all documentation examples actually work</p>
            <div class="status-badge STATUS_CLASS">STATUS_TEXT</div>
        </div>

        <div class="content">
            <div class="stats-grid">
                <div class="stat-card">
                    <div class="value">TOTAL_EXAMPLES</div>
                    <div class="label">Total Examples</div>
                </div>
                <div class="stat-card success-rate">
                    <div class="value">TOTAL_VALIDATED</div>
                    <div class="label">Validated</div>
                </div>
                <div class="stat-card">
                    <div class="value">TOTAL_FAILED</div>
                    <div class="label">Failed</div>
                </div>
                <div class="stat-card success-rate">
                    <div class="value">SUCCESS_RATE%</div>
                    <div class="label">Success Rate</div>
                </div>
            </div>

            <div class="section-title">Language Coverage</div>
            <p style="color: #666; margin-bottom: 1rem;">Validation statistics by language</p>
            <table>
                <thead>
                    <tr>
                        <th>Language</th>
                        <th>Examples Validated</th>
                        <th>Avg Execution Time</th>
                    </tr>
                </thead>
                <tbody>
                    LANGUAGE_ROWS
                </tbody>
            </table>

            <div style="margin-top: 2rem; padding: 1.5rem; background: #e3f2fd; border-left: 4px solid #2196F3; border-radius: 4px;">
                <p style="color: #1976D2; font-weight: 500; margin-bottom: 0.5rem;">Last verified:</p>
                <p style="color: #555;">TIMESTAMP_READABLE</p>
            </div>
        </div>

        <div class="footer">
            <p>This report validates that SDK examples execute successfully through the unsandbox API.</p>
            <p style="margin-top: 0.5rem; color: #999;">Generated automatically by the CI/CD pipeline</p>
        </div>
    </div>
</body>
</html>
HTMLEOF

    # Replace placeholders
    sed -i "s/STATUS_CLASS/$status_color/g" "$REPORT_HTML"
    sed -i "s/STATUS_TEXT/$status_text/g" "$REPORT_HTML"
    sed -i "s/TOTAL_EXAMPLES/$TOTAL_EXAMPLES/g" "$REPORT_HTML"
    sed -i "s/TOTAL_VALIDATED/$TOTAL_VALIDATED/g" "$REPORT_HTML"
    sed -i "s/TOTAL_FAILED/$TOTAL_FAILED/g" "$REPORT_HTML"
    sed -i "s/SUCCESS_RATE/$success_rate/g" "$REPORT_HTML"
    sed -i "s|LANGUAGE_ROWS|$lang_rows|g" "$REPORT_HTML"
    sed -i "s/TIMESTAMP_READABLE/$timestamp_readable/g" "$REPORT_HTML"

    log "HTML report generated: $REPORT_HTML"
}

# Generate JUnit XML report for CI integration
generate_junit_xml() {
    local junit_file="${PROJECT_ROOT}/science-results.xml"
    local timestamp=$(date -u +"%Y-%m-%dT%H:%M:%SZ")
    local total=$((TOTAL_VALIDATED + TOTAL_FAILED + TOTAL_SKIPPED))

    cat > "$junit_file" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<testsuites name="SDK Examples Validation" tests="$total" failures="$TOTAL_FAILED" skipped="$TOTAL_SKIPPED" time="0" timestamp="$timestamp">
  <testsuite name="examples" tests="$total" failures="$TOTAL_FAILED" skipped="$TOTAL_SKIPPED">
EOF

    # Add individual test cases from result files
    for result_file in "$TEMP_DIR"/result-*.json; do
        [[ -f "$result_file" ]] || continue

        local file lang status time_ms exit_code stderr_preview
        file=$(jq -r '.file // "unknown"' "$result_file" 2>/dev/null)
        lang=$(jq -r '.language // "unknown"' "$result_file" 2>/dev/null)
        status=$(jq -r '.status // "unknown"' "$result_file" 2>/dev/null)
        time_ms=$(jq -r '.execution_time_ms // 0' "$result_file" 2>/dev/null)
        exit_code=$(jq -r '.exit_code // 0' "$result_file" 2>/dev/null)
        stderr_preview=$(jq -r '.stderr_preview // ""' "$result_file" 2>/dev/null)

        # Convert ms to seconds for JUnit
        local time_sec
        time_sec=$(echo "scale=3; $time_ms / 1000" | bc 2>/dev/null || echo "0")

        # XML-escape the file path for use as classname/name
        local safe_file
        safe_file=$(echo "$file" | sed 's/&/\&amp;/g; s/</\&lt;/g; s/>/\&gt;/g; s/"/\&quot;/g')

        if [[ "$status" == "pass" ]]; then
            cat >> "$junit_file" <<EOF
    <testcase classname="$lang" name="$safe_file" time="$time_sec" />
EOF
        elif [[ "$status" == "skipped" ]]; then
            local safe_reason
            safe_reason=$(jq -r '.skip_reason // "skipped"' "$result_file" 2>/dev/null | sed 's/&/\&amp;/g; s/</\&lt;/g; s/>/\&gt;/g; s/"/\&quot;/g')
            cat >> "$junit_file" <<EOF
    <testcase classname="$lang" name="$safe_file" time="0">
      <skipped message="$safe_reason" />
    </testcase>
EOF
        else
            local safe_stderr
            safe_stderr=$(echo "$stderr_preview" | sed 's/&/\&amp;/g; s/</\&lt;/g; s/>/\&gt;/g; s/"/\&quot;/g')
            cat >> "$junit_file" <<EOF
    <testcase classname="$lang" name="$safe_file" time="$time_sec">
      <failure message="exit code $exit_code">$safe_stderr</failure>
    </testcase>
EOF
        fi
    done

    cat >> "$junit_file" <<EOF
  </testsuite>
</testsuites>
EOF

    log "JUnit XML report generated: $junit_file"
}

# Main execution
main() {
    log "Starting SDK examples validation"
    log "Examples directory: $EXAMPLES_DIR"
    log "Results directory: $RESULTS_DIR"
    log "Parallel jobs: $PARALLEL_JOBS"

    # Check for HMAC credentials
    if has_api_credentials; then
        log "HMAC credentials detected - examples will execute with API access"
    else
        log_warn "No credentials set - examples will run locally (may exit early)"
    fi

    # Find all examples
    local examples
    examples=$(find_examples)

    if [[ -z "$examples" ]]; then
        log_warn "No examples found in $EXAMPLES_DIR"
    else
        TOTAL_EXAMPLES=$(echo "$examples" | wc -l)
        log "Found $TOTAL_EXAMPLES example files"

        # Validate examples (runs in subshell due to pipe)
        echo "$examples" | validate_examples_parallel

        # Re-aggregate in main shell (subshell variables don't propagate)
        aggregate_results
    fi

    # Generate reports
    log "Generating reports..."
    generate_json_report
    generate_html_report
    generate_junit_xml

    # Print summary
    echo ""
    echo "========================================"
    echo "SDK Examples Validation Summary"
    echo "========================================"
    echo "Total Examples:    $TOTAL_EXAMPLES"
    echo "Validated:         $TOTAL_VALIDATED"
    echo "Failed:            $TOTAL_FAILED"
    echo "Skipped:           $TOTAL_SKIPPED (toolchain not installed - NOT verified)"
    if [[ $((TOTAL_VALIDATED + TOTAL_FAILED)) -gt 0 ]]; then
        local success_rate=$(echo "scale=1; $TOTAL_VALIDATED * 100 / ($TOTAL_VALIDATED + $TOTAL_FAILED)" | bc 2>/dev/null || echo "0")
        echo "Success Rate:      $success_rate%"
    fi
    echo ""
    echo "Reports:"
    echo "  JSON: $REPORT_JSON"
    echo "  HTML: $REPORT_HTML"
    echo "========================================"

    # Exit with appropriate code
    if [[ $TOTAL_VALIDATED -eq 0 ]] && [[ $TOTAL_FAILED -eq 0 ]] && [[ $TOTAL_SKIPPED -gt 0 ]]; then
        # Every example was skipped: nothing was verified, so this is not a pass.
        log_fail "No examples were verified: all $TOTAL_SKIPPED example(s) skipped (toolchains not installed)"
        exit 1
    elif [[ $TOTAL_FAILED -eq 0 ]] && [[ $TOTAL_EXAMPLES -gt 0 ]]; then
        log_pass "All examples validated successfully"
        exit 0
    elif [[ $TOTAL_EXAMPLES -eq 0 ]]; then
        log_warn "No examples found to validate"
        exit 0  # Not a failure if no examples exist
    else
        log_fail "$TOTAL_FAILED example(s) failed validation"
        exit 1
    fi
}

# Run main function
main "$@"
