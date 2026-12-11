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

set -euo pipefail

VERSION="4.4.0"
API_BASE="${UNSANDBOX_API_URL:-https://api.unsandbox.com}"
while [ "${API_BASE%/}" != "$API_BASE" ]; do API_BASE="${API_BASE%/}"; done
PORTAL_BASE="${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}"
while [ "${PORTAL_BASE%/}" != "$PORTAL_BASE" ]; do PORTAL_BASE="${PORTAL_BASE%/}"; done
LAST_ERROR=""
ACCOUNT_INDEX=-1
TARGET_OS=""  # --os: linux | freebsd, empty = API default (linux)

# Colors
BLUE='\033[34m'
RED='\033[31m'
GREEN='\033[32m'
YELLOW='\033[33m'
RESET='\033[0m'

# ============================================================================
# Utility Functions
# ============================================================================

version() {
    echo "$VERSION"
}

last_error() {
    echo "$LAST_ERROR"
}

set_error() {
    LAST_ERROR="$1"
}

# Resource IDs become URL path segments: refuse anything that could change
# our path or query (/, .., ?, #), whitespace and control characters.
_valid_id() {
    case "$1" in
        ''|*/*|*..*|*'?'*|*'#'*|*[[:space:]]*|*[[:cntrl:]]*)
            set_error "Invalid resource ID: $1"
            echo "Error: invalid resource ID: $(printf %q "$1")" >&2
            return 1 ;;
    esac
    return 0
}

# vCPU counts are spliced into JSON bodies unquoted, so only a positive
# integer may pass (blocks `2,"x":1` style JSON injection). Under the CLI's
# `set -e` a failed check exits 1.
_valid_vcpu() {
    if [[ ! "$1" =~ ^[1-9][0-9]*$ ]] || [ "$1" -lt 1 ] || [ "$1" -gt 8 ]; then
        set_error "Invalid vcpu: $1"
        echo "Error: vcpu must be an integer between 1 and 8, got: $(printf %q "$1")" >&2
        return 1
    fi
    return 0
}

# Validate comma-separated port numbers (1..65535) and print a JSON integer
# array (e.g. "[80,443]"). Blocks non-digits, out-of-range ports, empty items,
# and JSON injection.
_ports_json_array() {
    local raw="$1"
    local IFS=","
    local -a parts=()
    local -a valid=()
    local p
    read -r -a parts <<< "$raw"
    if [ "${#parts[@]}" -eq 0 ]; then
        set_error "Invalid ports: $raw"
        echo "Error: invalid ports '$(printf %q "$raw")' (expected comma-separated integers 1-65535)" >&2
        return 1
    fi
    case "$raw" in
        *,)
            set_error "Invalid ports: $raw"
            echo "Error: invalid ports '$(printf %q "$raw")' (expected comma-separated integers 1-65535)" >&2
            return 1 ;;
    esac
    for p in "${parts[@]}"; do
        p="${p#"${p%%[![:space:]]*}"}"
        p="${p%"${p##*[![:space:]]}"}"
        if [[ ! "$p" =~ ^[0-9]+$ ]] || [ "${#p}" -gt 5 ] || [ "$((10#$p))" -lt 1 ] || [ "$((10#$p))" -gt 65535 ]; then
            set_error "Invalid port: $p"
            echo "Error: invalid port '$(printf %q "$p")' (expected integer 1-65535)" >&2
            return 1
        fi
        valid+=("$((10#$p))")
    done
    local out
    out=$(IFS=","; echo "${valid[*]}")
    printf '[%s]\n' "$out"
}

# Kept in sync with detect_language_from_extension() in clients/c/src/un.c
detect_language() {
    local file="$1"
    # A dot in a directory name ("pkg.d/run") is not an extension
    local base="${file##*/}"
    # Extensions match case-insensitively (".PY", ".Deno.TS"); tr keeps bash 3.2 happy
    base=$(printf '%s' "$base" | tr '[:upper:]' '[:lower:]')
    case "$base" in
        # Compound suffixes first; "?*" needs a stem ("x.deno.ts", not ".deno.ts")
        ?*.deno.ts) echo "deno" ;;
        ?*.dotnet.cs) echo "dotnet" ;;
        *.py) echo "python" ;;
        *.js|*.mjs|*.cjs) echo "javascript" ;;
        *.ts) echo "typescript" ;;
        *.rb) echo "ruby" ;;
        *.php) echo "php" ;;
        *.pl|*.pm) echo "perl" ;;
        *.raku|*.rakumod|*.p6|*.pl6) echo "raku" ;;
        *.sh|*.bash) echo "bash" ;;
        *.r|*.R) echo "r" ;;
        *.lua) echo "lua" ;;
        *.go) echo "go" ;;
        *.rs) echo "rust" ;;
        *.c) echo "c" ;;
        *.cpp|*.cc|*.cxx) echo "cpp" ;;
        *.java) echo "java" ;;
        *.kt|*.kts) echo "kotlin" ;;
        *.m) echo "objc" ;;
        *.cs) echo "csharp" ;;
        *.fs|*.fsx) echo "fsharp" ;;
        *.hs) echo "haskell" ;;
        *.ml) echo "ocaml" ;;
        *.clj) echo "clojure" ;;
        *.scm|*.ss) echo "scheme" ;;
        *.erl) echo "erlang" ;;
        *.ex|*.exs) echo "elixir" ;;
        *.jl) echo "julia" ;;
        *.d) echo "d" ;;
        *.nim) echo "nim" ;;
        *.zig) echo "zig" ;;
        *.v) echo "v" ;;
        *.cr) echo "crystal" ;;
        *.dart) echo "dart" ;;
        *.groovy) echo "groovy" ;;
        *.f|*.f90|*.f95|*.f03|*.f08) echo "fortran" ;;
        *.lisp|*.cl) echo "commonlisp" ;;
        *.lsp) echo "lumbda" ;;
        *.cob|*.cbl) echo "cobol" ;;
        *.tcl) echo "tcl" ;;
        *.awk) echo "awk" ;;
        *.pro|*.p) echo "prolog" ;;
        *.4th|*.forth|*.fth) echo "forth" ;;
        *.ps1) echo "powershell" ;;
        *) return 1 ;;
    esac
}

# HMAC-SHA256 (RFC 2104) built from plain SHA-256. Our secret never appears in
# any process's argv: key bytes go through printf (a builtin) and pipes only.
hmac_sign() {
    local secret="$1"
    local message="$2"
    local LC_ALL=C
    local keyhex ipad="" opad="" inner i b
    if [ "${#secret}" -gt 64 ]; then
        keyhex=$(printf '%s' "$secret" | openssl dgst -sha256 2>/dev/null | sed 's/^.* //')
    else
        keyhex=$(printf '%s' "$secret" | od -An -tx1 -v | tr -d ' \n')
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

# ============================================================================
# Credential Management
# ============================================================================

# Our per-user config dir ($HOME/.unsandbox). Fails when HOME is empty or
# unset so we never fall back to a relative "/.unsandbox" path.
_un_home_dir() {
    [ -n "${HOME:-}" ] || return 1
    printf '%s/.unsandbox' "$HOME"
}

load_accounts_csv() {
    local path="${1:-}"
    if [ -z "$path" ]; then
        path="$(_un_home_dir)/accounts.csv" || return 1
    fi
    local row="${2:-0}"
    [ -n "$path" ] && [ -f "$path" ] || return 1
    local n=0
    while IFS= read -r line; do
        [[ "$line" =~ ^# ]] && continue
        [ -z "$line" ] && continue
        if [ "$n" -eq "$row" ]; then
            # Emit "pk:sk" from our first two fields; any label after stays put.
            line="${line%$'\r'}"
            local pk="${line%%,*}" rest="${line#*,}"
            echo "${pk}:${rest%%,*}"
            return 0
        fi
        n=$((n + 1))
    done < "$path"
    return 1
}

get_credentials() {
    # Tier 1: Arguments (via PUBLIC_KEY/SECRET_KEY globals)
    if [ -n "${PUBLIC_KEY:-}" ] && [ -n "${SECRET_KEY:-}" ]; then
        echo "$PUBLIC_KEY:$SECRET_KEY"
        return
    fi

    # Tier 2: --account N flag → bypass env vars, load CSV row N directly
    if [ "$ACCOUNT_INDEX" -ge 0 ] 2>/dev/null; then
        local creds
        creds=""
        [ -n "${HOME:-}" ] && creds=$(load_accounts_csv "$HOME/.unsandbox/accounts.csv" "$ACCOUNT_INDEX" 2>/dev/null || true)
        [ -z "$creds" ] && creds=$(load_accounts_csv "./accounts.csv" "$ACCOUNT_INDEX" 2>/dev/null || true)
        if [ -n "$creds" ]; then
            echo "$creds"
            return
        fi
        set_error "Account index $ACCOUNT_INDEX not found in accounts.csv"
        return 1
    fi

    # Tier 3: Environment
    if [ -n "${UNSANDBOX_PUBLIC_KEY:-}" ] && [ -n "${UNSANDBOX_SECRET_KEY:-}" ]; then
        echo "$UNSANDBOX_PUBLIC_KEY:$UNSANDBOX_SECRET_KEY"
        return
    fi

    # Legacy fallback
    if [ -n "${UNSANDBOX_API_KEY:-}" ]; then
        echo "$UNSANDBOX_API_KEY:"
        return
    fi

    # Tier 4: Home directory (row UNSANDBOX_ACCOUNT, default 0)
    local creds=""
    [ -n "${HOME:-}" ] && creds=$(load_accounts_csv "$HOME/.unsandbox/accounts.csv" "${UNSANDBOX_ACCOUNT:-0}" 2>/dev/null || true)
    if [ -n "$creds" ]; then
        echo "$creds"
        return
    fi

    # Tier 5: Local directory
    creds=$(load_accounts_csv "./accounts.csv" "${UNSANDBOX_ACCOUNT:-0}" 2>/dev/null || true)
    if [ -n "$creds" ]; then
        echo "$creds"
        return
    fi

    set_error "No credentials found"
    return 1
}

# ============================================================================
# API Communication
# ============================================================================

# Print API message, buy-credit URL (buy_credit_url, fund.card_url,
# topup_url) and Retry-After / retry_after(_s) for a 402 / 403 / 429 response,
# matching print_http_error() in clients/c/src/un.c. Returns 0 when the status
# was one of those (details printed to stderr), 1 otherwise.
# Usage: http_error_detail STATUS BODY [RETRY_AFTER_HEADER]
http_error_detail() {
    local code="$1" body="$2" retry_hdr="${3:-}"
    case "$code" in 402|403|429) ;; *) return 1 ;; esac
    local err msg url ra bal
    err=$(printf '%s' "$body" | jq -r '(.error // "") | strings' 2>/dev/null || true)
    msg=$(printf '%s' "$body" | jq -r '(.message // "") | strings' 2>/dev/null || true)
    url=$(printf '%s' "$body" | jq -r '[.buy_credit_url, (.fund | objects | .card_url), .topup_url] | map(strings | select(. != "")) | .[0] // ""' 2>/dev/null || true)
    case "$code" in
        402)
            case "$err" in
                deep_freeze) echo -e "${RED}Error: Account in deep freeze (HTTP 402)${RESET}" >&2 ;;
                out_of_credit) echo -e "${RED}Error: Out of credit (HTTP 402)${RESET}" >&2 ;;
                *) echo -e "${RED}Error: Payment required (HTTP 402)${RESET}" >&2 ;;
            esac
            if [ -n "$msg" ]; then echo "  $msg" >&2; elif [ -n "$err" ]; then echo "  $err" >&2; fi
            bal=$(printf '%s' "$body" | jq -r '(.credit_balance_usd // .balance // "") | tostring' 2>/dev/null || true)
            if [ -n "$bal" ]; then
                case "$bal" in '$'*) echo "  Balance: $bal" >&2 ;; *) echo "  Balance: \$$bal" >&2 ;; esac
            fi
            ;;
        429)
            if [ -n "$msg" ]; then
                echo -e "${RED}Error: Rate limit exceeded (HTTP 429): $msg${RESET}" >&2
            elif [ -n "$err" ]; then
                echo -e "${RED}Error: Rate limit exceeded (HTTP 429): $err${RESET}" >&2
            else
                echo -e "${RED}Error: Too many requests (HTTP 429). Please wait and try again.${RESET}" >&2
            fi
            ra=$(printf '%s' "$body" | jq -r '(.retry_after // .retry_after_s // "") | tostring' 2>/dev/null || true)
            [ -z "$ra" ] && ra="$retry_hdr"
            if [ -n "$ra" ] && [ "$ra" != "0" ]; then echo "  Retry after $ra seconds." >&2; fi
            ;;
        403)
            echo -e "${RED}Error: HTTP 403: ${msg:-${err:-Forbidden}}${RESET}" >&2
            ;;
    esac
    if [ -n "$url" ]; then
        echo "  Buy credit: $url" >&2
        echo "Hint: add credit with 'un key --buy-credit' or open $url" >&2
    fi
    return 0
}

# Last Retry-After value from a curl -D header dump (empty if none).
_retry_after_from() {
    grep -i '^retry-after:' "$1" 2>/dev/null | tail -1 | cut -d: -f2- | tr -d ' \r' || true
}

# One curl -K config line: header = "Name: value". CR / LF are dropped (bash
# strings cannot hold NUL) so no extra header or config line can be injected,
# and \ and " are backslash-escaped for curl's quoted-string syntax.
_curl_cfg_header() {
    local v="$2" bs='\' dq='"'
    v="${v//$'\r'/}"
    v="${v//$'\n'/}"
    v="${v//"$bs"/"$bs$bs"}"
    v="${v//"$dq"/"$bs$dq"}"
    printf 'header = "%s: %s"\n' "$1" "$v"
}

# curl -K config carrying our auth headers: Authorization, X-Timestamp and
# X-Signature (when signed) and X-Sudo-OTP / X-Sudo-Challenge (when an OTP is
# given). Usage: _auth_cfg PK TIMESTAMP SIGNATURE [OTP [CHALLENGE]].
# Feeding this to curl -K keeps keys, signatures and OTPs off argv (ps).
_auth_cfg() {
    _curl_cfg_header "Authorization" "Bearer $1"
    if [ -n "${3:-}" ]; then
        _curl_cfg_header "X-Timestamp" "$2"
        _curl_cfg_header "X-Signature" "$3"
    fi
    if [ -n "${4:-}" ]; then
        _curl_cfg_header "X-Sudo-OTP" "$4"
        if [ -n "${5:-}" ]; then
            _curl_cfg_header "X-Sudo-Challenge" "$5"
        fi
    fi
}

# Same as _auth_cfg but written to a fresh private 0600 mktemp file whose path
# is printed; for curl calls whose stdin already carries the request body.
# Callers rm -f the file as soon as curl returns.
_auth_cfg_file() {
    local f
    f=$(umask 077 && mktemp "${TMPDIR:-/tmp}/un_sh_cfg.XXXXXXXX") || return 1
    if ! _auth_cfg "$@" > "$f"; then
        rm -f "$f"
        return 1
    fi
    printf '%s' "$f"
}

api_request() {
    local method="$1"
    local endpoint="$2"
    local body="${3:-}"
    local extra_headers="${4:-}"   # newline-delimited header lines, never eval'd
    local content_type="${5:-application/json}"

    local creds
    creds=$(get_credentials) || return 1
    local pk="${creds%%:*}"
    local sk="${creds#*:}"

    local timestamp
    timestamp=$(date +%s)
    local body_str="${body:-}"

    local signature=""
    if [ -n "$sk" ]; then
        signature=$(hmac_sign "$sk" "$timestamp:$method:${endpoint%%\?*}:$body_str")  # server verifies HMAC over path without query
    fi

    # Authorization / X-Timestamp / X-Signature go via a 0600 curl -K file
    # (stdin carries the body), never argv.
    local cfg_file
    cfg_file=$(_auth_cfg_file "$pk" "$timestamp" "$signature") || return 1

    local curl_args=(-s --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" -X "$method" "$API_BASE$endpoint"
        -K "$cfg_file"
        -H "Content-Type: $content_type")

    # extra_headers: newline-delimited "Name: value" lines. Each line becomes
    # one literal -H argument; nothing is ever passed through eval, so header
    # values containing quotes, $(...), ; or backticks stay inert data.
    if [ -n "$extra_headers" ]; then
        local _hdr_line
        while IFS= read -r _hdr_line || [ -n "$_hdr_line" ]; do
            _hdr_line="${_hdr_line%$'\r'}"
            if [ -n "$_hdr_line" ]; then
                curl_args+=(-H "$_hdr_line")
            fi
        done <<< "$extra_headers"
    fi

    # Body goes over stdin (printf is a builtin), never argv: secrets such as
    # .env vault contents must not show up in ps. --data-binary keeps our
    # bytes exactly as signed (no newline stripping).
    if [ -n "$body_str" ]; then
        curl_args+=(--data-binary @-)
    fi

    # Capture status + headers so 402 / 403 / 429 can be reported clearly
    local hdr_file result rc=0
    hdr_file=$(mktemp) || { rm -f "$cfg_file"; return 1; }
    result=$(printf '%s' "$body_str" | curl "${curl_args[@]}" -D "$hdr_file" -w '\n%{http_code}') || rc=$?
    rm -f "$cfg_file"
    if [ "$rc" -ne 0 ]; then
        rm -f "$hdr_file"
        return "$rc"
    fi
    local http_code="${result##*$'\n'}"
    local response_body="${result%$'\n'*}"
    local retry_hdr
    retry_hdr=$(_retry_after_from "$hdr_file")
    rm -f "$hdr_file"

    if ! [[ "$http_code" =~ ^[0-9]+$ ]] || [ "$http_code" -lt 200 ] || [ "$http_code" -ge 300 ]; then
        if ! http_error_detail "$http_code" "$response_body" "$retry_hdr"; then
            echo -e "${RED}Error: HTTP ${http_code:-0}${RESET}" >&2
            if [ -n "$response_body" ]; then
                printf '%s\n' "$response_body" >&2
            fi
        fi
        set_error "API error ($http_code)"
        return 1
    fi

    printf '%s' "$response_body"
}

api_request_with_sudo() {
    local method="$1"
    local endpoint="$2"
    local body="${3:-}"

    local creds
    creds=$(get_credentials) || return 1
    local pk="${creds%%:*}"
    local sk="${creds#*:}"

    local timestamp
    timestamp=$(date +%s)
    local body_str="${body:-}"

    local signature=""
    if [ -n "$sk" ]; then
        signature=$(hmac_sign "$sk" "$timestamp:$method:${endpoint%%\?*}:$body_str")  # server verifies HMAC over path without query
    fi

    # Capture headers so 402 / 429 report Retry-After
    local result hdr_file retry_hdr rc=0
    local cfg_file
    hdr_file=$(mktemp) || return 1
    # Body via stdin (builtin printf), auth headers via a 0600 -K file; never argv
    cfg_file=$(_auth_cfg_file "$pk" "$timestamp" "$signature") || { rm -f "$hdr_file"; return 1; }
    result=$(printf '%s' "$body_str" | curl -s --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" -D "$hdr_file" -w '\n%{http_code}' -X "$method" "$API_BASE$endpoint" \
        -K "$cfg_file" \
        -H "Content-Type: application/json" \
        ${body_str:+--data-binary @-}) || rc=$?
    rm -f "$cfg_file"
    if [ "$rc" -ne 0 ]; then
        rm -f "$hdr_file"
        return "$rc"
    fi

    local http_code
    http_code=$(echo "$result" | tail -1)
    local response_body
    response_body=$(echo "$result" | sed '$d')

    # Handle 428 - Sudo OTP required
    if [ "$http_code" = "428" ]; then
        local challenge_id
        challenge_id=$(echo "$response_body" | jq -r '.challenge_id // empty' 2>/dev/null || true)
        # Server-issued challenge ids must be a plain token
        if [ -n "$challenge_id" ] && ! [[ "$challenge_id" =~ ^[A-Za-z0-9_.:-]{1,256}$ ]]; then
            rm -f "$hdr_file"
            set_error "Server returned an invalid challenge_id"
            return 1
        fi

        # Never read an OTP from piped stdin: refuse rather than hang or
        # consume script input as the code.
        if [ ! -t 0 ]; then
            rm -f "$hdr_file"
            echo "Error: sudo OTP required but stdin is not a terminal; re-run interactively" >&2
            set_error "sudo OTP required but stdin is not a terminal; re-run interactively"
            return 1
        fi

        echo -e "${YELLOW}Confirmation required. Check your email for a one-time code.${RESET}" >&2
        echo -n "Enter OTP: " >&2
        local otp=""
        read -r otp || true
        # Drop whitespace / control characters (CR, LF, ...)
        otp="${otp//[[:space:][:cntrl:]]/}"

        if [ -z "$otp" ]; then
            rm -f "$hdr_file"
            set_error "Operation cancelled"
            return 1
        fi

        # Retry with sudo headers
        timestamp=$(date +%s)
        if [ -n "$sk" ]; then
            signature=$(hmac_sign "$sk" "$timestamp:$method:${endpoint%%\?*}:$body_str")  # server verifies HMAC over path without query
        fi

        # OTP and challenge id travel only in the 0600 -K file, never argv
        cfg_file=$(_auth_cfg_file "$pk" "$timestamp" "$signature" "$otp" "$challenge_id") || { rm -f "$hdr_file"; return 1; }
        result=$(printf '%s' "$body_str" | curl -s --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" -D "$hdr_file" -w '\n%{http_code}' -X "$method" "$API_BASE$endpoint" \
            -K "$cfg_file" \
            -H "Content-Type: application/json" \
            ${body_str:+--data-binary @-}) || rc=$?
        rm -f "$cfg_file"
        if [ "$rc" -ne 0 ]; then
            rm -f "$hdr_file"
            return "$rc"
        fi

        http_code=$(echo "$result" | tail -1)
        response_body=$(echo "$result" | sed '$d')
    fi

    retry_hdr=$(_retry_after_from "$hdr_file")
    rm -f "$hdr_file"

    if ! [[ "$http_code" =~ ^[0-9]+$ ]] || [ "$http_code" -lt 200 ] || [ "$http_code" -ge 300 ]; then
        if ! http_error_detail "$http_code" "$response_body" "$retry_hdr"; then
            echo -e "${RED}Error: HTTP ${http_code:-0}${RESET}" >&2
            if [ -n "$response_body" ]; then
                printf '%s\n' "$response_body" >&2
            fi
        fi
        set_error "API error ($http_code)"
        return 1
    fi

    echo "$response_body"
}

# Normalize a target OS name: prints linux or freebsd (lowercased), returns 1 otherwise
normalize_os() {
    local value
    value=$(printf '%s' "$1" | tr '[:upper:]' '[:lower:]')
    case "$value" in
        linux|freebsd) printf '%s' "$value" ;;
        *) set_error "invalid os '$1' (expected linux or freebsd)"; return 1 ;;
    esac
}

# Add "os" to a JSON body when a target OS is given; body unchanged otherwise
_with_os() {
    local body="$1"
    local target_os="${2:-}"
    if [ -z "$target_os" ]; then
        printf '%s' "$body"
        return 0
    fi
    local value
    value=$(normalize_os "$target_os") || { echo "Error: invalid os '$target_os' (expected linux or freebsd)" >&2; return 1; }
    echo "$body" | jq --arg os "$value" '. + {os: $os}'
}

# ============================================================================
# Execution Functions (8)
# ============================================================================

execute() {
    local language="$1"
    local code="$2"
    local network_mode="${3:-zerotrust}"
    local target_os="${4:-$TARGET_OS}"
    local return_artifact="${5:-${RETURN_ARTIFACTS:-0}}"
    # Optional JSON object merged into our body: {env, input_files, vcpu}
    local extra="${6:-}"

    local body result job_id
    body=$(jq -n --arg lang "$language" --arg code "$code" --arg net "$network_mode" \
        '{language: $lang, code: $code, network_mode: $net, ttl: 60}')
    if [ "$return_artifact" = "1" ] || [ "$return_artifact" = "true" ]; then
        body=$(echo "$body" | jq '. + {return_artifact: true}')
    fi
    if [ -n "$extra" ]; then
        body=$(echo "$body" | jq --argjson x "$extra" '. + $x') || return 1
    fi
    body=$(_with_os "$body" "$target_os") || return 1

    result=$(api_request "POST" "/execute" "$body") || return 1
    # HTTP 202: {"job_id":...,"status":"pending"|"running"} without stdout;
    # poll GET /jobs/:id until our job reaches a terminal state.
    job_id=$(printf '%s' "$result" | jq -r 'if (.job_id // "") != "" and .stdout == null and .exit_code == null then .job_id else "" end' 2>/dev/null)
    if [ -n "$job_id" ]; then
        _valid_id "$job_id" || return 1
        wait_job "$job_id"
        return $?
    fi
    printf '%s' "$result"
}

execute_async() {
    local language="$1"
    local code="$2"
    local network_mode="${3:-zerotrust}"
    local target_os="${4:-$TARGET_OS}"

    local body
    body=$(jq -n --arg lang "$language" --arg code "$code" --arg net "$network_mode" \
        '{language: $lang, code: $code, network_mode: $net, ttl: 300}')
    body=$(_with_os "$body" "$target_os") || return 1

    api_request "POST" "/execute/async" "$body"
}

wait_job() {
    local job_id="$1"
    _valid_id "$job_id" || return 1
    local delays=(300 450 700 900 650 1600 2000)

    for i in $(seq 0 119); do
        local job
        # A 429 while polling is transient: keep polling
        job=$(get_job "$job_id") || job=""
        local status
        status=$(echo "$job" | jq -r '.status // empty' 2>/dev/null)

        case "$status" in
            completed|failed|timeout|cancelled)
                # Some job responses nest stdout / stderr / exit_code /
                # artifacts under .result: lift them to our top level.
                job=$(printf '%s' "$job" | jq -c 'if (.stdout == null and (.result | type) == "object") then . + .result else . end')
                printf '%s' "$job"
                [ "$status" = "completed" ] && return 0
                set_error "Job $status"
                return 1
                ;;
        esac

        local delay=${delays[$((i % 7))]}
        sleep "$(echo "scale=3; $delay/1000" | bc)"
    done

    set_error "Max polls exceeded"
    return 1
}

get_job() {
    local job_id="$1"
    _valid_id "$job_id" || return 1
    api_request "GET" "/jobs/$job_id" ""
}

cancel_job() {
    local job_id="$1"
    _valid_id "$job_id" || return 1
    api_request "DELETE" "/jobs/$job_id" ""
}

list_jobs() {
    api_request "GET" "/jobs" ""
}

get_languages() {
    local cache_dir="" cache_path=""
    if [ -n "${HOME:-}" ]; then
        cache_dir="$HOME/.unsandbox"
        cache_path="$cache_dir/languages.json"
    fi
    local cache_ttl=3600

    if [ -n "$cache_path" ] && [ ! -L "$cache_path" ] && [ -f "$cache_path" ]; then
        local age
        age=$(($(date +%s) - $(stat -f%m "$cache_path" 2>/dev/null || stat -c%Y "$cache_path" 2>/dev/null || echo 0)))
        if [ "$age" -lt "$cache_ttl" ]; then
            cat "$cache_path"
            return
        fi
    fi

    local result
    result=$(api_request "GET" "/languages" "")
    if [ -n "$cache_dir" ] && mkdir -p "$cache_dir" 2>/dev/null && [ ! -L "$cache_dir" ] \
        && chmod 700 "$cache_dir" 2>/dev/null && [ ! -L "$cache_path" ]; then
        local cache_tmp
        if cache_tmp=$(mktemp "$cache_dir/.languages.json.XXXXXX" 2>/dev/null); then
            if chmod 600 "$cache_tmp" && echo "$result" | jq '.languages' > "$cache_tmp" \
                && mv -f -- "$cache_tmp" "$cache_path"; then
                :
            else
                rm -f -- "$cache_tmp"
            fi
        fi
    fi
    echo "$result" | jq '.languages'
}

# ============================================================================
# Session Functions (9)
# ============================================================================

session_list() {
    api_request "GET" "/sessions" ""
}

session_get() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    api_request "GET" "/sessions/$session_id" ""
}

session_create() {
    local shell="${1:-bash}"
    local network="${2:-}"
    local vcpu="${3:-}"
    local target_os="${4:-$TARGET_OS}"
    local input_files_json="${5:-}"
    local multiplexer="${6:-}"

    local body
    body=$(jq -n --arg shell "$shell" '{shell: $shell}')
    body=$(_with_os "$body" "$target_os") || return 1

    if [ -n "$network" ]; then
        body=$(echo "$body" | jq --arg net "$network" '. + {network_mode: $net}')
    fi
    if [ -n "$vcpu" ]; then
        _valid_vcpu "$vcpu" || return 1
        body=$(echo "$body" | jq --argjson vcpu "$vcpu" '. + {vcpu: $vcpu}')
    fi
    if [ -n "$multiplexer" ]; then
        body=$(echo "$body" | jq --arg mux "$multiplexer" '. + {multiplexer: $mux}')
    fi
    if [ -n "$input_files_json" ]; then
        body=$(echo "$body" | jq --argjson files "$input_files_json" '. + {input_files: $files}') || return 1
    fi

    api_request "POST" "/sessions" "$body"
}

session_destroy() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    api_request "DELETE" "/sessions/$session_id" ""
}

session_freeze() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    api_request "POST" "/sessions/$session_id/freeze" "{}"
}

session_unfreeze() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    api_request "POST" "/sessions/$session_id/unfreeze" "{}"
}

session_boost() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    local vcpu="${2:-2}"
    _valid_vcpu "$vcpu" || return 1
    api_request "POST" "/sessions/$session_id/boost" "{\"vcpu\":$vcpu}"
}

session_unboost() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    api_request "POST" "/sessions/$session_id/unboost" "{}"
}

session_execute() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    local command="$2"
    # POST /sessions/:id/execute requires language + code; the legacy
    # {"command"} body is rejected with HTTP 400.
    local body result job_id
    body=$(jq -cn --arg code "$command" '{language: "bash", code: $code}') || return 1
    result=$(api_request "POST" "/sessions/$session_id/execute" "$body") || return 1
    # 202 Accepted: our command runs as a job; poll until it finishes
    job_id=$(printf '%s' "$result" | jq -r 'if type == "object" and (.job_id | type) == "string" and .job_id != "" and (.stdout == null or .status == "pending" or .status == "running" or .status == "queued") then .job_id else "" end' 2>/dev/null)
    if [ -n "$job_id" ]; then
        _valid_id "$job_id" || return 1
        wait_job "$job_id"
        return $?
    fi
    printf '%s' "$result"
}

# ============================================================================
# Service Functions (17)
# ============================================================================

service_list() {
    api_request "GET" "/services" ""
}

service_get() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "GET" "/services/$service_id" ""
}

service_create() {
    local name="$1"
    local ports="${2:-}"
    local bootstrap="${3:-}"
    local input_files_json="${4:-}"
    local target_os="${5:-$TARGET_OS}"
    # Comma-separated custom domains
    local domains="${6:-}"
    # Optional service type (e.g. minecraft, mumble, teamspeak)
    local service_type="${7:-}"
    local vcpu="${8:-}"
    local env_vars="${9:-}"
    local env_file="${10:-}"
    local network="${11:-}"
    local unfreeze_on_demand="${12:-}"

    local body
    body=$(jq -n --arg name "$name" '{name: $name}')
    body=$(_with_os "$body" "$target_os") || return 1

    if [ -n "$ports" ]; then
        local ports_json
        ports_json=$(_ports_json_array "$ports") || return 1
        body=$(printf '%s' "$body" | jq --argjson ports "$ports_json" '. + {ports: $ports}') || return 1
    fi
    if [ -n "$bootstrap" ]; then
        body=$(echo "$body" | jq --arg boot "$bootstrap" '. + {bootstrap: $boot}')
    fi
    if [ -n "$input_files_json" ]; then
        body=$(echo "$body" | jq --argjson files "$input_files_json" '. + {input_files: $files}')
    fi
    if [ -n "$domains" ]; then
        body=$(echo "$body" | jq --arg d "$domains" '. + {custom_domains: ($d | split(",") | map(gsub("^\\s+|\\s+$"; "")) | map(select(length > 0)))}')
    fi
    if [ -n "$service_type" ]; then
        body=$(echo "$body" | jq --arg t "$service_type" '. + {service_type: $t}')
    fi
    if [ -n "$vcpu" ]; then
        if ! [[ "$vcpu" =~ ^[0-9]+$ ]] || [ "$vcpu" -lt 1 ] || [ "$vcpu" -gt 8 ]; then
            set_error "Invalid vcpu: $vcpu"
            echo -e "${RED}Error: --vcpu must be between 1 and 8, got: $vcpu${RESET}" >&2
            return 1
        fi
        body=$(printf '%s' "$body" | jq --argjson vcpu "$vcpu" '. + {vcpu: $vcpu}')
    fi
    if [ -n "$env_vars" ]; then
        local env_obj=""
        if [[ "$env_vars" == \{* ]]; then
            env_obj="$env_vars"
        else
            env_obj="{}"
            local _env_line
            while IFS= read -r _env_line || [ -n "$_env_line" ]; do
                _env_line="${_env_line%$'\r'}"
                [ -z "$_env_line" ] && continue
                if [[ "$_env_line" != ?*=* ]]; then
                    set_error "Invalid env format (expected KEY=VAL)"
                    echo -e "${RED}Error: Invalid env format (expected KEY=VAL)${RESET}" >&2
                    return 1
                fi
                env_obj=$(printf '%s' "$env_obj" | _UN_K="${_env_line%%=*}" _UN_V="${_env_line#*=}" jq -c '. + {(env._UN_K): env._UN_V}') || return 1
            done <<< "$env_vars"
        fi
        body=$(printf '%s\n%s' "$body" "$env_obj" | jq -cs '.[0] + {env: .[1]}') || return 1
    fi
    if [ -n "$env_file" ]; then
        local env_file_json
        env_file_json=$(printf '%s' "$env_file" | jq -Rs .) || return 1
        body=$(printf '%s\n%s' "$body" "$env_file_json" | jq -cs '.[0] + {env_file: .[1]}') || return 1
    fi
    if [ -n "$network" ]; then
        body=$(printf '%s' "$body" | jq --arg net "$network" '. + {network_mode: $net}') || return 1
    fi
    if [ "$unfreeze_on_demand" = "true" ]; then
        body=$(printf '%s' "$body" | jq '. + {unfreeze_on_demand: true}') || return 1
    fi

    api_request "POST" "/services" "$body"
}

service_destroy() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request_with_sudo "DELETE" "/services/$service_id" ""
}

service_freeze() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "POST" "/services/$service_id/freeze" "{}"
}

service_unfreeze() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "POST" "/services/$service_id/unfreeze" "{}"
}

service_lock() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "POST" "/services/$service_id/lock" "{}"
}

service_unlock() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request_with_sudo "POST" "/services/$service_id/unlock" "{}"
}

service_update_domains() {
    local service_id="$1"
    local action="$2"
    local domains_csv="$3"
    _valid_id "$service_id" || return 1
    case "$action" in
        custom_domains|add|remove) ;;
        *)
            set_error "Invalid domains action: $action"
            echo -e "${RED}Error: invalid domains action: $action${RESET}" >&2
            return 1
            ;;
    esac
    local body
    body=$(jq -cn --arg k "$action" --arg d "$domains_csv" '{($k): ($d | split(",") | map(gsub("^\\s+|\\s+$"; "")) | map(select(length > 0)))}')
    api_request "PUT" "/services/$service_id/domains" "$body"
}

service_set_unfreeze_on_demand() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local enabled="$2"
    # Spliced into JSON unquoted: only a literal boolean may pass.
    case "$enabled" in
        true|false) ;;
        *)
            set_error "Invalid unfreeze_on_demand value: $enabled"
            echo "Error: unfreeze_on_demand must be true or false" >&2
            return 1 ;;
    esac
    api_request "PATCH" "/services/$service_id" "{\"unfreeze_on_demand\":$enabled}"
}

service_set_show_freeze_page() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local enabled="$2"
    # Spliced into JSON unquoted: only a literal boolean may pass.
    case "$enabled" in
        true|false) ;;
        *)
            set_error "Invalid show_freeze_page value: $enabled"
            echo "Error: show_freeze_page must be true or false" >&2
            return 1 ;;
    esac
    api_request "PATCH" "/services/$service_id" "{\"show_freeze_page\":$enabled}"
}

service_redeploy() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local bootstrap="${2:-}"
    local input_files_json="${3:-}"
    local body="{}"
    if [ -n "$bootstrap" ]; then
        body=$(jq -n --arg boot "$bootstrap" '{bootstrap: $boot}')
    fi
    if [ -n "$input_files_json" ]; then
        body=$(echo "$body" | jq --argjson files "$input_files_json" '. + {input_files: $files}')
    fi
    api_request "POST" "/services/$service_id/redeploy" "$body"
}

service_logs() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local lines="${2:-}"
    local endpoint="/services/$service_id/logs"
    if [ -n "$lines" ]; then
        endpoint="$endpoint?lines=$lines"
    else
        endpoint="$endpoint?all=true"
    fi
    api_request "GET" "$endpoint" ""
}

service_tail() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "GET" "/services/$service_id/logs" ""
}

service_execute() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local command="$2"
    local body result job_id
    body=$(jq -cn --arg cmd "$command" '{command: $cmd}')
    result=$(api_request "POST" "/services/$service_id/execute" "$body") || return 1
    # 202 Accepted: our command runs as a job; poll until it finishes
    job_id=$(printf '%s' "$result" | jq -r 'if (.job_id // "") != "" and .stdout == null then .job_id else "" end' 2>/dev/null)
    if [ -n "$job_id" ]; then
        _valid_id "$job_id" || return 1
        wait_job "$job_id"
        return $?
    fi
    printf '%s' "$result"
}

service_env_get() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "GET" "/services/$service_id/env" ""
}

service_env_set() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local env_content="$2"
    api_request "PUT" "/services/$service_id/env" "$env_content" "" "text/plain"
}

service_env_delete() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "DELETE" "/services/$service_id/env" ""
}

service_env_export() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "POST" "/services/$service_id/env/export" "{}"
}

service_resize() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local vcpu="$2"
    _valid_vcpu "$vcpu" || return 1
    api_request "PATCH" "/services/$service_id" "{\"vcpu\":$vcpu}"
}

service_fork() {
    local service_id="$1"
    local name="${2:-}"
    local ports="${3:-}"
    local vcpu="${4:-}"
    local network="${5:-}"
    local start="${6:-}"
    _valid_id "$service_id" || return 1

    local body="{}"
    if [ -n "$name" ]; then
        body=$(printf '%s' "$body" | jq -c --arg n "$name" '. + {name: $n}')
    fi
    if [ -n "$ports" ]; then
        local ports_json
        ports_json=$(_ports_json_array "$ports") || return 1
        body=$(printf '%s' "$body" | jq -c --argjson p "$ports_json" '. + {ports: $p}')
    fi
    if [ -n "$vcpu" ]; then
        _valid_vcpu "$vcpu" || return 1
        body=$(printf '%s' "$body" | jq -c --argjson v "$vcpu" '. + {vcpu: $v}')
    fi
    if [ -n "$network" ]; then
        case "$network" in
            zerotrust|semitrusted)
                body=$(printf '%s' "$body" | jq -c --arg net "$network" '. + {network_mode: $net}')
                ;;
            *)
                set_error "Invalid network mode: $network"
                echo -e "${RED}Error: network must be zerotrust or semitrusted (got '$network')${RESET}" >&2
                return 1
                ;;
        esac
    fi
    if [ -n "$start" ]; then
        case "$start" in
            true|false)
                body=$(printf '%s' "$body" | jq -c --argjson s "$start" '. + {start: $s}')
                ;;
            *)
                set_error "Invalid start value: $start"
                echo -e "${RED}Error: start must be true or false (got '$start')${RESET}" >&2
                return 1
                ;;
        esac
    fi
    api_request "POST" "/services/$service_id/fork" "$body"
}

_valid_max_unattended() {
    local val="$1"
    if ! [[ "$val" =~ ^[0-9]+$ ]] || [ "$val" -lt 1 ] || [ "$val" -gt 100 ]; then
        set_error "Invalid max_unattended: $val"
        echo -e "${RED}Error: --max-unattended requires an integer 1-100, got: $val${RESET}" >&2
        return 1
    fi
}

service_cron_get() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "GET" "/services/$service_id/cron" ""
}

service_cron_set() {
    local service_id="$1"
    local schedule="${2:-}"
    local command="${3:-}"
    local max_unattended="${4:-}"
    _valid_id "$service_id" || return 1
    if [ -z "${schedule//[[:space:]]/}" ]; then
        set_error "Cron schedule must not be empty"
        echo -e "${RED}Error: --cron-set schedule must not be empty${RESET}" >&2
        return 1
    fi
    if [ -z "${command//[[:space:]]/}" ]; then
        set_error "Cron command must not be empty"
        echo -e "${RED}Error: --cron-set command must not be empty${RESET}" >&2
        return 1
    fi
    local body
    body=$(jq -nc --arg s "$schedule" --arg c "$command" '{"entries": [{"schedule": $s, "command": $c}]}')
    if [ -n "$max_unattended" ]; then
        _valid_max_unattended "$max_unattended" || return 1
        body=$(printf '%s' "$body" | jq -c --argjson m "$max_unattended" '. + {"max_unattended": $m}')
    fi
    api_request "PUT" "/services/$service_id/cron" "$body"
}

service_cron_sync() {
    local service_id="$1"
    local max_unattended="${2:-}"
    _valid_id "$service_id" || return 1
    local body='{"sync_crontab":true}'
    if [ -n "$max_unattended" ]; then
        _valid_max_unattended "$max_unattended" || return 1
        body=$(printf '%s' "$body" | jq -c --argjson m "$max_unattended" '. + {"max_unattended": $m}')
    fi
    api_request "PUT" "/services/$service_id/cron" "$body"
}

service_cron_clear() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    api_request "DELETE" "/services/$service_id/cron" ""
}

# ============================================================================
# Snapshot Functions (9)
# ============================================================================

snapshot_list() {
    api_request "GET" "/snapshots" ""
}

snapshot_get() {
    local snapshot_id="$1"
    _valid_id "$snapshot_id" || return 1
    api_request "GET" "/snapshots/$snapshot_id" ""
}

snapshot_session() {
    local session_id="$1"
    _valid_id "$session_id" || return 1
    local name="${2:-}"
    local hot="${3:-false}"

    local body="{}"
    if [ -n "$name" ] || [ "$hot" = "true" ]; then
        body=$(jq -n --arg name "$name" --argjson hot "$hot" \
            '{name: (if $name != "" then $name else null end), "hot": $hot}')
    fi

    api_request "POST" "/sessions/$session_id/snapshot" "$body"
}

snapshot_service() {
    local service_id="$1"
    _valid_id "$service_id" || return 1
    local name="${2:-}"
    local hot="${3:-false}"

    local body="{}"
    if [ -n "$name" ] || [ "$hot" = "true" ]; then
        body=$(jq -n --arg name "$name" --argjson hot "$hot" \
            '{name: (if $name != "" then $name else null end), "hot": $hot}')
    fi

    api_request "POST" "/services/$service_id/snapshot" "$body"
}

snapshot_restore() {
    local snapshot_id="$1"
    _valid_id "$snapshot_id" || return 1
    api_request "POST" "/snapshots/$snapshot_id/restore" "{}"
}

snapshot_delete() {
    local snapshot_id="$1"
    _valid_id "$snapshot_id" || return 1
    api_request_with_sudo "DELETE" "/snapshots/$snapshot_id" ""
}

snapshot_lock() {
    local snapshot_id="$1"
    _valid_id "$snapshot_id" || return 1
    api_request "POST" "/snapshots/$snapshot_id/lock" "{}"
}

snapshot_unlock() {
    local snapshot_id="$1"
    _valid_id "$snapshot_id" || return 1
    api_request_with_sudo "POST" "/snapshots/$snapshot_id/unlock" "{}"
}

snapshot_clone() {
    local snapshot_id="$1"
    _valid_id "$snapshot_id" || return 1
    local clone_type="${2:-session}"
    local name="${3:-}"
    local ports="${4:-}"
    local shell="${5:-}"

    local body
    body=$(jq -n --arg type "$clone_type" '{type: $type}') || return 1
    if [ -n "$name" ]; then
        body=$(printf '%s' "$body" | jq --arg name "$name" '. + {name: $name}') || return 1
    fi
    if [ -n "$ports" ]; then
        local ports_json
        ports_json=$(_ports_json_array "$ports") || return 1
        body=$(printf '%s' "$body" | jq --argjson ports "$ports_json" '. + {ports: $ports}') || return 1
    fi
    if [ -n "$shell" ]; then
        body=$(printf '%s' "$body" | jq --arg shell "$shell" '. + {shell: $shell}') || return 1
    fi

    api_request "POST" "/snapshots/$snapshot_id/clone" "$body"
}

# ============================================================================
# Image Functions (13)
# ============================================================================

image_list() {
    local filter="${1:-}"
    # GET /images/{filter}, or /images when no filter is given
    local endpoint="/images"
    case "$filter" in
        ""|owned|shared|public) ;;
        *)
            set_error "Invalid image filter: $filter"
            echo "Error: image filter must be owned, shared or public" >&2
            return 1 ;;
    esac
    if [ -n "$filter" ]; then
        endpoint="/images/$filter"
    fi
    api_request "GET" "$endpoint" ""
}

image_get() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    api_request "GET" "/images/$image_id" ""
}

image_publish() {
    local source_type="$1"
    local source_id="$2"
    local name="${3:-}"
    local description="${4:-}"
    _valid_id "$source_id" || return 1

    local body
    body=$(jq -n --arg type "$source_type" --arg id "$source_id" --arg name "$name" --arg desc "$description" \
        '{source_type: $type, source_id: $id} + (if $name != "" then {name: $name} else {} end) + (if $desc != "" then {description: $desc} else {} end)') || return 1

    api_request "POST" "/images" "$body"
}

image_delete() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    api_request_with_sudo "DELETE" "/images/$image_id" ""
}

image_lock() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    api_request "POST" "/images/$image_id/lock" "{}"
}

image_unlock() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    api_request_with_sudo "POST" "/images/$image_id/unlock" "{}"
}

image_set_visibility() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    local visibility="$2"
    local body
    body=$(jq -n --arg v "$visibility" '{visibility: $v}') || return 1
    api_request "POST" "/images/$image_id/visibility" "$body"
}

image_grant_access() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    local trusted_key="$2"
    local body
    body=$(jq -n --arg k "$trusted_key" '{api_key: $k}') || return 1
    api_request "POST" "/images/$image_id/grant" "$body"
}

image_revoke_access() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    local trusted_key="$2"
    local body
    body=$(jq -n --arg k "$trusted_key" '{api_key: $k}') || return 1
    api_request "POST" "/images/$image_id/revoke" "$body"
}

image_list_trusted() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    api_request "GET" "/images/$image_id/trusted" ""
}

image_transfer() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    local to_key="$2"
    local body
    body=$(jq -n --arg k "$to_key" '{to_api_key: $k}') || return 1
    api_request_with_sudo "POST" "/images/$image_id/transfer" "$body"
}

image_spawn() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    local name="${2:-}"
    local ports="${3:-}"

    local body
    body=$(jq -n --arg name "$name" 'if $name != "" then {name: $name} else {} end') || return 1
    if [ -n "$ports" ]; then
        local ports_json
        ports_json=$(_ports_json_array "$ports") || return 1
        body=$(printf '%s' "$body" | jq --argjson ports "$ports_json" '. + {ports: $ports}') || return 1
    fi

    api_request "POST" "/images/$image_id/spawn" "$body"
}

image_clone() {
    local image_id="$1"
    _valid_id "$image_id" || return 1
    local name="${2:-}"

    local body
    body=$(jq -n --arg name "$name" 'if $name != "" then {name: $name} else {} end') || return 1

    api_request "POST" "/images/$image_id/clone" "$body"
}
# ============================================================================
# PaaS Logs (portal: GET $PORTAL_BASE/logs/{source}[/stream], partner keys)
# ============================================================================

# Percent-encode one query value (RFC 3986 unreserved characters pass through).
urlencode() {
    local LC_ALL=C s="$1" out="" c i
    for ((i = 0; i < ${#s}; i++)); do
        c="${s:i:1}"
        case "$c" in
            [a-zA-Z0-9.~_-]) out+="$c" ;;
            *) printf -v c '%%%02X' "'$c"; out+="$c" ;;
        esac
    done
    printf '%s' "$out"
}

# Append "key=value" (encoded) to a query string held in variable $1; empty values skipped.
_logs_q() {
    [ -n "$3" ] || return 0
    local -n _q="$1"
    _q+="${_q:+&}$2=$(urlencode "$3")"
}

# Signed portal GET. Usage: _portal_get PATH QUERY OUTFILE HEADERFILE [curl opts...]
# HMAC covers the path only ("ts:GET:/logs/api:"), as the portal verifies conn.request_path.
_portal_get() {
    local path="$1" query="$2" out="$3" hdr="$4"; shift 4
    local creds pk sk timestamp signature=""
    creds=$(get_credentials) || return 1
    pk="${creds%%:*}"; sk="${creds#*:}"
    timestamp=$(date +%s)
    [ -n "$sk" ] && signature=$(hmac_sign "$sk" "$timestamp:GET:$path:")
    local url="$PORTAL_BASE$path${query:+?$query}"
    # Auth headers via curl -K on stdin, never argv
    curl -s "$@" -D "$hdr" -o "$out" -X GET "$url" \
        -K - <<< "$(_auth_cfg "$pk" "$timestamp" "$signature")"
}

_http_status() {
    local code
    code=$(sed -n '1s/^HTTP\/[0-9.]* \([0-9]*\).*/\1/p' "$1" 2>/dev/null)
    printf '%s' "${code:-000}"
}

# Cursor path: a non-empty custom PATH (--cursor-file) is used as-is, relative
# to CWD, and never consults HOME; empty falls back to ~/.unsandbox.
_log_cursor_path() {
    if [ -n "${1:-}" ]; then
        printf '%s' "$1"
        return 0
    fi
    [ -n "${HOME:-}" ] || return 1
    printf '%s/.unsandbox/paas_log_cursor' "$HOME"
}

_read_log_cursor() {
    local ts ago cursor
    cursor=$(_log_cursor_path "${1:-}") || return 1
    # Refuse symlinks: never read through a link planted at our cursor path
    [ -f "$cursor" ] && [ ! -L "$cursor" ] || return 1
    ts=$(head -n1 "$cursor" 2>/dev/null) || return 1
    [[ "$ts" =~ ^[0-9]+$ ]] && [ "$ts" -gt 0 ] || return 1
    ago=$(( $(date +%s) - ts )); [ "$ago" -lt 5 ] && ago=5
    printf '%ss' "$ago"
}

# Atomic private write of stdin to PATH: refuse symlinks (dangling ones too)
# and directories, create a random O_EXCL 0600 temp in PATH's directory before
# any content is written, set mode (default 600, 700 for executables), then
# rename over PATH. Content comes on stdin so secrets never land in any argv.
# Our temp is removed on any error.
_write_private_atomic() {
    local path="$1" mode="${2:-600}" tmp
    if [ -L "$path" ]; then
        echo "Refusing to follow symlink: $path" >&2
        return 1
    fi
    if [ -d "$path" ]; then
        echo "Refusing to overwrite directory: $path" >&2
        return 1
    fi
    tmp=$(umask 077 && mktemp "$(dirname "$path")/.$(basename "$path").XXXXXXXXXX") || return 1
    chmod 600 "$tmp" 2>/dev/null
    if cat > "$tmp" && chmod "$mode" "$tmp" && mv -f "$tmp" "$path"; then
        return 0
    fi
    rm -f "$tmp"
    return 1
}

# Custom --cursor-file never creates or chmods its parent directory; only the
# default ~/.unsandbox is created & tightened to 0700.
_write_log_cursor() {
    local custom="${1:-}" cursor
    if [ -z "$custom" ]; then
        [ -n "${HOME:-}" ] || return 0
        mkdir -p "$HOME/.unsandbox" 2>/dev/null && chmod 700 "$HOME/.unsandbox" 2>/dev/null
    fi
    cursor=$(_log_cursor_path "$custom") || return 0
    date +%s | _write_private_atomic "$cursor" 2>/dev/null || true
}

_logs_source_path() {
    printf '/logs/%s' "${1:-all}"
}

# Library: fetch logs as JSON. logs_fetch [source] [lines] [since] [grep] [level]
logs_fetch() {
    local source="${1:-all}" lines="${2:-100}" since="${3:-5m}" grep_pattern="${4:-}" level="${5:-}"
    local path query="" tmp code rc=0
    path=$(_logs_source_path "$source")
    _logs_q query lines "$lines"; _logs_q query since "$since"
    _logs_q query grep "$grep_pattern"; _logs_q query level "$level"
    tmp=$(umask 077; mktemp -d) || return 1
    _portal_get "$path" "$query" "$tmp/body" "$tmp/hdr" --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" || { rm -rf "$tmp"; return 1; }
    code=$(_http_status "$tmp/hdr")
    if [ "$code" != 200 ]; then
        set_error "HTTP $code $(jq -r '.error // empty' "$tmp/body" 2>/dev/null)"
        rc=1
    fi
    cat "$tmp/body" 2>/dev/null
    rm -rf "$tmp"
    return $rc
}

# Print one "source line" row the way the C client does.
_logs_row() {
    printf '\033[36m%-12s\033[0m %s\n' "$1" "$2"
}

# Cursor file for our INT trap, held in a global so its value is never
# spliced into trap source (no quote injection).
_LOGS_STREAM_CURSOR_FILE=""

# Library + CLI: stream logs (SSE) until Ctrl+C. logs_stream [source] [grep] [level] [cursor_file]
logs_stream() {
    local source="${1:-all}" grep_pattern="${2:-}" level="${3:-}"
    _LOGS_STREAM_CURSOR_FILE="${4:-}"
    local path base_q="" query tmp code curl_rc delay=2 reconnect=0 last=0 started line payload
    path="$(_logs_source_path "$source")/stream"
    _logs_q base_q grep "$grep_pattern"; _logs_q base_q level "$level"
    tmp=$(umask 077; mktemp -d) || return 1
    trap 'rm -rf "$tmp"; _write_log_cursor "$_LOGS_STREAM_CURSOR_FILE"; echo >&2; echo "Stream stopped." >&2; exit 0' INT
    echo "Streaming $source logs... (Ctrl+C to stop)" >&2
    while :; do
        query="$base_q"
        if [ "$reconnect" -eq 1 ] && [ "$last" -gt 0 ]; then
            local gap=$(( $(date +%s) - last + 5 )); [ "$gap" -lt 10 ] && gap=10
            _logs_q query since "${gap}s"
        fi
        : > "$tmp/hdr"; started=$(date +%s)
        set +e
        _portal_get "$path" "$query" /dev/stdout "$tmp/hdr" -N --http1.1 -H "Accept: text/event-stream" \
            -y 120 -Y 1 | while IFS= read -r line; do
                line="${line%$'\r'}"
                case "$line" in
                    "data: "*) payload="${line#data: }" ;;
                    *) continue ;;
                esac
                [ "$payload" = ":keepalive" ] && continue
                date +%s > "$tmp/last"
                if printf '%s' "$payload" | jq -e 'type == "object"' >/dev/null 2>&1; then
                    if printf '%s' "$payload" | jq -e 'has("line")' >/dev/null 2>&1; then
                        local src ln
                        src=$(printf '%s' "$payload" | jq -r '.source // empty')
                        ln=$(printf '%s' "$payload" | jq -r '.line')
                        if [ -n "$src" ]; then _logs_row "$src" "$ln"; else printf '%s\n' "$ln"; fi
                    fi
                else
                    printf '%s\n' "$payload"
                fi
            done
        curl_rc=${PIPESTATUS[0]}
        set -e
        last=$(cat "$tmp/last" 2>/dev/null || echo "$last")
        code=$(_http_status "$tmp/hdr")
        [ $(( $(date +%s) - started )) -gt 30 ] && delay=2
        if [ "$code" = 401 ] || [ "$code" = 403 ]; then
            echo "Error: HTTP $code (auth failed)" >&2
            rm -rf "$tmp"; trap - INT
            return 1
        fi
        # 200 ended, dropped connection, low-speed timeout, empty reply, or 5xx: reconnect
        if [ "$code" = 200 ] || [ "${code:-0}" -ge 500 ] 2>/dev/null || \
           [ "$curl_rc" = 18 ] || [ "$curl_rc" = 56 ] || [ "$curl_rc" = 28 ] || [ "$curl_rc" = 52 ]; then
            sleep "$delay"
            delay=$(( delay * 2 )); [ "$delay" -gt 30 ] && delay=30
            reconnect=1
            continue
        fi
        if [ "$curl_rc" != 0 ]; then
            echo "Error: Stream error: curl exit $curl_rc" >&2
            rm -rf "$tmp"; trap - INT
            return 1
        fi
        break
    done
    rm -rf "$tmp"; trap - INT
    _write_log_cursor "$_LOGS_STREAM_CURSOR_FILE"
    echo "" >&2; echo "Stream stopped." >&2
    return 0
}

_paas_logs_help() {
    cat >&2 << EOF
Usage: $0 paas logs [options]

Fetch or stream PaaS production logs.

Sources:
  --all              All sources (default)
  --api              API server logs
  --portal           Portal server logs
  --pool NODE        Pool node logs (e.g., cammy, ai)
  --source SOURCE    Source string (api, portal, pool/cammy, all)

Options:
  --lines N, -n N    Number of lines (default: 100, max: 10000)
  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)
  --grep PATTERN     Filter log lines by pattern
  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
  --follow, -f       Follow logs in real-time (Ctrl+C to stop)
  --json             Output raw JSON response
  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
  -p KEY             Public key
  -k KEY             Secret key
  -h                 Show this help

Examples:
  $0 paas logs                             # last 100 lines from all sources
  $0 paas logs --api --lines 500           # last 500 API log lines
  $0 paas logs --portal --grep error       # portal logs matching 'error'
  $0 paas logs --pool cammy --since 1h     # cammy pool logs from last hour
  $0 paas logs -l warning                  # warnings and above from all sources
  $0 paas logs --follow                    # follow all logs in real-time
  $0 paas logs --follow -l warning         # follow warnings+ in real-time

Requires a partner API key with log access enabled.
EOF
}

_clamp_lines() {
    local n=0
    if [[ "$1" =~ ^[[:space:]]*(-?)([0-9]{1,9}) ]]; then
        n=$((10#${BASH_REMATCH[2]}))
        [ -n "${BASH_REMATCH[1]}" ] && n=$((-n))
    fi
    [ "$n" -lt 1 ] && n=1
    [ "$n" -gt 10000 ] && n=10000
    printf '%s' "$n"
}

cmd_paas() {
    if [ $# -eq 0 ]; then
        echo "Usage: $0 paas <command> [options]" >&2
        echo "" >&2
        echo "Commands:" >&2
        echo "  logs    Fetch or stream production logs" >&2
        echo "" >&2
        echo "Run '$0 paas <command> -h' for help on a specific command." >&2
        return 1
    fi
    if [ "$1" != "logs" ]; then
        echo "Error: Unknown paas command '$1'" >&2
        echo "Run '$0 paas' for available commands." >&2
        return 1
    fi
    shift
    cmd_paas_logs "$@"
}

cmd_paas_logs() {
    local source="all" lines=100 since="" since_explicit=0 grep_pattern="" level="" follow=0 json=0 help=0 cursor_file=""
    while [ $# -gt 0 ]; do
        case "$1" in
            -p) [ $# -ge 2 ] && { PUBLIC_KEY="$2"; shift; } ;;
            -k) [ $# -ge 2 ] && { SECRET_KEY="$2"; shift; } ;;
            --account) [ $# -ge 2 ] && { ACCOUNT_INDEX="$2"; shift; } ;;
            --source) [ $# -ge 2 ] && { source="$2"; shift; } ;;
            --all) source="all" ;;
            --api) source="api" ;;
            --portal) source="portal" ;;
            --pool) [ $# -ge 2 ] && { source="pool/$2"; shift; } ;;
            --lines|-n) [ $# -ge 2 ] && { lines=$(_clamp_lines "$2"); shift; } ;;
            --since) [ $# -ge 2 ] && { since="$2"; since_explicit=1; shift; } ;;
            --grep) [ $# -ge 2 ] && { grep_pattern="$2"; shift; } ;;
            --level|-l) [ $# -ge 2 ] && { level="$2"; shift; } ;;
            --follow|-f) follow=1 ;;
            --json) json=1 ;;
            --cursor-file) [ $# -ge 2 ] && { cursor_file="$2"; shift; } ;;
            --cursor-file=*) cursor_file="${1#--cursor-file=}" ;;
            -h|--help) help=1 ;;
        esac
        shift
    done
    if [ "$help" -eq 1 ]; then _paas_logs_help; return 0; fi

    local creds
    creds=$(get_credentials 2>/dev/null || true)
    if [ -z "${creds%%:*}" ]; then
        echo "Error: API credentials required." >&2
        echo "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or" >&2
        echo "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or" >&2
        echo "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key" >&2
        return 1
    fi
    if [ "$since_explicit" -eq 0 ]; then
        since=$(_read_log_cursor "$cursor_file") || since="5m"
    fi

    if [ "$follow" -eq 1 ]; then
        logs_stream "$source" "$grep_pattern" "$level" "$cursor_file"
        return
    fi

    local path query="" tmp code err
    path=$(_logs_source_path "$source")
    _logs_q query lines "$lines"; _logs_q query since "$since"
    _logs_q query grep "$grep_pattern"; _logs_q query level "$level"
    tmp=$(umask 077; mktemp -d) || return 1
    if ! _portal_get "$path" "$query" "$tmp/body" "$tmp/hdr" --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}"; then
        echo "Error: Network error fetching logs" >&2
        rm -rf "$tmp"; return 1
    fi
    code=$(_http_status "$tmp/hdr")
    if [ "$code" = 000 ]; then
        echo "Error: Network error fetching logs" >&2
        rm -rf "$tmp"; return 1
    fi
    if [ "$code" != 200 ]; then
        err=$(jq -r '.error // empty' "$tmp/body" 2>/dev/null || true)
        echo "Error: HTTP $code${err:+ — $err}" >&2
        rm -rf "$tmp"; return 1
    fi
    _write_log_cursor "$cursor_file"
    if [ "$json" -eq 1 ]; then
        cat "$tmp/body"; echo
        rm -rf "$tmp"; return 0
    fi
    if ! jq -e '.lines | type == "array"' "$tmp/body" >/dev/null 2>&1; then
        echo "Error: Invalid response format" >&2
        rm -rf "$tmp"; return 1
    fi
    if jq -e 'has("sources")' "$tmp/body" >/dev/null 2>&1; then
        jq -r '.lines[] | select(type == "object") | (.source // "") as $s
            | if $s != "" then "\u001b[36m" + $s + (" " * ([12 - ($s|length), 0] | max)) + "\u001b[0m " + (.line // "")
              else (.line // "") end' "$tmp/body"
    else
        jq -r '.lines[] | if type == "string" then . else tostring end' "$tmp/body"
    fi
    rm -rf "$tmp"
    return 0
}

# ============================================================================
# Key Validation
# ============================================================================

validate_keys() {
    local creds
    creds=$(get_credentials) || return 1
    local pk="${creds%%:*}"
    local sk="${creds#*:}"

    local timestamp
    timestamp=$(date +%s)

    local signature=""
    if [ -n "$sk" ]; then
        signature=$(hmac_sign "$sk" "$timestamp:POST:/keys/validate:")
    fi

    # Auth headers via curl -K on stdin, never argv
    curl -s --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" "$@" -X POST "$API_BASE/keys/validate" \
        -H "Content-Type: application/json" \
        -K - <<< "$(_auth_cfg "$pk" "$timestamp" "$signature")"
}

health_check() {
    local result
    result=$(curl -s --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" -o /dev/null -w '%{http_code}' "$API_BASE/health")
    [ "$result" = "200" ]
}

# ============================================================================
# CLI Implementation
# ============================================================================

# Exit code for an execute / job result: exit_code (or .result.exit_code)
# clamped into 1..255 when non-zero; 1 for a failed / timeout / cancelled job
# or a response with no stdout and no exit_code (nothing verified); else 0.
_exec_exit_code() {
    local code
    code=$(printf '%s' "$1" | jq -r '
        (.exit_code // .result.exit_code) as $ec
        | if $ec != null then ($ec | tostring)
          elif ((.status // "") | IN("failed", "timeout", "cancelled")) then "1"
          elif (.stdout != null or .result.stdout != null) then "0"
          else "1" end' 2>/dev/null) || code=1
    case "$code" in
        ''|*[!0-9-]*) code=1 ;;
    esac
    if [ "$code" -ne 0 ] 2>/dev/null && { [ "$code" -lt 1 ] || [ "$code" -gt 255 ]; }; then
        code=1
    fi
    printf '%s' "$code"
}

# Print stdout / stderr of an execute result (with .result.* fallbacks),
# save artifacts when requested, and exit with our clamped exit code.
_finish_execute() {
    local result="$1"
    if ! printf '%s' "$result" | jq -e . >/dev/null 2>&1; then
        echo -e "${RED}Error: Failed to execute${RESET}" >&2
        exit 1
    fi
    printf '%s' "$result" | jq -r '.stdout // .result.stdout // empty'
    printf '%s' "$result" | jq -r '.stderr // .result.stderr // empty' >&2
    local status
    status=$(printf '%s' "$result" | jq -r '.status // empty')
    case "$status" in
        failed|timeout|cancelled) echo -e "${RED}Error: job $status${RESET}" >&2 ;;
    esac
    local artifact_rc=0
    if [ "${RETURN_ARTIFACTS:-0}" -eq 1 ]; then
        save_artifacts "$result" "${OUTPUT_DIR:-.}" || artifact_rc=1
    fi
    local exit_code
    exit_code=$(_exec_exit_code "$result")
    if [ "$exit_code" -ne 0 ]; then
        exit "$exit_code"
    fi
    exit "$artifact_rc"
}

_is_safe_artifact_name() {
    local name="$1"
    [ -n "$name" ] || return 1
    [ "$name" != "." ] && [ "$name" != ".." ] || return 1
    [[ "$name" != -* ]] || return 1
    [[ "$name" != */* ]] && [[ "$name" != *\\* ]] || return 1
    if LC_ALL=C printf '%s' "$name" | grep -q '[[:cntrl:]]'; then
        return 1
    fi
    local blen
    blen=$(LC_ALL=C printf '%s' "$name" | wc -c | tr -d ' ')
    [ "$blen" -le 255 ] || return 1
    return 0
}

save_artifacts() {
    local result="$1"
    local out_dir="${2:-.}"
    local count
    count=$(echo "$result" | jq -r '(.artifacts // .result.artifacts // []) | length' 2>/dev/null || echo 0)
    [ "$count" -gt 0 ] || return 0

    if [ ! -e "$out_dir" ]; then
        if ! mkdir -p "$out_dir"; then
            echo -e "${RED}Error: cannot create artifact directory: $out_dir${RESET}" >&2
            return 1
        fi
    elif [ ! -d "$out_dir" ]; then
        echo -e "${RED}Error: artifact output path is not a directory: $out_dir${RESET}" >&2
        return 1
    fi

    local failures=0 idx=0 fname b64 target tmp
    while [ "$idx" -lt "$count" ]; do
        fname=$(echo "$result" | jq -r --argjson i "$idx" '(.artifacts // .result.artifacts)[$i].filename // empty')
        b64=$(echo "$result" | jq -r --argjson i "$idx" '(.artifacts // .result.artifacts)[$i] | .content_base64 // .content // empty')
        idx=$((idx + 1))

        if ! _is_safe_artifact_name "$fname"; then
            echo -e "${YELLOW}Warning: skipping artifact with unsafe filename: $fname${RESET}" >&2
            failures=$((failures + 1))
            continue
        fi
        if [ -z "$b64" ]; then
            echo -e "${YELLOW}Warning: skipping artifact $fname with no content${RESET}" >&2
            failures=$((failures + 1))
            continue
        fi

        target="$out_dir/$fname"
        if [ -L "$target" ]; then
            echo -e "${RED}Error: refusing to write artifact through symlink: $target${RESET}" >&2
            failures=$((failures + 1))
            continue
        fi
        tmp=$(mktemp "$out_dir/.un-artifact.XXXXXX") || {
            failures=$((failures + 1))
            continue
        }
        if printf '%s' "$b64" | base64 -d > "$tmp" 2>/dev/null && mv -f "$tmp" "$target"; then
            chmod u+x "$target" 2>/dev/null || true
            echo "Saved: $target" >&2
        else
            rm -f "$tmp"
            echo -e "${RED}Error: could not write artifact: $target${RESET}" >&2
            failures=$((failures + 1))
        fi
    done

    [ "$failures" -eq 0 ]
}

run_file() {
    local file="$1"
    if [ ! -f "$file" ]; then
        echo -e "${RED}Error: File not found: $file${RESET}" >&2
        exit 1
    fi

    local code
    code=$(cat "$file")
    local lang
    lang=$(detect_language "$file") || {
        echo -e "${RED}Error: Cannot detect language${RESET}" >&2
        exit 1
    }

    local result
    result=$(execute "$lang" "$code" "${EXEC_NETWORK:-zerotrust}" "$TARGET_OS" "${RETURN_ARTIFACTS:-0}" "${EXEC_EXTRA:-}")
    _finish_execute "$result"
}

cmd_languages() {
    local json_output=0

    for arg in "$@"; do
        if [ "$arg" = "--json" ]; then
            json_output=1
        fi
    done

    local result
    result=$(get_languages)

    if [ "$json_output" -eq 1 ]; then
        echo "$result" | jq -c '.'
    else
        echo "$result" | jq -r '.[]'
    fi
}

# The accounts.csv our credentials came from, or nothing (globals / env vars).
# Mirrors get_credentials' tiers.
credentials_csv_path() {
    [ -n "${PUBLIC_KEY:-}" ] && [ -n "${SECRET_KEY:-}" ] && return 1
    local row="$ACCOUNT_INDEX"
    if ! [ "$row" -ge 0 ] 2>/dev/null; then
        if { [ -n "${UNSANDBOX_PUBLIC_KEY:-}" ] && [ -n "${UNSANDBOX_SECRET_KEY:-}" ]; } || [ -n "${UNSANDBOX_API_KEY:-}" ]; then
            return 1
        fi
        row="${UNSANDBOX_ACCOUNT:-0}"
    fi
    local path candidates=()
    [ -n "${HOME:-}" ] && candidates+=("$HOME/.unsandbox/accounts.csv")
    candidates+=("./accounts.csv")
    for path in "${candidates[@]}"; do
        if load_accounts_csv "$path" "$row" >/dev/null 2>&1; then
            echo "$path"
            return 0
        fi
    done
    return 1
}

# Replace our secret (2nd field) on the line whose 1st field equals our public
# key. Every other line, field, comment and our order stay as they are.
# Refuses symlinks; random O_EXCL temp 0600 in our same directory, then
# rename. Builtins only: our new secret never lands in any argv.
rewrite_accounts_csv() {
    local path="$1" pk="$2" new_secret="$3"
    local tmp changed=0 line nl first rest
    if [ -L "$path" ]; then
        echo "Refusing to follow symlink: $path" >&2
        return 1
    fi
    # Random O_EXCL 0600 temp (mktemp) before our new secret is written
    tmp=$(umask 077 && mktemp "$(dirname "$path")/.$(basename "$path").XXXXXXXXXX") || return 1
    chmod 600 "$tmp"
    while true; do
        nl=$'\n'
        IFS= read -r line || { nl=""; [ -n "$line" ] || break; }
        if [ "$changed" -eq 0 ] && [[ "$line" == *,* ]] && ! [[ "$line" =~ ^[[:space:]]*# ]]; then
            first="${line%%,*}"
            rest="${line#*,}"
            first="${first#"${first%%[![:space:]]*}"}"
            first="${first%"${first##*[![:space:]]}"}"
            if [ "$first" = "$pk" ]; then
                if [[ "$rest" == *,* ]]; then
                    line="${line%%,*},${new_secret},${rest#*,}"
                else
                    [[ "$rest" == *$'\r' ]] && new_secret="${new_secret}"$'\r'
                    line="${line%%,*},${new_secret}"
                fi
                changed=1
            fi
        fi
        printf '%s%s' "$line" "$nl" >> "$tmp"
        [ -n "$nl" ] || break
    done < "$path"
    if [ "$changed" -eq 1 ] && mv -f "$tmp" "$path"; then
        return 0
    fi
    rm -f "$tmp"
    return 1
}

# un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
# Usage: rotate_secret_request PK SK [OTP CHALLENGE [HEADER_FILE]]
rotate_secret_request() {
    local pk="$1" sk="$2" otp="${3:-}" challenge="${4:-}" hdr_out="${5:-}"
    local endpoint="/keys/self/rotate-secret" body='{}'
    local timestamp signature
    timestamp=$(date +%s)
    signature=$(hmac_sign "$sk" "$timestamp:POST:$endpoint:$body")
    if [ -n "$otp" ] && ! [[ "$challenge" =~ ^[A-Za-z0-9_.:-]{1,256}$ ]]; then
        echo "Error: invalid rotation challenge id; run: un key --rotate" >&2
        return 1
    fi
    local curl_args=(-s --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" -w '\n%{http_code}' -X POST "$API_BASE$endpoint"
        -H "Content-Type: application/json")
    if [ -n "$hdr_out" ]; then
        curl_args+=(-D "$hdr_out")
    fi
    # Authorization, signature, OTP and challenge id go via curl -K on stdin,
    # never argv; the constant {} body can sit on argv.
    curl "${curl_args[@]}" --data-binary "$body" \
        -K - <<< "$(_auth_cfg "$pk" "$timestamp" "$signature" "$otp" "$challenge")" || true
}

cmd_key_rotate() {
    local otp="$1"
    local creds
    if ! creds=$(get_credentials) || [ -z "${creds#*:}" ]; then
        echo -e "${RED}Error: no credentials found${RESET}" >&2
        exit 3
    fi
    local pk="${creds%%:*}"
    local sk="${creds#*:}"
    if [ -z "${HOME:-}" ]; then
        echo -e "${RED}Error: HOME is not set; cannot store rotation state${RESET}" >&2
        exit 1
    fi
    local dir="$HOME/.unsandbox"
    local challenge_file
    challenge_file="$dir/rotate-$(printf '%s' "$pk" | openssl dgst -sha256 2>/dev/null | sed 's/^.* //' | cut -c1-16).challenge"
    local result http_code response_body challenge hdr_file retry_hdr
    hdr_file=$(mktemp) || exit 1
    trap "rm -f '$hdr_file'" EXIT

    if [ -n "$otp" ]; then
        if [ ! -f "$challenge_file" ]; then
            echo -e "${RED}Error: no rotation in progress; run: un key --rotate${RESET}" >&2
            exit 2
        fi
        challenge=$(tr -d ' \t\r\n' < "$challenge_file")
        result=$(rotate_secret_request "$pk" "$sk" "$otp" "$challenge" "$hdr_file")
        # Only drop the challenge once our API is done with it (2xx, or
        # 404 / 410 for an unknown / expired challenge); keep it on
        # 400 / 401 / 403 / 429 / 5xx / curl failure so the user can retry.
        case "$(echo "$result" | tail -1)" in
            2[0-9][0-9]|404|410) rm -f "$challenge_file" ;;
        esac
    else
        result=$(rotate_secret_request "$pk" "$sk" "" "" "$hdr_file")
        http_code=$(echo "$result" | tail -1)
        if [ "$http_code" = "428" ]; then
            challenge=$(echo "$result" | sed '$d' | jq -r '.challenge_id // empty' 2>/dev/null || true)
            if [ -t 0 ]; then
                echo "One-time code emailed to the key owner." >&2
                echo -n "Code: " >&2
                otp=""
                read -r otp || true
                otp="${otp//[[:space:]]/}"
                if [ -z "$otp" ]; then
                    echo -e "${RED}Error: cancelled${RESET}" >&2
                    exit 1
                fi
                result=$(rotate_secret_request "$pk" "$sk" "$otp" "$challenge" "$hdr_file")
            else
                (umask 077 && mkdir -p "$dir")
                chmod 700 "$dir"
                if ! printf '%s' "$challenge" | _write_private_atomic "$challenge_file"; then
                    echo -e "${RED}Error: cannot write $challenge_file${RESET}" >&2
                    exit 1
                fi
                echo "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
                return 0
            fi
        fi
    fi

    http_code=$(echo "$result" | tail -1)
    response_body=$(echo "$result" | sed '$d')
    if [ "$http_code" != "200" ]; then
        if [ "$http_code" = "403" ] && [ "$(echo "$response_body" | jq -r '.error // empty' 2>/dev/null)" = "email_required" ]; then
            echo -e "${RED}Error: this key has no email; add one or use POST /keys/recover${RESET}" >&2
            exit 3
        fi
        if [ "$http_code" = "401" ]; then
            echo -e "${RED}Error: authentication failed${RESET}" >&2
            exit 3
        fi
        retry_hdr=$(_retry_after_from "$hdr_file")
        case "$http_code" in
            402|429) http_error_detail "$http_code" "$response_body" "$retry_hdr" && exit 4 ;;
            403)
                # 403 credit_required / out_of_credit / payment_required /
                # insufficient_credit, or a body naming where to buy credit
                if printf '%s' "$response_body" | jq -e '((.error // "") as $e | ["credit_required","out_of_credit","payment_required","insufficient_credit"] | index($e)) or ([.buy_credit_url, (.fund | objects | .card_url), .topup_url] | map(strings | select(. != "")) | length > 0)' >/dev/null 2>&1; then
                    http_error_detail "$http_code" "$response_body" "$retry_hdr" && exit 4
                fi
                ;;
        esac
        local msg
        msg=$(echo "$response_body" | jq -r '.message // .error // empty' 2>/dev/null || true)
        echo -e "${RED}Error: ${msg:-HTTP $http_code}${RESET}" >&2
        exit 4
    fi
    local new_secret
    new_secret=$(echo "$response_body" | jq -r '.secret // empty' 2>/dev/null || true)
    if [ -z "$new_secret" ]; then
        echo -e "${RED}Error: API returned no secret${RESET}" >&2
        exit 4
    fi

    local csv_path
    if csv_path=$(credentials_csv_path) && rewrite_accounts_csv "$csv_path" "$pk" "$new_secret"; then
        echo "Secret rotated. Updated $csv_path (public key $pk)."
    else
        echo "New secret (shown once, store it now): $new_secret"
        echo "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."
    fi
}

cmd_key() {
    local buy_credit=0 rotate=0 otp=""

    while [ $# -gt 0 ]; do
        case "$1" in
            --buy-credit) buy_credit=1 ;;
            --rotate) rotate=1 ;;
            --otp) otp="${2:-}"; shift ;;
        esac
        shift
    done

    if [ "$rotate" -eq 1 ]; then
        cmd_key_rotate "$otp"
        return
    fi

    local creds pk
    creds=$(get_credentials) || exit 3
    pk="${creds%%:*}"

    if [ "$buy_credit" -eq 1 ]; then
        local url="$PORTAL_BASE/buy-credit?key=$(urlencode "$pk")"
        # Strict http(s) URL: non-empty host not starting with "-", no
        # whitespace or control characters anywhere (UNSANDBOX_PORTAL_URL is
        # user-controlled). Launched with argv only; no eval / sh -c.
        local url_re='^https?://[^-/[:space:][:cntrl:]][^/[:space:][:cntrl:]]*(/[^[:space:][:cntrl:]]*)?$'
        if ! [[ "$url" =~ $url_re ]]; then
            echo -e "${RED}Error: refusing to open invalid URL: $url${RESET}" >&2
            exit 1
        fi
        echo "Opening buy credit page in browser..."
        echo "If browser doesn't open, visit: $url"
        { xdg-open "$url" || open "$url"; } >/dev/null 2>&1 || true
        return
    fi

    local raw code result hdr_file
    hdr_file=$(mktemp) || exit 1
    trap "rm -f '$hdr_file'" EXIT
    raw=$(validate_keys -D "$hdr_file" -w '\n%{http_code}') || { echo -e "${RED}Error: request to $API_BASE/keys/validate failed${RESET}" >&2; exit 1; }
    code="${raw##*$'\n'}"
    result="${raw%$'\n'*}"

    local state reason
    case "$code" in
        200)
            state=$(echo "$result" | jq -r '.status // (if .valid then "active" else "invalid" end)' 2>/dev/null)
            reason="status $state" ;;
        401)
            reason=$(echo "$result" | jq -r '.error // "unauthorized"' 2>/dev/null)
            case "$reason" in
                :expired|expired) state=expired ;;
                :suspended|suspended) state=suspended ;;
                *) state=invalid ;;
            esac ;;
        *)
            http_error_detail "$code" "$result" "$(_retry_after_from "$hdr_file")" && exit 4
            echo -e "${RED}Error: HTTP $code $(echo "$result" | jq -r '.error // .message // empty' 2>/dev/null)${RESET}" >&2
            exit 4 ;;
    esac

    case "$state" in
        active) ;;
        expired)
            echo -e "${RED}Expired${RESET}"
            echo "Public Key: $pk"
            echo -e "${YELLOW}To buy credit: Visit $PORTAL_BASE/buy-credit?key=$(urlencode "$pk")${RESET}"
            exit 3 ;;
        suspended)
            echo -e "${RED}Suspended${RESET}"
            echo "Public Key: $pk"
            exit 3 ;;
        *)
            echo -e "${RED}Invalid${RESET}"
            echo "Public Key: $pk"
            echo "Reason: $reason"
            exit 3 ;;
    esac

    # Billing (ticket #155): billing, else derived from deprecated tier
    # (-1 free, 0 demo, other credit). Tier itself is never printed.
    local billing concurrency credit status vt expires="N/A" remaining="N/A"
    billing=$(echo "$result" | jq -r 'if (.billing | type) == "string" and .billing != "" then .billing
        elif (.tier | type) == "number" then (if .tier == -1 then "free" elif .tier == 0 then "demo" else "credit" end)
        else "N/A" end')
    concurrency=$(echo "$result" | jq -r 'if .concurrency == null then "N/A" else .concurrency end')
    credit=$(echo "$result" | jq -r '.credit_balance_usd // empty')
    status=$(echo "$result" | jq -r '.status // "N/A"')
    vt=$(echo "$result" | jq -r '.valid_through // empty | floor')
    if [ -n "$vt" ]; then
        local secs=$((vt / 1000)) left
        expires=$(date -u -d "@$secs" +%Y-%m-%dT%H:%M:%SZ 2>/dev/null || date -u -r "$secs" +%Y-%m-%dT%H:%M:%SZ)
        left=$((secs - $(date +%s)))
        if [ "$left" -le 0 ]; then
            remaining="expired"
        else
            remaining="$((left / 86400))d $((left % 86400 / 3600))h $((left % 3600 / 60))m"
        fi
    fi

    echo -e "${GREEN}Valid${RESET}"
    echo "Public Key: $pk"
    echo "Billing: $billing"
    echo "Concurrency: $concurrency"
    if [ "$billing" = "credit" ] && [ -n "$credit" ]; then echo "Credit: \$$credit"; fi
    echo "Status: $status"
    echo "Expires: $expires"
    echo "Time Remaining: $remaining"
}

cmd_session() {
    local action=""
    local target=""
    local snapshot_name=""
    local hot="false"
    local vcpu=""
    local shell=""
    local network=""
    local multiplexer=""
    local -a files=()

    while [ $# -gt 0 ]; do
        case "$1" in
            --list|-l) action="list" ;;
            --snapshot) action="snapshot"; target="$2"; shift ;;
            --snapshot-name) snapshot_name="$2"; shift ;;
            --hot) hot="true" ;;
            --info) action="info"; target="$2"; shift ;;
            --kill) action="kill"; target="$2"; shift ;;
            --freeze) action="freeze"; target="$2"; shift ;;
            --unfreeze) action="unfreeze"; target="$2"; shift ;;
            --boost) action="boost"; target="$2"; shift ;;
            --unboost) action="unboost"; target="$2"; shift ;;
            -v|--vcpu)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: $1 requires an integer between 1 and 8${RESET}" >&2
                    exit 1
                fi
                _valid_vcpu "$2" || exit 1
                vcpu="$2"; shift
                ;;
            --shell)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: --shell requires a value${RESET}" >&2
                    exit 1
                fi
                shell="$2"; shift
                ;;
            --tmux) multiplexer="tmux" ;;
            --screen) multiplexer="screen" ;;
            -n|--network)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: $1 requires a value${RESET}" >&2
                    exit 1
                fi
                network="$2"; shift
                ;;
            -f|--file) files+=("$2"); shift ;;
            *) ;;
        esac
        shift
    done

    local input_files_json=""
    if [ ${#files[@]} -gt 0 ]; then
        input_files_json="["
        local first=1
        local fpath
        for fpath in "${files[@]}"; do
            if [ ! -f "$fpath" ]; then
                echo -e "${RED}Error: File not found: $fpath${RESET}" >&2
                exit 1
            fi
            local encoded
            encoded=$(base64 -- "$fpath" 2>/dev/null | tr -d '\r\n')
            local fname
            fname=$(basename "$fpath")
            [ "$first" -eq 0 ] && input_files_json="$input_files_json,"
            input_files_json="$input_files_json$(jq -cn --arg f "$fname" --arg c "$encoded" '{filename: $f, content: $c}')"
            first=0
        done
        input_files_json="$input_files_json]"
    fi

    case "$action" in
        list)
            local result
            result=$(session_list)
            echo "$result" | jq -r '.sessions[] | "\(.id)\t\(.shell)\t\(.status)\t\(.created_at)"' 2>/dev/null || echo "No sessions"
            ;;
        info)
            session_get "$target" | jq .
            ;;
        kill)
            session_destroy "$target"
            echo -e "${GREEN}Session terminated: $target${RESET}"
            ;;
        freeze)
            session_freeze "$target"
            echo -e "${GREEN}Session frozen: $target${RESET}"
            ;;
        unfreeze)
            session_unfreeze "$target"
            echo -e "${GREEN}Session unfreezing: $target${RESET}"
            ;;
        boost)
            session_boost "$target" ${vcpu:+"$vcpu"}
            echo -e "${GREEN}Session boosted: $target${RESET}"
            ;;
        unboost)
            session_unboost "$target"
            echo -e "${GREEN}Session unboosted: $target${RESET}"
            ;;
        snapshot)
            local result
            result=$(snapshot_session "$target" "$snapshot_name" "$hot") || exit 1
            echo -e "${GREEN}Snapshot created${RESET}"
            echo "$result" | jq -r '"ID: \(.snapshot_id // .id)"'
            ;;
        *)
            if [ -n "$shell" ] || [ -n "$multiplexer" ]; then
                if [ -n "$vcpu" ]; then
                    _valid_vcpu "$vcpu" || exit 1
                fi
                local result
                result=$(session_create "${shell:-bash}" "$network" "$vcpu" "$TARGET_OS" "$input_files_json" "$multiplexer") || exit 1
                echo -e "${GREEN}Session created${RESET}"
                echo "$result" | jq -r '"ID: \(.session_id // .id)\nShell: \(.shell // empty)"'
            else
                echo "Usage: bash un.sh session --list|--info ID|--kill ID|--freeze ID|--unfreeze ID|--shell SHELL [--tmux|--screen]" >&2
                exit 1
            fi
            ;;
    esac
}

cmd_service() {
    local action=""
    local target=""
    local name=""
    local ports=""
    local ports_set=0
    local bootstrap=""
    local bootstrap_file=""
    local domains=""
    local domains_set=0
    local service_type=""
    local snapshot_name=""
    local hot="false"
    local fork_no_start=0
    local service_json=0
    local cron_schedule=""
    local cron_command=""
    local max_unattended=""
    local max_unattended_set=0
    local exclusive_count=0
    local svc_vcpu=""
    local svc_network=""
    local svc_unfreeze=""
    local uod_enabled=""
    local uod_lower=""
    local sfp_enabled=""
    local exec_cmd=""
    local dump_bootstrap_file=""
    local dump_file=""
    local env_json=""
    local env_file=""
    local -a files=()

    while [ $# -gt 0 ]; do
        case "$1" in
            --list|-l) action="list" ;;
            --snapshot) action="snapshot"; target="$2"; shift ;;
            --snapshot-name) snapshot_name="$2"; shift ;;
            --hot) hot="true" ;;
            --fork)
                if [ $# -lt 2 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --fork requires a service ID${RESET}" >&2
                    exit 2
                fi
                exclusive_count=$((exclusive_count + 1))
                action="fork"; target="$2"; shift
                ;;
            --cron)
                if [ $# -lt 2 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --cron requires a service ID${RESET}" >&2
                    exit 2
                fi
                exclusive_count=$((exclusive_count + 1))
                action="cron-get"; target="$2"; shift
                ;;
            --cron-set)
                if [ $# -lt 4 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --cron-set requires <service_id> <schedule> <command>${RESET}" >&2
                    exit 2
                fi
                if [ -z "${3//[[:space:]]/}" ]; then
                    echo -e "${RED}Error: --cron-set schedule must not be empty${RESET}" >&2
                    exit 2
                fi
                if [ -z "${4//[[:space:]]/}" ]; then
                    echo -e "${RED}Error: --cron-set command must not be empty${RESET}" >&2
                    exit 2
                fi
                exclusive_count=$((exclusive_count + 1))
                action="cron-set"; target="$2"; cron_schedule="$3"; cron_command="$4"; shift 3
                ;;
            --cron-sync)
                if [ $# -lt 2 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --cron-sync requires a service ID${RESET}" >&2
                    exit 2
                fi
                exclusive_count=$((exclusive_count + 1))
                action="cron-sync"; target="$2"; shift
                ;;
            --cron-clear)
                if [ $# -lt 2 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --cron-clear requires a service ID${RESET}" >&2
                    exit 2
                fi
                exclusive_count=$((exclusive_count + 1))
                action="cron-clear"; target="$2"; shift
                ;;
            --max-unattended)
                if [ $# -lt 2 ] || [ -z "${2:-}" ]; then
                    echo -e "${RED}Error: --max-unattended requires an integer 1-100${RESET}" >&2
                    exit 2
                fi
                _valid_max_unattended "$2" || exit 2
                max_unattended="$2"; max_unattended_set=1; shift
                ;;
            --no-start) fork_no_start=1 ;;
            --json) service_json=1 ;;
            --info) action="info"; target="$2"; shift ;;
            --destroy) action="destroy"; target="$2"; shift ;;
            --freeze) action="freeze"; target="$2"; shift ;;
            --unfreeze) action="unfreeze"; target="$2"; shift ;;
            --lock) action="lock"; target="$2"; shift ;;
            --unlock) action="unlock"; target="$2"; shift ;;
            --add-domain)
                if [ $# -lt 2 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --add-domain requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="add-domain"; target="$2"; shift
                ;;
            --remove-domain)
                if [ $# -lt 2 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --remove-domain requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="remove-domain"; target="$2"; shift
                ;;
            --set-domains)
                if [ $# -lt 2 ] || [ -z "${2:-}" ] || [[ "$2" == -* ]]; then
                    echo -e "${RED}Error: --set-domains requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="set-domains"; target="$2"; shift
                ;;
            --logs)
                if [ $# -lt 2 ] || [ -z "${2:-}" ]; then
                    echo -e "${RED}Error: --logs requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="logs"; target="$2"; shift
                ;;
            --tail)
                if [ $# -lt 2 ] || [ -z "${2:-}" ]; then
                    echo -e "${RED}Error: --tail requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="tail"; target="$2"; shift
                ;;
            --execute)
                if [ $# -lt 3 ] || [ -z "$2" ] || [ -z "$3" ]; then
                    echo -e "${RED}Error: --execute requires service ID and command${RESET}" >&2
                    echo "Usage: bash un.sh service --execute ID CMD" >&2
                    exit 1
                fi
                action="execute"; target="$2"; exec_cmd="$3"; shift 2
                ;;
            --dump-bootstrap)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: --dump-bootstrap requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="dump-bootstrap"; target="$2"; shift
                if [ $# -ge 2 ] && [ -n "$2" ] && [[ "$2" != -* ]]; then
                    dump_bootstrap_file="$2"; shift
                fi
                ;;
            --dump-file)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: --dump-file requires a file path${RESET}" >&2
                    exit 1
                fi
                dump_file="$2"; shift
                ;;
            --redeploy) action="redeploy"; target="$2"; shift ;;
            --resize) action="resize"; target="$2"; shift ;;
            -v|--vcpu)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: $1 requires an integer between 1 and 8${RESET}" >&2
                    exit 1
                fi
                _valid_vcpu "$2" || exit 1
                svc_vcpu="$2"; shift
                ;;
            -n|--network)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: $1 requires a value${RESET}" >&2
                    exit 1
                fi
                svc_network="$2"; shift
                ;;
            --unfreeze-on-demand) svc_unfreeze="true" ;;
            --set-unfreeze-on-demand)
                if [ $# -lt 3 ] || [ -z "$2" ] || [ -z "$3" ]; then
                    echo -e "${RED}Error: --set-unfreeze-on-demand requires service ID and true|false${RESET}" >&2
                    exit 1
                fi
                action="set-unfreeze-on-demand"
                target="$2"
                uod_lower=$(printf '%s' "$3" | tr '[:upper:]' '[:lower:]')
                case "$uod_lower" in
                    true|1) uod_enabled="true" ;;
                    false|0) uod_enabled="false" ;;
                    *)
                        echo -e "${RED}Error: --set-unfreeze-on-demand requires true/false or 1/0, got: $3${RESET}" >&2
                        exit 1
                        ;;
                esac
                shift 2
                ;;
            --show-freeze-page)
                if [ $# -lt 2 ] || [ -z "${2:-}" ]; then
                    echo -e "${RED}Error: --show-freeze-page requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="set-show-freeze-page"; target="$2"; sfp_enabled="true"; shift
                ;;
            --no-show-freeze-page)
                if [ $# -lt 2 ] || [ -z "${2:-}" ]; then
                    echo -e "${RED}Error: --no-show-freeze-page requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="set-show-freeze-page"; target="$2"; sfp_enabled="false"; shift
                ;;
            --auto-unfreeze)
                if [ $# -lt 2 ] || [ -z "${2:-}" ]; then
                    echo -e "${RED}Error: --auto-unfreeze requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="set-unfreeze-on-demand"; target="$2"; uod_enabled="true"; shift
                ;;
            --no-auto-unfreeze)
                if [ $# -lt 2 ] || [ -z "${2:-}" ]; then
                    echo -e "${RED}Error: --no-auto-unfreeze requires a service ID${RESET}" >&2
                    exit 1
                fi
                action="set-unfreeze-on-demand"; target="$2"; uod_enabled="false"; shift
                ;;
            --name) name="$2"; shift ;;
            --ports)
                if [ $# -lt 2 ]; then
                    echo -e "${RED}Error: --ports requires a value${RESET}" >&2
                    exit 2
                fi
                ports="$2"; ports_set=1; shift
                ;;
            --domains)
                if [ $# -lt 2 ]; then
                    echo -e "${RED}Error: --domains requires a value${RESET}" >&2
                    exit 1
                fi
                domains="$2"; domains_set=1; shift
                ;;
            --type) service_type="$2"; shift ;;
            --bootstrap) bootstrap="$2"; shift ;;
            --bootstrap-file) bootstrap_file="$2"; shift ;;
            -e|--env)
                if [ $# -lt 2 ] || [[ "$2" != ?*=* ]]; then
                    echo -e "${RED}Error: Invalid env format '${2:-}' (expected KEY=VAL)${RESET}" >&2
                    exit 1
                fi
                [ -z "$env_json" ] && env_json="{}"
                env_json=$(printf '%s' "$env_json" | _UN_K="${2%%=*}" _UN_V="${2#*=}" jq -c '. + {(env._UN_K): env._UN_V}')
                shift
                ;;
            --env-file)
                if [ $# -lt 2 ] || [ -z "$2" ]; then
                    echo -e "${RED}Error: --env-file requires a file path${RESET}" >&2
                    exit 1
                fi
                env_file="$2"; shift
                ;;
            -f|--file) files+=("$2"); shift ;;
            *) ;;
        esac
        shift
    done

    if [ "$exclusive_count" -gt 1 ]; then
        echo -e "${RED}Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified${RESET}" >&2
        exit 2
    fi

    if [ "$fork_no_start" -eq 1 ] && [ "$action" != "fork" ]; then
        echo -e "${RED}Error: --no-start applies to --fork${RESET}" >&2
        exit 2
    fi

    if [ "$max_unattended_set" -eq 1 ] && [ "$action" != "cron-set" ] && [ "$action" != "cron-sync" ]; then
        echo -e "${RED}Error: --max-unattended applies only to --cron-set or --cron-sync${RESET}" >&2
        exit 2
    fi

    # Build input_files JSON from -f args
    local input_files_json=""
    if [ ${#files[@]} -gt 0 ]; then
        input_files_json="["
        local first=1
        for fpath in "${files[@]}"; do
            if [ ! -f "$fpath" ]; then
                echo -e "${RED}Error: File not found: $fpath${RESET}" >&2
                exit 1
            fi
            local encoded
            encoded=$(base64 -- "$fpath" 2>/dev/null | tr -d '\r\n')
            local fname
            fname=$(basename "$fpath")
            [ "$first" -eq 0 ] && input_files_json="$input_files_json,"
            input_files_json="$input_files_json$(jq -cn --arg f "$fname" --arg c "$encoded" '{filename: $f, content: $c}')"
            first=0
        done
        input_files_json="$input_files_json]"
    fi

    # Resolve bootstrap from file if provided
    if [ -n "$bootstrap_file" ]; then
        if [ ! -f "$bootstrap_file" ]; then
            echo -e "${RED}Error: Bootstrap file not found: $bootstrap_file${RESET}" >&2
            exit 1
        fi
        bootstrap=$(cat "$bootstrap_file")
    fi

    # Resolve env_file content if provided
    local env_file_content=""
    if [ -n "$env_file" ]; then
        if [ ! -f "$env_file" ]; then
            echo -e "${RED}Error: Env file not found: $env_file${RESET}" >&2
            exit 1
        fi
        env_file_content=$(cat -- "$env_file")
    fi

    case "$action" in
        list)
            local result
            result=$(service_list)
            echo "$result" | jq -r '.services[] | "\(.id)\t\(.name)\t\(.status)\t\(.ports | join(","))"' 2>/dev/null || echo "No services"
            ;;
        info)
            service_get "$target" | jq .
            ;;
        destroy)
            service_destroy "$target"
            echo -e "${GREEN}Service destroyed: $target${RESET}"
            ;;
        freeze)
            service_freeze "$target"
            echo -e "${GREEN}Service frozen: $target${RESET}"
            ;;
        unfreeze)
            service_unfreeze "$target"
            echo -e "${GREEN}Service unfreezing: $target${RESET}"
            ;;
        lock)
            service_lock "$target"
            echo -e "${GREEN}Service locked: $target${RESET}"
            ;;
        unlock)
            service_unlock "$target"
            echo -e "${GREEN}Service unlocked: $target${RESET}"
            ;;
        add-domain)
            if [ "$domains_set" -eq 0 ]; then
                echo -e "${RED}Error: --domains required with --add-domain${RESET}" >&2
                exit 1
            fi
            local domain_count
            domain_count=$(jq -n --arg d "$domains" '$d | split(",") | map(gsub("^\\s+|\\s+$"; "")) | map(select(length > 0)) | length')
            if [ "$domain_count" -eq 0 ]; then
                echo -e "${RED}Error: --domains must specify at least one domain with --add-domain${RESET}" >&2
                exit 1
            fi
            local result
            result=$(service_update_domains "$target" "add" "$domains") || exit 1
            echo -e "${GREEN}Domains added to $target${RESET}"
            echo "$result" | jq -r '"Domains: \((.custom_domains // []) | join(", "))"' 2>/dev/null || true
            ;;
        remove-domain)
            if [ "$domains_set" -eq 0 ]; then
                echo -e "${RED}Error: --domains required with --remove-domain${RESET}" >&2
                exit 1
            fi
            local domain_count
            domain_count=$(jq -n --arg d "$domains" '$d | split(",") | map(gsub("^\\s+|\\s+$"; "")) | map(select(length > 0)) | length')
            if [ "$domain_count" -eq 0 ]; then
                echo -e "${RED}Error: --domains must specify at least one domain with --remove-domain${RESET}" >&2
                exit 1
            fi
            local result
            result=$(service_update_domains "$target" "remove" "$domains") || exit 1
            echo -e "${GREEN}Domains removed from $target${RESET}"
            echo "$result" | jq -r '"Domains: \((.custom_domains // []) | join(", "))"' 2>/dev/null || true
            ;;
        set-domains)
            if [ "$domains_set" -eq 0 ]; then
                echo -e "${RED}Error: --domains required with --set-domains${RESET}" >&2
                exit 1
            fi
            local result
            result=$(service_update_domains "$target" "custom_domains" "$domains") || exit 1
            echo -e "${GREEN}Domains set for $target${RESET}"
            echo "$result" | jq -r '"Domains: \((.custom_domains // []) | join(", "))"' 2>/dev/null || true
            ;;
        logs)
            local result
            result=$(service_logs "$target")
            echo "$result" | jq -r '.log // .logs // empty'
            ;;
        tail)
            local result
            result=$(service_tail "$target")
            echo "$result" | jq -r '.log // .logs // empty'
            ;;
        execute)
            local result=""
            local rc=0
            result=$(service_execute "$target" "$exec_cmd") || rc=$?
            if [ -z "$result" ] || ! printf '%s' "$result" | jq -e . >/dev/null 2>&1; then
                [ "$rc" -ne 0 ] && exit 1
                echo -e "${RED}Error: Failed to execute command in service${RESET}" >&2
                exit 1
            fi
            printf '%s' "$result" | jq -j '.stdout // .result.stdout // empty'
            printf '%s' "$result" | jq -j '.stderr // .result.stderr // empty' >&2
            local status
            status=$(printf '%s' "$result" | jq -r '.status // empty')
            case "$status" in
                failed|timeout|cancelled) echo -e "${RED}Error: job $status${RESET}" >&2 ;;
            esac
            local exit_code
            exit_code=$(_exec_exit_code "$result")
            if [ "$exit_code" -eq 0 ]; then
                case "$status" in
                    failed|timeout|cancelled) exit_code=1 ;;
                esac
            fi
            if [ "$exit_code" -ne 0 ]; then
                exit "$exit_code"
            fi
            ;;
        dump-bootstrap)
            _valid_id "$target" || exit 1
            local out_file="${dump_file:-$dump_bootstrap_file}"
            echo "Fetching bootstrap script from $target..." >&2
            local exec_result=""
            local rc=0
            exec_result=$(service_execute "$target" "cat /tmp/bootstrap.sh") || rc=$?
            if [ "$rc" -ne 0 ] || [ -z "$exec_result" ] || ! printf '%s' "$exec_result" | jq -e . >/dev/null 2>&1; then
                echo -e "${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}" >&2
                exit 1
            fi
            local status
            status=$(printf '%s' "$exec_result" | jq -r '.status // empty')
            local exit_code
            exit_code=$(_exec_exit_code "$exec_result")
            if [ "$exit_code" -ne 0 ] || [ "$status" = "failed" ] || [ "$status" = "timeout" ] || [ "$status" = "cancelled" ]; then
                echo -e "${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}" >&2
                exit 1
            fi
            if ! printf '%s' "$exec_result" | jq -e '((.stdout // .result.stdout) | type == "string" and length > 0)' >/dev/null 2>&1; then
                echo -e "${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}" >&2
                exit 1
            fi
            if [ -n "$out_file" ]; then
                local write_err=""
                if ! write_err=$(printf '%s' "$exec_result" | jq -j '.stdout // .result.stdout // empty' | _write_private_atomic "$out_file" 700 2>&1); then
                    echo -e "${RED}Error: Could not write to $out_file: ${write_err:-write failed}${RESET}" >&2
                    exit 1
                fi
                echo "Bootstrap saved to $out_file"
            else
                printf '%s' "$exec_result" | jq -j '.stdout // .result.stdout // empty'
            fi
            ;;
        redeploy)
            local result
            result=$(service_redeploy "$target" "$bootstrap" "$input_files_json") || exit 1
            echo -e "${GREEN}Service redeployed: $target${RESET}"
            ;;
        resize)
            if [ -z "$svc_vcpu" ]; then
                echo -e "${RED}Error: --resize requires --vcpu N (1-8)${RESET}" >&2
                exit 1
            fi
            if ! [[ "$svc_vcpu" =~ ^[0-9]+$ ]] || [ "$svc_vcpu" -lt 1 ] || [ "$svc_vcpu" -gt 8 ]; then
                echo -e "${RED}Error: --vcpu must be between 1 and 8, got: $svc_vcpu${RESET}" >&2
                exit 1
            fi
            service_resize "$target" "$svc_vcpu" >/dev/null || exit 1
            echo -e "${GREEN}Service resized to $svc_vcpu vCPU, $((svc_vcpu * 2)) GB RAM: $target${RESET}"
            ;;
        set-unfreeze-on-demand)
            service_set_unfreeze_on_demand "$target" "$uod_enabled" >/dev/null || exit 1
            echo -e "${GREEN}Service unfreeze_on_demand set to $uod_enabled: $target${RESET}"
            ;;
        set-show-freeze-page)
            service_set_show_freeze_page "$target" "$sfp_enabled" >/dev/null || exit 1
            echo -e "${GREEN}Service show_freeze_page set to $sfp_enabled: $target${RESET}"
            ;;
        snapshot)
            local result
            result=$(snapshot_service "$target" "$snapshot_name" "$hot") || exit 1
            echo -e "${GREEN}Snapshot created${RESET}"
            echo "$result" | jq -r '"ID: \(.snapshot_id // .id)"'
            ;;
        fork)
            if [ "$ports_set" -eq 1 ] && [ -z "$ports" ]; then
                echo -e "${RED}Error: invalid ports '' (expected comma-separated integers 1-65535)${RESET}" >&2
                exit 2
            fi
            local fork_start=""
            if [ "$fork_no_start" -eq 1 ]; then
                fork_start="false"
            fi
            local result
            result=$(service_fork "$target" "$name" "$ports" "$svc_vcpu" "$svc_network" "$fork_start") || exit 1
            if [ "$service_json" -eq 1 ]; then
                printf '%s\n' "$result"
            else
                echo -e "${GREEN}Service forked${RESET}"
                printf '%s' "$result" | jq -r --arg src "$target" '
                    (.service // .) as $s |
                    [
                        (if ($s.id // $s.service_id // "") != "" then "Service ID: \($s.id // $s.service_id)" else empty end),
                        (if ($s.name // "") != "" then "Name: \($s.name)" else empty end),
                        "Forked from: \($s.forked_from // .forked_from // $src)",
                        (if ($s.state // $s.status // "") != "" then "State: \($s.state // $s.status)" else empty end),
                        (if ($s.url // "") != "" then "URL: \($s.url)" else empty end),
                        (if ($s.fork_ms // .fork_ms) != null then "Fork time: \($s.fork_ms // .fork_ms) ms" else empty end)
                    ] | .[]'
            fi
            ;;
        cron-get)
            local result
            result=$(service_cron_get "$target") || exit 1
            if [ "$service_json" -eq 1 ]; then
                printf '%s\n' "$result"
            else
                printf '%s' "$result" | jq -r '
                    if (.entries // [] | length) == 0 then
                        "No cron entries configured"
                    else
                        (.entries[] | "  \(.schedule)  \(.command)")
                    end' 2>/dev/null || printf '%s\n' "$result"
            fi
            ;;
        cron-set)
            local result
            result=$(service_cron_set "$target" "$cron_schedule" "$cron_command" "$max_unattended") || exit 1
            if [ "$service_json" -eq 1 ]; then
                printf '%s\n' "$result"
            else
                echo -e "${GREEN}Cron schedule updated: $target${RESET}"
            fi
            ;;
        cron-sync)
            local result
            result=$(service_cron_sync "$target" "$max_unattended") || exit 1
            if [ "$service_json" -eq 1 ]; then
                printf '%s\n' "$result"
            else
                echo -e "${GREEN}Crontab synced: $target${RESET}"
            fi
            ;;
        cron-clear)
            local result
            result=$(service_cron_clear "$target") || exit 1
            if [ "$service_json" -eq 1 ]; then
                printf '%s\n' "$result"
            else
                echo -e "${GREEN}Cron schedule cleared: $target${RESET}"
            fi
            ;;
        *)
            if [ -n "$name" ]; then
                if [ -n "$svc_vcpu" ]; then
                    if ! [[ "$svc_vcpu" =~ ^[0-9]+$ ]] || [ "$svc_vcpu" -lt 1 ] || [ "$svc_vcpu" -gt 8 ]; then
                        echo -e "${RED}Error: --vcpu must be between 1 and 8, got: $svc_vcpu${RESET}" >&2
                        exit 1
                    fi
                fi
                local result
                result=$(service_create "$name" "$ports" "$bootstrap" "$input_files_json" "$TARGET_OS" "$domains" "$service_type" "$svc_vcpu" "$env_json" "$env_file_content" "$svc_network" "$svc_unfreeze") || exit 1
                echo -e "${GREEN}Service created${RESET}"
                echo "$result" | jq -r '"ID: \(.service_id // .id)\nName: \(.name)"'
            else
                echo "Usage: bash un.sh service --list|--info ID|--destroy ID|--add-domain ID --domains D|--remove-domain ID --domains D|--set-domains ID --domains D|--logs ID|--tail ID|--execute ID CMD|--dump-bootstrap ID [FILE] [--dump-file FILE]|--redeploy ID|--resize ID -v N|--set-unfreeze-on-demand ID true|false|--show-freeze-page ID|--no-show-freeze-page ID|--auto-unfreeze ID|--no-auto-unfreeze ID|--fork ID [--name NAME] [--ports P] [-v N] [-n MODE] [--no-start] [--json]|--cron ID [--json]|--cron-set ID SCHEDULE COMMAND [--max-unattended N] [--json]|--cron-sync ID [--max-unattended N] [--json]|--cron-clear ID [--json]|--name NAME [--unfreeze-on-demand]" >&2
                exit 1
            fi
            ;;
    esac
}

cmd_snapshot() {
    local action=""
    local target=""
    local clone_type=""
    local name=""
    local ports=""
    local shell=""

    while [ $# -gt 0 ]; do
        case "$1" in
            --list|-l) action="list" ;;
            --info) action="info"; target="$2"; shift ;;
            --delete) action="delete"; target="$2"; shift ;;
            --restore) action="restore"; target="$2"; shift ;;
            --lock) action="lock"; target="$2"; shift ;;
            --unlock) action="unlock"; target="$2"; shift ;;
            --clone) action="clone"; target="$2"; shift ;;
            --type) clone_type="$2"; shift ;;
            --name) name="$2"; shift ;;
            --ports) ports="$2"; shift ;;
            --shell) shell="$2"; shift ;;
            *) ;;
        esac
        shift
    done

    case "$action" in
        list)
            local result
            result=$(snapshot_list)
            echo "$result" | jq -r '.snapshots[] | "\(.id)\t\(.name)\t\(.type)\t\(.created_at)"' 2>/dev/null || echo "No snapshots"
            ;;
        info)
            snapshot_get "$target" | jq .
            ;;
        delete)
            snapshot_delete "$target"
            echo -e "${GREEN}Snapshot deleted: $target${RESET}"
            ;;
        restore)
            snapshot_restore "$target"
            echo -e "${GREEN}Snapshot restored${RESET}"
            ;;
        lock)
            snapshot_lock "$target"
            echo -e "${GREEN}Snapshot locked: $target${RESET}"
            ;;
        unlock)
            snapshot_unlock "$target"
            echo -e "${GREEN}Snapshot unlocked: $target${RESET}"
            ;;
        clone)
            local result
            result=$(snapshot_clone "$target" "${clone_type:-session}" "$name" "$ports" "$shell") || exit 1
            echo -e "${GREEN}Snapshot cloned${RESET}"
            echo "$result" | jq .
            ;;
        *)
            echo "Usage: bash un.sh snapshot --list|--info ID|--delete ID|--restore ID|--clone ID [--type TYPE]" >&2
            exit 1
            ;;
    esac
}

cmd_image() {
    local action=""
    local target=""
    local source_type=""
    local visibility_mode=""
    local name=""
    local ports=""
    local description=""
    local filter=""
    local key_arg=""

    while [ $# -gt 0 ]; do
        case "$1" in
            --list|-l) action="list" ;;
            --owned) action="list"; filter="owned" ;;
            --shared) action="list"; filter="shared" ;;
            --public) action="list"; filter="public" ;;
            --grant) action="grant"; target="${2:-}"; key_arg="${3:-}"; shift 2 ;;
            --revoke) action="revoke"; target="${2:-}"; key_arg="${3:-}"; shift 2 ;;
            --trusted) action="trusted"; target="${2:-}"; shift ;;
            --transfer) action="transfer"; target="${2:-}"; key_arg="${3:-}"; shift 2 ;;
            --description) description="${2:-}"; shift ;;
            --info) action="info"; target="$2"; shift ;;
            --delete) action="delete"; target="$2"; shift ;;
            --lock) action="lock"; target="$2"; shift ;;
            --unlock) action="unlock"; target="$2"; shift ;;
            --publish) action="publish"; target="$2"; shift ;;
            --source-type) source_type="$2"; shift ;;
            --visibility) action="visibility"; target="$2"; visibility_mode="$3"; shift 2 ;;
            --spawn) action="spawn"; target="$2"; shift ;;
            --clone) action="clone"; target="$2"; shift ;;
            --name) name="$2"; shift ;;
            --ports) ports="$2"; shift ;;
            *) ;;
        esac
        shift
    done

    case "$action" in
        list)
            local result
            result=$(image_list "$filter") || exit 1
            echo "$result" | jq -r '.images[] | "\(.id)\t\(.name // "-")\t\(.visibility)\t\(.created_at)"' 2>/dev/null || echo "No images"
            ;;
        info)
            image_get "$target" | jq .
            ;;
        delete)
            image_delete "$target"
            echo -e "${GREEN}Image deleted: $target${RESET}"
            ;;
        lock)
            image_lock "$target"
            echo -e "${GREEN}Image locked: $target${RESET}"
            ;;
        unlock)
            image_unlock "$target"
            echo -e "${GREEN}Image unlocked: $target${RESET}"
            ;;
        publish)
            if [ -z "$source_type" ]; then
                echo -e "${RED}Error: --source-type required${RESET}" >&2
                exit 1
            fi
            local result
            result=$(image_publish "$source_type" "$target" "$name" "$description") || exit 1
            echo -e "${GREEN}Image published${RESET}"
            echo "$result" | jq -r '"Image ID: \(.job_id // .id)"'
            ;;
        visibility)
            image_set_visibility "$target" "$visibility_mode"
            echo -e "${GREEN}Visibility set to $visibility_mode${RESET}"
            ;;
        spawn)
            local result
            result=$(image_spawn "$target" "$name" "$ports")
            echo -e "${GREEN}Service spawned from image${RESET}"
            echo "$result" | jq -r '"Service ID: \(.service_id // .id)"'
            ;;
        clone)
            local result
            result=$(image_clone "$target" "$name")
            echo -e "${GREEN}Image cloned${RESET}"
            echo "$result" | jq -r '"Image ID: \(.id)"'
            ;;
        grant)
            if [ -z "$key_arg" ]; then
                echo -e "${RED}Error: --grant requires ID KEY${RESET}" >&2
                exit 1
            fi
            image_grant_access "$target" "$key_arg" >/dev/null || exit 1
            echo -e "${GREEN}Image $target access granted to $key_arg${RESET}"
            ;;
        revoke)
            if [ -z "$key_arg" ]; then
                echo -e "${RED}Error: --revoke requires ID KEY${RESET}" >&2
                exit 1
            fi
            image_revoke_access "$target" "$key_arg" >/dev/null || exit 1
            echo -e "${GREEN}Image $target access revoked from $key_arg${RESET}"
            ;;
        trusted)
            local result
            result=$(image_list_trusted "$target") || exit 1
            local keys
            keys=$(echo "$result" | jq -r '(if type == "array" then . else (.trusted_keys // .trusted // []) end)[] | if type == "object" then (.api_key // .trusted_api_key // tostring) else tostring end')
            if [ -z "$keys" ]; then
                echo "No trusted API keys."
            else
                echo "$keys"
            fi
            ;;
        transfer)
            if [ -z "$key_arg" ]; then
                echo -e "${RED}Error: --transfer requires ID KEY${RESET}" >&2
                exit 1
            fi
            image_transfer "$target" "$key_arg" >/dev/null || exit 1
            echo -e "${GREEN}Image $target transferred to $key_arg${RESET}"
            ;;
        *)
            echo "Usage: bash un.sh image --list|--owned|--shared|--public|--info ID|--delete ID|--publish ID|--spawn ID|--clone ID|--grant ID KEY|--revoke ID KEY|--trusted ID|--transfer ID KEY" >&2
            exit 1
            ;;
    esac
}

show_help() {
    cat << 'EOF'
Unsandbox CLI - Execute code in secure sandboxes

Usage:
  bash un.sh [options] <source_file>
  bash un.sh -s <language> '<code>'
  bash un.sh session [options]
  bash un.sh service [options]
  bash un.sh snapshot [options]
  bash un.sh image [options]
  bash un.sh languages [--json]
  bash un.sh key [--buy-credit]  (buy credit)
  bash un.sh key --rotate [--otp CODE]   Rotate this key's secret (sudo OTP)

Global options:
  --os OS       Target OS: linux (default) or freebsd (execute, session, service)
  --account N   Use account N from accounts.csv

Commands:
  languages     List available programming languages
  key           Validate API key
  session       Manage interactive sessions
  service       Manage persistent services
  snapshot      Manage snapshots
  image         Manage images
  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)

Session options:
  --list        List all sessions
  --shell SHELL Create session with shell
  --tmux        Enable tmux multiplexer persistence
  --screen      Enable GNU screen multiplexer persistence
  --info ID     Get session details
  --kill ID     Terminate session
  --freeze ID   Freeze session
  --unfreeze ID Unfreeze session
  --boost ID    Boost session CPU
  --unboost ID  Unboost session CPU
  --snapshot ID         Create snapshot of session
  --snapshot-name NAME  Name for snapshot
  --hot                 Live snapshot (no freeze)

Service options:
  --list        List all services
  --info ID     Get service details
  --destroy ID  Destroy service
  --snapshot ID Create snapshot of service (with --snapshot-name, --hot)
  --fork ID     Fork service into a new service (--name, --ports, -v, -n, --no-start, --json)
  --no-start    Create forked service without starting it (with --fork)
  --cron ID     Show service cron schedule (optional: --json)
  --cron-set ID SCHEDULE COMMAND
                Set service cron entry (optional: --max-unattended N, --json)
  --cron-sync ID
                Sync crontab from service (optional: --max-unattended N, --json)
  --cron-clear ID
                Clear service cron schedule (optional: --json)
  --max-unattended N
                Max consecutive unattended cron wakes 1-100 (with --cron-set or --cron-sync)
  --json        Output raw JSON response (with --fork, --cron*)
  --freeze ID   Freeze service
  --unfreeze ID Unfreeze service
  --lock ID     Lock service
  --unlock ID   Unlock service
  --add-domain ID     Add custom domains (requires --domains)
  --remove-domain ID  Remove custom domains (requires --domains)
  --set-domains ID    Replace all custom domains (requires --domains)
  --domains DOMAINS   Custom domains (comma-separated)
  --logs ID     Get service logs
  --tail ID     Get last 9000 lines of service logs
  --execute ID CMD      Execute command in service
  --dump-bootstrap ID [FILE]  Dump bootstrap script from service
  --dump-file FILE            Output file path for --dump-bootstrap
  --redeploy ID Re-run bootstrap (supports -f, --bootstrap)
  --resize ID   Resize service (requires -v/--vcpu N, 1-8)
  --show-freeze-page ID     Show freeze page when service is frozen
  --no-show-freeze-page ID  Hide freeze page when service is frozen
  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request
  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service
  --name NAME   Create service with name
  --ports PORTS Service ports (comma-separated)
  --type TYPE   Service type (e.g. minecraft, mumble)
  --bootstrap CMD       Bootstrap command
  --bootstrap-file FILE Bootstrap from file
  -v, --vcpu N          vCPU count (1-8)
  -e, --env KEY=VAL     Set environment variable (can repeat)
  --env-file FILE       Load environment variables from file
  -f, --file FILE       Add input file (can repeat)

Snapshot options:
  --list        List all snapshots
  --info ID     Get snapshot details
  --delete ID   Delete snapshot
  --restore ID  Restore from snapshot
  --lock ID     Lock snapshot
  --unlock ID   Unlock snapshot

Image options:
  --list        List all images
  --owned       List images owned by this key
  --shared      List images shared with this key
  --public      List public images
  --info ID     Get image details
  --delete ID   Delete image
  --lock ID     Lock image
  --unlock ID   Unlock image
  --publish ID  Publish from service/snapshot (needs --source-type)
  --source-type TYPE   Source type (service or snapshot)
  --description TEXT   Description for published image
  --visibility ID MODE Set visibility (private|unlisted|public)
  --spawn ID    Spawn service from image
  --clone ID    Clone image
  --name NAME   Name for spawned service or cloned image
  --ports PORTS Ports for spawned service
  --grant ID KEY       Grant an API key access to an image
  --revoke ID KEY      Revoke an API key's access to an image
  --trusted ID         List API keys with access to an image
  --transfer ID KEY    Transfer image ownership to another API key

Environment:
  UNSANDBOX_PUBLIC_KEY  API public key
  UNSANDBOX_SECRET_KEY  API secret key
EOF
}

# CLI entry point
if [ "${BASH_SOURCE[0]}" = "$0" ]; then
    if [ $# -eq 0 ]; then
        show_help
        exit 1
    fi

    # Pre-scan for --account N, --os OS, and execute -a/-o before dispatching
    RETURN_ARTIFACTS=0
    OUTPUT_DIR="."
    _args=("$@")
    _new_args=()
    _i=0
    _in_subcmd=0
    while [ $_i -lt ${#_args[@]} ]; do
        if [ "$_in_subcmd" -eq 0 ] && [ "${#_new_args[@]}" -gt 0 ]; then
            case "${_new_args[0]}" in
                languages|key|session|service|snapshot|image|paas) _in_subcmd=1 ;;
            esac
        fi
        if [ "${_args[$_i]}" = "--account" ]; then
            if (( _i + 1 >= ${#_args[@]} )); then
                echo -e "${RED}Error: --account requires a non-negative integer${RESET}" >&2
                exit 1
            fi
            _i=$((_i + 1))
            ACCOUNT_INDEX="${_args[$_i]}"
            case "$ACCOUNT_INDEX" in
                ''|*[!0-9]*)
                    echo -e "${RED}Error: --account requires a non-negative integer, got: $ACCOUNT_INDEX${RESET}" >&2
                    exit 1
                    ;;
            esac
        elif [ "${_args[$_i]}" = "--os" ] || [ "${_args[$_i]#--os=}" != "${_args[$_i]}" ]; then
            if [ "${_args[$_i]}" = "--os" ]; then
                if [ $((_i + 1)) -ge ${#_args[@]} ]; then
                    echo -e "${RED}Error: --os requires a value: linux or freebsd${RESET}" >&2
                    exit 1
                fi
                _i=$((_i + 1))
                _os_val="${_args[$_i]}"
            else
                _os_val="${_args[$_i]#--os=}"
            fi
            TARGET_OS=$(normalize_os "$_os_val") || {
                echo -e "${RED}Error: invalid --os '$_os_val' (expected linux or freebsd)${RESET}" >&2
                exit 1
            }
        elif [ "$_in_subcmd" -eq 0 ] && { [ "${_args[$_i]}" = "-a" ] || [ "${_args[$_i]}" = "--artifacts" ]; }; then
            RETURN_ARTIFACTS=1
        elif [ "$_in_subcmd" -eq 0 ] && { [ "${_args[$_i]}" = "-o" ] || [ "${_args[$_i]}" = "--output" ]; }; then
            # -o DIR implies -a
            RETURN_ARTIFACTS=1
            if [ $((_i + 1)) -ge ${#_args[@]} ]; then
                echo -e "${RED}Error: ${_args[$_i]} requires a directory${RESET}" >&2
                exit 1
            fi
            _i=$((_i + 1))
            OUTPUT_DIR="${_args[$_i]}"
        elif [ "$_in_subcmd" -eq 0 ] && case "${_args[$_i]}" in
                -e|--env|-f|--file|-F|--file-path|-n|--network|-v|--vcpu|-p|--public-key|-k|--secret-key) true ;;
                *) false ;;
            esac; then
            _opt="${_args[$_i]}"
            if [ $((_i + 1)) -ge ${#_args[@]} ]; then
                echo -e "${RED}Error: $_opt requires a value${RESET}" >&2
                exit 1
            fi
            _i=$((_i + 1))
            _val="${_args[$_i]}"
            case "$_opt" in
                -e|--env)
                    if [[ "$_val" != ?*=* ]]; then
                        echo -e "${RED}Error: Invalid env format '$_val' (expected KEY=VAL)${RESET}" >&2
                        exit 2
                    fi
                    _exec_env=$(jq -cn --argjson e "${_exec_env:-null}" --arg k "${_val%%=*}" --arg v "${_val#*=}" '($e // {}) + {($k): $v}')
                    ;;
                -f|--file|-F|--file-path)
                    if [ ! -f "$_val" ] || [ ! -r "$_val" ]; then
                        echo -e "${RED}Error: Failed to read input file '$_val'${RESET}" >&2
                        exit 1
                    fi
                    _fname="$_val"
                    case "$_opt" in -f|--file) _fname=$(basename -- "$_val") ;; esac
                    _exec_files=$(base64 -- "$_val" | tr -d '\r\n' | jq -cRs --argjson a "${_exec_files:-[]}" --arg f "$_fname" '$a + [{filename: $f, content: .}]')
                    ;;
                -n|--network) EXEC_NETWORK="$_val" ;;
                -v|--vcpu)
                    if ! [[ "$_val" =~ ^[0-9]+$ ]] || [ "$_val" -lt 1 ] || [ "$_val" -gt 8 ]; then
                        echo -e "${RED}Error: invalid vcpu '$_val' (expected integer 1-8)${RESET}" >&2
                        exit 1
                    fi
                    _exec_vcpu="$_val"
                    ;;
                -p|--public-key) PUBLIC_KEY="$_val" ;;
                -k|--secret-key) SECRET_KEY="$_val" ;;
            esac
        else
            _new_args+=("${_args[$_i]}")
        fi
        _i=$((_i + 1))
    done
    set -- "${_new_args[@]+"${_new_args[@]}"}"
    # Execute extras merged into our POST /execute body
    EXEC_EXTRA=$(jq -cn --argjson e "${_exec_env:-null}" --argjson f "${_exec_files:-null}" --argjson v "${_exec_vcpu:-null}" \
        '{env: $e, input_files: $f, vcpu: $v} | with_entries(select(.value != null))')
    [ "$EXEC_EXTRA" = "{}" ] && EXEC_EXTRA=""

    case "$1" in
        languages)
            shift
            cmd_languages "$@"
            ;;
        key)
            shift
            cmd_key "$@"
            ;;
        session)
            shift
            cmd_session "$@"
            ;;
        service)
            shift
            cmd_service "$@"
            ;;
        snapshot)
            shift
            cmd_snapshot "$@"
            ;;
        image)
            shift
            cmd_image "$@"
            ;;
        paas)
            shift
            cmd_paas "$@"
            ;;
        -s)
            lang="$2"
            code="$3"
            if [ -z "$lang" ] || [ -z "$code" ]; then
                echo -e "${RED}Error: -s requires language and code${RESET}" >&2
                exit 1
            fi
            result=$(execute "$lang" "$code" "${EXEC_NETWORK:-zerotrust}" "$TARGET_OS" "${RETURN_ARTIFACTS:-0}" "${EXEC_EXTRA:-}")
            _finish_execute "$result"
            ;;
        --help|-h)
            show_help
            ;;
        *)
            run_file "$1"
            ;;
    esac
fi
