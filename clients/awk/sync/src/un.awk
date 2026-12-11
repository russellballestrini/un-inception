#!/usr/bin/env -S awk -f
# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# This is free public domain software for the public good of a permacomputer hosted
# at permacomputer.com - an always-on computer by the people, for the people. One
# which is durable, easy to repair, and distributed like tap water for machine
# learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around four values:
#
#   TRUTH    - First principles, math & science, open source code freely distributed
#   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE     - Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across 42+
# programming languages through a unified interface, accessible to all. Code is
# seeds to sprout on any abandoned technology.
#
# Learn more: https://www.permacomputer.com
#
# Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
# software, either in source code form or as a compiled binary, for any purpose,
# commercial or non-commercial, and by any means.
#
# NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
#
# That said, our permacomputer's digital membrane stratum continuously runs unit,
# integration, and functional tests on all of it's own software - with our
# permacomputer monitoring itself, repairing itself, with minimal human in the
# loop guidance. Our agents do their best.
#
# Copyright 2025 TimeHexOn & foxhop & russell@unturf
# https://www.timehexon.com
# https://www.foxhop.net
# https://www.unturf.com/software

#!/usr/bin/awk -f
# un.awk - Unsandbox CLI Client (AWK Implementation)
#
# Usage: awk -f un.awk <source_file>
#
# Note: AWK has limited capabilities, so this uses system() to call curl
# Requires: UNSANDBOX_API_KEY environment variable

BEGIN {
    VERSION = "4.4.0"
    API_BASE = ENVIRON["UNSANDBOX_API_URL"]
    if (API_BASE == "") API_BASE = "https://api.unsandbox.com"
    sub(/\/+$/, "", API_BASE)
    PORTAL_BASE = ENVIRON["UNSANDBOX_PORTAL_URL"]
    if (PORTAL_BASE == "") PORTAL_BASE = "https://unsandbox.com"
    sub(/\/+$/, "", PORTAL_BASE)
    LANGUAGES_CACHE_TTL = 3600  # 1 hour cache TTL
    # No HOME: no cache (never a shared /.unsandbox or /tmp path).
    LANGUAGES_CACHE_FILE = ENVIRON["HOME"] != "" ? ENVIRON["HOME"] "/.unsandbox/languages.json" : ""
    LAST_ERROR = ""
    # Upper bound (seconds) on polling an async service execute job
    SERVICE_JOB_MAX_WAIT = 600

    # Extension to language map
    # Kept in sync with detect_language_from_extension() in clients/c/src/un.c
    split("py:python js:javascript mjs:javascript cjs:javascript ts:typescript rb:ruby " \
          "php:php pl:perl pm:perl raku:raku rakumod:raku p6:raku pl6:raku sh:bash " \
          "bash:bash r:r R:r lua:lua go:go rs:rust c:c cpp:cpp cc:cpp cxx:cpp java:java " \
          "kt:kotlin kts:kotlin m:objc cs:csharp fs:fsharp fsx:fsharp hs:haskell ml:ocaml " \
          "clj:clojure scm:scheme ss:scheme erl:erlang ex:elixir exs:elixir jl:julia d:d " \
          "nim:nim zig:zig v:v cr:crystal dart:dart groovy:groovy f:fortran f90:fortran " \
          "f95:fortran f03:fortran f08:fortran lisp:commonlisp cl:commonlisp lsp:lumbda " \
          "cob:cobol cbl:cobol tcl:tcl awk:awk pro:prolog p:prolog 4th:forth forth:forth " \
          "fth:forth ps1:powershell", pairs, " ")
    for (i in pairs) {
        split(pairs[i], kv, ":")
        ext_map[kv[1]] = kv[2]
    }

    # Colors
    BLUE = "\033[34m"
    RED = "\033[31m"
    GREEN = "\033[32m"
    YELLOW = "\033[33m"
    RESET = "\033[0m"

    # Global credential state
    GLOBAL_ACCOUNT_INDEX = -1

    # Target OS (--os): "" = API default (linux), else linux | freebsd
    TARGET_OS = ""

    # Execute artifacts: -a/--artifacts, -o/--output DIR (-o implies -a)
    RETURN_ARTIFACTS = 0
    ARTIFACTS_DIR = "."

    # Every API curl runs through un_curl: its stdout is exactly curl's, except
    # on HTTP 402 / 429 (and a 403 whose body says credit is required:
    # error credit_required / out_of_credit / payment_required /
    # insufficient_credit, or a buy_credit_url / fund.card_url / topup_url),
    # where status, Retry-After and body go to
    # HTTP_ERR_FILE instead and http_check() reports them (API message,
    # buy-credit URL, retry-after) the way print_http_error() in
    # clients/c/src/un.c does. curl never follows redirects here (no -L), so
    # signed auth headers cannot leak to another origin. --connect-timeout 30
    # bounds the TCP/TLS handshake and --max-time caps
    # each call at UN_CURL_TIMEOUT seconds (default 120) so a stalled API
    # cannot hang our CLI forever.
    # HTTP_ERR_FILE always lives in a fresh private 0700 mktemp dir, never a
    # predictable path like ~/.unsandbox/.un_awk_http_error.<pid> or
    # /tmp/.un_awk_http_error.<pid> (a pre-created symlink there would let
    # "> HTTP_ERR_FILE" clobber an arbitrary file). The dir is removed when awk
    # exits on any path: the cleanup command waits on a pipe that awk holds
    # open until exit, then rm -rf's the dir.
    BEGIN_FAILED = 0
    _c = "umask 077 && mktemp -d \"${TMPDIR:-/tmp}/un_awk_err.XXXXXXXX\""
    HTTP_ERR_DIR = ""
    _c | getline HTTP_ERR_DIR
    close(_c)
    if (HTTP_ERR_DIR == "") {
        print "Error: cannot create private temp dir" > "/dev/stderr"
        BEGIN_FAILED = 1
        exit 1
    }
    HTTP_ERR_CLEANUP = "cat > /dev/null; rm -rf " shq(HTTP_ERR_DIR)
    printf "" | HTTP_ERR_CLEANUP
    HTTP_ERR_FILE = HTTP_ERR_DIR "/err"
    # Secret -H headers (Authorization, X-Timestamp, X-Signature, X-Sudo-*)
    # never reach curl's argv (ps / /proc/PID/cmdline): un_curl moves them into
    # "$_t/k", a 0600 curl -K config inside its private 0700 dir (control chars
    # stripped, \ and " escaped), and rm -rf's the dir when curl returns.
    CURL = "un_curl() { umask 077; _t=$(mktemp -d \"${TMPDIR:-/tmp}/un_awk_c.XXXXXXXX\") || return 1; " \
           ": > \"$_t/k\" || { rm -rf \"$_t\"; return 1; }; _p=; _w=; " \
           "for _a do shift; if [ -n \"$_p\" ]; then _p=; case \"$_a\" in " \
           "Authorization:*|X-Timestamp:*|X-Signature:*|X-Sudo-*|authorization:*|x-timestamp:*|x-signature:*|x-sudo-*) " \
           "printf 'header = \"%s\"\\n' \"$(printf %s \"$_a\" | tr -d '\\000-\\037\\177' | sed 's/[\\\\\"]/\\\\&/g')\" >> \"$_t/k\";; " \
           "*) set -- \"$@\" -H \"$_a\";; esac; continue; fi; " \
           "case \"$_a\" in -H|--header) _p=1;; -w|--write-out|--write-out=*) _w=1; set -- \"$@\" \"$_a\";; *) set -- \"$@\" \"$_a\";; esac; done; " \
           "[ -z \"$_p\" ] || set -- \"$@\" -H; " \
           "curl --connect-timeout 30 --max-time \"${UN_CURL_TIMEOUT:-120}\" -K \"$_t/k\" \"$@\" -D \"$_t/h\" > \"$_t/b\"; _r=$?; " \
           "_c=$(grep '^HTTP/' \"$_t/h\" | tail -n 1 | cut -d ' ' -f 2 | tr -d '\\r'); " \
           "_e=; case \"$_c\" in 402|429) _e=1 ;; " \
           "403) grep -Eq '\"error\"[[:space:]]*:[[:space:]]*\"(credit_required|out_of_credit|payment_required|insufficient_credit)\"|\"(buy_credit_url|card_url|topup_url)\"' \"$_t/b\" && _e=1 ;; esac; " \
           "if [ -z \"$_w\" ]; then if [ \"$_r\" -ne 0 ]; then _e=1; else case \"$_c\" in 2[0-9][0-9]) ;; *) _e=1 ;; esac; fi; fi; " \
           "if [ -n \"$_e\" ]; then " \
           "_ra=$(grep -i '^retry-after:' \"$_t/h\" | tail -n 1 | cut -d : -f 2- | tr -d ' \\r'); " \
           "{ echo \"${_c:-0}\"; echo \"$_ra\"; cat \"$_t/b\"; } > " shq(HTTP_ERR_FILE) "; " \
           "else cat \"$_t/b\"; fi; rm -rf \"$_t\"; return $_r; }; un_curl"

    # Our CLI lives in END and reads ARGV itself; exit here so awk never tries
    # to open "key", "session", ... as input files. END still runs.
    exit
}

# ============================================================================
# Utility Functions
# ============================================================================

function version() {
    return VERSION
}

function last_error() {
    return LAST_ERROR
}

function set_error(msg) {
    LAST_ERROR = msg
}

# Compound suffixes (".deno.ts", ".dotnet.cs") are checked before the single
# extension, matching detect_language_from_extension() in clients/c/src/un.c.
# The basename must be longer than the suffix ("x.deno.ts", not ".deno.ts").
function compound_language(filename    , base, blen) {
    base = filename
    sub(/^.*\//, "", base)
    blen = length(base)
    if (blen > 8 && substr(base, blen - 7) == ".deno.ts") return "deno"
    if (blen > 10 && substr(base, blen - 9) == ".dotnet.cs") return "dotnet"
    return ""
}

function detect_language(filename    , ext, lang) {
    if (filename == "") return ""
    lang = compound_language(filename)
    if (lang != "") return lang
    ext = get_extension(filename)
    if (ext in ext_map) {
        return ext_map[ext]
    }
    return ""
}

function hmac_sign(secret, message) {
    if (secret == "" || message == "") return ""
    return hmac_sign_stdin(secret, message)
}

# First JSON string value of key in body ("" if absent).
function json_str_field(body, key    , arr) {
    if (match(body, "\"" key "\"[ \t\r\n]*:[ \t\r\n]*\"(([^\"\\\\]|\\\\.)*)\"", arr)) return json_unescape(arr[1])
    return ""
}

# First JSON number (or numeric string) value of key in body ("" if absent).
function json_num_field(body, key    , arr) {
    if (match(body, "\"" key "\"[ \t\r\n]*:[ \t\r\n]*\"?\\$?(-?[0-9]+(\\.[0-9]+)?)", arr)) return arr[1]
    return ""
}

# Print an HTTP error to stderr: 402 / 429 / credit-403 with API message,
# buy-credit URL (buy_credit_url, fund.card_url, topup_url) and Retry-After /
# retry_after(_s), 401+timestamp clock-drift hint, network failure (code 0),
# or generic non-2xx HTTP status + body.
function print_http_error(code, body, retry_hdr    , err, msg, bal, ra, url, trimmed) {
    err = json_str_field(body, "error")
    msg = json_str_field(body, "message")
    url = json_str_field(body, "buy_credit_url")
    if (url == "") url = json_str_field(body, "card_url")
    if (url == "") url = json_str_field(body, "topup_url")
    if (code == 402) {
        if (err == "deep_freeze") print RED "Error: Account in deep freeze (HTTP 402)" RESET > "/dev/stderr"
        else if (err == "out_of_credit") print RED "Error: Out of credit (HTTP 402)" RESET > "/dev/stderr"
        else print RED "Error: Payment required (HTTP 402)" RESET > "/dev/stderr"
        if (msg != "") print "  " msg > "/dev/stderr"
        else if (err != "") print "  " err > "/dev/stderr"
        bal = json_num_field(body, "credit_balance_usd")
        if (bal == "") bal = json_num_field(body, "balance")
        if (bal != "") print "  Balance: $" bal > "/dev/stderr"
    } else if (code == 403 && (err == "credit_required" || err == "out_of_credit" || err == "payment_required" || err == "insufficient_credit" || url != "")) {
        if (err == "out_of_credit") print RED "Error: Out of credit (HTTP 403)" RESET > "/dev/stderr"
        else print RED "Error: Credit required (HTTP 403)" RESET > "/dev/stderr"
        if (msg != "") print "  " msg > "/dev/stderr"
        else if (err != "") print "  " err > "/dev/stderr"
    } else if (code == 429) {
        if (msg != "") print RED "Error: Rate limit exceeded (HTTP 429): " msg RESET > "/dev/stderr"
        else if (err != "") print RED "Error: Rate limit exceeded (HTTP 429): " err RESET > "/dev/stderr"
        else print RED "Error: Too many requests (HTTP 429). Please wait and try again." RESET > "/dev/stderr"
        ra = json_num_field(body, "retry_after")
        if (ra == "") ra = json_num_field(body, "retry_after_s")
        if (ra == "") ra = retry_hdr
        if (ra != "" && ra != "0") print "  Retry after " ra " seconds." > "/dev/stderr"
    } else if (code == 401 && index(tolower(body), "timestamp") > 0) {
        print RED "Error: Request timestamp expired (must be within 5 minutes of server time)" RESET > "/dev/stderr"
        print YELLOW "Your computer's clock may have drifted." RESET > "/dev/stderr"
        print "Check your system time and sync with NTP if needed:" > "/dev/stderr"
        print "  Linux:   sudo ntpdate -s time.nist.gov" > "/dev/stderr"
        print "  macOS:   sudo sntp -sS time.apple.com" > "/dev/stderr"
        print "  Windows: w32tm /resync" > "/dev/stderr"
        return
    } else if (code == 0) {
        print RED "Error: Network request failed" RESET > "/dev/stderr"
        trimmed = body
        gsub(/^[ \t\r\n]+|[ \t\r\n]+$/, "", trimmed)
        if (trimmed != "") print trimmed > "/dev/stderr"
        return
    } else {
        print RED "Error: HTTP " code RESET > "/dev/stderr"
        trimmed = body
        gsub(/^[ \t\r\n]+|[ \t\r\n]+$/, "", trimmed)
        if (trimmed != "") print trimmed > "/dev/stderr"
    }
    if (url != "") {
        print "  Buy credit: " url > "/dev/stderr"
        print "Hint: add credit with 'un key --buy-credit' or open " url > "/dev/stderr"
    }
}

# After each API curl: if un_curl recorded a 402 / 429 / credit-403, report
# it and exit.
function http_check(exit_code    , st, ra, body, line) {
    auth_rm()
    st = ""
    if ((getline st < HTTP_ERR_FILE) <= 0) { close(HTTP_ERR_FILE); return }
    ra = ""
    getline ra < HTTP_ERR_FILE
    body = ""
    while ((getline line < HTTP_ERR_FILE) > 0) body = body line "\n"
    close(HTTP_ERR_FILE)
    system("rm -f " shq(HTTP_ERR_FILE))
    print_http_error(st + 0, body, ra)
    exit (exit_code != "" ? exit_code : 1)
}

# system() for an API curl, followed by http_check().
function api_system(c    , r) {
    r = system(c)
    http_check()
    return r
}

# Quote s for /bin/sh.
function shq(s) {
    gsub(/'/, "'\\''", s)
    return "'" s "'"
}

# Write a request body to a 0600 file inside a fresh 0700 mktemp dir and return
# its path. curl reads it with --data-binary @file, so the body never passes
# through shell quoting (quotes, backslashes, newlines, $ all survive) and never
# reaches an argv. body_rm() removes the file and its dir.
function body_file(data    , cmd, dir, f) {
    cmd = "umask 077 && mktemp -d \"${TMPDIR:-/tmp}/un_awk.XXXXXXXX\""
    dir = ""
    cmd | getline dir
    close(cmd); http_check()
    if (dir == "") {
        print RED "Error: cannot create temp dir" RESET > "/dev/stderr"
        exit 1
    }
    f = dir "/body"
    system("umask 077 && : > " shq(f))
    printf "%s", data > f
    close(f)
    return f
}

function body_rm(f    , dir) {
    dir = f
    sub(/\/[^\/]*$/, "", dir)
    system("rm -rf " shq(dir))
}

# One curl -K config line `header = "Name: value"`. Control chars are dropped
# (no header or config-line injection) and \ and " are backslash-escaped for
# curl's quoted-string syntax.
function curl_cfg_header(name, value) {
    gsub(/[\000-\037\177]/, "", value)
    gsub(/\\/, "\\\\&", value)
    gsub(/"/, "\\\\&", value)
    return "header = \"" name ": " value "\"\n"
}

# Write Authorization / X-Timestamp / X-Signature (and, when otp is set,
# X-Sudo-OTP / X-Sudo-Challenge) to a private 0600 curl config file via
# body_file() and return its path. curl reads it with -K, so the OTP, the
# challenge id and the signature never reach a shell command line or argv.
# Remove it with body_rm() right after the curl command closes. pk defaults to
# GLOBAL_PUBLIC_KEY.
function auth_cfg_file(ts, sig, otp, challenge, pk    , cfg) {
    if (pk == "") pk = GLOBAL_PUBLIC_KEY
    cfg = curl_cfg_header("Authorization", "Bearer " pk)
    if (sig != "") cfg = cfg curl_cfg_header("X-Timestamp", ts) curl_cfg_header("X-Signature", sig)
    if (otp != "") {
        cfg = cfg curl_cfg_header("X-Sudo-OTP", otp)
        if (challenge != "") cfg = cfg curl_cfg_header("X-Sudo-Challenge", challenge)
    }
    return body_file(cfg)
}

# curl args for one signed API call: "-K 'FILE' " where FILE is a private
# 0600 auth_cfg_file() holding Authorization / X-Timestamp / X-Signature, so
# neither the bearer nor the signature ever reaches /bin/sh -c's or curl's
# argv. Every API curl is followed by http_check() (directly or through
# api_system()), which calls auth_rm() to delete it right after curl returns,
# on every path including error exits.
function auth_k(ts, sig, pk) {
    auth_rm()
    AUTH_KF = auth_cfg_file(ts, sig, "", "", pk)
    return "-K " shq(AUTH_KF) " "
}

function auth_rm() {
    if (AUTH_KF != "") { body_rm(AUTH_KF); AUTH_KF = "" }
}

# Resource IDs are concatenated into URL paths; reject anything that is not
# a single plain path segment (no "/", "..", "?", "#", "%", whitespace, etc.).
function path_id(id, label) {
    if (label == "") label = "resource ID"
    if (id == "" || length(id) > 256 || index(id, "..") > 0 || id !~ /^[A-Za-z0-9._-]+$/) {
        print RED "Error: invalid " label ": " id RESET > "/dev/stderr"
        exit 1
    }
    return id
}

# Server-issued sudo challenge ids must be a plain token.
function valid_challenge_id(s) {
    return s ~ /^[A-Za-z0-9_.:-]+$/ && length(s) <= 256
}

# Decode a JSON string body (the text between the quotes).
function json_unescape(s    , out, c, i, n) {
    out = ""; n = length(s)
    for (i = 1; i <= n; i++) {
        c = substr(s, i, 1)
        if (c != "\\" || i == n) { out = out c; continue }
        c = substr(s, ++i, 1)
        if (c == "n") out = out "\n"
        else if (c == "t") out = out "\t"
        else if (c == "r") out = out "\r"
        else if (c == "b") out = out "\b"
        else if (c == "f") out = out "\f"
        else if (c == "u" && i + 4 <= n) {
            out = out sprintf("%c", strtonum("0x" substr(s, i + 1, 4))); i += 4
        }
        else out = out c
    }
    return out
}

# SHA-256 hex of (printf escapes in prefix_esc) followed by data's raw bytes.
# Bytes travel through a coprocess's stdin only; nothing reaches an argv.
function sh_sha256(prefix_esc, data    , cmd, out) {
    cmd = "sh -c 'IFS= read -r p; printf \"$p\"; cat' | openssl dgst -sha256 | sed 's/^.* //'"
    printf "%s\n%s", prefix_esc, data |& cmd
    close(cmd, "to")
    out = ""
    cmd |& getline out
    close(cmd); http_check()
    return out
}

# Byte value of each one-byte string, 0..255. Under gawk -b or LC_ALL=C,
# sprintf("%c", n) is the single byte n, so the table covers every byte. In a
# UTF-8 locale (our shebang runs plain awk, so the caller's locale applies)
# sprintf("%c", n) for n >= 128 is the two-byte character U+00nn and length()
# / substr() count characters, not bytes; those entries then key Latin-1
# characters. Byte-exact callers (hmac_sign_stdin, urlenc) therefore only use
# ORD on pure-ASCII input and send anything else through bytes_hex().
function ord_init(    i) {
    if (ORD_READY) return
    for (i = 0; i < 256; i++) ORD[sprintf("%c", i)] = i
    ORD_READY = 1
}

# Raw bytes of s as lowercase hex pairs (k[1..n]), independent of the locale.
# s travels on od's stdin only, never an argv. Returns n.
function bytes_hex(s, k    , cmd, hex, h, n, i, m, t) {
    cmd = "od -An -tx1 -v"
    printf "%s", s |& cmd
    close(cmd, "to")
    hex = ""
    while ((cmd |& getline h) > 0) hex = hex " " h
    close(cmd); http_check()
    delete k
    n = 0; m = split(hex, t, /[ \t]+/)
    for (i = 1; i <= m; i++) if (t[i] != "") k[++n] = t[i]
    return n
}

# HMAC-SHA256 (RFC 2104) built from plain SHA-256, so our secret never appears
# on any command line (openssl -hmac would put it in argv). Key bytes come from
# ORD for ASCII secrets and from bytes_hex() otherwise, so a non-ASCII secret
# is signed over its UTF-8 bytes whatever the locale.
function hmac_sign_stdin(secret, message    , i, b, kh, klen, ip, op, inner, inner_esc, kb, raw) {
    ord_init()
    raw = (secret !~ /^[\001-\177]*$/)
    klen = raw ? bytes_hex(secret, kb) : length(secret)
    kh = ""
    if (klen > 64) { kh = sh_sha256("", secret); klen = 32 }
    ip = ""; op = ""
    for (i = 1; i <= 64; i++) {
        if (i > klen) b = 0
        else if (kh != "") b = strtonum("0x" substr(kh, 2 * i - 1, 2))
        else if (raw) b = strtonum("0x" kb[i])
        else b = ORD[substr(secret, i, 1)]
        ip = ip sprintf("\\%03o", xor(b, 54))
        op = op sprintf("\\%03o", xor(b, 92))
    }
    inner = sh_sha256(ip, message)
    inner_esc = ""
    for (i = 1; i <= 32; i++) inner_esc = inner_esc sprintf("\\%03o", strtonum("0x" substr(inner, 2 * i - 1, 2)))
    return sh_sha256(op inner_esc, "")
}

function health_check(    cmd, result) {
    cmd = CURL " -s -o /dev/null -w '%{http_code}' " shq(API_BASE "/health")
    cmd | getline result
    close(cmd); http_check()
    return (result == "200")
}

# True when path is a regular file and not a symlink (private reads refuse
# to follow symlinks).
function safe_regular_file(path) {
    if (path == "") return 0
    return (system("test ! -L " shq(path) " && test -f " shq(path)) == 0)
}

# ~/.unsandbox, or "" when HOME is unset or empty (never "/.unsandbox").
function unsandbox_home_dir() {
    return (ENVIRON["HOME"] != "") ? ENVIRON["HOME"] "/.unsandbox" : ""
}

function load_accounts_csv(row    , dir, path, line, fields, count, pk, sk) {
    dir = unsandbox_home_dir()
    count = -1
    pk = ""
    sk = ""
    # Try ~/.unsandbox/accounts.csv first
    path = (dir != "") ? dir "/accounts.csv" : ""
    if (safe_regular_file(path)) while ((getline line < path) > 0) {
        if (line ~ /^[[:space:]]*$/ || line ~ /^[[:space:]]*#/) continue
        count++
        if (count == row) {
            split(line, fields, ",")
            pk = fields[1]; sk = fields[2]
            gsub(/^[[:space:]]+|[[:space:]]+$/, "", pk)
            gsub(/^[[:space:]]+|[[:space:]]+$/, "", sk)
            close(path)
            GLOBAL_PUBLIC_KEY = pk; GLOBAL_SECRET_KEY = sk
            return 1
        }
    }
    if (path != "") close(path)
    # Try ./accounts.csv as fallback
    count = -1; path = "accounts.csv"
    if (safe_regular_file(path)) while ((getline line < path) > 0) {
        if (line ~ /^[[:space:]]*$/ || line ~ /^[[:space:]]*#/) continue
        count++
        if (count == row) {
            split(line, fields, ",")
            pk = fields[1]; sk = fields[2]
            gsub(/^[[:space:]]+|[[:space:]]+$/, "", pk)
            gsub(/^[[:space:]]+|[[:space:]]+$/, "", sk)
            close(path)
            GLOBAL_PUBLIC_KEY = pk; GLOBAL_SECRET_KEY = sk
            return 1
        }
    }
    close(path)
    return 0
}

function get_api_keys(    public_key, secret_key, cmd, default_index) {
    # Priority 1: already set via -p/-k flags
    if (GLOBAL_PUBLIC_KEY != "" && GLOBAL_SECRET_KEY != "") { return }

    # Priority 2: --account N bypasses env vars
    if (GLOBAL_ACCOUNT_INDEX >= 0) {
        if (load_accounts_csv(GLOBAL_ACCOUNT_INDEX)) {
            if (GLOBAL_PUBLIC_KEY != "") return
        }
        print RED "Error: Account index " GLOBAL_ACCOUNT_INDEX " not found in accounts.csv" RESET > "/dev/stderr"
        exit 1
    }

    # Priority 3: env vars UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY
    public_key = ENVIRON["UNSANDBOX_PUBLIC_KEY"]
    secret_key = ENVIRON["UNSANDBOX_SECRET_KEY"]
    if (public_key != "" && secret_key != "") {
        GLOBAL_PUBLIC_KEY = public_key; GLOBAL_SECRET_KEY = secret_key; return
    }

    # Fallback to legacy UNSANDBOX_API_KEY for backwards compat
    if (public_key == "") {
        public_key = ENVIRON["UNSANDBOX_API_KEY"]
        secret_key = ""
    }
    if (public_key != "") {
        GLOBAL_PUBLIC_KEY = public_key; GLOBAL_SECRET_KEY = secret_key; return
    }

    # Priority 4/5: accounts.csv with UNSANDBOX_ACCOUNT env var or row 0
    default_index = ENVIRON["UNSANDBOX_ACCOUNT"]
    if (default_index == "") default_index = 0
    if (load_accounts_csv(default_index + 0)) {
        if (GLOBAL_PUBLIC_KEY != "") return
    }

    print RED "Error: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set" RESET > "/dev/stderr"
    exit 1
}

function get_extension(filename) {
    n = split(filename, parts, ".")
    # A dot in a directory name ("pkg.d/run") is not an extension
    if (n > 1 && index(parts[n], "/") == 0) {
        return parts[n]
    }
    return ""
}

# Comma-separated ports as a JSON-safe list of integers 1..65535 (normalised);
# anything else prints an error to stderr and exits 1 before JSON splicing.
function ports_csv(ports    , parts, n, i, p, out) {
    n = split(ports, parts, ",")
    out = ""
    for (i = 1; i <= n; i++) {
        p = parts[i]
        gsub(/^[ \t]+|[ \t]+$/, "", p)
        if (p !~ /^[0-9]+$/ || length(p) > 5 || p + 0 < 1 || p + 0 > 65535) {
            print "Error: invalid ports '" ports "' (expected comma-separated integers 1-65535)" > "/dev/stderr"
            exit 1
        }
        out = out (i > 1 ? "," : "") (p + 0)
    }
    if (n < 1) {
        print "Error: invalid ports '" ports "' (expected comma-separated integers 1-65535)" > "/dev/stderr"
        exit 1
    }
    return out
}

# vcpu as a positive integer; anything else prints an error and exits 1.
function vcpu_int(vcpu) {
    if (vcpu !~ /^[0-9]+$/ || vcpu + 0 <= 0) {
        print "Error: invalid vcpu '" vcpu "' (expected a positive integer)" > "/dev/stderr"
        exit 1
    }
    return vcpu + 0
}

# JSON string escape: \ " \n \r \t \b \f, every other C0 control as \u00XX.
function escape_json(s    , out, i, c, n) {
    gsub(/\\/, "\\\\", s)
    gsub(/"/, "\\\"", s)
    gsub(/\n/, "\\n", s)
    gsub(/\r/, "\\r", s)
    gsub(/\t/, "\\t", s)
    gsub(/\010/, "\\b", s)
    gsub(/\f/, "\\f", s)
    if (s !~ /[\001-\037]/) return s
    ord_init()
    out = ""; n = length(s)
    for (i = 1; i <= n; i++) {
        c = substr(s, i, 1)
        if (c ~ /[\001-\037]/) out = out sprintf("\\u%04x", ORD[c])
        else out = out c
    }
    return out
}

# Target OS: lowercase linux or freebsd, "" for anything else
function normalize_os(value    , v) {
    v = tolower(value)
    if (v == "linux" || v == "freebsd") return v
    set_error("invalid os '" value "' (expected linux or freebsd)")
    return ""
}

# JSON fragment ,"os":"..." when a target OS is set, "" otherwise
function os_json(target_os) {
    if (target_os == "") return ""
    return ",\"os\":\"" target_os "\""
}

function execute(filename    , ext, language, code, line) {
    # Get extension and language
    ext = get_extension(filename)
    language = detect_language(filename)

    if (language == "") {
        print RED "Error: Unknown extension: ." ext RESET > "/dev/stderr"
        exit 1
    }

    # Read file content
    code = ""
    while ((getline line < filename) > 0) {
        if (code != "") code = code "\n"
        code = code line
    }
    close(filename)

    execute_code(language, code)
}

# Execute options gathered by the CLI loop (-e/-f/-F/-n/-v): EXEC_ENV_N /
# EXEC_ENV_K[i] / EXEC_ENV_V[i], EXEC_FILE_N / EXEC_FILE[i] / EXEC_FILE_KEEP[i],
# EXEC_NETWORK, EXEC_VCPU. Returns the extra ",key:value" JSON members.
function exec_opts_json(    out, i, fname, b64, cmd) {
    out = ""
    if (EXEC_ENV_N > 0) {
        out = out ",\"env\":{"
        for (i = 1; i <= EXEC_ENV_N; i++) {
            if (i > 1) out = out ","
            out = out "\"" escape_json(EXEC_ENV_K[i]) "\":\"" escape_json(EXEC_ENV_V[i]) "\""
        }
        out = out "}"
    }
    if (EXEC_FILE_N > 0) {
        out = out ",\"input_files\":["
        for (i = 1; i <= EXEC_FILE_N; i++) {
            if (system("test -f " shq(EXEC_FILE[i]) " -a -r " shq(EXEC_FILE[i])) != 0) {
                print RED "Error: Failed to read input file '" EXEC_FILE[i] "'" RESET > "/dev/stderr"
                exit 1
            }
            b64 = read_and_base64(EXEC_FILE[i])
            if (EXEC_FILE_KEEP[i]) {
                fname = EXEC_FILE[i]
            } else {
                cmd = "basename -- " shq(EXEC_FILE[i])
                fname = ""
                cmd | getline fname
                close(cmd)
            }
            if (i > 1) out = out ","
            out = out "{\"filename\":\"" escape_json(fname) "\",\"content\":\"" b64 "\"}"
        }
        out = out "]"
    }
    if (EXEC_NETWORK != "") out = out ",\"network_mode\":\"" escape_json(EXEC_NETWORK) "\""
    if (EXEC_VCPU != "") out = out ",\"vcpu\":" vcpu_int(EXEC_VCPU)
    return out
}

function execute_code(language, code    , api_key, rc, art_rc) {
    get_api_keys()
    api_key = GLOBAL_PUBLIC_KEY

    # Escape for JSON
    escaped_code = escape_json(code)

    # Build JSON
    json = "{\"language\":\"" escape_json(language) "\",\"code\":\"" escaped_code "\"" os_json(TARGET_OS) \
           (RETURN_ARTIFACTS ? ",\"return_artifact\":true" : "") exec_opts_json() "}"

    # Write to temp file
    tmp = body_file(json)

    # Build HMAC signature if secret key exists
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        # HMAC signature: timestamp:METHOD:path:body
        sig_input = timestamp ":POST:/execute:" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl
    cmd = CURL " -s -X POST " shq(API_BASE "/execute") " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature, api_key) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Clean up
    body_rm(tmp)

    # Check for timestamp authentication errors
    if (match(response, /timestamp/) && (match(response, /401/) || match(response, /expired/) || match(response, /invalid/))) {
        print RED "Error: Request timestamp expired (must be within 5 minutes of server time)" RESET > "/dev/stderr"
        print YELLOW "Your computer's clock may have drifted." RESET > "/dev/stderr"
        print "Check your system time and sync with NTP if needed:" > "/dev/stderr"
        print "  Linux:   sudo ntpdate -s time.nist.gov" > "/dev/stderr"
        print "  macOS:   sudo sntp -sS time.apple.com" > "/dev/stderr"
        print "  Windows: w32tm /resync" > "/dev/stderr"
        exit 1
    }

    # HTTP 202: {"job_id":...,"status":"pending"|"running"} without stdout.
    # Poll GET /jobs/:id until it finishes (exits 1 on timeout / bad id).
    response = service_exec_result(response)

    # stdout / stderr; rc = remote exit_code (1 for failed / unverifiable)
    rc = print_exec_output(response)

    # Save artifacts even when the run itself failed, then propagate the
    # remote exit code first and artifact failures second.
    art_rc = 0
    if (RETURN_ARTIFACTS) art_rc = save_artifacts(response, ARTIFACTS_DIR)
    # Clamp a non-zero remote exit code into 1..255 so it never wraps to 0.
    if (rc != 0) exit ((rc < 1 || rc > 255) ? 1 : rc)
    if (art_rc != 0) exit 1
    exit 0
}

# Strict artifact basename: non-empty, not . / .., no leading -, no / or \,
# no NUL / control chars. The <= 255 UTF-8 byte cap is checked in the shell
# step (awk length() counts characters, not bytes).
function safe_artifact_name(name) {
    if (name == "" || name == "." || name == "..") return 0
    if (substr(name, 1, 1) == "-") return 0
    if (index(name, "/") || index(name, "\\")) return 0
    if (name ~ /[\000-\037\177]/) return 0
    return 1
}

# Split the top-level objects of response's "artifacts" array into objs[1..n]
# (string-aware brace matching) and return n.
function artifact_objects(response, objs    , n, i, len, c, depth, instr, start) {
    n = 0
    if (!match(response, /"artifacts"[ \t\r\n]*:[ \t\r\n]*\[/)) return 0
    len = length(response)
    depth = 0; instr = 0; start = 0
    for (i = RSTART + RLENGTH; i <= len; i++) {
        c = substr(response, i, 1)
        if (instr) {
            if (c == "\\") i++
            else if (c == "\"") instr = 0
            continue
        }
        if (c == "\"") instr = 1
        else if (c == "{") { if (depth == 0) start = i; depth++ }
        else if (c == "}") { depth--; if (depth == 0) objs[++n] = substr(response, start, i - start + 1) }
        else if (c == "]" && depth == 0) break
    }
    return n
}

# Write each result.artifacts entry into out_dir: strict basename, decode
# content_base64 (falling back to content), refuse a symlink at the target,
# O_EXCL mktemp in out_dir + rename, chmod 0700, "Saved: <path>" on stderr.
# Returns the number of artifacts that failed (0 = all saved).
function save_artifacts(response, out_dir    , objs, n, k, name, b64, target, bfile, cmd, r, failures) {
    n = artifact_objects(response, objs)
    if (n == 0) return 0
    if (out_dir == "") out_dir = "."
    if (system("[ -d " shq(out_dir) " ] || mkdir -p -- " shq(out_dir)) != 0) {
        print RED "Error: cannot create artifact directory: " out_dir RESET > "/dev/stderr"
        return n
    }
    failures = 0
    for (k = 1; k <= n; k++) {
        name = json_str_field(objs[k], "filename")
        b64 = json_str_field(objs[k], "content_base64")
        if (b64 == "") b64 = json_str_field(objs[k], "content")
        if (!safe_artifact_name(name)) {
            gsub(/[\000-\037\177]/, "?", name)
            print YELLOW "Warning: skipping artifact with unsafe filename: " name RESET > "/dev/stderr"
            failures++
            continue
        }
        if (b64 == "") {
            print YELLOW "Warning: skipping artifact " name " with no content" RESET > "/dev/stderr"
            failures++
            continue
        }
        target = out_dir "/" name
        # base64 text goes through a private 0600 body file, never an argv
        bfile = body_file(b64)
        cmd = "n=" shq(name) "; t=" shq(target) "; " \
              "[ \"$(printf %s \"$n\" | LC_ALL=C wc -c | tr -d ' ')\" -le 255 ] || exit 3; " \
              "[ -L \"$t\" ] && exit 4; " \
              "tmp=$(mktemp " shq(out_dir "/.un-artifact.XXXXXX") ") || exit 5; " \
              "if base64 -d < " shq(bfile) " > \"$tmp\" 2>/dev/null && chmod 700 \"$tmp\" && mv -f \"$tmp\" \"$t\"; " \
              "then exit 0; fi; rm -f \"$tmp\"; exit 5"
        r = system(cmd)
        body_rm(bfile)
        if (r == 0) {
            print "Saved: " target > "/dev/stderr"
        } else {
            if (r == 3) print YELLOW "Warning: skipping artifact with filename over 255 bytes" RESET > "/dev/stderr"
            else if (r == 4) print RED "Error: refusing to write artifact through symlink: " target RESET > "/dev/stderr"
            else print RED "Error: could not write artifact: " target RESET > "/dev/stderr"
            failures++
        }
    }
    return failures
}

function session_list(    timestamp, signature, sig_input, sig_cmd) {
    get_api_keys()
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:/sessions:"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE "/sessions") " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function session_kill(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":DELETE:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X DELETE " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    api_system(cmd)
    print GREEN "Session terminated: " id RESET
}

# Alias for session_kill
function session_destroy(id) {
    session_kill(id)
}

function session_get(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function session_freeze(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id) "/freeze"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Session frozen: " id RESET
}

function session_unfreeze(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id) "/unfreeze"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Session unfreezing: " id RESET
}

function session_boost(id, vcpu    , timestamp, signature, sig_input, sig_cmd, endpoint, json, vcpu_val) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id) "/boost"
    if (vcpu == "") vcpu = 2
    vcpu_val = vcpu_int(vcpu)
    if (vcpu_val < 1 || vcpu_val > 8) {
        print RED "Error: vCPU must be between 1 and 8" RESET > "/dev/stderr"
        exit 1
    }
    json = "{\"vcpu\":" vcpu_val "}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " --data-binary @" shq(body_tmp)
    api_system(cmd " > /dev/null")
    if (body_tmp != "") body_rm(body_tmp)
    print GREEN "Session boosted: " id RESET
}

function session_unboost(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id) "/unboost"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Session unboosted: " id RESET
}

function session_execute(id, command    , timestamp, signature, sig_input, sig_cmd, endpoint, json, line, response) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id) "/execute"
    json = "{\"language\":\"bash\",\"code\":\"" escape_json(command) "\"}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "--data-binary @" shq(body_tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    if (body_tmp != "") body_rm(body_tmp)
    response = service_exec_result(response)
    print response
}

function service_list(    timestamp, signature, sig_input, sig_cmd) {
    get_api_keys()
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:/services:"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE "/services") " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function service_get(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/services/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function service_freeze(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/freeze"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Service frozen: " id RESET
}

function service_unfreeze(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/unfreeze"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Service unfreezing: " id RESET
}

function service_lock(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/lock"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Service locked: " id RESET
}

function service_unlock(id    , timestamp, signature, sig_input, sig_cmd, endpoint, cmd, response, line, http_code) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/unlock"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -w '\\n%{http_code}' -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "-d '{}'"

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line "\n"
    }
    close(cmd); http_check()
    # Extract HTTP code
    http_code = 0
    if (match(response, /\n([0-9]+)\n?$/, arr)) {
        http_code = arr[1]
    }

    if (http_code == 428) {
        if (handle_sudo_challenge(response, "POST", endpoint, "{}")) {
            return
        }
        exit 1
    }

    if (http_code + 0 < 200 || http_code + 0 >= 300) {
        print RED "Error: HTTP " http_code RESET > "/dev/stderr"
        exit 1
    }

    print GREEN "Service unlocked: " id RESET
}

function service_redeploy(id, bootstrap, bootstrap_file, input_files    , timestamp, signature, sig_input, sig_cmd, endpoint, json, boot_content, line, input_files_json, body_tmp, cmd, sep) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/redeploy"
    json = "{"
    sep = ""
    if (bootstrap != "") {
        json = json sep "\"bootstrap\":\"" escape_json(bootstrap) "\""
        sep = ","
    }
    if (bootstrap_file != "") {
        boot_content = ""
        while ((getline line < bootstrap_file) > 0) {
            if (boot_content != "") boot_content = boot_content "\n"
            boot_content = boot_content line
        }
        close(bootstrap_file)
        if (boot_content == "") {
            print RED "Error: Bootstrap file not found or empty: " bootstrap_file RESET > "/dev/stderr"
            exit 1
        }
        json = json sep "\"bootstrap_content\":\"" escape_json(boot_content) "\""
        sep = ","
    }
    if (input_files != "") {
        input_files_json = build_input_files_json(input_files)
        if (input_files_json != "") {
            sub(/^,"input_files":/, "", input_files_json)
            json = json sep "\"input_files\":" input_files_json
            sep = ","
        }
    }
    json = json "}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " --data-binary @" shq(body_tmp)
    api_system(cmd " > /dev/null")
    if (body_tmp != "") body_rm(body_tmp)
    print GREEN "Service redeployed: " id RESET
}

function service_logs(id, lines, tail_mode    , timestamp, signature, sig_input, sig_cmd, endpoint, sign_path, cmd, line, response) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/logs"
    if (!tail_mode) {
        if (lines != "") {
            endpoint = endpoint "?lines=" lines
        } else {
            endpoint = endpoint "?all=true"
        }
    }
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        # Server verifies HMAC against our path without its query string
        sign_path = endpoint
        sub(/\?.*/, "", sign_path)
        sig_input = timestamp ":GET:" sign_path ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    response = ""
    while ((cmd | getline line) > 0) {
        if (response != "") response = response "\n"
        response = response line
    }
    close(cmd); http_check()
    if (response ~ /"log"[ \t\r\n]*:[ \t\r\n]*"/) {
        print json_str_field(response, "log")
    } else if (response ~ /"logs"[ \t\r\n]*:[ \t\r\n]*"/) {
        print json_str_field(response, "logs")
    } else if (response != "") {
        print response
    }
}

function service_tail(id) {
    service_logs(id, "", 1)
}

function service_execute(id, command    , timestamp, signature, sig_input, sig_cmd, endpoint, json, line, response, rc) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/execute"
    json = "{\"command\":\"" escape_json(command) "\"}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "--data-binary @" shq(body_tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    if (body_tmp != "") body_rm(body_tmp)
    response = service_exec_result(response)
    rc = print_exec_output(response)
    if (rc != 0) exit rc
}

# POST /services/:id/execute answers HTTP 202 {"job_id":...} with no stdout
# for async runs. Then poll GET /jobs/:job_id (signed like every other GET)
# with a 1s, 2s, 4s, 5s, 5s... backoff until the job reaches a terminal status
# (completed, failed, timeout, cancelled) and return that job JSON. A response
# that already carries stdout, or has no job_id, comes back unchanged. An
# invalid job id or a job still running after SERVICE_JOB_MAX_WAIT seconds
# exits 1: never a fake success.
function service_exec_result(response    , job_id, endpoint, timestamp, signature, sig_input, cmd, line, job, status, delay, waited) {
    # A queued / pending / running job is incomplete even with a (partial)
    # stdout: only short-circuit on stdout once our job is not in flight.
    status = json_str_field(response, "status")
    if (response ~ /"stdout"[ \t\r\n]*:/ && status != "queued" && status != "pending" && status != "running") return response
    job_id = json_str_field(response, "job_id")
    if (job_id == "") return response
    if (length(job_id) > 128 || job_id !~ /^[A-Za-z0-9_-]+$/) {
        print RED "Error: server returned an invalid job id" RESET > "/dev/stderr"
        exit 1
    }
    endpoint = "/jobs/" job_id
    delay = 1; waited = 0
    while (waited < SERVICE_JOB_MAX_WAIT) {
        system("sleep " delay)
        waited += delay
        delay = (delay * 2 > 5) ? 5 : delay * 2
        timestamp = systime(); signature = ""
        if (GLOBAL_SECRET_KEY != "") {
            sig_input = timestamp ":GET:" endpoint ":"
            signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
        }
        cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
        job = ""
        while ((cmd | getline line) > 0) job = job line
        close(cmd); http_check()
        status = json_str_field(job, "status")
        if (status == "completed" || status == "failed" || status == "timeout" || status == "cancelled") return job
    }
    print RED "Error: job " job_id " still not finished after " waited "s; check later with: un jobs --get " job_id RESET > "/dev/stderr"
    exit 1
}

# Print an execute / job result's stdout and stderr and return its exit code:
# a non-zero exit_code clamped into 1..255 (POSIX wraps 256 to 0), else 1 for
# a failed / timeout / cancelled job (even when exit_code is 0) or a response
# with neither stdout nor exit_code (nothing was verified), else 0.
function print_exec_output(response    , out, err, code, status, c) {
    out = json_str_field(response, "stdout")
    err = json_str_field(response, "stderr")
    code = json_num_field(response, "exit_code")
    status = json_str_field(response, "status")
    if (out != "") printf "%s", out
    if (err != "") printf "%s", err > "/dev/stderr"
    c = (code != "") ? code + 0 : 0
    if (c != 0) return (c >= 1 && c <= 255) ? c : 1
    if (status == "failed" || status == "timeout" || status == "cancelled") {
        print RED "Error: job " status RESET > "/dev/stderr"
        return 1
    }
    if (response !~ /"stdout"[ \t\r\n]*:/) {
        if (code == "") {
            print RED "Error: unexpected response: " response RESET > "/dev/stderr"
            return 1
        }
    }
    return 0
}

# Handle 428 Sudo OTP challenge - prompt user for OTP and retry
function handle_sudo_challenge(response, method, endpoint, body    , otp, challenge_id, timestamp, signature, sig_input, cmd, retry_response, line, cfg_tmp, body_tmp, arr) {
    # Extract challenge_id from response; it only ever travels in a 0600
    # curl config file, and must be a plain token.
    challenge_id = ""
    if (match(response, /"challenge_id" *: *"([^"]+)"/, arr)) {
        challenge_id = arr[1]
    }
    if (challenge_id != "" && !valid_challenge_id(challenge_id)) {
        print RED "Error: server returned an invalid challenge_id" RESET > "/dev/stderr"
        return 0
    }

    print YELLOW "Confirmation required. Check your email for a one-time code." RESET > "/dev/stderr"
    # Never consume piped input as an OTP: require an interactive terminal.
    if (system("test -t 0") != 0) {
        print RED "Error: sudo OTP required but stdin is not a terminal; re-run interactively" RESET > "/dev/stderr"
        return 0
    }
    printf "Enter OTP: " > "/dev/stderr"

    # Read OTP from stdin
    if ((getline otp < "/dev/stdin") <= 0 || otp == "") {
        print RED "Error: Operation cancelled" RESET > "/dev/stderr"
        return 0
    }
    # Strip whitespace / control characters (CR, LF, NUL, ...)
    gsub(/[[:space:][:cntrl:]]/, "", otp)

    if (otp == "") {
        print RED "Error: Operation cancelled" RESET > "/dev/stderr"
        return 0
    }

    # Retry with sudo headers. Authorization, X-Timestamp, X-Signature,
    # X-Sudo-OTP and X-Sudo-Challenge go to curl via a private -K config file,
    # never through the shell command line or curl's argv.
    timestamp = systime()
    signature = ""
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":" method ":" endpoint ":" (body != "" ? body : "")
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cfg_tmp = auth_cfg_file(timestamp, signature, otp, challenge_id)

    body_tmp = (body != "" ? body_file(body) : "")
    if (method == "DELETE") {
        cmd = CURL " -s -w '\\n%{http_code}' -X DELETE " shq(API_BASE endpoint) " -K " shq(cfg_tmp)
    } else {
        cmd = CURL " -s -w '\\n%{http_code}' -X " method " " shq(API_BASE endpoint) " " \
              "-H 'Content-Type: application/json' -K " shq(cfg_tmp) " " \
              (body_tmp != "" ? "--data-binary @" shq(body_tmp) : "")
    }

    retry_response = ""
    while ((cmd | getline line) > 0) {
        retry_response = retry_response line "\n"
    }
    close(cmd)
    # Remove the config (OTP, signature) and body before http_check() can exit.
    body_rm(cfg_tmp)
    if (body_tmp != "") body_rm(body_tmp)
    http_check()

    # Check if successful (last line is HTTP code)
    if (match(retry_response, /\n([0-9]+)\n?$/, arr)) {
        if (arr[1] >= 200 && arr[1] < 300) {
            print GREEN "Operation completed successfully" RESET
            return 1
        }
    }

    print RED "Error: OTP verification failed" RESET > "/dev/stderr"
    return 0
}

function service_destroy(id    , timestamp, signature, sig_input, sig_cmd, endpoint, cmd, response, line, http_code) {
    get_api_keys()
    endpoint = "/services/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":DELETE:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -w '\\n%{http_code}' -X DELETE " shq(API_BASE endpoint) " " auth_k(timestamp, signature)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line "\n"
    }
    close(cmd); http_check()
    # Extract HTTP code from last line
    http_code = 0
    if (match(response, /\n([0-9]+)\n?$/, arr)) {
        http_code = arr[1]
    }

    # Handle 428 Precondition Required (sudo OTP needed)
    if (http_code == 428) {
        if (handle_sudo_challenge(response, "DELETE", endpoint, "")) {
            return
        }
        exit 1
    }

    if (http_code + 0 < 200 || http_code + 0 >= 300) {
        print RED "Error: HTTP " http_code RESET > "/dev/stderr"
        print response > "/dev/stderr"
        exit 1
    }

    print GREEN "Service destroyed: " id RESET
}

function service_resize(id, vcpu    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, ram) {
    get_api_keys()
    endpoint = "/services/" path_id(id)
    json = "{\"vcpu\":" vcpu_int(vcpu) "}"

    # Write to temp file
    tmp = body_file(json)

    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":PATCH:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X PATCH " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    api_system(cmd " > /dev/null")

    # Clean up
    body_rm(tmp)

    ram = vcpu * 2
    print GREEN "Service resized to " vcpu " vCPU, " ram " GB RAM" RESET
}

function set_unfreeze_on_demand(id, enabled    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, enabled_str) {
    get_api_keys()
    endpoint = "/services/" path_id(id)
    enabled_str = (enabled ? "true" : "false")
    json = "{\"unfreeze_on_demand\":" enabled_str "}"

    # Write to temp file
    tmp = body_file(json)

    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":PATCH:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X PATCH " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    api_system(cmd " > /dev/null")

    # Clean up
    body_rm(tmp)

    print GREEN "Service unfreeze_on_demand set to " enabled_str RESET
}

function set_show_freeze_page(id, enabled    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, enabled_str) {
    get_api_keys()
    endpoint = "/services/" path_id(id)
    enabled_str = (enabled ? "true" : "false")
    json = "{\"show_freeze_page\":" enabled_str "}"

    # Write to temp file
    tmp = body_file(json)

    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":PATCH:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X PATCH " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    api_system(cmd " > /dev/null")

    # Clean up
    body_rm(tmp)

    print GREEN "Service show_freeze_page set to " enabled_str RESET
}

function service_domains_update(id, mode, domains_csv    , endpoint, key, n_dom, domain_arr, i, d, items, count, json, tmp, timestamp, signature, sig_input, cmd) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/domains"

    items = ""
    count = 0
    if (domains_csv != "") {
        n_dom = split(domains_csv, domain_arr, ",")
        for (i = 1; i <= n_dom; i++) {
            d = domain_arr[i]
            gsub(/^[[:space:]]+|[[:space:]]+$/, "", d)
            if (d != "") {
                if (count > 0) items = items ","
                items = items "\"" escape_json(d) "\""
                count++
            }
        }
    }

    if ((mode == "add" || mode == "remove") && count == 0) {
        print RED "Error: --domains must contain at least one domain" RESET > "/dev/stderr"
        exit 1
    }

    if (mode == "add") key = "add"
    else if (mode == "remove") key = "remove"
    else key = "custom_domains"

    json = "{\"" key "\":[" items "]}"

    tmp = body_file(json)

    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":PUT:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X PUT " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    api_system(cmd)
    print ""

    body_rm(tmp)
}

function service_dump_bootstrap(id, dump_file    , endpoint, json_body, timestamp, signature, sig_input, sig_cmd, code) {
    get_api_keys()
    print "Fetching bootstrap script from " id "..." > "/dev/stderr"

    endpoint = "/services/" path_id(id) "/execute"
    json_body = "{\"command\":\"cat /tmp/bootstrap.sh\"}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json_body
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Build the curl command to execute on the service
          body_tmp = body_file(json_body)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(body_tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    if (body_tmp != "") body_rm(body_tmp)
    response = service_exec_result(response)
    code = json_num_field(response, "exit_code")
    if (code != "" && code + 0 != 0) {
        print RED "Error: Failed to fetch bootstrap (cat exited " code ")" RESET > "/dev/stderr"
        exit 1
    }

    # Parse stdout from response
    if (response ~ /"stdout"[ \t\r\n]*:[ \t\r\n]*"/) {
        stdout = json_str_field(response, "stdout")

        if (dump_file != "") {
            # Atomic private write (refuses symlinks, 0600 temp + rename)
            if (!write_private_atomic(dump_file, stdout "\n")) {
                print RED "Error: could not write " dump_file RESET > "/dev/stderr"
                exit 1
            }
            print "Bootstrap saved to " dump_file
        } else {
            # Print to stdout
            printf "%s", stdout
        }
    } else {
        print RED "Error: Failed to fetch bootstrap (service not running or no bootstrap file)" RESET > "/dev/stderr"
        exit 1
    }
}

function read_and_base64(filepath    , cmd, b64) {
    # Plain base64 wraps (GNU at 76 cols, others too): strip every CR/LF so a
    # single getline sees our whole encoding, never just its first line.
    cmd = "base64 -- " shq(filepath) " | tr -d '\\r\\n'"
    b64 = ""
    cmd | getline b64
    close(cmd); http_check()
    return b64
}

function build_input_files_json(files_str    , n, files, i, fname, b64, json) {
    if (files_str == "") return ""
    n = split(files_str, files, ",")
    json = ",\"input_files\":["
    for (i = 1; i <= n; i++) {
        fname = files[i]
        b64 = read_and_base64(fname)
        if (i > 1) json = json ","
        # Get just the basename for filename
        cmd = "basename -- " shq(fname)
        cmd | getline basename
        close(cmd); http_check()
        json = json "{\"filename\":\"" escape_json(basename) "\",\"content\":\"" b64 "\"}"
    }
    json = json "]"
    return json
}

function session_create(shell, network, vcpu, input_files, multiplexer    , json, tmp, timestamp, signature, sig_input, sig_cmd, line, response, input_files_json) {
    get_api_keys()

    # Build JSON payload
    json = "{\"shell\":\"" escape_json(shell != "" ? shell : "bash") "\"" os_json(TARGET_OS)

    if (network != "") {
        json = json ",\"network_mode\":\"" escape_json(network) "\""
    }

    if (vcpu != "") {
        json = json ",\"vcpu\":" vcpu_int(vcpu)
    }

    if (multiplexer != "") {
        json = json ",\"multiplexer\":\"" escape_json(multiplexer) "\""
    }

    # Add input_files if provided
    input_files_json = build_input_files_json(input_files)
    if (input_files_json != "") {
        json = json input_files_json
    }

    json = json "}"

    # Write to temp file
    tmp = body_file(json)

    # Build HMAC signature if secret key exists
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:/sessions:" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl
    cmd = CURL " -s -X POST " shq(API_BASE "/sessions") " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Clean up
    body_rm(tmp)

    print YELLOW "Session created (WebSocket required)" RESET
    print response
}

function service_create(name, ports, domains, service_type, bootstrap, bootstrap_file, input_files, unfreeze_on_demand, vcpu, network    , json, tmp, timestamp, signature, sig_input, sig_cmd, boot_content, line, input_files_json, response, domain_arr, n_dom, i) {
    get_api_keys()

    # Build JSON payload
    json = "{\"name\":\"" escape_json(name) "\"" os_json(TARGET_OS)

    if (ports != "") {
        json = json ",\"ports\":[" ports_csv(ports) "]"
    }

    if (domains != "") {
        # Split domains by comma and build array
        # Numeric order: for (i in arr) walks in hash order and could emit
        # a leading comma (,"custom_domains":[,"b","a"]).
        n_dom = split(domains, domain_arr, ",")
        json = json ",\"custom_domains\":["
        for (i = 1; i <= n_dom; i++) {
            if (i > 1) json = json ","
            json = json "\"" escape_json(domain_arr[i]) "\""
        }
        json = json "]"
    }

    if (service_type != "") {
        json = json ",\"service_type\":\"" escape_json(service_type) "\""
    }

    if (bootstrap != "") {
        json = json ",\"bootstrap\":\"" escape_json(bootstrap) "\""
    }

    if (bootstrap_file != "") {
        # Read file content
        boot_content = ""
        while ((getline line < bootstrap_file) > 0) {
            if (boot_content != "") boot_content = boot_content "\n"
            boot_content = boot_content line
        }
        close(bootstrap_file)

        if (boot_content == "") {
            print RED "Error: Bootstrap file not found or empty: " bootstrap_file RESET > "/dev/stderr"
            exit 1
        }

        json = json ",\"bootstrap_content\":\"" escape_json(boot_content) "\""
    }

    # Add input_files if provided
    input_files_json = build_input_files_json(input_files)
    if (input_files_json != "") {
        json = json input_files_json
    }

    # Add unfreeze_on_demand if provided
    if (unfreeze_on_demand != "") {
        json = json ",\"unfreeze_on_demand\":" (unfreeze_on_demand ? "true" : "false")
    }

    if (vcpu != "") {
        json = json ",\"vcpu\":" vcpu_int(vcpu)
    }

    if (network != "") {
        json = json ",\"network_mode\":\"" escape_json(network) "\""
    }

    json = json "}"

    # Write to temp file
    tmp = body_file(json)

    # Build HMAC signature if secret key exists
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:/services:" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl
    cmd = CURL " -s -X POST " shq(API_BASE "/services") " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Clean up
    body_rm(tmp)

    # Extract service ID for auto-vault (service_id, falling back to id)
    LAST_SERVICE_ID = json_str_field(response, "service_id")
    if (LAST_SERVICE_ID == "") LAST_SERVICE_ID = json_str_field(response, "id")

    # Print response
    print response
}

# True for an http(s) URL with a non-empty host that does not start with "-"
# and no whitespace / control characters anywhere.
function valid_browser_url(u) {
    return u ~ /^https?:\/\/[^-\/[:space:][:cntrl:]][^\/[:space:][:cntrl:]]*(\/[^[:space:][:cntrl:]]*)?$/
}

function validate_key(do_buy_credit    , timestamp, signature, sig_input, cmd, response, line, code, nl, arr, state, reason, pk, url, vt, secs, left, expires, remaining, billing, concurrency, credit, status) {
    get_api_keys()
    pk = GLOBAL_PUBLIC_KEY

    if (do_buy_credit) {
        url = PORTAL_BASE "/buy-credit?key=" urlenc(pk)
        # Strict http(s) URL: non-empty host not starting with "-", no
        # whitespace or control characters anywhere. Refuse anything else
        # (UNSANDBOX_PORTAL_URL is user-controlled) before it nears a shell.
        if (!valid_browser_url(url)) {
            print RED "Error: refusing to open invalid URL: " url RESET > "/dev/stderr"
            exit 1
        }
        print "Opening buy credit page in browser..."
        print "If browser doesn't open, visit: " url
        fflush()
        system("{ xdg-open " shq(url) " || open " shq(url) "; } >/dev/null 2>&1")
        return
    }

    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:/keys/validate:"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl to validate key; last line carries the HTTP status
    cmd = CURL " -s -w '\\n%{http_code}' -X POST " shq(API_BASE "/keys/validate") " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature, pk)

    response = ""
    code = ""
    while ((cmd | getline line) > 0) {
        if (code != "") response = response code
        code = line
    }
    close(cmd); http_check(4)

    if (code !~ /^[0-9]+$/ || code == "000") {
        print RED "Error: request to " API_BASE "/keys/validate failed" RESET > "/dev/stderr"
        exit 1
    }

    if (code == "200") {
        if (match(response, /"status" *: *"([^"]*)"/, arr)) state = arr[1]
        else if (match(response, /"valid" *: *true/)) state = "active"
        else state = "invalid"
        reason = "status " state
    } else if (code == "401") {
        reason = "unauthorized"
        if (match(response, /"error" *: *"([^"]*)"/, arr)) reason = arr[1]
        if (reason == ":expired" || reason == "expired") state = "expired"
        else if (reason == ":suspended" || reason == "suspended") state = "suspended"
        else state = "invalid"
    } else {
        reason = ""
        if (match(response, /"error" *: *"([^"]*)"/, arr)) reason = " " arr[1]
        else if (match(response, /"message" *: *"([^"]*)"/, arr)) reason = " " arr[1]
        print RED "Error: HTTP " code reason RESET > "/dev/stderr"
        exit 4
    }

    if (state == "expired") {
        print RED "Expired" RESET
        print "Public Key: " pk
        print YELLOW "To buy credit: Visit " PORTAL_BASE "/buy-credit?key=" urlenc(pk) RESET
        exit 3
    }
    if (state == "suspended") {
        print RED "Suspended" RESET
        print "Public Key: " pk
        exit 3
    }
    if (state != "active") {
        print RED "Invalid" RESET
        print "Public Key: " pk
        print "Reason: " reason
        exit 3
    }

    # Billing (ticket #155): billing, else derived from deprecated tier
    # (-1 free, 0 demo, other credit). Tier itself is never printed.
    billing = "N/A"; concurrency = "N/A"; credit = ""
    status = "N/A"; expires = "N/A"; remaining = "N/A"
    if (match(response, /"billing" *: *"([^"]+)"/, arr)) billing = arr[1]
    else if (match(response, /"tier" *: *(-?[0-9]+)/, arr))
        billing = (arr[1] == "-1") ? "free" : (arr[1] == "0") ? "demo" : "credit"
    if (match(response, /"concurrency" *: *(-?[0-9]+)/, arr)) concurrency = arr[1]
    if (match(response, /"credit_balance_usd" *: *"([^"]*)"/, arr)) credit = arr[1]
    if (match(response, /"status" *: *"([^"]*)"/, arr)) status = arr[1]
    if (match(response, /"valid_through" *: *([0-9]+)/, arr)) {
        vt = arr[1]
        secs = int(vt / 1000)
        expires = strftime("%Y-%m-%dT%H:%M:%SZ", secs, 1)
        left = secs - systime()
        if (left <= 0) remaining = "expired"
        else remaining = int(left / 86400) "d " int((left % 86400) / 3600) "h " int((left % 3600) / 60) "m"
    }

    print GREEN "Valid" RESET
    print "Public Key: " pk
    print "Billing: " billing
    print "Concurrency: " concurrency
    if (billing == "credit" && credit != "") print "Credit: $" credit
    print "Status: " status
    print "Expires: " expires
    print "Time Remaining: " remaining
}

# Alias for validate_key for API parity
function validate_keys() {
    validate_key(0)
}

function cmd_key(do_buy_credit) {
    validate_key(do_buy_credit)
}

# Does accounts.csv at path hold a credential row number row?
function csv_has_row(path, row    , line, count, found) {
    count = -1; found = 0
    if (!safe_regular_file(path)) return 0
    while ((getline line < path) > 0) {
        if (line ~ /^[[:space:]]*$/ || line ~ /^[[:space:]]*#/) continue
        if (++count == row) { found = 1; break }
    }
    close(path)
    return found
}

# The accounts.csv our credentials came from, or "" (-p/-k flags / env vars).
# Mirrors get_api_keys' tiers.
function credentials_csv_path(    row, p) {
    if (FLAG_CREDS) return ""
    row = GLOBAL_ACCOUNT_INDEX
    if (row < 0) {
        if ((ENVIRON["UNSANDBOX_PUBLIC_KEY"] != "" && ENVIRON["UNSANDBOX_SECRET_KEY"] != "") || ENVIRON["UNSANDBOX_API_KEY"] != "") return ""
        row = ENVIRON["UNSANDBOX_ACCOUNT"] + 0
    }
    p = unsandbox_home_dir()
    if (p != "" && csv_has_row(p "/accounts.csv", row)) return p "/accounts.csv"
    if (csv_has_row("accounts.csv", row)) return "accounts.csv"
    return ""
}

# Atomic private write: refuse symlinks (dangling ones too), create a random
# O_EXCL 0600 temp (mktemp) in our target's directory before any content is
# written, then rename over our target; our temp is removed on any error.
# Content goes to a shell on stdin, never into an argv. Returns 1 on success.
function write_private_atomic(path, content    , dir, base, cmd, rc) {
    dir = "."; base = path
    if (index(path, "/")) { dir = path; sub(/\/[^\/]*$/, "", dir); base = path; sub(/^.*\//, "", base) }
    if (dir == "") dir = "/"
    cmd = "umask 077; p=" shq(path) "; " \
          "if [ -L \"$p\" ]; then echo \"Refusing to follow symlink: $p\" >&2; exit 3; fi; " \
          "t=$(mktemp " shq(dir "/." base ".XXXXXXXXXX") ") || exit 1; " \
          "chmod 600 \"$t\"; " \
          "if cat > \"$t\" && mv -f \"$t\" \"$p\"; then exit 0; fi; " \
          "rm -f \"$t\"; exit 1"
    printf "%s", content | cmd
    rc = close(cmd)
    return rc == 0
}

# Replace our secret (2nd field) on the line whose 1st field equals pk. Every
# other line, field, comment and our order stay as they are. Written via
# write_private_atomic (no symlinks, random O_EXCL 0600 temp + rename); our
# new secret goes over stdin, never an argv.
function rewrite_accounts_csv(path, pk, new_secret    , n, lines, line, i, pos, pos2, first, rest, changed, out) {
    n = 0
    while ((getline line < path) > 0) lines[++n] = line
    close(path)
    changed = 0
    for (i = 1; i <= n && !changed; i++) {
        line = lines[i]
        if (line ~ /^[[:space:]]*#/) continue
        pos = index(line, ",")
        if (pos == 0) continue
        first = substr(line, 1, pos - 1)
        gsub(/^[[:space:]]+|[[:space:]]+$/, "", first)
        if (first != pk) continue
        rest = substr(line, pos + 1)
        pos2 = index(rest, ",")
        if (pos2 > 0) lines[i] = substr(line, 1, pos) new_secret substr(rest, pos2)
        else lines[i] = substr(line, 1, pos) new_secret (rest ~ /\r$/ ? "\r" : "")
        changed = 1
    }
    if (!changed) return 0
    out = ""
    for (i = 1; i <= n; i++) out = out lines[i] "\n"
    return write_private_atomic(path, out)
}

# Decoded JSON string value of key: escaped quotes never truncate it and
# \n \t \" \\ \uXXXX are unescaped (delegates to json_str_field).
function json_string_field(s, key) {
    return json_str_field(s, key)
}

# POST /keys/self/rotate-secret, body {}, signed. Sets ROT_STATUS / ROT_BODY.
function rotate_secret_request(otp, challenge    , endpoint, ts, sig, cmd, line, n, out, i, cfg_tmp) {
    endpoint = "/keys/self/rotate-secret"
    if (otp != "" && !valid_challenge_id(challenge)) {
        print RED "Error: invalid rotation challenge id; run: un key --rotate" RESET > "/dev/stderr"
        exit 2
    }
    ts = systime()
    sig = hmac_sign_stdin(GLOBAL_SECRET_KEY, ts ":POST:" endpoint ":{}")
    # Auth + sudo headers (OTP, challenge) go via a private -K config file,
    # never on the shell command line or curl's argv.
    cfg_tmp = auth_cfg_file(ts, sig, otp, challenge)
    cmd = CURL " -s -w '\\n%{http_code}' -X POST " shq(API_BASE endpoint) \
          " -H 'Content-Type: application/json' -K " shq(cfg_tmp) " -d '{}'"
    n = 0
    while ((cmd | getline line) > 0) out[++n] = line
    close(cmd)
    body_rm(cfg_tmp)
    http_check()
    ROT_STATUS = (n > 0) ? out[n] + 0 : 0
    ROT_BODY = ""
    for (i = 1; i < n; i++) ROT_BODY = ROT_BODY out[i] "\n"
}

# un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
function cmd_key_rotate(otp_given, otp    , dir, cf, chal, code, msg, new_secret, csv) {
    get_api_keys()
    if (GLOBAL_PUBLIC_KEY == "" || GLOBAL_SECRET_KEY == "") {
        print RED "Error: no credentials found" RESET > "/dev/stderr"
        exit 3
    }
    dir = unsandbox_home_dir()
    if (dir == "") {
        print RED "Error: HOME is not set; cannot store rotation challenge" RESET > "/dev/stderr"
        exit 2
    }
    cf = dir "/rotate-" substr(sh_sha256("", GLOBAL_PUBLIC_KEY), 1, 16) ".challenge"

    if (otp_given) {
        chal = ""
        if ((getline chal < cf) <= 0) {
            print RED "Error: no rotation in progress; run: un key --rotate" RESET > "/dev/stderr"
            exit 2
        }
        close(cf)
        gsub(/[[:space:]]/, "", chal)
        gsub(/[[:space:]]/, "", otp)
        # 402 / 429 / credit-403 exit inside http_check() (with the API
        # message, Retry-After and buy-credit hint) before we get here, so
        # the challenge survives. Only drop it once the API is done with it
        # (2xx, or 404 / 410 for an unknown / expired challenge); keep it on
        # 400 / 401 / 403 / 5xx / curl failure so the user can retry.
        rotate_secret_request(otp, chal)
        if ((ROT_STATUS >= 200 && ROT_STATUS < 300) || ROT_STATUS == 404 || ROT_STATUS == 410)
            system("rm -f " shq(cf))
    } else {
        rotate_secret_request("", "")
        if (ROT_STATUS == 428) {
            chal = json_string_field(ROT_BODY, "challenge_id")
            if (system("test -t 0") == 0) {
                print "One-time code emailed to the key owner." > "/dev/stderr"
                printf "Code: " > "/dev/stderr"
                fflush("/dev/stderr")
                code = ""
                getline code < "/dev/stdin"
                gsub(/[[:space:]]/, "", code)
                if (code == "") {
                    print RED "Error: cancelled" RESET > "/dev/stderr"
                    exit 1
                }
                rotate_secret_request(code, chal)
            } else {
                system("umask 077 && mkdir -p " shq(dir) " && chmod 700 " shq(dir))
                if (!write_private_atomic(cf, chal)) {
                    print RED "Error: cannot write " cf RESET > "/dev/stderr"
                    exit 1
                }
                print "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
                exit 0
            }
        }
    }

    if (ROT_STATUS != 200) {
        if (ROT_STATUS == 403 && json_string_field(ROT_BODY, "error") == "email_required") {
            print RED "Error: this key has no email; add one or use POST /keys/recover" RESET > "/dev/stderr"
            exit 3
        }
        if (ROT_STATUS == 401) {
            print RED "Error: authentication failed" RESET > "/dev/stderr"
            exit 3
        }
        msg = json_string_field(ROT_BODY, "message")
        if (msg == "") msg = json_string_field(ROT_BODY, "error")
        if (msg == "") msg = "HTTP " ROT_STATUS
        print RED "Error: " msg RESET > "/dev/stderr"
        exit 4
    }
    new_secret = json_string_field(ROT_BODY, "secret")
    if (new_secret == "") {
        print RED "Error: API returned no secret" RESET > "/dev/stderr"
        exit 4
    }

    csv = credentials_csv_path()
    if (csv != "" && rewrite_accounts_csv(csv, GLOBAL_PUBLIC_KEY, new_secret)) {
        print "Secret rotated. Updated " csv " (public key " GLOBAL_PUBLIC_KEY ")."
    } else {
        print "New secret (shown once, store it now): " new_secret
        print "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."
    }
}

function read_languages_cache(    cmd, line, cache_content, cache_timestamp, current_time) {
    # Check if cache file exists and is valid
    if (LANGUAGES_CACHE_FILE == "") return ""
    cmd = "[ ! -L " shq(LANGUAGES_CACHE_FILE) " ] && cat -- " shq(LANGUAGES_CACHE_FILE) " 2>/dev/null"
    cache_content = ""
    while ((cmd | getline line) > 0) {
        cache_content = cache_content line
    }
    close(cmd); http_check()
    if (cache_content == "") return ""

    # Extract timestamp from cache
    if (match(cache_content, /"timestamp":([0-9]+)/, arr)) {
        cache_timestamp = arr[1]
        current_time = systime()
        # Check if cache is still valid (within TTL)
        if ((current_time - cache_timestamp) < LANGUAGES_CACHE_TTL) {
            return cache_content
        }
    }
    return ""
}

function write_languages_cache(languages_array    , cmd, cache_json, current_time) {
    current_time = systime()
    # Build cache JSON: {"languages": [...], "timestamp": unix_seconds}
    cache_json = "{\"languages\":" languages_array ",\"timestamp\":" current_time "}"

    # Ensure ~/.unsandbox directory exists
    if (LANGUAGES_CACHE_FILE == "") return
    if (unsandbox_home_dir() == "") return
    if (system("umask 077 && mkdir -p -- " shq(unsandbox_home_dir()) " && [ ! -L " shq(unsandbox_home_dir()) " ] && chmod 700 -- " shq(unsandbox_home_dir())) != 0) return

    # Atomic private write (refuses symlinks, 0600 temp + rename)
    write_private_atomic(LANGUAGES_CACHE_FILE, cache_json "\n")
}

function languages_list(json_output    , timestamp, signature, sig_input, sig_cmd, line, response, i, lang, cache_content, languages_array, content, first, m) {
    # Try to read from cache first
    cache_content = read_languages_cache()
    if (cache_content != "") {
        # Extract languages array from cache
        if (match(cache_content, /"languages":(\[[^\]]*\])/, arr)) {
            languages_array = arr[1]
            if (json_output) {
                print languages_array
            } else {
                # Parse and print one per line
                content = languages_array
                gsub(/[\[\]"]/, "", content)
                n = split(content, langs, ",")
                for (i = 1; i <= n; i++) {
                    if (langs[i] != "") print langs[i]
                }
            }
            return
        }
    }

    # No valid cache, fetch from API
    get_api_keys()
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:/languages:"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE "/languages") " " auth_k(timestamp, signature)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Build languages array for caching
    languages_array = ""
    if (match(response, /"languages":\[([^\]]*)\]/, arr)) {
        # Parse out language names from the array
        content = arr[1]
        languages_array = "["
        first = 1
        while (match(content, /"name":"([^"]*)"/, m)) {
            if (!first) languages_array = languages_array ","
            languages_array = languages_array "\"" m[1] "\""
            first = 0
            content = substr(content, RSTART + RLENGTH)
        }
        languages_array = languages_array "]"

        # Save to cache
        write_languages_cache(languages_array)
    }

    if (json_output) {
        # Output raw JSON array of language names
        if (languages_array != "") {
            print languages_array
        } else {
            # Fallback: just print raw response
            print response
        }
    } else {
        # Output one language per line
        if (languages_array != "") {
            content = languages_array
            gsub(/[\[\]"]/, "", content)
            n = split(content, langs, ",")
            for (i = 1; i <= n; i++) {
                if (langs[i] != "") print langs[i]
            }
        }
    }
}

function snapshot_list(    timestamp, signature, sig_input, sig_cmd) {
    get_api_keys()
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:/snapshots:"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE "/snapshots") " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function snapshot_info(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/snapshots/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function snapshot_delete(id    , timestamp, signature, sig_input, sig_cmd, endpoint, cmd, response, line, http_code) {
    get_api_keys()
    endpoint = "/snapshots/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":DELETE:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -w '\\n%{http_code}' -X DELETE " shq(API_BASE endpoint) " " auth_k(timestamp, signature)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line "\n"
    }
    close(cmd); http_check()
    # Extract HTTP code from last line
    http_code = 0
    if (match(response, /\n([0-9]+)\n?$/, arr)) {
        http_code = arr[1]
    }

    # Handle 428 Precondition Required (sudo OTP needed)
    if (http_code == 428) {
        if (handle_sudo_challenge(response, "DELETE", endpoint, "")) {
            return
        }
        exit 1
    }

    if (http_code + 0 < 200 || http_code + 0 >= 300) {
        print RED "Error: HTTP " http_code RESET > "/dev/stderr"
        exit 1
    }

    print GREEN "Snapshot deleted: " id RESET
}

# Alias for snapshot_info
function snapshot_get(id) {
    snapshot_info(id)
}

function snapshot_lock(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/snapshots/" path_id(id) "/lock"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Snapshot locked: " id RESET
}

function snapshot_unlock(id    , timestamp, signature, sig_input, sig_cmd, endpoint, cmd, response, line, http_code) {
    get_api_keys()
    endpoint = "/snapshots/" path_id(id) "/unlock"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -w '\\n%{http_code}' -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "-d '{}'"

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line "\n"
    }
    close(cmd); http_check()
    http_code = 0
    if (match(response, /\n([0-9]+)\n?$/, arr)) {
        http_code = arr[1]
    }

    if (http_code == 428) {
        if (handle_sudo_challenge(response, "POST", endpoint, "{}")) {
            return
        }
        exit 1
    }

    if (http_code + 0 < 200 || http_code + 0 >= 300) {
        print RED "Error: HTTP " http_code RESET > "/dev/stderr"
        exit 1
    }

    print GREEN "Snapshot unlocked: " id RESET
}

function snapshot_restore(id    , timestamp, signature, sig_input, sig_cmd, endpoint, cmd) {
    get_api_keys()
    endpoint = "/snapshots/" path_id(id) "/restore"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":{}"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) " -d '{}'"
    api_system(cmd " > /dev/null")
    print GREEN "Snapshot restored: " id RESET
}

function snapshot_clone(id, clone_type, name, ports, shell    , timestamp, signature, sig_input, sig_cmd, endpoint, json, line, response, body_tmp) {
    get_api_keys()
    endpoint = "/snapshots/" path_id(id) "/clone"
    if (clone_type == "") clone_type = "session"
    json = "{\"type\":\"" escape_json(clone_type) "\""
    if (name != "") {
        json = json ",\"name\":\"" escape_json(name) "\""
    }
    if (ports != "") {
        json = json ",\"ports\":[" ports_csv(ports) "]"
    }
    if (shell != "") {
        json = json ",\"shell\":\"" escape_json(shell) "\""
    }
    json = json "}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "--data-binary @" shq(body_tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    if (body_tmp != "") body_rm(body_tmp)
    print GREEN "Snapshot cloned" RESET
    print response
}

# Image functions
# GET /images, or GET /images/{filter} when a filter is given.
function image_list(filter    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    if (filter != "" && filter != "owned" && filter != "shared" && filter != "public") {
        print RED "Error: image filter must be owned, shared or public: " filter RESET > "/dev/stderr"
        exit 1
    }
    get_api_keys()
    endpoint = (filter != "" ? "/images/" path_id(filter) : "/images")
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function image_info(id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/images/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function image_delete(id    , timestamp, signature, sig_input, sig_cmd, endpoint, cmd, response, line, http_code) {
    get_api_keys()
    endpoint = "/images/" path_id(id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":DELETE:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -w '\\n%{http_code}' -X DELETE " shq(API_BASE endpoint) " " auth_k(timestamp, signature)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line "\n"
    }
    close(cmd); http_check()
    # Extract HTTP code from last line
    http_code = 0
    if (match(response, /\n([0-9]+)\n?$/, arr)) {
        http_code = arr[1]
    }

    # Handle 428 Precondition Required (sudo OTP needed)
    if (http_code == 428) {
        if (handle_sudo_challenge(response, "DELETE", endpoint, "")) {
            return
        }
        exit 1
    }

    if (http_code + 0 < 200 || http_code + 0 >= 300) {
        print RED "Error: HTTP " http_code RESET > "/dev/stderr"
        exit 1
    }

    print GREEN "Image deleted: " id RESET
}

function image_lock(id    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd) {
    get_api_keys()
    endpoint = "/images/" path_id(id) "/lock"
    json = "{}"
    tmp = body_file(json)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    api_system(cmd " > /dev/null")
    body_rm(tmp)
    print GREEN "Image locked: " id RESET
}

function image_unlock(id    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, cmd, response, line, http_code) {
    get_api_keys()
    endpoint = "/images/" path_id(id) "/unlock"
    json = "{}"
    tmp = body_file(json)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -w '\\n%{http_code}' -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line "\n"
    }
    close(cmd); http_check()
    body_rm(tmp)

    # Extract HTTP code from last line
    http_code = 0
    if (match(response, /\n([0-9]+)\n?$/, arr)) {
        http_code = arr[1]
    }

    # Handle 428 Precondition Required (sudo OTP needed)
    if (http_code == 428) {
        if (handle_sudo_challenge(response, "POST", endpoint, json)) {
            return
        }
        exit 1
    }

    if (http_code + 0 < 200 || http_code + 0 >= 300) {
        print RED "Error: HTTP " http_code RESET > "/dev/stderr"
        exit 1
    }

    print GREEN "Image unlocked: " id RESET
}

function image_publish(source_id, source_type, name, description    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    path_id(source_id, "source ID")
    get_api_keys()
    endpoint = "/images"
    json = "{\"source_type\":\"" escape_json(source_type) "\",\"source_id\":\"" escape_json(source_id) "\""
    if (name != "") {
        json = json ",\"name\":\"" escape_json(name) "\""
    }
    if (description != "") {
        json = json ",\"description\":\"" escape_json(description) "\""
    }
    json = json "}"
    tmp = body_file(json)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    body_rm(tmp)
    print GREEN "Image published" RESET
    print response
}

function image_visibility(id, visibility    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd) {
    get_api_keys()
    endpoint = "/images/" path_id(id) "/visibility"
    json = "{\"visibility\":\"" escape_json(visibility) "\"}"
    tmp = body_file(json)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    api_system(cmd " > /dev/null")
    body_rm(tmp)
    print GREEN "Image visibility set to: " visibility RESET
}

function image_spawn(id, name, ports    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    get_api_keys()
    endpoint = "/images/" path_id(id) "/spawn"
    json = "{"
    if (name != "") {
        json = json "\"name\":\"" escape_json(name) "\""
    }
    if (ports != "") {
        if (name != "") json = json ","
        json = json "\"ports\":[" ports_csv(ports) "]"
    }
    json = json "}"
    tmp = body_file(json)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    body_rm(tmp)
    print GREEN "Service spawned from image" RESET
    print response
}

function image_clone(id, name    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    get_api_keys()
    endpoint = "/images/" path_id(id) "/clone"
    json = "{"
    if (name != "") {
        json = json "\"name\":\"" escape_json(name) "\""
    }
    json = json "}"
    tmp = body_file(json)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    body_rm(tmp)
    print GREEN "Image cloned" RESET
    print response
}

# Alias for image_visibility
function image_set_visibility(id, visibility) {
    image_visibility(id, visibility)
}

function image_grant_access(image_id, trusted_key    , timestamp, signature, sig_input, sig_cmd, endpoint, json, line, response) {
    get_api_keys()
    endpoint = "/images/" path_id(image_id) "/grant"
    json = "{\"api_key\":\"" escape_json(trusted_key) "\"}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "--data-binary @" shq(body_tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    if (body_tmp != "") body_rm(body_tmp)
    print GREEN "Access granted to " trusted_key RESET
}

function image_revoke_access(image_id, trusted_key    , timestamp, signature, sig_input, sig_cmd, endpoint, json, line, response, body_tmp) {
    get_api_keys()
    endpoint = "/images/" path_id(image_id) "/revoke"
    json = "{\"api_key\":\"" escape_json(trusted_key) "\"}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "--data-binary @" shq(body_tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd)
    body_rm(body_tmp)
    http_check()
    print GREEN "Access revoked from " trusted_key RESET
}

function image_list_trusted(image_id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/images/" path_id(image_id) "/trusted"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

# CLI --trusted: GET /images/{id}/trusted and print one API key per line,
# reading "trusted_keys" with a "trusted" fallback (strings or
# {"api_key": ...} objects).
function image_print_trusted(image_id    , timestamp, signature, sig_input, endpoint, line, response, seg, rest, n) {
    get_api_keys()
    endpoint = "/images/" path_id(image_id) "/trusted"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    response = ""
    while ((cmd | getline line) > 0) response = response line
    close(cmd); http_check()
    seg = ""
    if (match(response, /"trusted_keys"[ \t]*:[ \t]*\[[^\]]*\]/)) {
        seg = substr(response, RSTART, RLENGTH)
    } else if (match(response, /"trusted"[ \t]*:[ \t]*\[[^\]]*\]/)) {
        seg = substr(response, RSTART, RLENGTH)
    } else if (match(response, /^[ \t]*\[[^\]]*\]/)) {
        seg = substr(response, RSTART, RLENGTH)
    }
    # Keep only the array body.
    seg = substr(seg, index(seg, "[") + 1)
    n = 0
    if (index(seg, "\"api_key\"") > 0) {
        rest = seg
        while (match(rest, /"api_key"[ \t]*:[ \t]*"[^"]*"/)) {
            line = substr(rest, RSTART, RLENGTH)
            rest = substr(rest, RSTART + RLENGTH)
            sub(/^"api_key"[ \t]*:[ \t]*"/, "", line)
            sub(/"$/, "", line)
            print line
            n++
        }
    } else {
        rest = seg
        while (match(rest, /"[^"]*"/)) {
            print substr(rest, RSTART + 1, RLENGTH - 2)
            rest = substr(rest, RSTART + RLENGTH)
            n++
        }
    }
    if (n == 0) print "No trusted API keys."
}

function image_transfer(image_id, to_key    , timestamp, signature, sig_input, sig_cmd, endpoint, json, body_tmp, cmd, line, response, http_code, arr) {
    get_api_keys()
    endpoint = "/images/" path_id(image_id) "/transfer"
    json = "{\"to_api_key\":\"" escape_json(to_key) "\"}"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    body_tmp = body_file(json)
    cmd = CURL " -s -w '\\n%{http_code}' -X POST " shq(API_BASE endpoint) " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "--data-binary @" shq(body_tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line "\n"
    }
    close(cmd)
    if (body_tmp != "") body_rm(body_tmp)
    http_check()

    # Extract HTTP code from last line
    http_code = 0
    if (match(response, /\n([0-9]+)\n?$/, arr)) {
        http_code = arr[1]
    }

    # Handle 428 Precondition Required (sudo OTP needed)
    if (http_code == 428) {
        if (handle_sudo_challenge(response, "POST", endpoint, json)) {
            return
        }
        exit 1
    }

    if (http_code + 0 < 200 || http_code + 0 >= 300) {
        print RED "Error: HTTP " http_code RESET > "/dev/stderr"
        exit 1
    }

    print GREEN "Image transferred to " to_key RESET
}

# ============================================================================
# Job Functions (5)
# ============================================================================

function execute_async(language, code, network_mode    , json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    get_api_keys()
    if (network_mode == "") network_mode = "zerotrust"
    json = "{\"language\":\"" escape_json(language) "\",\"code\":\"" escape_json(code) "\",\"network_mode\":\"" escape_json(network_mode) "\",\"ttl\":300}"
    tmp = body_file(json)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:/execute/async:" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X POST " shq(API_BASE "/execute/async") " -H 'Content-Type: application/json' " auth_k(timestamp, signature) "--data-binary @" shq(tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    body_rm(tmp)
    print response
}

function get_job(job_id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/jobs/" path_id(job_id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function cancel_job(job_id    , timestamp, signature, sig_input, sig_cmd, endpoint) {
    get_api_keys()
    endpoint = "/jobs/" path_id(job_id)
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":DELETE:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X DELETE " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    api_system(cmd " > /dev/null")
    print GREEN "Job cancelled: " job_id RESET
}

function list_jobs(    timestamp, signature, sig_input, sig_cmd) {
    get_api_keys()
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:/jobs:"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE "/jobs") " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function wait_job(job_id    , delays, i, job_response, status, delay) {
    # Polling delays in milliseconds
    split("300 450 700 900 650 1600 2000", delays, " ")

    for (i = 0; i < 120; i++) {
        # Get job status
        job_response = ""
        get_api_keys()
        endpoint = "/jobs/" path_id(job_id)
        timestamp = systime()
        if (GLOBAL_SECRET_KEY != "") {
            sig_input = timestamp ":GET:" endpoint ":"
            signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
        }
        cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
        while ((cmd | getline line) > 0) {
            job_response = job_response line
        }
        close(cmd); http_check()
        # Check status
        status = json_str_field(job_response, "status")
        if (status == "completed") {
            print job_response
            return
        }
        if (status == "failed" || status == "timeout" || status == "cancelled") {
            set_error("Job " status)
            print RED "Error: Job " status RESET > "/dev/stderr"
            exit 1
        }

        # Sleep with jitter
        delay = delays[(i % 7) + 1] / 1000
        cmd = "sleep " delay
        api_system(cmd)
    }

    set_error("Max polls exceeded")
    print RED "Error: Max polls exceeded" RESET > "/dev/stderr"
    exit 1
}

# Alias for get_languages
function get_languages(json_output) {
    languages_list(json_output)
}

# ============================================================================
# PaaS Logs Functions (2)
# ============================================================================

# Percent-encode one query value (RFC 3986 unreserved characters pass through).
function urlenc(s    , out, i, c, n, k) {
    ord_init()
    if (s ~ /^[\001-\177]*$/) {
        out = ""; n = length(s)
        for (i = 1; i <= n; i++) {
            c = substr(s, i, 1)
            if (c ~ /[A-Za-z0-9._~-]/) out = out c
            else out = out sprintf("%%%02X", ORD[c])
        }
        return out
    }
    # Non-ASCII: let od hand back the raw bytes; the value travels on stdin only.
    out = ""; n = bytes_hex(s, k)
    for (i = 1; i <= n; i++) {
        c = strtonum("0x" k[i])
        if ((c >= 48 && c <= 57) || (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || c == 45 || c == 46 || c == 95 || c == 126)
            out = out sprintf("%c", c)
        else out = out "%" toupper(k[i])
    }
    return out
}

function logs_q(q, key, val) {
    if (val == "") return q
    return q (q == "" ? "" : "&") key "=" urlenc(val)
}

# Read a JSON string whose opening quote sits at s[pos]; returns the raw
# (still escaped) text and leaves JPOS just past the closing quote.
function json_str_at(s, pos    , i, n, c) {
    n = length(s)
    for (i = pos + 1; i <= n; i++) {
        c = substr(s, i, 1)
        if (c == "\\") { i++; continue }
        if (c == "\"") break
    }
    JPOS = i + 1
    return substr(s, pos + 1, i - pos - 1)
}

# Print the "lines" array of a portal /logs response the way the C client does:
# strings as is; {"source","line"} objects as "%-12s %s". Returns 0 when found.
function logs_print_lines(s    , p, n, c, depth, key, val, src, ln, expect_key) {
    p = index(s, "\"lines\":")
    if (!p) return 1
    p += 8; n = length(s)
    while (p <= n && substr(s, p, 1) ~ /[ \t\r\n]/) p++
    if (substr(s, p, 1) != "[") return 1
    p++
    while (p <= n) {
        c = substr(s, p, 1)
        if (c == "]") return 0
        if (c == "\"") {
            print json_unescape(json_str_at(s, p)); p = JPOS; continue
        }
        if (c == "{") {
            src = ""; ln = ""; key = ""; expect_key = 1; p++
            while (p <= n) {
                c = substr(s, p, 1)
                if (c == "}") { p++; break }
                if (c == "\"") {
                    val = json_str_at(s, p); p = JPOS
                    if (expect_key) key = val
                    else if (key == "source") src = json_unescape(val)
                    else if (key == "line") ln = json_unescape(val)
                    continue
                }
                if (c == ":") expect_key = 0
                else if (c == ",") expect_key = 1
                p++
            }
            if (src != "") logs_row(src, ln)
            else print ln
            continue
        }
        p++
    }
    return 1
}

function logs_row(src, ln) {
    printf "\033[36m%-12s\033[0m %s\n", src, ln
    fflush()
}

# Signed portal GET command line (public key + signature only; HMAC over the
# path, "ts:GET:/logs/api:"). Writes the response head to hdr. Auth headers go
# through a 0600 -K config (hdr ".k", inside the caller's private dir), never
# curl's argv.
function portal_get_cmd(path, query, hdr, extra    , ts, sig, cfg, kf, url) {
    get_api_keys()
    ts = systime()
    cfg = curl_cfg_header("Authorization", "Bearer " GLOBAL_PUBLIC_KEY)
    if (GLOBAL_SECRET_KEY != "") {
        sig = hmac_sign_stdin(GLOBAL_SECRET_KEY, ts ":GET:" path ":")
        cfg = cfg curl_cfg_header("X-Timestamp", ts) curl_cfg_header("X-Signature", sig)
    }
    kf = hdr ".k"
    system("umask 077 && rm -f " shq(kf) " && : > " shq(kf))
    printf "%s", cfg > kf
    close(kf)
    url = PORTAL_BASE path (query != "" ? "?" query : "")
    return "curl -s " extra " -D " shq(hdr) " -X GET " shq(url) " -K " shq(kf)
}

function http_status(hdr    , line, code, a) {
    code = "000"
    if ((getline line < hdr) > 0 && match(line, /^HTTP\/[0-9.]+ ([0-9]+)/, a)) code = a[1]
    close(hdr)
    return code
}

function read_file(f    , line, out, first) {
    out = ""; first = 1
    while ((getline line < f) > 0) { out = out (first ? "" : "\n") line; first = 0 }
    close(f)
    return out
}

function private_dir(    cmd, dir) {
    cmd = "umask 077 && mktemp -d \"${TMPDIR:-/tmp}/un_awk.XXXXXXXX\""
    dir = ""
    cmd | getline dir
    close(cmd); http_check()
    if (dir == "") {
        print RED "Error: cannot create temp dir" RESET > "/dev/stderr"
        exit 1
    }
    return dir
}

# Cursor path: a non-empty custom cursor_file (--cursor-file) is used as-is,
# relative to CWD, and never consults HOME; "" falls back to ~/.unsandbox.
function log_cursor_path(cursor_file    , d) {
    if (cursor_file != "") return cursor_file
    d = unsandbox_home_dir()
    return (d != "") ? d "/paas_log_cursor" : ""
}

# safe_regular_file refuses symlinks before any read.
function read_log_cursor(cursor_file    , f, ts, ago) {
    f = log_cursor_path(cursor_file); ts = ""
    if (!safe_regular_file(f)) return ""
    if ((getline ts < f) <= 0) { close(f); return "" }
    close(f)
    if (ts !~ /^[0-9]+$/ || ts + 0 <= 0) return ""
    ago = systime() - ts
    if (ago < 5) ago = 5
    return ago "s"
}

# Only our default ~/.unsandbox is created & tightened to 0700; a custom
# cursor_file never creates or chmods its parent directory.
function write_log_cursor(cursor_file    , d, f) {
    if (cursor_file == "") {
        d = unsandbox_home_dir()
        if (d == "") return
        system("mkdir -p " shq(d) " && chmod 700 " shq(d))
    }
    f = log_cursor_path(cursor_file)
    if (f == "") return
    write_private_atomic(f, systime() "\n")
}

# Library: GET /logs/{source}; prints the JSON body. Returns the HTTP status.
function logs_fetch(source, lines, since, grep_pattern, level    , path, q, dir, cmd, code, body) {
    if (source == "") source = "all"
    if (lines == "") lines = 100
    if (since == "") since = "5m"
    path = "/logs/" source
    q = logs_q("", "lines", lines); q = logs_q(q, "since", since)
    q = logs_q(q, "grep", grep_pattern); q = logs_q(q, "level", level)
    dir = private_dir()
    cmd = portal_get_cmd(path, q, dir "/hdr", "--connect-timeout 30 --max-time 120 -o " shq(dir "/body"))
    api_system(cmd)
    code = http_status(dir "/hdr")
    body = read_file(dir "/body")
    system("rm -rf " shq(dir))
    LOGS_BODY = body
    if (code != "200") set_error("HTTP " code " " json_string_field(body, "error"))
    print body
    return code
}

# CLI: `paas logs` batch fetch, same output as the C client. Returns exit code.
function paas_logs_fetch(source, lines, since, grep_pattern, level, json_output, cursor_file    , path, q, dir, cmd, code, body, err) {
    path = "/logs/" source
    q = logs_q("", "lines", lines); q = logs_q(q, "since", since)
    q = logs_q(q, "grep", grep_pattern); q = logs_q(q, "level", level)
    dir = private_dir()
    cmd = portal_get_cmd(path, q, dir "/hdr", "--connect-timeout 30 --max-time 120 -o " shq(dir "/body"))
    api_system(cmd)
    code = http_status(dir "/hdr")
    body = read_file(dir "/body")
    system("rm -rf " shq(dir))
    if (code == "000") {
        print "Error: Network error fetching logs" > "/dev/stderr"
        return 1
    }
    if (code != "200") {
        err = json_string_field(body, "error")
        printf "Error: HTTP %s%s\n", code, (err != "" ? " — " err : "") > "/dev/stderr"
        return 1
    }
    write_log_cursor(cursor_file)
    if (json_output) { print body; return 0 }
    if (logs_print_lines(body) != 0) {
        print "Error: Invalid response format" > "/dev/stderr"
        return 1
    }
    return 0
}

# Library + CLI: stream /logs/{source}/stream (SSE), reconnecting like the C
# client (2 s backoff doubling to 30 s, since=<gap>s). Returns exit code.
function logs_stream(source, grep_pattern, level, cursor_file    , path, base_q, q, dir, cmd, line, payload, src, ln, code, rc, delay, reconnect, last, gap, started) {
    if (source == "") source = "all"
    path = "/logs/" source "/stream"
    base_q = logs_q("", "grep", grep_pattern); base_q = logs_q(base_q, "level", level)
    dir = private_dir()
    print "Streaming " source " logs... (Ctrl+C to stop)" > "/dev/stderr"
    delay = 2; reconnect = 0; last = 0
    while (1) {
        q = base_q
        if (reconnect && last > 0) {
            gap = systime() - last + 5
            if (gap < 10) gap = 10
            q = logs_q(q, "since", gap "s")
        }
        system(": > " shq(dir "/hdr"))
        cmd = portal_get_cmd(path, q, dir "/hdr", "-N --http1.1 -y 120 -Y 1 -H 'Accept: text/event-stream'")
        started = systime()
        while ((cmd | getline line) > 0) {
            sub(/\r$/, "", line)
            if (substr(line, 1, 6) != "data: ") continue
            payload = substr(line, 7)
            if (payload == ":keepalive") continue
            last = systime()
            if (payload ~ /^[ \t]*\{/) {
                if (payload !~ /"line"[ \t]*:/) continue
                src = json_unescape(json_string_raw(payload, "source"))
                ln = json_unescape(json_string_raw(payload, "line"))
                if (src != "") logs_row(src, ln)
                else { print ln; fflush() }
            } else { print payload; fflush() }
        }
        rc = close(cmd)
        code = http_status(dir "/hdr")
        if (systime() - started > 30) delay = 2
        if (code == "401" || code == "403") {
            print "Error: HTTP " code " (auth failed)" > "/dev/stderr"
            system("rm -rf " shq(dir))
            return 1
        }
        if (code == "200" || code + 0 >= 500 || rc == 18 || rc == 56 || rc == 28 || rc == 52) {
            system("sleep " delay)
            delay *= 2; if (delay > 30) delay = 30
            reconnect = 1
            continue
        }
        if (rc != 0) {
            print "Error: Stream error: curl exit " rc > "/dev/stderr"
            system("rm -rf " shq(dir))
            return 1
        }
        break
    }
    system("rm -rf " shq(dir))
    write_log_cursor(cursor_file)
    print "\nStream stopped." > "/dev/stderr"
    return 0
}

# Raw (still escaped) JSON string value of key in a flat object.
function json_string_raw(s, key    , p) {
    p = index(s, "\"" key "\"")
    if (!p) return ""
    p += length(key) + 2
    while (substr(s, p, 1) ~ /[ \t:]/) p++
    if (substr(s, p, 1) != "\"") return ""
    return json_str_at(s, p)
}

function paas_logs_help(    p) {
    p = "awk -f un.awk"
    print "Usage: " p " paas logs [options]\n" > "/dev/stderr"
    print "Fetch or stream PaaS production logs.\n" > "/dev/stderr"
    print "Sources:" > "/dev/stderr"
    print "  --all              All sources (default)" > "/dev/stderr"
    print "  --api              API server logs" > "/dev/stderr"
    print "  --portal           Portal server logs" > "/dev/stderr"
    print "  --pool NODE        Pool node logs (e.g., cammy, ai)" > "/dev/stderr"
    print "  --source SOURCE    Source string (api, portal, pool/cammy, all)" > "/dev/stderr"
    print "\nOptions:" > "/dev/stderr"
    print "  --lines N, -n N    Number of lines (default: 100, max: 10000)" > "/dev/stderr"
    print "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)" > "/dev/stderr"
    print "  --grep PATTERN     Filter log lines by pattern" > "/dev/stderr"
    print "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit" > "/dev/stderr"
    print "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)" > "/dev/stderr"
    print "  --json             Output raw JSON response" > "/dev/stderr"
    print "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)" > "/dev/stderr"
    print "  -p KEY             Public key" > "/dev/stderr"
    print "  -k KEY             Secret key" > "/dev/stderr"
    print "  -h                 Show this help" > "/dev/stderr"
    print "\nExamples:" > "/dev/stderr"
    print "  " p " paas logs                             # last 100 lines from all sources" > "/dev/stderr"
    print "  " p " paas logs --api --lines 500           # last 500 API log lines" > "/dev/stderr"
    print "  " p " paas logs --portal --grep error       # portal logs matching 'error'" > "/dev/stderr"
    print "  " p " paas logs --pool cammy --since 1h     # cammy pool logs from last hour" > "/dev/stderr"
    print "  " p " paas logs -l warning                  # warnings and above from all sources" > "/dev/stderr"
    print "  " p " paas logs --follow                    # follow all logs in real-time" > "/dev/stderr"
    print "  " p " paas logs --follow -l warning         # follow warnings+ in real-time" > "/dev/stderr"
    print "\nRequires a partner API key with log access enabled." > "/dev/stderr"
}

function clamp_lines(v    , n) {
    n = (v ~ /^[ \t]*[-+]?[0-9]/) ? int(v + 0) : 0
    if (n < 1) n = 1
    if (n > 10000) n = 10000
    return n
}

function cmd_paas(    i, source, lines, since, since_explicit, grep_pattern, level, follow, json_output, help, cursor_file) {
    if (ARGC < 3) {
        print "Usage: awk -f un.awk paas <command> [options]\n" > "/dev/stderr"
        print "Commands:" > "/dev/stderr"
        print "  logs    Fetch or stream production logs" > "/dev/stderr"
        print "\nRun 'awk -f un.awk paas <command> -h' for help on a specific command." > "/dev/stderr"
        return 1
    }
    if (ARGV[2] != "logs") {
        print "Error: Unknown paas command '" ARGV[2] "'" > "/dev/stderr"
        print "Run 'awk -f un.awk paas' for available commands." > "/dev/stderr"
        return 1
    }
    source = "all"; lines = 100; since = ""; since_explicit = 0; grep_pattern = ""; level = ""
    follow = 0; json_output = 0; help = 0; cursor_file = ""
    for (i = 3; i < ARGC; i++) {
        if ((ARGV[i] == "-p" || ARGV[i] == "-k" || ARGV[i] == "--account") && i + 1 < ARGC) i++
        else if (ARGV[i] == "--source" && i + 1 < ARGC) source = ARGV[++i]
        else if (ARGV[i] == "--all") source = "all"
        else if (ARGV[i] == "--api") source = "api"
        else if (ARGV[i] == "--portal") source = "portal"
        else if (ARGV[i] == "--pool" && i + 1 < ARGC) source = "pool/" ARGV[++i]
        else if ((ARGV[i] == "--lines" || ARGV[i] == "-n") && i + 1 < ARGC) lines = clamp_lines(ARGV[++i])
        else if (ARGV[i] == "--since" && i + 1 < ARGC) { since = ARGV[++i]; since_explicit = 1 }
        else if (ARGV[i] == "--grep" && i + 1 < ARGC) grep_pattern = ARGV[++i]
        else if ((ARGV[i] == "--level" || ARGV[i] == "-l") && i + 1 < ARGC) level = ARGV[++i]
        else if (ARGV[i] == "--follow" || ARGV[i] == "-f") follow = 1
        else if (ARGV[i] == "--json") json_output = 1
        else if (ARGV[i] == "--cursor-file" && i + 1 < ARGC) cursor_file = ARGV[++i]
        else if (index(ARGV[i], "--cursor-file=") == 1) cursor_file = substr(ARGV[i], 15)
        else if (ARGV[i] == "-h" || ARGV[i] == "--help") help = 1
    }
    if (help) { paas_logs_help(); return 0 }
    get_api_keys()
    if (!since_explicit) {
        since = read_log_cursor(cursor_file)
        if (since == "") since = "5m"
    }
    if (follow) return logs_stream(source, grep_pattern, level, cursor_file)
    return paas_logs_fetch(source, lines, since, grep_pattern, level, json_output, cursor_file)
}

function session_snapshot(id, name, hot    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    get_api_keys()
    endpoint = "/sessions/" path_id(id) "/snapshot"

    # Build JSON payload
    json = "{"
    if (name != "") {
        json = json "\"name\":\"" escape_json(name) "\""
        if (hot != "") json = json ","
    }
    if (hot != "") {
        json = json "\"hot\":" hot
    }
    json = json "}"

    # Write to temp file
    tmp = body_file(json)

    # Build HMAC signature if secret key exists
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Clean up
    body_rm(tmp)

    print GREEN "Snapshot created" RESET
    print response
}

function session_restore(snapshot_id    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    # --restore takes snapshot ID directly, calls /snapshots/:id/restore
    get_api_keys()
    endpoint = "/snapshots/" path_id(snapshot_id) "/restore"

    json = "{}"

    # Write to temp file
    tmp = body_file(json)

    # Build HMAC signature if secret key exists
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Clean up
    body_rm(tmp)

    print GREEN "Session restored from snapshot" RESET
}

function service_snapshot(id, name, hot    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/snapshot"

    # Build JSON payload
    json = "{"
    if (name != "") {
        json = json "\"name\":\"" escape_json(name) "\""
        if (hot != "") json = json ","
    }
    if (hot != "") {
        json = json "\"hot\":" hot
    }
    json = json "}"

    # Write to temp file
    tmp = body_file(json)

    # Build HMAC signature if secret key exists
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Clean up
    body_rm(tmp)

    print GREEN "Snapshot created" RESET
    print response
}

function service_fork(id, name, ports, vcpu, network, start, as_json    , sid, endpoint, json, sep, pcsv, vnum, tmp, timestamp, signature, sig_input, cmd, line, response, out_id, out_name, out_from, out_state, out_url, out_ms) {
    sid = path_id(id)
    endpoint = "/services/" sid "/fork"

    json = "{"
    sep = ""
    if (name != "") {
        json = json sep "\"name\":\"" escape_json(name) "\""
        sep = ","
    }
    if (ports != "") {
        pcsv = ports_csv(ports)
        json = json sep "\"ports\":[" pcsv "]"
        sep = ","
    }
    if (vcpu != "") {
        if (vcpu !~ /^[0-9]+$/ || vcpu + 0 < 1 || vcpu + 0 > 8) {
            print RED "Error: vcpu must be an integer 1-8 (got '" vcpu "')" RESET > "/dev/stderr"
            exit 2
        }
        vnum = vcpu + 0
        json = json sep "\"vcpu\":" vnum
        sep = ","
    }
    if (network != "") {
        if (network != "zerotrust" && network != "semitrusted") {
            print RED "Error: network must be zerotrust or semitrusted (got '" network "')" RESET > "/dev/stderr"
            exit 2
        }
        json = json sep "\"network_mode\":\"" network "\""
        sep = ","
    }
    if (start != "") {
        if (start != "true" && start != "false") {
            print RED "Error: start must be true or false (got '" start "')" RESET > "/dev/stderr"
            exit 2
        }
        json = json sep "\"start\":" start
        sep = ","
    }
    json = json "}"

    get_api_keys()
    tmp = body_file(json)

    timestamp = systime()
    signature = ""
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        if (response != "") response = response "\n"
        response = response line
    }
    close(cmd)
    body_rm(tmp)
    http_check()

    if (as_json) {
        print response
        return
    }

    print GREEN "Service forked" RESET
    out_id = json_str_field(response, "id")
    if (out_id == "") out_id = json_str_field(response, "service_id")
    if (out_id != "") print "Service ID: " out_id
    out_name = json_str_field(response, "name")
    if (out_name != "") print "Name: " out_name
    out_from = json_str_field(response, "forked_from")
    if (out_from == "") out_from = id
    print "Forked from: " out_from
    out_state = json_str_field(response, "state")
    if (out_state == "") out_state = json_str_field(response, "status")
    if (out_state != "") print "State: " out_state
    out_url = json_str_field(response, "url")
    if (out_url != "") print "URL: " out_url
    out_ms = json_num_field(response, "fork_ms")
    if (out_ms != "") print "Fork time: " out_ms " ms"
}

function valid_max_unattended(val    , s, n) {
    s = val
    gsub(/^[[:space:]]+|[[:space:]]+$/, "", s)
    if (s !~ /^[0-9]+$/ || s + 0 < 1 || s + 0 > 100) {
        print RED "Error: --max-unattended requires an integer 1-100, got: " val RESET > "/dev/stderr"
        exit 2
    }
    n = s + 0
    return n
}

function service_cron_get(id, as_json    , sid, endpoint, timestamp, signature, sig_input, cmd, line, response) {
    sid = path_id(id)
    endpoint = "/services/" sid "/cron"

    get_api_keys()
    timestamp = systime()
    signature = ""
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X GET " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    response = ""
    while ((cmd | getline line) > 0) {
        if (response != "") response = response "\n"
        response = response line
    }
    close(cmd)
    http_check()

    if (as_json) {
        print response
        return
    }
    if (response ~ /"entries"[[:space:]]*:[[:space:]]*\[[[:space:]]*\]/) {
        print "No cron entries configured for service: " id
    } else {
        print response
    }
}

function service_cron_set(id, schedule, command, max_unattended, as_json    , sid, endpoint, s_chk, c_chk, max_part, json, tmp, timestamp, signature, sig_input, cmd, line, response) {
    sid = path_id(id)
    s_chk = schedule
    gsub(/^[[:space:]]+|[[:space:]]+$/, "", s_chk)
    if (s_chk == "") {
        print RED "Error: --cron-set schedule must not be empty" RESET > "/dev/stderr"
        exit 2
    }
    c_chk = command
    gsub(/^[[:space:]]+|[[:space:]]+$/, "", c_chk)
    if (c_chk == "") {
        print RED "Error: --cron-set command must not be empty" RESET > "/dev/stderr"
        exit 2
    }
    max_part = ""
    if (max_unattended != "") {
        max_part = ",\"max_unattended\":" valid_max_unattended(max_unattended)
    }
    endpoint = "/services/" sid "/cron"
    json = "{\"entries\":[{\"schedule\":\"" escape_json(schedule) "\",\"command\":\"" escape_json(command) "\"}]" max_part "}"

    get_api_keys()
    tmp = body_file(json)
    timestamp = systime()
    signature = ""
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":PUT:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X PUT " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        if (response != "") response = response "\n"
        response = response line
    }
    close(cmd)
    body_rm(tmp)
    http_check()

    if (as_json) {
        print response
        return
    }
    print GREEN "Cron schedule updated: " id RESET
}

function service_cron_sync(id, max_unattended, as_json    , sid, endpoint, max_part, json, tmp, timestamp, signature, sig_input, cmd, line, response) {
    sid = path_id(id)
    max_part = ""
    if (max_unattended != "") {
        max_part = ",\"max_unattended\":" valid_max_unattended(max_unattended)
    }
    endpoint = "/services/" sid "/cron"
    json = "{\"sync_crontab\":true" max_part "}"

    get_api_keys()
    tmp = body_file(json)
    timestamp = systime()
    signature = ""
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":PUT:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X PUT " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)
    response = ""
    while ((cmd | getline line) > 0) {
        if (response != "") response = response "\n"
        response = response line
    }
    close(cmd)
    body_rm(tmp)
    http_check()

    if (as_json) {
        print response
        return
    }
    print GREEN "Crontab synced: " id RESET
}

function service_cron_clear(id, as_json    , sid, endpoint, timestamp, signature, sig_input, cmd, line, response) {
    sid = path_id(id)
    endpoint = "/services/" sid "/cron"

    get_api_keys()
    timestamp = systime()
    signature = ""
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":DELETE:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X DELETE " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    response = ""
    while ((cmd | getline line) > 0) {
        if (response != "") response = response "\n"
        response = response line
    }
    close(cmd)
    http_check()

    if (as_json) {
        print response
        return
    }
    print GREEN "Cron schedule cleared: " id RESET
}

function service_restore(snapshot_id    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    # --restore takes snapshot ID directly, calls /snapshots/:id/restore
    get_api_keys()
    endpoint = "/snapshots/" path_id(snapshot_id) "/restore"

    json = "{}"

    # Write to temp file
    tmp = body_file(json)

    # Build HMAC signature if secret key exists
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    # Call curl
    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    # Clean up
    body_rm(tmp)

    print GREEN "Service restored from snapshot" RESET
}

# Build env content from env_vars array and env_file
function build_env_content(env_vars_str, env_file    , content, n, vars, i, line) {
    content = ""
    # Parse comma-separated env vars
    if (env_vars_str != "") {
        n = split(env_vars_str, vars, ",")
        for (i = 1; i <= n; i++) {
            if (content != "") content = content "\n"
            content = content vars[i]
        }
    }
    # Read env file if provided
    if (env_file != "") {
        while ((getline line < env_file) > 0) {
            # Skip empty lines and comments
            if (line ~ /^[[:space:]]*$/) continue
            if (line ~ /^[[:space:]]*#/) continue
            if (content != "") content = content "\n"
            content = content line
        }
        close(env_file)
    }
    return content
}

function service_env_status(id    , endpoint, timestamp, signature, sig_input, sig_cmd, line) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/env"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":GET:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    while ((cmd | getline line) > 0) print line
    close(cmd); http_check()
}

function service_env_set(id, content    , endpoint, tmp, timestamp, signature, sig_input, sig_cmd, line, response) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/env"

    # Write content to temp file
    tmp = body_file(content)

    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":PUT:" endpoint ":" content
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X PUT " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: text/plain' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    body_rm(tmp)
    print response
}

function service_env_export(id    , endpoint, json, tmp, timestamp, signature, sig_input, sig_cmd, line, response, cmd) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/env/export"
    json = "{}"

    tmp = body_file(json)

    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":POST:" endpoint ":" json
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }

    cmd = CURL " -s -X POST " shq(API_BASE endpoint) " " \
          "-H 'Content-Type: application/json' " \
          auth_k(timestamp, signature) \
          "--data-binary @" shq(tmp)

    response = ""
    while ((cmd | getline line) > 0) {
        response = response line
    }
    close(cmd); http_check()
    body_rm(tmp)

    # Live API answers {"env": "..."}; older servers used "content". Print our
    # decoded vault text, and raw JSON only when neither key is present.
    if (response ~ /"env"[ \t\r\n]*:[ \t\r\n]*"/) {
        printf "%s", json_str_field(response, "env")
    } else if (response ~ /"content"[ \t\r\n]*:[ \t\r\n]*"/) {
        printf "%s", json_str_field(response, "content")
    } else {
        print response
    }
}

function service_env_delete(id    , endpoint, timestamp, signature, sig_input, sig_cmd) {
    get_api_keys()
    endpoint = "/services/" path_id(id) "/env"
    timestamp = systime()
    if (GLOBAL_SECRET_KEY != "") {
        sig_input = timestamp ":DELETE:" endpoint ":"
        signature = hmac_sign_stdin(GLOBAL_SECRET_KEY, sig_input)
    }
    cmd = CURL " -s -X DELETE " shq(API_BASE endpoint) " " auth_k(timestamp, signature)
    api_system(cmd)
    print GREEN "Vault deleted: " id RESET
}

function show_help() {
    print "Usage: awk -f un.awk [--os OS] [-a] [-o DIR] <source_file>"
    print "       awk -f un.awk [--os OS] [-a] [-o DIR] -s LANGUAGE CODE"
    print "         -a, --artifacts     return and save artifacts"
    print "         -o, --output DIR    artifact output directory (implies -a)"
    print "       awk -f un.awk languages [--json]"
    print "       awk -f un.awk session --list"
    print "       awk -f un.awk session --kill ID"
    print "       awk -f un.awk session --boost ID [-v|--vcpu N]"
    print "       awk -f un.awk session --unboost ID"
    print "       awk -f un.awk session [-s SHELL] [-f FILE]..."
    print "       awk -f un.awk session --snapshot SESSION_ID [--snapshot-name NAME] [--hot]"
    print "       awk -f un.awk session --restore SNAPSHOT_ID"
    print "       awk -f un.awk key [--buy-credit]    (buy credit)"
    print "       awk -f un.awk key --rotate [--otp CODE]"
    print "       awk -f un.awk service --list"
    print "       awk -f un.awk service --create --name NAME [--ports PORTS] [--domains DOMAINS] [--type TYPE] [--bootstrap CMD] [-e KEY=VAL] [--env-file FILE] [-f FILE]..."
    print "       awk -f un.awk service --destroy ID"
    print "       awk -f un.awk service --logs ID"
    print "       awk -f un.awk service --tail ID"
    print "       awk -f un.awk service --resize ID -v VCPU"
    print "       awk -f un.awk service --show-freeze-page ID"
    print "       awk -f un.awk service --no-show-freeze-page ID"
    print "       awk -f un.awk service --auto-unfreeze ID"
    print "       awk -f un.awk service --no-auto-unfreeze ID"
    print "       awk -f un.awk service --set-unfreeze-on-demand ID true|false"
    print "       awk -f un.awk service --add-domain ID --domains DOMAINS"
    print "       awk -f un.awk service --remove-domain ID --domains DOMAINS"
    print "       awk -f un.awk service --set-domains ID --domains DOMAINS"
    print "       awk -f un.awk service --execute ID CMD"
    print "       awk -f un.awk service --dump-bootstrap ID [--dump-file FILE]"
    print "       awk -f un.awk service --snapshot SERVICE_ID [--snapshot-name NAME] [--hot]"
    print "       awk -f un.awk service --fork SERVICE_ID [--name NAME] [--ports PORTS] [-v N] [-n MODE] [--no-start] [--json]"
    print "       awk -f un.awk service --cron SERVICE_ID [--json]"
    print "       awk -f un.awk service --cron-set SERVICE_ID SCHEDULE COMMAND [--max-unattended N] [--json]"
    print "       awk -f un.awk service --cron-sync SERVICE_ID [--max-unattended N] [--json]"
    print "       awk -f un.awk service --cron-clear SERVICE_ID [--json]"
    print "       awk -f un.awk service --restore SNAPSHOT_ID"
    print "       awk -f un.awk service env status ID"
    print "       awk -f un.awk service env set ID [-e KEY=VAL]... [--env-file FILE]"
    print "       awk -f un.awk service env export ID"
    print "       awk -f un.awk service env delete ID"
    print "       awk -f un.awk snapshot --list"
    print "       awk -f un.awk snapshot --info ID"
    print "       awk -f un.awk snapshot --delete ID"
    print "       awk -f un.awk image --list [FILTER]"
    print "       awk -f un.awk image --info ID"
    print "       awk -f un.awk image --delete ID"
    print "       awk -f un.awk image --lock ID"
    print "       awk -f un.awk image --unlock ID"
    print "       awk -f un.awk image --owned|--shared|--public"
    print "       awk -f un.awk image --publish ID --source-type TYPE [--name NAME] [--description TEXT]"
    print "       awk -f un.awk image --visibility ID MODE"
    print "       awk -f un.awk image --spawn ID [--name NAME] [--ports PORTS]"
    print "       awk -f un.awk image --clone ID [--name NAME]"
    print "       awk -f un.awk image --grant ID KEY | --revoke ID KEY"
    print "       awk -f un.awk image --trusted ID | --transfer ID KEY"
    print ""
    print "Global options:"
    print "  --os OS                Target OS: linux (default) or freebsd (execute, session, service)"
    print ""
    print "Session options:"
    print "  -s, --shell SHELL      Shell to use (default: bash)"
    print "  --tmux                 Enable tmux multiplexer persistence"
    print "  --screen               Enable GNU screen multiplexer persistence"
    print "  --boost ID             Boost session vCPU (optional -v/--vcpu N, default 2, range 1-8)"
    print "  --unboost ID           Unboost session back to 1 vCPU"
    print "  -f FILE                Input file to upload (can be repeated)"
    print "  --snapshot SESSION_ID  Create snapshot of session"
    print "  --restore SNAPSHOT_ID  Restore from snapshot ID"
    print "  --snapshot-name N      Name for snapshot"
    print "  --hot                  Take snapshot without freezing (live snapshot)"
    print ""
    print "Service options:"
    print "  --name NAME        Service name (required for --create)"
    print "  --ports PORTS      Comma-separated port numbers"
    print "  --domains DOMAINS  Comma-separated domain names"
    print "  --type TYPE        Service type for SRV records (minecraft, mumble, teamspeak, source, tcp, udp)"
    print "  --bootstrap CMD    Bootstrap command or script"
    print "  --destroy ID       Destroy service"
    print "  --logs ID          Get all service logs"
    print "  --tail ID          Get last 9000 lines of service logs"
    print "  --resize ID        Resize service (requires -v)"
    print "  --add-domain ID    Add custom domains (requires --domains)"
    print "  --remove-domain ID Remove custom domains (requires --domains)"
    print "  --set-domains ID   Replace all custom domains (requires --domains)"
    print "  --execute ID CMD   Execute command in service"
    print "  --dump-bootstrap ID    Dump bootstrap script from service"
    print "  --dump-file FILE       Save bootstrap to file (with --dump-bootstrap)"
    print "  -e KEY=VAL             Environment variable for vault (can be repeated)"
    print "  --env-file FILE        Load env vars from file for vault"
    print "  -f FILE                Input file to upload (can be repeated)"
    print "  --snapshot SERVICE_ID  Create snapshot of service"
    print "  --restore SNAPSHOT_ID  Restore from snapshot ID"
    print "  --snapshot-name N      Name for snapshot"
    print "  --hot                  Take snapshot without freezing (live snapshot)"
    print "  --fork SERVICE_ID      Fork service into a new service"
    print "  --no-start             Create forked service without starting it (with --fork)"
    print "  --cron SERVICE_ID      Show service cron schedule (optional: --json)"
    print "  --cron-set ID SCHED CMD  Set service cron entry (optional: --max-unattended N, --json)"
    print "  --cron-sync ID         Sync crontab from service (optional: --max-unattended N, --json)"
    print "  --cron-clear ID        Clear service cron schedule (optional: --json)"
    print "  --max-unattended N     Max consecutive unattended cron wakes 1-100 (with --cron-set or --cron-sync)"
    print "  --json                 Output raw JSON response (with --fork, --cron*)"
    print ""
    print "Vault options (service env):"
    print "  status ID          Check vault status"
    print "  set ID             Set vault contents"
    print "  export ID          Export vault contents"
    print "  delete ID          Delete vault"
    print ""
    print "Languages options:"
    print "  --json             Output as JSON array (for scripts)"
    print ""
    print "Snapshot options:"
    print "  -l, --list         List all snapshots"
    print "  --info ID          Get snapshot details"
    print "  --delete ID        Delete a snapshot"
    print ""
    print "Image options:"
    print "  -l, --list         List all images"
    print "  --owned            List images owned by this key"
    print "  --shared           List images shared with this key"
    print "  --public           List public images"
    print "  --info ID          Get image details"
    print "  --delete ID        Delete an image"
    print "  --lock ID          Lock image to prevent deletion"
    print "  --unlock ID        Unlock image"
    print "  --publish ID       Publish image from service/snapshot (requires --source-type)"
    print "  --source-type TYPE Source type: service or snapshot"
    print "  --description TEXT Description for published image"
    print "  --visibility ID MODE  Set visibility: private, unlisted, or public"
    print "  --spawn ID         Spawn new service from image"
    print "  --clone ID         Clone an image"
    print "  --name NAME        Name for spawned service or cloned image"
    print "  --ports PORTS      Ports for spawned service"
    print "  --grant ID KEY     Grant an API key access to an image"
    print "  --revoke ID KEY    Revoke an API key's access to an image"
    print "  --trusted ID       List API keys with access to an image"
    print "  --transfer ID KEY  Transfer image ownership to another API key"
    print ""
    print "Requires: UNSANDBOX_API_KEY environment variable"
}

# Main logic
{
    # This block processes each input line from files passed as arguments
    # For our CLI, we process ARGV instead
}

# Drop ARGV[1] .. ARGV[n] so dispatch below sees the subcommand at ARGV[1]
function shift_argv(n    , i) {
    for (i = 1; i + n < ARGC; i++) ARGV[i] = ARGV[i + n]
    for (; i < ARGC; i++) delete ARGV[i]
    ARGC -= n
}

END {
    if (BEGIN_FAILED) exit 1
    # Global --os OS / --os=OS (before the subcommand or source file)
    while (ARGC >= 2 && (ARGV[1] == "--os" || substr(ARGV[1], 1, 5) == "--os=")) {
        if (ARGV[1] == "--os") {
            if (ARGC < 3) {
                print RED "Error: --os requires a value: linux or freebsd" RESET > "/dev/stderr"
                exit 1
            }
            _os_value = ARGV[2]
            shift_argv(2)
        } else {
            _os_value = substr(ARGV[1], 6)
            shift_argv(1)
        }
        TARGET_OS = normalize_os(_os_value)
        if (TARGET_OS == "") {
            print RED "Error: invalid --os '" _os_value "' (expected linux or freebsd)" RESET > "/dev/stderr"
            exit 1
        }
    }

    if (ARGC < 2) {
        show_help()
        exit 0
    }

    if (ARGV[1] == "--help" || ARGV[1] == "-h") {
        show_help()
        exit 0
    }

    # Pre-scan ARGV for global flags: --account N / --account=N (stripped), -p KEY, -k KEY
    _new_argc = 1
    for (_gi = 1; _gi < ARGC; _gi++) {
        if (ARGV[_gi] == "--account" || substr(ARGV[_gi], 1, 10) == "--account=") {
            if (ARGV[_gi] == "--account") {
                if (_gi + 1 >= ARGC) {
                    print RED "Error: --account requires a non-negative integer" RESET > "/dev/stderr"
                    exit 1
                }
                _acct_raw = ARGV[_gi + 1]
                _gi++
            } else {
                _acct_raw = substr(ARGV[_gi], 11)
            }
            if (_acct_raw !~ /^[0-9]+$/) {
                print RED "Error: --account requires a non-negative integer, got: " _acct_raw RESET > "/dev/stderr"
                exit 1
            }
            GLOBAL_ACCOUNT_INDEX = int(_acct_raw)
        } else if (ARGV[_gi] == "-p" && _gi + 1 < ARGC) {
            GLOBAL_PUBLIC_KEY = ARGV[_gi + 1]
            ARGV[_new_argc++] = ARGV[_gi]
            ARGV[_new_argc++] = ARGV[_gi + 1]
            _gi++
        } else if (ARGV[_gi] == "-k" && _gi + 1 < ARGC) {
            GLOBAL_SECRET_KEY = ARGV[_gi + 1]
            ARGV[_new_argc++] = ARGV[_gi]
            ARGV[_new_argc++] = ARGV[_gi + 1]
            _gi++
        } else {
            ARGV[_new_argc++] = ARGV[_gi]
        }
    }
    for (_gi = _new_argc; _gi < ARGC; _gi++) delete ARGV[_gi]
    ARGC = _new_argc
    FLAG_CREDS = (GLOBAL_PUBLIC_KEY != "" && GLOBAL_SECRET_KEY != "")

    if (ARGC < 2) {
        show_help()
        exit 0
    }

    if (ARGV[1] == "--help" || ARGV[1] == "-h") {
        show_help()
        exit 0
    }

    if (ARGV[1] == "session") {
        if (ARGC >= 3 && ARGV[2] == "--list") {
            session_list()
        } else if (ARGC >= 4 && ARGV[2] == "--kill") {
            session_kill(ARGV[3])
        } else if (ARGC >= 3 && ARGV[2] == "--freeze") {
            if (ARGC < 4 || ARGV[3] == "" || substr(ARGV[3], 1, 1) == "-") {
                print RED "Error: --freeze requires a session ID" RESET > "/dev/stderr"
                exit 1
            }
            session_freeze(ARGV[3])
        } else if (ARGC >= 3 && ARGV[2] == "--unfreeze") {
            if (ARGC < 4 || ARGV[3] == "" || substr(ARGV[3], 1, 1) == "-") {
                print RED "Error: --unfreeze requires a session ID" RESET > "/dev/stderr"
                exit 1
            }
            session_unfreeze(ARGV[3])
        } else if (ARGC >= 3 && ARGV[2] == "--boost") {
            if (ARGC < 4 || ARGV[3] == "" || substr(ARGV[3], 1, 1) == "-") {
                print RED "Error: --boost requires a session ID" RESET > "/dev/stderr"
                exit 1
            }
            boost_id = ARGV[3]
            boost_vcpu = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "-v" || ARGV[i] == "--vcpu") {
                    if (i + 1 >= ARGC) {
                        print RED "Error: " ARGV[i] " requires a vCPU count (1-8)" RESET > "/dev/stderr"
                        exit 1
                    }
                    boost_vcpu = ARGV[i + 1]
                    i += 2
                } else {
                    i++
                }
            }
            if (boost_vcpu == "") boost_vcpu = 2
            session_boost(boost_id, boost_vcpu)
        } else if (ARGC >= 3 && ARGV[2] == "--unboost") {
            if (ARGC < 4 || ARGV[3] == "" || substr(ARGV[3], 1, 1) == "-") {
                print RED "Error: --unboost requires a session ID" RESET > "/dev/stderr"
                exit 1
            }
            session_unboost(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--snapshot") {
            # Parse snapshot options
            snapshot_name = ""
            hot = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--snapshot-name" && i + 1 < ARGC) {
                    snapshot_name = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--hot") {
                    hot = "true"
                    i++
                } else {
                    i++
                }
            }
            session_snapshot(ARGV[3], snapshot_name, hot)
        } else if (ARGC >= 4 && ARGV[2] == "--restore") {
            # --restore takes snapshot ID directly
            session_restore(ARGV[3])
        } else {
            # Parse session creation or reordered freeze/unfreeze/boost/unboost arguments
            shell = ""
            network = ""
            vcpu = ""
            multiplexer = ""
            input_files = ""
            freeze_id = ""
            unfreeze_id = ""
            boost_id = ""
            unboost_id = ""

            i = 2
            while (i < ARGC) {
                if ((ARGV[i] == "--shell" || ARGV[i] == "-s") && i + 1 < ARGC) {
                    shell = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--tmux") {
                    multiplexer = "tmux"
                    i++
                } else if (ARGV[i] == "--screen") {
                    multiplexer = "screen"
                    i++
                } else if (ARGV[i] == "-n" && i + 1 < ARGC) {
                    network = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "-v" || ARGV[i] == "--vcpu") {
                    if (i + 1 >= ARGC) {
                        print RED "Error: " ARGV[i] " requires a vCPU count (1-8)" RESET > "/dev/stderr"
                        exit 1
                    }
                    vcpu = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--freeze") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --freeze requires a session ID" RESET > "/dev/stderr"
                        exit 1
                    }
                    freeze_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--unfreeze") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --unfreeze requires a session ID" RESET > "/dev/stderr"
                        exit 1
                    }
                    unfreeze_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--boost") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --boost requires a session ID" RESET > "/dev/stderr"
                        exit 1
                    }
                    boost_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--unboost") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --unboost requires a session ID" RESET > "/dev/stderr"
                        exit 1
                    }
                    unboost_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "-f" && i + 1 < ARGC) {
                    if (input_files != "") input_files = input_files ","
                    input_files = input_files ARGV[i + 1]
                    i += 2
                } else if ((ARGV[i] == "--account" || ARGV[i] == "-p" || ARGV[i] == "-k") && i + 1 < ARGC) {
                    i += 2
                } else {
                    if (substr(ARGV[i], 1, 1) == "-") {
                        print "Unknown option: " ARGV[i] > "/dev/stderr"
                        show_help()
                        exit 1
                    }
                    i++
                }
            }

            if (freeze_id != "") {
                session_freeze(freeze_id)
            } else if (unfreeze_id != "") {
                session_unfreeze(unfreeze_id)
            } else if (boost_id != "") {
                session_boost(boost_id, (vcpu != "" ? vcpu : 2))
            } else if (unboost_id != "") {
                session_unboost(unboost_id)
            } else {
                session_create(shell, network, vcpu, input_files, multiplexer)
            }
        }
        exit 0
    }

    if (ARGV[1] == "paas") {
        exit cmd_paas()
    }

    if (ARGV[1] == "key") {
        do_buy_credit = 0; do_rotate = 0; otp_given = 0; otp = ""
        for (i = 2; i < ARGC; i++) {
            if (ARGV[i] == "--buy-credit") do_buy_credit = 1
            else if (ARGV[i] == "--rotate") do_rotate = 1
            else if (ARGV[i] == "--otp" && i + 1 < ARGC) { otp_given = 1; otp = ARGV[++i] }
        }
        if (do_rotate) cmd_key_rotate(otp_given, otp)
        else cmd_key(do_buy_credit)
        exit 0
    }

    if (ARGV[1] == "languages") {
        json_output = 0
        if (ARGC >= 3 && ARGV[2] == "--json") {
            json_output = 1
        }
        languages_list(json_output)
        exit 0
    }

    if (ARGV[1] == "snapshot") {
        snap_action = ""
        snap_id = ""
        snap_type = ""
        snap_name = ""
        snap_ports = ""
        snap_shell = ""
        for (i = 2; i < ARGC; i++) {
            if (ARGV[i] == "--list" || ARGV[i] == "-l") {
                snap_action = "list"
            } else if (ARGV[i] == "--info" && i + 1 < ARGC) {
                snap_action = "info"; snap_id = ARGV[++i]
            } else if (ARGV[i] == "--delete" && i + 1 < ARGC) {
                snap_action = "delete"; snap_id = ARGV[++i]
            } else if (ARGV[i] == "--lock" && i + 1 < ARGC) {
                snap_action = "lock"; snap_id = ARGV[++i]
            } else if (ARGV[i] == "--unlock" && i + 1 < ARGC) {
                snap_action = "unlock"; snap_id = ARGV[++i]
            } else if (ARGV[i] == "--restore" && i + 1 < ARGC) {
                snap_action = "restore"; snap_id = ARGV[++i]
            } else if (ARGV[i] == "--clone" && i + 1 < ARGC) {
                snap_action = "clone"; snap_id = ARGV[++i]
            } else if ((ARGV[i] == "--type" || ARGV[i] == "--clone-type") && i + 1 < ARGC) {
                snap_type = ARGV[++i]
            } else if (ARGV[i] == "--name" && i + 1 < ARGC) {
                snap_name = ARGV[++i]
            } else if (ARGV[i] == "--ports" && i + 1 < ARGC) {
                snap_ports = ARGV[++i]
            } else if (ARGV[i] == "--shell" && i + 1 < ARGC) {
                snap_shell = ARGV[++i]
            }
        }
        if (snap_action == "list") {
            snapshot_list()
        } else if (snap_action == "info") {
            snapshot_info(snap_id)
        } else if (snap_action == "delete") {
            snapshot_delete(snap_id)
        } else if (snap_action == "lock") {
            snapshot_lock(snap_id)
        } else if (snap_action == "unlock") {
            snapshot_unlock(snap_id)
        } else if (snap_action == "restore") {
            snapshot_restore(snap_id)
        } else if (snap_action == "clone") {
            snapshot_clone(snap_id, snap_type, snap_name, snap_ports, snap_shell)
        } else {
            print "Usage: awk -f un.awk snapshot --list|--info ID|--delete ID|--lock ID|--unlock ID|--restore ID|--clone ID [--type session|service] [--name NAME] [--ports PORTS] [--shell SHELL]" > "/dev/stderr"
            exit 1
        }
        exit 0
    }

    if (ARGV[1] == "image") {
        if (ARGC >= 3 && (ARGV[2] == "--list" || ARGV[2] == "-l")) {
            image_list((ARGC >= 4 && ARGV[3] !~ /^-/) ? ARGV[3] : "")
        } else if (ARGC >= 3 && (ARGV[2] == "--owned" || ARGV[2] == "--shared" || ARGV[2] == "--public")) {
            image_list(substr(ARGV[2], 3))
        } else if (ARGC >= 5 && ARGV[2] == "--grant") {
            image_grant_access(ARGV[3], ARGV[4])
        } else if (ARGC >= 5 && ARGV[2] == "--revoke") {
            image_revoke_access(ARGV[3], ARGV[4])
        } else if (ARGC >= 4 && ARGV[2] == "--trusted") {
            image_print_trusted(ARGV[3])
        } else if (ARGC >= 5 && ARGV[2] == "--transfer") {
            image_transfer(ARGV[3], ARGV[4])
        } else if (ARGC >= 4 && ARGV[2] == "--info") {
            image_info(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--delete") {
            image_delete(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--lock") {
            image_lock(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--unlock") {
            image_unlock(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--publish") {
            # Parse --source-type and --name options
            img_source_id = ARGV[3]
            img_source_type = ""
            img_name = ""
            img_desc = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--source-type" && i + 1 < ARGC) {
                    img_source_type = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--name" && i + 1 < ARGC) {
                    img_name = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--description" && i + 1 < ARGC) {
                    img_desc = ARGV[i + 1]
                    i += 2
                } else {
                    i++
                }
            }
            if (img_source_type == "") {
                print RED "Error: --publish requires --source-type (service or snapshot)" RESET > "/dev/stderr"
                exit 1
            }
            image_publish(img_source_id, img_source_type, img_name, img_desc)
        } else if (ARGC >= 5 && ARGV[2] == "--visibility") {
            image_visibility(ARGV[3], ARGV[4])
        } else if (ARGC >= 4 && ARGV[2] == "--spawn") {
            # Parse --name and --ports options
            img_id = ARGV[3]
            img_name = ""
            img_ports = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--name" && i + 1 < ARGC) {
                    img_name = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--ports" && i + 1 < ARGC) {
                    img_ports = ARGV[i + 1]
                    i += 2
                } else {
                    i++
                }
            }
            image_spawn(img_id, img_name, img_ports)
        } else if (ARGC >= 4 && ARGV[2] == "--clone") {
            # Parse --name option
            img_id = ARGV[3]
            img_name = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--name" && i + 1 < ARGC) {
                    img_name = ARGV[i + 1]
                    i += 2
                } else {
                    i++
                }
            }
            image_clone(img_id, img_name)
        } else {
            print "Usage: awk -f un.awk image --list|--owned|--shared|--public|--info ID|--delete ID|--lock ID|--unlock ID"
            print "       awk -f un.awk image --grant ID KEY|--revoke ID KEY|--trusted ID|--transfer ID KEY"
            print "       awk -f un.awk image --publish ID --source-type TYPE [--name NAME] [--description TEXT]"
            print "       awk -f un.awk image --visibility ID MODE"
            print "       awk -f un.awk image --spawn ID [--name NAME] [--ports PORTS]"
            print "       awk -f un.awk image --clone ID [--name NAME]"
        }
        exit 0
    }

    if (ARGV[1] == "service") {
        # Check --fork / --cron* / --no-start / --max-unattended before any other dispatch (including --name)
        _has_fork = 0
        _has_cron_op = 0
        _has_no_start = 0
        _has_max_unatt = 0
        _excl_count = 0
        _fi = 2
        while (_fi < ARGC) {
            if (ARGV[_fi] == "--fork") { _has_fork = 1; _excl_count++; _fi += 2 }
            else if (ARGV[_fi] == "--cron") { _has_cron_op = 1; _excl_count++; _fi += 2 }
            else if (ARGV[_fi] == "--cron-set") { _has_cron_op = 1; _excl_count++; _fi += 4 }
            else if (ARGV[_fi] == "--cron-sync") { _has_cron_op = 1; _excl_count++; _fi += 2 }
            else if (ARGV[_fi] == "--cron-clear") { _has_cron_op = 1; _excl_count++; _fi += 2 }
            else if (ARGV[_fi] == "--no-start") { _has_no_start = 1; _fi++ }
            else if (ARGV[_fi] == "--max-unattended") { _has_max_unatt = 1; _fi += 2 }
            else { _fi++ }
        }
        if (_excl_count > 1) {
            print RED "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified" RESET > "/dev/stderr"
            exit 2
        }
        if (_has_no_start && !_has_fork) {
            print RED "Error: --no-start applies to --fork" RESET > "/dev/stderr"
            exit 2
        }
        if (_has_max_unatt && !_has_cron_op) {
            print RED "Error: --max-unattended applies only to --cron-set or --cron-sync" RESET > "/dev/stderr"
            exit 2
        }
        if (_has_cron_op) {
            cron_mode = ""
            cron_id = ""
            cron_sched = ""
            cron_cmd = ""
            cron_max_unatt = ""
            cron_max_set = 0
            cron_json = 0
            i = 2
            while (i < ARGC) {
                if (ARGV[i] == "--cron") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --cron requires a service ID" RESET > "/dev/stderr"
                        exit 2
                    }
                    cron_mode = "get"
                    cron_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--cron-set") {
                    if (i + 3 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --cron-set requires <service_id> <schedule> <command>" RESET > "/dev/stderr"
                        exit 2
                    }
                    cron_mode = "set"
                    cron_id = ARGV[i + 1]
                    cron_sched = ARGV[i + 2]
                    cron_cmd = ARGV[i + 3]
                    i += 4
                } else if (ARGV[i] == "--cron-sync") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --cron-sync requires a service ID" RESET > "/dev/stderr"
                        exit 2
                    }
                    cron_mode = "sync"
                    cron_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--cron-clear") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --cron-clear requires a service ID" RESET > "/dev/stderr"
                        exit 2
                    }
                    cron_mode = "clear"
                    cron_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--max-unattended") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "") {
                        print RED "Error: --max-unattended requires an integer 1-100" RESET > "/dev/stderr"
                        exit 2
                    }
                    cron_max_unatt = valid_max_unattended(ARGV[i + 1]) ""
                    cron_max_set = 1
                    i += 2
                } else if (ARGV[i] == "--json") {
                    cron_json = 1
                    i++
                } else {
                    i++
                }
            }
            if (cron_max_set && cron_mode != "set" && cron_mode != "sync") {
                print RED "Error: --max-unattended applies only to --cron-set or --cron-sync" RESET > "/dev/stderr"
                exit 2
            }
            if (cron_mode == "get") service_cron_get(cron_id, cron_json)
            else if (cron_mode == "set") service_cron_set(cron_id, cron_sched, cron_cmd, cron_max_unatt, cron_json)
            else if (cron_mode == "sync") service_cron_sync(cron_id, cron_max_unatt, cron_json)
            else if (cron_mode == "clear") service_cron_clear(cron_id, cron_json)
            exit 0
        }
        if (_has_fork) {
            fork_id = ""
            fork_name = ""
            fork_ports = ""
            fork_ports_set = 0
            fork_vcpu = ""
            fork_network = ""
            fork_start = ""
            fork_json = 0
            i = 2
            while (i < ARGC) {
                if (ARGV[i] == "--fork") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: --fork requires a service ID" RESET > "/dev/stderr"
                        exit 2
                    }
                    fork_id = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--name") {
                    if (i + 1 >= ARGC) {
                        print RED "Error: --name requires a value" RESET > "/dev/stderr"
                        exit 2
                    }
                    fork_name = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--ports") {
                    if (i + 1 >= ARGC) {
                        print RED "Error: --ports requires a value" RESET > "/dev/stderr"
                        exit 2
                    }
                    fork_ports = ARGV[i + 1]
                    fork_ports_set = 1
                    i += 2
                } else if (ARGV[i] == "-v" || ARGV[i] == "--vcpu") {
                    if (i + 1 >= ARGC) {
                        print RED "Error: " ARGV[i] " requires an integer 1-8" RESET > "/dev/stderr"
                        exit 2
                    }
                    fork_vcpu = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "-n" || ARGV[i] == "--network") {
                    if (i + 1 >= ARGC) {
                        print RED "Error: " ARGV[i] " requires a network mode" RESET > "/dev/stderr"
                        exit 2
                    }
                    fork_network = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--no-start") {
                    fork_start = "false"
                    i++
                } else if (ARGV[i] == "--json") {
                    fork_json = 1
                    i++
                } else {
                    i++
                }
            }
            if (fork_ports_set && fork_ports == "") {
                print RED "Error: invalid ports '' (expected comma-separated integers 1-65535)" RESET > "/dev/stderr"
                exit 2
            }
            service_fork(fork_id, fork_name, fork_ports, fork_vcpu, fork_network, fork_start, fork_json)
            exit 0
        }
        if (ARGC >= 3 && ARGV[2] == "--list") {
            service_list()
        } else if (ARGC >= 4 && ARGV[2] == "--info") {
            service_get(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--destroy") {
            service_destroy(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--freeze") {
            service_freeze(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--unfreeze") {
            service_unfreeze(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--lock") {
            service_lock(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--unlock") {
            service_unlock(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--redeploy") {
            redeploy_id = ARGV[3]
            redeploy_bootstrap = ""
            redeploy_bootstrap_file = ""
            redeploy_input_files = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--bootstrap" && i + 1 < ARGC) {
                    redeploy_bootstrap = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--bootstrap-file" && i + 1 < ARGC) {
                    redeploy_bootstrap_file = ARGV[i + 1]
                    i += 2
                } else if ((ARGV[i] == "-f" || ARGV[i] == "--file") && i + 1 < ARGC) {
                    if (redeploy_input_files != "") redeploy_input_files = redeploy_input_files ","
                    redeploy_input_files = redeploy_input_files ARGV[i + 1]
                    i += 2
                } else {
                    i++
                }
            }
            service_redeploy(redeploy_id, redeploy_bootstrap, redeploy_bootstrap_file, redeploy_input_files)
        } else if (ARGC >= 3 && ARGV[2] == "--logs") {
            if (ARGC < 4 || ARGV[3] == "") {
                print RED "Error: --logs requires a service ID" RESET > "/dev/stderr"
                exit 1
            }
            logs_id = ARGV[3]
            logs_lines = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--all") {
                    logs_lines = ""
                    i++
                } else if (ARGV[i] == "--lines" && i + 1 < ARGC) {
                    if (ARGV[i + 1] !~ /^[0-9]+$/) {
                        print RED "Error: --lines requires a positive integer" RESET > "/dev/stderr"
                        exit 1
                    }
                    logs_lines = ARGV[i + 1]
                    i += 2
                } else {
                    i++
                }
            }
            service_logs(logs_id, logs_lines)
        } else if (ARGC >= 3 && ARGV[2] == "--tail") {
            if (ARGC < 4 || ARGV[3] == "") {
                print RED "Error: --tail requires a service ID" RESET > "/dev/stderr"
                exit 1
            }
            service_tail(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "--resize") {
            # Parse -v/--vcpu for vcpu
            resize_id = ARGV[3]
            resize_vcpu = ""
            i = 4
            while (i < ARGC) {
                if ((ARGV[i] == "-v" || ARGV[i] == "--vcpu") && i + 1 < ARGC) {
                    resize_vcpu = ARGV[i + 1]
                    i += 2
                } else {
                    i++
                }
            }
            if (resize_vcpu == "") {
                print RED "Error: --vcpu (-v) is required with --resize" RESET > "/dev/stderr"
                exit 1
            }
            service_resize(resize_id, resize_vcpu)
        } else if (ARGC >= 3 && ARGV[2] == "--set-unfreeze-on-demand") {
            if (ARGC < 4 || ARGV[3] == "") {
                print RED "Error: --set-unfreeze-on-demand requires service ID and true|false" RESET > "/dev/stderr"
                exit 1
            }
            set_uod_id = ARGV[3]
            set_uod_enabled = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--enabled") {
                    if (i + 1 >= ARGC || ARGV[i + 1] == "") {
                        print RED "Error: --enabled requires true|false" RESET > "/dev/stderr"
                        exit 1
                    }
                    set_uod_enabled = ARGV[i + 1]
                    i += 2
                } else if (set_uod_enabled == "") {
                    set_uod_enabled = ARGV[i]
                    i++
                } else {
                    i++
                }
            }
            if (set_uod_enabled == "") {
                print RED "Error: --set-unfreeze-on-demand requires true/false or 1/0" RESET > "/dev/stderr"
                exit 1
            }
            set_uod_lower = tolower(set_uod_enabled)
            if (set_uod_lower == "true" || set_uod_lower == "1") {
                set_uod_bool = 1
            } else if (set_uod_lower == "false" || set_uod_lower == "0") {
                set_uod_bool = 0
            } else {
                print RED "Error: --set-unfreeze-on-demand requires true/false or 1/0, got: " set_uod_enabled RESET > "/dev/stderr"
                exit 1
            }
            set_unfreeze_on_demand(set_uod_id, set_uod_bool)
        } else if (ARGC >= 3 && (ARGV[2] == "--show-freeze-page" || ARGV[2] == "--no-show-freeze-page" || ARGV[2] == "--auto-unfreeze" || ARGV[2] == "--no-auto-unfreeze")) {
            if (ARGC < 4 || ARGV[3] == "") {
                print RED "Error: " ARGV[2] " requires a service ID" RESET > "/dev/stderr"
                exit 1
            }
            if (ARGV[2] == "--show-freeze-page") {
                set_show_freeze_page(ARGV[3], 1)
            } else if (ARGV[2] == "--no-show-freeze-page") {
                set_show_freeze_page(ARGV[3], 0)
            } else if (ARGV[2] == "--auto-unfreeze") {
                set_unfreeze_on_demand(ARGV[3], 1)
            } else {
                set_unfreeze_on_demand(ARGV[3], 0)
            }
        } else if (ARGC >= 3 && (ARGV[2] == "--add-domain" || ARGV[2] == "--remove-domain" || ARGV[2] == "--set-domains" || ARGV[2] == "--domains")) {
            dom_flag = ""
            dom_mode = ""
            dom_id = ""
            dom_csv = ""
            has_domains = 0
            i = 2
            while (i < ARGC) {
                if (ARGV[i] == "--add-domain" || ARGV[i] == "--remove-domain" || ARGV[i] == "--set-domains") {
                    dom_flag = ARGV[i]
                    if (i + 1 >= ARGC || ARGV[i + 1] == "" || substr(ARGV[i + 1], 1, 1) == "-") {
                        print RED "Error: " dom_flag " requires a service ID" RESET > "/dev/stderr"
                        exit 1
                    }
                    dom_id = ARGV[i + 1]
                    if (dom_flag == "--add-domain") dom_mode = "add"
                    else if (dom_flag == "--remove-domain") dom_mode = "remove"
                    else dom_mode = "set"
                    i += 2
                } else if (ARGV[i] == "--domains") {
                    if (i + 1 >= ARGC) {
                        print RED "Error: --domains requires a value" RESET > "/dev/stderr"
                        exit 1
                    }
                    dom_csv = ARGV[i + 1]
                    has_domains = 1
                    i += 2
                } else {
                    i++
                }
            }
            if (dom_flag == "") {
                print RED "Error: --domains requires --add-domain, --remove-domain, --set-domains, or --name" RESET > "/dev/stderr"
                exit 1
            }
            if (!has_domains) {
                print RED "Error: --domains required with " dom_flag RESET > "/dev/stderr"
                exit 1
            }
            service_domains_update(dom_id, dom_mode, dom_csv)
        } else if (ARGC >= 3 && ARGV[2] == "--execute") {
            if (ARGC < 5 || ARGV[3] == "" || ARGV[4] == "") {
                print RED "Error: --execute requires service ID and command" RESET > "/dev/stderr"
                exit 1
            }
            service_execute(ARGV[3], ARGV[4])
        } else if (ARGC >= 4 && ARGV[2] == "--dump-bootstrap") {
            dump_file = ""
            if (ARGC >= 6 && ARGV[4] == "--dump-file") {
                dump_file = ARGV[5]
            }
            service_dump_bootstrap(ARGV[3], dump_file)
        } else if (ARGC >= 4 && ARGV[2] == "--snapshot") {
            # Parse snapshot options
            snapshot_name = ""
            hot = ""
            i = 4
            while (i < ARGC) {
                if (ARGV[i] == "--snapshot-name" && i + 1 < ARGC) {
                    snapshot_name = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--hot") {
                    hot = "true"
                    i++
                } else {
                    i++
                }
            }
            service_snapshot(ARGV[3], snapshot_name, hot)
        } else if (ARGC >= 4 && ARGV[2] == "--restore") {
            # --restore takes snapshot ID directly
            service_restore(ARGV[3])
        } else if (ARGC >= 4 && ARGV[2] == "env") {
            # Service vault commands: service env <action> <id> [options]
            env_action = ARGV[3]
            if (ARGC < 5) {
                print RED "Error: service env requires action and service ID" RESET > "/dev/stderr"
                print "Usage: awk -f un.awk service env <status|set|export|delete> <service_id> [options]" > "/dev/stderr"
                exit 1
            }
            env_service_id = ARGV[4]

            if (env_action == "status") {
                service_env_status(env_service_id)
            } else if (env_action == "set") {
                # Parse -e and --env-file options
                env_vars = ""
                env_file = ""
                i = 5
                while (i < ARGC) {
                    if ((ARGV[i] == "-e" || ARGV[i] == "--env") && i + 1 < ARGC) {
                        if (env_vars != "") env_vars = env_vars ","
                        env_vars = env_vars ARGV[i + 1]
                        i += 2
                    } else if (ARGV[i] == "--env-file" && i + 1 < ARGC) {
                        env_file = ARGV[i + 1]
                        i += 2
                    } else {
                        i++
                    }
                }
                env_content = build_env_content(env_vars, env_file)
                if (env_content == "") {
                    print RED "Error: No environment variables to set. Use -e KEY=VALUE or --env-file FILE" RESET > "/dev/stderr"
                    exit 1
                }
                service_env_set(env_service_id, env_content)
            } else if (env_action == "export") {
                service_env_export(env_service_id)
            } else if (env_action == "delete") {
                service_env_delete(env_service_id)
            } else {
                print RED "Unknown env action: " env_action RESET > "/dev/stderr"
                print "Usage: awk -f un.awk service env <status|set|export|delete> <service_id>" > "/dev/stderr"
                exit 1
            }
        } else if (ARGV[2] == "--create" || ARGV[2] == "--name") {
            # Parse service creation arguments (--create is optional before --name)
            name = ""
            ports = ""
            domains = ""
            service_type = ""
            bootstrap = ""
            bootstrap_file = ""
            input_files = ""
            env_vars = ""
            env_file = ""
            unfreeze_on_demand = ""
            svc_vcpu = ""
            svc_network = ""

            i = (ARGV[2] == "--create") ? 3 : 2
            while (i < ARGC) {
                if (ARGV[i] == "--name" && i + 1 < ARGC) {
                    name = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--ports" && i + 1 < ARGC) {
                    ports = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--domains" && i + 1 < ARGC) {
                    domains = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--type" && i + 1 < ARGC) {
                    service_type = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--bootstrap" && i + 1 < ARGC) {
                    bootstrap = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--bootstrap-file" && i + 1 < ARGC) {
                    bootstrap_file = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "-f" && i + 1 < ARGC) {
                    if (input_files != "") input_files = input_files ","
                    input_files = input_files ARGV[i + 1]
                    i += 2
                } else if ((ARGV[i] == "-e" || ARGV[i] == "--env") && i + 1 < ARGC) {
                    if (env_vars != "") env_vars = env_vars ","
                    env_vars = env_vars ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--env-file" && i + 1 < ARGC) {
                    env_file = ARGV[i + 1]
                    i += 2
                } else if ((ARGV[i] == "-v" || ARGV[i] == "--vcpu") && i + 1 < ARGC) {
                    svc_vcpu = ARGV[i + 1]
                    i += 2
                } else if ((ARGV[i] == "-n" || ARGV[i] == "--network") && i + 1 < ARGC) {
                    svc_network = ARGV[i + 1]
                    i += 2
                } else if (ARGV[i] == "--unfreeze-on-demand") {
                    unfreeze_on_demand = 1
                    i++
                } else {
                    i++
                }
            }

            if (name == "") {
                print RED "Error: --name is required for service creation" RESET > "/dev/stderr"
                exit 1
            }

            service_create(name, ports, domains, service_type, bootstrap, bootstrap_file, input_files, unfreeze_on_demand, svc_vcpu, svc_network)

            # Auto-set vault if env vars were provided
            env_content = build_env_content(env_vars, env_file)
            if (env_content != "") {
                # Extract service ID from response (stored in LAST_SERVICE_ID global)
                if (LAST_SERVICE_ID != "") {
                    print YELLOW "Setting vault for service..." RESET
                    service_env_set(LAST_SERVICE_ID, env_content)
                }
            }
        } else {
            print "Usage: awk -f un.awk service --list|--create|--destroy ID|--logs ID|--tail ID|--execute ID CMD|--show-freeze-page ID|--no-show-freeze-page ID|--auto-unfreeze ID|--no-auto-unfreeze ID|--set-unfreeze-on-demand ID true|false|--fork ID [--name NAME] [--ports P] [-v N] [-n MODE] [--no-start] [--json]|--cron ID [--json]|--cron-set ID SCHEDULE COMMAND [--max-unattended N] [--json]|--cron-sync ID [--max-unattended N] [--json]|--cron-clear ID [--json]"
        }
        exit 0
    }

    # Execute flags: -a/--artifacts, -o/--output DIR (-o implies -a). Global
    # -p/-k/--account were consumed above; drop them and keep positionals.
    _np = 0
    for (_xi = 1; _xi < ARGC; _xi++) {
        if (ARGV[_xi] == "-a" || ARGV[_xi] == "--artifacts") {
            RETURN_ARTIFACTS = 1
        } else if (ARGV[_xi] == "-o" || ARGV[_xi] == "--output") {
            if (_xi + 1 >= ARGC || ARGV[_xi + 1] == "") {
                print RED "Error: " ARGV[_xi] " requires a directory" RESET > "/dev/stderr"
                exit 1
            }
            ARTIFACTS_DIR = ARGV[++_xi]
            RETURN_ARTIFACTS = 1
        } else if ((ARGV[_xi] == "-e" || ARGV[_xi] == "--env" || ARGV[_xi] == "-f" || ARGV[_xi] == "--file" || \
                    ARGV[_xi] == "-F" || ARGV[_xi] == "--file-path" || ARGV[_xi] == "-n" || ARGV[_xi] == "--network" || \
                    ARGV[_xi] == "-v" || ARGV[_xi] == "--vcpu")) {
            if (_xi + 1 >= ARGC || ARGV[_xi + 1] == "") {
                print RED "Error: " ARGV[_xi] " requires a value" RESET > "/dev/stderr"
                exit 1
            }
            _opt = ARGV[_xi]; _val = ARGV[++_xi]
            if (_opt == "-e" || _opt == "--env") {
                _eq = index(_val, "=")
                if (_eq <= 1) {
                    print RED "Error: Invalid env format '" _val "' (expected KEY=VAL)" RESET > "/dev/stderr"
                    exit 2
                }
                EXEC_ENV_N++
                EXEC_ENV_K[EXEC_ENV_N] = substr(_val, 1, _eq - 1)
                EXEC_ENV_V[EXEC_ENV_N] = substr(_val, _eq + 1)
            } else if (_opt == "-f" || _opt == "--file" || _opt == "-F" || _opt == "--file-path") {
                EXEC_FILE_N++
                EXEC_FILE[EXEC_FILE_N] = _val
                EXEC_FILE_KEEP[EXEC_FILE_N] = (_opt == "-F" || _opt == "--file-path")
            } else if (_opt == "-n" || _opt == "--network") {
                EXEC_NETWORK = _val
            } else {
                EXEC_VCPU = _val
            }
        } else if ((ARGV[_xi] == "-p" || ARGV[_xi] == "-k" || ARGV[_xi] == "--account") && _xi + 1 < ARGC) {
            _xi++
        } else {
            _pos[++_np] = ARGV[_xi]
        }
    }

    # Inline code: -s LANGUAGE CODE
    if (_pos[1] == "-s") {
        if (_np < 3) {
            print RED "Error: -s requires language and code" RESET > "/dev/stderr"
            exit 1
        }
        execute_code(_pos[2], _pos[3])
        exit 0
    }

    if (_np < 1) {
        show_help()
        exit 1
    }

    # Default: execute file
    execute(_pos[1])
}
