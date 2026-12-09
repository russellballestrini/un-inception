#!/bin/bash
# Reject code that puts an API secret on a process command line (ps, /proc
# and audit logs all see argv) or parks a response that may carry one in a
# fixed /tmp path. Every client signs in-process or through pipes; see the
# "No secret on any command line" rule in clients/CLI_SPEC.md.
set -u
cd "$(dirname "$0")/.."

# pattern<TAB>why
RULES='dgst[^|]*-hmac	openssl -hmac takes the key as an argument
hexkey:	openssl -macopt hexkey: takes the key as an argument
--arg[[:space:]]+sk[[:space:]]	jq --arg puts the value in argv; use env.NAME
-e[[:space:]]+UNSANDBOX_SECRET_KEY=	-e KEY=VALUE puts the secret in argv
/tmp/unsandbox_curl_response	fixed /tmp response file can hold a rotated secret
/tmp/unsandbox_resp\.json	fixed /tmp response file can hold a rotated secret; use mktemp
/tmp/un_(clj|lisp|scm|nim|request)_	predictable /tmp temp path (symlink/race, secret leak); use mktemp
Authorization: Bearer[^"]*\$\{?UNSANDBOX_(API|SECRET)_KEY	secret key in a curl -H argv header; sign with the public key or pass headers via -K - / stdin'

FILES=$(ls un.* Un.* clients/c/src/* clients/*/sync/src/* clients/*/async/src/* scripts/*.sh scripts/science/*.sh test/*.sh Makefile .gitlab-ci.yml .unforge/workflows/*.yml 2>/dev/null | grep -v '^scripts/lint-secret-argv.sh$')

fail=0
while IFS=$'\t' read -r pat why; do
    hits=$(grep -nE -- "$pat" $FILES 2>/dev/null)
    if [ -n "$hits" ]; then
        echo "FAIL: $why"
        echo "$hits" | sed 's/^/    /' | cut -c1-200
        fail=1
    fi
done <<< "$RULES"

# X-Sudo-OTP / X-Sudo-Challenge carry a live sudo one-time password and its
# challenge id: they must reach curl via -K - / a private 0600 config, never
# via -H/--header on argv. Strict for every file: no grandfathered baseline.
SUDO_PAT="(-H|--header)[[:space:]=]+[\\\\]?[\"']?X-Sudo-(OTP|Challenge)"
sudo_hits=$(grep -nE -- "$SUDO_PAT" $FILES 2>/dev/null)
if [ -n "$sudo_hits" ]; then
    echo "FAIL: X-Sudo-OTP / X-Sudo-Challenge passed as a -H/--header argv value; feed headers via -K - / stdin"
    echo "$sudo_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Authorization: Bearer / X-Signature must never ride curl's argv either:
# the bearer identifies the account and a fresh signature is a replayable
# credential for its timestamp window. Strict for every script, CI file,
# Makefile and SDK: zero allowlisted files. Wrapper SDKs (un.forth, un.pro,
# ...) pass --un-auth to their curl wrapper, which writes these headers into
# a private -K config / stdin before curl ever runs.
AUTH_PAT="(-H|--header)[[:space:]=,]+[\\\\]?[\"']?(Authorization:[[:space:]]*Bearer|X-Signature:)"
auth_hits=$(grep -nE -- "$AUTH_PAT" $FILES 2>/dev/null)
if [ -n "$auth_hits" ]; then
    echo "FAIL: Authorization: Bearer / X-Signature passed as a -H/--header argv value; feed headers via -K - / a private 0600 config"
    echo "$auth_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Request bodies (vault .env content, user source, JSON payloads) must not ride
# curl's or a child shell's argv either: pipe them in (--data-binary @-) or
# write them to a private umask 077 file (--data-binary @FILE). Strict for
# every scanned file, wrapper SDKs included.
BODY_PAT='(--data|--data-binary|-d)[[:space:]]+\\?["'"'"']{0,2}\$\{?(ENV_CONTENT|BODY|JSON|DBODY)([^A-Za-z0-9_]|$)'
body_hits=$(grep -nE -- "$BODY_PAT" $FILES 2>/dev/null)
if [ -n "$body_hits" ]; then
    echo "FAIL: request body (\$ENV_CONTENT / \$BODY / \$JSON / \$DBODY) passed as a -d/--data/--data-binary argv value; use --data-binary @- or a private 0600 file"
    echo "$body_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Native SDKs that spawn curl from an argv list (Zig, ...) must not append
# auth / sudo header values to that list either; they belong in a private
# 0600 -K config.
ARGV_HDR_PAT='argv\.append.*(Authorization: Bearer|X-Signature:|X-Sudo-(OTP|Challenge))'
argv_hits=$(grep -nE -- "$ARGV_HDR_PAT" $FILES 2>/dev/null)
if [ -n "$argv_hits" ]; then
    echo "FAIL: auth / sudo header appended to a curl argv list; write it to a private 0600 -K config"
    echo "$argv_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Nim-style shell-quoted bodies (--data-binary {quoteShell($json)}) still put
# the whole request body on curl's argv; use --data-binary @BODYFILE.
QS_BODY_PAT='--data(-binary)?[[:space:]]+\{quoteShell'
qs_hits=$(grep -nE -- "$QS_BODY_PAT" $FILES 2>/dev/null)
if [ -n "$qs_hits" ]; then
    echo "FAIL: request body passed via --data/--data-binary {quoteShell(...)} on argv; use --data-binary @BODYFILE (private 0600 file)"
    echo "$qs_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# The API publishes images with POST /images; /images/publish does not exist.
pub_hits=$(grep -nE -- '/images/publish' $FILES 2>/dev/null)
if [ -n "$pub_hits" ]; then
    echo "FAIL: /images/publish is not an API endpoint; publish with POST /images"
    echo "$pub_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# POST /images/:id/grant and /revoke take the other account's public key as
# {"api_key": ...}; "trusted_api_key" is only a response / list field. A
# request payload keyed "trusted_api_key" is silently ignored by the API, so
# grant/revoke never take effect. Catch it as a quoted map/JSON key
# ("k": / 'k' => / \"k\":) or a builder/put call argument ("k", value).
# Reads stay legal: subscripts (["k"] / ['k']) never match the key pattern,
# and get/fetch/dig/extract_json_* lookups are filtered out below.
TAK_KEY_PAT="[\"'\`]trusted_api_key\\\\?[\"'\`][[:space:]]*(:|=>)"
TAK_ARG_PAT="[\"']trusted_api_key\\\\?[\"'][[:space:]]*,"
TAK_READ_PAT="(get|fetch|dig|extract_json_[a-z_]*|json_top_text)\\([^)]*[\"']trusted_api_key"
tak_hits=$( { grep -nE -- "$TAK_KEY_PAT" $FILES 2>/dev/null
              grep -nE -- "$TAK_ARG_PAT" $FILES 2>/dev/null | grep -vE -- "$TAK_READ_PAT"; } | sort -u)
if [ -n "$tak_hits" ]; then
    echo "FAIL: \"trusted_api_key\" used as a request payload key; image grant/revoke send {\"api_key\": ...}"
    echo "$tak_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Dead routes: the API has no /services/:id/resize (resize is PATCH
# /services/:id with {"vcpu": N}) and no /jobs/:id/cancel or /jobs/:id/wait
# (cancel is DELETE /jobs/:id, wait polls GET /jobs/:id). Calling them only
# ever returns 404. Comment lines that document the missing route are fine.
DEAD_ROUTE_PAT="/services/[^\"'[:space:]]*/resize|/jobs/[^\"'[:space:]]*/(cancel|wait)"
COMMENT_LINE_PAT="^[^:]+:[0-9]+:[[:space:]]*(//|#|;|--|\\(\\*|\\*|%|\\\\|!|\\{-|')"
dead_hits=$(grep -nHE -- "$DEAD_ROUTE_PAT" $FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT")
if [ -n "$dead_hits" ]; then
    echo "FAIL: dead 404 route (/services/:id/resize, /jobs/:id/cancel, /jobs/:id/wait); use PATCH /services/:id, DELETE /jobs/:id, GET /jobs/:id"
    echo "$dead_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Retired request keys. Snapshot clone takes {"type": "session"|"service"}
# (never "clone_type"), and every create / fork / spawn body takes
# "network_mode" (never "network"). The API silently ignores the old keys, so
# a clone falls back to its default type and a fork / session quietly runs
# zerotrust. Catch either key as a quoted JSON / map key ("k": / \"k\": /
# 'k': / "k" => / "k" .=), an Erlang binary key (<<"k">>) or a builder / put
# call argument ("k", value). Legal uses stay legal: comment lines, Python
# argparse dest="clone_type", get/fetch/dig/extract_json_* response reads,
# caller kwarg reads ($opts{clone_type}, $opts['network'], args["network"])
# and the PHP CLI option table ('network' => 'zerotrust') never match.
# "network_mode" never matches because the closing quote must follow "network".
retired_key_hits() {
    local k="$1" extra="$2"
    local key_pat="\\\\?\"$k\\\\?\"[[:space:]]*(:|=>|\\.=)|'$k'[[:space:]]*:|<<\"$k\">>${extra}"
    local arg_pat="[\"']$k\\\\?[\"'][[:space:]]*,"
    local read_pat="(get|getattr|fetch|dig|extract_json_[a-z_]*|json_top_text)\\([^)]*[\"']$k|dest=[\"']$k"
    { grep -nHE -- "$key_pat" $FILES 2>/dev/null
      grep -nHE -- "$arg_pat" $FILES 2>/dev/null | grep -vE -- "$read_pat"; } \
        | grep -vE -- "$COMMENT_LINE_PAT" | sort -u
}

ct_hits=$(retired_key_hits clone_type "|'clone_type'[[:space:]]*=>")
if [ -n "$ct_hits" ]; then
    echo "FAIL: \"clone_type\" used as a request payload key; POST /snapshots/:id/clone takes {\"type\": \"session\"|\"service\"}"
    echo "$ct_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

net_hits=$(retired_key_hits network "")
if [ -n "$net_hits" ]; then
    echo "FAIL: \"network\" used as a request payload key; create / fork / spawn bodies take \"network_mode\""
    echo "$net_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

ret_art_hits=$(retired_key_hits return_artifacts "")
if [ -n "$ret_art_hits" ]; then
    echo "FAIL: \"return_artifacts\" used as a request payload key; POST /execute takes \"return_artifact\" (singular)"
    echo "$ret_art_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

tms_hits=$(retired_key_hits timeout_ms "")
if [ -n "$tms_hits" ]; then
    echo "FAIL: \"timeout_ms\" used as a request payload key; POST /services/:id/execute takes \"timeout\""
    echo "$tms_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Dead session routes (Wave 28 regression gates). Session commands run with
# POST /sessions/:id/execute, never POST /sessions/:id/shell (that path is only
# the ws:// / wss:// interactive shell, opened with a GET upgrade). Sessions
# have no PATCH route at all: boost / unboost are POST /sessions/:id/boost and
# /unboost. The route and its method often sit on different lines (path built
# into a variable first), so flag a route line whenever the method appears
# within a few lines of it. Comment lines and ws:// / wss:// URLs are exempt.
route_near_method() {
    local route_re="$1" method_re="$2" window="$3"
    awk -v R="$route_re" -v M="$method_re" -v W="$window" '
    function iscomment(s) { return s ~ /^[[:space:]]*(\/\/|#|;|--|\(\*|\*|%|\\|!|\{-|'"'"')/ }
    function scan(   i, j, s, t) {
        for (i = 1; i <= n; i++) {
            s = L[i]
            if (iscomment(s) || s !~ R || s ~ /wss?:\/\//) continue
            for (j = i - W; j <= i + W; j++) {
                if (j < 1 || j > n) continue
                t = L[j]
                if (iscomment(t)) continue
                if (t ~ M) { print fname ":" i ":" s; break }
            }
        }
    }
    FNR == 1 { if (n) scan(); split("", L); n = 0; fname = FILENAME }
    { L[FNR] = $0; n = FNR }
    END { if (n) scan() }' $FILES 2>/dev/null
}

shell_hits=$(route_near_method '/sessions/.{0,80}/shell' '(^|[^A-Za-z_])POST([^A-Za-z_]|$)|[Pp]ost[(]' 5)
if [ -n "$shell_hits" ]; then
    echo "FAIL: POST /sessions/:id/shell is not an API route; run session commands with POST /sessions/:id/execute"
    echo "$shell_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

spatch_hits=$(route_near_method '/sessions/' '(^|[^A-Za-z_])PATCH([^A-Za-z_]|$)|[Pp]atch[(]' 3)
if [ -n "$spatch_hits" ]; then
    echo "FAIL: PATCH /sessions/:id is not an API route; use POST /sessions/:id/boost or /unboost"
    echo "$spatch_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Dead snapshot-create route (Wave 30 regression gate). The API has no
# POST /snapshots: snapshots are taken with POST /sessions/:id/snapshot or
# POST /services/:id/snapshot (body {"hot": ..., "name": ...}, response "id").
# GET /snapshots (list) stays legal, so flag a bare "/snapshots" route string
# only when a POST method sits on or near the same line.
snap_hits=$(route_near_method "/snapshots[\\\\]?[\"'\`]" '(^|[^A-Za-z_])(POST|Post)([^A-Za-z_]|$)|[Pp]ost[(]|-post[[:space:]]' 3)
if [ -n "$snap_hits" ]; then
    echo "FAIL: POST /snapshots is not an API route; use POST /sessions/:id/snapshot or POST /services/:id/snapshot"
    echo "$snap_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# V temp paths must carry a CSPRNG nonce (crypto.rand bytes, hex encoded), never
# a guessable pid / clock value that another local user can pre-plant.
V_FILES=$(echo "$FILES" | grep -E '\.v$')
vtmp_hits=$([ -n "$V_FILES" ] && grep -nHE -- '\$\{os\.getpid\(\)\}|\$\{time\.now\(\)\.unix_nano\(\)\}' $V_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT")
if [ -n "$vtmp_hits" ]; then
    echo "FAIL: predictable V temp path (\${os.getpid()} / unix_nano); name it with rand.bytes(16) hex, mode 0o700, retry on EEXIST"
    echo "$vtmp_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Dead POST /execute payload keys: the API reads "input_files" and
# "return_artifact"; a request map keyed "files" or "artifacts" is silently
# ignored, so input files never arrive and artifacts never come back. CLI
# option tables ($opts['artifacts']) are not request payloads and never match.
EXEC_KEY_PAT="(^|[^A-Za-z0-9_])\\\$?(data|payload|body|params|request|req)\\[[\"'](files|artifacts)[\"']\\][[:space:]]*=[^=]|[\"']artifacts[\"'][[:space:]]*(:|=>)[[:space:]]*(true|True|TRUE|1|#t)"
xkey_hits=$(grep -nHE -- "$EXEC_KEY_PAT" $FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT")
if [ -n "$xkey_hits" ]; then
    echo "FAIL: dead /execute payload key (\"files\" / \"artifacts\"); send \"input_files\" and \"return_artifact\""
    echo "$xkey_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# execute_async / executeAsync / ExecuteAsync / execute-async must submit to
# POST /execute/async; POST /execute blocks until the job ends, so an "async"
# call that hits it is a blocking call in disguise. For every exact "/execute"
# route string, walk back (max 30 lines) to its enclosing definition: flag it
# when we meet an async-execute name (not session/service ...ExecuteAsync)
# before any other definition line.
async_hits=$(awk '
    # No single-quote comment form here: Ruby / PHP route lines open with one.
    function iscomment(s) { return s ~ /^[[:space:]]*(\/\/|#|;|--|\(\*|\*|%|\\|!|\{-)/ }
    function isdef(s) {
        return s ~ /^[[:space:]]*((pub(lic)?|private|protected|internal|static|export|async|override|inline)[[:space:]]+)*(def|defp|fn|func|function|sub|fun|proc|method)[[:space:]]+[A-Za-z_]/ \
            || s ~ /<-[[:space:]]*function/ || s ~ /^\(def/
    }
    FNR == 1 { split("", L) }
    {
        L[FNR] = $0
        if (iscomment($0)) next
        if ($0 !~ /\/execute([\\]?["`'"'"']|:)/) next
        for (j = FNR; j >= 1 && j >= FNR - 30; j--) {
            if (iscomment(L[j])) continue
            if (L[j] ~ /(^|[^A-Za-z0-9_-])(execute_async|executeAsync|ExecuteAsync|execute-async)/) { print FILENAME ":" FNR ":" $0; break }
            if (j < FNR && isdef(L[j])) break
        }
    }' $FILES 2>/dev/null)
if [ -n "$async_hits" ]; then
    echo "FAIL: execute_async / executeAsync posts to \"/execute\" (blocking); submit async jobs to POST /execute/async"
    echo "$async_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Lisp / Clojure SDKs must not build secret headers as "-H" (format/str ...)
# argv pairs: auth and sudo headers belong in a dedicated secret header list
# that only ever reaches curl through a private 0600 -K config.
LISP_HDR_PAT='"-H"[[:space:]]+\([^)]*(X-Sudo-(OTP|Challenge)|Authorization:[[:space:]]*Bearer|X-Signature:)'
lisp_hits=$(grep -nE -- "$LISP_HDR_PAT" $FILES 2>/dev/null)
if [ -n "$lisp_hits" ]; then
    echo "FAIL: secret header built as a \"-H\" (format/str ...) argv pair; use a dedicated secret header list fed via -K"
    echo "$lisp_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# ---------------------------------------------------------------------------
# Wave 31 regression gates. Each one is scoped to a single language's files so
# it cannot fire on another SDK, and skips comment lines.
# ---------------------------------------------------------------------------

# Erlang: crypto:mac/4 on a raw string list crashes (badarg) on any codepoint
# above 255, so key and message must go through unicode:characters_to_binary
# (directly or via a helper like utf8_bytes/1 backed by unicode:characters_to_binary).
ERL_FILES=$(echo "$FILES" | grep -E '\.erl$')
erl_hits=$([ -n "$ERL_FILES" ] && awk '
    function flush(   i, j, ok, has_ucb) {
        has_ucb = 0
        for (i = 1; i <= n; i++) {
            if (L[i] !~ /^[[:space:]]*%/ && L[i] ~ /unicode:characters_to_binary/) { has_ucb = 1; break }
        }
        for (i = 1; i <= n; i++) {
            if (L[i] ~ /^[[:space:]]*%/ || L[i] !~ /crypto:mac[(]/) continue
            ok = 0
            for (j = i - 4; j <= i + 3; j++) if (j >= 1 && j <= n && L[j] ~ /unicode:characters_to_binary/) ok = 1
            if (!ok && has_ucb && L[i] ~ /utf8_bytes[(].*utf8_bytes[(]/) ok = 1
            if (!ok) print F ":" i ":" L[i]
        }
        split("", L); n = 0
    }
    FNR == 1 && NR > 1 { flush() }
    { F = FILENAME; L[++n] = $0 }
    END { flush() }' $ERL_FILES 2>/dev/null | sort -u)
if [ -n "$erl_hits" ]; then
    echo "FAIL: Erlang crypto:mac on raw strings (badarg on non-Latin-1); wrap key and message in unicode:characters_to_binary"
    echo "$erl_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Tcl: ::sha2::hmac hashes each character's low byte, so a non-ASCII body signs
# differently than our server computes. hmac_sign must convert key / message
# with "encoding convertto utf-8" before hashing.
TCL_FILES=$(echo "$FILES" | grep -E '\.tcl$')
tcl_hits=$([ -n "$TCL_FILES" ] && awk '
    function report() { if (inproc && !ok) print FILENAME ":" start ":" head; inproc = 0 }
    FNR == 1 { inproc = 0 }
    !inproc && $0 ~ /^[[:space:]]*proc[[:space:]]+([:A-Za-z_]*::)?hmac_sign[[:space:]]/ {
        inproc = 1; ok = 0; start = FNR; head = $0; depth = 0
    }
    inproc {
        if ($0 !~ /^[[:space:]]*#/ && $0 ~ /encoding[[:space:]]+convertto[[:space:]]+utf-8/) ok = 1
        depth += gsub(/[{]/, "{") - gsub(/[}]/, "}")
        if (depth <= 0) report()
    }' $TCL_FILES 2>/dev/null | sort -u)
if [ -n "$tcl_hits" ]; then
    echo "FAIL: Tcl hmac_sign hashes unconverted strings; apply \"encoding convertto utf-8\" to key and message first"
    echo "$tcl_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Lua: "" is truthy, so a signature initialized to "" and guarded by a bare
# "if signature then" always sends empty X-Timestamp / X-Signature headers.
# Guard with: if signature ~= "" then
LUA_FILES=$(echo "$FILES" | grep -E '\.lua$')
lua_hits=$([ -n "$LUA_FILES" ] && awk '
    FNR == 1 { empty_at = 0 }
    $0 ~ /^[[:space:]]*--/ { next }
    $0 ~ /^[[:space:]]*local[[:space:]]+signature[[:space:]]*=[[:space:]]*(""|'"''"')[[:space:]]*(--.*)?$/ { empty_at = FNR; next }
    $0 ~ /^[[:space:]]*(local[[:space:]]+)?signature[[:space:]]*=/ { next }
    empty_at && FNR - empty_at <= 60 && $0 ~ /(^|[^A-Za-z0-9_.])if[[:space:]]+signature[[:space:]]+then/ {
        print FILENAME ":" FNR ":" $0; empty_at = 0
    }' $LUA_FILES 2>/dev/null | sort -u)
if [ -n "$lua_hits" ]; then
    echo "FAIL: Lua \"if signature then\" on an \"\"-initialized signature is always true; use: if signature ~= \"\" then"
    echo "$lua_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# R: our API reads "network_mode"; a payload$network key is silently ignored,
# so -n semitrusted never takes effect. (CLI arg tables like result$network
# are not request payloads and never match.)
R_FILES=$(echo "$FILES" | grep -E '\.[rR]$')
r_hits=$([ -n "$R_FILES" ] && grep -nHE -- '(^|[^A-Za-z0-9_.])payload\$network[[:space:]]*(<-|<<-|=[^=])' $R_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$r_hits" ]; then
    echo "FAIL: R payload\$network is not an API key; assign payload\$network_mode"
    echo "$r_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# ---------------------------------------------------------------------------
# Wave 32 regression gates (SDK sources under clients/ only, comment lines skipped).
# ---------------------------------------------------------------------------
CLIENT_FILES=$(echo "$FILES" | grep -E '^clients/')

# echo appends a newline, so "echo ... | jq -Rs" smuggles a trailing "\n" into
# our JSON string: base64 content, filenames and commands come out wrong and
# our API answers HTTP 400. Use: printf '%s' "$x" | jq -Rs .
echo_hits=$([ -n "$CLIENT_FILES" ] && grep -nHE -- 'echo[[:space:]].*\|[[:space:]]*jq[[:space:]]+-Rs' $CLIENT_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$echo_hits" ]; then
    echo "FAIL: \"echo ... | jq -Rs\" adds a trailing newline to our JSON string; use printf '%s' \"\$x\" | jq -Rs ."
    echo "$echo_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# POST /services/:id/env/export answers {"env": ...}; a bare
# jq -r '.content // empty' prints nothing. Check .env first. The jq filter may
# sit up to 3 lines after its /env/export route (COBOL / Fortran split strings).
envx_hits=$([ -n "$CLIENT_FILES" ] && awk '
    FNR == 1 { last = -100 }
    $0 ~ /\/env\/export/ { last = FNR }
    FNR - last <= 3 && $0 ~ /jq[[:space:]]+-r[[:space:]]+["\047]\.content[[:space:]]*\/\/[[:space:]]*empty["\047]/ {
        print FILENAME ":" FNR ":" $0
    }' $CLIENT_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$envx_hits" ]; then
    echo "FAIL: /env/export parsed with jq -r '.content // empty' (prints nothing); use '.env // .content // empty'"
    echo "$envx_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Objective-C: POST /images (publish) and other job endpoints answer HTTP 202;
# a "!= 200 && != 201" check turns every accepted job into an error.
OBJC_FILES=$(echo "$FILES" | grep -E '^clients/objective-c/.*\.m$')
objc_hits=$([ -n "$OBJC_FILES" ] && grep -nHE -- 'statusCode\]?[[:space:]]*!=[[:space:]]*200[[:space:]]*&&.*statusCode\]?[[:space:]]*!=[[:space:]]*201' $OBJC_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$objc_hits" ]; then
    echo "FAIL: Objective-C status check \"!= 200 && != 201\" rejects HTTP 202; accept every 2xx (< 200 || >= 300)"
    echo "$objc_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# ---------------------------------------------------------------------------
# Wave 33 regression gates (SDK sources under clients/ only, comment lines skipped).
# ---------------------------------------------------------------------------

# GET /services/:id/logs answers {"log": ...}; reading only .logs prints
# nothing. A jq '.logs' filter, or result.logs with no .log fallback on that
# line, within 4 lines after a /services/.../logs route is rejected.
logs_hits=$([ -n "$CLIENT_FILES" ] && awk '
    FNR == 1 { last = -100 }
    $0 ~ /\/services\/.*\/logs/ { last = FNR }
    FNR - last <= 4 && ($0 ~ /jq[[:space:]]+-r[[:space:]]+["\047]\.logs["\047]/ ||
        ($0 ~ /result\.logs([^A-Za-z0-9_]|$)/ && $0 !~ /\.log([^A-Za-z0-9_]|$)/)) {
        print FILENAME ":" FNR ":" $0
    }' $CLIENT_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$logs_hits" ]; then
    echo "FAIL: service logs read from .logs only; our API answers {\"log\": ...} (use .log // .logs)"
    echo "$logs_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# POST /services reads "custom_domains"; a "domains" payload key is silently
# ignored, so --domains never takes effect. No comment filter: Raku's
# %payload would match its "%" (Erlang comment) prefix.
dom_hits=$([ -n "$CLIENT_FILES" ] && grep -nHE -- '%payload<domains>[[:space:]]*=|payload\.as_h\["domains"\][[:space:]]*=[^=]|payload\["domains"\][[:space:]]*=[^=]' $CLIENT_FILES 2>/dev/null | sort -u)
if [ -n "$dom_hits" ]; then
    echo "FAIL: service payload sets \"domains\"; our API reads \"custom_domains\""
    echo "$dom_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Service execute may answer HTTP 202 {"job_id": ...}; --dump-bootstrap's
# "cat /tmp/bootstrap.sh" must poll that job (job_id, or a poll / wait /
# await / resolve / capture / execute_result helper within 20 lines), not
# read stdout straight off our first response.
boot_hits=$([ -n "$CLIENT_FILES" ] && awk '
    function flush(   i, j, ok) {
        for (i = 1; i <= n; i++) {
            if (L[i] !~ /cat \/tmp\/bootstrap\.sh/) continue
            ok = 0
            for (j = i; j <= i + 20 && j <= n; j++)
                if (L[j] ~ /job_id|[Pp]oll|[Ww]ait|[Aa]wait|[Rr]esolve|[Cc]apture|[Ee]xec(ute)?[_-]?[Rr]esult/) ok = 1
            if (!ok) print F ":" i ":" L[i]
        }
        split("", L); n = 0
    }
    FNR == 1 && NR > 1 { flush() }
    { F = FILENAME; L[++n] = $0 }
    END { flush() }' $CLIENT_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$boot_hits" ]; then
    echo "FAIL: --dump-bootstrap reads stdout without polling a 202 job_id; resolve the job first"
    echo "$boot_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# POST /snapshots/:id/clone answers {"service_id"} or {"session_id"}; reading
# only "id" returns nothing. Any "id" / <id> extraction within 6 lines after a
# clone route needs service_id or session_id within 6 lines of that route.
clone_hits=$([ -n "$CLIENT_FILES" ] && awk '
    function flush(   i, j, ok, ex) {
        for (i = 1; i <= n; i++) {
            if (L[i] !~ /\/snapshots\/.*\/clone/) continue
            ex = 0; ok = 0
            for (j = i - 6; j <= i + 6; j++) {
                if (j < 1 || j > n) continue
                if (L[j] ~ /service_id|session_id/) ok = 1
                if (j >= i && !ex && (L[j] ~ /\\?["\047]id\\?["\047]/ || L[j] ~ /<id>/)) ex = j
            }
            if (ex && !ok) print F ":" ex ":" L[ex]
        }
        split("", L); n = 0
    }
    FNR == 1 && NR > 1 { flush() }
    { F = FILENAME; L[++n] = $0 }
    END { flush() }' $CLIENT_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$clone_hits" ]; then
    echo "FAIL: snapshot clone reads only \"id\"; our API answers service_id / session_id"
    echo "$clone_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 34: service_logs / getServiceLogs / get_service_logs callers must read
# singular "log" (our API answers {"log": ...}), not only plural "logs".
svc_log_helper_hits=$([ -n "$CLIENT_FILES" ] && awk '
    function flush(   i, j, has_plural, has_singular) {
        for (i = 1; i <= n; i++) {
            if (L[i] !~ /(service_logs|getServiceLogs|get_service_logs)[[:space:]\(]/) continue
            has_plural = 0; has_singular = 0
            for (j = i + 1; j <= i + 6 && j <= n; j++) {
                if (L[j] ~ /\.log([^s_a-zA-Z0-9]|$)|->\{log\}|dict[[:space:]]+(exists|get)[[:space:]]+\$result[[:space:]]+log([[:space:]\]]|$)|\$logs\[.log.\]|logs\.get\("log"\)/) has_singular = 1
                if (!has_plural && L[j] ~ /\.logs([^_a-zA-Z0-9]|$)|->\{logs\}|dict[[:space:]]+(exists|get)[[:space:]]+\$result[[:space:]]+logs([[:space:]\]]|$)|\$logs\[.logs.\]|logs\.get\("logs"\)/) has_plural = j
            }
            if (has_plural && !has_singular) print F ":" has_plural ":" L[has_plural]
        }
        split("", L); n = 0
    }
    FNR == 1 && NR > 1 { flush() }
    { F = FILENAME; L[++n] = $0 }
    END { flush() }' $CLIENT_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$svc_log_helper_hits" ]; then
    echo "FAIL: service_logs caller reads only plural \"logs\"; our API answers {\"log\": ...}"
    echo "$svc_log_helper_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 34: /logs?lines=9000 is not a supported query param (use /logs or /logs?all=true).
dead_logs_hits=$([ -n "$CLIENT_FILES" ] && grep -nE '/logs\?lines=9000' $CLIENT_FILES 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$dead_logs_hits" ]; then
    echo "FAIL: dead /logs?lines=9000 query parameter (use /logs for tail, /logs?all=true for full logs)"
    echo "$dead_logs_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 34: Crystal bool default bug (false || true always evaluates to true).
crystal_bool_hits=$(grep -rnE '\.as\?\(Bool\)[[:space:]]*\|\|[[:space:]]*true' clients/crystal/ 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$crystal_bool_hits" ]; then
    echo "FAIL: Crystal .as?(Bool) || true makes false impossible; use .nil? ? true : val"
    echo "$crystal_bool_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 34: Java env/export answers {"env": "KEY=VAL\n..."} (String), not only Map.
java_env_hits=$(awk '
    function flush(   i, j, map_line, has_str) {
        for (i = 1; i <= n; i++) {
            if (L[i] !~ /exportServiceEnv\(/) continue
            map_line = 0; has_str = 0
            for (j = i; j <= i + 12 && j <= n; j++) {
                if (L[j] ~ /instanceof[[:space:]]+String/) has_str = 1
                if (!map_line && L[j] ~ /instanceof[[:space:]]+Map/) map_line = j
            }
            if (map_line && !has_str) print F ":" map_line ":" L[map_line]
        }
        split("", L); n = 0
    }
    FNR == 1 && NR > 1 { flush() }
    { F = FILENAME; L[++n] = $0 }
    END { flush() }' clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java 2>/dev/null | sort -u)
if [ -n "$java_env_hits" ]; then
    echo "FAIL: Java exportServiceEnv handles only instanceof Map; API returns String"
    echo "$java_env_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 35: every primary SDK source (51) must be able to request artifacts,
# i.e. mention "return_artifact" in its /execute payload.
w35_sdk_files=$(ls -1 clients/c/src/un.c clients/*/sync/src/un.* clients/*/sync/src/Un.* \
    clients/*/sync/src/lib.rs clients/*/async/src/un_async.* clients/*/async/src/UnsandboxAsync.* \
    clients/*/async/src/Un.cs clients/*/async/src/lib.rs 2>/dev/null \
    | grep -vE '\.(csproj|fsproj|h|o|so|a|class|jar|beam|hi)$' | sort -u)
w35_sdk_count=$(printf '%s\n' "$w35_sdk_files" | grep -c .)
w35_missing=""
for f in $w35_sdk_files; do
    grep -q 'return_artifact' "$f" 2>/dev/null || w35_missing="$w35_missing$f
"
done
if [ -n "$w35_missing" ]; then
    w35_miss_count=$(printf '%s' "$w35_missing" | grep -c .)
    echo "FAIL: $w35_miss_count of $w35_sdk_count primary SDK sources never send \"return_artifact\" (-a / -o DIR)"
    printf '%s' "$w35_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 35: PHP input_files entries use "filename", not "name" (our API ignores
# "name", so uploaded files silently vanish). Flag 'name' => within 4 lines of
# a base64_encode( / $inputFiles[] entry. (Not $COMMENT_LINE_PAT: it treats a
# leading ' as a comment, which would hide every 'name' => array key.)
php_name_hits=$(awk '
    function flush(   i, j) {
        for (i = 1; i <= n; i++) {
            if (L[i] !~ /["\047]name["\047][[:space:]]*=>/) continue
            for (j = i - 4; j <= i + 4; j++) {
                if (j < 1 || j > n) continue
                if (L[j] ~ /base64_encode|\$inputFiles\[\]/) { print F ":" i ":" L[i]; break }
            }
        }
        split("", L); n = 0
    }
    FNR == 1 && NR > 1 { flush() }
    { F = FILENAME; L[++n] = $0 }
    END { flush() }' $(find clients/php -type f -name '*.php' 2>/dev/null | sort) 2>/dev/null \
    | grep -vE -- '^[^:]+:[0-9]+:[[:space:]]*(//|#|/?\*)' | sort -u)
if [ -n "$php_name_hits" ]; then
    echo "FAIL: PHP input_files entry uses 'name'; our API reads 'filename'"
    echo "$php_name_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 35: success is any 2xx. A 200/201-only check rejects 202 (job handed
# off) and 204 (no content) responses as errors.
status_2xx_hits=$( {
    grep -rnHE 'status[[:space:]]*~=[[:space:]]*200[[:space:]]+and[[:space:]]+status[[:space:]]*~=[[:space:]]*201' clients/lua/ 2>/dev/null
    grep -nHE 'if[[:space:]]*\(http_code[[:space:]]*!=[[:space:]]*200\)' clients/awk/sync/src/un.awk 2>/dev/null
} | grep -vE -- "$COMMENT_LINE_PAT" | sort -u)
if [ -n "$status_2xx_hits" ]; then
    echo "FAIL: HTTP status check accepts only 200/201; treat any 2xx (202, 204) as success"
    echo "$status_2xx_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 35: OCaml POST /execute must keep our HTTP status (202 job hand-off,
# 4xx/5xx errors), not discard it with let (_, response) = curl_request.
ocaml_exec_hits=$(awk '
    { L[NR] = $0 }
    END {
        for (i = 1; i <= NR; i++) {
            if (L[i] !~ /let[[:space:]]*\(_,[[:space:]]*[a-z_]+\)[[:space:]]*=[[:space:]]*curl_request/) continue
            for (j = i - 3; j <= i + 3; j++) {
                if (j < 1 || j > NR) continue
                if (L[j] ~ /"\/execute"/) { print FILENAME ":" i ":" L[i]; break }
            }
        }
    }' clients/ocaml/sync/src/un.ml 2>/dev/null | sort -u)
if [ -n "$ocaml_exec_hits" ]; then
    echo "FAIL: OCaml /execute discards our HTTP status (let (_, ...) = curl_request); check 2xx / 202"
    echo "$ocaml_exec_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 36: Rust JobStatus must carry "stdout" and "result": GET /jobs/:id may
# return output at our top level or nested under "result", and a struct
# without those fields silently drops it.
rust_jobstatus_hits=""
for f in clients/rust/sync/src/lib.rs clients/rust/async/src/lib.rs; do
    [ -f "$f" ] || continue
    body=$(awk '/pub struct JobStatus[[:space:]]*\{/ { p = 1 } p { print } p && /^[[:space:]]*\}/ { exit }' "$f")
    if [ -z "$body" ]; then
        rust_jobstatus_hits="$rust_jobstatus_hits$f: no pub struct JobStatus
"
        continue
    fi
    for field in stdout result; do
        printf '%s\n' "$body" | grep -qE "^[[:space:]]*pub[[:space:]]+$field[[:space:]]*:" \
            || rust_jobstatus_hits="$rust_jobstatus_hits$f: JobStatus lacks pub $field
"
    done
done
if [ -n "$rust_jobstatus_hits" ]; then
    echo "FAIL: Rust JobStatus must declare stdout and result fields (nested job output)"
    printf '%s' "$rust_jobstatus_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 36: AwaitServiceExecJob / awaitServiceExecJob must not poll forever.
# A while (true) / while finished.IsNone loop needs a deadline or max-poll
# check inside our function. Bodies: brace matching (C#, Dart) or our next
# column-0 line (F#).
unbounded_poll_hits=$(awk '
    function report(   k) {
        if (loop_line && !bounded) print F ":" loop_line ":" loop_text
        in_fn = 0; loop_line = 0; bounded = 0; depth = 0; opened = 0
    }
    FNR == 1 { if (in_fn) report(); F = FILENAME; fs = (F ~ /\.fs$/) }
    {
        line = $0
        if (in_fn && fs && FNR > start && line ~ /^[^[:space:]]/ && line !~ /^[[:space:]]*$/) report()
        if (!in_fn && (line ~ />[[:space:]]+[Aa]waitServiceExecJob(Async)?[[:space:]]*\(/ ||
                       line ~ /^let[[:space:]]+(rec[[:space:]]+)?awaitServiceExecJob[[:space:]]/)) {
            in_fn = 1; start = FNR; loop_line = 0; bounded = 0; depth = 0; opened = 0
        }
        if (!in_fn) next
        if (line ~ /while[[:space:]]*\(?[[:space:]]*true[[:space:]]*\)?/ || line ~ /while[[:space:]]+finished\.IsNone/) {
            if (!loop_line) { loop_line = FNR; loop_text = line }
        }
        if (line ~ /[Dd]eadline|[Mm]ax_?[Pp]oll|MAX_POLL|[Ee]lapsed|Stopwatch|(pollCount|polls)[[:space:]]*>=?[[:space:]]*[A-Za-z0-9_]/) bounded = 1
        if (!fs) {
            o = gsub(/\{/, "{", line); c = gsub(/\}/, "}", line)
            depth += o - c
            if (o > 0) opened = 1
            if (opened && depth <= 0) report()
        }
    }
    END { if (in_fn) report() }' \
    $(ls clients/dotnet/*/src/Un.cs clients/csharp/sync/src/Un.cs clients/dart/sync/src/un.dart clients/fsharp/sync/src/un.fs 2>/dev/null) \
    | sed 's/[[:space:]]\{2,\}/ /g' | sort -u)
if [ -n "$unbounded_poll_hits" ]; then
    echo "FAIL: service-exec job polling loop has no deadline / max-poll bound"
    echo "$unbounded_poll_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 36: our .NET async SDK must export Version() like every other SDK.
if [ -f clients/dotnet/async/src/Un.cs ] \
    && ! grep -qE 'public[[:space:]]+static[[:space:]]+string[[:space:]]+Version[[:space:]]*\([[:space:]]*\)' clients/dotnet/async/src/Un.cs; then
    echo "FAIL: clients/dotnet/async/src/Un.cs lacks public static string Version()"
    fail=1
fi

# Wave 36: Haskell CLI must write remote stderr to stderr, not stdout.
hs_stderr_hits=$(grep -nHE 'putStr[[:space:]]*\$[[:space:]]*red[[:space:]]*\+\+[[:space:]]*stderr' \
    clients/haskell/sync/src/un.hs 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT")
if [ -n "$hs_stderr_hits" ]; then
    echo "FAIL: Haskell prints remote stderr with putStr (stdout); use hPutStr stderr"
    echo "$hs_stderr_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 36: COBOL / Fortran / Forth / Prolog shell out to jq; a bare
# '.stdout // empty' misses job output nested under .result (202 polling).
nested_jq_hits=$(grep -nHE "jq -r ['\"]\\.stdout // empty['\"]" \
    clients/cobol/sync/src/un.cob clients/fortran/sync/src/un.f90 \
    clients/forth/sync/src/un.forth clients/prolog/sync/src/un.pro 2>/dev/null \
    | grep -v '\.result\.stdout' | sort -u)
if [ -n "$nested_jq_hits" ]; then
    echo "FAIL: jq '.stdout // empty' without a .result.stdout fallback (nested job output)"
    echo "$nested_jq_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 36: in Bash and Tcl, -o / --output DIR implies -a: our -o parse branch
# must set RETURN_ARTIFACTS=1 / want_artifacts 1 within 6 lines.
o_implies_a_hits=""
for spec in 'clients/bash/sync/src/un.sh:RETURN_ARTIFACTS=1' 'clients/tcl/sync/src/un.tcl:want_artifacts 1'; do
    f="${spec%%:*}"
    want="${spec#*:}"
    [ -f "$f" ] || continue
    res=$(awk -v want="$want" '
        { L[NR] = $0 }
        END {
            found = 0
            for (i = 1; i <= NR; i++) {
                if (index(L[i], "\"-o\"") == 0 || index(L[i], "\"--output\"") == 0) continue
                found++
                ok = 0
                for (j = i; j <= i + 6 && j <= NR; j++) if (index(L[j], want)) { ok = 1; break }
                if (!ok) print FILENAME ":" i ":" L[i]
            }
            if (!found) print FILENAME ": no -o / --output parse found"
        }' "$f")
    [ -n "$res" ] && o_implies_a_hits="$o_implies_a_hits$res
"
done
if [ -n "$o_implies_a_hits" ]; then
    echo "FAIL: -o / --output must also enable artifacts (-o implies -a) in Bash / Tcl"
    printf '%s' "$o_implies_a_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 37-1: all 51 primary SDKs must support network_mode (-n/--network).
w37_net_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    if ! grep -q 'network_mode' "$f"; then
        w37_net_hits="$w37_net_hits$f
"
    fi
done
if [ -n "$w37_net_hits" ]; then
    echo "FAIL: SDK(s) missing network_mode (-n/--network) support"
    printf '%s' "$w37_net_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 37-2: bounded job-polling loop in Julia, Crystal, and JavaScript sync.
w37_poll_hits=""
for spec in \
    'clients/julia/sync/src/un.jl:await_service_exec_job' \
    'clients/crystal/sync/src/un.cr:await_service_exec_job' \
    'clients/javascript/sync/src/un.js:waitForJob'; do
    f="${spec%%:*}"
    fn="${spec#*:}"
    [ -f "$f" ] || continue
    res=$(awk -v fn="$fn" '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] !~ "(^|[^A-Za-z0-9_])" fn "([^A-Za-z0-9_]|$)") continue
                if (L[i] !~ /^(function|def|async[[:space:]]+function|[[:space:]]*function|[[:space:]]*def)/) continue
                has_loop = 0; has_bound = 0; loop_line = 0
                for (j = i + 1; j <= i + 45 && j <= NR; j++) {
                    if (L[j] ~ /^(function|def)[[:space:]]/ || (L[j] ~ /^end[[:space:]]*$/ && j > i + 3)) break
                    if (L[j] ~ /(while[[:space:]]+\(?true\)?|loop[[:space:]]+do)/) { has_loop = 1; if (!loop_line) loop_line = j }
                    if (L[j] ~ /([Dd]eadline|[Mm]ax_?[Pp]oll|MAX_POLL|max_wait|elapsed|timeoutMs|timeout_ms|Date\.now\(\)|time\(\)|Time\.monotonic|polls[[:space:]]*>=|pollCount[[:space:]]*>=)/) has_bound = 1
                }
                if (has_loop && !has_bound) print FILENAME ":" loop_line ":" L[loop_line]
            }
        }' "$f")
    [ -n "$res" ] && w37_poll_hits="$w37_poll_hits$res
"
done
if [ -n "$w37_poll_hits" ]; then
    echo "FAIL: unbounded job-polling loop (missing deadline/max-poll guard)"
    printf '%s' "$w37_poll_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 37-3: all 8 async SDKs must follow CLI_SPEC.md un key parity (valid_through + :expired/suspended).
w37_async_key_hits=""
for f in \
    clients/dotnet/async/src/Un.cs \
    clients/go/async/src/un_async.go \
    clients/java/async/src/UnsandboxAsync.java \
    clients/javascript/async/src/un_async.js \
    clients/php/async/src/UnsandboxAsync.php \
    clients/python/async/src/un_async.py \
    clients/ruby/async/src/un_async.rb \
    clients/rust/async/src/lib.rs; do
    [ -f "$f" ] || continue
    if ! grep -q 'valid_through' "$f" || ! grep -Eq '(:expired|suspended)' "$f"; then
        w37_async_key_hits="$w37_async_key_hits$f
"
    fi
done
if [ -n "$w37_async_key_hits" ]; then
    echo "FAIL: async SDK(s) missing CLI_SPEC un key parity (valid_through + :expired/suspended)"
    printf '%s' "$w37_async_key_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 37-4: nested "result" job-output flattening in 15 sync+async SDKs.
w37_nested_hits=""
for f in \
    clients/python/sync/src/un.py \
    clients/python/async/src/un_async.py \
    clients/go/sync/src/un.go \
    clients/go/async/src/un_async.go \
    clients/java/sync/src/Un.java \
    clients/java/async/src/UnsandboxAsync.java \
    clients/php/sync/src/un.php \
    clients/php/async/src/UnsandboxAsync.php \
    clients/ruby/sync/src/un.rb \
    clients/ruby/async/src/un_async.rb \
    clients/swift/sync/src/un.swift \
    clients/julia/sync/src/un.jl \
    clients/crystal/sync/src/un.cr \
    clients/clojure/sync/src/un.clj \
    clients/raku/sync/src/un.raku; do
    [ -f "$f" ] || continue
    res=$(awk '
        { L[NR] = $0 }
        END {
            found = 0; ok = 0
            for (i = 1; i <= NR; i++) {
                pair = L[i] " " (i < NR ? L[i + 1] : "")
                if (pair !~ /(completed.*failed.*timeout|failed.*timeout.*cancelled|JOB_TERMINAL_STATUSES|job-terminal-statuses|terminal-states)/) continue
                found = 1
                for (j = i; j <= i + 25 && j <= NR; j++) {
                    if (L[j] ~ /(["\x27<]result["\x27>]|\.result([^A-Za-z0-9_]|$)|flatten|unwrap|merge_job|mergeJob)/) { ok = 1; break }
                }
            }
            if (found && !ok) print FILENAME ": terminal job status check does not flatten nested result"
        }' "$f")
    [ -n "$res" ] && w37_nested_hits="$w37_nested_hits$res
"
done
if [ -n "$w37_nested_hits" ]; then
    echo "FAIL: job polling must flatten nested result object when top-level stdout is absent"
    printf '%s' "$w37_nested_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 37-5: Fortran sign_request must never splice trim(body) into a shell printf argv command.
w37_f90_hits=$(grep -nHE 'printf %s ".*trim\(body\)' clients/fortran/sync/src/un.f90 2>/dev/null || true)
if [ -n "$w37_f90_hits" ]; then
    echo "FAIL: Fortran sign_request puts raw trim(body) on shell argv"
    echo "$w37_f90_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 37-6: POSIX exit-code clamping (no raw 256 -> 0 wraparound on remote exit_code).
w37_exit_hits=$(grep -nHE \
    'sys\.exit\(exit_code\)|exit\(\$result\[.exit_code.\]|Environment\.Exit\(exitCode\)|process\.exit\(result\.exit_code|exit\(Int32\(exitCode\)\)|exit\(Int32\(truncatingIfNeeded: rc\)\)|System\.exit\(code_exit\)|exit\(exit_code\)|exit exit_code|quit\(exitCode\)|quit\(status = exit_code\)|exitProcess\(exitCode\)|exit\(exitCode\);' \
    clients/python/sync/src/un.py \
    clients/python/async/src/un_async.py \
    clients/php/sync/src/un.php \
    clients/php/async/src/UnsandboxAsync.php \
    clients/dotnet/sync/src/Un.cs \
    clients/dotnet/async/src/Un.cs \
    clients/csharp/sync/src/Un.cs \
    clients/java/sync/src/Un.java \
    clients/java/async/src/UnsandboxAsync.java \
    clients/swift/sync/src/un.swift \
    clients/typescript/sync/src/un.ts \
    clients/julia/sync/src/un.jl \
    clients/crystal/sync/src/un.cr \
    clients/nim/sync/src/un.nim \
    clients/r/sync/src/un.r \
    clients/dart/sync/src/un.dart \
    clients/kotlin/sync/src/un.kt 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$w37_exit_hits" ]; then
    echo "FAIL: unclamped remote exit code (256 wraps to 0 on POSIX); clamp to 1..255"
    echo "$w37_exit_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 38-1: all 51 primary SDKs must fetch full service logs (GET .../logs?all=true).
w38_all_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    if ! grep -q 'all=true' "$f"; then
        w38_all_hits="$w38_all_hits$f
"
    fi
done
if [ -n "$w38_all_hits" ]; then
    echo "FAIL: SDK(s) missing service logs all=true (full log fetch)"
    printf '%s' "$w38_all_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 38-2: all 51 primary SDKs must send custom_domains (--domains) on service create.
w38_dom_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    if ! grep -q 'custom_domains' "$f"; then
        w38_dom_hits="$w38_dom_hits$f
"
    fi
done
if [ -n "$w38_dom_hits" ]; then
    echo "FAIL: SDK(s) missing custom_domains (--domains) on service create"
    printf '%s' "$w38_dom_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 38-3: all 51 primary SDKs must support unfreeze_on_demand (--auto-unfreeze)
# and live snapshots (--hot -> "hot": true).
w38_uod_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    miss=""
    grep -Eq '(unfreeze_on_demand|auto-unfreeze)' "$f" || miss="unfreeze_on_demand"
    grep -Eq -- '(--hot|"hot"|'\''hot'\'')' "$f" || miss="${miss:+$miss, }--hot live snapshot"
    if [ -n "$miss" ]; then
        w38_uod_hits="$w38_uod_hits$f: $miss
"
    fi
done
if [ -n "$w38_uod_hits" ]; then
    echo "FAIL: SDK(s) missing unfreeze_on_demand and/or --hot live snapshot support"
    printf '%s' "$w38_uod_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 38-4: bounded library job-polling loops (brace-scoped) in C/C++/D/Zig/C#/.NET.
# A while (1) / while (true) poll loop must carry a deadline or max-poll guard.
w38_poll_hits=""
for spec in \
    'clients/c/src/un.c:poll_job_status' \
    'clients/cpp/sync/src/un.cpp:wait_for_job' \
    'clients/d/sync/src/un.d:waitForJob' \
    'clients/zig/sync/src/un.zig:waitForJob' \
    'clients/csharp/sync/src/Un.cs:WaitJob' \
    'clients/dotnet/sync/src/Un.cs:WaitJob' \
    'clients/dotnet/async/src/Un.cs:WaitJobAsync'; do
    f="${spec%%:*}"
    fn="${spec#*:}"
    [ -f "$f" ] || continue
    res=$(awk -v fn="$fn" '
        { L[NR] = $0 }
        END {
            found = 0
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*|\/\*|#)/) continue
                if (L[i] !~ "(^|[^A-Za-z0-9_])" fn "[[:space:]]*\\(") continue
                if (L[i] ~ /;[[:space:]]*$/) continue
                if (L[i] !~ /\{[[:space:]]*$/ && (i == NR || L[i + 1] !~ /^[[:space:]]*\{/)) continue
                found = 1
                depth = 0; started = 0; has_bound = 0; loop_line = 0
                for (j = i; j <= NR; j++) {
                    t = L[j]
                    gsub(/"([^"\\]|\\.)*"/, "", t)
                    gsub(/\047([^\047\\]|\\.)\047/, "", t)
                    sub(/\/\/.*/, "", t)
                    if (L[j] ~ /while[[:space:]]*\([[:space:]]*(1|true)[[:space:]]*\)/ && !loop_line) loop_line = j
                    if (L[j] ~ /([Dd]eadline|[Mm]ax_?[Pp]oll|MAX_POLL|MAX_WAIT|max_wait|Stopwatch|clock_gettime|monotonic|steady_clock|MonoTime|milliTimestamp|nanoTimestamp|DateTime\.UtcNow|poll_?count[[:space:]]*>=|pollCount[[:space:]]*>=|polls[[:space:]]*>=|elapsed)/) has_bound = 1
                    o = gsub(/\{/, "{", t); c = gsub(/\}/, "}", t)
                    depth += o - c
                    if (o > 0) started = 1
                    if (started && depth <= 0) break
                }
                if (loop_line && !has_bound) print FILENAME ":" loop_line ":" L[loop_line]
                break
            }
            if (!found) print FILENAME ": " fn " definition not found"
        }' "$f")
    [ -n "$res" ] && w38_poll_hits="$w38_poll_hits$res
"
done
if [ -n "$w38_poll_hits" ]; then
    echo "FAIL: unbounded library job-polling loop (missing deadline/max-poll guard)"
    printf '%s' "$w38_poll_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 38-5: POST /execute answers 2xx (202 + job_id for async runs) and jobs
# start "queued": the C SDK must not reject non-200 after /execute, and no core
# SDK may poll only on pending/running (missing queued) for a job status.
w38_exec_hits=$(awk '
    /^[[:space:]]*(\/\/|\*|\/\*)/ { next }
    /"\/execute"/ { last = NR }
    /if[[:space:]]*\([[:space:]]*http_code[[:space:]]*!=[[:space:]]*200[[:space:]]*\)/ {
        if (last && NR - last <= 50) print FILENAME ":" NR ":" $0
    }' clients/c/src/un.c 2>/dev/null || true)
w38_queued_hits=""
for f in \
    clients/c/src/un.c \
    clients/go/sync/src/un.go \
    clients/go/sync/src/client.go \
    clients/go/async/src/un_async.go \
    clients/java/sync/src/Un.java \
    clients/java/async/src/UnsandboxAsync.java \
    clients/javascript/sync/src/un.js \
    clients/javascript/async/src/un_async.js \
    clients/python/sync/src/un.py \
    clients/python/async/src/un_async.py \
    clients/php/sync/src/un.php \
    clients/php/async/src/UnsandboxAsync.php \
    clients/ruby/sync/src/un.rb \
    clients/ruby/async/src/un_async.rb \
    clients/rust/sync/src/lib.rs \
    clients/rust/async/src/lib.rs \
    clients/swift/sync/src/un.swift \
    clients/typescript/sync/src/un.ts \
    clients/ocaml/sync/src/un.ml \
    clients/clojure/sync/src/un.clj; do
    [ -f "$f" ] || continue
    res=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|#|;|\*|\/\*|--|\(\*|"""|\x27\x27\x27)/) continue
                win = L[i] " " (i < NR ? L[i + 1] : "") " " (i + 1 < NR ? L[i + 2] : "")
                if (!((L[i] ~ /["\x27]pending["\x27]/ && win ~ /["\x27]running["\x27]/) || L[i] ~ /%w\[pending[[:space:]]+running/)) continue
                if (win ~ /queued/ || win ~ /completed/) continue
                print FILENAME ":" i ":" L[i]
            }
        }' "$f")
    [ -n "$res" ] && w38_queued_hits="$w38_queued_hits$res
"
done
if [ -n "$w38_exec_hits" ]; then
    echo "FAIL: C SDK rejects non-200 POST /execute (202 + job_id is a valid async answer)"
    echo "$w38_exec_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi
if [ -n "$w38_queued_hits" ]; then
    echo "FAIL: job polling checks pending/running but not queued"
    printf '%s' "$w38_queued_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 38-6: remaining unclamped POSIX exit codes (256 wraps to 0) and the
# Elixir/Erlang validate_keys contract (valid_through + {:ok,...}/expired, not
# status == "valid" / expires_at).
w38_exit_hits=$(grep -nHE \
    'exit\(cast\(int\) code\)|exit\(code != 0 \? cast\(int\) code : 1\)|exit_code != 0 -> System\.halt\(exit_code\)|^[[:space:]]*exit (exitCode|svcExitCode)[[:space:]]*$|System\.exit\(result\.exit_code \?: 0\)|exitProcess\(svcExitCode\)|then exit exit_code;|exit_code != 0\) exit_code else 1\)|return code \+ 0' \
    clients/d/sync/src/un.d \
    clients/elixir/sync/src/un.ex \
    clients/fsharp/sync/src/un.fs \
    clients/groovy/sync/src/un.groovy \
    clients/kotlin/sync/src/un.kt \
    clients/ocaml/sync/src/un.ml \
    clients/r/sync/src/un.r \
    clients/awk/sync/src/un.awk 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$w38_exit_hits" ]; then
    echo "FAIL: unclamped remote exit code (256 wraps to 0 on POSIX); clamp to 1..255"
    echo "$w38_exit_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi
w38_vk_hits=$(grep -nHE \
    'extract_json_(int|number)\([Rr]esponse,[[:space:]]*"expires_at"\)|extract_json_(value|field)\([Rr]esponse,[[:space:]]*"status"\)[[:space:]]*==[[:space:]]*"valid"' \
    clients/elixir/sync/src/un.ex \
    clients/erlang/sync/src/un.erl 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$w38_vk_hits" ]; then
    echo "FAIL: validate_keys must follow CLI_SPEC (valid_through / expired), not status == \"valid\" / expires_at"
    echo "$w38_vk_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 39 helpers: print a function body. w39_brace_body follows braces
# from the first non-prototype line matching START (C#, Groovy, ObjC, R);
# w39_indent_body runs until our next column-0 line (F#).
w39_brace_body() {
    W39_RE="$2" awk '
        BEGIN { re = ENVIRON["W39_RE"] }
        !on && $0 ~ re && $0 !~ /;[[:space:]]*$/ { on = 1 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if ((seen && d <= 0) || ++n > 400) exit
        }' "$1" 2>/dev/null
}
w39_indent_body() {
    W39_RE="$2" awk '
        BEGIN { re = ENVIRON["W39_RE"] }
        on && /^[^[:space:]]/ { exit }
        !on && $0 ~ re { on = 1; print; next }
        on { print }' "$1" 2>/dev/null
}

# Wave 39-1: every primary SDK exposes service resize (--resize) and
# redeploy (POST /services/ID/redeploy).
w39_parity_missing=""
for f in $w35_sdk_files; do
    for tok in '--resize' '/redeploy'; do
        grep -qF -- "$tok" "$f" 2>/dev/null || w39_parity_missing="$w39_parity_missing$f (no $tok)
"
    done
done
if [ -n "$w39_parity_missing" ]; then
    echo "FAIL: primary SDK sources missing --resize / /redeploy parity"
    printf '%s' "$w39_parity_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 39-2: POST /keys/validate takes an empty body ("") -- never "{}",
# [], an empty map or a LinkedHashMap (our signature covers our body).
w39_kv_hits=""
for f in $w35_sdk_files; do
    res=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] !~ /keys\/validate/) continue
                if (L[i] ~ /^[[:space:]]*(\/\/|#|;|\*|\/\*|--|%|\(\*|!|\*>)/) continue
                if (L[i] ~ /failed|Error/) continue
                win = L[i] " " (i < NR ? L[i + 1] : "")
                if (win ~ /keys\/validate:\{\}|"\{\}"|\x27\{\}\x27|,[[:space:]]*\{\}[[:space:]]*\)|,[[:space:]]*\[\][[:space:]]*[,)]|new LinkedHashMap|map\[string\]interface\{\}\{\}/)
                    print FILENAME ":" i ":" L[i]
            }
        }' "$f")
    [ -n "$res" ] && w39_kv_hits="$w39_kv_hits$res
"
done
if [ -n "$w39_kv_hits" ]; then
    echo "FAIL: POST /keys/validate must send an empty body, not {} / [] / an empty map"
    printf '%s' "$w39_kv_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 39-3: F# toJson serializes any IEnumerable (string lists, arrays) and
# parseArgs has one unguarded arm per flag; C# ToJson/ValueToJson handle
# IEnumerable or List<string> (else lists serialize as their type name).
w39_ser_hits=""
fs_src=clients/fsharp/sync/src/un.fs
if [ -f "$fs_src" ]; then
    w39_indent_body "$fs_src" '^let rec toJson' | grep -q 'IEnumerable' \
        || w39_ser_hits="$w39_ser_hits$fs_src: toJson has no IEnumerable case
"
    dup=$(w39_indent_body "$fs_src" '^let parseArgs' \
        | grep -oE '^[[:space:]]*\|[[:space:]]*"--(info|delete|clone)"[[:space:]]*->' \
        | tr -d ' |' | sort | uniq -d | tr '\n' ' ')
    [ -n "$dup" ] && w39_ser_hits="$w39_ser_hits$fs_src: parseArgs duplicate match arms: $dup
"
fi
for cs_src in clients/csharp/sync/src/Un.cs clients/csharp/async/src/Un.cs; do
    [ -f "$cs_src" ] || continue
    for fn in ToJson ValueToJson; do
        body=$(w39_brace_body "$cs_src" "static string $fn\\(object ")
        if [ -z "$body" ]; then
            w39_ser_hits="$w39_ser_hits$cs_src: $fn(object) not found (lint cannot verify)
"
            continue
        fi
        printf '%s\n' "$body" | grep -qE 'IEnumerable|List<string>' \
            || w39_ser_hits="$w39_ser_hits$cs_src: $fn(object) has no IEnumerable / List<string> case
"
    done
done
if [ -n "$w39_ser_hits" ]; then
    echo "FAIL: JSON serializers drop lists / F# parseArgs has unreachable duplicate arms"
    printf '%s' "$w39_ser_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 39-4: job waiters are bounded and flatten our nested .result.
w39_wait_hits=""
gr_src=clients/groovy/sync/src/un.groovy
if [ -f "$gr_src" ]; then
    body=$(w39_brace_body "$gr_src" '^def awaitServiceExecJob\(')
    printf '%s\n' "$body" | grep -qE 'for \(int i = 0; *; *i\+\+\)' \
        && w39_wait_hits="$w39_wait_hits$gr_src: awaitServiceExecJob polls forever (for (int i = 0; ; i++))
"
    printf '%s\n' "$body" | grep -qE "\\.result|\\['result'\\]|\\[\"result\"\\]" \
        || w39_wait_hits="$w39_wait_hits$gr_src: awaitServiceExecJob never flattens nested result
"
fi
m_src=clients/objective-c/sync/src/un.m
if [ -f "$m_src" ]; then
    w39_brace_body "$m_src" '^- \(NSDictionary\*\)wait:\(NSString\*\)jobId maxPolls:' | grep -q '@"result"' \
        || w39_wait_hits="$w39_wait_hits$m_src: wait:maxPolls: never flattens nested @\"result\"
"
fi
r_src=clients/r/sync/src/un.r
if [ -f "$r_src" ]; then
    w39_brace_body "$r_src" '^wait <- function' | grep -qE '\$result|\[\["result"\]\]' \
        || w39_wait_hits="$w39_wait_hits$r_src: wait() never flattens nested \$result
"
fi
if [ -f "$fs_src" ]; then
    w39_indent_body "$fs_src" '^let cmdExecute' | grep -q 'unwrapJobResult' \
        || w39_wait_hits="$w39_wait_hits$fs_src: cmdExecute never calls unwrapJobResult
"
fi
if [ -n "$w39_wait_hits" ]; then
    echo "FAIL: job waiters unbounded or not flattening nested result"
    printf '%s' "$w39_wait_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 39-5: clamp remote exit codes in C++/Scheme (256 wraps to 0), and
# COBOL job polling treats "queued" like pending/running.
w39_x5_hits=$( { grep -nH 'exit(exit_code);' clients/cpp/sync/src/un.cpp 2>/dev/null
    grep -nHF '(exit code))' clients/scheme/sync/src/un.scm 2>/dev/null; } \
    | grep -vE -- "$COMMENT_LINE_PAT" || true)
cob_src=clients/cobol/sync/src/un.cob
if [ -f "$cob_src" ]; then
    res=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\*/) continue
                if (L[i] !~ /""pending""/) continue
                win = L[i] " " (i < NR ? L[i + 1] : "") " " (i + 1 < NR ? L[i + 2] : "")
                if (win ~ /""running""/ && win !~ /""queued""/) print FILENAME ":" i ":" L[i]
            }
        }' "$cob_src")
    [ -n "$res" ] && w39_x5_hits="${w39_x5_hits:+$w39_x5_hits
}$res"
fi
if [ -n "$w39_x5_hits" ]; then
    echo "FAIL: unclamped exit code (C++/Scheme) or COBOL polling misses queued"
    echo "$w39_x5_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 39-6: C# ImageTransfer goes through ApiCallWithSudo (our API may
# answer 428 and demand an OTP), never plain ApiCall.
w39_xfer_hits=""
for cs_src in clients/csharp/sync/src/Un.cs clients/csharp/async/src/Un.cs; do
    [ -f "$cs_src" ] || continue
    res=$(w39_brace_body "$cs_src" 'public static [A-Za-z<>]+ ImageTransfer\(' \
        | grep -E '(^|[^A-Za-z])ApiCall\(.*/transfer' || true)
    [ -n "$res" ] && w39_xfer_hits="$w39_xfer_hits$cs_src: $res
"
done
if [ -n "$w39_xfer_hits" ]; then
    echo "FAIL: C# ImageTransfer must use ApiCallWithSudo, not ApiCall"
    printf '%s' "$w39_xfer_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 40-1: every primary SDK accepts --vcpu (long form of -v), sends
# service_type and supports --bootstrap-file.
w40_parity_missing=""
for f in $w35_sdk_files; do
    for tok in '--vcpu' 'service_type' '--bootstrap-file'; do
        grep -qF -- "$tok" "$f" 2>/dev/null || w40_parity_missing="$w40_parity_missing$f (no $tok)
"
    done
done
if [ -n "$w40_parity_missing" ]; then
    echo "FAIL: primary SDK sources missing --vcpu / service_type / --bootstrap-file parity"
    printf '%s' "$w40_parity_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 40-2: remote exit codes are clamped before exiting. A raw
# Environment.Exit(svcExit) / System.exit(svcRc) wraps 256 to 0 (a failed
# remote command would pass), and Clojure job-exit-code must clamp to 1..255.
w40_exit_hits=$(grep -nHE 'Environment\.Exit\(svcExit\)|System\.exit\(svcRc\)' \
    clients/csharp/*/src/*.cs clients/dotnet/*/src/*.cs \
    clients/java/*/src/*.java 2>/dev/null \
    | grep -vE -- "$COMMENT_LINE_PAT" || true)
clj_src=clients/clojure/sync/src/un.clj
if [ -f "$clj_src" ]; then
    w39_indent_body "$clj_src" '^\(defn-? job-exit-code' | grep -qE '255|256|clamp' \
        || w40_exit_hits="${w40_exit_hits:+$w40_exit_hits
}$clj_src: job-exit-code never clamps to 1..255"
fi
if [ -n "$w40_exit_hits" ]; then
    echo "FAIL: unclamped remote exit code (C#/.NET/Java svc exit or Clojure job-exit-code)"
    echo "$w40_exit_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 40-3: POST /images/:id/transfer may answer 428 (sudo OTP). C#/.NET/Java
# must route it through a sudo-aware helper, never plain ApiRequest / ApiCall /
# makeRequest (ApiCallWithSudo etc. do not match: next char is not "(").
w40_xfer_hits=$(grep -nHE '(^|[^A-Za-z])(ApiRequest|ApiCall|makeRequest)(Async)?\(.*/transfer' \
    clients/csharp/*/src/*.cs clients/dotnet/*/src/*.cs \
    clients/java/*/src/*.java 2>/dev/null \
    | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$w40_xfer_hits" ]; then
    echo "FAIL: image transfer bypasses sudo 428 handling (C#/.NET/Java)"
    echo "$w40_xfer_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 40-4: naive JSON string extraction ([^"]* stops at our first escaped
# quote) and missing nested "result" handling in Elixir/Erlang/OCaml/AWK.
w40_json_hits=""
ex_src=clients/elixir/sync/src/un.ex
if [ -f "$ex_src" ]; then
    res=$(grep -nHF 'Regex.run(~r/"#{key}"\s*:\s*"([^"]*)"' "$ex_src" \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$res" ] && w40_json_hits="$w40_json_hits$res (naive string regex)
"
    body=$(awk '
        /^[[:space:]]*defp? cli_poll_job[( ]/ { on = 1; print; next }
        on && /^[[:space:]]*(defp?|defmacrop?|@[a-z_]+) / { exit }
        on { print }' "$ex_src")
    printf '%s\n' "$body" | grep -qE 'unwrap|flatten|"result"' \
        || w40_json_hits="$w40_json_hits$ex_src: cli_poll_job never flattens nested \"result\"
"
fi
erl_src=clients/erlang/sync/src/un.erl
if [ -f "$erl_src" ]; then
    res=$(grep -nHF 'Pattern = "\"" ++ Field ++ "\":\""' "$erl_src" \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$res" ] && w40_json_hits="$w40_json_hits$res (rigid \"Field\":\" pattern)
"
fi
ml_src=clients/ocaml/sync/src/un.ml
if [ -f "$ml_src" ]; then
    for fn in extract_json_value extract_field; do
        w39_indent_body "$ml_src" "^let (rec )?$fn " | grep -qE '\[\^\\*"\]\*' \
            && w40_json_hits="$w40_json_hits$ml_src: $fn uses naive [^\"]* regex
"
    done
    w39_indent_body "$ml_src" '^let (rec )?save_artifacts ' | grep -qF '"result"' \
        || w40_json_hits="$w40_json_hits$ml_src: save_artifacts never checks nested \"result\"
"
fi
awk_src=clients/awk/sync/src/un.awk
if [ -f "$awk_src" ]; then
    w39_brace_body "$awk_src" '^function service_env_export\(' | grep -qE '\\?"env\\?"' \
        || w40_json_hits="$w40_json_hits$awk_src: service_env_export only reads \"content\", never \"env\"
"
    w39_brace_body "$awk_src" '^function json_string_field\(' | grep -qE '\(\[\^\\*"\]\*\)' \
        && w40_json_hits="$w40_json_hits$awk_src: json_string_field uses naive ([^\"]*) regex
"
fi
if [ -n "$w40_json_hits" ]; then
    echo "FAIL: naive JSON string extraction or nested result ignored (Elixir/Erlang/OCaml/AWK)"
    printf '%s' "$w40_json_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 40-5: job polling treats "queued" like pending/running in every SDK.
# A non-comment line naming "pending" whose 3-line window also names
# "running" must name "queued" too.
w40_queued_hits=""
for f in $w35_sdk_files; do
    res=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|#|;|--|\(\*|\*|%|\\|!|\{-|'"'"')/) continue
                if (L[i] !~ /["'"'"':]pending/) continue
                win = L[i] " " (i < NR ? L[i + 1] : "") " " (i + 1 < NR ? L[i + 2] : "")
                if (win ~ /["'"'"':]running/ && win !~ /queued/) print FILENAME ":" i ":" L[i]
            }
        }' "$f" 2>/dev/null)
    [ -n "$res" ] && w40_queued_hits="$w40_queued_hits$res
"
done
if [ -n "$w40_queued_hits" ]; then
    echo "FAIL: job polling checks pending/running but not queued"
    printf '%s' "$w40_queued_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 40-6: Fortran never sends an operation our API lacks (dump-file), and
# handle_execute maps failed/timeout/cancelled onto a non-zero EC.
w40_f90_hits=""
f90_src=clients/fortran/sync/src/un.f90
if [ -f "$f90_src" ]; then
    res=$(grep -nHF "operation = 'dump-file'" "$f90_src" \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$res" ] && w40_f90_hits="$w40_f90_hits$res
"
    awk '
        /^[[:space:]]*subroutine handle_execute[( ]/ { on = 1 }
        on { print }
        on && /^[[:space:]]*end subroutine handle_execute/ { exit }' "$f90_src" \
        | grep -vE '^[[:space:]]*!' \
        | grep -E 'failed\|timeout\|cancelled' | grep -qE '(^|[^A-Za-z_])EC([^A-Za-z0-9_]|$)' \
        || w40_f90_hits="$w40_f90_hits$f90_src: handle_execute never maps failed|timeout|cancelled onto EC
"
fi
if [ -n "$w40_f90_hits" ]; then
    echo "FAIL: Fortran dump-file operation or unchecked failed job status"
    printf '%s' "$w40_f90_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 41-1: all 51 primary SDKs must support CLI service --execute and a
# /services/.../execute route.
w41_exec_missing=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    miss=""
    grep -qF -- '--execute' "$f" 2>/dev/null || miss="--execute"
    grep -qE '/services/.*/execute' "$f" 2>/dev/null || miss="${miss:+$miss, }/services/.../execute"
    if [ -n "$miss" ]; then
        w41_exec_missing="$w41_exec_missing$f (missing $miss)
"
    fi
done
if [ -n "$w41_exec_missing" ]; then
    echo "FAIL: primary SDK sources missing --execute / /services/.../execute parity"
    printf '%s' "$w41_exec_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 41-2: all 51 primary SDKs must support session /boost and /unboost.
w41_boost_missing=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    miss=""
    grep -qF -- '/boost' "$f" 2>/dev/null || miss="/boost"
    grep -qF -- '/unboost' "$f" 2>/dev/null || miss="${miss:+$miss, }/unboost"
    if [ -n "$miss" ]; then
        w41_boost_missing="$w41_boost_missing$f (missing $miss)
"
    fi
done
if [ -n "$w41_boost_missing" ]; then
    echo "FAIL: primary SDK sources missing /boost / /unboost parity"
    printf '%s' "$w41_boost_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 41-3: Fortran and Rust must emit service_type on POST /services, and
# Rust service_snapshot must not hardcode "hot": false.
w41_drop_hits=""
if [ -f clients/fortran/sync/src/un.f90 ]; then
    grep -qE '\{service_type:|"service_type"' clients/fortran/sync/src/un.f90 2>/dev/null \
        || w41_drop_hits="${w41_drop_hits}clients/fortran/sync/src/un.f90: POST /services never emits service_type
"
fi
for rs_src in clients/rust/sync/src/lib.rs clients/rust/async/src/lib.rs; do
    [ -f "$rs_src" ] || continue
    grep -qF '"service_type"' "$rs_src" 2>/dev/null \
        || w41_drop_hits="$w41_drop_hits$rs_src: create_service never emits \"service_type\"
"
    w39_brace_body "$rs_src" '^pub (async )?fn service_snapshot\(' | grep -qE '"hot"[[:space:]]*:[[:space:]]*false' \
        && w41_drop_hits="$w41_drop_hits$rs_src: service_snapshot hardcodes \"hot\": false
"
done
if [ -n "$w41_drop_hits" ]; then
    echo "FAIL: Fortran/Rust silently drop service_type or hardcode \"hot\": false in service_snapshot"
    printf '%s' "$w41_drop_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 41-4: POST /images/:id/transfer may answer HTTP 428 (sudo OTP). Every
# non-comment /transfer route in the 21 targeted SDKs must invoke a sudo /
# destructive / 428 helper within [-2, +12] lines (or inside image_transfer for AWK).
w41_xfer_hits=""
W41_XFER_HELPER='[Ss]udo|[Dd]estructive|428|imageRequestAsync\([^)]*,[[:space:]]*true\)'
for f in \
    clients/rust/sync/src/lib.rs \
    clients/python/sync/src/un.py \
    clients/python/async/src/un_async.py \
    clients/javascript/sync/src/un.js \
    clients/javascript/async/src/un_async.js \
    clients/go/sync/src/un.go \
    clients/go/async/src/un_async.go \
    clients/php/sync/src/un.php \
    clients/php/async/src/UnsandboxAsync.php \
    clients/ruby/sync/src/un.rb \
    clients/ruby/async/src/un_async.rb \
    clients/julia/sync/src/un.jl \
    clients/raku/sync/src/un.raku \
    clients/r/sync/src/un.r \
    clients/tcl/sync/src/un.tcl \
    clients/powershell/sync/src/un.ps1 \
    clients/typescript/sync/src/un.ts \
    clients/clojure/sync/src/un.clj \
    clients/scheme/sync/src/un.scm \
    clients/lisp/sync/src/un.lisp; do
    [ -f "$f" ] || continue
    res=$(W41_HELPER="$W41_XFER_HELPER" awk '
        BEGIN { helper = ENVIRON["W41_HELPER"] }
        function iscomment(s) { return s ~ /^[[:space:]]*(\/\/|\/\*|#|;|--|\(\*|\*|%|\\|!|\{-|\*>)/ }
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (iscomment(L[i]) || L[i] !~ /\/transfer/) continue
                ok = 0
                for (j = i - 2; j <= i + 12; j++) {
                    if (j < 1 || j > NR) continue
                    if (iscomment(L[j])) continue
                    if (L[j] ~ helper) { ok = 1; break }
                }
                if (!ok) print FILENAME ":" i ":" L[i]
            }
        }' "$f" 2>/dev/null)
    [ -n "$res" ] && w41_xfer_hits="$w41_xfer_hits$res
"
done
if [ -f clients/awk/sync/src/un.awk ]; then
    w39_brace_body clients/awk/sync/src/un.awk '^function image_transfer\(' | grep -qE '428|[Ss]udo' \
        || w41_xfer_hits="${w41_xfer_hits}clients/awk/sync/src/un.awk: image_transfer bypasses HTTP 428 sudo OTP handling
"
fi
if [ -n "$w41_xfer_hits" ]; then
    echo "FAIL: POST /images/:id/transfer bypasses HTTP 428 sudo OTP handling"
    printf '%s' "$w41_xfer_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 41-5: invalid trailing-comma JSON and naive JSON string extraction in
# Haskell, Clojure, Scheme, Common Lisp, and Erlang.
w41_json_hits=""
hs_src=clients/haskell/sync/src/un.hs
if [ -f "$hs_src" ]; then
    res=$(grep -nHF 'escapeJSON cloneType ++ "\"," ++ nameJSON' "$hs_src" 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$res" ] && w41_json_hits="$w41_json_hits$res (trailing comma in SnapshotClone JSON)
"
    w39_indent_body "$hs_src" '^extractJsonString[[:space:]]+[a-z]' | grep -qF "takeWhile (/= '\"')" \
        && w41_json_hits="$w41_json_hits$hs_src: extractJsonString uses naive takeWhile (/= '\"')
"
fi
if [ -f "$clj_src" ]; then
    w39_indent_body "$clj_src" '^\(defn-? extract-field([[:space:]]|$)' | grep -qE '\[\^\\*"\]\*' \
        && w41_json_hits="$w41_json_hits$clj_src: extract-field uses naive [^\"]* regex
"
fi
scm_src=clients/scheme/sync/src/un.scm
if [ -f "$scm_src" ]; then
    res=$(grep -nHE '\(\[\^\\*"\]\*\)?' "$scm_src" 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$res" ] && w41_json_hits="$w41_json_hits$res (naive ([^\"]*) regex in Scheme)
"
fi
lisp_src=clients/lisp/sync/src/un.lisp
if [ -f "$lisp_src" ]; then
    w39_indent_body "$lisp_src" '^\(defun parse-json-field([[:space:]]|$)' | grep -qF 'char json (1- i)) #\\' \
        && w41_json_hits="$w41_json_hits$lisp_src: parse-json-field uses naive (1- i) backslash check
"
fi
if [ -f "$erl_src" ]; then
    w39_indent_body "$erl_src" '^json_string_field\(' | grep -qE '\(\[\^\\*"\]\*\)' \
        && w41_json_hits="$w41_json_hits$erl_src: json_string_field uses naive ([^\"]*) regex
"
fi
if [ -n "$w41_json_hits" ]; then
    echo "FAIL: trailing-comma JSON or naive JSON string extraction (Haskell/Clojure/Scheme/Lisp/Erlang)"
    printf '%s' "$w41_json_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 42-1: all 51 primary SDKs must expose CLI session --boost and --unboost.
w42_boost_missing=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    miss=""
    grep -qF -- '--boost' "$f" 2>/dev/null || miss="--boost"
    grep -qF -- '--unboost' "$f" 2>/dev/null || miss="${miss:+$miss, }--unboost"
    if [ -n "$miss" ]; then
        w42_boost_missing="$w42_boost_missing$f (missing $miss)
"
    fi
done
if [ -n "$w42_boost_missing" ]; then
    echo "FAIL: primary SDK sources missing --boost / --unboost CLI parity"
    printf '%s' "$w42_boost_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 42-2: no retired "persistence" wire key or Perl $body->{network} across all 51 SDKs.
w42_wire_hits=$(grep -nHE '(,"persistence"|\\"persistence\\":|(body|payload)\.persistence[[:space:]]*=|\$body->\{(persistence|network)\}[[:space:]]*=)' \
    $w35_sdk_files 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$w42_wire_hits" ]; then
    echo "FAIL: retired \"persistence\" wire key or Perl \$body->{network} (use \"multiplexer\" / \"network_mode\")"
    echo "$w42_wire_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 42-3: all 13 core SDKs must write "audit" to the POST /sessions payload,
# and Rust sync/async must read opts.service_resize, opts.clone_type, and opts.clone_ports.
w42_drop_hits=""
W42_POST_RE='["'"'"']POST["'"'"']'
W42_SESS_RE='["'"'"']/sessions["'"'"']'
W42_AUDIT_RE='([A-Za-z_][A-Za-z0-9_]*\[[[:space:]]*["'"'"':]audit["'"'"']?[[:space:]]*\]|(data|body|payload|req|request)\.audit)[[:space:]]*=|["'"'"']audit["'"'"'][[:space:]]*(=>|:)'
for f in \
    clients/python/sync/src/un.py \
    clients/python/async/src/un_async.py \
    clients/go/sync/src/un.go \
    clients/go/async/src/un_async.go \
    clients/javascript/sync/src/un.js \
    clients/javascript/async/src/un_async.js \
    clients/php/sync/src/un.php \
    clients/php/async/src/UnsandboxAsync.php \
    clients/ruby/sync/src/un.rb \
    clients/ruby/async/src/un_async.rb \
    clients/rust/sync/src/lib.rs \
    clients/rust/async/src/lib.rs \
    clients/swift/sync/src/un.swift; do
    [ -f "$f" ] || continue
    res=$(W42_POST="$W42_POST_RE" W42_SESS="$W42_SESS_RE" W42_AUDIT="$W42_AUDIT_RE" awk '
        BEGIN { post_re = ENVIRON["W42_POST"]; sess_re = ENVIRON["W42_SESS"]; audit_re = ENVIRON["W42_AUDIT"] }
        function iscomment(s) { return s ~ /^[[:space:]]*(\/\/|\/\*|#|;|\*)/ }
        { L[NR] = $0 }
        END {
            found_post = 0; has_audit = 0
            for (i = 1; i <= NR; i++) {
                if (iscomment(L[i])) continue
                if (L[i] ~ post_re && (L[i] ~ sess_re || (i < NR && L[i + 1] ~ sess_re))) {
                    found_post = 1
                    start = (i > 45 ? i - 45 : 1)
                    for (j = start; j <= i; j++) {
                        if (iscomment(L[j])) continue
                        if (L[j] ~ audit_re) { has_audit = 1; break }
                    }
                }
            }
            if (!found_post || !has_audit) print FILENAME ": POST /sessions payload never writes \"audit\""
        }' "$f")
    [ -n "$res" ] && w42_drop_hits="$w42_drop_hits$res
"
done
for rs_src in clients/rust/sync/src/lib.rs clients/rust/async/src/lib.rs; do
    [ -f "$rs_src" ] || continue
    for field in service_resize clone_type clone_ports; do
        res=$(W42_FIELD="$field" awk '
            BEGIN { f = ENVIRON["W42_FIELD"]; pat = "opts\\." f "([^A-Za-z0-9_]|$)"; asn = "opts\\." f "[[:space:]]*=([^=]|$)" }
            /^[[:space:]]*(\/\/|\/\*|\*)/ { next }
            $0 ~ pat && $0 !~ asn { found = 1 }
            END { if (!found) print FILENAME ": opts." f " is never read" }' "$rs_src")
        [ -n "$res" ] && w42_drop_hits="$w42_drop_hits$res
"
    done
done
if [ -n "$w42_drop_hits" ]; then
    echo "FAIL: core SDKs drop \"audit\" on POST /sessions or Rust drops service_resize/clone_type/clone_ports"
    printf '%s' "$w42_drop_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 42-4: FP image_spawn / imageSpawn in Elixir/Erlang/Haskell/OCaml must not
# emit unconditional leading commas before "bootstrap" or "network_mode".
w42_spawn_hits=""
W42_SPAWN_RE=',\\"(bootstrap|network_mode)\\"'
if [ -f "$ex_src" ]; then
    body=$(awk '
        /^[[:space:]]*def image_spawn\(/ { on = 1; print; next }
        on && /^[[:space:]]*(defp?|@[a-z_]+) / { exit }
        on { print }' "$ex_src")
    printf '%s\n' "$body" | grep -qE "$W42_SPAWN_RE" \
        && w42_spawn_hits="$w42_spawn_hits$ex_src: image_spawn emits unconditional leading comma before bootstrap/network_mode
"
fi
if [ -f "$erl_src" ]; then
    w39_indent_body "$erl_src" '^image_spawn\([^,]+,' | grep -qE "$W42_SPAWN_RE" \
        && w42_spawn_hits="$w42_spawn_hits$erl_src: image_spawn emits unconditional leading comma before bootstrap/network_mode
"
fi
if [ -f "$hs_src" ]; then
    w39_indent_body "$hs_src" '^imageSpawn[[:space:]]+[a-z]' | grep -qE "$W42_SPAWN_RE" \
        && w42_spawn_hits="$w42_spawn_hits$hs_src: imageSpawn emits unconditional leading comma before bootstrap/network_mode
"
fi
if [ -f "$ml_src" ]; then
    w39_indent_body "$ml_src" '^let image_spawn ' | grep -qE "$W42_SPAWN_RE" \
        && w42_spawn_hits="$w42_spawn_hits$ml_src: image_spawn emits unconditional leading comma before bootstrap/network_mode
"
fi
if [ -n "$w42_spawn_hits" ]; then
    echo "FAIL: FP image_spawn / imageSpawn builds invalid leading-comma JSON"
    printf '%s' "$w42_spawn_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 42-5: AWK wait_job must not use /"status":"([^"]+)"/ and must check
# "timeout" and "cancelled"; C execute_service_capture must check strcmp(status, "timeout").
w42_poll_hits=""
if [ -f "$awk_src" ]; then
    body=$(w39_brace_body "$awk_src" '^function wait_job\(')
    printf '%s\n' "$body" | grep -qF '/"status":"([^"]+)"/' \
        && w42_poll_hits="$w42_poll_hits$awk_src: wait_job uses naive /\"status\":\"([^\"]+)\"/ regex
"
    printf '%s\n' "$body" | grep -qF '"timeout"' \
        || w42_poll_hits="$w42_poll_hits$awk_src: wait_job never checks \"timeout\"
"
    printf '%s\n' "$body" | grep -qF '"cancelled"' \
        || w42_poll_hits="$w42_poll_hits$awk_src: wait_job never checks \"cancelled\"
"
fi
c_src=clients/c/src/un.c
if [ -f "$c_src" ]; then
    w39_brace_body "$c_src" '^static char\* execute_service_capture\(' \
        | grep -qE 'strcmp\([[:space:]]*status,[[:space:]]*"timeout"[[:space:]]*\)' \
        || w42_poll_hits="$w42_poll_hits$c_src: execute_service_capture never checks strcmp(status, \"timeout\")
"
fi
if [ -n "$w42_poll_hits" ]; then
    echo "FAIL: AWK wait_job / C execute_service_capture missing terminal status checks"
    printf '%s' "$w42_poll_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 42-6: Forth un.forth must not extract challenge_id with fragile grep -o regex.
w42_forth_hits=""
forth_src=clients/forth/sync/src/un.forth
if [ -f "$forth_src" ]; then
    w42_forth_hits=$(grep -nHE 'grep -o .*challenge_id.*\[\^' "$forth_src" 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
fi
if [ -n "$w42_forth_hits" ]; then
    echo "FAIL: Forth un.forth extracts challenge_id with fragile grep -o regex (use jq)"
    echo "$w42_forth_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 43-1: every primary SDK must expose /services/.../lock, /services/.../unlock,
# /snapshots/.../lock, /snapshots/.../unlock, and /snapshots/.../clone.
w43_route_missing=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    miss=""
    for pat in '/services/.*/lock' '/services/.*/unlock' '/snapshots/.*/lock' '/snapshots/.*/unlock' '/snapshots/.*/clone'; do
        grep -qE "$pat" "$f" 2>/dev/null || miss="${miss:+$miss, }$pat"
    done
    if [ -n "$miss" ]; then
        w43_route_missing="$w43_route_missing$f (missing $miss)
"
    fi
done
if [ -n "$w43_route_missing" ]; then
    echo "FAIL: primary SDK sources missing lock/unlock/snapshot-clone route parity"
    printf '%s' "$w43_route_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 43-2: every non-comment /boost (excluding /unboost) across primary SDKs
# must reference vcpu within [-15, +8] non-comment lines and never hardcode put("vcpu", 2).
w43_boost_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    res=$(awk '
        function iscomment(s) { return s ~ /^[[:space:]]*(\/\/|\/\*|#|;|--|\(\*|\*|%|\\|!|\{-|\*>|'"'"')/ }
        {
            if (iscomment($0)) next
            N[++n] = $0; LN[n] = NR
        }
        END {
            for (i = 1; i <= n; i++) {
                if (N[i] ~ /\/boost/ && N[i] !~ /\/unboost/) {
                    ok = 0
                    lo = (i - 15 > 1 ? i - 15 : 1)
                    hi = (i + 8 < n ? i + 8 : n)
                    for (j = lo; j <= hi; j++) {
                        if (N[j] ~ /vcpu/) { ok = 1; break }
                    }
                    if (!ok) print FILENAME ":" LN[i] ":" N[i]
                }
            }
        }' "$f" 2>/dev/null)
    [ -n "$res" ] && w43_boost_hits="$w43_boost_hits$res
"
done
w43_hardcode=$(grep -nHE 'put\("vcpu",[[:space:]]*2\)' $w35_sdk_files 2>/dev/null \
    | grep -vE -- "$COMMENT_LINE_PAT" || true)
[ -n "$w43_hardcode" ] && w43_boost_hits="$w43_boost_hits$w43_hardcode
"
if [ -n "$w43_boost_hits" ]; then
    echo "FAIL: session /boost ignores vcpu or hardcodes put(\"vcpu\", 2)"
    printf '%s' "$w43_boost_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 43-3: Java serviceSnapshot accepts boolean hot and CLI redeployId forwards
# bootstrap; .NET/C# CLI ServiceRedeploy forwards ServiceBootstrapFile; Rust
# redeploy_service uses parse_service_response and CLI forwards service_bootstrap;
# Fortran redeploy does not hardcode BODY="{}".
w43_redeploy_hits=""
for jf in clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java; do
    [ -f "$jf" ] || continue
    awk '
        /serviceSnapshot\(/ && $0 !~ /^[[:space:]]*(\/\/|\*)/ { on = 1; d = 0; seen = 0 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if (seen && d <= 0) on = 0
        }' "$jf" 2>/dev/null | grep -qE 'boolean[[:space:]]+hot' \
        || w43_redeploy_hits="$w43_redeploy_hits$jf: serviceSnapshot missing boolean hot parameter
"
    awk '
        !on && /if \(redeployId != null\)/ { on = 1; sub(/^[[:space:]]*\}/, "") }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if ((seen && d <= 0) || ++n > 120) exit
        }' "$jf" 2>/dev/null | grep -qF 'bootstrap' \
        || w43_redeploy_hits="$w43_redeploy_hits$jf: CLI redeployId never references bootstrap
"
done
for cs in clients/dotnet/sync/src/Un.cs clients/dotnet/async/src/Un.cs clients/csharp/sync/src/Un.cs; do
    [ -f "$cs" ] || continue
    w39_brace_body "$cs" 'if \(args\.ServiceRedeploy != null\)' | grep -qF 'ServiceBootstrapFile' \
        || w43_redeploy_hits="$w43_redeploy_hits$cs: CLI ServiceRedeploy never references ServiceBootstrapFile
"
done
for rs in clients/rust/sync/src/lib.rs clients/rust/async/src/lib.rs; do
    [ -f "$rs" ] || continue
    awk '
        /^pub (async )?fn redeploy_service(_with_options)?\(/ { on = 1; d = 0; seen = 0 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if (seen && d <= 0) on = 0
        }' "$rs" 2>/dev/null | grep -qF 'parse_service_response' \
        || w43_redeploy_hits="$w43_redeploy_hits$rs: redeploy_service does not call parse_service_response
"
    w39_brace_body "$rs" 'opts\.service_redeploy[[:space:]]*\{' | grep -qF 'service_bootstrap' \
        || w43_redeploy_hits="$w43_redeploy_hits$rs: CLI service_redeploy never references service_bootstrap
"
done
if [ -f clients/fortran/sync/src/un.f90 ]; then
    awk '
        /trim\(operation\) == '\''redeploy'\''/ { on = 1; print; next }
        on && /^[[:space:]]*(else if \(|end if)/ { exit }
        on { print }' clients/fortran/sync/src/un.f90 2>/dev/null \
        | grep -vE '^[[:space:]]*!' | grep -qF 'BODY="{}"' \
        && w43_redeploy_hits="${w43_redeploy_hits}clients/fortran/sync/src/un.f90: redeploy hardcodes BODY=\"{}\"
"
fi
if [ -n "$w43_redeploy_hits" ]; then
    echo "FAIL: Java/C#/.NET/Rust/Fortran snapshot hot or service redeploy bootstrap regression"
    printf '%s' "$w43_redeploy_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 43-4: V image --spawn and Zig image --spawn/--clone must not emit
# unconditional empty "name":"" JSON fields.
w43_name_hits=""
if [ -f clients/v/sync/src/un.v ]; then
    w39_brace_body clients/v/sync/src/un.v 'if spawn_id != '\'''\''[[:space:]]*\{' \
        | grep -qF '{"name":"${escape_json(name)}"' \
        && w43_name_hits="${w43_name_hits}clients/v/sync/src/un.v: spawn_id unconditionally emits {\"name\":\"\${escape_json(name)}\"
"
fi
if [ -f clients/zig/sync/src/un.zig ]; then
    res=$(grep -nHF 'appendJsonField(&body, false, "name", name orelse "")' clients/zig/sync/src/un.zig 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$res" ] && w43_name_hits="$w43_name_hits$res
"
fi
if [ -n "$w43_name_hits" ]; then
    echo "FAIL: V or Zig unconditionally emits empty \"name\":\"\" in image spawn/clone"
    printf '%s' "$w43_name_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 43-5: AWK service_unlock must check non-2xx HTTP status (http_code + 0 < 200).
w43_awk_hits=""
if [ -f "$awk_src" ]; then
    w39_brace_body "$awk_src" '^function service_unlock\(' | grep -qF 'http_code + 0 < 200' \
        || w43_awk_hits="$awk_src: service_unlock missing non-2xx http_code + 0 < 200 check
"
fi
if [ -n "$w43_awk_hits" ]; then
    echo "FAIL: AWK service_unlock ignores non-2xx HTTP status"
    printf '%s' "$w43_awk_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 43-6: Zig CLI must expose the snapshot subcommand.
w43_zig_hits=""
if [ -f clients/zig/sync/src/un.zig ]; then
    grep -qF 'mem.eql(u8, args[1], "snapshot")' clients/zig/sync/src/un.zig 2>/dev/null \
        || w43_zig_hits="clients/zig/sync/src/un.zig: missing CLI snapshot subcommand
"
fi
if [ -n "$w43_zig_hits" ]; then
    echo "FAIL: Zig CLI missing snapshot subcommand"
    printf '%s' "$w43_zig_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 44-1: zero retired "bootstrap_url" wire key across primary SDKs, and
# Java Un.java spawnFromImage guards data.put("name", name) with if (name != null.
w44_burl_hits=$(grep -nHE '(data|body|payload)\[[[:space:]]*["'\'']bootstrap_url["'\''][[:space:]]*\][[:space:]]*=|\.put\([[:space:]]*"bootstrap_url"[[:space:]]*,' \
    $w35_sdk_files 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -f clients/java/sync/src/Un.java ]; then
    w44_java_spawn=$(w39_brace_body clients/java/sync/src/Un.java 'public static Map<String, Object> spawnFromImage\(')
    printf '%s\n' "$w44_java_spawn" | grep -qE 'if[[:space:]]*\([[:space:]]*name[[:space:]]*!=[[:space:]]*null' \
        || w44_burl_hits="${w44_burl_hits:+$w44_burl_hits
}clients/java/sync/src/Un.java: spawnFromImage does not guard data.put(\"name\", name) with if (name != null"
fi
if [ -n "$w44_burl_hits" ]; then
    echo "FAIL: retired \"bootstrap_url\" wire key or unguarded Un.java spawnFromImage name"
    printf '%s\n' "$w44_burl_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 44-2: all 51 primary SDKs must expose --hot, --freeze, --unfreeze, --logs.
w44_flag_missing=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    miss=""
    for tok in '--hot' '--freeze' '--unfreeze' '--logs'; do
        grep -qF -- "$tok" "$f" 2>/dev/null || miss="${miss:+$miss, }$tok"
    done
    if [ -n "$miss" ]; then
        w44_flag_missing="$w44_flag_missing$f (missing $miss)
"
    fi
done
if [ -n "$w44_flag_missing" ]; then
    echo "FAIL: primary SDK sources missing --hot / --freeze / --unfreeze / --logs CLI parity"
    printf '%s' "$w44_flag_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 44-3: Swift serviceSnapshot must not hardcode "hot": false and CLI must
# pass hot:; PHP sync & async CLI serviceSnapshot must pass ['hot'].
w44_snap_hits=""
if [ -f clients/swift/sync/src/un.swift ]; then
    w39_brace_body clients/swift/sync/src/un.swift '^func serviceSnapshot\(' \
        | grep -qE '"hot"[[:space:]]*:[[:space:]]*false' \
        && w44_snap_hits="${w44_snap_hits}clients/swift/sync/src/un.swift: serviceSnapshot hardcodes \"hot\": false
"
    grep -E 'serviceSnapshot\([[:space:]]*snapshotId,' clients/swift/sync/src/un.swift 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" | grep -qF 'hot:' \
        || w44_snap_hits="${w44_snap_hits}clients/swift/sync/src/un.swift: CLI serviceSnapshot(snapshotId, ...) does not pass hot:
"
fi
for pf in clients/php/sync/src/un.php clients/php/async/src/UnsandboxAsync.php; do
    [ -f "$pf" ] || continue
    w39_brace_body "$pf" "if \\(\\\$serviceOpts\\['snapshot'\\]\\)" \
        | grep -qF "['hot']" \
        || w44_snap_hits="$w44_snap_hits$pf: CLI serviceSnapshot does not pass ['hot']
"
done
if [ -n "$w44_snap_hits" ]; then
    echo "FAIL: Swift or PHP CLI serviceSnapshot drops hot option"
    printf '%s' "$w44_snap_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 44-4: PHP sync & async redeployService and CLI redeploy must reference
# 'bootstrap'; Forth : service-redeploy and Prolog service_redeploy( must not
# hardcode BODY='{}'.
w44_redeploy_hits=""
for pf in clients/php/sync/src/un.php clients/php/async/src/UnsandboxAsync.php; do
    [ -f "$pf" ] || continue
    w39_brace_body "$pf" 'public function redeployService\(' | grep -qF "'bootstrap'" \
        || w44_redeploy_hits="$w44_redeploy_hits$pf: redeployService never references 'bootstrap'
"
    w39_brace_body "$pf" "if \\(\\\$serviceOpts\\['redeploy'\\]\\)" | grep -qF "'bootstrap'" \
        || w44_redeploy_hits="$w44_redeploy_hits$pf: CLI redeploy never references 'bootstrap'
"
done
if [ -f "$forth_src" ]; then
    w44_forth_rd=$(awk '
        /^: service-redeploy([[:space:]]|$)/ { on = 1 }
        on { print }
        on && /^[[:space:]]*;[[:space:]]*$/ { exit }
    ' "$forth_src" 2>/dev/null | grep -vE '^[[:space:]]*\\')
    if printf '%s\n' "$w44_forth_rd" | grep -qE 's\\" BODY='\''\{\}'\''"' \
        || ! printf '%s\n' "$w44_forth_rd" | grep -qi 'bootstrap'; then
        w44_redeploy_hits="$w44_redeploy_hits$forth_src: service-redeploy hardcodes BODY='{}'
"
    fi
fi
prolog_src=clients/prolog/sync/src/un.pro
if [ -f "$prolog_src" ]; then
    w44_prolog_rd=$(awk '
        /^service_redeploy\(/ { on = 1; print; next }
        on && /^[^[:space:]]/ { on = 0 }
        on { print }
    ' "$prolog_src" 2>/dev/null | grep -vE '^[[:space:]]*%')
    if printf '%s\n' "$w44_prolog_rd" | grep -qE "'BODY=\\\\?'\\{\\}\\\\?';[[:space:]]*TIMESTAMP=" \
        || ! printf '%s\n' "$w44_prolog_rd" | grep -qi 'bootstrap'; then
        w44_redeploy_hits="$w44_redeploy_hits$prolog_src: service_redeploy hardcodes BODY='{}'
"
    fi
fi
if [ -n "$w44_redeploy_hits" ]; then
    echo "FAIL: PHP/Forth/Prolog service redeploy drops bootstrap or hardcodes BODY='{}'"
    printf '%s' "$w44_redeploy_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 44-5: AWK snapshot_unlock checks non-2xx HTTP status and CLI service
# --resize accepts "--vcpu".
w44_awk_hits=""
if [ -f "$awk_src" ]; then
    w39_brace_body "$awk_src" '^function snapshot_unlock\(' | grep -qF 'http_code + 0 < 200' \
        || w44_awk_hits="$w44_awk_hits$awk_src: snapshot_unlock missing non-2xx http_code + 0 < 200 check
"
    awk '
        !on && /ARGV\[2\] == "--resize"/ { on = 1; print; next }
        on && /^[[:space:]]*\}[[:space:]]*else([[:space:]]|$)/ && d == 0 { exit }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c
            if (d < 0 || ++n > 60) exit
        }' "$awk_src" 2>/dev/null | grep -qF '"--vcpu"' \
        || w44_awk_hits="$w44_awk_hits$awk_src: CLI service --resize does not accept \"--vcpu\"
"
fi
if [ -n "$w44_awk_hits" ]; then
    echo "FAIL: AWK snapshot_unlock non-2xx check or service --resize --vcpu missing"
    printf '%s' "$w44_awk_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 44-6: Zig service --name emits "vcpu" and Bash cmd_session handles --vcpu.
w44_zig_bash_hits=""
if [ -f clients/zig/sync/src/un.zig ]; then
    awk '
        !on && /else if \(name\) \|n\| \{/ { on = 1; print; next }
        on && /^[[:space:]]*\}([[:space:]]*else([[:space:]]|$)|[[:space:]]*$)/ && d == 0 { exit }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c
            if (d < 0 || ++n > 160) exit
        }' clients/zig/sync/src/un.zig 2>/dev/null | grep -qE '\\?"vcpu\\?"' \
        || w44_zig_bash_hits="${w44_zig_bash_hits}clients/zig/sync/src/un.zig: service --name never emits \"vcpu\"
"
fi
if [ -f clients/bash/sync/src/un.sh ]; then
    w39_brace_body clients/bash/sync/src/un.sh '^cmd_session\(\)' | grep -qF -- '--vcpu' \
        || w44_zig_bash_hits="${w44_zig_bash_hits}clients/bash/sync/src/un.sh: cmd_session does not handle --vcpu
"
fi
if [ -n "$w44_zig_bash_hits" ]; then
    echo "FAIL: Zig service --name missing \"vcpu\" or Bash cmd_session missing --vcpu"
    printf '%s' "$w44_zig_bash_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 45-1: all 51 primary SDKs must expose --env, --env-file, --shell.
w45_flag_missing=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    miss=""
    for tok in '--env' '--env-file' '--shell'; do
        grep -qF -- "$tok" "$f" 2>/dev/null || miss="${miss:+$miss, }$tok"
    done
    if [ -n "$miss" ]; then
        w45_flag_missing="$w45_flag_missing$f (missing $miss)
"
    fi
done
if [ -n "$w45_flag_missing" ]; then
    echo "FAIL: primary SDK sources missing --env / --env-file / --shell CLI parity"
    printf '%s' "$w45_flag_missing" | sed 's/^/    /'
    fail=1
fi

# Wave 45-2: non-2xx HTTP failure gates in Bash (api_request + image_transfer
# sudo), AWK (un_curl), Forth (curl-fn), and Prolog (hmac_prelude curl()).
w45_http_hits=""
if [ -f clients/bash/sync/src/un.sh ]; then
    w45_bash_req=$(w39_brace_body clients/bash/sync/src/un.sh '^api_request\(\)')
    if ! printf '%s\n' "$w45_bash_req" | grep -qF 'http_code' \
        || ! ( (printf '%s\n' "$w45_bash_req" | grep -qE '(-lt|<)[[:space:]]*200' \
                && printf '%s\n' "$w45_bash_req" | grep -qE '(-ge|>=)[[:space:]]*300') \
            || printf '%s\n' "$w45_bash_req" | grep -qE '2\[0-9\]\[0-9\]|2\?\?' ); then
        w45_http_hits="${w45_http_hits}clients/bash/sync/src/un.sh: api_request missing non-2xx http_code (< 200 / >= 300) check
"
    fi
    w39_brace_body clients/bash/sync/src/un.sh '^image_transfer\(\)' | grep -qF 'api_request_with_sudo' \
        || w45_http_hits="${w45_http_hits}clients/bash/sync/src/un.sh: image_transfer does not use api_request_with_sudo
"
fi
if [ -f "$awk_src" ]; then
    awk '
        !on && /CURL[[:space:]]*=[[:space:]]*"un_curl\(/ { on = 1 }
        on { print }
        on && /un_curl"/ { exit }
    ' "$awk_src" 2>/dev/null | grep -qE '2\[0-9\]\[0-9\]|2\?\?' \
        || w45_http_hits="$w45_http_hits$awk_src: un_curl missing non-2xx (2[0-9][0-9] / 2??) check
"
fi
if [ -f "$forth_src" ]; then
    awk '
        /^: curl-fn([[:space:]]|$)/ { on = 1 }
        on { print }
        on && /^[[:space:]]*;[[:space:]]*$/ { exit }
    ' "$forth_src" 2>/dev/null | grep -vE '^[[:space:]]*\\' | grep -qE '2\[0-9\]\[0-9\]|2\?\?' \
        || w45_http_hits="$w45_http_hits$forth_src: curl-fn missing non-2xx (2[0-9][0-9] / 2??) check
"
fi
if [ -f "$prolog_src" ]; then
    awk '
        /^hmac_prelude\(/ { in_p = 1 }
        in_p && /curl\(\)[[:space:]]*\{/ { on = 1 }
        on && /un_exec_resolve\(\)/ { exit }
        on { print }
        in_p && /^[^[:space:]%]/ && !/^hmac_prelude\(/ { exit }
    ' "$prolog_src" 2>/dev/null | grep -vE '^[[:space:]]*%' | grep -qE '2\[0-9\]\[0-9\]|2\?\?' \
        || w45_http_hits="$w45_http_hits$prolog_src: hmac_prelude curl() missing non-2xx (2[0-9][0-9] / 2??) check
"
fi
if [ -n "$w45_http_hits" ]; then
    echo "FAIL: Bash/AWK/Forth/Prolog missing non-2xx HTTP failure gate or image_transfer sudo"
    printf '%s' "$w45_http_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 45-3: Lua CLI must not discard return values of destructive/lifecycle
# Un.* calls via bare unguarded statements.
w45_lua_hits=""
if [ -f clients/lua/sync/src/un.lua ]; then
    w45_lua_hits=$(grep -nE '^[[:space:]]*Un\.(service_destroy|session_destroy|snapshot_delete|service_freeze|service_unfreeze|session_freeze|session_unfreeze|snapshot_restore)\(' clients/lua/sync/src/un.lua 2>/dev/null || true)
fi
if [ -n "$w45_lua_hits" ]; then
    echo "FAIL: clients/lua/sync/src/un.lua has bare/unguarded Un.* lifecycle calls"
    printf '%s\n' "$w45_lua_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 45-4: Java sync & async createService( must emit "vcpu", and Java async
# createService( must emit "input_files".
w45_java_hits=""
for jf in clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java; do
    [ -f "$jf" ] || continue
    w45_java_cs=$(awk '
        !on && /public static .* createService\(/ && $0 !~ /;[[:space:]]*$/ { on = 1; d = 0; seen = 0 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if (seen && d <= 0) { on = 0 }
        }' "$jf" 2>/dev/null)
    printf '%s\n' "$w45_java_cs" | grep -qF '"vcpu"' \
        || w45_java_hits="$w45_java_hits$jf: createService( never emits \"vcpu\"
"
    if [ "$jf" = "clients/java/async/src/UnsandboxAsync.java" ]; then
        printf '%s\n' "$w45_java_cs" | grep -qF '"input_files"' \
            || w45_java_hits="$w45_java_hits$jf: createService( never emits \"input_files\"
"
    fi
done
if [ -n "$w45_java_hits" ]; then
    echo "FAIL: Java createService( missing \"vcpu\" or \"input_files\""
    printf '%s' "$w45_java_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 45-5: --vcpu CLI parsing in Raku (cmd-service), V (service parser),
# Perl (no bare elsif ($arg eq '-v') {), and D (no split --vcpu -> resizeVcpu).
w45_vcpu_hits=""
if [ -f clients/raku/sync/src/un.raku ]; then
    w39_brace_body clients/raku/sync/src/un.raku '^sub cmd-service\(' \
        | grep -qE "when[[:space:]].*'--vcpu'" \
        || w45_vcpu_hits="${w45_vcpu_hits}clients/raku/sync/src/un.raku: cmd-service does not match '--vcpu'
"
fi
if [ -f clients/v/sync/src/un.v ]; then
    w39_brace_body clients/v/sync/src/un.v "if args\\[1\\] == 'service'" \
        | grep -qF "'--vcpu'" \
        || w45_vcpu_hits="${w45_vcpu_hits}clients/v/sync/src/un.v: service parser does not match '--vcpu'
"
fi
if [ -f clients/perl/sync/src/un.pl ]; then
    if grep -qE "elsif[[:space:]]*\([[:space:]]*\\\$arg[[:space:]]+eq[[:space:]]+'-v'[[:space:]]*\)[[:space:]]*\{" clients/perl/sync/src/un.pl 2>/dev/null; then
        w45_vcpu_hits="${w45_vcpu_hits}clients/perl/sync/src/un.pl: bare elsif (\$arg eq '-v') { without '--vcpu'
"
    fi
fi
if [ -f clients/d/sync/src/un.d ]; then
    if grep -qE 'args\[i\][[:space:]]*==[[:space:]]*"--vcpu".*resizeVcpu[[:space:]]*=' clients/d/sync/src/un.d 2>/dev/null; then
        w45_vcpu_hits="${w45_vcpu_hits}clients/d/sync/src/un.d: split args[i] == \"--vcpu\" -> resizeVcpu =
"
    fi
fi
if [ -n "$w45_vcpu_hits" ]; then
    echo "FAIL: Raku/V/Perl/D --vcpu CLI parsing incomplete or split"
    printf '%s' "$w45_vcpu_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 45-6: Bash service_create() emits vcpu and Tcl service_create emits "vcpu".
w45_sc_hits=""
if [ -f clients/bash/sync/src/un.sh ]; then
    w39_brace_body clients/bash/sync/src/un.sh '^service_create\(\)' \
        | grep -qE '\{[[:space:]]*vcpu[[:space:]]*:|"vcpu"' \
        || w45_sc_hits="${w45_sc_hits}clients/bash/sync/src/un.sh: service_create() never emits vcpu
"
fi
if [ -f clients/tcl/sync/src/un.tcl ]; then
    awk '
        /^[[:space:]]*proc service_create[[:space:]]/ { on = 1; print; next }
        on && /^[[:space:]]*proc[[:space:]]/ { exit }
        on { print }
        on && /^    \}[[:space:]]*$/ { exit }
    ' clients/tcl/sync/src/un.tcl 2>/dev/null | grep -qE '\\?"vcpu\\?"' \
        || w45_sc_hits="${w45_sc_hits}clients/tcl/sync/src/un.tcl: service_create never emits \"vcpu\"
"
fi
if [ -n "$w45_sc_hits" ]; then
    echo "FAIL: Bash or Tcl service_create missing vcpu field"
    printf '%s' "$w45_sc_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 46-1: zero retired "ephemeral" snapshot wire keys across all 51 primary SDKs.
w46_ephemeral_hits=$(grep -nHE '["'\'']ephemeral["'\''][[:space:]]*(:|=>)|\.put\([[:space:]]*["'\'']ephemeral["'\''][[:space:]]*,|(data|body|payload)\[[[:space:]]*["'\'']ephemeral["'\''][[:space:]]*\][[:space:]]*=|\{[[:space:]]*ephemeral[[:space:]]*([,}:])|,[[:space:]]*ephemeral[[:space:]]*[,}]' \
    $w35_sdk_files 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
if [ -n "$w46_ephemeral_hits" ]; then
    echo "FAIL: retired \"ephemeral\" snapshot wire key found in primary SDK sources"
    printf '%s\n' "$w46_ephemeral_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 46-2: Perl _cli_http_exit must not guard unless $code == 402, CLI
# redeploy must reference bootstrap_file, and service_redeploy must reference
# bootstrap_content.
w46_perl_hits=""
if [ -f clients/perl/sync/src/un.pl ]; then
    w39_brace_body clients/perl/sync/src/un.pl '^sub _cli_http_exit' \
        | grep -vE '^[[:space:]]*#' \
        | grep -qE 'unless[[:space:]]+\$code[[:space:]]*==[[:space:]]*402' \
        && w46_perl_hits="${w46_perl_hits}clients/perl/sync/src/un.pl: _cli_http_exit guards unless \$code == 402
"
    w39_brace_body clients/perl/sync/src/un.pl 'if \(\$options->\{redeploy\}\)' \
        | grep -qF 'bootstrap_file' \
        || w46_perl_hits="${w46_perl_hits}clients/perl/sync/src/un.pl: CLI if (\$options->{redeploy}) never references bootstrap_file
"
    w39_brace_body clients/perl/sync/src/un.pl '^sub service_redeploy' \
        | grep -qF 'bootstrap_content' \
        || w46_perl_hits="${w46_perl_hits}clients/perl/sync/src/un.pl: sub service_redeploy never references bootstrap_content
"
fi
if [ -n "$w46_perl_hits" ]; then
    echo "FAIL: Perl _cli_http_exit or service redeploy bootstrap_file/bootstrap_content regression"
    printf '%s' "$w46_perl_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 46-3: COBOL SERVICE-REDEPLOY. neither hardcodes BODY='{}' nor omits
# bootstrap, un.cob exports UN_BOOT_FILE, and SERVICE-CREATE. emits
# bootstrap_content and input_files.
w46_cobol_hits=""
if [ -f clients/cobol/sync/src/un.cob ]; then
    w46_cob_rd=$(awk '
        /^[[:space:]]*SERVICE-REDEPLOY\.[[:space:]]*$/ { on = 1; print; next }
        on && /^       [A-Z0-9-]+\.[[:space:]]*$/ { exit }
        on { print }
    ' clients/cobol/sync/src/un.cob 2>/dev/null | grep -vE '^[[:space:]]*\*>')
    if printf '%s\n' "$w46_cob_rd" | grep -qF "BODY='{}'" \
        || ! printf '%s\n' "$w46_cob_rd" | grep -qi 'bootstrap'; then
        w46_cobol_hits="${w46_cobol_hits}clients/cobol/sync/src/un.cob: SERVICE-REDEPLOY. hardcodes BODY='{}' or omits bootstrap
"
    fi
    grep -qF 'UN_BOOT_FILE' clients/cobol/sync/src/un.cob 2>/dev/null \
        || w46_cobol_hits="${w46_cobol_hits}clients/cobol/sync/src/un.cob: missing UN_BOOT_FILE export
"
    w46_cob_sc=$(awk '
        /^[[:space:]]*SERVICE-CREATE\.[[:space:]]*$/ { on = 1; print; next }
        on && /^       [A-Z0-9-]+\.[[:space:]]*$/ { exit }
        on { print }
    ' clients/cobol/sync/src/un.cob 2>/dev/null | grep -vE '^[[:space:]]*\*>')
    for tok in bootstrap_content input_files; do
        printf '%s\n' "$w46_cob_sc" | grep -qF "$tok" \
            || w46_cobol_hits="${w46_cobol_hits}clients/cobol/sync/src/un.cob: SERVICE-CREATE. never emits $tok
"
    done
fi
if [ -n "$w46_cobol_hits" ]; then
    echo "FAIL: COBOL SERVICE-REDEPLOY. or SERVICE-CREATE. bootstrap/input_files regression"
    printf '%s' "$w46_cobol_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 46-4: Fortran handle_service create block emits ports, network_mode,
# and input_files.
w46_fortran_hits=""
if [ -f clients/fortran/sync/src/un.f90 ]; then
    w46_f90_sc=$(awk '
        /subroutine handle_service\(/ { in_hs = 1 }
        in_hs && !on && /trim\(operation\) == '\''create'\''/ { on = 1; depth = 0; print; next }
        on {
            if (depth == 0 && /^[[:space:]]*(else([[:space:]]|$)|end if)/) exit
            print
            if (/^[[:space:]]*if[[:space:]]*\(.*\)[[:space:]]*then([[:space:]]|$)/) depth++
            else if (/^[[:space:]]*end[[:space:]]+if([[:space:]]|$)/) depth--
        }
        in_hs && /end subroutine handle_service/ { exit }
    ' clients/fortran/sync/src/un.f90 2>/dev/null | grep -vE '^[[:space:]]*!')
    printf '%s\n' "$w46_f90_sc" | grep -qE '(ports|"ports")[[:space:]]*:' \
        || w46_fortran_hits="${w46_fortran_hits}clients/fortran/sync/src/un.f90: handle_service create never emits ports
"
    for tok in network_mode input_files; do
        printf '%s\n' "$w46_f90_sc" | grep -qF "$tok" \
            || w46_fortran_hits="${w46_fortran_hits}clients/fortran/sync/src/un.f90: handle_service create never emits $tok
"
    done
fi
if [ -n "$w46_fortran_hits" ]; then
    echo "FAIL: Fortran handle_service create missing ports, network_mode, or input_files"
    printf '%s' "$w46_fortran_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 46-5: Go sync & async redeploy bootstrapFile/inputFiles, JS async
# redeploy opts.files, PowerShell redeploy --bootstrap-file and service/session
# create "vcpu" & "network_mode".
w46_multi_hits=""
for gf in clients/go/sync/src/un.go clients/go/async/src/un_async.go; do
    [ -f "$gf" ] || continue
    w46_go_rd=$(w39_brace_body "$gf" 'if fs\.redeploy != ""')
    printf '%s\n' "$w46_go_rd" | grep -qF 'bootstrapFile' \
        || w46_multi_hits="$w46_multi_hits$gf: if fs.redeploy != \"\" never references bootstrapFile
"
    if [ "$gf" = "clients/go/async/src/un_async.go" ]; then
        printf '%s\n' "$w46_go_rd" | grep -qF 'inputFiles' \
            || w46_multi_hits="$w46_multi_hits$gf: if fs.redeploy != \"\" never references inputFiles
"
    fi
done
if [ -f clients/javascript/async/src/un_async.js ]; then
    w39_brace_body clients/javascript/async/src/un_async.js 'if \(opts\.redeploy\)' \
        | grep -qF 'opts.files' \
        || w46_multi_hits="${w46_multi_hits}clients/javascript/async/src/un_async.js: if (opts.redeploy) never references opts.files
"
fi
if [ -f clients/powershell/sync/src/un.ps1 ]; then
    w39_brace_body clients/powershell/sync/src/un.ps1 'if \(\$CmdArgs -contains "--redeploy"\)' \
        | grep -qF -- '--bootstrap-file' \
        || w46_multi_hits="${w46_multi_hits}clients/powershell/sync/src/un.ps1: if (\$CmdArgs -contains \"--redeploy\") never references --bootstrap-file
"
    w46_ps_svc=$(w39_brace_body clients/powershell/sync/src/un.ps1 'if \(\$CmdArgs -contains "--name"\)')
    for tok in '"vcpu"' '"network_mode"'; do
        printf '%s\n' "$w46_ps_svc" | grep -qF "$tok" \
            || w46_multi_hits="${w46_multi_hits}clients/powershell/sync/src/un.ps1: if (\$CmdArgs -contains \"--name\") never emits $tok
"
    done
    w46_ps_sess=$(awk '
        !on && /# Create session/ { on = 1 }
        on { print }
        on && /^\}[[:space:]]*$/ { exit }
    ' clients/powershell/sync/src/un.ps1 2>/dev/null)
    for tok in '"vcpu"' '"network_mode"'; do
        printf '%s\n' "$w46_ps_sess" | grep -qF "$tok" \
            || w46_multi_hits="${w46_multi_hits}clients/powershell/sync/src/un.ps1: # Create session never emits $tok
"
    done
fi
if [ -n "$w46_multi_hits" ]; then
    echo "FAIL: Go/JS-async/PowerShell redeploy or create vcpu/network_mode regression"
    printf '%s' "$w46_multi_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 46-6: Zig image publish omits empty name, Crystal service & session
# create emit "vcpu", Bash service_create emits network_mode and cmd_snapshot
# handles --clone.
w46_u4_hits=""
if [ -f clients/zig/sync/src/un.zig ]; then
    res=$(grep -nHF 'appendJsonField(&body, true, "name", name orelse "")' clients/zig/sync/src/un.zig 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$res" ] && w46_u4_hits="$w46_u4_hits$res
"
fi
if [ -f clients/crystal/sync/src/un.cr ]; then
    awk '
        !on && /# Create new service/ { on = 1 }
        on { print }
        on && /^end[[:space:]]*$/ { exit }
    ' clients/crystal/sync/src/un.cr 2>/dev/null | grep -qF '"vcpu"' \
        || w46_u4_hits="${w46_u4_hits}clients/crystal/sync/src/un.cr: # Create new service never emits \"vcpu\"
"
    awk '
        !on && /# Create new session/ { on = 1 }
        on { print }
        on && /^end[[:space:]]*$/ { exit }
    ' clients/crystal/sync/src/un.cr 2>/dev/null | grep -qF '"vcpu"' \
        || w46_u4_hits="${w46_u4_hits}clients/crystal/sync/src/un.cr: # Create new session never emits \"vcpu\"
"
fi
if [ -f clients/bash/sync/src/un.sh ]; then
    w39_brace_body clients/bash/sync/src/un.sh '^service_create\(\)' \
        | grep -qF 'network_mode' \
        || w46_u4_hits="${w46_u4_hits}clients/bash/sync/src/un.sh: service_create() never emits network_mode
"
    w39_brace_body clients/bash/sync/src/un.sh '^cmd_snapshot\(\)' \
        | grep -qF -- '--clone' \
        || w46_u4_hits="${w46_u4_hits}clients/bash/sync/src/un.sh: cmd_snapshot() does not handle --clone
"
fi
if [ -n "$w46_u4_hits" ]; then
    echo "FAIL: Zig image publish name, Crystal vcpu, or Bash service_create/cmd_snapshot regression"
    printf '%s' "$w46_u4_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 47-1: all 51 primary SDKs expose --grant, --revoke, --trusted, --public,
# and --output (word-bounded so --grant-access / --output-dir do not mask them).
w47_parity_missing=""
for f in $w35_sdk_files; do
    for tok in --grant --revoke --trusted --public --output; do
        grep -qE -- "(^|[^A-Za-z0-9_-])${tok}([^A-Za-z0-9_-]|$)" "$f" 2>/dev/null \
            || w47_parity_missing="$w47_parity_missing$f (no $tok)
"
    done
done
if [ -n "$w47_parity_missing" ]; then
    echo "FAIL: primary SDK missing --grant, --revoke, --trusted, --public, or --output"
    printf '%s' "$w47_parity_missing" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 47-2: Zig has zero unguarded -k -> public_key = overwrites, session emits
# network_mode, redeploy calls buildInputFilesJson, and -o/--output sets
# return_artifact = true.
w47_zig_hits=""
if [ -f clients/zig/sync/src/un.zig ]; then
    w47_zig_k=$(awk '
        /mem\.eql\(u8, args\[i\], "-k"\)/ { in_k = 1; d = 1; next }
        in_k {
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c
            if (d <= 0) { in_k = 0; next }
            if (d == 1 && /public_key[[:space:]]*=/ && !/^[[:space:]]*\/\// && !/if[[:space:]]*\(/) {
                print "clients/zig/sync/src/un.zig:" NR ": unguarded -k public_key overwrite"
            }
        }
    ' clients/zig/sync/src/un.zig 2>/dev/null)
    [ -n "$w47_zig_k" ] && w47_zig_hits="${w47_zig_hits}${w47_zig_k}
"
    w39_brace_body clients/zig/sync/src/un.zig 'if \(mem\.eql\(u8, args\[1\], "session"\)\)' \
        | grep -qF 'network_mode' \
        || w47_zig_hits="${w47_zig_hits}clients/zig/sync/src/un.zig: session CLI block never emits network_mode
"
    awk '
        /else if \(redeploy\) \|redeploy_id\|/ { on = 1; d = 1; print; next }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c
            if (d <= 0) exit
        }
    ' clients/zig/sync/src/un.zig 2>/dev/null | grep -qF 'buildInputFilesJson' \
        || w47_zig_hits="${w47_zig_hits}clients/zig/sync/src/un.zig: redeploy block never calls buildInputFilesJson
"
    awk '
        /else if \(.*mem\.eql\(u8, arg, "-o"\)/ { on = 1; d = 1; print; next }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c
            if (d <= 0) exit
        }
    ' clients/zig/sync/src/un.zig 2>/dev/null | grep -qE 'return_artifact[[:space:]]*=[[:space:]]*true' \
        || w47_zig_hits="${w47_zig_hits}clients/zig/sync/src/un.zig: -o/--output block never sets return_artifact = true
"
fi
if [ -n "$w47_zig_hits" ]; then
    echo "FAIL: Zig -k guard, session network_mode, redeploy input_files, or -o/--output return_artifact regression"
    printf '%s' "$w47_zig_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 47-3: Fortran handle_languages checks if (stat /= 0) after execute_command_line.
w47_f90_hits=""
if [ -f clients/fortran/sync/src/un.f90 ]; then
    awk '
        /subroutine handle_languages\(/ { in_hl = 1; next }
        in_hl && /end subroutine handle_languages/ { exit }
        in_hl && /call execute_command_line\(/ { after_exec = 1; next }
        after_exec { print }
    ' clients/fortran/sync/src/un.f90 2>/dev/null \
        | grep -vE '^[[:space:]]*!' \
        | grep -qE 'if[[:space:]]*\([[:space:]]*stat[[:space:]]*/=[[:space:]]*0[[:space:]]*\)' \
        || w47_f90_hits="clients/fortran/sync/src/un.f90: handle_languages missing if (stat /= 0) after call execute_command_line(
"
fi
if [ -n "$w47_f90_hits" ]; then
    echo "FAIL: Fortran handle_languages missing exit status check"
    printf '%s' "$w47_f90_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 47-4: Java sync & async createService( emit "network_mode" and
# handleService( forwards networkMode to createService(.
w47_java_hits=""
for jf in clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java; do
    [ -f "$jf" ] || continue
    awk '
        !on && /public static .* createService\(/ { on = 1; d = 0; seen = 0 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if (seen && d <= 0) { on = 0 }
        }
    ' "$jf" 2>/dev/null | grep -vE '^[[:space:]]*(//|\*)' | grep -qF '"network_mode"' \
        || w47_java_hits="$w47_java_hits$jf: createService( never emits \"network_mode\"
"
    awk '
        !on && /private static void handleService\(/ { on = 1; d = 0; seen = 0 }
        on {
            if (!in_call && /createService\(/) in_call = 1
            if (in_call) {
                print
                if (/;/) in_call = 0
            }
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if (seen && d <= 0) exit
        }
    ' "$jf" 2>/dev/null | grep -qF 'networkMode' \
        || w47_java_hits="$w47_java_hits$jf: handleService( never forwards networkMode to createService(
"
done
if [ -n "$w47_java_hits" ]; then
    echo "FAIL: Java createService / handleService missing network_mode forwarding"
    printf '%s' "$w47_java_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 47-5: Rust sync guards "name" with !name.is_empty() in clone_snapshot,
# image_publish, spawn_from_image, clone_image; Rust async emits "input_files"
# in create_service( and passes input_files in cmd_service( create.
w47_rust_hits=""
if [ -f clients/rust/sync/src/lib.rs ]; then
    for rfn in clone_snapshot image_publish spawn_from_image clone_image; do
        w47_rs_body=$(w39_brace_body clients/rust/sync/src/lib.rs "^pub fn ${rfn}\\(")
        printf '%s\n' "$w47_rs_body" | grep -qF '!name.is_empty()' \
            || w47_rust_hits="${w47_rust_hits}clients/rust/sync/src/lib.rs: ${rfn} does not guard \"name\" with !name.is_empty()
"
    done
fi
if [ -f clients/rust/async/src/lib.rs ]; then
    w39_brace_body clients/rust/async/src/lib.rs '^pub async fn create_service\(' \
        | grep -qF '"input_files"' \
        || w47_rust_hits="${w47_rust_hits}clients/rust/async/src/lib.rs: create_service( never emits \"input_files\"
"
    awk '
        !in_cs && /^async fn cmd_service\(/ { in_cs = 1 }
        in_cs && !on && /if let Some\(ref name\) = opts\.service_name/ { on = 1; d = 0; seen = 0 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if (seen && d <= 0) exit
        }
    ' clients/rust/async/src/lib.rs 2>/dev/null | grep -qF 'input_files' \
        || w47_rust_hits="${w47_rust_hits}clients/rust/async/src/lib.rs: cmd_service( create never passes input_files
"
fi
if [ -n "$w47_rust_hits" ]; then
    echo "FAIL: Rust sync name guard or Rust async service create input_files regression"
    printf '%s' "$w47_rust_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 47-6: JS async, Ruby async, and .NET async service create emit input_files;
# Perl cmd_image reads $options->{name} & $options->{ports} and cmd_snapshot
# reads $options->{name}.
w47_w6_hits=""
if [ -f clients/javascript/async/src/un_async.js ]; then
    w39_brace_body clients/javascript/async/src/un_async.js '^async function createService\(' \
        | grep -qF 'input_files' \
        || w47_w6_hits="${w47_w6_hits}clients/javascript/async/src/un_async.js: createService never emits input_files
"
    awk '
        !in_hs && /^async function handleService\(/ { in_hs = 1 }
        in_hs && !on && /^  if \(opts\.name\) \{/ { on = 1; d = 0; seen = 0 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if (seen && d <= 0) exit
        }
    ' clients/javascript/async/src/un_async.js 2>/dev/null | grep -qE 'input_files|inputFiles' \
        || w47_w6_hits="${w47_w6_hits}clients/javascript/async/src/un_async.js: handleService create never passes input_files
"
fi
if [ -f clients/ruby/async/src/un_async.rb ]; then
    awk '
        !on && /^    def create_service\(/ { on = 1; print; next }
        on {
            print
            if (/^    end[[:space:]]*$/) exit
        }
    ' clients/ruby/async/src/un_async.rb 2>/dev/null | grep -qF 'input_files' \
        || w47_w6_hits="${w47_w6_hits}clients/ruby/async/src/un_async.rb: create_service never emits input_files
"
    awk '
        !on && /^      elsif service_opts\[:name\]/ { on = 1; print; next }
        on {
            if (/^      (else|end)([[:space:]]|$)/) exit
            print
        }
    ' clients/ruby/async/src/un_async.rb 2>/dev/null | grep -qF 'input_files' \
        || w47_w6_hits="${w47_w6_hits}clients/ruby/async/src/un_async.rb: CLI service create never passes input_files
"
fi
if [ -f clients/dotnet/async/src/Un.cs ]; then
    w39_brace_body clients/dotnet/async/src/Un.cs 'if \(args\.ServiceName != null\)' \
        | grep -qF '"input_files"' \
        || w47_w6_hits="${w47_w6_hits}clients/dotnet/async/src/Un.cs: CLI if (args.ServiceName != null) never emits \"input_files\"
"
fi
if [ -f clients/perl/sync/src/un.pl ]; then
    w47_pl_img=$(w39_brace_body clients/perl/sync/src/un.pl '^sub cmd_image')
    for tok in '$options->{name}' '$options->{ports}'; do
        printf '%s\n' "$w47_pl_img" | grep -qF -- "$tok" \
            || w47_w6_hits="${w47_w6_hits}clients/perl/sync/src/un.pl: cmd_image never reads $tok
"
    done
    w39_brace_body clients/perl/sync/src/un.pl '^sub cmd_snapshot' \
        | grep -qF -- '$options->{name}' \
        || w47_w6_hits="${w47_w6_hits}clients/perl/sync/src/un.pl: cmd_snapshot never reads \$options->{name}
"
fi
if [ -n "$w47_w6_hits" ]; then
    echo "FAIL: JS/Ruby/.NET async service create input_files or Perl cmd_image/cmd_snapshot regression"
    printf '%s' "$w47_w6_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 48-1: all 51 primary SDKs expose word-bounded --artifacts and --network.
w48_parity_missing=""
for f in $w35_sdk_files; do
    for tok in --artifacts --network; do
        grep -qE -- "(^|[^A-Za-z0-9_-])${tok}([^A-Za-z0-9_-]|$)" "$f" 2>/dev/null \
            || w48_parity_missing="$w48_parity_missing$f (no $tok)
"
    done
done
if [ -n "$w48_parity_missing" ]; then
    echo "FAIL: primary SDK missing --artifacts or --network"
    printf '%s' "$w48_parity_missing" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 48-2: zero unguarded -k -> publicKey / public_key overwrites in Nim, D, and C++.
w48_k_hits=""
if [ -f clients/nim/sync/src/un.nim ]; then
    w48_nim_k=$(awk '
        /^[[:space:]]*#/ { next }
        in_k {
            if ($0 !~ /^[[:space:]]*$/) {
                cur = match($0, /[^[:space:]]/) - 1
                if (cur <= base_ind) { in_k = 0; if_ind = -1 }
                else {
                    if (if_ind >= 0 && cur <= if_ind) if_ind = -1
                    if ($0 ~ /^[[:space:]]*if[[:space:]]/) {
                        if (if_ind < 0) if_ind = cur
                        next
                    }
                    if (if_ind < 0 && $0 ~ /publicKey[[:space:]]*=/ && $0 !~ /(^|[^A-Za-z0-9_])if[[:space:]]/) {
                        print FILENAME ":" NR ": unguarded -k publicKey overwrite"
                    }
                }
            }
        }
        /^[[:space:]]*of[[:space:]].*"-k".*:/ {
            tail = $0; sub(/^[^:]*:/, "", tail); sub(/#.*$/, "", tail)
            if (tail ~ /[^[:space:]]/) {
                if (tail ~ /publicKey[[:space:]]*=/ && tail !~ /(^|[^A-Za-z0-9_])if[[:space:]]/) {
                    print FILENAME ":" NR ": unguarded -k publicKey overwrite"
                }
            } else {
                in_k = 1
                base_ind = match($0, /[^[:space:]]/) - 1
                if_ind = -1
            }
        }
    ' clients/nim/sync/src/un.nim 2>/dev/null)
    [ -n "$w48_nim_k" ] && w48_k_hits="${w48_k_hits}${w48_nim_k}
"
fi
for kf in clients/d/sync/src/un.d clients/cpp/sync/src/un.cpp; do
    [ -f "$kf" ] || continue
    w48_c_k=$(awk '
        /^[[:space:]]*\/\// { next }
        in_single {
            in_single = 0
            if ($0 ~ /(publicKey|public_key)[[:space:]]*=/ && $0 !~ /if[[:space:]]*\(/) {
                print FILENAME ":" NR ": unguarded -k publicKey/public_key overwrite"
            }
            next
        }
        in_block {
            line = $0; sub(/\/\/.*$/, "", line)
            t = line; o = gsub(/\{/, "", t); t = line; c = gsub(/\}/, "", t)
            if (d == 1 && !prev_if && line ~ /(publicKey|public_key)[[:space:]]*=/ && line !~ /if[[:space:]]*\(/) {
                print FILENAME ":" NR ": unguarded -k publicKey/public_key overwrite"
            }
            prev_if = (d == 1 && line ~ /if[[:space:]]*\(/ && line !~ /[{;][[:space:]]*$/)
            d += o - c
            if (d <= 0) { in_block = 0; prev_if = 0 }
            next
        }
        /==[[:space:]]*"-k"/ {
            line = $0; sub(/\/\/.*$/, "", line)
            pos = index(line, "(")
            if (pos > 0) {
                pd = 0; endp = 0
                for (k = pos; k <= length(line); k++) {
                    ch = substr(line, k, 1)
                    if (ch == "(") pd++
                    else if (ch == ")") { pd--; if (pd == 0) { endp = k; break } }
                }
                if (endp > 0) {
                    tail = substr(line, endp + 1)
                    if (tail ~ /(publicKey|public_key)[[:space:]]*=/ && tail !~ /if[[:space:]]*\(/) {
                        print FILENAME ":" NR ": unguarded -k publicKey/public_key overwrite"
                    }
                    t = tail; o = gsub(/\{/, "", t); t = tail; c = gsub(/\}/, "", t)
                    if (o > c) { in_block = 1; d = o - c; prev_if = 0 }
                    else if (o == 0 && tail !~ /[^[:space:]]/) { in_single = 1 }
                }
            }
        }
    ' "$kf" 2>/dev/null)
    [ -n "$w48_c_k" ] && w48_k_hits="${w48_k_hits}${w48_c_k}
"
done
if [ -n "$w48_k_hits" ]; then
    echo "FAIL: unguarded -k -> publicKey/public_key overwrite in Nim, D, or C++"
    printf '%s' "$w48_k_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 48-3: Nim has no split of "--vcpu": resizeVcpu, --dump-bootstrap uses
# jobOutStr(res, "stdout"), and redeploy calls buildInputFilesJson.
w48_nim_hits=""
if [ -f clients/nim/sync/src/un.nim ]; then
    w48_nim_split=$(awk '
        /^[[:space:]]*#/ { next }
        in_v {
            if ($0 !~ /^[[:space:]]*$/) {
                cur = match($0, /[^[:space:]]/) - 1
                if (cur <= base_ind) { in_v = 0 }
                else if ($0 ~ /resizeVcpu/) {
                    print FILENAME ":" NR ": split of \"--vcpu\": resizeVcpu"
                }
            }
        }
        /^[[:space:]]*of[[:space:]]+"--vcpu"[[:space:]]*:/ {
            tail = $0; sub(/^[^:]*:/, "", tail); sub(/#.*$/, "", tail)
            if (tail ~ /resizeVcpu/) {
                print FILENAME ":" NR ": split of \"--vcpu\": resizeVcpu"
            } else if (tail !~ /[^[:space:]]/) {
                in_v = 1; base_ind = match($0, /[^[:space:]]/) - 1
            }
        }
    ' clients/nim/sync/src/un.nim 2>/dev/null)
    [ -n "$w48_nim_split" ] && w48_nim_hits="${w48_nim_hits}${w48_nim_split}
"
    awk '
        /^[[:space:]]*if dumpBootstrap != "":/ { on = 1; ind = match($0, /[^[:space:]]/) - 1; print; next }
        on {
            if ($0 !~ /^[[:space:]]*(#|$)/) {
                cur = match($0, /[^[:space:]]/) - 1
                if (cur <= ind) exit
            }
            print
        }
    ' clients/nim/sync/src/un.nim 2>/dev/null \
        | grep -vE '^[[:space:]]*#' \
        | grep -qE 'jobOutStr\([^,]+,[[:space:]]*"stdout"[[:space:]]*\)' \
        || w48_nim_hits="${w48_nim_hits}clients/nim/sync/src/un.nim: --dump-bootstrap does not use jobOutStr(res, \"stdout\")
"
    awk '
        /^[[:space:]]*if redeploy != "":/ { on = 1; ind = match($0, /[^[:space:]]/) - 1; print; next }
        on {
            if ($0 !~ /^[[:space:]]*(#|$)/) {
                cur = match($0, /[^[:space:]]/) - 1
                if (cur <= ind) exit
            }
            print
        }
    ' clients/nim/sync/src/un.nim 2>/dev/null \
        | grep -vE '^[[:space:]]*#' \
        | grep -qF 'buildInputFilesJson' \
        || w48_nim_hits="${w48_nim_hits}clients/nim/sync/src/un.nim: redeploy does not call buildInputFilesJson
"
fi
if [ -n "$w48_nim_hits" ]; then
    echo "FAIL: Nim --vcpu split, --dump-bootstrap jobOutStr, or redeploy buildInputFilesJson regression"
    printf '%s' "$w48_nim_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 48-4: Elixir accepts --network & --vcpu in parse_exec_args and service;
# Erlang emits network_mode & vcpu in session_command and service_command;
# Clojure writes unknown-option error with binding [*out* *err*].
w48_fp_hits=""
if [ -f "$ex_src" ]; then
    w48_ex_exec=$(awk '
        /^[[:space:]]*defp?[[:space:]]+parse_exec_args\(/ { on = 1 }
        on && /^[[:space:]]*defp?[[:space:]]+/ && !/parse_exec_args\(/ { exit }
        on { print }
    ' "$ex_src" 2>/dev/null | grep -vE '^[[:space:]]*#')
    for tok in '"--network"' '"--vcpu"'; do
        printf '%s\n' "$w48_ex_exec" | grep -qF -- "$tok" \
            || w48_fp_hits="$w48_fp_hits$ex_src: parse_exec_args does not accept $tok
"
    done
    w48_ex_svc=$(awk '
        /^[[:space:]]*defp?[[:space:]]+service_command\([a-z_][a-z0-9_]*/ { on = 1; print; next }
        on && /^[[:space:]]*defp?[[:space:]]+/ { exit }
        on { print }
    ' "$ex_src" 2>/dev/null | grep -vE '^[[:space:]]*#')
    for tok in '"--network"' '"--vcpu"'; do
        printf '%s\n' "$w48_ex_svc" | grep -qF -- "$tok" \
            || w48_fp_hits="$w48_fp_hits$ex_src: service_command does not accept $tok
"
    done
fi
if [ -f "$erl_src" ]; then
    w48_erl_sess=$(w39_indent_body "$erl_src" '^session_command\([A-Z][A-Za-z0-9_]*\)' | grep -vE '^[[:space:]]*%')
    printf '%s\n' "$w48_erl_sess" | grep -qiE 'network_mode|network_json' \
        || w48_fp_hits="$w48_fp_hits$erl_src: session_command never emits network_mode
"
    printf '%s\n' "$w48_erl_sess" | grep -qi 'vcpu' \
        || w48_fp_hits="$w48_fp_hits$erl_src: session_command never emits vcpu
"
    w48_erl_svc=$(w39_indent_body "$erl_src" '^service_command\([A-Z][A-Za-z0-9_]*\)' | grep -vE '^[[:space:]]*%')
    printf '%s\n' "$w48_erl_svc" | grep -qiE 'network_mode|network_json' \
        || w48_fp_hits="$w48_fp_hits$erl_src: service_command never emits network_mode
"
    printf '%s\n' "$w48_erl_svc" | grep -qi 'vcpu' \
        || w48_fp_hits="$w48_fp_hits$erl_src: service_command never emits vcpu
"
    grep -vE '^[[:space:]]*%' "$erl_src" 2>/dev/null | grep -qF 'network_mode' \
        || w48_fp_hits="$w48_fp_hits$erl_src: never emits network_mode
"
    grep -vE '^[[:space:]]*%' "$erl_src" 2>/dev/null | grep -qE '\\?"vcpu\\?"' \
        || w48_fp_hits="$w48_fp_hits$erl_src: never emits \"vcpu\"
"
fi
if [ -f "$clj_src" ]; then
    w48_clj_unk=$(awk '
        { L[NR] = $0 }
        END {
            found = 0
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*;/) continue
                if (L[i] ~ /"Unknown option:/) {
                    found = 1
                    if (L[i] ~ /\(println[[:space:]].*\*err\*/) {
                        print FILENAME ":" i ": println passes *err* as argument"
                        continue
                    }
                    ok = 0
                    lo = (i > 4 ? i - 4 : 1)
                    hi = (i + 2 <= NR ? i + 2 : NR)
                    for (j = lo; j <= hi; j++) {
                        if (L[j] ~ /^[[:space:]]*;/) continue
                        if (L[j] ~ /binding[[:space:]]*\[\*out\*[[:space:]]+\*err\*\]/) { ok = 1; break }
                    }
                    if (!ok) print FILENAME ":" i ": Unknown option error missing binding [*out* *err*]"
                }
            }
            if (!found) print FILENAME ": Unknown option error block not found"
        }
    ' "$clj_src" 2>/dev/null)
    [ -n "$w48_clj_unk" ] && w48_fp_hits="${w48_fp_hits}${w48_clj_unk}
"
fi
if [ -n "$w48_fp_hits" ]; then
    echo "FAIL: Elixir --network/--vcpu, Erlang network_mode/vcpu, or Clojure unknown-option stderr regression"
    printf '%s' "$w48_fp_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 48-5: Forth service-create uses get-api-key 2drop and emits vcpu;
# Prolog, Common Lisp, and Scheme emit vcpu in session & service create;
# Tcl service_create emits network_mode and input_files.
w48_u3_hits=""
if [ -f "$forth_src" ]; then
    w48_forth_sc=$(awk '
        /^: service-create([[:space:]]|$)/ { on = 1 }
        on { print }
        on && /^[[:space:]]*;[[:space:]]*$/ { exit }
    ' "$forth_src" 2>/dev/null | grep -vE '^[[:space:]]*\\')
    printf '%s\n' "$w48_forth_sc" | grep -qE 'get-api-key[[:space:]]+2drop' \
        || w48_u3_hits="$w48_u3_hits$forth_src: service-create missing get-api-key 2drop
"
    printf '%s\n' "$w48_forth_sc" | grep -qi 'vcpu' \
        || w48_u3_hits="$w48_u3_hits$forth_src: service-create never emits vcpu
"
fi
if [ -f "$prolog_src" ]; then
    w39_indent_body "$prolog_src" '^session_create\(' | grep -vE '^[[:space:]]*%' | grep -qi 'vcpu' \
        || w48_u3_hits="$w48_u3_hits$prolog_src: session_create never emits vcpu
"
    { w39_indent_body "$prolog_src" '^service_body_cmd\('; w39_indent_body "$prolog_src" '^service_create\('; } \
        | grep -vE '^[[:space:]]*%' | grep -qi 'vcpu' \
        || w48_u3_hits="$w48_u3_hits$prolog_src: service_create / service_body_cmd never emits vcpu
"
fi
if [ -f "$lisp_src" ]; then
    w39_indent_body "$lisp_src" '^\(defun session-cmd([[:space:]]|$)' | grep -vE '^[[:space:]]*;' | grep -qi 'vcpu' \
        || w48_u3_hits="$w48_u3_hits$lisp_src: session-cmd never emits vcpu
"
    awk '
        /^\(defun service-cmd([[:space:]]|$)/ { in_sc = 1 }
        in_sc && /\(string=[[:space:]]+action[[:space:]]+"create"\)/ { on = 1; print; next }
        on && /^[^[:space:]]/ { exit }
        on { print }
    ' "$lisp_src" 2>/dev/null | grep -vE '^[[:space:]]*;' | grep -qi 'vcpu' \
        || w48_u3_hits="$w48_u3_hits$lisp_src: service-cmd create never emits vcpu
"
fi
if [ -f "$scm_src" ]; then
    w39_indent_body "$scm_src" '^\(define \(session-cmd([[:space:]]|$)' | grep -vE '^[[:space:]]*;' | grep -qi 'vcpu' \
        || w48_u3_hits="$w48_u3_hits$scm_src: session-cmd never emits vcpu
"
    awk '
        /^\(define \(service-cmd([[:space:]]|$)/ { in_sc = 1 }
        in_sc && /\(equal\?[[:space:]]+action[[:space:]]+"create"\)/ { on = 1; print; next }
        on && /^[^[:space:]]/ { exit }
        on { print }
    ' "$scm_src" 2>/dev/null | grep -vE '^[[:space:]]*;' | grep -qi 'vcpu' \
        || w48_u3_hits="$w48_u3_hits$scm_src: service-cmd create never emits vcpu
"
fi
if [ -f clients/tcl/sync/src/un.tcl ]; then
    w48_tcl_sc=$(awk '
        /^[[:space:]]*proc service_create[[:space:]]/ { on = 1; print; next }
        on && /^[[:space:]]*proc[[:space:]]/ { exit }
        on { print }
        on && /^    \}[[:space:]]*$/ { exit }
    ' clients/tcl/sync/src/un.tcl 2>/dev/null | grep -vE '^[[:space:]]*#')
    for tok in network_mode input_files; do
        printf '%s\n' "$w48_tcl_sc" | grep -qF "$tok" \
            || w48_u3_hits="${w48_u3_hits}clients/tcl/sync/src/un.tcl: service_create never emits $tok
"
    done
fi
if [ -n "$w48_u3_hits" ]; then
    echo "FAIL: Forth/Prolog/Lisp/Scheme vcpu or Tcl service_create network_mode/input_files regression"
    printf '%s' "$w48_u3_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 48-6: C destroy_service, service_env_delete, redeploy_service,
# delete_snapshot, and restore_from_snapshot accept any 2xx HTTP status
# (http_code < 200 || http_code >= 300, not http_code != 200).
w48_c_hits=""
if [ -f "$c_src" ]; then
    for cfn in destroy_service service_env_delete redeploy_service delete_snapshot restore_from_snapshot; do
        w48_c_body=$(w39_brace_body "$c_src" "^static int ${cfn}\\(" | grep -vE '^[[:space:]]*(//|\*)')
        if printf '%s\n' "$w48_c_body" | grep -qE 'http_code[[:space:]]*!=[[:space:]]*200'; then
            w48_c_hits="$w48_c_hits$c_src: ${cfn} rejects non-200 2xx (uses http_code != 200)
"
        fi
        if ! printf '%s\n' "$w48_c_body" | grep -qE 'http_code[[:space:]]*<[[:space:]]*200[[:space:]]*\|\|[[:space:]]*http_code[[:space:]]*>=[[:space:]]*300|http_code[[:space:]]*>=[[:space:]]*300[[:space:]]*\|\|[[:space:]]*http_code[[:space:]]*<[[:space:]]*200|http_code[[:space:]]*>=[[:space:]]*200[[:space:]]*&&[[:space:]]*http_code[[:space:]]*<[[:space:]]*300'; then
            w48_c_hits="$w48_c_hits$c_src: ${cfn} missing 2xx range check (http_code < 200 || http_code >= 300)
"
        fi
    done
fi
if [ -n "$w48_c_hits" ]; then
    echo "FAIL: C destroy/env_delete/redeploy/snapshot functions reject non-200 2xx status codes"
    printf '%s' "$w48_c_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 49-1: all 51 primary SDKs expose word-bounded --snapshot and --snapshot-name.
w49_parity_missing=""
for f in $w35_sdk_files; do
    for tok in --snapshot --snapshot-name; do
        grep -qE -- "(^|[^A-Za-z0-9_-])${tok}([^A-Za-z0-9_-]|$)" "$f" 2>/dev/null \
            || w49_parity_missing="$w49_parity_missing$f (no $tok)
"
    done
done
if [ -n "$w49_parity_missing" ]; then
    echo "FAIL: primary SDK missing --snapshot or --snapshot-name"
    printf '%s' "$w49_parity_missing" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 49-2: V has zero unguarded '-k' -> api_key = args[i] overwrites and
# session parser accepts '--network'.
w49_v_hits=""
if [ -f clients/v/sync/src/un.v ]; then
    w49_v_k=$(awk '
        /^[[:space:]]*\/\// { next }
        in_k {
            line = $0; sub(/\/\/.*$/, "", line); sub(/\/\*.*\*\//, "", line)
            if (d == 1 && line ~ /api_key[[:space:]]*=/ && line !~ /(^|[^A-Za-z0-9_])if[[:space:]]/) {
                print FILENAME ":" NR ": unguarded -k api_key overwrite"
            }
            t = line; o = gsub(/\{/, "", t); t = line; c = gsub(/\}/, "", t)
            d += o - c
            if (d <= 0) { in_k = 0; d = 0 }
            next
        }
        /^[[:space:]]*[^\/]*'\''-k'\''[^\/]*\{/ && $0 !~ /^[[:space:]]*(else[[:space:]]+)?if[[:space:]]/ {
            line = $0; sub(/\/\/.*$/, "", line); sub(/\/\*.*\*\//, "", line)
            pos = index(line, "{")
            tail = substr(line, pos)
            if (tail ~ /api_key[[:space:]]*=/ && tail !~ /(^|[^A-Za-z0-9_])if[[:space:]]/) {
                print FILENAME ":" NR ": unguarded -k api_key overwrite"
            }
            t = tail; o = gsub(/\{/, "", t); t = tail; c = gsub(/\}/, "", t)
            if (o > c) { in_k = 1; d = o - c }
        }
    ' clients/v/sync/src/un.v 2>/dev/null)
    [ -n "$w49_v_k" ] && w49_v_hits="${w49_v_hits}${w49_v_k}
"
    w39_brace_body clients/v/sync/src/un.v "^[[:space:]]*if args\\[1\\] == 'session'" \
        | grep -vE '^[[:space:]]*//' | grep -qF "'--network'" \
        || w49_v_hits="${w49_v_hits}clients/v/sync/src/un.v: session parser does not accept '--network'
"
fi
if [ -n "$w49_v_hits" ]; then
    echo "FAIL: V unguarded -k api_key overwrite or session parser missing '--network'"
    printf '%s' "$w49_v_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 49-3: Kotlin getApiKeys never clobbers publicKey with argsKey in --account branch.
w49_kt_hits=""
if [ -f clients/kotlin/sync/src/un.kt ]; then
    w49_kt_body=$(w39_brace_body clients/kotlin/sync/src/un.kt '^fun getApiKeys\(' | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w49_kt_body" ]; then
        w49_kt_hits="clients/kotlin/sync/src/un.kt: getApiKeys( not found
"
    elif printf '%s\n' "$w49_kt_body" | grep -qE 'publicKey[[:space:]]*=[[:space:]]*(if[[:space:]]*\([^)]*argsKey|argsKey([^A-Za-z0-9_]|$))'; then
        w49_kt_hits="clients/kotlin/sync/src/un.kt: getApiKeys clobbers publicKey with argsKey
"
    fi
fi
if [ -n "$w49_kt_hits" ]; then
    echo "FAIL: Kotlin getApiKeys clobbers publicKey with argsKey"
    printf '%s' "$w49_kt_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 49-4: Swift createSession, createService, and redeployService emit "input_files";
# handleServiceCommand forwards networkMode to createService;
# handleSessionCommand forwards vcpu to createSession.
w49_swift_hits=""
if [ -f clients/swift/sync/src/un.swift ]; then
    for sfn in createSession createService redeployService; do
        w39_brace_body clients/swift/sync/src/un.swift "^func ${sfn}\\(" \
            | grep -vE '^[[:space:]]*(//|\*)' | grep -qF '"input_files"' \
            || w49_swift_hits="${w49_swift_hits}clients/swift/sync/src/un.swift: ${sfn} never emits \"input_files\"
"
    done
    w39_brace_body clients/swift/sync/src/un.swift '^func handleServiceCommand\(' \
        | awk '
            /^[[:space:]]*\/\// { next }
            { line = $0; sub(/\/\/.*$/, "", line) }
            !in_call && line ~ /createService\(/ {
                in_call = 1; pd = 0
                sub(/^.*createService/, "createService", line)
            }
            in_call {
                print line
                t = line; o = gsub(/\(/, "", t); t = line; c = gsub(/\)/, "", t)
                pd += o - c
                if (pd <= 0) in_call = 0
            }
        ' | grep -qE 'networkMode[[:space:]]*:' \
        || w49_swift_hits="${w49_swift_hits}clients/swift/sync/src/un.swift: handleServiceCommand never forwards networkMode to createService
"
    w39_brace_body clients/swift/sync/src/un.swift '^func handleSessionCommand\(' \
        | awk '
            /^[[:space:]]*\/\// { next }
            { line = $0; sub(/\/\/.*$/, "", line) }
            !in_call && line ~ /createSession\(/ {
                in_call = 1; pd = 0
                sub(/^.*createSession/, "createSession", line)
            }
            in_call {
                print line
                t = line; o = gsub(/\(/, "", t); t = line; c = gsub(/\)/, "", t)
                pd += o - c
                if (pd <= 0) in_call = 0
            }
        ' | grep -qE 'vcpu[[:space:]]*:' \
        || w49_swift_hits="${w49_swift_hits}clients/swift/sync/src/un.swift: handleSessionCommand never forwards vcpu to createSession
"
fi
if [ -n "$w49_swift_hits" ]; then
    echo "FAIL: Swift input_files, networkMode, or vcpu forwarding regression"
    printf '%s' "$w49_swift_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 49-5: Crystal and Objective-C --redeploy handlers emit "input_files".
w49_redeploy_hits=""
if [ -f clients/crystal/sync/src/un.cr ]; then
    awk '
        !on && /^[[:space:]]*if[[:space:]].*\[:redeploy\]/ {
            on = 1; ind = match($0, /[^[:space:]]/) - 1; print; next
        }
        on {
            print
            if ($0 ~ /^[[:space:]]*end([[:space:]]|$)/ && match($0, /[^[:space:]]/) - 1 == ind) exit
        }
    ' clients/crystal/sync/src/un.cr 2>/dev/null \
        | grep -vE '^[[:space:]]*#' | grep -qF '"input_files"' \
        || w49_redeploy_hits="${w49_redeploy_hits}clients/crystal/sync/src/un.cr: --redeploy handler never emits \"input_files\"
"
fi
if [ -f clients/objective-c/sync/src/un.m ]; then
    w39_brace_body clients/objective-c/sync/src/un.m '^[[:space:]]*if[[:space:]]*\([[:space:]]*redeployId[[:space:]]*\)' \
        | grep -vE '^[[:space:]]*(//|\*)' | grep -qF '"input_files"' \
        || w49_redeploy_hits="${w49_redeploy_hits}clients/objective-c/sync/src/un.m: --redeploy handler never emits \"input_files\"
"
fi
if [ -n "$w49_redeploy_hits" ]; then
    echo "FAIL: Crystal or Objective-C --redeploy handler missing \"input_files\""
    printf '%s' "$w49_redeploy_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 49-6: C kill_session, adopt_service, lock_service, unlock_service,
# update_service_domains, set_unfreeze_on_demand, set_show_freeze_page,
# resize_service, service_env_set, lock_snapshot, and unlock_snapshot accept
# any 2xx HTTP status, never strict == 200 / != 200.
w49_c_hits=""
if [ -f "$c_src" ]; then
    for cfn in \
        kill_session adopt_service lock_service unlock_service \
        update_service_domains set_unfreeze_on_demand set_show_freeze_page \
        resize_service service_env_set lock_snapshot unlock_snapshot; do
        w49_c_body=$(w39_brace_body "$c_src" "^static int ${cfn}\\(" | grep -vE '^[[:space:]]*(//|\*)')
        if printf '%s\n' "$w49_c_body" | grep -qE 'http_code[[:space:]]*[!=]=[[:space:]]*200'; then
            w49_c_hits="$w49_c_hits$c_src: ${cfn} uses strict http_code == 200 / != 200
"
        fi
        if ! printf '%s\n' "$w49_c_body" | grep -qE 'http_code[[:space:]]*<[[:space:]]*200[[:space:]]*\|\|[[:space:]]*http_code[[:space:]]*>=[[:space:]]*300|http_code[[:space:]]*>=[[:space:]]*300[[:space:]]*\|\|[[:space:]]*http_code[[:space:]]*<[[:space:]]*200|http_code[[:space:]]*>=[[:space:]]*200[[:space:]]*&&[[:space:]]*http_code[[:space:]]*<[[:space:]]*300|http_code[[:space:]]*<[[:space:]]*300[[:space:]]*&&[[:space:]]*http_code[[:space:]]*>=[[:space:]]*200'; then
            w49_c_hits="$w49_c_hits$c_src: ${cfn} missing 2xx range check
"
        fi
    done
fi
if [ -n "$w49_c_hits" ]; then
    echo "FAIL: C CLI mutating/delete/patch/put functions reject non-200 2xx status codes"
    printf '%s' "$w49_c_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 49-7: R CLI reads args$api_key (no dead -k flag).
w49_r_hits=""
if [ -f clients/r/sync/src/un.r ]; then
    grep -vE '^[[:space:]]*#' clients/r/sync/src/un.r 2>/dev/null \
        | grep -E 'args\$api_key([^A-Za-z0-9_]|$)' \
        | grep -qvE 'args\$api_key[[:space:]]*(<-|=[^=])' \
        || w49_r_hits="clients/r/sync/src/un.r: CLI never reads args\$api_key (-k flag is dead)
"
fi
if [ -n "$w49_r_hits" ]; then
    echo "FAIL: R CLI never reads args\$api_key (-k flag is dead)"
    printf '%s' "$w49_r_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 50-1: all 51 primary SDKs expose word-bounded --redeploy and --env.
w50_parity_missing=""
for f in $w35_sdk_files; do
    for tok in --redeploy --env; do
        grep -qE -- "(^|[^A-Za-z0-9_-])${tok}([^A-Za-z0-9_-]|$)" "$f" 2>/dev/null \
            || w50_parity_missing="$w50_parity_missing$f (no $tok)
"
    done
done
if [ -n "$w50_parity_missing" ]; then
    echo "FAIL: primary SDK missing --redeploy or --env"
    printf '%s' "$w50_parity_missing" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 50-2: no partial -e-without---env regressions in C, AWK, Crystal,
# PowerShell, Raku, Erlang, and Julia.
w50_env_hits=""
if [ -f "$c_src" ]; then
    w50_c_e=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] ~ /strcmp\([^,]+,[[:space:]]*"-e"[[:space:]]*\)[[:space:]]*==[[:space:]]*0/) {
                    ctx = (i > 1 ? L[i-1] : "") "\n" L[i] "\n" (i < NR ? L[i+1] : "")
                    if (ctx !~ /"--env"/) print FILENAME ":" i ": -e check without --env"
                }
            }
        }
    ' "$c_src" 2>/dev/null)
    [ -n "$w50_c_e" ] && w50_env_hits="${w50_env_hits}${w50_c_e}
"
fi
if [ -f clients/awk/sync/src/un.awk ]; then
    w50_awk_e=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] ~ /ARGV\[[^]]+\][[:space:]]*==[[:space:]]*"-e"/) {
                    ctx = (i > 1 ? L[i-1] : "") "\n" L[i] "\n" (i < NR ? L[i+1] : "")
                    if (ctx !~ /"--env"/) print FILENAME ":" i ": -e check without --env"
                }
            }
        }
    ' clients/awk/sync/src/un.awk 2>/dev/null)
    [ -n "$w50_awk_e" ] && w50_env_hits="${w50_env_hits}${w50_awk_e}
"
fi
if [ -f clients/crystal/sync/src/un.cr ]; then
    w50_cr_e=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] ~ /==[[:space:]]*"-e"/) {
                    ctx = (i > 1 ? L[i-1] : "") "\n" L[i] "\n" (i < NR ? L[i+1] : "")
                    if (ctx !~ /"--env"/) print FILENAME ":" i ": -e check without --env"
                }
            }
        }
    ' clients/crystal/sync/src/un.cr 2>/dev/null)
    [ -n "$w50_cr_e" ] && w50_env_hits="${w50_env_hits}${w50_cr_e}
"
fi
if [ -f clients/powershell/sync/src/un.ps1 ]; then
    w50_ps_e=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] ~ /-[ci]?eq[[:space:]]+"-e"/) {
                    ctx = (i > 1 ? L[i-1] : "") "\n" L[i] "\n" (i < NR ? L[i+1] : "")
                    if (ctx !~ /"--env"/) print FILENAME ":" i ": -e check without --env"
                }
            }
        }
    ' clients/powershell/sync/src/un.ps1 2>/dev/null)
    [ -n "$w50_ps_e" ] && w50_env_hits="${w50_env_hits}${w50_ps_e}
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w39_brace_body clients/raku/sync/src/un.raku '^sub cmd-execute\(' \
        | grep -vE '^[[:space:]]*#' \
        | grep -qE "['\"]--env['\"]" \
        || w50_env_hits="${w50_env_hits}clients/raku/sync/src/un.raku: cmd-execute does not accept --env
"
fi
if [ -f "$erl_src" ]; then
    awk '
        /^[[:space:]]*%/ { next }
        !on && /^get_env_vars\([^,)]*,/ { on = 1 }
        on {
            line = $0; sub(/%.*$/, "", line)
            print line
            if (line ~ /\.[[:space:]]*$/) exit
        }
    ' "$erl_src" 2>/dev/null \
        | grep -qF '"--env"' \
        || w50_env_hits="${w50_env_hits}${erl_src}: get_env_vars does not accept \"--env\"
"
fi
if [ -f clients/julia/sync/src/un.jl ]; then
    awk '
        /@add_arg_table![[:space:]]+s\["service"\]\["env"\]/ { on = 1 }
        on {
            print
            if (/^[[:space:]]*end([[:space:]]|$)/) exit
        }
    ' clients/julia/sync/src/un.jl 2>/dev/null \
        | grep -vE '^[[:space:]]*#' \
        | grep -qF '"--env"' \
        || w50_env_hits="${w50_env_hits}clients/julia/sync/src/un.jl: s[\"service\"][\"env\"] does not accept \"--env\"
"
fi
if [ -n "$w50_env_hits" ]; then
    echo "FAIL: partial -e-without---env regression"
    printf '%s' "$w50_env_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 50-3: R and Julia cmd_session read --shell from args rather than
# hardcoding "bash".
w50_shell_hits=""
if [ -f clients/r/sync/src/un.r ]; then
    w50_r_sess=$(w39_brace_body clients/r/sync/src/un.r '^cmd_session[[:space:]]*<-[[:space:]]*function' | grep -vE '^[[:space:]]*#')
    if [ -z "$w50_r_sess" ]; then
        w50_shell_hits="${w50_shell_hits}clients/r/sync/src/un.r: cmd_session not found
"
    else
        if printf '%s\n' "$w50_r_sess" | grep -qE 'list\([[:space:]]*shell[[:space:]]*=[[:space:]]*"bash"[[:space:]]*\)'; then
            w50_shell_hits="${w50_shell_hits}clients/r/sync/src/un.r: cmd_session hardcodes list(shell = \"bash\")
"
        fi
        if ! printf '%s\n' "$w50_r_sess" | grep -qE 'args\$shell([^A-Za-z0-9_]|$)|args\[\["shell"\]\]'; then
            w50_shell_hits="${w50_shell_hits}clients/r/sync/src/un.r: cmd_session never reads args\$shell
"
        fi
    fi
fi
if [ -f clients/julia/sync/src/un.jl ]; then
    w50_jl_sess=$(awk '
        /^function[[:space:]]+cmd_session\(/ { on = 1; print; next }
        on {
            print
            if (/^end([[:space:]]|$)/) exit
        }
    ' clients/julia/sync/src/un.jl 2>/dev/null | grep -vE '^[[:space:]]*#')
    if [ -z "$w50_jl_sess" ]; then
        w50_shell_hits="${w50_shell_hits}clients/julia/sync/src/un.jl: cmd_session not found
"
    else
        if printf '%s\n' "$w50_jl_sess" | grep -qE '"shell"[[:space:]]*=>[[:space:]]*"bash"'; then
            w50_shell_hits="${w50_shell_hits}clients/julia/sync/src/un.jl: cmd_session hardcodes \"shell\" => \"bash\"
"
        fi
        if ! printf '%s\n' "$w50_jl_sess" | grep -qE 'args\["shell"\]|get\([[:space:]]*args[[:space:]]*,[[:space:]]*"shell"'; then
            w50_shell_hits="${w50_shell_hits}clients/julia/sync/src/un.jl: cmd_session never reads args[\"shell\"]
"
        fi
    fi
fi
if [ -n "$w50_shell_hits" ]; then
    echo "FAIL: R or Julia cmd_session --shell wire regression"
    printf '%s' "$w50_shell_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 50-4: AWK service_redeploy declares body_tmp local and emits
# bootstrap_content & input_files; PowerShell Invoke-ServiceRedeploy emits
# "input_files".
w50_redeploy_hits=""
if [ -f clients/awk/sync/src/un.awk ]; then
    w50_awk_rd=$(w39_brace_body clients/awk/sync/src/un.awk '^function[[:space:]]+service_redeploy\(' | grep -vE '^[[:space:]]*#')
    if [ -z "$w50_awk_rd" ]; then
        w50_redeploy_hits="${w50_redeploy_hits}clients/awk/sync/src/un.awk: service_redeploy not found
"
    else
        printf '%s\n' "$w50_awk_rd" | head -n 1 | grep -qE '[(,[:space:]]body_tmp[,[:space:])]' \
            || w50_redeploy_hits="${w50_redeploy_hits}clients/awk/sync/src/un.awk: service_redeploy does not declare body_tmp local
"
        for tok in bootstrap_content input_files; do
            printf '%s\n' "$w50_awk_rd" | grep -qF "$tok" \
                || w50_redeploy_hits="${w50_redeploy_hits}clients/awk/sync/src/un.awk: service_redeploy never emits \"$tok\"
"
        done
    fi
fi
if [ -f clients/powershell/sync/src/un.ps1 ]; then
    w50_ps_rd=$(w39_brace_body clients/powershell/sync/src/un.ps1 '^function[[:space:]]+Invoke-ServiceRedeploy([[:space:]]|\{|$)' | grep -vE '^[[:space:]]*#')
    if [ -z "$w50_ps_rd" ]; then
        w50_redeploy_hits="${w50_redeploy_hits}clients/powershell/sync/src/un.ps1: Invoke-ServiceRedeploy not found
"
    elif ! printf '%s\n' "$w50_ps_rd" | grep -qF '"input_files"'; then
        w50_redeploy_hits="${w50_redeploy_hits}clients/powershell/sync/src/un.ps1: Invoke-ServiceRedeploy never emits \"input_files\"
"
    fi
fi
if [ -n "$w50_redeploy_hits" ]; then
    echo "FAIL: AWK or PowerShell redeploy wire regression"
    printf '%s' "$w50_redeploy_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 51-1: AWK execute_async escapes language & network_mode and snapshot_clone
# declares body_tmp local + emits ports/shell; Tcl forbids raw \"ports\":\[$ports\];
# Bash forbids raw --argjson ports "[$ports]" and calls _valid_vcpu in session_create;
# R forbids unboxed as.integer(strsplit(...) assigned to $ports.
w51_wire_hits=""
if [ -f "$awk_src" ]; then
    w51_awk_ea=$(w39_brace_body "$awk_src" '^function[[:space:]]+execute_async\(' | grep -vE '^[[:space:]]*#')
    if [ -z "$w51_awk_ea" ]; then
        w51_wire_hits="${w51_wire_hits}${awk_src}: execute_async not found
"
    else
        if printf '%s\n' "$w51_awk_ea" | grep -qE '\\"language\\":\\""[[:space:]]*language[[:space:]]*"\\"|\\"network_mode\\":\\""[[:space:]]*network_mode[[:space:]]*"\\"'; then
            w51_wire_hits="${w51_wire_hits}${awk_src}: execute_async interpolates raw language or network_mode into JSON
"
        fi
        printf '%s\n' "$w51_awk_ea" | grep -qE 'escape_json\([[:space:]]*language' \
            || w51_wire_hits="${w51_wire_hits}${awk_src}: execute_async does not escape_json(language)
"
        printf '%s\n' "$w51_awk_ea" | grep -qE 'escape_json\([[:space:]]*network_mode' \
            || w51_wire_hits="${w51_wire_hits}${awk_src}: execute_async does not escape_json(network_mode)
"
    fi
    w51_awk_sc=$(w39_brace_body "$awk_src" '^function[[:space:]]+snapshot_clone\(' | grep -vE '^[[:space:]]*#')
    if [ -z "$w51_awk_sc" ]; then
        w51_wire_hits="${w51_wire_hits}${awk_src}: snapshot_clone not found
"
    else
        printf '%s\n' "$w51_awk_sc" | head -n 1 | grep -qE '[(,[:space:]]body_tmp[,[:space:])]' \
            || w51_wire_hits="${w51_wire_hits}${awk_src}: snapshot_clone does not declare body_tmp local
"
        for tok in ports shell; do
            printf '%s\n' "$w51_awk_sc" | grep -qE "\\\\?\"${tok}\\\\?\"" \
                || w51_wire_hits="${w51_wire_hits}${awk_src}: snapshot_clone never emits \"$tok\"
"
        done
    fi
fi
if [ -f clients/tcl/sync/src/un.tcl ]; then
    w51_tcl_ports=$(grep -nHF '\"ports\":\[$ports\]' clients/tcl/sync/src/un.tcl 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w51_tcl_ports" ] && w51_wire_hits="${w51_wire_hits}${w51_tcl_ports}
"
fi
if [ -f clients/bash/sync/src/un.sh ]; then
    w51_bash_ports=$(grep -nHF -- '--argjson ports "[$ports]"' clients/bash/sync/src/un.sh 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w51_bash_ports" ] && w51_wire_hits="${w51_wire_hits}${w51_bash_ports}
"
    w51_bash_sc=$(w39_brace_body clients/bash/sync/src/un.sh '^session_create\(\)' | grep -vE '^[[:space:]]*#')
    if [ -z "$w51_bash_sc" ]; then
        w51_wire_hits="${w51_wire_hits}clients/bash/sync/src/un.sh: session_create not found
"
    elif ! printf '%s\n' "$w51_bash_sc" | grep -qF '_valid_vcpu'; then
        w51_wire_hits="${w51_wire_hits}clients/bash/sync/src/un.sh: session_create missing _valid_vcpu validation
"
    fi
fi
if [ -f clients/r/sync/src/un.r ]; then
    w51_r_ports=$(grep -nHE '\$ports[[:space:]]*(<-|=)[[:space:]]*as\.integer\([[:space:]]*strsplit\(' clients/r/sync/src/un.r 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w51_r_ports" ] && w51_wire_hits="${w51_wire_hits}${w51_r_ports}
"
fi
if [ -n "$w51_wire_hits" ]; then
    echo "FAIL: AWK/Tcl/Bash/R JSON escaping, port serialization, or vcpu validation regression"
    printf '%s' "$w51_wire_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 51-2: Forth un.forth must accept any 2xx HTTP status, never strict [ "$HTTP_CODE" = "200" ].
w51_forth_hits=""
if [ -f "$forth_src" ]; then
    w51_forth_hits=$(grep -nHE '\[[[:space:]]*\\?"\$HTTP_CODE\\?"[[:space:]]*=[[:space:]]*\\?"200\\?"[[:space:]]*\]' "$forth_src" 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
fi
if [ -n "$w51_forth_hits" ]; then
    echo "FAIL: Forth un.forth uses strict [ \"\$HTTP_CODE\" = \"200\" ] instead of 2xx range check"
    echo "$w51_forth_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 51-3: snapshot CLI --clone/--lock/--unlock parity in AWK/Tcl/Lua/R,
# no hardcoded "session" CLI --clone dispatch in Lisp/Scheme/Clojure, and
# --type routing for snapshot clone in Crystal/ObjC/Nim/V/Dart/Raku/C#/.NET.
w51_snap_hits=""
if [ -f "$awk_src" ]; then
    w51_awk_snap=$(w39_brace_body "$awk_src" '^[[:space:]]*if[[:space:]]*\([[:space:]]*ARGV\[1\][[:space:]]*==[[:space:]]*"snapshot"[[:space:]]*\)' | grep -vE '^[[:space:]]*#')
    if [ -z "$w51_awk_snap" ]; then
        w51_snap_hits="${w51_snap_hits}${awk_src}: snapshot CLI block not found
"
    else
        for tok in --clone --lock --unlock; do
            printf '%s\n' "$w51_awk_snap" | grep -qF -- "\"$tok\"" \
                || w51_snap_hits="${w51_snap_hits}${awk_src}: snapshot CLI missing $tok dispatch
"
        done
    fi
fi
if [ -f clients/tcl/sync/src/un.tcl ]; then
    w51_tcl_snap=$(awk '
        /^[[:space:]]*proc[[:space:]]+cmd_snapshot[[:space:]]/ { on = 1; print; next }
        on && /^[[:space:]]*proc[[:space:]]/ { exit }
        on { print }
    ' clients/tcl/sync/src/un.tcl 2>/dev/null | grep -vE '^[[:space:]]*#')
    printf '%s\n' "$w51_tcl_snap" | grep -qE -- '(^|[^A-Za-z0-9_-])--clone([^A-Za-z0-9_-]|$)' \
        || w51_snap_hits="${w51_snap_hits}clients/tcl/sync/src/un.tcl: cmd_snapshot missing --clone dispatch
"
fi
if [ -f clients/lua/sync/src/un.lua ]; then
    w51_lua_snap=$(awk '
        !on && /^[[:space:]]*elseif[[:space:]]+cmd[[:space:]]*==[[:space:]]*"snapshot"[[:space:]]+then/ {
            on = 1; ind = match($0, /[^[:space:]]/) - 1; print; next
        }
        on {
            if ($0 !~ /^[[:space:]]*(--|$)/) {
                cur = match($0, /[^[:space:]]/) - 1
                if (cur <= ind && $0 ~ /^[[:space:]]*(elseif|else|end)([^A-Za-z0-9_]|$)/) exit
            }
            print
        }
    ' clients/lua/sync/src/un.lua 2>/dev/null | grep -vE '^[[:space:]]*--')
    if [ -z "$w51_lua_snap" ]; then
        w51_snap_hits="${w51_snap_hits}clients/lua/sync/src/un.lua: snapshot CLI block not found
"
    else
        for tok in --clone --lock --unlock; do
            printf '%s\n' "$w51_lua_snap" | grep -qF -- "\"$tok\"" \
                || w51_snap_hits="${w51_snap_hits}clients/lua/sync/src/un.lua: snapshot CLI missing $tok dispatch
"
        done
    fi
fi
if [ -f clients/r/sync/src/un.r ]; then
    w51_r_snap=$(w39_brace_body clients/r/sync/src/un.r '^cmd_snapshot[[:space:]]*<-[[:space:]]*function' | grep -vE '^[[:space:]]*#')
    printf '%s\n' "$w51_r_snap" | grep -qE 'args\$lock([^A-Za-z0-9_]|$)|args\[\["lock"\]\]|snapshot_lock' \
        || w51_snap_hits="${w51_snap_hits}clients/r/sync/src/un.r: cmd_snapshot missing --lock dispatch
"
    printf '%s\n' "$w51_r_snap" | grep -qE 'args\$unlock([^A-Za-z0-9_]|$)|args\[\["unlock"\]\]|snapshot_unlock' \
        || w51_snap_hits="${w51_snap_hits}clients/r/sync/src/un.r: cmd_snapshot missing --unlock dispatch
"
fi
for lsf in "$lisp_src" "$scm_src" "$clj_src"; do
    [ -f "$lsf" ] || continue
    w51_ls_hc=$(grep -nHE '\(snapshot-clone[[:space:]]+(\([^)]+\)|[^()[:space:]]+)[[:space:]]+"session"' "$lsf" 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w51_ls_hc" ] && w51_snap_hits="${w51_snap_hits}${w51_ls_hc}
"
done
if [ -f "$lisp_src" ]; then
    w51_lisp_nil=$(grep -nHE '\(snapshot-cmd[[:space:]]+"clone"[[:space:]]+\([^)]+\)[[:space:]]+nil[[:space:]]+nil[[:space:]]+nil[[:space:]]+nil\)' "$lisp_src" 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w51_lisp_nil" ] && w51_snap_hits="${w51_snap_hits}${w51_lisp_nil}
"
fi
if [ -f "$scm_src" ]; then
    w51_scm_nil=$(grep -nHE '\(snapshot-cmd[[:space:]]+"clone"[[:space:]]+\([^)]+\)[[:space:]]+#f[[:space:]]+#f[[:space:]]+#f[[:space:]]+#f\)' "$scm_src" 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w51_scm_nil" ] && w51_snap_hits="${w51_snap_hits}${w51_scm_nil}
"
fi
if [ -f clients/crystal/sync/src/un.cr ]; then
    awk '
        /^[[:space:]]*#/ { next }
        { L[NR] = $0 }
        END {
            ok = 0
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /when[[:space:]].*"--type"/) {
                    for (j = i; j <= i + 4 && j <= NR; j++) {
                        if (L[j] ~ /:snapshot_clone_type/) { ok = 1; break }
                    }
                }
            }
            if (!ok) exit 1
        }
    ' clients/crystal/sync/src/un.cr 2>/dev/null \
        || w51_snap_hits="${w51_snap_hits}clients/crystal/sync/src/un.cr: snapshot --type does not set :snapshot_clone_type
"
fi
if [ -f clients/objective-c/sync/src/un.m ]; then
    w39_brace_body clients/objective-c/sync/src/un.m '^void[[:space:]]+cmdSnapshot\(' \
        | grep -vE '^[[:space:]]*(//|\*)' | grep -qF '@"--type"' \
        || w51_snap_hits="${w51_snap_hits}clients/objective-c/sync/src/un.m: cmdSnapshot does not accept @\"--type\"
"
fi
if [ -f clients/nim/sync/src/un.nim ]; then
    awk '
        !on && /^[[:space:]]*if[[:space:]]+args\[0\][[:space:]]*==[[:space:]]*"snapshot"[[:space:]]*:/ {
            on = 1; ind = match($0, /[^[:space:]]/) - 1; print; next
        }
        on {
            if ($0 !~ /^[[:space:]]*(#|$)/) {
                cur = match($0, /[^[:space:]]/) - 1
                if (cur <= ind) exit
            }
            print
        }
    ' clients/nim/sync/src/un.nim 2>/dev/null \
        | grep -vE '^[[:space:]]*#' | grep -qF '"--type"' \
        || w51_snap_hits="${w51_snap_hits}clients/nim/sync/src/un.nim: snapshot parser does not accept \"--type\"
"
fi
if [ -f clients/v/sync/src/un.v ]; then
    w39_brace_body clients/v/sync/src/un.v "^[[:space:]]*if args\\[1\\] == 'snapshot'" \
        | grep -vE '^[[:space:]]*//' | grep -qF "'--type'" \
        || w51_snap_hits="${w51_snap_hits}clients/v/sync/src/un.v: snapshot parser does not accept '--type'
"
fi
if [ -f clients/dart/sync/src/un.dart ]; then
    awk '
        /^[[:space:]]*\/\// { next }
        !on && /case[[:space:]]+'"'"'--type'"'"'[[:space:]]*:/ { on = 1 }
        on {
            print
            if (/break[[:space:]]*;/) exit
        }
    ' clients/dart/sync/src/un.dart 2>/dev/null | grep -qF 'snapshotCloneType' \
        || w51_snap_hits="${w51_snap_hits}clients/dart/sync/src/un.dart: --type does not route to snapshotCloneType
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w39_brace_body clients/raku/sync/src/un.raku '^sub[[:space:]]+cmd-snapshot\(' \
        | grep -vE '^[[:space:]]*#' | grep -qE "['\"]--type['\"]" \
        || w51_snap_hits="${w51_snap_hits}clients/raku/sync/src/un.raku: cmd-snapshot does not accept --type
"
fi
for csf in clients/csharp/sync/src/Un.cs clients/dotnet/sync/src/Un.cs clients/dotnet/async/src/Un.cs; do
    [ -f "$csf" ] || continue
    awk '
        /^[[:space:]]*\/\// { next }
        !on && /arg[[:space:]]*==[[:space:]]*"--type"/ {
            on = 1; d = 0; seen = 0
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if ($0 ~ /;[[:space:]]*$/ && !seen) exit
            next
        }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if ((seen && d <= 0) || (!seen && $0 ~ /;[[:space:]]*$/) || ++n > 20) exit
        }
    ' "$csf" 2>/dev/null | grep -qF 'SnapshotCloneType' \
        || w51_snap_hits="${w51_snap_hits}${csf}: --type does not route to SnapshotCloneType
"
done
if [ -n "$w51_snap_hits" ]; then
    echo "FAIL: snapshot CLI --clone/--lock/--unlock/--type parity regression"
    printf '%s' "$w51_snap_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 51-4: Python sync+async forward vcpu= in _handle_session_command and
# network_mode= in _handle_service_command; PHP sync+async remove the
# "Will be applied after creation" stub; Java sync+async handleSession handles
# -s and --audit.
w51_core_hits=""
for pyf in clients/python/sync/src/un.py clients/python/async/src/un_async.py; do
    [ -f "$pyf" ] || continue
    w39_indent_body "$pyf" '^(async[[:space:]]+)?def[[:space:]]+_handle_session_command\(' \
        | awk '
            /^[[:space:]]*#/ { next }
            { line = $0; sub(/#.*$/, "", line) }
            !in_call && line ~ /create_session\(/ {
                in_call = 1; pd = 0
                sub(/^.*create_session/, "create_session", line)
            }
            in_call {
                print line
                t = line; o = gsub(/\(/, "", t); t = line; c = gsub(/\)/, "", t)
                pd += o - c
                if (pd <= 0) in_call = 0
            }
        ' | grep -qE 'vcpu[[:space:]]*=' \
        || w51_core_hits="${w51_core_hits}${pyf}: _handle_session_command never forwards vcpu= to create_session
"
    w39_indent_body "$pyf" '^(async[[:space:]]+)?def[[:space:]]+_handle_service_command\(' \
        | awk '
            /^[[:space:]]*#/ { next }
            { line = $0; sub(/#.*$/, "", line) }
            !in_call && line ~ /create_service\(/ {
                in_call = 1; pd = 0
                sub(/^.*create_service/, "create_service", line)
            }
            in_call {
                print line
                t = line; o = gsub(/\(/, "", t); t = line; c = gsub(/\)/, "", t)
                pd += o - c
                if (pd <= 0) in_call = 0
            }
        ' | grep -qE 'network_mode[[:space:]]*=' \
        || w51_core_hits="${w51_core_hits}${pyf}: _handle_service_command never forwards network_mode= to create_service
"
done
for phpf in clients/php/sync/src/un.php clients/php/async/src/UnsandboxAsync.php; do
    [ -f "$phpf" ] || continue
    w51_php_stub=$(grep -nHF 'Will be applied after creation' "$phpf" 2>/dev/null || true)
    [ -n "$w51_php_stub" ] && w51_core_hits="${w51_core_hits}${w51_php_stub}
"
done
for jf in clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java; do
    [ -f "$jf" ] || continue
    w51_java_sess=$(w39_brace_body "$jf" '^[[:space:]]*private[[:space:]]+static[[:space:]]+void[[:space:]]+handleSession\(' | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w51_java_sess" ]; then
        w51_core_hits="${w51_core_hits}${jf}: handleSession not found
"
    else
        for tok in '"-s"' '"--audit"'; do
            printf '%s\n' "$w51_java_sess" | grep -qF -- "$tok" \
                || w51_core_hits="${w51_core_hits}${jf}: handleSession missing $tok handling
"
        done
    fi
done
if [ -n "$w51_core_hits" ]; then
    echo "FAIL: Python vcpu/network_mode forwarding, PHP stub, or Java handleSession -s/--audit regression"
    printf '%s' "$w51_core_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 52-1: cmdSession/CmdSession/cmd_session in TS/Kotlin/Dart/C#/F#/Groovy/R/ObjC
# must handle /freeze and /unfreeze instead of falling through to POST /sessions.
w52_freeze_hits=""
for spec in \
    "brace:clients/typescript/sync/src/un.ts:^async function cmdSession\\(" \
    "brace:clients/kotlin/sync/src/un.kt:^fun cmdSession\\(" \
    "brace:clients/dart/sync/src/un.dart:^Future<void> cmdSession\\(" \
    "brace:clients/csharp/sync/src/Un.cs:^[[:space:]]*static void CmdSession\\(" \
    "indent:clients/fsharp/sync/src/un.fs:^let cmdSession[[:space:]]" \
    "brace:clients/groovy/sync/src/un.groovy:^def cmdSession\\(" \
    "brace:clients/r/sync/src/un.r:^cmd_session[[:space:]]*<-[[:space:]]*function" \
    "brace:clients/objective-c/sync/src/un.m:^void cmdSession\\("
do
    w52_kind="${spec%%:*}"
    w52_rest="${spec#*:}"
    w52_f="${w52_rest%%:*}"
    w52_re="${w52_rest#*:}"
    [ -f "$w52_f" ] || continue
    if [ "$w52_kind" = "indent" ]; then
        w52_body=$(w39_indent_body "$w52_f" "$w52_re" | grep -vE '^[[:space:]]*(//|\*|#)')
    else
        w52_body=$(w39_brace_body "$w52_f" "$w52_re" | grep -vE '^[[:space:]]*(//|\*|#)')
    fi
    if [ -z "$w52_body" ]; then
        w52_freeze_hits="${w52_freeze_hits}${w52_f}: session CLI handler not found
"
    else
        printf '%s\n' "$w52_body" | grep -qE '(/freeze|([Ss]ession_?[Ff]reeze))([^A-Za-z0-9_]|$)' \
            || w52_freeze_hits="${w52_freeze_hits}${w52_f}: session CLI handler missing /freeze dispatch
"
        printf '%s\n' "$w52_body" | grep -qE '(/unfreeze|([Ss]ession_?[Uu]nfreeze))([^A-Za-z0-9_]|$)' \
            || w52_freeze_hits="${w52_freeze_hits}${w52_f}: session CLI handler missing /unfreeze dispatch
"
    fi
done
if [ -n "$w52_freeze_hits" ]; then
    echo "FAIL: session CLI --freeze/--unfreeze falls through to POST /sessions"
    printf '%s' "$w52_freeze_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 52-2: port parsing validation in TS/ObjC/Perl/Ruby and 1..65535 bounds
# check in Go sync/async parsePorts.
w52_ports_hits=""
if [ -f clients/typescript/sync/src/un.ts ]; then
    w52_ts_p=$(grep -nHE '\.map\([[:space:]]*p[[:space:]]*=>[[:space:]]*parseInt\([[:space:]]*p\.trim\(\)[[:space:]]*\)[[:space:]]*\)' \
        clients/typescript/sync/src/un.ts 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w52_ts_p" ] && w52_ports_hits="${w52_ports_hits}${w52_ts_p}
"
fi
if [ -f clients/objective-c/sync/src/un.m ]; then
    w52_m_p=$(grep -nHF '[p intValue]' clients/objective-c/sync/src/un.m 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w52_m_p" ] && w52_ports_hits="${w52_ports_hits}${w52_m_p}
"
fi
if [ -f clients/perl/sync/src/un.pl ]; then
    w52_pl_p=$(grep -nHE "map[[:space:]]*\\{[[:space:]]*int\\(\\\$_\\)[[:space:]]*\\}[[:space:]]*split\\([[:space:]]*','[[:space:]]*," \
        clients/perl/sync/src/un.pl 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w52_pl_p" ] && w52_ports_hits="${w52_ports_hits}${w52_pl_p}
"
fi
for rbf in clients/ruby/sync/src/un.rb clients/ruby/async/src/un_async.rb; do
    [ -f "$rbf" ] || continue
    w52_rb_p=$(grep -nHE '(ports.*split\([^)]*\)\.map\(&:to_i\)|\.map\(&:to_i\).*port)' \
        "$rbf" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w52_rb_p" ] && w52_ports_hits="${w52_ports_hits}${w52_rb_p}
"
done
for gf in clients/go/sync/src/un.go clients/go/async/src/un_async.go; do
    [ -f "$gf" ] || continue
    w52_go_pp=$(w39_brace_body "$gf" '^func parsePorts\(' | grep -vE '^[[:space:]]*//')
    if [ -z "$w52_go_pp" ]; then
        w52_ports_hits="${w52_ports_hits}${gf}: parsePorts not found
"
    elif ! printf '%s\n' "$w52_go_pp" | grep -qF '65535'; then
        w52_ports_hits="${w52_ports_hits}${gf}: parsePorts missing 65535 bounds check
"
    fi
done
if [ -n "$w52_ports_hits" ]; then
    echo "FAIL: unvalidated port parsing in TS/ObjC/Perl/Ruby or missing 65535 check in Go parsePorts"
    printf '%s' "$w52_ports_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 52-3: .NET async must guard exit_code ecEl.GetInt32() with JsonValueKind.Number,
# and Swift redeployService must not branch on bootstrap.hasPrefix("http://").
w52_w3_hits=""
if [ -f clients/dotnet/async/src/Un.cs ]; then
    w52_dn_ec=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] ~ /ecEl\.GetInt32\(\)/) {
                    ctx = (i > 2 ? L[i-2] : "") "\n" (i > 1 ? L[i-1] : "") "\n" L[i] "\n" (i < NR ? L[i+1] : "")
                    if (ctx ~ /"exit_code"/ && ctx !~ /JsonValueKind\.Number/) {
                        print FILENAME ":" i ":" L[i]
                    }
                }
            }
        }
    ' clients/dotnet/async/src/Un.cs 2>/dev/null)
    [ -n "$w52_dn_ec" ] && w52_w3_hits="${w52_w3_hits}${w52_dn_ec}
"
fi
if [ -f clients/swift/sync/src/un.swift ]; then
    w52_sw_rd=$(w39_brace_body clients/swift/sync/src/un.swift '^func redeployService\(' | grep -vE '^[[:space:]]*//')
    if [ -z "$w52_sw_rd" ]; then
        w52_w3_hits="${w52_w3_hits}clients/swift/sync/src/un.swift: redeployService not found
"
    elif printf '%s\n' "$w52_sw_rd" | grep -qF 'bootstrap.hasPrefix("http://")'; then
        w52_w3_hits="${w52_w3_hits}clients/swift/sync/src/un.swift: redeployService branches on bootstrap.hasPrefix(\"http://\")
"
    fi
fi
if [ -n "$w52_w3_hits" ]; then
    echo "FAIL: .NET async unguarded ecEl.GetInt32() or Swift redeployService bootstrap.hasPrefix(\"http://\")"
    printf '%s' "$w52_w3_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 52-4: OCaml main dispatches "snapshot" ::, Haskell/Elixir/Erlang snapshot
# CLI handlers dispatch --lock/--unlock (and Haskell parseServiceArgs has no bare
# Just (read v)), Lua session CLI handles -f/--file, and Prolog service_redeploy
# validates ServiceId with set_path_id(ServiceId).
w52_w4_hits=""
if [ -f clients/ocaml/sync/src/un.ml ]; then
    w52_ml_main=$(awk '
        /^let[[:space:]]+main[[:space:]]*\(\)[[:space:]]*=/ { on = 1; print; next }
        on && /^let[[:space:]]+\(\)[[:space:]]*=/ { exit }
        on { print }
    ' clients/ocaml/sync/src/un.ml 2>/dev/null)
    if [ -z "$w52_ml_main" ]; then
        w52_w4_hits="${w52_w4_hits}clients/ocaml/sync/src/un.ml: main not found
"
    elif ! printf '%s\n' "$w52_ml_main" | grep -qE '"snapshot"[[:space:]]*::'; then
        w52_w4_hits="${w52_w4_hits}clients/ocaml/sync/src/un.ml: main missing \"snapshot\" :: dispatch
"
    fi
fi
if [ -f "$hs_src" ]; then
    w52_hs_snap=$(w39_indent_body "$hs_src" '^parseSnapshot[[:space:]]+[^:]' | grep -vE '^[[:space:]]*--')
    if [ -z "$w52_hs_snap" ]; then
        w52_w4_hits="${w52_w4_hits}${hs_src}: parseSnapshot not found
"
    else
        for tok in --lock --unlock; do
            printf '%s\n' "$w52_hs_snap" | grep -qF -- "\"$tok\"" \
                || w52_w4_hits="${w52_w4_hits}${hs_src}: parseSnapshotArgs missing $tok dispatch
"
        done
    fi
    w52_hs_svc=$(w39_indent_body "$hs_src" '^parseService[[:space:]]+[^:]' | grep -vE '^[[:space:]]*--')
    if [ -z "$w52_hs_svc" ]; then
        w52_w4_hits="${w52_w4_hits}${hs_src}: parseService not found
"
    elif printf '%s\n' "$w52_hs_svc" | grep -qE 'Just[[:space:]]*\([[:space:]]*read[[:space:]]+v[[:space:]]*\)'; then
        w52_w4_hits="${w52_w4_hits}${hs_src}: parseServiceArgs has bare Just (read v)
"
    fi
fi
if [ -f "$ex_src" ]; then
    w52_ex_snap=$(awk '
        /^[[:space:]]*defp?[[:space:]]+snapshot_command\(/ { on = 1; print; next }
        on && /^[[:space:]]*defp?[[:space:]]+/ && !/^[[:space:]]*defp?[[:space:]]+snapshot_command\(/ { exit }
        on { print }
    ' "$ex_src" 2>/dev/null | grep -vE '^[[:space:]]*#')
    if [ -z "$w52_ex_snap" ]; then
        w52_w4_hits="${w52_w4_hits}${ex_src}: snapshot_command not found
"
    else
        for tok in --lock --unlock; do
            printf '%s\n' "$w52_ex_snap" | grep -qF -- "\"$tok\"" \
                || w52_w4_hits="${w52_w4_hits}${ex_src}: snapshot_command missing $tok dispatch
"
        done
    fi
fi
if [ -f "$erl_src" ]; then
    w52_erl_snap=$(awk '
        /^snapshot_command\(/ { on = 1; print; next }
        on && /^[a-z][a-zA-Z0-9_]*\(/ && !/^snapshot_command\(/ { exit }
        on { print }
    ' "$erl_src" 2>/dev/null | grep -vE '^[[:space:]]*%')
    if [ -z "$w52_erl_snap" ]; then
        w52_w4_hits="${w52_w4_hits}${erl_src}: snapshot_command not found
"
    else
        for tok in --lock --unlock; do
            printf '%s\n' "$w52_erl_snap" | grep -qF -- "\"$tok\"" \
                || w52_w4_hits="${w52_w4_hits}${erl_src}: snapshot_command missing $tok dispatch
"
        done
    fi
fi
if [ -f clients/lua/sync/src/un.lua ]; then
    w52_lua_sess=$(awk '
        !on && /^[[:space:]]*elseif[[:space:]]+cmd[[:space:]]*==[[:space:]]*"session"[[:space:]]+then/ {
            on = 1; ind = match($0, /[^[:space:]]/) - 1; print; next
        }
        on {
            if ($0 !~ /^[[:space:]]*(--|$)/) {
                cur = match($0, /[^[:space:]]/) - 1
                if (cur <= ind && $0 ~ /^[[:space:]]*(elseif|else|end)([^A-Za-z0-9_]|$)/) exit
            }
            print
        }
    ' clients/lua/sync/src/un.lua 2>/dev/null | grep -vE '^[[:space:]]*--')
    if [ -z "$w52_lua_sess" ]; then
        w52_w4_hits="${w52_w4_hits}clients/lua/sync/src/un.lua: session CLI block not found
"
    else
        printf '%s\n' "$w52_lua_sess" | grep -qF '"-f"' \
            || w52_w4_hits="${w52_w4_hits}clients/lua/sync/src/un.lua: session CLI missing -f handling
"
        printf '%s\n' "$w52_lua_sess" | grep -qE '"--files?"' \
            || w52_w4_hits="${w52_w4_hits}clients/lua/sync/src/un.lua: session CLI missing --file handling
"
    fi
fi
if [ -f "$prolog_src" ]; then
    w52_pro_rd=$(awk '
        /^service_redeploy\(/ { on = 1; print; next }
        on && /^[^[:space:]]/ { on = 0 }
        on { print }
    ' "$prolog_src" 2>/dev/null | grep -vE '^[[:space:]]*%')
    if [ -z "$w52_pro_rd" ]; then
        w52_w4_hits="${w52_w4_hits}${prolog_src}: service_redeploy not found
"
    elif ! printf '%s\n' "$w52_pro_rd" | grep -qE 'set_path_id\([[:space:]]*ServiceId[[:space:]]*\)'; then
        w52_w4_hits="${w52_w4_hits}${prolog_src}: service_redeploy missing set_path_id(ServiceId)
"
    fi
fi
if [ -n "$w52_w4_hits" ]; then
    echo "FAIL: OCaml snapshot, Haskell/Elixir/Erlang snapshot/vcpu, Lua session -f/--file, or Prolog set_path_id regression"
    printf '%s' "$w52_w4_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 53 helper: print a balanced-parenthesis S-expression block starting at RE.
w53_paren_body() {
    W53_RE="$2" awk '
        BEGIN { re = ENVIRON["W53_RE"] }
        !on && $0 ~ re { on = 1 }
        on {
            print
            t = $0
            gsub(/"([^"\\]|\\.)*"/, "", t)
            sub(/;.*$/, "", t)
            o = gsub(/\(/, "", t); c = gsub(/\)/, "", t)
            d += o - c; if (o > 0) seen = 1
            if ((seen && d <= 0) || ++n > 400) exit
        }' "$1" 2>/dev/null
}

# Wave 53-1: all 11 Wave 53 SDKs (C++/AWK/V/PowerShell/Clojure/Lisp/Scheme/
# Fortran/COBOL/Forth/Prolog) must dispatch session --freeze/--unfreeze in
# their session CLI handlers, and C++ must not use unguarded vcpu = stoi(argv[++i]).
w53_freeze_hits=""
if [ -f clients/cpp/sync/src/un.cpp ]; then
    w53_cpp_sess=$(
        {
            w39_brace_body clients/cpp/sync/src/un.cpp '^[[:space:]]*if[[:space:]]*\([[:space:]]*cmd_type[[:space:]]*==[[:space:]]*"session"[[:space:]]*\)'
            w39_brace_body clients/cpp/sync/src/un.cpp '^void[[:space:]]+cmd_session\('
        } | grep -vE '^[[:space:]]*(//|\*)'
    )
    if [ -z "$w53_cpp_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}clients/cpp/sync/src/un.cpp: session CLI handler not found
"
    else
        printf '%s\n' "$w53_cpp_sess" | grep -qF -- '"--freeze"' \
            || w53_freeze_hits="${w53_freeze_hits}clients/cpp/sync/src/un.cpp: session CLI missing --freeze flag
"
        printf '%s\n' "$w53_cpp_sess" | grep -qF -- '"--unfreeze"' \
            || w53_freeze_hits="${w53_freeze_hits}clients/cpp/sync/src/un.cpp: session CLI missing --unfreeze flag
"
        printf '%s\n' "$w53_cpp_sess" | grep -qE '(/freeze|session_freeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}clients/cpp/sync/src/un.cpp: session CLI missing /freeze dispatch
"
        printf '%s\n' "$w53_cpp_sess" | grep -qE '(/unfreeze|session_unfreeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}clients/cpp/sync/src/un.cpp: session CLI missing /unfreeze dispatch
"
    fi
    w53_cpp_vcpu=$(grep -nHE 'vcpu[[:space:]]*=[[:space:]]*stoi\([[:space:]]*argv\[\+\+i\][[:space:]]*\)' \
        clients/cpp/sync/src/un.cpp 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_cpp_vcpu" ] && w53_freeze_hits="${w53_freeze_hits}${w53_cpp_vcpu}
"
fi
if [ -f "$awk_src" ]; then
    w53_awk_sess=$(w39_brace_body "$awk_src" '^[[:space:]]*if[[:space:]]*\(ARGV\[1\][[:space:]]*==[[:space:]]*"session"\)' \
        | grep -vE '^[[:space:]]*#')
    if [ -z "$w53_awk_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${awk_src}: session CLI handler not found
"
    else
        printf '%s\n' "$w53_awk_sess" | grep -qF -- '"--freeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${awk_src}: session CLI missing --freeze flag
"
        printf '%s\n' "$w53_awk_sess" | grep -qF -- '"--unfreeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${awk_src}: session CLI missing --unfreeze flag
"
        printf '%s\n' "$w53_awk_sess" | grep -qE '(/freeze|session_freeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${awk_src}: session CLI missing /freeze dispatch
"
        printf '%s\n' "$w53_awk_sess" | grep -qE '(/unfreeze|session_unfreeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${awk_src}: session CLI missing /unfreeze dispatch
"
    fi
fi
if [ -f clients/v/sync/src/un.v ]; then
    w53_v_sess=$(
        {
            w39_brace_body clients/v/sync/src/un.v "^[[:space:]]*if[[:space:]]+args\\[1\\][[:space:]]*==[[:space:]]*'session'"
            w39_brace_body clients/v/sync/src/un.v '^fn[[:space:]]+cmd_session\('
        } | grep -vE '^[[:space:]]*//'
    )
    if [ -z "$w53_v_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}clients/v/sync/src/un.v: session CLI handler not found
"
    else
        printf '%s\n' "$w53_v_sess" | grep -qF -- "'--freeze'" \
            || w53_freeze_hits="${w53_freeze_hits}clients/v/sync/src/un.v: session CLI missing --freeze flag
"
        printf '%s\n' "$w53_v_sess" | grep -qF -- "'--unfreeze'" \
            || w53_freeze_hits="${w53_freeze_hits}clients/v/sync/src/un.v: session CLI missing --unfreeze flag
"
        printf '%s\n' "$w53_v_sess" | grep -qE '(/freeze|session_freeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}clients/v/sync/src/un.v: session CLI missing /freeze dispatch
"
        printf '%s\n' "$w53_v_sess" | grep -qE '(/unfreeze|session_unfreeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}clients/v/sync/src/un.v: session CLI missing /unfreeze dispatch
"
    fi
fi
if [ -f clients/powershell/sync/src/un.ps1 ]; then
    w53_ps_sess=$(w39_brace_body clients/powershell/sync/src/un.ps1 '^function[[:space:]]+Invoke-Session([^A-Za-z0-9_-]|$)' \
        | grep -vE '^[[:space:]]*#')
    if [ -z "$w53_ps_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}clients/powershell/sync/src/un.ps1: Invoke-Session not found
"
    else
        printf '%s\n' "$w53_ps_sess" | grep -qF -- '--freeze' \
            || w53_freeze_hits="${w53_freeze_hits}clients/powershell/sync/src/un.ps1: Invoke-Session missing --freeze flag
"
        printf '%s\n' "$w53_ps_sess" | grep -qF -- '--unfreeze' \
            || w53_freeze_hits="${w53_freeze_hits}clients/powershell/sync/src/un.ps1: Invoke-Session missing --unfreeze flag
"
        printf '%s\n' "$w53_ps_sess" | grep -qE '(/freeze|[Ss]ession-?[Ff]reeze|[Ff]reeze-?[Ss]ession)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}clients/powershell/sync/src/un.ps1: Invoke-Session missing /freeze dispatch
"
        printf '%s\n' "$w53_ps_sess" | grep -qE '(/unfreeze|[Ss]ession-?[Uu]nfreeze|[Uu]nfreeze-?[Ss]ession)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}clients/powershell/sync/src/un.ps1: Invoke-Session missing /unfreeze dispatch
"
    fi
fi
if [ -f "$clj_src" ]; then
    w53_clj_sess=$(
        {
            w39_indent_body "$clj_src" '^\(defn[[:space:]]+session-command([[:space:]]|$)'
            awk '
                !on && /^[[:space:]]*\(=[[:space:]]+\(first[[:space:]]+args\)[[:space:]]+"session"\)/ { on = 1 }
                on && /^[[:space:]]*\(=[[:space:]]+\(first[[:space:]]+args\)[[:space:]]+"service"\)/ { exit }
                on { print }
            ' "$clj_src" 2>/dev/null
            grep -E 'mode[[:space:]]+:session' "$clj_src" 2>/dev/null || true
        } | grep -vE '^[[:space:]]*;'
    )
    if [ -z "$w53_clj_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${clj_src}: session CLI handler not found
"
    else
        printf '%s\n' "$w53_clj_sess" | grep -qF -- '"--freeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${clj_src}: session CLI missing --freeze flag
"
        printf '%s\n' "$w53_clj_sess" | grep -qF -- '"--unfreeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${clj_src}: session CLI missing --unfreeze flag
"
        printf '%s\n' "$w53_clj_sess" | grep -qE '(/freeze|session-freeze|freeze-session)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${clj_src}: session CLI missing /freeze dispatch
"
        printf '%s\n' "$w53_clj_sess" | grep -qE '(/unfreeze|session-unfreeze|unfreeze-session)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${clj_src}: session CLI missing /unfreeze dispatch
"
    fi
fi
if [ -f "$lisp_src" ]; then
    w53_lisp_sess=$(
        {
            w39_indent_body "$lisp_src" '^\(defun[[:space:]]+session-cmd([[:space:]]|$)'
            w53_paren_body "$lisp_src" '^[[:space:]]*\(\(string=[[:space:]]+\(first[[:space:]]+args\)[[:space:]]+"session"\)'
        } | grep -vE '^[[:space:]]*;'
    )
    if [ -z "$w53_lisp_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${lisp_src}: session CLI handler not found
"
    else
        printf '%s\n' "$w53_lisp_sess" | grep -qF -- '"--freeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${lisp_src}: session CLI missing --freeze flag
"
        printf '%s\n' "$w53_lisp_sess" | grep -qF -- '"--unfreeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${lisp_src}: session CLI missing --unfreeze flag
"
        printf '%s\n' "$w53_lisp_sess" | grep -qE '(/freeze|session-freeze|freeze-session)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${lisp_src}: session CLI missing /freeze dispatch
"
        printf '%s\n' "$w53_lisp_sess" | grep -qE '(/unfreeze|session-unfreeze|unfreeze-session)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${lisp_src}: session CLI missing /unfreeze dispatch
"
    fi
fi
if [ -f "$scm_src" ]; then
    w53_scm_sess=$(
        {
            w39_indent_body "$scm_src" '^\(define[[:space:]]+\(session-cmd([[:space:]]|$)'
            w53_paren_body "$scm_src" '^[[:space:]]*\(\(equal\?[[:space:]]+\(car[[:space:]]+args\)[[:space:]]+"session"\)'
        } | grep -vE '^[[:space:]]*;'
    )
    if [ -z "$w53_scm_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${scm_src}: session CLI handler not found
"
    else
        printf '%s\n' "$w53_scm_sess" | grep -qF -- '"--freeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${scm_src}: session CLI missing --freeze flag
"
        printf '%s\n' "$w53_scm_sess" | grep -qF -- '"--unfreeze"' \
            || w53_freeze_hits="${w53_freeze_hits}${scm_src}: session CLI missing --unfreeze flag
"
        printf '%s\n' "$w53_scm_sess" | grep -qE '(/freeze|session-freeze|freeze-session)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${scm_src}: session CLI missing /freeze dispatch
"
        printf '%s\n' "$w53_scm_sess" | grep -qE '(/unfreeze|session-unfreeze|unfreeze-session)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${scm_src}: session CLI missing /unfreeze dispatch
"
    fi
fi
if [ -f "$f90_src" ]; then
    w53_f90_sess=$(awk '
        /^[[:space:]]*subroutine[[:space:]]+handle_session[( ]/ { on = 1 }
        on { print }
        on && /^[[:space:]]*end[[:space:]]+subroutine[[:space:]]+handle_session/ { exit }
    ' "$f90_src" 2>/dev/null | grep -vE '^[[:space:]]*!')
    if [ -z "$w53_f90_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${f90_src}: handle_session not found
"
    else
        printf '%s\n' "$w53_f90_sess" | grep -qF -- '--freeze' \
            || w53_freeze_hits="${w53_freeze_hits}${f90_src}: handle_session missing --freeze flag
"
        printf '%s\n' "$w53_f90_sess" | grep -qF -- '--unfreeze' \
            || w53_freeze_hits="${w53_freeze_hits}${f90_src}: handle_session missing --unfreeze flag
"
        printf '%s\n' "$w53_f90_sess" | grep -qiE '(/freeze|session_freeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${f90_src}: handle_session missing /freeze dispatch
"
        printf '%s\n' "$w53_f90_sess" | grep -qiE '(/unfreeze|session_unfreeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${f90_src}: handle_session missing /unfreeze dispatch
"
    fi
fi
if [ -f "$cob_src" ]; then
    w53_cob_sess=$(awk '
        !on && /^[[:space:]]*HANDLE-SESSION\./ { on = 1; print; next }
        on && /^[[:space:]]{7}[A-Z][A-Z0-9-]*\.[[:space:]]*$/ { exit }
        on { print }
    ' "$cob_src" 2>/dev/null | grep -vE '^[[:space:]]*(\*|\*>)')
    if [ -z "$w53_cob_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${cob_src}: HANDLE-SESSION not found
"
    else
        printf '%s\n' "$w53_cob_sess" | grep -qF -- '--freeze' \
            || w53_freeze_hits="${w53_freeze_hits}${cob_src}: HANDLE-SESSION missing --freeze flag
"
        printf '%s\n' "$w53_cob_sess" | grep -qF -- '--unfreeze' \
            || w53_freeze_hits="${w53_freeze_hits}${cob_src}: HANDLE-SESSION missing --unfreeze flag
"
        printf '%s\n' "$w53_cob_sess" | grep -qiE '(/freeze|SESSION-FREEZE)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${cob_src}: HANDLE-SESSION missing /freeze dispatch
"
        printf '%s\n' "$w53_cob_sess" | grep -qiE '(/unfreeze|SESSION-UNFREEZE)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${cob_src}: HANDLE-SESSION missing /unfreeze dispatch
"
    fi
fi
if [ -f "$forth_src" ]; then
    w53_forth_sess=$(awk '
        !on && /^:[[:space:]]+handle-session([[:space:]]|$)/ { on = 1; print; next }
        on && /^;[[:space:]]*$/ { print; exit }
        on { print }
    ' "$forth_src" 2>/dev/null | grep -vE '^[[:space:]]*\\([[:space:]]|$)')
    if [ -z "$w53_forth_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${forth_src}: handle-session not found
"
    else
        printf '%s\n' "$w53_forth_sess" | grep -qF -- '--freeze' \
            || w53_freeze_hits="${w53_freeze_hits}${forth_src}: handle-session missing --freeze flag
"
        printf '%s\n' "$w53_forth_sess" | grep -qF -- '--unfreeze' \
            || w53_freeze_hits="${w53_freeze_hits}${forth_src}: handle-session missing --unfreeze flag
"
        printf '%s\n' "$w53_forth_sess" | grep -qE '(/freeze|session-freeze)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${forth_src}: handle-session missing /freeze dispatch
"
        printf '%s\n' "$w53_forth_sess" | grep -qE '(/unfreeze|session-unfreeze)([^A-Za-z0-9_-]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${forth_src}: handle-session missing /unfreeze dispatch
"
    fi
fi
if [ -f "$prolog_src" ]; then
    w53_pro_sess=$(awk '
        /^handle_session\(/ { on = 1; print; next }
        on && /^[a-z][a-zA-Z0-9_]*\(/ && !/^handle_session\(/ { exit }
        on { print }
    ' "$prolog_src" 2>/dev/null | grep -vE '^[[:space:]]*%')
    if [ -z "$w53_pro_sess" ]; then
        w53_freeze_hits="${w53_freeze_hits}${prolog_src}: handle_session not found
"
    else
        printf '%s\n' "$w53_pro_sess" | grep -qF -- '--freeze' \
            || w53_freeze_hits="${w53_freeze_hits}${prolog_src}: handle_session missing --freeze flag
"
        printf '%s\n' "$w53_pro_sess" | grep -qF -- '--unfreeze' \
            || w53_freeze_hits="${w53_freeze_hits}${prolog_src}: handle_session missing --unfreeze flag
"
        printf '%s\n' "$w53_pro_sess" | grep -qE '(/freeze|session_freeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${prolog_src}: handle_session missing /freeze dispatch
"
        printf '%s\n' "$w53_pro_sess" | grep -qE '(/unfreeze|session_unfreeze)([^A-Za-z0-9_]|$)' \
            || w53_freeze_hits="${w53_freeze_hits}${prolog_src}: handle_session missing /unfreeze dispatch
"
    fi
fi
if [ -n "$w53_freeze_hits" ]; then
    echo "FAIL: session CLI --freeze/--unfreeze missing in Wave 53 SDK(s) or unguarded C++ stoi(argv[++i])"
    printf '%s' "$w53_freeze_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 53-2: reject raw jq split(",") | map(tonumber) / gsub(" "; "") | tonumber
# in Fortran/COBOL/Forth/Prolog and unvalidated table.insert(ports, tonumber(p)) in Lua.
w53_w2_hits=""
for f in "$f90_src" "$cob_src" "$forth_src" "$prolog_src"; do
    [ -f "$f" ] || continue
    w53_jq_p=$(grep -nHE '(\|[[:space:]]*map\([[:space:]]*tonumber[[:space:]]*\)|gsub\(" "; ""\)[[:space:]]*\|[[:space:]]*tonumber[[:space:]]*\))' \
        "$f" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_jq_p" ] && w53_w2_hits="${w53_w2_hits}${w53_jq_p}
"
done
if [ -f clients/lua/sync/src/un.lua ]; then
    w53_lua_p=$(grep -nHE 'table\.insert\([[:space:]]*ports[[:space:]]*,[[:space:]]*tonumber\(' \
        clients/lua/sync/src/un.lua 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_lua_p" ] && w53_w2_hits="${w53_w2_hits}${w53_lua_p}
"
fi
if [ -n "$w53_w2_hits" ]; then
    echo "FAIL: unvalidated jq map(tonumber) / Lua table.insert(ports, tonumber(p)) port parsing"
    printf '%s' "$w53_w2_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 53-3: reject unvalidated port-parsing regressions across the 10 Slice U3
# SDKs (Python sync+async, Java sync+async, Swift, Crystal, Dart, F#, Groovy,
# Julia, Raku) and verify 65535 bounds checking appears in each.
w53_ports_hits=""
for pyf in clients/python/sync/src/un.py clients/python/async/src/un_async.py; do
    [ -f "$pyf" ] || continue
    w53_py_p=$(grep -nHE '\[[[:space:]]*int\([[:space:]]*p\.strip\(\)[[:space:]]*\)[[:space:]]+for[[:space:]]+p[[:space:]]+in[[:space:]]+args\.ports\.split' \
        "$pyf" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_py_p" ] && w53_ports_hits="${w53_ports_hits}${w53_py_p}
"
done
for jf in clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java; do
    [ -f "$jf" ] || continue
    w53_j_skip=$(grep -nHE '(//[[:space:]]*[Ss]kip[[:space:]]+(invalid|non-numeric)[[:space:]]+port|catch[[:space:]]*\([[:space:]]*NumberFormatException[[:space:]]+ignored[[:space:]]*\))' \
        "$jf" 2>/dev/null || true)
    [ -n "$w53_j_skip" ] && w53_ports_hits="${w53_ports_hits}${w53_j_skip}
"
    w53_j_loop=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /for[[:space:]]*\([[:space:]]*String[[:space:]]+p[[:space:]]*:[[:space:]]*ports\.split\(/) continue
                for (j = i + 1; j <= i + 12 && j <= NR; j++) {
                    if (L[j] ~ /catch[[:space:]]*\([[:space:]]*NumberFormatException/) {
                        has_stmt = 0
                        for (k = j + 1; k <= j + 6 && k <= NR; k++) {
                            if (L[k] ~ /^[[:space:]]*\}/) break
                            if (L[k] !~ /^[[:space:]]*($|\/\/|\/\*|\*)/) { has_stmt = 1; break }
                        }
                        if (!has_stmt) print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$jf" 2>/dev/null)
    [ -n "$w53_j_loop" ] && w53_ports_hits="${w53_ports_hits}${w53_j_loop}
"
done
if [ -f clients/swift/sync/src/un.swift ]; then
    w53_sw_p=$(grep -nHE '\.compactMap[[:space:]]*\{[[:space:]]*Int\([[:space:]]*\$0\.trimmingCharacters' \
        clients/swift/sync/src/un.swift 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_sw_p" ] && w53_ports_hits="${w53_ports_hits}${w53_sw_p}
"
fi
if [ -f clients/crystal/sync/src/un.cr ]; then
    w53_cr_p=$(grep -nHE "ports_str\\.split\\(['\"],['\"]\\)\\.map\\(&\\.to_i\\)" \
        clients/crystal/sync/src/un.cr 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_cr_p" ] && w53_ports_hits="${w53_ports_hits}${w53_cr_p}
"
fi
if [ -f clients/dart/sync/src/un.dart ]; then
    w53_dt_p=$(grep -nHE '\.map\([[:space:]]*\([[:space:]]*p[[:space:]]*\)[[:space:]]*=>[[:space:]]*int\.parse\([[:space:]]*p\.trim\(\)[[:space:]]*\)[[:space:]]*\)' \
        clients/dart/sync/src/un.dart 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_dt_p" ] && w53_ports_hits="${w53_ports_hits}${w53_dt_p}
"
fi
if [ -f "$fs_src" ]; then
    w53_fs_p=$(grep -nHE 'box[[:space:]]*\([[:space:]]*int[[:space:]]*\([[:space:]]*p\.Trim\(\)[[:space:]]*\)[[:space:]]*\)' \
        "$fs_src" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_fs_p" ] && w53_ports_hits="${w53_ports_hits}${w53_fs_p}
"
fi
if [ -f "$gr_src" ]; then
    w53_gr_p=$(grep -nHE '\.collect[[:space:]]*\{[[:space:]]*it\.trim\(\)\.toInteger\(\)[[:space:]]*\}' \
        "$gr_src" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_gr_p" ] && w53_ports_hits="${w53_ports_hits}${w53_gr_p}
"
fi
if [ -f clients/julia/sync/src/un.jl ]; then
    w53_jl_p=$(grep -nHE '\[[[:space:]]*parse\([[:space:]]*Int,[[:space:]]*strip\([[:space:]]*p[[:space:]]*\)[[:space:]]*\)[[:space:]]+for[[:space:]]+p[[:space:]]+in' \
        clients/julia/sync/src/un.jl 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_jl_p" ] && w53_ports_hits="${w53_ports_hits}${w53_jl_p}
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w53_rk_p=$(grep -nHE "\\\$ports\\.split\\(['\"],['\"]\\)>>\\.Int" \
        clients/raku/sync/src/un.raku 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_rk_p" ] && w53_ports_hits="${w53_ports_hits}${w53_rk_p}
"
fi
for pf in \
    clients/python/sync/src/un.py \
    clients/python/async/src/un_async.py \
    clients/java/sync/src/Un.java \
    clients/java/async/src/UnsandboxAsync.java \
    clients/swift/sync/src/un.swift \
    clients/crystal/sync/src/un.cr \
    clients/dart/sync/src/un.dart \
    clients/fsharp/sync/src/un.fs \
    clients/groovy/sync/src/un.groovy \
    clients/julia/sync/src/un.jl \
    clients/raku/sync/src/un.raku; do
    [ -f "$pf" ] || continue
    if ! grep -nHF '65535' "$pf" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" | grep -q .; then
        w53_ports_hits="${w53_ports_hits}${pf}: missing 65535 port bounds check
"
    fi
done
if [ -n "$w53_ports_hits" ]; then
    echo "FAIL: unvalidated port parsing or missing 65535 bounds check in Wave 53 U3 SDK(s)"
    printf '%s' "$w53_ports_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 53-4: .NET sync GetInt/GetLong/GetDouble must guard with JsonValueKind.Number
# (and GetString/GetStr with JsonValueKind.String), and Objective-C must not have
# unguarded [[result objectForKey:@"exit_code"] intValue].
w53_w4_hits=""
if [ -f clients/dotnet/sync/src/Un.cs ]; then
    w53_dn_sync=$(awk '
        { L[NR] = $0 }
        END {
            req["GetInt"] = "JsonValueKind\\.Number"
            req["GetLong"] = "JsonValueKind\\.Number"
            req["GetDouble"] = "JsonValueKind\\.Number"
            req["GetString"] = "JsonValueKind\\.String"
            req["GetStr"] = "JsonValueKind\\.String"
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                for (fn in req) {
                    if (L[i] ~ "private[[:space:]]+static[[:space:]]+[A-Za-z?]+[[:space:]]+" fn "\\(") {
                        seen[fn] = 1
                        ctx = L[i] " " (i < NR ? L[i + 1] : "") " " (i + 1 < NR ? L[i + 2] : "")
                        if (ctx !~ req[fn]) {
                            print FILENAME ":" i ": " fn " missing " req[fn] " guard"
                        }
                    }
                }
            }
            for (fn in req) {
                if (!seen[fn]) print FILENAME ": " fn " helper not found"
            }
        }
    ' clients/dotnet/sync/src/Un.cs 2>/dev/null)
    [ -n "$w53_dn_sync" ] && w53_w4_hits="${w53_w4_hits}${w53_dn_sync}
"
fi
if [ -f "$m_src" ]; then
    w53_m_ec=$(grep -nHE '\[\[[[:space:]]*result[[:space:]]+objectForKey:@"exit_code"[[:space:]]*\][[:space:]]+intValue\]' \
        "$m_src" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w53_m_ec" ] && w53_w4_hits="${w53_w4_hits}${w53_m_ec}
"
    w53_m_exec=$(w39_brace_body "$m_src" '^void[[:space:]]+cmdExecute\(' | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w53_m_exec" ]; then
        w53_w4_hits="${w53_w4_hits}${m_src}: cmdExecute not found
"
    elif ! printf '%s\n' "$w53_m_exec" | grep -qF 'respondsToSelector:@selector(intValue)'; then
        w53_w4_hits="${w53_w4_hits}${m_src}: cmdExecute missing respondsToSelector:@selector(intValue) guard
"
    fi
fi
if [ -n "$w53_w4_hits" ]; then
    echo "FAIL: .NET sync JsonValueKind guard or Objective-C exit_code NSNull guard regression"
    printf '%s' "$w53_w4_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 54-1: C++, D, and Kotlin CLIs must dispatch "snapshot" with --list,
# --info, --delete, --lock, --unlock, and --clone.
w54_snap_hits=""
for f in clients/cpp/sync/src/un.cpp clients/d/sync/src/un.d; do
    [ -f "$f" ] || continue
    w54_snap_block=$(awk '
        /^[[:space:]]*(int|void)[[:space:]]+main[[:space:]]*\(/ { in_main = 1 }
        in_main && !on && $0 ~ /(==[[:space:]]*"snapshot"|strcmp\([^,]+,[[:space:]]*"snapshot"\))/ { on = 1; d = 0; opened = 0 }
        on {
            print
            s = $0
            o = gsub(/\{/, "{", s); c = gsub(/\}/, "}", s)
            d += o - c
            if (o > 0) opened = 1
            if (opened && d <= 0) exit
        }
    ' "$f" 2>/dev/null | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w54_snap_block" ]; then
        w54_snap_hits="${w54_snap_hits}${f}: main missing \"snapshot\" CLI dispatch
"
    else
        for flag in --list --info --delete --lock --unlock --clone; do
            printf '%s\n' "$w54_snap_block" | grep -qF -- "$flag" \
                || w54_snap_hits="${w54_snap_hits}${f}: snapshot CLI dispatch missing ${flag}
"
        done
    fi
done
if [ -f clients/kotlin/sync/src/un.kt ]; then
    w54_kt_main=$(w39_brace_body clients/kotlin/sync/src/un.kt '^fun[[:space:]]+main\(' | grep -vE '^[[:space:]]*(//|\*)')
    w54_kt_parse=$(w39_brace_body clients/kotlin/sync/src/un.kt '^fun[[:space:]]+parseArgs\(' | grep -vE '^[[:space:]]*(//|\*)')
    w54_kt_snap=$(w39_brace_body clients/kotlin/sync/src/un.kt '^fun[[:space:]]+cmdSnapshot\(' | grep -vE '^[[:space:]]*(//|\*)')
    if ! printf '%s\n' "$w54_kt_main" | grep -qE '"snapshot"[[:space:]]*->|==[[:space:]]*"snapshot"'; then
        w54_snap_hits="${w54_snap_hits}clients/kotlin/sync/src/un.kt: main missing \"snapshot\" CLI dispatch
"
    fi
    if ! printf '%s\n' "$w54_kt_parse" | grep -qE '"snapshot"[[:space:]]*->|==[[:space:]]*"snapshot"'; then
        w54_snap_hits="${w54_snap_hits}clients/kotlin/sync/src/un.kt: parseArgs missing \"snapshot\" command handling
"
    fi
    if [ -z "$w54_kt_snap" ]; then
        w54_snap_hits="${w54_snap_hits}clients/kotlin/sync/src/un.kt: cmdSnapshot not found
"
    else
        for spec in \
            '--list:snapshotList|/snapshots' \
            '--info:snapshotGet|snapshotInfo|/snapshots' \
            '--delete:snapshotDelete|DELETE' \
            '--lock:snapshotLock|/lock' \
            '--unlock:snapshotUnlock|/unlock' \
            '--clone:snapshotClone|/clone'; do
            fl="${spec%%:*}"
            pat="${spec#*:}"
            printf '%s\n' "$w54_kt_snap" | grep -qE "($pat)" \
                || w54_snap_hits="${w54_snap_hits}clients/kotlin/sync/src/un.kt: cmdSnapshot missing ${fl} handler
"
            w54_kt_flag=$(printf '%s\n' "$w54_kt_parse" | awk -v fl="$fl" '
                !on && index($0, "\"" fl "\"") > 0 { on = 1; d = 0; opened = 0 }
                on {
                    print
                    s = $0
                    o = gsub(/\{/, "{", s); c = gsub(/\}/, "}", s)
                    d += o - c
                    if (o > 0) opened = 1
                    if ((opened && d <= 0) || (!opened && index($0, "->") > 0 && $0 !~ /\{[[:space:]]*$/)) exit
                }
            ')
            printf '%s\n' "$w54_kt_flag" | grep -qF '"snapshot"' \
                || w54_snap_hits="${w54_snap_hits}clients/kotlin/sync/src/un.kt: parseArgs ${fl} missing \"snapshot\" branch
"
        done
    fi
fi
if [ -n "$w54_snap_hits" ]; then
    echo "FAIL: snapshot CLI dispatch missing in C++, D, or Kotlin (Wave 54-1)"
    printf '%s' "$w54_snap_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 54-2: all 14 U1+U2 SDKs must wire --lock & --unlock in service CLI,
# and Groovy/Kotlin/Dart must not restrict --lock/--unlock to image only.
w54_svclock_hits=""
while IFS=$'\t' read -r f hdr lpat upat; do
    [ -f "$f" ] || continue
    w54_smain=$(awk '
        /^[[:space:]]*(int|void)[[:space:]]+main[[:space:]]*\(/ { in_main = 1 }
        in_main && !on && $0 ~ /==[[:space:]]*"service"/ { on = 1; d = 0; opened = 0 }
        on {
            print
            s = $0
            o = gsub(/\{/, "{", s); c = gsub(/\}/, "}", s)
            d += o - c
            if (o > 0) opened = 1
            if (opened && d <= 0) exit
        }
    ' "$f" 2>/dev/null | grep -vE '^[[:space:]]*(//|\*)')
    printf '%s\n' "$w54_smain" | grep -qF -- '--lock' \
        || w54_svclock_hits="${w54_svclock_hits}${f}: main service block missing --lock
"
    printf '%s\n' "$w54_smain" | grep -qF -- '--unlock' \
        || w54_svclock_hits="${w54_svclock_hits}${f}: main service block missing --unlock
"
    w54_scmd=$(w39_brace_body "$f" "$hdr" | grep -vE '^[[:space:]]*(//|\*)')
    printf '%s\n' "$w54_scmd" | grep -qE "($lpat)" \
        || w54_svclock_hits="${w54_svclock_hits}${f}: cmdService missing lock dispatch
"
    printf '%s\n' "$w54_scmd" | grep -qE "($upat)" \
        || w54_svclock_hits="${w54_svclock_hits}${f}: cmdService missing unlock dispatch
"
done <<'EOF_W54_2'
clients/cpp/sync/src/un.cpp	^void[[:space:]]+cmd_service\(	service_lock|/lock	service_unlock|/unlock
clients/d/sync/src/un.d	^void[[:space:]]+cmdService\(	serviceLock|/lock	serviceUnlock|/unlock
EOF_W54_2
# Groovy / Kotlin / Dart: reject image-only --lock/--unlock gating and require
# service branch in parseArgs plus lock/unlock in cmdService.
if [ -f clients/kotlin/sync/src/un.kt ]; then
    w54_kt_io=$(grep -nHE '^[[:space:]]*if[[:space:]]*\([[:space:]]*result\.command[[:space:]]*==[[:space:]]*"image"[[:space:]]*\)[[:space:]]*result\.image(Lock|Unlock)' \
        clients/kotlin/sync/src/un.kt 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w54_kt_io" ] && w54_svclock_hits="${w54_svclock_hits}${w54_kt_io}
"
    w54_kt_parse2=$(w39_brace_body clients/kotlin/sync/src/un.kt '^fun[[:space:]]+parseArgs\(' | grep -vE '^[[:space:]]*(//|\*)')
    for fl in --lock --unlock; do
        w54_kt_fl=$(printf '%s\n' "$w54_kt_parse2" | awk -v fl="$fl" '
            !on && index($0, "\"" fl "\"") > 0 { on = 1; d = 0; opened = 0 }
            on {
                print
                s = $0
                o = gsub(/\{/, "{", s); c = gsub(/\}/, "}", s)
                d += o - c
                if (o > 0) opened = 1
                if ((opened && d <= 0) || (!opened && index($0, "->") > 0 && $0 !~ /\{[[:space:]]*$/)) exit
            }
        ')
        printf '%s\n' "$w54_kt_fl" | grep -qF '"service"' \
            || w54_svclock_hits="${w54_svclock_hits}clients/kotlin/sync/src/un.kt: parseArgs ${fl} missing \"service\" branch
"
    done
    w54_kt_svc=$(w39_brace_body clients/kotlin/sync/src/un.kt '^fun[[:space:]]+cmdService\(' | grep -vE '^[[:space:]]*(//|\*)')
    printf '%s\n' "$w54_kt_svc" | grep -qE '(serviceLock|/lock)' \
        || w54_svclock_hits="${w54_svclock_hits}clients/kotlin/sync/src/un.kt: cmdService missing serviceLock
"
    printf '%s\n' "$w54_kt_svc" | grep -qE '(serviceUnlock|/unlock)' \
        || w54_svclock_hits="${w54_svclock_hits}clients/kotlin/sync/src/un.kt: cmdService missing serviceUnlock
"
fi
if [ -f "$gr_src" ]; then
    w54_gr_io=$(grep -nHE "^[[:space:]]*if[[:space:]]*\\([[:space:]]*args\\.command[[:space:]]*==[[:space:]]*['\"]image['\"][[:space:]]*\\)[[:space:]]*args\\.image(Lock|Unlock)" \
        "$gr_src" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w54_gr_io" ] && w54_svclock_hits="${w54_svclock_hits}${w54_gr_io}
"
    w54_gr_parse=$(w39_brace_body "$gr_src" '^def[[:space:]]+parseArgs\(' | grep -vE '^[[:space:]]*(//|\*)')
    for fl in --lock --unlock; do
        w54_gr_case=$(printf '%s\n' "$w54_gr_parse" | awk -v fl="$fl" '
            !on && $0 ~ ("case[[:space:]]+[\x27\"]" fl "[\x27\"][[:space:]]*:") { on = 1; next }
            on && $0 ~ /^[[:space:]]*(case[[:space:]]+|default[[:space:]]*:)/ { exit }
            on { print }
        ')
        printf '%s\n' "$w54_gr_case" | grep -qE "['\"]service['\"]" \
            || w54_svclock_hits="${w54_svclock_hits}${gr_src}: parseArgs ${fl} missing 'service' branch
"
    done
    w54_gr_svc=$(w39_brace_body "$gr_src" '^def[[:space:]]+cmdService\(' | grep -vE '^[[:space:]]*(//|\*)')
    printf '%s\n' "$w54_gr_svc" | grep -qE '(serviceLock|/lock)' \
        || w54_svclock_hits="${w54_svclock_hits}${gr_src}: cmdService missing serviceLock
"
    printf '%s\n' "$w54_gr_svc" | grep -qE '(serviceUnlock|/unlock)' \
        || w54_svclock_hits="${w54_svclock_hits}${gr_src}: cmdService missing serviceUnlock
"
fi
if [ -f clients/dart/sync/src/un.dart ]; then
    w54_dt_parse=$(w39_brace_body clients/dart/sync/src/un.dart '^Args[[:space:]]+parseArgs\(' | grep -vE '^[[:space:]]*(//|\*)')
    for fl in --lock --unlock; do
        w54_dt_case=$(printf '%s\n' "$w54_dt_parse" | awk -v fl="$fl" '
            !on && $0 ~ ("case[[:space:]]+[\x27\"]" fl "[\x27\"][[:space:]]*:") { on = 1; next }
            on && $0 ~ /^[[:space:]]*(case[[:space:]]+|default[[:space:]]*:)/ { exit }
            on { print }
        ')
        printf '%s\n' "$w54_dt_case" | grep -qE "['\"]service['\"]" \
            || w54_svclock_hits="${w54_svclock_hits}clients/dart/sync/src/un.dart: parseArgs ${fl} missing 'service' branch
"
    done
    w54_dt_svc=$(w39_brace_body clients/dart/sync/src/un.dart '^Future<void>[[:space:]]+cmdService\(' | grep -vE '^[[:space:]]*(//|\*)')
    printf '%s\n' "$w54_dt_svc" | grep -qE '(serviceLock|/lock)' \
        || w54_svclock_hits="${w54_svclock_hits}clients/dart/sync/src/un.dart: cmdService missing serviceLock
"
    printf '%s\n' "$w54_dt_svc" | grep -qE '(serviceUnlock|/unlock)' \
        || w54_svclock_hits="${w54_svclock_hits}clients/dart/sync/src/un.dart: cmdService missing serviceUnlock
"
fi
if [ -f "$ex_src" ]; then
    grep -qE 'defp?[[:space:]]+service_command\([[:space:]]*\[[[:space:]]*"--lock"' "$ex_src" \
        || w54_svclock_hits="${w54_svclock_hits}${ex_src}: service_command missing --lock clause
"
    grep -qE 'defp?[[:space:]]+service_command\([[:space:]]*\[[[:space:]]*"--unlock"' "$ex_src" \
        || w54_svclock_hits="${w54_svclock_hits}${ex_src}: service_command missing --unlock clause
"
fi
if [ -f "$erl_src" ]; then
    grep -qE '^[[:space:]]*service_command\([[:space:]]*\[[[:space:]]*"--lock"' "$erl_src" \
        || w54_svclock_hits="${w54_svclock_hits}${erl_src}: service_command missing --lock clause
"
    grep -qE '^[[:space:]]*service_command\([[:space:]]*\[[[:space:]]*"--unlock"' "$erl_src" \
        || w54_svclock_hits="${w54_svclock_hits}${erl_src}: service_command missing --unlock clause
"
fi
if [ -f "$hs_src" ]; then
    grep -qE 'parseServiceArgs[[:space:]]+\("--lock"' "$hs_src" \
        || w54_svclock_hits="${w54_svclock_hits}${hs_src}: parseServiceArgs missing --lock
"
    grep -qE 'parseServiceArgs[[:space:]]+\("--unlock"' "$hs_src" \
        || w54_svclock_hits="${w54_svclock_hits}${hs_src}: parseServiceArgs missing --unlock
"
    grep -qE 'ServiceLock[[:space:]]' "$hs_src" \
        || w54_svclock_hits="${w54_svclock_hits}${hs_src}: ServiceLock dispatch missing
"
    grep -qE 'ServiceUnlock[[:space:]]' "$hs_src" \
        || w54_svclock_hits="${w54_svclock_hits}${hs_src}: ServiceUnlock dispatch missing
"
fi
if [ -f "$clj_src" ]; then
    w54_clj_svc=$(w53_paren_body "$clj_src" '^\(defn[[:space:]]+service-command[[:space:]]' | grep -vE '^[[:space:]]*;')
    printf '%s\n' "$w54_clj_svc" | grep -qE '(service-lock|/lock)' \
        || w54_svclock_hits="${w54_svclock_hits}${clj_src}: service-command missing service-lock
"
    printf '%s\n' "$w54_clj_svc" | grep -qE '(service-unlock|/unlock)' \
        || w54_svclock_hits="${w54_svclock_hits}${clj_src}: service-command missing service-unlock
"
fi
if [ -f "$lisp_src" ]; then
    w54_lisp_svc=$(awk '
        !on && /\(string=[[:space:]]+\(first[[:space:]]+args\)[[:space:]]+"service"\)/ { on = 1; d = 0 }
        on {
            print
            s = $0
            sub(/;.*$/, "", s)
            d += gsub(/\(/, "(", s) - gsub(/\)/, ")", s)
            if (d <= 0) exit
        }
    ' "$lisp_src" 2>/dev/null | grep -vE '^[[:space:]]*;')
    printf '%s\n' "$w54_lisp_svc" | grep -qF -- '"--lock"' \
        || w54_svclock_hits="${w54_svclock_hits}${lisp_src}: service CLI missing --lock
"
    printf '%s\n' "$w54_lisp_svc" | grep -qF -- '"--unlock"' \
        || w54_svclock_hits="${w54_svclock_hits}${lisp_src}: service CLI missing --unlock
"
fi
if [ -f "$scm_src" ]; then
    w54_scm_svc=$(awk '
        !on && /\(equal\?[[:space:]]+\(car[[:space:]]+args\)[[:space:]]+"service"\)/ { on = 1; d = 0 }
        on {
            print
            s = $0
            sub(/;.*$/, "", s)
            d += gsub(/\(/, "(", s) - gsub(/\)/, ")", s)
            if (d <= 0) exit
        }
    ' "$scm_src" 2>/dev/null | grep -vE '^[[:space:]]*;')
    printf '%s\n' "$w54_scm_svc" | grep -qF -- '"--lock"' \
        || w54_svclock_hits="${w54_svclock_hits}${scm_src}: service CLI missing --lock
"
    printf '%s\n' "$w54_scm_svc" | grep -qF -- '"--unlock"' \
        || w54_svclock_hits="${w54_svclock_hits}${scm_src}: service CLI missing --unlock
"
fi
if [ -f clients/lua/sync/src/un.lua ]; then
    w54_lua_svc=$(awk '
        /^[[:space:]]*elseif[[:space:]]+cmd[[:space:]]*==[[:space:]]*"service"[[:space:]]+then/ { on = 1; next }
        on && /^[[:space:]]*elseif[[:space:]]+cmd[[:space:]]*==[[:space:]]*"/ { exit }
        on { print }
    ' clients/lua/sync/src/un.lua 2>/dev/null | grep -vE '^[[:space:]]*--')
    printf '%s\n' "$w54_lua_svc" | grep -qF -- '"--lock"' \
        || w54_svclock_hits="${w54_svclock_hits}clients/lua/sync/src/un.lua: service CLI missing --lock
"
    printf '%s\n' "$w54_lua_svc" | grep -qF -- '"--unlock"' \
        || w54_svclock_hits="${w54_svclock_hits}clients/lua/sync/src/un.lua: service CLI missing --unlock
"
fi
if [ -f clients/julia/sync/src/un.jl ]; then
    w54_jl_svc=$(awk '
        /^function[[:space:]]+cmd_service\(/ { on = 1; print; next }
        on && /^end[[:space:]]*$/ { print; exit }
        on { print }
    ' clients/julia/sync/src/un.jl 2>/dev/null | grep -vE '^[[:space:]]*#')
    printf '%s\n' "$w54_jl_svc" | grep -qE '(service_lock|/lock)' \
        || w54_svclock_hits="${w54_svclock_hits}clients/julia/sync/src/un.jl: cmd_service missing service_lock
"
    printf '%s\n' "$w54_jl_svc" | grep -qE '(service_unlock|/unlock)' \
        || w54_svclock_hits="${w54_svclock_hits}clients/julia/sync/src/un.jl: cmd_service missing service_unlock
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w54_rk_svc=$(w39_brace_body clients/raku/sync/src/un.raku '^sub[[:space:]]+cmd-service\(' | grep -vE '^[[:space:]]*#')
    printf '%s\n' "$w54_rk_svc" | grep -qF -- '--lock' \
        || w54_svclock_hits="${w54_svclock_hits}clients/raku/sync/src/un.raku: cmd-service missing --lock
"
    printf '%s\n' "$w54_rk_svc" | grep -qF -- '--unlock' \
        || w54_svclock_hits="${w54_svclock_hits}clients/raku/sync/src/un.raku: cmd-service missing --unlock
"
fi
if [ -n "$w54_svclock_hits" ]; then
    echo "FAIL: service CLI --lock/--unlock wiring missing or image-only gated (Wave 54-2)"
    printf '%s' "$w54_svclock_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 54-3: reject unguarded --vcpu parse patterns across U1-U4.
w54_vcpu_hits=""
for spec in \
    'clients/d/sync/src/un.d:(vcpu|resizeVcpu)[[:space:]]*=[[:space:]]*to!int\(args\[\+\+i\]\)' \
    'clients/nim/sync/src/un.nim:vcpu[[:space:]]*=[[:space:]]*parseInt\(args\[i\+1\]\)' \
    'clients/fsharp/sync/src/un.fs:int[[:space:]]+argv\.\[i\]' \
    'clients/java/sync/src/Un.java:vcpu[[:space:]]*=[[:space:]]*Integer\.parseInt\(args\[\+\+i\]\)' \
    'clients/java/async/src/UnsandboxAsync.java:vcpu[[:space:]]*=[[:space:]]*Integer\.parseInt\(args\[\+\+i\]\)' \
    'clients/crystal/sync/src/un.cr:args\[:vcpu\][[:space:]]*=[[:space:]]*v\.to_i' \
    'clients/fortran/sync/src/un.f90:read\(arg,[[:space:]]*\*\)[[:space:]]*resize_vcpu' \
    'clients/raku/sync/src/un.raku:\$vcpu[[:space:]]*=[[:space:]]*@args\[\$i\]\.Int' \
    'clients/perl/sync/src/un.pl:\$options\{vcpu\}[[:space:]]*=[[:space:]]*int\(\$ARGV\[\+\+\$i\]\)' \
    'clients/php/sync/src/un.php:\(int\)\(\$argv\[\$i\][[:space:]]*\?\?[[:space:]]*1\)' \
    'clients/php/async/src/UnsandboxAsync.php:\(int\)\(\$argv\[\$i\][[:space:]]*\?\?[[:space:]]*1\)' \
    'clients/swift/sync/src/un.swift:Int\(args\[i\]\)[[:space:]]*\?\?[[:space:]]*1' \
    'clients/objective-c/sync/src/un.m:\[\[args[[:space:]]+objectAtIndex:\+\+i\][[:space:]]+intValue\]' \
    'clients/rust/sync/src/lib.rs:opts\.vcpu[[:space:]]*=[[:space:]]*args\[i[[:space:]]*\+[[:space:]]*1\]\.parse\(\)\.ok\(\)' \
    'clients/rust/async/src/lib.rs:opts\.vcpu[[:space:]]*=[[:space:]]*args\[i[[:space:]]*\+[[:space:]]*1\]\.parse\(\)\.ok\(\)'; do
    f="${spec%%:*}"
    pat="${spec#*:}"
    [ -f "$f" ] || continue
    h=$(grep -nHE -- "$pat" "$f" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$h" ] && w54_vcpu_hits="${w54_vcpu_hits}${h}
"
done
# Zig: reject unguarded parseInt(i32, args[i], 10) catch 0 without 1..8 bounds check.
if [ -f clients/zig/sync/src/un.zig ]; then
    w54_zig_v=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /parseInt\(i32,[[:space:]]*args\[i\],[[:space:]]*10\)[[:space:]]*catch[[:space:]]*0/) continue
                ctx = L[i]
                for (j = i + 1; j <= i + 3 && j <= NR; j++) ctx = ctx " " L[j]
                if (L[i] ~ /vcpu[[:space:]]*=/ || ctx !~ /<[[:space:]]*1/ || ctx !~ />[[:space:]]*8/) {
                    print FILENAME ":" i ":" L[i]
                }
            }
        }
    ' clients/zig/sync/src/un.zig 2>/dev/null)
    [ -n "$w54_zig_v" ] && w54_vcpu_hits="${w54_vcpu_hits}${w54_zig_v}
"
fi
# .NET sync & async: reject int.TryParse(args[++i], out result.Vcpu) without < 1 / > 8 bounds.
for dnf in clients/dotnet/sync/src/Un.cs clients/dotnet/async/src/Un.cs; do
    [ -f "$dnf" ] || continue
    w54_dn_v=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /int\.TryParse\(args\[\+\+i\],[[:space:]]*out[[:space:]]+result\.Vcpu\)/) continue
                ctx = L[i]
                for (j = i + 1; j <= i + 3 && j <= NR; j++) ctx = ctx " " L[j]
                if (ctx !~ /<[[:space:]]*1/ || ctx !~ />[[:space:]]*8/) {
                    print FILENAME ":" i ":" L[i]
                }
            }
        }
    ' "$dnf" 2>/dev/null)
    [ -n "$w54_dn_v" ] && w54_vcpu_hits="${w54_vcpu_hits}${w54_dn_v}
"
done
if [ -n "$w54_vcpu_hits" ]; then
    echo "FAIL: unguarded --vcpu parsing regression (Wave 54-3)"
    printf '%s' "$w54_vcpu_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 54-4: failed/timeout/cancelled status guards must accompany exit_code
# handling in Perl, Python sync/async, Lua, Crystal, Groovy, Dart, and Elixir.
w54_rc_hits=""
w54_check_exit_status() {
    local f="$1" pat="$2" win="$3"
    [ -f "$f" ] || return 0
    W54_PAT="$pat" awk -v W="$win" '
        BEGIN { P = ENVIRON["W54_PAT"] }
        function iscomment(s) { return s ~ /^[[:space:]]*(\/\/|#|;|--|\*)/ }
        { L[NR] = $0 }
        END {
            found = 0
            for (i = 1; i <= NR; i++) {
                if (iscomment(L[i]) || L[i] !~ P) continue
                found++
                lo = (i - 3 > 1) ? i - 3 : 1
                hi = (i + W < NR) ? i + W : NR
                ctx = ""
                for (j = lo; j <= hi; j++) if (!iscomment(L[j])) ctx = ctx " " L[j]
                if (ctx !~ /failed/ || ctx !~ /timeout/ || ctx !~ /cancelled/) {
                    print FILENAME ":" i ": exit_code without failed/timeout/cancelled guard: " L[i]
                }
            }
            if (!found) print FILENAME ": no exit_code handler matched"
        }
    ' "$f" 2>/dev/null
}
while IFS=$'\t' read -r f win pat; do
    h=$(w54_check_exit_status "$f" "$pat" "$win")
    [ -n "$h" ] && w54_rc_hits="${w54_rc_hits}${h}
"
done <<'EOF_W54_4'
clients/perl/sync/src/un.pl	6	\$result->\{exit_code\}[[:space:]]*//
clients/python/sync/src/un.py	30	(result|exec_result)\.get\("exit_code",
clients/python/async/src/un_async.py	30	(result|exec_result)\.get\("exit_code",
clients/lua/sync/src/un.lua	12	tonumber\(result\.exit_code\)
clients/crystal/sync/src/un.cr	18	result\["exit_code"\]\?
clients/groovy/sync/src/un.groovy	12	(def[[:space:]]+ec[[:space:]]*=[[:space:]]*result\.exit_code|output\.exit_code[[:space:]]+instanceof)
clients/dart/sync/src/un.dart	18	result\['exit_code'\]
clients/elixir/sync/src/un.ex	12	(job\["exit_code"\]|extract_json_int\(response,[[:space:]]*"exit_code"\)|case[[:space:]]+result\["exit_code"\])
EOF_W54_4
if [ -n "$w54_rc_hits" ]; then
    echo "FAIL: exit_code handling missing failed/timeout/cancelled status guard (Wave 54-4)"
    printf '%s' "$w54_rc_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 55-1: all 7 U1 SDKs (D, Zig, Elixir, Erlang, Haskell, Raku, Julia) must
# parse and dispatch --freeze and --unfreeze inside their session CLI block.
w55_sess_hits=""
if [ -f clients/d/sync/src/un.d ]; then
    w55_d_sess=$(w39_brace_body clients/d/sync/src/un.d 'if \(args\[1\] == "session"\)' | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w55_d_sess" ]; then
        w55_sess_hits="${w55_sess_hits}clients/d/sync/src/un.d: session CLI block not found
"
    else
        printf '%s\n' "$w55_d_sess" | grep -qF -- '"--freeze"' \
            || w55_sess_hits="${w55_sess_hits}clients/d/sync/src/un.d: session CLI missing --freeze parse
"
        printf '%s\n' "$w55_d_sess" | grep -qF -- '"--unfreeze"' \
            || w55_sess_hits="${w55_sess_hits}clients/d/sync/src/un.d: session CLI missing --unfreeze parse
"
        printf '%s\n' "$w55_d_sess" | grep -qE '(sessionFreeze|/freeze)' \
            || w55_sess_hits="${w55_sess_hits}clients/d/sync/src/un.d: session CLI missing sessionFreeze dispatch
"
        printf '%s\n' "$w55_d_sess" | grep -qE '(sessionUnfreeze|/unfreeze)' \
            || w55_sess_hits="${w55_sess_hits}clients/d/sync/src/un.d: session CLI missing sessionUnfreeze dispatch
"
    fi
fi
if [ -f clients/zig/sync/src/un.zig ]; then
    w55_zig_sess=$(w39_brace_body clients/zig/sync/src/un.zig 'if \(mem\.eql\(u8, args\[1\], "session"\)\)' | grep -vE '^[[:space:]]*//')
    if [ -z "$w55_zig_sess" ]; then
        w55_sess_hits="${w55_sess_hits}clients/zig/sync/src/un.zig: session CLI block not found
"
    else
        printf '%s\n' "$w55_zig_sess" | grep -qF -- '"--freeze"' \
            || w55_sess_hits="${w55_sess_hits}clients/zig/sync/src/un.zig: session CLI missing --freeze parse
"
        printf '%s\n' "$w55_zig_sess" | grep -qF -- '"--unfreeze"' \
            || w55_sess_hits="${w55_sess_hits}clients/zig/sync/src/un.zig: session CLI missing --unfreeze parse
"
        printf '%s\n' "$w55_zig_sess" | grep -qE '(sessionFreeze|/freeze)' \
            || w55_sess_hits="${w55_sess_hits}clients/zig/sync/src/un.zig: session CLI missing sessionFreeze dispatch
"
        printf '%s\n' "$w55_zig_sess" | grep -qE '(sessionUnfreeze|/unfreeze)' \
            || w55_sess_hits="${w55_sess_hits}clients/zig/sync/src/un.zig: session CLI missing sessionUnfreeze dispatch
"
    fi
fi
if [ -f "$ex_src" ]; then
    w55_ex_sess=$(awk '
        /^[[:space:]]*defp?[[:space:]]+session_command\(/ { on = 1; print; next }
        on && /^[[:space:]]*defp?[[:space:]]+/ && $0 !~ /session_command\(/ { on = 0 }
        on { print }
    ' "$ex_src" 2>/dev/null | grep -vE '^[[:space:]]*#')
    if [ -z "$w55_ex_sess" ]; then
        w55_sess_hits="${w55_sess_hits}${ex_src}: session_command not found
"
    else
        printf '%s\n' "$w55_ex_sess" | grep -qF -- '"--freeze"' \
            || w55_sess_hits="${w55_sess_hits}${ex_src}: session_command missing --freeze parse
"
        printf '%s\n' "$w55_ex_sess" | grep -qF -- '"--unfreeze"' \
            || w55_sess_hits="${w55_sess_hits}${ex_src}: session_command missing --unfreeze parse
"
        printf '%s\n' "$w55_ex_sess" | grep -qE '((cli_)?session_freeze|/freeze)' \
            || w55_sess_hits="${w55_sess_hits}${ex_src}: session_command missing session_freeze dispatch
"
        printf '%s\n' "$w55_ex_sess" | grep -qE '((cli_)?session_unfreeze|/unfreeze)' \
            || w55_sess_hits="${w55_sess_hits}${ex_src}: session_command missing session_unfreeze dispatch
"
    fi
fi
if [ -f "$erl_src" ]; then
    w55_erl_sess=$(awk '
        /^session_command\(/ { on = 1; print; next }
        on && /^[a-z][a-zA-Z0-9_]*\(/ && !/^session_command\(/ { on = 0 }
        on { print }
    ' "$erl_src" 2>/dev/null | grep -vE '^[[:space:]]*%')
    if [ -z "$w55_erl_sess" ]; then
        w55_sess_hits="${w55_sess_hits}${erl_src}: session_command not found
"
    else
        printf '%s\n' "$w55_erl_sess" | grep -qF -- '"--freeze"' \
            || w55_sess_hits="${w55_sess_hits}${erl_src}: session_command missing --freeze parse
"
        printf '%s\n' "$w55_erl_sess" | grep -qF -- '"--unfreeze"' \
            || w55_sess_hits="${w55_sess_hits}${erl_src}: session_command missing --unfreeze parse
"
        printf '%s\n' "$w55_erl_sess" | grep -qE '((cli_)?session_freeze|/freeze)' \
            || w55_sess_hits="${w55_sess_hits}${erl_src}: session_command missing session_freeze dispatch
"
        printf '%s\n' "$w55_erl_sess" | grep -qE '((cli_)?session_unfreeze|/unfreeze)' \
            || w55_sess_hits="${w55_sess_hits}${erl_src}: session_command missing session_unfreeze dispatch
"
    fi
fi
if [ -f "$hs_src" ]; then
    grep -qE 'parseSessionArgs[[:space:]]+\("--freeze"' "$hs_src" \
        || w55_sess_hits="${w55_sess_hits}${hs_src}: parseSessionArgs missing --freeze
"
    grep -qE 'parseSessionArgs[[:space:]]+\("--unfreeze"' "$hs_src" \
        || w55_sess_hits="${w55_sess_hits}${hs_src}: parseSessionArgs missing --unfreeze
"
    w55_hs_sess=$(awk '
        /^sessionCommand[[:space:]]/ { on = 1; print; next }
        on && /^[a-z][a-zA-Z0-9_]*([[:space:]]+::|[[:space:]])/ && !/^sessionCommand[[:space:]]/ { exit }
        on { print }
    ' "$hs_src" 2>/dev/null | grep -vE '^[[:space:]]*--')
    printf '%s\n' "$w55_hs_sess" | grep -qE 'SessionFreeze[[:space:]]' \
        && printf '%s\n' "$w55_hs_sess" | grep -qE '(/freeze|sessionFreeze)' \
        || w55_sess_hits="${w55_sess_hits}${hs_src}: sessionCommand missing SessionFreeze dispatch
"
    printf '%s\n' "$w55_hs_sess" | grep -qE 'SessionUnfreeze[[:space:]]' \
        && printf '%s\n' "$w55_hs_sess" | grep -qE '(/unfreeze|sessionUnfreeze)' \
        || w55_sess_hits="${w55_sess_hits}${hs_src}: sessionCommand missing SessionUnfreeze dispatch
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w55_rk_sess=$(w39_brace_body clients/raku/sync/src/un.raku '^sub[[:space:]]+cmd-session\(' | grep -vE '^[[:space:]]*#')
    if [ -z "$w55_rk_sess" ]; then
        w55_sess_hits="${w55_sess_hits}clients/raku/sync/src/un.raku: cmd-session not found
"
    else
        printf '%s\n' "$w55_rk_sess" | grep -qE "['\"]--freeze['\"]" \
            || w55_sess_hits="${w55_sess_hits}clients/raku/sync/src/un.raku: cmd-session missing --freeze parse
"
        printf '%s\n' "$w55_rk_sess" | grep -qE "['\"]--unfreeze['\"]" \
            || w55_sess_hits="${w55_sess_hits}clients/raku/sync/src/un.raku: cmd-session missing --unfreeze parse
"
        printf '%s\n' "$w55_rk_sess" | grep -qE '(session-freeze|/freeze)' \
            || w55_sess_hits="${w55_sess_hits}clients/raku/sync/src/un.raku: cmd-session missing session-freeze dispatch
"
        printf '%s\n' "$w55_rk_sess" | grep -qE '(session-unfreeze|/unfreeze)' \
            || w55_sess_hits="${w55_sess_hits}clients/raku/sync/src/un.raku: cmd-session missing session-unfreeze dispatch
"
    fi
fi
if [ -f clients/julia/sync/src/un.jl ]; then
    w55_jl_tbl=$(awk '
        /@add_arg_table![[:space:]]+s\["session"\][[:space:]]+begin/ { on = 1; print; next }
        on && /^[[:space:]]*end[[:space:]]*$/ { exit }
        on { print }
    ' clients/julia/sync/src/un.jl 2>/dev/null | grep -vE '^[[:space:]]*#')
    w55_jl_sess=$(awk '
        /^function[[:space:]]+cmd_session\(/ { on = 1; print; next }
        on && /^end[[:space:]]*$/ { print; exit }
        on { print }
    ' clients/julia/sync/src/un.jl 2>/dev/null | grep -vE '^[[:space:]]*#')
    printf '%s\n' "$w55_jl_tbl" | grep -qF -- '"--freeze"' \
        || w55_sess_hits="${w55_sess_hits}clients/julia/sync/src/un.jl: session arg table missing --freeze
"
    printf '%s\n' "$w55_jl_tbl" | grep -qF -- '"--unfreeze"' \
        || w55_sess_hits="${w55_sess_hits}clients/julia/sync/src/un.jl: session arg table missing --unfreeze
"
    printf '%s\n' "$w55_jl_sess" | grep -qE '(session_freeze|/freeze)' \
        || w55_sess_hits="${w55_sess_hits}clients/julia/sync/src/un.jl: cmd_session missing session_freeze dispatch
"
    printf '%s\n' "$w55_jl_sess" | grep -qE '(session_unfreeze|/unfreeze)' \
        || w55_sess_hits="${w55_sess_hits}clients/julia/sync/src/un.jl: cmd_session missing session_unfreeze dispatch
"
fi
if [ -n "$w55_sess_hits" ]; then
    echo "FAIL: session CLI --freeze/--unfreeze parse or dispatch missing (Wave 55-1)"
    printf '%s' "$w55_sess_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 55-2: C#, Dart, Kotlin, and Groovy must enforce < 1 and > 8 bounds
# directly inside their --vcpu parse handler; reject args.vcpu <= 0-only
# --resize checks in Kotlin and Groovy.
w55_vcpu_hits=""
if [ -f clients/csharp/sync/src/Un.cs ]; then
    w55_cs_vcpu=$(w39_brace_body clients/csharp/sync/src/Un.cs 'arg == "-v" \|\| arg == "--vcpu"' | grep -vE '^[[:space:]]*//')
    if ! printf '%s\n' "$w55_cs_vcpu" | grep -qE '<[[:space:]]*1' || ! printf '%s\n' "$w55_cs_vcpu" | grep -qE '>[[:space:]]*8'; then
        w55_vcpu_hits="${w55_vcpu_hits}clients/csharp/sync/src/Un.cs: --vcpu parse handler missing < 1 / > 8 bounds check
"
    fi
fi
if [ -f clients/dart/sync/src/un.dart ]; then
    w55_dt_vcpu=$(awk '
        !on && /case[[:space:]]+[\x27"]--vcpu[\x27"][[:space:]]*:/ { on = 1; print; next }
        on && /^[[:space:]]*break;/ { print; exit }
        on { print }
    ' clients/dart/sync/src/un.dart 2>/dev/null | grep -vE '^[[:space:]]*//')
    if ! printf '%s\n' "$w55_dt_vcpu" | grep -qE '<[[:space:]]*1' || ! printf '%s\n' "$w55_dt_vcpu" | grep -qE '>[[:space:]]*8'; then
        w55_vcpu_hits="${w55_vcpu_hits}clients/dart/sync/src/un.dart: --vcpu parse handler missing < 1 / > 8 bounds check
"
    fi
fi
if [ -f clients/kotlin/sync/src/un.kt ]; then
    w55_kt_vcpu=$(w39_brace_body clients/kotlin/sync/src/un.kt '"-v",[[:space:]]*"--vcpu"[[:space:]]*->' | grep -vE '^[[:space:]]*//')
    if ! printf '%s\n' "$w55_kt_vcpu" | grep -qE '<[[:space:]]*1' || ! printf '%s\n' "$w55_kt_vcpu" | grep -qE '>[[:space:]]*8'; then
        w55_vcpu_hits="${w55_vcpu_hits}clients/kotlin/sync/src/un.kt: --vcpu parse handler missing < 1 / > 8 bounds check
"
    fi
    w55_kt_rz=$(grep -nHE 'if[[:space:]]*\([[:space:]]*args\.vcpu[[:space:]]*<=[[:space:]]*0[[:space:]]*\)' \
        clients/kotlin/sync/src/un.kt 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w55_kt_rz" ] && w55_vcpu_hits="${w55_vcpu_hits}${w55_kt_rz}
"
fi
if [ -f "$gr_src" ]; then
    w55_gr_vcpu=$(awk '
        !on && /case[[:space:]]+[\x27"]--vcpu[\x27"][[:space:]]*:/ { on = 1; print; next }
        on && /^[[:space:]]*break([[:space:]]|$)/ { print; exit }
        on { print }
    ' "$gr_src" 2>/dev/null | grep -vE '^[[:space:]]*//')
    if ! printf '%s\n' "$w55_gr_vcpu" | grep -qE '<[[:space:]]*1' || ! printf '%s\n' "$w55_gr_vcpu" | grep -qE '>[[:space:]]*8'; then
        w55_vcpu_hits="${w55_vcpu_hits}${gr_src}: --vcpu parse handler missing < 1 / > 8 bounds check
"
    fi
    w55_gr_rz=$(grep -nHE 'if[[:space:]]*\([[:space:]]*args\.vcpu[[:space:]]*<=[[:space:]]*0[[:space:]]*\)' \
        "$gr_src" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w55_gr_rz" ] && w55_vcpu_hits="${w55_vcpu_hits}${w55_gr_rz}
"
fi
if [ -n "$w55_vcpu_hits" ]; then
    echo "FAIL: --vcpu bounds check or --resize validation regression (Wave 55-2)"
    printf '%s' "$w55_vcpu_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 55-3: reject unguarded CLI argv indexing outside RequireArg/requireArg
# helpers or explicit bounds checks across C#, .NET sync+async, Dart, Kotlin,
# Groovy, F#, Nim, Perl, and Clojure.
w55_oob_hits=""
for f in \
    clients/csharp/sync/src/Un.cs \
    clients/dotnet/sync/src/Un.cs \
    clients/dotnet/async/src/Un.cs \
    clients/dart/sync/src/un.dart \
    clients/kotlin/sync/src/un.kt \
    clients/groovy/sync/src/un.groovy; do
    [ -f "$f" ] || continue
    w55_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /(args|argv)\[\+\+i\]/) continue
                guarded = 0
                lo = (i - 12 > 1) ? i - 12 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /(RequireArg|requireArg)[[:space:]]*\(/ ||
                        L[j] ~ /i[[:space:]]*\+[[:space:]]*[12][[:space:]]*(<|>=)/ ||
                        L[j] ~ /&&[[:space:]]*more([^A-Za-z0-9_]|$)/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*(case[[:space:]]|else[[:space:]]+if[[:space:]]*\(|"[^"]+"([[:space:]]*,[[:space:]]*"[^"]+")*[[:space:]]*->)/) {
                        break
                    }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' "$f" 2>/dev/null)
    [ -n "$w55_h" ] && w55_oob_hits="${w55_oob_hits}${w55_h}
"
done
if [ -f "$fs_src" ]; then
    w55_fs_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /argv\.\[(i|i\.Value)\]/) continue
                if (L[i] ~ /^[[:space:]]*match[[:space:]]+argv\.\[(i|i\.Value)\][[:space:]]+with/) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*\/\//) continue
                    if (L[j] ~ /let[[:space:]]+requireArg[[:space:]]*\(/ ||
                        L[j] ~ /(i|i\.Value)[[:space:]]*\+[[:space:]]*[12][[:space:]]*(<|>=)/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*\|[[:space:]]*"/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' "$fs_src" 2>/dev/null)
    [ -n "$w55_fs_h" ] && w55_oob_hits="${w55_oob_hits}${w55_fs_h}
"
fi
if [ -f clients/nim/sync/src/un.nim ]; then
    w55_nim_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /args\[i[[:space:]]*\+[[:space:]]*[12]\]/) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /proc[[:space:]]+requireArg\(/ ||
                        L[j] ~ /i[[:space:]]*\+[[:space:]]*[12][[:space:]]*(<|>=)/ ||
                        L[j] ~ /(^|[^A-Za-z0-9_])hasNext([^A-Za-z0-9_]|$)/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*(of[[:space:]]|elif[[:space:]]|else:)/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/nim/sync/src/un.nim 2>/dev/null)
    [ -n "$w55_nim_h" ] && w55_oob_hits="${w55_oob_hits}${w55_nim_h}
"
fi
if [ -f clients/perl/sync/src/un.pl ]; then
    w55_pl_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /\$ARGV\[\+\+\$i\]/) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /(\$require_arg[[:space:]]*=|sub[[:space:]]+require_arg)/ ||
                        L[j] ~ /\$i[[:space:]]*\+[[:space:]]*[12][[:space:]]*(<=|>|<|>=)/ ||
                        L[j] ~ /\$#ARGV|scalar[[:space:]]*\(?@ARGV/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*(if|elsif)[[:space:]]*\(/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/perl/sync/src/un.pl 2>/dev/null)
    [ -n "$w55_pl_h" ] && w55_oob_hits="${w55_oob_hits}${w55_pl_h}
"
fi
if [ -f "$clj_src" ]; then
    w55_clj_h=$(grep -nHE '\(str/split[[:space:]]+\(second[[:space:]]+args\)' \
        "$clj_src" 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w55_clj_h" ] && w55_oob_hits="${w55_oob_hits}${w55_clj_h}
"
fi
if [ -n "$w55_oob_hits" ]; then
    echo "FAIL: unguarded CLI argv indexing or Clojure (str/split (second args)) (Wave 55-3)"
    printf '%s' "$w55_oob_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 55-4: Java async CLI must set wantArtifacts = true inside -o/--output,
# dispatch case "languages":, and parse "--account" in cliMain().
w55_java_hits=""
if [ -f clients/java/async/src/UnsandboxAsync.java ]; then
    w55_ja_main=$(w39_brace_body clients/java/async/src/UnsandboxAsync.java 'public static void cliMain\(' | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w55_ja_main" ]; then
        w55_java_hits="clients/java/async/src/UnsandboxAsync.java: cliMain() not found
"
    else
        w55_ja_out=$(printf '%s\n' "$w55_ja_main" | awk '
            !on && /arg\.equals\("-o"\)[[:space:]]*\|\|[[:space:]]*arg\.equals\("--output"\)/ { on = 1; d = 0; seen = 0; sub(/^[[:space:]]*\}/, "") }
            on {
                print
                t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
                d += o - c; if (o > 0) seen = 1
                if (seen && d <= 0) exit
            }
        ')
        printf '%s\n' "$w55_ja_out" | grep -qE 'wantArtifacts[[:space:]]*=[[:space:]]*true' \
            || w55_java_hits="${w55_java_hits}clients/java/async/src/UnsandboxAsync.java: -o/--output branch missing wantArtifacts = true
"
        printf '%s\n' "$w55_ja_main" | grep -qE 'case[[:space:]]+"languages"[[:space:]]*:' \
            || w55_java_hits="${w55_java_hits}clients/java/async/src/UnsandboxAsync.java: cliMain missing case \"languages\":
"
        printf '%s\n' "$w55_ja_main" | grep -qF '"--account"' \
            || w55_java_hits="${w55_java_hits}clients/java/async/src/UnsandboxAsync.java: cliMain missing \"--account\" parsing
"
    fi
fi
if [ -n "$w55_java_hits" ]; then
    echo "FAIL: Java async -o wantArtifacts, languages subcommand, or --account regression (Wave 55-4)"
    printf '%s' "$w55_java_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 56-1: U1 async CLI parity (Go/Rust/PHP async languages subcommand,
# Go/Rust async --account parsing, and PHP async makeRequest GET-body guard).
w56_async_hits=""
if [ -f clients/go/async/src/un_async.go ]; then
    w56_go_main=$(w39_brace_body clients/go/async/src/un_async.go '^func[[:space:]]+CliMain[[:space:]]*\(' | grep -vE '^[[:space:]]*//')
    if [ -z "$w56_go_main" ]; then
        w56_async_hits="${w56_async_hits}clients/go/async/src/un_async.go: CliMain() not found
"
    else
        printf '%s\n' "$w56_go_main" | grep -qE 'case[[:space:]]+"languages"[[:space:]]*:' \
            || w56_async_hits="${w56_async_hits}clients/go/async/src/un_async.go: CliMain missing case \"languages\": dispatch
"
    fi
    grep -qE '^func[[:space:]]+runLanguages[[:space:]]*\(' clients/go/async/src/un_async.go \
        || w56_async_hits="${w56_async_hits}clients/go/async/src/un_async.go: missing func runLanguages
"
    w56_go_flags=$(w39_brace_body clients/go/async/src/un_async.go '^func[[:space:]]+parseGlobalFlags[[:space:]]*\(' | grep -vE '^[[:space:]]*//')
    if [ -z "$w56_go_flags" ]; then
        w56_async_hits="${w56_async_hits}clients/go/async/src/un_async.go: parseGlobalFlags() not found
"
    else
        printf '%s\n' "$w56_go_flags" | grep -qF '"--account"' \
            || w56_async_hits="${w56_async_hits}clients/go/async/src/un_async.go: parseGlobalFlags missing \"--account\" parsing
"
    fi
fi
if [ -f clients/rust/async/src/lib.rs ]; then
    w56_rs_parse=$(awk '
        !on && /^fn[[:space:]]+parse_args[[:space:]]*\(/ { on = 1 }
        on {
            print
            t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
            d += o - c; if (o > 0) seen = 1
            if ((seen && d <= 0) || ++n > 1500) exit
        }' clients/rust/async/src/lib.rs 2>/dev/null | grep -vE '^[[:space:]]*//')
    if [ -z "$w56_rs_parse" ]; then
        w56_async_hits="${w56_async_hits}clients/rust/async/src/lib.rs: parse_args() not found
"
    else
        printf '%s\n' "$w56_rs_parse" | grep -qF '"--account"' \
            || w56_async_hits="${w56_async_hits}clients/rust/async/src/lib.rs: parse_args missing \"--account\" parsing
"
        printf '%s\n' "$w56_rs_parse" | grep -qF '"languages"' \
            || w56_async_hits="${w56_async_hits}clients/rust/async/src/lib.rs: parse_args missing \"languages\" parsing
"
    fi
    w56_rs_main="$(w39_brace_body clients/rust/async/src/lib.rs '^async[[:space:]]+fn[[:space:]]+cli_main_async[[:space:]]*\(' | grep -vE '^[[:space:]]*//')
$(w39_brace_body clients/rust/async/src/lib.rs '^pub[[:space:]]+fn[[:space:]]+cli_main[[:space:]]*\(' | grep -vE '^[[:space:]]*//')"
    if [ -z "$(printf '%s' "$w56_rs_main" | tr -d '[:space:]')" ]; then
        w56_async_hits="${w56_async_hits}clients/rust/async/src/lib.rs: cli_main / cli_main_async not found
"
    else
        printf '%s\n' "$w56_rs_main" | grep -qF 'Some("languages")' \
            || w56_async_hits="${w56_async_hits}clients/rust/async/src/lib.rs: cli_main missing Some(\"languages\") dispatch
"
    fi
fi
if [ -f clients/php/async/src/UnsandboxAsync.php ]; then
    w56_php_main=$(w39_brace_body clients/php/async/src/UnsandboxAsync.php 'function[[:space:]]+cliMain[[:space:]]*\(' | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w56_php_main" ]; then
        w56_async_hits="${w56_async_hits}clients/php/async/src/UnsandboxAsync.php: cliMain() not found
"
    else
        printf '%s\n' "$w56_php_main" | grep -qE "case[[:space:]]+'languages'[[:space:]]*:" \
            || w56_async_hits="${w56_async_hits}clients/php/async/src/UnsandboxAsync.php: cliMain missing case 'languages': dispatch
"
    fi
    grep -qE 'function[[:space:]]+cliHandleLanguages[[:space:]]*\(' clients/php/async/src/UnsandboxAsync.php \
        || w56_async_hits="${w56_async_hits}clients/php/async/src/UnsandboxAsync.php: missing cliHandleLanguages
"
    w56_php_req=$(w39_brace_body clients/php/async/src/UnsandboxAsync.php 'function[[:space:]]+makeRequest[[:space:]]*\(' | grep -vE '^[[:space:]]*(//|\*)')
    if [ -z "$w56_php_req" ]; then
        w56_async_hits="${w56_async_hits}clients/php/async/src/UnsandboxAsync.php: makeRequest() not found
"
    else
        printf '%s\n' "$w56_php_req" | grep -qE '\$body.*\$method[[:space:]]*!==[[:space:]]*['\''"]GET['\''"]|\$method[[:space:]]*!==[[:space:]]*['\''"]GET['\''"].*\$body' \
            || w56_async_hits="${w56_async_hits}clients/php/async/src/UnsandboxAsync.php: makeRequest must guard \$body with \$method !== 'GET'
"
    fi
fi
if [ -n "$w56_async_hits" ]; then
    echo "FAIL: async CLI languages / --account / PHP GET-body regression (Wave 56-1)"
    printf '%s' "$w56_async_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 56-2: integer-parse and --account crash guards across D, Crystal,
# Erlang, Raku, R, Bash, and COBOL.
w56_int_hits=""
if [ -f clients/d/sync/src/un.d ]; then
    w56_d_int=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /to!int\(args\[\+\+i\]\)/ && L[i] !~ /to!int\(envAcct\)/) continue
                guarded = 0
                lo = (i - 3 > 1) ? i - 3 : 1
                hi = (i + 3 < NR) ? i + 3 : NR
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /(^|[^A-Za-z0-9_])(try|catch)([^A-Za-z0-9_]|$)/) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/d/sync/src/un.d 2>/dev/null)
    [ -n "$w56_d_int" ] && w56_int_hits="${w56_int_hits}${w56_d_int}
"
fi
if [ -f clients/crystal/sync/src/un.cr ]; then
    w56_cr_int=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] ~ /--account/ && L[i] ~ /\.to_i32([^?]|$)/) {
                    print FILENAME ":" i ":" L[i]
                }
                if (L[i] ~ /--lines/ && L[i] ~ /\.to_i([^?0-9]|$)/) {
                    print FILENAME ":" i ":" L[i]
                }
                if (L[i] ~ /when[[:space:]]+"--lines"/) {
                    for (j = i + 1; j <= i + 4 && j <= NR; j++) {
                        if (L[j] ~ /^[[:space:]]*(when[[:space:]]|else([[:space:]]|$)|end([[:space:]]|$))/) break
                        if (L[j] !~ /^[[:space:]]*#/ && L[j] ~ /\.to_i([^?0-9]|$)/) {
                            print FILENAME ":" j ":" L[j]
                        }
                    }
                }
            }
        }
    ' clients/crystal/sync/src/un.cr 2>/dev/null)
    [ -n "$w56_cr_int" ] && w56_int_hits="${w56_int_hits}${w56_cr_int}
"
fi
if [ -f clients/erlang/sync/src/un.erl ]; then
    w56_erl_int=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*%/) continue
                if (L[i] !~ /Vcpu[[:space:]]*=[[:space:]]*list_to_integer\(VcpuStr\)/) continue
                ctx = (i > 1 ? L[i - 1] " " : "") L[i]
                if (ctx !~ /(^|[^A-Za-z0-9_])(try|catch)([^A-Za-z0-9_]|$)/) {
                    print FILENAME ":" i ":" L[i]
                }
            }
        }
    ' clients/erlang/sync/src/un.erl 2>/dev/null)
    [ -n "$w56_erl_int" ] && w56_int_hits="${w56_int_hits}${w56_erl_int}
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w56_rk_int=$(grep -nHE '@args\[\$i[[:space:]]*\+[[:space:]]*1\]\.Int' clients/raku/sync/src/un.raku 2>/dev/null \
        | grep -vE -- "$COMMENT_LINE_PAT" || true)
    [ -n "$w56_rk_int" ] && w56_int_hits="${w56_int_hits}${w56_rk_int}
"
fi
if [ -f clients/r/sync/src/un.r ]; then
    w56_r_int=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /result\$account_index[[:space:]]*<-[[:space:]]*as\.integer\(args\[i\]\)/) continue
                lo = (i - 6 > 1) ? i - 6 : 1
                hi = (i + 4 < NR) ? i + 4 : NR
                has_bounds = 0; has_na = 0
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /length\(args\)|require_arg/) has_bounds = 1
                    if (L[j] ~ /is\.na\(|grepl\(/) has_na = 1
                }
                if (!has_bounds || !has_na) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/r/sync/src/un.r 2>/dev/null)
    [ -n "$w56_r_int" ] && w56_int_hits="${w56_int_hits}${w56_r_int}
"
fi
if [ -f clients/bash/sync/src/un.sh ]; then
    w56_sh_acct=$(awk '
        !on && /if[[:space:]]+\[[[:space:]]+"\$\{_args\[\$_i\]\}"[[:space:]]*=[[:space:]]*"--account"[[:space:]]*\]/ { on = 1; d = 0; print; next }
        on {
            if ($0 ~ /^[[:space:]]*if([[:space:]]|$)/) d++
            else if ($0 ~ /^[[:space:]]*fi([[:space:]]|$)/) {
                if (d == 0) exit
                d--
            } else if (d == 0 && $0 ~ /^[[:space:]]*(elif|else)([[:space:]]|$)/) exit
            print
        }
    ' clients/bash/sync/src/un.sh 2>/dev/null | grep -vE '^[[:space:]]*#')
    if [ -z "$w56_sh_acct" ]; then
        w56_int_hits="${w56_int_hits}clients/bash/sync/src/un.sh: --account pre-scan branch not found
"
    else
        printf '%s\n' "$w56_sh_acct" | grep -qE '_i[[:space:]]*\+[[:space:]]*1.*#_args' \
            || w56_int_hits="${w56_int_hits}clients/bash/sync/src/un.sh: --account missing bounds check
"
        printf '%s\n' "$w56_sh_acct" | grep -qE '(\[!0-9\]|\[0-9\])' \
            || w56_int_hits="${w56_int_hits}clients/bash/sync/src/un.sh: --account missing digit validation
"
    fi
fi
if [ -f clients/cobol/sync/src/un.cob ]; then
    w56_cob_acct=$(awk '
        { L[NR] = $0 }
        END {
            para = ""
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /WHEN[[:space:]]+WS-ARG1[[:space:]]*=[[:space:]]*"--account"/) {
                    for (j = i; j <= NR; j++) {
                        if (j > i && L[j] ~ /^[[:space:]]*(WHEN[[:space:]]|END-EVALUATE)/) break
                        if (L[j] ~ /^[[:space:]]*\*>/) continue
                        print L[j]
                        if (L[j] ~ /PERFORM[[:space:]]+[A-Z0-9-]+/) {
                            s = L[j]
                            sub(/.*PERFORM[[:space:]]+/, "", s)
                            sub(/[^A-Z0-9-].*/, "", s)
                            if (s != "VARYING" && s != "UNTIL") para = s
                        }
                    }
                    break
                }
            }
            if (para != "") {
                for (i = 1; i <= NR; i++) {
                    if (L[i] ~ "^[[:space:]]{7}" para "\\.[[:space:]]*$") {
                        for (j = i; j <= NR; j++) {
                            if (j > i && L[j] ~ /^[[:space:]]{7}[A-Z0-9-]+\.[[:space:]]*$/) break
                            if (L[j] ~ /^[[:space:]]*\*>/) continue
                            print L[j]
                        }
                        break
                    }
                }
            }
        }
    ' clients/cobol/sync/src/un.cob 2>/dev/null)
    if [ -z "$w56_cob_acct" ]; then
        w56_int_hits="${w56_int_hits}clients/cobol/sync/src/un.cob: WHEN WS-ARG1 = \"--account\" branch not found
"
    else
        printf '%s\n' "$w56_cob_acct" | grep -qF 'ON EXCEPTION' \
            || w56_int_hits="${w56_int_hits}clients/cobol/sync/src/un.cob: --account missing ON EXCEPTION bounds guard
"
        printf '%s\n' "$w56_cob_acct" | grep -qE '(NUMERIC|TEST-NUMVAL|<[[:space:]]*"0"|>[[:space:]]*"9")' \
            || w56_int_hits="${w56_int_hits}clients/cobol/sync/src/un.cob: --account missing digit/numeric validation
"
    fi
fi
if [ -n "$w56_int_hits" ]; then
    echo "FAIL: unguarded integer parse or --account validation regression (Wave 56-2)"
    printf '%s' "$w56_int_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 56-3: reject unguarded CLI argv indexing outside require_arg /
# require-arg / Get-RequiredArg helpers or explicit bounds checks across
# V, Raku, R, Lua, Tcl, and PowerShell.
w56_oob_hits=""
if [ -f clients/v/sync/src/un.v ]; then
    w56_v_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /args\[i\]/) continue
                if (L[i] ~ /^[[:space:]]*(match|if|else[[:space:]]+if)[[:space:]]+.*args\[i\]/ || L[i] ~ /^[[:space:]]*a[[:space:]]*:=[[:space:]]*args\[i\]/) continue
                if (L[i] ~ /require_arg[[:space:]]*\(/) continue
                has_inc = 0
                inc_lo = (i - 3 > 1) ? i - 3 : 1
                for (k = i; k >= inc_lo; k--) {
                    if (L[k] ~ /^[[:space:]]*\/\//) continue
                    if (k < i && L[k] ~ /^[[:space:]]*(\x27--|\x27-[a-zA-Z]|else[[:space:]]+if|match[[:space:]]|for[[:space:]]|fn[[:space:]])/) break
                    if (k == i) {
                        if (L[k] ~ /(^|[^A-Za-z0-9_])i\+\+.*args\[i\]/) { has_inc = 1; break }
                    } else if (L[k] ~ /(^|[^A-Za-z0-9_])i\+\+/) { has_inc = 1; break }
                }
                if (!has_inc) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*\/\//) continue
                    if (L[j] ~ /fn[[:space:]]+require_arg[[:space:]]*\(/ ||
                        L[j] ~ /(^|[^A-Za-z0-9_])has_next([^A-Za-z0-9_]|$)/ ||
                        L[j] ~ /i[[:space:]]*\+[[:space:]]*[12][[:space:]]*(<|>=)/ ||
                        L[j] ~ /i[[:space:]]*(<|>=)[[:space:]]*args\.len/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*(\x27--|\x27-[a-zA-Z]|else[[:space:]]+if|match[[:space:]]|for[[:space:]]|fn[[:space:]])/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/v/sync/src/un.v 2>/dev/null)
    [ -n "$w56_v_h" ] && w56_oob_hits="${w56_oob_hits}${w56_v_h}
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w56_rk_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /@args\[\$i\]/) continue
                if (L[i] ~ /^[[:space:]]*(given|if|elsif|unless)[[:space:]]+.*@args\[\$i\]/) continue
                has_inc = 0
                inc_lo = (i - 2 > 1) ? i - 2 : 1
                for (k = i; k >= inc_lo; k--) {
                    if (L[k] ~ /^[[:space:]]*#/) continue
                    if (k < i && L[k] ~ /^[[:space:]]*(when[[:space:]]|elsif[[:space:]]|given[[:space:]]|sub[[:space:]])/) break
                    if (L[k] ~ /\$i\+\+/) { has_inc = 1; break }
                }
                if (!has_inc) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /sub[[:space:]]+require-arg[[:space:]]*\(/ ||
                        L[j] ~ /\$i[[:space:]]*\+[[:space:]]*[12][[:space:]]*(<|>=)/ ||
                        L[j] ~ /\$i[[:space:]]*(<|>=)[[:space:]]*@args\.elems/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*(when[[:space:]]|elsif[[:space:]]|given[[:space:]]|sub[[:space:]])/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/raku/sync/src/un.raku 2>/dev/null)
    [ -n "$w56_rk_h" ] && w56_oob_hits="${w56_oob_hits}${w56_rk_h}
"
fi
if [ -f clients/r/sync/src/un.r ]; then
    w56_r_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /args\[i\]/) continue
                if (L[i] ~ /^[[:space:]]*arg[[:space:]]*<-[[:space:]]*args\[i\]/) continue
                has_inc = 0
                inc_lo = (i - 3 > 1) ? i - 3 : 1
                for (k = i; k >= inc_lo; k--) {
                    if (L[k] ~ /^[[:space:]]*#/) continue
                    if (k < i && L[k] ~ /^[[:space:]]*\}[[:space:]]*else/) break
                    if (L[k] ~ /i[[:space:]]*<-[[:space:]]*i[[:space:]]*\+[[:space:]]*1/) { has_inc = 1; break }
                }
                if (!has_inc) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /require_arg[[:space:]]*<-[[:space:]]*function/ ||
                        L[j] ~ /length\(args\)/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*\}[[:space:]]*else[[:space:]]+if/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/r/sync/src/un.r 2>/dev/null)
    [ -n "$w56_r_h" ] && w56_oob_hits="${w56_oob_hits}${w56_r_h}
"
fi
if [ -f clients/lua/sync/src/un.lua ]; then
    w56_lua_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*--/) continue
                if (L[i] !~ /args\[i\]/) continue
                if (L[i] ~ /^[[:space:]]*(if|elseif)[[:space:]]+.*args\[i\]/) continue
                has_inc = 0
                inc_lo = (i - 3 > 1) ? i - 3 : 1
                for (k = i; k >= inc_lo; k--) {
                    if (L[k] ~ /^[[:space:]]*--/) continue
                    if (k < i && L[k] ~ /^[[:space:]]*(elseif|if[[:space:]]+args\[i\]|function[[:space:]])/) break
                    if (L[k] ~ /i[[:space:]]*=[[:space:]]*i[[:space:]]*\+[[:space:]]*1/) { has_inc = 1; break }
                }
                if (!has_inc) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*--/) continue
                    if (L[j] ~ /function[[:space:]]+require_arg[[:space:]]*\(/ ||
                        L[j] ~ /i[[:space:]]*\+[[:space:]]*[12][[:space:]]*(>|<=|<|>=)[[:space:]]*#args/ ||
                        L[j] ~ /i[[:space:]]*(>|<=|<|>=)[[:space:]]*#args/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*(elseif|if[[:space:]]+args\[i\]|function[[:space:]])/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/lua/sync/src/un.lua 2>/dev/null)
    [ -n "$w56_lua_h" ] && w56_oob_hits="${w56_oob_hits}${w56_lua_h}
"
fi
if [ -f clients/tcl/sync/src/un.tcl ]; then
    w56_tcl_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /\[lindex[[:space:]]+\$(args|argv)[[:space:]]+(\$i|\[incr[[:space:]]+i\])\]/) continue
                if (L[i] ~ /^[[:space:]]*set[[:space:]]+(arg|a)[[:space:]]+\[lindex[[:space:]]+\$(args|argv)[[:space:]]+\$i\]/) continue
                has_inc = 0
                inc_lo = (i - 2 > 1) ? i - 2 : 1
                for (k = i; k >= inc_lo; k--) {
                    if (L[k] ~ /^[[:space:]]*#/) continue
                    if (L[k] ~ /(^|[^A-Za-z0-9_])incr[[:space:]]+i([^A-Za-z0-9_]|$)/) { has_inc = 1; break }
                }
                if (!has_inc) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /proc[[:space:]]+require_arg[[:space:]]/ ||
                        L[j] ~ /\$i[[:space:]]*\+[[:space:]]*[12][[:space:]]*(>=|<)[[:space:]]*\[llength[[:space:]]+\$(args|argv)\]/ ||
                        L[j] ~ /&&[[:space:]]*\$has([^A-Za-z0-9_]|$)/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*(--[a-z-]+|-[a-zA-Z]|[}]?[[:space:]]*elseif[[:space:]]|proc[[:space:]])/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/tcl/sync/src/un.tcl 2>/dev/null)
    [ -n "$w56_tcl_h" ] && w56_oob_hits="${w56_oob_hits}${w56_tcl_h}
"
fi
if [ -f clients/powershell/sync/src/un.ps1 ]; then
    w56_ps_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /\$(CmdArgs|effectiveArgs|args)\[\$i[[:space:]]*\+[[:space:]]*[12]\]/) continue
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = i; j >= lo; j--) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /function[[:space:]]+Get-RequiredArg/ ||
                        L[j] ~ /\(?\$i[[:space:]]*\+[[:space:]]*[12]\)?[[:space:]]*-(lt|ge)[[:space:]]*\$(CmdArgs|effectiveArgs|args)\.Count/) {
                        guarded = 1; break
                    }
                    if (j < i && L[j] ~ /^[[:space:]]*("--[a-z-]+|"-[a-zA-Z]|function[[:space:]]|\{[[:space:]]*\$_[[:space:]]*-(eq|ceq))/) break
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/powershell/sync/src/un.ps1 2>/dev/null)
    [ -n "$w56_ps_h" ] && w56_oob_hits="${w56_oob_hits}${w56_ps_h}
"
fi
if [ -n "$w56_oob_hits" ]; then
    echo "FAIL: unguarded CLI argv indexing (Wave 56-3)"
    printf '%s' "$w56_oob_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 57-1: Forth sargc OOB gate. Require `: sargc` definition and reject raw
# `argc @` inside shifted subcommand handlers (after L1590, excluding
# `argc @ arg-shift @ -` or explicit unshifted pre-scan in `: main`).
w57_forth_hits=""
if [ -f "$forth_src" ]; then
    grep -qE '^[[:space:]]*:[[:space:]]+sargc([[:space:]]|$)' "$forth_src" 2>/dev/null \
        || w57_forth_hits="${w57_forth_hits}${forth_src}: missing ': sargc' definition
"
    w57_f_raw=$(awk '
        /^[[:space:]]*:[[:space:]]+[^[:space:]]+/ { word = $2 }
        /^[[:space:]]*\\/ { next }
        NR >= 1590 && word != "main" && word != "print-usage" {
            if ($0 ~ /(^|[^A-Za-z0-9_-])argc[[:space:]]+@([^A-Za-z0-9_-]|$)/ &&
                $0 !~ /argc[[:space:]]+@[[:space:]]+arg-shift[[:space:]]+@[[:space:]]+-/) {
                print FILENAME ":" NR ":" $0
            }
        }
    ' "$forth_src" 2>/dev/null)
    [ -n "$w57_f_raw" ] && w57_forth_hits="${w57_forth_hits}${w57_f_raw}
"
fi
if [ -n "$w57_forth_hits" ]; then
    echo "FAIL: Forth sargc OOB gate (Wave 57-1)"
    printf '%s' "$w57_forth_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 57-2: Global --account pre-dispatch strip & strictness gate across C,
# C++, D, Zig, V, Fortran, AWK, Objective-C, and Nim.
w57_acct_strip_hits=""
if [ -f "$c_src" ]; then
    w57_c_os=$(w39_brace_body "$c_src" '^static int extract_os_flag\(' | grep -vE '^[[:space:]]*(//|\*)')
    w57_c_pre=$(awk '
        !on && /^int[[:space:]]+main[[:space:]]*\(/ { on = 1 }
        on {
            if (/strcmp\([[:space:]]*argv\[1\],[[:space:]]*"key"[[:space:]]*\)/) exit
            print
        }
    ' "$c_src" 2>/dev/null | grep -vE '^[[:space:]]*(//|\*)')
    if ! printf '%s\n' "$w57_c_os" | grep -qF '"--account"' \
        && ! printf '%s\n' "$w57_c_pre" | grep -qE '(extract|strip|consume)_account|extract_global|"--account"'; then
        w57_acct_strip_hits="${w57_acct_strip_hits}${c_src}: main() does not strip --account before subcommand dispatch
"
    fi
    w57_c_atoi=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*else([[:space:]]|$)/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /(^|[^A-Za-z0-9_])atoi[[:space:]]*\(/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$c_src" 2>/dev/null)
    [ -n "$w57_c_atoi" ] && w57_acct_strip_hits="${w57_acct_strip_hits}${w57_c_atoi}
"
fi
cpp_src=clients/cpp/sync/src/un.cpp
if [ -f "$cpp_src" ]; then
    w57_cpp_ok=$(awk '
        /^[[:space:]]*(static[[:space:]]+)?[A-Za-z0-9_:<>*&[:space:]]*(extract|strip)[A-Za-z0-9_]*[Aa]ccount[A-Za-z0-9_]*[[:space:]]*\(/ {
            has_helper = 1
        }
        !in_main && /^int[[:space:]]+main[[:space:]]*\(/ { in_main = 1 }
        in_main {
            if (/^[[:space:]]*\/\//) next
            if (/if[[:space:]]*\([[:space:]]*argc[[:space:]]*<[[:space:]]*2[[:space:]]*\)/ ||
                /argv\[1\][[:space:]]*==[[:space:]]*string\("session"\)/ ||
                /string[[:space:]]+cmd[[:space:]]*=[[:space:]]*argv\[1\]/) {
                exit
            }
            if (/(extract|strip)[A-Za-z0-9_]*[Aa]ccount[A-Za-z0-9_]*[[:space:]]*\(/) called_helper = 1
            if (/for[[:space:]]*\(/ || /while[[:space:]]*\(/) { in_loop = 1; d = 0; seen = 0; has_acct = 0; mut = 0 }
            if (in_loop) {
                if (/"--account"/) has_acct = 1
                if (/push_back\(|argv\[[^]]+\][[:space:]]*=|argc[[:space:]]*=|erase\(/) mut = 1
                t = $0; o = gsub(/\{/, "", t); t = $0; c = gsub(/\}/, "", t)
                d += o - c; if (o > 0) seen = 1
                if (seen && d <= 0) {
                    if (has_acct && mut) stripped_loop = 1
                    in_loop = 0
                }
            }
        }
        END { print (stripped_loop || (has_helper && called_helper)) ? "ok" : "miss" }
    ' "$cpp_src" 2>/dev/null)
    [ "$w57_cpp_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${cpp_src}: main() does not strip --account before subcommand dispatch
"
    w57_cpp_atoi=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*else([[:space:]]|$)/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /(^|[^A-Za-z0-9_])atoi[[:space:]]*\(/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$cpp_src" 2>/dev/null)
    [ -n "$w57_cpp_atoi" ] && w57_acct_strip_hits="${w57_acct_strip_hits}${w57_cpp_atoi}
"
fi
d_src=clients/d/sync/src/un.d
if [ -f "$d_src" ]; then
    w57_d_os=$(w39_brace_body "$d_src" 'extractOsFlag[[:space:]]*\(' | grep -vE '^[[:space:]]*(//|\*)')
    w57_d_ok="miss"
    if printf '%s\n' "$w57_d_os" | grep -qF '"--account"'; then
        w57_d_ok="ok"
    else
        w57_d_ok=$(awk '
            !in_main && /^int[[:space:]]+main[[:space:]]*\(/ { in_main = 1 }
            in_main {
                if (/^[[:space:]]*\/\//) next
                if (/args\[1\][[:space:]]*==[[:space:]]*"(session|service|key|image|snapshot|languages|paas)"/) exit
                if (/(extract|strip)[A-Za-z0-9_]*[Aa]ccount[A-Za-z0-9_]*[[:space:]]*\(/) ok = 1
                if (/"--account"/) seen_acct = 1
                if (seen_acct && /args[[:space:]]*=[[:space:]]*[^=]|args\.length[[:space:]]*=/) ok = 1
            }
            END { print ok ? "ok" : "miss" }
        ' "$d_src" 2>/dev/null)
    fi
    [ "$w57_d_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${d_src}: main() does not strip --account before subcommand dispatch
"
fi
zig_src=clients/zig/sync/src/un.zig
if [ -f "$zig_src" ]; then
    w57_zig_os=$(w39_brace_body "$zig_src" '^pub[[:space:]]+fn[[:space:]]+extractOsFlag[[:space:]]*\(' | grep -vE '^[[:space:]]*//')
    w57_zig_ok="miss"
    if printf '%s\n' "$w57_zig_os" | grep -qF '"--account"'; then
        w57_zig_ok="ok"
    else
        w57_zig_ok=$(awk '
            !in_main && /^pub[[:space:]]+fn[[:space:]]+main[[:space:]]*\(/ { in_main = 1 }
            in_main {
                if (/^[[:space:]]*\/\//) next
                if (/mem\.eql\(u8,[[:space:]]*args\[1\],[[:space:]]*"(session|service|key|image|snapshot|languages|paas)"\)/) exit
                if (/(extract|strip)[A-Za-z0-9_]*[Aa]ccount[A-Za-z0-9_]*[[:space:]]*\(/) ok = 1
                if (/"--account"/) seen_acct = 1
                if (seen_acct && /(out|kept|buf|filtered|clean|acct_args)\[[^]]+\][[:space:]]*=|args[[:space:]]*=[[:space:]]*[^=]/) ok = 1
            }
            END { print ok ? "ok" : "miss" }
        ' "$zig_src" 2>/dev/null)
    fi
    [ "$w57_zig_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${zig_src}: main() does not strip --account before subcommand dispatch
"
    w57_zig_c1=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*else([[:space:]]|$)/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*\/\//) continue
                    if (L[j] ~ /catch[[:space:]]+-1([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$zig_src" 2>/dev/null)
    [ -n "$w57_zig_c1" ] && w57_acct_strip_hits="${w57_acct_strip_hits}${w57_zig_c1}
"
fi
v_src=clients/v/sync/src/un.v
if [ -f "$v_src" ]; then
    w57_v_os=$(w39_brace_body "$v_src" '^fn[[:space:]]+extract_os_flag[[:space:]]*\(' | grep -vE '^[[:space:]]*//')
    w57_v_ok="miss"
    if printf '%s\n' "$w57_v_os" | grep -qF "'--account'"; then
        w57_v_ok="ok"
    else
        w57_v_ok=$(awk '
            !in_main && /^fn[[:space:]]+main[[:space:]]*\(/ { in_main = 1 }
            in_main {
                if (/^[[:space:]]*\/\//) next
                if (/args\[1\][[:space:]]*==[[:space:]]*'\''(session|service|key|image|snapshot|languages|paas)'\''/) exit
                if (/(extract|strip)[a-z0-9_]*account[a-z0-9_]*[[:space:]]*\(/) ok = 1
                if (/'\''--account'\''/) seen_acct = 1
                if (seen_acct && /args[[:space:]]*:?=[[:space:]]*[^=]/) ok = 1
            }
            END { print ok ? "ok" : "miss" }
        ' "$v_src" 2>/dev/null)
    fi
    [ "$w57_v_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${v_src}: main() does not strip --account before subcommand dispatch
"
fi
if [ -f "$f90_src" ]; then
    w57_f90_ok=$(awk '
        /^[[:space:]]*subroutine[[:space:]]+(extract_os_flag|(extract|strip)[a-z0-9_]*account[a-z0-9_]*)/ { in_sub = 1; has_acct = 0; has_cli = 0 }
        in_sub {
            if (/^[[:space:]]*!/) next
            if (/'\''--account'\''|"\-\-account"/) has_acct = 1
            if (/cli_argc|cli_args/) has_cli = 1
            if (/^[[:space:]]*end[[:space:]]+subroutine/) {
                if (has_acct && has_cli) ok = 1
                in_sub = 0
            }
        }
        END { print ok ? "ok" : "miss" }
    ' "$f90_src" 2>/dev/null)
    [ "$w57_f90_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${f90_src}: does not strip --account into cli_args/cli_argc before subcommand dispatch
"
    w57_f90_bad=$(grep -nHE 'if[[:space:]]*\([[:space:]]*stat[[:space:]]*/=[[:space:]]*0[[:space:]]*\)[[:space:]]*(account_index[[:space:]]*=[[:space:]]*-1|acct[[:space:]]*=[[:space:]]*0)' \
        "$f90_src" 2>/dev/null | grep -vE '^[[:space:]]*!' || true)
    [ -n "$w57_f90_bad" ] && w57_acct_strip_hits="${w57_acct_strip_hits}${w57_f90_bad}
"
fi
if [ -f "$awk_src" ]; then
    w57_awk_ok=$(awk '
        !in_end && /^END[[:space:]]*\{/ { in_end = 1 }
        in_end {
            if (/^[[:space:]]*#/) next
            if (/if[[:space:]]*\([[:space:]]*ARGV\[1\][[:space:]]*==[[:space:]]*"session"[[:space:]]*\)/) exit
            if (/"--account"/) seen_acct = 1
            if (seen_acct && /shift_argv\(|ARGC[[:space:]]*(--|=)|delete[[:space:]]+ARGV|ARGV\[[^]]+\][[:space:]]*=[[:space:]]*ARGV\[/) ok = 1
        }
        END { print ok ? "ok" : "miss" }
    ' "$awk_src" 2>/dev/null)
    [ "$w57_awk_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${awk_src}: END does not strip --account from ARGV/ARGC before subcommand dispatch
"
    w57_awk_plus0=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /GLOBAL_ACCOUNT_INDEX[[:space:]]*=.*\+[[:space:]]*0([^0-9]|$)/) continue
                if (L[i] ~ /ARGV\[[^]]*\][[:space:]]*\+[[:space:]]*0/) {
                    print FILENAME ":" i ":" L[i]
                    continue
                }
                guarded = 0
                lo = (i - 10 > 1) ? i - 10 : 1
                for (j = lo; j <= i; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /\[0-9\]/) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' "$awk_src" 2>/dev/null)
    [ -n "$w57_awk_plus0" ] && w57_acct_strip_hits="${w57_acct_strip_hits}${w57_awk_plus0}
"
fi
if [ -f "$m_src" ]; then
    w57_m_ok=$(awk '
        !in_main && /^(static[[:space:]]+)?int[[:space:]]+(UNMain|main)[[:space:]]*\(/ { in_main = 1 }
        in_main {
            if (/^[[:space:]]*\/\//) next
            if (/firstArg[[:space:]]*=[[:space:]]*\[args[[:space:]]+objectAtIndex:0\]/) exit
            if (/@"--account"/) seen_acct = 1
            if (seen_acct && /(removeObjectsInRange:|removeObjectAtIndex:|args[[:space:]]*=[[:space:]]*[^=]|(extract|strip)[A-Za-z0-9_]*Account)/) ok = 1
        }
        END { print ok ? "ok" : "miss" }
    ' "$m_src" 2>/dev/null)
    [ "$w57_m_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${m_src}: main() does not strip --account before subcommand dispatch
"
    w57_m_iv=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] ~ /g_accountIndex[[:space:]]*=.*integerValue/) {
                    print FILENAME ":" i ":" L[i]
                    continue
                }
                if (L[i] !~ /@"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*else([[:space:]]|$)/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /integerValue/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$m_src" 2>/dev/null)
    [ -n "$w57_m_iv" ] && w57_acct_strip_hits="${w57_acct_strip_hits}${w57_m_iv}
"
fi
nim_src=clients/nim/sync/src/un.nim
if [ -f "$nim_src" ]; then
    w57_nim_ok=$(awk '
        /^proc[[:space:]]+(extractOsFlag|(extract|strip)[A-Za-z0-9_]*Account[A-Za-z0-9_]*)\(/ { in_fn = 1; has_acct = 0; next }
        in_fn && /^[^[:space:]#]/ { if (has_acct) ok = 1; in_fn = 0 }
        in_fn && !/^[[:space:]]*#/ && /"--account"/ { has_acct = 1 }
        !in_main && /^proc[[:space:]]+main\(/ { in_main = 1 }
        in_main {
            if (/^[[:space:]]*#/) next
            if (/if[[:space:]]+args\.len[[:space:]]*<[[:space:]]*1/) exit
            if (/(extract|strip)[A-Za-z0-9_]*Account[A-Za-z0-9_]*\(/) ok = 1
            if (/"--account"/) seen_acct = 1
            if (seen_acct && /\.add\(/) ok = 1
        }
        END { print ok ? "ok" : "miss" }
    ' "$nim_src" 2>/dev/null)
    [ "$w57_nim_ok" = "ok" ] || w57_acct_strip_hits="${w57_acct_strip_hits}${nim_src}: main() does not strip --account before subcommand dispatch
"
    w57_nim_disc=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 10 < NR) ? i + 10 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*(elif|else:|of[[:space:]])/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /except[[:space:]]+ValueError:[[:space:]]*discard/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                    if (L[j] ~ /except[[:space:]]+ValueError:/ && j + 1 <= NR && L[j + 1] ~ /^[[:space:]]*discard([[:space:]]|$)/) {
                        print FILENAME ":" j ":" L[j] " " L[j + 1]
                        break
                    }
                }
            }
        }
    ' "$nim_src" 2>/dev/null)
    [ -n "$w57_nim_disc" ] && w57_acct_strip_hits="${w57_acct_strip_hits}${w57_nim_disc}
"
fi
if [ -n "$w57_acct_strip_hits" ]; then
    echo "FAIL: global --account pre-dispatch strip or strictness regression (Wave 57-2)"
    printf '%s' "$w57_acct_strip_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 57-3: V --vcpu 1..8 strictness gate. Reject raw vcpu = args[i].int() /
# vcpu = require_arg(...).int() and verify parse_vcpu_arg (1..8 validation) is
# invoked across session, service, and execute.
w57_v_vcpu_hits=""
if [ -f "$v_src" ]; then
    w57_v_raw=$(grep -nHE 'vcpu[[:space:]]*=[[:space:]]*(args\[[^]]*\]|require_arg\([^)]*\))\.int\(\)' \
        "$v_src" 2>/dev/null | grep -vE '^[[:space:]]*//' || true)
    [ -n "$w57_v_raw" ] && w57_v_vcpu_hits="${w57_v_vcpu_hits}${w57_v_raw}
"
    w57_v_fn=$(w39_brace_body "$v_src" '^fn[[:space:]]+parse_vcpu_arg[[:space:]]*\(' | grep -vE '^[[:space:]]*//')
    if [ -z "$w57_v_fn" ]; then
        w57_v_vcpu_hits="${w57_v_vcpu_hits}${v_src}: missing fn parse_vcpu_arg() definition
"
    elif ! (printf '%s\n' "$w57_v_fn" | grep -qE '<[[:space:]]*1' && printf '%s\n' "$w57_v_fn" | grep -qE '>[[:space:]]*8'); then
        w57_v_vcpu_hits="${w57_v_vcpu_hits}${v_src}: parse_vcpu_arg() missing 1..8 range validation
"
    fi
    w57_v_calls=$(grep -E 'parse_vcpu_arg[[:space:]]*\(' "$v_src" 2>/dev/null \
        | grep -vE '^[[:space:]]*(//|fn[[:space:]]+parse_vcpu_arg)' | wc -l | tr -d '[:space:]')
    if [ "${w57_v_calls:-0}" -lt 3 ]; then
        w57_v_vcpu_hits="${w57_v_vcpu_hits}${v_src}: parse_vcpu_arg() invoked ${w57_v_calls:-0} times (need >= 3 across session/service/execute)
"
    fi
fi
if [ -n "$w57_v_vcpu_hits" ]; then
    echo "FAIL: V --vcpu 1..8 strictness regression (Wave 57-3)"
    printf '%s' "$w57_v_vcpu_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 57-4: UNSANDBOX_ACCOUNT crash & NaN gate + Groovy RFC 3986 gate.
w57_env_hits=""
if [ -f "$gr_src" ]; then
    w57_gr_acct=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /UNSANDBOX_ACCOUNT.*\.toInteger\(\)/) continue
                guarded = 0
                lo = (i - 3 > 1) ? i - 3 : 1
                hi = (i + 2 < NR) ? i + 2 : NR
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /(^|[^A-Za-z0-9_])try([^A-Za-z0-9_]|$)|==~|\.matches\(/) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' "$gr_src" 2>/dev/null)
    [ -n "$w57_gr_acct" ] && w57_env_hits="${w57_env_hits}${w57_gr_acct}
"
    w57_gr_url=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /URLEncoder\.encode\(/) continue
                ctx = L[i] (i + 1 <= NR ? " " L[i + 1] : "")
                if (ctx !~ /\.replace\([[:space:]]*['\''"]\+['\''"],[[:space:]]*['\''"]%20['\''"][[:space:]]*\)/) {
                    print FILENAME ":" i ":" L[i]
                }
            }
        }
    ' "$gr_src" 2>/dev/null)
    [ -n "$w57_gr_url" ] && w57_env_hits="${w57_env_hits}${w57_gr_url}
"
fi
if [ -f "$nim_src" ]; then
    w57_nim_env=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /parseInt\([[:space:]]*getEnv\([[:space:]]*"UNSANDBOX_ACCOUNT"/) continue
                guarded = 0
                lo = (i - 3 > 1) ? i - 3 : 1
                hi = (i + 3 < NR) ? i + 3 : NR
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /(^|[^A-Za-z0-9_])(try:|except)([^A-Za-z0-9_]|$)/) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' "$nim_src" 2>/dev/null)
    [ -n "$w57_nim_env" ] && w57_env_hits="${w57_env_hits}${w57_nim_env}
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w57_rk_env=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /\(%[*]?ENV<UNSANDBOX_ACCOUNT>[[:space:]]*\/\/[[:space:]]*['\''"]0['\''"]\)\.Int/) continue
                guarded = 0
                lo = (i - 3 > 1) ? i - 3 : 1
                hi = (i + 2 < NR) ? i + 2 : NR
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /(^|[^A-Za-z0-9_])try([^A-Za-z0-9_]|$)|~~/) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/raku/sync/src/un.raku 2>/dev/null)
    [ -n "$w57_rk_env" ] && w57_env_hits="${w57_env_hits}${w57_rk_env}
"
fi
for jstsf in clients/javascript/sync/src/un.js clients/javascript/async/src/un_async.js clients/typescript/sync/src/un.ts; do
    [ -f "$jstsf" ] || continue
    w57_js_env=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /parseInt\([^)]*process\.env\.UNSANDBOX_ACCOUNT/) continue
                guarded = 0
                lo = (i - 4 > 1) ? i - 4 : 1
                hi = (i + 2 < NR) ? i + 2 : NR
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /\/\^(\\d|\[0-9\])\+\$\//) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' "$jstsf" 2>/dev/null)
    [ -n "$w57_js_env" ] && w57_env_hits="${w57_env_hits}${w57_js_env}
"
done
if [ -n "$w57_env_hits" ]; then
    echo "FAIL: UNSANDBOX_ACCOUNT crash/NaN or Groovy RFC 3986 URLEncoder regression (Wave 57-4)"
    printf '%s' "$w57_env_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 57-5: Sync/Async + paas logs --account strictness gate across Go, Rust,
# Swift, PHP, JS, TS, Ruby, and Crystal.
w57_strict_hits=""
for gf in clients/go/sync/src/un.go clients/go/async/src/un_async.go; do
    [ -f "$gf" ] || continue
    w57_go_h=$(grep -nHE 'account,[[:space:]]*_[[:space:]]*=[[:space:]]*strconv\.Atoi' "$gf" 2>/dev/null \
        | grep -vE '^[[:space:]]*//' || true)
    [ -n "$w57_go_h" ] && w57_strict_hits="${w57_strict_hits}${w57_go_h}
"
done
for rsf in clients/rust/sync/src/lib.rs clients/rust/async/src/lib.rs; do
    [ -f "$rsf" ] || continue
    w57_rs_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 5 < NR) ? i + 5 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*\/\//) continue
                    if (L[j] ~ /\.parse(::<\w+>)?\(\)\.ok\(\)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$rsf" 2>/dev/null)
    [ -n "$w57_rs_h" ] && w57_strict_hits="${w57_strict_hits}${w57_rs_h}
"
done
if [ -f clients/swift/sync/src/un.swift ]; then
    w57_sw_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /case[[:space:]]+"--account"/) continue
                hi = (i + 5 < NR) ? i + 5 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*(case[[:space:]]|default:)/) break
                    if (L[j] ~ /^[[:space:]]*\/\//) continue
                    if (L[j] ~ /(accountIndex|o\.account)[[:space:]]*=[[:space:]]*Int\(/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' clients/swift/sync/src/un.swift 2>/dev/null)
    [ -n "$w57_sw_h" ] && w57_strict_hits="${w57_strict_hits}${w57_sw_h}
"
fi
for pf in clients/php/sync/src/un.php clients/php/async/src/UnsandboxAsync.php; do
    [ -f "$pf" ] || continue
    w57_php_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /'\''--account'\''/) continue
                hi = (i + 12 < NR) ? i + 12 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /elseif[[:space:]]*\(/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /\(int\)[[:space:]]*(\$(argv|a)\[|substr\()/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                    if (L[j] ~ /\(int\)/) {
                        guarded = 0
                        lo = (j - 10 > 1) ? j - 10 : 1
                        for (k = lo; k <= j; k++) {
                            if (L[k] ~ /preg_match|ctype_digit/) { guarded = 1; break }
                        }
                        if (!guarded) {
                            print FILENAME ":" j ":" L[j]
                            break
                        }
                    }
                }
            }
        }
    ' "$pf" 2>/dev/null)
    [ -n "$w57_php_h" ] && w57_strict_hits="${w57_strict_hits}${w57_php_h}
"
done
for jstsf in clients/javascript/sync/src/un.js clients/javascript/async/src/un_async.js clients/typescript/sync/src/un.ts; do
    [ -f "$jstsf" ] || continue
    w57_js_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /'\''--account'\''/) continue
                hi = (i + 5 < NR) ? i + 5 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /parseInt\([^)]*\)[[:space:]]*\|\|[[:space:]]*0([^0-9]|$)/ ||
                        L[j] ~ /Number\.isFinite\([^)]*\)[[:space:]]*\?[[:space:]]*[^:]+:[[:space:]]*0([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$jstsf" 2>/dev/null)
    [ -n "$w57_js_h" ] && w57_strict_hits="${w57_strict_hits}${w57_js_h}
"
done
for rbf in clients/ruby/sync/src/un.rb clients/ruby/async/src/un_async.rb; do
    [ -f "$rbf" ] || continue
    w57_rb_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /--account/) continue
                if (L[i] !~ /(when[[:space:]]|arg[[:space:]]*==|start_with\?\()/) continue
                hi = (i + 12 < NR) ? i + 12 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*(when[[:space:]]|elsif[[:space:]]|else([[:space:]]|$))/) {
                        if (L[j] !~ /--account/) break
                    }
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /\.to_i([^A-Za-z0-9_]|$)/) {
                        guarded = 0
                        lo = (j - 8 > 1) ? j - 8 : 1
                        for (k = lo; k <= j; k++) {
                            if (L[k] ~ /\/\\A(\[0-9\]|\\d)\+\\z\//) { guarded = 1; break }
                        }
                        if (!guarded) {
                            print FILENAME ":" j ":" L[j]
                            break
                        }
                    }
                }
            }
        }
    ' "$rbf" 2>/dev/null)
    [ -n "$w57_rb_h" ] && w57_strict_hits="${w57_strict_hits}${w57_rb_h}
"
done
if [ -f clients/crystal/sync/src/un.cr ]; then
    w57_cr_h=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /"--account/) continue
                hi = (i + 12 < NR) ? i + 12 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*(when[[:space:]]|elsif[[:space:]]|else([[:space:]]|$))/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /\.to_i(32)?\?[[:space:]]*\|\|[[:space:]]*0([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                    if (L[j] ~ /\.to_i32\?/) {
                        guarded = 0
                        lo = (j - 4 > 1) ? j - 4 : 1
                        for (k = lo; k <= j; k++) {
                            if (L[k] ~ /matches\?\(\/\\A(\[0-9\]|\\d)\+\\z\/\)/) { guarded = 1; break }
                        }
                        if (!guarded) {
                            print FILENAME ":" j ":" L[j]
                            break
                        }
                    }
                }
            }
        }
    ' clients/crystal/sync/src/un.cr 2>/dev/null)
    [ -n "$w57_cr_h" ] && w57_strict_hits="${w57_strict_hits}${w57_cr_h}
"
fi
if [ -n "$w57_strict_hits" ]; then
    echo "FAIL: sync/async or paas logs --account silent coercion regression (Wave 57-5)"
    printf '%s' "$w57_strict_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 58-1: negative/non-numeric UNSANDBOX_ACCOUNT crash & leak guard across
# R, Julia, Lua, Perl, Haskell, Erlang, and Elixir.
w58_u1_hits=""
if [ -f clients/r/sync/src/un.r ]; then
    w58_r=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /as\.integer\([[:space:]]*env_account[[:space:]]*\)/) continue
                guarded = 0
                lo = (i - 4 > 1) ? i - 4 : 1
                hi = (i + 4 < NR) ? i + 4 : NR
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /(is\.na|grepl)[[:space:]]*\(/) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/r/sync/src/un.r 2>/dev/null)
    [ -n "$w58_r" ] && w58_u1_hits="${w58_u1_hits}${w58_r}
"
fi
if [ -f clients/julia/sync/src/un.jl ]; then
    w58_jl=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /default_idx[[:space:]]*<[[:space:]]*length\(accts\)/) continue
                guarded = 0
                lo = (i - 5 > 1) ? i - 5 : 1
                for (j = lo; j <= i; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /(default_idx[[:space:]]*>=[[:space:]]*0|0[[:space:]]*<=[[:space:]]*default_idx|default_idx[[:space:]]*<[[:space:]]*0)/) {
                        guarded = 1; break
                    }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/julia/sync/src/un.jl 2>/dev/null)
    [ -n "$w58_jl" ] && w58_u1_hits="${w58_u1_hits}${w58_jl}
"
fi
if [ -f clients/lua/sync/src/un.lua ]; then
    w58_lua=$(grep -nHE '\(tonumber\([[:space:]]*os\.getenv\([[:space:]]*["'\'']UNSANDBOX_ACCOUNT["'\''][^)]*\)[[:space:]]*\)[[:space:]]*or[[:space:]]*0[[:space:]]*\)[[:space:]]*\+[[:space:]]*1' \
        clients/lua/sync/src/un.lua 2>/dev/null | grep -vE '^[[:space:]]*--' || true)
    [ -n "$w58_lua" ] && w58_u1_hits="${w58_u1_hits}${w58_lua}
"
fi
if [ -f clients/perl/sync/src/un.pl ]; then
    w58_pl=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /int\([[:space:]]*\$ENV\{['\''"]?UNSANDBOX_ACCOUNT['\''"]?\}/) continue
                guarded = 0
                lo = (i - 4 > 1) ? i - 4 : 1
                hi = (i + 4 < NR) ? i + 4 : NR
                for (j = lo; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /(>=[[:space:]]*0|<[[:space:]]*0|\/\^(\\d|\[0-9\])\+\$\/|\/\\A(\\d|\[0-9\])\+\\z\/)/) {
                        guarded = 1; break
                    }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/perl/sync/src/un.pl 2>/dev/null)
    [ -n "$w58_pl" ] && w58_u1_hits="${w58_u1_hits}${w58_pl}
"
fi
if [ -f clients/haskell/sync/src/un.hs ]; then
    w58_hs=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*--/) continue
                if (L[i] !~ /accountIndex[[:space:]]*<[[:space:]]*length[[:space:]]+accounts/) continue
                guarded = 0
                lo = (i - 4 > 1) ? i - 4 : 1
                for (j = lo; j <= i; j++) {
                    if (L[j] ~ /^[[:space:]]*--/) continue
                    if (L[j] ~ /(accountIndex[[:space:]]*>=[[:space:]]*0|0[[:space:]]*<=[[:space:]]*accountIndex|accountIndex[[:space:]]*<[[:space:]]*0)/) {
                        guarded = 1; break
                    }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/haskell/sync/src/un.hs 2>/dev/null)
    [ -n "$w58_hs" ] && w58_u1_hits="${w58_u1_hits}${w58_hs}
"
fi
if [ -f clients/erlang/sync/src/un.erl ]; then
    w58_erl=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*%/) continue
                if (L[i] !~ /AccountIndex[[:space:]]*<[[:space:]]*length\(ValidAccounts\)/) continue
                guarded = 0
                lo = (i - 5 > 1) ? i - 5 : 1
                for (j = lo; j <= i; j++) {
                    if (L[j] ~ /^[[:space:]]*%/) continue
                    if (L[j] ~ /(AccountIndex[[:space:]]*>=[[:space:]]*0|0[[:space:]]*=<[[:space:]]*AccountIndex|AccountIndex[[:space:]]*<[[:space:]]*0)/) {
                        guarded = 1; break
                    }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/erlang/sync/src/un.erl 2>/dev/null)
    [ -n "$w58_erl" ] && w58_u1_hits="${w58_u1_hits}${w58_erl}
"
fi
if [ -f clients/elixir/sync/src/un.ex ]; then
    w58_ex=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                if (L[i] !~ /Enum\.at\([[:space:]]*accounts,[[:space:]]*account_index[[:space:]]*\)/) continue
                guarded = 0
                lo = (i - 35 > 1) ? i - 35 : 1
                for (j = lo; j <= i; j++) {
                    if (L[j] ~ /^[[:space:]]*#/) continue
                    if (L[j] ~ /(account_index[[:space:]]*<[[:space:]]*0|account_index[[:space:]]*>=[[:space:]]*0|0[[:space:]]*<=[[:space:]]*account_index)/) {
                        guarded = 1; break
                    }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/elixir/sync/src/un.ex 2>/dev/null)
    [ -n "$w58_ex" ] && w58_u1_hits="${w58_u1_hits}${w58_ex}
"
fi
if [ -n "$w58_u1_hits" ]; then
    echo "FAIL: negative/non-numeric UNSANDBOX_ACCOUNT crash or wrap-around leak regression (Wave 58-1)"
    printf '%s' "$w58_u1_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 58-2: JVM/.NET/Dart paas logs --account strictness & Java sync negative guard.
w58_u2_hits=""
for csf in clients/csharp/sync/src/Un.cs clients/dotnet/sync/src/Un.cs clients/dotnet/async/src/Un.cs; do
    [ -f "$csf" ] || continue
    w58_cs=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*else([[:space:]]|$)/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /\?[[:space:]]*n[[:space:]]*:[[:space:]]*(0|-1)([^0-9]|$)/ ||
                        L[j] ~ /int\.TryParse\([^)]*\)[[:space:]]*\?[^:]+:[[:space:]]*(0|-1)([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$csf" 2>/dev/null)
    [ -n "$w58_cs" ] && w58_u2_hits="${w58_u2_hits}${w58_cs}
"
done
if [ -f clients/fsharp/sync/src/un.fs ]; then
    w58_fs=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\/\//) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 8 < NR) ? i + 8 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*\/\//) continue
                    if (L[j] ~ /->[[:space:]]*Some[[:space:]]+0([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' clients/fsharp/sync/src/un.fs 2>/dev/null)
    [ -n "$w58_fs" ] && w58_u2_hits="${w58_u2_hits}${w58_fs}
"
fi
if [ -f clients/dart/sync/src/un.dart ]; then
    w58_dart=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /['\''"]--account/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*(else|case)[[:space:]]/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /account[[:space:]]*=[[:space:]]*int\.tryParse\(/ ||
                        L[j] ~ /int\.tryParse\([^)]*\)[[:space:]]*\?\?[[:space:]]*(0|-1)([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' clients/dart/sync/src/un.dart 2>/dev/null)
    [ -n "$w58_dart" ] && w58_u2_hits="${w58_u2_hits}${w58_dart}
"
fi
for jf in clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java; do
    [ -f "$jf" ] || continue
    w58_java=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 8 < NR) ? i + 8 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*else([[:space:]]|$)/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    ctx = L[j] (j + 1 <= NR ? " " L[j + 1] : "")
                    if (ctx ~ /catch[[:space:]]*\([[:space:]]*NumberFormatException[^)]*\)[[:space:]]*\{[[:space:]]*account[[:space:]]*=[[:space:]]*(-1|0)[[:space:]]*;/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' "$jf" 2>/dev/null)
    [ -n "$w58_java" ] && w58_u2_hits="${w58_u2_hits}${w58_java}
"
done
if [ -f clients/java/sync/src/Un.java ]; then
    grep -E 'accountIndex[[:space:]]*<[[:space:]]*0' clients/java/sync/src/Un.java 2>/dev/null \
        | grep -qvE '^[[:space:]]*(\/\/|\*)' \
        || w58_u2_hits="${w58_u2_hits}clients/java/sync/src/Un.java: missing negative accountIndex < 0 guard
"
fi
if [ -f clients/groovy/sync/src/un.groovy ]; then
    w58_gr=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /['\''"]--account/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (j > i && L[j] ~ /^[[:space:]]*\}?[[:space:]]*else([[:space:]]|$)/ && L[j] !~ /--account/) break
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /isInteger\(\)[[:space:]]*\?[^:]+:[[:space:]]*(-1|0)([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' clients/groovy/sync/src/un.groovy 2>/dev/null)
    [ -n "$w58_gr" ] && w58_u2_hits="${w58_u2_hits}${w58_gr}
"
fi
if [ -f clients/kotlin/sync/src/un.kt ]; then
    w58_kt=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*(\/\/|\*)/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*(\/\/|\*)/) continue
                    if (L[j] ~ /\?:[[:space:]]*(-1|0)([^0-9]|$)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' clients/kotlin/sync/src/un.kt 2>/dev/null)
    [ -n "$w58_kt" ] && w58_u2_hits="${w58_u2_hits}${w58_kt}
"
fi
if [ -n "$w58_u2_hits" ]; then
    echo "FAIL: JVM/.NET/Dart paas logs --account fallback coercion or Java negative guard regression (Wave 58-2)"
    printf '%s' "$w58_u2_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 58-3: Python/Functional/Tcl/Forth/COBOL --account & UNSANDBOX_ACCOUNT strictness.
w58_u3_hits=""
for pyf in clients/python/sync/src/un.py clients/python/async/src/un_async.py; do
    [ -f "$pyf" ] || continue
    w58_py=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*#/) continue
                ctx = L[i] (i + 1 <= NR ? " " L[i + 1] : "")
                if (L[i] ~ /except[[:space:]]+ValueError:[[:space:]]*account[[:space:]]*=[[:space:]]*(0|-1|None)([^A-Za-z0-9_]|$)/ ||
                    (L[i] ~ /except[[:space:]]+ValueError:[[:space:]]*$/ && i + 1 <= NR && L[i + 1] ~ /^[[:space:]]*account[[:space:]]*=[[:space:]]*(0|-1|None)([^A-Za-z0-9_]|$)/)) {
                    print FILENAME ":" i ":" ctx
                }
            }
        }
    ' "$pyf" 2>/dev/null)
    [ -n "$w58_py" ] && w58_u3_hits="${w58_u3_hits}${w58_py}
"
done
if [ -f clients/clojure/sync/src/un.clj ]; then
    w58_clj=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*;/) continue
                if (L[i] !~ /"--account/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*;/) continue
                    if (L[j] ~ /\(catch[[:space:]]+(Exception|NumberFormatException|Throwable)[[:space:]]+[^[:space:])]+[[:space:]]+nil\)/) {
                        exits = 0
                        ehi = (j + 8 < NR) ? j + 8 : NR
                        for (k = j; k <= ehi; k++) {
                            if (L[k] ~ /^[[:space:]]*;/) continue
                            if (L[k] ~ /System\/exit/) { exits = 1; break }
                        }
                        if (!exits) {
                            print FILENAME ":" j ":" L[j]
                            break
                        }
                    }
                }
            }
        }
    ' clients/clojure/sync/src/un.clj 2>/dev/null)
    [ -n "$w58_clj" ] && w58_u3_hits="${w58_u3_hits}${w58_clj}
"
fi
if [ -f clients/lisp/sync/src/un.lisp ]; then
    w58_lisp=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*;/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*;/) continue
                    if (L[j] ~ /\(error[[:space:]]*\(\)[[:space:]]*nil\)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' clients/lisp/sync/src/un.lisp 2>/dev/null)
    [ -n "$w58_lisp" ] && w58_u3_hits="${w58_u3_hits}${w58_lisp}
"
fi
if [ -f clients/scheme/sync/src/un.scm ]; then
    w58_scm=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*;/) continue
                if (L[i] !~ /"--account"/) continue
                hi = (i + 6 < NR) ? i + 6 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*;/) continue
                    if (L[j] ~ /\(set![[:space:]]+\*account-index\*.*#f\)/) {
                        print FILENAME ":" j ":" L[j]
                        break
                    }
                }
            }
        }
    ' clients/scheme/sync/src/un.scm 2>/dev/null)
    [ -n "$w58_scm" ] && w58_u3_hits="${w58_u3_hits}${w58_scm}
"
fi
if [ -f clients/tcl/sync/src/un.tcl ]; then
    w58_tcl=$(grep -nHE 'set[[:space:]]+ACCOUNT_INDEX[[:space:]]+\$next([^A-Za-z0-9_]|$)' \
        clients/tcl/sync/src/un.tcl 2>/dev/null | grep -vE '^[[:space:]]*#' || true)
    [ -n "$w58_tcl" ] && w58_u3_hits="${w58_u3_hits}${w58_tcl}
"
fi
if [ -f clients/forth/sync/src/un.forth ]; then
    w58_forth=$(grep -nHE '2[[:space:]]+arg[[:space:]]+s>number[[:space:]]+drop[[:space:]]+account-index[[:space:]]+!' \
        clients/forth/sync/src/un.forth 2>/dev/null | grep -vE '^[[:space:]]*\\' || true)
    [ -n "$w58_forth" ] && w58_u3_hits="${w58_u3_hits}${w58_forth}
"
fi
if [ -f clients/cobol/sync/src/un.cob ]; then
    w58_cob=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\*>/) continue
                if (L[i] !~ /IDX=""?\$\{UNSANDBOX_ACCOUNT:-0\}""?/) continue
                guarded = 0
                hi = (i + 8 < NR) ? i + 8 : NR
                for (j = i; j <= hi; j++) {
                    if (L[j] ~ /^[[:space:]]*\*>/) continue
                    if (L[j] ~ /case[[:space:]]+""?\$IDX""?/) { guarded = 1; break }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/cobol/sync/src/un.cob 2>/dev/null)
    [ -n "$w58_cob" ] && w58_u3_hits="${w58_u3_hits}${w58_cob}
"
fi
if [ -f clients/prolog/sync/src/un.pro ]; then
    w58_pro=$(grep -nHE "Argv[[:space:]]*=[[:space:]]*\['--account'," \
        clients/prolog/sync/src/un.pro 2>/dev/null | grep -vE '^[[:space:]]*%' || true)
    [ -n "$w58_pro" ] && w58_u3_hits="${w58_u3_hits}${w58_pro}
"
fi
if [ -f clients/ocaml/sync/src/un.ml ]; then
    w58_ml=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                if (L[i] ~ /^[[:space:]]*\(\*/) continue
                if (L[i] !~ /account_index[[:space:]]*<[[:space:]]*List\.length[[:space:]]+accounts/) continue
                guarded = 0
                lo = (i - 4 > 1) ? i - 4 : 1
                for (j = lo; j <= i; j++) {
                    if (L[j] ~ /^[[:space:]]*\(\*/) continue
                    if (L[j] ~ /(account_index[[:space:]]*>=[[:space:]]*0|0[[:space:]]*<=[[:space:]]*account_index|account_index[[:space:]]*<[[:space:]]*0)/) {
                        guarded = 1; break
                    }
                }
                if (!guarded) print FILENAME ":" i ":" L[i]
            }
        }
    ' clients/ocaml/sync/src/un.ml 2>/dev/null)
    [ -n "$w58_ml" ] && w58_u3_hits="${w58_u3_hits}${w58_ml}
"
fi
if [ -n "$w58_u3_hits" ]; then
    echo "FAIL: Python/Functional/Tcl/Forth/COBOL --account or UNSANDBOX_ACCOUNT strictness regression (Wave 58-3)"
    printf '%s' "$w58_u3_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 58-4: pre-paas --account strip/forwarding across 21 SDKs. None may
# dispatch args[0] == "paas" on raw argv without first stripping/forwarding --account.
w58_paas_hits=""
for pf58 in \
    clients/csharp/sync/src/Un.cs \
    clients/dotnet/sync/src/Un.cs \
    clients/dotnet/async/src/Un.cs \
    clients/fsharp/sync/src/un.fs \
    clients/dart/sync/src/un.dart \
    clients/java/sync/src/Un.java \
    clients/java/async/src/UnsandboxAsync.java \
    clients/groovy/sync/src/un.groovy \
    clients/kotlin/sync/src/un.kt \
    clients/julia/sync/src/un.jl \
    clients/perl/sync/src/un.pl \
    clients/javascript/sync/src/un.js \
    clients/javascript/async/src/un_async.js \
    clients/php/sync/src/un.php \
    clients/php/async/src/UnsandboxAsync.php \
    clients/go/sync/src/un.go \
    clients/go/async/src/un_async.go \
    clients/rust/sync/src/lib.rs \
    clients/rust/async/src/lib.rs \
    clients/swift/sync/src/un.swift \
    clients/crystal/sync/src/un.cr; do
    [ -f "$pf58" ] || continue
    w58_p=$(awk '
        function iscomment(s) { return s ~ /^[[:space:]]*(\/\/|\/\*|\*|#)/ }
        { L[NR] = $0 }
        END {
            found = 0
            for (i = 1; i <= NR; i++) {
                if (iscomment(L[i])) continue
                if (L[i] ~ /(===?|==|\.equals\(|eq[[:space:]]+|[[:space:]]=[[:space:]]|Some\()[[:space:]]*["'\'']paas["'\'']/) {
                    if (L[i] ~ /argv\[0\][[:space:]]*==[[:space:]]*"paas"[[:space:]]*\?/ || L[i] ~ /paas_argv\[0\]/) continue
                    found++
                    ok = 0
                    lo = (i - 70 > 1) ? i - 70 : 1
                    for (j = lo; j < i; j++) {
                        if (iscomment(L[j])) continue
                        if (L[j] ~ /--account/ ||
                            tolower(L[j]) ~ /(strip|extract|take|peel|prescan|scan|forward|split|pull|consume)[a-z0-9_]*account|paas[a-z0-9_]*account|account[a-z0-9_]*paas/) {
                            ok = 1; break
                        }
                    }
                    if (!ok) print FILENAME ":" i ": dispatches paas without pre-stripping --account: " L[i]
                }
            }
            if (found == 0) print FILENAME ": no paas dispatch match found"
        }
    ' "$pf58" 2>/dev/null)
    [ -n "$w58_p" ] && w58_paas_hits="${w58_paas_hits}${w58_p}
"
done
if [ -n "$w58_paas_hits" ]; then
    echo "FAIL: SDK dispatches paas on raw argv without pre-stripping/forwarding --account (Wave 58-4)"
    printf '%s' "$w58_paas_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 59-1: 51/51 primary SDKs must support service --dump-bootstrap and fetch
# /tmp/bootstrap.sh via POST /services/:id/execute.
w59_dump_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    grep -q -- '--dump-bootstrap' "$f" 2>/dev/null \
        || w59_dump_hits="${w59_dump_hits}${f}: missing --dump-bootstrap
"
    grep -q 'cat /tmp/bootstrap\.sh' "$f" 2>/dev/null \
        || w59_dump_hits="${w59_dump_hits}${f}: missing cat /tmp/bootstrap.sh
"
done
if [ -n "$w59_dump_hits" ]; then
    echo "FAIL: primary SDK(s) missing service --dump-bootstrap or cat /tmp/bootstrap.sh (Wave 59-1)"
    printf '%s' "$w59_dump_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 59-2: all 21 newly completed Wave-59 SDKs must support --dump-file.
w59_file_hits=""
for f in \
    clients/bash/sync/src/un.sh \
    clients/go/async/src/un_async.go \
    clients/go/sync/src/un.go \
    clients/java/async/src/UnsandboxAsync.java \
    clients/java/sync/src/Un.java \
    clients/javascript/async/src/un_async.js \
    clients/javascript/sync/src/un.js \
    clients/lua/sync/src/un.lua \
    clients/objective-c/sync/src/un.m \
    clients/perl/sync/src/un.pl \
    clients/php/async/src/UnsandboxAsync.php \
    clients/php/sync/src/un.php \
    clients/python/async/src/un_async.py \
    clients/python/sync/src/un.py \
    clients/raku/sync/src/un.raku \
    clients/ruby/async/src/un_async.rb \
    clients/ruby/sync/src/un.rb \
    clients/rust/async/src/lib.rs \
    clients/rust/sync/src/lib.rs \
    clients/swift/sync/src/un.swift \
    clients/tcl/sync/src/un.tcl; do
    [ -f "$f" ] || continue
    grep -q -- '--dump-file' "$f" 2>/dev/null \
        || w59_file_hits="${w59_file_hits}${f}: missing --dump-file
"
done
if [ -n "$w59_file_hits" ]; then
    echo "FAIL: Wave-59 SDK(s) missing --dump-file option (Wave 59-2)"
    printf '%s' "$w59_file_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 59-3: Perl CLI must not pass $options->{command} to Un::session_execute
# or Un::service_execute (wrong option key drops the command argument).
if [ -f clients/perl/sync/src/un.pl ]; then
    w59_perl_hits=$(grep -nHE 'Un::(session|service)_execute[[:space:]]*\([^)]*\$options->\{command\}' \
        clients/perl/sync/src/un.pl 2>/dev/null | grep -vE '^[^:]+:[0-9]+:[[:space:]]*#' || true)
    if [ -n "$w59_perl_hits" ]; then
        echo "FAIL: Perl CLI passes \$options->{command} to Un::session_execute / Un::service_execute (Wave 59-3)"
        printf '%s\n' "$w59_perl_hits" | sed 's/^/    /' | cut -c1-200
        fail=1
    fi
fi

# Wave 59-4: JS async waitForJob must default to a bounded timeout (not timeout = null).
if [ -f clients/javascript/async/src/un_async.js ]; then
    w59_js_hits=$(grep -nHE 'async[[:space:]]+function[[:space:]]+waitForJob[[:space:]]*\([^)]*timeout[[:space:]]*=[[:space:]]*null' \
        clients/javascript/async/src/un_async.js 2>/dev/null | grep -vE '^[^:]+:[0-9]+:[[:space:]]*(//|\*)' || true)
    if [ -n "$w59_js_hits" ]; then
        echo "FAIL: JS async waitForJob defaults timeout = null (unbounded polling) (Wave 59-4)"
        printf '%s\n' "$w59_js_hits" | sed 's/^/    /' | cut -c1-200
        fail=1
    fi
fi

# Wave 60-1: 51/51 primary SDKs must support service --tail.
w60_tail_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    grep -q -- '--tail' "$f" 2>/dev/null \
        || w60_tail_hits="${w60_tail_hits}${f}: missing --tail
"
done
if [ -n "$w60_tail_hits" ]; then
    echo "FAIL: primary SDK(s) missing service --tail (Wave 60-1)"
    printf '%s' "$w60_tail_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 60-2: all 8 fixed --logs SDKs must request /logs?all=true.
w60_logs_hits=""
for f in \
    clients/raku/sync/src/un.raku \
    clients/zig/sync/src/un.zig \
    clients/julia/sync/src/un.jl \
    clients/r/sync/src/un.r \
    clients/elixir/sync/src/un.ex \
    clients/erlang/sync/src/un.erl \
    clients/haskell/sync/src/un.hs \
    clients/ocaml/sync/src/un.ml; do
    [ -f "$f" ] || continue
    grep -qF '/logs?all=true' "$f" 2>/dev/null \
        || w60_logs_hits="${w60_logs_hits}${f}: missing /logs?all=true
"
done
if [ -n "$w60_logs_hits" ]; then
    echo "FAIL: --logs SDK(s) missing /logs?all=true (Wave 60-2)"
    printf '%s' "$w60_logs_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 60-3: Java sync & async must define DEFAULT_JOB_TIMEOUT_MS and must not
# call waitForJob(..., 0) (unbounded polling).
w60_java_hits=""
for jf in clients/java/sync/src/Un.java clients/java/async/src/UnsandboxAsync.java; do
    [ -f "$jf" ] || continue
    grep -E 'DEFAULT_JOB_TIMEOUT_MS[[:space:]]*=' "$jf" 2>/dev/null \
        | grep -qvE '^[[:space:]]*(//|\*)' \
        || w60_java_hits="${w60_java_hits}${jf}: missing DEFAULT_JOB_TIMEOUT_MS definition
"
    w60_jz=$(grep -nHE 'waitForJob[[:space:]]*\([^;]*,[[:space:]]*0[Ll]?[[:space:]]*\)' "$jf" 2>/dev/null \
        | grep -vE '^[^:]+:[0-9]+:[[:space:]]*(//|\*)' || true)
    [ -n "$w60_jz" ] && w60_java_hits="${w60_java_hits}${w60_jz}
"
done
if [ -n "$w60_java_hits" ]; then
    echo "FAIL: Java waitForJob must define DEFAULT_JOB_TIMEOUT_MS and never pass 0 timeout (Wave 60-3)"
    printf '%s' "$w60_java_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 60-4: PowerShell Invoke-Service must guard $idx + 1 -ge $CmdArgs.Count
# before indexing $CmdArgs[$idx + 1] for --info/--logs/--tail/--freeze/--unfreeze/--destroy.
if [ -f clients/powershell/sync/src/un.ps1 ]; then
    w60_ps_hits=$(awk '
        BEGIN { in_fn = 0; found_fn = 0; fn_depth = 0; active = ""; guarded = 0; blk_depth = 0; blk_open = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*#/) next
            if (!in_fn) {
                if (line ~ /^[[:space:]]*function[[:space:]]+Invoke-Service([[:space:]\{]|$)/) {
                    in_fn = 1; found_fn = 1; fn_depth = 0
                } else {
                    next
                }
            }
            if (in_fn && fn_depth > 0 && line ~ /^[[:space:]]*function[[:space:]]+/) {
                in_fn = 0; active = ""; next
            }
            if (line ~ /\$CmdArgs[[:space:]]*-contains[[:space:]]*["'\'']--(info|logs|tail|freeze|unfreeze|destroy)["'\'']/) {
                active = line; guarded = 0; blk_depth = 0; blk_open = 0
            }
            if (active != "") {
                if (line ~ /\(?\$idx[[:space:]]*\+[[:space:]]*1\)?[[:space:]]*-ge[[:space:]]*\$CmdArgs\.Count/) {
                    guarded = 1
                }
                if (!guarded && line ~ /\$CmdArgs\[\$idx[[:space:]]*\+[[:space:]]*1\]/) {
                    print FILENAME ":" NR ": unguarded $CmdArgs[$idx + 1]: " line
                    active = ""
                }
                if (active != "") {
                    tmp = line
                    bo = gsub(/\{/, "{", tmp)
                    bc = gsub(/\}/, "}", tmp)
                    blk_depth += bo - bc
                    if (bo > 0) blk_open = 1
                    if ((blk_open && blk_depth <= 0) || line ~ /^[[:space:]]*return([[:space:]]|$)/) {
                        active = ""
                    }
                }
            }
            tmp2 = line
            fo = gsub(/\{/, "{", tmp2)
            fc = gsub(/\}/, "}", tmp2)
            fn_depth += fo - fc
            if (fo > 0 && fn_depth <= 0) { in_fn = 0; active = "" }
            else if (fc > 0 && fn_depth <= 0) { in_fn = 0; active = "" }
        }
        END {
            if (!found_fn) print FILENAME ": missing function Invoke-Service"
        }
    ' clients/powershell/sync/src/un.ps1 2>/dev/null)
    if [ -n "$w60_ps_hits" ]; then
        echo "FAIL: PowerShell Invoke-Service has unguarded \$CmdArgs[\$idx + 1] (Wave 60-4)"
        printf '%s\n' "$w60_ps_hits" | sed 's/^/    /' | cut -c1-200
        fail=1
    fi
fi

# Wave 60-5: Perl sub session_execute must poll job_id / wait_job and
# cmd_session --execute must check exit_code.
if [ -f clients/perl/sync/src/un.pl ]; then
    w60_perl_hits=$(awk '
        BEGIN {
            in_se = 0; found_se = 0; se_depth = 0; se_job = 0; se_wait = 0
            in_cs = 0; found_cs = 0; cs_depth = 0
            in_ex = 0; found_ex = 0; ex_depth = 0; ex_code = 0
        }
        {
            line = $0
            if (line ~ /^[[:space:]]*#/) next
            if (!in_se && line ~ /^[[:space:]]*sub[[:space:]]+session_execute[[:space:]]*\{/) {
                in_se = 1; found_se = 1; se_depth = 0
            }
            if (in_se) {
                if (line ~ /job_id/) se_job = 1
                if (line ~ /wait_job[[:space:]]*\(/) se_wait = 1
                tmp = line
                se_depth += gsub(/\{/, "{", tmp) - gsub(/\}/, "}", tmp)
                if (se_depth <= 0) in_se = 0
            }
            if (!in_cs && line ~ /^[[:space:]]*sub[[:space:]]+cmd_session[[:space:]]*\{/) {
                in_cs = 1; found_cs = 1; cs_depth = 0
            }
            if (in_cs) {
                if (!in_ex && line ~ /if[[:space:]]*\([[:space:]]*\$options->\{execute\}[[:space:]]*\)[[:space:]]*\{/) {
                    in_ex = 1; found_ex = 1; ex_depth = 0
                }
                if (in_ex) {
                    if (line ~ /exit_code/) ex_code = 1
                    tmp_ex = line
                    ex_depth += gsub(/\{/, "{", tmp_ex) - gsub(/\}/, "}", tmp_ex)
                    if (ex_depth <= 0) in_ex = 0
                }
                tmp_cs = line
                cs_depth += gsub(/\{/, "{", tmp_cs) - gsub(/\}/, "}", tmp_cs)
                if (cs_depth <= 0) { in_cs = 0; in_ex = 0 }
            }
        }
        END {
            if (!found_se) print FILENAME ": missing sub session_execute"
            else {
                if (!se_job) print FILENAME ": sub session_execute does not check job_id"
                if (!se_wait) print FILENAME ": sub session_execute does not call wait_job()"
            }
            if (!found_cs || !found_ex) print FILENAME ": missing cmd_session --execute block"
            else if (!ex_code) print FILENAME ": cmd_session --execute does not check exit_code"
        }
    ' clients/perl/sync/src/un.pl 2>/dev/null)
    if [ -n "$w60_perl_hits" ]; then
        echo "FAIL: Perl session_execute job polling or cmd_session exit_code check missing (Wave 60-5)"
        printf '%s\n' "$w60_perl_hits" | sed 's/^/    /' | cut -c1-200
        fail=1
    fi
fi

# Wave 61-1: 51/51 primary SDKs must support snapshot --restore.
w61_restore_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    grep -q -- '--restore' "$f" 2>/dev/null \
        || w61_restore_hits="${w61_restore_hits}${f}: missing --restore
"
done
if [ -n "$w61_restore_hits" ]; then
    echo "FAIL: primary SDK(s) missing snapshot --restore (Wave 61-1)"
    printf '%s' "$w61_restore_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 61-2: 51/51 primary SDKs must support service --dump-file.
w61_dump_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    grep -q -- '--dump-file' "$f" 2>/dev/null \
        || w61_dump_hits="${w61_dump_hits}${f}: missing --dump-file
"
done
if [ -n "$w61_dump_hits" ]; then
    echo "FAIL: primary SDK(s) missing service --dump-file (Wave 61-2)"
    printf '%s' "$w61_dump_hits" | sed 's/^/    /'
    fail=1
fi

# Wave 61-3: bounded wait_for_job / waitJob defaults in Python sync+async and Kotlin.
w61_bound_hits=""
for pyf in clients/python/sync/src/un.py clients/python/async/src/un_async.py; do
    [ -f "$pyf" ] || continue
    grep -E '^[[:space:]]*DEFAULT_JOB_TIMEOUT[[:space:]]*=' "$pyf" 2>/dev/null \
        | grep -qvE '^[[:space:]]*#' \
        || w61_bound_hits="${w61_bound_hits}${pyf}: missing DEFAULT_JOB_TIMEOUT definition
"
    w61_py_res=$(awk '
        BEGIN { in_fn = 0; found = 0; has_def = 0; has_norm = 0 }
        {
            line = $0
            if (in_fn && (line ~ /^(async[[:space:]]+)?def[[:space:]]+/ || line ~ /^class[[:space:]]+/)) {
                in_fn = 0
            }
            if (!in_fn && line ~ /^(async[[:space:]]+)?def[[:space:]]+wait_for_job[[:space:]]*\(/) {
                in_fn = 1; found = 1
            }
            if (in_fn) {
                if (line ~ /^[[:space:]]*#/) next
                if (line ~ /DEFAULT_JOB_TIMEOUT/) has_def = 1
                if (line ~ /timeout[[:space:]]+is[[:space:]]+None/ || line ~ /timeout[[:space:]]*<=[[:space:]]*0/) has_norm = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing wait_for_job definition"
            else {
                if (!has_def) print FILENAME ": wait_for_job does not reference DEFAULT_JOB_TIMEOUT"
                if (!has_norm) print FILENAME ": wait_for_job does not normalize timeout is None / <= 0"
            }
        }
    ' "$pyf" 2>/dev/null)
    [ -n "$w61_py_res" ] && w61_bound_hits="${w61_bound_hits}${w61_py_res}
"
done
if [ -f clients/kotlin/sync/src/un.kt ]; then
    grep -E 'DEFAULT_JOB_TIMEOUT_MS[[:space:]]*=' clients/kotlin/sync/src/un.kt 2>/dev/null \
        | grep -qvE '^[[:space:]]*(//|\*)' \
        || w61_bound_hits="${w61_bound_hits}clients/kotlin/sync/src/un.kt: missing DEFAULT_JOB_TIMEOUT_MS definition
"
    w61_kt_res=$(awk '
        BEGIN { in_fn = 0; found = 0; depth = 0; opened = 0; has_def = 0; bad_zero = 0; bad_guard = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*(\/\/|\*|\/\*)/) next
            if (!in_fn && line ~ /^[[:space:]]*fun[[:space:]]+waitJob[[:space:]]*\(/) {
                in_fn = 1; found = 1; depth = 0; opened = 0
            }
            if (in_fn) {
                if (line ~ /DEFAULT_JOB_TIMEOUT_MS/) has_def = 1
                if (line ~ /timeoutMs[[:space:]]*:[[:space:]]*Long[[:space:]]*=[[:space:]]*0([^0-9_]|$)/) bad_zero = 1
                if (line ~ /if[[:space:]]*\([[:space:]]*timeoutMs[[:space:]]*>[[:space:]]*0[[:space:]]*&&/) bad_guard = 1
                tmp = line
                o = gsub(/\{/, "{", tmp)
                c = gsub(/\}/, "}", tmp)
                depth += o - c
                if (o > 0) opened = 1
                if (opened && depth <= 0) in_fn = 0
            }
        }
        END {
            if (!found) print FILENAME ": missing fun waitJob"
            else {
                if (!has_def) print FILENAME ": waitJob does not use DEFAULT_JOB_TIMEOUT_MS"
                if (bad_zero) print FILENAME ": waitJob defaults timeoutMs: Long = 0 (unbounded)"
                if (bad_guard) print FILENAME ": waitJob has unguarded if (timeoutMs > 0 && ...)"
            }
        }
    ' clients/kotlin/sync/src/un.kt 2>/dev/null)
    [ -n "$w61_kt_res" ] && w61_bound_hits="${w61_bound_hits}${w61_kt_res}
"
fi
if [ -n "$w61_bound_hits" ]; then
    echo "FAIL: unbounded wait_for_job / waitJob polling defaults (Wave 61-3)"
    printf '%s' "$w61_bound_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 61-4: 202 job_id polling on POST /sessions/:id/execute across 15 flagship SDKs +
# Kotlin/Dart/Nim, Python execute_in_service wait_for_job, and Dart/Nim session exit_code checks.
w61_exec_hits=""
for f in \
    clients/python/sync/src/un.py \
    clients/python/async/src/un_async.py \
    clients/javascript/sync/src/un.js \
    clients/javascript/async/src/un_async.js \
    clients/ruby/sync/src/un.rb \
    clients/ruby/async/src/un_async.rb \
    clients/php/sync/src/un.php \
    clients/php/async/src/UnsandboxAsync.php \
    clients/go/sync/src/un.go \
    clients/go/async/src/un_async.go \
    clients/rust/sync/src/lib.rs \
    clients/rust/async/src/lib.rs \
    clients/java/sync/src/Un.java \
    clients/java/async/src/UnsandboxAsync.java \
    clients/swift/sync/src/un.swift \
    clients/kotlin/sync/src/un.kt \
    clients/dart/sync/src/un.dart \
    clients/nim/sync/src/un.nim; do
    [ -f "$f" ] || continue
    res=$(awk '
        { L[NR] = $0 }
        END {
            found = 0
            for (i = 1; i <= NR; i++) {
                line = L[i]
                if (line ~ /^[[:space:]]*(#|\/\/|\*|\/\*)/) continue
                if (line !~ /\/sessions\/.*\/execute/) continue
                found = 1
                ok = 0
                for (j = i; j >= 1 && j >= i - 3; j--) {
                    if (j < i && L[j] ~ /^((async[[:space:]]+)?(def|function)[[:space:]]+|(pub[[:space:]]+)?(async[[:space:]]+)?fn[[:space:]]+|func[[:space:]]+|fun[[:space:]]+|proc[[:space:]]+|Future<|[[:space:]]*(public|private|protected)[[:space:]]+|[[:space:]]*def[[:space:]]+)/) break
                    if (L[j] ~ /(wait_for_job|waitForJob|WaitForJob|wait_for_job_sync|awaitServiceExecJob|resolveServiceExec|job_id)/) { ok = 1; break }
                }
                if (!ok) {
                    for (j = i + 1; j <= NR && j <= i + 30; j++) {
                        if (L[j] ~ /^((async[[:space:]]+)?(def|function)[[:space:]]+|(pub[[:space:]]+)?(async[[:space:]]+)?fn[[:space:]]+|func[[:space:]]+|fun[[:space:]]+|proc[[:space:]]+|Future<|class[[:space:]]+|[[:space:]]*(public|private|protected)[[:space:]]+|[[:space:]]*def[[:space:]]+)/) break
                        if (L[j] ~ /^[[:space:]]*(#|\/\/|\*|\/\*)/) continue
                        if (L[j] ~ /(wait_for_job|waitForJob|WaitForJob|wait_for_job_sync|awaitServiceExecJob|resolveServiceExec|job_id)/) { ok = 1; break }
                    }
                }
                if (!ok) print FILENAME ":" i ": /sessions/.../execute lacks job_id/wait polling"
            }
            if (!found) print FILENAME ": missing /sessions/.../execute call"
        }
    ' "$f" 2>/dev/null)
    [ -n "$res" ] && w61_exec_hits="${w61_exec_hits}${res}
"
done
for pyf in clients/python/sync/src/un.py clients/python/async/src/un_async.py; do
    [ -f "$pyf" ] || continue
    res=$(awk '
        BEGIN { in_fn = 0; found = 0; has_wait = 0 }
        {
            line = $0
            if (in_fn && (line ~ /^(async[[:space:]]+)?def[[:space:]]+/ || line ~ /^class[[:space:]]+/)) in_fn = 0
            if (!in_fn && line ~ /^(async[[:space:]]+)?def[[:space:]]+execute_in_service[[:space:]]*\(/) {
                in_fn = 1; found = 1
            }
            if (in_fn) {
                if (line ~ /^[[:space:]]*#/) next
                if (line ~ /wait_for_job[[:space:]]*\(/) has_wait = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing execute_in_service"
            else if (!has_wait) print FILENAME ": execute_in_service does not call wait_for_job()"
        }
    ' "$pyf" 2>/dev/null)
    [ -n "$res" ] && w61_exec_hits="${w61_exec_hits}${res}
"
done
if [ -f clients/dart/sync/src/un.dart ]; then
    res=$(awk '
        BEGIN { in_fn = 0; found = 0; depth = 0; opened = 0; has_exit = 0; has_fail = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*(\/\/|\*|\/\*)/) next
            if (!in_fn && line ~ /^[[:space:]]*Future<void>[[:space:]]+sessionExecuteCmd[[:space:]]*\(/) {
                in_fn = 1; found = 1; depth = 0; opened = 0
            }
            if (in_fn) {
                if (line ~ /exit_code/) has_exit = 1
                if (line ~ /failed/ && line ~ /timeout/ && line ~ /cancelled/) has_fail = 1
                tmp = line
                o = gsub(/\{/, "{", tmp)
                c = gsub(/\}/, "}", tmp)
                depth += o - c
                if (o > 0) opened = 1
                if (opened && depth <= 0) in_fn = 0
            }
        }
        END {
            if (!found) print FILENAME ": missing sessionExecuteCmd"
            else {
                if (!has_exit) print FILENAME ": sessionExecuteCmd does not check exit_code"
                if (!has_fail) print FILENAME ": sessionExecuteCmd does not check failed/timeout/cancelled status"
            }
        }
    ' clients/dart/sync/src/un.dart 2>/dev/null)
    [ -n "$res" ] && w61_exec_hits="${w61_exec_hits}${res}
"
fi
if [ -f clients/nim/sync/src/un.nim ]; then
    res=$(awk '
        BEGIN { in_cs = 0; found_cs = 0; in_ex = 0; found_ex = 0; has_exit = 0; has_fail = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*#/) next
            if (in_cs && line ~ /^proc[[:space:]]+/) { in_cs = 0; in_ex = 0 }
            if (!in_cs && line ~ /^proc[[:space:]]+cmdSession[[:space:]]*\(/) {
                in_cs = 1; found_cs = 1
            }
            if (in_cs) {
                if (!in_ex && line ~ /^[[:space:]]*if[[:space:]]+execute[[:space:]]*!=[[:space:]]*""[[:space:]]*:/) {
                    in_ex = 1; found_ex = 1
                }
                if (in_ex) {
                    if (line ~ /jobExitCode/) has_exit = 1
                    if (line ~ /jobFailedStatus/) has_fail = 1
                    if (line ~ /^[[:space:]]*return([[:space:]]|$)/) in_ex = 0
                }
            }
        }
        END {
            if (!found_cs || !found_ex) print FILENAME ": missing cmdSession execute block"
            else {
                if (!has_exit) print FILENAME ": cmdSession execute does not check jobExitCode"
                if (!has_fail) print FILENAME ": cmdSession execute does not check jobFailedStatus"
            }
        }
    ' clients/nim/sync/src/un.nim 2>/dev/null)
    [ -n "$res" ] && w61_exec_hits="${w61_exec_hits}${res}
"
fi
if [ -n "$w61_exec_hits" ]; then
    echo "FAIL: session/service execute job_id polling or exit_code check missing (Wave 61-4)"
    printf '%s' "$w61_exec_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 61-5: PowerShell must have zero unguarded $CmdArgs[$idx + 1] or $CmdArgs[$idx + 2].
if [ -f clients/powershell/sync/src/un.ps1 ]; then
    w61_ps_hits=$(awk '
        { L[NR] = $0 }
        END {
            for (i = 1; i <= NR; i++) {
                line = L[i]
                if (line ~ /^[[:space:]]*#/) continue
                if (line ~ /\$CmdArgs\[\$idx[[:space:]]*\+[[:space:]]*1\]/) {
                    ok = 0
                    start = (i > 10 ? i - 10 : 1)
                    for (j = start; j <= i; j++) {
                        if (L[j] ~ /(-ge[[:space:]]*\$CmdArgs\.(Count|Length)|-lt[[:space:]]*\$CmdArgs\.Count)/) { ok = 1; break }
                    }
                    if (!ok) print FILENAME ":" i ": unguarded $CmdArgs[$idx + 1]: " line
                }
                if (line ~ /\$CmdArgs\[\$idx[[:space:]]*\+[[:space:]]*2\]/) {
                    ok = 0
                    start = (i > 10 ? i - 10 : 1)
                    for (j = start; j <= i; j++) {
                        if (L[j] ~ /(\(\$idx[[:space:]]*\+[[:space:]]*2\)|\$idx[[:space:]]*\+[[:space:]]*2)[[:space:]]*-ge[[:space:]]*\$CmdArgs\.(Count|Length)/) { ok = 1; break }
                    }
                    if (!ok) print FILENAME ":" i ": unguarded $CmdArgs[$idx + 2]: " line
                }
            }
        }
    ' clients/powershell/sync/src/un.ps1 2>/dev/null)
    if [ -n "$w61_ps_hits" ]; then
        echo "FAIL: PowerShell has unguarded \$CmdArgs[\$idx + 1|2] (Wave 61-5)"
        printf '%s\n' "$w61_ps_hits" | sed 's/^/    /' | cut -c1-200
        fail=1
    fi
fi

# Wave 62-1: 51/51 primary SDKs must support POST /sessions/:id/execute with
# bounded 202 job_id polling and must never send a legacy {"command":...} body.
w62_exec_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w62_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        { L[NR] = $0 }
        END {
            found = 0
            for (i = 1; i <= NR; i++) {
                line = L[i]
                if (is_comment(line)) continue
                if (line !~ /\/sessions\/.*\/execute/) continue
                found = 1
                ok = 0
                lo = (i > 5 ? i - 5 : 1)
                hi = (i + 60 <= NR ? i + 60 : NR)
                for (j = lo; j <= hi; j++) {
                    if (is_comment(L[j])) continue
                    if (L[j] ~ /(wait_for_job|waitForJob|WaitForJob|wait_for_job_sync|wait_job|wait-for-job|waitJob|wait\(|poll_job_status|pollServiceJob|pollServiceJobRaw|cliPollServiceJob|service_exec_result|service_execute_result|resolve_service_exec_job|resolve_service_execute|resolve_service_exec|resolveServiceExec|Resolve-ServiceExecResult|un_exec_resolve|AwaitServiceExecJob|AwaitServiceExecJobAsync|awaitServiceExecJob|await_service_exec_job|waitServiceExecuteJob|job_id)/) {
                        ok = 1
                        break
                    }
                }
                if (!ok) print FILENAME ":" i ": /sessions/.../execute lacks job_id/wait polling"
                blo = (i > 5 ? i - 5 : 1)
                bhi = (i + 5 <= NR ? i + 5 : NR)
                ctx = ""
                for (j = blo; j <= bhi; j++) {
                    if (is_comment(L[j])) continue
                    ctx = ctx "\n" L[j]
                }
                if (ctx ~ /(\{[[:space:]]*\\?"command\\?"[[:space:]]*:|\{[[:space:]]*command[[:space:]]*:|\["command"\][[:space:]]*=|@\{[[:space:]]*command[[:space:]]*=|\[\("command",)/ && !(ctx ~ /language/ && ctx ~ /code/)) {
                    print FILENAME ":" i ": /sessions/.../execute builds legacy {\"command\":...} body without language+code"
                }
            }
            if (!found) print FILENAME ": missing /sessions/.../execute call"
        }
    ' "$f" 2>/dev/null)
    [ -n "$w62_res" ] && w62_exec_hits="${w62_exec_hits}${w62_res}
"
done
if [ -n "$w62_exec_hits" ]; then
    echo "FAIL: primary SDK missing /sessions/:id/execute, job_id polling, or uses legacy command body (Wave 62-1)"
    printf '%s' "$w62_exec_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 62-2: Zig, Erlang, OCaml, C#, .NET sync, and .NET async must check
# failed/timeout/cancelled status and never hardcode Success = true.
w62_status_hits=""
if [ -f clients/zig/sync/src/un.zig ]; then
    w62_zig=$(awk '
        BEGIN { in_blk = 0; found = 0; depth = 0; opened = 0; has_f = 0; has_t = 0; has_c = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*\/\//) next
            if (!in_blk && line ~ /else[[:space:]]+if[[:space:]]*\([[:space:]]*execute_id[[:space:]]*\)/) {
                in_blk = 1; found = 1; depth = 0; opened = 0
                sub(/^.*else[[:space:]]+if[[:space:]]*\([[:space:]]*execute_id[[:space:]]*\)/, "", line)
            }
            if (in_blk) {
                if (line ~ /"failed"/) has_f = 1
                if (line ~ /"timeout"/) has_t = 1
                if (line ~ /"cancelled"/) has_c = 1
                tmp = line
                o = gsub(/\{/, "{", tmp)
                c = gsub(/\}/, "}", tmp)
                depth += o - c
                if (o > 0) opened = 1
                if (opened && depth <= 0) in_blk = 0
            }
        }
        END {
            if (!found) print FILENAME ": missing service --execute block"
            else if (!has_f || !has_t || !has_c) print FILENAME ": service --execute block missing failed/timeout/cancelled status check"
        }
    ' clients/zig/sync/src/un.zig 2>/dev/null)
    [ -n "$w62_zig" ] && w62_status_hits="${w62_status_hits}${w62_zig}
"
fi
if [ -f clients/erlang/sync/src/un.erl ]; then
    w62_erl=$(awk '
        BEGIN { in_fn = 0; found = 0; has_f = 0; has_t = 0; has_c = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*%/) next
            if (in_fn && line ~ /^[a-z][a-zA-Z0-9_]*\(/) in_fn = 0
            if (!in_fn && line ~ /^parse_result\(/) { in_fn = 1; found = 1 }
            if (in_fn) {
                if (line ~ /"failed"/) has_f = 1
                if (line ~ /"timeout"/) has_t = 1
                if (line ~ /"cancelled"/) has_c = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing parse_result/1"
            else if (!has_f || !has_t || !has_c) print FILENAME ": parse_result/1 missing failed/timeout/cancelled status check"
        }
    ' clients/erlang/sync/src/un.erl 2>/dev/null)
    [ -n "$w62_erl" ] && w62_status_hits="${w62_status_hits}${w62_erl}
"
fi
if [ -f clients/ocaml/sync/src/un.ml ]; then
    w62_ml=$(awk '
        BEGIN {
            fn = ""
            found_w = 0; wf = 0; wt = 0; wc = 0
            found_s = 0; sf = 0; st = 0; sc = 0
        }
        {
            line = $0
            if (line ~ /^[[:space:]]*\(\*/) next
            if (line ~ /^let[[:space:]]+wait([[:space:]]|$)/) { fn = "wait"; found_w = 1 }
            else if (line ~ /^let[[:space:]]+service_execute_result([[:space:]]|$)/) { fn = "ser"; found_s = 1 }
            else if (line ~ /^let[[:space:]]+/ || line ~ /^type[[:space:]]+/) { fn = "" }
            if (fn == "wait") {
                if (line ~ /"failed"/) wf = 1
                if (line ~ /"timeout"/) wt = 1
                if (line ~ /"cancelled"/) wc = 1
            } else if (fn == "ser") {
                if (line ~ /"failed"/) sf = 1
                if (line ~ /"timeout"/) st = 1
                if (line ~ /"cancelled"/) sc = 1
            }
        }
        END {
            if (!found_w) print FILENAME ": missing wait"
            else if (!wf || !wt || !wc) print FILENAME ": wait missing failed/timeout/cancelled check"
            if (!found_s) print FILENAME ": missing service_execute_result"
            else if (!sf || !st || !sc) print FILENAME ": service_execute_result missing failed/timeout/cancelled check"
        }
    ' clients/ocaml/sync/src/un.ml 2>/dev/null)
    [ -n "$w62_ml" ] && w62_status_hits="${w62_status_hits}${w62_ml}
"
fi
for csf in clients/csharp/sync/src/Un.cs clients/dotnet/sync/src/Un.cs clients/dotnet/async/src/Un.cs; do
    [ -f "$csf" ] || continue
    w62_cs=$(awk '
        BEGIN { in_m = 0; mname = ""; depth = 0; opened = 0; count = 0; bad_s = 0; has_f = 0; has_t = 0; has_c = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*(\/\/|\*|\/\*)/) next
            if (!in_m && line ~ /public[[:space:]]+static[[:space:]]+(async[[:space:]]+Task<)?ExecuteResult\??>?[[:space:]]+(SessionExecute|ServiceExecute)[A-Za-z0-9_]*[[:space:]]*\(/) {
                in_m = 1; count++; depth = 0; opened = 0; bad_s = 0; has_f = 0; has_t = 0; has_c = 0
                mname = line
                sub(/^.*ExecuteResult\??>?[[:space:]]+/, "", mname)
                sub(/\(.*/, "", mname)
            }
            if (in_m) {
                if (line ~ /Success[[:space:]]*=[[:space:]]*true([^A-Za-z0-9_]|$)/) bad_s = 1
                if (line ~ /"failed"/) has_f = 1
                if (line ~ /"timeout"/) has_t = 1
                if (line ~ /"cancelled"/) has_c = 1
                tmp = line
                o = gsub(/\{/, "{", tmp)
                c = gsub(/\}/, "}", tmp)
                depth += o - c
                if (o > 0) opened = 1
                if (opened && depth <= 0) {
                    if (bad_s) print FILENAME ": " mname " hardcodes Success = true"
                    if (!has_f || !has_t || !has_c) print FILENAME ": " mname " missing failed/timeout/cancelled check"
                    in_m = 0
                }
            }
        }
        END {
            if (count < 2) print FILENAME ": expected both SessionExecute* and ServiceExecute* methods (found " count ")"
        }
    ' "$csf" 2>/dev/null)
    [ -n "$w62_cs" ] && w62_status_hits="${w62_status_hits}${w62_cs}
"
done
if [ -n "$w62_status_hits" ]; then
    echo "FAIL: Zig/Erlang/OCaml/C#/.NET failed/timeout/cancelled or Success=true regression (Wave 62-2)"
    printf '%s' "$w62_status_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 62-3: Clojure, Common Lisp, and Scheme session-execute must poll wait-for-job
# and properly emit stderr / exit_code / failed-status (or call print-exec-result).
w62_lisp_hits=""
if [ -f clients/clojure/sync/src/un.clj ]; then
    w62_clj=$(awk '
        BEGIN { in_fn = 0; found = 0; has_w = 0; has_err = 0; has_ec = 0; has_f = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*;/) next
            if (in_fn && line ~ /^\(/) in_fn = 0
            if (!in_fn && line ~ /^\(defn[[:space:]]+session-execute([[:space:]\[]|$)/) { in_fn = 1; found = 1 }
            if (in_fn) {
                if (line ~ /wait-for-job/) has_w = 1
                if (line ~ /"stderr"/) has_err = 1
                if (line ~ /exit_code|job-exit-code/) has_ec = 1
                if (line ~ /"failed"/) has_f = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing (defn session-execute ...)"
            else {
                if (!has_w) print FILENAME ": session-execute missing wait-for-job"
                if (!has_err) print FILENAME ": session-execute missing stderr handling"
                if (!has_ec) print FILENAME ": session-execute missing exit_code handling"
                if (!has_f) print FILENAME ": session-execute missing failed status handling"
            }
        }
    ' clients/clojure/sync/src/un.clj 2>/dev/null)
    [ -n "$w62_clj" ] && w62_lisp_hits="${w62_lisp_hits}${w62_clj}
"
fi
if [ -f clients/lisp/sync/src/un.lisp ]; then
    w62_cl=$(awk '
        BEGIN { in_fn = 0; found = 0; has_w = 0; has_p = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*;/) next
            if (in_fn && line ~ /^\(/) in_fn = 0
            if (!in_fn && line ~ /^\(defun[[:space:]]+session-execute([[:space:]]|$)/) { in_fn = 1; found = 1 }
            if (in_fn) {
                if (line ~ /wait-for-job/) has_w = 1
                if (line ~ /print-exec-result/) has_p = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing (defun session-execute ...)"
            else {
                if (!has_w) print FILENAME ": session-execute missing wait-for-job"
                if (!has_p) print FILENAME ": session-execute missing print-exec-result"
            }
        }
    ' clients/lisp/sync/src/un.lisp 2>/dev/null)
    [ -n "$w62_cl" ] && w62_lisp_hits="${w62_lisp_hits}${w62_cl}
"
fi
if [ -f clients/scheme/sync/src/un.scm ]; then
    w62_scm=$(awk '
        BEGIN { in_fn = 0; found = 0; has_w = 0; has_p = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*;/) next
            if (in_fn && line ~ /^\(/) in_fn = 0
            if (!in_fn && line ~ /^\(define[[:space:]]+\(session-execute([[:space:]]|$)/) { in_fn = 1; found = 1 }
            if (in_fn) {
                if (line ~ /wait-for-job/) has_w = 1
                if (line ~ /print-exec-result/) has_p = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing (define (session-execute ...))"
            else {
                if (!has_w) print FILENAME ": session-execute missing wait-for-job"
                if (!has_p) print FILENAME ": session-execute missing print-exec-result"
            }
        }
    ' clients/scheme/sync/src/un.scm 2>/dev/null)
    [ -n "$w62_scm" ] && w62_lisp_hits="${w62_lisp_hits}${w62_scm}
"
fi
if [ -n "$w62_lisp_hits" ]; then
    echo "FAIL: Clojure/Lisp/Scheme session-execute polling or output/exit regression (Wave 62-3)"
    printf '%s' "$w62_lisp_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 63-1: all 51 primary SDKs must support POST /execute/async and DELETE /jobs/:id.
w63_async_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w63_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        { L[NR] = $0 }
        END {
            has_async = 0
            has_del_job = 0
            for (i = 1; i <= NR; i++) {
                if (is_comment(L[i])) continue
                if (L[i] ~ /\/execute\/async/) has_async = 1
                if (L[i] ~ /\/jobs\//) {
                    lo = (i > 8 ? i - 8 : 1)
                    hi = (i + 25 <= NR ? i + 25 : NR)
                    for (j = lo; j <= hi; j++) {
                        if (is_comment(L[j])) continue
                        if (L[j] ~ /(DELETE|api_delete|curlDelete|curl-delete|HttpMethod\.Delete|Method::DELETE|DeleteAsync|delete_request|deleteRequest|-X[[:space:]]+DELETE|CUSTOMREQUEST.*DELETE)/) {
                            has_del_job = 1
                            break
                        }
                    }
                }
            }
            miss = ""
            if (!has_async) miss = "/execute/async"
            if (!has_del_job) miss = (miss != "" ? miss ", " : "") "DELETE /jobs/:id"
            if (miss != "") print FILENAME ": missing " miss
        }
    ' "$f" 2>/dev/null)
    [ -n "$w63_res" ] && w63_async_hits="${w63_async_hits}${w63_res}
"
done
if [ -n "$w63_async_hits" ]; then
    echo "FAIL: primary SDK missing POST /execute/async or DELETE /jobs/:id (Wave 63-1)"
    printf '%s' "$w63_async_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 63-2: all 51 primary SDKs must support session --tmux / --screen + "multiplexer"
# and must not write dead "tmux" / "screen" wire keys into request bodies.
w63_mux_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w63_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        {
            if (is_comment($0)) next
            if ($0 ~ /--tmux/) has_tmux = 1
            if ($0 ~ /--screen/) has_screen = 1
            if ($0 ~ /multiplexer/) has_mux = 1
        }
        END {
            miss = ""
            if (!has_tmux) miss = "--tmux"
            if (!has_screen) miss = (miss != "" ? miss ", " : "") "--screen"
            if (!has_mux) miss = (miss != "" ? miss ", " : "") "multiplexer"
            if (miss != "") print FILENAME ": missing " miss
        }
    ' "$f" 2>/dev/null)
    [ -n "$w63_res" ] && w63_mux_hits="${w63_mux_hits}${w63_res}
"
done
w63_dead_mux=$(grep -nHE '(body|payload|data|json)\[["'"'"']?(tmux|screen)["'"'"']?\][[:space:]]*=' \
    $w35_sdk_files 2>/dev/null | grep -vE -- "$COMMENT_LINE_PAT" || true)
[ -n "$w63_dead_mux" ] && w63_mux_hits="${w63_mux_hits}${w63_dead_mux}
"
if [ -n "$w63_mux_hits" ]; then
    echo "FAIL: primary SDK missing --tmux/--screen/multiplexer or writing dead tmux/screen wire key (Wave 63-2)"
    printf '%s' "$w63_mux_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 63-3: Elixir cli_poll_job, Erlang poll_execute_job, and Fortran client_wait
# regression guards (validate job_id path interpolation; check terminal status/exit_code).
w63_bug_hits=""
if [ -f clients/elixir/sync/src/un.ex ]; then
    w63_ex=$(awk '
        BEGIN { in_fn = 0; found = 0; has_raw = 0; has_val = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*#/) next
            if (line ~ /^[[:space:]]*defp?[[:space:]]+cli_poll_job\(/) { in_fn = 1; found = 1 }
            else if (in_fn && line ~ /^[[:space:]]*defp?[[:space:]]+/) { in_fn = 0 }
            if (in_fn) {
                if (line ~ /"\/jobs\/#\{job_id\}"/) has_raw = 1
                if (line ~ /validate_resource_id!/) has_val = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing cli_poll_job"
            else if (has_raw && !has_val) print FILENAME ": cli_poll_job interpolates raw \"/jobs/#{job_id}\" without validate_resource_id!"
        }
    ' clients/elixir/sync/src/un.ex 2>/dev/null)
    [ -n "$w63_ex" ] && w63_bug_hits="${w63_bug_hits}${w63_ex}
"
fi
if [ -f clients/erlang/sync/src/un.erl ]; then
    w63_erl=$(awk '
        BEGIN { in_fn = 0; found = 0; has_raw = 0; has_rid = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*%/) next
            if (line ~ /^poll_execute_job\(/) { in_fn = 1; found = 1 }
            else if (in_fn && line ~ /^[a-z][a-zA-Z0-9_]*\(/) { in_fn = 0 }
            if (in_fn) {
                if (line ~ /"\/jobs\/"[[:space:]]*\+\+[[:space:]]*JobId/) has_raw = 1
                if (line ~ /rid\(/) has_rid = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing poll_execute_job"
            else if (has_raw && !has_rid) print FILENAME ": poll_execute_job uses raw \"/jobs/\" ++ JobId without rid()"
        }
    ' clients/erlang/sync/src/un.erl 2>/dev/null)
    [ -n "$w63_erl" ] && w63_bug_hits="${w63_bug_hits}${w63_erl}
"
fi
if [ -f clients/fortran/sync/src/un.f90 ]; then
    w63_f90=$(awk '
        BEGIN { in_fn = 0; in_case = 0; found = 0; has_ec = 0; has_st = 0; bad_exit = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*!/) next
            if (!in_fn && line ~ /subroutine[[:space:]]+client_wait\(/) { in_fn = 1; found = 1 }
            else if (in_fn && line ~ /end[[:space:]]+subroutine[[:space:]]+client_wait/) { in_fn = 0; in_case = 0 }
            if (in_fn) {
                if (line ~ /completed\|failed\|timeout\|cancelled\)/) { in_case = 1; has_ec = 0; has_st = 0 }
                if (in_case) {
                    if (line ~ /exit_code/) has_ec = 1
                    if (line ~ /\$STATUS/) has_st = 1
                    if (line ~ /exit[[:space:]]+0;;/) {
                        if (!has_ec || !has_st) bad_exit = 1
                        in_case = 0
                    } else if (line ~ /esac;/) {
                        in_case = 0
                    }
                }
            }
        }
        END {
            if (!found) print FILENAME ": missing subroutine client_wait"
            else if (bad_exit) print FILENAME ": client_wait unconditionally runs exit 0;; on completed|failed|timeout|cancelled without checking status/exit_code"
        }
    ' clients/fortran/sync/src/un.f90 2>/dev/null)
    [ -n "$w63_f90" ] && w63_bug_hits="${w63_bug_hits}${w63_f90}
"
fi
if [ -n "$w63_bug_hits" ]; then
    echo "FAIL: Elixir/Erlang job_id validation or Fortran client_wait exit_code regression (Wave 63-3)"
    printf '%s' "$w63_bug_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 64-1: all 51 primary SDKs must support -F / --file-path (preserve relative path)
# and --file (long alias for -f) in non-comment code.
w64_file_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w64_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        {
            if (is_comment($0)) next
            if ($0 ~ /(^|[^A-Za-z0-9_-])-F([^A-Za-z0-9_-]|$)/) has_F = 1
            if ($0 ~ /--file-path([^A-Za-z0-9_-]|$)/) has_fp = 1
            if ($0 ~ /--file([^A-Za-z0-9_-]|$)/) has_file = 1
        }
        END {
            miss = ""
            if (!has_F) miss = "-F"
            if (!has_fp) miss = (miss != "" ? miss ", " : "") "--file-path"
            if (!has_file) miss = (miss != "" ? miss ", " : "") "--file"
            if (miss != "") print FILENAME ": missing " miss
        }
    ' "$f" 2>/dev/null)
    [ -n "$w64_res" ] && w64_file_hits="${w64_file_hits}${w64_res}
"
done
if [ -n "$w64_file_hits" ]; then
    echo "FAIL: primary SDK missing -F / --file-path / --file parity (Wave 64-1)"
    printf '%s' "$w64_file_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 64-2: Swift un.swift must wire filesPath into request building (not only declare/append).
w64_swift_hits=""
if [ -f clients/swift/sync/src/un.swift ]; then
    w64_sw=$(awk '
        BEGIN { refs = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*(\/\/|\/\*|\*)/) next
            if (line ~ /(^|[^A-Za-z0-9_])filesPath([^A-Za-z0-9_]|$)/) {
                if (line ~ /var[[:space:]]+filesPath([^A-Za-z0-9_]|$)/) next
                if (line ~ /filesPath\.append\(/) next
                refs++
            }
        }
        END {
            if (refs == 0) print FILENAME ": filesPath is declared/appended but never referenced elsewhere"
        }
    ' clients/swift/sync/src/un.swift 2>/dev/null)
    [ -n "$w64_sw" ] && w64_swift_hits="${w64_swift_hits}${w64_sw}
"
fi
if [ -n "$w64_swift_hits" ]; then
    echo "FAIL: Swift filesPath wiring guard failed (Wave 64-2)"
    printf '%s' "$w64_swift_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 64-3: TypeScript / Elixir / Raku --set-unfreeze-on-demand boolean validation guards.
w64_uod_hits=""
if [ -f clients/typescript/sync/src/un.ts ]; then
    w64_ts=$(awk '
        BEGIN { in_blk = 0; found = 0; depth = 0; opened = 0; bad = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*(\/\/|\/\*|\*)/) next
            if (!in_blk && line ~ /if[[:space:]]*\([[:space:]]*args\.setUnfreezeOnDemand[[:space:]]*\)/) {
                in_blk = 1; found = 1; depth = 0; opened = 0
            }
            if (in_blk) {
                if (line ~ /(const|let|var)[[:space:]]+enabled[[:space:]]*=[[:space:]]*args\.unfreezeOnDemand[[:space:]]*===[[:space:]]*true[[:space:]]*;/) bad = 1
                tmp = line
                o = gsub(/\{/, "{", tmp)
                c = gsub(/\}/, "}", tmp)
                depth += o - c
                if (o > 0) opened = 1
                if (opened && depth <= 0) in_blk = 0
            }
        }
        END {
            if (!found) print FILENAME ": missing if (args.setUnfreezeOnDemand) block"
            else if (bad) print FILENAME ": if (args.setUnfreezeOnDemand) unconditionally assigns const enabled = args.unfreezeOnDemand === true;"
        }
    ' clients/typescript/sync/src/un.ts 2>/dev/null)
    [ -n "$w64_ts" ] && w64_uod_hits="${w64_uod_hits}${w64_ts}
"
fi
if [ -f clients/elixir/sync/src/un.ex ]; then
    w64_ex=$(awk '
        BEGIN { in_fn = 0; found = 0; has_false = 0; has_halt = 0; bad_in = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*#/) next
            if (line ~ /^[[:space:]]*defp[[:space:]]+service_command\(\["--set-unfreeze-on-demand"/) {
                in_fn = 1; found = 1
            } else if (in_fn && line ~ /^[[:space:]]*defp?[[:space:]]+/) {
                in_fn = 0
            }
            if (in_fn) {
                if (line ~ /"false"/) has_false = 1
                if (line ~ /halt\(1\)/) has_halt = 1
                if (line ~ /enabled_bool[[:space:]]*=[[:space:]]*String\.downcase\(enabled\)[[:space:]]+in[[:space:]]+\["true"/) bad_in = 1
            }
        }
        END {
            if (!found) print FILENAME ": missing defp service_command([\"--set-unfreeze-on-demand\" ...)"
            else {
                if (bad_in) print FILENAME ": --set-unfreeze-on-demand uses bare in [\"true\", ...] without rejecting invalid booleans"
                if (!has_false) print FILENAME ": --set-unfreeze-on-demand missing explicit \"false\" literal check"
                if (!has_halt) print FILENAME ": --set-unfreeze-on-demand missing halt(1) error path"
            }
        }
    ' clients/elixir/sync/src/un.ex 2>/dev/null)
    [ -n "$w64_ex" ] && w64_uod_hits="${w64_uod_hits}${w64_ex}
"
fi
if [ -f clients/raku/sync/src/un.raku ]; then
    w64_rk=$(awk '
        BEGIN { in_blk = 0; found = 0; depth = 0; opened = 0; bad = 0; has_false = 0; seen_val = 0; has_val_exit = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*#/) next
            if (!in_blk && line ~ /when[[:space:]]+['"'"'"]--set-unfreeze-on-demand['"'"'"]/) {
                in_blk = 1; found = 1; depth = 0; opened = 0; seen_val = 0
            }
            if (in_blk) {
                if (line ~ /\$set-unfreeze-on-demand-val[[:space:]]*=[[:space:]]*\(\$val[[:space:]]+eq[[:space:]]+['"'"'"]true['"'"'"][[:space:]]*\|\|[[:space:]]*\$val[[:space:]]+eq[[:space:]]+['"'"'"]1['"'"'"]\)[[:space:]]*;/) bad = 1
                if (line ~ /my[[:space:]]+\$val/) seen_val = 1
                if (line ~ /['"'"'"]false['"'"'"]/) has_false = 1
                if (seen_val && line ~ /exit[[:space:]]+1/) has_val_exit = 1
                tmp = line
                o = gsub(/\{/, "{", tmp)
                c = gsub(/\}/, "}", tmp)
                depth += o - c
                if (o > 0) opened = 1
                if (opened && depth <= 0) in_blk = 0
            }
        }
        END {
            if (!found) print FILENAME ": missing when '\''--set-unfreeze-on-demand'\'' block"
            else {
                if (bad) print FILENAME ": --set-unfreeze-on-demand uses bare ($val eq '\''true'\'' || $val eq '\''1'\'') without validating false/0"
                if (!has_false) print FILENAME ": --set-unfreeze-on-demand missing explicit false literal check"
                if (!has_val_exit) print FILENAME ": --set-unfreeze-on-demand missing exit 1 validation on invalid boolean"
            }
        }
    ' clients/raku/sync/src/un.raku 2>/dev/null)
    [ -n "$w64_rk" ] && w64_uod_hits="${w64_uod_hits}${w64_rk}
"
fi
if [ -n "$w64_uod_hits" ]; then
    echo "FAIL: TypeScript/Elixir/Raku --set-unfreeze-on-demand boolean guard failed (Wave 64-3)"
    printf '%s' "$w64_uod_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 65-1: all 51 primary SDKs must support --set-unfreeze-on-demand,
# standalone --unfreeze-on-demand, and wire field unfreeze_on_demand in
# non-comment code.
w65_uod_parity_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w65_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        {
            if (is_comment($0)) next
            if ($0 ~ /--set-unfreeze-on-demand([^A-Za-z0-9_-]|$)/) has_set_uod = 1
            if ($0 ~ /(^|[^A-Za-z0-9_-])--unfreeze-on-demand([^A-Za-z0-9_-]|$)/) has_uod_flag = 1
            if ($0 ~ /unfreeze_on_demand/) has_wire_key = 1
        }
        END {
            miss = ""
            if (!has_set_uod) miss = "--set-unfreeze-on-demand"
            if (!has_uod_flag) miss = (miss != "" ? miss ", " : "") "--unfreeze-on-demand"
            if (!has_wire_key) miss = (miss != "" ? miss ", " : "") "unfreeze_on_demand"
            if (miss != "") print FILENAME ": missing " miss
        }
    ' "$f" 2>/dev/null)
    [ -n "$w65_res" ] && w65_uod_parity_hits="${w65_uod_parity_hits}${w65_res}
"
done
if [ -n "$w65_uod_parity_hits" ]; then
    echo "FAIL: primary SDK missing --set-unfreeze-on-demand / --unfreeze-on-demand / unfreeze_on_demand parity (Wave 65-1)"
    printf '%s' "$w65_uod_parity_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 65-2: strict boolean & positional regression guards for --set-unfreeze-on-demand.
w65_bool_hits=""
if [ -f clients/awk/sync/src/un.awk ]; then
    w65_awk=$(awk '
        BEGIN { in_blk = 0; found = 0; depth = 0; opened = 0; bad = 0; has_false = 0; has_exit = 0 }
        {
            line = $0
            if (line ~ /^[[:space:]]*#/) next
            if (index(line, "(set_uod_enabled == \"true\")") > 0) bad = 1
            if (!in_blk && line ~ /ARGV\[2\][[:space:]]*==[[:space:]]*"--set-unfreeze-on-demand"/) {
                in_blk = 1; found = 1; depth = 1; opened = 1; next
            }
            if (in_blk) {
                if (line ~ /"false"/) has_false = 1
                if (line ~ /exit[[:space:]]+1/) has_exit = 1
                tmp = line
                o = gsub(/\{/, "{", tmp)
                c = gsub(/\}/, "}", tmp)
                depth += o - c
                if (o > 0) opened = 1
                if (opened && depth <= 0) in_blk = 0
            }
        }
        END {
            if (!found) print FILENAME ": missing --set-unfreeze-on-demand handler"
            if (bad) print FILENAME ": bare (set_uod_enabled == \"true\") silently coerces invalid booleans"
            if (found && !has_false) print FILENAME ": --set-unfreeze-on-demand missing explicit \"false\" check"
            if (found && !has_exit) print FILENAME ": --set-unfreeze-on-demand missing exit 1 validation"
        }
    ' clients/awk/sync/src/un.awk 2>/dev/null)
    [ -n "$w65_awk" ] && w65_bool_hits="${w65_bool_hits}${w65_awk}
"
fi
if [ -f clients/fortran/sync/src/un.f90 ]; then
    w65_f90=$(awk '
        /subroutine handle_service\(/ { in_hs = 1 }
        in_hs && !on && /trim\(operation\) == '\''set-unfreeze-on-demand'\''/ { on = 1; next }
        on {
            if (/^[[:space:]]*(else([[:space:]]|$)|end if)/) exit
            if (/^[[:space:]]*!/) next
            if (index($0, "*) ENABLED=false;;") > 0) {
                print FILENAME ":" NR ": set-unfreeze-on-demand silently coerces invalid values via *) ENABLED=false;;"
            }
        }
        in_hs && /end subroutine handle_service/ { exit }
    ' clients/fortran/sync/src/un.f90 2>/dev/null)
    [ -n "$w65_f90" ] && w65_bool_hits="${w65_bool_hits}${w65_f90}
"
fi
if [ -f clients/cpp/sync/src/un.cpp ]; then
    w65_cpp=$(w39_brace_body clients/cpp/sync/src/un.cpp '^void set_unfreeze_on_demand\(' | awk '
        BEGIN { bad = 0; in_guard = 0 }
        {
            if ($0 ~ /^[[:space:]]*(\/\/|\/\*|\*)/) next
            if ($0 ~ /![[:space:]]*safe_path_id[[:space:]]*\([[:space:]]*service_id[[:space:]]*\)/) {
                if ($0 ~ /return[[:space:]]*;/ && $0 !~ /exit[[:space:]]*\(/) bad = 1
                else in_guard = 1
                next
            }
            if (in_guard) {
                if ($0 ~ /exit[[:space:]]*\(/) { in_guard = 0; next }
                if ($0 ~ /return[[:space:]]*;/) { bad = 1; in_guard = 0; next }
                if ($0 ~ /\}/) in_guard = 0
            }
        }
        END {
            if (bad) print "clients/cpp/sync/src/un.cpp: set_unfreeze_on_demand returns without exiting on !safe_path_id(service_id)"
        }
    ' 2>/dev/null)
    [ -n "$w65_cpp" ] && w65_bool_hits="${w65_bool_hits}${w65_cpp}
"
fi
w65_forbid_line() {
    local file="$1" pat="$2" cmt="$3"
    [ -f "$file" ] || return 0
    local hit
    hit=$(grep -nHF -- "$pat" "$file" 2>/dev/null | grep -vE -- "$cmt" || true)
    [ -n "$hit" ] && w65_bool_hits="${w65_bool_hits}${hit}
"
}
w65_forbid_line clients/clojure/sync/src/un.clj '(= v2 "true")' '^[^:]+:[0-9]+:[[:space:]]*;'
w65_forbid_line clients/fsharp/sync/src/un.fs 'enabledStr = "true" ||' '^[^:]+:[0-9]+:[[:space:]]*//'
w65_forbid_line clients/nim/sync/src/un.nim 'setUnfreezeOnDemandEnabled == "true" or' '^[^:]+:[0-9]+:[[:space:]]*#'
w65_forbid_line clients/ocaml/sync/src/un.ml 'enabled_str = "true" ||' '^[^:]+:[0-9]+:[[:space:]]*\(\*'
w65_forbid_line clients/perl/sync/src/un.pl '=~ /^(true|1)$/i' '^[^:]+:[0-9]+:[[:space:]]*#'
w65_forbid_line clients/r/sync/src/un.r 'set_unfreeze_on_demand_val %in% c("true", "1")' '^[^:]+:[0-9]+:[[:space:]]*#'
w65_forbid_line clients/v/sync/src/un.v "set_unfreeze_on_demand_enabled == 'true' ||" '^[^:]+:[0-9]+:[[:space:]]*//'
w65_forbid_line clients/php/sync/src/un.php "in_array(\$serviceOpts['set_unfreeze_on_demand_enabled'], ['true', '1'], true)" '^[^:]+:[0-9]+:[[:space:]]*(//|#|/?\*)'
w65_forbid_line clients/php/async/src/UnsandboxAsync.php "in_array(\$serviceOpts['set_unfreeze_on_demand_enabled'], ['true', '1'], true)" '^[^:]+:[0-9]+:[[:space:]]*(//|#|/?\*)'
if [ -n "$w65_bool_hits" ]; then
    echo "FAIL: --set-unfreeze-on-demand strict boolean or path-id guard failed (Wave 65-2)"
    printf '%s' "$w65_bool_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 65-3: standalone --unfreeze-on-demand create flag regression guards.
w65_create_hits=""
if [ -f clients/cobol/sync/src/un.cob ]; then
    w65_cob=$(grep -nHF 'ACCEPT WS-UNFREEZE-ON-DEMAND FROM ARGUMENT-VALUE' clients/cobol/sync/src/un.cob 2>/dev/null \
        | grep -vE '^[^:]+:[0-9]+:[[:space:]]*\*>' || true)
    [ -n "$w65_cob" ] && w65_create_hits="${w65_create_hits}${w65_cob}
"
fi
if [ -f clients/cpp/sync/src/un.cpp ]; then
    w65_cpp_uod=$(grep -nHF 'Error: --unfreeze-on-demand requires true or false' clients/cpp/sync/src/un.cpp 2>/dev/null \
        | grep -vE '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)' || true)
    [ -n "$w65_cpp_uod" ] && w65_create_hits="${w65_create_hits}${w65_cpp_uod}
"
fi
if [ -f clients/crystal/sync/src/un.cr ]; then
    w65_cr_uod=$(grep -nHF -- '--unfreeze-on-demand=ID' clients/crystal/sync/src/un.cr 2>/dev/null \
        | grep -vE '^[^:]+:[0-9]+:[[:space:]]*#' || true)
    [ -n "$w65_cr_uod" ] && w65_create_hits="${w65_create_hits}${w65_cr_uod}
"
fi
if [ -n "$w65_create_hits" ]; then
    echo "FAIL: standalone --unfreeze-on-demand create guard failed (Wave 65-3)"
    printf '%s' "$w65_create_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 66-1: all 51 primary SDKs must support --add-domain, --remove-domain,
# --set-domains, /domains endpoint suffix, PUT HTTP method, and custom_domains
# wire key in non-comment code.
w66_domains_parity_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w66_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        {
            if (is_comment($0)) next
            if ($0 ~ /--add-domain([^A-Za-z0-9_-]|$)/) has_add = 1
            if ($0 ~ /--remove-domain([^A-Za-z0-9_-]|$)/) has_remove = 1
            if ($0 ~ /--set-domains([^A-Za-z0-9_-]|$)/) has_set = 1
            if ($0 ~ /\/domains([^A-Za-z0-9_-]|$)/) has_ep = 1
            if ($0 ~ /([[:space:]"'\''(:.-]|^)PUT([^A-Za-z0-9_]|$)|MethodPut|HttpMethod\.Put|Method::PUT/) has_put = 1
            if ($0 ~ /custom_domains/) has_wire = 1
        }
        END {
            miss = ""
            if (!has_add) miss = "--add-domain"
            if (!has_remove) miss = (miss != "" ? miss ", " : "") "--remove-domain"
            if (!has_set) miss = (miss != "" ? miss ", " : "") "--set-domains"
            if (!has_ep) miss = (miss != "" ? miss ", " : "") "/domains"
            if (!has_put) miss = (miss != "" ? miss ", " : "") "PUT"
            if (!has_wire) miss = (miss != "" ? miss ", " : "") "custom_domains"
            if (miss != "") print FILENAME ": missing " miss
        }
    ' "$f" 2>/dev/null)
    [ -n "$w66_res" ] && w66_domains_parity_hits="${w66_domains_parity_hits}${w66_res}
"
done
if [ -n "$w66_domains_parity_hits" ]; then
    echo "FAIL: primary SDK missing service domains CLI/wire parity (Wave 66-1)"
    printf '%s' "$w66_domains_parity_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 66-2: /services/.../domains requests must use PUT and application/json
# (never text/plain, never POST/PATCH/DELETE).
w66_method_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w66_mres=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        function has_put(s) {
            return (s ~ /([[:space:]"'\''(:.-]|^)PUT([^A-Za-z0-9_]|$)|MethodPut|HttpMethod\.Put|Method::PUT|curl[-_]put([^_-]|$)|curlPutJson/)
        }
        function has_bad_method(s) {
            return (s ~ /-X[[:space:]]+(POST|PATCH|DELETE)([^A-Za-z0-9_]|$)/ \
                || s ~ /["'\''](POST|PATCH|DELETE)["'\'']/ \
                || s ~ /:(POST|PATCH|DELETE):\/services\/.*\/domains/ \
                || s ~ /HttpMethod\.(Post|Patch|Delete)|Method::(POST|PATCH|DELETE)|Method(Post|Patch|Delete)/ \
                || s ~ /(curl_post|curl_patch|curl_delete|curlPost|curlPatch|curlDelete|curl-post|curl-patch|curl-delete)([^A-Za-z0-9_-]|$)/)
        }
        function has_other_route(s) {
            return (s ~ /\/(env|freeze|unfreeze|redeploy|resize|snapshot|lock|unlock|execute)([^A-Za-z0-9_-]|$)/)
        }
        {
            if (is_comment($0)) next
            N[++n] = $0; LN[n] = NR
        }
        END {
            for (i = 1; i <= n; i++) {
                line = N[i]
                if (line !~ /\/domains([^A-Za-z0-9_-]|$)/) continue
                if (line !~ /\/services\//) continue
                if (line ~ /text\/plain/ || line ~ /curl[-_]put[-_]text/ || line ~ /curlPut([^A-Za-z0-9_]|$)/) {
                    print FILENAME ":" LN[i] ": /domains request uses text/plain"
                    continue
                }
                if (has_bad_method(line)) {
                    print FILENAME ":" LN[i] ": /domains request uses non-PUT HTTP method"
                    continue
                }
                lo = (i - 2 > 1 ? i - 2 : 1)
                hi = (i + 2 < n ? i + 2 : n)
                for (j = lo; j <= hi; j++) {
                    if (j == i) continue
                    if (has_other_route(N[j])) continue
                    if (N[j] ~ /text\/plain/) {
                        print FILENAME ":" LN[j] ": /domains request uses text/plain near line " LN[i]
                    }
                }
                if (!has_put(line)) {
                    lo_m = (i - 1 > 1 ? i - 1 : 1)
                    hi_m = (i + 2 < n ? i + 2 : n)
                    for (j = lo_m; j <= hi_m; j++) {
                        if (j == i) continue
                        if (has_other_route(N[j])) continue
                        if (N[j] ~ /\/services\// && N[j] !~ /\/domains([^A-Za-z0-9_-]|$)/) continue
                        if (has_put(N[j])) break
                        if (has_bad_method(N[j])) {
                            print FILENAME ":" LN[j] ": /domains request uses non-PUT HTTP method near line " LN[i]
                            break
                        }
                    }
                }
            }
        }
    ' "$f" 2>/dev/null)
    [ -n "$w66_mres" ] && w66_method_hits="${w66_method_hits}${w66_mres}
"
done
if [ -n "$w66_method_hits" ]; then
    echo "FAIL: /domains request uses wrong HTTP method or text/plain Content-Type (Wave 66-2)"
    printf '%s' "$w66_method_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 66-3: existing-SDK regression guards for --add-domain / --remove-domain / --set-domains.
w66_reg_hits=""
w66_forbid_line() {
    local file="$1" pat="$2" cmt="$3"
    [ -f "$file" ] || return 0
    local hit
    hit=$(grep -nHF -- "$pat" "$file" 2>/dev/null | grep -vE -- "$cmt" || true)
    [ -n "$hit" ] && w66_reg_hits="${w66_reg_hits}${hit}
"
}
w66_forbid_line clients/java/async/src/UnsandboxAsync.java '--set-domains requires ID and domains' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w66_forbid_line clients/java/async/src/UnsandboxAsync.java '--add-domain requires ID and domain' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w66_forbid_line clients/java/async/src/UnsandboxAsync.java '--remove-domain requires ID and domain' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w66_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--add-domain") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w66_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--remove-domain") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w66_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--set-domains") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
for pyf in clients/python/sync/src/un.py clients/python/async/src/un_async.py; do
    [ -f "$pyf" ] || continue
    w66_py=$(awk '
        BEGIN { in_set = 0; set_ind = -1 }
        {
            if ($0 ~ /^[[:space:]]*#/) next
            if ($0 ~ /\[d\.strip\(\)[[:space:]]+for[[:space:]]+d[[:space:]]+in[[:space:]]+args\.domains\.split\(["'\''],["'\'']\)\]/) {
                print FILENAME ":" NR ": raw [d.strip() for d in args.domains.split(\",\")] without if d.strip()"
            }
            match($0, /^[[:space:]]*/)
            ind = RLENGTH
            if (in_set && $0 !~ /^[[:space:]]*$/ && ind <= set_ind) {
                in_set = 0
            }
            if ($0 ~ /^[[:space:]]*(el)?if[[:space:]]+args\.set_domains[[:space:]]*:/) {
                in_set = 1; set_ind = ind; next
            }
            if (in_set && $0 ~ /^[[:space:]]*if[[:space:]]+not[[:space:]]+args\.domains[[:space:]]*:/) {
                print FILENAME ":" NR ": if not args.domains: directly guards --set-domains (blocks clearing with --domains \"\")"
            }
        }
    ' "$pyf" 2>/dev/null)
    [ -n "$w66_py" ] && w66_reg_hits="${w66_reg_hits}${w66_py}
"
done
if [ -f clients/java/sync/src/Un.java ]; then
    w66_java=$(grep -nHE 'if[[:space:]]*\([[:space:]]*domainList\.isEmpty\(\)[[:space:]]*\)' clients/java/sync/src/Un.java 2>/dev/null \
        | grep -vE '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)' || true)
    [ -n "$w66_java" ] && w66_reg_hits="${w66_reg_hits}${w66_java}
"
fi
if [ -n "$w66_reg_hits" ]; then
    echo "FAIL: existing-SDK service domains regression guard failed (Wave 66-3)"
    printf '%s' "$w66_reg_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 67-1: 51/51 primary SDK parity for service freeze/wake toggles
# (--show-freeze-page ID, --no-show-freeze-page ID, --auto-unfreeze ID, --no-auto-unfreeze ID)
# over PATCH /services/:id with show_freeze_page / unfreeze_on_demand.
w67_toggle_parity_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w67_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        {
            if (is_comment($0)) next
            if ($0 ~ /(^|[^A-Za-z0-9_-])--show-freeze-page([^A-Za-z0-9_-]|$)/) has_sfp = 1
            if ($0 ~ /--no-show-freeze-page([^A-Za-z0-9_-]|$)/) has_no_sfp = 1
            if ($0 ~ /show_freeze_page/) has_sfp_wire = 1
            if ($0 ~ /(^|[^A-Za-z0-9_-])--auto-unfreeze([^A-Za-z0-9_-]|$)/) has_au = 1
            if ($0 ~ /--no-auto-unfreeze([^A-Za-z0-9_-]|$)/) has_no_au = 1
            if ($0 ~ /unfreeze_on_demand/) has_uod_wire = 1
            if ($0 ~ /([[:space:]"'\''(:.-]|^)PATCH([^A-Za-z0-9_]|$)|MethodPatch|HttpMethod\.Patch|Method::PATCH|Patch\(/) has_patch = 1
        }
        END {
            miss = ""
            if (!has_sfp) miss = "--show-freeze-page"
            if (!has_no_sfp) miss = (miss != "" ? miss ", " : "") "--no-show-freeze-page"
            if (!has_sfp_wire) miss = (miss != "" ? miss ", " : "") "show_freeze_page"
            if (!has_au) miss = (miss != "" ? miss ", " : "") "--auto-unfreeze"
            if (!has_no_au) miss = (miss != "" ? miss ", " : "") "--no-auto-unfreeze"
            if (!has_uod_wire) miss = (miss != "" ? miss ", " : "") "unfreeze_on_demand"
            if (!has_patch) miss = (miss != "" ? miss ", " : "") "PATCH"
            if (miss != "") print FILENAME ": missing " miss
        }
    ' "$f" 2>/dev/null)
    [ -n "$w67_res" ] && w67_toggle_parity_hits="${w67_toggle_parity_hits}${w67_res}
"
done
if [ -n "$w67_toggle_parity_hits" ]; then
    echo "FAIL: primary SDK missing service freeze/wake toggle CLI/wire parity (Wave 67-1)"
    printf '%s' "$w67_toggle_parity_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 67-2: service freeze/wake toggle wire route & HTTP method gate
# Forbid dead subroutes (/services/.../(show[-_]freeze[-_]page|freeze[-_]page|auto[-_]unfreeze|unfreeze[-_]on[-_]demand))
# and forbid POST/PUT/DELETE when sending show_freeze_page.
w67_wire_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w67_wres=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/)
        }
        function has_patch(s) {
            return (s ~ /([[:space:]"'\''(:.-]|^)PATCH([^A-Za-z0-9_]|$)|MethodPatch|HttpMethod\.Patch|Method::PATCH|Patch\(|curl[-_]patch([^A-Za-z0-9_-]|$)|curlPatch|api[-_]patch|apiPatch|api_request_patch/)
        }
        function has_bad_method(s) {
            return (s ~ /-X[[:space:]]+(POST|PUT|DELETE)([^A-Za-z0-9_]|$)/ \
                || s ~ /["'\''](POST|PUT|DELETE)["'\'']/ \
                || s ~ /:(POST|PUT|DELETE):\/services\// \
                || s ~ /HttpMethod\.(Post|Put|Delete)|Method::(POST|PUT|DELETE)|Method(Post|Put|Delete)/ \
                || s ~ /(curl_post|curl_put|curl_delete|curlPost|curlPut|curlDelete|curl-post|curl-put|curl-delete|api_post|api_put|api_delete|apiPost|apiPut|apiDelete|api_request_post|api_request_put|api_request_delete)([^A-Za-z0-9_-]|$)/)
        }
        function has_other_route(s) {
            return (s ~ /\/(env|domains|freeze|unfreeze|redeploy|resize|snapshot|lock|unlock|execute)([^A-Za-z0-9_-]|$)/ \
                || s ~ /\/(sessions|jobs|images|snapshots)\//)
        }
        function is_response_read_or_log(s) {
            if (s ~ /\.get\([^)]*show_freeze_page/ || s ~ /(extract_json|json_get|json-get|maps:get).*show_freeze_page/) return 1
            if (s !~ /\/services\// && s !~ /curl/ && s !~ /api_request/ && s !~ /http/ && s ~ /(println|printf|puts|echo|fmt\.Print|System\.out|IO\.puts|io:format|DISPLAY|write\(|eprintln|Console\.Write)/) return 1
            return 0
        }
        {
            if (is_comment($0)) next
            N[++n] = $0; LN[n] = NR
            if ($0 ~ /\/services\/[^"'\''[:space:]]*\/(show[-_]freeze[-_]page|freeze[-_]page|auto[-_]unfreeze|unfreeze[-_]on[-_]demand)/) {
                print FILENAME ":" NR ": dead service freeze/wake subroute (must use PATCH /services/:id)"
            }
        }
        END {
            for (i = 1; i <= n; i++) {
                line = N[i]
                if (line !~ /show_freeze_page/) continue
                if (is_response_read_or_log(line)) continue
                if (has_patch(line)) continue
                if (!has_other_route(line) && has_bad_method(line)) {
                    print FILENAME ":" LN[i] ": show_freeze_page request uses non-PATCH HTTP method"
                    continue
                }
                hi = (i + 5 < n ? i + 5 : n)
                for (j = i + 1; j <= hi; j++) {
                    if (N[j] ~ /^[[:space:]]*(def |defp |fn |func |function |public |private |static |let |proc |subroutine |defn |else[[:space:]]+if)/) break
                    if (has_other_route(N[j])) break
                    if (has_patch(N[j])) break
                    if (has_bad_method(N[j]) && (N[j] ~ /\/services/ || N[j] ~ /curl/ || N[j] ~ /api[_A-Z]|request|Method|-X/)) {
                        print FILENAME ":" LN[j] ": show_freeze_page request uses non-PATCH HTTP method near line " LN[i]
                        break
                    }
                }
            }
        }
    ' "$f" 2>/dev/null)
    [ -n "$w67_wres" ] && w67_wire_hits="${w67_wire_hits}${w67_wres}
"
done
if [ -n "$w67_wire_hits" ]; then
    echo "FAIL: service freeze/wake toggle uses dead subroute or non-PATCH HTTP method (Wave 67-2)"
    printf '%s' "$w67_wire_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 67-3: existing-SDK regression guards for service freeze/wake toggles.
w67_reg_hits=""
w67_forbid_line() {
    local file="$1" pat="$2" cmt="$3"
    [ -f "$file" ] || return 0
    local hit
    hit=$(grep -nHF -- "$pat" "$file" 2>/dev/null | grep -vE -- "$cmt" || true)
    [ -n "$hit" ] && w67_reg_hits="${w67_reg_hits}${hit}
"
}
w67_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--auto-unfreeze") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w67_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--no-auto-unfreeze") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w67_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--show-freeze-page") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w67_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--no-show-freeze-page") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
for w67_f in clients/csharp/sync/src/Un.cs clients/dart/sync/src/un.dart clients/dotnet/sync/src/Un.cs clients/dotnet/async/src/Un.cs; do
    w67_forbid_line "$w67_f" '--show-freeze-page-enabled' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
done
w67_forbid_line clients/kotlin/sync/src/un.kt '--show-freeze-page requires true or false' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w67_forbid_line clients/typescript/sync/src/un.ts '--set-show-freeze-page' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w67_forbid_line clients/forth/sync/src/un.forth 'Error: --auto-unfreeze requires service ID" type cr' '^[^:]+:[0-9]+:[[:space:]]*\\[[:space:]]'
w67_forbid_line clients/forth/sync/src/un.forth 'Error: --no-auto-unfreeze requires service ID" type cr' '^[^:]+:[0-9]+:[[:space:]]*\\[[:space:]]'
if [ -n "$w67_reg_hits" ]; then
    echo "FAIL: existing-SDK service freeze/wake toggle regression guard failed (Wave 67-3)"
    printf '%s' "$w67_reg_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 68-1: 51/51 primary SDK parity for service fork CLI & wire contract
# (--fork ID, --no-start, /fork route, start wire key, POST HTTP method).
w68_fork_parity_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w68_res=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/ && s !~ /^[[:space:]]*%[A-Za-z_][A-Za-z0-9_-]*</)
        }
        {
            if (is_comment($0)) next
            if ($0 ~ /(^|[^A-Za-z0-9_-])--fork([^A-Za-z0-9_-]|$)/) has_fork = 1
            if ($0 ~ /--no-start([^A-Za-z0-9_-]|$)/) has_no_start = 1
            if ($0 ~ /\/fork([^A-Za-z0-9_-]|$)/) has_ep = 1
            if ($0 ~ /"start"|'\''start'\''|:start([^A-Za-z0-9_]|$)|\\"start\\"|\{start:|<start>|\{start\}|\.start[[:space:]]*=/) has_start_wire = 1
            if ($0 ~ /([[:space:]"'\''(:.-]|^)POST([^A-Za-z0-9_]|$)|MethodPost|HttpMethod\.Post|Method::POST|Post\(/) has_post = 1
        }
        END {
            miss = ""
            if (!has_fork) miss = "--fork"
            if (!has_no_start) miss = (miss != "" ? miss ", " : "") "--no-start"
            if (!has_ep) miss = (miss != "" ? miss ", " : "") "/fork"
            if (!has_start_wire) miss = (miss != "" ? miss ", " : "") "start"
            if (!has_post) miss = (miss != "" ? miss ", " : "") "POST"
            if (miss != "") print FILENAME ": missing " miss
        }
    ' "$f" 2>/dev/null)
    [ -n "$w68_res" ] && w68_fork_parity_hits="${w68_fork_parity_hits}${w68_res}
"
done
if [ -n "$w68_fork_parity_hits" ]; then
    echo "FAIL: primary SDK missing service fork CLI/wire parity (Wave 68-1)"
    printf '%s' "$w68_fork_parity_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 68-2: service fork wire route & HTTP method gate.
# Forbid dead fork routes (/services/fork without :id, /fork/service)
# and forbid GET/PUT/PATCH/DELETE near any /services/.../fork request line.
w68_wire_hits=""
for f in $w35_sdk_files; do
    [ -f "$f" ] || continue
    w68_wres=$(awk '
        function is_comment(s) {
            return (s ~ /^[[:space:]]*(#|\/\/|\/\*|\*|--([[:space:]]|$|-)|;|%|!|\*>|\(\*|\\[[:space:]])/ && s !~ /^[[:space:]]*%[A-Za-z_][A-Za-z0-9_-]*</)
        }
        function has_post(s) {
            return (s ~ /([[:space:]"'\''(:.-]|^)POST([^A-Za-z0-9_]|$)|MethodPost|HttpMethod\.Post|Method::POST|Post\(|curl[-_]post([^A-Za-z0-9_-]|$)|curlPost|api[-_]post|apiPost|api_request_post/)
        }
        function has_bad_method(s) {
            return (s ~ /-X[[:space:]]+(GET|PUT|PATCH|DELETE)([^A-Za-z0-9_]|$)/ \
                || s ~ /["'\''](GET|PUT|PATCH|DELETE)["'\'']/ \
                || s ~ /:(GET|PUT|PATCH|DELETE):\/services\/.*\/fork/ \
                || s ~ /HttpMethod\.(Get|Put|Patch|Delete)|Method::(GET|PUT|PATCH|DELETE)|Method(Get|Put|Patch|Delete)/ \
                || s ~ /(curl_get|curl_put|curl_patch|curl_delete|curlGet|curlPut|curlPatch|curlDelete|curl-get|curl-put|curl-patch|curl-delete|api_get|api_put|api_patch|api_delete|apiGet|apiPut|apiPatch|apiDelete|api_request_get|api_request_put|api_request_patch|api_request_delete)([^A-Za-z0-9_-]|$)/)
        }
        function has_other_route(s) {
            return (s ~ /\/(env|domains|freeze|unfreeze|redeploy|resize|snapshot|lock|unlock|execute|logs|cron)([^A-Za-z0-9_-]|$)/ \
                || s ~ /\/(sessions|jobs|images|snapshots)\//)
        }
        {
            if (is_comment($0)) next
            N[++n] = $0; LN[n] = NR
            if ($0 ~ /\/services\/fork([^A-Za-z0-9_-]|$)/ || $0 ~ /\/fork\/service([^A-Za-z0-9_-]|$)/) {
                print FILENAME ":" NR ": dead service fork route (must use POST /services/:id/fork)"
            }
        }
        END {
            for (i = 1; i <= n; i++) {
                line = N[i]
                if (line !~ /\/fork([^A-Za-z0-9_-]|$)/) continue
                if (line !~ /\/services\//) continue
                if (has_post(line)) continue
                if (!has_other_route(line) && has_bad_method(line)) {
                    print FILENAME ":" LN[i] ": /services/.../fork request uses non-POST HTTP method"
                    continue
                }
                lo = (i - 1 > 1 ? i - 1 : 1)
                hi = (i + 2 < n ? i + 2 : n)
                for (j = lo; j <= hi; j++) {
                    if (j == i) continue
                    if (N[j] ~ /^[[:space:]]*(def |defp |fn |func |function |public |private |static |let |proc |subroutine |defn |else[[:space:]]+if)/) break
                    if (has_other_route(N[j])) continue
                    if (N[j] ~ /\/services\// && N[j] !~ /\/fork([^A-Za-z0-9_-]|$)/) continue
                    if (has_post(N[j])) break
                    if (has_bad_method(N[j])) {
                        print FILENAME ":" LN[j] ": /services/.../fork request uses non-POST HTTP method near line " LN[i]
                        break
                    }
                }
            }
        }
    ' "$f" 2>/dev/null)
    [ -n "$w68_wres" ] && w68_wire_hits="${w68_wire_hits}${w68_wres}
"
done
if [ -n "$w68_wire_hits" ]; then
    echo "FAIL: service fork uses dead route or non-POST HTTP method (Wave 68-2)"
    printf '%s' "$w68_wire_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

# Wave 68-3: existing-SDK regression guards for service fork CLI & port parsing.
w68_reg_hits=""
w68_forbid_line() {
    local file="$1" pat="$2" cmt="$3"
    [ -f "$file" ] || return 0
    local hit
    hit=$(grep -nHF -- "$pat" "$file" 2>/dev/null | grep -vE -- "$cmt" || true)
    [ -n "$hit" ] && w68_reg_hits="${w68_reg_hits}${hit}
"
}
w68_forbid_line clients/c/src/un.c 'strcmp(argv[i], "--fork") == 0 && i + 1 < argc' '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w68_forbid_line clients/javascript/sync/src/un.js "String(ports).split(',').map((p) => p.trim()).filter((p) => p !== '')" '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w68_forbid_line clients/javascript/async/src/un_async.js "String(ports).split(',').map((p) => p.trim()).filter((p) => p !== '')" '^[^:]+:[0-9]+:[[:space:]]*(//|/?\*)'
w68_forbid_line clients/php/sync/src/un.php "array_filter(array_map('trim', explode(',', (string)\$ports))" '^[^:]+:[0-9]+:[[:space:]]*(//|#|/?\*)'
w68_forbid_line clients/php/async/src/UnsandboxAsync.php "array_filter(array_map('trim', explode(',', (string)\$ports))" '^[^:]+:[0-9]+:[[:space:]]*(//|#|/?\*)'
w68_forbid_line clients/ruby/sync/src/un.rb "ports.to_s.split(',').map(&:strip).reject(&:empty?)" '^[^:]+:[0-9]+:[[:space:]]*#'
w68_forbid_line clients/ruby/async/src/un_async.rb "ports.to_s.split(',').map(&:strip).reject(&:empty?)" '^[^:]+:[0-9]+:[[:space:]]*#'
if [ -n "$w68_reg_hits" ]; then
    echo "FAIL: existing-SDK service fork regression guard failed (Wave 68-3)"
    printf '%s' "$w68_reg_hits" | sed 's/^/    /' | cut -c1-200
    fail=1
fi

[ "$fail" -eq 0 ] && echo "secret-argv lint: clean"
exit "$fail"
