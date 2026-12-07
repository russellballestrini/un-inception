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

[ "$fail" -eq 0 ] && echo "secret-argv lint: clean"
exit "$fail"
