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

FILES=$(ls un.* Un.* clients/c/src/* clients/*/sync/src/* clients/*/async/src/* scripts/*.sh scripts/science/*.sh .gitlab-ci.yml .unforge/workflows/*.yml 2>/dev/null | grep -v '^scripts/lint-secret-argv.sh$')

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
# via -H/--header on argv. Strict for every file except the grandfathered
# baseline below, whose hits are still printed on every run (red stays
# visible) until those clients are fixed; drop an entry once it is clean.
SUDO_PAT="(-H|--header)[[:space:]=]+[\\\\]?[\"']?X-Sudo-(OTP|Challenge)"
SUDO_KNOWN='un.pro
clients/prolog/sync/src/un.pro
un.forth
clients/forth/sync/src/un.forth'
sudo_hits=$(grep -nE -- "$SUDO_PAT" $FILES 2>/dev/null)
if [ -n "$sudo_hits" ]; then
    new_hits=$(echo "$sudo_hits" | while IFS= read -r h; do
        printf '%s\n' "$SUDO_KNOWN" | grep -qxF -- "${h%%:*}" || printf '%s\n' "$h"
    done)
    known_hits=$(echo "$sudo_hits" | while IFS= read -r h; do
        printf '%s\n' "$SUDO_KNOWN" | grep -qxF -- "${h%%:*}" && printf '%s\n' "$h"
    done)
    if [ -n "$new_hits" ]; then
        echo "FAIL: X-Sudo-OTP / X-Sudo-Challenge passed as a -H/--header argv value; feed headers via -K - / stdin"
        echo "$new_hits" | sed 's/^/    /' | cut -c1-200
        fail=1
    fi
    if [ -n "$known_hits" ]; then
        echo "KNOWN (unfixed, grandfathered): X-Sudo-OTP / X-Sudo-Challenge on -H argv"
        echo "$known_hits" | sed 's/^/    /' | cut -c1-200
    fi
fi
while IFS= read -r k; do
    [ -f "$k" ] && ! grep -qE -- "$SUDO_PAT" "$k" &&
        echo "NOTE: $k no longer puts X-Sudo-* on argv; remove it from SUDO_KNOWN"
done <<< "$SUDO_KNOWN"

[ "$fail" -eq 0 ] && echo "secret-argv lint: clean"
exit "$fail"
