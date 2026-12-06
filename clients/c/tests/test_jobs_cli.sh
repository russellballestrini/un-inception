#!/usr/bin/env bash
# Offline test: `un jobs` against a local mock GET /jobs (UNSANDBOX_API_URL).
#
# The API returns a bare JSON array; older servers wrapped it as
# {"jobs": [...]}. Checks both shapes list the same jobs, [] prints
# "No jobs found", a body with no job list fails loudly, and --json prints
# the raw body unchanged.
#
# Needs no credentials and no network beyond 127.0.0.1.
# Run: bash tests/test_jobs_cli.sh

set -euo pipefail
export PYTHONUNBUFFERED=1

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
UN_BIN="$SCRIPT_DIR/../un"

RED='\033[31m'
GREEN='\033[32m'
NC='\033[0m'
pass=0
fail=0

check() {
    if [ "$2" = "pass" ]; then
        printf "  ${GREEN}✓${NC} %s\n" "$1"; pass=$((pass + 1))
    else
        printf "  ${RED}✗${NC} %s\n" "$1"; fail=$((fail + 1))
        echo "    exit: $RC  output: $OUT"
    fi
}

if [ ! -x "$UN_BIN" ]; then
    echo "FAIL: UN binary not found at $UN_BIN — run make first"
    exit 1
fi

WORK="$(mktemp -d)"
PORT_FILE="$WORK/port"
BODY_FILE="$WORK/body"
mkdir -p "$WORK/home"

# Mock API: GET /jobs answers with whatever $BODY_FILE holds right now.
cat > "$WORK/mock.py" <<'PY'
import sys
from http.server import BaseHTTPRequestHandler, HTTPServer

body_path, port_path = sys.argv[1], sys.argv[2]

class H(BaseHTTPRequestHandler):
    def do_GET(self):
        if self.path.split("?")[0] == "/jobs":
            data = open(body_path, "rb").read()
            code = 200
        else:
            data, code = b'{"error":"mock"}', 404
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def log_message(self, *a):
        pass

srv = HTTPServer(("127.0.0.1", 0), H)
with open(port_path, "w") as f:
    f.write(str(srv.server_address[1]))
srv.serve_forever()
PY

: > "$BODY_FILE"
python3 "$WORK/mock.py" "$BODY_FILE" "$PORT_FILE" &
MOCK_PID=$!
trap 'kill $MOCK_PID 2>/dev/null || true; rm -rf "$WORK"' EXIT

for _ in $(seq 1 50); do
    [ -s "$PORT_FILE" ] && break
    sleep 0.1
done
if [ ! -s "$PORT_FILE" ]; then
    echo "FAIL: mock API did not start"
    exit 1
fi
PORT="$(cat "$PORT_FILE")"

# serve BODY; run un jobs ARGS... -> $OUT (stdout+stderr), $RC
run_jobs() {
    printf '%s' "$1" > "$BODY_FILE"
    shift
    set +e
    OUT=$(HOME="$WORK/home" \
          UNSANDBOX_API_URL="http://127.0.0.1:$PORT" \
          UNSANDBOX_PUBLIC_KEY=unsb-pk-test-0000-0000-0000 \
          UNSANDBOX_SECRET_KEY=unsb-sk-test0-00000-00000-00000 \
          timeout 20 "$UN_BIN" jobs "$@" </dev/null 2>&1)
    RC=$?
    set -e
}

J1='{"job_id":"job-aaa","status":"completed","language":"python","network_mode":"zerotrust","created_at":"2026-12-06T12:00:00Z"}'
J2='{"job_id":"job-bbb","status":"running","language":"bash","network_mode":"semitrusted","created_at":"2026-12-06T12:00:01Z"}'
BARE="[$J1,$J2]"
WRAPPED="{\"jobs\": [$J1, $J2]}"

echo ""
echo "Testing un jobs against mock GET /jobs..."

run_jobs "$BARE"
BARE_OUT="$OUT"
if [ "$RC" -eq 0 ] && grep -q "job-aaa" <<<"$OUT" && grep -q "job-bbb" <<<"$OUT" \
   && grep -q "2026-12-06T12:00:00Z" <<<"$OUT" && ! grep -q "No jobs found" <<<"$OUT"; then
    check "bare array: lists both jobs with created_at" pass
else
    check "bare array: lists both jobs with created_at" fail
fi

run_jobs "$WRAPPED"
if [ "$RC" -eq 0 ] && [ "$OUT" = "$BARE_OUT" ]; then
    check "wrapped {\"jobs\": [...]}: identical output to bare array" pass
else
    check "wrapped {\"jobs\": [...]}: identical output to bare array" fail
fi

run_jobs "[]"
if [ "$RC" -eq 0 ] && [ "$OUT" = "No jobs found" ]; then
    check "[]: prints 'No jobs found'" pass
else
    check "[]: prints 'No jobs found'" fail
fi

run_jobs '{"jobs":[]}'
if [ "$RC" -eq 0 ] && [ "$OUT" = "No jobs found" ]; then
    check "{\"jobs\":[]}: prints 'No jobs found'" pass
else
    check "{\"jobs\":[]}: prints 'No jobs found'" fail
fi

run_jobs '{"unexpected":true}'
if [ "$RC" -ne 0 ] && grep -q "Unexpected /jobs response" <<<"$OUT" && ! grep -q "No jobs found" <<<"$OUT"; then
    check "body without job list: exits non-zero, not 'No jobs found'" pass
else
    check "body without job list: exits non-zero, not 'No jobs found'" fail
fi

run_jobs "$BARE" --json
if [ "$RC" -eq 0 ] && [ "$OUT" = "$BARE" ] \
   && python3 -c 'import json,sys; d=json.loads(sys.argv[1]); assert [j["job_id"] for j in d]==["job-aaa","job-bbb"]' "$OUT"; then
    check "--json: raw bare array, valid JSON, no table" pass
else
    check "--json: raw bare array, valid JSON, no table" fail
fi

run_jobs "[]" --json
if [ "$RC" -eq 0 ] && [ "$OUT" = "[]" ]; then
    check "--json on []: prints []" pass
else
    check "--json on []: prints []" fail
fi

echo ""
echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
printf "Passed: ${GREEN}%d${NC}  Failed: ${RED}%d${NC}\n" "$pass" "$fail"
echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

[ "$fail" -eq 0 ]
