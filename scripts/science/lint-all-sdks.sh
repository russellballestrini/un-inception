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

# Lint all SDKs using local syntax checkers
# Validates code compiles/parses without runtime execution

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
CLIENTS_DIR="$REPO_ROOT/clients"

mkdir -p lint-results

echo "Linting SDKs..."
PASSED=0
FAILED=0
SKIPPED=0
DETAILS=""

# Record a lint target as skipped (toolchain missing on this runner) so it
# shows up in the JUnit report as <skipped/> instead of silently vanishing.
skip_sdk() {
    local name="$1"
    local reason="$2"
    echo "  [SKIP] $name - $reason"
    SKIPPED=$((SKIPPED + 1))
    local ESC_REASON
    ESC_REASON=$(printf '%s' "$reason" | sed -e 's/&/\&amp;/g' -e 's/</\&lt;/g' -e 's/>/\&gt;/g' -e 's/"/\&quot;/g')
    DETAILS="$DETAILS\n    <testcase name=\"$name\" classname=\"lint\"><skipped message=\"$ESC_REASON\" /></testcase>"
}

lint_sdk() {
    local name="$1"
    local cmd="$2"
    local file="$3"

    if [ ! -f "$file" ]; then
        skip_sdk "$name" "file not found: $file"
        return 0
    fi

    echo "  Linting $name..."
    if OUTPUT=$(eval "$cmd" 2>&1); then
        echo "  [PASS] $name"
        PASSED=$((PASSED + 1))
        DETAILS="$DETAILS\n    <testcase name=\"$name\" classname=\"lint\" />"
    else
        echo "  [FAIL] $name"
        echo "    $OUTPUT" | head -5
        FAILED=$((FAILED + 1))
        local ESC_OUTPUT
        ESC_OUTPUT=$(printf '%s' "$OUTPUT" | sed -e 's/&/\&amp;/g' -e 's/</\&lt;/g' -e 's/>/\&gt;/g' -e 's/"/\&quot;/g')
        DETAILS="$DETAILS\n    <testcase name=\"$name\" classname=\"lint\"><failure message=\"Lint failed\">$ESC_OUTPUT</failure></testcase>"
    fi
}

# Python SDKs
echo "Python SDKs:"
lint_sdk "python-sync" "python3 -m py_compile '$CLIENTS_DIR/python/sync/src/un.py'" "$CLIENTS_DIR/python/sync/src/un.py"
lint_sdk "python-async" "python3 -m py_compile '$CLIENTS_DIR/python/async/src/un_async.py'" "$CLIENTS_DIR/python/async/src/un_async.py"

# JavaScript/TypeScript SDKs
echo "JavaScript SDKs:"
if command -v node &>/dev/null; then
    lint_sdk "javascript-sync" "node --check '$CLIENTS_DIR/javascript/sync/src/un.js'" "$CLIENTS_DIR/javascript/sync/src/un.js"
    lint_sdk "javascript-async" "node --check '$CLIENTS_DIR/javascript/async/src/un_async.js'" "$CLIENTS_DIR/javascript/async/src/un_async.js"
else
    skip_sdk "javascript-sync" "node not installed"
    skip_sdk "javascript-async" "node not installed"
fi

echo "TypeScript SDKs:"
if command -v npx &>/dev/null; then
    # Same pinned type check as clients/typescript/Makefile (test-cli)
    lint_sdk "typescript-sync" "npx --yes -p typescript@5 -p @types/node tsc --noEmit --skipLibCheck --target es2022 --module nodenext --moduleResolution nodenext --types node '$CLIENTS_DIR/typescript/sync/src/un.ts'" "$CLIENTS_DIR/typescript/sync/src/un.ts"
else
    skip_sdk "typescript-sync" "npx not installed"
fi

# Ruby SDKs
echo "Ruby SDKs:"
if command -v ruby &>/dev/null; then
    lint_sdk "ruby-sync" "ruby -c '$CLIENTS_DIR/ruby/sync/src/un.rb'" "$CLIENTS_DIR/ruby/sync/src/un.rb"
    lint_sdk "ruby-async" "ruby -c '$CLIENTS_DIR/ruby/async/src/un_async.rb'" "$CLIENTS_DIR/ruby/async/src/un_async.rb"
else
    skip_sdk "ruby-sync" "ruby not installed"
    skip_sdk "ruby-async" "ruby not installed"
fi

# Go SDKs
echo "Go SDKs:"
if command -v go &>/dev/null; then
    # Sync SDK is a multi-file package (un.go + client.go) with its own go.mod
    lint_sdk "go-sync" "(cd '$CLIENTS_DIR/go/sync/src' && go vet ./... && go build -o /dev/null .)" "$CLIENTS_DIR/go/sync/src/un.go"
    # Async SDK is a single stdlib-only file without go.mod
    lint_sdk "go-async" "(cd '$CLIENTS_DIR/go/async/src' && go vet ./un_async.go && go build -o /dev/null ./un_async.go)" "$CLIENTS_DIR/go/async/src/un_async.go"
else
    skip_sdk "go-sync" "go not installed"
    skip_sdk "go-async" "go not installed"
fi

# Rust SDKs
echo "Rust SDKs:"
if command -v cargo &>/dev/null; then
    lint_sdk "rust-sync" "(cd '$CLIENTS_DIR/rust/sync' && cargo check --quiet)" "$CLIENTS_DIR/rust/sync/Cargo.toml"
    lint_sdk "rust-async" "(cd '$CLIENTS_DIR/rust/async' && cargo check --quiet)" "$CLIENTS_DIR/rust/async/Cargo.toml"
else
    skip_sdk "rust-sync" "cargo not installed"
    skip_sdk "rust-async" "cargo not installed"
fi

# PHP SDKs
echo "PHP SDKs:"
if command -v php &>/dev/null; then
    lint_sdk "php-sync" "php -l '$CLIENTS_DIR/php/sync/src/un.php'" "$CLIENTS_DIR/php/sync/src/un.php"
    lint_sdk "php-async" "php -l '$CLIENTS_DIR/php/async/src/UnsandboxAsync.php'" "$CLIENTS_DIR/php/async/src/UnsandboxAsync.php"
else
    skip_sdk "php-sync" "php not installed"
    skip_sdk "php-async" "php not installed"
fi

# Java SDKs (compile each into a throwaway class dir)
echo "Java SDKs:"
if command -v javac &>/dev/null; then
    JAVA_LINT_DIR=$(mktemp -d)
    lint_sdk "java-sync" "javac -nowarn -d '$JAVA_LINT_DIR/sync' '$CLIENTS_DIR/java/sync/src/Un.java'" "$CLIENTS_DIR/java/sync/src/Un.java"
    lint_sdk "java-async" "javac -nowarn -d '$JAVA_LINT_DIR/async' '$CLIENTS_DIR/java/async/src/UnsandboxAsync.java'" "$CLIENTS_DIR/java/async/src/UnsandboxAsync.java"
    rm -rf "$JAVA_LINT_DIR"
else
    skip_sdk "java-sync" "javac not installed"
    skip_sdk "java-async" "javac not installed"
fi

# Perl SDKs
echo "Perl SDKs:"
if command -v perl &>/dev/null; then
    # perl -c loads modules which may not be installed, so check for missing module errors
    # Capture output and status separately to avoid set -e triggering
    set +e
    PERL_OUTPUT=$(perl -c "$CLIENTS_DIR/perl/sync/src/un.pl" 2>&1)
    PERL_EXIT=$?
    set -e
    if [[ $PERL_EXIT -eq 0 ]]; then
        echo "  [PASS] perl-sync"
        PASSED=$((PASSED + 1))
        DETAILS="$DETAILS\n    <testcase name=\"perl-sync\" classname=\"lint\" />"
    elif echo "$PERL_OUTPUT" | grep -q "Can't locate"; then
        skip_sdk "perl-sync" "missing Perl modules (LWP::UserAgent, etc.)"
    else
        echo "  [FAIL] perl-sync"
        echo "    $PERL_OUTPUT" | head -3
        FAILED=$((FAILED + 1))
        ESC_PERL=$(printf '%s' "$PERL_OUTPUT" | sed -e 's/&/\&amp;/g' -e 's/</\&lt;/g' -e 's/>/\&gt;/g' -e 's/"/\&quot;/g')
        DETAILS="$DETAILS\n    <testcase name=\"perl-sync\" classname=\"lint\"><failure message=\"Lint failed\">$ESC_PERL</failure></testcase>"
    fi
else
    skip_sdk "perl-sync" "perl not installed"
fi

# Lua SDKs
echo "Lua SDKs:"
if command -v luac &>/dev/null; then
    lint_sdk "lua-sync" "luac -p '$CLIENTS_DIR/lua/sync/src/un.lua'" "$CLIENTS_DIR/lua/sync/src/un.lua"
elif command -v luac5.4 &>/dev/null; then
    lint_sdk "lua-sync" "luac5.4 -p '$CLIENTS_DIR/lua/sync/src/un.lua'" "$CLIENTS_DIR/lua/sync/src/un.lua"
else
    skip_sdk "lua-sync" "luac not installed"
fi

# Bash SDKs
echo "Bash SDKs:"
lint_sdk "bash-sync" "bash -n '$CLIENTS_DIR/bash/sync/src/un.sh'" "$CLIENTS_DIR/bash/sync/src/un.sh"

# C SDK (compile check)
echo "C SDK:"
if command -v gcc &>/dev/null && [ -f "$CLIENTS_DIR/c/src/un.c" ]; then
    lint_sdk "c-cli" "gcc -fsyntax-only -DUNSANDBOX_CLI '$CLIENTS_DIR/c/src/un.c'" "$CLIENTS_DIR/c/src/un.c"
else
    skip_sdk "c-cli" "gcc not installed or un.c missing"
fi

# Generate JUnit XML report
cat > lint-results.xml << EOF
<?xml version="1.0" encoding="UTF-8"?>
<testsuites>
  <testsuite name="SDK Linting" tests="$((PASSED + FAILED + SKIPPED))" failures="$FAILED" skipped="$SKIPPED">
$(echo -e "$DETAILS")
  </testsuite>
</testsuites>
EOF

mkdir -p lint-results
cp lint-results.xml lint-results/

echo ""
echo "========================================"
echo "Linting complete: $PASSED passed, $FAILED failed, $SKIPPED skipped"
echo "========================================"

# Exit with failure if any lint failed
if [ "$FAILED" -gt 0 ]; then
    exit 1
fi
exit 0
