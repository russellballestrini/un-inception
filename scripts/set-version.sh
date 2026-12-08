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
# This software contributes to that vision by enabling code execution across 44 programming languages through a unified interface, accessible to all.
# Code is seeds to sprout on any abandoned technology.

# Set version across VERSION file and every SDK / package / test version
# location in clients/.
# Usage: scripts/set-version.sh 4.4.0
# Or: make set-version VERSION=4.4.0
#
# Each location is declared as a literal PREFIX and SUFFIX surrounding an
# X.Y.Z version. The script requires exactly one matching line per location
# (so a renamed constant fails loudly instead of being silently skipped) and
# verifies the new string afterwards. Any miss exits non-zero.

set -e

VERSION="${1:-}"

if [ -z "$VERSION" ]; then
    echo "Usage: $0 <version>"
    echo "Example: $0 4.4.0"
    exit 1
fi

# Validate version format (X.Y.Z)
if ! echo "$VERSION" | grep -qE '^[0-9]+\.[0-9]+\.[0-9]+$'; then
    echo "Error: Version must be in format X.Y.Z (e.g., 4.4.0)"
    exit 1
fi

cd "$(dirname "${BASH_SOURCE[0]}")/.."

echo "Setting version to $VERSION..."

UPDATED=0
FAILED=0
SEMVER='[0-9]\+\.[0-9]\+\.[0-9]\+'

# Escape a literal for use inside a sed BRE pattern.
re_escape() { printf '%s' "$1" | sed 's/[]\/$*.^[]/\\&/g'; }
# Escape a literal for use inside a sed replacement.
repl_escape() { printf '%s' "$1" | sed 's/[\/&]/\\&/g'; }

# bump FILE PREFIX SUFFIX [anchor]
#   Replace PREFIX<semver>SUFFIX with PREFIX$VERSION SUFFIX in FILE.
#   With "anchor", PREFIX must start the line (e.g. Cargo.toml [package]).
bump() {
    local file="$1" prefix="$2" suffix="$3" anchor="${4:-}"
    local pre suf rpre rsuf start="" pattern count
    if [ ! -f "$file" ]; then
        echo "  ✗ $file (missing)"
        FAILED=$((FAILED + 1))
        return 0
    fi
    pre=$(re_escape "$prefix")
    suf=$(re_escape "$suffix")
    rpre=$(repl_escape "$prefix")
    rsuf=$(repl_escape "$suffix")
    [ "$anchor" = "anchor" ] && start='^'
    pattern="${start}${pre}${SEMVER}${suf}"
    count=$(grep -c -- "$pattern" "$file" || true)
    if [ "$count" != "1" ]; then
        echo "  ✗ $file: expected 1 match for '${prefix}X.Y.Z${suffix}', found $count"
        FAILED=$((FAILED + 1))
        return 0
    fi
    sed -i "s/${pattern}/${rpre}$(repl_escape "$VERSION")${rsuf}/" "$file"
    if ! grep -qF -- "${prefix}${VERSION}${suffix}" "$file"; then
        echo "  ✗ $file: '${prefix}${VERSION}${suffix}' not present after update"
        FAILED=$((FAILED + 1))
        return 0
    fi
    echo "  ✓ $file"
    UPDATED=$((UPDATED + 1))
}

# VERSION file (source of truth)
echo "$VERSION" > VERSION
echo "  ✓ VERSION"
UPDATED=$((UPDATED + 1))

# --- Package manifests -------------------------------------------------------
bump clients/python/sync/setup.py            'version="'             '",'
bump clients/python/async/setup.py           'version="'             '",'
bump clients/javascript/sync/package.json    '"version": "'          '"'
bump clients/javascript/async/package.json   '"version": "'          '"'
bump clients/rust/sync/Cargo.toml            'version = "'           '"'   anchor
bump clients/rust/async/Cargo.toml           'version = "'           '"'   anchor
bump clients/ruby/sync/un.gemspec            "spec.version       = '" "'"
bump clients/java/sync/pom.xml               '    <version>'          '</version>' anchor

# --- SDK version constants / functions --------------------------------------
bump clients/c/src/un.c                      '    return "'           '";'
bump clients/python/sync/src/__init__.py     '__version__ = "'       '"'
bump clients/python/sync/src/un.py           'SDK_VERSION = "'       '"'
bump clients/python/async/src/un_async.py    'SDK_VERSION = "'       '"'
bump clients/javascript/sync/src/un.js       "const SDK_VERSION = '" "';"
bump clients/javascript/async/src/un_async.js "const SDK_VERSION = '" "';"
bump clients/typescript/sync/src/un.ts       'const SDK_VERSION = "' '";'
bump clients/go/sync/src/un.go               'const SDKVersion = "'  '"'
bump clients/go/async/src/un_async.go        'const SDKVersion = "'  '"'
bump clients/rust/sync/src/lib.rs            'pub const SDK_VERSION: &str = "' '";'
bump clients/java/sync/src/Un.java           '        return "'       '";'
bump clients/java/async/src/UnsandboxAsync.java '        return "'    '";'
bump clients/kotlin/sync/src/un.kt           'fun version(): String = "' '"'
bump clients/groovy/sync/src/un.groovy       '    return "'           '"'
bump clients/groovy/sync/src/un.groovy       ' * @version '          ''
bump clients/ruby/sync/src/un.rb             "SDK_VERSION = '"       "'"
bump clients/ruby/async/src/un_async.rb      "SDK_VERSION = '"       "'"
bump clients/php/sync/src/un.php             "public const SDK_VERSION = '" "';"
bump clients/php/async/src/UnsandboxAsync.php "public const SDK_VERSION = '" "';"
bump clients/perl/sync/src/un.pl             'our $VERSION = "'      '";'
bump clients/lua/sync/src/un.lua             'Un.VERSION = "'        '"'
bump clients/cpp/sync/src/un.cpp             'const string SDK_VERSION = "' '";'
bump clients/d/sync/src/un.d                 'immutable string SDK_VERSION = "' '";'
bump clients/dart/sync/src/un.dart           "  return '"            "';"
bump clients/zig/sync/src/un.zig             'pub const SDK_VERSION = "' '";'
bump clients/elixir/sync/src/un.ex           '@version "'            '"'
bump clients/erlang/sync/src/un.erl          '-define(VERSION, "'    '").'
bump clients/haskell/sync/src/un.hs          'sdkVersion = "'        '"'
bump clients/ocaml/sync/src/un.ml            'let sdk_version = "'   '"'
bump clients/clojure/sync/src/un.clj         '  "'                   '")'
bump clients/lisp/sync/src/un.lisp           '  "'                   '")'
bump clients/scheme/sync/src/un.scm          '  "'                   '")'
bump clients/raku/sync/src/un.raku           "    return '"          "';"
bump clients/awk/sync/src/un.awk             'VERSION = "'           '"'
bump clients/bash/sync/src/un.sh             'VERSION="'             '"'   anchor
bump clients/tcl/sync/src/un.tcl             'variable VERSION "'    '"'
bump clients/julia/sync/src/un.jl            'const VERSION = "'     '"'
bump clients/r/sync/src/un.r                 '    return("'          '")'
bump clients/swift/sync/src/un.swift         '"version": "'          '",'
bump clients/dotnet/sync/src/Un.cs           'const string VERSION = "' '";'
bump clients/dotnet/sync/src/Un.cs           'public static string Version() => "' '";'
bump clients/dotnet/async/src/Un.cs          'const string VERSION = "' '";'
bump clients/dotnet/async/src/Un.cs          'public static string Version() => "' '";'
bump clients/csharp/sync/src/Un.cs           'private const string VERSION = "' '";'
bump clients/nim/sync/src/un.nim             '  echo "un.nim version ' '"'
bump clients/crystal/sync/src/un.cr          '  puts "un.cr version '   '"'
bump clients/objective-c/sync/src/un.m       '    printf("un.m version ' '\n");'
bump clients/v/sync/src/un.v                 "const sdk_version = '" "'"
bump clients/cobol/sync/src/un.cob           '       01  WS-SDK-VERSION      PIC X(16) VALUE "' '".'
bump clients/forth/sync/src/un.forth         ': sdk-version ( -- addr len ) s" ' '" ;'
bump clients/fortran/sync/src/un.f90         "    character(len=*), parameter, public :: SDK_VERSION = '" "'"
bump clients/fsharp/sync/src/un.fs           'let sdkVersion = "'    '"'
bump clients/powershell/sync/src/un.ps1      '$SDK_VERSION = "'      '"'
bump clients/prolog/sync/src/un.pro          "sdk_version('"         "')."

# --- Tests that pin the SDK version ------------------------------------------
bump clients/haskell/sync/tests/test_library.hs 'sdkVersion = "'     '"'
bump clients/ocaml/sync/tests/test_library.ml   'let sdk_version = "' '"'

echo ""
if [ "$FAILED" -gt 0 ]; then
    echo "FAILED: $FAILED location(s) could not be updated ($UPDATED updated)"
    exit 1
fi
echo "Done! Updated $UPDATED locations to version $VERSION"
