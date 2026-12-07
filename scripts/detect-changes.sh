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

# Detect which SDKs changed in this commit/PR
# Output: JSON array of changed languages

set -e

# Manual triggers for full matrix:
# 1. CI variable: TEST_ALL_SDKS=true
# 2. Tag push (releases test everything)

if [ "$TEST_ALL_SDKS" = "true" ]; then
    echo '{"changed_langs": ["all"], "reason": "TEST_ALL_SDKS variable set", "test_all": true}'
    exit 0
fi

# Tag push: GitLab sets CI_COMMIT_TAG; Forgejo / GitHub Actions set
# GITHUB_REF_TYPE=tag and GITHUB_REF=refs/tags/<tag>.
if [ -n "${CI_COMMIT_TAG:-}" ] || [ "${GITHUB_REF_TYPE:-}" = "tag" ] || [[ "${GITHUB_REF:-}" == refs/tags/* ]]; then
    echo '{"changed_langs": ["all"], "reason": "Tag release - testing all SDKs", "test_all": true}'
    exit 0
fi

# Get the base commit/branch for comparison
ZERO_SHA="0000000000000000000000000000000000000000"
if [ -n "$CI_MERGE_REQUEST_TARGET_BRANCH_NAME" ]; then
    # MR context
    DIFF_RANGE="origin/$CI_MERGE_REQUEST_TARGET_BRANCH_NAME...HEAD"
elif [ "$CI_COMMIT_BRANCH" = "main" ]; then
    # Push to main: compare against the pre-push SHA so multi-commit pushes
    # test every changed language (not just the tip commit).
    if [ -n "$CI_COMMIT_BEFORE_SHA" ] && [ "$CI_COMMIT_BEFORE_SHA" != "$ZERO_SHA" ] && git cat-file -e "$CI_COMMIT_BEFORE_SHA^{commit}" 2>/dev/null; then
        DIFF_RANGE="$CI_COMMIT_BEFORE_SHA..HEAD"
    else
        DIFF_RANGE="HEAD~1..HEAD"
    fi
elif [ "${GITHUB_REF_NAME:-}" = "main" ] && [ "${GITHUB_REF_TYPE:-branch}" = "branch" ]; then
    # Forgejo / GitHub Actions push to main: origin/main...HEAD is empty
    # there (HEAD is origin/main), so diff against the pre-push SHA
    # (github.event.before, exported as GITHUB_EVENT_BEFORE by ci.yml).
    if [ -n "${GITHUB_EVENT_BEFORE:-}" ] && [ "$GITHUB_EVENT_BEFORE" != "$ZERO_SHA" ] && git cat-file -e "$GITHUB_EVENT_BEFORE^{commit}" 2>/dev/null; then
        DIFF_RANGE="$GITHUB_EVENT_BEFORE..HEAD"
    else
        DIFF_RANGE="HEAD~1..HEAD"
    fi
else
    # Fallback
    DIFF_RANGE="origin/main...HEAD"
fi

# Get all changed files in this push/MR
CHANGED_FILES=$(git diff --name-only "$DIFF_RANGE" 2>/dev/null || echo "")

# Extract unique languages from TWO sources:
# 1. Root-level files (un.py, un.go, un.c, etc.)
# 2. Client directory files (clients/python/*, clients/go/*, clients/c/*, etc.)

CHANGED_LANGS=$(
  {
    # Root-level implementations (un.py, un.c, Un.java, Un.cs, etc.)
    echo "$CHANGED_FILES" | grep -E '^[Uu]n\.' | sed 's/^[Uu]n\.\([^.]*\).*/\1/'
    # Client directory implementations (clients/python/, clients/c/, etc.)
    echo "$CHANGED_FILES" | grep -E '^clients/([^/]+)/' | sed 's|^clients/\([^/]*\)/.*|\1|'
  } | sort -u || echo ""
)

# Map file extensions to language names (for root-level un.* files)
declare -A LANG_MAP=(
    [py]="python"
    [js]="javascript"
    [ts]="typescript"
    [go]="go"
    [rb]="ruby"
    [php]="php"
    [pl]="perl"
    [lua]="lua"
    [sh]="bash"
    [rs]="rust"
    [java]="java"
    [cs]="csharp"
    [cpp]="cpp"
    [c]="c"
    [hs]="haskell"
    [kt]="kotlin"
    [ex]="elixir"
    [erl]="erlang"
    [cr]="crystal"
    [dart]="dart"
    [nim]="nim"
    [jl]="julia"
    [r]="r"
    [groovy]="groovy"
    [clj]="clojure"
    [fs]="fsharp"
    [ml]="ocaml"
    [m]="objc"
    [d]="d"
    [v]="v"
    [zig]="zig"
    [f90]="fortran"
    [cob]="cobol"
    [scm]="scheme"
    [lisp]="commonlisp"
    [lsp]="lumbda"
    [tcl]="tcl"
    [awk]="awk"
    [pro]="prolog"
    [forth]="forth"
    [ps1]="powershell"
    [raku]="raku"
    [swift]="swift"
)

# Map directory names from clients/ to language names (clients/ already has language names)
declare -A DIR_MAP=(
    [python]="python"
    [javascript]="javascript"
    [typescript]="typescript"
    [go]="go"
    [ruby]="ruby"
    [php]="php"
    [perl]="perl"
    [lua]="lua"
    [bash]="bash"
    [rust]="rust"
    [java]="java"
    [csharp]="csharp"
    [dotnet]="dotnet"
    [cpp]="cpp"
    [c]="c"
    [deno]="deno"
    [haskell]="haskell"
    [kotlin]="kotlin"
    [elixir]="elixir"
    [erlang]="erlang"
    [crystal]="crystal"
    [dart]="dart"
    [nim]="nim"
    [julia]="julia"
    [r]="r"
    [groovy]="groovy"
    [clojure]="clojure"
    [fsharp]="fsharp"
    [ocaml]="ocaml"
    [objc]="objc"
    [objective-c]="objc"
    [d]="d"
    [v]="v"
    [zig]="zig"
    [fortran]="fortran"
    [cobol]="cobol"
    [scheme]="scheme"
    [lisp]="commonlisp"
    [commonlisp]="commonlisp"
    [lumbda]="lumbda"
    [tcl]="tcl"
    [awk]="awk"
    [prolog]="prolog"
    [forth]="forth"
    [powershell]="powershell"
    [raku]="raku"
    [swift]="swift"
)

# Also check for changes in test files, scripts, or core infra
# VERSION and Makefile changes are release-level - test everything
if echo "$CHANGED_FILES" | grep -qE '^(VERSION|Makefile|tests?/|scripts/|\.gitlab-ci\.yml|\.unforge/)'; then
    # If core infrastructure changed, test ALL SDKs
    echo '{"changed_langs": ["all"], "reason": "Core infrastructure changed", "test_all": true}'
    exit 0
fi

# Languages the API runs (GET /languages, 44). generate-matrix.sh creates one
# job per entry, so anything outside this set (swift, scala, stray dirs) has
# no runtime to test against and must not reach the matrix.
API_LANGS=" awk bash c clojure cobol commonlisp cpp crystal csharp d dart deno dotnet elixir erlang forth fortran fsharp go groovy haskell java javascript julia kotlin lua lumbda nim objc ocaml perl php powershell prolog python r raku ruby rust scheme tcl typescript v zig "

# Convert file extensions and directory names to language names, THEN dedup:
# clients/lisp/ and un.lisp both normalize to commonlisp, and duplicate
# entries would produce duplicate GitLab CI job names.
NORMALIZED_LANGS=$(
  for ITEM in $CHANGED_LANGS; do
    # Try directory map first (for clients/python/, etc.)
    LANG="${DIR_MAP[$ITEM]}"
    # Fallback to extension map (for un.py, etc.)
    LANG="${LANG:-${LANG_MAP[$ITEM]}}"
    # Fallback to item as-is if not in any map
    LANG="${LANG:-$ITEM}"
    case "$API_LANGS" in
        *" $LANG "*) ;;
        *) echo "Skipping non-API language: $LANG" >&2; continue ;;
    esac
    echo "$LANG"
    # deno runs the TypeScript SDK (clients/typescript/sync/src/un.ts)
    [ "$LANG" = "typescript" ] && echo "deno"
  done | sort -u
)

LANGS_JSON="["
FIRST=true
for LANG in $NORMALIZED_LANGS; do
    if [ "$FIRST" = true ]; then
        LANGS_JSON="$LANGS_JSON\"$LANG\""
        FIRST=false
    else
        LANGS_JSON="$LANGS_JSON,\"$LANG\""
    fi
done
LANGS_JSON="$LANGS_JSON]"

# If no changes detected, test nothing (skip tests)
if [ "$LANGS_JSON" = "[]" ]; then
    echo '{"changed_langs": [], "reason": "No SDK files changed", "test_all": false}'
    exit 0
fi

echo "{\"changed_langs\": $LANGS_JSON, \"test_all\": false}"
