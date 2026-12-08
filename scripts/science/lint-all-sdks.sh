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

# Scratch space for every compile-style check (Java class dirs, .NET output,
# OCaml/Forth rewrites, ...). Created up front so the EXIT trap removes all of
# it even when a lint step aborts the script early.
LINT_TMP=$(mktemp -d)
trap 'rm -rf "$LINT_TMP"' EXIT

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
    JAVA_LINT_DIR="$LINT_TMP/java"
    # javac -d does not create missing output directories
    mkdir -p "$JAVA_LINT_DIR/sync" "$JAVA_LINT_DIR/async"
    lint_sdk "java-sync" "javac -nowarn -d '$JAVA_LINT_DIR/sync' '$CLIENTS_DIR/java/sync/src/Un.java'" "$CLIENTS_DIR/java/sync/src/Un.java"
    lint_sdk "java-async" "javac -nowarn -d '$JAVA_LINT_DIR/async' '$CLIENTS_DIR/java/async/src/UnsandboxAsync.java'" "$CLIENTS_DIR/java/async/src/UnsandboxAsync.java"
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
    # Library build (-DUNSANDBOX_LIBRARY) compiles the exported unsandbox_* API
    lint_sdk "c-lib" "gcc -fsyntax-only -Wall -Wextra -Wformat-security -DUNSANDBOX_LIBRARY -I'$CLIENTS_DIR/c/src' '$CLIENTS_DIR/c/src/un.c'" "$CLIENTS_DIR/c/src/un.c"
else
    skip_sdk "c-cli" "gcc not installed or un.c missing"
    skip_sdk "c-lib" "gcc not installed or un.c missing"
fi

# ============================================================================
# Remaining sync SDKs. Every check is parse / typecheck only (no network, no
# SDK execution) and mirrors the compile command in clients/<lang>/Makefile.
# A missing toolchain is a SKIP (recorded in the JUnit report), never a pass.
# ============================================================================
# lint_if NAME TOOL CMD FILE: lint when TOOL is on PATH, otherwise skip.
lint_if() {
    local name="$1" tool="$2" cmd="$3" file="$4"
    if command -v "$tool" &>/dev/null; then
        lint_sdk "$name" "$cmd" "$file"
    else
        skip_sdk "$name" "$tool not installed"
    fi
}

# AWK: --pretty-print parses the whole program without running it
echo "AWK SDK:"
lint_if "awk-sync" gawk "gawk --pretty-print=/dev/null -f '$CLIENTS_DIR/awk/sync/src/un.awk'" "$CLIENTS_DIR/awk/sync/src/un.awk"

echo "C++ SDK:"
lint_if "cpp-sync" g++ "g++ -std=c++17 -Wall -fsyntax-only '$CLIENTS_DIR/cpp/sync/src/un.cpp'" "$CLIENTS_DIR/cpp/sync/src/un.cpp"

echo "Clojure SDK:"
lint_if "clojure-sync" clj-kondo "clj-kondo --fail-level error --lint '$CLIENTS_DIR/clojure/sync/src/un.clj'" "$CLIENTS_DIR/clojure/sync/src/un.clj"

echo "COBOL SDK:"
lint_if "cobol-sync" cobc "cobc -fsyntax-only '$CLIENTS_DIR/cobol/sync/src/un.cob'" "$CLIENTS_DIR/cobol/sync/src/un.cob"

echo "Crystal SDK:"
lint_if "crystal-sync" crystal "crystal build --no-codegen '$CLIENTS_DIR/crystal/sync/src/un.cr'" "$CLIENTS_DIR/crystal/sync/src/un.cr"

echo "C# (Mono) SDK:"
lint_if "csharp-sync" mcs "mcs -out:'$LINT_TMP/un-mono.exe' '$CLIENTS_DIR/csharp/sync/src/Un.cs'" "$CLIENTS_DIR/csharp/sync/src/Un.cs"

echo "D SDK:"
if command -v dmd &>/dev/null; then
    lint_sdk "d-sync" "dmd -o- '$CLIENTS_DIR/d/sync/src/un.d'" "$CLIENTS_DIR/d/sync/src/un.d"
elif command -v ldc2 &>/dev/null; then
    lint_sdk "d-sync" "ldc2 -o- '$CLIENTS_DIR/d/sync/src/un.d'" "$CLIENTS_DIR/d/sync/src/un.d"
else
    skip_sdk "d-sync" "dmd/ldc2 not installed"
fi

echo "Dart SDK:"
lint_if "dart-sync" dart "dart analyze --no-fatal-warnings '$CLIENTS_DIR/dart/sync/src/un.dart'" "$CLIENTS_DIR/dart/sync/src/un.dart"

echo ".NET SDK:"
lint_if "dotnet-sync" dotnet "dotnet build '$CLIENTS_DIR/dotnet/sync/src/Un.csproj' -nologo -v quiet -o '$LINT_TMP/dotnet'" "$CLIENTS_DIR/dotnet/sync/src/Un.csproj"
lint_if "dotnet-async" dotnet "dotnet build '$CLIENTS_DIR/dotnet/async/src/Un.csproj' -nologo -v quiet -o '$LINT_TMP/dotnet-async'" "$CLIENTS_DIR/dotnet/async/src/Un.csproj"

# Elixir: parse to quoted AST without evaluating any module bodies
echo "Elixir SDK:"
lint_if "elixir-sync" elixir "LINT_FILE='$CLIENTS_DIR/elixir/sync/src/un.ex' elixir -e 'f = System.fetch_env!(\"LINT_FILE\"); Code.string_to_quoted!(File.read!(f), file: f)'" "$CLIENTS_DIR/elixir/sync/src/un.ex"

# Erlang: escript -s performs a syntactic and semantic check only
echo "Erlang SDK:"
lint_if "erlang-sync" escript "escript -s '$CLIENTS_DIR/erlang/sync/src/un.erl'" "$CLIENTS_DIR/erlang/sync/src/un.erl"

# Forth: compile every definition but drop the trailing top-level `main`
lint_forth() {
    local src="$CLIENTS_DIR/forth/sync/src/un.forth"
    grep -qx 'main' "$src" || { echo "no top-level 'main' line found in $src"; return 1; }
    sed 's/^main$/\\ main (not run by lint)/' "$src" > "$LINT_TMP/un.forth"
    gforth "$LINT_TMP/un.forth" -e bye
}
echo "Forth SDK:"
lint_if "forth-sync" gforth "lint_forth" "$CLIENTS_DIR/forth/sync/src/un.forth"

echo "Fortran SDK:"
lint_if "fortran-sync" gfortran "gfortran -fsyntax-only -ffree-line-length-none -J '$LINT_TMP' '$CLIENTS_DIR/fortran/sync/src/un.f90'" "$CLIENTS_DIR/fortran/sync/src/un.f90"

# F#: UNSANDBOX_LIBRARY skips the `exit (main ...)` entry point, so fsi only typechecks + loads
echo "F# SDK:"
lint_if "fsharp-sync" dotnet "dotnet fsi --quiet --define:UNSANDBOX_LIBRARY --exec '$CLIENTS_DIR/fsharp/sync/src/un.fs'" "$CLIENTS_DIR/fsharp/sync/src/un.fs"

echo "Groovy SDK:"
lint_if "groovy-sync" groovyc "groovyc -d '$LINT_TMP/groovy' '$CLIENTS_DIR/groovy/sync/src/un.groovy'" "$CLIENTS_DIR/groovy/sync/src/un.groovy"

# Haskell: typecheck only. Like perl-sync, missing Hackage packages
# (cryptonite, base64-bytestring) are a SKIP with the reason, not a pass.
echo "Haskell SDK:"
if command -v ghc &>/dev/null; then
    HS_SRC="$CLIENTS_DIR/haskell/sync/src/un.hs"
    set +e
    HS_OUTPUT=$(ghc -fno-code -outputdir "$LINT_TMP/hs" "$HS_SRC" 2>&1)
    HS_EXIT=$?
    set -e
    if [[ $HS_EXIT -ne 0 ]] && echo "$HS_OUTPUT" | grep -q "Could not find module\|Could not load module"; then
        skip_sdk "haskell-sync" "missing Haskell packages ($(echo "$HS_OUTPUT" | grep -o "module '[^']*'" | head -3 | tr '\n' ' '))"
    else
        lint_sdk "haskell-sync" "printf '%s\n' \"\$HS_OUTPUT\"; exit $HS_EXIT" "$HS_SRC"
    fi
else
    skip_sdk "haskell-sync" "ghc not installed"
fi

# Julia: parseall never throws; scan the AST for :error / :incomplete nodes
echo "Julia SDK:"
lint_if "julia-sync" julia "julia --startup-file=no -e 'f = ARGS[1]; ex = Meta.parseall(read(f, String); filename=f); bad = [a for a in ex.args if a isa Expr && a.head in (:error, :incomplete)]; isempty(bad) || (foreach(println, bad); exit(1))' '$CLIENTS_DIR/julia/sync/src/un.jl'" "$CLIENTS_DIR/julia/sync/src/un.jl"

echo "Kotlin SDK:"
lint_if "kotlin-sync" kotlinc "kotlinc -nowarn '$CLIENTS_DIR/kotlin/sync/src/un.kt' -d '$LINT_TMP/kotlin'" "$CLIENTS_DIR/kotlin/sync/src/un.kt"

# Common Lisp: compile-file reads + compiles without running top-level calls
echo "Common Lisp SDK:"
lint_if "lisp-sync" sbcl "sbcl --non-interactive --no-sysinit --no-userinit --eval '(require :asdf)' --eval '(require :sb-posix)' --eval '(multiple-value-bind (out warn fail) (compile-file \"$CLIENTS_DIR/lisp/sync/src/un.lisp\" :output-file \"$LINT_TMP/un.fasl\") (declare (ignore out warn)) (sb-ext:exit :code (if fail 1 0)))'" "$CLIENTS_DIR/lisp/sync/src/un.lisp"

echo "Nim SDK:"
lint_if "nim-sync" nim "nim check --hints:off '$CLIENTS_DIR/nim/sync/src/un.nim'" "$CLIENTS_DIR/nim/sync/src/un.nim"

echo "Objective-C SDK:"
if command -v clang &>/dev/null && [ "$(uname -s)" = "Darwin" ]; then
    lint_sdk "objc-sync" "clang -fsyntax-only -fobjc-arc '$CLIENTS_DIR/objective-c/sync/src/un.m'" "$CLIENTS_DIR/objective-c/sync/src/un.m"
elif command -v clang &>/dev/null && command -v gnustep-config &>/dev/null; then
    lint_sdk "objc-sync" "clang -fsyntax-only -fobjc-arc \$(gnustep-config --objc-flags) '$CLIENTS_DIR/objective-c/sync/src/un.m'" "$CLIENTS_DIR/objective-c/sync/src/un.m"
else
    skip_sdk "objc-sync" "clang + Foundation (macOS or gnustep-config) not installed"
fi

# OCaml: un.ml is a toplevel script; blank shebang + #load lines (keeping line
# numbers) and typecheck the copy, exactly like clients/ocaml/Makefile
lint_ocaml() {
    sed -e '1s/^#!.*//' -e 's/^#load .*//' "$CLIENTS_DIR/ocaml/sync/src/un.ml" > "$LINT_TMP/un.ml"
    ocamlc -I +unix -I +str -c "$LINT_TMP/un.ml" -o "$LINT_TMP/un.cmo"
}
echo "OCaml SDK:"
lint_if "ocaml-sync" ocamlc "lint_ocaml" "$CLIENTS_DIR/ocaml/sync/src/un.ml"

echo "PowerShell SDK:"
lint_if "powershell-sync" pwsh "LINT_FILE='$CLIENTS_DIR/powershell/sync/src/un.ps1' pwsh -NoProfile -NonInteractive -Command '\$errs = \$null; [void][System.Management.Automation.Language.Parser]::ParseFile(\$env:LINT_FILE, [ref]\$null, [ref]\$errs); if (\$errs.Count) { \$errs | ForEach-Object { \$_.ToString() }; exit 1 }'" "$CLIENTS_DIR/powershell/sync/src/un.ps1"

# Prolog: load cleanly (no ERROR/Warning lines), same as clients/prolog/Makefile
lint_prolog() {
    local out rc
    out=$(swipl -q -g halt -s "$CLIENTS_DIR/prolog/sync/src/un.pro" 2>&1); rc=$?
    printf '%s\n' "$out"
    [ $rc -eq 0 ] && ! printf '%s\n' "$out" | grep -qE '^(ERROR|Warning):'
}
echo "Prolog SDK:"
lint_if "prolog-sync" swipl "lint_prolog" "$CLIENTS_DIR/prolog/sync/src/un.pro"

echo "R SDK:"
lint_if "r-sync" Rscript "Rscript -e 'invisible(parse(file = commandArgs(TRUE)[1]))' '$CLIENTS_DIR/r/sync/src/un.r'" "$CLIENTS_DIR/r/sync/src/un.r"

echo "Raku SDK:"
lint_if "raku-sync" raku "raku -c '$CLIENTS_DIR/raku/sync/src/un.raku'" "$CLIENTS_DIR/raku/sync/src/un.raku"

# Scheme: read every datum with guile's reader (handles the #! ... !# header)
echo "Scheme SDK:"
lint_if "scheme-sync" guile "guile --no-auto-compile -c '(call-with-input-file (cadr (command-line)) (lambda (p) (let loop () (unless (eof-object? (read p)) (loop)))))' '$CLIENTS_DIR/scheme/sync/src/un.scm'" "$CLIENTS_DIR/scheme/sync/src/un.scm"

echo "Swift SDK:"
lint_if "swift-sync" swiftc "swiftc -typecheck -parse-as-library '$CLIENTS_DIR/swift/sync/src/un.swift'" "$CLIENTS_DIR/swift/sync/src/un.swift"

# Tcl: tclsh has no parse-only flag; `info complete` verifies every command
# (braces, brackets, quotes) is closed without running the script
echo "Tcl SDK:"
lint_if "tcl-sync" tclsh "echo 'set f [open [lindex \$argv 0]]; set s [read \$f]; close \$f; if {![info complete \$s]} { puts \"incomplete Tcl command (unbalanced braces/brackets/quotes)\"; exit 1 }' | tclsh /dev/stdin '$CLIENTS_DIR/tcl/sync/src/un.tcl'" "$CLIENTS_DIR/tcl/sync/src/un.tcl"

echo "V SDK:"
lint_if "v-sync" v "v -check '$CLIENTS_DIR/v/sync/src/un.v'" "$CLIENTS_DIR/v/sync/src/un.v"

echo "Zig SDK:"
lint_if "zig-sync" zig "zig ast-check '$CLIENTS_DIR/zig/sync/src/un.zig'" "$CLIENTS_DIR/zig/sync/src/un.zig"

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
