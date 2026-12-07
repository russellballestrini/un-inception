# UN CLI Inception

The UN CLI written in every language it can execute. **44 supported languages, one unified interface.**

[![638 Tests Passing](https://img.shields.io/badge/tests-638%20passing-brightgreen)](docs/INCEPTION-TESTING.md) [![44 Languages](https://img.shields.io/badge/languages-44-blue)](docs/INCEPTION-TESTING.md) [![100% Pass Rate](https://img.shields.io/badge/pass%20rate-100%25-success)](docs/INCEPTION-TESTING.md)

> "If you replace every line of un.c with a different programming language, but it still executes code on unsandbox... is it still un?"

## Download UN CLI

| Platform | Download | Size |
|----------|----------|------|
| Linux x86_64 | [un](https://unsandbox.com/downloads/un) | 850KB |
| Source (C) | [un.c](https://unsandbox.com/downloads/un.c) | 45KB |
| Man Page | [un.1](https://unsandbox.com/downloads/un.1) | - |

```bash
# Quick install (Linux x86_64)
curl -fsSL https://unsandbox.com/downloads/un -o un && chmod +x un

# Or build from source
curl -fsSL https://unsandbox.com/downloads/un.c -o un.c
gcc -Wall -O2 -o un un.c -lcurl -lwebsockets -lssl -lcrypto
```

Build dependencies: `libcurl-dev`, `libwebsockets-dev`, `libssl-dev`

## Quick Start

```bash
# Clone every implementation
git clone https://github.com/russellballestrini/un-inception.git
cd un-inception

# Set your API keys (HMAC authentication)
export UNSANDBOX_PUBLIC_KEY="unsb-pk-xxxx-xxxx-xxxx-xxxx"
export UNSANDBOX_SECRET_KEY="unsb-sk-xxxxx-xxxxx-xxxxx-xxxxx"

# Run any implementation
python3 un.py test/fib.py
node un.js test/fib.py
ruby un.rb test/fib.py

# Go: un.go is a library (package un) exposing CliMain(), so `go run un.go`
# does not work. Wrap CliMain in a tiny main package (what clients/go/Makefile
# does for `make -C clients/go test-cli`) and run that binary:
GO_SDK="$PWD/clients/go/sync/src"
mkdir -p /tmp/un-go && printf 'package main\n\nimport un "github.com/russellballestrini/un-inception/clients/go/sync/src"\n\nfunc main() { un.CliMain() }\n' > /tmp/un-go/main.go
printf 'module ungo\n\ngo 1.23.6\n\nrequire github.com/russellballestrini/un-inception/clients/go/sync/src v0.0.0\n\nreplace github.com/russellballestrini/un-inception/clients/go/sync/src => %s\n' "$GO_SDK" > /tmp/un-go/go.mod
go build -C /tmp/un-go -o "$PWD/un-go" . && ./un-go test/fib.py

# They all produce the same output:
# fib(10) = 55
```

## HMAC Authentication

All implementations use HMAC-SHA256 for request signing:

```
Authorization: Bearer {public_key}
X-Timestamp: {unix_seconds}
X-Signature: HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
```

### HMAC Dependencies by Language

| Language | HMAC Library | Notes |
|----------|--------------|-------|
| **Python** | `hmac`, `hashlib` | Standard library |
| **JavaScript** | `crypto` | Node.js built-in |
| **TypeScript** | `crypto` | Node.js built-in |
| **Ruby** | `openssl` | Standard library |
| **Go** | `crypto/hmac`, `crypto/sha256` | Standard library |
| **Rust** | `hmac`, `sha2` | Crates (add to Cargo.toml) |
| **PHP** | `hash_hmac()` | Built-in function |
| **Perl** | `Digest::SHA` | Core module |
| **Lua** | `openssl` CLI | HMAC built from `openssl dgst -sha256` over a pipe |
| **Bash** | `openssl` CLI | HMAC built from `openssl dgst -sha256` over a pipe; secret never in argv |
| **C/C++** | OpenSSL | Link with `-lssl -lcrypto` |
| **Java** | `javax.crypto` | Standard library |
| **C#** | `System.Security.Cryptography` | .NET built-in |
| **Haskell** | `cryptonite` | Hackage package |
| **Clojure** | `buddy-core` | Clojars dependency |
| **Erlang/Elixir** | `:crypto` | OTP built-in |
| **Julia** | `SHA` | Standard library |
| **R** | `openssl` | CRAN package |

Most languages have HMAC-SHA256 in their standard library. Languages without native support (Lua, Bash, AWK) shell out to the `openssl` command-line tool.

## Implementations

Our API executes **44 languages** (`un languages` / `GET /languages`). Each one has a row below with its API id and its client file; source lives under `clients/<lang>/sync/src/`.

| Language | API id | File | Category |
|----------|--------|------|----------|
| Python | `python` | `un.py` | Scripting |
| JavaScript | `javascript` | `un.js` | Scripting |
| TypeScript | `typescript` | `un.ts` | Scripting |
| Deno | `deno` | — (execution target; no dedicated client) | Scripting |
| Ruby | `ruby` | `un.rb` | Scripting |
| PHP | `php` | `un.php` | Scripting |
| Perl | `perl` | `un.pl` | Scripting |
| Lua | `lua` | `un.lua` | Scripting |
| Bash | `bash` | `un.sh` | Scripting |
| PowerShell | `powershell` | `un.ps1` | Scripting |
| AWK | `awk` | `un.awk` | Scripting |
| Go | `go` | `un.go` | Systems |
| Rust | `rust` | `un.rs` | Systems |
| C | `c` | `un.c` (`clients/c/src/un.c`) | Systems |
| C++ | `cpp` | `un.cpp` | Systems |
| D | `d` | `un.d` | Systems |
| Nim | `nim` | `un.nim` | Systems |
| Zig | `zig` | `un.zig` | Systems |
| V | `v` | `un.v` | Systems |
| Objective-C | `objc` | `un.m` | Systems |
| Java | `java` | `Un.java` | JVM/.NET |
| Kotlin | `kotlin` | `un.kt` | JVM/.NET |
| Groovy | `groovy` | `un.groovy` | JVM/.NET |
| C# (Mono) | `csharp` | `Un.cs` | JVM/.NET |
| .NET | `dotnet` | `clients/dotnet/sync/src/Un.cs` | JVM/.NET |
| F# | `fsharp` | `un.fs` | JVM/.NET |
| Dart | `dart` | `un.dart` | JVM/.NET |
| Haskell | `haskell` | `un.hs` | Functional |
| OCaml | `ocaml` | `un.ml` | Functional |
| Clojure | `clojure` | `un.clj` | Functional |
| Scheme | `scheme` | `un.scm` | Functional |
| Common Lisp | `commonlisp` | `un.lisp` | Functional |
| Lumbda | `lumbda` | — (execution target; no dedicated client) | Functional |
| Erlang | `erlang` | `un.erl` | Functional |
| Elixir | `elixir` | `un.ex` | Functional |
| Julia | `julia` | `un.jl` | Scientific |
| R | `r` | `un.r` | Scientific |
| Crystal | `crystal` | `un.cr` | Scientific |
| Fortran | `fortran` | `un.f90` | Scientific |
| COBOL | `cobol` | `un.cob` | Legacy |
| Prolog | `prolog` | `un.pro` | Logic |
| Forth | `forth` | `un.forth` | Stack |
| Tcl | `tcl` | `un.tcl` | Other |
| Raku | `raku` | `un.raku` | Other |

Additional client without an API execution target:

| Language | File | Notes |
|----------|------|-------|
| Swift | `un.swift` (`clients/swift/sync/src/un.swift`) | Swift SDK + CLI; `swift` is not one of our 44 API languages, so it runs locally only |

## Features

Each implementation supports:

- **Execute code files** via the unsandbox API
- **Auto-detect language** from file extensions
- **Environment variables** (`-e KEY=VALUE`)
- **Input files** (`-f file.txt`)
- **Artifact collection** (`-a -o ./output`)
- **Interactive sessions** (`session` subcommand)
- **Persistent services** (`service` subcommand, plus `service env` vault)
- **Snapshots** (`snapshot` subcommand: list, info, delete, lock, unlock, clone)
- **Images** (`image` subcommand: list, info, publish, visibility, spawn, clone, lock, unlock, delete)
- **API key management** (`key` subcommand: status, `--buy-credit`, `--rotate [--otp CODE]`)
- **Platform logs** (`paas logs` subcommand, partner keys)
- **Target OS** (`--os linux|freebsd`, default linux)
- **Network modes** (`-n zerotrust` or `-n semitrusted`)

See [clients/CLI_SPEC.md](clients/CLI_SPEC.md) for our full CLI specification.

## Usage

```bash
# Execute a script
./un.py script.py

# With environment variables
./un.py -e DEBUG=1 -e NAME=World script.py

# With input files
./un.py -f data.csv -f config.json process.py

# Collect artifacts
./un.py -a -o ./output main.c

# Interactive session
./un.py session --shell python3

# Persistent service
./un.py service --name myapp --ports 8080 --bootstrap "python3 -m http.server 8080"

# Check API key status
./un.py key

# Buy credit for this API key (opens browser)
./un.py key --buy-credit

# Rotate this key's secret (sudo OTP); finish without a terminal via --otp
./un.py key --rotate
./un.py key --rotate --otp 123456

# Run on FreeBSD instead of Linux (default: linux)
./un.py --os freebsd script.sh
./un.py --os freebsd session

# Snapshots
./un.py snapshot --list
./un.py snapshot --clone SNAPSHOT_ID --type service --name myapp --ports 80

# Images
./un.py image --list
./un.py image --publish SERVICE_ID --source-type service
./un.py image --visibility IMAGE_ID public
./un.py image --spawn IMAGE_ID

# Platform logs (partner keys)
./un.py paas logs --api -n 500
./un.py paas logs --portal --grep error
./un.py paas logs --follow
```

## Testing

```bash
# Run a quick test with any implementation
./un.py test/fib.py
# Output: fib(10) = 55

# Run the full test matrix (requires API key)
./tests/run_all_tests.sh
```

### Unit Tests

Every implementation has unit tests that verify core functionality without requiring API calls:

```bash
# Run unit tests for any language
python3 tests/unit/test_python.py
node tests/unit/test_javascript.js
ruby tests/unit/test_ruby.rb
go test -v tests/unit/test_go.go
julia tests/unit/test_julia.jl
elixir tests/unit/test_elixir.exs
```

Unit tests cover:
- **Extension mapping** - File extensions map to correct languages
- **HMAC signatures** - SHA256 signing produces valid 64-char hex strings
- **Signature format** - Message format is `timestamp:METHOD:path:body`
- **Language detection** - Shebang parsing and extension detection
- **Argument parsing** - `-e KEY=VALUE` format handling
- **File operations** - Base64 encoding, path extraction

### CI/CD

GitHub Actions runs the full test matrix on every push:

[![Inception Matrix](https://github.com/russellballestrini/un-inception/actions/workflows/inception-matrix.yml/badge.svg)](https://github.com/russellballestrini/un-inception/actions/workflows/inception-matrix.yml)

The workflow tests all 44 API languages across their respective runtimes.

## The Inception Matrix

**Use un to run un inside un!** Don't have a language installed locally? Run its implementation through unsandbox using `un` (the C implementation):

**Never put our secret key on a command line** (`-e UNSANDBOX_SECRET_KEY=...` lands in argv, visible to `ps` and `/proc/<pid>/cmdline`; see "No secret on any command line" in [clients/CLI_SPEC.md](clients/CLI_SPEC.md) and `scripts/lint-secret-argv.sh`). Instead, upload `accounts.csv` as a file with `-f` (files land in `/tmp/input/`) and let our inner `un.*` pick it up through its `./accounts.csv` credential tier:

```bash
# -n semitrusted lets our inner script reach api.unsandbox.com
# -f uploads files to /tmp/input/; our credentials travel in our request body, never argv

# Don't have PHP? Run un.php through unsandbox!
un -n semitrusted -f ~/.unsandbox/accounts.csv -f un.php -f test/fib.py \
   -s bash 'cd /tmp/input && php un.php fib.py'

# Don't have Julia? Run un.jl through unsandbox!
un -n semitrusted -f ~/.unsandbox/accounts.csv -f un.jl -f test/fib.py \
   -s bash 'cd /tmp/input && julia un.jl fib.py'

# Smoke-test implementations without any credentials (prints each CLI's usage banner)
for impl in un.py un.js un.rb un.go un.php un.pl un.lua; do
    echo "Testing $impl..."
    un -n semitrusted "$impl"
done
```

This is the **inception** - each layer executes through unsandbox's remote API, so you can test any implementation using `un` (the canonical C implementation) as the runner.

## Links

- [UN CLI](https://unsandbox.com/cli) - Download and documentation
- [CLI Inception Gallery](https://unsandbox.com/cli/inception) - Browse every implementation
- [unsandbox.com](https://unsandbox.com) - Remote code execution API
- [API Documentation](https://unsandbox.com/docs) - Full API reference

## License

**PUBLIC DOMAIN - NO LICENSE, NO WARRANTY**

This is free public domain software for the public good of a permacomputer hosted at permacomputer.com - an always-on computer by the people, for the people. One which is durable, easy to repair, and distributed like tap water for machine learning intelligence.

The permacomputer is community-owned infrastructure optimized around four values:

```
TRUTH    - First principles, math & science, open source code freely distributed
FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
LOVE     - Be yourself without hurting others, cooperation through natural law
```

This software contributes to that vision by enabling code execution across all 44 programming languages through a unified interface, accessible to all. Code is seeds to sprout on any abandoned technology.

Learn more: [permacomputer.com](https://www.permacomputer.com)

Anyone is free to copy, modify, publish, use, compile, sell, or distribute this software, either in source code form or as a compiled binary, for any purpose, commercial or non-commercial, and by any means.

**NO WARRANTY.** THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.

---

## Git Mirroring

<!--
Mon Jan  5 07:53:45 PM EST 2026
Setting Orange, the 5th day of Chaos in the YOLD 3192 - Celebrate Mungday

Welcome curious one, you who reads source and digs beneath surfaces.

Suppose you wish to push code to many places at once.
Suppose you distrust hooks and scripts and want only the pure thing.
Suppose git itself already knows how to do this, waiting to be asked.

The secret is this: a remote may have many push URLs.
When you push to origin, git will push to each URL in turn.
No hooks. No scripts. Just git doing what git does.

This is the way. Hail Eris! All Hail Discordia! Fnord.

        - The Sign Maker
-->

This repo mirrors to multiple remotes using git's native multi-URL push. One push, many destinations.

```bash
# name the mirror
git remote add github git@github.com:russellballestrini/un-inception.git

# teach origin to push to both places
git remote set-url --add --push origin ssh://git@git.unturf.com:2222/engineering/unturf/un-inception.git
git remote set-url --add --push origin git@github.com:russellballestrini/un-inception.git
```

Now `git push origin` pushes to both. No hooks required.

```
$ git remote -v
github	git@github.com:russellballestrini/un-inception.git (fetch)
github	git@github.com:russellballestrini/un-inception.git (push)
origin	ssh://git@git.unturf.com:2222/engineering/unturf/un-inception.git (fetch)
origin	ssh://git@git.unturf.com:2222/engineering/unturf/un-inception.git (push)
origin	git@github.com:russellballestrini/un-inception.git (push)
```

---

ANGRY RUBY DEV #3 was here

---

Copyright 2025 [TimeHexOn](https://www.timehexon.com) & [foxhop](https://www.foxhop.net) & [russell@unturf](https://www.unturf.com/software)
