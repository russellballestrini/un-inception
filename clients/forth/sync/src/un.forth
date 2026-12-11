\ PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
\
\ This is free public domain software for the public good of a permacomputer hosted
\ at permacomputer.com - an always-on computer by the people, for the people. One
\ which is durable, easy to repair, and distributed like tap water for machine
\ learning intelligence.
\
\ The permacomputer is community-owned infrastructure optimized around four values:
\
\   TRUTH    - First principles, math & science, open source code freely distributed
\   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
\   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
\   LOVE     - Be yourself without hurting others, cooperation through natural law
\
\ This software contributes to that vision by enabling code execution across 42+
\ programming languages through a unified interface, accessible to all. Code is
\ seeds to sprout on any abandoned technology.
\
\ Learn more: https://www.permacomputer.com
\
\ Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
\ software, either in source code form or as a compiled binary, for any purpose,
\ commercial or non-commercial, and by any means.
\
\ NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
\
\ That said, our permacomputer's digital membrane stratum continuously runs unit,
\ integration, and functional tests on all of it's own software - with our
\ permacomputer monitoring itself, repairing itself, with minimal human in the
\ loop guidance. Our agents do their best.
\
\ Copyright 2025 TimeHexOn & foxhop & russell@unturf
\ https://www.timehexon.com
\ https://www.foxhop.net
\ https://www.unturf.com/software


\ Unsandbox CLI in Forth
\ Usage: gforth un.forth <source_file>
\        gforth un.forth session [options]
\        gforth un.forth service [options]
\        gforth un.forth key [options]
\        gforth un.forth key --buy-credit (buy credit)
\        gforth un.forth key --rotate [--otp CODE]
\ Global: --os OS (linux or freebsd) before our subcommand or file

\ Constants
: sdk-version ( -- addr len ) s" 4.4.0" ;

: portal-base ( -- addr len )
    s\" https://unsandbox.com"
;

3600 constant LANGUAGES_CACHE_TTL

: languages-cache-file ( -- addr len )
    s\" $HOME/.unsandbox/languages.json"
;

\ Extension to language mapping (simple linear search)
: ext-lang ( addr len -- addr len | 0 0 )
    2dup s\" .py" compare 0= if 2drop s\" python" exit then
    2dup s\" .js" compare 0= if 2drop s\" javascript" exit then
    2dup s\" .mjs" compare 0= if 2drop s\" javascript" exit then
    2dup s\" .cjs" compare 0= if 2drop s\" javascript" exit then
    2dup s\" .ts" compare 0= if 2drop s\" typescript" exit then
    2dup s\" .rb" compare 0= if 2drop s\" ruby" exit then
    2dup s\" .php" compare 0= if 2drop s\" php" exit then
    2dup s\" .pl" compare 0= if 2drop s\" perl" exit then
    2dup s\" .pm" compare 0= if 2drop s\" perl" exit then
    2dup s\" .raku" compare 0= if 2drop s\" raku" exit then
    2dup s\" .rakumod" compare 0= if 2drop s\" raku" exit then
    2dup s\" .p6" compare 0= if 2drop s\" raku" exit then
    2dup s\" .pl6" compare 0= if 2drop s\" raku" exit then
    2dup s\" .sh" compare 0= if 2drop s\" bash" exit then
    2dup s\" .bash" compare 0= if 2drop s\" bash" exit then
    2dup s\" .r" compare 0= if 2drop s\" r" exit then
    2dup s\" .R" compare 0= if 2drop s\" r" exit then
    2dup s\" .lua" compare 0= if 2drop s\" lua" exit then
    2dup s\" .go" compare 0= if 2drop s\" go" exit then
    2dup s\" .rs" compare 0= if 2drop s\" rust" exit then
    2dup s\" .c" compare 0= if 2drop s\" c" exit then
    2dup s\" .cpp" compare 0= if 2drop s\" cpp" exit then
    2dup s\" .cc" compare 0= if 2drop s\" cpp" exit then
    2dup s\" .cxx" compare 0= if 2drop s\" cpp" exit then
    2dup s\" .java" compare 0= if 2drop s\" java" exit then
    2dup s\" .kt" compare 0= if 2drop s\" kotlin" exit then
    2dup s\" .kts" compare 0= if 2drop s\" kotlin" exit then
    2dup s\" .m" compare 0= if 2drop s\" objc" exit then
    2dup s\" .cs" compare 0= if 2drop s\" csharp" exit then
    2dup s\" .fs" compare 0= if 2drop s\" fsharp" exit then
    2dup s\" .fsx" compare 0= if 2drop s\" fsharp" exit then
    2dup s\" .hs" compare 0= if 2drop s\" haskell" exit then
    2dup s\" .ml" compare 0= if 2drop s\" ocaml" exit then
    2dup s\" .clj" compare 0= if 2drop s\" clojure" exit then
    2dup s\" .scm" compare 0= if 2drop s\" scheme" exit then
    2dup s\" .ss" compare 0= if 2drop s\" scheme" exit then
    2dup s\" .erl" compare 0= if 2drop s\" erlang" exit then
    2dup s\" .ex" compare 0= if 2drop s\" elixir" exit then
    2dup s\" .exs" compare 0= if 2drop s\" elixir" exit then
    2dup s\" .jl" compare 0= if 2drop s\" julia" exit then
    2dup s\" .d" compare 0= if 2drop s\" d" exit then
    2dup s\" .nim" compare 0= if 2drop s\" nim" exit then
    2dup s\" .zig" compare 0= if 2drop s\" zig" exit then
    2dup s\" .v" compare 0= if 2drop s\" v" exit then
    2dup s\" .cr" compare 0= if 2drop s\" crystal" exit then
    2dup s\" .dart" compare 0= if 2drop s\" dart" exit then
    2dup s\" .groovy" compare 0= if 2drop s\" groovy" exit then
    2dup s\" .f" compare 0= if 2drop s\" fortran" exit then
    2dup s\" .f90" compare 0= if 2drop s\" fortran" exit then
    2dup s\" .f95" compare 0= if 2drop s\" fortran" exit then
    2dup s\" .f03" compare 0= if 2drop s\" fortran" exit then
    2dup s\" .f08" compare 0= if 2drop s\" fortran" exit then
    2dup s\" .lisp" compare 0= if 2drop s\" commonlisp" exit then
    2dup s\" .cl" compare 0= if 2drop s\" commonlisp" exit then
    2dup s\" .lsp" compare 0= if 2drop s\" lumbda" exit then
    2dup s\" .cob" compare 0= if 2drop s\" cobol" exit then
    2dup s\" .cbl" compare 0= if 2drop s\" cobol" exit then
    2dup s\" .tcl" compare 0= if 2drop s\" tcl" exit then
    2dup s\" .awk" compare 0= if 2drop s\" awk" exit then
    2dup s\" .pro" compare 0= if 2drop s\" prolog" exit then
    2dup s\" .p" compare 0= if 2drop s\" prolog" exit then
    2dup s\" .4th" compare 0= if 2drop s\" forth" exit then
    2dup s\" .forth" compare 0= if 2drop s\" forth" exit then
    2dup s\" .fth" compare 0= if 2drop s\" forth" exit then
    2dup s\" .ps1" compare 0= if 2drop s\" powershell" exit then
    2drop 0 0
;

\ Find extension in filename
: find-ext ( addr len -- addr len )
    2dup
    begin
        1- dup 0>=
    while
        2dup + c@ [char] . =
        if
            >r >r 2dup r> r> + swap over - exit
        then
    repeat
    2drop 0 0
;

\ True when addr len ends with suffix saddr slen and our basename is longer
\ than that suffix (a non-"/" char precedes it): x.deno.ts, not .deno.ts
: stem-suffix? ( addr len saddr slen -- flag )
    2swap 2 pick over < 0= if 2drop 2drop false exit then
    + over -
    dup 1- c@ [char] / = if drop 2drop false exit then
    over 2swap compare 0=
;

\ Detect language from filename. Compound suffixes (.deno.ts, .dotnet.cs)
\ win over our single extension, as in clients/c/src/un.c.
: detect-language ( addr len -- addr len )
    2dup s\" .deno.ts" stem-suffix? if 2drop s\" deno" exit then
    2dup s\" .dotnet.cs" stem-suffix? if 2drop s\" dotnet" exit then
    find-ext ext-lang
;

\ Account index for --account N flag (-1 = not set)
variable account-index
-1 account-index !

: account-invalid ( addr len -- )
    s\" Error: --account requires a non-negative integer, got: " stderr write-file drop
    stderr write-line drop
    1 (bye)
;

\ Parse non-empty ASCII digits '0'..'9' as a non-negative integer; exits on invalid
: parse-account-index ( addr len -- n )
    dup 0= over 9 > or if account-invalid then
    2dup over + swap ?do
        i c@ [char] 0 [char] 9 1+ within 0= if
            unloop account-invalid
        then
    loop
    0 -rot over + swap ?do
        i c@ [char] 0 - swap 10 * +
    loop
;

\ Argument shift: 0 normally, 2 when --account N is prepended
variable arg-shift
0 arg-shift !

\ Shifted arg accessor - applies arg-shift to all handler arg accesses
: sarg ( n -- addr len )
    arg-shift @ + arg
;

\ Shifted arg count - applies arg-shift to handler arg bounds checks
: sargc ( -- n )
    argc @ arg-shift @ -
;

\ Target OS for --os OS / --os=OS (empty = not given, our API default linux)
create target-os 8 allot
variable target-os-len
0 target-os-len !

: os-invalid ( addr len -- )
    s\" Error: invalid --os '" stderr write-file drop
    stderr write-file drop
    s\" ' (expected linux or freebsd)" stderr write-line drop
    1 (bye)
;

\ Validate, lowercase, and store a --os value; exits before any request
: set-target-os ( addr len -- )
    dup 0= over 7 > or if os-invalid then
    dup target-os-len !
    0 ?do
        dup i + c@ dup [char] A [char] Z 1+ within if 32 + then
        target-os i + c!
    loop
    drop
    target-os target-os-len @ 2dup s\" linux" compare 0<> >r
    s\" freebsd" compare 0<> r> and if
        target-os target-os-len @ os-invalid
    then
;

\ Network mode for -n / --network MODE (empty = not given, our API default)
create network-mode 16 allot
variable network-mode-len
0 network-mode-len !

: network-missing ( -- )
    s\" Error: -n/--network requires a value: zerotrust or semitrusted" stderr write-line drop
    1 (bye)
;

\ Validate and store a -n / --network value; exits before any request
: set-network-mode ( addr len -- )
    2dup s\" zerotrust" compare 0= >r 2dup s\" semitrusted" compare 0= r> or 0= if
        s\" Error: invalid network mode '" stderr write-file drop
        stderr write-file drop
        s\" ' (expected zerotrust or semitrusted)" stderr write-line drop
        1 (bye)
    then
    dup network-mode-len !
    network-mode swap move
;

\ Buffer for the public key loaded from CSV
256 constant MAX-KEY-LEN
create csv-pk-buf MAX-KEY-LEN allot
variable csv-pk-len
0 csv-pk-len !

\ Request scripts: assembled in memory, then handed to bash as a quoted
\ heredoc through gforth's system (sh -c). No script file lands on disk and
\ the text holds no secret: SECRET_KEY resolves inside bash (write-sk) from
\ the environment or accounts.csv, and unsb_hmac signs with plain SHA-256
\ over pipes, so the secret never reaches a command line (ps) or a file.
\ HMAC: sha256((K^opad) || sha256((K^ipad) || msg)), K zero-padded to 64
\ bytes, hashed first when longer.
32768 constant SCR-MAX
create scr-buf SCR-MAX allot
variable scr-len
create scr-cmd SCR-MAX 4096 + allot
variable scr-cmd-len
-77 constant script-fid
: scr+ ( addr len -- )
    dup scr-len @ + SCR-MAX > abort" request script too long"
    >r scr-buf scr-len @ + r@ move r> scr-len +!
;
\ write-file / write-line / close-file on script-fid append to scr-buf
warnings @ warnings off
: write-file ( addr len fid -- ior )
    dup script-fid = if drop scr+ 0 else write-file then
;
: write-line ( addr len fid -- ior )
    dup script-fid = if drop scr+ s\" \n" scr+ 0 else write-line then
;
: close-file ( fid -- ior )
    dup script-fid = if drop 0 else close-file then
;
warnings !
: script-begin ( -- fid )  0 scr-len !  script-fid ;
SCR-MAX 4096 + constant CMD-MAX
: cmd+ ( addr len -- )
    dup scr-cmd-len @ + CMD-MAX > abort" command script too long"
    >r scr-cmd scr-cmd-len @ + r@ move r> scr-cmd-len +!
;
\ bash curl wrapper prepended to every request script: on HTTP 402 / 429, or
\ a 403 whose body says credit is required (error credit_required /
\ out_of_credit / payment_required / insufficient_credit, or a buy_credit_url /
\ fund.card_url / topup_url), it prints our API message, the top-up link and
\ Retry-After / retry_after_s / retry_after to stderr, then exits non-zero
\ (USR1 to the script shell, so $(curl ...) and pipelines fail too).
\ Never passes -L: signed requests are not replayed to redirect targets.
\ --un-auth (Authorization / X-Timestamp / X-Signature from UNSB_PK|PUBLIC_KEY|PK,
\ UNSB_TS|TIMESTAMP|TS, UNSB_SIG|SIGNATURE|SIG), every -H header and the
\ --un-sudo OTP CHALLENGE pair (sent as X-Sudo-OTP / X-Sudo-Challenge)
\ moves off curl's argv into a private 0600 -K config file, removed once
\ curl returns, so credentials and OTPs never show in ps / /proc/PID/cmdline.
: curl-fn ( -- )
    s\" set -o pipefail; trap 'exit 1' USR1\n" cmd+
    s\" unsb_pid() { case $1 in ''|*..*|*[!A-Za-z0-9._-]*) ;; *) [ ${#1} -le 256 ] && return 0 ;; esac; printf 'Error: invalid %s ID (need 1-256 chars of A-Za-z0-9._- and no ..)\\n' \"${2:-resource}\" >&2; exit 1; }\n" cmd+
    s\" curl() { local h b f a p= w= lim= rc st ra msg url k v n=() hv=(); h=$(mktemp) || return 1; b=$(mktemp) || { rm -f \"$h\"; return 1; }; k=$(umask 077; mktemp) || { rm -f \"$h\" \"$b\"; return 1; }; " cmd+
    s\" while [ $# -gt 0 ]; do if [ \"$1\" = -H ] && [ $# -gt 1 ]; then hv+=(\"$2\"); shift 2; elif [ \"$1\" = --un-auth ]; then hv+=(\"Authorization: Bearer ${UNSB_PK:-${PUBLIC_KEY:-${PK-}}}\" \"X-Timestamp: ${UNSB_TS:-${TIMESTAMP:-${TS-}}}\" \"X-Signature: ${UNSB_SIG:-${SIGNATURE:-${SIG-}}}\"); shift; elif [ \"$1\" = --un-sudo ] && [ $# -gt 2 ]; then hv+=(\"X-Sudo-OTP: $2\" \"X-Sudo-Challenge: $3\"); shift 3; elif [ \"$1\" = -w ] || [ \"$1\" = --write-out ]; then w=1; n+=(\"$1\"); shift; [ $# -gt 0 ] && { n+=(\"$1\"); shift; }; elif [ \"${1#--write-out=}\" != \"$1\" ]; then w=1; n+=(\"$1\"); shift; else n+=(\"$1\"); shift; fi; done; set -- \"${n[@]}\"; " cmd+
    s\" for v in \"${hv[@]}\"; do v=${v//$'\\r'/}; v=${v//$'\\n'/}; v=${v//\\\\/\\\\\\\\}; v=${v//\\\"/\\\\\\\"}; printf 'header = \"%s\"\\n' \"$v\" >>\"$k\"; done; " cmd+
    s\" command curl --connect-timeout 30 --max-time \"${UN_CURL_TIMEOUT:-120}\" -K \"$k\" -D \"$h\" \"$@\" >\"$b\"; rc=$?; rm -f \"$k\"; " cmd+
    s\" st=$(awk '{sub(/\\r$/,\"\")} /^HTTP\\//{c=$2} END{print c}' \"$h\"); f=$b; for a in \"$@\"; do [ \"$p\" = -o ] && f=$a; p=$a; done; " cmd+
    s\" case $st in 402|429) lim=1 ;; 403) jq -e '((.error // \"\") as $e | [\"credit_required\",\"out_of_credit\",\"payment_required\",\"insufficient_credit\"] | index($e)) or ([.buy_credit_url, (.fund | objects | .card_url), .topup_url] | map(strings | select(. != \"\")) | length > 0)' \"$f\" >/dev/null 2>&1 && lim=1 ;; esac; " cmd+
    s\" if [ -n \"$lim\" ]; then msg=$(jq -r '.message // .error // empty' \"$f\" 2>/dev/null); url=$(jq -r '.buy_credit_url // (.fund | objects | .card_url) // .topup_url // empty' \"$f\" 2>/dev/null); " cmd+
    s\" ra=$(awk '{sub(/\\r$/,\"\")} tolower($1)==\"retry-after:\"{v=$2} END{print v}' \"$h\"); case $ra in ''|*[!0-9]*) ra=$(jq -r '(.retry_after_s // .retry_after) | numbers | ceil' \"$f\" 2>/dev/null);; esac; " cmd+
    s\" echo \"Error: ${msg:-HTTP $st}\" >&2; [ -n \"$url\" ] && echo \"Top up credit: $url\" >&2; [ \"$st\" = 429 ] && [ -n \"$ra\" ] && echo \"Retry after ${ra}s\" >&2; rm -f \"$h\" \"$b\"; kill -USR1 $$; return 22; fi; " cmd+
    s\" if [ -z \"$w\" ] && { [ \"$rc\" -ne 0 ] || case $st in 2[0-9][0-9]) false ;; *) true ;; esac; }; then " cmd+
    s\" if [ \"$st\" = 401 ] && grep -qi timestamp \"$f\" 2>/dev/null; then printf \"\\033[31mError: Request timestamp expired (must be within 5 minutes of server time)\\033[0m\\n\\033[33mYour computer's clock may have drifted.\\033[0m\\nCheck your system time and sync with NTP if needed:\\n  Linux:   sudo ntpdate -s time.nist.gov\\n  macOS:   sudo sntp -sS time.apple.com\\n  Windows: w32tm /resync\\n\" >&2; " cmd+
    s\" else echo \"Error: HTTP ${st:-0}\" >&2; [ -s \"$f\" ] && { cat \"$f\" >&2; echo >&2; }; fi; rm -f \"$h\" \"$b\"; kill -USR1 $$; return 22; fi; " cmd+
    s\" cat \"$b\"; rm -f \"$h\" \"$b\"; return $rc; }\n" cmd+
;
: script-cmd ( -- addr len )
    0 scr-cmd-len !
    s\" exec bash -c \"$(cat <<'UNSB_EOF'\n" cmd+
    curl-fn
    scr-buf scr-len @ cmd+
    s\" \nUNSB_EOF\n)\"" cmd+
    scr-cmd scr-cmd-len @
;
\ Exit status of our last request script (0 until one runs): handlers and
\ main exit with it, so a failing request never reports success.
variable last-rc
0 last-rc !
: script-run ( -- )  script-cmd system $? 8 rshift 255 and last-rc ! ;
: idx-str ( -- addr len )
    account-index @ dup 0< if drop s\" -1" else 0 <# #s #> then
;
\ bash: unsb_csv N prints accounts.csv row N (0-based, blank/# lines
\ skipped), spaces removed
: csv-fn ( -- addr len )
    s\" unsb_csv() { local f n l; for f in ${HOME:+\"$HOME/.unsandbox/accounts.csv\"} ./accounts.csv; do [ ! -L \"$f\" ] && [ -f \"$f\" ] || continue; n=-1; while IFS= read -r l || [ -n \"$l\" ]; do l=${l%$'\\r'}; l=${l// /}; case \"$l\" in '#'*|'') continue ;; esac; n=$((n+1)); [ \"$n\" = \"$1\" ] && { printf '%s\\n' \"$l\"; return 0; }; done < \"$f\"; done; return 1; }"
;
: write-csv-fn ( fid -- )  >r csv-fn r> write-line throw ;
\ SECRET_KEY + unsb_hmac for a request script: --account N > env vars
: write-sk ( fid -- )
    >r r@ write-csv-fn
    s\" if [ " r@ write-file throw  idx-str r@ write-file throw
    s\"  -ge 0 ]; then R=$(unsb_csv " r@ write-file throw  idx-str r@ write-file throw
    s\" ); R=${R#*,}; SECRET_KEY=${R%%,*}; else SECRET_KEY=${UNSANDBOX_SECRET_KEY:-$UNSANDBOX_API_KEY}; fi" r@ write-line throw
    s\" unsb_hmac() { UNSB_SK=$SECRET_KEY; S=sha256sum; command -v sha256sum >/dev/null 2>&1 || S=\"openssl dgst -sha256 -r\"; if [ ${#UNSB_SK} -gt 64 ]; then kb=$(printf %s \"$UNSB_SK\" | $S | cut -c1-64 | sed \"s/../0x& /g\"); else kb=$(printf %s \"$UNSB_SK\" | od -An -v -tu1); fi; ip=; op=; n=0; for c in $kb; do v=$((c^54)); ip=\"$ip\\\\$((v>>6))$((v>>3&7))$((v&7))\"; v=$((c^92)); op=\"$op\\\\$((v>>6))$((v>>3&7))$((v&7))\"; n=$((n+1)); done; while [ $n -lt 64 ]; do ip=\"$ip\\\\066\"; op=\"$op\\\\134\"; n=$((n+1)); done; ih=$( { printf \"$ip\"; cat; } | $S | cut -c1-64 | sed \"s/../0x& /g\"); x=; for c in $ih; do x=\"$x\\\\$((c>>6))$((c>>3&7))$((c&7))\"; done; { printf \"$op\"; printf \"$x\"; } | $S | cut -c1-64; }" r@ write-line throw
    r> drop
;

\ Request scripts: add "os" to JSON body variable VAR only when --os was given
: write-os ( var-addr var-len fid -- )
    target-os-len @ 0= if drop 2drop exit then
    >r
    2dup r@ write-file throw
    s\" =$(printf '%s' \"$" r@ write-file throw
    r@ write-file throw
    s\" \" | jq -c '. + {os: \"" r@ write-file throw
    target-os target-os-len @ r@ write-file throw
    s\" \"}')" r@ write-line throw
    r> drop
;

\ Request scripts: export UN_NETWORK (our validated -n value, or empty) so
\ jq reads it as env.UN_NETWORK; session / service scripts may still set it
\ from their own -n / --network arguments
: write-network-init ( fid -- )
    >r
    s\" export UN_NETWORK=" r@ write-file throw
    network-mode-len @ if
        network-mode network-mode-len @ r@ write-file throw
    then
    s\" \n" r@ write-file throw
    r> drop
;

\ Request scripts: add "network_mode" to JSON body variable VAR only when
\ UN_NETWORK is non-empty
: write-network ( var-addr var-len fid -- )
    >r
    2dup r@ write-file throw
    s\" =$(printf '%s' \"$" r@ write-file throw
    r@ write-file throw
    s\" \" | jq -c '. + (if (env.UN_NETWORK // \"\") != \"\" then {network_mode: env.UN_NETWORK} else {} end)') || exit 1" r@ write-line throw
    r> drop
;

\ Bash case arm for -n / --network inside session / service scripts
: write-network-case ( fid -- )
    >r
    s\"     -n|--network) shift; UN_NETWORK=${1-}; case $UN_NETWORK in zerotrust|semitrusted) ;; '') echo 'Error: -n/--network requires a value: zerotrust or semitrusted' >&2; exit 1 ;; *) echo \"Error: invalid network mode '$UN_NETWORK' (expected zerotrust or semitrusted)\" >&2; exit 1 ;; esac ;;" r@ write-line throw
    r> drop
;

\ Emit a value into fid (our script buffer or a real file) as one POSIX
\ single-quoted shell word: each ' becomes '\'' and each newline / carriage
\ return becomes bash's '$'\n'' / '$'\r'', so no value (file name, key, id)
\ can end our quoting, inject a command, or close our UNSB_EOF heredoc.
\ fid lives in a variable: r@ is our loop index inside ?do ... loop.
variable sq-fid
: write-sh-quoted ( addr len fid -- )
    sq-fid !
    s\" '" sq-fid @ write-file throw
    over + swap ?do
        i c@ case
            [char] ' of s\" '\\''" sq-fid @ write-file throw endof
            10 of s\" '$'\\n''" sq-fid @ write-file throw endof
            13 of s\" '$'\\r''" sq-fid @ write-file throw endof
            i 1 sq-fid @ write-file throw
        endcase
    loop
    s\" '" sq-fid @ write-file throw
;

\ Emit "set --" plus args start-idx .. argc-1 as quoted shell words: our
\ request script runs under `bash -c` with no positional args, so this is
\ how our handlers' options reach $1 $2 ... (never as script text).
variable sa-fid
: write-set-args ( start-idx fid -- )
    sa-fid !
    s\" set --" sa-fid @ write-file throw
    argc @ arg-shift @ - over max swap ?do
        s\"  " sa-fid @ write-file throw
        i sarg sa-fid @ write-sh-quoted
    loop
    s\" \n" sa-fid @ write-file throw
;

\ Emit -f/--file (basename) and -F/--file-path (relative path) case arms.
variable ifc-fid
: write-input-file-cases ( fid -- )
    ifc-fid !
    s\"     -f|--file)" ifc-fid @ write-line throw
    s\"       if [ $# -lt 2 ]; then echo 'Error: -f/--file requires a path' >&2; exit 1; fi" ifc-fid @ write-line throw
    s\"       shift; INFILE=$1" ifc-fid @ write-line throw
    s\"       if [ -f \"$INFILE\" ]; then" ifc-fid @ write-line throw
    s\"         BASENAME=$(basename -- \"$INFILE\")" ifc-fid @ write-line throw
    s\"         OBJ=$(base64 -- \"$INFILE\" | tr -d '\\r\\n' | jq -cRs --arg f \"$BASENAME\" '{filename: $f, content: .}') || exit 1" ifc-fid @ write-line throw
    s\"         INPUT_FILES=${INPUT_FILES:+$INPUT_FILES,}$OBJ" ifc-fid @ write-line throw
    s\"       else" ifc-fid @ write-line throw
    s\"         echo \"Error: File not found: $INFILE\" >&2" ifc-fid @ write-line throw
    s\"         exit 1" ifc-fid @ write-line throw
    s\"       fi ;;" ifc-fid @ write-line throw
    s\"     -F|--file-path)" ifc-fid @ write-line throw
    s\"       if [ $# -lt 2 ]; then echo 'Error: -F/--file-path requires a path' >&2; exit 1; fi" ifc-fid @ write-line throw
    s\"       shift; INFILE=$1" ifc-fid @ write-line throw
    s\"       if [ -f \"$INFILE\" ]; then" ifc-fid @ write-line throw
    s\"         OBJ=$(base64 -- \"$INFILE\" | tr -d '\\r\\n' | jq -cRs --arg f \"$INFILE\" '{filename: $f, content: .}') || exit 1" ifc-fid @ write-line throw
    s\"         INPUT_FILES=${INPUT_FILES:+$INPUT_FILES,}$OBJ" ifc-fid @ write-line throw
    s\"       else" ifc-fid @ write-line throw
    s\"         echo \"Error: File not found: $INFILE\" >&2" ifc-fid @ write-line throw
    s\"         exit 1" ifc-fid @ write-line throw
    s\"       fi ;;" ifc-fid @ write-line throw
;

\ Load the public key from accounts.csv row n into csv-pk-buf (bash prints
\ only the public key over a pipe; the secret stays in bash, see write-sk)
: load-accounts-csv-index ( n -- flag )
    dup 0< if drop 0 exit then
    csv-pk-len @ 0> if drop -1 exit then
    \ Built straight into scr-cmd: a request script may be mid-assembly in scr-buf
    0 scr-cmd-len !
    s\" exec bash -c \"$(cat <<'UNSB_EOF'\n" cmd+
    csv-fn cmd+
    s\" \nR=$(unsb_csv " cmd+
    0 <# #s #> cmd+
    s\" ) && printf '%s\\n' \"${R%%,*}\"\nUNSB_EOF\n)\"" cmd+
    scr-cmd scr-cmd-len @ r/o open-pipe throw >r
    csv-pk-buf MAX-KEY-LEN r@ read-line throw drop csv-pk-len !
    r> close-pipe throw drop
    csv-pk-len @ 0>
;

\ Get API keys from environment (HMAC or legacy)
: get-public-key ( -- addr len )
    account-index @ dup 0>= if
        load-accounts-csv-index if
            csv-pk-buf csv-pk-len @ exit
        then
        s\" Error: Account index not found in accounts.csv" type cr
        1 (bye)
    else
        drop
    then
    s\" UNSANDBOX_PUBLIC_KEY" getenv
    dup 0= if
        2drop s\" UNSANDBOX_API_KEY" getenv
    then
    dup 0= if
        s\" Error: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set" type cr
        1 (bye)
    then
;


\ Get API key (legacy compatibility)
: get-api-key ( -- addr len )
    get-public-key
;

\ Execute options: -a / --artifacts asks our API to return artifacts;
\ -o DIR / --output DIR / --output=DIR picks where they land (implies -a).
variable want-artifacts  0 want-artifacts !
variable want-async      0 want-async !
variable out-dir-addr    0 out-dir-addr !
variable out-dir-len     0 out-dir-len !
variable src-addr        0 src-addr !
variable src-len         0 src-len !
variable pa-i

: set-out-dir ( addr len -- )
    dup 0= if
        s\" Error: -o/--output requires a directory" stderr write-line drop
        1 (bye)
    then
    out-dir-len ! out-dir-addr !  true want-artifacts !
;

\ Scan args 1+arg-shift .. argc-1: our flags anywhere, first other word is
\ our source file. Leaves our source file ( addr len ).
: parse-execute-args ( -- addr len )
    1 arg-shift @ + pa-i !
    begin pa-i @ argc @ < while
        pa-i @ arg
        2dup s\" -a" compare 0= >r 2dup s\" --artifacts" compare 0= r> or if
            2drop true want-artifacts !
        else 2dup s\" --async" compare 0= if
            2drop true want-async !
        else 2dup s\" -o" compare 0= >r 2dup s\" --output" compare 0= r> or if
            2drop
            pa-i @ 1+ argc @ < 0= if
                s\" Error: -o/--output requires a directory" stderr write-line drop
                1 (bye)
            then
            1 pa-i +!  pa-i @ arg set-out-dir
        else 2dup s\" -n" compare 0= >r 2dup s\" --network" compare 0= r> or if
            2drop
            pa-i @ 1+ argc @ < 0= if network-missing then
            1 pa-i +!  pa-i @ arg set-network-mode
        else 2dup s\" -f" compare 0= >r 2dup s\" --file" compare 0= r> or if
            2drop
            pa-i @ 1+ argc @ < 0= if
                s\" Error: -f/--file requires a path" stderr write-line drop
                1 (bye)
            then
            1 pa-i +!
        else 2dup s\" -F" compare 0= >r 2dup s\" --file-path" compare 0= r> or if
            2drop
            pa-i @ 1+ argc @ < 0= if
                s\" Error: -F/--file-path requires a path" stderr write-line drop
                1 (bye)
            then
            1 pa-i +!
        else 2dup 9 min s\" --output=" compare 0= if
            9 /string set-out-dir
        else src-len @ 0= if
            src-len ! src-addr !
        else
            2drop
        then then then then then then then then
        1 pa-i +!
    repeat
    src-len @ 0= if
        s\" Error: missing source file" stderr write-line drop
        1 (bye)
    then
    src-addr @ src-len @
;

\ Execute a file
: execute-file ( addr len -- )
    \ Check file exists
    2dup file-status nip 0<> if
        s\" Error: File not found" type cr
        2drop
        1 (bye)
    then

    \ Detect language
    2dup detect-language
    2dup 0 0 d= if
        2drop 2drop
        s\" Error: Unknown language" type cr
        1 (bye)
    then

    \ Get API key
    get-api-key

    \ Build curl command (simplified - stores filename and language in temp vars)
    \ In a real implementation, would construct full command string
    script-begin
    >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    2drop \ ( file lang ): drop get-api-key's copy of our public key
    s\" EXEC_LANG=" r@ write-file throw
    r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" FILE=" r@ write-file throw
    r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" UN_ARTIFACTS=" r@ write-file throw
    want-artifacts @ if s\" 1" else s\" 0" then r@ write-line throw
    s\" OUT_DIR=" r@ write-file throw
    out-dir-len @ if out-dir-addr @ out-dir-len @ else s\" ." then r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-network-init
    s\" BODY=$(jq -Rs --arg l \"$EXEC_LANG\" '{language: $l, code: .}' < \"$FILE\")" r@ write-line throw
    s\" INPUT_FILES=''" r@ write-line throw
    1 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     -o|--output|-n|--network) [ $# -ge 2 ] && shift ;;" r@ write-line throw
    r@ write-input-file-cases
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" if [ -n \"$INPUT_FILES\" ]; then BODY=$(printf '%s' \"$BODY\" | jq -c --argjson f \"[$INPUT_FILES]\" '. + {input_files: $f}') || exit 1; fi" r@ write-line throw
    s\" BODY" r@ write-os
    s\" BODY" r@ write-network
    s\" if [ \"$UN_ARTIFACTS\" = 1 ]; then BODY=$(printf '%s' \"$BODY\" | jq -c '. + {return_artifact: true}') || exit 1; fi" r@ write-line throw
    s\" RESP_FILE=$(mktemp) || exit 1; trap 'rm -f \"$RESP_FILE\"' EXIT" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/execute:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/execute\" -H 'Content-Type: application/json' --un-auth --data-binary @- -o \"$RESP_FILE\"" r@ write-line throw
    s\" RESP=$(cat \"$RESP_FILE\")" r@ write-line throw
    s\" if echo \"$RESP\" | grep -q \"timestamp\" && (echo \"$RESP\" | grep -Eq \"(401|expired|invalid)\"); then" r@ write-line throw
    s\"   echo -e '\\x1b[31mError: Request timestamp expired (must be within 5 minutes of server time)\\x1b[0m' >&2" r@ write-line throw
    s\"   echo -e '\\x1b[33mYour computer'\\''s clock may have drifted.\\x1b[0m' >&2" r@ write-line throw
    s\"   echo 'Check your system time and sync with NTP if needed:' >&2" r@ write-line throw
    s\"   echo '  Linux:   sudo ntpdate -s time.nist.gov' >&2" r@ write-line throw
    s\"   echo '  macOS:   sudo sntp -sS time.apple.com' >&2" r@ write-line throw
    s\"   echo -e '  Windows: w32tm /resync\\x1b[0m' >&2" r@ write-line throw
    s\"   rm -f \"$RESP_FILE\"" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    \ HTTP 202 {job_id} (pending / running, or no stdout yet): poll GET
    \ /jobs/ID (signed like every GET) with a 1,2,4,5,5.. s backoff until a
    \ terminal status, giving up loudly after 600 s
    s\" JID=$(jq -r 'select(((.job_id // \"\") | tostring) != \"\" and ((.stdout // .result.stdout) == null or .status == \"pending\" or .status == \"running\" or .status == \"queued\")) | .job_id' \"$RESP_FILE\" 2>/dev/null)" r@ write-line throw
    s\" if [ -n \"$JID\" ]; then" r@ write-line throw
    s\"   case $JID in *[!A-Za-z0-9_-]*) JID= ;; esac" r@ write-line throw
    s\"   if [ -z \"$JID\" ] || [ ${#JID} -gt 128 ]; then echo 'Error: server returned an invalid job id' >&2; exit 1; fi" r@ write-line throw
    s\"   D=1; W=0; ST=" r@ write-line throw
    s\"   while [ $W -lt 600 ]; do" r@ write-line throw
    s\"     sleep $D; W=$((W + D)); D=$((D * 2 > 5 ? 5 : D * 2))" r@ write-line throw
    s\"     TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$TIMESTAMP:GET:/jobs/$JID:\" | unsb_hmac)" r@ write-line throw
    s\"     curl -s \"$UN_API/jobs/$JID\" --un-auth -o \"$RESP_FILE\" || continue" r@ write-line throw
    s\"     ST=$(jq -r '.status // empty' \"$RESP_FILE\" 2>/dev/null)" r@ write-line throw
    s\"     case $ST in completed|failed|timeout|cancelled) break ;; esac" r@ write-line throw
    s\"   done" r@ write-line throw
    s\"   case $ST in completed|failed|timeout|cancelled) ;; *) echo \"Error: job $JID not finished after ${W}s\" >&2; exit 1 ;; esac" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" jq -r '.stdout // .result.stdout // empty' \"$RESP_FILE\" | sed 's/^/\\x1b[34m/' | sed 's/$/\\x1b[0m/'" r@ write-line throw
    s\" jq -r '.stderr // .result.stderr // empty' \"$RESP_FILE\" | sed 's/^/\\x1b[31m/' | sed 's/$/\\x1b[0m/' >&2" r@ write-line throw
    s\" EC=$(jq -r '(.exit_code // .result.exit_code) as $c | if ($c | type) == \"number\" then $c elif .error then 1 else 0 end' \"$RESP_FILE\" 2>/dev/null); case $EC in ''|*[!0-9]*) EC=1 ;; esac" r@ write-line throw
    \ A failed / timeout / cancelled job is never a success, even with exit_code 0
    s\" if [ \"$EC\" = 0 ]; then case $(jq -r '.status // .result.status // empty' \"$RESP_FILE\" 2>/dev/null) in failed|timeout|cancelled) echo 'Error: job did not complete' >&2; EC=1 ;; esac; fi" r@ write-line throw
    s\" AF=0" r@ write-line throw
    s\" if [ \"$UN_ARTIFACTS\" = 1 ]; then" r@ write-line throw
    s\"   N=$(jq -r '(.artifacts // .result.artifacts // []) | length' \"$RESP_FILE\" 2>/dev/null); case $N in ''|*[!0-9]*) N=0 ;; esac" r@ write-line throw
    s\"   if [ \"$N\" -gt 0 ]; then" r@ write-line throw
    s\"     if [ ! -e \"$OUT_DIR\" ] && ! mkdir -p -- \"$OUT_DIR\"; then echo \"Error: cannot create artifact directory: $OUT_DIR\" >&2; AF=1; N=0" r@ write-line throw
    s\"     elif [ ! -d \"$OUT_DIR\" ]; then echo \"Error: artifact output path is not a directory: $OUT_DIR\" >&2; AF=1; N=0; fi" r@ write-line throw
    s\"   fi" r@ write-line throw
    s\"   I=0" r@ write-line throw
    s\"   while [ \"$I\" -lt \"$N\" ]; do" r@ write-line throw
    s\"     AN=$(jq -r --argjson i \"$I\" '(.artifacts // .result.artifacts)[$i].filename | if type == \"string\" and (explode | all(. >= 32 and . != 127)) and (contains(\"/\") | not) and (contains(\"\\\\\") | not) then . else \"\" end' \"$RESP_FILE\" 2>/dev/null)" r@ write-line throw
    s\"     AB=$(jq -r --argjson i \"$I\" '(.artifacts // .result.artifacts)[$i] | .content_base64 // .content // empty' \"$RESP_FILE\" 2>/dev/null)" r@ write-line throw
    s\"     I=$((I + 1))" r@ write-line throw
    s\"     AL=$(printf '%s' \"$AN\" | LC_ALL=C wc -c | tr -d ' ')" r@ write-line throw
    s\"     case $AN in ''|.|..|-*) AL=256 ;; esac" r@ write-line throw
    s\"     if [ \"$AL\" -gt 255 ]; then echo \"Warning: skipping artifact $I with unsafe filename\" >&2; AF=$((AF + 1)); continue; fi" r@ write-line throw
    s\"     if [ -z \"$AB\" ]; then echo \"Warning: skipping artifact $AN with no content\" >&2; AF=$((AF + 1)); continue; fi" r@ write-line throw
    s\"     AT=\"$OUT_DIR/$AN\"" r@ write-line throw
    s\"     if [ -L \"$AT\" ] || { [ -e \"$AT\" ] && [ ! -f \"$AT\" ]; }; then echo \"Error: refusing to write artifact through symlink or non-file: $AT\" >&2; AF=$((AF + 1)); continue; fi" r@ write-line throw
    s\"     ATMP=$(umask 077; mktemp \"$OUT_DIR/.un-artifact.XXXXXX\") || { AF=$((AF + 1)); continue; }" r@ write-line throw
    s\"     if printf '%s' \"$AB\" | base64 -d > \"$ATMP\" 2>/dev/null && chmod 700 -- \"$ATMP\" && mv -f -- \"$ATMP\" \"$AT\"; then echo \"Saved: $AT\" >&2" r@ write-line throw
    s\"     else rm -f -- \"$ATMP\"; echo \"Error: could not write artifact: $AT\" >&2; AF=$((AF + 1)); fi" r@ write-line throw
    s\"   done" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" rm -f \"$RESP_FILE\"" r@ write-line throw
    s\" if [ \"$EC\" != 0 ]; then exit $((EC >= 1 && EC <= 255 ? EC : 1)); fi" r@ write-line throw
    s\" if [ \"$AF\" -gt 0 ]; then exit 1; fi" r@ write-line throw
    s\" exit 0" r@ write-line throw
    r> close-file throw

    script-run
    last-rc @ (bye)
;

\ Execute a file asynchronously: POST /execute/async
: execute-async ( addr len -- )
    2dup file-status nip 0<> if
        s\" Error: File not found" stderr write-line drop
        2drop
        1 (bye)
    then

    2dup detect-language
    2dup 0 0 d= if
        2drop 2drop
        s\" Error: Unknown language" stderr write-line drop
        1 (bye)
    then

    get-api-key 2drop

    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" EXEC_LANG=" r@ write-file throw
    r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" FILE=" r@ write-file throw
    r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-network-init
    s\" BODY=$(jq -Rs --arg l \"$EXEC_LANG\" '{language: $l, code: ., ttl: 300}' < \"$FILE\")" r@ write-line throw
    s\" INPUT_FILES=''" r@ write-line throw
    1 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     -o|--output|-n|--network) [ $# -ge 2 ] && shift ;;" r@ write-line throw
    r@ write-input-file-cases
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" if [ -n \"$INPUT_FILES\" ]; then BODY=$(printf '%s' \"$BODY\" | jq -c --argjson f \"[$INPUT_FILES]\" '. + {input_files: $f}') || exit 1; fi" r@ write-line throw
    s\" BODY" r@ write-os
    s\" BODY" r@ write-network
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/execute/async:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/execute/async\" -H 'Content-Type: application/json' --un-auth --data-binary @-" r@ write-line throw
    r> close-file throw

    script-run
    last-rc @ (bye)
;

\ Get job status/result by ID: GET /jobs/ID
: job-get ( addr len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" JOB_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$JOB_ID\" job" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/jobs/$JOB_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/jobs/$JOB_ID\" --un-auth" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Cancel a running/pending job by ID: DELETE /jobs/ID
: job-cancel ( addr len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" JOB_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$JOB_ID\" job" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:DELETE:/jobs/$JOB_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X DELETE \"$UN_API/jobs/$JOB_ID\" --un-auth" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Handle jobs subcommand: jobs --get ID | jobs --cancel ID
: handle-jobs ( -- )
    sargc 3 < if
        s\" Usage: un.forth jobs --get ID | --cancel ID" stderr write-line drop
        1 (bye)
    then

    2 sarg 2dup s\" --get" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --get requires a job ID" stderr write-line drop
            1 (bye)
        then
        3 sarg
        dup 0= if
            2drop
            s\" Error: --get requires a job ID" stderr write-line drop
            1 (bye)
        then
        over c@ [char] - = if
            2drop
            s\" Error: --get requires a job ID" stderr write-line drop
            1 (bye)
        then
        job-get
        last-rc @ (bye)
    then

    2dup s\" --cancel" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --cancel requires a job ID" stderr write-line drop
            1 (bye)
        then
        3 sarg
        dup 0= if
            2drop
            s\" Error: --cancel requires a job ID" stderr write-line drop
            1 (bye)
        then
        over c@ [char] - = if
            2drop
            s\" Error: --cancel requires a job ID" stderr write-line drop
            1 (bye)
        then
        job-cancel
        last-rc @ (bye)
    then

    2drop
    s\" Usage: un.forth jobs --get ID | --cancel ID" stderr write-line drop
    1 (bye)
;

\ Session list
: session-list ( -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/sessions:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -X GET \"$UN_API/sessions\" --un-auth) || exit $?" r@ write-line throw
    s\" [ -n \"$RESP\" ] || { echo 'Error: empty response from API' >&2; exit 1; }; OUT=$(printf '%s' \"$RESP\" | jq -er '(.sessions // [])[] | \"\\(.id) \\(.shell) \\(.status) \\(.created_at)\"') || [ $? = 4 ] || { echo 'Error: invalid response from API' >&2; exit 1; }" r@ write-line throw
    s\" if [ -n \"$OUT\" ]; then printf '%s\\n' \"$OUT\"; else echo 'No active sessions'; fi" r@ write-line throw
    r> close-file throw
    script-run
;

\ Session kill
: session-kill ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SESSION_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SESSION_ID\" session" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:DELETE:/sessions/$SESSION_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X DELETE \"$UN_API/sessions/$SESSION_ID\" --un-auth >/dev/null && printf '\\033[32mSession terminated: %s\\033[0m\\n' \"$SESSION_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Session boost
: session-boost ( id-addr id-len vcpu-addr vcpu-len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SESSION_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SESSION_ID\" session" r@ write-line throw
    s\" BOOST_VCPU=" r@ write-file throw
    2dup 0 0 d= if
        2drop s\" ''" r@ write-file throw
    else
        r@ write-sh-quoted
    then
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" if [ -n \"$BOOST_VCPU\" ]; then case \"$BOOST_VCPU\" in [1-8]) ;; *) echo 'Error: vcpu must be between 1 and 8' >&2; exit 1 ;; esac; BODY=\"{\\\"vcpu\\\":$BOOST_VCPU}\"; else BODY='{}'; fi" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/sessions/$SESSION_ID/boost:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/sessions/$SESSION_ID/boost\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null && printf '\\033[32mSession boosted: %s\\033[0m\\n' \"$SESSION_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Session unboost
: session-unboost ( addr len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SESSION_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SESSION_ID\" session" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY='{}'" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/sessions/$SESSION_ID/unboost:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/sessions/$SESSION_ID/unboost\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null && printf '\\033[32mSession unboosted: %s\\033[0m\\n' \"$SESSION_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Session execute command (POST /sessions/ID/execute)
: session-execute ( id-addr id-len cmd-addr cmd-len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SESSION_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SESSION_ID\" session" r@ write-line throw
    s\" EXEC_CMD=" r@ write-file throw
    r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(jq -cn --arg c \"$EXEC_CMD\" '{language: \"bash\", code: $c}') || exit 1" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/sessions/$SESSION_ID/execute:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/sessions/$SESSION_ID/execute\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit 1" r@ write-line throw
    s\" JID=$(printf '%s\\n' \"$RESP\" | jq -r 'if (.stdout // .result.stdout) == null or .status == \"pending\" or .status == \"running\" or .status == \"queued\" then .job_id // empty else empty end' 2>/dev/null)" r@ write-line throw
    s\" if [ -n \"$JID\" ]; then" r@ write-line throw
    s\"   case $JID in *[!A-Za-z0-9_-]*) JID= ;; esac" r@ write-line throw
    s\"   if [ -z \"$JID\" ] || [ ${#JID} -gt 128 ]; then echo 'Error: server returned an invalid job id' >&2; exit 1; fi" r@ write-line throw
    s\"   D=1; W=0; ST=" r@ write-line throw
    s\"   while [ $W -lt 600 ]; do" r@ write-line throw
    s\"     sleep $D; W=$((W + D)); D=$((D * 2 > 5 ? 5 : D * 2))" r@ write-line throw
    s\"     TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$TIMESTAMP:GET:/jobs/$JID:\" | unsb_hmac)" r@ write-line throw
    s\"     R=$(curl -s \"$UN_API/jobs/$JID\" --un-auth) || continue" r@ write-line throw
    s\"     ST=$(printf '%s\\n' \"$R\" | jq -r '.status // empty' 2>/dev/null)" r@ write-line throw
    s\"     case $ST in completed|failed|timeout|cancelled) RESP=$R; break ;; esac" r@ write-line throw
    s\"   done" r@ write-line throw
    s\"   case $ST in completed|failed|timeout|cancelled) ;; *) echo \"Error: job $JID not finished after ${W}s\" >&2; exit 1 ;; esac" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" printf '%s\\n' \"$RESP\" | jq -j '.stdout // .result.stdout // empty'" r@ write-line throw
    s\" printf '%s\\n' \"$RESP\" | jq -j '.stderr // .result.stderr // empty' >&2" r@ write-line throw
    s\" EC=$(printf '%s\\n' \"$RESP\" | jq -r '.exit_code // .result.exit_code // 0' 2>/dev/null); case $EC in ''|-|*[!0-9-]*) EC=1 ;; esac" r@ write-line throw
    s\" if [ \"$EC\" = 0 ]; then case $(printf '%s\\n' \"$RESP\" | jq -r '.status // .result.status // empty' 2>/dev/null) in failed|timeout|cancelled) EC=1 ;; esac; fi" r@ write-line throw
    s\" if [ \"$EC\" -ne 0 ] 2>/dev/null; then [ \"$EC\" -gt 0 ] && [ \"$EC\" -le 255 ] || EC=1; exit \"$EC\"; fi" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Session freeze
: session-freeze ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SESSION_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SESSION_ID\" session" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/sessions/$SESSION_ID/freeze:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/sessions/$SESSION_ID/freeze\" --un-auth) || exit $?" r@ write-line throw
    s\" HTTP_CODE=$(printf '%s\\n' \"$RESP\" | tail -n1)" r@ write-line throw
    s\" RESP_BODY=$(printf '%s\\n' \"$RESP\" | sed '$d')" r@ write-line throw
    s\" case \"$HTTP_CODE\" in" r@ write-line throw
    s\"   2[0-9][0-9]) printf '\\033[32mSession frozen: %s\\033[0m\\n' \"$SESSION_ID\" ;;" r@ write-line throw
    s\"   *) printf '\\033[31mError: HTTP %s\\033[0m\\n' \"$HTTP_CODE\" >&2; [ -n \"$RESP_BODY\" ] && printf '%s\\n' \"$RESP_BODY\" >&2; exit 1 ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Session unfreeze
: session-unfreeze ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SESSION_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SESSION_ID\" session" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/sessions/$SESSION_ID/unfreeze:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/sessions/$SESSION_ID/unfreeze\" --un-auth) || exit $?" r@ write-line throw
    s\" HTTP_CODE=$(printf '%s\\n' \"$RESP\" | tail -n1)" r@ write-line throw
    s\" RESP_BODY=$(printf '%s\\n' \"$RESP\" | sed '$d')" r@ write-line throw
    s\" case \"$HTTP_CODE\" in" r@ write-line throw
    s\"   2[0-9][0-9]) printf '\\033[32mSession unfreezing: %s\\033[0m\\n' \"$SESSION_ID\" ;;" r@ write-line throw
    s\"   *) printf '\\033[31mError: HTTP %s\\033[0m\\n' \"$HTTP_CODE\" >&2; [ -n \"$RESP_BODY\" ] && printf '%s\\n' \"$RESP_BODY\" >&2; exit 1 ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service list
: service-list ( -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/services:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -X GET \"$UN_API/services\" --un-auth) || exit $?" r@ write-line throw
    s\" [ -n \"$RESP\" ] || { echo 'Error: empty response from API' >&2; exit 1; }; OUT=$(printf '%s' \"$RESP\" | jq -er '(.services // [])[] | \"\\(.id) \\(.name) \\(.status)\"') || [ $? = 4 ] || { echo 'Error: invalid response from API' >&2; exit 1; }" r@ write-line throw
    s\" if [ -n \"$OUT\" ]; then printf '%s\\n' \"$OUT\"; else echo 'No services'; fi" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service info
: service-info ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/services/$SERVICE_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/services/$SERVICE_ID\" --un-auth | jq ." r@ write-line throw
    r> close-file throw
    script-run
;

\ Service logs
: service-logs ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/services/$SERVICE_ID/logs:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/services/$SERVICE_ID/logs?all=true\" --un-auth | jq -r '.log // .logs // empty'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service tail (last 9000 lines, server default)
: service-tail ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/services/$SERVICE_ID/logs:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/services/$SERVICE_ID/logs\" --un-auth | jq -r '.log // .logs // empty'" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service sleep
: service-sleep ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/freeze:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X POST \"$UN_API/services/$SERVICE_ID/freeze\" --un-auth >/dev/null && printf '\\033[32mService frozen: %s\\033[0m\\n' \"$SERVICE_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service wake
: service-wake ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/unfreeze:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X POST \"$UN_API/services/$SERVICE_ID/unfreeze\" --un-auth >/dev/null && printf '\\033[32mService unfreezing: %s\\033[0m\\n' \"$SERVICE_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service destroy
: service-destroy ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:DELETE:/services/$SERVICE_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X DELETE \"$UN_API/services/$SERVICE_ID\" --un-auth)" r@ write-line throw
    s\" HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" BODY=$(echo \"$RESP\" | sed '$d')" r@ write-line throw
    s\" if [ \"$HTTP_CODE\" = \"428\" ]; then" r@ write-line throw
    s\"   CHALLENGE_ID=$(printf '%s' \"$BODY\" | jq -r '.challenge_id // empty')" r@ write-line throw
    s\"   echo -e '\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m' >&2" r@ write-line throw
    s\"   if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin is not a terminal; re-run interactively' >&2; exit 1; fi" r@ write-line throw
    s\"   echo -n 'Enter OTP: ' >&2" r@ write-line throw
    s\"   read OTP" r@ write-line throw
    s\"   if [ -z \"$OTP\" ]; then echo 'Error: Operation cancelled' >&2; exit 1; fi" r@ write-line throw
    s\"   TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"   MESSAGE=\"$TIMESTAMP:DELETE:/services/$SERVICE_ID:\"" r@ write-line throw
    s\"   SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"   RESP=$(curl -s -w '\\n%{http_code}' -X DELETE \"$UN_API/services/$SERVICE_ID\" --un-auth --un-sudo \"$OTP\" \"$CHALLENGE_ID\")" r@ write-line throw
    s\"   HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" case \"$HTTP_CODE\" in 2[0-9][0-9])" r@ write-line throw
    s\"   printf '\\033[32mService destroyed: %s\\033[0m\\n' \"$SERVICE_ID\"" r@ write-line throw
    s\"   ;;" r@ write-line throw
    2drop
    s\" *)" r@ write-line throw
    s\"   echo -e \"\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m\" >&2" r@ write-line throw
    s\"   echo \"$BODY\" >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\"   ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service lock
: service-lock ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/lock:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X POST \"$UN_API/services/$SERVICE_ID/lock\" --un-auth >/dev/null && printf '\\033[32mService locked: %s\\033[0m\\n' \"$SERVICE_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service unlock
: service-unlock ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/unlock:{}\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/services/$SERVICE_ID/unlock\" --un-auth -H 'Content-Type: application/json' -d '{}')" r@ write-line throw
    s\" HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" BODY=$(echo \"$RESP\" | sed '$d')" r@ write-line throw
    s\" if [ \"$HTTP_CODE\" = \"428\" ]; then" r@ write-line throw
    s\"   CHALLENGE_ID=$(printf '%s' \"$BODY\" | jq -r '.challenge_id // empty')" r@ write-line throw
    s\"   echo -e '\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m' >&2" r@ write-line throw
    s\"   if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin is not a terminal; re-run interactively' >&2; exit 1; fi" r@ write-line throw
    s\"   echo -n 'Enter OTP: ' >&2" r@ write-line throw
    s\"   read OTP" r@ write-line throw
    s\"   if [ -z \"$OTP\" ]; then echo 'Error: Operation cancelled' >&2; exit 1; fi" r@ write-line throw
    s\"   TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"   MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/unlock:{}\"" r@ write-line throw
    s\"   SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"   RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/services/$SERVICE_ID/unlock\" --un-auth -H 'Content-Type: application/json' --un-sudo \"$OTP\" \"$CHALLENGE_ID\" -d '{}')" r@ write-line throw
    s\"   HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" case \"$HTTP_CODE\" in 2[0-9][0-9])" r@ write-line throw
    s\"   printf '\\033[32mService unlocked: %s\\033[0m\\n' \"$SERVICE_ID\"" r@ write-line throw
    s\"   ;;" r@ write-line throw
    2drop
    s\" *)" r@ write-line throw
    s\"   echo -e \"\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m\" >&2" r@ write-line throw
    s\"   echo \"$BODY\" >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\"   ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service resize
: service-resize ( service-id-addr service-id-len vcpu-addr vcpu-len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" VCPU=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" case $VCPU in ''|*[!0-9]*) echo -e '\\x1b[31mError: --vcpu must be between 1 and 8\\x1b[0m' >&2; exit 1 ;; esac" r@ write-line throw
    s\" if [ \"$VCPU\" -lt 1 ] || [ \"$VCPU\" -gt 8 ]; then" r@ write-line throw
    s\"   echo -e '\\x1b[31mError: --vcpu must be between 1 and 8\\x1b[0m' >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" VCPU=$((10#$VCPU)); RAM=$((VCPU * 2))" r@ write-line throw
    s\" BODY='{\"vcpu\":'$VCPU'}'" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:PATCH:/services/$SERVICE_ID:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X PATCH \"$UN_API/services/$SERVICE_ID\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null && echo -e \"\\x1b[32mService resized to $VCPU vCPU, $RAM GB RAM\\x1b[0m\"" r@ write-line throw
    r> close-file throw
    2drop 2drop \ clean up the stack
    script-run
;

\ Service redeploy (re-run bootstrap in place, optional --bootstrap / --bootstrap-file)
: service-redeploy ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BOOTSTRAP=''; BOOTSTRAP_FILE=''; INPUT_FILES=''" r@ write-line throw
    4 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --bootstrap)" r@ write-line throw
    s\"       if [ $# -lt 2 ]; then echo 'Error: --bootstrap requires a value' >&2; exit 1; fi" r@ write-line throw
    s\"       shift; BOOTSTRAP=$1 ;;" r@ write-line throw
    s\"     --bootstrap=*) BOOTSTRAP=${1#--bootstrap=} ;;" r@ write-line throw
    s\"     --bootstrap-file)" r@ write-line throw
    s\"       if [ $# -lt 2 ]; then echo 'Error: --bootstrap-file requires a path' >&2; exit 1; fi" r@ write-line throw
    s\"       shift; BOOTSTRAP_FILE=$1 ;;" r@ write-line throw
    s\"     --bootstrap-file=*) BOOTSTRAP_FILE=${1#--bootstrap-file=} ;;" r@ write-line throw
    r@ write-input-file-cases
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" BODY=$(jq -cn --arg b \"$BOOTSTRAP\" 'if $b != \"\" then {bootstrap: $b} else {} end') || exit 1" r@ write-line throw
    s\" if [ -n \"$BOOTSTRAP_FILE\" ]; then" r@ write-line throw
    s\"   [ ! -f \"$BOOTSTRAP_FILE\" ] && printf '\\033[31mError: Bootstrap file not found: %s\\033[0m\\n' \"$BOOTSTRAP_FILE\" >&2 && exit 1" r@ write-line throw
    s\"   BODY=$(printf '%s' \"$BODY\" | jq -c --rawfile bc \"$BOOTSTRAP_FILE\" '. + {bootstrap_content: $bc}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" if [ -n \"$INPUT_FILES\" ]; then" r@ write-line throw
    s\"   BODY=$(printf '%s' \"$BODY\" | jq -c --argjson f \"[$INPUT_FILES]\" '. + {input_files: $f}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/redeploy:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(printf '%s' \"$BODY\" | curl -s -w '\\n%{http_code}' -X POST \"$UN_API/services/$SERVICE_ID/redeploy\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit $?" r@ write-line throw
    s\" HTTP_CODE=$(printf '%s\\n' \"$RESP\" | tail -n1)" r@ write-line throw
    s\" RESP_BODY=$(printf '%s\\n' \"$RESP\" | sed '$d')" r@ write-line throw
    s\" case \"$HTTP_CODE\" in" r@ write-line throw
    s\"   2[0-9][0-9]) printf '\\033[32mService redeployed: %s\\033[0m\\n' \"$SERVICE_ID\" ;;" r@ write-line throw
    s\"   *) printf '\\033[31mError: HTTP %s\\033[0m\\n' \"$HTTP_CODE\" >&2; [ -n \"$RESP_BODY\" ] && printf '%s\\n' \"$RESP_BODY\" >&2; exit 1 ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service env status
: service-env-status ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/services/$SERVICE_ID/env:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/services/$SERVICE_ID/env\" --un-auth | jq ." r@ write-line throw
    r> close-file throw
    script-run
;

\ Service env set (with -e and --env-file support via shell script)
: service-env-set ( -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" SERVICE_ID=" r@ write-file throw
    4 sarg r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    5 r@ write-set-args
    s\" ENV_CONTENT=''; ENV_FILE=''" r@ write-line throw
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     -e|--env) shift; VAL=${1-}" r@ write-line throw
    s\"       if [ -n \"$ENV_CONTENT\" ]; then ENV_CONTENT=\"$ENV_CONTENT\"$'\\n'\"$VAL\"; else ENV_CONTENT=$VAL; fi ;;" r@ write-line throw
    s\"     --env-file) shift; ENV_FILE=${1-} ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" if [ -n \"$ENV_FILE\" ] && [ -f \"$ENV_FILE\" ]; then" r@ write-line throw
    s\"   while IFS= read -r line || [ -n \"$line\" ]; do" r@ write-line throw
    s\"     case \"$line\" in \"#\"*|\"\") continue ;; esac" r@ write-line throw
    s\"     if [ -n \"$ENV_CONTENT\" ]; then ENV_CONTENT=\"$ENV_CONTENT\"$'\\n'\"$line\"; else ENV_CONTENT=$line; fi" r@ write-line throw
    s\"   done < \"$ENV_FILE\"" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" if [ -z \"$ENV_CONTENT\" ]; then echo -e '\\x1b[31mError: No environment variables to set\\x1b[0m' >&2; exit 1; fi" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:PUT:/services/$SERVICE_ID/env:$ENV_CONTENT\"" r@ write-line throw
    s\" SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$ENV_CONTENT\" | curl -s -X PUT \"$UN_API/services/$SERVICE_ID/env\" --un-auth -H 'Content-Type: text/plain' --data-binary @- | jq ." r@ write-line throw
    r> close-file throw
    script-run
;

\ Service env export
: service-env-export ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/env/export:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X POST \"$UN_API/services/$SERVICE_ID/env/export\" --un-auth | jq -r '.env // .content // empty'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service env delete
: service-env-delete ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:DELETE:/services/$SERVICE_ID/env:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X DELETE \"$UN_API/services/$SERVICE_ID/env\" --un-auth >/dev/null && printf '\\033[32mVault deleted for: %s\\033[0m\\n' \"$SERVICE_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service dump bootstrap
: service-dump-bootstrap ( service-id-addr service-id-len file-addr file-len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" echo \"Fetching bootstrap script from $SERVICE_ID...\" >&2" r@ write-line throw
    s\" BODY='{\"command\":\"cat /tmp/bootstrap.sh\"}'" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/execute:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/services/$SERVICE_ID/execute\" -H 'Content-Type: application/json' --un-auth --data-binary @-)" r@ write-line throw
    \ An async run answers HTTP 202 {job_id} with no stdout: poll GET
    \ /jobs/ID (signed like every GET) with a 1,2,4,5,5.. s backoff until a
    \ terminal status, giving up loudly after 600 s
    s\" JID=$(printf '%s\\n' \"$RESP\" | jq -r 'select((.stdout // .result.stdout) == null) | .job_id // empty' 2>/dev/null)" r@ write-line throw
    s\" if [ -n \"$JID\" ]; then" r@ write-line throw
    s\"   case $JID in *[!A-Za-z0-9_-]*) JID= ;; esac" r@ write-line throw
    s\"   if [ -z \"$JID\" ] || [ ${#JID} -gt 128 ]; then echo 'Error: server returned an invalid job id' >&2; exit 1; fi" r@ write-line throw
    s\"   D=1; W=0; ST=" r@ write-line throw
    s\"   while [ $W -lt 600 ]; do" r@ write-line throw
    s\"     sleep $D; W=$((W + D)); D=$((D * 2 > 5 ? 5 : D * 2))" r@ write-line throw
    s\"     TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$TIMESTAMP:GET:/jobs/$JID:\" | unsb_hmac)" r@ write-line throw
    s\"     R=$(curl -s \"$UN_API/jobs/$JID\" --un-auth) || continue" r@ write-line throw
    s\"     ST=$(printf '%s\\n' \"$R\" | jq -r '.status // empty' 2>/dev/null)" r@ write-line throw
    s\"     case $ST in completed|failed|timeout|cancelled) RESP=$R; break ;; esac" r@ write-line throw
    s\"   done" r@ write-line throw
    s\"   case $ST in completed|failed|timeout|cancelled) ;; *) echo \"Error: job $JID not finished after ${W}s\" >&2; exit 1 ;; esac" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" EC=$(printf '%s\\n' \"$RESP\" | jq -r '.exit_code // .result.exit_code // 0' 2>/dev/null); case $EC in ''|*[!0-9]*) EC=1 ;; esac" r@ write-line throw
    s\" if [ \"$EC\" = 0 ]; then case $(printf '%s\\n' \"$RESP\" | jq -r '.status // .result.status // empty' 2>/dev/null) in failed|timeout|cancelled) EC=1 ;; esac; fi" r@ write-line throw
    s\" if [ \"$EC\" != 0 ]; then echo \"Error: Failed to fetch bootstrap (exit $EC)\" >&2; exit 1; fi" r@ write-line throw
    s\" STDOUT=$(echo \"$RESP\" | jq -r '.stdout // .result.stdout // empty')" r@ write-line throw
    s\" if [ -n \"$STDOUT\" ]; then" r@ write-line throw
    2dup 0 0 d= if
        \ No file specified, print to stdout
        2drop
        s\"   echo \"$STDOUT\"" r@ write-line throw
    else
        \ File specified, save to file
        s\"   DUMP_FILE=" r@ write-file throw
        r@ write-sh-quoted
        s\" \n" r@ write-file throw
        s\"   if [ -L \"$DUMP_FILE\" ]; then echo \"Error: refusing to write through symlink: $DUMP_FILE\" >&2; exit 1; fi" r@ write-line throw
        s\"   DUMP_TMP=$(umask 077; mktemp \"$(dirname -- \"$DUMP_FILE\")/.un-bootstrap.XXXXXX\") || exit 1" r@ write-line throw
        s\"   if chmod 700 -- \"$DUMP_TMP\" && printf '%s\\n' \"$STDOUT\" > \"$DUMP_TMP\" && mv -f -- \"$DUMP_TMP\" \"$DUMP_FILE\"; then echo \"Bootstrap saved to $DUMP_FILE\"; else rm -f -- \"$DUMP_TMP\"; echo \"Error: could not write $DUMP_FILE\" >&2; exit 1; fi" r@ write-line throw
    then
    s\" else" r@ write-line throw
    s\"   echo -e '\\x1b[31mError: Failed to fetch bootstrap\\x1b[0m' >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    r> close-file throw
    2drop \ service id
    script-run
;

\ Service execute command
: service-execute ( id-addr id-len cmd-addr cmd-len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SERVICE_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" EXEC_CMD=" r@ write-file throw
    r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(jq -cn --arg c \"$EXEC_CMD\" '{command: $c}') || exit 1" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/execute:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/services/$SERVICE_ID/execute\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit 1" r@ write-line throw
    s\" JID=$(printf '%s\\n' \"$RESP\" | jq -r 'if (.stdout // .result.stdout) == null or .status == \"pending\" or .status == \"running\" or .status == \"queued\" then .job_id // empty else empty end' 2>/dev/null)" r@ write-line throw
    s\" if [ -n \"$JID\" ]; then" r@ write-line throw
    s\"   case $JID in *[!A-Za-z0-9_-]*) JID= ;; esac" r@ write-line throw
    s\"   if [ -z \"$JID\" ] || [ ${#JID} -gt 128 ]; then echo 'Error: server returned an invalid job id' >&2; exit 1; fi" r@ write-line throw
    s\"   D=1; W=0; ST=" r@ write-line throw
    s\"   while [ $W -lt 600 ]; do" r@ write-line throw
    s\"     sleep $D; W=$((W + D)); D=$((D * 2 > 5 ? 5 : D * 2))" r@ write-line throw
    s\"     TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$TIMESTAMP:GET:/jobs/$JID:\" | unsb_hmac)" r@ write-line throw
    s\"     R=$(curl -s \"$UN_API/jobs/$JID\" --un-auth) || continue" r@ write-line throw
    s\"     ST=$(printf '%s\\n' \"$R\" | jq -r '.status // empty' 2>/dev/null)" r@ write-line throw
    s\"     case $ST in completed|failed|timeout|cancelled) RESP=$R; break ;; esac" r@ write-line throw
    s\"   done" r@ write-line throw
    s\"   case $ST in completed|failed|timeout|cancelled) ;; *) echo \"Error: job $JID not finished after ${W}s\" >&2; exit 1 ;; esac" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" printf '%s\\n' \"$RESP\" | jq -j '.stdout // .result.stdout // empty'" r@ write-line throw
    s\" printf '%s\\n' \"$RESP\" | jq -j '.stderr // .result.stderr // empty' >&2" r@ write-line throw
    s\" EC=$(printf '%s\\n' \"$RESP\" | jq -r '.exit_code // .result.exit_code // 0' 2>/dev/null); case $EC in ''|-|*[!0-9-]*) EC=1 ;; esac" r@ write-line throw
    s\" if [ \"$EC\" = 0 ]; then case $(printf '%s\\n' \"$RESP\" | jq -r '.status // .result.status // empty' 2>/dev/null) in failed|timeout|cancelled) EC=1 ;; esac; fi" r@ write-line throw
    s\" if [ \"$EC\" -ne 0 ] 2>/dev/null; then [ \"$EC\" -gt 0 ] && [ \"$EC\" -le 255 ] || EC=1; exit \"$EC\"; fi" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service auto-unfreeze: PATCH /services/ID {"unfreeze_on_demand": true|false}
\ (--auto-unfreeze ID / --no-auto-unfreeze ID); flag is our literal true/false
: service-set-uod ( id-addr id-len flag-addr flag-len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" UOD=" r@ write-file throw
    r@ write-file throw
    s\" \n" r@ write-file throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(jq -cn --argjson u \"$UOD\" '{unfreeze_on_demand: $u}') || exit 1" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:PATCH:/services/$SERVICE_ID:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X PATCH \"$UN_API/services/$SERVICE_ID\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null || exit $?" r@ write-line throw
    s\" printf '\\033[32mService unfreeze_on_demand set to %s: %s\\033[0m\\n' \"$UOD\" \"$SERVICE_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Service show-freeze-page: PATCH /services/ID {"show_freeze_page": true|false}
\ (--show-freeze-page ID / --no-show-freeze-page ID); flag is our literal true/false
: service-set-freeze-page ( id-addr id-len flag-addr flag-len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SFP=" r@ write-file throw
    r@ write-file throw
    s\" \n" r@ write-file throw
    s\" SERVICE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(jq -cn --argjson s \"$SFP\" '{show_freeze_page: $s}') || exit 1" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:PATCH:/services/$SERVICE_ID:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X PATCH \"$UN_API/services/$SERVICE_ID\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null || exit $?" r@ write-line throw
    s\" printf '\\033[32mService show_freeze_page set to %s: %s\\033[0m\\n' \"$SFP\" \"$SERVICE_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

create uod-buf 8 allot
variable uod-buf-len

\ Strictly validate case-insensitive true|1 vs false|0 for --set-unfreeze-on-demand
: parse-uod-bool ( addr len -- flag-addr flag-len )
    dup 0= over 5 > or if
        2drop
        s\" Error: --set-unfreeze-on-demand requires true/false or 1/0" stderr write-line drop
        1 (bye)
    then
    dup uod-buf-len !
    0 ?do
        dup i + c@ dup [char] A [char] Z 1+ within if 32 + then
        uod-buf i + c!
    loop
    drop
    uod-buf uod-buf-len @ 2dup s\" true" compare 0=
    -rot s\" 1" compare 0= or if
        s\" true" exit
    then
    uod-buf uod-buf-len @ 2dup s\" false" compare 0=
    -rot s\" 0" compare 0= or if
        s\" false" exit
    then
    s\" Error: --set-unfreeze-on-demand requires true/false or 1/0" stderr write-line drop
    1 (bye)
;

\ Service custom domains: PUT /services/ID/domains
\ Handles --add-domain ID --domains D, --remove-domain ID --domains D, --set-domains ID --domains D
: service-domains-update ( -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" FLAG=''; WIRE_KEY=''; SERVICE_ID=''; DOMAINS=''; HAS_DOMAINS=0" r@ write-line throw
    2 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --add-domain|--remove-domain|--set-domains)" r@ write-line throw
    s\"       FLAG=\"$1\"" r@ write-line throw
    s\"       if [ $# -lt 2 ] || [ -z \"$2\" ] || [ \"${2#-}\" != \"$2\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: %s requires a service ID\\033[0m\\n' \"$FLAG\" >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       SERVICE_ID=\"$2\"" r@ write-line throw
    s\"       case \"$FLAG\" in" r@ write-line throw
    s\"         --add-domain) WIRE_KEY=add ;;" r@ write-line throw
    s\"         --remove-domain) WIRE_KEY=remove ;;" r@ write-line throw
    s\"         --set-domains) WIRE_KEY=custom_domains ;;" r@ write-line throw
    s\"       esac" r@ write-line throw
    s\"       shift 2 ;;" r@ write-line throw
    s\"     --domains)" r@ write-line throw
    s\"       if [ $# -lt 2 ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --domains requires a value\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       DOMAINS=\"$2\"; HAS_DOMAINS=1; shift 2 ;;" r@ write-line throw
    s\"     *) shift ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\" done" r@ write-line throw
    s\" if [ -z \"$FLAG\" ]; then printf '\\033[31mError: --domains requires --add-domain, --remove-domain, --set-domains, or --name\\033[0m\\n' >&2; exit 1; fi" r@ write-line throw
    s\" if [ \"$HAS_DOMAINS\" != \"1\" ]; then printf '\\033[31mError: --domains required with %s\\033[0m\\n' \"$FLAG\" >&2; exit 1; fi" r@ write-line throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" BODY=$(jq -cn --arg k \"$WIRE_KEY\" --arg d \"$DOMAINS\" '($d | split(\",\") | map(gsub(\"^[[:space:]]+|[[:space:]]+$\"; \"\")) | map(select(length > 0))) as $arr | if ($k == \"add\" or $k == \"remove\") and ($arr | length) == 0 then error(\"empty\") else {($k): $arr} end' 2>/dev/null) || { printf '\\033[31mError: --domains must contain at least one domain\\033[0m\\n' >&2; exit 1; }" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:PUT:/services/$SERVICE_ID/domains:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X PUT \"$UN_API/services/$SERVICE_ID/domains\" -H 'Content-Type: application/json' --un-auth --data-binary @- || exit $?" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service fork: POST /services/ID/fork
\ Handles --fork ID [--name NAME] [--ports PORTS] [-v|--vcpu N] [-n|--network MODE] [--no-start] [--json]
: service-fork ( -- )
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    r@ write-network-init
    s\" SERVICE_ID=''; FORK_NAME=''; FORK_PORTS=''; HAS_PORTS=0; FORK_VCPU=''; NO_START=0; AS_JSON=0" r@ write-line throw
    2 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --fork)" r@ write-line throw
    s\"       if [ $# -lt 2 ] || [ -z \"$2\" ] || [ \"${2#-}\" != \"$2\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --fork requires a service ID\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       SERVICE_ID=\"$2\"; shift 2 ;;" r@ write-line throw
    s\"     --fork=*)" r@ write-line throw
    s\"       SERVICE_ID=\"${1#--fork=}\"" r@ write-line throw
    s\"       if [ -z \"$SERVICE_ID\" ] || [ \"${SERVICE_ID#-}\" != \"$SERVICE_ID\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --fork requires a service ID\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       shift ;;" r@ write-line throw
    s\"     --name) if [ $# -lt 2 ]; then printf '\\033[31mError: --name requires a value\\033[0m\\n' >&2; exit 1; fi; FORK_NAME=\"$2\"; shift 2 ;;" r@ write-line throw
    s\"     --name=*) FORK_NAME=\"${1#--name=}\"; shift ;;" r@ write-line throw
    s\"     --ports) if [ $# -lt 2 ]; then printf '\\033[31mError: --ports requires a value\\033[0m\\n' >&2; exit 1; fi; FORK_PORTS=\"$2\"; HAS_PORTS=1; shift 2 ;;" r@ write-line throw
    s\"     --ports=*) FORK_PORTS=\"${1#--ports=}\"; HAS_PORTS=1; shift ;;" r@ write-line throw
    s\"     -v|--vcpu) if [ $# -lt 2 ]; then printf '\\033[31mError: %s requires an integer 1-8\\033[0m\\n' \"$1\" >&2; exit 1; fi; FORK_VCPU=\"$2\"; shift 2 ;;" r@ write-line throw
    s\"     --vcpu=*) FORK_VCPU=\"${1#--vcpu=}\"; shift ;;" r@ write-line throw
    s\"     -n|--network) if [ $# -lt 2 ]; then printf '\\033[31mError: -n/--network requires a value: zerotrust or semitrusted\\033[0m\\n' >&2; exit 1; fi; UN_NETWORK=\"$2\"; case \"$UN_NETWORK\" in zerotrust|semitrusted) ;; *) printf '\\033[31mError: invalid network mode %s (expected zerotrust or semitrusted)\\033[0m\\n' \"$UN_NETWORK\" >&2; exit 1 ;; esac; shift 2 ;;" r@ write-line throw
    s\"     --network=*) UN_NETWORK=\"${1#--network=}\"; case \"$UN_NETWORK\" in zerotrust|semitrusted) ;; *) printf '\\033[31mError: invalid network mode %s (expected zerotrust or semitrusted)\\033[0m\\n' \"$UN_NETWORK\" >&2; exit 1 ;; esac; shift ;;" r@ write-line throw
    s\"     --no-start) NO_START=1; shift ;;" r@ write-line throw
    s\"     --json) AS_JSON=1; shift ;;" r@ write-line throw
    s\"     *) shift ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\" done" r@ write-line throw
    s\" if [ -z \"$SERVICE_ID\" ]; then printf '\\033[31mError: --fork requires a service ID\\033[0m\\n' >&2; exit 1; fi" r@ write-line throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\" if [ -n \"$FORK_VCPU\" ]; then case \"$FORK_VCPU\" in [1-8]) ;; *) printf '\\033[31mError: invalid --vcpu %s (expected integer 1-8)\\033[0m\\n' \"$FORK_VCPU\" >&2; exit 1 ;; esac; fi" r@ write-line throw
    s\" if [ -n \"$UN_NETWORK\" ] && [ \"$UN_NETWORK\" != \"zerotrust\" ] && [ \"$UN_NETWORK\" != \"semitrusted\" ]; then printf '\\033[31mError: invalid --network %s (expected zerotrust or semitrusted)\\033[0m\\n' \"$UN_NETWORK\" >&2; exit 1; fi" r@ write-line throw
    s\" BODY=$(jq -cn --arg name \"$FORK_NAME\" --arg ports \"$FORK_PORTS\" --arg has_ports \"$HAS_PORTS\" --arg vcpu \"$FORK_VCPU\" --arg net \"$UN_NETWORK\" --arg no_start \"$NO_START\" '{} + (if $name != \"\" then {name: $name} else {} end) + (if $has_ports == \"1\" then {ports: ($ports | split(\",\") | map(gsub(\"^[[:space:]]+|[[:space:]]+$\"; \"\")) | if length == 0 or any(. == \"\" or (test(\"^[0-9]{1,5}$\") | not) or (tonumber < 1) or (tonumber > 65535)) then error(\"bad_ports\") else map(tonumber) end)} else {} end) + (if $vcpu != \"\" then {vcpu: ($vcpu | tonumber)} else {} end) + (if $net != \"\" then {network_mode: $net} else {} end) + (if $no_start == \"1\" then {\"start\": false} else {} end)' 2>/dev/null) || { printf '\\033[31mError: invalid --ports value (expected comma-separated integers 1-65535)\\033[0m\\n' >&2; exit 1; }" r@ write-line throw
    r@ write-sk
    s\" if [ " r@ write-file throw  idx-str r@ write-file throw
    s\"  -ge 0 ]; then R=$(unsb_csv " r@ write-file throw  idx-str r@ write-file throw
    s\" ); PUBLIC_KEY=${R%%,*}; else PUBLIC_KEY=${UNSANDBOX_PUBLIC_KEY:-$UNSANDBOX_API_KEY}; fi" r@ write-line throw
    s\" if [ -z \"$PUBLIC_KEY\" ]; then printf '\\033[31mError: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set\\033[0m\\n' >&2; exit 1; fi" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services/$SERVICE_ID/fork:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(printf '%s' \"$BODY\" | curl -s -w '\\n%{http_code}' -X POST \"$UN_API/services/$SERVICE_ID/fork\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit $?" r@ write-line throw
    s\" HTTP_CODE=$(printf '%s\\n' \"$RESP\" | tail -n1)" r@ write-line throw
    s\" RESP_BODY=$(printf '%s\\n' \"$RESP\" | sed '$d')" r@ write-line throw
    s\" case \"$HTTP_CODE\" in" r@ write-line throw
    s\"   2[0-9][0-9])" r@ write-line throw
    s\"     if [ \"$AS_JSON\" = \"1\" ]; then printf '%s\\n' \"$RESP_BODY\";" r@ write-line throw
    s\"     else" r@ write-line throw
    s\"       NEW_ID=$(printf '%s' \"$RESP_BODY\" | jq -r '.id // .service_id // empty' 2>/dev/null)" r@ write-line throw
    s\"       printf '\\033[32mService forked: %s\\033[0m\\n' \"$NEW_ID\"" r@ write-line throw
    s\"       for fld in 'name:Name' 'forked_from:Forked from' 'url:URL' 'status:Status'; do" r@ write-line throw
    s\"         k=${fld%%:*}; lbl=${fld#*:}; v=$(printf '%s' \"$RESP_BODY\" | jq -r --arg k \"$k\" '.[$k] // empty' 2>/dev/null)" r@ write-line throw
    s\"         [ -n \"$v\" ] && printf '%s: %s\\n' \"$lbl\" \"$v\"" r@ write-line throw
    s\"       done" r@ write-line throw
    s\"     fi ;;" r@ write-line throw
    s\"   *) printf '\\033[31mError: HTTP %s\\033[0m\\n' \"$HTTP_CODE\" >&2; [ -n \"$RESP_BODY\" ] && printf '%s\\n' \"$RESP_BODY\" >&2; exit 1 ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service cron: GET/PUT/DELETE /services/ID/cron
\ Handles --cron ID, --cron-set ID SCHEDULE COMMAND [--max-unattended N], --cron-sync ID [--max-unattended N], --cron-clear ID
: service-cron ( -- )
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" CRON_MODE=''; SERVICE_ID=''; CRON_SCHED=''; CRON_CMD=''; MAX_UNATT=''; HAS_MAX_UNATT=0; AS_JSON=0; EXCL_COUNT=0" r@ write-line throw
    2 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --cron)" r@ write-line throw
    s\"       if [ $# -lt 2 ] || [ -z \"$2\" ] || [ \"${2#-}\" != \"$2\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --cron requires a service ID\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       EXCL_COUNT=$((EXCL_COUNT + 1)); CRON_MODE=get; SERVICE_ID=\"$2\"; shift 2 ;;" r@ write-line throw
    s\"     --cron-set)" r@ write-line throw
    s\"       if [ $# -lt 4 ] || [ -z \"$2\" ] || [ \"${2#-}\" != \"$2\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --cron-set requires <service_id> <schedule> <command>\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       EXCL_COUNT=$((EXCL_COUNT + 1)); CRON_MODE=set; SERVICE_ID=\"$2\"; CRON_SCHED=\"$3\"; CRON_CMD=\"$4\"; shift 4 ;;" r@ write-line throw
    s\"     --cron-sync)" r@ write-line throw
    s\"       if [ $# -lt 2 ] || [ -z \"$2\" ] || [ \"${2#-}\" != \"$2\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --cron-sync requires a service ID\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       EXCL_COUNT=$((EXCL_COUNT + 1)); CRON_MODE=sync; SERVICE_ID=\"$2\"; shift 2 ;;" r@ write-line throw
    s\"     --cron-clear)" r@ write-line throw
    s\"       if [ $# -lt 2 ] || [ -z \"$2\" ] || [ \"${2#-}\" != \"$2\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --cron-clear requires a service ID\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       EXCL_COUNT=$((EXCL_COUNT + 1)); CRON_MODE=clear; SERVICE_ID=\"$2\"; shift 2 ;;" r@ write-line throw
    s\"     --max-unattended)" r@ write-line throw
    s\"       if [ $# -lt 2 ] || [ -z \"$2\" ]; then" r@ write-line throw
    s\"         printf '\\033[31mError: --max-unattended requires an integer 1-100\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"       fi" r@ write-line throw
    s\"       MAX_UNATT=\"$2\"; HAS_MAX_UNATT=1; shift 2 ;;" r@ write-line throw
    s\"     --max-unattended=*)" r@ write-line throw
    s\"       MAX_UNATT=\"${1#--max-unattended=}\"; HAS_MAX_UNATT=1; shift ;;" r@ write-line throw
    s\"     --json) AS_JSON=1; shift ;;" r@ write-line throw
    s\"     --fork) EXCL_COUNT=$((EXCL_COUNT + 1)); shift ;;" r@ write-line throw
    s\"     --no-start) printf '\\033[31mError: --no-start applies to --fork\\033[0m\\n' >&2; exit 1 ;;" r@ write-line throw
    s\"     *) shift ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\" done" r@ write-line throw
    s\" if [ \"$EXCL_COUNT\" -gt 1 ]; then printf '\\033[31mError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified\\033[0m\\n' >&2; exit 1; fi" r@ write-line throw
    s\" if [ \"$HAS_MAX_UNATT\" = \"1\" ]; then" r@ write-line throw
    s\"   if [ \"$CRON_MODE\" != \"set\" ] && [ \"$CRON_MODE\" != \"sync\" ]; then" r@ write-line throw
    s\"     printf '\\033[31mError: --max-unattended applies only to --cron-set or --cron-sync\\033[0m\\n' >&2; exit 1" r@ write-line throw
    s\"   fi" r@ write-line throw
    s\"   if ! [[ \"$MAX_UNATT\" =~ ^[0-9]+$ ]] || [ \"$MAX_UNATT\" -lt 1 ] || [ \"$MAX_UNATT\" -gt 100 ]; then" r@ write-line throw
    s\"     printf '\\033[31mError: --max-unattended requires an integer 1-100, got: %s\\033[0m\\n' \"$MAX_UNATT\" >&2; exit 1" r@ write-line throw
    s\"   fi" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" if [ \"$CRON_MODE\" = \"set\" ]; then" r@ write-line throw
    s\"   if [ -z \"${CRON_SCHED//[[:space:]]/}\" ]; then printf '\\033[31mError: --cron-set schedule must not be empty\\033[0m\\n' >&2; exit 1; fi" r@ write-line throw
    s\"   if [ -z \"${CRON_CMD//[[:space:]]/}\" ]; then printf '\\033[31mError: --cron-set command must not be empty\\033[0m\\n' >&2; exit 1; fi" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    r@ write-sk
    s\" if [ " r@ write-file throw  idx-str r@ write-file throw
    s\"  -ge 0 ]; then R=$(unsb_csv " r@ write-file throw  idx-str r@ write-file throw
    s\" ); PUBLIC_KEY=${R%%,*}; else PUBLIC_KEY=${UNSANDBOX_PUBLIC_KEY:-$UNSANDBOX_API_KEY}; fi" r@ write-line throw
    s\" if [ -z \"$PUBLIC_KEY\" ]; then printf '\\033[31mError: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set\\033[0m\\n' >&2; exit 1; fi" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" case \"$CRON_MODE\" in" r@ write-line throw
    s\"   get)" r@ write-line throw
    s\"     MESSAGE=\"$TIMESTAMP:GET:/services/$SERVICE_ID/cron:\"" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"     RESP=$(curl -s -w '\\n%{http_code}' -X GET \"$UN_API/services/$SERVICE_ID/cron\" --un-auth) || exit $? ;;" r@ write-line throw
    s\"   set)" r@ write-line throw
    s\"     BODY=$(jq -cn --arg s \"$CRON_SCHED\" --arg c \"$CRON_CMD\" --arg m \"$MAX_UNATT\" '{\"entries\":[{\"schedule\":$s,\"command\":$c}]} + (if $m != \"\" then {\"max_unattended\":($m|tonumber)} else {} end)')" r@ write-line throw
    s\"     MESSAGE=\"$TIMESTAMP:PUT:/services/$SERVICE_ID/cron:$BODY\"" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"     RESP=$(printf '%s' \"$BODY\" | curl -s -w '\\n%{http_code}' -X PUT \"$UN_API/services/$SERVICE_ID/cron\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit $? ;;" r@ write-line throw
    s\"   sync)" r@ write-line throw
    s\"     BODY=$(jq -cn --arg m \"$MAX_UNATT\" '{\"sync_crontab\":true} + (if $m != \"\" then {\"max_unattended\":($m|tonumber)} else {} end)')" r@ write-line throw
    s\"     MESSAGE=\"$TIMESTAMP:PUT:/services/$SERVICE_ID/cron:$BODY\"" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"     RESP=$(printf '%s' \"$BODY\" | curl -s -w '\\n%{http_code}' -X PUT \"$UN_API/services/$SERVICE_ID/cron\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit $? ;;" r@ write-line throw
    s\"   clear)" r@ write-line throw
    s\"     MESSAGE=\"$TIMESTAMP:DELETE:/services/$SERVICE_ID/cron:\"" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"     RESP=$(curl -s -w '\\n%{http_code}' -X DELETE \"$UN_API/services/$SERVICE_ID/cron\" --un-auth) || exit $? ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    s\" HTTP_CODE=$(printf '%s\\n' \"$RESP\" | tail -n1)" r@ write-line throw
    s\" RESP_BODY=$(printf '%s\\n' \"$RESP\" | sed '$d')" r@ write-line throw
    s\" case \"$HTTP_CODE\" in" r@ write-line throw
    s\"   2[0-9][0-9])" r@ write-line throw
    s\"     if [ \"$AS_JSON\" = \"1\" ]; then printf '%s\\n' \"$RESP_BODY\";" r@ write-line throw
    s\"     elif [ \"$CRON_MODE\" = \"get\" ]; then" r@ write-line throw
    s\"       printf '%s' \"$RESP_BODY\" | jq -r 'if (.entries // [] | length) == 0 then \"No cron entries configured\" else (.entries[] | \"  \\(.schedule)  \\(.command)\") end' 2>/dev/null || printf '%s\\n' \"$RESP_BODY\"" r@ write-line throw
    s\"     elif [ \"$CRON_MODE\" = \"set\" ]; then printf '\\033[32mCron schedule updated: %s\\033[0m\\n' \"$SERVICE_ID\";" r@ write-line throw
    s\"     elif [ \"$CRON_MODE\" = \"sync\" ]; then printf '\\033[32mCrontab synced: %s\\033[0m\\n' \"$SERVICE_ID\";" r@ write-line throw
    s\"     else printf '\\033[32mCron schedule cleared: %s\\033[0m\\n' \"$SERVICE_ID\"; fi ;;" r@ write-line throw
    s\"   *) printf '\\033[31mError: HTTP %s\\033[0m\\n' \"$HTTP_CODE\" >&2; [ -n \"$RESP_BODY\" ] && printf '%s\\n' \"$RESP_BODY\" >&2; exit 1 ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Snapshot a session or service: --snapshot ID [--snapshot-name NAME] [--hot]
\ (--hot sends "hot": true for a live snapshot without freezing). kind is
\ our literal sessions / services; options reach bash only as $1 $2 ...
: snapshot-create ( kind-addr kind-len -- )
    get-api-key 2drop
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" KIND=" r@ write-file throw
    r@ write-file throw
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" SNAP_ID=''; SNAP_NAME=''; HOT=false" r@ write-line throw
    2 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --snapshot) shift; SNAP_ID=${1-} ;;" r@ write-line throw
    s\"     --snapshot-name) shift; SNAP_NAME=${1-} ;;" r@ write-line throw
    s\"     --hot) HOT=true ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" unsb_pid \"$SNAP_ID\" \"${KIND%s}\"" r@ write-line throw
    s\" BODY=$(jq -cn --arg n \"$SNAP_NAME\" --argjson h \"$HOT\" '{\"hot\": $h} + (if $n != \"\" then {name: $n} else {} end)') || exit 1" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/$KIND/$SNAP_ID/snapshot:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/$KIND/$SNAP_ID/snapshot\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit $?" r@ write-line throw
    s\" printf '%s\\n' \"$RESP\" | jq . || exit 1" r@ write-line throw
    s\" printf '%s\\n' \"$RESP\" | jq -e '.snapshot_id // .id' >/dev/null || exit 1" r@ write-line throw
    s\" printf '\\033[32mSnapshot created\\033[0m\\n'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Service create (requires --name, optional --ports, --domains, --type, --bootstrap, -f, -e, --env-file)
: service-create ( -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    \ Parse arguments (simplified - in real implementation would iterate through args)
    \ For now, just create the curl command that will be constructed by bash
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" NAME=''; PORTS=''; DOMAINS=''; TYPE=''; BOOTSTRAP=''; BOOTSTRAP_FILE=''; INPUT_FILES=''; UOD=''; VCPU=''" r@ write-line throw
    s\" ENV_CONTENT=''; ENV_FILE=''" r@ write-line throw
    r@ write-network-init
    2 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --name) shift; NAME=${1-} ;;" r@ write-line throw
    r@ write-network-case
    s\"     --ports) shift; PORTS=${1-} ;;" r@ write-line throw
    s\"     --domains) shift; DOMAINS=${1-} ;;" r@ write-line throw
    s\"     --unfreeze-on-demand|--auto-unfreeze) UOD=true ;;" r@ write-line throw
    s\"     --type) shift; TYPE=${1-} ;;" r@ write-line throw
    s\"     -v|--vcpu) shift; VCPU=${1-}; case \"$VCPU\" in [1-8]) ;; *) echo 'Error: --vcpu must be between 1 and 8' >&2; exit 1 ;; esac ;;" r@ write-line throw
    s\"     --bootstrap) shift; BOOTSTRAP=${1-} ;;" r@ write-line throw
    s\"     --bootstrap-file) shift; BOOTSTRAP_FILE=${1-} ;;" r@ write-line throw
    s\"     -e|--env) shift; VAL=${1-}" r@ write-line throw
    s\"       if [ -n \"$ENV_CONTENT\" ]; then ENV_CONTENT=\"$ENV_CONTENT\"$'\\n'\"$VAL\"; else ENV_CONTENT=$VAL; fi ;;" r@ write-line throw
    s\"     --env-file) shift; ENV_FILE=${1-} ;;" r@ write-line throw
    r@ write-input-file-cases
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" # Parse env file if specified" r@ write-line throw
    s\" if [ -n \"$ENV_FILE\" ] && [ -f \"$ENV_FILE\" ]; then" r@ write-line throw
    s\"   while IFS= read -r line || [ -n \"$line\" ]; do" r@ write-line throw
    s\"     case \"$line\" in \"#\"*|\"\") continue ;; esac" r@ write-line throw
    s\"     if [ -n \"$ENV_CONTENT\" ]; then ENV_CONTENT=\"$ENV_CONTENT\"$'\\n'\"$line\"; else ENV_CONTENT=$line; fi" r@ write-line throw
    s\"   done < \"$ENV_FILE\"" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" [ -z \"$NAME\" ] && echo 'Error: --name required' && exit 1" r@ write-line throw
    s\" PAYLOAD=$(jq -cn --arg n \"$NAME\" '{name: $n}')" r@ write-line throw
    s\" if [ -n \"$PORTS\" ]; then" r@ write-line throw
    s\"   PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq -c --arg p \"$PORTS\" '. + {ports: ($p | split(\",\") | map(gsub(\"^[[:space:]]+|[[:space:]]+$\"; \"\")) | map(select(. != \"\")) | if length == 0 then error(\"invalid ports\") else . end | map(if test(\"^[0-9]+$\") then tonumber else error(\"invalid port: \" + .) end | if . >= 1 and . <= 65535 then . else error(\"port out of range\") end))}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" [ -n \"$DOMAINS\" ] && PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq --arg d \"$DOMAINS\" '. + {custom_domains: ($d | split(\",\"))}')" r@ write-line throw
    s\" [ -n \"$TYPE\" ] && PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq --arg t \"$TYPE\" '. + {service_type: $t}')" r@ write-line throw
    s\" [ -n \"$UOD\" ] && PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq '. + {unfreeze_on_demand: true}')" r@ write-line throw
    s\" [ -n \"$BOOTSTRAP\" ] && PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq --arg b \"$BOOTSTRAP\" '. + {bootstrap: $b}')" r@ write-line throw
    s\" if [ -n \"$BOOTSTRAP_FILE\" ]; then" r@ write-line throw
    s\"   [ ! -f \"$BOOTSTRAP_FILE\" ] && printf '\\033[31mError: Bootstrap file not found: %s\\033[0m\\n' \"$BOOTSTRAP_FILE\" >&2 && exit 1" r@ write-line throw
    s\"   PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq --rawfile b \"$BOOTSTRAP_FILE\" '. + {bootstrap_content: $b}')" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" if [ -n \"$INPUT_FILES\" ]; then" r@ write-line throw
    s\"   PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq --argjson f \"[$INPUT_FILES]\" '. + {input_files: $f}')" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" if [ -n \"$VCPU\" ]; then" r@ write-line throw
    s\"   PAYLOAD=$(printf '%s' \"$PAYLOAD\" | jq -c --arg v \"$VCPU\" '. + {vcpu: ($v | tonumber)}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" PAYLOAD" r@ write-os
    s\" PAYLOAD" r@ write-network
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/services:$PAYLOAD\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(printf '%s' \"$PAYLOAD\" | curl -s -X POST \"$UN_API/services\" -H 'Content-Type: application/json' --un-auth --data-binary @-) || exit $?" r@ write-line throw
    s\" printf '%s\\n' \"$RESP\" | jq . || exit $?" r@ write-line throw
    s\" # Auto-set vault if env vars were provided" r@ write-line throw
    s\" if [ -n \"$ENV_CONTENT\" ]; then" r@ write-line throw
    s\"   SERVICE_ID=$(echo \"$RESP\" | jq -r '.service_id // .id // empty')" r@ write-line throw
    s\"   if [ -n \"$SERVICE_ID\" ]; then" r@ write-line throw
    s\"     unsb_pid \"$SERVICE_ID\" service" r@ write-line throw
    s\"     echo -e '\\x1b[33mSetting vault for service...\\x1b[0m'" r@ write-line throw
    s\"     TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"     MESSAGE=\"$TIMESTAMP:PUT:/services/$SERVICE_ID/env:$ENV_CONTENT\"" r@ write-line throw
    s\"     SIGNATURE=$(printf '%s' \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"     printf '%s' \"$ENV_CONTENT\" | curl -s -X PUT \"$UN_API/services/$SERVICE_ID/env\" --un-auth -H 'Content-Type: text/plain' --data-binary @- | jq ." r@ write-line throw
    s\"   fi" r@ write-line throw
    s\" fi" r@ write-line throw
    r> close-file throw
    script-run
;

\ Key validate
: validate-key ( buy-credit-flag -- )
    get-api-key 2drop  \ ( buy-credit-flag ) -- the script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while [ \"${PB%/}\" != \"$PB\" ]; do PB=${PB%/}; done" r@ write-line throw
    \ Display per CLI_SPEC.md "un key output": the API returns no public key
    \ (we print ours); expiry derives from valid_through (ms). Empty body.
    \ --buy-credit: open our portal's buy credit page (ticket #155).
    if
        s\" ue() { local LC_ALL=C s=$1 o= c i; for ((i=0;i<${#s};i++)); do c=${s:i:1}; case $c in [a-zA-Z0-9.~_-]) o+=$c ;; *) printf -v c '%%%02X' \"'$c\"; o+=$c ;; esac; done; printf %s \"$o\"; }" r@ write-line throw
        s\" U=\"$PB/buy-credit?key=$(ue \"$PUBLIC_KEY\")\"; H=${PB#*://}; H=${H%%[/?#]*}" r@ write-line throw
        s\" case $PB in http://*|https://*) ;; *) echo \"Error: refusing to open non-http(s) portal URL: $PB\" >&2; exit 1 ;; esac" r@ write-line throw
        s\" case $H in ''|-*|*[[:space:][:cntrl:]]*) echo 'Error: refusing to open portal URL with an empty or invalid host' >&2; exit 1 ;; esac" r@ write-line throw
        s\" case $U in *[[:space:][:cntrl:]\\\"\\'\\`\\<\\>\\\\]*) echo 'Error: refusing to open portal URL containing whitespace, control or quote characters' >&2; exit 1 ;; esac" r@ write-line throw
        s\" echo 'Opening buy credit page in browser...'; echo \"If browser doesn't open, visit: $U\"; (xdg-open \"$U\" || open \"$U\") >/dev/null 2>&1; exit 0" r@ write-line throw
    then
    s\" TS=$(date +%s); SIG=$(printf %s \"$TS:POST:/keys/validate:\" | unsb_hmac); PK=$PUBLIC_KEY" r@ write-line throw
    s\" raw=$(UNSB_PK=\"$PK\" UNSB_TS=\"$TS\" UNSB_SIG=\"$SIG\" curl -s -w '\\n%{http_code}' -X POST \"$UN_API/keys/validate\" --un-auth) || { echo 'Error: request to /keys/validate failed' >&2; exit 1; }" r@ write-line throw
    s\" code=$(printf '%s\\n' \"$raw\" | tail -n 1); resp=$(printf '%s\\n' \"$raw\" | sed '$d')" r@ write-line throw
    s\" case \"$code\" in 200) st=$(printf '%s' \"$resp\" | jq -r '.status // (if .valid then \"active\" else \"invalid\" end)'); reason=\"status $st\";; 401) reason=$(printf '%s' \"$resp\" | jq -r '.error // \"unauthorized\"'); case \"$reason\" in :expired|expired) st=expired;; :suspended|suspended) st=suspended;; *) st=invalid;; esac;; *) echo \"Error: HTTP $code\" >&2; exit 4;; esac" r@ write-line throw
    s\" case \"$st\" in active) ;; expired) printf '\\033[31mExpired\\033[0m\\nPublic Key: %s\\n\\033[33mTo buy credit: Visit %s/buy-credit?key=%s\\033[0m\\n' \"$PK\" \"$PB\" \"$PK\"; exit 3;; suspended) printf '\\033[31mSuspended\\033[0m\\nPublic Key: %s\\n' \"$PK\"; exit 3;; *) printf '\\033[31mInvalid\\033[0m\\nPublic Key: %s\\nReason: %s\\n' \"$PK\" \"$reason\"; exit 3;; esac" r@ write-line throw
    s\" billing=$(printf '%s' \"$resp\" | jq -r 'if (.billing|type)==\"string\" and .billing!=\"\" then .billing elif (.tier|type)==\"number\" then (if .tier==-1 then \"free\" elif .tier==0 then \"demo\" else \"credit\" end) else \"N/A\" end')" r@ write-line throw
    s\" conc=$(printf '%s' \"$resp\" | jq -r '.concurrency // \"N/A\"'); credit=$(printf '%s' \"$resp\" | jq -r '.credit_balance_usd // empty')" r@ write-line throw
    s\" status=$(printf '%s' \"$resp\" | jq -r '.status // \"N/A\"'); vt=$(printf '%s' \"$resp\" | jq -r '.valid_through // empty | floor'); exp=N/A; rem=N/A" r@ write-line throw
    s\" if [ -n \"$vt\" ]; then s=$((vt / 1000)); exp=$(date -u -d \"@$s\" +%Y-%m-%dT%H:%M:%SZ 2>/dev/null || date -u -r \"$s\" +%Y-%m-%dT%H:%M:%SZ); l=$((s - $(date +%s))); if [ \"$l\" -le 0 ]; then rem=expired; else rem=\"$((l / 86400))d $((l % 86400 / 3600))h $((l % 3600 / 60))m\"; fi; fi" r@ write-line throw
    s\" printf '\\033[32mValid\\033[0m\\nPublic Key: %s\\nBilling: %s\\nConcurrency: %s\\n' \"$PK\" \"$billing\" \"$conc\"" r@ write-line throw
    s\" if [ \"$billing\" = credit ] && [ -n \"$credit\" ]; then printf 'Credit: $%s\\n' \"$credit\"; fi" r@ write-line throw
    s\" printf 'Status: %s\\nExpires: %s\\nTime Remaining: %s\\n' \"$status\" \"$exp\" \"$rem\"" r@ write-line throw
    r> close-file throw
    script-run last-rc @ (bye)
;

\ Handle key subcommand
\ Key rotation: un key --rotate [--otp CODE]  (see clients/CLI_SPEC.md)
\ Credentials resolve inside bash (--account N > env vars > accounts.csv) and
\ never touch argv or a file; the OTP travels over a pipe to bash's stdin.
12288 constant ROT-MAX
create rot-buf ROT-MAX allot
variable rot-len
: rot+ ( addr len -- )
    dup rot-len @ + ROT-MAX > abort" rotate script too long"
    >r rot-buf rot-len @ + r@ move r> rot-len +!
;

: rotate-script ( otp-flag -- )
    0 rot-len !
    s\" UN_IDX=" rot+
    account-index @ dup 0< if drop s\" -1" rot+ else 0 <# #s #> rot+ then
    s\"  UN_OTP_STDIN=" rot+
    if s\" 1" else s\" 0" then rot+
    s\"  bash -c '" rot+
    s\" UN_CSV=; UN_PK=; UN_SK=\n" rot+
    s\" if [ \"$UN_IDX\" -lt 0 ] && [ -n \"$UNSANDBOX_PUBLIC_KEY\" ] && [ -n \"$UNSANDBOX_SECRET_KEY\" ]; then\n" rot+
    s\"   UN_PK=$UNSANDBOX_PUBLIC_KEY; UN_SK=$UNSANDBOX_SECRET_KEY\n" rot+
    s\" else [ \"$UN_IDX\" -lt 0 ] && UN_IDX=${UNSANDBOX_ACCOUNT:-0}\n" rot+
    s\"   for F in ${HOME:+\"$HOME/.unsandbox/accounts.csv\"} ./accounts.csv; do [ ! -L \"$F\" ] && [ -f \"$F\" ] || continue; N=-1\n" rot+
    s\"     while IFS= read -r L || [ -n \"$L\" ]; do L=${L%$'\\''\\r'\\''}; case \"$L\" in '\\''#'\\''*|'\\'''\\'') continue ;; esac; N=$((N+1))\n" rot+
    s\"       if [ \"$N\" = \"$UN_IDX\" ]; then UN_PK=${L%%,*}; L=${L#*,}; UN_SK=${L%%,*}; UN_PK=${UN_PK// /}; UN_SK=${UN_SK// /}; UN_CSV=$F; break 2; fi\n" rot+
    s\"     done < \"$F\"; done\n" rot+
    s\" fi\n" rot+
    s\" [ -n \"$UN_PK\" ] && [ -n \"$UN_SK\" ] || { echo \"Error: No credentials found\" >&2; exit 1; }\n" rot+
    s\" [ \"$UN_OTP_STDIN\" = 1 ] && { IFS= read -r UN_OTP; UN_OTP=${UN_OTP// /}; [ -n \"$UN_OTP\" ] || { echo \"Error: --otp requires a code\" >&2; exit 2; }; }\n" rot+
    s\" A=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${A%/}\" != \"$A\" ]; do A=${A%/}; done\n" rot+
    s\" P=/keys/self/rotate-secret; D=; [ -n \"$HOME\" ] && D=\"$HOME/.unsandbox\"\n" rot+
    s\" if command -v sha256sum >/dev/null 2>&1; then S=sha256sum; else S=\"shasum -a 256\"; fi\n" rot+
    s\" CF=; [ -n \"$D\" ] && CF=\"$D/rotate-$(printf %s \"$UN_PK\" | $S | cut -c1-16).challenge\"\n" rot+
    s\" RB=$(mktemp) || exit 1; trap '\\''rm -f \"$RB\"'\\'' EXIT\n" rot+
    s\" trap '\\''exit 1'\\'' USR1\n" rot+
    s\" curl() { local h b f a p= rc st ra msg url; h=$(mktemp) || return 1; b=$(mktemp) || { rm -f \"$h\"; return 1; }; command curl --connect-timeout 30 --max-time \"${UN_CURL_TIMEOUT:-120}\" -D \"$h\" \"$@\" >\"$b\"; rc=$?; " rot+
    s\" st=$(awk '\\''{sub(/\\r$/,\"\")} /^HTTP\\//{c=$2} END{print c}'\\'' \"$h\"); f=$b; for a in \"$@\"; do [ \"$p\" = -o ] && f=$a; p=$a; done; " rot+
    s\" case $st in 402|429) ;; 403) jq -e '\\''((.error // \"\") as $e | [\"credit_required\",\"out_of_credit\",\"payment_required\",\"insufficient_credit\"] | index($e)) or ([.buy_credit_url, (.fund | objects | .card_url), .topup_url] | map(strings | select(. != \"\")) | length > 0)'\\'' \"$f\" >/dev/null 2>&1 || { cat \"$b\"; rm -f \"$h\" \"$b\"; return $rc; } ;; " rot+
    s\" *) cat \"$b\"; rm -f \"$h\" \"$b\"; return $rc ;; esac; msg=$(jq -r '\\''.message // .error // empty'\\'' \"$f\" 2>/dev/null); " rot+
    s\" url=$(jq -r '\\''.buy_credit_url // (.fund | objects | .card_url) // .topup_url // empty'\\'' \"$f\" 2>/dev/null); ra=$(awk '\\''{sub(/\\r$/,\"\")} tolower($1)==\"retry-after:\"{v=$2} END{print v}'\\'' \"$h\"); " rot+
    s\" case $ra in '\\'''\\''|*[!0-9]*) ra=$(jq -r '\\''(.retry_after_s // .retry_after) | numbers | ceil'\\'' \"$f\" 2>/dev/null);; esac; echo \"Error: ${msg:-HTTP $st}\" >&2; [ -n \"$url\" ] && echo \"Top up credit: $url\" >&2; " rot+
    s\" [ \"$st\" = 429 ] && [ -n \"$ra\" ] && echo \"Retry after ${ra}s\" >&2; rm -f \"$h\" \"$b\"; kill -USR1 $$; return 22; }\n" rot+
    s\" hmac() { local k=$1 i c ip= op= ih= x\n" rot+
    s\"   for ((i=0;i<64;i++)); do if ((i<${#k})); then printf -v c %d \"'\\''${k:i:1}\"; else c=0; fi\n" rot+
    s\"     printf -v ip '\\''%s\\\\x%02x'\\'' \"$ip\" $((c^54)); printf -v op '\\''%s\\\\x%02x'\\'' \"$op\" $((c^92)); done\n" rot+
    s\"   ih=$( { printf \"$ip\"; printf %s \"$2\"; } | $S | cut -c1-64)\n" rot+
    s\"   for ((i=0;i<64;i+=2)); do x=\"$x\\\\x${ih:i:2}\"; done\n" rot+
    s\"   { printf \"$op\"; printf \"$x\"; } | $S | cut -c1-64; }\n" rot+
    s\" ce() { local v=$1; v=${v//[[:cntrl:]]/}; v=${v//\\\\/\\\\\\\\}; v=${v//\\\"/\\\\\\\"}; printf %s \"$v\"; }\n" rot+
    s\" hc() { local v; for v in \"$@\"; do printf '\\''header = \"%s\"\\n'\\'' \"$(ce \"$v\")\"; done; }\n" rot+
    s\" post() { local ts sig; ts=$(date +%s); sig=$(hmac \"$UN_SK\" \"$ts:POST:$P:{}\")\n" rot+
    s\"   { printf '\\''url = \"%s\"\\nrequest = \"POST\"\\n'\\'' \"$(ce \"$A$P\")\"\n" rot+
    s\"     hc \"Content-Type: application/json\" \"Authorization: Bearer $UN_PK\" \"X-Timestamp: $ts\" \"X-Signature: $sig\"\n" rot+
    s\"     if [ -n \"$1\" ]; then hc \"X-Sudo-OTP: $1\" \"X-Sudo-Challenge: $2\"; fi\n" rot+
    s\"     printf '\\''data = \"{}\"\\n'\\''; } | curl -s -K - -o \"$RB\" -w '\\''%{http_code}'\\''; }\n" rot+
    s\" if [ -n \"${UN_OTP:-}\" ]; then\n" rot+
    s\"   { [ -n \"$CF\" ] && [ ! -L \"$CF\" ] && [ -f \"$CF\" ] && CH=$(cat \"$CF\" 2>/dev/null); } || { echo \"Error: no rotation in progress; run: un key --rotate\" >&2; exit 2; }\n" rot+
    s\"   CODE=$(post \"$UN_OTP\" \"$CH\"); case $CODE in 2[0-9][0-9]|404|410) rm -f \"$CF\" ;; esac\n" rot+
    s\" else\n" rot+
    s\"   CODE=$(post)\n" rot+
    s\"   if [ \"$CODE\" = 428 ]; then CH=$(jq -r '\\''.challenge_id // empty'\\'' \"$RB\")\n" rot+
    s\"     if [ -t 0 ]; then echo \"One-time code emailed to the key owner.\" >&2; printf '\\''Code: '\\'' >&2; read -r OTP\n" rot+
    s\"       [ -n \"$OTP\" ] || { echo \"Error: cancelled\" >&2; exit 1; }; CODE=$(post \"$OTP\" \"$CH\")\n" rot+
    s\"     else T=; { mkdir -p \"$D\" && chmod 700 \"$D\" && [ ! -L \"$CF\" ] && T=$(mktemp \"$D/.challenge.XXXXXX\") && chmod 600 \"$T\" && printf %s \"$CH\" > \"$T\" && mv -f \"$T\" \"$CF\"; } || { [ -n \"$T\" ] && rm -f \"$T\"; echo \"Error: could not save rotation challenge to $CF\" >&2; exit 1; }\n" rot+
    s\"       echo \"One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\"; exit 0; fi; fi\n" rot+
    s\" fi\n" rot+
    s\" if [ \"$CODE\" != 200 ]; then\n" rot+
    s\"   if [ \"$CODE\" = 403 ] && [ \"$(jq -r '\\''.error // empty'\\'' \"$RB\" 2>/dev/null)\" = email_required ]; then\n" rot+
    s\"     echo \"Error: this key has no email; add one or use POST /keys/recover\" >&2; exit 3; fi\n" rot+
    s\"   [ \"$CODE\" = 401 ] && { echo \"Error: authentication failed\" >&2; exit 3; }\n" rot+
    s\"   M=$(jq -r '\\''.message // .error // empty'\\'' \"$RB\" 2>/dev/null); echo \"Error: ${M:-HTTP $CODE}\" >&2; exit 4; fi\n" rot+
    s\" NS=$(jq -r '\\''.secret // empty'\\'' \"$RB\"); [ -n \"$NS\" ] || { echo \"Error: API returned no secret\" >&2; exit 4; }\n" rot+
    s\" if [ -n \"${UN_CSV:-}\" ] && [ -f \"$UN_CSV\" ] && [ ! -L \"$UN_CSV\" ] && T=$(mktemp \"$(dirname \"$UN_CSV\")/.accounts.csv.XXXXXX\"); then\n" rot+
    s\"   chmod 600 \"$T\"; NS=\"$NS\" awk -F, -v OFS=, -v pk=\"$UN_PK\" '\\''BEGIN{d=0} { t=$1; gsub(/^[ \\t]+|[ \\t\\r]+$/,\"\",t)\n" rot+
    s\"     if (!d && $0 !~ /^[ \\t]*(#|$)/ && NF>=2 && t==pk) { $2=ENVIRON[\"NS\"]; d=1 } print } END{exit d?0:1}'\\'' \"$UN_CSV\" > \"$T\" \\\n" rot+
    s\"     && mv -f \"$T\" \"$UN_CSV\" && { echo \"Secret rotated. Updated $UN_CSV (public key $UN_PK).\"; exit 0; }; rm -f \"$T\"; fi\n" rot+
    s\" echo \"New secret (shown once, store it now): $NS\"\n" rot+
    s\" echo \"Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\"" rot+
    s\" '" rot+
;

\ Find the value after --otp (0 0 if absent)
: find-otp ( -- addr len )
    argc @ arg-shift @ - 1- 2 ?do
        i sarg s\" --otp" compare 0= if i 1+ sarg unloop exit then
    loop
    0 0
;

: key-rotate ( -- )
    find-otp dup if
        -1 rotate-script
        rot-buf rot-len @ w/o open-pipe throw >r
        r@ write-line throw
        r> close-pipe throw
    else
        2drop 0 rotate-script
        rot-buf rot-len @ system $?
    then
    8 rshift 255 and (bye)
;

: handle-key ( -- )
    \ --rotate anywhere after key -> secret rotation
    sargc 2 ?do
        i sarg s\" --rotate" compare 0= if key-rotate then
    loop

    sargc 3 < if
        0 validate-key
        last-rc @ (bye)
    then

    2 sarg 2dup s\" --buy-credit" compare 0= if
        2drop
        1 validate-key
        last-rc @ (bye)
    then

    2drop
    0 validate-key
    last-rc @ (bye)
;

\ Session create with input_files support
: session-create ( -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" UN_SHELL='bash'" r@ write-line throw
    s\" INPUT_FILES=''" r@ write-line throw
    s\" VCPU=''" r@ write-line throw
    s\" MULTIPLEXER=''" r@ write-line throw
    r@ write-network-init
    2 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --shell|-s) shift; UN_SHELL=${1-} ;;" r@ write-line throw
    s\"     --tmux) MULTIPLEXER='tmux' ;;" r@ write-line throw
    s\"     --screen) MULTIPLEXER='screen' ;;" r@ write-line throw
    s\"     -v|--vcpu) shift; VCPU=${1-}; case \"$VCPU\" in [1-8]) ;; *) echo 'Error: --vcpu must be between 1 and 8' >&2; exit 1 ;; esac ;;" r@ write-line throw
    r@ write-network-case
    r@ write-input-file-cases
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" BODY=$(jq -cn --arg s \"$UN_SHELL\" '{shell: $s}')" r@ write-line throw
    s\" if [ -n \"$INPUT_FILES\" ]; then" r@ write-line throw
    s\"   BODY=$(printf '%s' \"$BODY\" | jq -c --argjson f \"[$INPUT_FILES]\" '. + {input_files: $f}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" if [ -n \"$VCPU\" ]; then" r@ write-line throw
    s\"   BODY=$(printf '%s' \"$BODY\" | jq -c --arg v \"$VCPU\" '. + {vcpu: ($v | tonumber)}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" if [ -n \"$MULTIPLEXER\" ]; then" r@ write-line throw
    s\"   BODY=$(printf '%s' \"$BODY\" | jq -c --arg m \"$MULTIPLEXER\" '. + {multiplexer: $m}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" BODY" r@ write-os
    s\" BODY" r@ write-network
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/sessions:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" echo -e '\\x1b[33mCreating session...\\x1b[0m'" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/sessions\" -H 'Content-Type: application/json' --un-auth --data-binary @-" r@ write-line throw
    r> close-file throw
    script-run
;

\ Handle session subcommand
: handle-session ( -- )
    sargc 3 < if
        s\" Error: Use --list or --kill ID" type cr
        1 (bye)
    then

    2 sarg 2dup s\" --list" compare 0= if
        2drop session-list
        last-rc @ (bye)
    then

    2dup s\" -l" compare 0= if
        2drop session-list
        last-rc @ (bye)
    then

    2dup s\" --kill" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --kill requires session ID" type cr
            1 (bye)
        then
        3 sarg session-kill
        last-rc @ (bye)
    then

    2dup s\" --freeze" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --freeze requires session ID" type cr
            1 (bye)
        then
        3 sarg session-freeze
        last-rc @ (bye)
    then

    2dup s\" --unfreeze" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --unfreeze requires session ID" type cr
            1 (bye)
        then
        3 sarg session-unfreeze
        last-rc @ (bye)
    then

    2dup s\" --boost" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --boost requires session ID" type cr
            1 (bye)
        then
        3 sarg
        sargc 5 >= if
            4 sarg 2dup s\" --vcpu" compare 0= >r 2dup s\" -v" compare 0= r> or if
                2drop
                sargc 6 < if
                    s\" Error: --vcpu requires a value" type cr
                    1 (bye)
                then
                5 sarg
            else
                2drop 0 0
            then
        else
            0 0
        then
        session-boost
        last-rc @ (bye)
    then

    2dup s\" --unboost" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --unboost requires session ID" type cr
            1 (bye)
        then
        3 sarg session-unboost
        last-rc @ (bye)
    then

    2dup s\" --execute" compare 0= if
        2drop
        sargc 5 < if
            s\" Error: --execute requires session ID and command" stderr write-line drop
            1 (bye)
        then
        3 sarg 2dup s\" --command" compare 0= if
            2drop
            s\" Error: --execute requires session ID and command" stderr write-line drop
            1 (bye)
        then
        4 sarg 2dup s\" --command" compare 0= if
            2drop
            sargc 6 < if
                2drop
                s\" Error: --command requires a value" stderr write-line drop
                1 (bye)
            then
            5 sarg
        then
        session-execute
        last-rc @ (bye)
    then

    2dup s\" --snapshot" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --snapshot requires session ID" type cr
            1 (bye)
        then
        s\" sessions" snapshot-create
        last-rc @ (bye)
    then

    \ Check for --shell or -f flags (create session)
    2dup s\" --shell" compare 0= if
        2drop session-create
        last-rc @ (bye)
    then

    2dup s\" -s" compare 0= if
        2drop session-create
        last-rc @ (bye)
    then

    2dup s\" -f" compare 0= >r 2dup s\" --file" compare 0= r> or if
        2drop session-create
        last-rc @ (bye)
    then

    2dup s\" -F" compare 0= >r 2dup s\" --file-path" compare 0= r> or if
        2drop session-create
        last-rc @ (bye)
    then

    2dup s\" -n" compare 0= >r 2dup s\" --network" compare 0= r> or if
        2drop session-create
        last-rc @ (bye)
    then

    2dup s\" -v" compare 0= >r 2dup s\" --vcpu" compare 0= r> or if
        2drop session-create
        last-rc @ (bye)
    then

    2dup s\" --tmux" compare 0= >r 2dup s\" --screen" compare 0= r> or if
        2drop session-create
        last-rc @ (bye)
    then

    \ Check if argument starts with '-'
    2dup drop c@ [char] - = if
        s\" Unknown option: " type type cr
        s\" Usage: un.forth session [options]" type cr
        2drop
        1 (bye)
    then

    2drop
    session-create
    last-rc @ (bye)
;

variable svc-has-fork
variable svc-has-no-start
variable svc-has-cron
variable svc-has-max-unatt

\ Handle service subcommand
: handle-service ( -- )
    sargc 3 < if
        s\" Error: Use --name (create), --list, --info, --logs, --tail, --freeze, --unfreeze, --destroy, --lock, or --unlock" type cr
        1 (bye)
    then

    \ Scan all service args for --fork / --cron* / --no-start / --max-unattended before dispatching
    0 svc-has-fork !
    0 svc-has-no-start !
    0 svc-has-cron !
    0 svc-has-max-unatt !
    sargc 2 ?do
        i sarg 2dup s\" --fork" compare 0= if
            -1 svc-has-fork !
        else
            dup 7 >= if
                over 7 s\" --fork=" compare 0= if
                    -1 svc-has-fork !
                then
            then
        then
        2dup s\" --cron" compare 0= if
            -1 svc-has-cron !
        then
        2dup s\" --cron-set" compare 0= if
            -1 svc-has-cron !
        then
        2dup s\" --cron-sync" compare 0= if
            -1 svc-has-cron !
        then
        2dup s\" --cron-clear" compare 0= if
            -1 svc-has-cron !
        then
        2dup s\" --max-unattended" compare 0= if
            -1 svc-has-max-unatt !
        else
            dup 17 >= if
                over 17 s\" --max-unattended=" compare 0= if
                    -1 svc-has-max-unatt !
                then
            then
        then
        s\" --no-start" compare 0= if
            -1 svc-has-no-start !
        then
    loop
    svc-has-fork @ svc-has-cron @ and if
        s\" Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified" stderr write-line drop
        1 (bye)
    then
    svc-has-no-start @ svc-has-fork @ 0= and if
        s\" Error: --no-start applies to --fork" stderr write-line drop
        1 (bye)
    then
    svc-has-max-unatt @ svc-has-cron @ 0= and if
        s\" Error: --max-unattended applies only to --cron-set or --cron-sync" stderr write-line drop
        1 (bye)
    then
    svc-has-cron @ if
        service-cron
        last-rc @ (bye)
    then
    svc-has-fork @ if
        service-fork
        last-rc @ (bye)
    then

    2 sarg 2dup s\" --list" compare 0= if
        2drop service-list
        last-rc @ (bye)
    then

    2dup s\" -l" compare 0= if
        2drop service-list
        last-rc @ (bye)
    then

    2dup s\" --name" compare 0= if
        2drop service-create
        last-rc @ (bye)
    then

    2dup s\" -n" compare 0= >r 2dup s\" --network" compare 0= r> or if
        2drop service-create
        last-rc @ (bye)
    then

    2dup s\" -v" compare 0= >r 2dup s\" --vcpu" compare 0= r> or if
        2drop service-create
        last-rc @ (bye)
    then

    2dup s\" -f" compare 0= >r 2dup s\" --file" compare 0= r> or if
        2drop service-create
        last-rc @ (bye)
    then

    2dup s\" -F" compare 0= >r 2dup s\" --file-path" compare 0= r> or if
        2drop service-create
        last-rc @ (bye)
    then

    2dup s\" --info" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --info requires service ID" type cr
            1 (bye)
        then
        3 sarg service-info
        last-rc @ (bye)
    then

    2dup s\" --logs" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --logs requires service ID" type cr
            1 (bye)
        then
        3 sarg service-logs
        last-rc @ (bye)
    then

    2dup s\" --tail" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --tail requires service ID" stderr write-line drop
            1 (bye)
        then
        3 sarg service-tail
        last-rc @ (bye)
    then

    2dup s\" --freeze" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --freeze requires service ID" type cr
            1 (bye)
        then
        3 sarg service-sleep
        last-rc @ (bye)
    then

    2dup s\" --unfreeze" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --unfreeze requires service ID" type cr
            1 (bye)
        then
        3 sarg service-wake
        last-rc @ (bye)
    then

    2dup s\" --destroy" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --destroy requires service ID" type cr
            1 (bye)
        then
        3 sarg service-destroy
        last-rc @ (bye)
    then

    2dup s\" --lock" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --lock requires service ID" type cr
            1 (bye)
        then
        3 sarg service-lock
        last-rc @ (bye)
    then

    2dup s\" --unlock" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --unlock requires service ID" type cr
            1 (bye)
        then
        3 sarg service-unlock
        last-rc @ (bye)
    then

    2dup s\" --redeploy" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --redeploy requires service ID" type cr
            1 (bye)
        then
        3 sarg service-redeploy
        last-rc @ (bye)
    then

    2dup s\" --execute" compare 0= if
        2drop
        sargc 5 < if
            s\" Error: --execute requires service ID and command" type cr
            1 (bye)
        then
        3 sarg 4 sarg service-execute
        last-rc @ (bye)
    then

    2dup s\" --snapshot" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --snapshot requires service ID" type cr
            1 (bye)
        then
        s\" services" snapshot-create
        last-rc @ (bye)
    then

    2dup s\" --auto-unfreeze" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --auto-unfreeze requires a service ID" stderr write-line drop
            1 (bye)
        then
        3 sarg dup 0= if
            2drop
            s\" Error: --auto-unfreeze requires a service ID" stderr write-line drop
            1 (bye)
        then
        over c@ [char] - = if
            2drop
            s\" Error: --auto-unfreeze requires a service ID" stderr write-line drop
            1 (bye)
        then
        s\" true" service-set-uod
        last-rc @ (bye)
    then

    2dup s\" --no-auto-unfreeze" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --no-auto-unfreeze requires a service ID" stderr write-line drop
            1 (bye)
        then
        3 sarg dup 0= if
            2drop
            s\" Error: --no-auto-unfreeze requires a service ID" stderr write-line drop
            1 (bye)
        then
        over c@ [char] - = if
            2drop
            s\" Error: --no-auto-unfreeze requires a service ID" stderr write-line drop
            1 (bye)
        then
        s\" false" service-set-uod
        last-rc @ (bye)
    then

    2dup s\" --show-freeze-page" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --show-freeze-page requires a service ID" stderr write-line drop
            1 (bye)
        then
        3 sarg dup 0= if
            2drop
            s\" Error: --show-freeze-page requires a service ID" stderr write-line drop
            1 (bye)
        then
        over c@ [char] - = if
            2drop
            s\" Error: --show-freeze-page requires a service ID" stderr write-line drop
            1 (bye)
        then
        s\" true" service-set-freeze-page
        last-rc @ (bye)
    then

    2dup s\" --no-show-freeze-page" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --no-show-freeze-page requires a service ID" stderr write-line drop
            1 (bye)
        then
        3 sarg dup 0= if
            2drop
            s\" Error: --no-show-freeze-page requires a service ID" stderr write-line drop
            1 (bye)
        then
        over c@ [char] - = if
            2drop
            s\" Error: --no-show-freeze-page requires a service ID" stderr write-line drop
            1 (bye)
        then
        s\" false" service-set-freeze-page
        last-rc @ (bye)
    then

    2dup s\" --set-unfreeze-on-demand" compare 0= if
        2drop
        sargc 5 < if
            s\" Error: --set-unfreeze-on-demand requires service ID and true|false" stderr write-line drop
            1 (bye)
        then
        3 sarg 4 sarg parse-uod-bool service-set-uod
        last-rc @ (bye)
    then

    2dup s\" --add-domain" compare 0=
    >r 2dup s\" --remove-domain" compare 0= r> or
    >r 2dup s\" --set-domains" compare 0= r> or if
        2drop
        sargc 4 < if
            s\" Error: --add-domain/--remove-domain/--set-domains requires service ID" stderr write-line drop
            1 (bye)
        then
        service-domains-update
        last-rc @ (bye)
    then

    2dup s\" --domains" compare 0= if
        2drop
        service-domains-update
        last-rc @ (bye)
    then

    2dup s\" --resize" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --resize requires service ID" type cr
            1 (bye)
        then
        \ Look for --vcpu or -v in remaining args
        sargc 5 < if
            s\" Error: --resize requires --vcpu N" type cr
            1 (bye)
        then
        4 sarg 2dup s\" --vcpu" compare 0= if
            2drop
            sargc 6 < if
                s\" Error: --vcpu requires a value" type cr
                1 (bye)
            then
            3 sarg 5 sarg service-resize
            last-rc @ (bye)
        then
        2dup s\" -v" compare 0= if
            2drop
            sargc 6 < if
                s\" Error: -v requires a value" type cr
                1 (bye)
            then
            3 sarg 5 sarg service-resize
            last-rc @ (bye)
        then
        2drop
        s\" Error: --resize requires --vcpu N" type cr
        1 (bye)
    then

    2dup s\" --dump-bootstrap" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --dump-bootstrap requires service ID" type cr
            1 (bye)
        then
        3 sarg
        \ Check for --dump-file
        sargc 5 >= if
            4 sarg 2dup s\" --dump-file" compare 0= if
                2drop
                sargc 6 < if
                    s\" Error: --dump-file requires filename" type cr
                    1 (bye)
                then
                5 sarg
            else
                2drop 0 0
            then
        else
            0 0
        then
        service-dump-bootstrap
        last-rc @ (bye)
    then

    \ Handle env subcommand: service env <action> <service_id> [options]
    2dup s\" env" compare 0= if
        2drop
        sargc 4 < if
            s\" Usage: un.forth service env <status|set|export|delete> <service_id> [options]" type cr
            1 (bye)
        then
        3 sarg 2dup s\" status" compare 0= if
            2drop
            sargc 5 < if
                s\" Error: status requires service ID" type cr
                1 (bye)
            then
            4 sarg service-env-status
            last-rc @ (bye)
        then
        2dup s\" set" compare 0= if
            2drop
            sargc 5 < if
                s\" Error: set requires service ID" type cr
                1 (bye)
            then
            service-env-set
            last-rc @ (bye)
        then
        2dup s\" export" compare 0= if
            2drop
            sargc 5 < if
                s\" Error: export requires service ID" type cr
                1 (bye)
            then
            4 sarg service-env-export
            last-rc @ (bye)
        then
        2dup s\" delete" compare 0= if
            2drop
            sargc 5 < if
                s\" Error: delete requires service ID" type cr
                1 (bye)
            then
            4 sarg service-env-delete
            last-rc @ (bye)
        then
        2drop
        s\" Error: Unknown env action. Use status, set, export, or delete" type cr
        1 (bye)
    then

    2drop
    s\" Error: Use --name (create), --list, --info, --logs, --tail, --freeze, --unfreeze, --destroy, --lock, --unlock, --redeploy, --execute, --resize, --snapshot, --add-domain, --remove-domain, --set-domains, --show-freeze-page, --no-show-freeze-page, --auto-unfreeze, --no-auto-unfreeze, --fork, --cron, --cron-set, --cron-sync, --cron-clear, --dump-bootstrap, or env" stderr write-line drop
    1 (bye)
;

\ Languages list with caching
: languages-list ( json-flag -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" CACHE_TTL=3600" r@ write-line throw
    s\" if [ -n \"$HOME\" ]; then CACHE_DIR=\"$HOME/.unsandbox\"; CACHE_FILE=\"$CACHE_DIR/languages.json\"; else CACHE_DIR=; CACHE_FILE=; fi" r@ write-line throw
    s\" JSON_OUTPUT=" r@ write-file throw
    if
        s\" 1" r@ write-line throw
    else
        s\" 0" r@ write-line throw
    then
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    \ Check cache first
    s\" if [ -n \"$CACHE_FILE\" ] && [ ! -L \"$CACHE_FILE\" ] && [ -f \"$CACHE_FILE\" ]; then" r@ write-line throw
    s\"     CACHE_TS=$(jq -r '.timestamp // 0' \"$CACHE_FILE\" 2>/dev/null)" r@ write-line throw
    s\"     CURRENT_TS=$(date +%s)" r@ write-line throw
    s\"     AGE=$((CURRENT_TS - CACHE_TS))" r@ write-line throw
    s\"     if [ $AGE -lt $CACHE_TTL ]; then" r@ write-line throw
    s\"         if [ \"$JSON_OUTPUT\" = \"1\" ]; then" r@ write-line throw
    s\"             jq -c '.languages' \"$CACHE_FILE\"" r@ write-line throw
    s\"         else" r@ write-line throw
    s\"             jq -r '.languages[]' \"$CACHE_FILE\"" r@ write-line throw
    s\"         fi" r@ write-line throw
    s\"         exit 0" r@ write-line throw
    s\"     fi" r@ write-line throw
    s\" fi" r@ write-line throw
    \ Fetch from API
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/languages:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -X GET \"$UN_API/languages\" --un-auth) || exit $?" r@ write-line throw
    s\" LANGS=$(printf '%s' \"$RESP\" | jq -ce '.languages | arrays') || { echo 'Error: invalid languages response from API' >&2; exit 1; }" r@ write-line throw
    \ Save to cache
    s\" if [ -n \"$CACHE_FILE\" ] && [ -n \"$LANGS\" ] && mkdir -p -- \"$CACHE_DIR\" && [ ! -L \"$CACHE_FILE\" ]; then" r@ write-line throw
    s\"     CACHE_TMP=$(mktemp \"$CACHE_DIR/.languages.XXXXXX\") && {" r@ write-line throw
    s\"         jq -cn --argjson l \"$LANGS\" --argjson t \"$(date +%s)\" '{languages: $l, timestamp: $t}' > \"$CACHE_TMP\" && mv -f -- \"$CACHE_TMP\" \"$CACHE_FILE\" || rm -f -- \"$CACHE_TMP\"" r@ write-line throw
    s\"     }" r@ write-line throw
    s\" fi" r@ write-line throw
    \ Output
    s\" if [ \"$JSON_OUTPUT\" = \"1\" ]; then" r@ write-line throw
    s\"     echo \"$LANGS\"" r@ write-line throw
    s\" else" r@ write-line throw
    s\"     echo \"$LANGS\" | jq -r '.[]'" r@ write-line throw
    s\" fi" r@ write-line throw
    r> close-file throw
    script-run
;

\ Handle languages subcommand
: handle-languages ( -- )
    sargc 3 < if
        0 languages-list
        last-rc @ (bye)
    then

    2 sarg 2dup s\" --json" compare 0= if
        2drop
        1 languages-list
        last-rc @ (bye)
    then

    2drop
    0 languages-list
    last-rc @ (bye)
;

\ Image list with filter: "" (all), owned, shared or public.
\ GET /images or /images/{filter}; any other filter is refused.
: image-list-filter ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" FILTER=" r@ write-file throw
    r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" case \"$FILTER\" in ''|owned|shared|public) ;; *) echo 'Error: image filter must be owned, shared or public' >&2; exit 1 ;; esac" r@ write-line throw
    s\" EP=\"/images${FILTER:+/$FILTER}\"" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:$EP:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API$EP\" --un-auth | jq ." r@ write-line throw
    r> close-file throw
    script-run
;

\ Image list (all accessible images)
: image-list ( -- )
    s\" " image-list-filter
;

\ Image info
: image-info ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/images/$IMAGE_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/images/$IMAGE_ID\" --un-auth | jq ." r@ write-line throw
    r> close-file throw
    script-run
;

\ Image delete
: image-delete ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:DELETE:/images/$IMAGE_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X DELETE \"$UN_API/images/$IMAGE_ID\" --un-auth)" r@ write-line throw
    s\" HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" BODY=$(echo \"$RESP\" | sed '$d')" r@ write-line throw
    s\" if [ \"$HTTP_CODE\" = \"428\" ]; then" r@ write-line throw
    s\"   CHALLENGE_ID=$(printf '%s' \"$BODY\" | jq -r '.challenge_id // empty')" r@ write-line throw
    s\"   echo -e '\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m' >&2" r@ write-line throw
    s\"   if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin is not a terminal; re-run interactively' >&2; exit 1; fi" r@ write-line throw
    s\"   echo -n 'Enter OTP: ' >&2" r@ write-line throw
    s\"   read OTP" r@ write-line throw
    s\"   if [ -z \"$OTP\" ]; then echo 'Error: Operation cancelled' >&2; exit 1; fi" r@ write-line throw
    s\"   TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"   MESSAGE=\"$TIMESTAMP:DELETE:/images/$IMAGE_ID:\"" r@ write-line throw
    s\"   SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"   RESP=$(curl -s -w '\\n%{http_code}' -X DELETE \"$UN_API/images/$IMAGE_ID\" --un-auth --un-sudo \"$OTP\" \"$CHALLENGE_ID\")" r@ write-line throw
    s\"   HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" case \"$HTTP_CODE\" in 2[0-9][0-9])" r@ write-line throw
    s\"   printf '\\033[32mImage deleted: %s\\033[0m\\n' \"$IMAGE_ID\"" r@ write-line throw
    s\"   ;;" r@ write-line throw
    2drop
    s\" *)" r@ write-line throw
    s\"   echo -e \"\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m\" >&2" r@ write-line throw
    s\"   echo \"$BODY\" >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\"   ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Image lock
: image-lock ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/lock:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X POST \"$UN_API/images/$IMAGE_ID/lock\" --un-auth >/dev/null && printf '\\033[32mImage locked: %s\\033[0m\\n' \"$IMAGE_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Image unlock
: image-unlock ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/unlock:{}\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/images/$IMAGE_ID/unlock\" --un-auth -H 'Content-Type: application/json' -d '{}')" r@ write-line throw
    s\" HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" BODY=$(echo \"$RESP\" | sed '$d')" r@ write-line throw
    s\" if [ \"$HTTP_CODE\" = \"428\" ]; then" r@ write-line throw
    s\"   CHALLENGE_ID=$(printf '%s' \"$BODY\" | jq -r '.challenge_id // empty')" r@ write-line throw
    s\"   echo -e '\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m' >&2" r@ write-line throw
    s\"   if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin is not a terminal; re-run interactively' >&2; exit 1; fi" r@ write-line throw
    s\"   echo -n 'Enter OTP: ' >&2" r@ write-line throw
    s\"   read OTP" r@ write-line throw
    s\"   if [ -z \"$OTP\" ]; then echo 'Error: Operation cancelled' >&2; exit 1; fi" r@ write-line throw
    s\"   TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"   MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/unlock:{}\"" r@ write-line throw
    s\"   SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"   RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/images/$IMAGE_ID/unlock\" --un-auth -H 'Content-Type: application/json' --un-sudo \"$OTP\" \"$CHALLENGE_ID\" -d '{}')" r@ write-line throw
    s\"   HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" case \"$HTTP_CODE\" in 2[0-9][0-9])" r@ write-line throw
    s\"   printf '\\033[32mImage unlocked: %s\\033[0m\\n' \"$IMAGE_ID\"" r@ write-line throw
    s\"   ;;" r@ write-line throw
    2drop
    s\" *)" r@ write-line throw
    s\"   echo -e \"\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m\" >&2" r@ write-line throw
    s\"   echo \"$BODY\" >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\"   ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Image visibility
: image-visibility ( image-id-addr image-id-len mode-addr mode-len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" MODE=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(jq -cn --arg m \"$MODE\" '{visibility: $m}')" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/visibility:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/images/$IMAGE_ID/visibility\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null && echo -e \"\\x1b[32mImage visibility set to $MODE\\x1b[0m\"" r@ write-line throw
    r> close-file throw
    2drop 2drop \ clean up the stack
    script-run
;

\ Image spawn
: image-spawn ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" NAME=''; PORTS=''" r@ write-line throw
    4 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --name) shift; NAME=${1-} ;;" r@ write-line throw
    s\"     --ports) shift; PORTS=${1-} ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" BODY='{}'" r@ write-line throw
    s\" [ -n \"$NAME\" ] && BODY=$(printf '%s' \"$BODY\" | jq --arg n \"$NAME\" '. + {name: $n}')" r@ write-line throw
    s\" if [ -n \"$PORTS\" ]; then" r@ write-line throw
    s\"   BODY=$(printf '%s' \"$BODY\" | jq -c --arg p \"$PORTS\" '. + {ports: ($p | split(\",\") | map(gsub(\"^[[:space:]]+|[[:space:]]+$\"; \"\")) | map(select(. != \"\")) | if length == 0 then error(\"invalid ports\") else . end | map(if test(\"^[0-9]+$\") then tonumber else error(\"invalid port: \" + .) end | if . >= 1 and . <= 65535 then . else error(\"port out of range\") end))}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/spawn:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/images/$IMAGE_ID/spawn\" -H 'Content-Type: application/json' --un-auth --data-binary @- | jq . && " r@ write-file throw
    s\" echo -e '\\x1b[32mService spawned from image\\x1b[0m'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Image clone
: image-clone ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" NAME=''" r@ write-line throw
    4 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --name) shift; NAME=${1-} ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" BODY='{}'" r@ write-line throw
    s\" [ -n \"$NAME\" ] && BODY=$(printf '%s' \"$BODY\" | jq --arg n \"$NAME\" '. + {name: $n}')" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/clone:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/images/$IMAGE_ID/clone\" -H 'Content-Type: application/json' --un-auth --data-binary @- | jq . && " r@ write-file throw
    s\" echo -e '\\x1b[32mImage cloned\\x1b[0m'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Image publish
: image-publish ( -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" SOURCE_ID=''; SOURCE_TYPE=''; NAME=''; DESCRIPTION=''" r@ write-line throw
    2 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --publish) shift; SOURCE_ID=${1-} ;;" r@ write-line throw
    s\"     --source-type) shift; SOURCE_TYPE=${1-} ;;" r@ write-line throw
    s\"     --name) shift; NAME=${1-} ;;" r@ write-line throw
    s\"     --description) shift; DESCRIPTION=${1-} ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" unsb_pid \"$SOURCE_ID\" source" r@ write-line throw
    s\" [ -z \"$SOURCE_TYPE\" ] && echo -e '\\x1b[31mError: --source-type required (service or snapshot)\\x1b[0m' >&2 && exit 1" r@ write-line throw
    s\" BODY=$(jq -cn --arg t \"$SOURCE_TYPE\" --arg i \"$SOURCE_ID\" '{source_type: $t, source_id: $i}')" r@ write-line throw
    s\" [ -n \"$NAME\" ] && BODY=$(printf '%s' \"$BODY\" | jq --arg n \"$NAME\" '. + {name: $n}')" r@ write-line throw
    s\" [ -n \"$DESCRIPTION\" ] && BODY=$(printf '%s' \"$BODY\" | jq --arg d \"$DESCRIPTION\" '. + {description: $d}')" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/images\" -H 'Content-Type: application/json' --un-auth --data-binary @- | jq . && " r@ write-file throw
    s\" echo -e '\\x1b[32mImage published\\x1b[0m'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Image grant access
: image-grant-access ( image-id-addr image-id-len key-addr key-len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" TRUSTED_KEY=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(jq -cn --arg k \"$TRUSTED_KEY\" '{api_key: $k}')" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/grant:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/images/$IMAGE_ID/grant\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null && echo -e \"\\x1b[32mAccess granted to $TRUSTED_KEY\\x1b[0m\"" r@ write-line throw
    r> close-file throw
    2drop 2drop \ clean up the stack
    script-run
;

\ Image revoke access
: image-revoke-access ( image-id-addr image-id-len key-addr key-len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" TRUSTED_KEY=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(jq -cn --arg k \"$TRUSTED_KEY\" '{api_key: $k}')" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/revoke:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/images/$IMAGE_ID/revoke\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null && echo -e \"\\x1b[32mAccess revoked from $TRUSTED_KEY\\x1b[0m\"" r@ write-line throw
    r> close-file throw
    2drop 2drop \ clean up the stack
    script-run
;

\ Image list trusted
: image-list-trusted ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/images/$IMAGE_ID/trusted:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/images/$IMAGE_ID/trusted\" --un-auth | jq -r '(if type == \"array\" then . else (.trusted_keys // .trusted // []) end) as $k | if ($k | length) == 0 then \"No trusted API keys.\" else ($k[] | if type == \"object\" then (.api_key // .trusted_api_key // tojson) else tostring end) end'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Image transfer: POST /images/{id}/transfer {"to_api_key": KEY}. Our body
\ reaches curl on stdin and our auth via --un-auth, never on argv.
: image-transfer ( image-id-addr image-id-len key-addr key-len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" IMAGE_ID=" r@ write-file throw
    2over r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$IMAGE_ID\" image" r@ write-line throw
    s\" TO_KEY=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" BODY=$(printf '%s' \"$TO_KEY\" | jq -cRs '{to_api_key: .}')" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/images/$IMAGE_ID/transfer:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/images/$IMAGE_ID/transfer\" -H 'Content-Type: application/json' --un-auth --data-binary @- >/dev/null && echo -e \"\\x1b[32mImage $IMAGE_ID transferred to $TO_KEY\\x1b[0m\"" r@ write-line throw
    r> close-file throw
    2drop 2drop \ clean up the stack
    script-run
;

\ Snapshot list
: snapshot-list ( -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/snapshots:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/snapshots\" --un-auth | jq ." r@ write-line throw
    r> close-file throw
    script-run
;

\ Snapshot info
: snapshot-info ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SNAPSHOT_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SNAPSHOT_ID\" snapshot" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:GET:/snapshots/$SNAPSHOT_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X GET \"$UN_API/snapshots/$SNAPSHOT_ID\" --un-auth | jq ." r@ write-line throw
    r> close-file throw
    script-run
;

\ Snapshot restore
: snapshot-restore ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SNAPSHOT_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SNAPSHOT_ID\" snapshot" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/snapshots/$SNAPSHOT_ID/restore:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X POST \"$UN_API/snapshots/$SNAPSHOT_ID/restore\" --un-auth >/dev/null && printf '\\033[32mSnapshot restored: %s\\033[0m\\n' \"$SNAPSHOT_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Snapshot delete
: snapshot-delete ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SNAPSHOT_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SNAPSHOT_ID\" snapshot" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:DELETE:/snapshots/$SNAPSHOT_ID:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X DELETE \"$UN_API/snapshots/$SNAPSHOT_ID\" --un-auth)" r@ write-line throw
    s\" HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" BODY=$(echo \"$RESP\" | sed '$d')" r@ write-line throw
    s\" if [ \"$HTTP_CODE\" = \"428\" ]; then" r@ write-line throw
    s\"   CHALLENGE_ID=$(printf '%s' \"$BODY\" | jq -r '.challenge_id // empty')" r@ write-line throw
    s\"   echo -e '\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m' >&2" r@ write-line throw
    s\"   if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin is not a terminal; re-run interactively' >&2; exit 1; fi" r@ write-line throw
    s\"   echo -n 'Enter OTP: ' >&2" r@ write-line throw
    s\"   read OTP" r@ write-line throw
    s\"   if [ -z \"$OTP\" ]; then echo 'Error: Operation cancelled' >&2; exit 1; fi" r@ write-line throw
    s\"   TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"   MESSAGE=\"$TIMESTAMP:DELETE:/snapshots/$SNAPSHOT_ID:\"" r@ write-line throw
    s\"   SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"   RESP=$(curl -s -w '\\n%{http_code}' -X DELETE \"$UN_API/snapshots/$SNAPSHOT_ID\" --un-auth --un-sudo \"$OTP\" \"$CHALLENGE_ID\")" r@ write-line throw
    s\"   HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" case \"$HTTP_CODE\" in 2[0-9][0-9])" r@ write-line throw
    s\"   printf '\\033[32mSnapshot deleted: %s\\033[0m\\n' \"$SNAPSHOT_ID\"" r@ write-line throw
    s\"   ;;" r@ write-line throw
    2drop
    s\" *)" r@ write-line throw
    s\"   echo -e \"\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m\" >&2" r@ write-line throw
    s\"   echo \"$BODY\" >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\"   ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Snapshot lock
: snapshot-lock ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SNAPSHOT_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SNAPSHOT_ID\" snapshot" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/snapshots/$SNAPSHOT_ID/lock:\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" curl -s -X POST \"$UN_API/snapshots/$SNAPSHOT_ID/lock\" --un-auth >/dev/null && printf '\\033[32mSnapshot locked: %s\\033[0m\\n' \"$SNAPSHOT_ID\"" r@ write-line throw
    2drop
    r> close-file throw
    script-run
;

\ Snapshot unlock
: snapshot-unlock ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SNAPSHOT_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SNAPSHOT_ID\" snapshot" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/snapshots/$SNAPSHOT_ID/unlock:{}\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/snapshots/$SNAPSHOT_ID/unlock\" --un-auth -H 'Content-Type: application/json' -d '{}')" r@ write-line throw
    s\" HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" BODY=$(echo \"$RESP\" | sed '$d')" r@ write-line throw
    s\" if [ \"$HTTP_CODE\" = \"428\" ]; then" r@ write-line throw
    s\"   CHALLENGE_ID=$(printf '%s' \"$BODY\" | jq -r '.challenge_id // empty')" r@ write-line throw
    s\"   echo -e '\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m' >&2" r@ write-line throw
    s\"   if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin is not a terminal; re-run interactively' >&2; exit 1; fi" r@ write-line throw
    s\"   echo -n 'Enter OTP: ' >&2" r@ write-line throw
    s\"   read OTP" r@ write-line throw
    s\"   if [ -z \"$OTP\" ]; then echo 'Error: Operation cancelled' >&2; exit 1; fi" r@ write-line throw
    s\"   TIMESTAMP=$(date +%s)" r@ write-line throw
    s\"   MESSAGE=\"$TIMESTAMP:POST:/snapshots/$SNAPSHOT_ID/unlock:{}\"" r@ write-line throw
    s\"   SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\"   RESP=$(curl -s -w '\\n%{http_code}' -X POST \"$UN_API/snapshots/$SNAPSHOT_ID/unlock\" --un-auth -H 'Content-Type: application/json' --un-sudo \"$OTP\" \"$CHALLENGE_ID\" -d '{}')" r@ write-line throw
    s\"   HTTP_CODE=$(echo \"$RESP\" | tail -1)" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" case \"$HTTP_CODE\" in 2[0-9][0-9])" r@ write-line throw
    s\"   printf '\\033[32mSnapshot unlocked: %s\\033[0m\\n' \"$SNAPSHOT_ID\"" r@ write-line throw
    s\"   ;;" r@ write-line throw
    2drop
    s\" *)" r@ write-line throw
    s\"   echo -e \"\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m\" >&2" r@ write-line throw
    s\"   echo \"$BODY\" >&2" r@ write-line throw
    s\"   exit 1" r@ write-line throw
    s\"   ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    r> close-file throw
    script-run
;

\ Snapshot clone
: snapshot-clone ( addr len -- )
    get-api-key 2drop  \ credential check only; our script re-reads our public key
    script-begin >r
    s\" #!/bin/bash\nUN_API=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ \"${UN_API%/}\" != \"$UN_API\" ]; do UN_API=${UN_API%/}; done" r@ write-line throw
    s\" SNAPSHOT_ID=" r@ write-file throw
    2dup r@ write-sh-quoted
    s\" \n" r@ write-file throw
    s\" unsb_pid \"$SNAPSHOT_ID\" snapshot" r@ write-line throw
    s\" PUBLIC_KEY=" r@ write-file throw
    get-public-key r@ write-sh-quoted
    s\" \n" r@ write-file throw
    r@ write-sk
    s\" CLONE_TYPE='session'; NAME=''; PORTS=''; UN_SHELL=''" r@ write-line throw
    4 r@ write-set-args
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case \"$1\" in" r@ write-line throw
    s\"     --type) shift; CLONE_TYPE=${1-} ;;" r@ write-line throw
    s\"     --name) shift; NAME=${1-} ;;" r@ write-line throw
    s\"     --ports) shift; PORTS=${1-} ;;" r@ write-line throw
    s\"     --shell) shift; UN_SHELL=${1-} ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\"   shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" BODY=$(jq -cn --arg t \"$CLONE_TYPE\" '{type: $t}')" r@ write-line throw
    s\" [ -n \"$NAME\" ] && BODY=$(printf '%s' \"$BODY\" | jq --arg n \"$NAME\" '. + {name: $n}')" r@ write-line throw
    s\" if [ -n \"$PORTS\" ]; then" r@ write-line throw
    s\"   BODY=$(printf '%s' \"$BODY\" | jq -c --arg p \"$PORTS\" '. + {ports: ($p | split(\",\") | map(gsub(\"^[[:space:]]+|[[:space:]]+$\"; \"\")) | map(select(. != \"\")) | if length == 0 then error(\"invalid ports\") else . end | map(if test(\"^[0-9]+$\") then tonumber else error(\"invalid port: \" + .) end | if . >= 1 and . <= 65535 then . else error(\"port out of range\") end))}') || exit 1" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" [ -n \"$UN_SHELL\" ] && BODY=$(printf '%s' \"$BODY\" | jq --arg s \"$UN_SHELL\" '. + {shell: $s}')" r@ write-line throw
    s\" TIMESTAMP=$(date +%s)" r@ write-line throw
    s\" MESSAGE=\"$TIMESTAMP:POST:/snapshots/$SNAPSHOT_ID/clone:$BODY\"" r@ write-line throw
    s\" SIGNATURE=$(echo -n \"$MESSAGE\" | unsb_hmac)" r@ write-line throw
    s\" printf '%s' \"$BODY\" | curl -s -X POST \"$UN_API/snapshots/$SNAPSHOT_ID/clone\" -H 'Content-Type: application/json' --un-auth --data-binary @- | jq . && " r@ write-file throw
    s\" echo -e '\\x1b[32mSnapshot cloned\\x1b[0m'" r@ write-line throw
    r> close-file throw
    script-run
;

\ Handle snapshot subcommand
: handle-snapshot ( -- )
    sargc 3 < if
        snapshot-list
        last-rc @ (bye)
    then

    2 sarg 2dup s\" --list" compare 0= if
        2drop snapshot-list
        last-rc @ (bye)
    then

    2dup s\" -l" compare 0= if
        2drop snapshot-list
        last-rc @ (bye)
    then

    2dup s\" --info" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --info requires snapshot ID" type cr
            1 (bye)
        then
        3 sarg snapshot-info
        last-rc @ (bye)
    then

    2dup s\" --restore" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --restore requires snapshot ID" type cr
            1 (bye)
        then
        3 sarg snapshot-restore
        last-rc @ (bye)
    then

    2dup s\" --delete" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --delete requires snapshot ID" type cr
            1 (bye)
        then
        3 sarg snapshot-delete
        last-rc @ (bye)
    then

    2dup s\" --lock" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --lock requires snapshot ID" type cr
            1 (bye)
        then
        3 sarg snapshot-lock
        last-rc @ (bye)
    then

    2dup s\" --unlock" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --unlock requires snapshot ID" type cr
            1 (bye)
        then
        3 sarg snapshot-unlock
        last-rc @ (bye)
    then

    2dup s\" --clone" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --clone requires snapshot ID" type cr
            1 (bye)
        then
        3 sarg snapshot-clone
        last-rc @ (bye)
    then

    2drop
    s\" Error: Use --list, --info ID, --restore ID, --delete ID, --lock ID, --unlock ID, or --clone ID" type cr
    1 (bye)
;

\ Handle image subcommand
: handle-image ( -- )
    sargc 3 < if
        s\" Error: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY" type cr
        1 (bye)
    then

    2 sarg 2dup s\" --list" compare 0= if
        2drop image-list
        last-rc @ (bye)
    then

    2dup s\" -l" compare 0= if
        2drop image-list
        last-rc @ (bye)
    then

    2dup s\" --owned" compare 0= if
        2drop s\" owned" image-list-filter
        last-rc @ (bye)
    then

    2dup s\" --shared" compare 0= if
        2drop s\" shared" image-list-filter
        last-rc @ (bye)
    then

    2dup s\" --public" compare 0= if
        2drop s\" public" image-list-filter
        last-rc @ (bye)
    then

    2dup s\" --grant" compare 0= if
        2drop
        sargc 5 < if
            s\" Error: --grant requires image ID and API key" type cr
            1 (bye)
        then
        3 sarg 4 sarg image-grant-access
        last-rc @ (bye)
    then

    2dup s\" --revoke" compare 0= if
        2drop
        sargc 5 < if
            s\" Error: --revoke requires image ID and API key" type cr
            1 (bye)
        then
        3 sarg 4 sarg image-revoke-access
        last-rc @ (bye)
    then

    2dup s\" --trusted" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --trusted requires image ID" type cr
            1 (bye)
        then
        3 sarg image-list-trusted
        last-rc @ (bye)
    then

    2dup s\" --transfer" compare 0= if
        2drop
        sargc 5 < if
            s\" Error: --transfer requires image ID and API key" type cr
            1 (bye)
        then
        3 sarg 4 sarg image-transfer
        last-rc @ (bye)
    then

    2dup s\" --info" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --info requires image ID" type cr
            1 (bye)
        then
        3 sarg image-info
        last-rc @ (bye)
    then

    2dup s\" --delete" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --delete requires image ID" type cr
            1 (bye)
        then
        3 sarg image-delete
        last-rc @ (bye)
    then

    2dup s\" --lock" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --lock requires image ID" type cr
            1 (bye)
        then
        3 sarg image-lock
        last-rc @ (bye)
    then

    2dup s\" --unlock" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --unlock requires image ID" type cr
            1 (bye)
        then
        3 sarg image-unlock
        last-rc @ (bye)
    then

    2dup s\" --publish" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --publish requires source ID" type cr
            1 (bye)
        then
        image-publish
        last-rc @ (bye)
    then

    2dup s\" --visibility" compare 0= if
        2drop
        sargc 5 < if
            s\" Error: --visibility requires image ID and mode" type cr
            1 (bye)
        then
        3 sarg 4 sarg image-visibility
        last-rc @ (bye)
    then

    2dup s\" --spawn" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --spawn requires image ID" type cr
            1 (bye)
        then
        3 sarg image-spawn
        last-rc @ (bye)
    then

    2dup s\" --clone" compare 0= if
        2drop
        sargc 4 < if
            s\" Error: --clone requires image ID" type cr
            1 (bye)
        then
        3 sarg image-clone
        last-rc @ (bye)
    then

    2drop
    s\" Error: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY" type cr
    1 (bye)
;

\ paas logs: platform logs from our portal (partner keys with log access).
\ GET {UNSANDBOX_PORTAL_URL}/logs/{all|api|portal|pool/NODE}[/stream]; our
\ HMAC signs "ts:GET:path:" (path only, no query). Our options reach bash
\ only as write-sh-quoted words in `set --`; bash parses them, so no option
\ value is ever script text. Batch: 30s connect, 120s total, cursor written
\ atomically (0600, temp + rename, symlinks refused). Follow (SSE): fresh
\ signature per connection, 120s idle detection (no overall max-time),
\ reconnect backoff 2s doubling to 30s, since / since_id resume.
: paas-logs ( -- )
    script-begin >r
    s\" #!/bin/bash" r@ write-line throw
    s\" set --" r@ write-file throw
    sargc 3 ?do
        \ r@ is our loop index here: address our script buffer directly
        s\"  " script-fid write-file throw
        i sarg script-fid write-sh-quoted
    loop
    s\" \n" r@ write-file throw
    account-index @ 0>= if
        s\" PUBLIC_KEY=" r@ write-file throw
        get-public-key r@ write-sh-quoted
        s\" \n" r@ write-file throw
    else
        s\" PUBLIC_KEY=${UNSANDBOX_PUBLIC_KEY:-$UNSANDBOX_API_KEY}" r@ write-line throw
    then
    r@ write-sk
    s\" UN_SRC=all; UN_LINES=; UN_SINCE=; UN_GREP=; UN_LEVEL=; UN_JSON=0; UN_FOLLOW=0; UN_CURSOR=; UN_HELP=0" r@ write-line throw
    s\" while [ $# -gt 0 ]; do" r@ write-line throw
    s\"   case $1 in" r@ write-line throw
    s\"     -p) [ $# -ge 2 ] && { PUBLIC_KEY=$2; shift; } ;;" r@ write-line throw
    s\"     -k) [ $# -ge 2 ] && { SECRET_KEY=$2; shift; } ;;" r@ write-line throw
    s\"     --source) [ $# -ge 2 ] && { UN_SRC=$2; shift; } ;;" r@ write-line throw
    s\"     --all) UN_SRC=all ;;" r@ write-line throw
    s\"     --api) UN_SRC=api ;;" r@ write-line throw
    s\"     --portal) UN_SRC=portal ;;" r@ write-line throw
    s\"     --pool) [ $# -ge 2 ] && { UN_SRC=pool/$2; shift; } ;;" r@ write-line throw
    s\"     --lines|-n) [ $# -ge 2 ] && { UN_LINES=$2; shift; } ;;" r@ write-line throw
    s\"     --since) [ $# -ge 2 ] && { UN_SINCE=$2; shift; } ;;" r@ write-line throw
    s\"     --grep) [ $# -ge 2 ] && { UN_GREP=$2; shift; } ;;" r@ write-line throw
    s\"     --level|-l) [ $# -ge 2 ] && { UN_LEVEL=$2; shift; } ;;" r@ write-line throw
    s\"     --cursor-file) [ $# -ge 2 ] && { UN_CURSOR=$2; shift; } ;;" r@ write-line throw
    s\"     --cursor-file=*) UN_CURSOR=${1#--cursor-file=} ;;" r@ write-line throw
    s\"     --follow|-f) UN_FOLLOW=1 ;;" r@ write-line throw
    s\"     --json) UN_JSON=1 ;;" r@ write-line throw
    s\"     -h|--help) UN_HELP=1 ;;" r@ write-line throw
    s\"     -*) ;;" r@ write-line throw
    s\"     *) UN_SRC=$1 ;;" r@ write-line throw
    s\"   esac; shift" r@ write-line throw
    s\" done" r@ write-line throw
    s\" if [ \"$UN_HELP\" = 1 ]; then printf '%s\\n' 'Usage: un.forth paas logs [options]' '' 'Fetch or stream PaaS production logs.' '' 'Sources:' \\" r@ write-line throw
    s\"   '  --all              All sources (default)' '  --api              API server logs' '  --portal           Portal server logs' \\" r@ write-line throw
    s\"   '  --pool NODE        Pool node logs (e.g., cammy, ai)' '  --source SOURCE    Source string (api, portal, pool/cammy, all)' '' 'Options:' \\" r@ write-line throw
    s\"   '  --lines N, -n N    Number of lines (default: 100, max: 10000)' '  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)' \\" r@ write-line throw
    s\"   '  --grep PATTERN     Filter log lines by pattern' '  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit' \\" r@ write-line throw
    s\"   '  --follow, -f       Follow logs in real-time (Ctrl+C to stop)' '  --json             Output raw JSON response' \\" r@ write-line throw
    s\"   '  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)' '  -p KEY             Public key' '  -k KEY             Secret key' \\" r@ write-line throw
    s\"   '  -h                 Show this help' '' 'Requires a partner API key with log access enabled.' >&2; exit 0; fi" r@ write-line throw
    s\" [ -n \"$PUBLIC_KEY\" ] && [ -n \"$SECRET_KEY\" ] || { echo \"Error: API credentials required (UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY, -p KEY -k KEY, or --account N)\" >&2; exit 1; }" r@ write-line throw
    s\" UN_PK=$(printf %s \"$PUBLIC_KEY\" | LC_ALL=C tr -d '\\000-\\037\\177'); UN_PK=${UN_PK//\\\\/\\\\\\\\}; UN_PK=${UN_PK//\\\"/\\\\\\\"}" r@ write-line throw
    s\" un_sign() { printf %s \"$1\" | unsb_hmac; }" r@ write-line throw
    s\" PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while [ \"${PB%/}\" != \"$PB\" ]; do PB=${PB%/}; done" r@ write-line throw
    s\" DASH=$(printf '\\342\\200\\224'); UN_SRC=${UN_SRC:-all}" r@ write-line throw
    s\" case $UN_SRC in" r@ write-line throw
    s\"   all|api|portal) ;;" r@ write-line throw
    s\"   pool/*) N=${UN_SRC#pool/}; case $N in ''|.|..|*[!A-Za-z0-9._-]*) echo \"Error: Invalid log source: $UN_SRC\" >&2; exit 1 ;; esac ;;" r@ write-line throw
    s\"   *) echo \"Error: Invalid log source: $UN_SRC\" >&2; exit 1 ;;" r@ write-line throw
    s\" esac" r@ write-line throw
    s\" N=0; if [[ $UN_LINES =~ ^[[:space:]]*(-?)([0-9]{1,9}) ]]; then N=$((10#${BASH_REMATCH[2]})); [ -n \"${BASH_REMATCH[1]}\" ] && N=$((-N)); fi" r@ write-line throw
    s\" [ -z \"$UN_LINES\" ] && N=100; [ \"$N\" -lt 1 ] && N=1; [ \"$N\" -gt 10000 ] && N=10000; UN_LINES=$N" r@ write-line throw
    s\" CUR=$UN_CURSOR; [ -z \"$CUR\" ] && [ -n \"$HOME\" ] && CUR=$HOME/.unsandbox/paas_log_cursor" r@ write-line throw
    s\" if [ -z \"$UN_SINCE\" ]; then UN_SINCE=5m; T0=; [ -n \"$CUR\" ] && [ ! -L \"$CUR\" ] && [ -f \"$CUR\" ] && T0=$(head -n1 -- \"$CUR\" 2>/dev/null)" r@ write-line throw
    s\"   case $T0 in ''|*[!0-9]*) ;; *) if [ \"${#T0}\" -le 12 ] && [ \"$T0\" -gt 0 ]; then A=$(( $(date +%s) - T0 )); [ \"$A\" -lt 5 ] && A=5; UN_SINCE=${A}s; fi ;; esac" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" ue() { local LC_ALL=C s=$1 o= c i; for ((i=0;i<${#s};i++)); do c=${s:i:1}; case $c in [a-zA-Z0-9.~_-]) o+=$c ;; *) printf -v c '%%%02X' \"'$c\"; o+=$c ;; esac; done; printf %s \"$o\"; }" r@ write-line throw
    s\" qa() { [ -n \"$2\" ] && Q=\"$Q${Q:+&}$1=$(ue \"$2\")\"; return 0; }" r@ write-line throw
    s\" wcur() { local d t; [ -n \"$CUR\" ] || return 0; d=$(dirname -- \"$CUR\"); [ -z \"$UN_CURSOR\" ] && { mkdir -p -- \"$d\" && chmod 700 -- \"$d\"; } 2>/dev/null" r@ write-line throw
    s\"   [ -L \"$CUR\" ] && return 0; t=$(mktemp \"$d/.paas_log_cursor.XXXXXX\" 2>/dev/null) || return 0" r@ write-line throw
    s\"   { chmod 600 -- \"$t\" && date +%s > \"$t\" && mv -f -- \"$t\" \"$CUR\"; } 2>/dev/null || rm -f -- \"$t\"; return 0; }" r@ write-line throw
    s\" st() { awk 'substr($1,1,5)==\"HTTP/\"{c=$2} END{print c+0}' \"$1\" 2>/dev/null; }" r@ write-line throw
    s\" credit() { jq -e '(.error // \"\") as $e | ([\"credit_required\",\"out_of_credit\",\"payment_required\",\"insufficient_credit\"] | index([$e])) or ((.buy_credit_url // (.fund | objects | .card_url) // .topup_url // \"\") | tostring | length > 0)' \"$1\" >/dev/null 2>&1; }" r@ write-line throw
    s\" herr() { local e m ra; e=$(jq -r '.error // empty' \"$2\" 2>/dev/null); m=$(jq -r '.message // .error // empty' \"$2\" 2>/dev/null)" r@ write-line throw
    s\"   case $1 in" r@ write-line throw
    s\"     401) echo \"Error: HTTP 401 $DASH authentication failed${m:+ ($m)}\" >&2 ;;" r@ write-line throw
    s\"     402) echo \"Error: HTTP 402 $DASH payment required${m:+: $m}\" >&2; echo \"Visit $PB/buy-credit to add credit\" >&2 ;;" r@ write-line throw
    s\"     403) if credit \"$2\"; then echo \"Error: HTTP 403 $DASH ${m:-credit required}\" >&2; echo \"Visit $PB/buy-credit to add credit\" >&2" r@ write-line throw
    s\"          else echo \"Error: HTTP 403 $DASH forbidden (log access not enabled for this key)\" >&2; fi ;;" r@ write-line throw
    s\"     429) ra=$(awk 'tolower($1)==\"retry-after:\"{v=$2} END{print v}' \"$3\" 2>/dev/null | tr -dc 0-9)" r@ write-line throw
    s\"          echo \"Error: HTTP 429 $DASH rate limited, retry later${ra:+ (Retry-After: ${ra}s)}\" >&2 ;;" r@ write-line throw
    s\"     0) echo \"Error: Network error fetching logs\" >&2 ;;" r@ write-line throw
    s\"     *) echo \"Error: HTTP $1${e:+ $DASH $e}\" >&2 ;;" r@ write-line throw
    s\"   esac; }" r@ write-line throw
    s\" fmt() { jq -r 'if type == \"object\" then (if .source != null then ((.source | tostring) as $s | $s + ((\" \" * (12 - ($s | length))) // \"\") + \" \" + (.line // \"\" | tostring)) else (.line // \"\" | tostring) end) elif type == \"string\" then . else tostring end'; }" r@ write-line throw
    s\" pg() { local p=$1 q=$2 o=$3 h=$4 ts sig; shift 4; ts=$(date +%s); sig=$(un_sign \"$ts:GET:$p:\")" r@ write-line throw
    s\"   printf 'header = \"Authorization: Bearer %s\"\\nheader = \"X-Timestamp: %s\"\\nheader = \"X-Signature: %s\"\\n' \"$UN_PK\" \"$ts\" \"$sig\" | command curl -s --connect-timeout 30 -K - \"$@\" -D \"$h\" -o \"$o\" \"$PB$p${q:+?$q}\"; }" r@ write-line throw
    s\" TD=$(umask 077; mktemp -d) || exit 1; trap 'rm -rf \"$TD\"' EXIT" r@ write-line throw
    s\" if [ \"$UN_FOLLOW\" != 1 ]; then" r@ write-line throw
    s\"   Q=; qa lines \"$UN_LINES\"; qa since \"$UN_SINCE\"; qa grep \"$UN_GREP\"; qa level \"$UN_LEVEL\"" r@ write-line throw
    s\"   pg \"/logs/$UN_SRC\" \"$Q\" \"$TD/b\" \"$TD/h\" --max-time 120 || { echo \"Error: Network error fetching logs\" >&2; exit 1; }" r@ write-line throw
    s\"   C=$(st \"$TD/h\"); [ \"$C\" = 200 ] || { herr \"$C\" \"$TD/b\" \"$TD/h\"; exit 1; }" r@ write-line throw
    s\"   wcur" r@ write-line throw
    s\"   if [ \"$UN_JSON\" = 1 ]; then cat \"$TD/b\"; echo; exit 0; fi" r@ write-line throw
    s\"   jq -e '.lines | type == \"array\"' \"$TD/b\" >/dev/null 2>&1 || { echo \"Error: Invalid response format\" >&2; exit 1; }" r@ write-line throw
    s\"   jq -c '.lines[]' \"$TD/b\" | fmt; exit 0" r@ write-line throw
    s\" fi" r@ write-line throw
    s\" echo \"Streaming $UN_SRC logs... (Ctrl+C to stop)\" >&2" r@ write-line throw
    s\" trap 'rm -rf \"$TD\"; wcur; echo >&2; echo \"Stream stopped.\" >&2; exit 0' INT TERM" r@ write-line throw
    s\" DL=2; LR=0; SID=; RC=0" r@ write-line throw
    s\" while :; do" r@ write-line throw
    s\"   Q=; qa grep \"$UN_GREP\"; qa level \"$UN_LEVEL\"" r@ write-line throw
    s\"   if [ \"$RC\" = 1 ] && [ \"$LR\" -gt 0 ]; then G=$(( $(date +%s) - LR + 5 )); [ \"$G\" -lt 10 ] && G=10; qa since \"${G}s\"; fi" r@ write-line throw
    s\"   [ \"$RC\" = 1 ] && qa since_id \"$SID\"" r@ write-line throw
    s\"   : > \"$TD/h\"; : > \"$TD/b\"; rm -f \"$TD/l\" \"$TD/i\"; T0=$(date +%s)" r@ write-line throw
    s\"   pg \"/logs/$UN_SRC/stream\" \"$Q\" - \"$TD/h\" -N --http1.1 -y 120 -Y 1 -H \"Accept: text/event-stream\" ${SID:+-H \"Last-Event-ID: $SID\"} | while IFS= read -r L; do" r@ write-line throw
    s\"     L=${L%$'\\r'}" r@ write-line throw
    s\"     case $L in" r@ write-line throw
    s\"       id:*) L=${L#id:}; printf %s \"${L# }\" | tr -cd 'A-Za-z0-9._:-' > \"$TD/i\"; continue ;;" r@ write-line throw
    s\"       data:*) D=${L#data:}; D=${D# } ;;" r@ write-line throw
    s\"       \"{\"*) printf '%s\\n' \"$L\" > \"$TD/b\"; continue ;;" r@ write-line throw
    s\"       *) continue ;;" r@ write-line throw
    s\"     esac" r@ write-line throw
    s\"     [ \"$D\" = :keepalive ] && continue" r@ write-line throw
    s\"     date +%s > \"$TD/l\"" r@ write-line throw
    s\"     if printf %s \"$D\" | jq -e 'type == \"object\"' >/dev/null 2>&1; then printf %s \"$D\" | jq -c 'select(has(\"line\"))' | fmt" r@ write-line throw
    s\"     else printf '%s\\n' \"$D\"; fi" r@ write-line throw
    s\"   done" r@ write-line throw
    s\"   [ -s \"$TD/l\" ] && LR=$(cat \"$TD/l\"); [ -s \"$TD/i\" ] && SID=$(cat \"$TD/i\")" r@ write-line throw
    s\"   C=$(st \"$TD/h\"); [ $(( $(date +%s) - T0 )) -gt 30 ] && DL=2" r@ write-line throw
    s\"   case $C in" r@ write-line throw
    s\"     0|200|429|5??) ;;" r@ write-line throw
    s\"     401) echo \"Error: HTTP 401 (auth failed)\" >&2; exit 1 ;;" r@ write-line throw
    s\"     403) if [ -s \"$TD/b\" ] && credit \"$TD/b\"; then herr 403 \"$TD/b\" \"$TD/h\"; else echo \"Error: HTTP 403 (auth failed)\" >&2; fi; exit 1 ;;" r@ write-line throw
    s\"     *) herr \"$C\" \"$TD/b\" \"$TD/h\"; exit 1 ;;" r@ write-line throw
    s\"   esac" r@ write-line throw
    s\"   sleep \"$DL\"; DL=$((DL * 2)); [ \"$DL\" -gt 30 ] && DL=30; RC=1" r@ write-line throw
    s\" done" r@ write-line throw
    r> close-file throw
    script-run last-rc @ (bye)
;

: paas-usage ( -- )
    s\" Usage: gforth un.forth paas <command> [options]" stderr write-line drop
    s\" " stderr write-line drop
    s\" Commands:" stderr write-line drop
    s\"   logs    Fetch or stream production logs" stderr write-line drop
    s\" " stderr write-line drop
    s\" Run 'gforth un.forth paas <command> -h' for help on a specific command." stderr write-line drop
;

\ Handle paas subcommand: paas logs [options]
: handle-paas ( -- )
    sargc 3 < if
        paas-usage
        1 (bye)
    then
    2 sarg 2dup s\" logs" compare 0<> if
        s\" Error: Unknown paas command '" stderr write-file drop
        stderr write-file drop
        s\" '" stderr write-line drop
        s\" Run 'gforth un.forth paas' for available commands." stderr write-line drop
        1 (bye)
    then
    2drop
    paas-logs
;

\ Usage text (shared by no-args, -e from `gforth un.forth -e bye`, and --help)
: print-usage
    s\" Usage: gforth un.forth [-a] [-o DIR] <source_file>" type cr
    s\"          -a, --artifacts      Return and save artifacts from /tmp/artifacts/" type cr
    s\"          -o, --output DIR     Artifact output directory (implies -a, default .)" type cr
    s\"        gforth un.forth session [options]" type cr
    s\"        gforth un.forth service [options]" type cr
    s\"          (--show-freeze-page ID, --no-show-freeze-page ID, --auto-unfreeze ID, --no-auto-unfreeze ID)" type cr
    s\"          (--fork ID [--name NAME] [--ports PORTS] [-v|--vcpu N] [-n|--network MODE] [--no-start] [--json])" type cr
    s\"          (--cron ID [--json], --cron-set ID SCHEDULE COMMAND [--max-unattended N] [--json])" type cr
    s\"          (--cron-sync ID [--max-unattended N] [--json], --cron-clear ID [--json])" type cr
    s\"        gforth un.forth image [options]" type cr
    s\"        gforth un.forth key [options]" type cr
    s\"        gforth un.forth key --buy-credit (buy credit)" type cr
    s\"        gforth un.forth key --rotate [--otp CODE]" type cr
    s\"        gforth un.forth languages [--json]" type cr
    s\"        gforth un.forth paas logs [options]" type cr
    s\" Image options:" type cr
    s\"   --list               List all images" type cr
    s\"   --owned              List images owned by this key" type cr
    s\"   --shared             List images shared with this key" type cr
    s\"   --public             List public images" type cr
    s\"   --info ID            Get image details" type cr
    s\"   --delete ID          Delete image" type cr
    s\"   --lock ID            Lock image" type cr
    s\"   --unlock ID          Unlock image" type cr
    s\"   --publish ID         Publish from service/snapshot (needs --source-type)" type cr
    s\"   --source-type TYPE   Source type (service or snapshot)" type cr
    s\"   --description TEXT   Description for published image" type cr
    s\"   --visibility ID MODE Set visibility (private|unlisted|public)" type cr
    s\"   --spawn ID           Spawn service from image" type cr
    s\"   --clone ID           Clone image" type cr
    s\"   --grant ID KEY       Grant an API key access to an image" type cr
    s\"   --revoke ID KEY      Revoke an API key's access to an image" type cr
    s\"   --trusted ID         List API keys with access to an image" type cr
    s\"   --transfer ID KEY    Transfer image ownership to another API key" type cr
    s\" Commands:" type cr
    s\"   paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)" type cr
    s\" Global: --os OS   Target OS: linux (default) or freebsd (execute, session, service)" type cr
    s\"         -n MODE   Network: zerotrust or semitrusted (execute, session, service)" type cr
;

\ Main program
: main
    \ No arguments, or invoked as `gforth un.forth -e bye` (how unsandbox runs
    \ Forth: argc is 3 and 1 arg is "-e"): print usage and exit 1.
    argc @ 2 < if
        print-usage
        1 (bye)
    then
    1 arg s\" -e" compare 0= if
        print-usage
        1 (bye)
    then

    \ -h / --help: print usage and exit 0
    1 arg 2dup s\" -h" compare 0= >r s\" --help" compare 0= r> or if
        print-usage
        last-rc @ (bye)
    then

    \ Global options before our subcommand: --account N, --account=N, --os OS, --os=OS
    \ (consumed with shift-args, so handlers see our subcommand at arg 1)
    begin
        argc @ 2 < if false else
        1 arg 2dup s\" --account" compare 0= if
            2drop
            argc @ 3 < if
                s\" Error: --account requires a non-negative integer" stderr write-line drop
                1 (bye)
            then
            2 arg parse-account-index account-index !
            shift-args shift-args true
        else 2dup 10 min s\" --account=" compare 0= if
            10 /string parse-account-index account-index !
            shift-args true
        else 2dup s\" --os" compare 0= if
            2drop
            argc @ 3 < if
                s\" Error: --os requires a value: linux or freebsd" stderr write-line drop
                1 (bye)
            then
            2 arg set-target-os
            shift-args shift-args true
        else 2dup 5 min s\" --os=" compare 0= if
            5 /string set-target-os
            shift-args true
        else 2dup s\" -n" compare 0= >r 2dup s\" --network" compare 0= r> or if
            2drop
            argc @ 3 < if network-missing then
            2 arg set-network-mode
            shift-args shift-args true
        else
            2drop false
        then then then then then then
    0= until

    sargc 2 < if
        s\" Error: missing source file or subcommand" type cr
        1 (bye)
    then

    \ Get subcommand (adjusted for arg-shift)
    1 arg-shift @ + arg

    \ Check for subcommands
    2dup s\" session" compare 0= if
        2drop handle-session
        last-rc @ (bye)
    then

    2dup s\" service" compare 0= if
        2drop handle-service
        last-rc @ (bye)
    then

    2dup s\" image" compare 0= if
        2drop handle-image
        last-rc @ (bye)
    then

    2dup s\" snapshot" compare 0= if
        2drop handle-snapshot
        last-rc @ (bye)
    then

    2dup s\" jobs" compare 0= if
        2drop handle-jobs
        last-rc @ (bye)
    then

    2dup s\" key" compare 0= if
        2drop handle-key
        last-rc @ (bye)
    then

    2dup s\" languages" compare 0= if
        2drop handle-languages
        last-rc @ (bye)
    then

    2dup s\" paas" compare 0= if
        2drop handle-paas
        last-rc @ (bye)
    then

    \ Default: execute file ([-a] [-o DIR] [--async] <source_file>, flags in any order)
    2drop parse-execute-args
    want-async @ if execute-async else execute-file then
;

main
