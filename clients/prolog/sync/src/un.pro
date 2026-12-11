#!/usr/bin/env swipl
% PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
%
% This is free public domain software for the public good of a permacomputer hosted
% at permacomputer.com - an always-on computer by the people, for the people. One
% which is durable, easy to repair, and distributed like tap water for machine
% learning intelligence.
%
% The permacomputer is community-owned infrastructure optimized around four values:
%
%   TRUTH    - First principles, math & science, open source code freely distributed
%   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
%   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
%   LOVE     - Be yourself without hurting others, cooperation through natural law
%
% This software contributes to that vision by enabling code execution across 42+
% programming languages through a unified interface, accessible to all. Code is
% seeds to sprout on any abandoned technology.
%
% Learn more: https://www.permacomputer.com
%
% Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
% software, either in source code form or as a compiled binary, for any purpose,
% commercial or non-commercial, and by any means.
%
% NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
%
% That said, our permacomputer's digital membrane stratum continuously runs unit,
% integration, and functional tests on all of it's own software - with our
% permacomputer monitoring itself, repairing itself, with minimal human in the
% loop guidance. Our agents do their best.
%
% Copyright 2025 TimeHexOn & foxhop & russell@unturf
% https://www.timehexon.com
% https://www.foxhop.net
% https://www.unturf.com/software


:- initialization(main, main).

% Initialize global account index to -1 (not set)
:- nb_setval(account_index, -1).

% Constants
languages_cache_ttl(3600).  % 1 hour cache TTL
sdk_version('4.4.0').       % kept in sync with VERSION by scripts/set-version.sh

% Get languages cache file path
% Fails when HOME is unset or empty: no cache instead of /.unsandbox/...
languages_cache_file(Path) :-
    getenv('HOME', Home), Home \= '',
    atomic_list_concat([Home, '/.unsandbox/languages.json'], Path).

% Extension to language mapping
ext_lang('.py', 'python').
ext_lang('.js', 'javascript').
ext_lang('.mjs', 'javascript').
ext_lang('.cjs', 'javascript').
ext_lang('.ts', 'typescript').
ext_lang('.rb', 'ruby').
ext_lang('.php', 'php').
ext_lang('.pl', 'perl').
ext_lang('.pm', 'perl').
ext_lang('.raku', 'raku').
ext_lang('.rakumod', 'raku').
ext_lang('.p6', 'raku').
ext_lang('.pl6', 'raku').
ext_lang('.sh', 'bash').
ext_lang('.bash', 'bash').
ext_lang('.r', 'r').
ext_lang('.lua', 'lua').
ext_lang('.go', 'go').
ext_lang('.rs', 'rust').
ext_lang('.c', 'c').
ext_lang('.cpp', 'cpp').
ext_lang('.cc', 'cpp').
ext_lang('.cxx', 'cpp').
ext_lang('.java', 'java').
ext_lang('.kt', 'kotlin').
ext_lang('.kts', 'kotlin').
ext_lang('.m', 'objc').
ext_lang('.cs', 'csharp').
ext_lang('.fs', 'fsharp').
ext_lang('.fsx', 'fsharp').
ext_lang('.hs', 'haskell').
ext_lang('.ml', 'ocaml').
ext_lang('.clj', 'clojure').
ext_lang('.scm', 'scheme').
ext_lang('.ss', 'scheme').
ext_lang('.erl', 'erlang').
ext_lang('.ex', 'elixir').
ext_lang('.exs', 'elixir').
ext_lang('.jl', 'julia').
ext_lang('.d', 'd').
ext_lang('.nim', 'nim').
ext_lang('.zig', 'zig').
ext_lang('.v', 'v').
ext_lang('.cr', 'crystal').
ext_lang('.dart', 'dart').
ext_lang('.groovy', 'groovy').
ext_lang('.f', 'fortran').
ext_lang('.f90', 'fortran').
ext_lang('.f95', 'fortran').
ext_lang('.f03', 'fortran').
ext_lang('.f08', 'fortran').
ext_lang('.lisp', 'commonlisp').
ext_lang('.cl', 'commonlisp').
ext_lang('.lsp', 'lumbda').
ext_lang('.cob', 'cobol').
ext_lang('.cbl', 'cobol').
ext_lang('.tcl', 'tcl').
ext_lang('.awk', 'awk').
ext_lang('.pro', 'prolog').
ext_lang('.p', 'prolog').
ext_lang('.4th', 'forth').
ext_lang('.forth', 'forth').
ext_lang('.fth', 'forth').
ext_lang('.ps1', 'powershell').

% Compound suffixes, checked before our single extension
compound_ext_lang('.deno.ts', 'deno').
compound_ext_lang('.dotnet.cs', 'dotnet').

% Detect language from filename. A compound suffix wins over our single
% extension (x.deno.ts is deno, x.ts typescript) and needs a stem: a bare
% ".deno.ts" is not deno.
detect_language(Filename, Language) :-
    file_base_name(Filename, Base),
    downcase_atom(Base, BaseLower),
    atom_length(BaseLower, BaseLen),
    compound_ext_lang(Suffix, Language),
    atom_length(Suffix, SuffixLen),
    BaseLen > SuffixLen,
    sub_atom(BaseLower, _, SuffixLen, 0, Suffix), !.
detect_language(Filename, Language) :-
    file_name_extension(_, Ext, Filename),
    downcase_atom(Ext, ExtLower),
    atomic_list_concat(['.', ExtLower], ExtWithDot),
    ext_lang(ExtWithDot, Language), !.
detect_language(_, 'unknown').

% Read entire file into string
read_file_content(Filename, Content) :-
    open(Filename, read, Stream),
    read_string(Stream, _, Content),
    close(Stream).

% Load credentials from accounts.csv at 0-indexed row
% Tries ~/.unsandbox/accounts.csv first, then ./accounts.csv
% An unset or empty HOME skips ~/.unsandbox and falls through to ./accounts.csv.
load_accounts_csv(Index, PK, SK) :-
    (   getenv('HOME', Home), Home \= ''
    ->  atomic_list_concat([Home, '/.unsandbox/accounts.csv'], Path1)
    ;   Path1 = ''
    ),
    (   Path1 \= '', exists_file(Path1)
    ->  load_accounts_csv_file(Path1, Index, PK, SK)
    ;   exists_file('accounts.csv')
    ->  load_accounts_csv_file('accounts.csv', Index, PK, SK)
    ;   fail
    ).

load_accounts_csv_file(Path, Index, PK, SK) :-
    setup_call_cleanup(
        open(Path, read, Stream),
        load_accounts_csv_stream(Stream, 0, Index, PK, SK),
        close(Stream)
    ).

load_accounts_csv_stream(Stream, Count, Index, PK, SK) :-
    read_line_to_string(Stream, Line),
    Line \= end_of_file,
    !,
    % Skip blank lines and comments
    (   (Line = "" ; string_code(1, Line, 35))  % 35 = '#'
    ->  load_accounts_csv_stream(Stream, Count, Index, PK, SK)
    ;   Count =:= Index
    ->  split_string(Line, ",", " \t", [PKStr, SKStr|_]),
        atom_string(PK, PKStr),
        atom_string(SK, SKStr)
    ;   Next is Count + 1,
        load_accounts_csv_stream(Stream, Next, Index, PK, SK)
    ).

% Get API keys from environment (HMAC or legacy), respecting --account N
get_public_key(PublicKey) :-
    (   nb_getval(account_index, Idx), Idx >= 0
    ->  (   load_accounts_csv(Idx, PublicKey, _)
        ->  true
        ;   format(user_error, 'Error: Account index ~w not found in accounts.csv~n', [Idx]),
            halt(1)
        )
    ;   (   getenv('UNSANDBOX_PUBLIC_KEY', PublicKey),
            PublicKey \= ''
        ->  true
        ;   getenv('UNSANDBOX_API_KEY', PublicKey),
            PublicKey \= ''
        ->  true
        ;   % Try accounts.csv with UNSANDBOX_ACCOUNT or row 0
            (   getenv('UNSANDBOX_ACCOUNT', IdxStr),
                atom_number(IdxStr, DefaultIdx),
                integer(DefaultIdx),
                DefaultIdx >= 0
            ->  true
            ;   DefaultIdx = 0
            ),
            (   load_accounts_csv(DefaultIdx, PublicKey, _)
            ->  true
            ;   write(user_error, 'Error: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY environment variable not set\n'),
                halt(1)
            )
        )
    ).

get_secret_key(SecretKey) :-
    (   nb_getval(account_index, Idx), Idx >= 0
    ->  (   load_accounts_csv(Idx, _, SecretKey)
        ->  true
        ;   SecretKey = ''
        )
    ;   (   getenv('UNSANDBOX_SECRET_KEY', SecretKey),
            SecretKey \= ''
        ->  true
        ;   getenv('UNSANDBOX_API_KEY', SecretKey),
            SecretKey \= ''
        ->  true
        ;   % Try accounts.csv with UNSANDBOX_ACCOUNT or row 0
            (   getenv('UNSANDBOX_ACCOUNT', IdxStr),
                atom_number(IdxStr, DefaultIdx),
                integer(DefaultIdx),
                DefaultIdx >= 0
            ->  true
            ;   DefaultIdx = 0
            ),
            (   load_accounts_csv(DefaultIdx, _, SecretKey)
            ->  true
            ;   SecretKey = ''
            )
        )
    ).

% Get API key (legacy compatibility)
get_api_key(ApiKey) :-
    get_public_key(ApiKey).

% API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash.
% main/1 exports it as UN_API, which every request command references.
api_base(Base) :-
    (   getenv('UNSANDBOX_API_URL', Url), Url \== ''
    ->  true
    ;   Url = 'https://api.unsandbox.com'
    ),
    strip_trailing_slashes(Url, Base).

strip_trailing_slashes(Url, Base) :-
    (   atom_concat(Prefix, '/', Url)
    ->  strip_trailing_slashes(Prefix, Base)
    ;   Base = Url
    ).

% accounts.csv the credentials came from ('' for flags / env vars).
% Mirrors get_public_key/get_secret_key and load_accounts_csv tiers.
credentials_csv_path(Path) :-
    (   nb_getval(account_index, Idx), Idx >= 0
    ->  accounts_csv_file(Path)
    ;   getenv('UNSANDBOX_PUBLIC_KEY', PK), PK \= ''
    ->  Path = ''
    ;   getenv('UNSANDBOX_API_KEY', K), K \= ''
    ->  Path = ''
    ;   accounts_csv_file(Path)
    ).

accounts_csv_file(Path) :-
    (   getenv('HOME', Home), Home \= ''
    ->  atomic_list_concat([Home, '/.unsandbox/accounts.csv'], Path1)
    ;   Path1 = ''
    ),
    (   Path1 \= '', exists_file(Path1)
    ->  Path = Path1
    ;   exists_file('accounts.csv')
    ->  Path = 'accounts.csv'
    ;   Path = ''
    ).

% un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
% Credentials reach the static bash flow through the environment, never argv.
rotate_key(Args) :-
    get_public_key(PublicKey),
    get_secret_key(SecretKey),
    (   append(_, ['--otp', Otp|_], Args) -> true ; Otp = '' ),
    credentials_csv_path(CsvPath),
    setenv('UN_PK', PublicKey),
    setenv('UN_SK', SecretKey),
    setenv('UN_CSV', CsvPath),
    setenv('UN_OTP', Otp),
    rotate_script(Script),
    process_create(path(bash), ['-c', Script],
                   [stdin(std), stdout(std), stderr(std), process(Pid)]),
    process_wait(Pid, Status),
    (   Status = exit(Code) -> halt(Code) ; halt(1) ).

% bash prelude defining hmac KEY MSG -> hex HMAC-SHA256 (RFC 2104), built from
% plain SHA-256 over stdin with bash builtins: our secret never reaches an argv
% (openssl -hmac would put it there) and never touches a file.
% It also wraps curl: every -H header (Authorization, X-Timestamp, X-Signature,
% ...) and the --un-sudo OTP CHALLENGE pair (sent as X-Sudo-OTP /
% X-Sudo-Challenge) is moved off curl's argv into a curl config read from a
% pipe via un_hcfg (-K -, CR/LF/control chars stripped, \ and " escaped).
% Request bodies (--un-body VALUE, or -d/--data/--data-binary VALUE not
% starting with @) go to a private umask 077 temp file sent as
% --data-binary @FILE and removed right after curl, so vault .env content and
% user code never reach curl's argv either; and
% every call gets --connect-timeout 30 --max-time 120. On HTTP 402 / credit-403 / 429 our API message, the top-up link
% (buy_credit_url / fund.card_url / topup_url) and Retry-After / retry_after_s /
% retry_after
% go to stderr and the script exits 1 (USR1 to the script shell, so
% $(curl ...) and pipelines fail too). Never -L: no redirect replays.
hmac_prelude(Prelude) :-
    atomic_list_concat([
    'if command -v sha256sum >/dev/null 2>&1; then S=sha256sum; else S="shasum -a 256"; fi',
    'hmac() { local k=$1 i c ip= op= ih= x= kh= kb=()',
    '  if ((${#k}>64)); then kh=$(printf %s "$k" | $S | cut -c1-64); for ((i=0;i<32;i++)); do kb[i]=$((16#${kh:2*i:2})); done',
    '  else for ((i=0;i<${#k};i++)); do printf -v c %d "\'${k:i:1}"; kb[i]=$c; done; fi',
    '  for ((i=0;i<64;i++)); do c=${kb[i]:-0}',
    '    printf -v ip \'%s\\\\x%02x\' "$ip" $((c^54)); printf -v op \'%s\\\\x%02x\' "$op" $((c^92)); done',
    '  ih=$( { printf "$ip"; printf %s "$2"; } | $S | cut -c1-64)',
    '  for ((i=0;i<64;i+=2)); do x="$x\\\\x${ih:i:2}"; done',
    '  { printf "$op"; printf "$x"; } | $S | cut -c1-64; }',
    'trap \'exit 1\' USR1',
    'un_is_limit() { [ "$1" = 402 ] || [ "$1" = 429 ] || { [ "$1" = 403 ] && jq -e \'(.error as $e | ["credit_required","out_of_credit","payment_required","insufficient_credit"] | index([$e])) or ((.buy_credit_url // (.fund | objects | .card_url) // .topup_url // "") | tostring | length > 0)\' "$2" >/dev/null 2>&1; }; }',
    'un_limit_msg() { local msg url ra; msg=$(jq -r \'.message // .error // empty\' "$2" 2>/dev/null);',
    '  url=$(jq -r \'.buy_credit_url // (.fund | objects | .card_url) // .topup_url // empty\' "$2" 2>/dev/null);',
    '  ra=$(awk \'{sub(/\\r$/,"")} tolower($1)=="retry-after:"{v=$2} END{print v}\' "$3");',
    '  case $ra in \'\'|*[!0-9]*) ra=$(jq -r \'.retry_after_s // .retry_after | numbers | ceil\' "$2" 2>/dev/null);; esac; echo "Error: ${msg:-HTTP $1}" >&2;',
    '  [ -n "$url" ] && echo "Top up credit: $url" >&2; [ "$1" = 429 ] && [ -n "$ra" ] && echo "Retry after ${ra}s" >&2; return 0; }',
    'un_hcfg() { local v; for v in "$@"; do v=${v//[[:cntrl:]]/}; v=${v//\\\\/\\\\\\\\}; v=${v//\\"/\\\\\\"}; printf \'header = "%s"\\n\' "$v"; done; }',
    'curl() { local h b f a p= w= rc st t; local -a av=() hv=() dv=()',
    '  while [ $# -gt 0 ]; do case $1 in',
    '    -H|--header) hv+=("${2-}"); shift; [ $# -gt 0 ] && shift ;;',
    '    --un-auth) hv+=("Authorization: Bearer ${UN_PK-}" "X-Timestamp: ${UNSB_TS:-${TIMESTAMP:-${TS-}}}" "X-Signature: ${UNSB_SIG:-${SIGNATURE:-${SIG-}}}"); shift ;;',
    '    --un-sudo) hv+=("X-Sudo-OTP: ${2-}" "X-Sudo-Challenge: ${3-}"); shift; [ $# -gt 0 ] && shift; [ $# -gt 0 ] && shift ;;',
    '    -d|--data|--data-binary|--un-body) if [ $# -gt 1 ] && { [ "$1" = --un-body ] || [ "${2#@}" = "$2" ]; }; then',
    '        t=$(umask 077; mktemp) || { rm -f "${dv[@]}"; return 1; }; dv+=("$t")',
    '        printf %s "$2" > "$t" || { rm -f "${dv[@]}"; return 1; }; av+=(--data-binary "@$t"); shift 2',
    '      else av+=("$1"); shift; [ $# -gt 0 ] && { av+=("$1"); shift; }; fi ;;',
    '    -w|--write-out) w=1; av+=("$1"); shift; [ $# -gt 0 ] && { av+=("$1"); shift; } ;;',
    '    --write-out=*) w=1; av+=("$1"); shift ;;',
    '    -X|-o|-D) av+=("$1"); shift; [ $# -gt 0 ] && { av+=("$1"); shift; } ;;',
    '    *) av+=("$1"); shift ;;',
    '  esac; done',
    '  h=$(mktemp) || { rm -f "${dv[@]}"; return 1; }; b=$(mktemp) || { rm -f "$h" "${dv[@]}"; return 1; }',
    '  command curl --connect-timeout 30 --max-time "${UN_CURL_TIMEOUT:-120}" -K - -D "$h" "${av[@]}" >"$b" < <(un_hcfg "${hv[@]}"); rc=$?; rm -f "${dv[@]}";',
    '  st=$(awk \'{sub(/\\r$/,"")} /^HTTP\\//{c=$2} END{print c}\' "$h"); f=$b; for a in "${av[@]}"; do [ "$p" = -o ] && f=$a; p=$a; done;',
    '  if un_is_limit "$st" "$f"; then un_limit_msg "$st" "$f" "$h"; rm -f "$h" "$b"; kill -USR1 $$; return 22; fi;',
    '  if [ -z "$w" ] && { [ "$rc" -ne 0 ] || case $st in 2[0-9][0-9]) false ;; *) true ;; esac; }; then',
    '    if [ "$st" = 401 ] && grep -qi timestamp "$f" 2>/dev/null; then',
    '      printf "\\033[31mError: Request timestamp expired (must be within 5 minutes of server time)\\033[0m\\n\\033[33mYour computer\'s clock may have drifted.\\033[0m\\nCheck your system time and sync with NTP if needed:\\n  Linux:   sudo ntpdate -s time.nist.gov\\n  macOS:   sudo sntp -sS time.apple.com\\n  Windows: w32tm /resync\\n" >&2',
    '    else echo "Error: HTTP ${st:-0}" >&2; [ -s "$f" ] && { cat "$f" >&2; echo >&2; }; fi',
    '    rm -f "$h" "$b"; kill -USR1 $$; return 22; fi;',
    '  cat "$b"; rm -f "$h" "$b"; return $rc; }',
    'un_exec_resolve() { local r=$1 j st ts sig d=1 n=0',
    '  j=$(printf %s "$r" | jq -r \'if (.job_id | type) == "string" and (((has("stdout") or ((.result | type) == "object" and (.result | has("stdout")))) | not) or .status == "pending" or .status == "running" or .status == "queued") then .job_id else empty end\' 2>/dev/null)',
    '  if [ -z "$j" ]; then printf %s "$r"; return 0; fi',
    '  case $j in *[!A-Za-z0-9_-]*) echo "Error: invalid job_id in execute response" >&2; return 1 ;; esac',
    '  [ ${#j} -le 256 ] || { echo "Error: invalid job_id in execute response" >&2; return 1; }',
    '  while [ $n -lt 120 ]; do sleep $d; n=$((n + 1)); d=$((d * 2)); [ $d -gt 5 ] && d=5',
    '    ts=$(date +%s); sig=$(hmac "$UN_SK" "$ts:GET:/jobs/$j:")',
    '    r=$(UNSB_TS="$ts" UNSB_SIG="$sig" curl -s -X GET "$UN_API/jobs/$j" --un-auth) || { echo "Error: GET /jobs/$j failed" >&2; return 1; }',
    '    st=$(printf %s "$r" | jq -r \'.status // empty\' 2>/dev/null)',
    '    case $st in completed|failed|timeout|cancelled) printf %s "$r"; return 0 ;; esac',
    '  done',
    '  echo "Error: job $j did not finish while polling" >&2; return 1; }'
    ], '\n', Prelude).

% POSIX single-quote any atomic value as one shell word: wrap it in '...'
% and turn each ' into '\'' so no value can end our quoting.
sh_quote(Value, Quoted) :-
    format(atom(Atom), '~w', [Value]),
    atomic_list_concat(Parts, '\'', Atom),
    atomic_list_concat(Parts, '\'\\\'\'', Inner),
    atomic_list_concat(['\'', Inner, '\''], Quoted).

% Export Name=Value pairs for our next bash script. Request scripts reference
% dynamic values only as "$UN_*" variables, never as interpolated text.
un_env([]).
un_env(['UN_ID'=Value|Rest]) :- !,
    set_path_id(Value),
    un_env(Rest).
un_env([Name=Value|Rest]) :-
    setenv(Name, Value),
    un_env(Rest).

% Resource IDs land in /jobs/, /sessions/, /services/, /snapshots/ and
% /images/ URL paths. Reject anything that could change our path: empty,
% longer than 256 characters, containing "..", or holding a character
% outside [A-Za-z0-9._-].
validate_path_id(Id) :-
    format(atom(A), '~w', [Id]),
    atom_length(A, Len),
    (   Len =:= 0
    ->  path_id_error(A, 'must not be empty')
    ;   Len > 256
    ->  path_id_error(A, 'longer than 256 characters')
    ;   sub_atom(A, _, _, _, '..')
    ->  path_id_error(A, 'must not contain ".."')
    ;   atom_chars(A, Chars),
        \+ forall(member(C, Chars), path_id_char(C))
    ->  path_id_error(A, 'contains a character outside [A-Za-z0-9._-]')
    ;   true
    ).

path_id_char(C) :-
    char_code(C, X),
    (   X >= 0'a, X =< 0'z
    ;   X >= 0'A, X =< 0'Z
    ;   X >= 0'0, X =< 0'9
    ;   memberchk(C, ['.', '_', '-'])
    ), !.

path_id_error(Id, Why) :-
    format(user_error, '\x1b[31mError: invalid resource ID "~w": ~w\x1b[0m~n', [Id, Why]),
    halt(1).

% Validate a resource ID, then export it as UN_ID for our request script.
set_path_id(Id) :-
    validate_path_id(Id),
    setenv('UN_ID', Id).

% Run a request command under bash with our hmac helper. Our secret reaches
% it only through the UN_SK environment variable, never a command line; our
% public key goes the same way as UN_PK.
signed_shell(SecretKey, Cmd) :-
    signed_shell(SecretKey, Cmd, 0).

signed_shell(SecretKey, Cmd, Status) :-
    get_public_key(PublicKey),
    setenv('UN_PK', PublicKey),
    setenv('UN_SK', SecretKey),
    hmac_prelude(Prelude),
    atomic_list_concat([Prelude, Cmd], '\n', Script),
    process_create(path(bash), ['-c', Script],
                   [stdin(std), stdout(std), stderr(std), process(Pid)]),
    process_wait(Pid, exit(Status)).

rotate_script(Script) :-
    hmac_prelude(Prelude),
    atomic_list_concat([
    'A=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ "${A%/}" != "$A" ]; do A=${A%/}; done',
    '[ -n "${HOME:-}" ] || { echo "Error: HOME is not set; cannot locate ~/.unsandbox" >&2; exit 1; }',
    'P=/keys/self/rotate-secret; D="$HOME/.unsandbox"',
    'CF="$D/rotate-$(printf %s "$UN_PK" | $S | cut -c1-16).challenge"',
    'RB=$(mktemp) || exit 1; RH=$(mktemp) || { rm -f "$RB"; exit 1; }; trap \'rm -f "$RB" "$RH"\' EXIT',
    'post() { local ts sig u; ts=$(date +%s); sig=$(hmac "$UN_SK" "$ts:POST:$P:{}")',
    '  u=$A$P; u=${u//[[:cntrl:]]/}; u=${u//\\\\/\\\\\\\\}; u=${u//\\"/\\\\\\"}',
    '  { printf \'url = "%s"\\nrequest = "POST"\\n\' "$u"',
    '    un_hcfg "Content-Type: application/json" "Authorization: Bearer $UN_PK" "X-Timestamp: $ts" "X-Signature: $sig"',
    '    if [ -n "$1" ]; then un_hcfg "X-Sudo-OTP: $1" "X-Sudo-Challenge: $2"; fi',
    '    printf \'data = "{}"\\n\'; } | command curl -s --connect-timeout 30 --max-time 120 -D "$RH" -K - -o "$RB" -w \'%{http_code}\'; }',
    'if [ -n "${UN_OTP:-}" ]; then',
    '  { [ ! -L "$CF" ] && [ -f "$CF" ] && CH=$(cat -- "$CF" 2>/dev/null) && [ -n "$CH" ]; } || { echo "Error: no rotation in progress; run: un key --rotate" >&2; exit 2; }',
    '  CODE=$(post "$UN_OTP" "$CH"); case $CODE in 2??|404|410) rm -f "$CF";; esac',
    'else',
    '  CODE=$(post)',
    '  if [ "$CODE" = 428 ]; then CH=$(jq -r \'.challenge_id // empty\' "$RB")',
    '    if [ -t 0 ]; then echo "One-time code emailed to the key owner." >&2; printf \'Code: \' >&2; read -r OTP',
    '      [ -n "$OTP" ] || { echo "Error: cancelled" >&2; exit 1; }; CODE=$(post "$OTP" "$CH")',
    '    else T=; { mkdir -p "$D" && chmod 700 "$D" && [ ! -L "$CF" ] && T=$(mktemp "$D/.challenge.XXXXXX") && chmod 600 "$T" && printf %s "$CH" > "$T" && mv -f "$T" "$CF"; } || { [ -n "$T" ] && rm -f "$T"; echo "Error: could not save rotation challenge to $CF" >&2; exit 1; }',
    '      echo "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"; exit 0; fi; fi',
    'fi',
    'if [ "$CODE" != 200 ]; then',
    '  if un_is_limit "$CODE" "$RB"; then un_limit_msg "$CODE" "$RB" "$RH"; exit 4; fi',
    '  if [ "$CODE" = 403 ] && [ "$(jq -r \'.error // empty\' "$RB" 2>/dev/null)" = email_required ]; then',
    '    echo "Error: this key has no email; add one or use POST /keys/recover" >&2; exit 3; fi',
    '  [ "$CODE" = 401 ] && { echo "Error: authentication failed" >&2; exit 3; }',
    '  M=$(jq -r \'.message // .error // empty\' "$RB" 2>/dev/null); echo "Error: ${M:-HTTP $CODE}" >&2; exit 4; fi',
    'NS=$(jq -r \'.secret // empty\' "$RB"); [ -n "$NS" ] || { echo "Error: API returned no secret" >&2; exit 4; }',
    'if [ -n "${UN_CSV:-}" ] && [ -f "$UN_CSV" ] && T=$(mktemp "$(dirname "$UN_CSV")/.accounts.csv.XXXXXX"); then',
    '  chmod 600 "$T"; NS="$NS" awk -F, -v OFS=, -v pk="$UN_PK" \'BEGIN{d=0} { t=$1; gsub(/^[ \\t]+|[ \\t\\r]+$/,"",t)',
    '    if (!d && $0 !~ /^[ \\t]*(#|$)/ && NF>=2 && t==pk) { $2=ENVIRON["NS"]; d=1 } print } END{exit d?0:1}\' "$UN_CSV" > "$T" \\',
    '    && mv -f "$T" "$UN_CSV" && { echo "Secret rotated. Updated $UN_CSV (public key $UN_PK)."; exit 0; }; rm -f "$T"; fi',
    'echo "New secret (shown once, store it now): $NS"',
    'echo "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."'
    ], '\n', Body),
    atomic_list_concat([Prelude, Body], '\n', Script).

% Execute command using curl
execute_file(Filename) :-
    % Check file exists
    (   exists_file(Filename)
    ->  true
    ;   format(user_error, 'Error: File not found: ~w~n', [Filename]),
        halt(1)
    ),

    % Detect language
    detect_language(Filename, Language),
    (   Language \= 'unknown'
    ->  true
    ;   format(user_error, 'Error: Unknown language for file: ~w~n', [Filename]),
        halt(1)
    ),

    execute_source(Language, Filename).

% Inline code: un.pro -s LANG 'CODE' (CLI_SPEC.md -s/--shell). Our code goes
% through a temp file so the shared execute flow reads it with jq -Rs. The
% file is owner-only (0600) before any code is written to it, and
% setup_call_cleanup removes it on success, failure, error or exception.
execute_inline(Language, Code) :-
    setup_call_cleanup(
        inline_tmp_file(TmpFile, Stream),
        (   write(Stream, Code),
            close(Stream),
            execute_source(Language, TmpFile)
        ),
        (   catch(close(Stream), _, true),
            catch(delete_file(TmpFile), _, true)
        )).

inline_tmp_file(TmpFile, Stream) :-
    tmp_file_stream(text, TmpFile, Stream),
    catch(chmod(TmpFile, 0o600), Error,
          (   catch(close(Stream), _, true),
              catch(delete_file(TmpFile), _, true),
              throw(Error)
          )).

% Execute a source file. HTTP 202 {job_id} is polled through GET /jobs/ID
% (un_exec_resolve). With -a / -o DIR (UN_ARTIFACTS=1, UN_OUT_DIR) each
% returned artifact is saved under a strictly validated basename, never
% through a symlink, via an owner-only temp file renamed into place (0700).
% Our exit status is our remote exit_code when non-zero, else 1 if any
% artifact could not be saved, else 0.
execute_source(Language, Filename) :-
    (   getenv('UN_ASYNC', '1')
    ->  execute_async_source(Language, Filename)
    ;   execute_sync_source(Language, Filename)
    ).

% Async execution: POST /execute/async, prints JSON response (with job_id)
execute_async(Language, Code) :-
    setup_call_cleanup(
        inline_tmp_file(TmpFile, Stream),
        (   write(Stream, Code),
            close(Stream),
            execute_async_source(Language, TmpFile)
        ),
        (   catch(close(Stream), _, true),
            catch(delete_file(TmpFile), _, true)
        )).

execute_async_source(Language, Filename) :-
    get_secret_key(SecretKey),
    un_env(['UN_LANG'=Language, 'UN_FILE'=Filename]),
    (   nb_current(exec_input_files, ExecFiles) -> true ; ExecFiles = [] ),
    build_file_args(ExecFiles, FileArgs),
    format(atom(FilesLine), 'INPUT_FILES=""; ~w', [FileArgs]),
    atomic_list_concat([
    FilesLine,
    'BODY=$(jq -Rs --arg f "[$INPUT_FILES]" \'{language: env.UN_LANG, code: ., ttl: 300} + (if env.UN_OS != "" then {os: env.UN_OS} else {} end) + (if (env.UN_NETWORK // "") != "" then {network_mode: env.UN_NETWORK} else {} end) + (if $f != "[]" then {input_files: ($f | fromjson)} else {} end)\' < "$UN_FILE") || exit 1',
    'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/execute/async:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE")',
    'curl -s -X POST "$UN_API/execute/async" -H "Content-Type: application/json" --un-auth --un-body "$BODY"'
    ], '\n', Cmd),
    signed_shell(SecretKey, Cmd, Status),
    (   Status =:= 0
    ->  true
    ;   halt(Status)
    ).

% Get job status/result by ID: GET /jobs/ID
job_get(JobId) :-
    set_path_id(JobId),
    get_secret_key(SecretKey),
    Cmd = 'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/jobs/$UN_ID:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/jobs/$UN_ID" --un-auth',
    signed_shell(SecretKey, Cmd, Status),
    (   Status =:= 0
    ->  true
    ;   halt(Status)
    ).

% Cancel a running/pending job by ID: DELETE /jobs/ID
job_cancel(JobId) :-
    set_path_id(JobId),
    get_secret_key(SecretKey),
    Cmd = 'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:DELETE:/jobs/$UN_ID:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X DELETE "$UN_API/jobs/$UN_ID" --un-auth',
    signed_shell(SecretKey, Cmd, Status),
    (   Status =:= 0
    ->  true
    ;   halt(Status)
    ).

execute_sync_source(Language, Filename) :-
    % Get API keys
    get_secret_key(SecretKey),
    un_env(['UN_LANG'=Language, 'UN_FILE'=Filename]),
    (   nb_current(exec_input_files, ExecFiles) -> true ; ExecFiles = [] ),
    build_file_args(ExecFiles, FileArgs),
    format(atom(FilesLine), 'INPUT_FILES=""; ~w', [FileArgs]),
    atomic_list_concat([
    'RF=$(mktemp) || exit 1; trap \'rm -f "$RF"\' EXIT',
    FilesLine,
    'BODY=$(jq -Rs --arg f "[$INPUT_FILES]" \'{language: env.UN_LANG, code: .} + (if env.UN_OS != "" then {os: env.UN_OS} else {} end) + (if (env.UN_NETWORK // "") != "" then {network_mode: env.UN_NETWORK} else {} end) + (if env.UN_ARTIFACTS == "1" then {return_artifact: true} else {} end) + (if $f != "[]" then {input_files: ($f | fromjson)} else {} end)\' < "$UN_FILE") || exit 1',
    'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/execute:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE")',
    'curl -s -X POST "$UN_API/execute" -H "Content-Type: application/json" --un-auth --un-body "$BODY" -o "$RF"',
    'RESP=$(cat "$RF")',
    'if echo "$RESP" | grep -qi "timestamp" && echo "$RESP" | grep -Eqi "(401|expired|invalid)"; then echo -e "\\x1b[31mError: Request timestamp expired (must be within 5 minutes of server time)\\x1b[0m" >&2; echo -e "\\x1b[33mYour computer\'s clock may have drifted.\\x1b[0m" >&2; echo "Check your system time and sync with NTP if needed:" >&2; echo "  Linux:   sudo ntpdate -s time.nist.gov" >&2; echo "  macOS:   sudo sntp -sS time.apple.com" >&2; echo "  Windows: w32tm /resync\\x1b[0m" >&2; rm -f "$RF"; exit 1; fi',
    'RESP=$(un_exec_resolve "$RESP") || exit 1; printf %s "$RESP" > "$RF" || exit 1',
    'jq -r ".stdout // .result.stdout // empty" "$RF" | sed "s/^/\\x1b[34m/" | sed "s/$/\\x1b[0m/"; jq -r ".stderr // .result.stderr // empty" "$RF" | sed "s/^/\\x1b[31m/" | sed "s/$/\\x1b[0m/" >&2',
    'EC=$(jq -r \'(.exit_code // .result.exit_code) as $c | if ($c | type) == "number" then $c elif .error then 1 elif (.status == "failed" or .status == "timeout" or .status == "cancelled") then 1 else 0 end\' "$RF" 2>/dev/null); case $EC in \'\'|*[!0-9]*) EC=1 ;; esac',
    'AF=0; OD=${UN_OUT_DIR:-.}',
    'if [ "${UN_ARTIFACTS:-0}" = 1 ]; then',
    '  N=$(jq -r \'(.artifacts // .result.artifacts // []) | length\' "$RF" 2>/dev/null); case $N in \'\'|*[!0-9]*) N=0 ;; esac',
    '  if [ "$N" -gt 0 ]; then',
    '    if [ ! -e "$OD" ] && ! mkdir -p -- "$OD"; then echo "Error: cannot create artifact directory: $OD" >&2; AF=1; N=0',
    '    elif [ ! -d "$OD" ]; then echo "Error: artifact output path is not a directory: $OD" >&2; AF=1; N=0; fi',
    '  fi',
    '  I=0',
    '  while [ "$I" -lt "$N" ]; do',
    '    AN=$(jq -r --argjson i "$I" \'(.artifacts // .result.artifacts)[$i].filename | if type == "string" and (explode | all(. >= 32 and . != 127)) and (contains("/") | not) and (contains("\\\\") | not) then . else "" end\' "$RF" 2>/dev/null)',
    '    AB=$(jq -r --argjson i "$I" \'(.artifacts // .result.artifacts)[$i] | .content_base64 // .content // empty\' "$RF" 2>/dev/null)',
    '    I=$((I + 1))',
    '    AL=$(printf %s "$AN" | LC_ALL=C wc -c | tr -d \' \')',
    '    case $AN in \'\'|.|..|-*) AL=256 ;; esac',
    '    if [ "$AL" -gt 255 ]; then echo "Warning: skipping artifact $I with unsafe filename" >&2; AF=$((AF + 1)); continue; fi',
    '    if [ -z "$AB" ]; then echo "Warning: skipping artifact $AN with no content" >&2; AF=$((AF + 1)); continue; fi',
    '    AT="$OD/$AN"',
    '    if [ -L "$AT" ] || { [ -e "$AT" ] && [ ! -f "$AT" ]; }; then echo "Error: refusing to write artifact through symlink or non-file: $AT" >&2; AF=$((AF + 1)); continue; fi',
    '    AX=$(umask 077; mktemp "$OD/.un-artifact.XXXXXX") || { AF=$((AF + 1)); continue; }',
    '    if printf %s "$AB" | base64 -d > "$AX" 2>/dev/null && chmod 700 -- "$AX" && mv -f -- "$AX" "$AT"; then echo "Saved: $AT" >&2',
    '    else rm -f -- "$AX"; echo "Error: could not write artifact: $AT" >&2; AF=$((AF + 1)); fi',
    '  done',
    'fi',
    'rm -f "$RF"',
    'if [ "$EC" != 0 ]; then exit $((EC > 255 ? 255 : EC)); fi',
    'if [ "$AF" -gt 0 ]; then exit 1; fi',
    'exit 0'
    ], '\n', Cmd),
    signed_shell(SecretKey, Cmd, Status),
    (   Status =:= 0
    ->  true
    ;   halt(Status)
    ).

% Execute flags (anywhere before/after our source file): -a / --artifacts,
% -o DIR / --output DIR / --output=DIR (implies -a). Our -s LANG CODE pair
% is passed through untouched so inline code is never read as a flag.
parse_exec_flags([], []).
parse_exec_flags([F, L, C|T], [F, L, C|R]) :-
    memberchk(F, ['-s', '--shell']), !,
    parse_exec_flags(T, R).
parse_exec_flags([F|T], R) :-
    memberchk(F, ['-a', '--artifacts']), !,
    setenv('UN_ARTIFACTS', '1'),
    parse_exec_flags(T, R).
parse_exec_flags(['--async'|T], R) :- !,
    setenv('UN_ASYNC', '1'),
    parse_exec_flags(T, R).
parse_exec_flags([F], _) :-
    memberchk(F, ['-o', '--output']), !,
    write(user_error, 'Error: -o/--output requires a directory\n'),
    halt(1).
parse_exec_flags([F, D|T], R) :-
    memberchk(F, ['-o', '--output']), !,
    set_out_dir(D),
    parse_exec_flags(T, R).
parse_exec_flags([F|T], R) :-
    atom(F), atom_concat('--output=', D, F), !,
    set_out_dir(D),
    parse_exec_flags(T, R).
parse_exec_flags([Flag], _) :-
    memberchk(Flag, ['-f', '--file']), !,
    write(user_error, 'Error: -f/--file requires a path\n'),
    halt(1).
parse_exec_flags([Flag, FilePath|T], R) :-
    memberchk(Flag, ['-f', '--file']), !,
    add_exec_input_file(FilePath, basename),
    parse_exec_flags(T, R).
parse_exec_flags([Arg|T], R) :-
    atom(Arg), atom_concat('--file=', FVal, Arg), !,
    add_exec_input_file(FVal, basename),
    parse_exec_flags(T, R).
parse_exec_flags([Flag], _) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    write(user_error, 'Error: -F/--file-path requires a path\n'),
    halt(1).
parse_exec_flags([Flag, FilePath|T], R) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    add_exec_input_file(FilePath, preserve),
    parse_exec_flags(T, R).
parse_exec_flags([Arg|T], R) :-
    atom(Arg), atom_concat('--file-path=', FVal, Arg), !,
    add_exec_input_file(FVal, preserve),
    parse_exec_flags(T, R).
parse_exec_flags([A|T], [A|R]) :-
    parse_exec_flags(T, R).

add_exec_input_file(FilePath, Mode) :-
    (   FilePath == ''
    ->  write(user_error, 'Error: input file flag requires a path\n'),
        halt(1)
    ;   exists_file(FilePath)
    ->  (   nb_current(exec_input_files, Cur) -> true ; Cur = [] ),
        (   Mode == preserve -> Entry = path(FilePath) ; Entry = FilePath ),
        append(Cur, [Entry], Next),
        nb_setval(exec_input_files, Next)
    ;   format(user_error, 'Error: File not found: ~w~n', [FilePath]),
        halt(1)
    ).

set_out_dir(D) :-
    (   D == ''
    ->  write(user_error, 'Error: -o/--output requires a directory\n'),
        halt(1)
    ;   setenv('UN_OUT_DIR', D),
        setenv('UN_ARTIFACTS', '1')
    ).

% Session list
session_list :-
    get_secret_key(SecretKey),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/sessions:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -X GET "$UN_API/sessions" --un-auth); if echo "$RESP" | grep -qi "timestamp" && echo "$RESP" | grep -Eqi "(401|expired|invalid)"; then echo -e "\\x1b[31mError: Request timestamp expired (must be within 5 minutes of server time)\\x1b[0m" >&2; echo -e "\\x1b[33mYour computer\'s clock may have drifted.\\x1b[0m" >&2; echo "Check your system time and sync with NTP if needed:" >&2; echo "  Linux:   sudo ntpdate -s time.nist.gov" >&2; echo "  macOS:   sudo sntp -sS time.apple.com" >&2; echo "  Windows: w32tm /resync\\x1b[0m" >&2; exit 1; fi; echo "$RESP" | jq -r \'.sessions[] | "\\(.id) \\(.shell) \\(.status) \\(.created_at)"\' 2>/dev/null || echo "No active sessions"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Session kill
session_kill(SessionId) :-
    get_secret_key(SecretKey),
    set_path_id(SessionId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:DELETE:/sessions/$UN_ID:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X DELETE "$UN_API/sessions/$UN_ID" --un-auth >/dev/null && echo -e "\\x1b[32mSession terminated: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Session boost
session_boost(SessionId) :-
    session_boost(SessionId, 0).

session_boost(SessionId, Vcpu) :-
    get_secret_key(SecretKey),
    set_path_id(SessionId),
    (   Vcpu > 0
    ->  format(atom(Body), '{"vcpu":~w}', [Vcpu])
    ;   Body = '{}'
    ),
    setenv('UN_BODY', Body),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/sessions/$UN_ID/boost:$UN_BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/sessions/$UN_ID/boost" -H "Content-Type: application/json" --un-auth --un-body "$UN_BODY" >/dev/null && echo -e "\\x1b[32mSession boosted: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Session unboost
session_unboost(SessionId) :-
    get_secret_key(SecretKey),
    set_path_id(SessionId),
    format(atom(Cmd),
        'BODY=\'{}\'; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/sessions/$UN_ID/unboost:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/sessions/$UN_ID/unboost" -H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && echo -e "\\x1b[32mSession unboosted: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Session execute command
session_execute(SessionId, Command) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=SessionId, 'UN_EXEC_CMD'=Command]),
    atomic_list_concat([
    'BODY=$(jq -cn --arg c "$UN_EXEC_CMD" \'{language: "bash", code: $c}\') || exit 1',
    'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/sessions/$UN_ID/execute:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE")',
    'RESP=$(curl -s -X POST "$UN_API/sessions/$UN_ID/execute" -H "Content-Type: application/json" --un-auth --un-body "$BODY") || exit 1',
    'RESP=$(un_exec_resolve "$RESP") || exit 1',
    'printf \'%s\\n\' "$RESP" | jq -j ".stdout // .result.stdout // empty"',
    'printf \'%s\\n\' "$RESP" | jq -j ".stderr // .result.stderr // empty" >&2',
    'EC=$(printf \'%s\\n\' "$RESP" | jq -r ".exit_code // .result.exit_code // 0" 2>/dev/null)',
    'case "$EC" in ""|-|*[!0-9-]*) EC=1 ;; esac',
    'ST=$(printf \'%s\\n\' "$RESP" | jq -r ".status // .result.status // empty" 2>/dev/null)',
    'if [ "$EC" = 0 ]; then case "$ST" in failed|timeout|cancelled) EC=1 ;; esac; fi',
    'if [ "$EC" -ne 0 ] 2>/dev/null; then [ "$EC" -gt 0 ] && [ "$EC" -le 255 ] || EC=1; exit "$EC"; fi',
    'exit 0'
    ], '\n', Cmd),
    signed_shell(SecretKey, Cmd, Status),
    (   Status =:= 0
    ->  true
    ;   halt(Status)
    ).

% Session freeze
session_freeze(SessionId) :-
    get_secret_key(SecretKey),
    set_path_id(SessionId),
    atomic_list_concat([
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:POST:/sessions/$UN_ID/freeze:"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/sessions/$UN_ID/freeze" --un-auth) || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) echo -e "\\x1b[32mSession frozen: $UN_ID\\x1b[0m" ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

% Session unfreeze
session_unfreeze(SessionId) :-
    get_secret_key(SecretKey),
    set_path_id(SessionId),
    atomic_list_concat([
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:POST:/sessions/$UN_ID/unfreeze:"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/sessions/$UN_ID/unfreeze" --un-auth) || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) echo -e "\\x1b[32mSession unfreezing: $UN_ID\\x1b[0m" ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

% Session create with optional input files
session_create(Shell, InputFiles) :-
    get_secret_key(SecretKey),
    (   Shell \= ''
    ->  ShellVal = Shell
    ;   ShellVal = 'bash'
    ),
    setenv('UN_SHELL', ShellVal),
    % Build file arguments for bash script
    build_file_args(InputFiles, FileArgs),
    format(atom(Cmd),
        'echo -e "\\x1b[33mCreating session...\\x1b[0m"; INPUT_FILES=""; ~w BODY=$(jq -cn --arg f "[$INPUT_FILES]" \'{shell: env.UN_SHELL} + (if $f != "[]" then {input_files: ($f | fromjson)} else {} end) + (if env.UN_OS != "" then {os: env.UN_OS} else {} end) + (if (env.UN_NETWORK // "") != "" then {network_mode: env.UN_NETWORK} else {} end) + (if (env.UN_MULTIPLEXER // "") != "" then {multiplexer: env.UN_MULTIPLEXER} else {} end) + (if (env.UN_VCPU // "") != "" then {vcpu: (env.UN_VCPU | tonumber)} else {} end)\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/sessions:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/sessions" -H "Content-Type: application/json" --un-auth --un-body "$BODY" | jq .',
        [FileArgs]),
    signed_shell(SecretKey, Cmd, 0).

% Build bash commands to base64 encode files. Paths and basenames enter our
% script only as sh_quote/2 words; jq builds each JSON object.
build_file_args([], '').
build_file_args(Files, Args) :-
    Files \= [],
    maplist(build_single_file_arg, Files, ArgList),
    atomic_list_concat(ArgList, ' ', Args).

build_single_file_arg(path(FilePath), Arg) :- !,
    sh_quote(FilePath, QPath),
    format(atom(Arg), 'ONE=$(set -o pipefail; base64 -- ~w | tr -d \'\\r\\n\' | jq -Rsc --arg n ~w \'{filename: $n, content: .}\') || exit 1; INPUT_FILES="${INPUT_FILES:+$INPUT_FILES,}$ONE";', [QPath, QPath]).
build_single_file_arg(FilePath, Arg) :-
    file_base_name(FilePath, Basename),
    sh_quote(FilePath, QPath),
    sh_quote(Basename, QBase),
    format(atom(Arg), 'ONE=$(set -o pipefail; base64 -- ~w | tr -d \'\\r\\n\' | jq -Rsc --arg n ~w \'{filename: $n, content: .}\') || exit 1; INPUT_FILES="${INPUT_FILES:+$INPUT_FILES,}$ONE";', [QPath, QBase]).

% Service list
service_list :-
    get_secret_key(SecretKey),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/services:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -X GET "$UN_API/services" --un-auth); if echo "$RESP" | grep -qi "timestamp" && echo "$RESP" | grep -Eqi "(401|expired|invalid)"; then echo -e "\\x1b[31mError: Request timestamp expired (must be within 5 minutes of server time)\\x1b[0m" >&2; echo -e "\\x1b[33mYour computer\'s clock may have drifted.\\x1b[0m" >&2; echo "Check your system time and sync with NTP if needed:" >&2; echo "  Linux:   sudo ntpdate -s time.nist.gov" >&2; echo "  macOS:   sudo sntp -sS time.apple.com" >&2; echo "  Windows: w32tm /resync\\x1b[0m" >&2; exit 1; fi; echo "$RESP" | jq -r \'.services[] | "\\(.id) \\(.name) \\(.status)"\' 2>/dev/null || echo "No services"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service info
service_info(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/services/$UN_ID:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/services/$UN_ID" --un-auth | jq .',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service logs
service_logs(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/services/$UN_ID/logs:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/services/$UN_ID/logs?all=true" --un-auth | jq -r ".log // .logs // empty"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service tail (last 9000 lines, server default)
service_tail(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/services/$UN_ID/logs:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/services/$UN_ID/logs" --un-auth | jq -r ".log // .logs // empty"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service sleep
service_sleep(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/freeze:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/services/$UN_ID/freeze" --un-auth >/dev/null && echo -e "\\x1b[32mService frozen: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service wake
service_wake(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/unfreeze:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/services/$UN_ID/unfreeze" --un-auth >/dev/null && echo -e "\\x1b[32mService unfreezing: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service destroy
service_destroy(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:DELETE:/services/$UN_ID:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -w \'\\n%{http_code}\' -X DELETE "$UN_API/services/$UN_ID" --un-auth); HTTP_CODE=$(echo "$RESP" | tail -n1); BODY=$(echo "$RESP" | sed \'$d\'); if [ "$HTTP_CODE" = "428" ]; then CHALLENGE_ID=$(echo "$BODY" | jq -r \'.challenge_id // empty\'); echo -e "\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m" >&2; if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; re-run interactively" >&2; exit 1; fi; echo -n "Enter OTP: " >&2; read OTP; if [ -z "$OTP" ]; then echo -e "\\x1b[31mError: Operation cancelled\\x1b[0m" >&2; exit 1; fi; TS2=$(date +%s); MSG2="$TS2:DELETE:/services/$UN_ID:"; SIG2=$(hmac "$UN_SK" "$MSG2"); RESP2=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" curl -s -w \'\\n%{http_code}\' -X DELETE "$UN_API/services/$UN_ID" --un-auth --un-sudo "$OTP" "$CHALLENGE_ID"); HTTP2=$(echo "$RESP2" | tail -n1); if [ "$HTTP2" = "200" ] || [ "$HTTP2" = "204" ]; then echo -e "\\x1b[32mService destroyed: $UN_ID\\x1b[0m"; else echo "$RESP2" | sed \'$d\' | jq . 2>/dev/null || echo "$RESP2" | sed \'$d\'; exit 1; fi; elif [ "$HTTP_CODE" = "200" ] || [ "$HTTP_CODE" = "204" ]; then echo -e "\\x1b[32mService destroyed: $UN_ID\\x1b[0m"; else echo "$BODY" | jq . 2>/dev/null || echo "$BODY"; exit 1; fi',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service lock
service_lock(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    atomic_list_concat([
        'TIMESTAMP=$(date +%s); ',
        'BODY="{}"; ',
        'MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/lock:$BODY"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'curl -s -X POST "$UN_API/services/$UN_ID/lock" ',
        '-H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && ',
        'echo -e "\\x1b[32mService locked: $UN_ID\\x1b[0m"'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

% Service unlock
service_unlock(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    atomic_list_concat([
        'TIMESTAMP=$(date +%s); ',
        'BODY="{}"; ',
        'MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/unlock:$BODY"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/services/$UN_ID/unlock" ',
        '-H "Content-Type: application/json" --un-auth --un-body "$BODY"); ',
        'HTTP_CODE=$(echo "$RESP" | tail -n1); ',
        'RESP_BODY=$(echo "$RESP" | sed \'$d\'); ',
        'if [ "$HTTP_CODE" = "428" ]; then ',
        'CHALLENGE_ID=$(echo "$RESP_BODY" | jq -r \'.challenge_id // empty\'); ',
        'echo -e "\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m" >&2; ',
        'if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; re-run interactively" >&2; exit 1; fi; ',
        'echo -n "Enter OTP: " >&2; read OTP; ',
        'if [ -z "$OTP" ]; then echo -e "\\x1b[31mError: Operation cancelled\\x1b[0m" >&2; exit 1; fi; ',
        'TS2=$(date +%s); ',
        'MSG2="$TS2:POST:/services/$UN_ID/unlock:$BODY"; ',
        'SIG2=$(hmac "$UN_SK" "$MSG2"); ',
        'RESP2=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/services/$UN_ID/unlock" ',
        '-H "Content-Type: application/json" --un-auth --un-sudo "$OTP" "$CHALLENGE_ID" --un-body "$BODY"); ',
        'HTTP2=$(echo "$RESP2" | tail -n1); ',
        'case "$HTTP2" in ',
        '2[0-9][0-9]) echo -e "\\x1b[32mService unlocked: $UN_ID\\x1b[0m" ;; ',
        '*) echo "$RESP2" | sed \'$d\' | jq . 2>/dev/null || echo "$RESP2" | sed \'$d\'; exit 1 ;; ',
        'esac; ',
        'else ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) echo -e "\\x1b[32mService unlocked: $UN_ID\\x1b[0m" ;; ',
        '*) echo "$RESP_BODY" | jq . 2>/dev/null || echo "$RESP_BODY"; exit 1 ;; ',
        'esac; ',
        'fi'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

% Service resize
service_resize(ServiceId, Vcpu) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    Ram is Vcpu * 2,
    format(atom(Cmd),
        'BODY=\'{\"vcpu\":~w}\'; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:PATCH:/services/$UN_ID:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X PATCH "$UN_API/services/$UN_ID" -H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && echo -e "\\x1b[32mService resized to ~w vCPU, ~w GB RAM\\x1b[0m"',
        [Vcpu, Vcpu, Ram]),
    signed_shell(SecretKey, Cmd, 0).

% Service redeploy (re-run bootstrap in place, optional --bootstrap / --bootstrap-file / -f / --file)
service_redeploy(ServiceId) :-
    service_redeploy(ServiceId, '', '', []).

service_redeploy(ServiceId, Bootstrap, BootstrapFile) :-
    service_redeploy(ServiceId, Bootstrap, BootstrapFile, []).

service_redeploy(ServiceId, Bootstrap, BootstrapFile, InputFiles) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    (   BootstrapFile \= '', \+ exists_file(BootstrapFile)
    ->  format(user_error, 'Error: Bootstrap file not found: ~w~n', [BootstrapFile]),
        halt(1)
    ;   true
    ),
    build_file_args(InputFiles, FileArgs),
    un_env(['UN_BOOTSTRAP'=Bootstrap, 'UN_BOOTSTRAP_FILE'=BootstrapFile]),
    atomic_list_concat([
        'INPUT_FILES=""; ',
        FileArgs,
        ' BODY=$(jq -cn \'if env.UN_BOOTSTRAP != "" then {bootstrap: env.UN_BOOTSTRAP} else {} end\') || exit 1; ',
        'if [ -n "$UN_BOOTSTRAP_FILE" ]; then ',
        'BODY=$(printf %s "$BODY" | jq -c --rawfile bc "$UN_BOOTSTRAP_FILE" \'. + {bootstrap_content: $bc}\') || exit 1; ',
        'fi; ',
        'if [ -n "$INPUT_FILES" ]; then ',
        'BODY=$(printf %s "$BODY" | jq -c --argjson f "[$INPUT_FILES]" \'. + {input_files: $f}\') || exit 1; ',
        'fi; ',
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/redeploy:$BODY"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/services/$UN_ID/redeploy" ',
        '-H "Content-Type: application/json" --un-auth --un-body "$BODY") || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) echo -e "\\x1b[32mService redeployed: $UN_ID\\x1b[0m" ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

% Service set unfreeze on demand
service_set_unfreeze_on_demand(ServiceId, Enabled) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    (   Enabled = true
    ->  EnabledStr = 'true', Msg = 'enabled'
    ;   EnabledStr = 'false', Msg = 'disabled'
    ),
    format(atom(Cmd),
        'BODY=\'{\"unfreeze_on_demand\":~w}\'; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:PATCH:/services/$UN_ID:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X PATCH "$UN_API/services/$UN_ID" -H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && echo -e "\\x1b[32mUnfreeze-on-demand ~w for service: $UN_ID\\x1b[0m"',
        [EnabledStr, Msg]),
    signed_shell(SecretKey, Cmd, 0).

% Service set show freeze page
service_set_show_freeze_page(ServiceId, Enabled) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    (   Enabled = true
    ->  EnabledStr = 'true'
    ;   EnabledStr = 'false'
    ),
    format(atom(Cmd),
        'BODY=\'{\"show_freeze_page\":~w}\'; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:PATCH:/services/$UN_ID:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X PATCH "$UN_API/services/$UN_ID" -H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && echo -e "\\x1b[32mService show_freeze_page set to ~w: $UN_ID\\x1b[0m"',
        [EnabledStr, EnabledStr]),
    signed_shell(SecretKey, Cmd, 0).

% Service custom domains update (PUT /services/:id/domains)
service_domains_update(ServiceId, WireKey, DomainsRaw) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    setenv('UN_DOMAINS_KEY', WireKey),
    setenv('UN_DOMAINS', DomainsRaw),
    Cmd = 'BODY=$(jq -cn --arg k "$UN_DOMAINS_KEY" --arg d "$UN_DOMAINS" \'($d | split(",") | map(gsub("^[[:space:]]+|[[:space:]]+$"; "")) | map(select(length > 0))) as $arr | if ($k == "add" or $k == "remove") and ($arr | length) == 0 then error("empty") else {($k): $arr} end\' 2>/dev/null) || { echo -e "\\x1b[31mError: --domains must contain at least one domain\\x1b[0m" >&2; exit 1; }; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:PUT:/services/$UN_ID/domains:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X PUT "$UN_API/services/$UN_ID/domains" -H "Content-Type: application/json" --un-auth --un-body "$BODY"',
    signed_shell(SecretKey, Cmd, 0).

% Service fork (POST /services/:id/fork)
validate_fork_ports_prolog(PortsAtom) :-
    atom_string(PortsAtom, PortsStr),
    split_string(PortsStr, ",", "", RawParts),
    RawParts \= [],
    forall(member(P, RawParts), (
        split_string(P, "", " \t\r\n", [Trimmed]),
        Trimmed \= "",
        string_codes(Trimmed, Codes),
        Codes \= [],
        length(Codes, Len), Len =< 5,
        forall(member(C, Codes), (C >= 0'0, C =< 0'9)),
        number_string(N, Trimmed),
        integer(N), N >= 1, N =< 65535
    )).

service_fork(ServiceId) :-
    service_fork(ServiceId, '', '', false, '', '', false, false).

service_fork(ServiceId, Name, Ports, Vcpu, Network, NoStart) :-
    (Ports = '' -> HasPorts = false ; HasPorts = true),
    service_fork(ServiceId, Name, Ports, HasPorts, Vcpu, Network, NoStart, false).

service_fork(ServiceId, Name, Ports, HasPorts, Vcpu, Network, NoStart, AsJson) :-
    (   (ServiceId = '' ; sub_atom(ServiceId, 0, 1, _, '-'))
    ->  write(user_error, '\x1b[31mError: --fork requires a service ID\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    set_path_id(ServiceId),
    (   HasPorts = true
    ->  (   validate_fork_ports_prolog(Ports)
        ->  true
        ;   format(user_error, '\x1b[31mError: invalid --ports \'~w\' (expected comma-separated integers 1-65535)\x1b[0m~n', [Ports]),
            halt(1)
        )
    ;   true
    ),
    (   Vcpu \= ''
    ->  (   atom_number(Vcpu, VNum), integer(VNum), VNum >= 1, VNum =< 8
        ->  true
        ;   format(user_error, '\x1b[31mError: invalid --vcpu \'~w\' (expected integer 1-8)\x1b[0m~n', [Vcpu]),
            halt(1)
        )
    ;   true
    ),
    (   Network \= ''
    ->  (   memberchk(Network, ['zerotrust', 'semitrusted'])
        ->  true
        ;   format(user_error, '\x1b[31mError: invalid --network \'~w\' (expected zerotrust or semitrusted)\x1b[0m~n', [Network]),
            halt(1)
        )
    ;   true
    ),
    (NoStart = true -> NoStartVal = '1' ; NoStartVal = '0'),
    (AsJson = true -> JsonVal = '1' ; JsonVal = '0'),
    (HasPorts = true -> HasPortsVal = '1' ; HasPortsVal = '0'),
    get_secret_key(SecretKey),
    un_env([
        'UN_FORK_NAME'=Name,
        'UN_FORK_PORTS'=Ports,
        'UN_FORK_HAS_PORTS'=HasPortsVal,
        'UN_FORK_VCPU'=Vcpu,
        'UN_FORK_NETWORK'=Network,
        'UN_FORK_NO_START'=NoStartVal,
        'UN_FORK_JSON'=JsonVal
    ]),
    atomic_list_concat([
        'NET_VAL="${UN_FORK_NETWORK:-${UN_NETWORK:-}}"; ',
        'if [ -n "$NET_VAL" ] && [ "$NET_VAL" != "zerotrust" ] && [ "$NET_VAL" != "semitrusted" ]; then ',
        'echo -e "\\x1b[31mError: invalid --network \'$NET_VAL\' (expected zerotrust or semitrusted)\\x1b[0m" >&2; exit 1; fi; ',
        'BODY=$(jq -cn --arg name "$UN_FORK_NAME" --arg ports "$UN_FORK_PORTS" --arg has_ports "$UN_FORK_HAS_PORTS" --arg vcpu "$UN_FORK_VCPU" --arg net "$NET_VAL" --arg no_start "$UN_FORK_NO_START" \'',
        '{} ',
        '+ (if $name != "" then {name: $name} else {} end) ',
        '+ (if $has_ports == "1" then {ports: ($ports | split(",") | map(gsub("^[[:space:]]+|[[:space:]]+$"; "")) | if length == 0 or any(. == "" or (test("^[0-9]{1,5}$") | not) or (tonumber < 1) or (tonumber > 65535)) then error("bad_ports") else map(tonumber) end)} else {} end) ',
        '+ (if $vcpu != "" then {vcpu: ($vcpu | tonumber)} else {} end) ',
        '+ (if $net != "" then {network_mode: $net} else {} end) ',
        '+ (if $no_start == "1" then {"start": false} else {} end)\' 2>/dev/null) || { echo -e "\\x1b[31mError: invalid --ports value (expected comma-separated integers 1-65535)\\x1b[0m" >&2; exit 1; }; ',
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/fork:$BODY"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/services/$UN_ID/fork" ',
        '-H "Content-Type: application/json" --un-auth --un-body "$BODY") || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) ',
        'if [ "$UN_FORK_JSON" = "1" ]; then printf "%s\\n" "$RESP_BODY"; ',
        'else ',
        'NEW_ID=$(printf "%s" "$RESP_BODY" | jq -r ".id // .service_id // empty" 2>/dev/null); ',
        'echo -e "\\x1b[32mService forked: $NEW_ID\\x1b[0m"; ',
        'for fld in "name:Name" "forked_from:Forked from" "url:URL" "status:Status"; do ',
        'k="${fld%%:*}"; lbl="${fld#*:}"; v=$(printf "%s" "$RESP_BODY" | jq -r --arg k "$k" ".[\\$k] // empty" 2>/dev/null); ',
        '[ -n "$v" ] && printf "%s: %s\\n" "$lbl" "$v"; ',
        'done; fi ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

% Service cron (GET/PUT/DELETE /services/:id/cron)
non_blank_prolog(Atom) :-
    atom_string(Atom, Str),
    split_string(Str, "", " \t\r\n", [Trimmed]),
    Trimmed \= "".

validate_max_unattended_prolog(RawAtom, NormAtom) :-
    atom_string(RawAtom, RawStr),
    split_string(RawStr, "", " \t\r\n", [Trimmed]),
    Trimmed \= "",
    string_codes(Trimmed, Codes),
    Codes \= [],
    length(Codes, Len), Len =< 3,
    forall(member(C, Codes), (C >= 0'0, C =< 0'9)),
    number_string(N, Trimmed),
    integer(N), N >= 1, N =< 100,
    number_string(N, NormStr),
    atom_string(NormAtom, NormStr).

service_cron_get(ServiceId, AsJson) :-
    (   (ServiceId = '' ; sub_atom(ServiceId, 0, 1, _, '-'))
    ->  write(user_error, '\x1b[31mError: --cron requires a service ID\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    set_path_id(ServiceId),
    (AsJson = true -> JsonVal = '1' ; JsonVal = '0'),
    get_secret_key(SecretKey),
    un_env(['UN_CRON_JSON'=JsonVal]),
    atomic_list_concat([
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:GET:/services/$UN_ID/cron:"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X GET "$UN_API/services/$UN_ID/cron" ',
        '--un-auth) || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) ',
        'if [ "$UN_CRON_JSON" = "1" ]; then printf "%s\\n" "$RESP_BODY"; ',
        'else printf "%s" "$RESP_BODY" | jq -r \'if (.entries // [] | length) == 0 then "No cron entries configured" else (.entries[] | "  \\(.schedule)  \\(.command)") end\' 2>/dev/null || printf "%s\\n" "$RESP_BODY"; fi ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

service_cron_set(ServiceId, Schedule, Command, MaxUnattended, AsJson) :-
    (   (ServiceId = '' ; sub_atom(ServiceId, 0, 1, _, '-'))
    ->  write(user_error, '\x1b[31mError: --cron-set requires <service_id> <schedule> <command>\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    (   non_blank_prolog(Schedule)
    ->  true
    ;   write(user_error, '\x1b[31mError: --cron-set schedule must not be empty\x1b[0m\n'),
        halt(1)
    ),
    (   non_blank_prolog(Command)
    ->  true
    ;   write(user_error, '\x1b[31mError: --cron-set command must not be empty\x1b[0m\n'),
        halt(1)
    ),
    (   MaxUnattended \= ''
    ->  (   validate_max_unattended_prolog(MaxUnattended, NormMu)
        ->  true
        ;   format(user_error, '\x1b[31mError: --max-unattended requires an integer 1-100, got: ~w\x1b[0m~n', [MaxUnattended]),
            halt(1)
        )
    ;   NormMu = ''
    ),
    set_path_id(ServiceId),
    (AsJson = true -> JsonVal = '1' ; JsonVal = '0'),
    get_secret_key(SecretKey),
    un_env([
        'UN_CRON_SCHED'=Schedule,
        'UN_CRON_CMD'=Command,
        'UN_MAX_UNATT'=NormMu,
        'UN_CRON_JSON'=JsonVal
    ]),
    atomic_list_concat([
        'BODY=$(jq -cn --arg s "$UN_CRON_SCHED" --arg c "$UN_CRON_CMD" --arg m "$UN_MAX_UNATT" ',
        '\'{"entries":[{"schedule":$s,"command":$c}]} + (if $m != "" then {"max_unattended":($m|tonumber)} else {} end)\'); ',
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:PUT:/services/$UN_ID/cron:$BODY"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X PUT "$UN_API/services/$UN_ID/cron" ',
        '-H "Content-Type: application/json" --un-auth --un-body "$BODY") || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) ',
        'if [ "$UN_CRON_JSON" = "1" ]; then printf "%s\\n" "$RESP_BODY"; ',
        'else echo -e "\\x1b[32mCron schedule updated: $UN_ID\\x1b[0m"; fi ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

service_cron_sync(ServiceId, MaxUnattended, AsJson) :-
    (   (ServiceId = '' ; sub_atom(ServiceId, 0, 1, _, '-'))
    ->  write(user_error, '\x1b[31mError: --cron-sync requires a service ID\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    (   MaxUnattended \= ''
    ->  (   validate_max_unattended_prolog(MaxUnattended, NormMu)
        ->  true
        ;   format(user_error, '\x1b[31mError: --max-unattended requires an integer 1-100, got: ~w\x1b[0m~n', [MaxUnattended]),
            halt(1)
        )
    ;   NormMu = ''
    ),
    set_path_id(ServiceId),
    (AsJson = true -> JsonVal = '1' ; JsonVal = '0'),
    get_secret_key(SecretKey),
    un_env([
        'UN_MAX_UNATT'=NormMu,
        'UN_CRON_JSON'=JsonVal
    ]),
    atomic_list_concat([
        'BODY=$(jq -cn --arg m "$UN_MAX_UNATT" ',
        '\'{"sync_crontab":true} + (if $m != "" then {"max_unattended":($m|tonumber)} else {} end)\'); ',
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:PUT:/services/$UN_ID/cron:$BODY"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X PUT "$UN_API/services/$UN_ID/cron" ',
        '-H "Content-Type: application/json" --un-auth --un-body "$BODY") || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) ',
        'if [ "$UN_CRON_JSON" = "1" ]; then printf "%s\\n" "$RESP_BODY"; ',
        'else echo -e "\\x1b[32mCrontab synced: $UN_ID\\x1b[0m"; fi ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

service_cron_clear(ServiceId, AsJson) :-
    (   (ServiceId = '' ; sub_atom(ServiceId, 0, 1, _, '-'))
    ->  write(user_error, '\x1b[31mError: --cron-clear requires a service ID\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    set_path_id(ServiceId),
    (AsJson = true -> JsonVal = '1' ; JsonVal = '0'),
    get_secret_key(SecretKey),
    un_env(['UN_CRON_JSON'=JsonVal]),
    atomic_list_concat([
        'TIMESTAMP=$(date +%s); ',
        'MESSAGE="$TIMESTAMP:DELETE:/services/$UN_ID/cron:"; ',
        'SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); ',
        'RESP=$(curl -s -w \'\\n%{http_code}\' -X DELETE "$UN_API/services/$UN_ID/cron" ',
        '--un-auth) || exit 1; ',
        'HTTP_CODE=$(printf "%s\\n" "$RESP" | tail -n1); ',
        'RESP_BODY=$(printf "%s\\n" "$RESP" | sed \'$d\'); ',
        'case "$HTTP_CODE" in ',
        '2[0-9][0-9]) ',
        'if [ "$UN_CRON_JSON" = "1" ]; then printf "%s\\n" "$RESP_BODY"; ',
        'else echo -e "\\x1b[32mCron schedule cleared: $UN_ID\\x1b[0m"; fi ;; ',
        '*) echo -e "\\x1b[31mError: HTTP $HTTP_CODE\\x1b[0m" >&2; ',
        '[ -n "$RESP_BODY" ] && printf "%s\\n" "$RESP_BODY" >&2; exit 1 ;; ',
        'esac'
    ], Cmd),
    signed_shell(SecretKey, Cmd, 0).

% Service env status
service_env_status(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/services/$UN_ID/env:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/services/$UN_ID/env" --un-auth | jq .',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service env set
service_env_set(ServiceId, Envs, EnvFile) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ServiceId, 'UN_ENVS'=Envs, 'UN_ENV_FILE'=EnvFile]),
    format(atom(Cmd),
        'ENV_CONTENT=""; ENV_LINES="$UN_ENVS"; if [ -n "$ENV_LINES" ]; then ENV_CONTENT="$ENV_LINES"; fi; ENV_FILE="$UN_ENV_FILE"; if [ -n "$ENV_FILE" ] && [ -f "$ENV_FILE" ]; then while IFS= read -r line || [ -n "$line" ]; do case "$line" in "#"*|"") continue ;; esac; if [ -n "$ENV_CONTENT" ]; then ENV_CONTENT="$ENV_CONTENT\\n"; fi; ENV_CONTENT="$ENV_CONTENT$line"; done < "$ENV_FILE"; fi; if [ -z "$ENV_CONTENT" ]; then echo -e "\\x1b[31mError: No environment variables to set\\x1b[0m" >&2; exit 1; fi; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:PUT:/services/$UN_ID/env:$ENV_CONTENT"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X PUT "$UN_API/services/$UN_ID/env" --un-auth -H "Content-Type: text/plain" --un-body "$ENV_CONTENT" | jq .',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service env export
service_env_export(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/env/export:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/services/$UN_ID/env/export" --un-auth | jq -r ".env // .content // empty"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service env delete
service_env_delete(ServiceId) :-
    get_secret_key(SecretKey),
    set_path_id(ServiceId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:DELETE:/services/$UN_ID/env:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X DELETE "$UN_API/services/$UN_ID/env" --un-auth >/dev/null && echo -e "\\x1b[32mVault deleted for: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Service dump bootstrap
service_dump_bootstrap(ServiceId, DumpFile) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ServiceId, 'UN_DUMP_FILE'=DumpFile]),
    (   DumpFile = ''
    ->  % No file specified, print to stdout
        format(atom(Cmd),
            'echo "Fetching bootstrap script from $UN_ID..." >&2; BODY=\'{"command":"cat /tmp/bootstrap.sh"}\'; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/execute:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -X POST "$UN_API/services/$UN_ID/execute" -H "Content-Type: application/json" --un-auth --un-body "$BODY"); RESP=$(un_exec_resolve "$RESP") || exit 1; STDOUT=$(echo "$RESP" | jq -r ".stdout // .result.stdout // empty"); if [ -n "$STDOUT" ]; then echo "$STDOUT"; else echo -e "\\x1b[31mError: Failed to fetch bootstrap\\x1b[0m" >&2; exit 1; fi',
            [])
    ;   % File specified, save to file
        format(atom(Cmd),
            'echo "Fetching bootstrap script from $UN_ID..." >&2; BODY=\'{"command":"cat /tmp/bootstrap.sh"}\'; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/execute:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -X POST "$UN_API/services/$UN_ID/execute" -H "Content-Type: application/json" --un-auth --un-body "$BODY"); RESP=$(un_exec_resolve "$RESP") || exit 1; STDOUT=$(echo "$RESP" | jq -r ".stdout // .result.stdout // empty"); if [ -n "$STDOUT" ]; then if [ -L "$UN_DUMP_FILE" ]; then echo "Error: refusing to write through symlink: $UN_DUMP_FILE" >&2; exit 1; fi; t=$(umask 077; mktemp "$(dirname -- "$UN_DUMP_FILE")/.un-dump.XXXXXX") || exit 1; if chmod 700 -- "$t" && printf \'%s\\n\' "$STDOUT" > "$t" && mv -f -- "$t" "$UN_DUMP_FILE"; then echo "Bootstrap saved to $UN_DUMP_FILE"; else rm -f -- "$t"; exit 1; fi; else echo -e "\\x1b[31mError: Failed to fetch bootstrap\\x1b[0m" >&2; exit 1; fi',
            [])
    ),
    signed_shell(SecretKey, Cmd, 0).

% Service execute command
service_execute(ServiceId, Command) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ServiceId, 'UN_EXEC_CMD'=Command]),
    atomic_list_concat([
    'BODY=$(jq -cn --arg c "$UN_EXEC_CMD" \'{command: $c}\') || exit 1',
    'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services/$UN_ID/execute:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE")',
    'RESP=$(curl -s -X POST "$UN_API/services/$UN_ID/execute" -H "Content-Type: application/json" --un-auth --un-body "$BODY") || exit 1',
    'RESP=$(un_exec_resolve "$RESP") || exit 1',
    'printf \'%s\\n\' "$RESP" | jq -j ".stdout // .result.stdout // empty"',
    'printf \'%s\\n\' "$RESP" | jq -j ".stderr // .result.stderr // empty" >&2',
    'EC=$(printf \'%s\\n\' "$RESP" | jq -r ".exit_code // .result.exit_code // 0" 2>/dev/null)',
    'case "$EC" in ""|-|*[!0-9-]*) EC=1 ;; esac',
    'ST=$(printf \'%s\\n\' "$RESP" | jq -r ".status // .result.status // empty" 2>/dev/null)',
    'if [ "$EC" = 0 ]; then case "$ST" in failed|timeout|cancelled) EC=1 ;; esac; fi',
    'if [ "$EC" -ne 0 ] 2>/dev/null; then [ "$EC" -gt 0 ] && [ "$EC" -le 255 ] || EC=1; exit "$EC"; fi',
    'exit 0'
    ], '\n', Cmd),
    signed_shell(SecretKey, Cmd, Status),
    (   Status =:= 0
    ->  true
    ;   halt(Status)
    ).

% Service create JSON: our values travel as UN_* environment variables and
% jq builds the body, so names, ports, bootstrap text and types can neither
% break out of our script nor out of their JSON strings.
service_body_env(Name, Ports, Bootstrap, BootstrapFile, ServiceType) :-
    (   BootstrapFile \= '', \+ exists_file(BootstrapFile)
    ->  format(user_error, 'Error: Bootstrap file not found: ~w~n', [BootstrapFile]),
        halt(1)
    ;   true
    ),
    un_env(['UN_NAME'=Name, 'UN_PORTS'=Ports, 'UN_BOOTSTRAP'=Bootstrap,
            'UN_BOOTSTRAP_FILE'=BootstrapFile, 'UN_STYPE'=ServiceType]).

service_body_cmd(Cmd) :-
    atomic_list_concat([
    'BODY=$(jq -cn --arg f "[$INPUT_FILES]" \'{name: env.UN_NAME}',
    ' + (if env.UN_PORTS != "" then {ports: (env.UN_PORTS | split(",") | map(gsub("^[[:space:]]+|[[:space:]]+$"; "")) | map(select(. != "")) | if length == 0 then error("invalid ports") else . end | map(if test("^[0-9]+$") then tonumber else error("invalid port: " + .) end | if . >= 1 and . <= 65535 then . else error("port out of range") end))} else {} end)',
    ' + (if env.UN_BOOTSTRAP != "" then {bootstrap: env.UN_BOOTSTRAP} else {} end)',
    ' + (if env.UN_STYPE != "" then {service_type: env.UN_STYPE} else {} end)',
    ' + (if $f != "[]" then {input_files: ($f | fromjson)} else {} end)',
    ' + (if (env.UN_DOMAINS // "") != "" then {custom_domains: (env.UN_DOMAINS | split(",") | map(gsub(" "; "")) | map(select(. != "")))} else {} end)',
    ' + (if (env.UN_UOD // "") == "true" then {unfreeze_on_demand: true} else {} end)',
    ' + (if env.UN_OS != "" then {os: env.UN_OS} else {} end) + (if (env.UN_NETWORK // "") != "" then {network_mode: env.UN_NETWORK} else {} end) + (if (env.UN_VCPU // "") != "" then {vcpu: (env.UN_VCPU | tonumber)} else {} end)\') || exit 1;',
    ' if [ -n "$UN_BOOTSTRAP_FILE" ]; then BODY=$(printf %s "$BODY" | jq -c --rawfile b "$UN_BOOTSTRAP_FILE" \'. + {bootstrap_content: $b}\') || exit 1; fi;'
    ], Cmd).

% Service create with optional input files
service_create(Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles) :-
    get_secret_key(SecretKey),
    service_body_env(Name, Ports, Bootstrap, BootstrapFile, ServiceType),
    service_body_cmd(BodyCmd),
    % Build file arguments for bash script
    build_file_args(InputFiles, FileArgs),
    format(atom(Cmd),
        'echo -e "\\x1b[33mCreating service...\\x1b[0m"; INPUT_FILES=""; ~w ~w TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/services" -H "Content-Type: application/json" --un-auth --un-body "$BODY" | jq . && echo -e "\\x1b[32mService created\\x1b[0m"',
        [FileArgs, BodyCmd]),
    signed_shell(SecretKey, Cmd, 0).

% Key validate: POST /keys/validate (empty body, signed), display per
% CLI_SPEC.md "un key output". Public key and secret reach bash via env only.
% key --buy-credit: open our portal's buy credit page
% (ticket #155); the portal base honors UNSANDBOX_PORTAL_URL. Our public key
% is percent-encoded, our url must pass safe_browser_url/1, and our opener
% runs with our url as its only argv entry (no shell).
validate_key(true) :-
    get_public_key(PublicKey),
    portal_base(PortalBase),
    url_pct_encode(PublicKey, EncodedKey),
    atomic_list_concat([PortalBase, '/buy-credit?key=', EncodedKey], Url),
    format('Opening buy credit page in browser...~n'),
    format('If browser doesn\'t open, visit: ~w~n', [Url]),
    (   safe_browser_url(Url)
    ->  open_browser(Url),
        halt(0)
    ;   write(user_error, '\x1b[31mError: refusing to open unexpected URL\x1b[0m\n'),
        halt(1)
    ).

% UNSANDBOX_PORTAL_URL (unset or empty -> https://unsandbox.com), trailing
% slashes removed.
portal_base(Base) :-
    (   getenv('UNSANDBOX_PORTAL_URL', Env), Env \== ''
    ->  true
    ;   Env = 'https://unsandbox.com'
    ),
    atom_codes(Env, Codes0),
    reverse(Codes0, Rev0),
    strip_slashes(Rev0, Rev),
    reverse(Rev, Codes),
    atom_codes(Base, Codes).

strip_slashes([47|Cs], Out) :- !, strip_slashes(Cs, Out).  % '/'
strip_slashes(Cs, Cs).

% Percent-encode every UTF-8 byte outside [A-Za-z0-9._~-] as %XX.
url_pct_encode(Value, Encoded) :-
    format(atom(Atom), '~w', [Value]),
    atom_codes(Atom, Codes),
    pct_codes(Codes, Out),
    atom_codes(Encoded, Out).

pct_codes([], []).
pct_codes([C|Cs], Out) :-
    utf8_bytes(C, Bytes),
    pct_bytes(Bytes, Out, Rest),
    pct_codes(Cs, Rest).

pct_bytes([], Rest, Rest).
pct_bytes([B|Bs], [B|Out], Rest) :-
    url_unreserved(B), !,
    pct_bytes(Bs, Out, Rest).
pct_bytes([B|Bs], [37, H, L|Out], Rest) :-  % '%'
    Hi is B >> 4, Lo is B /\ 15,
    hex_upper(Hi, H), hex_upper(Lo, L),
    pct_bytes(Bs, Out, Rest).

url_unreserved(B) :- B >= 0'a, B =< 0'z, !.
url_unreserved(B) :- B >= 0'A, B =< 0'Z, !.
url_unreserved(B) :- B >= 0'0, B =< 0'9, !.
url_unreserved(B) :- memberchk(B, [45, 46, 95, 126]).  % - . _ ~

hex_upper(D, C) :- D < 10, !, C is 0'0 + D.
hex_upper(D, C) :- C is 0'A + D - 10.

utf8_bytes(C, [C]) :- C < 0x80, !.
utf8_bytes(C, [B1, B2]) :- C < 0x800, !,
    B1 is 0xC0 \/ (C >> 6), B2 is 0x80 \/ (C /\ 0x3F).
utf8_bytes(C, [B1, B2, B3]) :- C < 0x10000, !,
    B1 is 0xE0 \/ (C >> 12), B2 is 0x80 \/ ((C >> 6) /\ 0x3F),
    B3 is 0x80 \/ (C /\ 0x3F).
utf8_bytes(C, [B1, B2, B3, B4]) :-
    B1 is 0xF0 \/ (C >> 18), B2 is 0x80 \/ ((C >> 12) /\ 0x3F),
    B3 is 0x80 \/ ((C >> 6) /\ 0x3F), B4 is 0x80 \/ (C /\ 0x3F).

% Only plain http(s) URLs (scheme case-insensitive) with a non-empty host that
% does not start with '-' and no whitespace / control characters (< 0x20,
% 0x7f) may reach a browser opener.
safe_browser_url(Url) :-
    atom_codes(Url, Codes),
    \+ ( member(C, Codes), ( C =< 0x20 ; C =:= 0x7f ; code_type(C, space) ) ),
    downcase_atom(Url, Lower),
    atom_codes(Lower, LowerCodes),
    (   atom_codes('https://', Prefix), append(Prefix, Rest, LowerCodes)
    ->  true
    ;   atom_codes('http://', Prefix), append(Prefix, Rest, LowerCodes)
    ),
    url_host(Rest, Host),
    Host = [First|_],
    First =\= 45.  % '-'

url_host([], []).
url_host([C|_], []) :- memberchk(C, [47, 63, 35]), !.  % / ? #
url_host([C|Cs], [C|Hs]) :- url_host(Cs, Hs).

% xdg-open, falling back to open (macOS); our url is one argv entry and
% never passes through a shell. Opener failures are not fatal: our url was
% already printed.
open_browser(Url) :-
    (   catch(run_opener('xdg-open', Url), _, fail)
    ->  true
    ;   catch(run_opener(open, Url), _, fail)
    ->  true
    ;   true
    ).

run_opener(Exe, Url) :-
    process_create(path(Exe), [Url],
                   [stdin(null), stdout(null), stderr(null), process(Pid)]),
    process_wait(Pid, exit(0)).
validate_key(false) :-
    get_public_key(PublicKey),
    get_secret_key(SecretKey),
    setenv('UN_PK', PublicKey),
    setenv('UN_SK', SecretKey),
    key_script(Script),
    process_create(path(bash), ['-c', Script],
                   [stdin(std), stdout(std), stderr(std), process(Pid)]),
    process_wait(Pid, Status),
    (   Status = exit(Code) -> halt(Code) ; halt(1) ).

key_script(Script) :-
    hmac_prelude(Prelude),
    atomic_list_concat([
    'A=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ "${A%/}" != "$A" ]; do A=${A%/}; done',
    'PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while [ "${PB%/}" != "$PB" ]; do PB=${PB%/}; done',
    'E=$(printf "\\033"); P=/keys/validate; TS=$(date +%s); SIG=$(hmac "$UN_SK" "$TS:POST:$P:")',
    'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -w "\\n%{http_code}" -X POST "$A$P" -H "Content-Type: application/json" --un-auth) || { echo "Error: request to $A$P failed" >&2; exit 1; }',
    'C=$(printf "%s\\n" "$R" | tail -n1); B=$(printf "%s\\n" "$R" | head -n -1)',
    'case "$C" in',
    '  200) ST=$(printf %s "$B" | jq -r ".status // empty"); if [ -z "$ST" ]; then if printf %s "$B" | jq -e ".valid == true" >/dev/null; then ST=active; else ST=invalid; fi; fi; RS="status $ST" ;;',
    '  401) RS=$(printf %s "$B" | jq -r ".error // empty" 2>/dev/null); RS=${RS:-unauthorized}; case "$RS" in :expired|expired) ST=expired ;; :suspended|suspended) ST=suspended ;; *) ST=invalid ;; esac ;;',
    '  *) echo "Error: HTTP $C $(printf %s "$B" | jq -r ".error // .message // empty" 2>/dev/null)" >&2; exit 4 ;;',
    'esac',
    'case "$ST" in',
    '  active) ;;',
    '  expired) echo "$E[31mExpired$E[0m"; echo "Public Key: $UN_PK"; echo "$E[33mTo buy credit: Visit $PB/buy-credit?key=$UN_PK$E[0m"; exit 3 ;;',
    '  suspended) echo "$E[31mSuspended$E[0m"; echo "Public Key: $UN_PK"; exit 3 ;;',
    '  *) echo "$E[31mInvalid$E[0m"; echo "Public Key: $UN_PK"; echo "Reason: $RS"; exit 3 ;;',
    'esac',
    'BL=$(printf %s "$B" | jq -r ''if (.billing|type)=="string" and .billing!="" then .billing elif (.tier|type)=="number" then (if .tier==-1 then "free" elif .tier==0 then "demo" else "credit" end) else "N/A" end'')',
    'CC=$(printf %s "$B" | jq -r ".concurrency // empty"); CR=$(printf %s "$B" | jq -r ".credit_balance_usd // empty")',
    'S=$(printf %s "$B" | jq -r ".status // empty"); VT=$(printf %s "$B" | jq -r ".valid_through // empty | floor")',
    'EX=N/A; RM=N/A',
    'if [ -n "$VT" ]; then SEC=$((VT / 1000)); EX=$(date -u -d "@$SEC" +%Y-%m-%dT%H:%M:%SZ 2>/dev/null || date -u -r "$SEC" +%Y-%m-%dT%H:%M:%SZ); L=$((SEC - $(date +%s))); if [ "$L" -le 0 ]; then RM=expired; else RM="$((L / 86400))d $((L % 86400 / 3600))h $((L % 3600 / 60))m"; fi; fi',
    'echo "$E[32mValid$E[0m"; echo "Public Key: $UN_PK"; echo "Billing: $BL"; echo "Concurrency: ${CC:-N/A}"; if [ "$BL" = credit ] && [ -n "$CR" ]; then echo "Credit: \\$$CR"; fi; echo "Status: ${S:-N/A}"; echo "Expires: $EX"; echo "Time Remaining: $RM"'
    ], '\n', Body),
    atomic_list_concat([Prelude, Body], '\n', Script).

% Read languages cache
read_languages_cache(Languages) :-
    languages_cache_file(CacheFile),
    exists_file(CacheFile),
    languages_cache_ttl(TTL),
    % Read cache file and check timestamp
    sh_quote(CacheFile, QCacheFile),
    format(atom(Cmd),
        'CACHE=$(cat ~w 2>/dev/null); if [ -n "$CACHE" ]; then TIMESTAMP=$(echo "$CACHE" | jq -r ".timestamp // 0"); CURRENT=$(date +%s); AGE=$((CURRENT - TIMESTAMP)); if [ $AGE -lt ~w ]; then echo "$CACHE" | jq -c ".languages // []"; fi; fi',
        [QCacheFile, TTL]),
    setup_call_cleanup(
        process_create(path(sh), ['-c', Cmd], [stdout(pipe(Out))]),
        read_string(Out, _, Output),
        close(Out)
    ),
    Output \= '',
    Output \= '\n',
    Languages = Output.

% bash: write $LANGS to $HOME/.unsandbox/languages.json. Skipped when HOME is
% unset or empty; otherwise the cache dir is created 0700, a symlinked
% languages.json is refused, and the file is written via a umask 077 mktemp in
% the same dir then renamed into place (mv -f --), never through a link.
languages_cache_sh('if [ -n "${HOME-}" ]; then CACHE_DIR="$HOME/.unsandbox"; CF="$CACHE_DIR/languages.json"; if mkdir -p -- "$CACHE_DIR" 2>/dev/null && chmod 700 -- "$CACHE_DIR" 2>/dev/null && [ ! -L "$CF" ]; then CT=$(umask 077; mktemp "$CACHE_DIR/.languages.json.XXXXXX" 2>/dev/null) && { printf \'{"languages":%s,"timestamp":%s}\\n\' "$LANGS" "$(date +%s)" > "$CT" && mv -f -- "$CT" "$CF" || rm -f -- "$CT"; }; fi; fi; true').

% Write languages cache (no-op when HOME is unset or empty)
write_languages_cache(LanguagesJson) :-
    (   getenv('HOME', Home), Home \= ''
    ->  languages_cache_sh(Sh),
        sh_quote(LanguagesJson, QLanguagesJson),
        format(atom(Cmd), 'LANGS=~w; ~w', [QLanguagesJson, Sh]),
        shell(Cmd, _)
    ;   true
    ).

% Languages command with caching
languages_command(JsonOutput) :-
    % Try to read from cache first
    (   read_languages_cache(CachedLangs),
        CachedLangs \= ''
    ->  % Use cached data
        (   JsonOutput = true
        ->  format('~w~n', [CachedLangs])
        ;   % Parse and print one per line
            sh_quote(CachedLangs, QCachedLangs),
            format(atom(Cmd), 'printf \'%s\\n\' ~w | jq -r ".[]"', [QCachedLangs]),
            shell(Cmd, 0)
        )
    ;   % No valid cache, fetch from API
        get_secret_key(SecretKey),
        languages_cache_sh(CacheSh),
        (   JsonOutput = true
        ->  % Output as JSON array and cache
            format(atom(Cmd),
                'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/languages:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -X GET "$UN_API/languages" --un-auth); LANGS=$(echo "$RESP" | jq -c ".languages // []"); echo "$LANGS"; ~w',
                [CacheSh])
        ;   % Output one language per line and cache
            format(atom(Cmd),
                'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/languages:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -X GET "$UN_API/languages" --un-auth); LANGS=$(echo "$RESP" | jq -c ".languages // []"); echo "$RESP" | jq -r ".languages[]"; ~w',
                [CacheSh])
        ),
        signed_shell(SecretKey, Cmd, 0)
    ).

% Handle languages subcommand
handle_languages(['--json'|_]) :- languages_command(true).
handle_languages(_) :- languages_command(false).

% Handle key subcommand
handle_key(Args) :- memberchk('--rotate', Args), !, rotate_key(Args).
handle_key(['--buy-credit'|_]) :- validate_key(true).
handle_key(_) :- validate_key(false).

% Image list
image_list :-
    get_secret_key(SecretKey),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/images:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/images" --un-auth | jq .',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image info
image_info(ImageId) :-
    get_secret_key(SecretKey),
    set_path_id(ImageId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/images/$UN_ID:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/images/$UN_ID" --un-auth | jq .',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image delete
image_delete(ImageId) :-
    get_secret_key(SecretKey),
    set_path_id(ImageId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:DELETE:/images/$UN_ID:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -w \'\\n%{http_code}\' -X DELETE "$UN_API/images/$UN_ID" --un-auth); HTTP_CODE=$(echo "$RESP" | tail -n1); BODY=$(echo "$RESP" | sed \'$d\'); if [ "$HTTP_CODE" = "428" ]; then CHALLENGE_ID=$(echo "$BODY" | jq -r \'.challenge_id // empty\'); echo -e "\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m" >&2; if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; re-run interactively" >&2; exit 1; fi; echo -n "Enter OTP: " >&2; read OTP; if [ -z "$OTP" ]; then echo -e "\\x1b[31mError: Operation cancelled\\x1b[0m" >&2; exit 1; fi; TS2=$(date +%s); MSG2="$TS2:DELETE:/images/$UN_ID:"; SIG2=$(hmac "$UN_SK" "$MSG2"); RESP2=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" curl -s -w \'\\n%{http_code}\' -X DELETE "$UN_API/images/$UN_ID" --un-auth --un-sudo "$OTP" "$CHALLENGE_ID"); HTTP2=$(echo "$RESP2" | tail -n1); if [ "$HTTP2" = "200" ] || [ "$HTTP2" = "204" ]; then echo -e "\\x1b[32mImage deleted: $UN_ID\\x1b[0m"; else echo "$RESP2" | sed \'$d\' | jq . 2>/dev/null || echo "$RESP2" | sed \'$d\'; exit 1; fi; elif [ "$HTTP_CODE" = "200" ] || [ "$HTTP_CODE" = "204" ]; then echo -e "\\x1b[32mImage deleted: $UN_ID\\x1b[0m"; else echo "$BODY" | jq . 2>/dev/null || echo "$BODY"; exit 1; fi',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image lock
image_lock(ImageId) :-
    get_secret_key(SecretKey),
    set_path_id(ImageId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images/$UN_ID/lock:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/images/$UN_ID/lock" --un-auth >/dev/null && echo -e "\\x1b[32mImage locked: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image unlock
image_unlock(ImageId) :-
    get_secret_key(SecretKey),
    set_path_id(ImageId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images/$UN_ID/unlock:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/images/$UN_ID/unlock" --un-auth); HTTP_CODE=$(echo "$RESP" | tail -n1); BODY=$(echo "$RESP" | sed \'$d\'); if [ "$HTTP_CODE" = "428" ]; then CHALLENGE_ID=$(echo "$BODY" | jq -r \'.challenge_id // empty\'); echo -e "\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m" >&2; if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; re-run interactively" >&2; exit 1; fi; echo -n "Enter OTP: " >&2; read OTP; if [ -z "$OTP" ]; then echo -e "\\x1b[31mError: Operation cancelled\\x1b[0m" >&2; exit 1; fi; TS2=$(date +%s); MSG2="$TS2:POST:/images/$UN_ID/unlock:"; SIG2=$(hmac "$UN_SK" "$MSG2"); RESP2=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" curl -s -w \'\\n%{http_code}\' -X POST "$UN_API/images/$UN_ID/unlock" --un-auth --un-sudo "$OTP" "$CHALLENGE_ID"); HTTP2=$(echo "$RESP2" | tail -n1); if [ "$HTTP2" = "200" ] || [ "$HTTP2" = "204" ]; then echo -e "\\x1b[32mImage unlocked: $UN_ID\\x1b[0m"; else echo "$RESP2" | sed \'$d\' | jq . 2>/dev/null || echo "$RESP2" | sed \'$d\'; exit 1; fi; elif [ "$HTTP_CODE" = "200" ] || [ "$HTTP_CODE" = "204" ]; then echo -e "\\x1b[32mImage unlocked: $UN_ID\\x1b[0m"; else echo "$BODY" | jq . 2>/dev/null || echo "$BODY"; exit 1; fi',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image publish
image_publish(SourceId, SourceType, Name, Description) :-
    get_secret_key(SecretKey),
    un_env(['UN_SRC_ID'=SourceId, 'UN_SRC_TYPE'=SourceType, 'UN_NAME'=Name,
            'UN_DESCRIPTION'=Description]),
    format(atom(Cmd),
        'BODY=$(jq -cn \'{source_type: env.UN_SRC_TYPE, source_id: env.UN_SRC_ID} + (if env.UN_NAME != "" then {name: env.UN_NAME} else {} end) + (if env.UN_DESCRIPTION != "" then {description: env.UN_DESCRIPTION} else {} end)\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/images" -H "Content-Type: application/json" --un-auth --un-body "$BODY" | jq . && echo -e "\\x1b[32mImage published\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image visibility
image_visibility(ImageId, Mode) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ImageId, 'UN_MODE'=Mode]),
    format(atom(Cmd),
        'BODY=$(jq -cn \'{visibility: env.UN_MODE}\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images/$UN_ID/visibility:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/images/$UN_ID/visibility" -H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && echo -e "\\x1b[32mImage visibility set to $UN_MODE: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image spawn
image_spawn(ImageId, Name, Ports) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ImageId, 'UN_NAME'=Name, 'UN_PORTS'=Ports]),
    format(atom(Cmd),
        'BODY=$(jq -cn \'(if env.UN_NAME != "" then {name: env.UN_NAME} else {} end) + (if env.UN_PORTS != "" then {ports: (env.UN_PORTS | split(",") | map(gsub("^[[:space:]]+|[[:space:]]+$"; "")) | map(select(. != "")) | if length == 0 then error("invalid ports") else . end | map(if test("^[0-9]+$") then tonumber else error("invalid port: " + .) end | if . >= 1 and . <= 65535 then . else error("port out of range") end))} else {} end)\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images/$UN_ID/spawn:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/images/$UN_ID/spawn" -H "Content-Type: application/json" --un-auth --un-body "$BODY" | jq . && echo -e "\\x1b[32mService spawned from image\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image clone
image_clone(ImageId, Name) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ImageId, 'UN_NAME'=Name]),
    format(atom(Cmd),
        'BODY=$(jq -cn \'if env.UN_NAME != "" then {name: env.UN_NAME} else {} end\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images/$UN_ID/clone:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/images/$UN_ID/clone" -H "Content-Type: application/json" --un-auth --un-body "$BODY" | jq . && echo -e "\\x1b[32mImage cloned\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image list filtered by ownership: owned, shared or public
image_list_filter(Filter) :-
    get_secret_key(SecretKey),
    un_env(['UN_FILTER'=Filter]),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/images/$UN_FILTER:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/images/$UN_FILTER" --un-auth | jq .',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image grant/revoke access: Action is grant or revoke
image_access(Action, ImageId, Key) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ImageId, 'UN_ACTION'=Action, 'UN_ACCESS_KEY'=Key]),
    format(atom(Cmd),
        'BODY=$(jq -cn \'{api_key: env.UN_ACCESS_KEY}\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images/$UN_ID/$UN_ACTION:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/images/$UN_ID/$UN_ACTION" -H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && echo -e "\\x1b[32mImage $UN_ACTION ok: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image trusted keys (trusted_keys, falling back to trusted)
image_trusted(ImageId) :-
    get_secret_key(SecretKey),
    set_path_id(ImageId),
    format(atom(Cmd),
        'TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:GET:/images/$UN_ID/trusted:"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X GET "$UN_API/images/$UN_ID/trusted" --un-auth | jq ".trusted_keys // .trusted // []"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Image transfer ownership
image_transfer(ImageId, Key) :-
    get_secret_key(SecretKey),
    un_env(['UN_ID'=ImageId, 'UN_ACCESS_KEY'=Key]),
    format(atom(Cmd),
        'BODY=$(jq -cn \'{to_api_key: env.UN_ACCESS_KEY}\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/images/$UN_ID/transfer:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); curl -s -X POST "$UN_API/images/$UN_ID/transfer" -H "Content-Type: application/json" --un-auth --un-body "$BODY" >/dev/null && echo -e "\\x1b[32mImage transferred: $UN_ID\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, 0).

% Handle image subcommand
handle_image(['--list'|_]) :- !, image_list.
handle_image(['-l'|_]) :- !, image_list.
handle_image(['--info', ImageId|_]) :- !, image_info(ImageId).
handle_image(['--delete', ImageId|_]) :- !, image_delete(ImageId).
handle_image(['--lock', ImageId|_]) :- !, image_lock(ImageId).
handle_image(['--unlock', ImageId|_]) :- !, image_unlock(ImageId).
handle_image(['--publish', SourceId, '--source-type', SourceType|Rest]) :- !,
    parse_image_name(Rest, '', Name),
    parse_image_description(Rest, '', Description),
    image_publish(SourceId, SourceType, Name, Description).
handle_image(['--publish', _|_]) :- !,
    write(user_error, '\x1b[31mError: --publish requires --source-type (service or snapshot)\x1b[0m\n'),
    halt(1).
handle_image(['--visibility', ImageId, Mode|_]) :- !, image_visibility(ImageId, Mode).
handle_image(['--spawn', ImageId|Rest]) :- !,
    parse_spawn_args(Rest, '', '', Name, Ports),
    image_spawn(ImageId, Name, Ports).
handle_image(['--clone', ImageId|Rest]) :- !,
    parse_image_name(Rest, '', Name),
    image_clone(ImageId, Name).
handle_image(['--owned'|_]) :- !, image_list_filter(owned).
handle_image(['--shared'|_]) :- !, image_list_filter(shared).
handle_image(['--public'|_]) :- !, image_list_filter(public).
handle_image(['--grant', ImageId, Key|_]) :- !, image_access(grant, ImageId, Key).
handle_image(['--revoke', ImageId, Key|_]) :- !, image_access(revoke, ImageId, Key).
handle_image(['--trusted', ImageId|_]) :- !, image_trusted(ImageId).
handle_image(['--transfer', ImageId, Key|_]) :- !, image_transfer(ImageId, Key).
handle_image(_) :-
    write(user_error, '\x1b[31mError: Use --list, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --owned, --shared, --public, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY\x1b[0m\n'),
    halt(1).

% Parse --name from arguments
parse_image_name([], Name, Name).
parse_image_name(['--name', N|_], _, N) :- !.
parse_image_name([_|Rest], Name, NameOut) :- parse_image_name(Rest, Name, NameOut).

% Parse --description from arguments
parse_image_description([], D, D).
parse_image_description(['--description', D|_], _, D) :- !.
parse_image_description([_|Rest], D, DOut) :- parse_image_description(Rest, D, DOut).

% Parse --name and --ports for spawn
parse_spawn_args([], Name, Ports, Name, Ports).
parse_spawn_args(['--name', N|Rest], _, Ports, NameOut, PortsOut) :- !,
    parse_spawn_args(Rest, N, Ports, NameOut, PortsOut).
parse_spawn_args(['--ports', P|Rest], Name, _, NameOut, PortsOut) :- !,
    parse_spawn_args(Rest, Name, P, NameOut, PortsOut).
parse_spawn_args([_|Rest], Name, Ports, NameOut, PortsOut) :-
    parse_spawn_args(Rest, Name, Ports, NameOut, PortsOut).

% Run Goal; if it fails (its request already reported the error), exit 1
% instead of letting Prolog backtrack into some other command's clause.
or_halt(Goal) :- ( call(Goal) -> true ; halt(1) ).

% Handle jobs subcommand: jobs --get ID | jobs --cancel ID
handle_jobs(['--get', JobId|_]) :-
    JobId \= '',
    \+ atom_chars(JobId, ['-'|_]), !,
    job_get(JobId).
handle_jobs(['--get'|_]) :- !,
    write(user_error, 'Error: --get requires a job ID\n'),
    halt(1).
handle_jobs(['--cancel', JobId|_]) :-
    JobId \= '',
    \+ atom_chars(JobId, ['-'|_]), !,
    job_cancel(JobId).
handle_jobs(['--cancel'|_]) :- !,
    write(user_error, 'Error: --cancel requires a job ID\n'),
    halt(1).
handle_jobs(_) :-
    write(user_error, 'Usage: un.pro jobs --get ID | --cancel ID\n'),
    halt(1).

% Handle session subcommand
handle_session(['--list'|_]) :- !, session_list.
handle_session(['-l'|_]) :- !, session_list.
handle_session(['--kill', SessionId|_]) :- !, or_halt(session_kill(SessionId)).
handle_session(['--destroy', SessionId|_]) :- !, or_halt(session_kill(SessionId)).
handle_session(Args) :-
    append(_, ['--freeze', SessionId|_], Args), !,
    or_halt(session_freeze(SessionId)).
handle_session(Args) :-
    memberchk('--freeze', Args), !,
    write(user_error, 'Error: --freeze requires session ID\n'),
    halt(1).
handle_session(Args) :-
    append(_, ['--unfreeze', SessionId|_], Args), !,
    or_halt(session_unfreeze(SessionId)).
handle_session(Args) :-
    memberchk('--unfreeze', Args), !,
    write(user_error, 'Error: --unfreeze requires session ID\n'),
    halt(1).
handle_session(Args) :-
    append(_, ['--boost', SessionId|_], Args), !,
    parse_boost_vcpu(Args, Vcpu),
    or_halt(session_boost(SessionId, Vcpu)).
handle_session(Args) :-
    memberchk('--boost', Args), !,
    write(user_error, 'Error: --boost requires session ID\n'),
    halt(1).
handle_session(Args) :-
    append(_, ['--unboost', SessionId|_], Args), !,
    or_halt(session_unboost(SessionId)).
handle_session(Args) :-
    memberchk('--unboost', Args), !,
    write(user_error, 'Error: --unboost requires session ID\n'),
    halt(1).
handle_session(Args) :-
    append(_, ['--execute', SessionId|_], Args),
    SessionId \= '--command',
    append(_, ['--command', Command|_], Args), !,
    or_halt(session_execute(SessionId, Command)).
handle_session(Args) :-
    append(_, ['--execute', SessionId, Command|_], Args),
    SessionId \= '--command', Command \= '--command', !,
    or_halt(session_execute(SessionId, Command)).
handle_session(Args) :-
    memberchk('--execute', Args), !,
    write(user_error, 'Error: --execute requires ID and CMD\n'),
    halt(1).
handle_session(Args) :-
    append(_, ['--snapshot', SessionId|_], Args), !,
    or_halt(snapshot_create(sessions, SessionId, Args)).
handle_session(Args) :-
    setenv('UN_VCPU', ''),
    setenv('UN_MULTIPLEXER', ''),
    parse_session_args(Args, '', [], Shell, InputFiles),
    session_create(Shell, InputFiles).

set_vcpu_env(VcpuAtom) :-
    (   atom_number(VcpuAtom, Vcpu), integer(Vcpu), Vcpu >= 1, Vcpu =< 8
    ->  format(atom(VcpuStr), '~d', [Vcpu]),
        setenv('UN_VCPU', VcpuStr)
    ;   write(user_error, '\x1b[31mError: vCPU must be between 1 and 8\x1b[0m\n'),
        halt(1)
    ).

parse_boost_vcpu([], 0) :- !.
parse_boost_vcpu([Flag], _) :-
    memberchk(Flag, ['-v', '--vcpu']), !,
    write(user_error, 'Error: --vcpu requires a value\n'),
    halt(1).
parse_boost_vcpu([Flag, VcpuAtom|_], Vcpu) :-
    memberchk(Flag, ['-v', '--vcpu']), !,
    (   atom_number(VcpuAtom, Vcpu), integer(Vcpu), Vcpu >= 1, Vcpu =< 8
    ->  true
    ;   write(user_error, '\x1b[31mError: vCPU must be between 1 and 8\x1b[0m\n'),
        halt(1)
    ).
parse_boost_vcpu([_|Rest], Vcpu) :-
    parse_boost_vcpu(Rest, Vcpu).

% Parse session arguments for -f, -v/--vcpu, --tmux/--screen, and --shell
parse_session_args([], Shell, Files, Shell, Files).
parse_session_args(['--shell', ShellVal|Rest], _, Files, Shell, InputFiles) :- !,
    parse_session_args(Rest, ShellVal, Files, Shell, InputFiles).
parse_session_args(['-s', ShellVal|Rest], _, Files, Shell, InputFiles) :- !,
    parse_session_args(Rest, ShellVal, Files, Shell, InputFiles).
parse_session_args(['--tmux'|Rest], Shell, Files, ShellOut, InputFiles) :- !,
    setenv('UN_MULTIPLEXER', 'tmux'),
    parse_session_args(Rest, Shell, Files, ShellOut, InputFiles).
parse_session_args(['--screen'|Rest], Shell, Files, ShellOut, InputFiles) :- !,
    setenv('UN_MULTIPLEXER', 'screen'),
    parse_session_args(Rest, Shell, Files, ShellOut, InputFiles).
parse_session_args([Flag], _, _, _, _) :-
    memberchk(Flag, ['-v', '--vcpu']), !,
    write(user_error, 'Error: --vcpu requires a value\n'),
    halt(1).
parse_session_args([Flag, VcpuAtom|Rest], Shell, Files, ShellOut, InputFiles) :-
    memberchk(Flag, ['-v', '--vcpu']), !,
    set_vcpu_env(VcpuAtom),
    parse_session_args(Rest, Shell, Files, ShellOut, InputFiles).
parse_session_args([Flag], _, _, _, _) :-
    memberchk(Flag, ['-f', '--file']), !,
    write(user_error, 'Error: -f/--file requires a path\n'),
    halt(1).
parse_session_args([Flag, FilePath|Rest], Shell, Files, ShellOut, InputFiles) :-
    memberchk(Flag, ['-f', '--file']), !,
    (   exists_file(FilePath)
    ->  append(Files, [FilePath], NewFiles),
        parse_session_args(Rest, Shell, NewFiles, ShellOut, InputFiles)
    ;   format(user_error, 'Error: File not found: ~w~n', [FilePath]),
        halt(1)
    ).
parse_session_args([Flag], _, _, _, _) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    write(user_error, 'Error: -F/--file-path requires a path\n'),
    halt(1).
parse_session_args([Flag, FilePath|Rest], Shell, Files, ShellOut, InputFiles) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    (   exists_file(FilePath)
    ->  append(Files, [path(FilePath)], NewFiles),
        parse_session_args(Rest, Shell, NewFiles, ShellOut, InputFiles)
    ;   format(user_error, 'Error: File not found: ~w~n', [FilePath]),
        halt(1)
    ).
parse_session_args([Arg|Rest], Shell, Files, ShellOut, InputFiles) :-
    (   atom_chars(Arg, ['-'|_])
    ->  format(user_error, 'Unknown option: ~w~n', [Arg]),
        format(user_error, 'Usage: un.pro session [options]~n', []),
        halt(1)
    ;   parse_session_args(Rest, Shell, Files, ShellOut, InputFiles)
    ).

% Handle service subcommand
handle_service(['env', Action, ServiceId|Rest]) :-
    !,
    parse_env_args(Rest, '', '', Envs, EnvFile),
    handle_env_action(Action, ServiceId, Envs, EnvFile).
handle_service(Args) :-
    (   memberchk('--fork', Args)
    ;   (member(A, Args), sub_atom(A, 0, 7, _, '--fork='))
    ),
    (   memberchk('--cron', Args)
    ;   memberchk('--cron-set', Args)
    ;   memberchk('--cron-sync', Args)
    ;   memberchk('--cron-clear', Args)
    ), !,
    write(user_error, '\x1b[31mError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified\x1b[0m\n'),
    halt(1).
handle_service(Args) :-
    memberchk('--no-start', Args),
    \+ memberchk('--fork', Args),
    \+ (member(A, Args), sub_atom(A, 0, 7, _, '--fork=')), !,
    write(user_error, '\x1b[31mError: --no-start applies to --fork\x1b[0m\n'),
    halt(1).
handle_service(Args) :-
    (   memberchk('--max-unattended', Args)
    ;   (member(M, Args), sub_atom(M, 0, 17, _, '--max-unattended='))
    ),
    \+ memberchk('--cron-set', Args),
    \+ memberchk('--cron-sync', Args), !,
    write(user_error, '\x1b[31mError: --max-unattended applies only to --cron-set or --cron-sync\x1b[0m\n'),
    halt(1).
handle_service(Args) :-
    (   memberchk('--cron', Args)
    ;   memberchk('--cron-set', Args)
    ;   memberchk('--cron-sync', Args)
    ;   memberchk('--cron-clear', Args)
    ), !,
    parse_service_cron_args(Args, none, '', '', '', '', false, false,
        Mode, ServiceId, Sched, Cmd, MaxUnatt, HasMu, AsJson),
    (   HasMu = true, Mode \= set, Mode \= sync
    ->  write(user_error, '\x1b[31mError: --max-unattended applies only to --cron-set or --cron-sync\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    (   Mode = get -> or_halt(service_cron_get(ServiceId, AsJson))
    ;   Mode = set -> or_halt(service_cron_set(ServiceId, Sched, Cmd, MaxUnatt, AsJson))
    ;   Mode = sync -> or_halt(service_cron_sync(ServiceId, MaxUnatt, AsJson))
    ;   Mode = clear -> or_halt(service_cron_clear(ServiceId, AsJson))
    ;   write(user_error, '\x1b[31mError: invalid cron option\x1b[0m\n'), halt(1)
    ).
handle_service(Args) :-
    (   memberchk('--fork', Args)
    ;   (member(A, Args), sub_atom(A, 0, 7, _, '--fork='))
    ), !,
    parse_service_fork_args(Args, '', '', '', false, '', '', false, false,
        ServiceId, Name, Ports, HasPorts, Vcpu, Network, NoStart, AsJson),
    or_halt(service_fork(ServiceId, Name, Ports, HasPorts, Vcpu, Network, NoStart, AsJson)).
handle_service(Args) :-
    append(_, ['--snapshot', ServiceId|_], Args), !,
    or_halt(snapshot_create(services, ServiceId, Args)).
handle_service(Args) :-
    (   memberchk('--add-domain', Args)
    ;   memberchk('--remove-domain', Args)
    ;   memberchk('--set-domains', Args)
    ), !,
    parse_service_domains_args(Args, '', '', '', false, '', Flag, WireKey, ServiceId, HasDomains, DomainsRaw),
    (   HasDomains = false
    ->  format(user_error, '\x1b[31mError: --domains required with ~w\x1b[0m~n', [Flag]),
        halt(1)
    ;   service_domains_update(ServiceId, WireKey, DomainsRaw)
    ).
handle_service(Args) :-
    setenv('UN_VCPU', ''),
    setenv('UN_UOD', ''),
    parse_service_args(Args, '', '', '', '', '', [], '', '', Action, InputFiles),
    execute_service_action(Action, InputFiles).

parse_service_fork_args([], Sid, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
        Sid, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson).
parse_service_fork_args(['--fork'|Rest], _, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    !,
    (   Rest = [Id|Tail], Id \= '', \+ sub_atom(Id, 0, 1, _, '-')
    ->  parse_service_fork_args(Tail, Id, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
            SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --fork requires a service ID\x1b[0m\n'),
        halt(1)
    ).
parse_service_fork_args([Arg|Rest], _, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    sub_atom(Arg, 0, 7, _, '--fork='), !,
    sub_atom(Arg, 7, _, 0, Id),
    (   Id \= '', \+ sub_atom(Id, 0, 1, _, '-')
    ->  parse_service_fork_args(Rest, Id, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
            SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --fork requires a service ID\x1b[0m\n'),
        halt(1)
    ).
parse_service_fork_args(['--name', Val|Rest], Sid, _, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    !,
    parse_service_fork_args(Rest, Sid, Val, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut).
parse_service_fork_args(['--ports', Val|Rest], Sid, Name, _, _, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    !,
    parse_service_fork_args(Rest, Sid, Name, Val, true, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut).
parse_service_fork_args([Flag, Val|Rest], Sid, Name, Ports, HasPorts, _, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    memberchk(Flag, ['-v', '--vcpu']), !,
    parse_service_fork_args(Rest, Sid, Name, Ports, HasPorts, Val, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut).
parse_service_fork_args([Flag, Val|Rest], Sid, Name, Ports, HasPorts, Vcpu, _, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    memberchk(Flag, ['-n', '--network']), !,
    parse_service_fork_args(Rest, Sid, Name, Ports, HasPorts, Vcpu, Val, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut).
parse_service_fork_args(['--no-start'|Rest], Sid, Name, Ports, HasPorts, Vcpu, Net, _, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    !,
    parse_service_fork_args(Rest, Sid, Name, Ports, HasPorts, Vcpu, Net, true, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut).
parse_service_fork_args(['--json'|Rest], Sid, Name, Ports, HasPorts, Vcpu, Net, NoStart, _,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    !,
    parse_service_fork_args(Rest, Sid, Name, Ports, HasPorts, Vcpu, Net, NoStart, true,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut).
parse_service_fork_args([_|Rest], Sid, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut) :-
    parse_service_fork_args(Rest, Sid, Name, Ports, HasPorts, Vcpu, Net, NoStart, AsJson,
        SidOut, NameOut, PortsOut, HasPortsOut, VcpuOut, NetOut, NoStartOut, AsJsonOut).

parse_service_cron_args([], Mode, Sid, Sched, Cmd, Mu, HasMu, AsJson,
        Mode, Sid, Sched, Cmd, Mu, HasMu, AsJson).
parse_service_cron_args(['--cron'|Rest], Mode, _, Sched, Cmd, Mu, HasMu, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    !,
    (   Mode \= none
    ->  write(user_error, '\x1b[31mError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    (   Rest = [Id|Tail], Id \= '', \+ sub_atom(Id, 0, 1, _, '-')
    ->  parse_service_cron_args(Tail, get, Id, Sched, Cmd, Mu, HasMu, AsJson,
            ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --cron requires a service ID\x1b[0m\n'),
        halt(1)
    ).
parse_service_cron_args(['--cron-set'|Rest], Mode, _, _, _, Mu, HasMu, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    !,
    (   Mode \= none
    ->  write(user_error, '\x1b[31mError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    (   Rest = [Id, S, C|Tail], Id \= '', \+ sub_atom(Id, 0, 1, _, '-')
    ->  parse_service_cron_args(Tail, set, Id, S, C, Mu, HasMu, AsJson,
            ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --cron-set requires <service_id> <schedule> <command>\x1b[0m\n'),
        halt(1)
    ).
parse_service_cron_args(['--cron-sync'|Rest], Mode, _, Sched, Cmd, Mu, HasMu, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    !,
    (   Mode \= none
    ->  write(user_error, '\x1b[31mError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    (   Rest = [Id|Tail], Id \= '', \+ sub_atom(Id, 0, 1, _, '-')
    ->  parse_service_cron_args(Tail, sync, Id, Sched, Cmd, Mu, HasMu, AsJson,
            ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --cron-sync requires a service ID\x1b[0m\n'),
        halt(1)
    ).
parse_service_cron_args(['--cron-clear'|Rest], Mode, _, Sched, Cmd, Mu, HasMu, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    !,
    (   Mode \= none
    ->  write(user_error, '\x1b[31mError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    (   Rest = [Id|Tail], Id \= '', \+ sub_atom(Id, 0, 1, _, '-')
    ->  parse_service_cron_args(Tail, clear, Id, Sched, Cmd, Mu, HasMu, AsJson,
            ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --cron-clear requires a service ID\x1b[0m\n'),
        halt(1)
    ).
parse_service_cron_args(['--max-unattended'|Rest], Mode, Sid, Sched, Cmd, _, _, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    !,
    (   Rest = [Val|Tail], Val \= ''
    ->  parse_service_cron_args(Tail, Mode, Sid, Sched, Cmd, Val, true, AsJson,
            ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --max-unattended requires an integer 1-100\x1b[0m\n'),
        halt(1)
    ).
parse_service_cron_args([Arg|Rest], Mode, Sid, Sched, Cmd, _, _, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    sub_atom(Arg, 0, 17, _, '--max-unattended='), !,
    sub_atom(Arg, 17, _, 0, Val),
    (   Val \= ''
    ->  parse_service_cron_args(Rest, Mode, Sid, Sched, Cmd, Val, true, AsJson,
            ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut)
    ;   write(user_error, '\x1b[31mError: --max-unattended requires an integer 1-100\x1b[0m\n'),
        halt(1)
    ).
parse_service_cron_args(['--json'|Rest], Mode, Sid, Sched, Cmd, Mu, HasMu, _,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    !,
    parse_service_cron_args(Rest, Mode, Sid, Sched, Cmd, Mu, HasMu, true,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut).
parse_service_cron_args([_|Rest], Mode, Sid, Sched, Cmd, Mu, HasMu, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut) :-
    parse_service_cron_args(Rest, Mode, Sid, Sched, Cmd, Mu, HasMu, AsJson,
        ModeOut, SidOut, SchedOut, CmdOut, MuOut, HasMuOut, AsJsonOut).

parse_service_domains_args([], Flag, WireKey, ServiceId, HasDomains, DomainsRaw, Flag, WireKey, ServiceId, HasDomains, DomainsRaw).
parse_service_domains_args([Opt|Rest], _, _, _, HasDomains, DomainsRaw, FlagOut, WireKeyOut, ServiceIdOut, HasDomainsOut, DomainsRawOut) :-
    memberchk(Opt, ['--add-domain', '--remove-domain', '--set-domains']), !,
    (   Rest = [Id|Tail], Id \= '', \+ sub_atom(Id, 0, 1, _, '-')
    ->  (   Opt = '--add-domain' -> WK = 'add'
        ;   Opt = '--remove-domain' -> WK = 'remove'
        ;   WK = 'custom_domains'
        ),
        parse_service_domains_args(Tail, Opt, WK, Id, HasDomains, DomainsRaw, FlagOut, WireKeyOut, ServiceIdOut, HasDomainsOut, DomainsRawOut)
    ;   format(user_error, '\x1b[31mError: ~w requires a service ID\x1b[0m~n', [Opt]),
        halt(1)
    ).
parse_service_domains_args(['--domains'|Rest], Flag, WireKey, ServiceId, _, _, FlagOut, WireKeyOut, ServiceIdOut, HasDomainsOut, DomainsRawOut) :-
    !,
    (   Rest = [Val|Tail]
    ->  parse_service_domains_args(Tail, Flag, WireKey, ServiceId, true, Val, FlagOut, WireKeyOut, ServiceIdOut, HasDomainsOut, DomainsRawOut)
    ;   write(user_error, '\x1b[31mError: --domains requires a value\x1b[0m\n'),
        halt(1)
    ).
parse_service_domains_args([_|Rest], Flag, WireKey, ServiceId, HasDomains, DomainsRaw, FlagOut, WireKeyOut, ServiceIdOut, HasDomainsOut, DomainsRawOut) :-
    parse_service_domains_args(Rest, Flag, WireKey, ServiceId, HasDomains, DomainsRaw, FlagOut, WireKeyOut, ServiceIdOut, HasDomainsOut, DomainsRawOut).

% Handle env action
handle_env_action('status', ServiceId, _, _) :- service_env_status(ServiceId).
handle_env_action('set', ServiceId, Envs, EnvFile) :- service_env_set(ServiceId, Envs, EnvFile).
handle_env_action('export', ServiceId, _, _) :- service_env_export(ServiceId).
handle_env_action('delete', ServiceId, _, _) :- service_env_delete(ServiceId).
handle_env_action(Action, _, _, _) :-
    format(user_error, 'Error: Unknown env action: ~w~n', [Action]),
    write(user_error, 'Usage: un.pro service env <status|set|export|delete> <service_id>\n'),
    halt(1).

% Parse env arguments for -e/--env and --env-file
parse_env_args([], Envs, EnvFile, Envs, EnvFile).
parse_env_args([Flag, EnvVal|Rest], Envs, EnvFile, EnvsOut, EnvFileOut) :-
    memberchk(Flag, ['-e', '--env']), !,
    (   Envs \= ''
    ->  format(atom(NewEnvs), '~w\\n~w', [Envs, EnvVal])
    ;   NewEnvs = EnvVal
    ),
    parse_env_args(Rest, NewEnvs, EnvFile, EnvsOut, EnvFileOut).
parse_env_args(['--env-file', EnvFileVal|Rest], Envs, _, EnvsOut, EnvFileOut) :-
    parse_env_args(Rest, Envs, EnvFileVal, EnvsOut, EnvFileOut).
parse_env_args([_|Rest], Envs, EnvFile, EnvsOut, EnvFileOut) :-
    parse_env_args(Rest, Envs, EnvFile, EnvsOut, EnvFileOut).

% Parse optional --bootstrap / --bootstrap-file / -f / --file flags after --redeploy ID
parse_redeploy_opts([], Bootstrap, BootstrapFile, InputFiles, Bootstrap, BootstrapFile, InputFiles).
parse_redeploy_opts(['--bootstrap', Val|Rest], _, BootstrapFile, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut) :- !,
    parse_redeploy_opts(Rest, Val, BootstrapFile, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut).
parse_redeploy_opts(['--bootstrap'], _, _, _, _, _, _) :- !,
    write(user_error, 'Error: --bootstrap requires a value\n'),
    halt(1).
parse_redeploy_opts(['--bootstrap-file', Val|Rest], Bootstrap, _, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut) :- !,
    parse_redeploy_opts(Rest, Bootstrap, Val, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut).
parse_redeploy_opts(['--bootstrap-file'], _, _, _, _, _, _) :- !,
    write(user_error, 'Error: --bootstrap-file requires a path\n'),
    halt(1).
parse_redeploy_opts([Flag, FilePath|Rest], Bootstrap, BootstrapFile, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut) :-
    memberchk(Flag, ['-f', '--file']), !,
    (   exists_file(FilePath)
    ->  append(InputFiles, [FilePath], NewInputFiles),
        parse_redeploy_opts(Rest, Bootstrap, BootstrapFile, NewInputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut)
    ;   format(user_error, 'Error: File not found: ~w~n', [FilePath]),
        halt(1)
    ).
parse_redeploy_opts([Flag], _, _, _, _, _, _) :-
    memberchk(Flag, ['-f', '--file']), !,
    write(user_error, 'Error: -f/--file requires a path\n'),
    halt(1).
parse_redeploy_opts([Flag, FilePath|Rest], Bootstrap, BootstrapFile, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    (   exists_file(FilePath)
    ->  append(InputFiles, [path(FilePath)], NewInputFiles),
        parse_redeploy_opts(Rest, Bootstrap, BootstrapFile, NewInputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut)
    ;   format(user_error, 'Error: File not found: ~w~n', [FilePath]),
        halt(1)
    ).
parse_redeploy_opts([Flag], _, _, _, _, _, _) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    write(user_error, 'Error: -F/--file-path requires a path\n'),
    halt(1).
parse_redeploy_opts([Arg|Rest], Bootstrap, BootstrapFile, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut) :-
    (   atom(Arg), atom_concat('--bootstrap=', BVal, Arg)
    ->  parse_redeploy_opts(Rest, BVal, BootstrapFile, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut)
    ;   atom(Arg), atom_concat('--bootstrap-file=', BFVal, Arg)
    ->  parse_redeploy_opts(Rest, Bootstrap, BFVal, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut)
    ;   atom(Arg), atom_concat('--file=', FVal, Arg)
    ->  (   exists_file(FVal)
        ->  append(InputFiles, [FVal], NewInputFiles),
            parse_redeploy_opts(Rest, Bootstrap, BootstrapFile, NewInputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut)
        ;   format(user_error, 'Error: File not found: ~w~n', [FVal]),
            halt(1)
        )
    ;   atom(Arg), atom_concat('--file-path=', FPVal, Arg)
    ->  (   exists_file(FPVal)
        ->  append(InputFiles, [path(FPVal)], NewInputFiles),
            parse_redeploy_opts(Rest, Bootstrap, BootstrapFile, NewInputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut)
        ;   format(user_error, 'Error: File not found: ~w~n', [FPVal]),
            halt(1)
        )
    ;   parse_redeploy_opts(Rest, Bootstrap, BootstrapFile, InputFiles, BootstrapOut, BootstrapFileOut, InputFilesOut)
    ).

% Parse service arguments
parse_service_args([], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, create, InputFiles) :-
    (   Name \= ''
    ->  service_create_with_vault(Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile)
    ;   write(user_error, 'Error: --name required for service creation\n'),
        halt(1)
    ).
parse_service_args([], _, _, _, _, _, InputFiles, _, _, Action, InputFiles) :-
    (   Action = list
    ->  service_list
    ;   write(user_error, 'Error: Use --list, --info, --logs, --tail, --freeze, --unfreeze, --destroy, --lock, --unlock, --redeploy, --execute, --resize, --name, or env\n'),
        halt(1)
    ).
parse_service_args(['--list'|_], _, _, _, _, _, _, _, _, _, _) :- !, service_list.
parse_service_args(['-l'|_], _, _, _, _, _, _, _, _, _, _) :- !, service_list.
parse_service_args(['--info', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, service_info(ServiceId).
parse_service_args(['--logs', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, service_logs(ServiceId).
parse_service_args(['--tail', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, or_halt(service_tail(ServiceId)).
parse_service_args(['--tail'], _, _, _, _, _, _, _, _, _, _) :- !,
    write(user_error, 'Error: --tail requires service ID\n'),
    halt(1).
parse_service_args(['--freeze', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, service_sleep(ServiceId).
parse_service_args(['--unfreeze', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, service_wake(ServiceId).
parse_service_args(['--destroy', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, or_halt(service_destroy(ServiceId)).
parse_service_args(['--lock', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, or_halt(service_lock(ServiceId)).
parse_service_args(['--unlock', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :- !, or_halt(service_unlock(ServiceId)).
parse_service_args(['--redeploy', ServiceId|Rest], _, _, Bootstrap, BootstrapFile, _, InputFiles, _, _, _, _) :- !,
    parse_redeploy_opts(Rest, Bootstrap, BootstrapFile, InputFiles, FinalBootstrap, FinalBootstrapFile, FinalInputFiles),
    or_halt(service_redeploy(ServiceId, FinalBootstrap, FinalBootstrapFile, FinalInputFiles)).
parse_service_args(['--redeploy'], _, _, _, _, _, _, _, _, _, _) :- !,
    write(user_error, 'Error: --redeploy requires service ID\n'),
    halt(1).
parse_service_args(['--resize', ServiceId, '--vcpu', VcpuAtom|_], _, _, _, _, _, _, _, _, _, _) :-
    atom_number(VcpuAtom, Vcpu),
    !,
    (   Vcpu >= 1, Vcpu =< 8
    ->  service_resize(ServiceId, Vcpu)
    ;   write(user_error, '\x1b[31mError: vCPU must be between 1 and 8\x1b[0m\n'),
        halt(1)
    ).
parse_service_args(['--resize', ServiceId, '-v', VcpuAtom|_], _, _, _, _, _, _, _, _, _, _) :-
    atom_number(VcpuAtom, Vcpu),
    !,
    (   Vcpu >= 1, Vcpu =< 8
    ->  service_resize(ServiceId, Vcpu)
    ;   write(user_error, '\x1b[31mError: vCPU must be between 1 and 8\x1b[0m\n'),
        halt(1)
    ).
parse_service_args(['--resize', _|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    write(user_error, '\x1b[31mError: --resize requires --vcpu or -v\x1b[0m\n'),
    halt(1).
parse_service_args(['--set-unfreeze-on-demand', ServiceId, EnabledAtom|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    downcase_atom(EnabledAtom, LowerEnabled),
    (   (LowerEnabled = 'true' ; LowerEnabled = '1')
    ->  service_set_unfreeze_on_demand(ServiceId, true)
    ;   (LowerEnabled = 'false' ; LowerEnabled = '0')
    ->  service_set_unfreeze_on_demand(ServiceId, false)
    ;   write(user_error, '\x1b[31mError: --set-unfreeze-on-demand requires true/false or 1/0\x1b[0m\n'),
        halt(1)
    ).
parse_service_args(['--set-unfreeze-on-demand'|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    write(user_error, '\x1b[31mError: --set-unfreeze-on-demand requires service ID and true|false\x1b[0m\n'),
    halt(1).
parse_service_args(['--show-freeze-page', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :-
    ServiceId \= '',
    \+ sub_atom(ServiceId, 0, 1, _, '-'), !,
    service_set_show_freeze_page(ServiceId, true).
parse_service_args(['--show-freeze-page'|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    write(user_error, '\x1b[31mError: --show-freeze-page requires a service ID\x1b[0m\n'),
    halt(1).
parse_service_args(['--no-show-freeze-page', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :-
    ServiceId \= '',
    \+ sub_atom(ServiceId, 0, 1, _, '-'), !,
    service_set_show_freeze_page(ServiceId, false).
parse_service_args(['--no-show-freeze-page'|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    write(user_error, '\x1b[31mError: --no-show-freeze-page requires a service ID\x1b[0m\n'),
    halt(1).
parse_service_args(['--auto-unfreeze', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :-
    ServiceId \= '',
    \+ sub_atom(ServiceId, 0, 1, _, '-'), !,
    service_set_unfreeze_on_demand(ServiceId, true).
parse_service_args(['--auto-unfreeze'|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    write(user_error, '\x1b[31mError: --auto-unfreeze requires a service ID\x1b[0m\n'),
    halt(1).
parse_service_args(['--no-auto-unfreeze', ServiceId|_], _, _, _, _, _, _, _, _, _, _) :-
    ServiceId \= '',
    \+ sub_atom(ServiceId, 0, 1, _, '-'), !,
    service_set_unfreeze_on_demand(ServiceId, false).
parse_service_args(['--no-auto-unfreeze'|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    write(user_error, '\x1b[31mError: --no-auto-unfreeze requires a service ID\x1b[0m\n'),
    halt(1).
parse_service_args(['--dump-bootstrap', ServiceId|Rest], _, _, _, _, _, _, _, _, _, _) :-
    !,
    (   Rest = ['--dump-file', DumpFile|_]
    ->  service_dump_bootstrap(ServiceId, DumpFile)
    ;   service_dump_bootstrap(ServiceId, '')
    ).
parse_service_args(['--execute', ServiceId, Command|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    service_execute(ServiceId, Command).
parse_service_args(['--execute'|_], _, _, _, _, _, _, _, _, _, _) :-
    !,
    write(user_error, 'Error: --execute requires ID and CMD\n'),
    halt(1).
parse_service_args(['--name', Name|Rest], _, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, _, InputFilesOut) :-
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, create, InputFilesOut).
parse_service_args(['--ports', PortsList|Rest], Name, _, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    parse_service_args(Rest, Name, PortsList, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut).
% --domains a.com,b.com -> "custom_domains": ["a.com","b.com"] (read by service_body_cmd via UN_DOMAINS)
parse_service_args(['--domains', Domains|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    setenv('UN_DOMAINS', Domains),
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut).
parse_service_args(['--unfreeze-on-demand'|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    !,
    setenv('UN_UOD', 'true'),
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut).
parse_service_args(['--bootstrap', BootstrapVal|Rest], Name, Ports, _, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    parse_service_args(Rest, Name, Ports, BootstrapVal, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut).
parse_service_args(['--bootstrap-file', BootstrapFileVal|Rest], Name, Ports, Bootstrap, _, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFileVal, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut).
parse_service_args(['--type', Type|Rest], Name, Ports, Bootstrap, BootstrapFile, _, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, Type, InputFiles, Envs, EnvFile, Action, InputFilesOut).
parse_service_args([Flag], _, _, _, _, _, _, _, _, _, _) :-
    memberchk(Flag, ['-v', '--vcpu']), !,
    write(user_error, 'Error: --vcpu requires a value\n'),
    halt(1).
parse_service_args([Flag, VcpuAtom|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    memberchk(Flag, ['-v', '--vcpu']), !,
    set_vcpu_env(VcpuAtom),
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut).
parse_service_args([Flag, EnvVal|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    memberchk(Flag, ['-e', '--env']), !,
    (   Envs \= ''
    ->  format(atom(NewEnvs), '~w\\n~w', [Envs, EnvVal])
    ;   NewEnvs = EnvVal
    ),
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, NewEnvs, EnvFile, Action, InputFilesOut).
parse_service_args(['--env-file', EnvFileVal|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, _, Action, InputFilesOut) :-
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFileVal, Action, InputFilesOut).
parse_service_args([Flag], _, _, _, _, _, _, _, _, _, _) :-
    memberchk(Flag, ['-f', '--file']), !,
    write(user_error, 'Error: -f/--file requires a path\n'),
    halt(1).
parse_service_args([Flag, FilePath|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    memberchk(Flag, ['-f', '--file']), !,
    (   exists_file(FilePath)
    ->  append(InputFiles, [FilePath], NewInputFiles),
        parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, NewInputFiles, Envs, EnvFile, Action, InputFilesOut)
    ;   format(user_error, 'Error: File not found: ~w~n', [FilePath]),
        halt(1)
    ).
parse_service_args([Flag], _, _, _, _, _, _, _, _, _, _) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    write(user_error, 'Error: -F/--file-path requires a path\n'),
    halt(1).
parse_service_args([Flag, FilePath|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    memberchk(Flag, ['-F', '--file-path']), !,
    (   exists_file(FilePath)
    ->  append(InputFiles, [path(FilePath)], NewInputFiles),
        parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, NewInputFiles, Envs, EnvFile, Action, InputFilesOut)
    ;   format(user_error, 'Error: File not found: ~w~n', [FilePath]),
        halt(1)
    ).
parse_service_args([_|Rest], Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut) :-
    parse_service_args(Rest, Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile, Action, InputFilesOut).

% Execute service action (not used, but kept for structure)
execute_service_action(_, _).

% Snapshot a session or service: --snapshot ID [--snapshot-name NAME] [--hot].
% --hot takes a live snapshot without freezing ("hot": true). Kind is
% sessions or services; every value reaches bash through UN_* env vars.
snapshot_create(Kind, Id, Opts) :-
    get_secret_key(SecretKey),
    set_path_id(Id),
    (   memberchk('--hot', Opts) -> Hot = 'true' ; Hot = 'false' ),
    (   append(_, ['--snapshot-name', SnapName|_], Opts) -> true ; SnapName = '' ),
    un_env(['UN_KIND'=Kind, 'UN_HOT'=Hot, 'UN_SNAP_NAME'=SnapName]),
    format(atom(Cmd),
        'BODY=$(jq -cn \'{"hot": (env.UN_HOT == "true")} + (if env.UN_SNAP_NAME != "" then {name: env.UN_SNAP_NAME} else {} end)\') || exit 1; TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/$UN_KIND/$UN_ID/snapshot:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); R=$(curl -s -X POST "$UN_API/$UN_KIND/$UN_ID/snapshot" -H "Content-Type: application/json" --un-auth --un-body "$BODY") || exit 1; printf "%s\\n" "$R" | jq . || exit 1; printf "%s\\n" "$R" | jq -e ".snapshot_id // .id" >/dev/null || exit 1; echo -e "\\x1b[32mSnapshot created\\x1b[0m"',
        []),
    signed_shell(SecretKey, Cmd, Status),
    Status =:= 0.

% Service create with auto-vault
service_create_with_vault(Name, Ports, Bootstrap, BootstrapFile, ServiceType, InputFiles, Envs, EnvFile) :-
    get_secret_key(SecretKey),
    service_body_env(Name, Ports, Bootstrap, BootstrapFile, ServiceType),
    service_body_cmd(BodyCmd),
    un_env(['UN_ENVS'=Envs, 'UN_ENV_FILE'=EnvFile]),
    % Build file arguments for bash script
    build_file_args(InputFiles, FileArgs),
    format(atom(Cmd),
        'echo -e "\\x1b[33mCreating service...\\x1b[0m"; INPUT_FILES=""; ~w ~w TIMESTAMP=$(date +%s); MESSAGE="$TIMESTAMP:POST:/services:$BODY"; SIGNATURE=$(hmac "$UN_SK" "$MESSAGE"); RESP=$(curl -s -X POST "$UN_API/services" -H "Content-Type: application/json" --un-auth --un-body "$BODY"); SVC_ID=$(echo "$RESP" | jq -r ".service_id // .id // empty"); case $SVC_ID in *[!A-Za-z0-9._-]*|*..*) echo "Error: invalid service id in response" >&2; exit 1 ;; esac; if [ -n "$SVC_ID" ]; then echo -e "\\x1b[32m$SVC_ID created\\x1b[0m"; ENV_CONTENT=""; ENV_LINES="$UN_ENVS"; if [ -n "$ENV_LINES" ]; then ENV_CONTENT="$ENV_LINES"; fi; ENV_FILE="$UN_ENV_FILE"; if [ -n "$ENV_FILE" ] && [ -f "$ENV_FILE" ]; then while IFS= read -r line || [ -n "$line" ]; do case "$line" in "#"*|"") continue ;; esac; if [ -n "$ENV_CONTENT" ]; then ENV_CONTENT="$ENV_CONTENT\\n"; fi; ENV_CONTENT="$ENV_CONTENT$line"; done < "$ENV_FILE"; fi; if [ -n "$ENV_CONTENT" ]; then TS2=$(date +%s); SIG2=$(hmac "$UN_SK" "$TS2:PUT:/services/$SVC_ID/env:$ENV_CONTENT"); UNSB_TS="$TS2" UNSB_SIG="$SIG2" curl -s -X PUT "$UN_API/services/$SVC_ID/env" --un-auth -H "Content-Type: text/plain" --un-body "$ENV_CONTENT" >/dev/null && echo -e "\\x1b[32mVault configured\\x1b[0m"; fi; else echo "$RESP" | jq .; fi',
        [FileArgs, BodyCmd]),
    signed_shell(SecretKey, Cmd, 0).

% Global --os OS / --os=OS (linux | freebsd, case-insensitive). Strips our
% flag from the front of Args; TargetOs is '' when not given. Invalid or
% missing values exit 1 before any credential lookup or request.
parse_os_flag(['--os'], _, _) :- !,
    write(user_error, 'Error: --os requires a value: linux or freebsd\n'),
    halt(1).
parse_os_flag(['--os', Value|Rest], Rest, TargetOs) :- !,
    normalize_os(Value, TargetOs).
parse_os_flag([Arg|Rest], Rest, TargetOs) :-
    atom(Arg), atom_concat('--os=', Value, Arg), !,
    normalize_os(Value, TargetOs).
parse_os_flag(Args, Args, '').

normalize_os(Value, TargetOs) :-
    downcase_atom(Value, Lower),
    (   memberchk(Lower, [linux, freebsd])
    ->  TargetOs = Lower
    ;   format(user_error, 'Error: invalid --os \'~w\' (expected linux or freebsd)~n', [Value]),
        halt(1)
    ).

% Global -n MODE / --network MODE / --network=MODE (zerotrust | semitrusted).
% Preserves `paas` args (where -n means --lines) and `-s LANG CODE` inline code.
strip_network_flag([], [], '').
strip_network_flag(['paas'|T], ['paas'|T], '') :- !.
strip_network_flag([F, L, C|T], [F, L, C|R], Net) :-
    memberchk(F, ['-s', '--shell']), !,
    strip_network_flag(T, R, Net).
strip_network_flag([F], _, _) :-
    memberchk(F, ['-n', '--network']), !,
    write(user_error, 'Error: -n/--network requires a value: zerotrust or semitrusted\n'),
    halt(1).
strip_network_flag([F, Value|T], R, Net) :-
    memberchk(F, ['-n', '--network']), !,
    normalize_network(Value, N1),
    strip_network_flag(T, R, N2),
    (   N2 == '' -> Net = N1 ; Net = N2 ).
strip_network_flag([Arg|T], R, Net) :-
    atom(Arg), atom_concat('--network=', Value, Arg), !,
    normalize_network(Value, N1),
    strip_network_flag(T, R, N2),
    (   N2 == '' -> Net = N1 ; Net = N2 ).
strip_network_flag([A|T], [A|R], Net) :-
    strip_network_flag(T, R, Net).

normalize_network(Value, Net) :-
    (   memberchk(Value, [zerotrust, semitrusted])
    ->  Net = Value
    ;   format(user_error, 'Error: invalid network mode \'~w\' (expected zerotrust or semitrusted)~n', [Value]),
        halt(1)
    ).

% Global --account N / --account=N at any position (preserves -s LANG CODE).
all_digits([]).
all_digits([C|Cs]) :-
    C >= 48,
    C =< 57,
    all_digits(Cs).

parse_account_index(NStr, N) :-
    (   atom(NStr),
        atom_codes(NStr, Codes),
        Codes \= [],
        all_digits(Codes),
        atom_number(NStr, N),
        integer(N),
        N >= 0
    ->  true
    ;   format(user_error, 'Error: --account requires a non-negative integer, got: ~w~n', [NStr]),
        halt(1)
    ).

strip_account_flag([], [], -1).
strip_account_flag([F, L, C|T], [F, L, C|R], Acc) :-
    memberchk(F, ['-s', '--shell']), !,
    strip_account_flag(T, R, Acc).
strip_account_flag(['--account'], _, _) :- !,
    write(user_error, 'Error: --account requires a non-negative integer\n'),
    halt(1).
strip_account_flag(['--account', NStr|T], R, Acc) :- !,
    parse_account_index(NStr, N1),
    strip_account_flag(T, R, N2),
    (   N2 >= 0 -> Acc = N2 ; Acc = N1 ).
strip_account_flag([Arg|T], R, Acc) :-
    atom(Arg), atom_concat('--account=', NStr, Arg), !,
    parse_account_index(NStr, N1),
    strip_account_flag(T, R, N2),
    (   N2 >= 0 -> Acc = N2 ; Acc = N1 ).
strip_account_flag([A|T], [A|R], Acc) :-
    strip_account_flag(T, R, Acc).

% Main program
main(Argv) :-
    % Initialize account_index global to -1 (not set)
    nb_setval(account_index, -1),
    nb_setval(exec_input_files, []),
    api_base(ApiBase),
    setenv('UN_API', ApiBase),

    % Parse --account N / --account=N global flag at any position
    strip_account_flag(Argv, ActualArgv0, AccountIdx),
    nb_setval(account_index, AccountIdx),

    % Parse --os OS / --os=OS global flag; our bash flows read it as UN_OS
    parse_os_flag(ActualArgv0, ActualArgv1, TargetOs),
    setenv('UN_OS', TargetOs),
    % Parse -n / --network MODE (zerotrust | semitrusted); bash flows read UN_NETWORK
    strip_network_flag(ActualArgv1, ActualArgv, NetMode),
    setenv('UN_NETWORK', NetMode),
    setenv('UN_VCPU', ''),
    setenv('UN_MULTIPLEXER', ''),
    setenv('UN_ASYNC', '0'),

    % Check arguments
    (   ActualArgv = []
    ->  write(user_error, 'Usage: un.pro [options] <source_file>\n'),
        write(user_error, '       un.pro [options] -s LANG \'CODE\'\n'),
        write(user_error, '  -a, --artifacts     Return and save artifacts from /tmp/artifacts/\n'),
        write(user_error, '  -o, --output DIR    Artifact output directory (implies -a, default .)\n'),
        write(user_error, '       un.pro session [options]\n'),
        write(user_error, '       un.pro service [options]\n'),
        write(user_error, '       un.pro snapshot [options]\n'),
        write(user_error, '       un.pro image [options]\n'),
        write(user_error, '       un.pro languages [--json]\n'),
        write(user_error, '       un.pro key [options]\n'),
        write(user_error, '       un.pro key --buy-credit (buy credit)\n'),
        write(user_error, '       un.pro key --rotate [--otp CODE]\n'),
        write(user_error, '       un.pro paas logs [options]\n'),
        write(user_error, '\n'),
        write(user_error, 'Commands:\n'),
        write(user_error, '  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)\n'),
        write(user_error, '\n'),
        write(user_error, 'Global options:\n'),
        write(user_error, '  --os OS             Target OS: linux (default) or freebsd (execute, session, service)\n'),
        write(user_error, '  -n, --network MODE  Network mode: zerotrust or semitrusted (execute, session, service)\n'),
        write(user_error, '\n'),
        write(user_error, 'Service domain options:\n'),
        write(user_error, '  --add-domain ID --domains DOMAINS     Add custom domains\n'),
        write(user_error, '  --remove-domain ID --domains DOMAINS  Remove custom domains\n'),
        write(user_error, '  --set-domains ID --domains DOMAINS    Replace all custom domains\n'),
        write(user_error, '  --show-freeze-page ID                 Show freeze page when frozen\n'),
        write(user_error, '  --no-show-freeze-page ID              Hide freeze page when frozen\n'),
        write(user_error, '  --fork ID                             Fork service (--name, --ports, -v/--vcpu, -n/--network, --no-start, --json)\n'),
        write(user_error, '  --no-start                            Create forked service without starting it (with --fork)\n'),
        write(user_error, '  --cron ID                             Show service cron schedule (optional: --json)\n'),
        write(user_error, '  --cron-set ID SCHEDULE COMMAND        Set service cron entry (--max-unattended N, --json)\n'),
        write(user_error, '  --cron-sync ID                        Sync crontab from service (--max-unattended N, --json)\n'),
        write(user_error, '  --cron-clear ID                       Clear service cron schedule (optional: --json)\n'),
        write(user_error, '  --max-unattended N                    Max consecutive unattended cron wakes 1-100\n'),
        write(user_error, '  --json                                Output raw JSON response\n'),
        write(user_error, '  --auto-unfreeze ID                    Enable auto-unfreeze on HTTP request\n'),
        write(user_error, '  --no-auto-unfreeze ID                 Disable auto-unfreeze on HTTP request\n'),
        write(user_error, '\n'),
        write(user_error, 'Snapshot options:\n'),
        write(user_error, '  --list, -l          List all snapshots\n'),
        write(user_error, '  --info ID           Get snapshot details\n'),
        write(user_error, '  --delete ID         Delete a snapshot\n'),
        write(user_error, '  --lock ID           Lock snapshot\n'),
        write(user_error, '  --unlock ID         Unlock snapshot\n'),
        write(user_error, '  --restore ID        Restore from snapshot\n'),
        write(user_error, '  --clone ID          Clone snapshot (--type required)\n'),
        write(user_error, '  --type TYPE         Clone type: session or service\n'),
        write(user_error, '  --name NAME         Name for cloned resource\n'),
        write(user_error, '  --shell SHELL       Shell for cloned session\n'),
        write(user_error, '  --ports PORTS       Ports for cloned service\n'),
        write(user_error, '\n'),
        write(user_error, 'Image options:\n'),
        write(user_error, '  --list, -l          List all images\n'),
        write(user_error, '  --info ID           Get image details\n'),
        write(user_error, '  --delete ID         Delete an image\n'),
        write(user_error, '  --lock ID           Lock image\n'),
        write(user_error, '  --unlock ID         Unlock image\n'),
        write(user_error, '  --publish ID --source-type TYPE  Publish image\n'),
        write(user_error, '      [--name NAME] [--description TEXT]  Optional image name/description\n'),
        write(user_error, '  --visibility ID MODE Set visibility\n'),
        write(user_error, '  --spawn ID          Spawn service from image\n'),
        write(user_error, '  --clone ID          Clone an image\n'),
        write(user_error, '  --owned             List images you own\n'),
        write(user_error, '  --shared            List images shared with you\n'),
        write(user_error, '  --public            List public images\n'),
        write(user_error, '  --grant ID KEY      Grant API key access to image\n'),
        write(user_error, '  --revoke ID KEY     Revoke API key access to image\n'),
        write(user_error, '  --trusted ID        List API keys trusted on image\n'),
        write(user_error, '  --transfer ID KEY   Transfer image ownership to API key\n'),
        write(user_error, '  --name NAME         Name for spawned/cloned\n'),
        write(user_error, '  --ports PORTS       Ports for spawned service\n'),
        halt(1)
    ;   true
    ),

    % Parse subcommands
    (   ActualArgv = ['session'|Rest]
    ->  handle_session(Rest)
    ;   ActualArgv = ['service'|Rest]
    ->  handle_service(Rest)
    ;   ActualArgv = ['snapshot'|Rest]
    ->  handle_snapshot(Rest)
    ;   ActualArgv = ['image'|Rest]
    ->  handle_image(Rest)
    ;   ActualArgv = ['jobs'|Rest]
    ->  handle_jobs(Rest)
    ;   ActualArgv = ['languages'|Rest]
    ->  handle_languages(Rest)
    ;   ActualArgv = ['key'|Rest]
    ->  handle_key(Rest)
    ;   ActualArgv = ['paas'|Rest]
    ->  handle_paas(Rest)
    ;   setenv('UN_ARTIFACTS', '0'),
        setenv('UN_OUT_DIR', '.'),
        parse_exec_flags(ActualArgv, ExecArgv),
        (   ExecArgv = ['-s', Language, Code|_]
        ->  execute_inline(Language, Code)
        ;   ExecArgv = ['--shell', Language, Code|_]
        ->  execute_inline(Language, Code)
        ;   ExecArgv = [Filename|_]
        ->  execute_file(Filename)
        ;   write(user_error, 'Error: Invalid arguments\n'),
            halt(1)
        )
    ).

% =============================================================================
% paas logs: platform logs from our portal (partner keys with log access).
% GET {UNSANDBOX_PORTAL_URL}/logs/{all|api|portal|pool/NODE}[/stream]; our
% HMAC signs "ts:GET:path:" (path only, no query). Every option reaches bash
% as a UN_* environment variable, never as script text.
% =============================================================================

paas_usage :-
    write(user_error, 'Usage: un.pro paas <command> [options]\n\n'),
    write(user_error, 'Commands:\n'),
    write(user_error, '  logs    Fetch or stream production logs\n\n'),
    write(user_error, 'Run \'un.pro paas <command> -h\' for help on a specific command.\n').

paas_logs_help :-
    forall(member(Line, [
        'Usage: un.pro paas logs [options]',
        '',
        'Fetch or stream PaaS production logs.',
        '',
        'Sources:',
        '  --all              All sources (default)',
        '  --api              API server logs',
        '  --portal           Portal server logs',
        '  --pool NODE        Pool node logs (e.g., cammy, ai)',
        '  --source SOURCE    Source string (api, portal, pool/cammy, all)',
        '',
        'Options:',
        '  --lines N, -n N    Number of lines (default: 100, max: 10000)',
        '  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)',
        '  --grep PATTERN     Filter log lines by pattern',
        '  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit',
        '  --follow, -f       Follow logs in real-time (Ctrl+C to stop)',
        '  --json             Output raw JSON response',
        '  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)',
        '  -p KEY             Public key',
        '  -k KEY             Secret key',
        '  -h                 Show this help',
        '',
        'Requires a partner API key with log access enabled.'
    ]), format(user_error, '~w~n', [Line])).

handle_paas([]) :- !,
    paas_usage,
    halt(1).
handle_paas(['logs'|Args]) :- !,
    paas_logs(Args).
handle_paas([Cmd|_]) :-
    format(user_error, 'Error: Unknown paas command \'~w\'~n', [Cmd]),
    write(user_error, 'Run \'un.pro paas\' for available commands.\n'),
    halt(1).

% Options taking a value, and switches; later flags win (newest first in Opts)
paas_value_flag('-p', pk).
paas_value_flag('-k', sk).
paas_value_flag('--source', src).
paas_value_flag('--pool', pool).
paas_value_flag('--lines', lines).
paas_value_flag('-n', lines).
paas_value_flag('--since', since).
paas_value_flag('--grep', grep).
paas_value_flag('--level', level).
paas_value_flag('-l', level).
paas_value_flag('--cursor-file', cursor).

paas_switch('--all', src=all).
paas_switch('--api', src=api).
paas_switch('--portal', src=portal).
paas_switch('--follow', follow='1').
paas_switch('-f', follow='1').
paas_switch('--json', json='1').
paas_switch('-h', help='1').
paas_switch('--help', help='1').

paas_logs_args([], Opts, Opts).
paas_logs_args([Flag, Value|Rest], Acc, Opts) :-
    paas_value_flag(Flag, Key), !,
    (   Key == pool
    ->  atom_concat('pool/', Value, Src), Opt = (src=Src)
    ;   Opt = (Key=Value)
    ),
    paas_logs_args(Rest, [Opt|Acc], Opts).
paas_logs_args([Flag|Rest], Acc, Opts) :-
    paas_switch(Flag, Opt), !,
    paas_logs_args(Rest, [Opt|Acc], Opts).
paas_logs_args([Arg|Rest], Acc, Opts) :-
    % --cursor-file=PATH (an empty PATH keeps our default cursor)
    atom_concat('--cursor-file=', Path, Arg), !,
    paas_logs_args(Rest, [cursor=Path|Acc], Opts).
paas_logs_args([Arg|Rest], Acc, Opts) :-
    % a bare word is our source (paas logs api); unknown flags are ignored
    (   sub_atom(Arg, 0, 1, _, '-')
    ->  Acc1 = Acc
    ;   Acc1 = [src=Arg|Acc]
    ),
    paas_logs_args(Rest, Acc1, Opts).

paas_opt(Key, Opts, Default, Value) :-
    (   memberchk(Key=V0, Opts) -> Value = V0 ; Value = Default ).

paas_logs(Args) :-
    paas_logs_args(Args, [], Opts),
    (   memberchk(help=_, Opts)
    ->  paas_logs_help,
        halt(0)
    ;   true
    ),
    (   memberchk(pk=PublicKey, Opts) -> true ; get_public_key(PublicKey) ),
    (   memberchk(sk=SecretKey, Opts) -> true ; get_secret_key(SecretKey) ),
    (   SecretKey == ''
    ->  write(user_error, 'Error: API credentials required (UNSANDBOX_SECRET_KEY, -k KEY, or ~/.unsandbox/accounts.csv)\n'),
        halt(1)
    ;   true
    ),
    paas_opt(src, Opts, all, Src),
    paas_opt(lines, Opts, '100', Lines),
    paas_opt(since, Opts, '', Since),
    paas_opt(grep, Opts, '', Grep),
    paas_opt(level, Opts, '', Level),
    paas_opt(json, Opts, '0', Json),
    paas_opt(follow, Opts, '0', Follow),
    paas_opt(cursor, Opts, '', Cursor),
    un_env(['UN_PK'=PublicKey, 'UN_SK'=SecretKey, 'UN_SRC'=Src, 'UN_LINES'=Lines,
            'UN_SINCE'=Since, 'UN_GREP'=Grep, 'UN_LEVEL'=Level, 'UN_JSON'=Json,
            'UN_FOLLOW'=Follow, 'UN_CURSOR'=Cursor]),
    hmac_prelude(Prelude),
    paas_logs_script(Body),
    atomic_list_concat([Prelude, 'un_sign() { hmac "$UN_SK" "$1"; }', Body], '\n', Script),
    process_create(path(bash), ['-c', Script],
                   [stdin(std), stdout(std), stderr(std), process(Pid)]),
    process_wait(Pid, Status),
    (   Status = exit(Code) -> halt(Code) ; halt(1) ).

% Batch: one signed GET (30s connect, 120s total), cursor written atomically
% (0600, temp + rename, symlinks refused) after a 200. Follow: SSE with a
% fresh signature per connection, 120s idle detection (no overall max-time),
% reconnect backoff 2s doubling to 30s, since / since_id resume.
paas_logs_script(Script) :-
    atomic_list_concat([
    'PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while [ "${PB%/}" != "$PB" ]; do PB=${PB%/}; done',
    'DASH=$(printf \'\\342\\200\\224\'); UN_SRC=${UN_SRC:-all}',
    'case $UN_SRC in',
    '  all|api|portal) ;;',
    '  pool/*) N=${UN_SRC#pool/}; case $N in \'\'|.|..|*[!A-Za-z0-9._-]*) echo "Error: Invalid log source: $UN_SRC" >&2; exit 1 ;; esac ;;',
    '  *) echo "Error: Invalid log source: $UN_SRC" >&2; exit 1 ;;',
    'esac',
    'N=0; if [[ $UN_LINES =~ ^[[:space:]]*(-?)([0-9]{1,9}) ]]; then N=$((10#${BASH_REMATCH[2]})); [ -n "${BASH_REMATCH[1]}" ] && N=$((-N)); fi',
    '[ -z "$UN_LINES" ] && N=100; [ "$N" -lt 1 ] && N=1; [ "$N" -gt 10000 ] && N=10000; UN_LINES=$N',
    'CUR=$UN_CURSOR; [ -z "$CUR" ] && [ -n "$HOME" ] && CUR="$HOME/.unsandbox/paas_log_cursor"',
    'if [ -z "$UN_SINCE" ]; then UN_SINCE=5m; T0=; [ -n "$CUR" ] && [ ! -L "$CUR" ] && [ -f "$CUR" ] && T0=$(head -n1 -- "$CUR" 2>/dev/null)',
    '  case $T0 in \'\'|*[!0-9]*) ;; *) if [ "${#T0}" -le 12 ] && [ "$T0" -gt 0 ]; then A=$(( $(date +%s) - T0 )); [ "$A" -lt 5 ] && A=5; UN_SINCE=${A}s; fi ;; esac',
    'fi',
    'ue() { local LC_ALL=C s=$1 o= c i; for ((i=0;i<${#s};i++)); do c=${s:i:1}; case $c in [a-zA-Z0-9.~_-]) o+=$c ;; *) printf -v c \'%%%02X\' "\'$c"; o+=$c ;; esac; done; printf %s "$o"; }',
    'qa() { [ -n "$2" ] && Q="$Q${Q:+&}$1=$(ue "$2")"; return 0; }',
    'wcur() { local d t; [ -n "$CUR" ] || return 0; d=$(dirname -- "$CUR"); [ -z "$UN_CURSOR" ] && { mkdir -p -- "$d" && chmod 700 -- "$d"; } 2>/dev/null',
    '  [ -L "$CUR" ] && return 0; t=$(mktemp "$d/.paas_log_cursor.XXXXXX" 2>/dev/null) || return 0',
    '  { chmod 600 -- "$t" && date +%s > "$t" && mv -f -- "$t" "$CUR"; } 2>/dev/null || rm -f -- "$t"; return 0; }',
    'st() { awk \'substr($1,1,5)=="HTTP/"{c=$2} END{print c+0}\' "$1" 2>/dev/null; }',
    'credit() { jq -e \'(.error // "") as $e | (["credit_required","out_of_credit","payment_required","insufficient_credit"] | index([$e])) or ((.buy_credit_url // (.fund | objects | .card_url) // .topup_url // "") | tostring | length > 0)\' "$1" >/dev/null 2>&1; }',
    'herr() { local e m ra; e=$(jq -r \'.error // empty\' "$2" 2>/dev/null); m=$(jq -r \'.message // .error // empty\' "$2" 2>/dev/null)',
    '  case $1 in',
    '    401) echo "Error: HTTP 401 $DASH authentication failed${m:+ ($m)}" >&2 ;;',
    '    402) echo "Error: HTTP 402 $DASH payment required${m:+: $m}" >&2; echo "Visit $PB/buy-credit to add credit" >&2 ;;',
    '    403) if credit "$2"; then echo "Error: HTTP 403 $DASH ${m:-credit required}" >&2; echo "Visit $PB/buy-credit to add credit" >&2',
    '         else echo "Error: HTTP 403 $DASH forbidden (log access not enabled for this key)" >&2; fi ;;',
    '    429) ra=$(awk \'tolower($1)=="retry-after:"{v=$2} END{print v}\' "$3" 2>/dev/null | tr -dc 0-9)',
    '         echo "Error: HTTP 429 $DASH rate limited, retry later${ra:+ (Retry-After: ${ra}s)}" >&2 ;;',
    '    0) echo "Error: Network error fetching logs" >&2 ;;',
    '    *) echo "Error: HTTP $1${e:+ $DASH $e}" >&2 ;;',
    '  esac; }',
    'fmt() { jq -r \'if type == "object" then (if .source != null then ((.source | tostring) as $s | $s + ((" " * (12 - ($s | length))) // "") + " " + (.line // "" | tostring)) else (.line // "" | tostring) end) elif type == "string" then . else tostring end\'; }',
    'pg() { local p=$1 q=$2 o=$3 h=$4 ts sig; shift 4; ts=$(date +%s); sig=$(un_sign "$ts:GET:$p:")',
    '  command curl -s --connect-timeout 30 "$@" -D "$h" -o "$o" -K - "$PB$p${q:+?$q}" < <(un_hcfg "Authorization: Bearer $UN_PK" "X-Timestamp: $ts" "X-Signature: $sig"); }',
    'TD=$(umask 077; mktemp -d) || exit 1; trap \'rm -rf "$TD"\' EXIT',
    'if [ "$UN_FOLLOW" != 1 ]; then',
    '  Q=; qa lines "$UN_LINES"; qa since "$UN_SINCE"; qa grep "$UN_GREP"; qa level "$UN_LEVEL"',
    '  pg "/logs/$UN_SRC" "$Q" "$TD/b" "$TD/h" --max-time 120 || { echo "Error: Network error fetching logs" >&2; exit 1; }',
    '  C=$(st "$TD/h"); [ "$C" = 200 ] || { herr "$C" "$TD/b" "$TD/h"; exit 1; }',
    '  wcur',
    '  if [ "$UN_JSON" = 1 ]; then cat "$TD/b"; echo; exit 0; fi',
    '  jq -e \'.lines | type == "array"\' "$TD/b" >/dev/null 2>&1 || { echo "Error: Invalid response format" >&2; exit 1; }',
    '  jq -c \'.lines[]\' "$TD/b" | fmt; exit 0',
    'fi',
    'echo "Streaming $UN_SRC logs... (Ctrl+C to stop)" >&2',
    'trap \'rm -rf "$TD"; wcur; echo >&2; echo "Stream stopped." >&2; exit 0\' INT TERM',
    'DL=2; LR=0; SID=; RC=0',
    'while :; do',
    '  Q=; qa grep "$UN_GREP"; qa level "$UN_LEVEL"',
    '  if [ "$RC" = 1 ] && [ "$LR" -gt 0 ]; then G=$(( $(date +%s) - LR + 5 )); [ "$G" -lt 10 ] && G=10; qa since "${G}s"; fi',
    '  [ "$RC" = 1 ] && qa since_id "$SID"',
    '  : > "$TD/h"; : > "$TD/b"; rm -f "$TD/l" "$TD/i"; T0=$(date +%s)',
    '  pg "/logs/$UN_SRC/stream" "$Q" - "$TD/h" -N --http1.1 -y 120 -Y 1 -H "Accept: text/event-stream" ${SID:+-H "Last-Event-ID: $SID"} | while IFS= read -r L; do',
    '    L=${L%$\'\\r\'}',
    '    case $L in',
    '      id:*) L=${L#id:}; printf %s "${L# }" | tr -cd \'A-Za-z0-9._:-\' > "$TD/i"; continue ;;',
    '      data:*) D=${L#data:}; D=${D# } ;;',
    '      "{"*) printf \'%s\\n\' "$L" > "$TD/b"; continue ;;',
    '      *) continue ;;',
    '    esac',
    '    [ "$D" = :keepalive ] && continue',
    '    date +%s > "$TD/l"',
    '    if printf %s "$D" | jq -e \'type == "object"\' >/dev/null 2>&1; then printf %s "$D" | jq -c \'select(has("line"))\' | fmt',
    '    else printf \'%s\\n\' "$D"; fi',
    '  done',
    '  [ -s "$TD/l" ] && LR=$(cat "$TD/l"); [ -s "$TD/i" ] && SID=$(cat "$TD/i")',
    '  C=$(st "$TD/h"); [ $(( $(date +%s) - T0 )) -gt 30 ] && DL=2',
    '  case $C in',
    '    0|200|429|5??) ;;',
    '    401) echo "Error: HTTP 401 (auth failed)" >&2; exit 1 ;;',
    '    403) if [ -s "$TD/b" ] && credit "$TD/b"; then herr 403 "$TD/b" "$TD/h"; else echo "Error: HTTP 403 (auth failed)" >&2; fi; exit 1 ;;',
    '    *) herr "$C" "$TD/b" "$TD/h"; exit 1 ;;',
    '  esac',
    '  sleep "$DL"; DL=$((DL * 2)); [ "$DL" -gt 30 ] && DL=30; RC=1',
    'done'
    ], '\n', Script).

% =============================================================================
% Snapshot handlers
% =============================================================================

handle_snapshot(Args) :-
    get_secret_key(SecretKey),
    handle_snapshot_cmd(Args, SecretKey).

handle_snapshot_cmd(['--list'|_], SecretKey) :- !,
    atomic_list_concat([
        'TS=$(date +%s); ',
        'SIG=$(hmac "$UN_SK" "$TS:GET:/snapshots:"); ',
        'UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -X GET "$UN_API/snapshots" ',
        '--un-auth | jq .'
    ], Cmd),
    signed_shell(SecretKey, Cmd).

handle_snapshot_cmd(['-l'|_], SecretKey) :- !,
    handle_snapshot_cmd(['--list'], SecretKey).

handle_snapshot_cmd(['--info', Id|_], SecretKey) :- !,
    set_path_id(Id),
    atomic_list_concat([
        'TS=$(date +%s); ',
        'SIG=$(hmac "$UN_SK" "$TS:GET:/snapshots/$UN_ID:"); ',
        'UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -X GET "$UN_API/snapshots/$UN_ID" ',
        '--un-auth | jq .'
    ], Cmd),
    signed_shell(SecretKey, Cmd).

handle_snapshot_cmd(['--delete', Id|_], SecretKey) :- !,
    set_path_id(Id),
    atomic_list_concat([
        'TS=$(date +%s); ',
        'SIG=$(hmac "$UN_SK" "$TS:DELETE:/snapshots/$UN_ID:"); ',
        'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -w "\\n%{http_code}" -X DELETE "$UN_API/snapshots/$UN_ID" ',
        '--un-auth); ',
        'HTTP_CODE=$(echo "$RESP" | tail -1); ',
        'BODY=$(echo "$RESP" | head -n -1); ',
        'if [ "$HTTP_CODE" = "428" ]; then ',
        'CHALLENGE_ID=$(echo "$BODY" | jq -r ".challenge_id // empty" 2>/dev/null); ',
        'echo -e "\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m" >&2; ',
        'if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; re-run interactively" >&2; exit 1; fi; echo -n "Enter OTP: " >&2; OTP=; { read -r OTP </dev/tty; } 2>/dev/null || read -r OTP; ',
        'if [ -z "$OTP" ]; then echo -e "\\x1b[31mError: Operation cancelled\\x1b[0m" >&2; exit 1; fi; ',
        'TS2=$(date +%s); ',
        'SIG2=$(hmac "$UN_SK" "$TS2:DELETE:/snapshots/$UN_ID:"); ',
        'RESP2=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" curl -s -w "\\n%{http_code}" -X DELETE "$UN_API/snapshots/$UN_ID" ',
        '--un-auth ',
        '--un-sudo "$OTP" "$CHALLENGE_ID"); ',
        'HTTP2=$(echo "$RESP2" | tail -1); ',
        'if [ "$HTTP2" = "200" ] || [ "$HTTP2" = "204" ]; then echo -e "\\x1b[32mSnapshot deleted\\x1b[0m"; ',
        'else echo "$RESP2" | head -n -1 | jq . 2>/dev/null || echo "$RESP2" | head -n -1; exit 1; fi; ',
        'else echo "$BODY" | jq .; fi'
    ], Cmd),
    signed_shell(SecretKey, Cmd).

handle_snapshot_cmd(['--lock', Id|_], SecretKey) :- !,
    set_path_id(Id),
    atomic_list_concat([
        'TS=$(date +%s); ',
        'SIG=$(hmac "$UN_SK" "$TS:POST:/snapshots/$UN_ID/lock:"); ',
        'UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -X POST "$UN_API/snapshots/$UN_ID/lock" ',
        '--un-auth | jq . && ',
        'echo -e "\\x1b[32mSnapshot locked\\x1b[0m"'
    ], Cmd),
    signed_shell(SecretKey, Cmd).

handle_snapshot_cmd(['--unlock', Id|_], SecretKey) :- !,
    set_path_id(Id),
    atomic_list_concat([
        'TS=$(date +%s); ',
        'BODY="{}"; ',
        'SIG=$(hmac "$UN_SK" "$TS:POST:/snapshots/$UN_ID/unlock:$BODY"); ',
        'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -w "\\n%{http_code}" -X POST "$UN_API/snapshots/$UN_ID/unlock" ',
        '-H "Content-Type: application/json" ',
        '--un-auth ',
        '--un-body "$BODY"); ',
        'HTTP_CODE=$(echo "$RESP" | tail -1); ',
        'BODY_RESP=$(echo "$RESP" | head -n -1); ',
        'if [ "$HTTP_CODE" = "428" ]; then ',
        'CHALLENGE_ID=$(echo "$BODY_RESP" | jq -r ".challenge_id // empty" 2>/dev/null); ',
        'echo -e "\\x1b[33mConfirmation required. Check your email for a one-time code.\\x1b[0m" >&2; ',
        'if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; re-run interactively" >&2; exit 1; fi; echo -n "Enter OTP: " >&2; OTP=; { read -r OTP </dev/tty; } 2>/dev/null || read -r OTP; ',
        'if [ -z "$OTP" ]; then echo -e "\\x1b[31mError: Operation cancelled\\x1b[0m" >&2; exit 1; fi; ',
        'TS2=$(date +%s); ',
        'SIG2=$(hmac "$UN_SK" "$TS2:POST:/snapshots/$UN_ID/unlock:$BODY"); ',
        'RESP2=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" curl -s -w "\\n%{http_code}" -X POST "$UN_API/snapshots/$UN_ID/unlock" ',
        '-H "Content-Type: application/json" ',
        '--un-auth ',
        '--un-sudo "$OTP" "$CHALLENGE_ID" ',
        '--un-body "$BODY"); ',
        'HTTP2=$(echo "$RESP2" | tail -1); ',
        'if [ "$HTTP2" = "200" ] || [ "$HTTP2" = "204" ]; then echo -e "\\x1b[32mSnapshot unlocked\\x1b[0m"; ',
        'else echo "$RESP2" | head -n -1 | jq . 2>/dev/null || echo "$RESP2" | head -n -1; exit 1; fi; ',
        'else echo "$BODY_RESP" | jq .; fi'
    ], Cmd),
    signed_shell(SecretKey, Cmd).

handle_snapshot_cmd(['--restore', Id|_], SecretKey) :- !,
    set_path_id(Id),
    atomic_list_concat([
        'TS=$(date +%s); ',
        'BODY="{}"; ',
        'SIG=$(hmac "$UN_SK" "$TS:POST:/snapshots/$UN_ID/restore:$BODY"); ',
        'UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -X POST "$UN_API/snapshots/$UN_ID/restore" ',
        '-H "Content-Type: application/json" ',
        '--un-auth ',
        '--un-body "$BODY" | jq . && ',
        'echo -e "\\x1b[32mSnapshot restored\\x1b[0m"'
    ], Cmd),
    signed_shell(SecretKey, Cmd).

handle_snapshot_cmd(['--clone', Id|Rest], SecretKey) :- !,
    set_path_id(Id),
    parse_snapshot_clone_args(Rest, Type, Name, Ports, Shell),
    (   Type = ''
    ->  write(user_error, '\x1b[31mError: --type required for --clone (session or service)\x1b[0m\n'),
        halt(1)
    ;   true
    ),
    un_env(['UN_CTYPE'=Type, 'UN_NAME'=Name, 'UN_PORTS'=Ports, 'UN_SHELL'=Shell]),
    snapshot_clone_body_cmd(BodyCmd),
    atomic_list_concat([
        'TS=$(date +%s); ',
        BodyCmd, ' ',
        'SIG=$(hmac "$UN_SK" "$TS:POST:/snapshots/$UN_ID/clone:$BODY"); ',
        'UNSB_TS="$TS" UNSB_SIG="$SIG" curl -s -X POST "$UN_API/snapshots/$UN_ID/clone" ',
        '-H "Content-Type: application/json" ',
        '--un-auth ',
        '--un-body "$BODY" | jq . && ',
        'echo -e "\\x1b[32mSnapshot cloned\\x1b[0m"'
    ], Cmd),
    signed_shell(SecretKey, Cmd).

handle_snapshot_cmd(_, _) :-
    write(user_error, '\x1b[31mError: Use --list, --info, --delete, --lock, --unlock, --restore, or --clone\x1b[0m\n'),
    halt(1).

parse_snapshot_clone_args([], '', '', '', '').
parse_snapshot_clone_args(['--type', Type|Rest], Type, Name, Ports, Shell) :- !,
    parse_snapshot_clone_args(Rest, _, Name, Ports, Shell).
parse_snapshot_clone_args(['--name', Name|Rest], Type, Name, Ports, Shell) :- !,
    parse_snapshot_clone_args(Rest, Type, _, Ports, Shell).
parse_snapshot_clone_args(['--ports', Ports|Rest], Type, Name, Ports, Shell) :- !,
    parse_snapshot_clone_args(Rest, Type, Name, _, Shell).
parse_snapshot_clone_args(['--shell', Shell|Rest], Type, Name, Ports, Shell) :- !,
    parse_snapshot_clone_args(Rest, Type, Name, Ports, _).
parse_snapshot_clone_args([_|Rest], Type, Name, Ports, Shell) :-
    parse_snapshot_clone_args(Rest, Type, Name, Ports, Shell).

% Clone JSON from our UN_* environment variables (jq quotes every value)
snapshot_clone_body_cmd(Cmd) :-
    atomic_list_concat([
    'BODY=$(jq -cn \'{type: env.UN_CTYPE}',
    ' + (if env.UN_NAME != "" then {name: env.UN_NAME} else {} end)',
    ' + (if env.UN_PORTS != "" then {ports: (env.UN_PORTS | split(",") | map(gsub("^[[:space:]]+|[[:space:]]+$"; "")) | map(select(. != "")) | if length == 0 then error("invalid ports") else . end | map(if test("^[0-9]+$") then tonumber else error("invalid port: " + .) end | if . >= 1 and . <= 65535 then . else error("port out of range") end))} else {} end)',
    ' + (if env.UN_SHELL != "" then {shell: env.UN_SHELL} else {} end)\') || exit 1;'
    ], Cmd).
