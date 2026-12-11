#!/usr/bin/env raku
# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# This is free public domain software for the public good of a permacomputer hosted
# at permacomputer.com - an always-on computer by the people, for the people. One
# which is durable, easy to repair, and distributed like tap water for machine
# learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around four values:
#
#   TRUTH    - First principles, math & science, open source code freely distributed
#   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE     - Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across 42+
# programming languages through a unified interface, accessible to all. Code is
# seeds to sprout on any abandoned technology.
#
# Learn more: https://www.permacomputer.com
#
# Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
# software, either in source code form or as a compiled binary, for any purpose,
# commercial or non-commercial, and by any means.
#
# NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
#
# That said, our permacomputer's digital membrane stratum continuously runs unit,
# integration, and functional tests on all of it's own software - with our
# permacomputer monitoring itself, repairing itself, with minimal human in the
# loop guidance. Our agents do their best.
#
# Copyright 2025 TimeHexOn & foxhop & russell@unturf
# https://www.timehexon.com
# https://www.foxhop.net
# https://www.unturf.com/software
#
# unsandbox SDK for Raku - Execute code in secure sandboxes
# https://unsandbox.com | https://api.unsandbox.com/openapi
#
# Library Usage:
#   use lib '.';
#   use un;
#   my %result = execute("python", 'print("Hello")');
#   my %job = execute-async("python", $code);
#   my %result = wait(%job<job_id>);
#
# CLI Usage:
#   raku un.raku script.py
#   raku un.raku -s python 'print("Hello")'
#   raku un.raku session --shell python3
#
# Authentication (in priority order):
#   1. Function arguments: execute(..., :public-key<...>, :secret-key<...>)
#   2. Environment variables: UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY
#   3. Config file: ~/.unsandbox/accounts.csv (public_key,secret_key per line)

#!/usr/bin/env raku

unit module un;

# Zero-dependency core: SHA-256 / HMAC-SHA256 are pure Raku (below) and
# JSON::Fast is loaded at runtime when present, with a pure-Raku fallback, so
# un.raku compiles and runs in minimal sandboxes with no zef modules installed.

# ============================================================================
# Pure-Raku SHA-256 and HMAC-SHA256 (in-process, no secrets in argv)
# ============================================================================

my constant @SHA256-K = (
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
);

sub sha256-rotr(Int $x, Int $n --> Int) {
    (($x +> $n) +| ($x +< (32 - $n))) +& 0xFFFFFFFF
}

#| SHA-256 digest of a Blob, returned as a 32-byte Blob
sub sha256(Blob $data --> Blob) {
    my @h = 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
            0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19;
    my @msg = $data.list;
    my $bitlen = @msg.elems * 8;
    @msg.push: 0x80;
    @msg.push(0) while @msg.elems % 64 != 56;
    @msg.push(($bitlen +> (8 * $_)) +& 0xFF) for 7 ... 0;

    for ^(@msg.elems div 64) -> $blk {
        my $off = $blk * 64;
        my @w;
        for ^16 -> $i {
            my $j = $off + 4 * $i;
            @w[$i] = (@msg[$j] +< 24) +| (@msg[$j + 1] +< 16) +| (@msg[$j + 2] +< 8) +| @msg[$j + 3];
        }
        for 16 .. 63 -> $i {
            my $s0 = sha256-rotr(@w[$i - 15], 7) +^ sha256-rotr(@w[$i - 15], 18) +^ (@w[$i - 15] +> 3);
            my $s1 = sha256-rotr(@w[$i - 2], 17) +^ sha256-rotr(@w[$i - 2], 19) +^ (@w[$i - 2] +> 10);
            @w[$i] = (@w[$i - 16] + $s0 + @w[$i - 7] + $s1) +& 0xFFFFFFFF;
        }
        my ($a, $b, $c, $d, $e, $f, $g, $hh) = @h;
        for ^64 -> $i {
            my $S1  = sha256-rotr($e, 6) +^ sha256-rotr($e, 11) +^ sha256-rotr($e, 25);
            my $ch  = ($e +& $f) +^ ((+^$e +& 0xFFFFFFFF) +& $g);
            my $t1  = ($hh + $S1 + $ch + @SHA256-K[$i] + @w[$i]) +& 0xFFFFFFFF;
            my $S0  = sha256-rotr($a, 2) +^ sha256-rotr($a, 13) +^ sha256-rotr($a, 22);
            my $maj = ($a +& $b) +^ ($a +& $c) +^ ($b +& $c);
            my $t2  = ($S0 + $maj) +& 0xFFFFFFFF;
            $hh = $g; $g = $f; $f = $e;
            $e  = ($d + $t1) +& 0xFFFFFFFF;
            $d  = $c; $c = $b; $b = $a;
            $a  = ($t1 + $t2) +& 0xFFFFFFFF;
        }
        @h = (@h Z+ ($a, $b, $c, $d, $e, $f, $g, $hh)).map(* +& 0xFFFFFFFF);
    }
    Blob.new(@h.map({ |(($_ +> 24) +& 0xFF, ($_ +> 16) +& 0xFF, ($_ +> 8) +& 0xFF, $_ +& 0xFF) }))
}

#| HMAC-SHA256(key, message) as lowercase hex
sub hmac-sha256-hex(Str $key, Str $message --> Str) is export {
    my @k = $key.encode('utf8').list;
    @k = sha256(Blob.new(@k)).list if @k.elems > 64;
    @k.push(0) while @k.elems < 64;
    my @ipad = @k.map(* +^ 0x36);
    my @opad = @k.map(* +^ 0x5c);
    my $inner = sha256(Blob.new(|@ipad, |$message.encode('utf8').list));
    sha256(Blob.new(|@opad, |$inner.list)).list.fmt('%02x', '')
}

# ============================================================================
# Base64 (RFC 4648): pure Raku, since our core has no built-in codec
# ============================================================================

my constant BASE64-ALPHABET = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/';

#| Encode bytes as standard padded base64
sub base64-encode(Blob $bytes --> Str) is export {
    my @alphabet = BASE64-ALPHABET.comb;
    my $n = $bytes.elems;
    my @out;
    my $i = 0;
    while $i < $n {
        my $b0 = $bytes[$i];
        my $b1 = $i + 1 < $n ?? $bytes[$i + 1] !! 0;
        my $b2 = $i + 2 < $n ?? $bytes[$i + 2] !! 0;
        my $triple = ($b0 +< 16) +| ($b1 +< 8) +| $b2;
        @out.push: @alphabet[($triple +> 18) +& 0x3F];
        @out.push: @alphabet[($triple +> 12) +& 0x3F];
        @out.push: ($i + 1 < $n) ?? @alphabet[($triple +> 6) +& 0x3F] !! '=';
        @out.push: ($i + 2 < $n) ?? @alphabet[$triple +& 0x3F] !! '=';
        $i += 3;
    }
    @out.join
}

#| Decode base64 into bytes; whitespace is ignored, trailing padding optional,
#| any other character outside our alphabet dies with a clear message
sub base64-decode(Str $b64 --> Buf) is export {
    my %value = BASE64-ALPHABET.comb.antipairs;
    my $data = $b64.subst(/\s+/, '', :g).subst(/'='**1..2 $/, '');
    die "base64-decode: misplaced '=' padding" if $data.contains('=');
    die "base64-decode: invalid length" if $data.chars % 4 == 1;
    my $buf = Buf.new;
    my $acc = 0;
    my $bits = 0;
    for $data.comb -> $ch {
        my $v = %value{$ch};
        die "base64-decode: invalid character '$ch'" without $v;
        $acc = (($acc +< 6) +| $v) +& 0xFFFFFF;
        $bits += 6;
        if $bits >= 8 {
            $bits -= 8;
            $buf.push: ($acc +> $bits) +& 0xFF;
        }
    }
    $buf
}

# ============================================================================
# JSON: JSON::Fast when installed, pure-Raku fallback otherwise
# ============================================================================

my &json-fast-to;
my &json-fast-from;
my Bool $json-fast-checked = False;

sub load-json-fast() {
    return if $json-fast-checked;
    $json-fast-checked = True;
    try {
        require ::('JSON::Fast');
        my $exports = ::('JSON::Fast').WHO<EXPORT>.WHO<DEFAULT>.WHO;
        my $to   = $exports<&to-json>;
        my $from = $exports<&from-json>;
        if $to.defined && $from.defined && $to ~~ Callable && $from ~~ Callable {
            &json-fast-to   = $to;
            &json-fast-from = $from;
        }
    }
}

sub json-escape-str(Str $s --> Str) {
    '"' ~ $s.trans(['\\', '"', "\n", "\r", "\t", "\b", "\f"]
                => ['\\\\', '\\"', '\\n', '\\r', '\\t', '\\b', '\\f'])
            .subst(/<[\x00..\x1f]>/, { sprintf('\\u%04x', .Str.ord) }, :g) ~ '"'
}

sub json-encode-fallback($v, Bool $pretty, Int $depth --> Str) {
    my $nl  = $pretty ?? "\n" !! '';
    my $ind = $pretty ?? '  ' x ($depth + 1) !! '';
    my $end = $pretty ?? '  ' x $depth !! '';
    my $sep = $pretty ?? ': ' !! ':';
    given $v {
        when !.defined   { 'null' }
        when Bool        { $v ?? 'true' !! 'false' }
        when Int         { ~$v }
        when Numeric     { my $n = $v.Num; $n.isNaN || $n.abs == Inf ?? 'null' !! ~$n }
        when Stringy     { json-escape-str(~$v) }
        when Associative {
            return '{}' unless $v.elems;
            '{' ~ $nl ~ $v.keys.sort.map({
                $ind ~ json-escape-str(~$_) ~ $sep ~ json-encode-fallback($v{$_}, $pretty, $depth + 1)
            }).join(',' ~ $nl) ~ $nl ~ $end ~ '}'
        }
        when Positional  {
            return '[]' unless $v.elems;
            '[' ~ $nl ~ $v.list.map({
                $ind ~ json-encode-fallback($_, $pretty, $depth + 1)
            }).join(',' ~ $nl) ~ $nl ~ $end ~ ']'
        }
        default          { json-escape-str(~$v) }
    }
}

sub json-decode-fallback(Str $text) {
    my $pos = 0;
    my $len = $text.chars;
    my sub fail-at($msg) { die "JSON parse error: $msg at offset $pos" }
    my sub ws() { $pos++ while $pos < $len && $text.substr($pos, 1) eq any(' ', "\t", "\r", "\n") }
    my &value;
    my sub jstr() {
        $pos++;
        my $out = '';
        loop {
            fail-at('unterminated string') if $pos >= $len;
            my $c = $text.substr($pos, 1);
            if $c eq '"' { $pos++; last }
            if $c eq '\\' {
                my $e = $text.substr($pos + 1, 1);
                $pos += 2;
                given $e {
                    when '"'  { $out ~= '"' }
                    when '\\' { $out ~= '\\' }
                    when '/'  { $out ~= '/' }
                    when 'b'  { $out ~= "\b" }
                    when 'f'  { $out ~= "\f" }
                    when 'n'  { $out ~= "\n" }
                    when 'r'  { $out ~= "\r" }
                    when 't'  { $out ~= "\t" }
                    when 'u'  {
                        my $cp = :16($text.substr($pos, 4));
                        $pos += 4;
                        if 0xD800 <= $cp <= 0xDBFF && $text.substr($pos, 2) eq '\\u' {
                            my $lo = :16($text.substr($pos + 2, 4));
                            if 0xDC00 <= $lo <= 0xDFFF {
                                $cp = 0x10000 + ($cp - 0xD800) * 0x400 + ($lo - 0xDC00);
                                $pos += 6;
                            }
                        }
                        $out ~= $cp.chr;
                    }
                    default { fail-at("bad escape \\$e") }
                }
                next;
            }
            $out ~= $c;
            $pos++;
        }
        $out
    }
    &value = sub () {
        ws();
        fail-at('unexpected end') if $pos >= $len;
        my $c = $text.substr($pos, 1);
        if $c eq '{' {
            $pos++;
            my %h;
            ws();
            if $text.substr($pos, 1) eq '}' { $pos++; return %h }
            loop {
                ws();
                fail-at('expected string key') unless $text.substr($pos, 1) eq '"';
                my $k = jstr();
                ws();
                fail-at("expected ':'") unless $text.substr($pos, 1) eq ':';
                $pos++;
                %h{$k} = value();
                ws();
                my $d = $text.substr($pos++, 1);
                last if $d eq '}';
                fail-at("expected ',' or '}'") unless $d eq ',';
            }
            return %h;
        }
        if $c eq '[' {
            $pos++;
            my @a;
            ws();
            if $text.substr($pos, 1) eq ']' { $pos++; return @a }
            loop {
                @a.push: value();
                ws();
                my $d = $text.substr($pos++, 1);
                last if $d eq ']';
                fail-at("expected ',' or ']'") unless $d eq ',';
            }
            return @a;
        }
        return jstr() if $c eq '"';
        if $text.substr($pos, 4) eq 'true'  { $pos += 4; return True }
        if $text.substr($pos, 5) eq 'false' { $pos += 5; return False }
        if $text.substr($pos, 4) eq 'null'  { $pos += 4; return Any }
        if $text.substr($pos) ~~ /^ '-'? \d+ ('.' \d+)? (<[eE]> <[+-]>? \d+)? / {
            my $num = ~$/;
            $pos += $num.chars;
            return ($0 || $1) ?? $num.Num !! $num.Int;
        }
        fail-at("unexpected character '$c'");
    };
    my $result = value();
    ws();
    fail-at('trailing characters') if $pos < $len;
    $result
}

# JSON::Fast pretty-prints by default; our fallback matches that.
sub to-json($data, :$pretty = True --> Str) {
    load-json-fast();
    return json-fast-to($data, :$pretty) if &json-fast-to;
    json-encode-fallback($data, ?$pretty, 0)
}

sub from-json($text) {
    load-json-fast();
    return json-fast-from($text) if &json-fast-from;
    json-decode-fallback(~$text)
}

# ============================================================================
# Configuration
# ============================================================================

# API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash
our $API_BASE is export = (%*ENV<UNSANDBOX_API_URL> || "https://api.unsandbox.com").subst(/'/'+$/, '');
# Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com), no trailing slash
our $PORTAL_BASE is export = (%*ENV<UNSANDBOX_PORTAL_URL> || "https://unsandbox.com").subst(/'/'+$/, '');
constant $DEFAULT_TIMEOUT is export = 300;
constant $DEFAULT_TTL is export = 60;

# Target OS from the global --os flag: Str (undefined) = API default (linux)
our $TARGET-OS = Str;

#| Normalize a target OS name, case-insensitive: "linux" or "freebsd".
#| Dies for any other value.
sub normalize-os(Str() $value) returns Str is export {
    my $os = $value.lc;
    return $os if $os eq 'linux' | 'freebsd';
    die "invalid os '$value' (expected linux or freebsd)";
}

# Add "os" to a request payload when a target OS is given
sub with-os(%payload, $os) {
    %payload<os> = normalize-os($os) if $os.defined;
    return %payload;
}

# Polling delays (ms) - exponential backoff
my @POLL_DELAYS = (300, 450, 700, 900, 650, 1600, 2000);

# ANSI colors
constant $BLUE = "\e[34m";
constant $RED = "\e[31m";
constant $GREEN = "\e[32m";
constant $YELLOW = "\e[33m";
constant $RESET = "\e[0m";

#| Validate a resource ID before interpolating it into a URL path segment.
#| Allows only [A-Za-z0-9._-], max 256 chars, no "..". Dies otherwise.
sub path-id($id, Str $label = 'resource ID' --> Str) is export {
    die "invalid $label: must not be empty" unless $id.defined && $id ~~ Str && $id ne '';
    die "invalid $label: longer than 256 characters" if $id.chars > 256;
    die "invalid $label {$id.raku}: must not contain '..'" if $id.contains('..');
    die "invalid $label {$id.raku}: only A-Z a-z 0-9 . _ - allowed"
        unless $id ~~ /^ <[A..Za..z0..9._\-]>+ $/;
    return $id;
}

# CLI variant: report an invalid ID as a red error and exit 1
sub cli-path-id($id, Str $label = 'resource ID' --> Str) {
    my $ok = try path-id($id, $label);
    unless $ok.defined {
        note "{$RED}Error: {$!.message}{$RESET}";
        exit 1;
    }
    return $ok;
}

#| Parse and validate a comma-separated list of ports in 1..65535. Dies on invalid input.
sub parse-ports(Str $raw --> Array) is export {
    die "invalid ports list: must not be empty" unless $raw.defined && $raw.trim ne '';
    my @ports;
    for $raw.split(',') -> $part {
        my $token = $part.trim;
        die "invalid port '$token': expected integer in 1..65535"
            unless $token ~~ /^ <[0..9]>+ $/;
        my $p = $token.Int;
        die "invalid port '$token': expected integer in 1..65535"
            unless 1 <= $p <= 65535;
        @ports.push($p);
    }
    die "invalid ports list: must not be empty" unless @ports.elems > 0;
    return @ports;
}

# CLI variant: report invalid ports as a red error and exit 1
sub cli-parse-ports(Str $raw --> Array) {
    my $ok = try parse-ports($raw);
    unless $ok.defined {
        note "{$RED}Error: {$!.message}{$RESET}";
        exit 1;
    }
    return $ok;
}

# Extension to language mapping, kept in sync with
# detect_language_from_extension() in clients/c/src/un.c
our %EXT_MAP is export = (
    py => 'python', js => 'javascript', mjs => 'javascript', cjs => 'javascript',
    ts => 'typescript', rb => 'ruby', php => 'php',
    pl => 'perl', pm => 'perl',
    raku => 'raku', rakumod => 'raku', p6 => 'raku', pl6 => 'raku',
    sh => 'bash', bash => 'bash', r => 'r', R => 'r', lua => 'lua',
    go => 'go', rs => 'rust', c => 'c',
    cpp => 'cpp', cc => 'cpp', cxx => 'cpp', java => 'java',
    kt => 'kotlin', kts => 'kotlin', m => 'objc', cs => 'csharp',
    fs => 'fsharp', fsx => 'fsharp', hs => 'haskell', ml => 'ocaml',
    clj => 'clojure', scm => 'scheme', ss => 'scheme',
    erl => 'erlang', ex => 'elixir', exs => 'elixir', jl => 'julia',
    d => 'd', nim => 'nim', zig => 'zig', v => 'v', cr => 'crystal',
    dart => 'dart', groovy => 'groovy',
    f => 'fortran', f90 => 'fortran', f95 => 'fortran', f03 => 'fortran', f08 => 'fortran',
    lisp => 'commonlisp', cl => 'commonlisp', lsp => 'lumbda',
    cob => 'cobol', cbl => 'cobol', tcl => 'tcl', awk => 'awk',
    pro => 'prolog', p => 'prolog',
    '4th' => 'forth', forth => 'forth', fth => 'forth',
    ps1 => 'powershell'
);

# Shebang interpreter basename -> language, kept in sync with
# shebang_interpreter_language() in clients/c/src/un.c
our %SHEBANG_MAP is export = (
    perl6 => 'raku', raku => 'raku', rakudo => 'raku',
    perl => 'perl',
    python => 'python', python2 => 'python', python3 => 'python',
    pypy => 'python', pypy3 => 'python',
    node => 'javascript', nodejs => 'javascript',
    tsx => 'typescript', 'ts-node' => 'typescript',
    deno => 'deno',
    lumbda => 'lumbda', 'lumbda-py' => 'lumbda', 'lumbda-asm' => 'lumbda',
    pwsh => 'powershell', powershell => 'powershell',
    Rscript => 'r',
    escript => 'erlang',
    elixir => 'elixir',
    ruby => 'ruby',
    php => 'php',
    lua => 'lua', luajit => 'lua',
    bash => 'bash', sh => 'bash',
    tclsh => 'tcl', wish => 'tcl',
    guile => 'scheme', scheme => 'scheme',
    sbcl => 'commonlisp', clisp => 'commonlisp',
    clojure => 'clojure', bb => 'clojure',
    crystal => 'crystal',
    groovy => 'groovy',
    awk => 'awk', gawk => 'awk', mawk => 'awk', nawk => 'awk',
    julia => 'julia',
    dart => 'dart',
    kotlin => 'kotlin',
    swipl => 'prolog',
    gforth => 'forth',
    ocaml => 'ocaml',
    runhaskell => 'haskell', runghc => 'haskell'
);

# Set by the CLI: a 402 / 403 / 429 prints its details and exits 1
our $CLI-MODE = False;

# ============================================================================
# Exceptions
# ============================================================================

#| Base exception class for unsandbox errors
class UnsandboxError is Exception is export {
    has $.message;
    method new($message) { self.bless(:$message) }
    method Str { $.message }
}

#| Authentication failed - invalid or missing credentials
class AuthenticationError is UnsandboxError is export { }

#| Code execution failed
class ExecutionError is UnsandboxError is export {
    has $.exit-code;
    has $.stderr;
}

#| API request failed
class APIError is UnsandboxError is export {
    has $.status-code;
    has $.response;
    # The base class's positional new() would reject the named attributes
    method new($message, :$status-code = 0, :$response = '') {
        self.bless(:$message, :$status-code, :$response)
    }
}

#| Execution timed out
class TimeoutError is UnsandboxError is export { }

# ============================================================================
# HMAC Authentication
# ============================================================================

#| Generate HMAC-SHA256 signature for API request
#| Signature = HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
sub sign-request(Str $secret-key, Int $timestamp, Str $method, Str $path, Str $body = "") returns Str is export {
    # The server verifies against the path without its query string
    # (conn.request_path), so sign only the part before '?'.
    my $sign-path = $path.split('?', 2)[0];
    my $message = "{$timestamp}:{$method}:{$sign-path}:{$body}";
    return hmac-sha256-hex($secret-key, $message);
}

#| ~/.unsandbox as an IO::Path, or the IO::Path type object when HOME is unset
#| or empty (never resolve to "/.unsandbox/...").
sub unsandbox-home-dir() {
    my $home = %*ENV<HOME>;
    return IO::Path unless $home.defined && $home.chars;
    return $home.IO.add('.unsandbox');
}

#| accounts.csv candidates: ~/.unsandbox/accounts.csv (only when HOME is set), ./accounts.csv
sub accounts-csv-candidates() {
    my $dir = unsandbox-home-dir();
    return $dir.defined ?? ($dir.add('accounts.csv'), 'accounts.csv'.IO) !! ('accounts.csv'.IO,);
}

#| Parse UNSANDBOX_ACCOUNT env var as a non-negative Int, defaulting to 0 on empty/non-numeric.
sub parse-env-account(--> Int) {
    my $raw = %*ENV<UNSANDBOX_ACCOUNT> // '';
    return 0 unless $raw ~~ /^\d+$/;
    return (try $raw.Int) // 0;
}

#| Get API credentials in priority order:
#| 1. Function arguments
#| 2. Environment variables
#| 3. ~/.unsandbox/accounts.csv
sub get-credentials(Str :$public-key, Str :$secret-key, Int :$account-index = -1) returns List is export {
    # Priority 1: Function arguments
    if $public-key && $secret-key {
        return ($public-key, $secret-key);
    }

    # Helper: load valid accounts from a CSV path
    sub load-accounts-from(IO::Path $path) {
        my @valid;
        # Refuse symlinked credential files (dangling included)
        if !$path.l && $path.e {
            try {
                my @lines = $path.slurp.trim.split("\n");
                for @lines -> $line {
                    my $trimmed = $line.trim;
                    next if !$trimmed || $trimmed.starts-with('#');
                    if $trimmed.contains(',') {
                        my ($pk, $sk) = $trimmed.split(',')[0, 1];
                        if $pk.starts-with('unsb-pk-') && $sk.starts-with('unsb-sk-') {
                            @valid.push(($pk, $sk));
                        }
                    }
                }
            }
        }
        return @valid;
    }

    # Priority 2: --account N => accounts.csv row N (bypasses env vars)
    if $account-index >= 0 {
        for accounts-csv-candidates() -> $path {
            my @accts = load-accounts-from($path);
            if @accts && $account-index < @accts.elems {
                return @accts[$account-index];
            }
        }
        die AuthenticationError.new("No account at index $account-index in accounts.csv");
    }

    # Priority 3: Environment variables
    my $env-pk = %*ENV<UNSANDBOX_PUBLIC_KEY> // '';
    my $env-sk = %*ENV<UNSANDBOX_SECRET_KEY> // '';
    if $env-pk && $env-sk {
        return ($env-pk, $env-sk);
    }

    # Priority 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
    my $default-idx = parse-env-account();
    for accounts-csv-candidates() -> $path {
        my @accts = load-accounts-from($path);
        if @accts && $default-idx < @accts.elems {
            return @accts[$default-idx];
        }
    }

    die AuthenticationError.new(
        "No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY, " ~
        "or create ~/.unsandbox/accounts.csv, or pass credentials to function."
    );
}

# ============================================================================
# HTTP Client
# ============================================================================

#| Describe an HTTP error. For 402 / 403 / 429 this surfaces the API message,
#| the buy-credit URL (buy_credit_url, fund.card_url, topup_url) and
#| Retry-After / retry_after(_s), matching print_http_error() in clients/c/src/un.c.
sub describe-http-error(Int $code, Str $body, Str $retry-after = '') returns Str is export {
    my %d;
    try { my $j = from-json($body); %d = $j if $j ~~ Associative; }
    my sub str-of($v) { ($v.defined && $v !~~ Positional && $v !~~ Associative) ?? ~$v !! '' }
    my $err = str-of(%d<error>);
    my $msg = str-of(%d<message>);
    my @lines;
    if $code == 402 {
        @lines.push: $err eq 'deep_freeze' ?? 'Account in deep freeze (HTTP 402)'
                  !! $err eq 'out_of_credit' ?? 'Out of credit (HTTP 402)'
                  !! 'Payment required (HTTP 402)';
        if $msg { @lines.push: "  $msg" } elsif $err { @lines.push: "  $err" }
        my $bal = str-of(%d<credit_balance_usd>) || str-of(%d<balance>);
        @lines.push: "  Balance: " ~ ($bal.starts-with('$') ?? '' !! '$') ~ $bal if $bal;
    } elsif $code == 429 {
        @lines.push: $msg ?? "Rate limit exceeded (HTTP 429): $msg"
                  !! $err ?? "Rate limit exceeded (HTTP 429): $err"
                  !! 'Too many requests (HTTP 429). Please wait and try again.';
        # A numeric Retry-After header wins, then body retry_after_s / retry_after
        # (matching clients/c/src/un.c)
        my $ra = $retry-after.trim ~~ /^ \d+ ['.' \d+]? $/ ?? $retry-after.trim
              !! (str-of(%d<retry_after_s>), str-of(%d<retry_after>)).first(/^ \d+ ['.' \d+]? $/) // '';
        @lines.push: "  Retry after $ra seconds." if $ra && $ra ne '0';
    } elsif $code == 403 {
        @lines.push: "HTTP 403: " ~ ($msg || $err || 'Forbidden');
    } else {
        return "API error ($code): " ~ ($msg || $err || $body);
    }
    my $url = str-of(%d<buy_credit_url>);
    $url ||= str-of(%d<fund><card_url>) if %d<fund> ~~ Associative;
    $url ||= str-of(%d<topup_url>);
    if $url {
        @lines.push: "  Buy credit: $url";
        @lines.push: "Hint: add credit with 'un key --buy-credit' or open $url";
    }
    return @lines.join("\n");
}

#| True for HTTP 402, 429, or a 403 whose body says credit is required (error
#| credit_required / out_of_credit / payment_required / insufficient_credit, or
#| a buy_credit_url / fund.card_url / topup_url).
sub is-payment-rate(Int $code, Str $body) returns Bool is export {
    return True if $code == 402 | 429;
    return False unless $code == 403;
    my %d;
    try { my $j = from-json($body); %d = $j if $j ~~ Associative; }
    my sub str-of($v) { ($v.defined && $v !~~ Positional && $v !~~ Associative) ?? ~$v !! '' }
    return True if str-of(%d<error>) eq any(<credit_required out_of_credit payment_required insufficient_credit>);
    return so (str-of(%d<buy_credit_url>)
               || (%d<fund> ~~ Associative ?? str-of(%d<fund><card_url>) !! '')
               || str-of(%d<topup_url>));
}

#| Fresh private 0700 directory from mktemp -d: unguessable and never
#| pre-existing, so no other local user can plant a symlink or read the
#| curl header dumps written inside it. Callers remove it in a LEAVE block.
sub private-tmpdir(--> IO::Path) {
    my $proc = CORE::<&run>('mktemp', '-d', $*TMPDIR.add('un_raku.XXXXXXXX').Str, :out, :err);
    my $dir = $proc.out.slurp(:close).trim;
    $proc.err.slurp(:close);
    die "Error: cannot create private temp dir" if $proc.exitcode != 0 || !$dir;
    $dir.IO.chmod(0o700);
    return $dir.IO;
}

#| Remove a private-tmpdir() and everything in it (flat: files only).
sub remove-tmpdir($dir) {
    return without $dir;
    try { .unlink for $dir.dir };
    try $dir.rmdir;
}

#| Write a request body into a private-tmpdir() as a fresh 0600 file (O_EXCL)
#| and return its path, for curl `--data-binary @file`. Keeps secrets off argv
#| (ps), keeps CR/LF byte-exact for HMAC, and never lets a leading '@' in the
#| body be read as a filename.
sub write-body-file(IO::Path $dir, Str $body --> IO::Path) {
    my $path = $dir.add('req.body');
    my $fh = $path.open(:x, :bin);
    {
        $path.chmod(0o600);
        $fh.write($body.encode('utf-8'));
        $fh.close;
        CATCH { default { try $fh.close; try $path.unlink; .rethrow } }
    }
    return $path;
}

#| curl config text (for `-K -` on stdin) carrying our request headers, so
#| Authorization / X-Timestamp / X-Signature / X-Sudo-OTP / X-Sudo-Challenge
#| never reach curl's argv (ps). Control characters (CR, LF, NUL, ...) are
#| stripped; backslash and double quote are escaped for curl's quoted syntax.
sub curl-header-config(*@headers --> Str) {
    @headers.map({
        my $v = .Str.subst(/<[\x00..\x1f\x7f]>/, '', :g).subst('\\', '\\\\', :g).subst('"', '\\"', :g);
        "header = \"$v\"\n"
    }).join;
}

#| Run curl with our header config fed on stdin (`-K -`); returns the Proc.
#| :$out / :$err as for run(); stdin is closed once our config is written.
sub run-curl(@args, Str $config, :$out = True, :$err = False) {
    my $proc = CORE::<&run>(|@args, '-K', '-', :in, :$out, :$err);
    $proc.in.print($config);
    $proc.in.close;
    return $proc;
}

#| Split curl output produced with `-w "\n%{http_code}"` into (status, body).
sub split-http-status(Str $output) {
    my $nl = $output.rindex("\n");
    my $status = ($nl.defined ?? $output.substr($nl + 1) !! $output).trim;
    my $body = $nl.defined ?? $output.substr(0, $nl) !! '';
    return ($status ~~ /^\d+$/ ?? $status.Int !! 0, $body);
}

#| Make authenticated API request with HMAC signature
sub api-request(
    Str $endpoint,
    Str $method = 'GET',
    %data?,
    Str :$body-text,
    Str :$content-type = 'application/json',
    Str :$public-key,
    Str :$secret-key,
    Int :$timeout = $DEFAULT_TIMEOUT
) returns Hash is export {
    my ($pk, $sk) = get-credentials(:$public-key, :$secret-key);

    my $url = $API_BASE ~ $endpoint;
    my @args = 'curl', '-s', '--connect-timeout', '30', '--max-time', $timeout.Str;
    my @headers;
    my $body = '';
    # Private 0700 dir: request body (0600, never on argv) and response headers
    my $tmp-dir = private-tmpdir();
    LEAVE remove-tmpdir($tmp-dir);

    if $method eq 'GET' {
        @args.append: '-X', 'GET';
    } elsif $method eq 'DELETE' {
        @args.append: '-X', 'DELETE';
    } elsif $method eq 'POST' || $method eq 'PUT' || $method eq 'PATCH' {
        @args.append: '-X', $method;
        @headers.push: "Content-Type: $content-type";
        if $body-text.defined {
            $body = $body-text;
            @args.append: '--data-binary', '@' ~ write-body-file($tmp-dir, $body).Str;
        } elsif %data {
            $body = to-json(%data);
            @args.append: '--data-binary', '@' ~ write-body-file($tmp-dir, $body).Str;
        }
    }

    # Auth headers go to curl on stdin (-K -), never argv
    my $timestamp = now.Int;
    my $signature = sign-request($sk, $timestamp, $method, $endpoint, $body);
    @headers.push: "Authorization: Bearer $pk", "X-Timestamp: $timestamp", "X-Signature: $signature";

    # Status on the last stdout line; headers (for Retry-After) to a temp file
    my $hdr-file = $tmp-dir.add('resp.hdr');
    @args.append: '-w', "\n%\{http_code\}", '-D', $hdr-file.Str;
    @args.append: $url;

    my $proc = run-curl(@args, curl-header-config(@headers), :err);
    my $output = $proc.out.slurp;
    my $err = $proc.err.slurp;
    my $retry-after = '';
    if $hdr-file.e {
        for $hdr-file.lines -> $line {
            $retry-after = ~$0 if $line ~~ /:i ^ 'retry-after:' \s* (\S+)/;
        }
        try $hdr-file.unlink;
    }

    if $proc.exitcode != 0 {
        die APIError.new("API request failed: $err", :status-code(0), :response($err));
    }

    my $nl = $output.rindex("\n");
    my $status = ($nl.defined ?? $output.substr($nl + 1) !! $output).trim;
    my $resp-body = $nl.defined ?? $output.substr(0, $nl) !! '';
    my $status-code = $status ~~ /^\d+$/ ?? $status.Int !! 0;

    if $status-code == 402 | 403 | 429 {
        my $text = describe-http-error($status-code, $resp-body, $retry-after);
        if $CLI-MODE {
            note "{$RED}Error: $text{$RESET}";
            exit 1;
        }
        die APIError.bless(:message($text), :$status-code, :response($resp-body));
    }

    # Check for clock drift errors
    if $resp-body.contains('timestamp') && ($resp-body.contains('401') || $resp-body.contains('expired') || $resp-body.contains('invalid')) {
        die AuthenticationError.new(
            "Request timestamp expired (must be within 5 minutes of server time). " ~
            "Your computer's clock may have drifted. Sync with NTP."
        );
    }

    # Any other non-2xx (400, 401, 404, 409, 5xx) is an error, never a result.
    # Sudo (428) flows go through api-request-with-status, not here.
    if $status-code != 0 && ($status-code < 200 || $status-code >= 300) {
        my $text = describe-http-error($status-code, $resp-body, $retry-after);
        if $CLI-MODE {
            note "{$RED}Error: $text{$RESET}";
            exit 1;
        }
        die APIError.bless(:message($text), :$status-code, :response($resp-body));
    }

    my $parsed = from-json($resp-body);
    return $parsed ~~ Positional ?? { items => $parsed.Array } !! $parsed;
}

#| Make authenticated API request returning both status code and body
sub api-request-with-status(
    Str $endpoint,
    Str $method = 'GET',
    %data?,
    Str :$body-text,
    Str :$content-type = 'application/json',
    Str :$public-key,
    Str :$secret-key,
    Int :$timeout = $DEFAULT_TIMEOUT,
    Str :$sudo-otp,
    Str :$sudo-challenge
) returns List is export {
    my ($pk, $sk) = get-credentials(:$public-key, :$secret-key);

    my $url = $API_BASE ~ $endpoint;
    my @args = 'curl', '-s', '-w', '%{http_code}', '--connect-timeout', '30', '--max-time', $timeout.Str;
    my @headers;
    my $body = '';
    # Private 0700 dir: request body goes to a 0600 file, never on argv
    my $tmp-dir = private-tmpdir();
    LEAVE remove-tmpdir($tmp-dir);

    if $method eq 'GET' {
        @args.append: '-X', 'GET';
    } elsif $method eq 'DELETE' {
        @args.append: '-X', 'DELETE';
    } elsif $method eq 'POST' || $method eq 'PUT' || $method eq 'PATCH' {
        @args.append: '-X', $method;
        @headers.push: "Content-Type: $content-type";
        if $body-text.defined {
            $body = $body-text;
            @args.append: '--data-binary', '@' ~ write-body-file($tmp-dir, $body).Str;
        } elsif %data {
            $body = to-json(%data);
            @args.append: '--data-binary', '@' ~ write-body-file($tmp-dir, $body).Str;
        }
    }

    # Auth and sudo headers go to curl on stdin (-K -), never argv
    my $timestamp = now.Int;
    my $signature = sign-request($sk, $timestamp, $method, $endpoint, $body);
    @headers.push: "Authorization: Bearer $pk", "X-Timestamp: $timestamp", "X-Signature: $signature";

    # Add sudo OTP headers if provided
    if $sudo-otp.defined && $sudo-challenge.defined {
        @headers.push: "X-Sudo-OTP: $sudo-otp", "X-Sudo-Challenge: $sudo-challenge";
    }

    @args.append: $url;

    my $proc = run-curl(@args, curl-header-config(@headers), :err);
    my $output = $proc.out.slurp;
    my $err = $proc.err.slurp;

    if $proc.exitcode != 0 {
        die APIError.new("API request failed: $err", :status-code(0), :response($err));
    }

    # Extract status code from end of output
    my $status-code = 0;
    my $resp-body = $output;
    if $output.chars >= 3 {
        my $code-str = $output.substr($output.chars - 3);
        $status-code = $code-str.Int // 0;
        $resp-body = $output.substr(0, $output.chars - 3);
    }

    return ($status-code, $resp-body);
}

#| Handle HTTP 428 sudo OTP challenge
#| Returns True if retry succeeded, False otherwise
sub handle-sudo-challenge(
    Str $response-body,
    Str $endpoint,
    Str $method,
    %data?,
    Str :$body-text,
    Str :$public-key,
    Str :$secret-key,
    Int :$timeout = $DEFAULT_TIMEOUT
) returns Bool is export {
    # Extract challenge_id from response
    my $challenge-id = '';
    try {
        my %resp = from-json($response-body);
        $challenge-id = %resp<challenge_id> // '';
    }

    unless $challenge-id {
        note "{$RED}Error: Could not extract challenge_id from response{$RESET}";
        return False;
    }

    # Never read an OTP from piped stdin: refuse rather than hang or
    # consume script input as the code.
    unless $*IN.t {
        note "{$RED}Error: sudo OTP required but stdin is not a terminal; re-run interactively{$RESET}";
        return False;
    }

    # Prompt user for OTP
    note "{$YELLOW}Confirmation required. Check your email for a one-time code.{$RESET}";
    $*ERR.print("Enter OTP: ");
    my $otp = $*IN.get.trim;

    unless $otp {
        note "{$RED}Error: No OTP provided{$RESET}";
        return False;
    }

    # Retry request with sudo headers
    my ($status, $body) = api-request-with-status(
        $endpoint, $method, %data,
        :$body-text,
        :$public-key, :$secret-key, :$timeout,
        :sudo-otp($otp), :sudo-challenge($challenge-id)
    );

    if $status >= 200 && $status < 300 {
        return True;
    } else {
        note "{$RED}Error: OTP verification failed{$RESET}";
        return False;
    }
}

#| Destructive request that answers a 428 sudo challenge (OTP prompt + retry).
#| Returns True on 2xx; dies with APIError on any other outcome.
sub api-request-with-sudo(
    Str $endpoint,
    Str $method = 'DELETE',
    %data?,
    Str :$public-key,
    Str :$secret-key
) returns Bool is export {
    my ($status, $body) = api-request-with-status($endpoint, $method, %data, :$public-key, :$secret-key);
    return True if $status >= 200 && $status < 300;
    if $status == 428 {
        return True if handle-sudo-challenge($body, $endpoint, $method, %data, :$public-key, :$secret-key);
        die APIError.bless(:message("Sudo OTP challenge failed for $method $endpoint"), :status-code(428), :response($body));
    }
    die APIError.bless(:message(describe-http-error($status, $body, '')), :status-code($status), :response($body));
}

# ============================================================================
# Core Execution Functions
# ============================================================================

#| Execute code synchronously and return results
#|
#| Parameters:
#|   $language   - Programming language (python, javascript, go, rust, etc.)
#|   $code       - Source code to execute
#|   :%env       - Environment variables
#|   :@input-files - List of {filename => "...", content => "..."}
#|   :$network-mode - "zerotrust" (no network) or "semitrusted" (internet access)
#|   :$ttl       - Execution timeout in seconds (1-900, default 60)
#|   :$vcpu      - Virtual CPUs (1-8, default 1)
#|   :$return-artifact - Return compiled binary
#|   :$public-key - API public key
#|   :$secret-key - API secret key
#|
#| Returns: Hash with stdout, stderr, exit_code, language, job_id, etc.
#|
#| Example:
#|   my %result = execute("python", 'print("Hello World")');
#|   say %result<stdout>;
sub execute(
    Str $language,
    Str $code,
    :%env,
    :@input-files,
    Str :$network-mode = 'zerotrust',
    Int :$ttl = $DEFAULT_TTL,
    Int :$vcpu = 1,
    Bool :$return-artifact = False,
    Str :$os,
    Str :$public-key,
    Str :$secret-key,
    Int :$timeout = $DEFAULT_TIMEOUT
) returns Hash is export {
    my %payload = language => $language, code => $code, network_mode => $network-mode, ttl => $ttl, vcpu => $vcpu;
    with-os(%payload, $os);

    %payload<env> = %env if %env;

    if @input-files {
        my @files;
        for @input-files -> %f {
            if %f<content_base64>:exists {
                @files.push({
                    filename => %f<filename>,
                    content => %f<content_base64>
                });
            } elsif %f<content>:exists {
                @files.push({
                    filename => %f<filename>,
                    content => base64-encode(%f<content> ~~ Blob ?? %f<content> !! %f<content>.Str.encode('utf8'))
                });
            } else {
                @files.push(%f);
            }
        }
        %payload<input_files> = @files;
    }

    %payload<return_artifact> = True if $return-artifact;

    return api-request('/execute', 'POST', %payload, :$public-key, :$secret-key, :$timeout);
}

#| Execute code asynchronously. Returns immediately with job_id for polling.
#|
#| Parameters: Same as execute()
#|
#| Returns: Hash with job_id, status ("pending")
#|
#| Example:
#|   my %job = execute-async("python", $long-running-code);
#|   say "Job submitted: ", %job<job_id>;
#|   my %result = wait(%job<job_id>);
sub execute-async(
    Str $language,
    Str $code,
    :%env,
    :@input-files,
    Str :$network-mode = 'zerotrust',
    Int :$ttl = $DEFAULT_TTL,
    Int :$vcpu = 1,
    Bool :$return-artifact = False,
    Str :$os,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my %payload = language => $language, code => $code, network_mode => $network-mode, ttl => $ttl, vcpu => $vcpu;
    with-os(%payload, $os);

    %payload<env> = %env if %env;

    if @input-files {
        my @files;
        for @input-files -> %f {
            if %f<content_base64>:exists {
                @files.push({
                    filename => %f<filename>,
                    content => %f<content_base64>
                });
            } elsif %f<content>:exists {
                @files.push({
                    filename => %f<filename>,
                    content => base64-encode(%f<content> ~~ Blob ?? %f<content> !! %f<content>.Str.encode('utf8'))
                });
            } else {
                @files.push(%f);
            }
        }
        %payload<input_files> = @files;
    }

    %payload<return_artifact> = True if $return-artifact;

    return api-request('/execute/async', 'POST', %payload, :$public-key, :$secret-key);
}

#| Execute code with automatic language detection from shebang
#|
#| Parameters:
#|   $code - Source code with shebang (e.g., #!/usr/bin/env python3)
#|   :%env - Environment variables
#|   :$network-mode - "zerotrust" or "semitrusted"
#|   :$ttl - Execution timeout in seconds
#|
#| Returns: Hash with detected_language, stdout, stderr, etc.
#|
#| Example:
#|   my $code = q:to/END/;
#|   #!/usr/bin/env python3
#|   print("Auto-detected!")
#|   END
#|   my %result = run($code);
#|   say %result<detected_language>;
sub run(
    Str $code,
    :%env,
    Str :$network-mode = 'zerotrust',
    Int :$ttl = $DEFAULT_TTL,
    Str :$public-key,
    Str :$secret-key,
    Int :$timeout = $DEFAULT_TIMEOUT
) returns Hash is export {
    my $endpoint = "/run?ttl={$ttl}&network_mode={$network-mode}";
    if %env {
        $endpoint ~= "&env=" ~ uri-encode(to-json(%env));
    }

    return api-request($endpoint, 'POST', :body-text($code), :content-type('text/plain'), :$public-key, :$secret-key, :$timeout);
}

#| Execute code asynchronously with automatic language detection
#|
#| Returns: Hash with job_id, detected_language, status ("pending")
sub run-async(
    Str $code,
    :%env,
    Str :$network-mode = 'zerotrust',
    Int :$ttl = $DEFAULT_TTL,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my $endpoint = "/run/async?ttl={$ttl}&network_mode={$network-mode}";
    if %env {
        $endpoint ~= "&env=" ~ uri-encode(to-json(%env));
    }

    return api-request($endpoint, 'POST', :body-text($code), :content-type('text/plain'), :$public-key, :$secret-key);
}

# ============================================================================
# Job Management
# ============================================================================

#| Get job status and results
#|
#| Parameters:
#|   $job-id - Job ID from execute-async or run-async
#|
#| Returns: Hash with job_id, status, result (if completed), timestamps
#|
#| Status values: pending, running, completed, failed, timeout, cancelled
sub get-job(Str $job-id, Str :$public-key, Str :$secret-key) returns Hash is export {
    return api-request("/jobs/{path-id($job-id)}", 'GET', :$public-key, :$secret-key);
}

#| Wait for job completion with exponential backoff polling
#|
#| Parameters:
#|   $job-id - Job ID from execute-async or run-async
#|   :$max-polls - Maximum number of poll attempts (default 100)
#|
#| Returns: Final job result Hash
#|
#| Example:
#|   my %job = execute-async("python", $code);
#|   my %result = wait(%job<job_id>);
#|   say %result<stdout>;
sub wait(
    Str $job-id,
    Int :$max-polls = 100,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my @terminal-states = <completed failed timeout cancelled>;

    for ^$max-polls -> $i {
        my $delay-idx = min($i, @POLL_DELAYS.elems - 1);
        sleep @POLL_DELAYS[$delay-idx] / 1000;

        my %result = get-job($job-id, :$public-key, :$secret-key);
        my $status = %result<status> // '';

        if $status (elem) @terminal-states {
            # Some job payloads nest stdout/stderr/exit_code under "result";
            # flatten them to top level, keeping our job's status & job_id.
            if !(%result<stdout>:exists) && %result<result> ~~ Hash {
                my %nested = %result<result>;
                my $keep-status = %result<status>;
                my $keep-job-id = %result<job_id>;
                %result{$_} = %nested{$_} for %nested.keys;
                %result<status> = $keep-status if $keep-status.defined;
                %result<job_id> = $keep-job-id if $keep-job-id.defined;
            }
            if $status eq 'failed' {
                die ExecutionError.new(
                    "Job failed: " ~ (%result<error> // 'Unknown error'),
                    :exit-code(%result<exit_code>),
                    :stderr(%result<stderr>)
                );
            }
            if $status eq 'timeout' {
                die TimeoutError.new("Job timed out: $job-id");
            }
            return %result;
        }
    }

    die TimeoutError.new("Max polls ($max-polls) exceeded for job $job-id");
}

#| Cancel a running job
#|
#| Returns: Partial output and artifacts collected before cancellation
sub cancel-job(Str $job-id, Str :$public-key, Str :$secret-key) returns Hash is export {
    return api-request("/jobs/{path-id($job-id)}", 'DELETE', :$public-key, :$secret-key);
}

#| List all active jobs for this API key
#|
#| Returns: List of job summary hashes with job_id, language, status, submitted_at
sub list-jobs(Str :$public-key, Str :$secret-key) returns Array is export {
    my %result = api-request('/jobs', 'GET', :$public-key, :$secret-key);
    return (%result<jobs> // %result<items> // []).Array;
}

# ============================================================================
# Languages Cache
# ============================================================================

constant $LANGUAGES_CACHE_TTL = 3600;  # 1 hour in seconds

#| Get languages cache file path
sub languages-cache-path() returns IO::Path {
    my $dir = unsandbox-home-dir();
    return $dir.defined ?? $dir.add('languages.json') !! IO::Path;
}

#| Check if languages cache is valid (less than 1 hour old)
sub is-cache-valid() returns Bool {
    my $cache-path = languages-cache-path();
    return False unless $cache-path.defined && !$cache-path.l && $cache-path.f;

    my $mtime = $cache-path.modified;
    my $age = now - $mtime;
    return $age < $LANGUAGES_CACHE_TTL;
}

#| Read languages from cache
sub read-languages-cache() returns Hash {
    my $cache-path = languages-cache-path();
    # Refuse symlinks and anything but a regular file
    return {} unless $cache-path.defined && !$cache-path.l && $cache-path.f;

    try {
        return from-json($cache-path.slurp);
        CATCH {
            default { return {}; }
        }
    }
}

#| Write languages to cache
sub write-languages-cache(%data) {
    my $cache-path = languages-cache-path();
    return without $cache-path;
    my $dir = $cache-path.parent;
    unless $dir.e { try { $dir.mkdir(0o700) } }

    # Atomic 0600 temp + rename; refuses a symlink at our cache path
    try {
        write-private-atomic($cache-path, to-json(%data));
    }
}

# ============================================================================
# Utility Functions
# ============================================================================

#| Get list of supported programming languages with caching.
#| Languages are cached in ~/.unsandbox/languages.json for 1 hour.
#|
#| Returns: Hash with languages array, count, aliases
sub languages(Str :$public-key, Str :$secret-key) returns Hash is export {
    # Check cache first
    if is-cache-valid() {
        my %cached = read-languages-cache();
        return %cached if %cached;
    }

    # Fetch from API
    my %result = api-request('/languages', 'GET', :$public-key, :$secret-key);

    # Cache result
    write-languages-cache(%result);

    return %result;
}

# ============================================================================
# Session Functions
# ============================================================================

#| List all sessions for this API key
sub session-list(Str :$public-key, Str :$secret-key) returns Array is export {
    my %result = api-request('/sessions', 'GET', :$public-key, :$secret-key);
    return %result<sessions> // [];
}

#| Get session details by ID
sub session-get(Str $session-id, Str :$public-key, Str :$secret-key) returns Hash is export {
    return api-request("/sessions/{path-id($session-id)}", 'GET', :$public-key, :$secret-key);
}

#| Create a new interactive session
sub session-create(
    Str :$network-mode = 'zerotrust',
    Str :$shell = 'bash',
    Str :$multiplexer,
    Str :$os,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my %payload = shell => $shell, network_mode => $network-mode;
    %payload<multiplexer> = $multiplexer if $multiplexer;
    with-os(%payload, $os);
    return api-request('/sessions', 'POST', %payload, :$public-key, :$secret-key);
}

#| Destroy a session
sub session-destroy(Str $session-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/sessions/{path-id($session-id)}", 'DELETE', :$public-key, :$secret-key);
    return True;
}

#| Freeze a session
sub session-freeze(Str $session-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/sessions/{path-id($session-id)}/freeze", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Unfreeze a session
sub session-unfreeze(Str $session-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/sessions/{path-id($session-id)}/unfreeze", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Boost session CPU (1-8 vCPUs)
sub session-boost(Str $session-id, Int $vcpu, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = vcpu => $vcpu;
    api-request("/sessions/{path-id($session-id)}/boost", 'POST', %payload, :$public-key, :$secret-key);
    return True;
}

#| Remove CPU boost from session
sub session-unboost(Str $session-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/sessions/{path-id($session-id)}/unboost", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Execute command in a session
sub session-execute(Str $session-id, Str $command, Str :$public-key, Str :$secret-key) returns Hash is export {
    my %payload = language => 'bash', code => $command;
    my %result = api-request("/sessions/{path-id($session-id)}/execute", 'POST', %payload, :$public-key, :$secret-key);
    # 202 Accepted: our command runs as a job; poll until it finishes
    my $status = %result<status> // '';
    if %result<job_id>.defined && %result<job_id> ne '' && (!%result<stdout>.defined || $status eq 'pending' || $status eq 'running' || $status eq 'queued') {
        my $job-id = path-id(%result<job_id>, 'job id');
        return wait($job-id, :$public-key, :$secret-key);
    }
    return %result;
}

# ============================================================================
# Service Functions
# ============================================================================

#| List all services for this API key
sub service-list(Str :$public-key, Str :$secret-key) returns Array is export {
    my %result = api-request('/services', 'GET', :$public-key, :$secret-key);
    return %result<services> // [];
}

#| Get service details by ID
sub service-get(Str $service-id, Str :$public-key, Str :$secret-key) returns Hash is export {
    return api-request("/services/{path-id($service-id)}", 'GET', :$public-key, :$secret-key);
}

#| Create a new service
sub service-create(
    Str :$name!,
    Str :$ports,
    Str :$domains,
    Str :$bootstrap,
    Str :$network-mode,
    Str :$os,
    Str :$public-key,
    Str :$secret-key
) returns Str is export {
    my %payload = name => $name;
    with-os(%payload, $os);
    %payload<ports> = parse-ports($ports) if $ports;
    %payload<custom_domains> = $domains.split(',') if $domains;
    %payload<bootstrap> = $bootstrap if $bootstrap;
    %payload<network_mode> = $network-mode if $network-mode;
    my %result = api-request('/services', 'POST', %payload, :$public-key, :$secret-key);
    return %result<service_id> // %result<id> // '';
}

#| Destroy a service
sub service-destroy(Str $service-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    return api-request-with-sudo("/services/{path-id($service-id)}", 'DELETE', :$public-key, :$secret-key);
}

#| Freeze a service
sub service-freeze(Str $service-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/services/{path-id($service-id)}/freeze", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Unfreeze a service
sub service-unfreeze(Str $service-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/services/{path-id($service-id)}/unfreeze", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Lock a service (prevent deletion)
sub service-lock(Str $service-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/services/{path-id($service-id)}/lock", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Unlock a service
sub service-unlock(Str $service-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    return api-request-with-sudo("/services/{path-id($service-id)}/unlock", 'POST', :$public-key, :$secret-key);
}

#| Update custom domains for a service
sub service-update-domains(
    Str $service-id,
    @domains,
    Str :$action = 'custom_domains',
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    unless $action eq any(<custom_domains add remove>) {
        die X::AdHoc.new(message => "Invalid domains action '$action': must be 'custom_domains', 'add', or 'remove'");
    }
    my @clean = @domains.map(*.Str.trim).grep(*.chars);
    my %payload = $action => @clean.Array;
    return api-request("/services/{path-id($service-id)}/domains", 'PUT', %payload, :$public-key, :$secret-key);
}

#| Set unfreeze-on-demand for a service
sub service-set-unfreeze-on-demand(Str $service-id, Bool $enabled, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = unfreeze_on_demand => $enabled;
    api-request("/services/{path-id($service-id)}", 'PATCH', %payload, :$public-key, :$secret-key);
    return True;
}

#| Set show-freeze-page for a service
sub service-set-show-freeze-page(Str $service-id, Bool $enabled, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = show_freeze_page => $enabled;
    api-request("/services/{path-id($service-id)}", 'PATCH', %payload, :$public-key, :$secret-key);
    return True;
}

#| Redeploy a service with optional new bootstrap
sub service-redeploy(Str $service-id, Str :$bootstrap, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload;
    %payload<bootstrap> = $bootstrap if $bootstrap;
    api-request("/services/{path-id($service-id)}/redeploy", 'POST', %payload, :$public-key, :$secret-key);
    return True;
}

#| Get service logs
sub service-logs(Str $service-id, Bool :$all = False, Str :$public-key, Str :$secret-key) returns Str is export {
    my $endpoint = "/services/{path-id($service-id)}/logs";
    $endpoint ~= "?all=true" if $all;
    my %result = api-request($endpoint, 'GET', :$public-key, :$secret-key);
    return %result<log> // %result<logs> // '';
}

#| Execute command in a service
sub service-execute(Str $service-id, Str $command, Int :$timeout-ms, Str :$public-key, Str :$secret-key) returns Hash is export {
    my %payload = command => $command;
    %payload<timeout> = $timeout-ms if $timeout-ms;
    my %result = api-request("/services/{path-id($service-id)}/execute", 'POST', %payload, :$public-key, :$secret-key);
    # 202 Accepted: our command runs as a job; poll until it finishes
    if %result<job_id>.defined && %result<job_id> ne '' && !%result<stdout>.defined {
        my $job-id = path-id(%result<job_id>, 'job id');
        return wait($job-id, :$public-key, :$secret-key);
    }
    return %result;
}

#| Get service environment vault
sub service-env-get(Str $service-id, Str :$public-key, Str :$secret-key) returns Str is export {
    my %result = api-request("/services/{path-id($service-id)}/env", 'GET', :$public-key, :$secret-key);
    return %result<content> // '';
}

#| Set service environment vault
sub service-env-set(Str $service-id, Str $content, Str :$public-key, Str :$secret-key) returns Bool is export {
    my ($pk, $sk) = get-credentials(:$public-key, :$secret-key);
    my $url = "{$API_BASE}/services/{path-id($service-id)}/env";
    my $timestamp = now.Int;
    my $signature = sign-request($sk, $timestamp, 'PUT', "/services/{path-id($service-id)}/env", $content);

    # .env content goes through a 0600 file in a private dir: never on argv
    # (ps), byte-exact CR/LF for HMAC, no '@file' interpretation.
    my $tmp-dir = private-tmpdir();
    LEAVE remove-tmpdir($tmp-dir);
    my $body-file = write-body-file($tmp-dir, $content);

    my @args = 'curl', '-s', '--connect-timeout', '30', '--max-time', '120',
               '-w', "\n%\{http_code\}", '-X', 'PUT', $url;
    @args.append: '--data-binary', '@' ~ $body-file.Str;
    my $config = curl-header-config('Content-Type: text/plain', "Authorization: Bearer $pk",
                                    "X-Timestamp: $timestamp", "X-Signature: $signature");

    my $proc = run-curl(@args, $config, :err);
    my $output = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    if $proc.exitcode != 0 {
        die APIError.new("service env set failed: curl exit {$proc.exitcode} $err", :status-code(0), :response($err));
    }
    my ($status-code, $resp-body) = split-http-status($output);
    unless 200 <= $status-code < 300 {
        die APIError.new("service env set failed: HTTP $status-code $resp-body", :$status-code, :response($resp-body));
    }
    return True;
}

#| Delete service environment vault
sub service-env-delete(Str $service-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/services/{path-id($service-id)}/env", 'DELETE', :$public-key, :$secret-key);
    return True;
}

#| Export service environment vault
sub service-env-export(Str $service-id, Str :$public-key, Str :$secret-key) returns Str is export {
    my %result = api-request("/services/{path-id($service-id)}/env/export", 'POST', :$public-key, :$secret-key);
    return %result<env> // %result<content> // '';
}

#| Resize service (change vCPU count)
sub service-resize(Str $service-id, Int $vcpu, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = vcpu => $vcpu;
    api-request("/services/{path-id($service-id)}", 'PATCH', %payload, :$public-key, :$secret-key);
    return True;
}

sub fork-ports($ports) returns Array {
    my @items;
    if $ports ~~ Positional {
        @items = @$ports;
    } elsif $ports ~~ Str {
        @items = $ports.split(',');
    } else {
        die X::AdHoc.new(message => "Invalid ports list");
    }
    die X::AdHoc.new(message => "Invalid ports list") unless @items.elems > 0;
    my @out;
    for @items -> $p {
        die X::AdHoc.new(message => "Invalid ports list") if !$p.defined || $p ~~ Bool;
        my Int $n;
        if $p ~~ Int {
            $n = $p;
        } elsif $p ~~ Str {
            my $s = $p.trim;
            die X::AdHoc.new(message => "Invalid ports list") unless $s ~~ /^ <[0..9]>+ $/;
            $n = $s.Int;
        } else {
            die X::AdHoc.new(message => "Invalid ports list");
        }
        die X::AdHoc.new(message => "Invalid ports list") if $n < 1 || $n > 65535;
        @out.push($n);
    }
    return @out.Array;
}

#| Fork a service into a new service (POST /services/{id}/fork)
sub service-fork(
    Str $service-id,
    Str :$name,
    :$ports,
    :$vcpu,
    Str :$network,
    Bool :$start,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my $sid = path-id($service-id);
    my %payload;
    %payload<name> = $name if $name.defined && $name ne '';
    if $ports.defined {
        my Bool $empty-str = ($ports ~~ Str && $ports eq '');
        my Bool $empty-pos = ($ports ~~ Positional && $ports.elems == 0);
        unless $empty-str || $empty-pos {
            %payload<ports> = fork-ports($ports);
        }
    }
    if $vcpu.defined {
        if $vcpu ~~ Bool || !($vcpu ~~ Int) || $vcpu < 1 || $vcpu > 8 {
            die X::AdHoc.new(message => "vcpu must be an integer 1-8");
        }
        %payload<vcpu> = $vcpu;
    }
    if $network.defined && $network ne '' {
        unless $network eq 'zerotrust' || $network eq 'semitrusted' {
            die X::AdHoc.new(message => "network must be 'zerotrust' or 'semitrusted'");
        }
        %payload<network_mode> = $network;
    }
    if $start.defined {
        %payload<start> = $start;
    }
    my $body-json = %payload.elems ?? to-json(%payload) !! '{}';
    return api-request("/services/{$sid}/fork", 'POST', :body-text($body-json), :$public-key, :$secret-key);
}

sub with-max-unattended(%payload, $max-unattended) {
    if $max-unattended.defined {
        if $max-unattended ~~ Bool || !($max-unattended ~~ Int) || $max-unattended < 1 || $max-unattended > 100 {
            die X::AdHoc.new(message => "max_unattended must be an integer between 1 and 100");
        }
        %payload<max_unattended> = $max-unattended;
    }
    return %payload;
}

#| Get a service's cron entries (GET /services/{id}/cron)
sub service-cron-get(
    Str $service-id,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my $sid = path-id($service-id);
    return api-request("/services/{$sid}/cron", 'GET', :$public-key, :$secret-key);
}

#| Set a service's cron entries (PUT /services/{id}/cron)
sub service-cron-set(
    Str $service-id,
    $schedule,
    Str $command = '',
    :$max-unattended,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my $sid = path-id($service-id);
    my @entries;
    if $schedule ~~ Positional {
        for $schedule.list -> $e {
            unless $e ~~ Associative {
                die X::AdHoc.new(message => "Schedule and command are required");
            }
            my $s = $e<schedule> // '';
            my $c = $e<command> // '';
            if ~$s eq '' || ~$c eq '' {
                die X::AdHoc.new(message => "Schedule and command are required");
            }
            @entries.push({ schedule => ~$s, command => ~$c });
        }
    } else {
        if !$schedule.defined || ~$schedule eq '' || $command eq '' {
            die X::AdHoc.new(message => "Schedule and command are required");
        }
        @entries.push({ schedule => ~$schedule, command => $command });
    }
    if @entries.elems == 0 {
        die X::AdHoc.new(message => "Schedule and command are required");
    }
    my %payload = entries => @entries;
    with-max-unattended(%payload, $max-unattended);
    my $body-json = to-json(%payload, :!pretty);
    return api-request("/services/{$sid}/cron", 'PUT', :body-text($body-json), :$public-key, :$secret-key);
}

#| Sync cron entries from /etc/crontabs/root (PUT /services/{id}/cron with {"sync_crontab": true})
sub service-cron-sync(
    Str $service-id,
    :$max-unattended,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my $sid = path-id($service-id);
    my %payload = sync_crontab => True;
    with-max-unattended(%payload, $max-unattended);
    my $body-json = to-json(%payload, :!pretty);
    return api-request("/services/{$sid}/cron", 'PUT', :body-text($body-json), :$public-key, :$secret-key);
}

#| Remove all cron entries for a service (DELETE /services/{id}/cron)
sub service-cron-clear(
    Str $service-id,
    Str :$public-key,
    Str :$secret-key
) returns Hash is export {
    my $sid = path-id($service-id);
    return api-request("/services/{$sid}/cron", 'DELETE', :$public-key, :$secret-key);
}

# ============================================================================
# Snapshot Functions
# ============================================================================

#| List all snapshots for this API key
sub snapshot-list(Str :$public-key, Str :$secret-key) returns Array is export {
    my %result = api-request('/snapshots', 'GET', :$public-key, :$secret-key);
    return %result<snapshots> // [];
}

#| Get snapshot details by ID
sub snapshot-get(Str $snapshot-id, Str :$public-key, Str :$secret-key) returns Hash is export {
    return api-request("/snapshots/{path-id($snapshot-id)}", 'GET', :$public-key, :$secret-key);
}

#| Create snapshot from a session
sub snapshot-session(Str $session-id, Str :$name, Bool :$hot = False, Str :$public-key, Str :$secret-key) returns Str is export {
    my $path = "/sessions/{path-id($session-id, 'session ID')}/snapshot";
    my %payload = hot => $hot;
    %payload<name> = $name if $name;
    my %result = api-request($path, 'POST', %payload, :$public-key, :$secret-key);
    return %result<id> // %result<snapshot_id> // '';
}

#| Create snapshot from a service
sub snapshot-service(Str $service-id, Str :$name, Bool :$hot = False, Str :$public-key, Str :$secret-key) returns Str is export {
    my $path = "/services/{path-id($service-id, 'service ID')}/snapshot";
    my %payload = hot => $hot;
    %payload<name> = $name if $name;
    my %result = api-request($path, 'POST', %payload, :$public-key, :$secret-key);
    return %result<id> // %result<snapshot_id> // '';
}

#| Restore a snapshot
sub snapshot-restore(Str $snapshot-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/snapshots/{path-id($snapshot-id)}/restore", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Delete a snapshot
sub snapshot-delete(Str $snapshot-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    return api-request-with-sudo("/snapshots/{path-id($snapshot-id)}", 'DELETE', :$public-key, :$secret-key);
}

#| Lock a snapshot (prevent deletion)
sub snapshot-lock(Str $snapshot-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/snapshots/{path-id($snapshot-id)}/lock", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Unlock a snapshot
sub snapshot-unlock(Str $snapshot-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    return api-request-with-sudo("/snapshots/{path-id($snapshot-id)}/unlock", 'POST', :$public-key, :$secret-key);
}

#| Clone a snapshot to create a new session or service
sub snapshot-clone(
    Str $snapshot-id,
    Str :$clone-type!,      # "session" or "service"
    Str :$name,             # name for cloned service
    Str :$ports,            # ports for cloned service
    Str :$shell,            # shell for cloned session
    Str :$public-key,
    Str :$secret-key
) returns Str is export {
    my %payload = type => $clone-type;
    %payload<name> = $name if $name;
    %payload<ports> = parse-ports($ports) if $ports;
    %payload<shell> = $shell if $shell;
    my %result = api-request("/snapshots/{path-id($snapshot-id)}/clone", 'POST', %payload, :$public-key, :$secret-key);
    return %result<service_id> // %result<session_id> // %result<id> // '';
}

# ============================================================================
# Image Functions
# ============================================================================

#| List images (filter: owned, shared, public, or all)
sub image-list(Str :$filter, Str :$public-key, Str :$secret-key) returns Array is export {
    my $endpoint = '/images';
    $endpoint ~= '/' ~ uri-encode($filter) if $filter.defined && $filter ne '';
    my %result = api-request($endpoint, 'GET', :$public-key, :$secret-key);
    return %result<images> // [];
}

#| Get image details by ID
sub image-get(Str $image-id, Str :$public-key, Str :$secret-key) returns Hash is export {
    return api-request("/images/{path-id($image-id)}", 'GET', :$public-key, :$secret-key);
}

#| Publish an image from a service or snapshot
sub image-publish(
    Str :$source-type!,     # "service" or "snapshot"
    Str :$source-id!,
    Str :$name,
    Str :$description,
    Str :$public-key,
    Str :$secret-key
) returns Str is export {
    my %payload = source_type => $source-type, source_id => $source-id;
    %payload<name> = $name if $name;
    %payload<description> = $description if $description;
    my %result = api-request('/images', 'POST', %payload, :$public-key, :$secret-key);
    return %result<job_id> // %result<id> // '';
}

#| Delete an image
sub image-delete(Str $image-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    return api-request-with-sudo("/images/{path-id($image-id)}", 'DELETE', :$public-key, :$secret-key);
}

#| Lock an image (prevent deletion)
sub image-lock(Str $image-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    api-request("/images/{path-id($image-id)}/lock", 'POST', :$public-key, :$secret-key);
    return True;
}

#| Unlock an image
sub image-unlock(Str $image-id, Str :$public-key, Str :$secret-key) returns Bool is export {
    return api-request-with-sudo("/images/{path-id($image-id)}/unlock", 'POST', :$public-key, :$secret-key);
}

#| Set image visibility (private, unlisted, public)
sub image-set-visibility(Str $image-id, Str $visibility, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = visibility => $visibility;
    api-request("/images/{path-id($image-id)}/visibility", 'POST', %payload, :$public-key, :$secret-key);
    return True;
}

#| Grant access to an image for another API key
sub image-grant-access(Str $image-id, Str $trusted-api-key, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = api_key => $trusted-api-key;
    api-request("/images/{path-id($image-id)}/grant", 'POST', %payload, :$public-key, :$secret-key);
    return True;
}

#| Revoke access to an image from another API key
sub image-revoke-access(Str $image-id, Str $trusted-api-key, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = api_key => $trusted-api-key;
    api-request("/images/{path-id($image-id)}/revoke", 'POST', %payload, :$public-key, :$secret-key);
    return True;
}

#| List trusted API keys for an image
sub image-list-trusted(Str $image-id, Str :$public-key, Str :$secret-key) returns Array is export {
    my %result = api-request("/images/{path-id($image-id)}/trusted", 'GET', :$public-key, :$secret-key);
    return %result<trusted_keys> // [];
}

#| Transfer image ownership to another API key
sub image-transfer(Str $image-id, Str $to-api-key, Str :$public-key, Str :$secret-key) returns Bool is export {
    my %payload = to_api_key => $to-api-key;
    return api-request-with-sudo("/images/{path-id($image-id)}/transfer", 'POST', %payload, :$public-key, :$secret-key);
}

#| Spawn a new service from an image
sub image-spawn(
    Str $image-id,
    Str :$name,
    Str :$ports,
    Str :$bootstrap,
    Str :$network-mode,
    Str :$public-key,
    Str :$secret-key
) returns Str is export {
    my %payload;
    %payload<name> = $name if $name;
    %payload<ports> = parse-ports($ports) if $ports;
    %payload<bootstrap> = $bootstrap if $bootstrap;
    %payload<network_mode> = $network-mode if $network-mode;
    my %result = api-request("/images/{path-id($image-id)}/spawn", 'POST', %payload, :$public-key, :$secret-key);
    return %result<service_id> // %result<id> // '';
}

#| Clone an image
sub image-clone(Str $image-id, Str :$name, Str :$description, Str :$public-key, Str :$secret-key) returns Str is export {
    my %payload;
    %payload<name> = $name if $name;
    %payload<description> = $description if $description;
    my %result = api-request("/images/{path-id($image-id)}/clone", 'POST', %payload, :$public-key, :$secret-key);
    return %result<id> // '';
}

# ============================================================================
# PaaS Logs Functions — portal: GET {PORTAL}/logs/{source}[/stream]
# ============================================================================

sub logs-query(@pairs) {
    my @parts = @pairs.grep({ .value.defined && .value ne '' }).map({ .key ~ '=' ~ uri-encode(.value.Str) });
    return @parts ?? '?' ~ @parts.join('&') !! '';
}

#| curl argv for a signed portal GET. HMAC covers "ts:GET:<path>:" (path only,
#| no query) — the portal verifies conn.request_path. Only the derived signature
#| reaches curl, and only through our curl config on stdin (never argv); the
#| secret stays in this process. Returns (@args, $config) for run-curl.
sub portal-curl-args(Str $path, Str $url, @extra, Str :$public-key, Str :$secret-key, Int :$account-index = -1) {
    my ($pk, $sk) = ($public-key.defined && $secret-key.defined)
        ?? ($public-key, $secret-key) !! get-credentials(:$account-index);
    my @args = 'curl', '-s', '--connect-timeout', '30', |@extra;
    my @headers = 'User-Agent: un-cli/2.0', "Authorization: Bearer $pk";
    if $sk {
        my $timestamp = now.Int;
        @headers.push: "X-Timestamp: $timestamp", "X-Signature: {sign-request($sk, $timestamp, 'GET', $path, '')}";
    }
    @args.append: '-w', "\n__UN_HTTP__%\{http_code}\n", $url;
    return (@args, curl-header-config(@headers));
}

#| Batch logs request: returns (http-code, body); code 0 on network failure.
sub portal-logs-get(Str $source, Int $lines, $since, $grep, $level, *%cred) is export {
    my $path = "/logs/$source";
    my $url = $PORTAL_BASE ~ $path ~ logs-query((lines => $lines.Str, since => $since, grep => $grep, level => $level));
    my ($args, $config) = portal-curl-args($path, $url, ('--max-time', '120'), |%cred);
    my $proc = run-curl(@$args, $config);
    my $out = $proc.out.slurp(:close);
    if $out ~~ / ^ (.*) \n '__UN_HTTP__' (\d+) \n? $ / {
        return ($1.Int, ~$0);
    }
    return (0, $out);
}

#| Fetch batch logs from the portal. Returns the raw JSON response body.
#| source: "all", "api", "portal", "pool/cammy", "pool/ai"
#| lines: number of lines (1-10000); since: "1m", "5m", "1h", "1d"
#| grep: optional filter pattern; level: optional minimum level
sub logs-fetch(
    Str :$source = 'all',
    Int :$lines = 100,
    Str :$since = '5m',
    Str :$grep,
    Str :$level,
    Str :$public-key,
    Str :$secret-key
) returns Str is export {
    my ($code, $body) = portal-logs-get($source, $lines, $since, $grep, $level, :$public-key, :$secret-key);
    return $body;
}

#| One SSE connection; returns (http-code, last-recv).
sub logs-stream-once(Str $source, $grep, $level, $since, &callback, Int $last-recv is copy, *%cred) {
    my $path = "/logs/$source/stream";
    my $url = $PORTAL_BASE ~ $path ~ logs-query((grep => $grep, level => $level, since => $since));
    my ($args, $config) = portal-curl-args($path, $url, ('-N', '--http1.1', '-H', 'Accept: text/event-stream', '--speed-time', '120', '--speed-limit', '1'), |%cred);
    my $proc = run-curl(@$args, $config);
    my $code = 0;
    for $proc.out.lines -> $line {
        if $line.starts-with('__UN_HTTP__') {
            $code = $line.substr(11).trim.Int;
        } elsif $line.starts-with('data: ') {
            my $payload = $line.substr(6);
            next if $payload eq ':keepalive';
            my $obj = try from-json($payload);
            if $obj ~~ Associative {
                if $obj<line>:exists {
                    &callback($obj<source> // Str, $obj<line>.Str);
                    $last-recv = now.Int;
                }
            } else {
                &callback(Str, $payload);
                $last-recv = now.Int;
            }
        }
    }
    $proc.out.close;
    return ($code, $last-recv);
}

#| Stream logs via SSE (blocking). callback(source, line) per log line.
#| Reconnects with backoff (2s doubling to 30s) and since=<gap>s; returns the
#| HTTP status that ended it (401/403 = auth failed).
sub logs-stream(
    Str :$source = 'all',
    Str :$grep,
    Str :$level,
    :&callback = -> $s, $l { say $l },
    Bool :$reconnect = True,
    Str :$public-key,
    Str :$secret-key,
    Int :$account-index = -1
) returns Int is export {
    my $delay = 2;
    my $is-reconnect = False;
    my $last-recv = 0;
    loop {
        my $since = ($is-reconnect && $last-recv > 0) ?? "{max(10, now.Int - $last-recv + 5)}s" !! Str;
        my $t0 = now.Int;
        my ($code, $lr) = logs-stream-once($source, $grep, $level, $since, &callback, $last-recv,
                                            :$public-key, :$secret-key, :$account-index);
        $last-recv = $lr;
        $delay = 2 if now.Int - $t0 > 30;
        return $code if $code == 401 || $code == 403;
        return $code unless $code == 200 || $code == 0 || $code >= 500;
        return $code unless $reconnect;
        sleep $delay;
        $delay = min(30, $delay * 2);
        $is-reconnect = True;
    }
}

# ============================================================================
# Key Validation
# ============================================================================

#| Validate API keys and get account info
sub validate-keys(Str :$public-key, Str :$secret-key) returns Hash is export {
    my ($pk, $sk) = get-credentials(:$public-key, :$secret-key);

    my $url = "{$API_BASE}/keys/validate";
    my $timestamp = now.Int;
    my $signature = sign-request($sk, $timestamp, 'POST', '/keys/validate', '');

    my @args = 'curl', '-s', '--connect-timeout', '30', '--max-time', '120',
               '-w', "\n%\{http_code\}", '-X', 'POST', $url;
    my $config = curl-header-config('Content-Type: application/json', "Authorization: Bearer $pk",
                                    "X-Timestamp: $timestamp", "X-Signature: $signature");

    my $proc = run-curl(@args, $config, :err);
    my $output = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    if $proc.exitcode != 0 {
        die APIError.new("key validation failed: curl exit {$proc.exitcode} $err", :status-code(0), :response($err));
    }
    my ($status-code, $resp-body) = split-http-status($output);
    unless 200 <= $status-code < 300 {
        die APIError.new("key validation failed: HTTP $status-code $resp-body", :$status-code, :response($resp-body));
    }
    return from-json($resp-body);
}

# ============================================================================
# Utility Functions
# ============================================================================

#| Check API health
sub health-check(Str :$public-key, Str :$secret-key) returns Bool is export {
    try {
        my %result = api-request('/health', 'GET', :$public-key, :$secret-key);
        return %result<status> eq 'ok';
        CATCH { default { return False; } }
    }
}

#| Get SDK version
sub version() returns Str is export {
    return '4.4.0';
}

#| Detect programming language from file extension or shebang
#|
#| Returns: Language name or Nil if undetected
sub detect-language(Str $filename) returns Str is export {
    # Compound suffixes first, before our single-extension lookup
    return 'deno'   if $filename.ends-with('.deno.ts');
    return 'dotnet' if $filename.ends-with('.dotnet.cs');

    my $ext = $filename.IO.extension;

    return %EXT_MAP{$ext} if %EXT_MAP{$ext}:exists;

    # Try reading shebang
    if $filename.IO.e {
        my $first-line = $filename.IO.lines.head;
        return detect-language-from-shebang($first-line) if $first-line.defined;
    }

    return Nil;
}

#| Detect language from a "#!" first line, like detect_language_from_shebang()
#| in clients/c/src/un.c: direct paths ("#!/usr/bin/python3") and env style
#| ("#!/usr/bin/env python3", "#!/usr/bin/env -S deno run").
#|
#| Returns: Language name or Nil if undetected
sub detect-language-from-shebang(Str $code) returns Str is export {
    return Nil unless $code.defined && $code.starts-with('#!');
    my $line = ($code.substr(2).split(/\n|\r/, 2)[0]) // '';
    my $via-env = False;
    for $line.split(/<[\ \t]>+/, :skip-empty) -> $t {
        my $tok = $t;
        if $via-env {
            if $tok.starts-with('-') {
                # "-S" may be glued to its command: "-Sdeno"
                if $tok.chars > 2 && $tok.substr(1, 1) eq 'S' { $tok = $tok.substr(2) } else { next }
            } elsif $tok.contains('=') {
                next;  # env VAR=value assignment
            }
        }
        my $base = $tok.split('/').tail;
        return Nil if $base eq '';
        if !$via-env && $base eq 'env' {
            $via-env = True;
            next;
        }
        return %SHEBANG_MAP{$base} if %SHEBANG_MAP{$base}:exists;
        # Strip a version suffix: "python3.12" -> python, "gforth-0.7" -> gforth
        my $stripped = $base.subst(/<[0..9.\-]>+ $/, '');
        return %SHEBANG_MAP{$stripped} if $stripped ne '' && $stripped ne $base && (%SHEBANG_MAP{$stripped}:exists);
        return Nil;
    }
    return Nil;
}

# ============================================================================
# Client Class
# ============================================================================

#| Unsandbox API client with stored credentials
#|
#| Example:
#|   my $client = Client.new(:public-key<unsb-pk-...>, :secret-key<unsb-sk-...>);
#|   my %result = $client.execute("python", 'print("Hello")');
#|
#|   # Or load from environment/config automatically:
#|   my $client = Client.new;
#|   my %result = $client.execute("python", $code);
class Client is export {
    has Str $.public-key;
    has Str $.secret-key;

    #| Initialize client with credentials
    #|
    #| Parameters:
    #|   :$public-key - API public key (unsb-pk-...)
    #|   :$secret-key - API secret key (unsb-sk-...)
    #|   :$account-index - Account index in ~/.unsandbox/accounts.csv (default 0)
    method new(Str :$public-key, Str :$secret-key, Int :$account-index = 0) {
        my ($pk, $sk) = get-credentials(:$public-key, :$secret-key, :$account-index);
        self.bless(:public-key($pk), :secret-key($sk));
    }

    #| Execute code synchronously. See module execute() for parameters.
    method execute(Str $language, Str $code, *%opts) returns Hash {
        return execute($language, $code, :$.public-key, :$.secret-key, |%opts);
    }

    #| Execute code asynchronously. See module execute-async() for parameters.
    method execute-async(Str $language, Str $code, *%opts) returns Hash {
        return execute-async($language, $code, :$.public-key, :$.secret-key, |%opts);
    }

    #| Execute with auto-detect. See module run() for parameters.
    method run(Str $code, *%opts) returns Hash {
        return run($code, :$.public-key, :$.secret-key, |%opts);
    }

    #| Execute async with auto-detect. See module run-async() for parameters.
    method run-async(Str $code, *%opts) returns Hash {
        return run-async($code, :$.public-key, :$.secret-key, |%opts);
    }

    #| Get job status. See module get-job() for details.
    method get-job(Str $job-id) returns Hash {
        return get-job($job-id, :$.public-key, :$.secret-key);
    }

    #| Wait for job completion. See module wait() for details.
    method wait(Str $job-id, *%opts) returns Hash {
        return wait($job-id, :$.public-key, :$.secret-key, |%opts);
    }

    #| Cancel a job. See module cancel-job() for details.
    method cancel-job(Str $job-id) returns Hash {
        return cancel-job($job-id, :$.public-key, :$.secret-key);
    }

    #| List active jobs. See module list-jobs() for details.
    method list-jobs() returns Array {
        return list-jobs(:$.public-key, :$.secret-key);
    }

    #| Get supported languages.
    method languages() returns Hash {
        return languages(:$.public-key, :$.secret-key);
    }

    # Session methods
    method session-list() returns Array { return session-list(:$.public-key, :$.secret-key); }
    method session-get(Str $id) returns Hash { return session-get($id, :$.public-key, :$.secret-key); }
    method session-create(*%opts) returns Hash { return session-create(:$.public-key, :$.secret-key, |%opts); }
    method session-destroy(Str $id) returns Bool { return session-destroy($id, :$.public-key, :$.secret-key); }
    method session-freeze(Str $id) returns Bool { return session-freeze($id, :$.public-key, :$.secret-key); }
    method session-unfreeze(Str $id) returns Bool { return session-unfreeze($id, :$.public-key, :$.secret-key); }
    method session-boost(Str $id, Int $vcpu) returns Bool { return session-boost($id, $vcpu, :$.public-key, :$.secret-key); }
    method session-unboost(Str $id) returns Bool { return session-unboost($id, :$.public-key, :$.secret-key); }
    method session-execute(Str $id, Str $cmd) returns Hash { return session-execute($id, $cmd, :$.public-key, :$.secret-key); }

    # Service methods
    method service-list() returns Array { return service-list(:$.public-key, :$.secret-key); }
    method service-get(Str $id) returns Hash { return service-get($id, :$.public-key, :$.secret-key); }
    method service-create(*%opts) returns Str { return service-create(:$.public-key, :$.secret-key, |%opts); }
    method service-destroy(Str $id) returns Bool { return service-destroy($id, :$.public-key, :$.secret-key); }
    method service-freeze(Str $id) returns Bool { return service-freeze($id, :$.public-key, :$.secret-key); }
    method service-unfreeze(Str $id) returns Bool { return service-unfreeze($id, :$.public-key, :$.secret-key); }
    method service-lock(Str $id) returns Bool { return service-lock($id, :$.public-key, :$.secret-key); }
    method service-unlock(Str $id) returns Bool { return service-unlock($id, :$.public-key, :$.secret-key); }
    method service-redeploy(Str $id, *%opts) returns Bool { return service-redeploy($id, :$.public-key, :$.secret-key, |%opts); }
    method service-logs(Str $id, *%opts) returns Str { return service-logs($id, :$.public-key, :$.secret-key, |%opts); }
    method service-execute(Str $id, Str $cmd, *%opts) returns Hash { return service-execute($id, $cmd, :$.public-key, :$.secret-key, |%opts); }
    method service-resize(Str $id, Int $vcpu) returns Bool { return service-resize($id, $vcpu, :$.public-key, :$.secret-key); }

    # Snapshot methods
    method snapshot-list() returns Array { return snapshot-list(:$.public-key, :$.secret-key); }
    method snapshot-get(Str $id) returns Hash { return snapshot-get($id, :$.public-key, :$.secret-key); }
    method snapshot-session(Str $id, *%opts) returns Str { return snapshot-session($id, :$.public-key, :$.secret-key, |%opts); }
    method snapshot-service(Str $id, *%opts) returns Str { return snapshot-service($id, :$.public-key, :$.secret-key, |%opts); }
    method snapshot-restore(Str $id) returns Bool { return snapshot-restore($id, :$.public-key, :$.secret-key); }
    method snapshot-delete(Str $id) returns Bool { return snapshot-delete($id, :$.public-key, :$.secret-key); }
    method snapshot-lock(Str $id) returns Bool { return snapshot-lock($id, :$.public-key, :$.secret-key); }
    method snapshot-unlock(Str $id) returns Bool { return snapshot-unlock($id, :$.public-key, :$.secret-key); }
    method snapshot-clone(Str $id, *%opts) returns Str { return snapshot-clone($id, :$.public-key, :$.secret-key, |%opts); }

    # Image methods
    method image-list(*%opts) returns Array { return image-list(:$.public-key, :$.secret-key, |%opts); }
    method image-get(Str $id) returns Hash { return image-get($id, :$.public-key, :$.secret-key); }
    method image-publish(*%opts) returns Str { return image-publish(:$.public-key, :$.secret-key, |%opts); }
    method image-delete(Str $id) returns Bool { return image-delete($id, :$.public-key, :$.secret-key); }
    method image-lock(Str $id) returns Bool { return image-lock($id, :$.public-key, :$.secret-key); }
    method image-unlock(Str $id) returns Bool { return image-unlock($id, :$.public-key, :$.secret-key); }
    method image-set-visibility(Str $id, Str $v) returns Bool { return image-set-visibility($id, $v, :$.public-key, :$.secret-key); }
    method image-grant-access(Str $id, Str $key) returns Bool { return image-grant-access($id, $key, :$.public-key, :$.secret-key); }
    method image-revoke-access(Str $id, Str $key) returns Bool { return image-revoke-access($id, $key, :$.public-key, :$.secret-key); }
    method image-list-trusted(Str $id) returns Array { return image-list-trusted($id, :$.public-key, :$.secret-key); }
    method image-transfer(Str $id, Str $key) returns Bool { return image-transfer($id, $key, :$.public-key, :$.secret-key); }
    method image-spawn(Str $id, *%opts) returns Str { return image-spawn($id, :$.public-key, :$.secret-key, |%opts); }
    method image-clone(Str $id, *%opts) returns Str { return image-clone($id, :$.public-key, :$.secret-key, |%opts); }

    # Logs methods
    method logs-fetch(*%opts) returns Str { return logs-fetch(:$.public-key, :$.secret-key, |%opts); }
    method logs-stream(*%opts) returns Bool { return logs-stream(:$.public-key, :$.secret-key, |%opts); }

    # Utility methods
    method validate-keys() returns Hash { return validate-keys(:$.public-key, :$.secret-key); }
    method health-check() returns Bool { return health-check(:$.public-key, :$.secret-key); }
    method version() returns Str { return version(); }
}

# ============================================================================
# CLI Interface
# ============================================================================

sub uri-encode(Str $s) {
    return $s.subst(/<-[A..Za..z0..9\-_.~]>/, { .encode.list.map({ '%' ~ .fmt('%02X') }).join }, :g);
}

sub require-arg(@args, Int $i is rw, Str $flag --> Str) {
    if $i + 1 >= @args.elems {
        note "{$RED}Error: {$flag} requires a value{$RESET}";
        exit 1;
    }
    $i++;
    return ~@args[$i];
}

sub parse-vcpu-arg(@args, Int $i --> Int) {
    my $flag = @args[$i];
    unless $i + 1 < @args.elems {
        note "{$RED}Error: $flag requires an integer 1-8{$RESET}";
        exit 1;
    }
    my $raw = @args[$i + 1] // '';
    unless $raw ~~ /^ \d+ $/ {
        note "{$RED}Error: $flag requires an integer 1-8, got: $raw{$RESET}";
        exit 1;
    }
    my Int $n = $raw.Int;
    unless 1 <= $n <= 8 {
        note "{$RED}Error: $flag requires an integer 1-8, got: $raw{$RESET}";
        exit 1;
    }
    return $n;
}

sub encode-input-files(@input-files) {
    my @files;
    for @input-files -> $entry {
        my ($filepath, $preserve-path) = $entry ~~ Hash
            ?? ($entry<path>, $entry<preserve-path>)
            !! ($entry, False);
        unless $filepath.IO.e {
            note "{$RED}Error: Input file not found: $filepath{$RESET}";
            exit 1;
        }
        my $content = $filepath.IO.slurp(:bin);
        @files.push({
            filename => ($preserve-path ?? $filepath !! $filepath.IO.basename),
            content => base64-encode($content)
        });
    }
    return @files;
}

sub cmd-execute(@args, Int :$account-index = -1) {
    my ($public-key, $secret-key) = get-credentials(:$account-index);
    my $source-file = '';
    my %env-vars;
    my @input-files;
    my $artifacts = False;
    my $output-dir = '.';
    my $network = '';
    my $vcpu = 0;
    my $inline-language = '';

    # Parse arguments
    my Int $i = 0;
    while $i < @args.elems {
        given @args[$i] {
            when '-s' {
                $inline-language = require-arg(@args, $i, '-s');
            }
            when '-e' | '--env' {
                my $pair = require-arg(@args, $i, ~$_);
                my $eq = $pair.index('=');
                if !$eq.defined || $eq < 1 {
                    note "{$RED}Error: Invalid env format '$pair' (expected KEY=VAL){$RESET}";
                    exit 1;
                }
                %env-vars{$pair.substr(0, $eq)} = $pair.substr($eq + 1);
            }
            when '-f' | '--file' {
                @input-files.push({ path => require-arg(@args, $i, ~$_), preserve-path => False });
            }
            when '-F' | '--file-path' {
                @input-files.push({ path => require-arg(@args, $i, ~$_), preserve-path => True });
            }
            when '-a' | '--artifacts' {
                $artifacts = True;
            }
            when '-o' | '--output' | '--output-dir' {
                # -o DIR implies -a
                $output-dir = require-arg(@args, $i, ~$_);
                $artifacts = True;
            }
            when '-n' | '--network' {
                $network = require-arg(@args, $i, ~$_);
            }
            when '-v' | '--vcpu' {
                $vcpu = parse-vcpu-arg(@args, $i);
                $i++;
            }
            default {
                if @args[$i].starts-with('-') {
                    note "{$RED}Unknown option: {@args[$i]}$RESET";
                    exit 1;
                } else {
                    $source-file = @args[$i];
                }
            }
        }
        $i++;
    }

    unless $source-file {
        note "Usage: un.raku [options] <source_file>";
        exit 1;
    }

    my ($code, $language);
    if $inline-language {
        # -s LANGUAGE CODE: inline code
        $code = $source-file;
        $language = $inline-language;
    } else {
        unless $source-file.IO.e {
            note "{$RED}Error: File not found: $source-file{$RESET}";
            exit 1;
        }

        # Read source file
        $code = $source-file.IO.slurp;
        $language = detect-language($source-file);
    }

    unless $language {
        note "{$RED}Error: Cannot detect language for $source-file{$RESET}";
        exit 1;
    }

    # Build request payload
    my %payload = language => $language, code => $code;
    with-os(%payload, $TARGET-OS);

    # Add environment variables
    %payload<env> = %env-vars if %env-vars;

    # Add input files
    if @input-files {
        my @files = encode-input-files(@input-files);
        %payload<input_files> = @files;
    }

    # Add options
    %payload<return_artifact> = True if $artifacts;
    %payload<network_mode> = $network if $network;
    %payload<vcpu> = $vcpu if $vcpu > 0;

    # Execute
    my %result = api-request('/execute', 'POST', %payload, :$public-key, :$secret-key);
    # HTTP 202 Accepted: our code runs as a job; poll its job_id until done
    if %result<job_id>.defined && %result<job_id> ne '' && !%result<stdout>.defined {
        my $job-id = path-id(%result<job_id>, 'job id');
        %result = wait($job-id, :$public-key, :$secret-key);
    }

    # Print output
    if %result<stdout> {
        print "{$BLUE}{%result<stdout>}{$RESET}";
    }
    if %result<stderr> {
        note "{$RED}{%result<stderr>}{$RESET}";
    }

    # Save artifacts
    if $artifacts && %result<artifacts> {
        mkdir $output-dir unless $output-dir.IO.d;
        for %result<artifacts>.list -> %artifact {
            my $filename = %artifact<filename>;
            unless is-safe-artifact-filename($filename) {
                note "{$RED}Error: refusing unsafe artifact filename '{$filename // '(null)'}'{$RESET}";
                exit 1;
            }
            my $content = base64-decode(~(%artifact<content_base64> // ''));
            # $filename is a validated basename, so our path stays inside $output-dir
            my $path = "$output-dir/$filename";
            # Refuse symlinks; O_EXCL temp + rename, owner-only rwx (0700)
            {
                write-private-atomic($path, $content, :mode(0o700));
                CATCH {
                    default {
                        note "{$RED}Error: could not write artifact $path: {.message}{$RESET}";
                        exit 1;
                    }
                }
            }
            note "{$GREEN}Saved: $path{$RESET}";
        }
    }

    my $raw-code = %result<exit_code>;
    my Int $exit-code = 0;
    if $raw-code.defined {
        my $num = try { +$raw-code };
        $exit-code = ($num.defined && $num == $num.Int) ?? $num.Int !! 1;
    }
    my $job-status = %result<status> // '';
    $exit-code = 1 if $exit-code == 0 && $job-status eq any(<failed timeout cancelled>);
    my $final-code = $exit-code == 0 ?? 0 !! (1 <= $exit-code <= 255 ?? $exit-code !! 1);
    exit $final-code;
}

sub cmd-session(@args, Int :$account-index = -1) {
    my ($public-key, $secret-key) = get-credentials(:$account-index);
    my $list-mode = False;
    my $kill-id = '';
    my $freeze-id = '';
    my $unfreeze-id = '';
    my $boost-id = '';
    my $unboost-id = '';
    my $snapshot-id = '';
    my $snapshot-name = '';
    my $hot = False;
    my $shell = '';
    my $network = '';
    my $multiplexer = '';
    my $vcpu = 0;
    my $vcpu-set = False;
    my @input-files;

    # Parse arguments
    my $i = 0;
    while $i < @args.elems {
        given @args[$i] {
            when '--list' {
                $list-mode = True;
            }
            when '--kill' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --kill requires a session ID{$RESET}";
                    exit 1;
                }
                $i++;
                $kill-id = @args[$i];
            }
            when '--freeze' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --freeze requires a session ID{$RESET}";
                    exit 1;
                }
                $i++;
                $freeze-id = @args[$i];
            }
            when '--unfreeze' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --unfreeze requires a session ID{$RESET}";
                    exit 1;
                }
                $i++;
                $unfreeze-id = @args[$i];
            }
            when '--boost' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --boost requires a session ID{$RESET}";
                    exit 1;
                }
                $i++;
                $boost-id = @args[$i];
            }
            when '--unboost' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --unboost requires a session ID{$RESET}";
                    exit 1;
                }
                $i++;
                $unboost-id = @args[$i];
            }
            when '--snapshot' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --snapshot requires a session ID{$RESET}";
                    exit 1;
                }
                $i++;
                $snapshot-id = @args[$i];
            }
            when '--snapshot-name' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --snapshot-name requires a name{$RESET}";
                    exit 1;
                }
                $i++;
                $snapshot-name = @args[$i];
            }
            when '--hot' {
                $hot = True;
            }
            when '--shell' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --shell requires a shell name{$RESET}";
                    exit 1;
                }
                $i++;
                $shell = @args[$i];
            }
            when '--tmux' {
                $multiplexer = 'tmux';
            }
            when '--screen' {
                $multiplexer = 'screen';
            }
            when '-n' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: -n requires a network mode{$RESET}";
                    exit 1;
                }
                $i++;
                $network = @args[$i];
            }
            when '-v' | '--vcpu' {
                $vcpu = parse-vcpu-arg(@args, $i);
                $vcpu-set = True;
                $i++;
            }
            when '-f' | '--file' {
                @input-files.push({ path => require-arg(@args, $i, ~$_), preserve-path => False });
            }
            when '-F' | '--file-path' {
                @input-files.push({ path => require-arg(@args, $i, ~$_), preserve-path => True });
            }
        }
        $i++;
    }

    if $list-mode {
        my %result = api-request('/sessions', 'GET', :$public-key, :$secret-key);
        my @sessions = %result<sessions>.list;
        unless @sessions {
            say "No active sessions";
            return;
        }
        say sprintf("%-40s %-10s %-10s %s", 'ID', 'Shell', 'Status', 'Created');
        for @sessions -> %s {
            say sprintf("%-40s %-10s %-10s %s",
                %s<id>, %s<shell>, %s<status>, %s<created_at>);
        }
        return;
    }

    if $kill-id {
        api-request("/sessions/{cli-path-id($kill-id)}", 'DELETE', :$public-key, :$secret-key);
        say "{$GREEN}Session terminated: $kill-id{$RESET}";
        return;
    }

    if $freeze-id {
        session-freeze(cli-path-id($freeze-id), :$public-key, :$secret-key);
        say "{$GREEN}Session frozen: $freeze-id{$RESET}";
        return;
    }

    if $unfreeze-id {
        session-unfreeze(cli-path-id($unfreeze-id), :$public-key, :$secret-key);
        say "{$GREEN}Session unfreezing: $unfreeze-id{$RESET}";
        return;
    }

    if $boost-id {
        my Int $boost-vcpu = $vcpu-set ?? $vcpu !! 2;
        session-boost(cli-path-id($boost-id), $boost-vcpu, :$public-key, :$secret-key);
        say "{$GREEN}Session boosted: $boost-id{$RESET}";
        return;
    }

    if $unboost-id {
        session-unboost(cli-path-id($unboost-id), :$public-key, :$secret-key);
        say "{$GREEN}Session unboosted: $unboost-id{$RESET}";
        return;
    }

    if $snapshot-id {
        my $snap-id = snapshot-session(cli-path-id($snapshot-id, 'session ID'), :name($snapshot-name), :$hot, :$public-key, :$secret-key);
        say "{$GREEN}Snapshot created: $snap-id{$RESET}";
        return;
    }

    # Create new session
    my %payload = shell => ($shell || 'bash');
    with-os(%payload, $TARGET-OS);
    %payload<network_mode> = $network if $network;
    %payload<vcpu> = $vcpu if $vcpu > 0;
    %payload<multiplexer> = $multiplexer if $multiplexer;

    # Add input files
    if @input-files {
        my @files = encode-input-files(@input-files);
        %payload<input_files> = @files;
    }

    say "{$YELLOW}Creating session...{$RESET}";
    my %result = api-request('/sessions', 'POST', %payload, :$public-key, :$secret-key);
    say "{$GREEN}Session created: {%result<session_id> // %result<id> // 'N/A'}{$RESET}";
    say "{$YELLOW}(Interactive sessions require WebSocket - use un2 for full support){$RESET}";
}

sub cmd-service(@args, Int :$account-index = -1) {
    my $list-mode = False;
    my $info-id = '';
    my $logs-id = '';
    my $tail-id = '';
    my $execute-id = '';
    my $execute-cmd = '';
    my $dump-bootstrap-id = '';
    my $dump-bootstrap-file = '';
    my $dump-file = '';
    my $sleep-id = '';
    my $wake-id = '';
    my $destroy-id = '';
    my $lock-id = '';
    my $unlock-id = '';
    my $add-domain-id = '';
    my $remove-domain-id = '';
    my $set-domains-id = '';
    my $redeploy-id = '';
    my $resize-id = '';
    my $snapshot-id = '';
    my $snapshot-name = '';
    my $hot = False;
    my $fork-id = '';
    my Bool $no-start = False;
    my $cron-id = '';
    my $cron-set-id = '';
    my $cron-schedule = '';
    my $cron-command = '';
    my $cron-sync-id = '';
    my $cron-clear-id = '';
    my Int $max-unattended;
    my Bool $json-output = False;
    my $set-unfreeze-on-demand-id = '';
    my $set-unfreeze-on-demand-val = False;
    my $set-show-freeze-page-id = '';
    my $set-show-freeze-page-val = False;
    my $name = '';
    my $ports = '';
    my Bool $ports-provided = False;
    my $type = '';
    my $bootstrap = '';
    my $bootstrap-file = '';
    my $network = '';
    my $vcpu = 0;
    my $unfreeze-on-demand = False;
    my $domains = '';
    my Bool $domains-provided = False;
    my %env-map;
    my $env-file-content;
    my @input-files;

    # Parse arguments
    my Int $i = 0;
    while $i < @args.elems {
        given @args[$i] {
            when '--list' {
                $list-mode = True;
            }
            when '--domains' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --domains requires a value{$RESET}";
                    exit 1;
                }
                $i++;
                $domains = @args[$i] // '';
                $domains-provided = True;
            }
            when '--info' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --info requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $info-id = @args[$i];
            }
            when '--logs' {
                if $i + 1 >= @args.elems || @args[$i + 1] eq '' {
                    note "{$RED}Error: --logs requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $logs-id = @args[$i];
            }
            when '--tail' {
                if $i + 1 >= @args.elems || @args[$i + 1] eq '' {
                    note "{$RED}Error: --tail requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $tail-id = @args[$i];
            }
            when '--execute' {
                if $i + 2 >= @args.elems {
                    note "{$RED}Error: --execute requires service ID and command{$RESET}";
                    exit 1;
                }
                $execute-id = require-arg(@args, $i, '--execute');
                $execute-cmd = require-arg(@args, $i, '--execute');
                if $execute-id eq '' || $execute-cmd eq '' {
                    note "{$RED}Error: --execute requires service ID and command{$RESET}";
                    exit 1;
                }
            }
            when '--dump-bootstrap' {
                $dump-bootstrap-id = require-arg(@args, $i, '--dump-bootstrap');
                if $dump-bootstrap-id eq '' {
                    note "{$RED}Error: --dump-bootstrap requires a service ID{$RESET}";
                    exit 1;
                }
                if $i + 1 < @args.elems && @args[$i + 1].defined && @args[$i + 1] ne '' && !@args[$i + 1].starts-with('-') {
                    $i++;
                    $dump-bootstrap-file = ~@args[$i];
                }
            }
            when '--dump-file' {
                $dump-file = require-arg(@args, $i, '--dump-file');
                if $dump-file eq '' {
                    note "{$RED}Error: --dump-file requires a file path{$RESET}";
                    exit 1;
                }
            }
            when '--freeze' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --freeze requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $sleep-id = @args[$i];
            }
            when '--unfreeze' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --unfreeze requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $wake-id = @args[$i];
            }
            when '--destroy' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --destroy requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $destroy-id = @args[$i];
            }
            when '--lock' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --lock requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $lock-id = @args[$i];
            }
            when '--unlock' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --unlock requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $unlock-id = @args[$i];
            }
            when '--add-domain' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --add-domain requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $add-domain-id = @args[$i];
            }
            when '--remove-domain' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --remove-domain requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $remove-domain-id = @args[$i];
            }
            when '--set-domains' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --set-domains requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $set-domains-id = @args[$i];
            }
            when '--redeploy' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --redeploy requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $redeploy-id = @args[$i];
            }
            when '--resize' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --resize requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $resize-id = @args[$i];
            }
            when '--snapshot' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --snapshot requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $snapshot-id = @args[$i];
            }
            when '--snapshot-name' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --snapshot-name requires a name{$RESET}";
                    exit 1;
                }
                $i++;
                $snapshot-name = @args[$i];
            }
            when '--hot' {
                $hot = True;
            }
            when '--fork' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --fork requires a service ID{$RESET}";
                    exit 2;
                }
                $i++;
                $fork-id = ~@args[$i];
            }
            when '--no-start' {
                $no-start = True;
            }
            when '--cron' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --cron requires a service ID{$RESET}";
                    exit 2;
                }
                $i++;
                $cron-id = ~@args[$i];
            }
            when .starts-with('--cron=') {
                my $val = .substr('--cron='.chars);
                if $val eq '' {
                    note "{$RED}Error: --cron requires a service ID{$RESET}";
                    exit 2;
                }
                $cron-id = $val;
            }
            when '--cron-set' {
                if $i + 3 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND{$RESET}";
                    exit 2;
                }
                $cron-set-id = ~@args[++$i];
                $cron-schedule = ~@args[++$i];
                $cron-command = ~@args[++$i];
            }
            when .starts-with('--cron-set=') {
                my $val = .substr('--cron-set='.chars);
                if $val eq '' || $i + 2 >= @args.elems {
                    note "{$RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND{$RESET}";
                    exit 2;
                }
                $cron-set-id = $val;
                $cron-schedule = ~@args[++$i];
                $cron-command = ~@args[++$i];
            }
            when '--cron-sync' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --cron-sync requires a service ID{$RESET}";
                    exit 2;
                }
                $i++;
                $cron-sync-id = ~@args[$i];
            }
            when .starts-with('--cron-sync=') {
                my $val = .substr('--cron-sync='.chars);
                if $val eq '' {
                    note "{$RED}Error: --cron-sync requires a service ID{$RESET}";
                    exit 2;
                }
                $cron-sync-id = $val;
            }
            when '--cron-clear' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined || @args[$i + 1] eq '' || @args[$i + 1].starts-with('-') {
                    note "{$RED}Error: --cron-clear requires a service ID{$RESET}";
                    exit 2;
                }
                $i++;
                $cron-clear-id = ~@args[$i];
            }
            when .starts-with('--cron-clear=') {
                my $val = .substr('--cron-clear='.chars);
                if $val eq '' {
                    note "{$RED}Error: --cron-clear requires a service ID{$RESET}";
                    exit 2;
                }
                $cron-clear-id = $val;
            }
            when '--max-unattended' {
                if $i + 1 >= @args.elems || !@args[$i + 1].defined {
                    note "{$RED}Error: --max-unattended requires an integer between 1 and 100{$RESET}";
                    exit 2;
                }
                my Str $raw-mu = ~@args[++$i];
                if !($raw-mu ~~ /^<[0..9]>+$/) || $raw-mu.Int < 1 || $raw-mu.Int > 100 {
                    note "{$RED}Error: --max-unattended must be an integer between 1 and 100 (got '$raw-mu'){$RESET}";
                    exit 2;
                }
                $max-unattended = $raw-mu.Int;
            }
            when .starts-with('--max-unattended=') {
                my Str $raw-mu = .substr('--max-unattended='.chars);
                if !($raw-mu ~~ /^<[0..9]>+$/) || $raw-mu.Int < 1 || $raw-mu.Int > 100 {
                    note "{$RED}Error: --max-unattended must be an integer between 1 and 100 (got '$raw-mu'){$RESET}";
                    exit 2;
                }
                $max-unattended = $raw-mu.Int;
            }
            when '--json' {
                $json-output = True;
            }
            when '--set-unfreeze-on-demand' {
                if $i + 2 >= @args.elems {
                    note "{$RED}Error: --set-unfreeze-on-demand requires service ID and true|false{$RESET}";
                    exit 1;
                }
                $set-unfreeze-on-demand-id = require-arg(@args, $i, '--set-unfreeze-on-demand');
                my $val = require-arg(@args, $i, '--set-unfreeze-on-demand');
                my $lower = $val.lc;
                if $lower eq 'true' || $lower eq '1' {
                    $set-unfreeze-on-demand-val = True;
                } elsif $lower eq 'false' || $lower eq '0' {
                    $set-unfreeze-on-demand-val = False;
                } else {
                    note "{$RED}Error: --set-unfreeze-on-demand requires true|false|1|0 (got '$val'){$RESET}";
                    exit 1;
                }
            }
            when '--unfreeze-on-demand' {
                $unfreeze-on-demand = True;
            }
            when '--show-freeze-page' {
                if $i + 1 >= @args.elems || @args[$i + 1] eq '' {
                    note "{$RED}Error: --show-freeze-page requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $set-show-freeze-page-id = ~@args[$i];
                $set-show-freeze-page-val = True;
            }
            when '--no-show-freeze-page' {
                if $i + 1 >= @args.elems || @args[$i + 1] eq '' {
                    note "{$RED}Error: --no-show-freeze-page requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $set-show-freeze-page-id = ~@args[$i];
                $set-show-freeze-page-val = False;
            }
            when '--auto-unfreeze' {
                if $i + 1 >= @args.elems || @args[$i + 1] eq '' {
                    note "{$RED}Error: --auto-unfreeze requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $set-unfreeze-on-demand-id = ~@args[$i];
                $set-unfreeze-on-demand-val = True;
            }
            when '--no-auto-unfreeze' {
                if $i + 1 >= @args.elems || @args[$i + 1] eq '' {
                    note "{$RED}Error: --no-auto-unfreeze requires a service ID{$RESET}";
                    exit 1;
                }
                $i++;
                $set-unfreeze-on-demand-id = ~@args[$i];
                $set-unfreeze-on-demand-val = False;
            }
            when '--name' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --name requires a service name{$RESET}";
                    exit 1;
                }
                $i++;
                $name = @args[$i];
            }
            when '--ports' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --ports requires port numbers{$RESET}";
                    exit 1;
                }
                $i++;
                $ports = @args[$i];
                $ports-provided = True;
            }
            when '--type' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --type requires a service type{$RESET}";
                    exit 1;
                }
                $i++;
                $type = @args[$i];
            }
            when '--bootstrap' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --bootstrap requires a bootstrap command{$RESET}";
                    exit 1;
                }
                $i++;
                $bootstrap = @args[$i];
            }
            when '--bootstrap-file' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --bootstrap-file requires a file path{$RESET}";
                    exit 1;
                }
                $i++;
                $bootstrap-file = @args[$i];
            }
            when '-n' | '--network' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: {@args[$i]} requires a network mode{$RESET}";
                    exit 1;
                }
                $i++;
                $network = @args[$i];
            }
            when '-v' | '--vcpu' {
                $vcpu = parse-vcpu-arg(@args, $i);
                $i++;
            }
            when '-e' | '--env' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: {@args[$i]} requires KEY=VAL{$RESET}";
                    exit 1;
                }
                $i++;
                my $pair = @args[$i] // '';
                my $eq = $pair.index('=');
                if !$eq.defined || $eq < 1 {
                    note "{$RED}Error: Invalid env format '$pair' (expected KEY=VAL){$RESET}";
                    exit 1;
                }
                %env-map{$pair.substr(0, $eq)} = $pair.substr($eq + 1);
            }
            when '--env-file' {
                if $i + 1 >= @args.elems {
                    note "{$RED}Error: --env-file requires a file path{$RESET}";
                    exit 1;
                }
                $i++;
                my $path = @args[$i] // '';
                if $path ne '' && $path.IO.e && $path.IO.f {
                    $env-file-content = $path.IO.slurp;
                } else {
                    note "{$RED}Error: Env file not found: $path{$RESET}";
                    exit 1;
                }
            }
            when '-f' | '--file' {
                @input-files.push({ path => require-arg(@args, $i, ~$_), preserve-path => False });
            }
            when '-F' | '--file-path' {
                @input-files.push({ path => require-arg(@args, $i, ~$_), preserve-path => True });
            }
        }
        $i++;
    }

    my Int $fork-cron-count = ($fork-id ne '' ?? 1 !! 0)
        + ($cron-id ne '' ?? 1 !! 0)
        + ($cron-set-id ne '' ?? 1 !! 0)
        + ($cron-sync-id ne '' ?? 1 !! 0)
        + ($cron-clear-id ne '' ?? 1 !! 0);
    if $fork-cron-count > 1 {
        note "{$RED}Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear{$RESET}";
        exit 2;
    }
    if $max-unattended.defined && $cron-set-id eq '' && $cron-sync-id eq '' {
        note "{$RED}Error: --max-unattended applies to --cron-set or --cron-sync{$RESET}";
        exit 2;
    }
    if $no-start && $fork-id eq '' {
        note "{$RED}Error: --no-start applies to --fork{$RESET}";
        exit 2;
    }
    if $cron-id ne '' {
        cli-path-id($cron-id, 'service ID');
    } elsif $cron-set-id ne '' {
        cli-path-id($cron-set-id, 'service ID');
        if $cron-schedule eq '' || $cron-command eq '' {
            note "{$RED}Error: --cron-set needs a non-empty schedule and command{$RESET}";
            exit 2;
        }
    } elsif $cron-sync-id ne '' {
        cli-path-id($cron-sync-id, 'service ID');
    } elsif $cron-clear-id ne '' {
        cli-path-id($cron-clear-id, 'service ID');
    }

    my ($public-key, $secret-key) = get-credentials(:$account-index);

    if $list-mode {
        my %result = api-request('/services', 'GET', :$public-key, :$secret-key);
        my @services = %result<services>.list;
        unless @services {
            say "No services";
            return;
        }
        say sprintf("%-20s %-15s %-10s %-15s %s", 'ID', 'Name', 'Status', 'Ports', 'Domains');
        for @services -> %s {
            my $port-str = (%s<ports> // []).join(',');
            my $domain-str = (%s<custom_domains> // %s<domains> // []).join(',');
            say sprintf("%-20s %-15s %-10s %-15s %s",
                %s<id>, %s<name>, %s<status>, $port-str, $domain-str);
        }
        return;
    }

    if $info-id {
        my %result = api-request("/services/{cli-path-id($info-id)}", 'GET', :$public-key, :$secret-key);
        say to-json(%result, :pretty);
        return;
    }

    if $logs-id {
        my %result = api-request("/services/{cli-path-id($logs-id)}/logs?all=true", 'GET', :$public-key, :$secret-key);
        say %result<log> // %result<logs> // '';
        return;
    }

    if $tail-id {
        my %result = api-request("/services/{cli-path-id($tail-id)}/logs", 'GET', :$public-key, :$secret-key);
        say %result<log> // %result<logs> // '';
        return;
    }

    if $execute-id {
        my $svc-id = cli-path-id($execute-id);
        my %result;
        {
            %result = service-execute($svc-id, $execute-cmd, :$public-key, :$secret-key);
            CATCH {
                when ExecutionError {
                    $*ERR.print($_.stderr) if $_.stderr.defined && $_.stderr ne '';
                    note "{$RED}Error: {$_.message}{$RESET}";
                    my $rc = $_.exit-code.defined ?? (try { +$_.exit-code }) !! 1;
                    my Int $code = ($rc.defined && $rc == $rc.Int && $rc != 0) ?? $rc.Int !! 1;
                    exit (1 <= $code <= 255 ?? $code !! 1);
                }
                when TimeoutError {
                    note "{$RED}Error: {$_.message}{$RESET}";
                    exit 1;
                }
            }
        }
        if %result<result> ~~ Hash {
            my %nested = %result<result>;
            %result<stdout> = %nested<stdout> unless %result<stdout>.defined;
            %result<stderr> = %nested<stderr> unless %result<stderr>.defined;
            %result<exit_code> = %nested<exit_code> unless %result<exit_code>.defined;
        }
        print %result<stdout> if %result<stdout>.defined && %result<stdout> ne '';
        $*ERR.print(%result<stderr>) if %result<stderr>.defined && %result<stderr> ne '';
        my $raw-code = %result<exit_code>;
        my Int $exit-code = 0;
        if $raw-code.defined {
            my $num = try { +$raw-code };
            $exit-code = ($num.defined && $num == $num.Int) ?? $num.Int !! 1;
        }
        my $job-status = %result<status> // '';
        if $job-status eq any(<failed timeout cancelled>) {
            note "{$RED}Error: job $job-status{$RESET}";
            $exit-code = 1 if $exit-code == 0;
        }
        my $final-code = $exit-code == 0 ?? 0 !! (1 <= $exit-code <= 255 ?? $exit-code !! 1);
        exit $final-code;
    }

    if $dump-bootstrap-id {
        my $svc-id = cli-path-id($dump-bootstrap-id);
        note "Fetching bootstrap script from $svc-id...";
        my %exec-result;
        {
            %exec-result = service-execute($svc-id, 'cat /tmp/bootstrap.sh', :$public-key, :$secret-key);
            CATCH {
                when ExecutionError | TimeoutError {
                    note "{$RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file){$RESET}";
                    exit 1;
                }
            }
        }
        if %exec-result<result> ~~ Hash {
            my %nested = %exec-result<result>;
            %exec-result<stdout> = %nested<stdout> unless %exec-result<stdout>.defined;
            %exec-result<stderr> = %nested<stderr> unless %exec-result<stderr>.defined;
            %exec-result<exit_code> = %nested<exit_code> unless %exec-result<exit_code>.defined;
        }
        my $raw-code = %exec-result<exit_code>;
        my Int $exit-code = 0;
        if $raw-code.defined {
            my $num = try { +$raw-code };
            $exit-code = ($num.defined && $num == $num.Int) ?? $num.Int !! 1;
        }
        my $job-status = %exec-result<status> // '';
        my $bootstrap = %exec-result<stdout>;
        if $job-status eq any(<failed timeout cancelled>) || $exit-code != 0
            || !$bootstrap.defined || $bootstrap !~~ Str || $bootstrap eq '' {
            note "{$RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file){$RESET}";
            exit 1;
        }
        my $out-file = $dump-file ne '' ?? $dump-file !! $dump-bootstrap-file;
        if $out-file ne '' {
            {
                write-private-atomic($out-file, $bootstrap, :mode(0o700));
                CATCH {
                    default {
                        note "{$RED}Error: Could not write to $out-file: {$_.message}{$RESET}";
                        exit 1;
                    }
                }
            }
            say "Bootstrap saved to $out-file";
            return;
        }
        print $bootstrap;
        return;
    }

    if $sleep-id {
        api-request("/services/{cli-path-id($sleep-id)}/freeze", 'POST', :$public-key, :$secret-key);
        say "{$GREEN}Service frozen: $sleep-id{$RESET}";
        return;
    }

    if $wake-id {
        api-request("/services/{cli-path-id($wake-id)}/unfreeze", 'POST', :$public-key, :$secret-key);
        say "{$GREEN}Service unfreezing: $wake-id{$RESET}";
        return;
    }

    if $destroy-id {
        my ($status, $body) = api-request-with-status("/services/{cli-path-id($destroy-id)}", 'DELETE', :$public-key, :$secret-key);
        if $status == 428 {
            if handle-sudo-challenge($body, "/services/{cli-path-id($destroy-id)}", 'DELETE', :$public-key, :$secret-key) {
                say "{$GREEN}Service destroyed: $destroy-id{$RESET}";
            } else {
                note "{$RED}Error: Failed to destroy service (OTP verification failed){$RESET}";
                exit 1;
            }
        } elsif $status >= 200 && $status < 300 {
            say "{$GREEN}Service destroyed: $destroy-id{$RESET}";
        } else {
            note "{$RED}Error: Failed to destroy service (HTTP $status){$RESET}";
            exit 1;
        }
        return;
    }

    if $lock-id {
        service-lock(cli-path-id($lock-id, 'service ID'), :$public-key, :$secret-key);
        say "{$GREEN}Service locked: $lock-id{$RESET}";
        return;
    }

    if $unlock-id {
        service-unlock(cli-path-id($unlock-id, 'service ID'), :$public-key, :$secret-key);
        say "{$GREEN}Service unlocked: $unlock-id{$RESET}";
        return;
    }

    if $add-domain-id {
        unless $domains-provided {
            note "{$RED}Error: --domains required with --add-domain{$RESET}";
            exit 1;
        }
        my @doms = $domains.split(',').map(*.trim).grep(*.chars);
        unless @doms.elems > 0 {
            note "{$RED}Error: --domains must specify at least one domain with --add-domain{$RESET}";
            exit 1;
        }
        my %result = service-update-domains(cli-path-id($add-domain-id, 'service ID'), @doms, :action('add'), :$public-key, :$secret-key);
        say "{$GREEN}Domains added to $add-domain-id{$RESET}";
        say "Domains: {(%result<custom_domains> // []).join(', ')}";
        return;
    }

    if $remove-domain-id {
        unless $domains-provided {
            note "{$RED}Error: --domains required with --remove-domain{$RESET}";
            exit 1;
        }
        my @doms = $domains.split(',').map(*.trim).grep(*.chars);
        unless @doms.elems > 0 {
            note "{$RED}Error: --domains must specify at least one domain with --remove-domain{$RESET}";
            exit 1;
        }
        my %result = service-update-domains(cli-path-id($remove-domain-id, 'service ID'), @doms, :action('remove'), :$public-key, :$secret-key);
        say "{$GREEN}Domains removed from $remove-domain-id{$RESET}";
        say "Domains: {(%result<custom_domains> // []).join(', ')}";
        return;
    }

    if $set-domains-id {
        unless $domains-provided {
            note "{$RED}Error: --domains required with --set-domains{$RESET}";
            exit 1;
        }
        my @doms = $domains.split(',').map(*.trim).grep(*.chars);
        my %result = service-update-domains(cli-path-id($set-domains-id, 'service ID'), @doms, :action('custom_domains'), :$public-key, :$secret-key);
        say "{$GREEN}Domains set for $set-domains-id{$RESET}";
        say "Domains: {(%result<custom_domains> // []).join(', ')}";
        return;
    }

    if $redeploy-id {
        my %payload;
        if $bootstrap {
            %payload<bootstrap> = $bootstrap;
        }
        if $bootstrap-file {
            if $bootstrap-file.IO.e && $bootstrap-file.IO.f {
                %payload<bootstrap_content> = $bootstrap-file.IO.slurp;
            } else {
                note "{$RED}Error: Bootstrap file not found: $bootstrap-file{$RESET}";
                exit 1;
            }
        }
        if @input-files {
            my @files = encode-input-files(@input-files);
            %payload<input_files> = @files;
        }
        api-request("/services/{cli-path-id($redeploy-id)}/redeploy", 'POST', %payload, :$public-key, :$secret-key);
        say "{$GREEN}Service redeploying: $redeploy-id{$RESET}";
        return;
    }

    if $resize-id {
        unless $vcpu >= 1 && $vcpu <= 8 {
            note "{$RED}Error: --resize requires --vcpu N (1-8){$RESET}";
            exit 1;
        }
        my %payload = vcpu => $vcpu;
        api-request("/services/{cli-path-id($resize-id)}", 'PATCH', %payload, :$public-key, :$secret-key);
        my $ram = $vcpu * 2;
        say "{$GREEN}Service resized to $vcpu vCPU, $ram GB RAM{$RESET}";
        return;
    }

    if $set-unfreeze-on-demand-id {
        my %payload = unfreeze_on_demand => $set-unfreeze-on-demand-val;
        api-request("/services/{cli-path-id($set-unfreeze-on-demand-id)}", 'PATCH', %payload, :$public-key, :$secret-key);
        my $status = $set-unfreeze-on-demand-val ?? 'enabled' !! 'disabled';
        say "{$GREEN}Unfreeze-on-demand $status for service: $set-unfreeze-on-demand-id{$RESET}";
        return;
    }

    if $set-show-freeze-page-id {
        my %payload = show_freeze_page => $set-show-freeze-page-val;
        api-request("/services/{cli-path-id($set-show-freeze-page-id)}", 'PATCH', %payload, :$public-key, :$secret-key);
        my $status = $set-show-freeze-page-val ?? 'enabled' !! 'disabled';
        say "{$GREEN}Show-freeze-page $status for service: $set-show-freeze-page-id{$RESET}";
        return;
    }

    if $snapshot-id {
        my $snap-id = snapshot-service(cli-path-id($snapshot-id, 'service ID'), :name($snapshot-name), :$hot, :$public-key, :$secret-key);
        say "{$GREEN}Snapshot created: $snap-id{$RESET}";
        return;
    }

    if $fork-id ne '' {
        my %fopts = :$public-key, :$secret-key;
        %fopts<name> = $name if $name ne '';
        if $ports-provided {
            %fopts<ports> = fork-ports($ports);
        }
        %fopts<vcpu> = $vcpu if $vcpu > 0;
        %fopts<network> = $network if $network ne '';
        %fopts<start> = False if $no-start;
        my %result = service-fork(cli-path-id($fork-id, 'service ID'), |%fopts);
        if $json-output {
            say to-json(%result);
            return;
        }
        my %svc = (%result<service> ~~ Hash) ?? %result<service> !! %result;
        say "{$GREEN}Service forked{$RESET}";
        my $sid = %svc<id> // %svc<service_id>;
        say "Service ID: $sid" if $sid.defined && $sid ne '';
        say "Name: {%svc<name>}" if %svc<name>.defined && %svc<name> ne '';
        my $from = %svc<forked_from> // %result<forked_from> // $fork-id;
        say "Forked from: $from";
        my $state = %svc<state> // %svc<status>;
        say "State: $state" if $state.defined && $state ne '';
        say "URL: {%svc<url>}" if %svc<url>.defined && %svc<url> ne '';
        my $fork-ms = %svc<fork_ms> // %result<fork_ms>;
        say "Fork time: $fork-ms ms" if $fork-ms.defined;
        return;
    }

    my sub print-cron-state(%res, Str $sid) {
        my %c = (%res<cron> ~~ Hash) ?? %res<cron> !! %res;
        say "Cron for $sid";
        if %c<paused>:exists {
            my Bool $p = ?%c<paused>;
            my $why = %c<pause_reason> // %c<paused_reason> // '';
            if $p && ~$why ne '' {
                say "  Paused: yes ($why)";
            } else {
                say "  Paused: {$p ?? 'yes' !! 'no'}";
            }
        }
        if (%c<unattended_runs>:exists) || (%c<max_unattended>:exists) {
            my $runs = %c<unattended_runs> // 0;
            my $max = %c<max_unattended> // 'N/A';
            say "  Unattended runs: $runs/$max";
        }
        my $nxt = %c<next_run_at> // %c<next_run>;
        say "  Next run: {($nxt.defined && ~$nxt ne '') ?? $nxt !! 'N/A'}";
        my $entries = %c<entries>;
        if $entries ~~ Positional && $entries.elems > 0 {
            say "  Entries:";
            for $entries.list -> $e {
                next unless $e ~~ Associative;
                my $sched = $e<schedule> // '?';
                my $cmd = $e<command> // '';
                my $enext = $e<next_run_at>;
                my $suffix = ($enext.defined && ~$enext ne '') ?? "   (next $enext)" !! '';
                say sprintf("    %-16s %s%s", ~$sched, ~$cmd, $suffix);
            }
        } else {
            say "  Entries: none";
        }
    }

    if $cron-id ne '' {
        my %result = service-cron-get($cron-id, :$public-key, :$secret-key);
        if $json-output {
            say to-json(%result, :!pretty);
        } else {
            print-cron-state(%result, $cron-id);
        }
        return;
    }

    if $cron-set-id ne '' {
        my %result = service-cron-set($cron-set-id, $cron-schedule, $cron-command, :$max-unattended, :$public-key, :$secret-key);
        if $json-output {
            say to-json(%result, :!pretty);
        } else {
            say "{$GREEN}Cron updated{$RESET}";
            print-cron-state(%result, $cron-set-id);
        }
        return;
    }

    if $cron-sync-id ne '' {
        my %result = service-cron-sync($cron-sync-id, :$max-unattended, :$public-key, :$secret-key);
        if $json-output {
            say to-json(%result, :!pretty);
        } else {
            say "{$GREEN}Cron updated{$RESET}";
            print-cron-state(%result, $cron-sync-id);
        }
        return;
    }

    if $cron-clear-id ne '' {
        my %result = service-cron-clear($cron-clear-id, :$public-key, :$secret-key);
        if $json-output {
            say to-json(%result, :!pretty);
        } else {
            say "{$GREEN}Cron cleared for $cron-clear-id{$RESET}";
        }
        return;
    }

    # Create new service
    if $name {
        my %payload = name => $name;
        with-os(%payload, $TARGET-OS);

        if $ports {
            %payload<ports> = cli-parse-ports($ports);
        }

        if $type {
            %payload<service_type> = $type;
        }

        if $bootstrap {
            %payload<bootstrap> = $bootstrap;
        }

        if $bootstrap-file {
            if $bootstrap-file.IO.e && $bootstrap-file.IO.f {
                %payload<bootstrap_content> = $bootstrap-file.IO.slurp;
            } else {
                note "{$RED}Error: Bootstrap file not found: $bootstrap-file{$RESET}";
                exit 1;
            }
        }

        %payload<network_mode> = $network if $network;
        %payload<vcpu> = $vcpu if $vcpu > 0;
        %payload<unfreeze_on_demand> = True if $unfreeze-on-demand;
        %payload<custom_domains> = $domains.split(',').map(*.trim).grep(*.chars).Array if $domains;
        %payload<env> = %env-map if %env-map;
        %payload<env_file> = $env-file-content if $env-file-content.defined;

        # Add input files
        if @input-files {
            my @files = encode-input-files(@input-files);
            %payload<input_files> = @files;
        }

        my %result = api-request('/services', 'POST', %payload, :$public-key, :$secret-key);
        say "{$GREEN}Service created: {%result<service_id> // %result<id> // 'N/A'}{$RESET}";
        say "Name: {%result<name>}";
        say "URL: {%result<url>}" if %result<url>;
        return;
    }

    note "{$RED}Error: Specify --name to create a service, or use --list, --info, --logs, --tail, --execute ID CMD, --dump-bootstrap ID [FILE], etc.{$RESET}";
    exit 1;
}

sub cmd-languages(@args, Int :$account-index = -1) {
    my ($public-key, $secret-key) = get-credentials(:$account-index);
    my $json-output = False;

    for @args -> $arg {
        if $arg eq '--json' {
            $json-output = True;
        }
    }

    my %result = languages(:$public-key, :$secret-key);
    my @langs = %result<languages>.list;

    if $json-output {
        # JSON array output
        say to-json(@langs);
    } else {
        # One language per line (default)
        for @langs -> $lang {
            say $lang;
        }
    }
}

#| The accounts.csv the credentials came from, or Nil (environment variables).
#| Mirrors get-credentials tiers.
sub credentials-csv-path(Int $account-index) {
    my $idx = $account-index;
    if $idx < 0 {
        return Nil if (%*ENV<UNSANDBOX_PUBLIC_KEY> // '') && (%*ENV<UNSANDBOX_SECRET_KEY> // '');
        $idx = parse-env-account();
    }
    for accounts-csv-candidates() -> $path {
        next if $path.l || !$path.e;
        my @valid = $path.slurp.split("\n").map(*.trim).grep({ $_ && !.starts-with('#') && .contains(',') })
            .map({ .split(',')[0, 1] }).grep({ .[0].starts-with('unsb-pk-') && .[1].starts-with('unsb-sk-') });
        return $path if $idx < @valid.elems;
    }
    return Nil;
}

#| Replace the secret on the line whose first field equals $public-key. Every other
#| line, field, comment and the order stay as they are. Temp file (0600) + rename.
sub rewrite-accounts-csv(IO::Path $path, Str $public-key, Str $new-secret) returns Bool {
    return False if $path.l;
    my @lines = $path.slurp.split("\n");
    my $idx = @lines.first({
        my $t = .trim;
        my @f = .split(',');
        $t && !$t.starts-with('#') && @f.elems >= 2 && @f[0].trim eq $public-key
    }, :k);
    return False without $idx;
    my @fields = @lines[$idx].split(',');
    @fields[1] = $new-secret;
    @lines[$idx] = @fields.join(',');
    write-private-atomic($path, @lines.join("\n"));
    return True;
}

#| Strict basename check for server-supplied artifact filenames (matches C's
#| is_safe_artifact_filename): rejects undefined/non-strings, empty, '.', '..',
#| a leading '-', path separators ('/', '\\'), control characters (< 0x20,
#| 0x7F) and names longer than 255 bytes.
sub is-safe-artifact-filename($name --> Bool) {
    return False unless $name.defined && $name ~~ Str;
    return False if $name eq '' || $name eq '.' || $name eq '..';
    return False if $name.starts-with('-');
    my $bytes = $name.encode('utf-8');
    return False if $bytes.bytes > 255;
    for $bytes.list -> $b {
        return False if $b == 0x2F || $b == 0x5C || $b < 0x20 || $b == 0x7F;
    }
    return True;
}

#| Write $content (Str or Blob) to $path via a random O_EXCL temp file in our
#| same directory + rename; the temp is 0600 before any byte is written, then
#| set to :$mode (0600 default, 0700 for executables). Refuses to follow a
#| symlink at $path (dangling included).
sub write-private-atomic($path, $content where Str|Blob, Int :$mode = 0o600) {
    my $target = $path.IO;
    die "refusing to write through symlink: $target" if $target.l;
    my $dir = $target.absolute.IO.parent;
    my ($tmp, $fh);
    for ^8 {
        $tmp = $dir.add(".{$target.basename}.{$*PID}.{(^1_000_000_000).pick}.tmp");
        $fh = try $tmp.open(:x, :bin);
        last if $fh;
    }
    die "could not create temp file for $target" unless $fh;
    {
        $tmp.chmod(0o600);
        $fh.write($content ~~ Blob ?? $content !! $content.encode('utf-8'));
        $fh.close;
        $tmp.chmod($mode) if $mode != 0o600;
        $tmp.rename($target);
        CATCH {
            default {
                try $fh.close;
                try $tmp.unlink;
                .rethrow;
            }
        }
    }
}

#| POST /keys/self/rotate-secret, body {}; headers go to curl on stdin (-K -), never argv.
#| Returns ($code, $retry-after, $body, %data); 402 / credit-403 / 429 are reported
#| by cmd-key-rotate so our OTP challenge file is handled first.
sub rotate-post(Str $public-key, Str $secret-key, $otp?, $challenge?) {
    my $path = '/keys/self/rotate-secret';
    my $body = '{}';
    my $timestamp = now.Int;
    my $signature = sign-request($secret-key, $timestamp, 'POST', $path, $body);
    my @headers = "Authorization: Bearer $public-key", "X-Timestamp: $timestamp",
                  "X-Signature: $signature", "Content-Type: application/json";
    @headers.append: "X-Sudo-OTP: $otp", "X-Sudo-Challenge: {$challenge // ''}" if $otp.defined;
    my $tmp-dir = private-tmpdir();
    LEAVE remove-tmpdir($tmp-dir);
    my $resp-hdr = $tmp-dir.add('resp.hdr');
    my $body-file = write-body-file($tmp-dir, $body);
    my $proc = run-curl(('curl', '-s', '--connect-timeout', '30', '--max-time', '120',
                   '-X', 'POST', '-w', "\n%\{http_code\}",
                   '-D', $resp-hdr.Str, '--data-binary', '@' ~ $body-file.Str, $API_BASE ~ $path),
                   curl-header-config(@headers), :err);
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    my $retry-after = '';
    if $resp-hdr.e {
        for $resp-hdr.lines -> $line {
            $retry-after = ~$0 if $line ~~ /:i ^ 'retry-after:' \s* (\S+)/;
        }
        try $resp-hdr.unlink;
    }
    my @parts = $out.split("\n");
    my $code-str = (@parts.pop // '0').trim;
    my $code = $code-str ~~ /^\d+$/ ?? $code-str.Int !! 0;
    my $resp-body = @parts.join("\n");
    my %data = try { my $d = from-json($resp-body); $d ~~ Associative ?? $d.Hash !! {} } // {};
    return ($code, $retry-after, $resp-body, %data);
}

#| un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
sub cmd-key-rotate(@args, Int :$account-index = -1) {
    my ($public-key, $secret-key) = get-credentials(:$account-index);
    my $dir = unsandbox-home-dir();
    without $dir {
        note "Error: HOME is not set; cannot store rotation state";
        exit 2;
    }
    my $h = sha256($public-key.encode);
    my $hex = $h ~~ Str ?? $h.lc !! $h.list.fmt('%02x', '');
    my $challenge-file = $dir.add("rotate-{$hex.substr(0, 16)}.challenge");

    my $otp-arg;
    for ^@args.elems -> $i {
        if @args[$i] eq '--otp' {
            unless $i + 1 < @args.elems {
                note "{$RED}Error: --otp requires a value{$RESET}";
                exit 1;
            }
            $otp-arg = @args[$i + 1].trim;
        }
    }

    my ($code, $retry-after, $resp-body, %data);
    if $otp-arg.defined {
        if $challenge-file.l {
            note "Error: refusing to read symlinked challenge file $challenge-file";
            exit 2;
        }
        unless $challenge-file.e {
            note "Error: no rotation in progress; run: un key --rotate";
            exit 2;
        }
        ($code, $retry-after, $resp-body, %data) = rotate-post($public-key, $secret-key, $otp-arg, $challenge-file.slurp.trim);
        # Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx so a
        # mistyped code or a rate limit can be retried.
        $challenge-file.unlink if (200 <= $code < 300) || $code == 404 || $code == 410;
    } else {
        ($code, $retry-after, $resp-body, %data) = rotate-post($public-key, $secret-key);
        if $code == 428 {
            my $challenge = ~(%data<challenge_id> // '');
            if $*IN.t {
                note "One-time code emailed to the key owner.";
                $*ERR.print: "Code: ";
                $*ERR.flush;
                my $otp = ($*IN.get // '').trim;
                unless $otp {
                    note "Error: cancelled";
                    exit 1;
                }
                ($code, $retry-after, $resp-body, %data) = rotate-post($public-key, $secret-key, $otp, $challenge);
            } else {
                $dir.mkdir(0o700);
                $dir.chmod(0o700);
                write-private-atomic($challenge-file, $challenge);
                say "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE";
                exit 0;
            }
        }
    }

    if $code != 200 {
        if $code == 403 && (%data<error> // '') eq 'email_required' {
            note "Error: this key has no email; add one or use POST /keys/recover";
            exit 3;
        }
        if $code == 401 {
            note "Error: authentication failed";
            exit 3;
        }
        if is-payment-rate($code, $resp-body) {
            note "{$RED}Error: {describe-http-error($code, $resp-body, $retry-after)}{$RESET}";
            exit 4;
        }
        note "Error: {%data<message> // %data<error> // "HTTP $code"}";
        exit 4;
    }

    my $new-secret = ~(%data<secret> // '');
    unless $new-secret {
        note "Error: API returned no secret";
        exit 4;
    }

    my $csv = credentials-csv-path($account-index);
    if $csv.defined && rewrite-accounts-csv($csv, $public-key, $new-secret) {
        say "Secret rotated. Updated {$csv} (public key {$public-key}).";
    } else {
        say "New secret (shown once, store it now): $new-secret";
        say "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.";
    }
}

sub cmd-key(@args, Int :$account-index = -1) {
    return cmd-key-rotate(@args, :$account-index) if '--rotate' (elem) @args;
    my ($public-key, $secret-key) = get-credentials(:$account-index);
    my $buy-credit = False;

    for @args -> $arg {
        if $arg eq '--buy-credit' {
            $buy-credit = True;
        }
    }

    # --buy-credit: open our portal's buy credit page
    if $buy-credit {
        my $buy-credit-url = "$PORTAL_BASE/buy-credit?key=$public-key";
        say "Opening buy credit page in browser...";
        say "If browser doesn't open, visit: $buy-credit-url";
        try { my $p = CORE::<&run>('xdg-open', $buy-credit-url, :out, :err); $p.out.slurp(:close); $p.err.slurp(:close); }
        return;
    }

    # Validate key (API endpoint); curl appends the HTTP status as a last line
    my $url = $API_BASE ~ "/keys/validate";
    my @curl-args = 'curl', '-s', '--connect-timeout', '30', '--max-time', '120',
                    '-w', "\n%\{http_code\}", '-X', 'POST';
    @curl-args.append: $url;

    my $timestamp = now.Int;
    my $sig-input = "{$timestamp}:POST:/keys/validate:";
    my $signature = hmac-sha256-hex($secret-key, $sig-input);

    # Auth headers go to curl on stdin (-K -), never argv (ps)
    my $config = curl-header-config('Content-Type: application/json',
                                    "Authorization: Bearer $public-key",
                                    "X-Timestamp: $timestamp",
                                    "X-Signature: $signature");
    my $proc = run-curl(@curl-args, $config, :out, :err);
    my $raw = $proc.out.slurp;
    my $nl = $raw.rindex("\n");
    my $code = ($nl.defined ?? $raw.substr($nl + 1) !! $raw).trim;
    my $body = $nl.defined ?? $raw.substr(0, $nl) !! '';
    if $code !~~ /^\d+$/ || $code eq '000' {
        note "{$RED}Error: request to $url failed{$RESET}";
        exit 1;
    }

    my %result;
    try { my $j = from-json($body); %result = $j if $j ~~ Associative; }

    my ($state, $reason);
    if $code eq '200' {
        $state = %result<status> // (%result<valid> ?? 'active' !! 'invalid');
        $reason = "status $state";
    } elsif $code eq '401' {
        $reason = %result<error> // 'unauthorized';
        $state = $reason eq ':expired' | 'expired' ?? 'expired'
              !! $reason eq ':suspended' | 'suspended' ?? 'suspended' !! 'invalid';
    } elsif $code eq '402' | '403' | '429' {
        note "{$RED}Error: {describe-http-error($code.Int, $body)}{$RESET}";
        exit 4;
    } else {
        my $msg = %result<error> // %result<message>;
        note "{$RED}Error: HTTP $code{$msg.defined ?? " $msg" !! ''}{$RESET}";
        exit 4;
    }

    if $state eq 'expired' {
        say "{$RED}Expired{$RESET}";
        say "Public Key: $public-key";
        say "{$YELLOW}To buy credit: Visit $PORTAL_BASE/buy-credit?key=$public-key{$RESET}";
        exit 3;
    }
    if $state eq 'suspended' {
        say "{$RED}Suspended{$RESET}";
        say "Public Key: $public-key";
        exit 3;
    }
    if $state ne 'active' {
        say "{$RED}Invalid{$RESET}";
        say "Public Key: $public-key";
        say "Reason: $reason";
        exit 3;
    }

    my $expires = 'N/A';
    my $remaining = 'N/A';
    if %result<valid_through> ~~ Real {
        my $secs = (%result<valid_through> / 1000).floor;
        $expires = DateTime.new($secs).Str;
        my $left = $secs - now.Int;
        $remaining = $left <= 0 ?? 'expired'
            !! "{$left div 86400}d {($left % 86400) div 3600}h {($left % 3600) div 60}m";
    }
    say "{$GREEN}Valid{$RESET}";
    say "Public Key: $public-key";
    # Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
    my $billing = 'N/A';
    if %result<billing> ~~ Str && %result<billing> ne '' {
        $billing = %result<billing>;
    } elsif %result<tier> ~~ Real {
        $billing = %result<tier> == -1 ?? 'free' !! %result<tier> == 0 ?? 'demo' !! 'credit';
    }
    say "Billing: $billing";
    say "Concurrency: {%result<concurrency> ~~ Real ?? %result<concurrency> !! 'N/A'}";
    say "Credit: \${%result<credit_balance_usd>}" if $billing eq 'credit' && %result<credit_balance_usd> ~~ Str;
    say "Status: {%result<status> // 'N/A'}";
    say "Expires: $expires";
    say "Time Remaining: $remaining";
}

sub cmd-image(@args, Int :$account-index = -1) {
    my ($public-key, $secret-key) = get-credentials(:$account-index);
    my $list-mode = False;
    my $info-id = '';
    my $delete-id = '';
    my $lock-id = '';
    my $unlock-id = '';
    my $publish-id = '';
    my $source-type = '';
    my $visibility-id = '';
    my $visibility-mode = '';
    my $spawn-id = '';
    my $clone-id = '';
    my $name = '';
    my $description = '';
    my $ports = '';
    my $list-filter = '';

    # Parse arguments
    my Int $i = 0;
    while $i < @args.elems {
        given @args[$i] {
            when '--list' {
                $list-mode = True;
            }
            when '-l' {
                $list-mode = True;
            }
            when '--owned' {
                $list-mode = True;
                $list-filter = 'owned';
            }
            when '--shared' {
                $list-mode = True;
                $list-filter = 'shared';
            }
            when '--public' {
                $list-mode = True;
                $list-filter = 'public';
            }
            when '--info' {
                $info-id = require-arg(@args, $i, '--info');
            }
            when '--delete' {
                $delete-id = require-arg(@args, $i, '--delete');
            }
            when '--lock' {
                $lock-id = require-arg(@args, $i, '--lock');
            }
            when '--unlock' {
                $unlock-id = require-arg(@args, $i, '--unlock');
            }
            when '--publish' {
                $publish-id = require-arg(@args, $i, '--publish');
            }
            when '--source-type' {
                $source-type = require-arg(@args, $i, '--source-type');
            }
            when '--visibility' {
                if $i + 2 >= @args.elems || @args[$i + 1].starts-with('-') || @args[$i + 2].starts-with('-') {
                    note "{$RED}Error: --visibility requires image ID and visibility mode (private, unlisted, or public){$RESET}";
                    exit 1;
                }
                $visibility-id = require-arg(@args, $i, '--visibility');
                $visibility-mode = require-arg(@args, $i, '--visibility');
            }
            when '--spawn' {
                $spawn-id = require-arg(@args, $i, '--spawn');
            }
            when '--clone' {
                $clone-id = require-arg(@args, $i, '--clone');
            }
            when '--name' {
                $name = require-arg(@args, $i, '--name');
            }
            when '--description' {
                $description = require-arg(@args, $i, '--description');
            }
            when '--ports' {
                $ports = require-arg(@args, $i, '--ports');
            }
        }
        $i++;
    }

    if $list-mode {
        my $endpoint = $list-filter ?? "/images/$list-filter" !! '/images';
        my %result = api-request($endpoint, 'GET', :$public-key, :$secret-key);
        my @images = %result<images>.list;
        unless @images {
            say "No images found";
            return;
        }
        say sprintf("%-40s %-20s %-12s %s", 'ID', 'Name', 'Visibility', 'Created');
        for @images -> %img {
            say sprintf("%-40s %-20s %-12s %s",
                %img<id> // 'N/A', %img<name> // '-', %img<visibility> // 'N/A', %img<created_at> // 'N/A');
        }
        return;
    }

    if $info-id {
        my %result = api-request("/images/{cli-path-id($info-id)}", 'GET', :$public-key, :$secret-key);
        say "{$BLUE}Image Details{$RESET}";
        say "";
        say "Image ID: {%result<id> // 'N/A'}";
        say "Name: {%result<name> // '-'}";
        say "Visibility: {%result<visibility> // 'N/A'}";
        say "Created: {%result<created_at> // 'N/A'}";
        return;
    }

    if $delete-id {
        my ($status, $body) = api-request-with-status("/images/{cli-path-id($delete-id)}", 'DELETE', :$public-key, :$secret-key);
        if $status == 428 {
            if handle-sudo-challenge($body, "/images/{cli-path-id($delete-id)}", 'DELETE', :$public-key, :$secret-key) {
                say "{$GREEN}Image deleted successfully{$RESET}";
            } else {
                note "{$RED}Error: Failed to delete image (OTP verification failed){$RESET}";
                exit 1;
            }
        } elsif $status >= 200 && $status < 300 {
            say "{$GREEN}Image deleted successfully{$RESET}";
        } else {
            note "{$RED}Error: Failed to delete image (HTTP $status){$RESET}";
            exit 1;
        }
        return;
    }

    if $lock-id {
        api-request("/images/{cli-path-id($lock-id)}/lock", 'POST', :$public-key, :$secret-key);
        say "{$GREEN}Image locked successfully{$RESET}";
        return;
    }

    if $unlock-id {
        my ($status, $body) = api-request-with-status("/images/{cli-path-id($unlock-id)}/unlock", 'POST', :$public-key, :$secret-key);
        if $status == 428 {
            if handle-sudo-challenge($body, "/images/{cli-path-id($unlock-id)}/unlock", 'POST', :$public-key, :$secret-key) {
                say "{$GREEN}Image unlocked successfully{$RESET}";
            } else {
                note "{$RED}Error: Failed to unlock image (OTP verification failed){$RESET}";
                exit 1;
            }
        } elsif $status >= 200 && $status < 300 {
            say "{$GREEN}Image unlocked successfully{$RESET}";
        } else {
            note "{$RED}Error: Failed to unlock image (HTTP $status){$RESET}";
            exit 1;
        }
        return;
    }

    if $publish-id {
        unless $source-type {
            note "{$RED}Error: --source-type required for --publish (service or snapshot){$RESET}";
            exit 1;
        }
        my %payload = source_type => $source-type, source_id => $publish-id;
        %payload<name> = $name if $name;
        %payload<description> = $description if $description;
        my %result = api-request('/images', 'POST', %payload, :$public-key, :$secret-key);
        say "{$GREEN}Image published successfully{$RESET}";
        say "Job ID: {%result<job_id> // %result<id> // 'N/A'}";
        return;
    }

    if $visibility-id {
        unless $visibility-mode {
            note "{$RED}Error: visibility mode required (private, unlisted, or public){$RESET}";
            exit 1;
        }
        my %payload = visibility => $visibility-mode;
        api-request("/images/{cli-path-id($visibility-id)}/visibility", 'POST', %payload, :$public-key, :$secret-key);
        say "{$GREEN}Image visibility set to $visibility-mode{$RESET}";
        return;
    }

    if $spawn-id {
        my %payload;
        %payload<name> = $name if $name;
        if $ports {
            %payload<ports> = cli-parse-ports($ports);
        }
        my %result = api-request("/images/{cli-path-id($spawn-id)}/spawn", 'POST', %payload, :$public-key, :$secret-key);
        say "{$GREEN}Service spawned from image{$RESET}";
        say "Service ID: {%result<service_id> // %result<id> // 'N/A'}";
        return;
    }

    if $clone-id {
        my %payload;
        %payload<name> = $name if $name;
        my %result = api-request("/images/{cli-path-id($clone-id)}/clone", 'POST', %payload, :$public-key, :$secret-key);
        say "{$GREEN}Image cloned successfully{$RESET}";
        say "Image ID: {%result<id> // 'N/A'}";
        return;
    }

    note "{$RED}Error: Specify --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, or --clone ID{$RESET}";
    exit 1;
}

sub cmd-snapshot(@args, Int :$account-index = -1) {
    my ($public-key, $secret-key) = get-credentials(:$account-index);
    my $list-mode = False;
    my $info-id = '';
    my $delete-id = '';
    my $lock-id = '';
    my $unlock-id = '';
    my $restore-id = '';
    my $clone-id = '';
    my $session-id = '';
    my $service-id = '';
    my $name = '';
    my $hot = False;
    my $clone-type = '';
    my $ports = '';
    my $shell = '';

    # Parse arguments
    my Int $i = 0;
    while $i < @args.elems {
        given @args[$i] {
            when '--list' | '-l' { $list-mode = True; }
            when '--info' { $info-id = require-arg(@args, $i, '--info'); }
            when '--delete' { $delete-id = require-arg(@args, $i, '--delete'); }
            when '--lock' { $lock-id = require-arg(@args, $i, '--lock'); }
            when '--unlock' { $unlock-id = require-arg(@args, $i, '--unlock'); }
            when '--restore' { $restore-id = require-arg(@args, $i, '--restore'); }
            when '--clone' { $clone-id = require-arg(@args, $i, '--clone'); }
            when '--session' { $session-id = require-arg(@args, $i, '--session'); }
            when '--service' { $service-id = require-arg(@args, $i, '--service'); }
            when '--name' { $name = require-arg(@args, $i, '--name'); }
            when '--hot' { $hot = True; }
            when '--type' | '--clone-type' { $clone-type = require-arg(@args, $i, ~$_); }
            when '--ports' { $ports = require-arg(@args, $i, '--ports'); }
            when '--shell' | '-s' { $shell = require-arg(@args, $i, ~$_); }
        }
        $i++;
    }

    if $list-mode {
        my @snapshots = snapshot-list(:$public-key, :$secret-key);
        unless @snapshots {
            say "No snapshots found";
            return;
        }
        say sprintf("%-40s %-20s %-10s %-10s %s", 'ID', 'Name', 'Type', 'Locked', 'Created');
        for @snapshots -> %s {
            say sprintf("%-40s %-20s %-10s %-10s %s",
                %s<id> // 'N/A', %s<name> // '-', %s<type> // 'N/A',
                %s<locked> ?? 'Yes' !! 'No', %s<created_at> // 'N/A');
        }
        return;
    }

    if $info-id {
        my %result = snapshot-get(cli-path-id($info-id), :$public-key, :$secret-key);
        say to-json(%result, :pretty);
        return;
    }

    if $delete-id {
        my ($status, $body) = api-request-with-status("/snapshots/{cli-path-id($delete-id)}", 'DELETE', :$public-key, :$secret-key);
        if $status == 428 {
            if handle-sudo-challenge($body, "/snapshots/{cli-path-id($delete-id)}", 'DELETE', :$public-key, :$secret-key) {
                say "{$GREEN}Snapshot deleted: $delete-id{$RESET}";
            } else {
                note "{$RED}Error: Failed to delete snapshot (OTP verification failed){$RESET}";
                exit 1;
            }
        } elsif $status >= 200 && $status < 300 {
            say "{$GREEN}Snapshot deleted: $delete-id{$RESET}";
        } else {
            note "{$RED}Error: Failed to delete snapshot (HTTP $status){$RESET}";
            exit 1;
        }
        return;
    }

    if $lock-id {
        snapshot-lock(cli-path-id($lock-id), :$public-key, :$secret-key);
        say "{$GREEN}Snapshot locked: $lock-id{$RESET}";
        return;
    }

    if $unlock-id {
        my ($status, $body) = api-request-with-status("/snapshots/{cli-path-id($unlock-id)}/unlock", 'POST', :$public-key, :$secret-key);
        if $status == 428 {
            if handle-sudo-challenge($body, "/snapshots/{cli-path-id($unlock-id)}/unlock", 'POST', :$public-key, :$secret-key) {
                say "{$GREEN}Snapshot unlocked: $unlock-id{$RESET}";
            } else {
                note "{$RED}Error: Failed to unlock snapshot (OTP verification failed){$RESET}";
                exit 1;
            }
        } elsif $status >= 200 && $status < 300 {
            say "{$GREEN}Snapshot unlocked: $unlock-id{$RESET}";
        } else {
            note "{$RED}Error: Failed to unlock snapshot (HTTP $status){$RESET}";
            exit 1;
        }
        return;
    }

    if $restore-id {
        snapshot-restore(cli-path-id($restore-id), :$public-key, :$secret-key);
        say "{$GREEN}Snapshot restored: $restore-id{$RESET}";
        return;
    }

    if $clone-id {
        $clone-type ||= 'session';
        cli-parse-ports($ports) if $ports;
        my $new-id = snapshot-clone(cli-path-id($clone-id), :$clone-type, :$name, :$ports, :$shell, :$public-key, :$secret-key);
        say "{$GREEN}Cloned to $clone-type: $new-id{$RESET}";
        return;
    }

    if $session-id {
        my $snap-id = snapshot-session($session-id, :$name, :$hot, :$public-key, :$secret-key);
        say "{$GREEN}Snapshot created: $snap-id{$RESET}";
        return;
    }

    if $service-id {
        my $snap-id = snapshot-service($service-id, :$name, :$hot, :$public-key, :$secret-key);
        say "{$GREEN}Snapshot created: $snap-id{$RESET}";
        return;
    }

    note "{$RED}Error: Specify --list, --info ID, --delete ID, --lock ID, --unlock ID, --restore ID, --clone ID, --session ID, or --service ID{$RESET}";
    exit 1;
}

# paas logs CLI (mirrors the C client)
# Cursor path: a non-empty custom $cursor-file (--cursor-file) is used as-is,
# relative to CWD, and never consults HOME; Str/"" falls back to our default.
sub paas-cursor-custom($cursor-file --> Bool) { so ($cursor-file.defined && $cursor-file ne '') }

sub paas-cursor-path($cursor-file = Str) {
    return $cursor-file.IO if paas-cursor-custom($cursor-file);
    my $d = unsandbox-home-dir();
    $d.defined ?? $d.add('paas_log_cursor') !! IO::Path
}

sub paas-read-cursor($cursor-file = Str) {
    my $p = paas-cursor-path($cursor-file);
    return Str unless $p.defined && !$p.l && $p.e;
    my $ts = try $p.slurp.trim.Int;
    return Str unless $ts && $ts > 0;
    return "{max(5, now.Int - $ts)}s";
}

# Only our default ~/.unsandbox is created & tightened to 0700; a custom
# $cursor-file never creates or chmods its parent directory.
sub paas-write-cursor($cursor-file = Str) {
    my $p = paas-cursor-path($cursor-file) or return;
    unless paas-cursor-custom($cursor-file) {
        my $dir = $p.parent;
        unless $dir.d { try { $dir.mkdir(0o700) } }
        try { $dir.chmod(0o700) unless $dir.l };
    }
    try { write-private-atomic($p, "{now.Int}\n") };
}

sub paas-print-tagged($src, $line) {
    if !$src.defined { say $line; return }
    my $tag = sprintf('%-12s', $src);
    say %*ENV<NO_COLOR> ?? "$tag $line" !! "\e[36m$tag\e[0m $line";
    $*OUT.flush;
}

sub cmd-paas-logs(@args, Int :$account-index = -1) {
    my %o = source => 'all', lines => 100;
    my $i = 0;
    while $i < @args.elems {
        my $a = @args[$i];
        my $v = $i + 1 < @args.elems ?? @args[$i + 1] !! Str;
        given $a {
            when '-p'        { if $v.defined { %o<pk> = $v; $i++ } }
            when '-k'        { if $v.defined { %o<sk> = $v; $i++ } }
            when '--source'  { if $v.defined { %o<source> = $v; $i++ } }
            when '--all'     { %o<source> = 'all' }
            when '--api'     { %o<source> = 'api' }
            when '--portal'  { %o<source> = 'portal' }
            when '--pool'    { if $v.defined { %o<source> = "pool/$v"; $i++ } }
            when '--lines' | '-n' { if $v.defined { %o<lines> = max(1, min(10000, (try $v.Int) // 0)); $i++ } }
            when '--since'   { if $v.defined { %o<since> = $v; $i++ } }
            when '--grep'    { if $v.defined { %o<grep> = $v; $i++ } }
            when '--level' | '-l' { if $v.defined { %o<level> = $v; $i++ } }
            when '--follow' | '-f' { %o<follow> = True }
            when '--json'    { %o<json> = True }
            when '--cursor-file' { if $v.defined { %o<cursor-file> = $v; $i++ } }
            when .starts-with('--cursor-file=') { %o<cursor-file> = .substr('--cursor-file='.chars) }
            when '-h' | '--help' { %o<help> = True }
        }
        $i++;
    }
    if %o<help> {
        note q:to/END/.chomp;
        Usage: un.raku paas logs [options]

        Fetch or stream PaaS production logs.

        Sources:
          --all              All sources (default)
          --api              API server logs
          --portal           Portal server logs
          --pool NODE        Pool node logs (e.g., cammy, ai)
          --source SOURCE    Source string (api, portal, pool/cammy, all)

        Options:
          --lines N, -n N    Number of lines (default: 100, max: 10000)
          --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)
          --grep PATTERN     Filter log lines by pattern
          --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
          --follow, -f       Follow logs in real-time (Ctrl+C to stop)
          --json             Output raw JSON response
          --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
          -p KEY             Public key
          -k KEY             Secret key
          -h                 Show this help

        Portal: UNSANDBOX_PORTAL_URL (default https://unsandbox.com)
        Requires a partner API key with log access enabled.
        END
        exit 0;
    }
    # -p/-k count only as a pair; otherwise the normal credential chain
    my %cred = (%o<pk>.defined && %o<sk>.defined)
        ?? (public-key => %o<pk>, secret-key => %o<sk>) !! (account-index => $account-index);
    if %o<follow> {
        note "Streaming %o<source> logs... (Ctrl+C to stop)";
        my $cursor-file = %o<cursor-file> // Str;
        signal(SIGINT).tap({
            paas-write-cursor($cursor-file);
            note "\nStream stopped.";
            exit 0;
        });
        my $code = logs-stream(:source(%o<source>), :grep(%o<grep>), :level(%o<level>),
                               :callback(&paas-print-tagged), |%cred);
        if $code == 401 || $code == 403 { note "Error: HTTP $code (auth failed)"; exit 1 }
        note "Error: HTTP $code";
        exit 1;
    }
    my $since = %o<since> // paas-read-cursor(%o<cursor-file> // Str) // '5m';
    my ($code, $body) = portal-logs-get(%o<source>, %o<lines>, $since, %o<grep>, %o<level>, |%cred);
    if $code == 0 { note "Error: Network error fetching logs"; exit 1 }
    if $code != 200 {
        my $obj = try from-json($body);
        my $err = ($obj ~~ Associative && $obj<error> ~~ Str && $obj<error> ne '') ?? " — $obj<error>" !! '';
        note "Error: HTTP $code$err";
        exit 1;
    }
    paas-write-cursor(%o<cursor-file> // Str);
    if %o<json> { say $body; exit 0 }
    my $obj = try from-json($body);
    unless $obj ~~ Associative && $obj<lines> ~~ Positional {
        note "Error: Invalid response format";
        exit 1;
    }
    my $is-all = $obj<sources>:exists;
    for $obj<lines>.list -> $e {
        if $e ~~ Associative {
            $is-all ?? paas-print-tagged($e<source> // Str, $e<line>) !! say $e<line>;
        } else {
            say $e;
        }
    }
    exit 0;
}

sub cmd-paas(@args, Int :$account-index = -1) {
    if !@args {
        note "Usage: un.raku paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs";
        exit 1;
    }
    if @args[0] eq 'logs' { cmd-paas-logs(@args[1..*], :$account-index); return }
    note "Error: Unknown paas command '@args[0]'";
    exit 1;
}

sub MAIN(*@args is copy) is export {
    $CLI-MODE = True;
    # Pre-parse --account N (global credential flag) before dispatching
    my $account-index = -1;
    my $i = 0;
    while $i < @args.elems {
        if @args[$i] eq '--account' {
            unless $i + 1 < @args.elems {
                note "{$RED}Error: --account requires a non-negative integer{$RESET}";
                exit 1;
            }
            my $raw-acct = @args[$i + 1];
            unless $raw-acct ~~ /^\d+$/ {
                note "{$RED}Error: --account requires a non-negative integer, got: $raw-acct{$RESET}";
                exit 1;
            }
            $account-index = $raw-acct.Int;
            @args.splice($i, 2);
        } else {
            $i++;
        }
    }

    # Global --os OS / --os=OS before the subcommand or source file
    while @args && (@args[0] eq '--os' || @args[0].starts-with('--os=')) {
        my $os-value;
        if @args[0] eq '--os' {
            unless @args.elems > 1 {
                note "{$RED}Error: --os requires a value: linux or freebsd{$RESET}";
                exit 1;
            }
            $os-value = @args[1];
            @args.splice(0, 2);
        } else {
            $os-value = @args[0].substr(5);
            @args.splice(0, 1);
        }
        $TARGET-OS = try normalize-os($os-value);
        unless $TARGET-OS.defined {
            note "{$RED}Error: invalid --os '$os-value' (expected linux or freebsd){$RESET}";
            exit 1;
        }
    }

    unless @args {
        note "Usage: un.raku [options] <source_file>";
        note "       un.raku -s <language> '<code>'";
        note "       un.raku session [--list|--kill ID|--boost ID [--vcpu N]|--unboost ID]";
        note "       un.raku service [options]";
        note "       un.raku snapshot [options]";
        note "       un.raku image [options]";
        note "       un.raku key [options]";
        note "       un.raku key --buy-credit        (buy credit)";
        note "       un.raku languages [--json]";
        note "       un.raku paas logs [options]";
        note "";
        note "Global options:";
        note "  --os OS             Target OS: linux (default) or freebsd (execute, session, service)";
        note "  --account N         Use account N from accounts.csv";
        note "";
        note "Languages options:";
        note "  --json              Output as JSON array";
        note "";
        note "Service options:";
        note "  --add-domain ID             Add custom domains (requires --domains)";
        note "  --remove-domain ID          Remove custom domains (requires --domains)";
        note "  --set-domains ID            Replace all custom domains (requires --domains)";
        note "  --domains DOMAINS           Custom domains (comma-separated)";
        note "  --logs ID                   Get all service logs";
        note "  --tail ID                   Get last 9000 lines of service logs";
        note "  --dump-bootstrap ID [FILE]  Dump bootstrap script from service";
        note "  --dump-file FILE            Output file path for --dump-bootstrap";
        note "  --show-freeze-page ID       Show freeze page when service is frozen";
        note "  --no-show-freeze-page ID    Hide freeze page when service is frozen";
        note "  --auto-unfreeze ID          Enable auto-unfreeze on HTTP request";
        note "  --no-auto-unfreeze ID       Disable auto-unfreeze on HTTP request";
        note "  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service";
        note "  --fork ID                   Fork a service into a new service (--name, --ports, -v, -n, --no-start, --json)";
        note "  --no-start                  Create forked service without starting it (with --fork)";
        note "  --cron ID                   Show cron schedule and entries";
        note "  --cron-set ID \"SCHEDULE\" \"COMMAND\"  Replace entries with one schedule + command";
        note "  --cron-sync ID              Sync cron entries from /etc/crontabs/root";
        note "  --cron-clear ID             Remove all cron entries";
        note "  --max-unattended N          Max unattended runs 1-100 (--cron-set/--cron-sync)";
        note "  --json                      Output raw JSON response (with --fork/--cron*)";
        note "";
        note "Snapshot options:";
        note "  --list              List all snapshots";
        note "  --info ID           Get snapshot details";
        note "  --delete ID         Delete a snapshot";
        note "  --lock ID           Lock snapshot to prevent deletion";
        note "  --unlock ID         Unlock snapshot";
        note "  --restore ID        Restore a snapshot";
        note "  --clone ID          Clone snapshot (requires --clone-type)";
        note "  --session ID        Create snapshot from session";
        note "  --service ID        Create snapshot from service";
        note "  --name NAME         Name for the snapshot";
        note "  --hot               Create hot snapshot (while running)";
        note "  --clone-type TYPE   Clone type: session or service";
        note "  --ports PORTS       Ports for cloned service";
        note "  --shell SHELL       Shell for cloned session";
        note "";
        note "Image options:";
        note "  --list              List all images";
        note "  --owned             List images we own";
        note "  --shared            List images shared with us";
        note "  --public            List public images";
        note "  --info ID           Get image details";
        note "  --delete ID         Delete an image";
        note "  --lock ID           Lock image to prevent deletion";
        note "  --unlock ID         Unlock image";
        note "  --publish ID        Publish image from service/snapshot";
        note "  --source-type TYPE  Source type: service or snapshot";
        note "  --description TEXT  Description for --publish";
        note "  --visibility ID MODE  Set visibility: private, unlisted, public";
        note "  --spawn ID          Spawn new service from image";
        note "  --clone ID          Clone an image";
        note "  --name NAME         Name for spawned service or cloned image";
        note "  --ports PORTS       Ports for spawned service";
        note "  --grant ID KEY      Grant image access to API key";
        note "  --revoke ID KEY     Revoke image access from API key";
        note "  --trusted ID        List trusted API keys for image";
        note "  --transfer ID KEY   Transfer image ownership";
        exit 1;
    }

    given @args[0] {
        when 'session' {
            cmd-session(@args[1..*], :$account-index);
        }
        when 'service' {
            cmd-service(@args[1..*], :$account-index);
        }
        when 'snapshot' {
            cmd-snapshot(@args[1..*], :$account-index);
        }
        when 'image' {
            cmd-image(@args[1..*], :$account-index);
        }
        when 'key' {
            cmd-key(@args[1..*], :$account-index);
        }
        when 'languages' {
            cmd-languages(@args[1..*], :$account-index);
        }
        when 'paas' {
            cmd-paas(@args[1..*], :$account-index);
        }
        default {
            cmd-execute(@args, :$account-index);
        }
    }
}

# Run as a script (raku un.raku ...): Raku does not call a MAIN that lives
# inside a `unit module`, so dispatch here when this file is the program.
MAIN(|@*ARGS) if $*PROGRAM.resolve.Str eq $?FILE.IO.resolve.Str;
