#!/usr/bin/env perl
# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# unsandbox.com Perl SDK (Synchronous)
# Full API with execution, sessions, services, snapshots, and images.
#
# Library Usage:
#     use Un;
#     my $result = Un::execute("python", "print(42)");
#     print $result->{stdout};
#
# CLI Usage:
#     perl un.pl script.py
#     perl un.pl -s python 'print(42)'
#     perl un.pl session --list
#     perl un.pl service --list
#     perl un.pl snapshot --list
#     perl un.pl image --list
#
# Authentication Priority (4-tier):
#     1. Function arguments (public_key, secret_key)
#     2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
#     3. Config file (~/.unsandbox/accounts.csv, line 0 by default)
#     4. Local directory (./accounts.csv, line 0 by default)
#
# Copyright 2025 TimeHexOn & foxhop & russell@unturf

use strict;
use warnings;
use JSON::PP;
use LWP::UserAgent;
use HTTP::Request;
use Digest::SHA qw(hmac_sha256_hex);
use MIME::Base64;
use File::Basename;
use File::Path qw(make_path);
use Fcntl ();
use Time::HiRes qw(time sleep);

package Un;

# Imports above land in main; Un needs its own.
use JSON::PP;
use Digest::SHA qw(hmac_sha256_hex);
use Encode qw(encode_utf8);
use File::Basename;
use File::Path qw(make_path);
use Fcntl ();
use Time::HiRes qw(time sleep);

our $VERSION = "4.4.0";
our $API_BASE = ($ENV{UNSANDBOX_API_URL} || 'https://api.unsandbox.com') =~ s{/+$}{}r;
our $PORTAL_BASE = ($ENV{UNSANDBOX_PORTAL_URL} || 'https://unsandbox.com') =~ s{/+$}{}r;

# Thread-local error storage
our $LAST_ERROR = "";
our $CLI_MODE = 0;  # set by the CLI: non-2xx HTTP failures print details and exit 1
our $LAST_STATUS = 0;        # HTTP status of the last failed api_request (0 = none)
our $LAST_RETRY_AFTER = '';  # seconds to wait from the last 429 (header first, then body)
our $ACCOUNT_INDEX = -1;  # -1 means not set; set to N to use accounts.csv row N

# Colors
my $BLUE = "\033[34m";
my $RED = "\033[31m";
my $GREEN = "\033[32m";
my $YELLOW = "\033[33m";
my $RESET = "\033[0m";

# Extension to language mapping
# Kept in sync with detect_language_from_extension() in clients/c/src/un.c
my %EXT_MAP = (
    '.py' => 'python', '.js' => 'javascript', '.mjs' => 'javascript', '.cjs' => 'javascript',
    '.ts' => 'typescript', '.rb' => 'ruby', '.php' => 'php',
    '.pl' => 'perl', '.pm' => 'perl',
    '.raku' => 'raku', '.rakumod' => 'raku', '.p6' => 'raku', '.pl6' => 'raku',
    '.sh' => 'bash', '.bash' => 'bash', '.r' => 'r', '.lua' => 'lua',
    '.go' => 'go', '.rs' => 'rust', '.c' => 'c',
    '.cpp' => 'cpp', '.cc' => 'cpp', '.cxx' => 'cpp', '.java' => 'java',
    '.kt' => 'kotlin', '.kts' => 'kotlin', '.m' => 'objc', '.cs' => 'csharp',
    '.fs' => 'fsharp', '.fsx' => 'fsharp', '.hs' => 'haskell', '.ml' => 'ocaml',
    '.clj' => 'clojure', '.scm' => 'scheme', '.ss' => 'scheme',
    '.erl' => 'erlang', '.ex' => 'elixir', '.exs' => 'elixir', '.jl' => 'julia',
    '.d' => 'd', '.nim' => 'nim', '.zig' => 'zig', '.v' => 'v', '.cr' => 'crystal',
    '.dart' => 'dart', '.groovy' => 'groovy',
    '.f' => 'fortran', '.f90' => 'fortran', '.f95' => 'fortran', '.f03' => 'fortran', '.f08' => 'fortran',
    '.lisp' => 'commonlisp', '.cl' => 'commonlisp', '.lsp' => 'lumbda',
    '.cob' => 'cobol', '.cbl' => 'cobol', '.tcl' => 'tcl', '.awk' => 'awk',
    '.pro' => 'prolog', '.p' => 'prolog',
    '.4th' => 'forth', '.forth' => 'forth', '.fth' => 'forth',
    '.ps1' => 'powershell'
);

# ============================================================================
# Utility Functions
# ============================================================================

sub version { return $VERSION; }

sub last_error { return $LAST_ERROR; }

sub set_error {
    my ($msg) = @_;
    $LAST_ERROR = $msg;
}

sub detect_language {
    my ($filename) = @_;
    return undef unless $filename;
    # Compound suffixes are checked before the single extension, and need
    # a stem before them ("x.deno.ts", not ".deno.ts" alone).
    my $base = lc(basename($filename));
    for my $c (['.deno.ts', 'deno'], ['.dotnet.cs', 'dotnet']) {
        my ($suffix, $lang) = @$c;
        return $lang
            if length($base) > length($suffix) && substr($base, -length($suffix)) eq $suffix;
    }
    my ($name, $dir, $ext) = fileparse($filename, qr/\.[^.]*/);
    return $EXT_MAP{lc($ext)};
}

sub hmac_sign {
    my ($secret, $message) = @_;
    return undef unless defined $secret && defined $message;
    # Digest::SHA wants bytes: a wide (UTF-8 flagged) string would die with
    # "Wide character in subroutine entry".
    $secret = encode_utf8($secret) if utf8::is_utf8($secret);
    $message = encode_utf8($message) if utf8::is_utf8($message);
    return hmac_sha256_hex($message, $secret);
}

# ============================================================================
# Credential Management
# ============================================================================

# ~/.unsandbox, or undef when HOME is unset or empty (never "/.unsandbox").
sub unsandbox_home_dir {
    return (defined $ENV{HOME} && length $ENV{HOME}) ? "$ENV{HOME}/.unsandbox" : undef;
}

sub load_accounts_csv {
    my ($path) = @_;
    if (!$path) {
        my $dir = unsandbox_home_dir();
        return [] unless defined $dir;
        $path = "$dir/accounts.csv";
    }
    return [] unless -e $path;

    my @accounts;
    open my $fh, '<', $path or return [];
    while (my $line = <$fh>) {
        chomp $line;
        next if !$line || $line =~ /^\s*#/;
        my ($pk, $sk) = map { defined $_ ? s/^\s+|\s+$//gr : $_ } (split /,/, $line)[0, 1];
        push @accounts, [$pk, $sk] if $pk && $sk;
    }
    close $fh;
    return \@accounts;
}

sub parse_env_account_index {
    my $env_raw = defined $ENV{UNSANDBOX_ACCOUNT} ? $ENV{UNSANDBOX_ACCOUNT} : '';
    return $env_raw =~ /\A[0-9]+\z/ ? int($env_raw) : 0;
}

sub get_credentials {
    my (%opts) = @_;

    # Tier 1: Arguments
    return ($opts{public_key}, $opts{secret_key}) if $opts{public_key} && $opts{secret_key};

    # Tier 2: --account N flag → bypass env vars, load CSV row N directly
    my $ai = exists $opts{account_index} ? $opts{account_index} : $Un::ACCOUNT_INDEX;
    if (defined $ai && $ai >= 0) {
        my $home_accounts = load_accounts_csv();
        return @{$home_accounts->[$ai]} if @$home_accounts > $ai;
        my $local_accounts = load_accounts_csv("./accounts.csv");
        return @{$local_accounts->[$ai]} if @$local_accounts > $ai;
        set_error("Account index $ai not found in accounts.csv");
        return (undef, undef);
    }

    # Tier 3: Environment
    if ($ENV{UNSANDBOX_PUBLIC_KEY} && $ENV{UNSANDBOX_SECRET_KEY}) {
        return ($ENV{UNSANDBOX_PUBLIC_KEY}, $ENV{UNSANDBOX_SECRET_KEY});
    }

    # Legacy fallback
    if ($ENV{UNSANDBOX_API_KEY}) {
        return ($ENV{UNSANDBOX_API_KEY}, '');
    }

    # Tier 4: Home directory (row UNSANDBOX_ACCOUNT, default 0)
    my $row = parse_env_account_index();
    my $home_accounts = load_accounts_csv();
    return @{$home_accounts->[$row]} if $row >= 0 && @$home_accounts > $row;

    # Tier 5: Local directory
    my $local_accounts = load_accounts_csv("./accounts.csv");
    return @{$local_accounts->[$row]} if $row >= 0 && @$local_accounts > $row;

    set_error("No credentials found");
    return (undef, undef);
}

# ============================================================================
# API Communication
# ============================================================================

# Describe an HTTP error response. For 402 / 403 / 429 this surfaces the API
# message, the buy-credit URL (buy_credit_url, fund.card_url, topup_url) and
# Retry-After / retry_after(_s), matching print_http_error() in clients/c/src/un.c.
sub describe_http_error {
    my ($res) = @_;
    my $code = $res->code;
    my $content = $res->content // '';
    my $data = eval { decode_json($content) };
    $data = {} unless ref($data) eq 'HASH';
    my $err = defined $data->{error} && !ref($data->{error}) ? $data->{error} : '';
    my $msg = defined $data->{message} && !ref($data->{message}) ? $data->{message} : '';
    my @lines;
    if ($code == 402) {
        push @lines, $err eq 'deep_freeze' ? "Account in deep freeze (HTTP 402)"
                   : $err eq 'out_of_credit' ? "Out of credit (HTTP 402)"
                   : "Payment required (HTTP 402)";
        push @lines, "  " . ($msg ne '' ? $msg : $err) if $msg ne '' || $err ne '';
        my $bal = $data->{credit_balance_usd} // $data->{balance};
        push @lines, "  Balance: " . ($bal =~ /^\$/ ? '' : '$') . $bal if defined $bal && !ref($bal) && $bal ne '';
    } elsif ($code == 429) {
        push @lines, $msg ne '' ? "Rate limit exceeded (HTTP 429): $msg"
                   : $err ne '' ? "Rate limit exceeded (HTTP 429): $err"
                   : "Too many requests (HTTP 429). Please wait and try again.";
        my $ra = _retry_after($res, $data);
        push @lines, "  Retry after $ra seconds." if $ra ne '' && $ra ne '0';
    } elsif ($code == 403) {
        push @lines, "HTTP 403: " . ($msg ne '' ? $msg : $err ne '' ? $err : 'Forbidden');
    } else {
        return "API error ($code): $content";
    }
    my $url = $data->{buy_credit_url};
    $url = $data->{fund}{card_url} if (!defined $url || $url eq '') && ref($data->{fund}) eq 'HASH';
    $url = $data->{topup_url} if !defined $url || $url eq '';
    if (defined $url && !ref($url) && $url ne '') {
        push @lines, "  Buy credit: $url";
        push @lines, "Hint: add credit with 'un key --buy-credit' or open $url";
    }
    return join("\n", @lines);
}

# Seconds to wait from a 429: a numeric Retry-After header wins, then the
# body's retry_after_s / retry_after (matching clients/c/src/un.c). '' if none.
sub _retry_after {
    my ($res, $data) = @_;
    my $hdr = $res->header('Retry-After');
    if (defined $hdr) {
        $hdr =~ s/^\s+|\s+$//g;
        return $hdr if $hdr =~ /^\d+(?:\.\d+)?$/;
    }
    for my $k (qw(retry_after_s retry_after)) {
        my $v = $data->{$k};
        return "$v" if defined $v && !ref($v) && $v =~ /^\d+(?:\.\d+)?$/;
    }
    return '';
}

# True for HTTP 402, 429, or a 403 whose body says credit is required (error
# credit_required / out_of_credit / payment_required / insufficient_credit, or
# a buy_credit_url / fund.card_url / topup_url).
sub is_payment_rate {
    my ($code, $data) = @_;
    return 1 if $code == 402 || $code == 429;
    return 0 unless $code == 403 && ref($data) eq 'HASH';
    my $err = $data->{error};
    return 1 if defined $err && !ref($err)
        && $err =~ /^(?:credit_required|out_of_credit|payment_required|insufficient_credit)$/;
    for my $url ($data->{buy_credit_url}, (ref($data->{fund}) eq 'HASH' ? $data->{fund}{card_url} : undef), $data->{topup_url}) {
        return 1 if defined $url && !ref($url) && $url ne '';
    }
    return 0;
}

# CLI only: non-2xx HTTP failures are final, so print the details and stop.
sub _cli_http_exit {
    my ($res) = @_;
    return unless $CLI_MODE;
    print STDERR "${RED}Error: $LAST_ERROR${RESET}\n";
    exit 1;
}

# Drop every control char (\x00-\x1f, \x7f) from a header value so a key,
# OTP or challenge id can never inject CR/LF into extra HTTP headers.
sub _strip_ctl {
    my ($v) = @_;
    $v = '' unless defined $v;
    $v =~ s/[\x00-\x1f\x7f]//g;
    return $v;
}

sub api_request {
    my ($method, $endpoint, $body, %opts) = @_;
    my $extra_headers = delete $opts{extra_headers} || {};
    my $content_type = delete $opts{content_type} || 'application/json';
    my ($pk, $sk) = get_credentials(%opts);

    unless ($pk) {
        set_error("No credentials available");
        return undef;
    }

    my $timestamp = int(time);
    my $body_str = '';
    if ($body) {
        $body_str = ref($body) ? encode_json($body) : $body;
    }
    # Sign and send the same UTF-8 bytes
    $body_str = encode_utf8($body_str) if utf8::is_utf8($body_str);

    my $ua = LWP::UserAgent->new(timeout => 300, max_redirect => 0);
    my $url = "$API_BASE$endpoint";
    my $req = HTTP::Request->new($method, $url);

    $req->header('Authorization' => 'Bearer ' . _strip_ctl($pk));
    $req->header('Content-Type' => $content_type);

    # HMAC signature
    if ($sk) {
        # The server verifies against the request path without the query string
        # (conn.request_path), so sign only the part before '?'.
        (my $sign_path = $endpoint) =~ s/\?.*//s;
        my $sig_input = "$timestamp:$method:$sign_path:$body_str";
        my $signature = hmac_sign($sk, $sig_input);
        $req->header('X-Timestamp' => $timestamp);
        $req->header('X-Signature' => $signature);
    }

    # Add extra headers
    for my $key (keys %$extra_headers) {
        $req->header($key => _strip_ctl($extra_headers->{$key}));
    }

    $req->content($body_str) if $body_str;

    my $res = $ua->request($req);

    unless ($res->is_success) {
        $LAST_STATUS = $res->code;
        if ($res->code == 429) {
            my $data = eval { decode_json($res->content // '') };
            $LAST_RETRY_AFTER = _retry_after($res, ref($data) eq 'HASH' ? $data : {});
        }
        set_error(describe_http_error($res));
        _cli_http_exit($res);
        return undef;
    }

    return decode_json($res->content) if $res->content;
    return { success => 1 };
}

sub api_request_with_sudo {
    my ($method, $endpoint, $body, %opts) = @_;
    my ($pk, $sk) = get_credentials(%opts);

    my $timestamp = int(time);
    my $body_str = '';
    if ($body) {
        $body_str = ref($body) ? encode_json($body) : $body;
    }
    # Sign and send the same UTF-8 bytes
    $body_str = encode_utf8($body_str) if utf8::is_utf8($body_str);

    my $ua = LWP::UserAgent->new(timeout => 300, max_redirect => 0);
    my $url = "$API_BASE$endpoint";
    my $req = HTTP::Request->new($method, $url);

    $req->header('Authorization' => 'Bearer ' . _strip_ctl($pk));
    $req->header('Content-Type' => 'application/json');

    if ($sk) {
        # The server verifies against the request path without the query string
        # (conn.request_path), so sign only the part before '?'.
        (my $sign_path = $endpoint) =~ s/\?.*//s;
        my $sig_input = "$timestamp:$method:$sign_path:$body_str";
        my $signature = hmac_sign($sk, $sig_input);
        $req->header('X-Timestamp' => $timestamp);
        $req->header('X-Signature' => $signature);
    }

    $req->content($body_str) if $body_str;

    my $res = $ua->request($req);

    # Handle 428 - Sudo OTP required
    if ($res->code == 428) {
        my $response_data = eval { decode_json($res->content) } || {};
        my $challenge_id = $response_data->{challenge_id} || '';

        print STDERR "${YELLOW}Confirmation required. Check your email for a one-time code.${RESET}\n";
        # Never consume piped input as an OTP: require an interactive terminal.
        if (!-t STDIN) {
            print STDERR "${RED}Error: sudo OTP required but stdin is not a terminal; re-run interactively${RESET}\n";
            set_error("sudo OTP required but stdin is not a terminal");
            return undef;
        }
        print STDERR "Enter OTP: ";

        my $otp = <STDIN>;
        return undef unless defined $otp;
        chomp $otp;
        $otp =~ s/\r//g;

        if ($otp eq '') {
            set_error("Operation cancelled");
            return undef;
        }

        my $extra = { 'X-Sudo-OTP' => _strip_ctl($otp) };
        $extra->{'X-Sudo-Challenge'} = _strip_ctl($challenge_id) if $challenge_id;

        return api_request($method, $endpoint, $body, %opts, extra_headers => $extra);
    }

    unless ($res->is_success) {
        set_error(describe_http_error($res));
        _cli_http_exit($res);
        return undef;
    }

    return decode_json($res->content) if $res->content;
    return { success => 1 };
}

# Target OS (--os): linux or freebsd, case-insensitive. Returns the lowercase
# name, or undef (with last_error set) for any other value.
sub normalize_os {
    my ($value) = @_;
    my $os = lc($value // '');
    return $os if $os eq 'linux' || $os eq 'freebsd';
    set_error("invalid os '" . ($value // '') . "' (expected linux or freebsd)");
    return undef;
}

# Add "os" to a request body when $opts{os} is given. Returns false when invalid.
sub _with_os {
    my ($body, %opts) = @_;
    return 1 unless defined $opts{os};
    my $os = normalize_os($opts{os});
    return 0 unless defined $os;
    $body->{os} = $os;
    return 1;
}

# ============================================================================
# Execution Functions (8)
# ============================================================================

sub execute {
    my ($language, $code, %opts) = @_;
    my $body = {
        language => $language,
        code => $code,
        network_mode => $opts{network_mode} || 'zerotrust',
        ttl => $opts{ttl} || 60
    };
    $body->{env} = $opts{env} if $opts{env};
    $body->{input_files} = $opts{input_files} if $opts{input_files};
    $body->{return_artifact} = JSON::PP::true if $opts{return_artifact};
    _with_os($body, %opts) or return undef;
    delete $opts{os};
    my $result = api_request('POST', '/execute', $body, %opts);
    # HTTP 202: {"job_id":...,"status":"pending"|"running"} without stdout;
    # poll GET /jobs/:id until our job reaches a terminal state.
    if (ref($result) eq 'HASH' && defined($result->{job_id}) && !ref($result->{job_id})
        && $result->{job_id} ne '' && !defined($result->{stdout}) && !defined($result->{exit_code})) {
        my $job_id = $result->{job_id};
        _seg($job_id) or return undef;
        return wait_job($job_id, %opts);
    }
    return $result;
}

sub execute_async {
    my ($language, $code, %opts) = @_;
    my $body = {
        language => $language,
        code => $code,
        network_mode => $opts{network_mode} || 'zerotrust',
        ttl => $opts{ttl} || 300
    };
    _with_os($body, %opts) or return undef;
    delete $opts{os};
    return api_request('POST', '/execute/async', $body, %opts);
}

sub wait_job {
    my ($job_id, %opts) = @_;
    my $timeout = $opts{timeout} || 120;
    my @delays = (300, 450, 700, 900, 650, 1600, 2000);

    my $cli = $CLI_MODE;
    my $rate_limited = 0;
    my $max_429 = 6;

    for my $i (0..119) {
        # Suppress the CLI's immediate exit so a transient 429 can be retried.
        $LAST_STATUS = 0;
        $LAST_RETRY_AFTER = '';
        my $job = do { local $CLI_MODE = 0; get_job($job_id, %opts) };
        if (!$job && ($LAST_STATUS == 402 || $LAST_STATUS == 403)) {
            if ($cli) { print STDERR "${RED}Error: $LAST_ERROR${RESET}\n"; exit 1; }
            return undef;
        }
        if (!$job && $LAST_STATUS == 429) {
            $rate_limited++;
            if ($rate_limited > $max_429) {
                set_error("$LAST_ERROR\n  Giving up after $max_429 rate-limit retries.");
                if ($cli) { print STDERR "${RED}Error: $LAST_ERROR${RESET}\n"; exit 1; }
                return undef;
            }
            my $wait = $LAST_RETRY_AFTER ne '' ? $LAST_RETRY_AFTER : 2 ** $rate_limited;
            $wait = 1 if $wait < 1;
            $wait = 30 if $wait > 30;
            sleep($wait);
            next;
        }
        $rate_limited = 0 if $job;
        my $status = (ref($job) eq 'HASH' && defined $job->{status}) ? $job->{status} : '';
        if ($status eq 'completed' || $status eq 'failed'
            || $status eq 'timeout' || $status eq 'cancelled') {
            # Some job responses nest stdout / stderr / exit_code / artifacts
            # under "result": lift them to our top level.
            if (!defined($job->{stdout}) && ref($job->{result}) eq 'HASH') {
                $job = { %$job, %{ $job->{result} } };
            }
            return $job if $status eq 'completed';
            set_error("Job $status: " . ($job->{error} || 'unknown'));
            return undef;
        }

        my $delay = $delays[$i % 7] || 2000;
        sleep($delay / 1000);
    }

    set_error("Max polls exceeded");
    return undef;
}

# Validate a resource ID used as one URL path segment: reject empty, ".", and
# anything containing "..", "/", "\", "?", "#", "%", whitespace or control
# chars, so an ID can never retarget a signed request at another endpoint.
# Sets last_error on failure.
sub _seg {
    my ($v) = @_;
    if (!defined $v || ref($v) || $v eq '' || $v eq '.' || index($v, '..') >= 0
        || $v =~ m{[/\\?#%\s\x00-\x1f\x7f]}) {
        set_error('Invalid resource ID: ' . (defined $v ? "'$v'" : '(undef)'));
        return 0;
    }
    return 1;
}

sub get_job {
    my ($job_id, %opts) = @_;
    _seg($job_id) or return undef;
    return api_request('GET', "/jobs/$job_id", undef, %opts);
}

sub cancel_job {
    my ($job_id, %opts) = @_;
    _seg($job_id) or return undef;
    return api_request('DELETE', "/jobs/$job_id", undef, %opts);
}

sub list_jobs {
    my (%opts) = @_;
    return api_request('GET', '/jobs', undef, %opts);
}

sub get_languages {
    my (%opts) = @_;
    my $cache_ttl = $opts{cache_ttl} || 3600;
    my $home_dir = unsandbox_home_dir();
    my $cache_path = defined $home_dir ? "$home_dir/languages.json" : undef;

    if (defined $cache_path) {
        my $content = read_private_nofollow($cache_path, $cache_ttl);
        if (defined $content) {
            my $cached = eval { decode_json($content) };
            return $cached if ref $cached eq 'ARRAY';
        }
    }

    my $result = api_request('GET', '/languages', undef, %opts);
    my $langs = $result->{languages} || [];

    my $cache_dir = $home_dir;
    mkdir $cache_dir, 0700 if defined $cache_dir && !-d $cache_dir;
    # Refuses symlinks; O_CREAT|O_EXCL|O_NOFOLLOW 0600 temp + rename
    write_private_atomic($cache_path, encode_json($langs)) if defined $cache_path;

    return $langs;
}

# ============================================================================
# Session Functions (9)
# ============================================================================

sub session_list {
    my (%opts) = @_;
    return api_request('GET', '/sessions', undef, %opts);
}

sub session_get {
    my ($session_id, %opts) = @_;
    _seg($session_id) or return undef;
    return api_request('GET', "/sessions/$session_id", undef, %opts);
}

sub session_create {
    my (%opts) = @_;
    my $body = {
        shell => $opts{shell} || 'bash',
    };
    $body->{network_mode} = $opts{network_mode} || $opts{network} if $opts{network_mode} || $opts{network};
    $body->{vcpu} = $opts{vcpu} if $opts{vcpu};
    $body->{input_files} = $opts{input_files} if $opts{input_files};
    $body->{multiplexer} = $opts{multiplexer} || $opts{persistence} if $opts{multiplexer} || $opts{persistence};
    _with_os($body, %opts) or return undef;
    delete $opts{os};
    return api_request('POST', '/sessions', $body, %opts);
}

sub session_destroy {
    my ($session_id, %opts) = @_;
    _seg($session_id) or return undef;
    return api_request('DELETE', "/sessions/$session_id", undef, %opts);
}

sub session_freeze {
    my ($session_id, %opts) = @_;
    _seg($session_id) or return undef;
    return api_request('POST', "/sessions/$session_id/freeze", {}, %opts);
}

sub session_unfreeze {
    my ($session_id, %opts) = @_;
    _seg($session_id) or return undef;
    return api_request('POST', "/sessions/$session_id/unfreeze", {}, %opts);
}

sub session_boost {
    my ($session_id, $vcpu, %opts) = @_;
    _seg($session_id) or return undef;
    return api_request('POST', "/sessions/$session_id/boost", { vcpu => $vcpu }, %opts);
}

sub session_unboost {
    my ($session_id, %opts) = @_;
    _seg($session_id) or return undef;
    return api_request('POST', "/sessions/$session_id/unboost", {}, %opts);
}

sub session_execute {
    my ($session_id, $command, %opts) = @_;
    _seg($session_id) or return undef;
    my $result = api_request('POST', "/sessions/$session_id/execute", { language => 'bash', code => $command }, %opts);
    # 202 Accepted: our command runs as a job; poll until it finishes
    if (ref($result) eq 'HASH' && defined($result->{job_id}) && !ref($result->{job_id})
        && $result->{job_id} ne '' && !defined($result->{stdout}) && !defined($result->{exit_code})) {
        my $job_id = $result->{job_id};
        _seg($job_id) or return undef;
        $result = wait_job($job_id, %opts);
    }
    if (ref($result) eq 'HASH' && ref($result->{result}) eq 'HASH') {
        my $nested = $result->{result};
        my %merged = %$result;
        for my $k (keys %$nested) {
            $merged{$k} = $nested->{$k} unless defined $merged{$k};
        }
        $result = \%merged;
    }
    return $result;
}

# ============================================================================
# Service Functions (17)
# ============================================================================

sub service_list {
    my (%opts) = @_;
    return api_request('GET', '/services', undef, %opts);
}

sub service_get {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('GET', "/services/$service_id", undef, %opts);
}

sub service_create {
    my (%opts) = @_;
    my $body = { name => $opts{name} };
    $body->{ports} = $opts{ports} if $opts{ports};
    $body->{custom_domains} = $opts{domains} if $opts{domains};
    $body->{bootstrap} = $opts{bootstrap} if $opts{bootstrap};
    $body->{bootstrap_content} = $opts{bootstrap_content} if $opts{bootstrap_content};
    $body->{network_mode} = $opts{network_mode} || $opts{network} if $opts{network_mode} || $opts{network};
    $body->{vcpu} = $opts{vcpu} if $opts{vcpu};
    $body->{service_type} = $opts{service_type} if $opts{service_type};
    $body->{input_files} = $opts{input_files} if $opts{input_files};
    $body->{unfreeze_on_demand} = JSON::PP::true if $opts{unfreeze_on_demand};
    _with_os($body, %opts) or return undef;
    delete $opts{os};
    return api_request('POST', '/services', $body, %opts);
}

sub service_destroy {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request_with_sudo('DELETE', "/services/$service_id", undef, %opts);
}

sub service_freeze {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('POST', "/services/$service_id/freeze", {}, %opts);
}

sub service_unfreeze {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('POST', "/services/$service_id/unfreeze", {}, %opts);
}

sub service_lock {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('POST', "/services/$service_id/lock", {}, %opts);
}

sub service_unlock {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request_with_sudo('POST', "/services/$service_id/unlock", {}, %opts);
}

sub service_update_domains {
    my ($service_id, $domains, $action, %opts) = @_;
    $action = 'custom_domains' unless defined $action && $action ne '';
    unless ($action eq 'custom_domains' || $action eq 'add' || $action eq 'remove') {
        set_error("Invalid domains action: $action");
        return undef;
    }
    _seg($service_id) or return undef;
    my @list = ref($domains) eq 'ARRAY' ? @$domains : ();
    return api_request('PUT', "/services/$service_id/domains", { $action => \@list }, %opts);
}

sub service_set_unfreeze_on_demand {
    my ($service_id, $enabled, %opts) = @_;
    _seg($service_id) or return undef;
    my $body = { unfreeze_on_demand => ($enabled ? JSON::PP::true : JSON::PP::false) };
    return api_request('PATCH', "/services/$service_id", $body, %opts);
}

sub service_set_show_freeze_page {
    my ($service_id, $enabled, %opts) = @_;
    _seg($service_id) or return undef;
    my $body = { show_freeze_page => ($enabled ? JSON::PP::true : JSON::PP::false) };
    return api_request('PATCH', "/services/$service_id", $body, %opts);
}

sub service_redeploy {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    my $body = {};
    $body->{bootstrap} = $opts{bootstrap} if $opts{bootstrap};
    $body->{bootstrap_content} = $opts{bootstrap_content} if $opts{bootstrap_content};
    $body->{input_files} = $opts{input_files} if $opts{input_files};
    return api_request('POST', "/services/$service_id/redeploy", $body, %opts);
}

sub service_logs {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    my $has_all = exists $opts{all};
    my $all = delete $opts{all};
    my $lines = delete $opts{lines};
    my $endpoint = "/services/$service_id/logs";
    if ($lines) {
        $endpoint .= "?lines=$lines";
    } elsif (!($has_all && !$all)) {
        $endpoint .= "?all=true";
    }
    return api_request('GET', $endpoint, undef, %opts);
}

sub service_execute {
    my ($service_id, $command, %opts) = @_;
    _seg($service_id) or return undef;
    my $body = { command => $command };
    $body->{timeout} = $opts{timeout} if $opts{timeout};
    my $result = api_request('POST', "/services/$service_id/execute", $body, %opts);
    # 202 Accepted: our command runs as a job; poll until it finishes
    if (ref($result) eq 'HASH' && defined($result->{job_id}) && $result->{job_id} ne ''
        && !defined($result->{stdout})) {
        my $job_id = $result->{job_id};
        _seg($job_id) or return undef;
        return wait_job($job_id, %opts);
    }
    return $result;
}

sub service_env_get {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('GET', "/services/$service_id/env", undef, %opts);
}

sub service_env_set {
    my ($service_id, $env_content, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('PUT', "/services/$service_id/env", $env_content,
                       %opts, content_type => 'text/plain');
}

sub service_env_delete {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('DELETE', "/services/$service_id/env", undef, %opts);
}

sub service_env_export {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('POST', "/services/$service_id/env/export", {}, %opts);
}

sub service_resize {
    my ($service_id, $vcpu, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('PATCH', "/services/$service_id", { vcpu => $vcpu }, %opts);
}

sub _fork_ports {
    my ($ports) = @_;
    my @items;
    if (ref($ports) eq 'ARRAY') {
        @items = @$ports;
    } elsif (!ref($ports) && defined $ports) {
        @items = split(/,/, $ports, -1);
    } else {
        set_error("Invalid ports list");
        return undef;
    }
    if (!@items) {
        set_error("Invalid ports list");
        return undef;
    }
    my @out;
    for my $p (@items) {
        if (!defined($p) || ref($p)) {
            set_error("Invalid ports list");
            return undef;
        }
        my $s = "$p";
        $s =~ s/^\s+|\s+$//g;
        if ($s !~ /\A[0-9]+\z/ || $s < 1 || $s > 65535) {
            set_error("Invalid ports list");
            return undef;
        }
        push @out, int($s);
    }
    return \@out;
}

sub service_fork {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    my $body = {};
    if (defined $opts{name} && $opts{name} ne '') {
        $body->{name} = "$opts{name}";
    }
    if (exists $opts{ports} && defined $opts{ports}) {
        my $empty_arr = (ref($opts{ports}) eq 'ARRAY' && @{$opts{ports}} == 0);
        my $empty_str = (!ref($opts{ports}) && $opts{ports} eq '');
        unless ($empty_arr || $empty_str) {
            my $parsed = _fork_ports($opts{ports});
            return undef unless defined $parsed;
            $body->{ports} = $parsed;
        }
    }
    if (exists $opts{vcpu} && defined $opts{vcpu}) {
        if (ref($opts{vcpu}) || "$opts{vcpu}" !~ /\A[0-9]+\z/ || $opts{vcpu} < 1 || $opts{vcpu} > 8) {
            set_error("vcpu must be an integer 1-8");
            return undef;
        }
        $body->{vcpu} = int($opts{vcpu});
    }
    if (exists $opts{network} && defined $opts{network} && $opts{network} ne '') {
        if ($opts{network} ne 'zerotrust' && $opts{network} ne 'semitrusted') {
            set_error("network must be 'zerotrust' or 'semitrusted'");
            return undef;
        }
        $body->{network_mode} = "$opts{network}";
    }
    if (exists $opts{start} && defined $opts{start}) {
        $body->{start} = $opts{start} ? JSON::PP::true : JSON::PP::false;
    }
    return api_request('POST', "/services/$service_id/fork", $body, %opts);
}

sub _with_max_unattended {
    my ($body, $max_unattended) = @_;
    if (defined $max_unattended) {
        if (ref($max_unattended) || "$max_unattended" !~ /\A[0-9]+\z/ || $max_unattended < 1 || $max_unattended > 100) {
            set_error("max_unattended must be an integer between 1 and 100");
            return 0;
        }
        $body->{max_unattended} = int($max_unattended);
    }
    return 1;
}

sub service_cron_get {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('GET', "/services/$service_id/cron", undef, %opts);
}

sub service_cron_set {
    my $service_id = shift;
    my $schedule = shift;
    _seg($service_id) or return undef;
    my ($command, %opts);
    if (ref($schedule) eq 'ARRAY') {
        %opts = @_;
    } else {
        $command = shift;
        %opts = @_;
    }
    my $max_unattended = delete $opts{max_unattended};
    my @entries;
    if (ref($schedule) eq 'ARRAY') {
        for my $e (@$schedule) {
            if (ref($e) ne 'HASH' || !defined($e->{schedule}) || $e->{schedule} eq ''
                || !defined($e->{command}) || $e->{command} eq '') {
                set_error("Schedule and command are required");
                return undef;
            }
            push @entries, { schedule => "$e->{schedule}", command => "$e->{command}" };
        }
    } else {
        if (!defined($schedule) || $schedule eq '' || !defined($command) || $command eq '') {
            set_error("Schedule and command are required");
            return undef;
        }
        @entries = ({ schedule => "$schedule", command => "$command" });
    }
    if (!@entries) {
        set_error("Schedule and command are required");
        return undef;
    }
    my $body = { entries => \@entries };
    _with_max_unattended($body, $max_unattended) or return undef;
    return api_request('PUT', "/services/$service_id/cron", $body, %opts);
}

sub service_cron_sync {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    my $max_unattended = delete $opts{max_unattended};
    my $body = { sync_crontab => JSON::PP::true };
    _with_max_unattended($body, $max_unattended) or return undef;
    return api_request('PUT', "/services/$service_id/cron", $body, %opts);
}

sub service_cron_clear {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    return api_request('DELETE', "/services/$service_id/cron", undef, %opts);
}

# ============================================================================
# Snapshot Functions (9)
# ============================================================================

sub snapshot_list {
    my (%opts) = @_;
    return api_request('GET', '/snapshots', undef, %opts);
}

sub snapshot_get {
    my ($snapshot_id, %opts) = @_;
    _seg($snapshot_id) or return undef;
    return api_request('GET', "/snapshots/$snapshot_id", undef, %opts);
}

sub snapshot_session {
    my ($session_id, %opts) = @_;
    _seg($session_id) or return undef;
    my $body = {};
    $body->{name} = $opts{name} if $opts{name};
    $body->{hot} = JSON::PP::true if $opts{hot};
    return api_request('POST', "/sessions/$session_id/snapshot", $body, %opts);
}

sub snapshot_service {
    my ($service_id, %opts) = @_;
    _seg($service_id) or return undef;
    my $body = {};
    $body->{name} = $opts{name} if $opts{name};
    $body->{hot} = JSON::PP::true if $opts{hot};
    return api_request('POST', "/services/$service_id/snapshot", $body, %opts);
}

sub snapshot_restore {
    my ($snapshot_id, %opts) = @_;
    _seg($snapshot_id) or return undef;
    return api_request('POST', "/snapshots/$snapshot_id/restore", {}, %opts);
}

sub snapshot_delete {
    my ($snapshot_id, %opts) = @_;
    _seg($snapshot_id) or return undef;
    return api_request_with_sudo('DELETE', "/snapshots/$snapshot_id", undef, %opts);
}

sub snapshot_lock {
    my ($snapshot_id, %opts) = @_;
    _seg($snapshot_id) or return undef;
    return api_request('POST', "/snapshots/$snapshot_id/lock", {}, %opts);
}

sub snapshot_unlock {
    my ($snapshot_id, %opts) = @_;
    _seg($snapshot_id) or return undef;
    return api_request_with_sudo('POST', "/snapshots/$snapshot_id/unlock", {}, %opts);
}

sub snapshot_clone {
    my ($snapshot_id, %opts) = @_;
    _seg($snapshot_id) or return undef;
    # Callers keep passing clone_type => ...; our API field is "type".
    my $body = { type => $opts{clone_type} || $opts{type} || 'session' };
    $body->{name} = $opts{name} if $opts{name};
    $body->{ports} = $opts{ports} if $opts{ports};
    $body->{shell} = $opts{shell} if $opts{shell};
    return api_request('POST', "/snapshots/$snapshot_id/clone", $body, %opts);
}

# ============================================================================
# Image Functions (13)
# ============================================================================

sub image_list {
    my (%opts) = @_;
    # GET /images, or GET /images/{filter} (e.g. owned, shared, public)
    my $endpoint = '/images';
    $endpoint .= '/' . _uri_escape($opts{filter}) if defined $opts{filter} && $opts{filter} ne '';
    return api_request('GET', $endpoint, undef, %opts);
}

sub image_get {
    my ($image_id, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request('GET', "/images/$image_id", undef, %opts);
}

sub image_publish {
    my (%opts) = @_;
    my $body = {
        source_type => $opts{source_type},
        source_id => $opts{source_id}
    };
    $body->{name} = $opts{name} if $opts{name};
    $body->{description} = $opts{description} if $opts{description};
    return api_request('POST', '/images', $body, %opts);
}

sub image_delete {
    my ($image_id, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request_with_sudo('DELETE', "/images/$image_id", undef, %opts);
}

sub image_lock {
    my ($image_id, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request('POST', "/images/$image_id/lock", {}, %opts);
}

sub image_unlock {
    my ($image_id, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request_with_sudo('POST', "/images/$image_id/unlock", {}, %opts);
}

sub image_set_visibility {
    my ($image_id, $visibility, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request('POST', "/images/$image_id/visibility", { visibility => $visibility }, %opts);
}

sub image_grant_access {
    my ($image_id, $trusted_api_key, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request('POST', "/images/$image_id/grant", { api_key => $trusted_api_key }, %opts);
}

sub image_revoke_access {
    my ($image_id, $trusted_api_key, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request('POST', "/images/$image_id/revoke", { api_key => $trusted_api_key }, %opts);
}

sub image_list_trusted {
    my ($image_id, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request('GET', "/images/$image_id/trusted", undef, %opts);
}

sub image_transfer {
    my ($image_id, $to_api_key, %opts) = @_;
    _seg($image_id) or return undef;
    return api_request('POST', "/images/$image_id/transfer", { to_api_key => $to_api_key }, %opts);
}

sub image_spawn {
    my ($image_id, %opts) = @_;
    _seg($image_id) or return undef;
    my $body = {};
    $body->{name} = $opts{name} if $opts{name};
    $body->{ports} = $opts{ports} if $opts{ports};
    $body->{bootstrap} = $opts{bootstrap} if $opts{bootstrap};
    $body->{network_mode} = $opts{network_mode} if $opts{network_mode};
    return api_request('POST', "/images/$image_id/spawn", $body, %opts);
}

sub image_clone {
    my ($image_id, %opts) = @_;
    _seg($image_id) or return undef;
    my $body = {};
    $body->{name} = $opts{name} if $opts{name};
    $body->{description} = $opts{description} if $opts{description};
    return api_request('POST', "/images/$image_id/clone", $body, %opts);
}

# ============================================================================
# PaaS Logs Functions (2)
# ============================================================================

# Platform logs live on the portal: GET $PORTAL_BASE/logs/{source}[/stream]
# (partner keys with log access). HMAC covers the path only, "ts:GET:/logs/api:".

sub _uri_escape {
    my ($v) = @_;
    my $b = $v; utf8::encode($b) if utf8::is_utf8($b);
    $b =~ s/([^A-Za-z0-9\-._~])/sprintf('%%%02X', ord($1))/ge;
    return $b;
}

sub _logs_query {
    my (@kv) = @_;
    my @q;
    while (@kv) {
        my ($k, $v) = splice(@kv, 0, 2);
        push @q, "$k=" . _uri_escape($v) if defined $v && $v ne '';
    }
    return @q ? '?' . join('&', @q) : '';
}

# Signed portal GET request object for PATH (+ query string).
sub _portal_request {
    my ($path, $query, %opts) = @_;
    my ($pk, $sk) = get_credentials(%opts);
    return undef unless $pk;
    my $timestamp = int(time);
    my $req = HTTP::Request->new('GET', "$PORTAL_BASE$path$query");
    $req->header('Authorization' => 'Bearer ' . _strip_ctl($pk));
    if ($sk) {
        $req->header('X-Timestamp' => $timestamp);
        $req->header('X-Signature' => hmac_sign($sk, "$timestamp:GET:$path:"));
    }
    return $req;
}

# Raw portal fetch: returns the HTTP::Response (undef without credentials).
sub logs_fetch_response {
    my (%opts) = @_;
    my $path = '/logs/' . ($opts{source} || 'all');
    my $query = _logs_query(lines => $opts{lines} || 100, since => $opts{since} || '5m',
                            grep => $opts{grep}, level => $opts{level});
    my $req = _portal_request($path, $query, %opts) or do { set_error("No credentials available"); return undef };
    return LWP::UserAgent->new(timeout => 120, max_redirect => 0)->request($req);
}

# Library: fetch logs; returns the decoded JSON (undef + last_error on failure).
sub logs_fetch {
    my (%opts) = @_;
    my $res = logs_fetch_response(%opts) or return undef;
    unless ($res->is_success) {
        set_error(describe_http_error($res));
        _cli_http_exit($res);
        return undef;
    }
    return eval { decode_json($res->content) };
}

# Library + CLI: stream SSE events from /logs/{source}/stream, reconnecting on
# drops (2 s backoff doubling to 30 s, since=<gap>s). callback gets
# (source, line); default prints them. Returns 0 on stop, 1 on fatal error.
sub logs_stream {
    my (%opts) = @_;
    my $source = $opts{source} || 'all';
    my $callback = $opts{callback} || sub { print_log_row($_[0], $_[1]) };
    my $path = "/logs/$source/stream";
    my $stop = 0;
    local $SIG{INT} = sub { $stop = 1; die "interrupted\n" };
    print STDERR "Streaming $source logs... (Ctrl+C to stop)\n" unless $opts{quiet};
    my ($delay, $reconnect, $last) = (2, 0, 0);
    while (!$stop) {
        my @since;
        if ($reconnect && $last > 0) {
            my $gap = int(time) - $last + 5; $gap = 10 if $gap < 10;
            @since = (since => "${gap}s");
        }
        my $req = _portal_request($path, _logs_query(grep => $opts{grep}, level => $opts{level}, @since), %opts)
            or do { set_error("No credentials available"); return 1 };
        $req->header('Accept' => 'text/event-stream');
        my $buf = '';
        my $ua = LWP::UserAgent->new(timeout => 120, max_redirect => 0);
        my $started = time;
        my $res = eval { $ua->request($req, sub {
            my ($chunk, $r) = @_;
            die "interrupted\n" if $stop;
            return unless $r->code == 200;
            $buf .= $chunk;
            $buf =~ s/\r\n/\n/g;
            while ($buf =~ s/^(.*?)\n\n//s) {
                for my $line (split /\n/, $1) {
                    next unless $line =~ /^data: (.*)$/;
                    my $payload = $1;
                    next if $payload eq ':keepalive';
                    $last = int(time);
                    my $ev = eval { decode_json($payload) };
                    if (ref $ev eq 'HASH') {
                        $callback->($ev->{source}, $ev->{line}) if defined $ev->{line};
                    } else {
                        $callback->(undef, $payload);
                    }
                }
            }
        }) };
        last if $stop;
        $delay = 2 if time - $started > 30;
        my $code = $res ? $res->code : 0;
        if ($code == 401 || $code == 403) {
            print STDERR "Error: HTTP $code (auth failed)\n";
            return 1;
        }
        my $internal = $res && ($res->header('Client-Warning') // '') eq 'Internal response';
        if ($internal && $res->message =~ /Can't connect|Name or service not known/i) {
            print STDERR "Error: Stream error: " . $res->message . "\n";
            return 1;
        }
        if ($code == 200 || $code >= 500) {
            sleep($delay);
            $delay *= 2; $delay = 30 if $delay > 30;
            $reconnect = 1;
            next;
        }
        last;
    }
    write_log_cursor($opts{cursor_file});
    print STDERR "\nStream stopped.\n" unless $opts{quiet};
    return 0;
}

sub print_log_row {
    my ($src, $line) = @_;
    $line //= '';
    if (defined $src && $src ne '') { printf "\033[36m%-12s\033[0m %s\n", $src, $line }
    else { print "$line\n" }
    STDOUT->flush;
}

# Cursor path: a non-empty custom $cursor_file (--cursor-file) is used as-is,
# relative to CWD, and never consults HOME; undef/"" falls back to our default.
sub log_cursor_path {
    my ($cursor_file) = @_;
    return $cursor_file if defined $cursor_file && length $cursor_file;
    my $dir = unsandbox_home_dir();
    return defined $dir ? "$dir/paas_log_cursor" : undef;
}

sub read_log_cursor {
    my ($cursor_file) = @_;
    my $path = log_cursor_path($cursor_file);
    return undef unless defined $path;
    # lstat + O_RDONLY|O_NOFOLLOW + dev/ino recheck: never follow a symlink
    # planted at our cursor path
    my $ts = read_private_nofollow($path);
    return undef unless defined $ts && $ts =~ /^(\d+)/ && $1 > 0;
    my $ago = int(time) - $1; $ago = 5 if $ago < 5;
    return "${ago}s";
}

# Only our default ~/.unsandbox is created & tightened to 0700; a custom
# $cursor_file never creates or chmods its parent directory.
sub write_log_cursor {
    my ($cursor_file) = @_;
    unless (defined $cursor_file && length $cursor_file) {
        my $dir = unsandbox_home_dir();
        return unless defined $dir;
        mkdir $dir, 0700 unless -d $dir;
        chmod 0700, $dir unless -l $dir;
    }
    my $path = log_cursor_path($cursor_file);
    return unless defined $path;
    eval { write_private_atomic($path, int(time) . "\n") };
}

# Unpredictable hex suffix for private temp files (/dev/urandom, rand fallback)
sub _random_hex {
    my $bytes = '';
    if (open(my $r, '<:raw', '/dev/urandom')) {
        read($r, $bytes, 16);
        close $r;
    }
    $bytes = join('', map { chr(int(rand(256))) } 1 .. 16) unless length($bytes) == 16;
    return unpack('H*', $bytes);
}

# O_NOFOLLOW where our platform provides it (0 elsewhere)
sub _o_nofollow {
    my $flag = eval { Fcntl::O_NOFOLLOW() };
    return defined $flag ? $flag : 0;
}

# Read a private file without following symlinks. Returns undef when our path
# is missing, a symlink, not a regular file, swapped between lstat and open,
# or (when $max_age is given) older than $max_age seconds.
sub read_private_nofollow {
    my ($path, $max_age) = @_;
    my @lst = lstat($path);
    return undef unless @lst;
    return undef if -l _ || !-f _;
    return undef if defined $max_age && (time - $lst[9]) >= $max_age;
    my $fh;
    sysopen($fh, $path, Fcntl::O_RDONLY() | _o_nofollow()) or return undef;
    my @fst = stat($fh);
    unless (@fst && $fst[0] == $lst[0] && $fst[1] == $lst[1]) {
        close $fh;
        return undef;
    }
    my $content = do { local $/; <$fh> };
    close $fh;
    return $content;
}

# Strict basename check for server-supplied artifact filenames (matches C's
# is_safe_artifact_filename): rejects undef/refs, empty, '.', '..', a leading
# '-', path separators ('/', '\\'), control characters (< 0x20, 0x7F) and
# names longer than 255 bytes.
sub is_safe_artifact_filename {
    my ($name) = @_;
    return 0 if !defined $name || ref $name;
    return 0 if $name eq '' || $name eq '.' || $name eq '..';
    return 0 if substr($name, 0, 1) eq '-';
    return 0 if $name =~ m{[/\\\x00-\x1f\x7f]};
    my $octets = $name;
    utf8::encode($octets) if utf8::is_utf8($octets);
    return 0 if length($octets) > 255;
    return 1;
}

# Atomic private write: refuse symlinks (dangling ones too), create a random
# temp in our target's directory with O_WRONLY|O_CREAT|O_EXCL and mode 0600
# BEFORE any content is written, flush/close, chmod to $mode (0600 default,
# 0700 for executables), then rename over our target. Our temp is removed on
# any error. Returns 1 on success, 0 on failure.
sub write_private_atomic {
    my ($path, $content, $mode) = @_;
    $mode = 0600 unless defined $mode;
    if (-l $path) {
        set_error("Refusing to follow symlink: $path");
        return 0;
    }
    my $dir = dirname($path);
    my $base = basename($path);
    my ($fh, $tmp);
    for (1 .. 10) {
        $tmp = "$dir/.$base." . _random_hex() . ".tmp";
        my $old_umask = umask(077);
        my $ok = sysopen($fh, $tmp, Fcntl::O_WRONLY() | Fcntl::O_CREAT() | Fcntl::O_EXCL() | _o_nofollow(), 0600);
        my $err = $!;
        umask($old_umask);
        last if $ok;
        undef $fh;
        $! = $err;
        return 0 unless $!{EEXIST};
    }
    return 0 unless $fh;
    binmode $fh;
    chmod 0600, $tmp;
    my $ok = (print {$fh} $content);
    $ok = close($fh) && $ok;
    $ok = chmod($mode, $tmp) if $ok && $mode != 0600;
    $ok = rename($tmp, $path) if $ok;
    unless ($ok) {
        unlink $tmp;
        return 0;
    }
    return 1;
}

# ============================================================================
# Key Validation
# ============================================================================

sub validate_keys {
    my (%opts) = @_;
    my ($pk, $sk) = get_credentials(%opts);

    my $ua = LWP::UserAgent->new(timeout => 30, max_redirect => 0);
    my $url = "$API_BASE/keys/validate";
    my $req = HTTP::Request->new('POST', $url);

    $req->header('Authorization' => 'Bearer ' . _strip_ctl($pk));
    $req->header('Content-Type' => 'application/json');

    if ($sk) {
        my $timestamp = int(time);
        my $sig_input = "$timestamp:POST:/keys/validate:";
        my $signature = hmac_sign($sk, $sig_input);
        $req->header('X-Timestamp' => $timestamp);
        $req->header('X-Signature' => $signature);
    }

    my $res = $ua->request($req);
    my $data = eval { $res->content ? decode_json($res->content) : undef };
    return wantarray ? ($data, $res->code, $pk, $res) : $data;
}

# The accounts.csv our credentials came from, or undef (arguments / env vars).
# Mirrors get_credentials' tiers.
sub credentials_csv_path {
    my (%opts) = @_;
    return undef if $opts{public_key} && $opts{secret_key};
    my $ai = exists $opts{account_index} ? $opts{account_index} : $Un::ACCOUNT_INDEX;
    unless (defined $ai && $ai >= 0) {
        return undef if ($ENV{UNSANDBOX_PUBLIC_KEY} && $ENV{UNSANDBOX_SECRET_KEY}) || $ENV{UNSANDBOX_API_KEY};
        $ai = parse_env_account_index();
    }
    my $home_dir = unsandbox_home_dir();
    for my $path ((defined $home_dir ? ("$home_dir/accounts.csv") : ()), "./accounts.csv") {
        return $path if $ai >= 0 && @{load_accounts_csv($path)} > $ai;
    }
    return undef;
}

# Replace the secret (2nd field) on the line whose 1st field equals $pk. Every
# other line, field, comment and the order stay as they are. Refuses symlinks;
# random O_EXCL 0600 temp + rename (write_private_atomic).
sub rewrite_accounts_csv {
    my ($path, $pk, $new_secret) = @_;
    open my $in, '<', $path or return 0;
    my @lines = <$in>;
    close $in;
    my $changed = 0;
    for my $line (@lines) {
        next if $line =~ /^\s*(#|$)/;
        my $eol = $line =~ s/(\r?\n)$// ? $1 : '';
        my @fields = split /,/, $line, -1;
        if (@fields >= 2 && ($fields[0] =~ s/^\s+|\s+$//gr) eq $pk) {
            $fields[1] = $new_secret;
            $line = join(',', @fields) . $eol;
            $changed = 1;
            last;
        }
        $line .= $eol;
    }
    return 0 unless $changed;
    return 0 if -l $path;
    return write_private_atomic($path, join('', @lines));
}

# POST /keys/self/rotate-secret, body {}, signed; optional sudo OTP headers.
# Returns (status_code, decoded_json_hashref, HTTP::Response).
sub rotate_secret_request {
    my ($otp, $challenge, %opts) = @_;
    my ($pk, $sk) = get_credentials(%opts);
    my $endpoint = '/keys/self/rotate-secret';
    my $body = '{}';
    my $timestamp = int(time);
    my $ua = LWP::UserAgent->new(timeout => 120, max_redirect => 0);
    my $req = HTTP::Request->new('POST', "$API_BASE$endpoint");
    $req->header('Authorization' => 'Bearer ' . _strip_ctl($pk));
    $req->header('Content-Type' => 'application/json');
    $req->header('X-Timestamp' => $timestamp);
    $req->header('X-Signature' => hmac_sign($sk // '', "$timestamp:POST:$endpoint:$body"));
    if (defined $otp) {
        $req->header('X-Sudo-OTP' => _strip_ctl($otp));
        $req->header('X-Sudo-Challenge' => _strip_ctl($challenge));
    }
    $req->content($body);
    my $res = $ua->request($req);
    my $data = eval { decode_json($res->content) };
    return ($res->code, ref($data) eq 'HASH' ? $data : {}, $res);
}

sub health_check {
    my (%opts) = @_;
    my $ua = LWP::UserAgent->new(timeout => 10, max_redirect => 0);
    my $res = $ua->get("$API_BASE/health");
    return $res->is_success ? 1 : 0;
}

# ============================================================================
# CLI Implementation
# ============================================================================

package main;

sub build_input_files {
    my @files = @_;
    my @input_files;
    foreach my $entry (@files) {
        my ($filepath, $preserve_path) = ref($entry) eq 'HASH'
            ? ($entry->{path}, $entry->{preserve_path})
            : ($entry, 0);
        unless (-e $filepath) {
            print STDERR "${RED}Error: Input file not found: $filepath${RESET}\n";
            exit 1;
        }
        open my $f, '<:raw', $filepath or die "Cannot read file: $!";
        my $content = do { local $/; <$f> };
        close $f;
        push @input_files, {
            filename => ($preserve_path ? $filepath : basename($filepath)),
            content => encode_base64($content, '')
        };
    }
    return \@input_files;
}

sub parse_ports_csv {
    my ($str) = @_;
    my @ports;
    for my $raw (split(/,/, $str // '', -1)) {
        (my $trimmed = $raw) =~ s/^\s+|\s+$//g;
        if ($trimmed !~ /\A[0-9]+\z/ || $trimmed < 1 || $trimmed > 65535) {
            print STDERR "${RED}Error: Invalid port '$trimmed' (must be integer 1-65535)${RESET}\n";
            exit 1;
        }
        push @ports, int($trimmed);
    }
    if (@ports == 0) {
        print STDERR "${RED}Error: Invalid port '' (must be integer 1-65535)${RESET}\n";
        exit 1;
    }
    return \@ports;
}

sub build_env_content {
    my ($envs, $env_file) = @_;
    my @parts;

    if ($env_file && -e $env_file) {
        open my $fh, '<', $env_file or die "Cannot read file: $!";
        my $content = do { local $/; <$fh> };
        close $fh;
        push @parts, $content;
    }

    foreach my $e (@$envs) {
        push @parts, $e if $e =~ /=/;
    }

    return join("\n", @parts);
}

sub cmd_execute {
    my ($options) = @_;
    my $source = $options->{source_file};
    my $inline_code = $options->{inline_code};
    my $language = $options->{language};

    my $code;
    if ($inline_code) {
        $code = $inline_code;
    } else {
        unless (-e $source) {
            print STDERR "${RED}Error: File not found: $source${RESET}\n";
            exit 1;
        }
        open my $fh, '<', $source or die "Cannot read file: $!";
        $code = do { local $/; <$fh> };
        close $fh;
        $language ||= Un::detect_language($source);
    }

    unless ($language) {
        print STDERR "${RED}Error: Could not detect language${RESET}\n";
        exit 1;
    }

    my %opts = (network_mode => $options->{network} || 'zerotrust');
    $opts{vcpu} = $options->{vcpu} if $options->{vcpu};
    $opts{os} = $options->{os} if $options->{os};

    if ($options->{env} && @{$options->{env}}) {
        my %env_vars;
        foreach my $e (@{$options->{env}}) {
            if ($e =~ /^([^=]+)=(.*)$/) {
                $env_vars{$1} = $2;
            }
        }
        $opts{env} = \%env_vars if %env_vars;
    }

    if ($options->{files} && @{$options->{files}}) {
        $opts{input_files} = build_input_files(@{$options->{files}});
    }

    # -o DIR implies -a
    $options->{artifacts} = 1 if defined $options->{output_dir} && length $options->{output_dir};
    $opts{return_artifact} = 1 if $options->{artifacts};

    my $result = Un::execute($language, $code, %opts);

    unless ($result) {
        print STDERR "${RED}Error: " . Un::last_error() . "${RESET}\n";
        exit 1;
    }

    print $result->{stdout} if $result->{stdout};
    print STDERR $result->{stderr} if $result->{stderr};

    if ($options->{artifacts} && $result->{artifacts}) {
        my $out_dir = $options->{output_dir} || '.';
        make_path($out_dir) unless -d $out_dir;
        foreach my $artifact (@{$result->{artifacts}}) {
            my $filename = $artifact->{filename};
            unless (Un::is_safe_artifact_filename($filename)) {
                my $shown = defined $filename && !ref $filename ? $filename : '(null)';
                print STDERR "${RED}Error: refusing unsafe artifact filename '$shown'${RESET}\n";
                exit 1;
            }
            my $content = decode_base64($artifact->{content_base64});
            # $filename is a validated basename, so our path stays inside $out_dir
            my $filepath = "$out_dir/$filename";
            # Refuse symlinks; O_EXCL|O_NOFOLLOW temp + rename, owner-only rwx (0700)
            unless (Un::write_private_atomic($filepath, $content, 0700)) {
                print STDERR "${RED}Error: could not write artifact $filepath: " . (Un::last_error() || $!) . "${RESET}\n";
                exit 1;
            }
            print STDERR "${GREEN}Saved: $filepath${RESET}\n";
        }
    }

    my $rc = $result->{exit_code} // 0;
    $rc = 1 unless $rc =~ /^-?\d+$/;
    $rc = 1 if $rc == 0 && ($result->{status} // '') =~ /^(failed|timeout|cancelled)$/;
    exit($rc > 0 && $rc < 256 ? $rc : 1) if $rc != 0;
    exit 0;
}

sub cmd_session {
    my ($options) = @_;

    if ($options->{list}) {
        my $result = Un::session_list();
        my $sessions = $result->{sessions} || [];
        if (@$sessions == 0) {
            print "No active sessions\n";
        } else {
            printf "%-40s %-10s %-10s %s\n", 'ID', 'Shell', 'Status', 'Created';
            foreach my $s (@$sessions) {
                printf "%-40s %-10s %-10s %s\n",
                    $s->{id} // 'N/A', $s->{shell} // 'N/A',
                    $s->{status} // 'N/A', $s->{created_at} // 'N/A';
            }
        }
        return;
    }

    if ($options->{kill}) {
        Un::session_destroy($options->{kill});
        print "${GREEN}Session terminated: $options->{kill}${RESET}\n";
        return;
    }

    if ($options->{info}) {
        my $result = Un::session_get($options->{info});
        print encode_json($result) . "\n";
        return;
    }

    if ($options->{freeze}) {
        Un::session_freeze($options->{freeze});
        print "${GREEN}Session frozen: $options->{freeze}${RESET}\n";
        return;
    }

    if ($options->{unfreeze}) {
        Un::session_unfreeze($options->{unfreeze});
        print "${GREEN}Session unfreezing: $options->{unfreeze}${RESET}\n";
        return;
    }

    if ($options->{boost}) {
        my $vcpu = $options->{vcpu} || 2;
        Un::session_boost($options->{boost}, $vcpu);
        print "${GREEN}Session boosted: $options->{boost}${RESET}\n";
        return;
    }

    if ($options->{unboost}) {
        Un::session_unboost($options->{unboost});
        print "${GREEN}Session unboosted: $options->{unboost}${RESET}\n";
        return;
    }

    if ($options->{execute}) {
        unless (defined $options->{command_str} && $options->{command_str} ne '') {
            print STDERR "${RED}Error: --command is required with --execute${RESET}\n";
            exit 1;
        }
        my $result = Un::session_execute($options->{execute}, $options->{command_str});
        unless ($result) {
            print STDERR "${RED}Error: " . Un::last_error() . "${RESET}\n";
            exit 1;
        }
        print $result->{stdout} if $result->{stdout};
        print STDERR $result->{stderr} if $result->{stderr};
        my $rc = $result->{exit_code} // 0;
        $rc = 1 unless $rc =~ /^-?\d+$/;
        $rc = 1 if $rc == 0 && ($result->{status} // '') =~ /^(failed|timeout|cancelled)$/;
        exit($rc > 0 && $rc < 256 ? $rc : 1) if $rc != 0;
        return;
    }

    if ($options->{snapshot}) {
        my $result = Un::snapshot_session($options->{snapshot},
            name => $options->{snapshot_name}, hot => $options->{hot});
        print "${GREEN}Snapshot created${RESET}\n";
        print encode_json($result) . "\n";
        return;
    }

    # Create new session
    my %opts = (shell => $options->{shell} || 'bash');
    $opts{network} = $options->{network} if $options->{network};
    $opts{vcpu} = $options->{vcpu} if $options->{vcpu};
    $opts{multiplexer} = 'tmux' if $options->{tmux};
    $opts{multiplexer} = 'screen' if $options->{screen};
    $opts{os} = $options->{os} if $options->{os};

    if ($options->{files} && @{$options->{files}}) {
        $opts{input_files} = build_input_files(@{$options->{files}});
    }

    print "${YELLOW}Creating session...${RESET}\n";
    my $result = Un::session_create(%opts);
    print "${GREEN}Session created: " . ($result->{session_id} // $result->{id} // 'N/A') . "${RESET}\n";
    print "${YELLOW}(Interactive sessions require WebSocket - use un2 for full support)${RESET}\n";
}

sub _print_cron_state {
    my ($result, $service_id) = @_;
    my $c = (ref($result) eq 'HASH' && ref($result->{cron}) eq 'HASH')
        ? $result->{cron}
        : (ref($result) eq 'HASH' ? $result : {});
    print "Cron for $service_id\n";
    if (exists $c->{paused}) {
        my $paused = $c->{paused} ? 1 : 0;
        my $why = $c->{pause_reason} // $c->{paused_reason} // '';
        if ($paused && $why ne '') {
            print "  Paused: yes ($why)\n";
        } else {
            print "  Paused: " . ($paused ? 'yes' : 'no') . "\n";
        }
    }
    if (exists $c->{unattended_runs} || exists $c->{max_unattended}) {
        my $runs = defined $c->{unattended_runs} ? $c->{unattended_runs} : 0;
        my $max = defined $c->{max_unattended} ? $c->{max_unattended} : 'N/A';
        print "  Unattended runs: $runs/$max\n";
    }
    my $next = $c->{next_run_at} // $c->{next_run} // 'N/A';
    print "  Next run: " . ($next ne '' ? $next : 'N/A') . "\n";
    my $entries = $c->{entries};
    if (ref($entries) eq 'ARRAY' && @$entries > 0) {
        print "  Entries:\n";
        for my $e (@$entries) {
            next unless ref($e) eq 'HASH';
            my $sched = $e->{schedule} // '?';
            my $cmd = $e->{command} // '';
            my $enext = $e->{next_run_at};
            my $suffix = (defined $enext && $enext ne '') ? "   (next $enext)" : '';
            printf "    %-16s %s%s\n", $sched, $cmd, $suffix;
        }
    } else {
        print "  Entries: none\n";
    }
}

sub cmd_service {
    my ($options) = @_;

    my $fork_cron_count = (defined($options->{fork}) ? 1 : 0)
        + (defined($options->{cron}) ? 1 : 0)
        + (defined($options->{cron_set}) ? 1 : 0)
        + (defined($options->{cron_sync}) ? 1 : 0)
        + (defined($options->{cron_clear}) ? 1 : 0);
    if ($fork_cron_count > 1) {
        print STDERR "${RED}Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear${RESET}\n";
        exit 2;
    }
    if (defined($options->{max_unattended}) && !defined($options->{cron_set}) && !defined($options->{cron_sync})) {
        print STDERR "${RED}Error: --max-unattended applies to --cron-set or --cron-sync${RESET}\n";
        exit 2;
    }
    if ($options->{no_start} && !defined($options->{fork})) {
        print STDERR "${RED}Error: --no-start applies to --fork${RESET}\n";
        exit 2;
    }

    if ($options->{list}) {
        my $result = Un::service_list();
        my $services = $result->{services} || [];
        if (@$services == 0) {
            print "No services\n";
        } else {
            printf "%-20s %-15s %-10s %-15s %s\n", 'ID', 'Name', 'Status', 'Ports', 'Domains';
            foreach my $s (@$services) {
                my $ports = join(',', @{$s->{ports} || []});
                my $domains = join(',', @{$s->{domains} || []});
                printf "%-20s %-15s %-10s %-15s %s\n",
                    $s->{id} // 'N/A', $s->{name} // 'N/A',
                    $s->{status} // 'N/A', $ports, $domains;
            }
        }
        return;
    }

    if ($options->{info}) {
        my $result = Un::service_get($options->{info});
        print encode_json($result) . "\n";
        return;
    }

    if (defined $options->{logs}) {
        my $result = Un::service_logs($options->{logs}, lines => $options->{lines});
        unless (defined $result) {
            print STDERR "${RED}Error: " . Un::last_error() . "${RESET}\n";
            exit 1;
        }
        print $result->{log} // $result->{logs} // '';
        return;
    }

    if (defined $options->{tail}) {
        my $result = Un::service_logs($options->{tail}, all => 0);
        unless (defined $result) {
            print STDERR "${RED}Error: " . Un::last_error() . "${RESET}\n";
            exit 1;
        }
        print $result->{log} // $result->{logs} // '';
        return;
    }

    if ($options->{freeze}) {
        Un::service_freeze($options->{freeze});
        print "${GREEN}Service frozen: $options->{freeze}${RESET}\n";
        return;
    }

    if ($options->{unfreeze}) {
        Un::service_unfreeze($options->{unfreeze});
        print "${GREEN}Service unfreezing: $options->{unfreeze}${RESET}\n";
        return;
    }

    if ($options->{lock}) {
        Un::service_lock($options->{lock});
        print "${GREEN}Service locked: $options->{lock}${RESET}\n";
        return;
    }

    if ($options->{unlock}) {
        Un::service_unlock($options->{unlock});
        print "${GREEN}Service unlocked: $options->{unlock}${RESET}\n";
        return;
    }

    if ($options->{add_domain}) {
        unless (defined $options->{domains}) {
            print STDERR "${RED}Error: --domains required with --add-domain${RESET}\n";
            exit 1;
        }
        my @domains = grep { $_ ne '' } map { s/^\s+|\s+$//gr } split(/,/, $options->{domains});
        unless (@domains) {
            print STDERR "${RED}Error: --domains must specify at least one domain with --add-domain${RESET}\n";
            exit 1;
        }
        my $result = Un::service_update_domains($options->{add_domain}, \@domains, 'add');
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'add-domain failed') . "${RESET}\n";
            exit 1;
        }
        print "${GREEN}Domains added to $options->{add_domain}${RESET}\n";
        print "Domains: " . join(', ', @{$result->{custom_domains} || []}) . "\n";
        return;
    }

    if ($options->{remove_domain}) {
        unless (defined $options->{domains}) {
            print STDERR "${RED}Error: --domains required with --remove-domain${RESET}\n";
            exit 1;
        }
        my @domains = grep { $_ ne '' } map { s/^\s+|\s+$//gr } split(/,/, $options->{domains});
        unless (@domains) {
            print STDERR "${RED}Error: --domains must specify at least one domain with --remove-domain${RESET}\n";
            exit 1;
        }
        my $result = Un::service_update_domains($options->{remove_domain}, \@domains, 'remove');
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'remove-domain failed') . "${RESET}\n";
            exit 1;
        }
        print "${GREEN}Domains removed from $options->{remove_domain}${RESET}\n";
        print "Domains: " . join(', ', @{$result->{custom_domains} || []}) . "\n";
        return;
    }

    if ($options->{set_domains}) {
        unless (defined $options->{domains}) {
            print STDERR "${RED}Error: --domains required with --set-domains${RESET}\n";
            exit 1;
        }
        my @domains = grep { $_ ne '' } map { s/^\s+|\s+$//gr } split(/,/, $options->{domains});
        my $result = Un::service_update_domains($options->{set_domains}, \@domains, 'custom_domains');
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'set-domains failed') . "${RESET}\n";
            exit 1;
        }
        print "${GREEN}Domains set for $options->{set_domains}${RESET}\n";
        print "Domains: " . join(', ', @{$result->{custom_domains} || []}) . "\n";
        return;
    }

    if ($options->{destroy}) {
        Un::service_destroy($options->{destroy});
        print "${GREEN}Service destroyed: $options->{destroy}${RESET}\n";
        return;
    }

    if ($options->{resize}) {
        unless ($options->{vcpu}) {
            print STDERR "${RED}Error: --vcpu is required with --resize${RESET}\n";
            exit 1;
        }
        Un::service_resize($options->{resize}, $options->{vcpu});
        my $ram = $options->{vcpu} * 2;
        print "${GREEN}Service resized to $options->{vcpu} vCPU, $ram GB RAM${RESET}\n";
        return;
    }

    if ($options->{redeploy}) {
        my %opts;
        $opts{bootstrap} = $options->{bootstrap} if $options->{bootstrap};
        if ($options->{bootstrap_file}) {
            if (! -e $options->{bootstrap_file}) {
                print STDERR "${RED}Error: Bootstrap file not found${RESET}\n";
                exit 1;
            }
            open my $fh, '<', $options->{bootstrap_file} or do {
                print STDERR "${RED}Error: Cannot read bootstrap file: $!${RESET}\n";
                exit 1;
            };
            $opts{bootstrap_content} = do { local $/; <$fh> };
            close $fh;
        }
        if ($options->{files} && @{$options->{files}}) {
            $opts{input_files} = build_input_files(@{$options->{files}});
        }
        Un::service_redeploy($options->{redeploy}, %opts);
        print "${GREEN}Service redeployed: $options->{redeploy}${RESET}\n";
        return;
    }

    if ($options->{execute}) {
        unless (defined $options->{command_str} && $options->{command_str} ne '') {
            print STDERR "${RED}Error: --command is required with --execute${RESET}\n";
            exit 1;
        }
        my $result = Un::service_execute($options->{execute}, $options->{command_str});
        unless ($result) {
            print STDERR "${RED}Error: " . Un::last_error() . "${RESET}\n";
            exit 1;
        }
        print $result->{stdout} if $result->{stdout};
        print STDERR $result->{stderr} if $result->{stderr};
        my $rc = $result->{exit_code} // 0;
        $rc = 1 unless $rc =~ /^-?\d+$/;
        $rc = 1 if $rc == 0 && ($result->{status} // '') =~ /^(failed|timeout|cancelled)$/;
        exit($rc > 0 && $rc < 256 ? $rc : 1) if $rc != 0;
        return;
    }

    if ($options->{dump_bootstrap}) {
        my $svc_id = $options->{dump_bootstrap};
        unless (Un::_seg($svc_id)) {
            print STDERR "${RED}Error: " . Un::last_error() . "${RESET}\n";
            exit 1;
        }
        print STDERR "Fetching bootstrap script from $svc_id...\n";
        my $exec_result = Un::service_execute($svc_id, 'cat /tmp/bootstrap.sh');
        unless ($exec_result && ref($exec_result) eq 'HASH') {
            print STDERR "${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}\n";
            exit 1;
        }
        if (ref($exec_result->{result}) eq 'HASH') {
            my $nested = $exec_result->{result};
            $exec_result->{stdout} = $nested->{stdout} unless defined $exec_result->{stdout};
            $exec_result->{stderr} = $nested->{stderr} unless defined $exec_result->{stderr};
            $exec_result->{exit_code} = $nested->{exit_code} unless defined $exec_result->{exit_code};
        }
        my $status = $exec_result->{status} // '';
        my $rc = $exec_result->{exit_code} // 0;
        $rc = 1 unless $rc =~ /^-?\d+$/;
        my $bootstrap = $exec_result->{stdout};
        if ($status =~ /^(failed|timeout|cancelled)$/ || $rc != 0
            || !defined($bootstrap) || ref($bootstrap) || $bootstrap eq '') {
            print STDERR "${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}\n";
            exit 1;
        }
        my $dump_file = $options->{dump_file} // $options->{dump_bootstrap_file};
        if (defined $dump_file && $dump_file ne '') {
            Un::set_error('');
            unless (Un::write_private_atomic($dump_file, $bootstrap, 0700)) {
                my $err = Un::last_error() || "$!" || 'write failed';
                print STDERR "${RED}Error: Could not write to $dump_file: $err${RESET}\n";
                exit 1;
            }
            print "Bootstrap saved to $dump_file\n";
            return;
        }
        print $bootstrap;
        return;
    }

    if ($options->{set_unfreeze_on_demand}) {
        my $enabled = $options->{set_unfreeze_on_demand_value};
        my $result = Un::service_set_unfreeze_on_demand($options->{set_unfreeze_on_demand}, $enabled);
        unless (defined $result) {
            my $err = Un::last_error() || 'set-unfreeze-on-demand failed';
            print STDERR "${RED}Error: $err${RESET}\n";
            exit 1;
        }
        my $status = $enabled ? 'enabled' : 'disabled';
        print "${GREEN}Unfreeze-on-demand $status${RESET}\n";
        return;
    }

    if ($options->{set_show_freeze_page}) {
        my $enabled = $options->{set_show_freeze_page_value};
        my $result = Un::service_set_show_freeze_page($options->{set_show_freeze_page}, $enabled);
        unless (defined $result) {
            my $err = Un::last_error() || 'set-show-freeze-page failed';
            print STDERR "${RED}Error: $err${RESET}\n";
            exit 1;
        }
        my $status = $enabled ? 'enabled' : 'disabled';
        print "${GREEN}Show-freeze-page $status${RESET}\n";
        return;
    }

    if ($options->{snapshot}) {
        my $result = Un::snapshot_service($options->{snapshot},
            name => $options->{snapshot_name}, hot => $options->{hot});
        print "${GREEN}Snapshot created${RESET}\n";
        print encode_json($result) . "\n";
        return;
    }

    if (defined $options->{fork}) {
        my %fopts;
        $fopts{name} = $options->{name} if defined $options->{name} && $options->{name} ne '';
        if (defined $options->{ports}) {
            my $parsed_ports = Un::_fork_ports($options->{ports});
            unless (defined $parsed_ports) {
                print STDERR "${RED}Error: " . (Un::last_error() || 'Invalid ports list') . "${RESET}\n";
                exit 2;
            }
            $fopts{ports} = $parsed_ports;
        }
        $fopts{vcpu} = $options->{vcpu} if defined $options->{vcpu};
        $fopts{network} = $options->{network} if defined $options->{network};
        $fopts{start} = 0 if $options->{no_start};
        my $result = Un::service_fork($options->{fork}, %fopts);
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'service fork failed') . "${RESET}\n";
            exit 1;
        }
        if ($options->{json}) {
            print encode_json($result) . "\n";
            return;
        }
        my $svc = (ref($result) eq 'HASH' && ref($result->{service}) eq 'HASH')
            ? $result->{service}
            : (ref($result) eq 'HASH' ? $result : {});
        print "${GREEN}Service forked${RESET}\n";
        my $sid = $svc->{id} // $svc->{service_id};
        print "Service ID: $sid\n" if defined $sid && $sid ne '';
        print "Name: $svc->{name}\n" if defined $svc->{name} && $svc->{name} ne '';
        my $from = $svc->{forked_from} // (ref($result) eq 'HASH' ? $result->{forked_from} : undef) // $options->{fork};
        print "Forked from: $from\n";
        my $state = $svc->{state} // $svc->{status};
        print "State: $state\n" if defined $state && $state ne '';
        print "URL: $svc->{url}\n" if defined $svc->{url} && $svc->{url} ne '';
        my $fork_ms = defined $svc->{fork_ms} ? $svc->{fork_ms} : (ref($result) eq 'HASH' ? $result->{fork_ms} : undef);
        print "Fork time: $fork_ms ms\n" if defined $fork_ms;
        return;
    }

    if (defined $options->{cron}) {
        unless (Un::_seg($options->{cron})) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'Invalid service ID') . "${RESET}\n";
            exit 2;
        }
        my $result = Un::service_cron_get($options->{cron});
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'service cron get failed') . "${RESET}\n";
            exit 1;
        }
        if ($options->{json}) {
            print encode_json($result) . "\n";
        } else {
            _print_cron_state($result, $options->{cron});
        }
        return;
    }

    if (defined $options->{cron_set}) {
        unless (Un::_seg($options->{cron_set})) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'Invalid service ID') . "${RESET}\n";
            exit 2;
        }
        if (!defined($options->{cron_schedule}) || $options->{cron_schedule} eq ''
            || !defined($options->{cron_command}) || $options->{cron_command} eq '') {
            print STDERR "${RED}Error: --cron-set needs a non-empty schedule and command${RESET}\n";
            exit 2;
        }
        my %copts;
        $copts{max_unattended} = $options->{max_unattended} if defined $options->{max_unattended};
        my $result = Un::service_cron_set($options->{cron_set}, $options->{cron_schedule}, $options->{cron_command}, %copts);
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'service cron set failed') . "${RESET}\n";
            exit 1;
        }
        if ($options->{json}) {
            print encode_json($result) . "\n";
        } else {
            print "${GREEN}Cron updated${RESET}\n";
            _print_cron_state($result, $options->{cron_set});
        }
        return;
    }

    if (defined $options->{cron_sync}) {
        unless (Un::_seg($options->{cron_sync})) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'Invalid service ID') . "${RESET}\n";
            exit 2;
        }
        my %copts;
        $copts{max_unattended} = $options->{max_unattended} if defined $options->{max_unattended};
        my $result = Un::service_cron_sync($options->{cron_sync}, %copts);
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'service cron sync failed') . "${RESET}\n";
            exit 1;
        }
        if ($options->{json}) {
            print encode_json($result) . "\n";
        } else {
            print "${GREEN}Cron updated${RESET}\n";
            _print_cron_state($result, $options->{cron_sync});
        }
        return;
    }

    if (defined $options->{cron_clear}) {
        unless (Un::_seg($options->{cron_clear})) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'Invalid service ID') . "${RESET}\n";
            exit 2;
        }
        my $result = Un::service_cron_clear($options->{cron_clear});
        unless (defined $result) {
            print STDERR "${RED}Error: " . (Un::last_error() || 'service cron clear failed') . "${RESET}\n";
            exit 1;
        }
        if ($options->{json}) {
            print encode_json($result) . "\n";
        } else {
            print "${GREEN}Cron cleared for $options->{cron_clear}${RESET}\n";
        }
        return;
    }

    if ($options->{name}) {
        my %opts = (name => $options->{name});
        if (defined $options->{ports}) {
            $opts{ports} = parse_ports_csv($options->{ports});
        }
        if (defined $options->{domains}) {
            my @d = grep { $_ ne '' } map { s/^\s+|\s+$//gr } split(/,/, $options->{domains});
            $opts{domains} = \@d if @d;
        }
        $opts{service_type} = $options->{type} if $options->{type};
        $opts{bootstrap} = $options->{bootstrap} if $options->{bootstrap};

        if ($options->{bootstrap_file}) {
            if (! -e $options->{bootstrap_file}) {
                print STDERR "${RED}Error: Bootstrap file not found${RESET}\n";
                exit 1;
            }
            open my $fh, '<', $options->{bootstrap_file};
            $opts{bootstrap_content} = do { local $/; <$fh> };
            close $fh;
        }

        if ($options->{files} && @{$options->{files}}) {
            $opts{input_files} = build_input_files(@{$options->{files}});
        }

        $opts{network} = $options->{network} if $options->{network};
        $opts{vcpu} = $options->{vcpu} if $options->{vcpu};
        $opts{unfreeze_on_demand} = 1 if $options->{unfreeze_on_demand};
        $opts{os} = $options->{os} if $options->{os};

        my $result = Un::service_create(%opts);
        my $service_id = $result->{service_id} // $result->{id};
        print "${GREEN}Service created: " . ($service_id // 'N/A') . "${RESET}\n";
        print "Name: " . ($result->{name} // 'N/A') . "\n";
        print "URL: $result->{url}\n" if $result->{url};

        # Auto-set vault
        my $env_content = build_env_content($options->{env} || [], $options->{env_file});
        if ($env_content && $service_id) {
            Un::service_env_set($service_id, $env_content);
            print "${GREEN}Vault configured${RESET}\n";
        }
        return;
    }

    print STDERR "${RED}Error: Specify --name to create or use --list, --info, etc.${RESET}\n";
    exit 1;
}

sub cmd_service_env {
    my ($action, $target, $envs, $env_file) = @_;

    unless ($target) {
        print STDERR "${RED}Error: Service ID required${RESET}\n";
        exit 1;
    }

    if ($action eq 'status') {
        my $result = Un::service_env_get($target);
        print encode_json($result) . "\n";
    } elsif ($action eq 'set') {
        my $content = build_env_content($envs, $env_file);
        unless ($content) {
            print STDERR "${RED}Error: No env content provided${RESET}\n";
            exit 1;
        }
        Un::service_env_set($target, $content);
        print "${GREEN}Vault updated${RESET}\n";
    } elsif ($action eq 'export') {
        my $result = Un::service_env_export($target);
        print $result->{env} // $result->{content} // '';
    } elsif ($action eq 'delete') {
        Un::service_env_delete($target);
        print "${GREEN}Vault deleted${RESET}\n";
    } else {
        print STDERR "${RED}Error: Unknown env action '$action'${RESET}\n";
        exit 1;
    }
}

sub cmd_snapshot {
    my ($options) = @_;

    if ($options->{list}) {
        my $result = Un::snapshot_list();
        my $snapshots = $result->{snapshots} || [];
        if (@$snapshots == 0) {
            print "No snapshots\n";
        } else {
            printf "%-40s %-20s %-10s %s\n", 'ID', 'Name', 'Type', 'Created';
            foreach my $s (@$snapshots) {
                printf "%-40s %-20s %-10s %s\n",
                    $s->{id} // 'N/A', $s->{name} // 'N/A',
                    $s->{type} // 'N/A', $s->{created_at} // 'N/A';
            }
        }
        return;
    }

    if ($options->{info}) {
        my $result = Un::snapshot_get($options->{info});
        print encode_json($result) . "\n";
        return;
    }

    if ($options->{delete}) {
        Un::snapshot_delete($options->{delete});
        print "${GREEN}Snapshot deleted: $options->{delete}${RESET}\n";
        return;
    }

    if ($options->{restore}) {
        Un::snapshot_restore($options->{restore});
        print "${GREEN}Snapshot restored${RESET}\n";
        return;
    }

    if ($options->{lock}) {
        Un::snapshot_lock($options->{lock});
        print "${GREEN}Snapshot locked: $options->{lock}${RESET}\n";
        return;
    }

    if ($options->{unlock}) {
        Un::snapshot_unlock($options->{unlock});
        print "${GREEN}Snapshot unlocked: $options->{unlock}${RESET}\n";
        return;
    }

    if ($options->{clone}) {
        my $result = Un::snapshot_clone($options->{clone},
            clone_type => $options->{clone_type} // $options->{type} // 'session',
            name => $options->{clone_name} // $options->{name},
            ports => defined $options->{ports} ? parse_ports_csv($options->{ports}) : undef,
            shell => $options->{shell});
        print "${GREEN}Snapshot cloned${RESET}\n";
        print encode_json($result) . "\n";
        return;
    }

    print STDERR "${RED}Error: Use --list, --info, --delete, --restore, --lock, --unlock, or --clone${RESET}\n";
    exit 1;
}

sub cmd_image {
    my ($options) = @_;

    if ($options->{list}) {
        my $result = Un::image_list(filter => $options->{filter});
        my $images = $result->{images} || [];
        if (@$images == 0) {
            print "No images\n";
        } else {
            printf "%-40s %-20s %-10s %s\n", 'ID', 'Name', 'Visibility', 'Created';
            foreach my $i (@$images) {
                printf "%-40s %-20s %-10s %s\n",
                    $i->{id} // 'N/A', $i->{name} // 'N/A',
                    $i->{visibility} // 'N/A', $i->{created_at} // 'N/A';
            }
        }
        return;
    }

    if ($options->{info}) {
        my $result = Un::image_get($options->{info});
        print encode_json($result) . "\n";
        return;
    }

    if ($options->{delete}) {
        Un::image_delete($options->{delete});
        print "${GREEN}Image deleted: $options->{delete}${RESET}\n";
        return;
    }

    if ($options->{lock}) {
        Un::image_lock($options->{lock});
        print "${GREEN}Image locked: $options->{lock}${RESET}\n";
        return;
    }

    if ($options->{unlock}) {
        Un::image_unlock($options->{unlock});
        print "${GREEN}Image unlocked: $options->{unlock}${RESET}\n";
        return;
    }

    if ($options->{publish}) {
        unless ($options->{source_type}) {
            print STDERR "${RED}Error: --source-type required${RESET}\n";
            exit 1;
        }
        my $result = Un::image_publish(
            source_type => $options->{source_type},
            source_id => $options->{publish},
            name => $options->{pub_name} // $options->{name},
            description => $options->{description});
        print "${GREEN}Image published${RESET}\n";
        print encode_json($result) . "\n";
        return;
    }

    if ($options->{visibility_id} && $options->{visibility_mode}) {
        Un::image_set_visibility($options->{visibility_id}, $options->{visibility_mode});
        print "${GREEN}Visibility set to $options->{visibility_mode}${RESET}\n";
        return;
    }

    if ($options->{grant_access}) {
        Un::image_grant_access($options->{grant_access}, $options->{trusted_key});
        print "${GREEN}Access granted${RESET}\n";
        return;
    }

    if ($options->{revoke_access}) {
        Un::image_revoke_access($options->{revoke_access}, $options->{trusted_key});
        print "${GREEN}Access revoked${RESET}\n";
        return;
    }

    if ($options->{list_trusted}) {
        my $result = Un::image_list_trusted($options->{list_trusted});
        print encode_json($result) . "\n";
        return;
    }

    if ($options->{transfer}) {
        Un::image_transfer($options->{transfer}, $options->{to_key});
        print "${GREEN}Image transferred${RESET}\n";
        return;
    }

    if ($options->{spawn}) {
        my $result = Un::image_spawn($options->{spawn},
            name => $options->{spawn_name} // $options->{name},
            ports => defined($options->{spawn_ports} // $options->{ports}) ? parse_ports_csv($options->{spawn_ports} // $options->{ports}) : undef,
            bootstrap => $options->{bootstrap},
            network_mode => $options->{network});
        print "${GREEN}Service spawned from image${RESET}\n";
        print encode_json($result) . "\n";
        return;
    }

    if ($options->{clone}) {
        my $result = Un::image_clone($options->{clone},
            name => $options->{clone_name} // $options->{name},
            description => $options->{description});
        print "${GREEN}Image cloned${RESET}\n";
        print encode_json($result) . "\n";
        return;
    }

    print STDERR "${RED}Error: Use --list, --info, --delete, etc.${RESET}\n";
    exit 1;
}

# un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
sub cmd_key_rotate {
    my ($options) = @_;
    my ($pk, $sk) = Un::get_credentials();
    unless ($pk && $sk) {
        print STDERR "${RED}Error: no credentials found${RESET}\n";
        exit 3;
    }
    my $dir = unsandbox_home_dir();
    if (!defined $dir) {
        print STDERR "${RED}Error: HOME is not set; cannot store rotation challenge${RESET}\n";
        exit 2;
    }
    my $challenge_file = "$dir/rotate-" . substr(Digest::SHA::sha256_hex($pk), 0, 16) . ".challenge";
    my ($code, $data, $res);

    if (defined $options->{otp}) {
        open my $fh, '<', $challenge_file or do {
            print STDERR "${RED}Error: no rotation in progress; run: un key --rotate${RESET}\n";
            exit 2;
        };
        my $challenge = do { local $/; <$fh> } // '';
        close $fh;
        $challenge =~ s/^\s+|\s+$//g;
        (my $otp = $options->{otp}) =~ s/^\s+|\s+$//g;
        ($code, $data, $res) = Un::rotate_secret_request($otp, $challenge);
        # Spent on success, gone on 404/410; kept on 400/401/403/429/5xx (and
        # LWP's internal 500 on transport failure) so a retry is possible.
        unlink $challenge_file if ($code >= 200 && $code < 300) || $code == 404 || $code == 410;
    } else {
        ($code, $data, $res) = Un::rotate_secret_request();
        if ($code == 428) {
            my $challenge = $data->{challenge_id} // '';
            if (-t STDIN) {
                print STDERR "One-time code emailed to the key owner.\n";
                print STDERR "Code: ";
                my $otp = <STDIN>;
                $otp = '' unless defined $otp;
                $otp =~ s/^\s+|\s+$//g;
                if ($otp eq '') {
                    print STDERR "${RED}Error: cancelled${RESET}\n";
                    exit 1;
                }
                ($code, $data, $res) = Un::rotate_secret_request($otp, $challenge);
            } else {
                unless (-d $dir) { my $old = umask(077); make_path($dir); umask($old); }
                chmod 0700, $dir;
                # Refuses symlinks; random O_EXCL 0600 temp in our same
                # directory, then rename into place: the challenge is never
                # world-readable, even briefly.
                unless (Un::write_private_atomic($challenge_file, $challenge)) {
                    print STDERR "${RED}Error: cannot write $challenge_file${RESET}\n";
                    exit 1;
                }
                print "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n";
                return;
            }
        }
    }

    if ($code != 200) {
        if ($code == 403 && ($data->{error} // '') eq 'email_required') {
            print STDERR "${RED}Error: this key has no email; add one or use POST /keys/recover${RESET}\n";
            exit 3;
        }
        if ($code == 401) {
            print STDERR "${RED}Error: authentication failed${RESET}\n";
            exit 3;
        }
        if ($res && Un::is_payment_rate($code, $data)) {
            print STDERR "${RED}Error: " . Un::describe_http_error($res) . "${RESET}\n";
            exit 4;
        }
        print STDERR "${RED}Error: " . ($data->{message} || $data->{error} || "HTTP $code") . "${RESET}\n";
        exit 4;
    }
    my $new_secret = $data->{secret};
    unless ($new_secret) {
        print STDERR "${RED}Error: API returned no secret${RESET}\n";
        exit 4;
    }

    my $csv_path = Un::credentials_csv_path();
    if ($csv_path && Un::rewrite_accounts_csv($csv_path, $pk, $new_secret)) {
        print "Secret rotated. Updated $csv_path (public key $pk).\n";
    } else {
        print "New secret (shown once, store it now): $new_secret\n";
        print "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n";
    }
}

# Strict browser-launch check: http(s) scheme, non-empty host, no userinfo,
# and no whitespace or control characters anywhere in the URL.
sub _is_safe_browser_url {
    my ($url) = @_;
    return 0 unless defined $url;
    return 0 if $url =~ /[\x00-\x20\x7f]/;
    return 0 unless $url =~ m{^https?://([^/?#]*)}i;
    my $authority = $1;
    return 0 if $authority =~ /\@/;
    (my $host = $authority) =~ s/:[0-9]*\z//;
    return length($host) > 0 ? 1 : 0;
}

sub cmd_key {
    my ($options) = @_;
    return cmd_key_rotate($options) if $options->{rotate};

    if ($options->{buy_credit}) {
        my ($pk) = Un::get_credentials();
        my $url = "$Un::PORTAL_BASE/buy-credit?key=" . Un::_uri_escape($pk // '');
        unless (_is_safe_browser_url($url)) {
            print STDERR "Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)\n";
            exit 1;
        }
        print "Opening buy credit page in browser...\n";
        print "If browser doesn't open, visit: $url\n";
        # List-form system(): no shell ever sees $url, so quotes, ;, $(...)
        # in UNSANDBOX_PORTAL_URL or the key stay inert. Silence both
        # streams around the call instead of using shell redirection.
        STDOUT->flush;
        STDERR->flush;
        open(my $saved_out, '>&', \*STDOUT);
        open(my $saved_err, '>&', \*STDERR);
        open(STDOUT, '>', '/dev/null');
        open(STDERR, '>', '/dev/null');
        my $rc = system('xdg-open', $url);
        $rc = system('open', $url) if $rc != 0;
        open(STDOUT, '>&', $saved_out) if $saved_out;
        open(STDERR, '>&', $saved_err) if $saved_err;
        return;
    }

    # `un key` output per CLI_SPEC.md: no public key in the payload, so print
    # the one we signed with; expiry comes from valid_through (ms).
    my ($result, $code, $pk, $res) = Un::validate_keys();
    $result = {} unless ref $result eq 'HASH';
    if (!defined $code || ($res->header('Client-Warning') // '') eq 'Internal response') {
        print STDERR "${RED}Error: " . ($res ? $res->status_line : 'no response') . "${RESET}\n";
        exit 1;
    }
    my ($state, $reason);
    if ($code == 200) {
        $state = $result->{status} // ($result->{valid} ? 'active' : 'invalid');
        $reason = "status $state";
    } elsif ($code == 401) {
        $reason = $result->{error} // 'unauthorized';
        $state = $reason =~ /^:?expired$/ ? 'expired' : $reason =~ /^:?suspended$/ ? 'suspended' : 'invalid';
    } else {
        print STDERR "${RED}Error: HTTP $code " . ($result->{error} // $result->{message} // '') . "${RESET}\n";
        exit 4;
    }

    if ($state ne 'active') {
        if ($state eq 'expired') {
            print "${RED}Expired${RESET}\n";
            print "Public Key: $pk\n";
            print "${YELLOW}To buy credit: Visit $Un::PORTAL_BASE/buy-credit?key=$pk${RESET}\n";
        } elsif ($state eq 'suspended') {
            print "${RED}Suspended${RESET}\n";
            print "Public Key: $pk\n";
        } else {
            print "${RED}Invalid${RESET}\n";
            print "Public Key: $pk\n";
            print "Reason: $reason\n";
        }
        exit 3;
    }

    my ($expires, $remaining) = ('N/A', 'N/A');
    if (defined $result->{valid_through} && $result->{valid_through} =~ /^\d+(\.\d+)?$/) {
        my $secs = int($result->{valid_through} / 1000);
        my @t = gmtime($secs);
        $expires = sprintf('%04d-%02d-%02dT%02d:%02d:%02dZ', $t[5] + 1900, $t[4] + 1, $t[3], $t[2], $t[1], $t[0]);
        my $left = $secs - int(CORE::time());
        $remaining = $left <= 0 ? 'expired'
            : sprintf('%dd %dh %dm', int($left / 86400), int(($left % 86400) / 3600), int(($left % 3600) / 60));
    }
    print "${GREEN}Valid${RESET}\n";
    print "Public Key: $pk\n";
    # Billing (ticket #155): billing, else derived from deprecated tier
    # (-1 free, 0 demo, other credit). Tier itself is never printed.
    my $billing = 'N/A';
    my $tier = $result->{tier};
    if (defined $result->{billing} && !ref $result->{billing} && $result->{billing} ne '') {
        $billing = $result->{billing};
    } elsif (defined $tier && !ref $tier && $tier =~ /^-?\d+$/) {
        $billing = $tier == -1 ? 'free' : $tier == 0 ? 'demo' : 'credit';
    }
    print "Billing: $billing\n";
    print "Concurrency: " . ($result->{concurrency} // 'N/A') . "\n";
    print "Credit: \$$result->{credit_balance_usd}\n"
        if $billing eq 'credit' && defined $result->{credit_balance_usd};
    print "Status: " . ($result->{status} // 'N/A') . "\n";
    print "Expires: $expires\n";
    print "Time Remaining: $remaining\n";
}

sub cmd_languages {
    my ($options) = @_;
    my $langs = Un::get_languages();

    if ($options->{json}) {
        print encode_json($langs) . "\n";
    } else {
        foreach my $lang (@$langs) {
            print "$lang\n";
        }
    }
}

sub paas_logs_help {
    my $p = $0;
    print STDERR <<"EOF";
Usage: $p paas logs [options]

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

Examples:
  $p paas logs                             # last 100 lines from all sources
  $p paas logs --api --lines 500           # last 500 API log lines
  $p paas logs --portal --grep error       # portal logs matching 'error'
  $p paas logs --pool cammy --since 1h     # cammy pool logs from last hour
  $p paas logs -l warning                  # warnings and above from all sources
  $p paas logs --follow                    # follow all logs in real-time
  $p paas logs --follow -l warning         # follow warnings+ in real-time

Requires a partner API key with log access enabled.
EOF
}

sub parse_cli_account_index {
    my ($raw) = @_;
    if (!defined $raw || $raw !~ /\A[0-9]+\z/) {
        print STDERR "${RED}Error: --account must be a non-negative integer${RESET}\n";
        exit 1;
    }
    return int($raw);
}

sub cmd_paas {
    my (@args) = @_;
    unless (@args) {
        print STDERR "Usage: $0 paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n";
        print STDERR "\nRun '$0 paas <command> -h' for help on a specific command.\n";
        return 1;
    }
    my $sub = shift @args;
    if ($sub ne 'logs') {
        print STDERR "Error: Unknown paas command '$sub'\nRun '$0 paas' for available commands.\n";
        return 1;
    }
    my %o = (source => 'all', lines => 100);
    my ($since_explicit, $follow, $json, $help) = (0, 0, 0, 0);
    for (my $i = 0; $i < @args; $i++) {
        my $a = $args[$i]; my $has = $i + 1 < @args;
        if ($a eq '-p' && $has) { $o{public_key} = $args[++$i] }
        elsif ($a eq '-k' && $has) { $o{secret_key} = $args[++$i] }
        elsif ($a eq '--account') {
            if (!$has) {
                print STDERR "${RED}Error: --account requires a value${RESET}\n";
                exit 1;
            }
            $Un::ACCOUNT_INDEX = parse_cli_account_index($args[++$i]);
        }
        elsif ($a =~ /^--account=(.*)$/s) {
            $Un::ACCOUNT_INDEX = parse_cli_account_index($1);
        }
        elsif ($a eq '--source' && $has) { $o{source} = $args[++$i] }
        elsif ($a eq '--all') { $o{source} = 'all' }
        elsif ($a eq '--api') { $o{source} = 'api' }
        elsif ($a eq '--portal') { $o{source} = 'portal' }
        elsif ($a eq '--pool' && $has) { $o{source} = 'pool/' . $args[++$i] }
        elsif (($a eq '--lines' || $a eq '-n') && $has) {
            my $n = $args[++$i]; $n = ($n =~ /^\s*([-+]?\d+)/) ? int($1) : 0;
            $n = 1 if $n < 1; $n = 10000 if $n > 10000; $o{lines} = $n;
        }
        elsif ($a eq '--since' && $has) { $o{since} = $args[++$i]; $since_explicit = 1 }
        elsif ($a eq '--grep' && $has) { $o{grep} = $args[++$i] }
        elsif (($a eq '--level' || $a eq '-l') && $has) { $o{level} = $args[++$i] }
        elsif ($a eq '--follow' || $a eq '-f') { $follow = 1 }
        elsif ($a eq '--json') { $json = 1 }
        elsif ($a eq '--cursor-file' && $has) { $o{cursor_file} = $args[++$i] }
        elsif ($a =~ /^--cursor-file=(.*)$/s) { $o{cursor_file} = $1 }
        elsif ($a eq '-h' || $a eq '--help') { $help = 1 }
    }
    if ($help) { paas_logs_help(); return 0 }
    delete $o{cursor_file} if defined $o{cursor_file} && !length $o{cursor_file};

    my %cred = map { exists $o{$_} ? ($_ => $o{$_}) : () } qw(public_key secret_key);
    my ($pk) = Un::get_credentials(%cred);
    unless ($pk) {
        print STDERR "Error: API credentials required.\n";
        print STDERR "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n";
        print STDERR "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n";
        print STDERR "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n";
        return 1;
    }
    $o{since} = Un::read_log_cursor($o{cursor_file}) // '5m' unless $since_explicit;

    binmode(STDOUT, ':encoding(UTF-8)');
    return Un::logs_stream(%o) if $follow;

    my $res = Un::logs_fetch_response(%o);
    my $internal = $res && ($res->header('Client-Warning') // '') eq 'Internal response';
    if (!$res || $internal) {
        print STDERR "Error: Network error fetching logs: " . ($res ? $res->message : 'no response') . "\n";
        return 1;
    }
    if ($res->code != 200) {
        my $err = eval { decode_json($res->content)->{error} };
        print STDERR "Error: HTTP " . $res->code . (defined $err && $err ne '' ? " — $err" : '') . "\n";
        return 1;
    }
    Un::write_log_cursor($o{cursor_file});
    if ($json) { print $res->decoded_content(charset => "UTF-8"), "\n"; return 0 }
    my $data = eval { decode_json($res->content) };
    unless (ref $data eq 'HASH' && ref $data->{lines} eq 'ARRAY') {
        print STDERR "Error: Invalid response format\n";
        return 1;
    }
    for my $l (@{$data->{lines}}) {
        if (ref $l eq 'HASH') { Un::print_log_row($l->{source}, $l->{line}) }
        else { print "$l\n" }
    }
    return 0;
}

sub show_help {
    print <<"HELP";
Unsandbox CLI - Execute code in secure sandboxes

Usage:
  perl un.pl [options] <source_file>
  perl un.pl -s <language> '<code>'
  perl un.pl session [options]
  perl un.pl service [options]
  perl un.pl service env <action> <service_id> [options]
  perl un.pl snapshot [options]
  perl un.pl image [options]
  perl un.pl languages [--json]
  perl un.pl key [--buy-credit]    (buy credit)
  perl un.pl key --rotate [--otp CODE]   Rotate this key's secret (sudo OTP)

Global options:
  --os OS           Target OS: linux (default) or freebsd (execute, session, service)
  --account N       Use account N from accounts.csv

Execute options:
  -e KEY=VALUE      Environment variable (multiple allowed)
  -f, --file FILE   Input file (basename, multiple allowed)
  -F, --file-path FILE  Input file (preserve relative path, multiple allowed)
  -a                Return artifacts
  -o DIR            Output directory for artifacts
  -n MODE           Network mode (zerotrust|semitrusted)
  -v N              vCPU count (1-8)
  -s LANG           Language for inline code

Session options:
  --list            List sessions
  --info ID         Get session details
  --kill ID         Terminate session
  --freeze ID       Freeze session
  --unfreeze ID     Unfreeze session
  --boost ID        Boost session (with -v)
  --unboost ID      Unboost session
  --execute ID      Execute command (with --command)
  --dump-bootstrap ID [FILE]  Dump bootstrap script from service
  --dump-file FILE            Output file path for --dump-bootstrap
  --snapshot ID     Create snapshot
  --shell SHELL     Shell/REPL (default: bash)
  --tmux            Enable tmux persistence
  --screen          Enable screen persistence

Service options:
  --list            List services
  --info ID         Get service details
  --name NAME       Create service with name
  --ports PORTS     Comma-separated ports
  --domains DOMS    Custom domains
  --bootstrap CMD   Bootstrap command
  --bootstrap-file  Bootstrap script file
  --logs ID         Get logs
  --tail ID         Get last 9000 lines of logs
  --freeze ID       Freeze service
  --unfreeze ID     Unfreeze service
  --lock ID         Lock service
  --unlock ID       Unlock service
  --destroy ID      Destroy service
  --resize ID       Resize (with -v)
  --redeploy ID     Redeploy service
  --show-freeze-page ID     Show freeze page when service is frozen
  --no-show-freeze-page ID  Hide freeze page when service is frozen
  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request
  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service
  --add-domain ID     Add custom domains (requires --domains)
  --remove-domain ID  Remove custom domains (requires --domains)
  --set-domains ID    Replace all custom domains (requires --domains)
  --domains DOMAINS   Custom domains (comma-separated)
  --execute ID      Execute command (with --command)
  --dump-bootstrap ID [FILE]  Dump bootstrap script from service
  --dump-file FILE            Output file path for --dump-bootstrap
  --snapshot ID     Create snapshot
  --fork ID         Fork service into a new service (--name, --ports, -v, -n, --no-start, --json)
  --no-start        Create forked service without starting it (with --fork)
  --cron ID         Show cron schedule and entries
  --cron-set ID "SCHEDULE" "COMMAND"  Replace entries with one schedule + command
  --cron-sync ID    Sync cron entries from /etc/crontabs/root
  --cron-clear ID   Remove all cron entries
  --max-unattended N  Max unattended runs 1-100 (--cron-set/--cron-sync)
  --json            Output raw JSON response (with --fork/--cron*)

Service env commands:
  env status ID     Check vault status
  env set ID        Set vault (use -e or --env-file)
  env export ID     Export vault contents
  env delete ID     Delete vault

Snapshot options:
  --list            List snapshots
  --info ID         Get snapshot details
  --delete ID       Delete snapshot
  --restore ID      Restore from snapshot
  --lock ID         Lock snapshot
  --unlock ID       Unlock snapshot
  --clone ID        Clone snapshot (with --clone-type, --clone-name)

Image options:
  --list            List images (with optional --filter)
  --owned           List only images you own
  --shared          List images shared with you
  --public          List public images
  --info ID         Get image details
  --delete ID       Delete image
  --lock ID         Lock image
  --unlock ID       Unlock image
  --publish ID      Publish from service/snapshot (--source-type)
  --visibility ID MODE  Set visibility (private|unlisted|public)
  --grant-access ID     Grant access (with --trusted-key)
  --revoke-access ID    Revoke access (with --trusted-key)
  --list-trusted ID     List trusted keys
  --transfer ID         Transfer ownership (with --to-key)
  --spawn ID            Spawn service from image
  --clone ID            Clone image
  --description TEXT    Description for published or cloned image
HELP
    exit 1;
}

sub main {
    $Un::CLI_MODE = 1;
    my %options = (
        env => [],
        files => []
    );

    # Pre-strip --account N / --account=N before subcommand dispatch (including paas)
    {
        my @filtered;
        for (my $j = 0; $j < @ARGV; $j++) {
            my $a = $ARGV[$j];
            if ($a eq '--') {
                push @filtered, @ARGV[$j .. $#ARGV];
                last;
            } elsif ($a eq '--account') {
                if ($j + 1 >= @ARGV) {
                    print STDERR "${RED}Error: --account requires a value${RESET}\n";
                    exit 1;
                }
                $Un::ACCOUNT_INDEX = parse_cli_account_index($ARGV[++$j]);
            } elsif ($a =~ /^--account=(.*)$/s) {
                $Un::ACCOUNT_INDEX = parse_cli_account_index($1);
            } else {
                push @filtered, $a;
            }
        }
        @ARGV = @filtered;
    }

    if (@ARGV && $ARGV[0] eq 'paas') {
        exit(cmd_paas(@ARGV[1 .. $#ARGV]));
    }

    my $i = 0;
    my $require_arg = sub {
        my ($flag) = @_;
        if ($i + 1 >= @ARGV) {
            print STDERR "${RED}Error: $flag requires a value${RESET}\n";
            exit 1;
        }
        return $ARGV[++$i];
    };
    while ($i < @ARGV) {
        my $arg = $ARGV[$i];

        if ($arg eq 'session' || $arg eq 'service' || $arg eq 'snapshot' ||
            $arg eq 'image' || $arg eq 'key' || $arg eq 'languages') {
            $options{command} = $arg;
        } elsif ($arg eq '-e' || $arg eq '--env') {
            push @{$options{env}}, $require_arg->($arg);
        } elsif ($arg eq '-f' || $arg eq '--file') {
            push @{$options{files}}, { path => $require_arg->($arg), preserve_path => 0 };
        } elsif ($arg eq '-F' || $arg eq '--file-path') {
            push @{$options{files}}, { path => $require_arg->($arg), preserve_path => 1 };
        } elsif ($arg eq '-a' || $arg eq '--artifacts') {
            $options{artifacts} = 1;
        } elsif ($arg eq '-o' || $arg eq '--output') {
            $options{output_dir} = $require_arg->($arg);
        } elsif ($arg eq '-n' || $arg eq '--network') {
            $options{network} = $require_arg->($arg);
        } elsif ($arg eq '-v' || $arg eq '--vcpu') {
            if ($i + 1 >= @ARGV) {
                print STDERR "${RED}Error: $arg requires an integer value (1-8)${RESET}\n";
                exit 1;
            }
            my $raw = $ARGV[++$i];
            if ($raw !~ /^\d+$/ || $raw < 1 || $raw > 8) {
                print STDERR "${RED}Error: invalid $arg '$raw' (expected integer 1-8)${RESET}\n";
                exit 1;
            }
            $options{vcpu} = int($raw);
        } elsif ($arg eq '-s' || $arg eq '--shell') {
            my $val = $require_arg->($arg);
            $options{language} = $val if !$options{command};
            $options{shell} = $val if $options{command} && ($options{command} eq 'session' || $options{command} eq 'snapshot');
        } elsif ($arg eq '-l' || $arg eq '--list') {
            $options{list} = 1;
        } elsif ($arg eq '--info') {
            $options{info} = $require_arg->($arg);
        } elsif ($arg eq '--kill') {
            $options{kill} = $require_arg->($arg);
        } elsif ($arg eq '--freeze') {
            $options{freeze} = $require_arg->($arg);
        } elsif ($arg eq '--unfreeze') {
            $options{unfreeze} = $require_arg->($arg);
        } elsif ($arg eq '--lock') {
            $options{lock} = $require_arg->($arg);
        } elsif ($arg eq '--unlock') {
            $options{unlock} = $require_arg->($arg);
        } elsif ($arg eq '--boost') {
            $options{boost} = $require_arg->($arg);
        } elsif ($arg eq '--unboost') {
            $options{unboost} = $require_arg->($arg);
        } elsif ($arg eq '--destroy') {
            $options{destroy} = $require_arg->($arg);
        } elsif ($arg eq '--resize') {
            $options{resize} = $require_arg->($arg);
        } elsif ($arg eq '--redeploy') {
            $options{redeploy} = $require_arg->($arg);
        } elsif ($arg eq '--add-domain') {
            my $id = $require_arg->($arg);
            if ($id eq '' || $id =~ /^-/) {
                print STDERR "${RED}Error: --add-domain requires a service ID${RESET}\n";
                exit 1;
            }
            $options{add_domain} = $id;
        } elsif ($arg eq '--remove-domain') {
            my $id = $require_arg->($arg);
            if ($id eq '' || $id =~ /^-/) {
                print STDERR "${RED}Error: --remove-domain requires a service ID${RESET}\n";
                exit 1;
            }
            $options{remove_domain} = $id;
        } elsif ($arg eq '--set-domains') {
            my $id = $require_arg->($arg);
            if ($id eq '' || $id =~ /^-/) {
                print STDERR "${RED}Error: --set-domains requires a service ID${RESET}\n";
                exit 1;
            }
            $options{set_domains} = $id;
        } elsif ($arg eq '--logs') {
            $options{logs} = $require_arg->($arg);
        } elsif ($arg eq '--tail') {
            $options{tail} = $require_arg->($arg);
        } elsif ($arg eq '--lines') {
            $options{lines} = $require_arg->($arg);
        } elsif ($arg eq '--execute') {
            $options{execute} = $require_arg->($arg);
        } elsif ($arg eq '--dump-bootstrap') {
            my $id = $require_arg->($arg);
            if ($id eq '') {
                print STDERR "${RED}Error: --dump-bootstrap requires a service ID${RESET}\n";
                exit 1;
            }
            $options{dump_bootstrap} = $id;
            if ($i + 1 < @ARGV && defined $ARGV[$i + 1] && $ARGV[$i + 1] ne '' && $ARGV[$i + 1] !~ /^-/) {
                $options{dump_bootstrap_file} = $ARGV[++$i];
            }
        } elsif ($arg eq '--dump-file') {
            my $df = $require_arg->($arg);
            if ($df eq '') {
                print STDERR "${RED}Error: --dump-file requires a file path${RESET}\n";
                exit 1;
            }
            $options{dump_file} = $df;
        } elsif ($arg eq '--command') {
            $options{command_str} = $require_arg->($arg);
        } elsif ($arg eq '--name') {
            $options{name} = $require_arg->($arg);
        } elsif ($arg eq '--ports') {
            $options{ports} = $require_arg->($arg);
        } elsif ($arg eq '--domains') {
            $options{domains} = $require_arg->($arg);
        } elsif ($arg eq '--type') {
            $options{type} = $require_arg->($arg);
        } elsif ($arg eq '--bootstrap') {
            $options{bootstrap} = $require_arg->($arg);
        } elsif ($arg eq '--bootstrap-file') {
            $options{bootstrap_file} = $require_arg->($arg);
        } elsif ($arg eq '--env-file') {
            $options{env_file} = $require_arg->($arg);
        } elsif ($arg eq '--snapshot') {
            $options{snapshot} = $require_arg->($arg);
        } elsif ($arg eq '--fork') {
            if ($i + 1 >= @ARGV || !defined $ARGV[$i + 1] || $ARGV[$i + 1] eq '' || $ARGV[$i + 1] =~ /^-/) {
                print STDERR "${RED}Error: --fork requires a service ID${RESET}\n";
                exit 2;
            }
            $options{fork} = $ARGV[++$i];
        } elsif ($arg eq '--no-start') {
            $options{no_start} = 1;
        } elsif ($arg eq '--cron') {
            if ($i + 1 >= @ARGV || !defined $ARGV[$i + 1] || $ARGV[$i + 1] eq '' || $ARGV[$i + 1] =~ /^-/) {
                print STDERR "${RED}Error: --cron requires a service ID${RESET}\n";
                exit 2;
            }
            $options{cron} = $ARGV[++$i];
        } elsif ($arg =~ /^--cron=(.*)$/s) {
            if ($1 eq '') {
                print STDERR "${RED}Error: --cron requires a service ID${RESET}\n";
                exit 2;
            }
            $options{cron} = $1;
        } elsif ($arg eq '--cron-set') {
            if ($i + 3 >= @ARGV || !defined $ARGV[$i + 1] || $ARGV[$i + 1] eq '' || $ARGV[$i + 1] =~ /^-/) {
                print STDERR "${RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND${RESET}\n";
                exit 2;
            }
            $options{cron_set} = $ARGV[++$i];
            $options{cron_schedule} = $ARGV[++$i];
            $options{cron_command} = $ARGV[++$i];
        } elsif ($arg =~ /^--cron-set=(.*)$/s) {
            if ($1 eq '' || $i + 2 >= @ARGV) {
                print STDERR "${RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND${RESET}\n";
                exit 2;
            }
            $options{cron_set} = $1;
            $options{cron_schedule} = $ARGV[++$i];
            $options{cron_command} = $ARGV[++$i];
        } elsif ($arg eq '--cron-sync') {
            if ($i + 1 >= @ARGV || !defined $ARGV[$i + 1] || $ARGV[$i + 1] eq '' || $ARGV[$i + 1] =~ /^-/) {
                print STDERR "${RED}Error: --cron-sync requires a service ID${RESET}\n";
                exit 2;
            }
            $options{cron_sync} = $ARGV[++$i];
        } elsif ($arg =~ /^--cron-sync=(.*)$/s) {
            if ($1 eq '') {
                print STDERR "${RED}Error: --cron-sync requires a service ID${RESET}\n";
                exit 2;
            }
            $options{cron_sync} = $1;
        } elsif ($arg eq '--cron-clear') {
            if ($i + 1 >= @ARGV || !defined $ARGV[$i + 1] || $ARGV[$i + 1] eq '' || $ARGV[$i + 1] =~ /^-/) {
                print STDERR "${RED}Error: --cron-clear requires a service ID${RESET}\n";
                exit 2;
            }
            $options{cron_clear} = $ARGV[++$i];
        } elsif ($arg =~ /^--cron-clear=(.*)$/s) {
            if ($1 eq '') {
                print STDERR "${RED}Error: --cron-clear requires a service ID${RESET}\n";
                exit 2;
            }
            $options{cron_clear} = $1;
        } elsif ($arg eq '--max-unattended' || $arg =~ /^--max-unattended=(.*)$/s) {
            my $val;
            if ($arg eq '--max-unattended') {
                if ($i + 1 >= @ARGV || !defined $ARGV[$i + 1]) {
                    print STDERR "${RED}Error: --max-unattended requires an integer between 1 and 100${RESET}\n";
                    exit 2;
                }
                $val = $ARGV[++$i];
            } else {
                $val = $1;
            }
            if ($val !~ /\A[0-9]+\z/ || $val < 1 || $val > 100) {
                print STDERR "${RED}Error: --max-unattended must be an integer between 1 and 100 (got '$val')${RESET}\n";
                exit 2;
            }
            $options{max_unattended} = int($val);
        } elsif ($arg eq '--snapshot-name') {
            $options{snapshot_name} = $require_arg->($arg);
        } elsif ($arg eq '--hot') {
            $options{hot} = 1;
        } elsif ($arg eq '--restore') {
            $options{restore} = $require_arg->($arg);
        } elsif ($arg eq '--delete') {
            $options{delete} = $require_arg->($arg);
        } elsif ($arg eq '--clone') {
            $options{clone} = $require_arg->($arg);
        } elsif ($arg eq '--clone-type') {
            $options{clone_type} = $require_arg->($arg);
        } elsif ($arg eq '--clone-name') {
            $options{clone_name} = $require_arg->($arg);
        } elsif ($arg eq '--publish') {
            $options{publish} = $require_arg->($arg);
        } elsif ($arg eq '--source-type') {
            $options{source_type} = $require_arg->($arg);
        } elsif ($arg eq '--visibility') {
            if ($i + 2 >= @ARGV) {
                print STDERR "${RED}Error: --visibility requires ID and MODE${RESET}\n";
                exit 1;
            }
            $options{visibility_id} = $require_arg->($arg);
            $options{visibility_mode} = $require_arg->($arg);
        } elsif ($arg eq '--spawn') {
            $options{spawn} = $require_arg->($arg);
        } elsif ($arg eq '--grant-access' || $arg eq '--grant') {
            $options{grant_access} = $require_arg->($arg);
        } elsif ($arg eq '--revoke-access' || $arg eq '--revoke') {
            $options{revoke_access} = $require_arg->($arg);
        } elsif ($arg eq '--list-trusted' || $arg eq '--trusted') {
            $options{list_trusted} = $require_arg->($arg);
        } elsif ($arg eq '--trusted-key') {
            $options{trusted_key} = $require_arg->($arg);
        } elsif ($arg eq '--transfer') {
            $options{transfer} = $require_arg->($arg);
        } elsif ($arg eq '--to-key') {
            $options{to_key} = $require_arg->($arg);
        } elsif ($arg eq '--filter') {
            $options{filter} = $require_arg->($arg);
        } elsif ($arg eq '--owned' || $arg eq '--shared' || $arg eq '--public') {
            # Image list filters: GET /images/{owned,shared,public}
            $options{list} = 1;
            ($options{filter} = $arg) =~ s/^--//;
        } elsif ($arg eq '--description') {
            $options{description} = $require_arg->($arg);
        } elsif ($arg eq '--tmux') {
            $options{tmux} = 1;
        } elsif ($arg eq '--screen') {
            $options{screen} = 1;
        } elsif ($arg eq '--unfreeze-on-demand') {
            $options{unfreeze_on_demand} = 1;
        } elsif ($arg eq '--set-unfreeze-on-demand') {
            if ($i + 2 >= @ARGV) {
                print STDERR "${RED}Error: --set-unfreeze-on-demand requires ID and ENABLED${RESET}\n";
                exit 1;
            }
            $options{set_unfreeze_on_demand} = $require_arg->($arg);
            my $uod_raw = $require_arg->($arg);
            my $uod_val = lc($uod_raw);
            if ($uod_val eq 'true' || $uod_val eq '1') {
                $options{set_unfreeze_on_demand_value} = 1;
            } elsif ($uod_val eq 'false' || $uod_val eq '0') {
                $options{set_unfreeze_on_demand_value} = 0;
            } else {
                print STDERR "${RED}Error: --set-unfreeze-on-demand requires true/false or 1/0, got: $uod_raw${RESET}\n";
                exit 1;
            }
        } elsif ($arg eq '--show-freeze-page' || $arg eq '--no-show-freeze-page' ||
                 $arg eq '--auto-unfreeze' || $arg eq '--no-auto-unfreeze') {
            if ($i + 1 >= @ARGV || !defined $ARGV[$i + 1] || $ARGV[$i + 1] eq '') {
                print STDERR "${RED}Error: $arg requires a service ID${RESET}\n";
                exit 1;
            }
            my $svc_id = $ARGV[++$i];
            if ($arg eq '--show-freeze-page') {
                $options{set_show_freeze_page} = $svc_id;
                $options{set_show_freeze_page_value} = 1;
            } elsif ($arg eq '--no-show-freeze-page') {
                $options{set_show_freeze_page} = $svc_id;
                $options{set_show_freeze_page_value} = 0;
            } elsif ($arg eq '--auto-unfreeze') {
                $options{set_unfreeze_on_demand} = $svc_id;
                $options{set_unfreeze_on_demand_value} = 1;
            } else {
                $options{set_unfreeze_on_demand} = $svc_id;
                $options{set_unfreeze_on_demand_value} = 0;
            }
        } elsif ($arg eq '--json') {
            $options{json} = 1;
        } elsif ($arg eq '--buy-credit') {
            $options{buy_credit} = 1;
        } elsif ($arg eq '--rotate') {
            $options{rotate} = 1;
        } elsif ($arg eq '--otp') {
            $options{otp} = $require_arg->($arg);
        } elsif ($arg eq 'env' && $options{command} && $options{command} eq 'service') {
            $options{env_action} = $require_arg->($arg);
            $options{env_target} = $ARGV[++$i] if $i + 1 < @ARGV && defined $ARGV[$i+1] && $ARGV[$i+1] !~ /^-/;
        } elsif ($arg eq '--account') {
            $Un::ACCOUNT_INDEX = parse_cli_account_index($require_arg->($arg));
        } elsif ($arg =~ /^--account=(.*)$/s) {
            $Un::ACCOUNT_INDEX = parse_cli_account_index($1);
        } elsif ($arg eq '--os' || $arg =~ /^--os=/) {
            my $value;
            if ($arg eq '--os') {
                if ($i + 1 >= @ARGV) {
                    print STDERR "${RED}Error: --os requires a value: linux or freebsd${RESET}\n";
                    exit 1;
                }
                $value = $ARGV[++$i];
            } else {
                $value = substr($arg, 5);
            }
            $options{os} = Un::normalize_os($value);
            unless (defined $options{os}) {
                print STDERR "${RED}Error: invalid --os '$value' (expected linux or freebsd)${RESET}\n";
                exit 1;
            }
        } elsif ($arg eq '--help' || $arg eq '-h') {
            show_help();
        } elsif ($arg =~ /^-/) {
            print STDERR "${RED}Unknown option: $arg${RESET}\n";
            exit 1;
        } else {
            if ($options{language} && !$options{inline_code}) {
                $options{inline_code} = $arg;
            } else {
                $options{source_file} = $arg;
            }
        }
        $i++;
    }

    # Handle commands
    if ($options{command}) {
        if ($options{command} eq 'session') {
            cmd_session(\%options);
        } elsif ($options{command} eq 'service') {
            if ($options{env_action}) {
                cmd_service_env($options{env_action}, $options{env_target},
                    $options{env}, $options{env_file});
            } else {
                cmd_service(\%options);
            }
        } elsif ($options{command} eq 'snapshot') {
            cmd_snapshot(\%options);
        } elsif ($options{command} eq 'image') {
            cmd_image(\%options);
        } elsif ($options{command} eq 'languages') {
            cmd_languages(\%options);
        } elsif ($options{command} eq 'key') {
            cmd_key(\%options);
        }
    } elsif ($options{source_file} || $options{inline_code}) {
        cmd_execute(\%options);
    } else {
        show_help();
    }
}

main() unless caller;
1;
