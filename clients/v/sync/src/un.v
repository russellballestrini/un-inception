// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// This is free public domain software for the public good of a permacomputer hosted
// at permacomputer.com - an always-on computer by the people, for the people. One
// which is durable, easy to repair, and distributed like tap water for machine
// learning intelligence.
//
// The permacomputer is community-owned infrastructure optimized around four values:
//
//   TRUTH    - First principles, math & science, open source code freely distributed
//   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
//   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
//   LOVE     - Be yourself without hurting others, cooperation through natural law
//
// This software contributes to that vision by enabling code execution across 42+
// programming languages through a unified interface, accessible to all. Code is
// seeds to sprout on any abandoned technology.
//
// Learn more: https://www.permacomputer.com
//
// Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
// software, either in source code form or as a compiled binary, for any purpose,
// commercial or non-commercial, and by any means.
//
// NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
//
// That said, our permacomputer's digital membrane stratum continuously runs unit,
// integration, and functional tests on all of it's own software - with our
// permacomputer monitoring itself, repairing itself, with minimal human in the
// loop guidance. Our agents do their best.
//
// Copyright 2025 TimeHexOn & foxhop & russell@unturf
// https://www.timehexon.com
// https://www.foxhop.net
// https://www.unturf.com/software


// UN CLI - V Implementation (using curl subprocess for simplicity)
// Compile: v un.v -o un_v
// Usage:
//   un_v script.py
//   un_v -e KEY=VALUE script.py
//   un_v session --list
//   un_v service --name web --ports 8080

import os
import crypto.hmac
import crypto.rand
import crypto.sha256
import encoding.base64
import net.http
import time
import json2 as vjson

const sdk_version = '4.4.0'
const api_base = resolve_api_base()
const portal_base = resolve_portal_base()
const max_env_content_size = 65536
const languages_cache_ttl = 3600  // 1 hour in seconds
const red = '\x1b[31m'
const green = '\x1b[32m'
const yellow = '\x1b[33m'
const reset = '\x1b[0m'

// API base URL: UNSANDBOX_API_URL (trailing slash stripped), default https://api.unsandbox.com
fn resolve_api_base() string {
	v := os.getenv('UNSANDBOX_API_URL').trim_right('/')
	return if v != '' { v } else { 'https://api.unsandbox.com' }
}

// Portal base URL: UNSANDBOX_PORTAL_URL (trailing slash stripped), default https://unsandbox.com.
// Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
fn resolve_portal_base() string {
	v := os.getenv('UNSANDBOX_PORTAL_URL').trim_right('/')
	return if v != '' { v } else { 'https://unsandbox.com' }
}

fn detect_language(filename string) !string {
	// Compound suffixes are checked before our single extension (mirrors C
	// detect_language_from_extension): x.deno.ts -> deno, x.ts -> typescript.
	// A stem is required: "x.deno.ts", not ".deno.ts" alone.
	base := os.file_name(filename)
	lower_base := base.to_lower()
	compound := [['.deno.ts', 'deno'], ['.dotnet.cs', 'dotnet']]
	for pair in compound {
		if base.len > pair[0].len && lower_base.ends_with(pair[0]) {
			return pair[1]
		}
	}
	ext := os.file_ext(filename)
	lang_map := {
		'.py':      'python'
		'.js':      'javascript'
		'.mjs':     'javascript'
		'.cjs':     'javascript'
		'.ts':      'typescript'
		'.rb':      'ruby'
		'.php':     'php'
		'.pl':      'perl'
		'.pm':      'perl'
		'.raku':    'raku'
		'.rakumod': 'raku'
		'.p6':      'raku'
		'.pl6':     'raku'
		'.sh':      'bash'
		'.bash':    'bash'
		'.r':       'r'
		'.R':       'r'
		'.lua':     'lua'
		'.go':      'go'
		'.rs':      'rust'
		'.c':       'c'
		'.cpp':     'cpp'
		'.cc':      'cpp'
		'.cxx':     'cpp'
		'.java':    'java'
		'.kt':      'kotlin'
		'.kts':     'kotlin'
		'.m':       'objc'
		'.cs':      'csharp'
		'.fs':      'fsharp'
		'.fsx':     'fsharp'
		'.hs':      'haskell'
		'.ml':      'ocaml'
		'.clj':     'clojure'
		'.scm':     'scheme'
		'.ss':      'scheme'
		'.erl':     'erlang'
		'.ex':      'elixir'
		'.exs':     'elixir'
		'.jl':      'julia'
		'.d':       'd'
		'.nim':     'nim'
		'.zig':     'zig'
		'.v':       'v'
		'.cr':      'crystal'
		'.dart':    'dart'
		'.groovy':  'groovy'
		'.f':       'fortran'
		'.f90':     'fortran'
		'.f95':     'fortran'
		'.f03':     'fortran'
		'.f08':     'fortran'
		'.lisp':    'commonlisp'
		'.cl':      'commonlisp'
		'.lsp':     'lumbda'
		'.cob':     'cobol'
		'.cbl':     'cobol'
		'.tcl':     'tcl'
		'.awk':     'awk'
		'.pro':     'prolog'
		'.p':       'prolog'
		'.4th':     'forth'
		'.forth':   'forth'
		'.fth':     'forth'
		'.ps1':     'powershell'
	}

	if lang := lang_map[ext] {
		return lang
	}
	return error('Cannot detect language from file extension')
}

// Resource IDs are interpolated into URL paths (/jobs/ID, /sessions/ID,
// /services/ID, /snapshots/ID, /images/ID). Reject anything that could
// escape its path segment: empty, over 256 chars, "..", or any byte
// outside [A-Za-z0-9._-].
fn validate_path_id(id string) !string {
	if id.len == 0 {
		return error('resource ID must not be empty')
	}
	if id.len > 256 {
		return error('resource ID longer than 256 characters')
	}
	if id.contains('..') {
		return error('resource ID must not contain ".."')
	}
	for c in id {
		ok := c.is_letter() || c.is_digit() || c == `.` || c == `_` || c == `-`
		if !ok {
			return error('resource ID contains invalid character (allowed: A-Z a-z 0-9 . _ -)')
		}
	}
	return id
}

// Validate every non-empty ID; print a clean error and exit(1) on the first bad one.
fn require_path_ids(ids []string) {
	for id in ids {
		if id == '' {
			continue
		}
		validate_path_id(id) or {
			eprintln('${red}Error: invalid resource ID: ${err}${reset}')
			exit(1)
		}
	}
}

// Create a fresh private (0700) directory under the system temp dir, named
// with a CSPRNG nonce. os.mkdir (not mkdir_all) fails if the name already
// exists, so a pre-planted dir/symlink is never reused; we retry on
// collision and give up cleanly after 16 attempts.
fn make_private_temp_dir(prefix string) !string {
	base := os.temp_dir()
	for _ in 0 .. 16 {
		nonce := rand.bytes(16) or { return error('cannot read random bytes: ${err}') }
		dir := os.join_path(base, '${prefix}_${nonce.hex()}')
		os.mkdir(dir, os.MkdirParams{ mode: 0o700 }) or {
			if os.exists(dir) || os.is_link(dir) {
				continue
			}
			return error('cannot create temp dir ${dir}: ${err}')
		}
		return dir
	}
	return error('cannot create unique temp dir after 16 attempts')
}

fn escape_json(s string) string {
	mut result := ''
	for c in s {
		match c {
			`"` { result += '\\"' }
			`\\` { result += '\\\\' }
			`\n` { result += '\\n' }
			`\r` { result += '\\r' }
			`\t` { result += '\\t' }
			else {
				if c < 0x20 || c == 0x7f {
					// Remaining control characters: \u00XX keeps our JSON valid
					hex := '0123456789abcdef'
					result += '\\u00' + hex[int(c >> 4)].ascii_str() + hex[int(c & 0x0f)].ascii_str()
				} else {
					result += c.ascii_str()
				}
			}
		}
	}
	return result
}

// Validate a comma-separated port list ("80,443") and rebuild it from parsed
// integers, so --ports can never splice arbitrary text into a JSON body.
fn json_ports(ports string) string {
	mut out := []string{}
	for raw in ports.split(',') {
		p := raw.trim_space()
		if p == '' {
			continue
		}
		for ch in p {
			if !ch.is_digit() {
				eprintln('Error: invalid port: ${p}')
				exit(1)
			}
		}
		n := p.int()
		if n < 1 || n > 65535 {
			eprintln('Error: invalid port: ${p}')
			exit(1)
		}
		out << n.str()
	}
	return out.join(',')
}

// Comma-separated custom domains ("a.com, b.com") as JSON string array
// elements ("a.com","b.com"), each escaped; empty tokens are skipped.
fn json_domains(domains string) string {
	mut out := []string{}
	for raw in domains.split(',') {
		d := raw.trim_space()
		if d == '' {
			continue
		}
		out << '"${escape_json(d)}"'
	}
	return out.join(',')
}

// Base64-encode a file in-process (no shell, no base64 subprocess).
fn base64_encode_file(filename string) string {
	data := os.read_bytes(filename) or {
		eprintln('Error: cannot read file: ${filename}')
		return ''
	}
	return base64.encode(data)
}

fn build_input_files_json(files []string, files_path []string) string {
	if files.len == 0 && files_path.len == 0 {
		return ''
	}
	mut entries := []string{}
	for f in files {
		basename := os.file_name(f)
		content := base64_encode_file(f)
		entries << '{"filename":"${escape_json(basename)}","content":"${escape_json(content)}"}'
	}
	for f in files_path {
		content := base64_encode_file(f)
		entries << '{"filename":"${escape_json(f)}","content":"${escape_json(content)}"}'
	}
	return ',"input_files":[' + entries.join(',') + ']'
}

// HMAC-SHA256 over "ts:METHOD:path:body", computed in-process so our secret
// never reaches a command line (openssl -hmac would put it in argv).
fn sign_request(method string, path string, body string, secret_key string) (i64, string) {
	ts := time.now().unix()
	// The server verifies against the path without its query string
	// (conn.request_path), so sign only the part before '?'.
	sign_path := path.all_before('?')
	message := '${ts}:${method}:${sign_path}:${body}'
	return ts, hmac.new(secret_key.bytes(), message.bytes(), sha256.sum, sha256.block_size).hex()
}

// POSIX single-quote s for a sh -c command line: every byte is literal.
fn shell_quote(s string) string {
	return "'" + s.replace("'", "'\\''") + "'"
}

// Common curl prefix: method and quoted URL (api_base + path). Every dynamic
// value is shell_quote()d so a hostile UNSANDBOX_API_URL or path id cannot
// inject shell syntax. Our public key never reaches curl's argv: it rides in
// an auth marker (base64, so it cannot contain the marker byte) that
// curl_capture_cfg strips and turns into a header line of our 0600 -K config.
fn curl_base(method string, path string, pub_key string) string {
	url := shell_quote(api_base + path)
	return 'curl -s -X ${method} ${url}' + auth_mark + 'K ' + base64.encode_str(pub_key) + auth_mark
}

// Auth marker carrying X-Timestamp / X-Signature for our curl that follows.
// curl_capture_cfg strips it from our command and moves both headers into
// our 0600 -K config file, so they never appear on argv (ps, /proc).
fn signed_shell_prefix(method string, path string, body string, secret_key string) string {
	ts, sig := sign_request(method, path, body, secret_key)
	return auth_mark + 'S ${ts} ${sig}' + auth_mark
}

// Delimits auth markers inside a curl command string (never valid shell text).
const auth_mark = '\x01'

// Strip every auth marker from cmd, returning our cleaned shell command and
// curl -K config lines for Authorization / X-Timestamp / X-Signature.
fn split_auth_markers(cmd string) (string, string) {
	mut out := ''
	mut cfg := ''
	mut rest := cmd
	for {
		i := rest.index(auth_mark) or { break }
		j := rest.index_after(auth_mark, i + 1) or { break }
		out += rest[..i]
		parts := rest[i + 1..j].split(' ')
		if parts.len == 3 && parts[0] == 'S' {
			cfg += 'header = ' + curl_cfg_quote('X-Timestamp: ' + parts[1]) + '\n'
			cfg += 'header = ' + curl_cfg_quote('X-Signature: ' + parts[2]) + '\n'
		} else if parts.len == 2 && parts[0] == 'K' {
			cfg += 'header = ' + curl_cfg_quote('Authorization: Bearer ' + base64.decode_str(parts[1])) + '\n'
		}
		rest = rest[j + 1..]
	}
	out += rest
	return out, cfg
}

// Every curl_capture call appends -w so our status code arrives on the last
// output line, -D so our response headers land in a private dump (Retry-After),
// and --connect-timeout/--max-time so a stalled API cannot hang us; 402/429 are reported and exit
// non-zero. No -L is ever passed: redirects are not followed, so HMAC headers
// cannot leak.
const curl_status_suffix = " -w '\\n%{http_code}'"

const curl_max_time = ' --connect-timeout 30 --max-time 120'

fn split_curl_status(output string) (string, int) {
	idx := output.last_index('\n') or { return output, 0 }
	return output[..idx], output[idx + 1..].trim_space().int()
}

// 403 `error` codes that mean "buy credit", not "bad credentials".
const credit_required_errors = ['credit_required', 'out_of_credit', 'payment_required',
	'insufficient_credit']

// Print 402 (payment) / credit-403 / 429 (rate limit) errors like our C
// print_http_error. Returns true when status was 402 or 429, or a 403 whose
// body says credit is required (or carries a buy-credit URL).
// retry_after_hdr is our parsed Retry-After header (0 when absent); it wins
// over any retry_after_s / retry_after field in our body.
fn print_payment_rate_error(status int, body string, retry_after_hdr int) bool {
	if status != 402 && status != 403 && status != 429 {
		return false
	}
	// Tolerate pretty-printed JSON ("key": value) in the field helpers.
	j := body.replace('": ', '":')
	err_code := extract_json_string(j, 'error')
	message := extract_json_string(j, 'message')
	detail := if message != '' { message } else { err_code }
	mut buy_url := extract_json_string(j, 'buy_credit_url')
	if buy_url == '' {
		buy_url = extract_json_string(j, 'card_url') // nested fund.card_url
	}
	if buy_url == '' {
		buy_url = extract_json_string(j, 'topup_url')
	}
	if status == 403 && err_code !in credit_required_errors && buy_url == '' {
		return false
	}
	if status == 402 || status == 403 {
		if err_code == 'out_of_credit' {
			eprintln('Error: Out of credit (HTTP ${status})')
		} else if status == 402 && err_code == 'deep_freeze' {
			eprintln('Error: Account in deep freeze (HTTP 402)')
		} else if status == 403 {
			eprintln('Error: Credit required (HTTP 403)')
		} else {
			eprintln('Error: Payment required (HTTP 402)')
		}
		if detail != '' {
			eprintln('  ${detail}')
		}
	} else {
		if detail != '' {
			eprintln('Error: Rate limit exceeded (HTTP 429): ${detail}')
		} else {
			eprintln('Error: Too many requests (HTTP 429). Please wait and try again.')
		}
		mut retry := retry_after_hdr
		if retry <= 0 {
			retry = extract_json_bare(j, 'retry_after_s').int()
		}
		if retry <= 0 {
			retry = extract_json_bare(j, 'retry_after').int()
		}
		if retry > 0 {
			eprintln('  Retry after ${retry} seconds.')
		}
	}
	if buy_url != '' {
		eprintln('  Buy credit: ${buy_url}')
	}
	return true
}

// Retry-After as delta-seconds from a curl -D header dump; 0 when absent or
// given as an HTTP-date. Our last block wins (redirects are never followed, so
// there is normally one).
fn parse_retry_after(headers string) int {
	mut retry := 0
	for line in headers.split_into_lines() {
		idx := line.index(':') or { continue }
		if line[..idx].trim_space().to_lower() == 'retry-after' {
			retry = line[idx + 1..].trim_space().int()
		}
	}
	return if retry > 0 { retry } else { 0 }
}

struct CurlResponse {
	body        string
	status      int
	retry_after int
	exit_code   int
}

// Run a curl command inside a fresh 0700 temp dir (removed via defer). Our
// response headers are dumped (-D) to a 0600 file there so Retry-After can be
// read; when cmd carries the placeholder @BODYFILE (where curl's
// --data-binary @path goes), our request body travels through a 0600 file
// beside it: it never passes through shell quoting (quotes, backslashes,
// newlines, $ survive intact) and never reaches an argv.
fn curl_capture(cmd string, body string) CurlResponse {
	return curl_capture_cfg(cmd, body, '')
}

// Quote a value for a curl -K config file: double-quoted with \ and "
// escaped; CR/LF and every other control byte (< 0x20, 0x7f) are dropped so
// a value can never start a new directive or smuggle terminal escapes.
// Drop control bytes (< 0x20 and 0x7f) so a header value can never carry CR/LF.
fn strip_header_ctl(s string) string {
	mut b := []u8{cap: s.len}
	for c in s.bytes() {
		if c < 0x20 || c == 0x7f {
			continue
		}
		b << c
	}
	return b.bytestr()
}

fn curl_cfg_quote(s string) string {
	mut b := []u8{cap: s.len + 2}
	b << `"`
	for c in s.bytes() {
		if c < 0x20 || c == 0x7f {
			continue
		}
		if c == `\\` || c == `"` {
			b << `\\`
		}
		b << c
	}
	b << `"`
	return b.bytestr()
}

// Like curl_capture, but cfg (extra -K lines, e.g. sudo OTP headers) is merged
// with our auth headers lifted out of cmd's auth markers; together they are
// written to a 0600 file in our private temp dir and handed to curl with -K,
// so secrets never appear on curl's argv (visible in ps / /proc).
fn curl_capture_cfg(cmd string, body string, cfg string) CurlResponse {
	dir := make_private_temp_dir('un_v') or {
		eprintln('Error: cannot create temp dir: ${err}')
		return CurlResponse{
			exit_code: 1
		}
	}
	defer {
		os.rmdir_all(dir) or {}
	}
	// Auth headers (and any caller-supplied sudo headers) all go into one
	// 0600 -K config inside our 0700 temp dir, removed by our defer above.
	stripped, auth_cfg := split_auth_markers(cmd)
	mut full := stripped
	cfg_all := auth_cfg + cfg
	if full.contains(auth_mark) {
		eprintln('Error: malformed auth marker in curl command')
		return CurlResponse{
			exit_code: 1
		}
	}
	if full.contains('@BODYFILE') {
		path := os.join_path(dir, 'body')
		mut f := os.open_file(path, 'w', 0o600) or {
			eprintln('Error: cannot write temp file: ${err}')
			return CurlResponse{
				exit_code: 1
			}
		}
		f.write_string(body) or {}
		f.close()
		full = full.replace('@BODYFILE', '@' + shell_quote(path))
	}
	hdr_path := os.join_path(dir, 'headers')
	// Pre-create 0600 so curl's -D truncates a private file.
	mut hf := os.open_file(hdr_path, 'w', 0o600) or {
		eprintln('Error: cannot write temp file: ${err}')
		return CurlResponse{
			exit_code: 1
		}
	}
	hf.close()
	if cfg_all != '' {
		cfg_path := os.join_path(dir, 'config')
		mut cf := os.open_file(cfg_path, 'w', 0o600) or {
			eprintln('Error: cannot write temp file: ${err}')
			return CurlResponse{
				exit_code: 1
			}
		}
		cf.write_string(cfg_all) or {
			cf.close()
			eprintln('Error: cannot write temp file: ${err}')
			return CurlResponse{
				exit_code: 1
			}
		}
		cf.close()
		full += ' -K ' + shell_quote(cfg_path)
	}
	full += curl_max_time + ' -D ' + shell_quote(hdr_path) + curl_status_suffix
	result := os.execute(full)
	resp_body, status := split_curl_status(result.output)
	headers := os.read_file(hdr_path) or { '' }
	return CurlResponse{
		body:        resp_body
		status:      status
		retry_after: parse_retry_after(headers)
		exit_code:   result.exit_code
	}
}

// Report 402/429 from a captured response and exit non-zero.
fn exit_on_payment_rate_error(r CurlResponse) {
	if print_payment_rate_error(r.status, r.body, r.retry_after) {
		exit(1)
	}
}

fn exec_curl(cmd string) string {
	r := curl_capture(cmd, '')
	exit_on_payment_rate_error(r)
	out := check_curl_output(r.body)
	exit_on_http_failure(r)
	return out
}

// Fail loudly on any non-2xx response, including status 0 (no HTTP response:
// DNS / connect / TLS failure or curl timeout). Callers that must inspect a
// non-2xx status (428 sudo, /keys/validate) use curl_capture directly.
fn exit_on_http_failure(r CurlResponse) {
	if r.status >= 200 && r.status < 300 {
		return
	}
	if r.status == 0 {
		eprintln('${red}Error: request failed (no HTTP response, curl exit ${r.exit_code})${reset}')
	} else {
		eprintln('${red}Error: HTTP ${r.status}${reset}')
	}
	b := r.body.trim_space()
	if b != '' {
		eprintln(b)
	}
	exit(1)
}

fn check_curl_output(output string) string {

	// Check for timestamp authentication errors
	if output.contains('timestamp') &&
		(output.contains('401') || output.contains('expired') || output.contains('invalid')) {
		eprintln('${red}Error: Request timestamp expired (must be within 5 minutes of server time)${reset}')
		eprintln('${yellow}Your computer\'s clock may have drifted.${reset}')
		eprintln('Check your system time and sync with NTP if needed:')
		eprintln('  Linux:   sudo ntpdate -s time.nist.gov')
		eprintln('  macOS:   sudo sntp -sS time.apple.com')
		eprintln('  Windows: w32tm /resync')
		exit(1)
	}

	return output
}

fn exec_curl_body(cmd string, body string) string {
	r := curl_capture(cmd, body)
	exit_on_payment_rate_error(r)
	out := check_curl_output(r.body)
	exit_on_http_failure(r)
	return out
}

fn is_json_ws(c u8) bool {
	return c == ` ` || c == `\t` || c == `\n` || c == `\r`
}

fn hex_nibble(c u8) int {
	if c >= u8(48) && c <= u8(57) { // 0-9
		return int(c) - 48
	}
	if c >= u8(97) && c <= u8(102) { // a-f
		return int(c) - 87
	}
	if c >= u8(65) && c <= u8(70) { // A-F
		return int(c) - 55
	}
	return -1
}

// Parse four hex digits at s[pos..pos+4]; -1 when absent or malformed.
fn parse_hex4(s string, pos int) int {
	if pos < 0 || pos + 4 > s.len {
		return -1
	}
	mut v := 0
	for k in 0 .. 4 {
		n := hex_nibble(s[pos + k])
		if n < 0 {
			return -1
		}
		v = v * 16 + n
	}
	return v
}

// Decode one JSON string whose body starts at s[start] (just past our opening
// quote). Single pass: escape state is tracked byte by byte, so a value ending
// in an escaped backslash (\\") terminates correctly, and every escape is
// unescaped exactly once (\\n stays a literal backslash + n). \uXXXX (with
// surrogate pairs) becomes UTF-8; lone surrogates become U+FFFD. Returns
// (value, true), or ('', false) when our string is unterminated or malformed.
fn decode_json_string_at(s string, start int) (string, bool) {
	mut out := []u8{cap: 64}
	mut i := start
	for i < s.len {
		c := s[i]
		if c == `"` {
			return out.bytestr(), true
		}
		if c != `\\` {
			out << c
			i++
			continue
		}
		if i + 1 >= s.len {
			return '', false
		}
		e := s[i + 1]
		i += 2
		if e == `"` {
			out << u8(34)
		} else if e == `\\` {
			out << u8(92)
		} else if e == `/` {
			out << u8(47)
		} else if e == `b` {
			out << u8(8)
		} else if e == `f` {
			out << u8(12)
		} else if e == `n` {
			out << u8(10)
		} else if e == `r` {
			out << u8(13)
		} else if e == `t` {
			out << u8(9)
		} else if e == `u` {
			mut cp := parse_hex4(s, i)
			if cp < 0 {
				return '', false
			}
			i += 4
			if cp >= 0xD800 && cp <= 0xDBFF {
				// High surrogate: combine with a following \uDC00-\uDFFF.
				lo := if i + 6 <= s.len && s[i] == `\\` && s[i + 1] == `u` {
					parse_hex4(s, i + 2)
				} else {
					-1
				}
				if lo >= 0xDC00 && lo <= 0xDFFF {
					cp = 0x10000 + ((cp - 0xD800) << 10) + (lo - 0xDC00)
					i += 6
				} else {
					cp = 0xFFFD
				}
			} else if cp >= 0xDC00 && cp <= 0xDFFF {
				cp = 0xFFFD
			}
			out << utf32_to_str(u32(cp)).bytes()
		} else {
			// Invalid escape: keep it verbatim rather than guess.
			out << u8(92)
			out << e
		}
	}
	return '', false
}

// Return our string value of the first "key" : "value" pair in json
// (arbitrary whitespace around the colon). Occurrences of "key" that are not
// followed by a colon and a string value are skipped. '' when absent.
fn extract_json_string(json string, key string) string {
	needle := '"${key}"'
	mut from := 0
	for from < json.len {
		idx := json.index_after(needle, from) or { return '' }
		mut i := idx + needle.len
		for i < json.len && is_json_ws(json[i]) {
			i++
		}
		if i < json.len && json[i] == `:` {
			i++
			for i < json.len && is_json_ws(json[i]) {
				i++
			}
			if i < json.len && json[i] == `"` {
				val, ok := decode_json_string_at(json, i + 1)
				return if ok { val } else { '' }
			}
		}
		from = idx + 1
	}
	return ''
}

fn handle_sudo_challenge(response_data string, meth string, endpoint string, body string, public_key string, secret_key string) bool {
	challenge_id := extract_json_string(response_data, 'challenge_id')

	// Never read an OTP from piped / redirected stdin.
	if os.is_atty(0) <= 0 {
		eprintln('${red}Error: confirmation required but stdin is not a terminal; re-run interactively${reset}')
		return false
	}

	eprintln('${yellow}Confirmation required. Check your email for a one-time code.${reset}')
	eprint('Enter OTP: ')

	// Read OTP from stdin
	mut otp := ''
	mut buf := []u8{len: 64}
	n := C.read(0, buf.data, buf.len)
	if n > 0 {
		otp = buf[..n].bytestr().trim_space()
	}

	if otp.len == 0 {
		eprintln('${red}Error: Operation cancelled${reset}')
		return false
	}

	// Build sudo headers into a curl -K config (kept off argv)
	mut sudo_cfg := 'header = ' + curl_cfg_quote('X-Sudo-OTP: ' + otp) + '\n'
	if challenge_id != '' {
		sudo_cfg += 'header = ' + curl_cfg_quote('X-Sudo-Challenge: ' + challenge_id) + '\n'
	}

	// Retry with sudo headers
	mut cmd := ''
	if meth == 'DELETE' {
		sig_prefix := signed_shell_prefix('DELETE', endpoint, '', secret_key)
		cmd = sig_prefix + curl_base('DELETE', endpoint, public_key)
	} else if meth == 'POST' {
		sig_prefix := signed_shell_prefix('POST', endpoint, body, secret_key)
		cmd = sig_prefix + curl_base('POST', endpoint, public_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	} else {
		return false
	}

	send_body := if meth == 'POST' { body } else { '' }
	r := curl_capture_cfg(cmd, send_body, sudo_cfg)
	exit_on_payment_rate_error(r)
	if r.status >= 200 && r.status < 300 {
		println('${green}Operation completed successfully${reset}')
		return true
	}
	eprintln('${red}Error: HTTP ${r.status}${reset}')
	if r.body.trim_space() != '' {
		eprintln(r.body.trim_space())
	}
	return false
}

fn exec_curl_delete_with_sudo(endpoint string, public_key string, secret_key string) int {
	sig_prefix := signed_shell_prefix('DELETE', endpoint, '', secret_key)
	cmd := sig_prefix + curl_base('DELETE', endpoint, public_key)
	r := curl_capture(cmd, '')
	exit_on_payment_rate_error(r)
	status := r.status
	response_body := r.body
	if status == 428 {
		if handle_sudo_challenge(response_body, 'DELETE', endpoint, '', public_key, secret_key) {
			return 200
		}
		return 428
	}
	return status
}

fn exec_curl_post_with_sudo(endpoint string, body string, public_key string, secret_key string) int {
	sig_prefix := signed_shell_prefix('POST', endpoint, body, secret_key)
	cmd := sig_prefix + curl_base('POST', endpoint, public_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	r := curl_capture(cmd, body)
	exit_on_payment_rate_error(r)
	status := r.status
	response_body := r.body
	if status == 428 {
		if handle_sudo_challenge(response_body, 'POST', endpoint, body, public_key, secret_key) {
			return 200
		}
		return 428
	}
	return status
}

fn read_env_file(filename string) string {
	content := os.read_file(filename) or {
		eprintln('${red}Error: Cannot read env file: ${filename}${reset}')
		return ''
	}
	return content
}

fn build_env_content(envs []string, env_file string) string {
	mut result := ''

	// Add -e flags
	for env in envs {
		result += env + '\n'
	}

	// Add content from env file
	if env_file != '' {
		file_content := read_env_file(env_file)
		for line in file_content.split('\n') {
			trimmed := line.trim_space()
			if trimmed.len == 0 || trimmed.starts_with('#') {
				continue
			}
			result += trimmed + '\n'
		}
	}

	return result
}

fn exec_curl_put(endpoint string, body string, public_key string, secret_key string) bool {
	sig_prefix := signed_shell_prefix('PUT', endpoint, body, secret_key)
	cmd := sig_prefix + curl_base('PUT', endpoint, public_key) + " -H 'Content-Type: text/plain' --data-binary @BODYFILE"
	r := curl_capture(cmd, body)
	exit_on_payment_rate_error(r)
	if r.exit_code != 0 || r.status < 200 || r.status >= 300 {
		eprintln('${red}Error: HTTP ${r.status}${reset}')
		if r.body.trim_space() != '' {
			eprintln(r.body.trim_space())
		}
		return false
	}
	return true
}

fn service_env_set(service_id string, content string, public_key string, secret_key string) bool {
	require_path_ids([service_id])
	endpoint := '/services/${service_id}/env'
	return exec_curl_put(endpoint, content, public_key, secret_key)
}

fn cmd_service_env(action string, target string, svc_envs []string, svc_env_file string, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	require_path_ids([target])

	match action {
		'status' {
			sig_prefix := signed_shell_prefix('GET', '/services/${target}/env', '', secret_key)
			cmd := sig_prefix + curl_base('GET', '/services/' + target + '/env', pub_key)
			println(exec_curl(cmd))
		}
		'set' {
			if svc_envs.len == 0 && svc_env_file == '' {
				eprintln('${red}Error: No environment variables specified. Use -e KEY=VALUE or --env-file FILE${reset}')
				return
			}
			content := build_env_content(svc_envs, svc_env_file)
			if content.len > max_env_content_size {
				eprintln('${red}Error: Environment content exceeds 64KB limit${reset}')
				return
			}
			if service_env_set(target, content, pub_key, secret_key) {
				println('${green}Vault updated for service ${target}${reset}')
			}
		}
		'export' {
			sig_prefix := signed_shell_prefix('POST', '/services/${target}/env/export', '', secret_key)
			cmd := sig_prefix + curl_base('POST', '/services/' + target + '/env/export', pub_key)
			println(exec_curl(cmd))
		}
		'delete' {
			sig_prefix := signed_shell_prefix('DELETE', '/services/${target}/env', '', secret_key)
			cmd := sig_prefix + curl_base('DELETE', '/services/' + target + '/env', pub_key)
			exec_curl(cmd)
			println('${green}Vault deleted for service ${target}${reset}')
		}
		else {
			eprintln('${red}Error: Unknown env action: ${action}${reset}')
			eprintln('Usage: un service env <status|set|export|delete> <service_id>')
		}
	}
}

// Bare (unquoted) JSON value for key, e.g. a number: "" when absent or null.
fn extract_json_bare(json string, key string) string {
	search := '"${key}":'
	start_idx := json.index(search) or { return '' }
	mut start := start_idx + search.len
	for start < json.len && json[start] == ` ` {
		start++
	}
	mut end := start
	for end < json.len && json[end] != `,` && json[end] != `}` && json[end] != ` ` {
		end++
	}
	v := json[start..end]
	return if v == 'null' { '' } else { v.trim('"') }
}

// Strict browser-launch URL check: http(s) scheme, non-empty host, no
// userinfo, and no whitespace or control bytes anywhere.
fn is_safe_browser_url(url string) bool {
	for c in url.bytes() {
		if c <= 0x20 || c == 0x7f {
			return false
		}
	}
	rest := if url.starts_with('https://') {
		url[8..]
	} else if url.starts_with('http://') {
		url[7..]
	} else {
		return false
	}
	mut end := rest.len
	for i, c in rest.bytes() {
		if c == `/` || c == `?` || c == `#` {
			end = i
			break
		}
	}
	authority := rest[..end]
	if authority.contains('@') {
		return false
	}
	colon := authority.last_index(':') or { -1 }
	host := if colon >= 0 { authority[..colon] } else { authority }
	return host.len > 0
}

// Launch opener with url as a lone argv element (no shell). Returns true
// when the opener was found and exited 0.
fn open_browser_argv(opener string, url string) bool {
	exe := os.find_abs_path_of_executable(opener) or { return false }
	mut p := os.new_process(exe)
	p.set_args([url])
	p.set_redirect_stdio()
	p.run()
	p.wait()
	code := p.code
	p.close()
	return code == 0
}

// Display per CLI_SPEC.md "`un key` output": the API returns no public key, so
// we print ours; expiry derives from valid_through (ms since epoch).
fn cmd_key(buy_credit bool, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()

	// --buy-credit: open our portal's buy credit page
	if buy_credit {
		url := '${portal_base}/buy-credit?key=${pct_encode(pub_key)}'
		if !is_safe_browser_url(url) {
			eprintln('${red}Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)${reset}')
			exit(1)
		}
		println('Opening buy credit page in browser...')
		println("If browser doesn't open, visit: ${url}")
		if !open_browser_argv('xdg-open', url) {
			open_browser_argv('open', url)
		}
		return
	}

	sig_prefix := signed_shell_prefix('POST', '/keys/validate', '', secret_key)
	cmd := sig_prefix + curl_base('POST', '/keys/validate', pub_key)
	res := curl_capture(cmd, '')
	if res.exit_code != 0 || res.status == 0 {
		eprintln('${red}Error: request to ${api_base}/keys/validate failed${reset}')
		exit(1)
	}
	code := res.status.str()
	// Tolerate pretty-printed JSON ("key": value) in the field helpers.
	result := res.body.replace('": ', '":')
	if print_payment_rate_error(res.status, result, res.retry_after) {
		exit(1)
	}

	mut state := 'invalid'
	mut reason := ''
	if code == '200' {
		st := extract_json_string(result, 'status')
		state = if st != '' {
			st
		} else if extract_json_bare(result, 'valid') == 'true' {
			'active'
		} else {
			'invalid'
		}
		reason = 'status ${state}'
	} else if code == '401' {
		reason = extract_json_string(result, 'error')
		if reason == '' {
			reason = 'unauthorized'
		}
		state = match reason {
			':expired', 'expired' { 'expired' }
			':suspended', 'suspended' { 'suspended' }
			else { 'invalid' }
		}
	} else {
		eprintln('${red}Error: HTTP ${code} ${extract_json_string(result, 'error')}${reset}')
		exit(4)
	}

	match state {
		'active' {}
		'expired' {
			println('${red}Expired${reset}')
			println('Public Key: ${pub_key}')
			println('${yellow}To buy credit: Visit ${portal_base}/buy-credit?key=${pub_key}${reset}')
			exit(3)
		}
		'suspended' {
			println('${red}Suspended${reset}')
			println('Public Key: ${pub_key}')
			exit(3)
		}
		else {
			println('${red}Invalid${reset}')
			println('Public Key: ${pub_key}')
			println('Reason: ${reason}')
			exit(3)
		}
	}

	// Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
	tier := extract_json_bare(result, 'tier')
	mut billing := extract_json_string(result, 'billing')
	if billing == '' {
		billing = if tier == '' {
			'N/A'
		} else if tier == '-1' {
			'free'
		} else if tier == '0' {
			'demo'
		} else {
			'credit'
		}
	}
	mut concurrency := extract_json_bare(result, 'concurrency')
	if concurrency == '' {
		concurrency = 'N/A'
	}
	credit := extract_json_string(result, 'credit_balance_usd')
	mut status := extract_json_string(result, 'status')
	if status == '' {
		status = 'N/A'
	}
	mut expires := 'N/A'
	mut remaining := 'N/A'
	vt_str := extract_json_bare(result, 'valid_through')
	if vt_str != '' {
		secs := i64(vt_str.f64()) / 1000
		t := time.unix(secs)
		expires = '${t.year:04d}-${t.month:02d}-${t.day:02d}T${t.hour:02d}:${t.minute:02d}:${t.second:02d}Z'
		left := secs - time.now().unix()
		remaining = if left <= 0 {
			'expired'
		} else {
			'${left / 86400}d ${left % 86400 / 3600}h ${left % 3600 / 60}m'
		}
	}

	println('${green}Valid${reset}')
	println('Public Key: ${pub_key}')
	println('Billing: ${billing}')
	println('Concurrency: ${concurrency}')
	if billing == 'credit' && credit != '' {
		println('Credit: \$' + credit)
	}
	println('Status: ${status}')
	println('Expires: ${expires}')
	println('Time Remaining: ${remaining}')
}

fn cmd_execute(source_file string, envs []string, artifacts bool, out_dir string, network string, vcpu int, target_os string, api_key string, input_files []string, input_files_path []string) {
	lang := detect_language(source_file) or {
		eprintln('${red}Error: ${err}${reset}')
		exit(1)
	}

	code := os.read_file(source_file) or {
		eprintln('${red}Error reading file: ${err}${reset}')
		exit(1)
	}

	mut json := '{"language":"${escape_json(lang)}","code":"${escape_json(code)}"'

	if envs.len > 0 {
		json += ',"env":{'
		mut first_env := true
		for e in envs {
			parts := e.split_nth('=', 2)
			if parts.len == 2 {
				if !first_env {
					json += ','
				}
				first_env = false
				json += '"${escape_json(parts[0])}":"${escape_json(parts[1])}"'
			}
		}
		json += '}'
	}

	if artifacts {
		json += ',"return_artifact":true'
	}
	if network != '' {
		json += ',"network_mode":"${escape_json(network)}"'
	}
	if vcpu != 0 {
		if vcpu < 1 || vcpu > 8 {
			eprintln('${red}Error: --vcpu must be between 1 and 8${reset}')
			exit(1)
		}
		json += ',"vcpu":${vcpu}'
	}
	if target_os != '' {
		json += ',"os":"${escape_json(target_os)}"'
	}
	json += build_input_files_json(input_files, input_files_path)
	json += '}'

	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	sig_prefix := signed_shell_prefix('POST', '/execute', json, secret_key)
	cmd := sig_prefix + curl_base('POST', '/execute', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	response := exec_curl_body(cmd, json)
	// HTTP 202 answers {job_id, status: pending}; poll GET /jobs/:id until done.
	body := resolve_execute_body(response, pub_key, secret_key)
	res := parse_service_exec(body)
	print(res.stdout)
	eprint(res.stderr)
	mut artifact_failures := 0
	if artifacts {
		artifact_failures = save_artifacts(body, out_dir)
	}
	if res.exit_code != 0 {
		exit(clamp_exit_code(res.exit_code))
	}
	if res.status in ['failed', 'timeout', 'cancelled'] {
		eprintln('${red}Error: job ${res.status}${reset}')
		exit(1)
	}
	if artifact_failures > 0 {
		eprintln('${red}Error: ${artifact_failures} artifact(s) could not be saved${reset}')
		exit(1)
	}
}

fn execute_async(language string, code string, pub_key string, secret_key string) string {
	json := '{"language":"${escape_json(language)}","code":"${escape_json(code)}"}'
	sig_prefix := signed_shell_prefix('POST', '/execute/async', json, secret_key)
	cmd := sig_prefix + curl_base('POST', '/execute/async', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	return exec_curl_body(cmd, json)
}

fn get_job(job_id string, pub_key string, secret_key string) !string {
	safe_id := validate_path_id(job_id)!
	path := '/jobs/' + safe_id
	sig_prefix := signed_shell_prefix('GET', path, '', secret_key)
	cmd := sig_prefix + curl_base('GET', path, pub_key)
	return exec_curl(cmd)
}

fn cancel_job(job_id string, pub_key string, secret_key string) !string {
	safe_id := validate_path_id(job_id)!
	path := '/jobs/' + safe_id
	sig_prefix := signed_shell_prefix('DELETE', path, '', secret_key)
	cmd := sig_prefix + curl_base('DELETE', path, pub_key)
	return exec_curl(cmd)
}

struct ArtifactEntry {
	filename       string
	name           string
	content        string
	content_base64 string
}

// Some API responses (job polling, service execute) nest the run payload
// under "result"; we fall back to it when top-level fields are absent.
struct ServiceExecInner {
	stdout    string
	stderr    string
	exit_code int
	artifacts []ArtifactEntry
}

struct ArtifactsResult {
	artifacts []ArtifactEntry
	result    ServiceExecInner
}

// Clamp a remote exit code into 1..255 so e.g. 256 cannot wrap to 0.
fn clamp_exit_code(code int) int {
	return if code > 0 && code < 256 { code } else { 1 }
}

// Strict basename rules for a server-supplied artifact filename: returns ''
// when safe, otherwise our reason for refusing it.
fn artifact_name_error(name string) string {
	if name.len == 0 {
		return 'empty filename'
	}
	if name.len > 255 {
		return 'filename longer than 255 bytes'
	}
	if name == '.' || name == '..' {
		return 'filename is a dot entry'
	}
	if name.contains('/') || name.contains('\\') {
		return 'filename contains a path separator'
	}
	if name[0] == `-` {
		return "filename starts with '-'"
	}
	for c in name.bytes() {
		if c < 0x20 || c == 0x7f {
			return 'filename contains control bytes'
		}
	}
	return ''
}

// Strict standard-alphabet base64 check (base64.decode silently skips bad
// input, so we validate first).
fn is_valid_base64(s string) bool {
	if s.len % 4 != 0 {
		return false
	}
	mut pad := 0
	for i, c in s.bytes() {
		if c == `=` {
			if i < s.len - 2 {
				return false
			}
			pad++
			continue
		}
		if pad > 0 {
			return false
		}
		if !(c.is_letter() || c.is_digit() || c == `+` || c == `/`) {
			return false
		}
	}
	return true
}

// Decode response artifacts (filename + base64 content) into out_dir (cwd
// when empty). Unsafe names, symlinked or non-regular destinations and bad
// base64 are warned about and skipped. Writes are atomic with mode 0700.
// Returns our count of artifacts that could not be saved.
fn save_artifacts(response string, out_dir string) int {
	res := vjson.decode[ArtifactsResult](response) or {
		eprintln('${red}Error: cannot parse artifacts from response${reset}')
		return 1
	}
	arts := if res.artifacts.len > 0 { res.artifacts } else { res.result.artifacts }
	if arts.len == 0 {
		return 0
	}
	dir := if out_dir == '' { '.' } else { out_dir }
	if !os.is_dir(dir) {
		if os.exists(dir) || os.is_link(dir) {
			eprintln('${red}Error: artifact output path is not a directory: ${dir}${reset}')
			return arts.len
		}
		os.mkdir_all(dir) or {
			eprintln('${red}Error: cannot create artifact directory ${dir}: ${err}${reset}')
			return arts.len
		}
	}
	mut failures := 0
	for art in arts {
		name := if art.filename != '' { art.filename } else { art.name }
		why := artifact_name_error(name)
		if why != '' {
			eprintln('${yellow}Warning: skipping unsafe artifact filename "${escape_json(name)}": ${why}${reset}')
			failures++
			continue
		}
		b64 := if art.content_base64 != '' { art.content_base64 } else { art.content }
		if b64 == '' {
			eprintln('${yellow}Warning: skipping artifact ${name}: no content${reset}')
			failures++
			continue
		}
		if !is_valid_base64(b64) {
			eprintln('${yellow}Warning: skipping artifact ${name}: invalid base64${reset}')
			failures++
			continue
		}
		data := base64.decode_str(b64)
		dest := os.join_path(dir, name)
		if os.is_link(dest) {
			eprintln('${yellow}Warning: skipping artifact ${name}: destination is a symlink${reset}')
			failures++
			continue
		}
		if os.exists(dest) && os.inode(dest).typ != .regular {
			eprintln('${yellow}Warning: skipping artifact ${name}: destination is not a regular file${reset}')
			failures++
			continue
		}
		write_private_atomic_mode(dest, data, 0o700) or {
			eprintln('${red}Error: failed saving artifact ${name}: ${err}${reset}')
			failures++
			continue
		}
		eprintln('Saved: ${dest}')
	}
	return failures
}

struct ServiceExecResult {
	job_id    string
	status    string
	stdout    string
	stderr    string
	exit_code int
	err       string @[json: 'error']
	result    ServiceExecInner
}

fn parse_service_exec(body string) ServiceExecResult {
	res := vjson.decode[ServiceExecResult](body) or {
		ServiceExecResult{
			job_id:    extract_json_string(body, 'job_id')
			status:    extract_json_string(body, 'status')
			stdout:    extract_json_string(body, 'stdout')
			stderr:    extract_json_string(body, 'stderr')
			exit_code: extract_json_bare(body, 'exit_code').int()
			err:       extract_json_string(body, 'error')
		}
	}
	return ServiceExecResult{
		job_id:    res.job_id
		status:    res.status
		stdout:    if res.stdout != '' { res.stdout } else { res.result.stdout }
		stderr:    if res.stderr != '' { res.stderr } else { res.result.stderr }
		exit_code: if res.exit_code != 0 { res.exit_code } else { res.result.exit_code }
		err:       res.err
		result:    res.result
	}
}

fn is_safe_job_id(id string) bool {
	if id.len == 0 || id.len > 128 {
		return false
	}
	for c in id.bytes() {
		if !(c.is_letter() || c.is_digit() || c == `_` || c == `-`) {
			return false
		}
	}
	return true
}

const job_poll_max_seconds = i64(900)

// POST /services/:id/execute answers a synchronous run with stdout, but an
// async run (HTTP 202) with only {job_id}. Then we poll GET /jobs/:job_id
// until a terminal status (completed, failed, timeout, cancelled). Exits
// non-zero on an unsafe job id, a non-retryable HTTP error, or when polling
// exceeds job_poll_max_seconds.
fn resolve_service_exec(response string, pub_key string, secret_key string) ServiceExecResult {
	return parse_service_exec(resolve_exec_body(response, pub_key, secret_key, 'service execute'))
}

// POST /execute: same 202 {job_id} handling as resolve_service_exec, but we
// return our raw terminal body so artifacts (and any extra fields) survive.
fn resolve_execute_body(response string, pub_key string, secret_key string) string {
	return resolve_exec_body(response, pub_key, secret_key, 'execute')
}

// Shared by service execute and /execute: returns our response unchanged when
// it already carries stdout (or has no job_id), else polls GET /jobs/:job_id
// until a terminal status and returns that job's raw body.
fn resolve_exec_body(response string, pub_key string, secret_key string, what string) string {
	first := parse_service_exec(response)
	if response.contains('"stdout"') {
		return response
	}
	if first.job_id == '' {
		if first.err != '' {
			eprintln('${red}Error: ${what} failed: ${first.err}${reset}')
			exit(1)
		}
		return response
	}
	if !is_safe_job_id(first.job_id) {
		eprintln('${red}Error: invalid job_id in ${what} response (expected 1-128 chars of A-Z a-z 0-9 _ -)${reset}')
		exit(1)
	}
	path := '/jobs/' + first.job_id
	deadline := time.now().unix() + job_poll_max_seconds
	mut delay_ms := 500
	for {
		sig_prefix := signed_shell_prefix('GET', path, '', secret_key)
		cmd := sig_prefix + curl_base('GET', path, pub_key)
		r := curl_capture(cmd, '')
		exit_on_payment_rate_error(r)
		if r.status >= 200 && r.status < 300 {
			job := parse_service_exec(r.body)
			if job.status in ['completed', 'failed', 'timeout', 'cancelled'] {
				return r.body
			}
		} else if r.status >= 400 && r.status < 500 {
			eprintln('${red}Error: polling job ${first.job_id} failed: HTTP ${r.status}${reset}')
			if r.body.trim_space() != '' {
				eprintln(r.body.trim_space())
			}
			exit(1)
		}
		if time.now().unix() >= deadline {
			eprintln('${red}Error: job ${first.job_id} did not finish within ${job_poll_max_seconds}s; giving up${reset}')
			exit(1)
		}
		time.sleep(delay_ms * time.millisecond)
		delay_ms = if delay_ms * 2 > 5000 { 5000 } else { delay_ms * 2 }
	}
	return response
}

fn cmd_session(list bool, kill string, freeze string, unfreeze string, boost string, unboost string, execute string, command string, shell string, network string, vcpu int, target_os string, tmux bool, screen bool, input_files []string, input_files_path []string, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	require_path_ids([kill, freeze, unfreeze, boost, unboost, execute])

	if list {
		sig_prefix := signed_shell_prefix('GET', '/sessions', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/sessions', pub_key)
		println(exec_curl(cmd))
		return
	}

	if kill != '' {
		sig_prefix := signed_shell_prefix('DELETE', '/sessions/${kill}', '', secret_key)
		cmd := sig_prefix + curl_base('DELETE', '/sessions/' + kill, pub_key)
		exec_curl(cmd)
		println('${green}Session terminated: ${kill}${reset}')
		return
	}

	if freeze != '' {
		body := '{}'
		sig_prefix := signed_shell_prefix('POST', '/sessions/${freeze}/freeze', body, secret_key)
		cmd := sig_prefix + curl_base('POST', '/sessions/' + freeze + '/freeze', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, body)
		println('${green}Session frozen: ${freeze}${reset}')
		return
	}

	if unfreeze != '' {
		body := '{}'
		sig_prefix := signed_shell_prefix('POST', '/sessions/${unfreeze}/unfreeze', body, secret_key)
		cmd := sig_prefix + curl_base('POST', '/sessions/' + unfreeze + '/unfreeze', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, body)
		println('${green}Session unfreezing: ${unfreeze}${reset}')
		return
	}

	if boost != '' {
		if vcpu < 0 || vcpu > 8 {
			eprintln('${red}Error: vCPU must be between 1 and 8${reset}')
			exit(1)
		}
		body := if vcpu > 0 { '{"vcpu":${vcpu}}' } else { '{}' }
		sig_prefix := signed_shell_prefix('POST', '/sessions/${boost}/boost', body, secret_key)
		cmd := sig_prefix + curl_base('POST', '/sessions/' + boost + '/boost', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, body)
		println('${green}Session boosted: ${boost}${reset}')
		return
	}

	if unboost != '' {
		body := '{}'
		sig_prefix := signed_shell_prefix('POST', '/sessions/${unboost}/unboost', body, secret_key)
		cmd := sig_prefix + curl_base('POST', '/sessions/' + unboost + '/unboost', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, body)
		println('${green}Session unboosted: ${unboost}${reset}')
		return
	}

	if execute != '' {
		if command == '' {
			eprintln('${red}Error: --execute requires ID and CMD${reset}')
			exit(1)
		}
		json := '{"language":"bash","code":"${escape_json(command)}"}'
		sig_prefix := signed_shell_prefix('POST', '/sessions/${execute}/execute', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/sessions/' + execute + '/execute', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		res := resolve_service_exec(result, pub_key, secret_key)
		if res.stdout != '' {
			print(res.stdout)
		}
		if res.stderr != '' {
			eprint(res.stderr)
		}
		if res.exit_code != 0 {
			exit(clamp_exit_code(res.exit_code))
		}
		if res.status in ['failed', 'timeout', 'cancelled'] {
			eprintln('${red}Error: job ${res.status}${reset}')
			exit(1)
		}
		return
	}

	sh := if shell != '' { shell } else { 'bash' }
	mut json := '{"shell":"${escape_json(sh)}"'
	if network != '' {
		json += ',"network_mode":"${escape_json(network)}"'
	}
	if vcpu != 0 {
		if vcpu < 1 || vcpu > 8 {
			eprintln('${red}Error: --vcpu must be between 1 and 8${reset}')
			exit(1)
		}
		json += ',"vcpu":${vcpu}'
	}
	if target_os != '' {
		json += ',"os":"${escape_json(target_os)}"'
	}
	if tmux {
		json += ',"multiplexer":"tmux"'
	} else if screen {
		json += ',"multiplexer":"screen"'
	}
	json += build_input_files_json(input_files, input_files_path)
	json += '}'

	println('${yellow}Creating session...${reset}')
	sig_prefix := signed_shell_prefix('POST', '/sessions', json, secret_key)
	cmd := sig_prefix + curl_base('POST', '/sessions', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	println(exec_curl_body(cmd, json))
}

fn update_service_domains(service_id string, action string, domains string, pub_key string, secret_key string) string {
	if action != 'custom_domains' && action != 'add' && action != 'remove' {
		eprintln('${red}Error: invalid domain action \'${action}\' (allowed: custom_domains, add, remove)${reset}')
		exit(1)
	}
	require_path_ids([service_id])
	items := json_domains(domains)
	if (action == 'add' || action == 'remove') && items == '' {
		eprintln('${red}Error: --domains must contain at least one domain${reset}')
		exit(1)
	}
	json := '{"${action}":[${items}]}'
	endpoint := '/services/${service_id}/domains'
	sig_prefix := signed_shell_prefix('PUT', endpoint, json, secret_key)
	cmd := sig_prefix + curl_base('PUT', endpoint, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	return exec_curl_body(cmd, json)
}

fn strict_json_ports(ports string) string {
	if ports.trim_space() == '' {
		eprintln('${red}Error: --ports must be comma-separated port numbers 1-65535 (got \'${ports}\')${reset}')
		exit(1)
	}
	mut out := []string{}
	for raw in ports.split(',') {
		p := raw.trim_space()
		if p == '' || p.len > 5 {
			eprintln('${red}Error: --ports must be comma-separated port numbers 1-65535 (got \'${ports}\')${reset}')
			exit(1)
		}
		for ch in p {
			if !ch.is_digit() {
				eprintln('${red}Error: --ports must be comma-separated port numbers 1-65535 (got \'${ports}\')${reset}')
				exit(1)
			}
		}
		n := p.int()
		if n < 1 || n > 65535 {
			eprintln('${red}Error: --ports must be comma-separated port numbers 1-65535 (got \'${ports}\')${reset}')
			exit(1)
		}
		out << n.str()
	}
	return '[' + out.join(',') + ']'
}

fn build_service_fork_body(name string, ports string, ports_set bool, vcpu int, network string, network_set bool, start int) string {
	if vcpu != 0 && (vcpu < 1 || vcpu > 8) {
		eprintln('${red}Error: --vcpu must be between 1 and 8${reset}')
		exit(1)
	}
	if (network_set || network != '') && network != 'zerotrust' && network != 'semitrusted' {
		eprintln('${red}Error: --network must be zerotrust or semitrusted${reset}')
		exit(1)
	}
	mut fields := []string{}
	if name != '' {
		fields << '"name":"${escape_json(name)}"'
	}
	if ports_set || ports != '' {
		fields << '"ports":${strict_json_ports(ports)}'
	}
	if vcpu > 0 {
		fields << '"vcpu":${vcpu}'
	}
	if network != '' {
		fields << '"network_mode":"${escape_json(network)}"'
	}
	if start == 0 {
		fields << '"start":false'
	} else if start == 1 {
		fields << '"start":true'
	}
	return '{' + fields.join(',') + '}'
}

fn service_fork(service_id string, name string, ports string, vcpu int, network string, start int, pub_key string, secret_key string) string {
	require_path_ids([service_id])
	body := build_service_fork_body(name, ports, false, vcpu, network, false, start)
	endpoint := '/services/${service_id}/fork'
	sig_prefix := signed_shell_prefix('POST', endpoint, body, secret_key)
	cmd := sig_prefix + curl_base('POST', endpoint, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	return exec_curl_body(cmd, body)
}

fn cmd_service_fork(service_id string, name string, ports string, ports_set bool, vcpu int, network string, network_set bool, start int, json_out bool, api_key string) {
	require_path_ids([service_id])
	body := build_service_fork_body(name, ports, ports_set, vcpu, network, network_set, start)
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	endpoint := '/services/${service_id}/fork'
	sig_prefix := signed_shell_prefix('POST', endpoint, body, secret_key)
	cmd := sig_prefix + curl_base('POST', endpoint, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	resp := exec_curl_body(cmd, body)
	if json_out {
		println(resp)
		return
	}
	println('${green}Service forked${reset}')
	mut sid := extract_json_string(resp, 'id')
	if sid == '' {
		sid = extract_json_string(resp, 'service_id')
	}
	if sid != '' {
		println('Service ID: ${sid}')
	}
	fname := extract_json_string(resp, 'name')
	if fname != '' {
		println('Name: ${fname}')
	}
	from := extract_json_string(resp, 'forked_from')
	forked_from := if from != '' { from } else { service_id }
	println('Forked from: ${forked_from}')
	mut st := extract_json_string(resp, 'state')
	if st == '' {
		st = extract_json_string(resp, 'status')
	}
	if st != '' {
		println('State: ${st}')
	}
	url := extract_json_string(resp, 'url')
	if url != '' {
		println('URL: ${url}')
	}
	ms := extract_json_bare(resp, 'fork_ms')
	if ms != '' {
		println('Fork time: ${ms} ms')
	}
}

struct CronEntry {
	schedule    string
	command     string
	next_run_at string
}

struct CronRun {
	started_at  string
	ran_at      string
	at          string
	status      string
	exit_code   int
	duration_ms int
	ms          int
	command     string
}

struct CronState {
	paused          bool
	pause_reason    string
	paused_reason   string
	unattended_runs int
	max_unattended  int
	next_run_at     string
	next_run        string
	entries         []CronEntry
	recent_runs     []CronRun
	runs            []CronRun
}

struct CronWrapper {
	cron            CronState
	paused          bool
	pause_reason    string
	paused_reason   string
	unattended_runs int
	max_unattended  int
	next_run_at     string
	next_run        string
	entries         []CronEntry
	recent_runs     []CronRun
	runs            []CronRun
}

fn validate_max_unattended_v(max_unattended int) {
	if max_unattended >= 0 && (max_unattended < 1 || max_unattended > 100) {
		eprintln('${red}Error: max_unattended must be between 1 and 100 (got ${max_unattended})${reset}')
		exit(1)
	}
}

fn build_cron_set_body(schedule string, command string, max_unattended int) string {
	if schedule == '' || command == '' {
		eprintln('${red}Error: --cron-set needs a non-empty schedule and command${reset}')
		exit(1)
	}
	validate_max_unattended_v(max_unattended)
	mut body := '{"entries":[{"schedule":"${escape_json(schedule)}","command":"${escape_json(command)}"}]'
	if max_unattended >= 1 {
		body += ',"max_unattended":${max_unattended}'
	}
	body += '}'
	return body
}

fn build_cron_sync_body(max_unattended int) string {
	validate_max_unattended_v(max_unattended)
	mut body := '{"sync_crontab":true'
	if max_unattended >= 1 {
		body += ',"max_unattended":${max_unattended}'
	}
	body += '}'
	return body
}

fn service_cron_get(service_id string, pub_key string, secret_key string) string {
	require_path_ids([service_id])
	endpoint := '/services/${service_id}/cron'
	sig_prefix := signed_shell_prefix('GET', endpoint, '', secret_key)
	cmd := sig_prefix + curl_base('GET', endpoint, pub_key)
	return exec_curl(cmd)
}

fn service_cron_set(service_id string, schedule string, command string, max_unattended int, pub_key string, secret_key string) string {
	require_path_ids([service_id])
	body := build_cron_set_body(schedule, command, max_unattended)
	endpoint := '/services/${service_id}/cron'
	sig_prefix := signed_shell_prefix('PUT', endpoint, body, secret_key)
	cmd := sig_prefix + curl_base('PUT', endpoint, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	return exec_curl_body(cmd, body)
}

fn service_cron_sync(service_id string, max_unattended int, pub_key string, secret_key string) string {
	require_path_ids([service_id])
	body := build_cron_sync_body(max_unattended)
	endpoint := '/services/${service_id}/cron'
	sig_prefix := signed_shell_prefix('PUT', endpoint, body, secret_key)
	cmd := sig_prefix + curl_base('PUT', endpoint, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
	return exec_curl_body(cmd, body)
}

fn service_cron_clear(service_id string, pub_key string, secret_key string) string {
	require_path_ids([service_id])
	endpoint := '/services/${service_id}/cron'
	sig_prefix := signed_shell_prefix('DELETE', endpoint, '', secret_key)
	cmd := sig_prefix + curl_base('DELETE', endpoint, pub_key)
	return exec_curl(cmd)
}

fn print_service_cron_state(resp string, service_id string, updated bool) {
	if updated {
		println('${green}Cron updated${reset}')
	}
	w := vjson.decode[CronWrapper](resp) or {
		println('Cron for ${service_id}')
		return
	}
	use_nested := resp.contains('"cron"') && (w.cron.entries.len > 0 || w.cron.next_run_at != '' || w.cron.next_run != '' || w.cron.max_unattended > 0 || w.cron.paused)
	if updated && !use_nested && !resp.contains('"entries"') {
		return
	}
	println('Cron for ${service_id}')
	paused := if use_nested { w.cron.paused } else { w.paused }
	if resp.contains('"paused"') {
		if paused {
			mut why := if use_nested { w.cron.pause_reason } else { w.pause_reason }
			if why == '' {
				why = if use_nested { w.cron.paused_reason } else { w.paused_reason }
			}
			if why != '' {
				println('  Paused: yes (${why})')
			} else {
				println('  Paused: yes')
			}
		} else {
			println('  Paused: no')
		}
	}
	if resp.contains('"unattended_runs"') || resp.contains('"max_unattended"') {
		runs_n := if use_nested { w.cron.unattended_runs } else { w.unattended_runs }
		max_n := if use_nested { w.cron.max_unattended } else { w.max_unattended }
		max_str := if resp.contains('"max_unattended"') && max_n > 0 { '${max_n}' } else { 'N/A' }
		println('  Unattended runs: ${runs_n}/${max_str}')
	}
	mut next_run := if use_nested { w.cron.next_run_at } else { w.next_run_at }
	if next_run == '' {
		next_run = if use_nested { w.cron.next_run } else { w.next_run }
	}
	println('  Next run: ' + if next_run != '' { next_run } else { 'N/A' })
	entries := if use_nested { w.cron.entries } else { w.entries }
	if entries.len > 0 {
		println('  Entries:')
		for e in entries {
			sched := if e.schedule != '' { e.schedule } else { '?' }
			if e.next_run_at != '' {
				println('    ${sched}  ${e.command}   (next ${e.next_run_at})')
			} else {
				println('    ${sched}  ${e.command}')
			}
		}
	} else {
		println('  Entries: none')
	}
	mut recent := if use_nested { w.cron.recent_runs } else { w.recent_runs }
	if recent.len == 0 {
		recent = if use_nested { w.cron.runs } else { w.runs }
	}
	if recent.len > 0 {
		println('  Recent runs:')
		for r in recent {
			mut at := r.started_at
			if at == '' {
				at = r.ran_at
			}
			if at == '' {
				at = r.at
			}
			if at == '' {
				at = '?'
			}
			mut line := '    ${at}'
			if r.status != '' {
				line += '  ${r.status}'
			}
			line += '  exit ${r.exit_code}'
			dur := if r.duration_ms > 0 { r.duration_ms } else { r.ms }
			if dur > 0 {
				line += '  ${dur}ms'
			}
			if r.command != '' {
				line += '  ${r.command}'
			}
			println(line)
		}
	}
}

fn cmd_service_cron_get(service_id string, json_out bool, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	resp := service_cron_get(service_id, pub_key, secret_key)
	if json_out {
		println(resp)
		return
	}
	print_service_cron_state(resp, service_id, false)
}

fn cmd_service_cron_set(service_id string, schedule string, command string, max_unattended int, json_out bool, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	resp := service_cron_set(service_id, schedule, command, max_unattended, pub_key, secret_key)
	if json_out {
		println(resp)
		return
	}
	print_service_cron_state(resp, service_id, true)
}

fn cmd_service_cron_sync(service_id string, max_unattended int, json_out bool, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	resp := service_cron_sync(service_id, max_unattended, pub_key, secret_key)
	if json_out {
		println(resp)
		return
	}
	print_service_cron_state(resp, service_id, true)
}

fn cmd_service_cron_clear(service_id string, json_out bool, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	resp := service_cron_clear(service_id, pub_key, secret_key)
	if json_out {
		println(if resp != '' { resp } else { '{}' })
		return
	}
	println('${green}Cron cleared for ${service_id}${reset}')
}

fn cmd_service(name string, ports string, service_type string, bootstrap string, bootstrap_file string, list bool, info string, logs string, tail string, sleep string, wake string, destroy string, lock_id string, unlock_id string, resize string, redeploy string, execute string, command string, dump_bootstrap string, dump_file string, network string, vcpu int, target_os string, input_files []string, input_files_path []string, svc_envs []string, svc_env_file string, unfreeze_on_demand bool, set_unfreeze_on_demand_id string, set_unfreeze_on_demand_enabled string, show_freeze_page_id string, show_freeze_page_enabled string, api_key string, domains string, add_domain_id string, remove_domain_id string, set_domains_id string, domains_set bool) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	require_path_ids([info, logs, tail, sleep, wake, destroy, lock_id, unlock_id, add_domain_id, remove_domain_id, set_domains_id, resize, redeploy, execute,
		dump_bootstrap, set_unfreeze_on_demand_id, show_freeze_page_id])

	if list {
		sig_prefix := signed_shell_prefix('GET', '/services', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/services', pub_key)
		println(exec_curl(cmd))
		return
	}

	if info != '' {
		sig_prefix := signed_shell_prefix('GET', '/services/${info}', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/services/' + info, pub_key)
		println(exec_curl(cmd))
		return
	}

	if logs != '' {
		sig_prefix := signed_shell_prefix('GET', '/services/${logs}/logs', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/services/' + logs + '/logs?all=true', pub_key)
		print(exec_curl(cmd))
		return
	}

	if tail != '' {
		sig_prefix := signed_shell_prefix('GET', '/services/${tail}/logs', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/services/' + tail + '/logs', pub_key)
		print(exec_curl(cmd))
		return
	}

	if sleep != '' {
		sig_prefix := signed_shell_prefix('POST', '/services/${sleep}/freeze', '', secret_key)
		cmd := sig_prefix + curl_base('POST', '/services/' + sleep + '/freeze', pub_key)
		exec_curl(cmd)
		println('${green}Service frozen: ${sleep}${reset}')
		return
	}

	if wake != '' {
		sig_prefix := signed_shell_prefix('POST', '/services/${wake}/unfreeze', '', secret_key)
		cmd := sig_prefix + curl_base('POST', '/services/' + wake + '/unfreeze', pub_key)
		exec_curl(cmd)
		println('${green}Service unfreezing: ${wake}${reset}')
		return
	}

	if destroy != '' {
		endpoint := '/services/${destroy}'
		status := exec_curl_delete_with_sudo(endpoint, pub_key, secret_key)
		if status >= 200 && status < 300 {
			println('${green}Service destroyed: ${destroy}${reset}')
		} else if status != 428 {
			eprintln('${red}Error: Failed to destroy service${reset}')
			exit(1)
		}
		return
	}

	if lock_id != '' {
		sig_prefix := signed_shell_prefix('POST', '/services/${lock_id}/lock', '', secret_key)
		cmd := sig_prefix + curl_base('POST', '/services/' + lock_id + '/lock', pub_key)
		exec_curl(cmd)
		println('${green}Service locked: ${lock_id}${reset}')
		return
	}

	if unlock_id != '' {
		endpoint := '/services/${unlock_id}/unlock'
		status := exec_curl_post_with_sudo(endpoint, '{}', pub_key, secret_key)
		if status >= 200 && status < 300 {
			println('${green}Service unlocked: ${unlock_id}${reset}')
		} else if status != 428 {
			eprintln('${red}Error: Failed to unlock service${reset}')
			exit(1)
		}
		return
	}

	if add_domain_id != '' {
		if !domains_set {
			eprintln('${red}Error: --domains required with --add-domain${reset}')
			exit(1)
		}
		result := update_service_domains(add_domain_id, 'add', domains, pub_key, secret_key)
		println('${green}Custom domains updated${reset}')
		println(result)
		return
	}

	if remove_domain_id != '' {
		if !domains_set {
			eprintln('${red}Error: --domains required with --remove-domain${reset}')
			exit(1)
		}
		result := update_service_domains(remove_domain_id, 'remove', domains, pub_key, secret_key)
		println('${green}Custom domains updated${reset}')
		println(result)
		return
	}

	if set_domains_id != '' {
		if !domains_set {
			eprintln('${red}Error: --domains required with --set-domains${reset}')
			exit(1)
		}
		result := update_service_domains(set_domains_id, 'custom_domains', domains, pub_key, secret_key)
		println('${green}Custom domains updated${reset}')
		println(result)
		return
	}

	if resize != '' {
		if vcpu < 1 || vcpu > 8 {
			eprintln('${red}Error: --resize requires --vcpu N (1-8)${reset}')
			exit(1)
		}
		json := '{"vcpu":${vcpu}}'
		sig_prefix := signed_shell_prefix('PATCH', '/services/${resize}', json, secret_key)
		cmd := sig_prefix + curl_base('PATCH', '/services/' + resize, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, json)
		ram := vcpu * 2
		println('${green}Service resized to ${vcpu} vCPU, ${ram} GB RAM${reset}')
		return
	}

	if redeploy != '' {
		mut parts := []string{}
		if bootstrap != '' {
			parts << '"bootstrap":"${escape_json(bootstrap)}"'
		}
		if bootstrap_file != '' {
			boot_code := os.read_file(bootstrap_file) or {
				eprintln('${red}Error: Bootstrap file not found: ${bootstrap_file}${reset}')
				exit(1)
			}
			parts << '"bootstrap_content":"${escape_json(boot_code)}"'
		}
		mut json := '{' + parts.join(',')
		files_json := build_input_files_json(input_files, input_files_path)
		if files_json != '' {
			// files_json starts with ','; drop it when it is our first field
			json += if parts.len == 0 { files_json[1..] } else { files_json }
		}
		json += '}'
		sig_prefix := signed_shell_prefix('POST', '/services/${redeploy}/redeploy', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/services/' + redeploy + '/redeploy', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println('${green}Service redeployed: ${redeploy}${reset}')
		println(result)
		return
	}

	if execute != '' {
		json := '{"command":"${escape_json(command)}"}'
		sig_prefix := signed_shell_prefix('POST', '/services/${execute}/execute', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/services/' + execute + '/execute', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		res := resolve_service_exec(result, pub_key, secret_key)
		if res.stdout != '' {
			print(res.stdout)
		}
		if res.stderr != '' {
			eprint(res.stderr)
		}
		if res.exit_code != 0 {
			exit(clamp_exit_code(res.exit_code))
		}
		if res.status in ['failed', 'timeout', 'cancelled'] {
			eprintln('${red}Error: job ${res.status}${reset}')
			exit(1)
		}
		return
	}

	// Handle set_unfreeze_on_demand
	if set_unfreeze_on_demand_id != '' {
		enabled_lower := set_unfreeze_on_demand_enabled.to_lower()
		mut enabled := false
		if enabled_lower == 'true' || enabled_lower == '1' {
			enabled = true
		} else if enabled_lower == 'false' || enabled_lower == '0' {
			enabled = false
		} else {
			eprintln('${red}Error: --set-unfreeze-on-demand requires true or false, got: ${set_unfreeze_on_demand_enabled}${reset}')
			exit(1)
		}
		enabled_str := if enabled { 'true' } else { 'false' }
		json := '{"unfreeze_on_demand":${enabled_str}}'
		sig_prefix := signed_shell_prefix('PATCH', '/services/${set_unfreeze_on_demand_id}', json, secret_key)
		cmd := sig_prefix + curl_base('PATCH', '/services/' + set_unfreeze_on_demand_id, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, json)
		if enabled {
			println('${green}Unfreeze-on-demand enabled for service ${set_unfreeze_on_demand_id}${reset}')
		} else {
			println('${green}Unfreeze-on-demand disabled for service ${set_unfreeze_on_demand_id}${reset}')
		}
		return
	}

	// Handle show_freeze_page
	if show_freeze_page_id != '' {
		json := '{"show_freeze_page":${show_freeze_page_enabled}}'
		sig_prefix := signed_shell_prefix('PATCH', '/services/${show_freeze_page_id}', json, secret_key)
		cmd := sig_prefix + curl_base('PATCH', '/services/' + show_freeze_page_id, pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, json)
		println('${green}Service show_freeze_page set to ${show_freeze_page_enabled}: ${show_freeze_page_id}${reset}')
		return
	}

	if dump_bootstrap != '' {
		eprintln('Fetching bootstrap script from ${dump_bootstrap}...')
		json := '{"command":"cat /tmp/bootstrap.sh"}'
		sig_prefix := signed_shell_prefix('POST', '/services/${dump_bootstrap}/execute', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/services/' + dump_bootstrap + '/execute', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		bootstrap_script := resolve_service_exec(result, pub_key, secret_key).stdout
		if bootstrap_script != '' {
			if dump_file != '' {
				// Refuse symlinks; atomic owner-only 0700 write (executable
				// for us alone, never group/world readable).
				write_private_atomic_mode(dump_file, bootstrap_script, 0o700) or {
					eprintln('${red}Error: Could not write to ${dump_file}: ${err}${reset}')
					exit(1)
				}
				println('Bootstrap saved to ${dump_file}')
			} else {
				print(bootstrap_script)
			}
		} else {
			eprintln('${red}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${reset}')
			exit(1)
		}
		return
	}

	if name != '' {
		mut json := '{"name":"${escape_json(name)}"'
		if ports != '' {
			json += ',"ports":[${json_ports(ports)}]'
		}
		if service_type != '' {
			json += ',"service_type":"${escape_json(service_type)}"'
		}
		if bootstrap != '' {
			json += ',"bootstrap":"${escape_json(bootstrap)}"'
		}
		if bootstrap_file != '' {
			if os.exists(bootstrap_file) {
				boot_code := os.read_file(bootstrap_file) or {
					eprintln('${red}Error: Could not read bootstrap file: ${bootstrap_file}${reset}')
					exit(1)
				}
				json += ',"bootstrap_content":"${escape_json(boot_code)}"'
			} else {
				eprintln('${red}Error: Bootstrap file not found: ${bootstrap_file}${reset}')
				exit(1)
			}
		}
		if network != '' {
			json += ',"network_mode":"${escape_json(network)}"'
		}
		if domains != '' {
			json += ',"custom_domains":[${json_domains(domains)}]'
		}
		if vcpu > 0 {
			json += ',"vcpu":${vcpu}'
		}
		if target_os != '' {
			json += ',"os":"${escape_json(target_os)}"'
		}
		if unfreeze_on_demand {
			json += ',"unfreeze_on_demand":true'
		}
		json += build_input_files_json(input_files, input_files_path)
		json += '}'

		println('${yellow}Creating service...${reset}')
		sig_prefix := signed_shell_prefix('POST', '/services', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/services', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println(result)

		// Auto-set vault if -e or --env-file provided
		if svc_envs.len > 0 || svc_env_file != '' {
			mut service_id := extract_json_string(result, 'service_id')
			if service_id == '' {
				service_id = extract_json_string(result, 'id')
			}
			if service_id != '' {
				env_content := build_env_content(svc_envs, svc_env_file)
				if env_content.len > 0 {
					if service_env_set(service_id, env_content, pub_key, secret_key) {
						println('${green}Vault configured for service ${service_id}${reset}')
					}
				}
			}
		}
		return
	}

	eprintln('${red}Error: Specify --name to create a service${reset}')
	exit(1)
}

// Load a row from an accounts.csv file (format: public_key,secret_key per line).
// Lines starting with '#' and blank lines are skipped. Returns the Nth data row.
fn load_accounts_csv(path string, index int) ?[]string {
	content := os.read_file(path) or { return none }
	lines := content.split('\n')
	mut row := 0
	for raw_line in lines {
		line := raw_line.trim_space()
		if line == '' || line.starts_with('#') {
			continue
		}
		if row == index {
			fields := line.split(',')
			if fields.len < 2 {
				return none
			}
			// Extra columns (e.g. a label) follow the secret
			return [fields[0].trim_space(), fields[1].trim_space()]
		}
		row++
	}
	return none
}

fn get_public_key() string {
	pub_key := os.getenv('UNSANDBOX_PUBLIC_KEY')
	if pub_key != '' {
		return pub_key
	}
	api_key := os.getenv('UNSANDBOX_API_KEY')
	if api_key != '' {
		return api_key
	}
	eprintln('${red}Error: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY environment variable not set${reset}')
	exit(1)
}

// -k KEY overrides our resolved public key; empty falls back to get_public_key.
fn public_key_for(api_key string) string {
	return if api_key != '' { api_key } else { get_public_key() }
}

fn get_secret_key() string {
	sec_key := os.getenv('UNSANDBOX_SECRET_KEY')
	if sec_key != '' {
		return sec_key
	}
	api_key := os.getenv('UNSANDBOX_API_KEY')
	if api_key != '' {
		return api_key
	}
	return ''
}

fn cmd_snapshot(list bool, info string, session string, service string, restore string, delete string, lock_id string, unlock_id string, clone string, clone_type string, name string, ports string, shell string, hot bool, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	require_path_ids([info, session, service, restore, delete, lock_id, unlock_id, clone])

	if list {
		sig_prefix := signed_shell_prefix('GET', '/snapshots', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/snapshots', pub_key)
		println(exec_curl(cmd))
		return
	}

	if info != '' {
		sig_prefix := signed_shell_prefix('GET', '/snapshots/${info}', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/snapshots/' + info, pub_key)
		println(exec_curl(cmd))
		return
	}

	if session != '' {
		mut json := '{'
		mut has_content := false
		if name != '' {
			json += '"name":"${escape_json(name)}"'
			has_content = true
		}
		if hot {
			if has_content { json += ',' }
			json += '"hot":true'
		}
		json += '}'
		sig_prefix := signed_shell_prefix('POST', '/sessions/${session}/snapshot', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/sessions/' + session + '/snapshot', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println('${green}Snapshot created${reset}')
		println(result)
		return
	}

	if service != '' {
		mut json := '{'
		mut has_content := false
		if name != '' {
			json += '"name":"${escape_json(name)}"'
			has_content = true
		}
		if hot {
			if has_content { json += ',' }
			json += '"hot":true'
		}
		json += '}'
		sig_prefix := signed_shell_prefix('POST', '/services/${service}/snapshot', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/services/' + service + '/snapshot', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println('${green}Snapshot created${reset}')
		println(result)
		return
	}

	if restore != '' {
		sig_prefix := signed_shell_prefix('POST', '/snapshots/${restore}/restore', '{}', secret_key)
		cmd := sig_prefix + curl_base('POST', '/snapshots/' + restore + '/restore', pub_key) + " -H 'Content-Type: application/json' -d '{}'"
		result := exec_curl(cmd)
		println('${green}Snapshot restored${reset}')
		println(result)
		return
	}

	if delete != '' {
		endpoint := '/snapshots/${delete}'
		status := exec_curl_delete_with_sudo(endpoint, pub_key, secret_key)
		if status >= 200 && status < 300 {
			println('${green}Snapshot deleted: ${delete}${reset}')
		} else if status != 428 {
			eprintln('${red}Error: Failed to delete snapshot${reset}')
			exit(1)
		}
		return
	}

	if lock_id != '' {
		sig_prefix := signed_shell_prefix('POST', '/snapshots/${lock_id}/lock', '', secret_key)
		cmd := sig_prefix + curl_base('POST', '/snapshots/' + lock_id + '/lock', pub_key)
		exec_curl(cmd)
		println('${green}Snapshot locked: ${lock_id}${reset}')
		return
	}

	if unlock_id != '' {
		endpoint := '/snapshots/${unlock_id}/unlock'
		status := exec_curl_post_with_sudo(endpoint, '{}', pub_key, secret_key)
		if status >= 200 && status < 300 {
			println('${green}Snapshot unlocked: ${unlock_id}${reset}')
		} else if status != 428 {
			eprintln('${red}Error: Failed to unlock snapshot${reset}')
			exit(1)
		}
		return
	}

	if clone != '' {
		ct := if clone_type != '' { clone_type } else { 'session' }
		mut json := '{"type":"${escape_json(ct)}"'
		if name != '' { json += ',"name":"${escape_json(name)}"' }
		if ports != '' { json += ',"ports":[${json_ports(ports)}]' }
		if shell != '' { json += ',"shell":"${escape_json(shell)}"' }
		json += '}'
		sig_prefix := signed_shell_prefix('POST', '/snapshots/${clone}/clone', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/snapshots/' + clone + '/clone', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println('${green}Snapshot cloned${reset}')
		println(result)
		return
	}

	eprintln('${red}Error: No snapshot action specified. Use --list, --info, --session, --service, --restore, --delete, --lock, --unlock, or --clone${reset}')
	exit(1)
}

// ---------------------------------------------------------------------------
// PaaS logs (CLI_SPEC.md "PaaS Logs Command"): GET {portal}/logs/{source}[/stream].
// HMAC covers "ts:GET:/logs/{source}:" (path only), computed in-process. Batch
// fetches go through net.http; streams run curl from an argv list (no shell).
// ---------------------------------------------------------------------------

struct PaasLogsSingle {
	source string
	lines  []string
}

struct PaasLogLine {
	source string
	line   string
}

struct PaasLogsAll {
	sources []string
	lines   []PaasLogLine
}

struct PaasError {
	err string @[json: 'error']
}

fn pct_encode(v string) string {
	mut out := ''
	for c in v.bytes() {
		if c.is_alnum() || c == `-` || c == `_` || c == `.` || c == `~` {
			out += c.ascii_str()
		} else {
			out += '%' + '${c:02X}'
		}
	}
	return out
}

fn add_query(url string, key string, val string) string {
	if val == '' {
		return url
	}
	sep := if url.contains('?') { '&' } else { '?' }
	return '${url}${sep}${key}=${pct_encode(val)}'
}

fn logs_path(source string, stream bool) string {
	src := if source == '' { 'all' } else { source }
	return if stream { '/logs/${src}/stream' } else { '/logs/${src}' }
}

const paas_status_mark = '__UNSB_HTTP_STATUS__'

// Raw portal fetch: (status, body); status 0 = no HTTP response.
fn logs_fetch_raw(source string, lines int, since string, grep string, level string, pub_key string, secret_key string) (int, string) {
	path := logs_path(source, false)
	mut url := '${portal_base}${path}?lines=${lines}'
	url = add_query(url, 'since', since)
	url = add_query(url, 'grep', grep)
	url = add_query(url, 'level', level)
	ts, sig := sign_request('GET', path, '', secret_key)
	mut header := http.new_header()
	header.add_custom('Authorization', 'Bearer ${pub_key}') or {}
	header.add_custom('X-Timestamp', '${ts}') or {}
	header.add_custom('X-Signature', sig) or {}
	header.add_custom('User-Agent', 'un-cli/2.0') or {}
	// http.Request (not FetchConfig) so we can bound socket reads/writes: a
	// stalled portal must not hang `paas logs` forever.
	req := http.Request{
		url:            url
		method:         .get
		header:         header
		allow_redirect: false // never follow: HMAC headers must not leak cross-origin
		read_timeout:   120 * time.second
		write_timeout:  30 * time.second
	}
	resp := req.do() or { return 0, '${err}' }
	return resp.status_code, resp.body
}

// Library-style fetch kept for compatibility; returns the portal's JSON body.
fn logs_fetch(source string, lines int, since string, grep string, pub_key string, secret_key string) string {
	n := if lines > 0 { if lines > 10000 { 10000 } else { lines } } else { 100 }
	_, body := logs_fetch_raw(source, n, since, grep, '', pub_key, secret_key)
	return body
}

fn paas_cursor_path() string {
	home := os.getenv('HOME')
	return if home == '' { '' } else { os.join_path(home, '.unsandbox', 'paas_log_cursor') }
}

// A non-empty --cursor-file wins and never consults HOME; an empty value
// falls back to the default ~/.unsandbox/paas_log_cursor.
fn resolve_paas_cursor_path(cursor_file string) string {
	return if cursor_file != '' { cursor_file } else { paas_cursor_path() }
}

fn read_paas_cursor(cursor_file string) string {
	p := resolve_paas_cursor_path(cursor_file)
	// os.is_link uses lstat: refuse a (possibly dangling) symlinked cursor.
	if p == '' || os.is_link(p) || !os.exists(p) {
		return ''
	}
	data := os.read_file(p) or { return '' }
	ts := data.trim_space().i64()
	if ts <= 0 {
		return ''
	}
	mut ago := time.now().unix() - ts
	if ago < 5 {
		ago = 5
	}
	return '${ago}s'
}

fn write_paas_cursor(cursor_file string) {
	p := resolve_paas_cursor_path(cursor_file)
	if p == '' {
		return
	}
	if cursor_file == '' {
		// Default path only: create/chmod ~/.unsandbox as 0700. A custom
		// --cursor-file never creates or chmods its parent directory.
		dir := os.dir(p)
		if os.is_link(dir) {
			return
		}
		os.mkdir_all(dir, mode: 0o700) or {}
		os.chmod(dir, 0o700) or {}
	}
	write_private_atomic(p, '${time.now().unix()}\n') or {}
}

// Write content to path as 0600, atomically: stage it inside a fresh 0700
// directory beside path (os.mkdir fails if the name already exists, so nobody
// can pre-plant a symlink there), then rename over path. Refuses when path
// itself is a symlink (os.is_link uses lstat, so dangling links count too).
fn write_private_atomic(path string, content string) ! {
	write_private_atomic_mode(path, content, 0o600)!
}

// write_private_atomic with an explicit owner-only mode (e.g. 0o700 for an
// executable script); our temp file gets that mode before our rename.
fn write_private_atomic_mode(path string, content string, mode int) ! {
	if os.is_link(path) {
		return error('refusing to write through symlink: ${path}')
	}
	dir := os.dir(path)
	base := os.file_name(path)
	mut stage := ''
	mut made := false
	// CSPRNG nonce (never a guessable pid / clock value); os.mkdir fails on an
	// existing name, so we retry only on collision, up to 16 attempts.
	for _ in 0 .. 16 {
		nonce := rand.bytes(16) or { return error('cannot read random bytes: ${err}') }
		stage = os.join_path(dir, '.${base}.${nonce.hex()}.tmp')
		os.mkdir(stage, os.MkdirParams{ mode: 0o700 }) or {
			if os.exists(stage) || os.is_link(stage) {
				continue
			}
			return error('cannot create private temp dir ${stage}: ${err}')
		}
		made = true
		break
	}
	if !made {
		return error('cannot create private temp dir beside ${path}')
	}
	defer {
		os.rmdir_all(stage) or {}
	}
	tmp := os.join_path(stage, base)
	mut f := os.open_file(tmp, 'w', 0o600)!
	f.write_string(content) or {
		f.close()
		return err
	}
	f.close()
	os.chmod(tmp, mode)!
	os.rename(tmp, path)!
}

fn print_paas_error(status int, body string) {
	e := vjson.decode[PaasError](body) or { PaasError{} }
	if e.err != '' {
		eprintln('Error: HTTP ${status} — ${e.err}')
	} else {
		eprintln('Error: HTTP ${status}')
	}
}

fn fetch_paas_logs(source string, lines int, since string, grep string, json_out bool, level string, pub_key string, secret_key string, cursor_file string) int {
	status, body := logs_fetch_raw(source, lines, since, grep, level, pub_key, secret_key)
	if status == 0 {
		eprintln('Error: Network error fetching logs: ${body}')
		return 1
	}
	if status != 200 {
		print_paas_error(status, body)
		return 1
	}
	write_paas_cursor(cursor_file)
	if json_out {
		println(body)
		return 0
	}
	if body.contains('"sources"') {
		all := vjson.decode[PaasLogsAll](body) or {
			eprintln('Error: Invalid response format')
			return 1
		}
		for l in all.lines {
			if l.source != '' {
				println('\x1b[36m${l.source:-12s}\x1b[0m ${l.line}')
			} else {
				println(l.line)
			}
		}
	} else {
		one := vjson.decode[PaasLogsSingle](body) or {
			eprintln('Error: Invalid response format')
			return 1
		}
		for l in one.lines {
			println(l)
		}
	}
	return 0
}

// Handle one SSE line; returns true when a log line printed.
fn paas_sse_line(line string, source string) bool {
	if !line.starts_with('data:') {
		return false
	}
	data := line[5..].trim_left(' ')
	if data == '' || data == ':keepalive' {
		return false
	}
	ev := vjson.decode[PaasLogLine](data) or {
		println(data)
		return true
	}
	if ev.line == '' && !data.contains('"line"') {
		println(data)
		return true
	}
	src := if ev.source != '' { ev.source } else { source }
	println('\x1b[36m${src:-12s}\x1b[0m ${ev.line}')
	return true
}

// Follow {portal}/logs/{source}/stream; reconnect (2s doubling to 30s) with since=
// covering the gap and a fresh signature. 401/403 is fatal.
fn stream_paas_logs(source string, grep string, level string, pub_key string, secret_key string) int {
	path := logs_path(source, true)
	mut base := '${portal_base}${path}'
	base = add_query(base, 'grep', grep)
	base = add_query(base, 'level', level)
	curl := os.find_abs_path_of_executable('curl') or {
		eprintln('Error: Stream error: curl not found')
		return 1
	}
	// Auth headers go in a 0600 -K config inside a private 0700 dir (never
	// on curl's argv); our config is unlinked as soon as curl has read it and
	// our whole dir is removed on return.
	dir := make_private_temp_dir('un_v_logs') or {
		eprintln('Error: cannot create temp dir: ${err}')
		return 1
	}
	defer {
		os.rmdir_all(dir) or {}
	}
	cfg_path := os.join_path(dir, 'config')
	eprintln('Streaming ${source} logs... (Ctrl+C to stop)')
	mut delay := 2
	mut last_recv := i64(0)
	mut reconnect := false
	for {
		mut url := base
		if reconnect && last_recv > 0 {
			mut gap := time.now().unix() - last_recv + 5
			if gap < 10 {
				gap = 10
			}
			sep := if url.contains('?') { '&' } else { '?' }
			url = '${url}${sep}since=${gap}s'
		}
		ts, sig := sign_request('GET', path, '', secret_key)
		connected_at := time.now().unix()
		auth_cfg := 'header = ' + curl_cfg_quote('Authorization: Bearer ${pub_key}') + '\n' +
			'header = ' + curl_cfg_quote('X-Timestamp: ${ts}') + '\n' + 'header = ' +
			curl_cfg_quote('X-Signature: ${sig}') + '\n'
		os.rm(cfg_path) or {}
		mut cf := os.open_file(cfg_path, 'w', 0o600) or {
			eprintln('Error: cannot write temp file: ${err}')
			return 1
		}
		cf.write_string(auth_cfg) or {
			cf.close()
			eprintln('Error: cannot write temp file: ${err}')
			return 1
		}
		cf.close()
		mut p := os.new_process(curl)
		p.set_args(['-s', '-N', '--http1.1', '-H', 'Accept: text/event-stream', '-K', cfg_path,
			'-A', 'un-cli/2.0', '-w', '\n${paas_status_mark}%{http_code}\n', url])
		p.set_redirect_stdio()
		p.run()
		mut status := 0
		mut buf := ''
		for {
			chunk := p.stdout_read()
			if chunk == '' {
				if !p.is_alive() {
					break
				}
				continue
			}
			buf += chunk
			// curl parses -K before connecting; drop our secret file now.
			os.rm(cfg_path) or {}
			for {
				nl := buf.index('\n') or { break }
				line := buf[..nl]
				buf = buf[nl + 1..]
				if line.starts_with(paas_status_mark) {
					status = line[paas_status_mark.len..].trim_space().int()
				} else if paas_sse_line(line, source) {
					last_recv = time.now().unix()
				}
			}
		}
		if buf.starts_with(paas_status_mark) {
			status = buf[paas_status_mark.len..].trim_space().int()
		}
		p.wait()
		p.close()
		os.rm(cfg_path) or {}
		if status == 401 || status == 403 {
			eprintln('Error: HTTP ${status} (auth failed)')
			return 1
		}
		if status != 0 && status != 200 && status < 500 {
			eprintln('Error: HTTP ${status}')
			return 1
		}
		if status == 0 && !reconnect && last_recv == 0 {
			eprintln('Error: Stream error: could not connect')
			return 1
		}
		if time.now().unix() - connected_at > 30 {
			delay = 2
		}
		time.sleep(delay * time.second)
		delay = if delay * 2 > 30 { 30 } else { delay * 2 }
		reconnect = true
	}
	return 0
}

fn paas_logs_help() {
	eprintln('Usage: un paas logs [options]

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
  un paas logs                             # last 100 lines from all sources
  un paas logs --api --lines 500           # last 500 API log lines
  un paas logs --portal --grep error       # portal logs matching \'error\'
  un paas logs --pool cammy --since 1h     # cammy pool logs from last hour
  un paas logs -l warning                  # warnings and above from all sources
  un paas logs --follow                    # follow all logs in real-time
  un paas logs --follow -l warning         # follow warnings+ in real-time

Requires a partner API key with log access enabled.')
}

// `un paas logs ...` (args after "logs"); -p/--account resolved by main's first pass.
fn cmd_paas_logs(args []string) int {
	pub_key := get_public_key()
	secret_key := get_secret_key()
	mut source := 'all'
	mut lines := 100
	mut since := ''
	mut grep := ''
	mut level := ''
	mut cursor_file := ''
	mut follow := false
	mut json_out := false
	mut i := 0
	for i < args.len {
		a := args[i]
		has_next := i + 1 < args.len
		if a in ['-p', '-k', '--account'] && has_next {
			i++
		} else if a == '--source' && has_next {
			i++
			source = args[i]
		} else if a == '--all' {
			source = 'all'
		} else if a == '--api' {
			source = 'api'
		} else if a == '--portal' {
			source = 'portal'
		} else if a == '--pool' && has_next {
			i++
			source = 'pool/${args[i]}'
		} else if a in ['--lines', '-n'] && has_next {
			i++
			n := args[i].int()
			lines = if n < 1 { 1 } else if n > 10000 { 10000 } else { n }
		} else if a == '--since' && has_next {
			i++
			since = args[i]
		} else if a == '--grep' && has_next {
			i++
			grep = args[i]
		} else if a in ['--level', '-l'] && has_next {
			i++
			level = args[i]
		} else if a in ['--follow', '-f'] {
			follow = true
		} else if a == '--json' {
			json_out = true
		} else if a == '--cursor-file' && has_next {
			i++
			cursor_file = args[i]
		} else if a.starts_with('--cursor-file=') {
			cursor_file = a['--cursor-file='.len..]
		} else if a in ['-h', '--help'] {
			paas_logs_help()
			return 0
		}
		i++
	}
	if pub_key == '' {
		eprintln('Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key')
		return 1
	}
	if follow {
		return stream_paas_logs(source, grep, level, pub_key, secret_key)
	}
	if since == '' {
		since = read_paas_cursor(cursor_file)
		if since == '' {
			since = '5m'
		}
	}
	return fetch_paas_logs(source, lines, since, grep, json_out, level, pub_key, secret_key,
		cursor_file)
}

// Kept for compatibility with older callers: portal /logs/{source}.
fn cmd_logs(source string, lines int, since string, grep string, follow bool, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	src := if source != '' { source } else { 'all' }
	rc := if follow {
		stream_paas_logs(src, grep, '', pub_key, secret_key)
	} else {
		n := if lines > 0 { if lines > 10000 { 10000 } else { lines } } else { 100 }
		fetch_paas_logs(src, n, if since != '' { since } else { '5m' }, grep, false, '', pub_key, secret_key, '')
	}
	if rc != 0 {
		exit(rc)
	}
}

fn cmd_health() {
	cmd := 'curl -s --connect-timeout 30 --max-time 120 -X GET ' + shell_quote(api_base + '/health')
	result := os.execute(cmd)
	if result.output.contains('"status":"healthy"') || result.output.contains('"ok":true') {
		println('${green}API is healthy${reset}')
	} else {
		println('${red}API may be unhealthy${reset}')
	}
	println(result.output)
}

fn cmd_version() {
	println('un.v version ${sdk_version}')
	println('API: ${api_base}')
	println('Portal: ${portal_base}')
}

fn cmd_image(list bool, list_filter string, info string, delete string, lock_id string, unlock_id string, publish string, source_type string, visibility_id string, visibility_mode string, spawn_id string, clone string, name string, ports string, grant string, revoke string, trusted string, trusted_key string, transfer string, to_key string, description string, api_key string) {
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()
	require_path_ids([info, delete, lock_id, unlock_id, visibility_id, spawn_id, clone, grant,
		revoke, trusted, transfer])

	if list {
		// --owned / --shared / --public narrow our listing to /images/{filter}.
		list_path := if list_filter != '' { '/images/${list_filter}' } else { '/images' }
		sig_prefix := signed_shell_prefix('GET', list_path, '', secret_key)
		cmd := sig_prefix + curl_base('GET', list_path, pub_key)
		println(exec_curl(cmd))
		return
	}

	if info != '' {
		sig_prefix := signed_shell_prefix('GET', '/images/${info}', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/images/' + info, pub_key)
		println(exec_curl(cmd))
		return
	}

	if delete != '' {
		endpoint := '/images/${delete}'
		status := exec_curl_delete_with_sudo(endpoint, pub_key, secret_key)
		if status >= 200 && status < 300 {
			println('${green}Image deleted: ${delete}${reset}')
		} else if status != 428 {
			eprintln('${red}Error: Failed to delete image${reset}')
			exit(1)
		}
		return
	}

	if lock_id != '' {
		sig_prefix := signed_shell_prefix('POST', '/images/${lock_id}/lock', '', secret_key)
		cmd := sig_prefix + curl_base('POST', '/images/' + lock_id + '/lock', pub_key)
		exec_curl(cmd)
		println('${green}Image locked: ${lock_id}${reset}')
		return
	}

	if unlock_id != '' {
		endpoint := '/images/${unlock_id}/unlock'
		status := exec_curl_post_with_sudo(endpoint, '{}', pub_key, secret_key)
		if status >= 200 && status < 300 {
			println('${green}Image unlocked: ${unlock_id}${reset}')
		} else if status != 428 {
			eprintln('${red}Error: Failed to unlock image${reset}')
			exit(1)
		}
		return
	}

	if publish != '' {
		if source_type == '' {
			eprintln('${red}Error: --publish requires --source-type (service or snapshot)${reset}')
			exit(1)
		}
		mut json := '{"source_type":"${escape_json(source_type)}","source_id":"${escape_json(publish)}"'
		if name != '' {
			json += ',"name":"${escape_json(name)}"'
		}
		if description != '' {
			json += ',"description":"${escape_json(description)}"'
		}
		json += '}'
		sig_prefix := signed_shell_prefix('POST', '/images', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/images', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println(result)
		return
	}

	if visibility_id != '' {
		if visibility_mode == '' {
			eprintln('${red}Error: --visibility requires a mode (private, unlisted, or public)${reset}')
			exit(1)
		}
		json := '{"visibility":"${escape_json(visibility_mode)}"}'
		sig_prefix := signed_shell_prefix('POST', '/images/${visibility_id}/visibility', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/images/' + visibility_id + '/visibility', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, json)
		println('${green}Image visibility set to ${visibility_mode}: ${visibility_id}${reset}')
		return
	}

	if spawn_id != '' {
		mut fields := []string{}
		if name != '' {
			fields << '"name":"${escape_json(name)}"'
		}
		if ports != '' {
			fields << '"ports":[${json_ports(ports)}]'
		}
		json := '{' + fields.join(',') + '}'
		sig_prefix := signed_shell_prefix('POST', '/images/${spawn_id}/spawn', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/images/' + spawn_id + '/spawn', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println(result)
		return
	}

	if clone != '' {
		mut fields := []string{}
		if name != '' {
			fields << '"name":"${escape_json(name)}"'
		}
		if description != '' {
			fields << '"description":"${escape_json(description)}"'
		}
		json := '{' + fields.join(',') + '}'
		sig_prefix := signed_shell_prefix('POST', '/images/${clone}/clone', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/images/' + clone + '/clone', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		result := exec_curl_body(cmd, json)
		println(result)
		return
	}

	if grant != '' {
		if trusted_key == '' {
			eprintln('${red}Error: --grant requires --trusted-key${reset}')
			exit(1)
		}
		json := '{"api_key":"${escape_json(trusted_key)}"}'
		sig_prefix := signed_shell_prefix('POST', '/images/${grant}/grant', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/images/' + grant + '/grant', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, json)
		println('${green}Access granted to ${trusted_key}${reset}')
		return
	}

	if revoke != '' {
		if trusted_key == '' {
			eprintln('${red}Error: --revoke requires --trusted-key${reset}')
			exit(1)
		}
		json := '{"api_key":"${escape_json(trusted_key)}"}'
		sig_prefix := signed_shell_prefix('POST', '/images/${revoke}/revoke', json, secret_key)
		cmd := sig_prefix + curl_base('POST', '/images/' + revoke + '/revoke', pub_key) + " -H 'Content-Type: application/json' --data-binary @BODYFILE"
		exec_curl_body(cmd, json)
		println('${green}Access revoked from ${trusted_key}${reset}')
		return
	}

	if trusted != '' {
		sig_prefix := signed_shell_prefix('GET', '/images/${trusted}/trusted', '', secret_key)
		cmd := sig_prefix + curl_base('GET', '/images/' + trusted + '/trusted', pub_key)
		println(exec_curl(cmd))
		return
	}

	if transfer != '' {
		if to_key == '' {
			eprintln('${red}Error: --transfer requires --to-key${reset}')
			exit(1)
		}
		json := '{"to_api_key":"${escape_json(to_key)}"}'
		endpoint := '/images/${transfer}/transfer'
		status := exec_curl_post_with_sudo(endpoint, json, pub_key, secret_key)
		if status >= 200 && status < 300 {
			println('${green}Image transferred to ${to_key}${reset}')
		} else if status != 428 {
			eprintln('${red}Error: Failed to transfer image${reset}')
			exit(1)
		}
		return
	}

	eprintln('${red}Error: No image action specified. Use --list, --info, --delete, --publish, --grant, --revoke, --trusted, --transfer, etc.${reset}')
	exit(1)
}

fn get_languages_cache_path() string {
	home := os.getenv('HOME')
	cache_dir := '${home}/.unsandbox'
	if !os.exists(cache_dir) {
		os.mkdir(cache_dir, os.MkdirParams{ mode: 0o700 }) or {}
	}
	return '${cache_dir}/languages.json'
}

fn get_cached_languages() ?[]string {
	cache_path := get_languages_cache_path()
	// Never follow a planted symlink (is_link uses lstat).
	if os.is_link(cache_path) || !os.exists(cache_path) {
		return none
	}

	content := os.read_file(cache_path) or { return none }

	// Extract timestamp
	timestamp_str := extract_json_string(content, 'timestamp')
	if timestamp_str == '' {
		return none
	}

	// Parse timestamp (it's stored as a number, not a string)
	// Look for "timestamp": followed by digits
	ts_search := '"timestamp":'
	ts_idx := content.index(ts_search) or { return none }
	ts_start := ts_idx + ts_search.len
	mut ts_end := ts_start
	for ts_end < content.len && (content[ts_end].is_digit() || content[ts_end] == ` `) {
		ts_end++
	}
	timestamp_num := content[ts_start..ts_end].trim_space()
	cache_time := timestamp_num.i64()

	// Get current time
	current_time_cmd := 'date +%s'
	current_time_result := os.execute(current_time_cmd)
	current_time := current_time_result.output.trim_space().i64()

	// Check if cache is still valid
	if current_time - cache_time >= languages_cache_ttl {
		return none
	}

	// Extract languages array
	start_idx := content.index('"languages":[') or { return none }
	arr_start := content.index_after('[', start_idx) or { -1 }
	if arr_start < 0 {
		return none
	}
	arr_end := content.index_after(']', arr_start) or { -1 }
	if arr_end < 0 {
		return none
	}

	arr_content := content[arr_start + 1..arr_end]
	mut languages := []string{}
	for item in arr_content.split(',') {
		lang := item.trim_space().trim('"')
		if lang.len > 0 {
			languages << lang
		}
	}

	return languages
}

fn save_languages_cache(languages []string) {
	cache_path := get_languages_cache_path()

	// Get current timestamp
	timestamp_cmd := 'date +%s'
	timestamp_result := os.execute(timestamp_cmd)
	timestamp := timestamp_result.output.trim_space()

	// Build JSON array
	mut lang_json := '['
	for i, lang in languages {
		if i > 0 {
			lang_json += ','
		}
		lang_json += '"${escape_json(lang)}"'
	}
	lang_json += ']'

	cache_content := '{"languages":${lang_json},"timestamp":${timestamp.i64()}}'
	// Refuses symlinks; atomic 0600 temp-file + rename in our cache dir.
	write_private_atomic(cache_path, cache_content) or {}
}

fn cmd_languages(json_output bool, api_key string) {
	// Check cache first
	if languages := get_cached_languages() {
		if json_output {
			mut lang_json := '['
			for i, lang in languages {
				if i > 0 {
					lang_json += ','
				}
				lang_json += '"${escape_json(lang)}"'
			}
			lang_json += ']'
			println(lang_json)
		} else {
			for lang in languages {
				println(lang)
			}
		}
		return
	}

	// Fetch from API
	pub_key := public_key_for(api_key)
	secret_key := get_secret_key()

	sig_prefix := signed_shell_prefix('GET', '/languages', '', secret_key)
	cmd := sig_prefix + curl_base('GET', '/languages', pub_key)
	result := exec_curl(cmd)

	// Parse and cache the languages
	start_idx := result.index('"languages":[') or {
		println(result)
		return
	}
	arr_start := result.index_after('[', start_idx) or { -1 }
	if arr_start < 0 {
		println(result)
		return
	}
	arr_end := result.index_after(']', arr_start) or { -1 }
	if arr_end < 0 {
		println(result)
		return
	}

	// Extract languages for caching
	arr_content := result[arr_start + 1..arr_end]
	mut languages := []string{}
	for item in arr_content.split(',') {
		lang := item.trim_space().trim('"')
		if lang.len > 0 {
			languages << lang
		}
	}

	// Save to cache
	if languages.len > 0 {
		save_languages_cache(languages)
	}

	if json_output {
		println(result[arr_start..arr_end + 1])
	} else {
		for lang in languages {
			println(lang)
		}
	}
}

// The accounts.csv the credentials came from, or '' (flags / env vars).
// Mirrors resolve_credentials' tiers; call before main injects env vars.
fn credentials_csv_path(account_index int, explicit_pub_key string) string {
	home := os.getenv('HOME')
	// Skip our home CSV when HOME is unset/empty (never fall back to '.')
	mut candidates := []string{}
	if home != '' {
		candidates << home + '/.unsandbox/accounts.csv'
	}
	candidates << 'accounts.csv'
	mut row := account_index
	if row < 0 {
		if explicit_pub_key != '' || os.getenv('UNSANDBOX_PUBLIC_KEY') != ''
			|| os.getenv('UNSANDBOX_API_KEY') != '' {
			return ''
		}
		env_acct := os.getenv('UNSANDBOX_ACCOUNT')
		row = if env_acct != '' && env_acct.int() >= 0 { env_acct.int() } else { 0 }
	}
	for path in candidates {
		if creds := load_accounts_csv(path, row) {
			_ = creds
			return path
		}
	}
	return ''
}

// Replace the secret on the line whose first field is public_key. Every other
// line, field, comment and the order stay as they are. Temp file (0600) + rename.
fn rewrite_accounts_csv(path string, public_key string, new_secret string) bool {
	content := os.read_file(path) or { return false }
	mut lines := content.split('\n')
	mut changed := false
	for i, line in lines {
		stripped := line.trim_space()
		if stripped == '' || stripped.starts_with('#') {
			continue
		}
		mut fields := line.split(',')
		if fields.len >= 2 && fields[0].trim_space() == public_key {
			fields[1] = new_secret
			lines[i] = fields.join(',')
			changed = true
			break
		}
	}
	if !changed {
		return false
	}
	write_private_atomic(path, lines.join('\n')) or { return false }
	return true
}

struct RotateResponse {
	secret       string
	challenge_id string
	err_code     string
	message      string
	body         string // raw response body
	retry_after  int    // Retry-After header seconds (0 when absent)
}

// String value of "field" in a flat JSON object, tolerating whitespace around ':'.
fn json_string_field(body string, field string) string {
	key := '"${field}"'
	mut pos := 0
	for {
		k := body.index_after(key, pos) or { return '' }
		mut i := k + key.len
		for i < body.len && body[i].is_space() {
			i++
		}
		if i < body.len && body[i] == `:` {
			i++
			for i < body.len && body[i].is_space() {
				i++
			}
			if i >= body.len || body[i] != `"` {
				return ''
			}
			i++
			mut value := []u8{}
			for i < body.len && body[i] != `"` {
				if body[i] == `\\` && i + 1 < body.len {
					i++
				}
				value << body[i]
				i++
			}
			return value.bytestr()
		}
		pos = k + 1
	}
	return ''
}

// POST /keys/self/rotate-secret, body {}; HMAC computed in-process, fresh per call.
// Exits 4 on a transport failure.
fn post_rotate_secret(pub_key string, secret_key string, otp string, challenge string) (int, RotateResponse) {
	path := '/keys/self/rotate-secret'
	body := '{}'
	ts := time.now().unix()
	message := '${ts}:POST:${path}:${body}'
	signature := hmac.new(secret_key.bytes(), message.bytes(), sha256.sum, sha256.block_size).hex()
	mut header := http.new_header()
	header.add_custom('Authorization', 'Bearer ${strip_header_ctl(pub_key)}') or {}
	header.add_custom('X-Timestamp', '${ts}') or {}
	header.add_custom('X-Signature', signature) or {}
	header.add_custom('Content-Type', 'application/json') or {}
	if otp != '' {
		header.add_custom('X-Sudo-OTP', strip_header_ctl(otp)) or {}
		header.add_custom('X-Sudo-Challenge', strip_header_ctl(challenge)) or {}
	}
	resp := http.fetch(http.FetchConfig{
		url:            '${api_base}${path}'
		method:         .post
		header:         header
		data:           body
		allow_redirect: false // never follow: HMAC headers must not leak cross-origin
	}) or {
		eprintln('Error: ${err}')
		exit(4)
	}
	parsed := RotateResponse{
		secret:       json_string_field(resp.body, 'secret')
		challenge_id: json_string_field(resp.body, 'challenge_id')
		err_code:     json_string_field(resp.body, 'error')
		message:      json_string_field(resp.body, 'message')
		body:         resp.body
		retry_after:  (resp.header.get_custom('Retry-After') or { '' }).trim_space().int()
	}
	return resp.status_code, parsed
}

// un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
fn cmd_key_rotate(otp_flag string, creds_csv string) {
	pub_key := get_public_key()
	secret_key := get_secret_key()
	home := os.getenv('HOME')
	if home == '' {
		eprintln('Error: HOME is not set; cannot store our rotation challenge in ~/.unsandbox')
		exit(2)
	}
	unsandbox_dir := home + '/.unsandbox'
	challenge_file := '${unsandbox_dir}/rotate-${sha256.hexhash(pub_key)[..16]}.challenge'

	mut status := 0
	mut data := RotateResponse{}
	if otp_flag != '' {
		saved := os.read_file(challenge_file) or {
			eprintln('Error: no rotation in progress; run: un key --rotate')
			exit(2)
		}
		status, data = post_rotate_secret(pub_key, secret_key, otp_flag.trim_space(), saved.trim_space())
		// Spent on success, gone on 404/410; kept on 400/401/403/429/5xx so a
		// mistyped code or a rate limit can be retried.
		if (status >= 200 && status < 300) || status == 404 || status == 410 {
			os.rm(challenge_file) or {}
		}
	} else {
		status, data = post_rotate_secret(pub_key, secret_key, '', '')
		if status == 428 {
			challenge := data.challenge_id
			if os.is_atty(0) > 0 {
				eprintln('One-time code emailed to the key owner.')
				eprint('Code: ')
				otp := os.get_line().trim_space()
				if otp == '' {
					eprintln('Error: cancelled')
					exit(1)
				}
				status, data = post_rotate_secret(pub_key, secret_key, otp, challenge)
			} else {
				os.mkdir_all(unsandbox_dir, mode: 0o700) or {
					eprintln('Error: ${err}')
					exit(1)
				}
				write_private_atomic(challenge_file, challenge) or {
					eprintln('Error: ${err}')
					exit(1)
				}
				println('One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE')
				return
			}
		}
	}

	if status != 200 {
		if status == 403 && data.err_code == 'email_required' {
			eprintln('Error: this key has no email; add one or use POST /keys/recover')
			exit(3)
		}
		if status == 401 {
			eprintln('Error: authentication failed')
			exit(3)
		}
		if print_payment_rate_error(status, data.body.replace('": ', '":'), data.retry_after) {
			exit(4)
		}
		msg := if data.message != '' {
			data.message
		} else if data.err_code != '' {
			data.err_code
		} else {
			'HTTP ${status}'
		}
		eprintln('Error: ${msg}')
		exit(4)
	}
	if data.secret == '' {
		eprintln('Error: API returned no secret')
		exit(4)
	}

	if creds_csv != '' && rewrite_accounts_csv(creds_csv, pub_key, data.secret) {
		println('Secret rotated. Updated ${creds_csv} (public key ${pub_key}).')
	} else {
		println('New secret (shown once, store it now): ${data.secret}')
		println('Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.')
	}
}

fn resolve_credentials(account_index int, explicit_pub_key string) (string, string) {
	if account_index >= 0 {
		// --account N: load from ~/.unsandbox/accounts.csv, bypassing env vars
		home := os.getenv('HOME')
		// Skip our home CSV when HOME is unset/empty (never fall back to '.')
		if home != '' {
			if creds := load_accounts_csv(home + '/.unsandbox/accounts.csv', account_index) {
				pk := if explicit_pub_key != '' { explicit_pub_key } else { creds[0] }
				return pk, creds[1]
			}
		}
		// fall back to ./accounts.csv
		if creds := load_accounts_csv('accounts.csv', account_index) {
			pk := if explicit_pub_key != '' { explicit_pub_key } else { creds[0] }
			return pk, creds[1]
		}
		return explicit_pub_key, ''
	}

	mut pub_key := if explicit_pub_key != '' { explicit_pub_key } else { os.getenv('UNSANDBOX_PUBLIC_KEY') }
	mut sec_key := os.getenv('UNSANDBOX_SECRET_KEY')

	if pub_key == '' {
		api_key := os.getenv('UNSANDBOX_API_KEY')
		if api_key != '' {
			pub_key = api_key
		}
	}

	// Try UNSANDBOX_ACCOUNT env var to pick a row
	mut env_account := -1
	env_acct := os.getenv('UNSANDBOX_ACCOUNT')
	if env_acct != '' {
		env_account = env_acct.int()
	}

	if pub_key == '' {
		home := os.getenv('HOME')
		row := if env_account >= 0 { env_account } else { 0 }
		// Skip our home CSV when HOME is unset/empty (never fall back to '.')
		if home != '' {
			if creds := load_accounts_csv(home + '/.unsandbox/accounts.csv', row) {
				pub_key = creds[0]
				sec_key = creds[1]
			}
		}
		if pub_key == '' {
			if creds2 := load_accounts_csv('accounts.csv', row) {
				pub_key = creds2[0]
				sec_key = creds2[1]
			}
		}
	}

	if pub_key == '' {
		eprintln('${red}Error: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY environment variable not set${reset}')
		exit(1)
	}
	return pub_key, sec_key
}

// Remove the global --os OS / --os=OS flag from args (any position) and validate it
// before any request is made. Returns remaining args and target OS ('' when not given:
// field omitted, API default linux). Exits non-zero on a missing or invalid value.
fn extract_os_flag(argv []string) ([]string, string) {
	mut out := []string{}
	mut target_os := ''
	mut i := 0
	for i < argv.len {
		mut val := ''
		if i > 0 && argv[i] == '--os' {
			if i + 1 >= argv.len {
				eprintln('Error: --os requires a value: linux or freebsd')
				exit(1)
			}
			i++
			val = argv[i]
		} else if i > 0 && argv[i].starts_with('--os=') {
			val = argv[i][5..]
		} else {
			out << argv[i]
			i++
			continue
		}
		match val.to_lower() {
			'linux', 'freebsd' { target_os = val.to_lower() }
			else {
				eprintln("Error: invalid --os '${val}' (expected linux or freebsd)")
				exit(1)
			}
		}
		i++
	}
	return out, target_os
}

fn require_arg(args []string, i int, flag string) string {
	if i + 1 >= args.len {
		eprintln('${red}Error: ${flag} requires a value${reset}')
		exit(1)
	}
	return args[i + 1]
}

fn parse_vcpu_arg(raw string) int {
	if raw.len == 0 {
		eprintln('${red}Error: --vcpu must be an integer between 1 and 8${reset}')
		exit(1)
	}
	for ch in raw {
		if ch < `0` || ch > `9` {
			eprintln('${red}Error: --vcpu must be an integer between 1 and 8, got: ${raw}${reset}')
			exit(1)
		}
	}
	trimmed := raw.trim_left('0')
	if trimmed.len == 0 || trimmed.len > 1 {
		eprintln('${red}Error: --vcpu must be between 1 and 8, got: ${raw}${reset}')
		exit(1)
	}
	v := trimmed.int()
	if v < 1 || v > 8 {
		eprintln('${red}Error: --vcpu must be between 1 and 8, got: ${raw}${reset}')
		exit(1)
	}
	return v
}

fn parse_max_unattended_arg(raw string) int {
	if raw.len == 0 {
		eprintln("${red}Error: --max-unattended must be an integer between 1 and 100 (got '')${reset}")
		exit(1)
	}
	for ch in raw {
		if ch < `0` || ch > `9` {
			eprintln("${red}Error: --max-unattended must be an integer between 1 and 100 (got '${raw}')${reset}")
			exit(1)
		}
	}
	trimmed := raw.trim_left('0')
	if trimmed.len == 0 || trimmed.len > 3 {
		eprintln("${red}Error: --max-unattended must be an integer between 1 and 100 (got '${raw}')${reset}")
		exit(1)
	}
	v := trimmed.int()
	if v < 1 || v > 100 {
		eprintln("${red}Error: --max-unattended must be an integer between 1 and 100 (got '${raw}')${reset}")
		exit(1)
	}
	return v
}

fn main() {
	raw_args, target_os := extract_os_flag(os.args)
	mut args := raw_args.clone()
	// First pass: strip --account N / --account=N and scan for -p flag
	mut account_index := -1
	mut explicit_pub_key := ''
	mut filtered_args := []string{}
	if args.len > 0 {
		filtered_args << args[0]
	}
	for i := 1; i < args.len; i++ {
		if args[i] == '--account' || args[i].starts_with('--account=') {
			val := if args[i] == '--account' {
				require_arg(args, i, '--account')
			} else {
				args[i][10..]
			}
			if val.len == 0 {
				eprintln('${red}Error: --account requires a non-negative integer${reset}')
				exit(1)
			}
			for ch in val {
				if ch < `0` || ch > `9` {
					eprintln('${red}Error: --account requires a non-negative integer, got: ${val}${reset}')
					exit(1)
				}
			}
			parsed := val.int()
			if parsed < 0 {
				eprintln('${red}Error: --account requires a non-negative integer, got: ${val}${reset}')
				exit(1)
			}
			account_index = parsed
			if args[i] == '--account' {
				i++
			}
		} else if args[i] == '-p' && i + 1 < args.len {
			explicit_pub_key = args[i + 1]
			filtered_args << args[i]
			filtered_args << args[i + 1]
			i++
		} else {
			filtered_args << args[i]
		}
	}
	args = filtered_args

	if args.len < 2 {
		eprintln('Usage: ${args[0]} [options] <source_file>')
		eprintln('       ${args[0]} session [options]')
		eprintln('       ${args[0]} service [options]')
		eprintln('       ${args[0]} service env <action> <service_id> [options]')
		eprintln('       ${args[0]} image [options]')
		eprintln('       ${args[0]} key [--buy-credit]    (buy credit)')
		eprintln('       ${args[0]} key --rotate [--otp CODE]')
		eprintln('       ${args[0]} languages [--json]')
		eprintln('')
		eprintln('Global options:')
		eprintln('  --os OS                   Target OS: linux (default) or freebsd (execute, session, service)')
		eprintln('')
		eprintln('Vault commands:')
		eprintln('  service env status <id>   Check vault status')
		eprintln('  service env set <id>      Set vault (-e KEY=VAL or --env-file FILE)')
		eprintln('  service env export <id>   Export vault contents')
		eprintln('  service env delete <id>   Delete vault')
		eprintln('')
		eprintln('Service domain commands:')
		eprintln('  service --add-domain ID --domains D     Add custom domains')
		eprintln('  service --remove-domain ID --domains D  Remove custom domains')
		eprintln('  service --set-domains ID --domains D    Replace all custom domains')
		eprintln('  service --show-freeze-page ID           Show freeze page when frozen')
		eprintln('  service --no-show-freeze-page ID        Hide freeze page when frozen')
		eprintln('  service --auto-unfreeze ID              Enable auto-unfreeze on HTTP request')
		eprintln('  service --no-auto-unfreeze ID           Disable auto-unfreeze on HTTP request')
		eprintln('  service --fork ID [--name N] [--ports P] [-v N] [-n MODE] [--no-start] [--json]  Fork a service')
		eprintln('  service --cron ID [--json]               Show cron entries and run state')
		eprintln('  service --cron-set ID "SCHED" "CMD" [--max-unattended N] [--json]  Set cron entry')
		eprintln('  service --cron-sync ID [--max-unattended N] [--json]               Sync /etc/crontabs/root')
		eprintln('  service --cron-clear ID [--json]         Remove all cron entries')
		eprintln('')
		eprintln('Image commands:')
		eprintln('  image --list              List all images')
		eprintln('  image --owned             List images we own')
		eprintln('  image --shared            List images shared with us')
		eprintln('  image --public            List public images')
		eprintln('  image --info ID           Get image details')
		eprintln('  image --delete ID         Delete an image')
		eprintln('  image --lock ID           Lock image to prevent deletion')
		eprintln('  image --unlock ID         Unlock image')
		eprintln('  image --publish ID --source-type TYPE  Publish from service/snapshot')
		eprintln('  image --visibility ID MODE  Set visibility (private/unlisted/public)')
		eprintln('  image --spawn ID --name NAME  Spawn service from image')
		eprintln('  image --clone ID --name NAME  Clone an image')
		eprintln('  --description TEXT        Description for published or cloned image')
		exit(1)
	}

	// Pre-validate service --fork / --cron* / --no-start / --max-unattended before credential resolution
	if args[1] == 'service' {
		mut pre_fork := ''
		mut pre_no_start := false
		mut pre_cron := ''
		mut pre_cron_set := false
		mut pre_cron_set_id := ''
		mut pre_cron_sched := ''
		mut pre_cron_cmd := ''
		mut pre_cron_sync := ''
		mut pre_cron_clear := ''
		mut pre_max_u := -1
		mut pre_max_u_set := false
		mut pre_ports := ''
		mut pre_ports_set := false
		mut pre_net := ''
		mut pre_net_set := false
		mut pre_vcpu := 0
		mut pi := 2
		for pi < args.len {
			a := args[pi]
			if a == '--fork' {
				if pi + 1 >= args.len || args[pi + 1].len == 0 || args[pi + 1].starts_with('-') {
					eprintln('${red}Error: --fork requires a service ID${reset}')
					exit(1)
				}
				pi++
				pre_fork = args[pi]
			} else if a.starts_with('--fork=') {
				val := a['--fork='.len..]
				if val.len == 0 {
					eprintln('${red}Error: --fork requires a service ID${reset}')
					exit(1)
				}
				pre_fork = val
			} else if a == '--no-start' {
				pre_no_start = true
			} else if a == '--cron' {
				if pi + 1 >= args.len || args[pi + 1].len == 0 || args[pi + 1].starts_with('-') {
					eprintln('${red}Error: --cron requires a service ID${reset}')
					exit(1)
				}
				pi++
				pre_cron = args[pi]
			} else if a.starts_with('--cron=') {
				val := a['--cron='.len..]
				if val.len == 0 {
					eprintln('${red}Error: --cron requires a service ID${reset}')
					exit(1)
				}
				pre_cron = val
			} else if a == '--cron-set' {
				if pi + 3 >= args.len {
					eprintln('${red}Error: usage: un service --cron-set ID "SCHEDULE" "COMMAND" [--max-unattended N]${reset}')
					exit(1)
				}
				pre_cron_set = true
				pre_cron_set_id = args[pi + 1]
				pre_cron_sched = args[pi + 2]
				pre_cron_cmd = args[pi + 3]
				pi += 3
			} else if a == '--cron-sync' {
				if pi + 1 >= args.len || args[pi + 1].len == 0 || args[pi + 1].starts_with('-') {
					eprintln('${red}Error: --cron-sync requires a service ID${reset}')
					exit(1)
				}
				pi++
				pre_cron_sync = args[pi]
			} else if a.starts_with('--cron-sync=') {
				val := a['--cron-sync='.len..]
				if val.len == 0 {
					eprintln('${red}Error: --cron-sync requires a service ID${reset}')
					exit(1)
				}
				pre_cron_sync = val
			} else if a == '--cron-clear' {
				if pi + 1 >= args.len || args[pi + 1].len == 0 || args[pi + 1].starts_with('-') {
					eprintln('${red}Error: --cron-clear requires a service ID${reset}')
					exit(1)
				}
				pi++
				pre_cron_clear = args[pi]
			} else if a.starts_with('--cron-clear=') {
				val := a['--cron-clear='.len..]
				if val.len == 0 {
					eprintln('${red}Error: --cron-clear requires a service ID${reset}')
					exit(1)
				}
				pre_cron_clear = val
			} else if a == '--max-unattended' {
				if pi + 1 >= args.len {
					eprintln("${red}Error: --max-unattended must be an integer between 1 and 100 (got '')${reset}")
					exit(1)
				}
				pi++
				pre_max_u = parse_max_unattended_arg(args[pi])
				pre_max_u_set = true
			} else if a.starts_with('--max-unattended=') {
				pre_max_u = parse_max_unattended_arg(a['--max-unattended='.len..])
				pre_max_u_set = true
			} else if a == '--ports' {
				pre_ports = require_arg(args, pi, '--ports')
				pre_ports_set = true
				pi++
			} else if a.starts_with('--ports=') {
				pre_ports = a['--ports='.len..]
				pre_ports_set = true
			} else if a == '-n' || a == '--network' {
				pre_net = require_arg(args, pi, a)
				pre_net_set = true
				pi++
			} else if a.starts_with('--network=') {
				pre_net = a['--network='.len..]
				pre_net_set = true
			} else if a == '-v' || a == '--vcpu' {
				pre_vcpu = parse_vcpu_arg(require_arg(args, pi, a))
				pi++
			} else if a.starts_with('--vcpu=') {
				pre_vcpu = parse_vcpu_arg(a['--vcpu='.len..])
			}
			pi++
		}
		mut pre_actions := 0
		if pre_fork != '' {
			pre_actions++
		}
		if pre_cron != '' {
			pre_actions++
		}
		if pre_cron_set {
			pre_actions++
		}
		if pre_cron_sync != '' {
			pre_actions++
		}
		if pre_cron_clear != '' {
			pre_actions++
		}
		if pre_actions > 1 {
			eprintln('${red}Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear${reset}')
			exit(1)
		}
		if pre_max_u_set && !pre_cron_set && pre_cron_sync == '' {
			eprintln('${red}Error: --max-unattended applies to --cron-set or --cron-sync${reset}')
			exit(1)
		}
		if pre_no_start && pre_fork == '' {
			eprintln('${red}Error: --no-start applies to --fork${reset}')
			exit(1)
		}
		if pre_fork != '' {
			require_path_ids([pre_fork])
			build_service_fork_body('', pre_ports, pre_ports_set, pre_vcpu, pre_net, pre_net_set, if pre_no_start { 0 } else { -1 })
		}
		if pre_cron != '' {
			require_path_ids([pre_cron])
		}
		if pre_cron_set {
			require_path_ids([pre_cron_set_id])
			build_cron_set_body(pre_cron_sched, pre_cron_cmd, pre_max_u)
		}
		if pre_cron_sync != '' {
			require_path_ids([pre_cron_sync])
			build_cron_sync_body(pre_max_u)
		}
		if pre_cron_clear != '' {
			require_path_ids([pre_cron_clear])
		}
	}

	creds_csv := credentials_csv_path(account_index, explicit_pub_key)
	pub_key, sec_key := resolve_credentials(account_index, explicit_pub_key)
	// Inject resolved credentials into env so get_public_key/get_secret_key pick them up
	os.setenv('UNSANDBOX_PUBLIC_KEY', pub_key, true)
	os.setenv('UNSANDBOX_SECRET_KEY', sec_key, true)
	mut api_key := pub_key

	if args[1] == 'session' {
		mut list := false
		mut kill := ''
		mut freeze := ''
		mut unfreeze := ''
		mut boost := ''
		mut unboost := ''
		mut execute := ''
		mut command := ''
		mut shell := ''
		mut network := ''
		mut vcpu := 0
		mut tmux := false
		mut screen := false
		mut snapshot_id := ''
		mut snapshot_name := ''
		mut hot := false

		mut input_files := []string{}
		mut input_files_path := []string{}
		mut i := 2
		for i < args.len {
			match args[i] {
				'--list' { list = true }
				'--kill' {
					kill = require_arg(args, i, '--kill')
					i++
				}
				'--freeze' {
					if i + 1 >= args.len || args[i + 1] == '' || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --freeze requires a session ID${reset}')
						exit(1)
					}
					i++
					freeze = args[i]
				}
				'--unfreeze' {
					if i + 1 >= args.len || args[i + 1] == '' || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --unfreeze requires a session ID${reset}')
						exit(1)
					}
					i++
					unfreeze = args[i]
				}
				'--boost' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --boost requires a session ID${reset}')
						exit(1)
					}
					i++
					boost = args[i]
				}
				'--unboost' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --unboost requires a session ID${reset}')
						exit(1)
					}
					i++
					unboost = args[i]
				}
				'--execute' {
					if i + 1 >= args.len || args[i + 1] == '' || args[i + 1] == '--command' {
						eprintln('${red}Error: --execute requires ID and CMD${reset}')
						exit(1)
					}
					i++
					execute = args[i]
					if i + 1 < args.len {
						if args[i + 1] == '--command' {
							i++
							if i + 1 >= args.len {
								eprintln('${red}Error: --command requires a value${reset}')
								exit(1)
							}
							i++
							command = args[i]
						} else if !args[i + 1].starts_with('-') {
							i++
							command = args[i]
						}
					}
				}
				'--command' {
					command = require_arg(args, i, '--command')
					i++
				}
				'--shell' {
					shell = require_arg(args, i, '--shell')
					i++
				}
				'-n', '--network' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --network requires a value${reset}')
						exit(1)
					}
					i++
					network = args[i]
				}
				'-v', '--vcpu' {
					vcpu = parse_vcpu_arg(require_arg(args, i, args[i]))
					i++
				}
				'--tmux' { tmux = true }
				'--screen' { screen = true }
				'--snapshot' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --snapshot requires a session ID${reset}')
						exit(1)
					}
					i++
					snapshot_id = args[i]
				}
				'--snapshot-name' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --snapshot-name requires a value${reset}')
						exit(1)
					}
					i++
					snapshot_name = args[i]
				}
				'--hot' { hot = true }
				'-k' {
					i++
					if i < args.len {
						kv := args[i]
						if sec_key == '' {
							api_key = kv
						}
					}
				}
				'-p' {
					i++  // already handled in first pass
				}
				'--account' {
					i++  // already handled in first pass
				}
				'-f', '--file' {
					f := require_arg(args, i, args[i])
					i++
					if os.exists(f) {
						input_files << f
					} else {
						eprintln('Error: File not found: ${f}')
						exit(1)
					}
				}
				'-F', '--file-path' {
					f := require_arg(args, i, args[i])
					i++
					if os.exists(f) {
						input_files_path << f
					} else {
						eprintln('Error: File not found: ${f}')
						exit(1)
					}
				}
				else {}
			}
			i++
		}

		if snapshot_id != '' {
			cmd_snapshot(false, '', snapshot_id, '', '', '', '', '', '', '', snapshot_name, '', '', hot, api_key)
			return
		}

		cmd_session(list, kill, freeze, unfreeze, boost, unboost, execute, command, shell, network, vcpu, target_os, tmux, screen, input_files, input_files_path, api_key)
		return
	}

	if args[1] == 'service' {
		mut name := ''
		mut ports := ''
		mut service_type := ''
		mut bootstrap := ''
		mut bootstrap_file := ''
		mut list := false
		mut info := ''
		mut logs := ''
		mut tail := ''
		mut sleep := ''
		mut wake := ''
		mut destroy := ''
		mut lock_id := ''
		mut unlock_id := ''
		mut resize := ''
		mut redeploy := ''
		mut execute := ''
		mut command := ''
		mut dump_bootstrap := ''
		mut dump_file := ''
		mut network := ''
		mut vcpu := 0
		mut input_files := []string{}
		mut input_files_path := []string{}
		mut svc_envs := []string{}
		mut svc_env_file := ''
		mut env_action := ''
		mut env_target := ''
		mut unfreeze_on_demand := false
		mut set_unfreeze_on_demand_id := ''
		mut set_unfreeze_on_demand_enabled := ''
		mut show_freeze_page_id := ''
		mut show_freeze_page_enabled := ''
		mut fork_id := ''
		mut no_start := false
		mut cron_id := ''
		mut do_cron_set := false
		mut cron_set_id := ''
		mut cron_schedule := ''
		mut cron_command := ''
		mut cron_sync_id := ''
		mut cron_clear_id := ''
		mut max_unattended := -1
		mut max_unattended_set := false
		mut service_json := false
		mut ports_set := false
		mut network_set := false
		mut domains := ''
		mut domains_set := false
		mut add_domain_id := ''
		mut remove_domain_id := ''
		mut set_domains_id := ''
		mut snapshot_id := ''
		mut snapshot_name := ''
		mut hot := false

		mut i := 2
		for i < args.len {
			match args[i] {
				'--domains' {
					domains = require_arg(args, i, '--domains')
					domains_set = true
					i++
				}
				'env' {
					// service env <action> <service_id>
					if i + 2 >= args.len {
						eprintln('${red}Error: service env requires <action> <service_id>${reset}')
						exit(1)
					}
					env_action = args[i + 1]
					env_target = args[i + 2]
					i += 2
				}
				'--name' {
					name = require_arg(args, i, '--name')
					i++
				}
				'--ports' {
					ports = require_arg(args, i, '--ports')
					ports_set = true
					i++
				}
				'--fork' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --fork requires a service ID${reset}')
						exit(1)
					}
					fork_id = args[i + 1]
					i++
				}
				'--no-start' { no_start = true }
				'--cron' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --cron requires a service ID${reset}')
						exit(1)
					}
					cron_id = args[i + 1]
					i++
				}
				'--cron-set' {
					if i + 3 >= args.len {
						eprintln('${red}Error: usage: un service --cron-set ID "SCHEDULE" "COMMAND" [--max-unattended N]${reset}')
						exit(1)
					}
					do_cron_set = true
					cron_set_id = args[i + 1]
					cron_schedule = args[i + 2]
					cron_command = args[i + 3]
					i += 3
				}
				'--cron-sync' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --cron-sync requires a service ID${reset}')
						exit(1)
					}
					cron_sync_id = args[i + 1]
					i++
				}
				'--cron-clear' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --cron-clear requires a service ID${reset}')
						exit(1)
					}
					cron_clear_id = args[i + 1]
					i++
				}
				'--max-unattended' {
					if i + 1 >= args.len {
						eprintln("${red}Error: --max-unattended must be an integer between 1 and 100 (got '')${reset}")
						exit(1)
					}
					max_unattended = parse_max_unattended_arg(args[i + 1])
					max_unattended_set = true
					i++
				}
				'--json' { service_json = true }
				'--type' {
					service_type = require_arg(args, i, '--type')
					i++
				}
				'--bootstrap' {
					bootstrap = require_arg(args, i, '--bootstrap')
					i++
				}
				'--bootstrap-file' {
					bootstrap_file = require_arg(args, i, '--bootstrap-file')
					i++
				}
				'--list' { list = true }
				'--info' {
					info = require_arg(args, i, '--info')
					i++
				}
				'--logs' {
					logs = require_arg(args, i, '--logs')
					i++
				}
				'--tail' {
					tail = require_arg(args, i, '--tail')
					i++
				}
				'--freeze' {
					sleep = require_arg(args, i, '--freeze')
					i++
				}
				'--unfreeze' {
					wake = require_arg(args, i, '--unfreeze')
					i++
				}
				'--destroy' {
					destroy = require_arg(args, i, '--destroy')
					i++
				}
				'--lock' {
					lock_id = require_arg(args, i, '--lock')
					i++
				}
				'--unlock' {
					unlock_id = require_arg(args, i, '--unlock')
					i++
				}
				'--add-domain' {
					add_domain_id = require_arg(args, i, '--add-domain')
					if add_domain_id == '' {
						eprintln('${red}Error: --add-domain requires a service ID${reset}')
						exit(1)
					}
					i++
				}
				'--remove-domain' {
					remove_domain_id = require_arg(args, i, '--remove-domain')
					if remove_domain_id == '' {
						eprintln('${red}Error: --remove-domain requires a service ID${reset}')
						exit(1)
					}
					i++
				}
				'--set-domains' {
					set_domains_id = require_arg(args, i, '--set-domains')
					if set_domains_id == '' {
						eprintln('${red}Error: --set-domains requires a service ID${reset}')
						exit(1)
					}
					i++
				}
				'--resize' {
					resize = require_arg(args, i, '--resize')
					i++
				}
				'--redeploy' {
					redeploy = require_arg(args, i, '--redeploy')
					i++
				}
				'--execute' {
					execute = require_arg(args, i, '--execute')
					i++
				}
				'--command' {
					command = require_arg(args, i, '--command')
					i++
				}
				'--dump-bootstrap' {
					dump_bootstrap = require_arg(args, i, '--dump-bootstrap')
					i++
				}
				'--dump-file' {
					dump_file = require_arg(args, i, '--dump-file')
					i++
				}
				'-e', '--env' {
					svc_envs << require_arg(args, i, args[i])
					i++
				}
				'--env-file' {
					svc_env_file = require_arg(args, i, '--env-file')
					i++
				}
				'--unfreeze-on-demand' { unfreeze_on_demand = true }
				'--set-unfreeze-on-demand' {
					if i + 2 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') || args[i + 2].len == 0 {
						eprintln('${red}Error: --set-unfreeze-on-demand requires <service_id> <true|false>${reset}')
						exit(1)
					}
					set_unfreeze_on_demand_id = args[i + 1]
					set_unfreeze_on_demand_enabled = args[i + 2]
					i += 2
				}
				'--show-freeze-page' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --show-freeze-page requires a service ID${reset}')
						exit(1)
					}
					show_freeze_page_id = args[i + 1]
					show_freeze_page_enabled = 'true'
					i++
				}
				'--no-show-freeze-page' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --no-show-freeze-page requires a service ID${reset}')
						exit(1)
					}
					show_freeze_page_id = args[i + 1]
					show_freeze_page_enabled = 'false'
					i++
				}
				'--auto-unfreeze' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --auto-unfreeze requires a service ID${reset}')
						exit(1)
					}
					set_unfreeze_on_demand_id = args[i + 1]
					set_unfreeze_on_demand_enabled = 'true'
					i++
				}
				'--no-auto-unfreeze' {
					if i + 1 >= args.len || args[i + 1].len == 0 || args[i + 1].starts_with('-') {
						eprintln('${red}Error: --no-auto-unfreeze requires a service ID${reset}')
						exit(1)
					}
					set_unfreeze_on_demand_id = args[i + 1]
					set_unfreeze_on_demand_enabled = 'false'
					i++
				}
				'-n', '--network' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --network requires a value${reset}')
						exit(1)
					}
					i++
					network = args[i]
					network_set = true
				}
				'-v', '--vcpu' {
					vcpu = parse_vcpu_arg(require_arg(args, i, args[i]))
					i++
				}
				'--snapshot' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --snapshot requires a service ID${reset}')
						exit(1)
					}
					i++
					snapshot_id = args[i]
				}
				'--snapshot-name' {
					if i + 1 >= args.len {
						eprintln('${red}Error: --snapshot-name requires a value${reset}')
						exit(1)
					}
					i++
					snapshot_name = args[i]
				}
				'--hot' { hot = true }
				'-k' {
					i++
					if i < args.len {
						kv := args[i]
						if sec_key == '' {
							api_key = kv
						}
					}
				}
				'-p' {
					i++  // already handled in first pass
				}
				'--account' {
					i++  // already handled in first pass
				}
				'-f', '--file' {
					f := require_arg(args, i, args[i])
					i++
					if os.exists(f) {
						input_files << f
					} else {
						eprintln('Error: File not found: ${f}')
						exit(1)
					}
				}
				'-F', '--file-path' {
					f := require_arg(args, i, args[i])
					i++
					if os.exists(f) {
						input_files_path << f
					} else {
						eprintln('Error: File not found: ${f}')
						exit(1)
					}
				}
				else {
					if args[i].starts_with('--fork=') {
						val := args[i]['--fork='.len..]
						if val.len == 0 {
							eprintln('${red}Error: --fork requires a service ID${reset}')
							exit(1)
						}
						fork_id = val
					} else if args[i].starts_with('--cron=') {
						val := args[i]['--cron='.len..]
						if val.len == 0 {
							eprintln('${red}Error: --cron requires a service ID${reset}')
							exit(1)
						}
						cron_id = val
					} else if args[i].starts_with('--cron-sync=') {
						val := args[i]['--cron-sync='.len..]
						if val.len == 0 {
							eprintln('${red}Error: --cron-sync requires a service ID${reset}')
							exit(1)
						}
						cron_sync_id = val
					} else if args[i].starts_with('--cron-clear=') {
						val := args[i]['--cron-clear='.len..]
						if val.len == 0 {
							eprintln('${red}Error: --cron-clear requires a service ID${reset}')
							exit(1)
						}
						cron_clear_id = val
					} else if args[i].starts_with('--max-unattended=') {
						max_unattended = parse_max_unattended_arg(args[i]['--max-unattended='.len..])
						max_unattended_set = true
					} else if args[i].starts_with('--ports=') {
						ports = args[i]['--ports='.len..]
						ports_set = true
					} else if args[i].starts_with('--network=') {
						network = args[i]['--network='.len..]
						network_set = true
					} else if args[i].starts_with('--vcpu=') {
						vcpu = parse_vcpu_arg(args[i]['--vcpu='.len..])
					}
				}
			}
			i++
		}

		// Handle env subcommand
		if env_action != '' && env_target != '' {
			cmd_service_env(env_action, env_target, svc_envs, svc_env_file, api_key)
			return
		}

		mut fork_cron_actions := 0
		if fork_id != '' {
			fork_cron_actions++
		}
		if cron_id != '' {
			fork_cron_actions++
		}
		if do_cron_set {
			fork_cron_actions++
		}
		if cron_sync_id != '' {
			fork_cron_actions++
		}
		if cron_clear_id != '' {
			fork_cron_actions++
		}
		if fork_cron_actions > 1 {
			eprintln('${red}Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear${reset}')
			exit(1)
		}
		if max_unattended_set && !do_cron_set && cron_sync_id == '' {
			eprintln('${red}Error: --max-unattended applies to --cron-set or --cron-sync${reset}')
			exit(1)
		}
		if no_start && fork_id == '' {
			eprintln('${red}Error: --no-start applies to --fork${reset}')
			exit(1)
		}
		if fork_id != '' {
			cmd_service_fork(fork_id, name, ports, ports_set, vcpu, network, network_set, if no_start { 0 } else { -1 }, service_json, api_key)
			return
		}
		if cron_id != '' {
			cmd_service_cron_get(cron_id, service_json, api_key)
			return
		}
		if do_cron_set {
			cmd_service_cron_set(cron_set_id, cron_schedule, cron_command, max_unattended, service_json, api_key)
			return
		}
		if cron_sync_id != '' {
			cmd_service_cron_sync(cron_sync_id, max_unattended, service_json, api_key)
			return
		}
		if cron_clear_id != '' {
			cmd_service_cron_clear(cron_clear_id, service_json, api_key)
			return
		}

		if snapshot_id != '' {
			cmd_snapshot(false, '', '', snapshot_id, '', '', '', '', '', '', snapshot_name, '', '', hot, api_key)
			return
		}

		cmd_service(name, ports, service_type, bootstrap, bootstrap_file, list, info, logs, tail, sleep, wake, destroy, lock_id, unlock_id, resize, redeploy, execute, command, dump_bootstrap, dump_file, network,
			vcpu, target_os, input_files, input_files_path, svc_envs, svc_env_file, unfreeze_on_demand, set_unfreeze_on_demand_id, set_unfreeze_on_demand_enabled, show_freeze_page_id, show_freeze_page_enabled, api_key, domains, add_domain_id, remove_domain_id, set_domains_id, domains_set)
		return
	}

	if args[1] == 'key' {
		mut buy_credit := false
		mut rotate := false
		mut otp_flag := ''

		mut i := 2
		for i < args.len {
			match args[i] {
				'--buy-credit' { buy_credit = true }
				'--rotate' { rotate = true }
				'--otp' {
					i++
					if i < args.len {
						otp_flag = args[i]
					}
				}
				'-k' {
					i++
					if i < args.len {
						kv := args[i]
						if sec_key == '' {
							api_key = kv
						}
					}
				}
				'-p' {
					i++  // already handled in first pass
				}
				'--account' {
					i++  // already handled in first pass
				}
				else {}
			}
			i++
		}

		if rotate {
			cmd_key_rotate(otp_flag, creds_csv)
			return
		}
		cmd_key(buy_credit, api_key)
		return
	}

	if args[1] == 'languages' {
		mut json_output := false

		mut i := 2
		for i < args.len {
			match args[i] {
				'--json' { json_output = true }
				'-k' {
					i++
					if i < args.len {
						kv := args[i]
						if sec_key == '' {
							api_key = kv
						}
					}
				}
				'-p' {
					i++  // already handled in first pass
				}
				'--account' {
					i++  // already handled in first pass
				}
				else {}
			}
			i++
		}

		cmd_languages(json_output, api_key)
		return
	}

	if args[1] == 'image' {
		mut list := false
		mut info := ''
		mut delete := ''
		mut lock_id := ''
		mut unlock_id := ''
		mut publish := ''
		mut source_type := ''
		mut visibility_id := ''
		mut visibility_mode := ''
		mut spawn_id := ''
		mut clone := ''
		mut name := ''
		mut ports := ''
		mut grant := ''
		mut revoke := ''
		mut trusted := ''
		mut trusted_key := ''
		mut transfer := ''
		mut to_key := ''
		mut list_filter := ''
		mut description := ''

		mut i := 2
		for i < args.len {
			match args[i] {
				'--list', '-l' { list = true }
				'--owned' {
					list = true
					list_filter = 'owned'
				}
				'--shared' {
					list = true
					list_filter = 'shared'
				}
				'--public' {
					list = true
					list_filter = 'public'
				}
				'--description' {
					i++
					if i < args.len {
						description = args[i]
					}
				}
				'--info' {
					info = require_arg(args, i, '--info')
					i++
				}
				'--delete' {
					delete = require_arg(args, i, '--delete')
					i++
				}
				'--lock' {
					lock_id = require_arg(args, i, '--lock')
					i++
				}
				'--unlock' {
					unlock_id = require_arg(args, i, '--unlock')
					i++
				}
				'--publish' {
					publish = require_arg(args, i, '--publish')
					i++
				}
				'--source-type' {
					source_type = require_arg(args, i, '--source-type')
					i++
				}
				'--visibility' {
					if i + 2 >= args.len {
						eprintln('${red}Error: --visibility requires <id> <mode>${reset}')
						exit(1)
					}
					visibility_id = args[i + 1]
					visibility_mode = args[i + 2]
					i += 2
				}
				'--spawn' {
					spawn_id = require_arg(args, i, '--spawn')
					i++
				}
				'--clone' {
					clone = require_arg(args, i, '--clone')
					i++
				}
				'--name' {
					name = require_arg(args, i, '--name')
					i++
				}
				'--ports' {
					ports = require_arg(args, i, '--ports')
					i++
				}
				'--grant' {
					grant = require_arg(args, i, '--grant')
					i++
				}
				'--revoke' {
					revoke = require_arg(args, i, '--revoke')
					i++
				}
				'--trusted' {
					trusted = require_arg(args, i, '--trusted')
					i++
				}
				'--trusted-key' {
					trusted_key = require_arg(args, i, '--trusted-key')
					i++
				}
				'--transfer' {
					transfer = require_arg(args, i, '--transfer')
					i++
				}
				'--to-key' {
					to_key = require_arg(args, i, '--to-key')
					i++
				}
				'-k' {
					i++
					if i < args.len {
						kv := args[i]
						if sec_key == '' {
							api_key = kv
						}
					}
				}
				'-p' {
					i++  // already handled in first pass
				}
				'--account' {
					i++  // already handled in first pass
				}
				else {}
			}
			i++
		}

		cmd_image(list, list_filter, info, delete, lock_id, unlock_id, publish, source_type, visibility_id, visibility_mode, spawn_id, clone, name, ports, grant, revoke, trusted, trusted_key, transfer, to_key, description, api_key)
		return
	}

	if args[1] == 'snapshot' {
		mut list := false
		mut info := ''
		mut session := ''
		mut service := ''
		mut restore := ''
		mut delete := ''
		mut lock_id := ''
		mut unlock_id := ''
		mut clone := ''
		mut clone_type := ''
		mut name := ''
		mut ports := ''
		mut shell := ''
		mut hot := false

		mut i := 2
		for i < args.len {
			match args[i] {
				'--list', '-l' { list = true }
				'--info' { info = require_arg(args, i, '--info'); i++ }
				'--session' { session = require_arg(args, i, '--session'); i++ }
				'--service' { service = require_arg(args, i, '--service'); i++ }
				'--restore' { restore = require_arg(args, i, '--restore'); i++ }
				'--delete' { delete = require_arg(args, i, '--delete'); i++ }
				'--lock' { lock_id = require_arg(args, i, '--lock'); i++ }
				'--unlock' { unlock_id = require_arg(args, i, '--unlock'); i++ }
				'--clone' { clone = require_arg(args, i, '--clone'); i++ }
				'--type', '--clone-type' { clone_type = require_arg(args, i, args[i]); i++ }
				'--name' { name = require_arg(args, i, '--name'); i++ }
				'--ports' { ports = require_arg(args, i, '--ports'); i++ }
				'--shell', '-s' { shell = require_arg(args, i, args[i]); i++ }
				'--hot' { hot = true }
				'-k' {
					i++
					if i < args.len {
						kv := args[i]
						if sec_key == '' {
							api_key = kv
						}
					}
				}
				'-p' { i++  /* already handled in first pass */ }
				'--account' { i++  /* already handled in first pass */ }
				else {}
			}
			i++
		}

		cmd_snapshot(list, info, session, service, restore, delete, lock_id, unlock_id, clone, clone_type, name, ports, shell, hot, api_key)
		return
	}

	if args[1] == 'paas' {
		if args.len < 3 {
			eprintln('Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun \'un paas <command> -h\' for help on a specific command.')
			exit(1)
		}
		if args[2] != 'logs' {
			eprintln('Error: Unknown paas command \'${args[2]}\'\nRun \'un paas\' for available commands.')
			exit(1)
		}
		exit(cmd_paas_logs(args[3..]))
	}

	if args[1] == 'logs' {
		// Alias for `paas logs`
		exit(cmd_paas_logs(args[2..]))
	}

	if args[1] == 'health' {
		cmd_health()
		return
	}

	if args[1] == 'version' {
		cmd_version()
		return
	}

	// Execute mode
	mut envs := []string{}
	mut input_files := []string{}
	mut input_files_path := []string{}
	mut artifacts := false
	mut out_dir := ''
	mut network := ''
	mut source_file := ''
	mut vcpu := 0

	mut i := 1
	for i < args.len {
		match args[i] {
			'-e', '--env' {
				envs << require_arg(args, i, args[i])
				i++
			}
			'-f', '--file' {
				f := require_arg(args, i, args[i])
				i++
				if os.exists(f) {
					input_files << f
				} else {
					eprintln('Error: File not found: ${f}')
					exit(1)
				}
			}
			'-F', '--file-path' {
				f := require_arg(args, i, args[i])
				i++
				if os.exists(f) {
					input_files_path << f
				} else {
					eprintln('Error: File not found: ${f}')
					exit(1)
				}
			}
			'-a', '--artifacts' {
				artifacts = true
			}
			'-o', '--output' {
				i++
				if i >= args.len {
					eprintln('${red}Error: -o/--output requires a directory${reset}')
					exit(1)
				}
				out_dir = args[i]
				artifacts = true
			}
			'-n', '--network' {
				if i + 1 >= args.len {
					eprintln('${red}Error: --network requires a value${reset}')
					exit(1)
				}
				i++
				network = args[i]
			}
			'-v', '--vcpu' {
				vcpu = parse_vcpu_arg(require_arg(args, i, args[i]))
				i++
			}
			'-k' {
				i++
				if i < args.len {
					kv := args[i]
					if sec_key == '' {
						api_key = kv
					}
				}
			}
			'-p' {
				i++  // already handled in first pass
			}
			'--account' {
				i++  // already handled in first pass
			}
			else {
				if args[i].starts_with('-') {
					eprintln('${red}Unknown option: ${args[i]}${reset}')
					exit(1)
				} else {
					source_file = args[i]
				}
			}
		}
		i++
	}

	if source_file == '' {
		eprintln('${red}Error: No source file specified${reset}')
		exit(1)
	}

	cmd_execute(source_file, envs, artifacts, out_dir, network, vcpu, target_os, api_key, input_files, input_files_path)
}
