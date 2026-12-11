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


// UN CLI and Library - Zig Implementation (using curl subprocess for simplicity)
// Compile: zig build-exe un.zig -O ReleaseFast
//
// Library Usage (Zig):
//   pub fn execute(allocator: std.mem.Allocator, language: []const u8, code: []const u8,
//                 public_key: []const u8, secret_key: []const u8) ![]const u8
//   pub fn execute_async(allocator: std.mem.Allocator, language: []const u8, code: []const u8,
//                       public_key: []const u8, secret_key: []const u8) ![]const u8
//   pub fn get_job(allocator: std.mem.Allocator, job_id: []const u8,
//                 public_key: []const u8, secret_key: []const u8) ![]const u8
//   pub fn wait_for_job(allocator: std.mem.Allocator, job_id: []const u8,
//                      public_key: []const u8, secret_key: []const u8) ![]const u8
//   pub fn cancel_job(allocator: std.mem.Allocator, job_id: []const u8,
//                    public_key: []const u8, secret_key: []const u8) ![]const u8
//   pub fn list_jobs(allocator: std.mem.Allocator,
//                   public_key: []const u8, secret_key: []const u8) ![]const u8
//   pub fn get_languages(allocator: std.mem.Allocator,
//                       public_key: []const u8, secret_key: []const u8) ![]const u8
//   pub fn detect_language(filename: []const u8) ?[]const u8
//
// CLI Usage:
//   un.zig script.py
//   un.zig -e KEY=VALUE script.py
//   un.zig session --list
//   un.zig service --name web --ports 8080
//
// Note: This implementation spawns curl directly (argv, never a shell) for
// simplicity. A production version would use Zig's HTTP client library.

const std = @import("std");
const fs = std.fs;
const process = std.process;
const mem = std.mem;
const time = std.time;

const DEFAULT_API_BASE = "https://api.unsandbox.com";

// Target OS from the global --os flag: null (field omitted, API default linux),
// "linux" or "freebsd". Sent as "os" in POST /execute, /sessions, /services.
pub var g_target_os: ?[]const u8 = null;

pub const OsError = error{InvalidOs};

/// Normalize a target OS name: "linux" or "freebsd", case-insensitive.
/// Returns null for any other value (including the empty string).
pub fn normalizeOs(os: []const u8) ?[]const u8 {
    if (std.ascii.eqlIgnoreCase(os, "linux")) return "linux";
    if (std.ascii.eqlIgnoreCase(os, "freebsd")) return "freebsd";
    return null;
}

/// JSON fragment `,"os":"..."` for a request body, "" when os is null.
/// error.InvalidOs for any other value, so nothing is sent.
pub fn osJsonField(os: ?[]const u8) OsError![]const u8 {
    const o = os orelse return "";
    const v = normalizeOs(o) orelse return error.InvalidOs;
    return if (mem.eql(u8, v, "linux")) ",\"os\":\"linux\"" else ",\"os\":\"freebsd\"";
}

/// Remove the global --os OS / --os=OS flag from args (any position) and
/// validate it into g_target_os before any request is made. Returns the
/// remaining args (a prefix of `out`), or null after printing an error.
pub fn extractOsFlag(args: []const [:0]u8, out: [][:0]u8) ?[][:0]u8 {
    var n: usize = 0;
    var i: usize = 0;
    while (i < args.len) : (i += 1) {
        var val: []const u8 = undefined;
        if (i > 0 and mem.eql(u8, args[i], "--os")) {
            if (i + 1 >= args.len) {
                std.debug.print("Error: --os requires a value: linux or freebsd\n", .{});
                return null;
            }
            i += 1;
            val = args[i];
        } else if (i > 0 and mem.startsWith(u8, args[i], "--os=")) {
            val = args[i][5..];
        } else {
            out[n] = args[i];
            n += 1;
            continue;
        }
        g_target_os = normalizeOs(val) orelse {
            std.debug.print("Error: invalid --os '{s}' (expected linux or freebsd)\n", .{val});
            return null;
        };
    }
    return out[0..n];
}

// API base URL: UNSANDBOX_API_URL (trailing slash stripped), default https://api.unsandbox.com
fn apiBase() []const u8 {
    const v = std.posix.getenv("UNSANDBOX_API_URL") orelse return DEFAULT_API_BASE;
    const trimmed = mem.trimRight(u8, v, "/");
    return if (trimmed.len == 0) DEFAULT_API_BASE else trimmed;
}
const DEFAULT_PORTAL_BASE = "https://unsandbox.com";

// Portal base URL: UNSANDBOX_PORTAL_URL (trailing slash stripped), default https://unsandbox.com.
// Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
fn portalBase() []const u8 {
    const v = std.posix.getenv("UNSANDBOX_PORTAL_URL") orelse return DEFAULT_PORTAL_BASE;
    const trimmed = mem.trimRight(u8, v, "/");
    return if (trimmed.len == 0) DEFAULT_PORTAL_BASE else trimmed;
}
/// Strict browser-launch URL check: http(s) scheme, non-empty host, and no
/// whitespace or control bytes anywhere (nothing an opener could reinterpret).
fn isSafeBrowserUrl(url: []const u8) bool {
    for (url) |c| {
        if (c <= 0x20 or c == 0x7f) return false;
    }
    const rest = if (mem.startsWith(u8, url, "https://"))
        url["https://".len..]
    else if (mem.startsWith(u8, url, "http://"))
        url["http://".len..]
    else
        return false;
    const host_end = mem.indexOfAny(u8, rest, "/?#") orelse rest.len;
    const authority = rest[0..host_end];
    // Reject userinfo tricks ("http://evil@host") and empty hosts.
    if (mem.indexOfScalar(u8, authority, '@') != null) return false;
    const host = if (mem.lastIndexOfScalar(u8, authority, ':')) |c| authority[0..c] else authority;
    return host.len > 0;
}
const MAX_ENV_CONTENT_SIZE: usize = 65536;
const LANGUAGES_CACHE_TTL: i64 = 3600; // 1 hour in seconds
const GREEN = "\x1b[32m";
const RED = "\x1b[31m";
const YELLOW = "\x1b[33m";
const RESET = "\x1b[0m";

extern "c" fn getpid() c_int;

// Spawn argv directly (no shell). Output is discarded; spawn errors ignored.
// Returns true when the child exited with status 0.
fn runArgv(allocator: std.mem.Allocator, argv: []const []const u8) bool {
    const r = std.process.Child.run(.{ .allocator = allocator, .argv = argv }) catch return false;
    allocator.free(r.stdout);
    allocator.free(r.stderr);
    return switch (r.term) {
        .Exited => |code| code == 0,
        else => false,
    };
}

// HMAC-SHA256 computed in-process. Returns lowercase hex (caller frees).
// Never shell out for this: a subprocess would expose secret_key in argv (ps)
// and interpolate message into a shell.
fn computeHmac(allocator: std.mem.Allocator, secret_key: []const u8, message: []const u8) ![]u8 {
    const HmacSha256 = std.crypto.auth.hmac.sha2.HmacSha256;
    var mac: [HmacSha256.mac_length]u8 = undefined;
    HmacSha256.create(&mac, message, secret_key);

    const hex_chars = "0123456789abcdef";
    const out = try allocator.alloc(u8, mac.len * 2);
    for (mac, 0..) |b, i| {
        out[i * 2] = hex_chars[b >> 4];
        out[i * 2 + 1] = hex_chars[b & 0x0f];
    }
    return out;
}

fn getTimestamp(allocator: std.mem.Allocator) ![]const u8 {
    const timestamp = std.time.timestamp();
    return try std.fmt.allocPrint(allocator, "{d}", .{timestamp});
}

// Append `value` to a curl -K config buffer as a double-quoted string.
// Control bytes (< 0x20, 0x7F) are dropped so a value can never end the
// line and inject another config option; `\\` and `"` are escaped per
// curl's config-file quoting rules.
fn curlConfigQuote(cfg: *std.ArrayList(u8), value: []const u8) !void {
    try cfg.append('"');
    for (value) |c| {
        if (c < 0x20 or c == 0x7F) continue;
        if (c == '\\' or c == '"') try cfg.append('\\');
        try cfg.append(c);
    }
    try cfg.append('"');
}

// Append one `header = "Name: value"` line to a curl -K config buffer.
fn appendCfgHeader(cfg: *std.ArrayList(u8), header: []const u8) !void {
    try cfg.appendSlice("header = ");
    try curlConfigQuote(cfg, header);
    try cfg.append('\n');
}

// Append auth headers to a curl -K config buffer. The bearer, timestamp and
// signature never touch curl's argv (visible via ps / /proc); the caller
// writes `cfg` to a private 0600 temp file and passes it with -K.
fn appendAuthConfig(allocator: std.mem.Allocator, cfg: *std.ArrayList(u8), method: []const u8, path: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8) !void {
    const auth_hdr = try std.fmt.allocPrint(allocator, "Authorization: Bearer {s}", .{public_key});
    defer allocator.free(auth_hdr);
    try appendCfgHeader(cfg, auth_hdr);
    if (secret_key.len == 0) {
        // Legacy mode: public_key alone is our bearer token
        return;
    }

    // HMAC mode
    const timestamp_str = try getTimestamp(allocator);
    defer allocator.free(timestamp_str);

    // The server verifies against the path without its query string
    // (conn.request_path), so sign only the part before '?'.
    const sign_path = if (mem.indexOfScalar(u8, path, '?')) |q| path[0..q] else path;
    const message = try std.fmt.allocPrint(allocator, "{s}:{s}:{s}:{s}", .{ timestamp_str, method, sign_path, body });
    defer allocator.free(message);

    const signature = try computeHmac(allocator, secret_key, message);
    defer allocator.free(signature);

    const ts_hdr = try std.fmt.allocPrint(allocator, "X-Timestamp: {s}", .{timestamp_str});
    defer allocator.free(ts_hdr);
    try appendCfgHeader(cfg, ts_hdr);
    const sig_hdr = try std.fmt.allocPrint(allocator, "X-Signature: {s}", .{signature});
    defer allocator.free(sig_hdr);
    try appendCfgHeader(cfg, sig_hdr);
}

// Base64-encode a file in-process (no shell, no base64 subprocess).
fn base64EncodeFile(allocator: std.mem.Allocator, filename: []const u8) ![]u8 {
    const data = fs.cwd().readFileAlloc(allocator, filename, 256 * 1024 * 1024) catch |err| {
        std.debug.print("{s}Error: Cannot read file: {s} ({s}){s}\n", .{ RED, filename, @errorName(err), RESET });
        return try allocator.dupe(u8, "");
    };
    defer allocator.free(data);
    const encoder = std.base64.standard.Encoder;
    const out = try allocator.alloc(u8, encoder.calcSize(data.len));
    _ = encoder.encode(out, data);
    return out;
}

fn readEnvFile(allocator: std.mem.Allocator, filename: []const u8) ![]u8 {
    const content = fs.cwd().readFileAlloc(allocator, filename, MAX_ENV_CONTENT_SIZE) catch |err| {
        std.debug.print("{s}Error: Cannot read env file: {s} ({s}){s}\n", .{ RED, filename, @errorName(err), RESET });
        return try allocator.dupe(u8, "");
    };
    return content;
}

fn buildEnvContent(allocator: std.mem.Allocator, envs: std.ArrayList([]const u8), env_file: ?[]const u8) ![]u8 {
    var list = std.ArrayList(u8).init(allocator);
    errdefer list.deinit();

    // Add environment variables from -e flags
    for (envs.items) |env| {
        try list.appendSlice(env);
        try list.append('\n');
    }

    // Add content from env file
    if (env_file) |ef| {
        const file_content = try readEnvFile(allocator, ef);
        defer allocator.free(file_content);

        // Process line by line, skip comments and empty lines
        var lines = mem.splitScalar(u8, file_content, '\n');
        while (lines.next()) |line| {
            const trimmed = mem.trim(u8, line, &std.ascii.whitespace);
            if (trimmed.len == 0) continue;
            if (trimmed[0] == '#') continue;
            try list.appendSlice(trimmed);
            try list.append('\n');
        }
    }

    return list.toOwnedSlice();
}

fn extractJsonField(json: []const u8, field: []const u8) ?[]const u8 {
    // Build search pattern: "field":"
    var pattern_buf: [256]u8 = undefined;
    const pattern = std.fmt.bufPrint(&pattern_buf, "\"{s}\":\"", .{field}) catch return null;

    if (mem.indexOf(u8, json, pattern)) |start_idx| {
        const value_start = start_idx + pattern.len;
        if (mem.indexOfPos(u8, json, value_start, "\"")) |end_idx| {
            return json[value_start..end_idx];
        }
    }
    return null;
}

const CurlResult = struct {
    body: []const u8,
    status: i32,
};

/// Errors surfaced by library calls (details go to stderr; lastError() holds
/// a summary): HTTP 402 / credit-required 403 (PaymentRequired), 429
/// (RateLimited), any other non-2xx or no HTTP response (HttpError), and an
/// HTTP 428 sudo challenge whose one-time code was not supplied (SudoRequired).
pub const ApiError = error{ PaymentRequired, RateLimited, HttpError, SudoRequired };

/// API error codes that mark an HTTP 403 as "credit required" (not auth).
const credit_required_errors = [_][]const u8{ "credit_required", "out_of_credit", "payment_required", "insufficient_credit" };

/// True for an HTTP 403 whose body says credit is required: a credit error
/// code, or a buy_credit_url / fund.card_url / topup_url link.
pub fn isCredit403(status: i32, body: []const u8) bool {
    if (status != 403) return false;
    if (jsonStringField(body, "error")) |e| {
        for (credit_required_errors) |c| {
            if (mem.eql(u8, e, c)) return true;
        }
    }
    const link_keys = [_][]const u8{ "buy_credit_url", "card_url", "topup_url" };
    for (link_keys) |k| {
        if (jsonStringField(body, k)) |v| {
            if (v.len > 0) return true;
        }
    }
    return false;
}

/// 402, 429, or a credit-required 403: reported by printPaymentRateError.
pub fn isPaymentRateError(status: i32, body: []const u8) bool {
    return status == 402 or status == 429 or isCredit403(status, body);
}

/// setLastError text for a payment / rate-limit status.
fn paymentRateLastError(status: i32) []const u8 {
    return switch (status) {
        402 => "HTTP 402: payment required",
        403 => "HTTP 403: credit required",
        else => "HTTP 429: rate limit exceeded",
    };
}

/// Print a structured 402 / 429 / credit-403 error to stderr (mirrors C
/// print_http_error). retry_after_header is the Retry-After response header
/// in seconds, if captured.
pub fn printPaymentRateError(status: i32, body: []const u8, retry_after_header: ?i64) void {
    if (!isPaymentRateError(status, body)) return;
    const err_field = jsonStringField(body, "error") orelse "";
    const message = jsonStringField(body, "message") orelse "";
    // buy_credit_url, else fund.card_url, else topup_url
    const buy_url = jsonStringField(body, "buy_credit_url") orelse
        jsonStringField(body, "card_url") orelse
        jsonStringField(body, "topup_url") orelse "";

    if (status == 402 or status == 403) {
        if (mem.eql(u8, err_field, "out_of_credit")) {
            std.debug.print("Error: Out of credit (HTTP {d})\n", .{status});
        } else if (status == 402 and mem.eql(u8, err_field, "deep_freeze")) {
            std.debug.print("Error: Account in deep freeze (HTTP 402)\n", .{});
        } else if (status == 403) {
            std.debug.print("Error: Credit required (HTTP 403)\n", .{});
        } else {
            std.debug.print("Error: Payment required (HTTP 402)\n", .{});
        }
        if (message.len > 0) {
            std.debug.print("  {s}\n", .{message});
        } else if (err_field.len > 0) {
            std.debug.print("  {s}\n", .{err_field});
        }
    } else {
        if (message.len > 0) {
            std.debug.print("Error: Rate limit exceeded (HTTP 429): {s}\n", .{message});
        } else if (err_field.len > 0) {
            std.debug.print("Error: Rate limit exceeded (HTTP 429): {s}\n", .{err_field});
        } else {
            std.debug.print("Error: Too many requests (HTTP 429). Please wait and try again.\n", .{});
        }
        var retry_after: i64 = retry_after_header orelse 0;
        if (retry_after <= 0) retry_after = jsonNumberField(body, "retry_after_s") orelse 0;
        if (retry_after <= 0) retry_after = jsonNumberField(body, "retry_after") orelse 0;
        if (retry_after > 0) std.debug.print("  Retry after {d} seconds.\n", .{retry_after});
    }
    if (buy_url.len > 0) std.debug.print("  Buy credit: {s}\n", .{buy_url});
}

/// Private temp file under /tmp, named unsb-<tag>-<pid>-<ms>-<random> and
/// created O_EXCL with mode 0600, so another local user can neither read it
/// nor pre-plant a symlink at a predictable path. deinit deletes it.
const TempFile = struct {
    path: []u8,
    fn deinit(self: TempFile, allocator: std.mem.Allocator) void {
        fs.deleteFileAbsolute(self.path) catch {};
        allocator.free(self.path);
    }
};

fn createPrivateTemp(allocator: std.mem.Allocator, tag: []const u8, contents: []const u8) !TempFile {
    var attempt: u8 = 0;
    while (attempt < 16) : (attempt += 1) {
        const path = try std.fmt.allocPrint(allocator, "/tmp/unsb-{s}-{d}-{d}-{x}", .{ tag, getpid(), std.time.milliTimestamp(), std.crypto.random.int(u64) });
        const file = fs.createFileAbsolute(path, .{ .exclusive = true, .mode = 0o600 }) catch |err| {
            allocator.free(path);
            if (err == error.PathAlreadyExists) continue;
            return err;
        };
        defer file.close();
        file.writeAll(contents) catch |err| {
            fs.deleteFileAbsolute(path) catch {};
            allocator.free(path);
            return err;
        };
        return TempFile{ .path = path };
    }
    return error.PathAlreadyExists;
}

/// Retry-After (seconds) from a curl -D header dump, last occurrence wins.
fn retryAfterFromHeaders(allocator: std.mem.Allocator, header_path: []const u8) ?i64 {
    const data = fs.cwd().readFileAlloc(allocator, header_path, 64 * 1024) catch return null;
    defer allocator.free(data);
    var found: ?i64 = null;
    var it = mem.splitScalar(u8, data, '\n');
    while (it.next()) |raw| {
        const line = mem.trim(u8, raw, &std.ascii.whitespace);
        const name = "retry-after:";
        if (line.len > name.len and std.ascii.startsWithIgnoreCase(line, name)) {
            const v = mem.trim(u8, line[name.len..], &std.ascii.whitespace);
            if (std.fmt.parseInt(i64, v, 10)) |n| found = n else |_| {}
        }
    }
    return found;
}

// extra_headers: complete header lines ("Name: value"), written with the
// auth headers into a private 0600 curl -K config (never argv).
fn execCurlWithStatus(allocator: std.mem.Allocator, method: []const u8, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8, extra_headers: []const []const u8) !CurlResult {
    return execCurlWithStatusCt(allocator, method, endpoint, body, public_key, secret_key, extra_headers, "application/json");
}

fn execCurlWithStatusCt(allocator: std.mem.Allocator, method: []const u8, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8, extra_headers: []const []const u8, content_type: []const u8) !CurlResult {
    // Every argv string lives in this arena; freed in one shot on return.
    var arena_state = std.heap.ArenaAllocator.init(allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const url = try std.fmt.allocPrint(arena, "{s}{s}", .{ apiBase(), endpoint });

    // Response body + status come back on curl's stdout, never via a file:
    // a rotate-secret response carries the new secret. The request body and
    // the -D header dump (for Retry-After) use private 0600 temp files.
    const header_file = try createPrivateTemp(allocator, "hdr", "");
    defer header_file.deinit(allocator);
    const body_file: ?TempFile = if (body.len > 0) try createPrivateTemp(allocator, "body", body) else null;
    defer if (body_file) |bf| bf.deinit(allocator);

    // curl is spawned directly with an argv list: no sh -c, so nothing in
    // url / keys / headers / paths is ever interpreted by a shell.
    var argv = std.ArrayList([]const u8).init(arena);
    try argv.appendSlice(&[_][]const u8{ "curl", "-s", "--connect-timeout", "30", "--max-time", "120", "-X", method, "--url", url });
    if (body_file != null) {
        try argv.append("-H");
        try argv.append(try std.fmt.allocPrint(arena, "Content-Type: {s}", .{content_type}));
    }
    // Auth + extra (sudo) headers go through a private 0600 -K config file,
    // never argv: ps / /proc would expose the bearer, signature and OTP.
    var cfg = std.ArrayList(u8).init(arena);
    try appendAuthConfig(arena, &cfg, method, endpoint, body, public_key, secret_key);
    for (extra_headers) |h| try appendCfgHeader(&cfg, h);
    const cfg_file = try createPrivateTemp(allocator, "cfg", cfg.items);
    defer cfg_file.deinit(allocator);
    try argv.appendSlice(&[_][]const u8{ "-K", cfg_file.path });
    if (body_file) |bf| {
        try argv.append("--data-binary");
        try argv.append(try std.fmt.allocPrint(arena, "@{s}", .{bf.path}));
    }
    try argv.appendSlice(&[_][]const u8{ "-D", header_file.path, "-w", "\n%{http_code}" });

    const run = std.process.Child.run(.{
        .allocator = allocator,
        .argv = argv.items,
        .max_output_bytes = 16 * 1024 * 1024 + 16,
    }) catch return CurlResult{ .body = try allocator.dupe(u8, ""), .status = 0 };
    defer allocator.free(run.stdout);
    defer allocator.free(run.stderr);

    // Last line holds the status code (from -w); everything before it is the body.
    const split = mem.lastIndexOfScalar(u8, run.stdout, '\n');
    const response_body = try allocator.dupe(u8, if (split) |i| run.stdout[0..i] else "");
    const status_str = if (split) |i| run.stdout[i + 1 ..] else run.stdout;
    const trimmed_status = mem.trim(u8, status_str, &std.ascii.whitespace);
    const status = std.fmt.parseInt(i32, trimmed_status, 10) catch 0;

    if (isPaymentRateError(status, response_body)) {
        printPaymentRateError(status, response_body, retryAfterFromHeaders(allocator, header_file.path));
        setLastError(paymentRateLastError(status));
    }

    return CurlResult{
        .body = response_body,
        .status = status,
    };
}

/// CLI request: returns the owned response body on 2xx. Otherwise reports
/// the error (402/429/credit-403 already printed by execCurlWithStatus) and returns null
/// so our caller can exit 1.
fn cliFetch(allocator: std.mem.Allocator, method: []const u8, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8) !?[]const u8 {
    const r = try execCurlWithStatus(allocator, method, endpoint, body, public_key, secret_key, &.{});
    if (r.status >= 200 and r.status < 300) return r.body;
    defer allocator.free(r.body);
    if (r.status == 0) {
        std.debug.print("{s}Error: request to {s} {s} failed (no HTTP response){s}\n", .{ RED, method, endpoint, RESET });
    } else if (!isPaymentRateError(r.status, r.body)) {
        std.debug.print("{s}Error: HTTP {d}{s}\n", .{ RED, r.status, RESET });
        if (r.body.len > 0) std.debug.print("{s}\n", .{r.body});
    }
    return null;
}

/// cliFetch, printing the body to stdout. Returns false on any error.
fn cliCall(allocator: std.mem.Allocator, method: []const u8, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8) !bool {
    const resp = (try cliFetch(allocator, method, endpoint, body, public_key, secret_key)) orelse return false;
    defer allocator.free(resp);
    const out = std.io.getStdOut().writer();
    out.print("{s}\n", .{resp}) catch {};
    return true;
}

/// Answer an HTTP 428 sudo challenge: prompt for our emailed one-time code
/// (TTY only) and retry once with X-Sudo-OTP / X-Sudo-Challenge. Returns our
/// retried CurlResult (caller frees .body), or null when no challenge_id or
/// OTP was available (reason already printed to stderr).
fn sudoRetry(allocator: std.mem.Allocator, method: []const u8, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8, challenge_response: []const u8) !?CurlResult {
    // Extract challenge_id from response
    const challenge_id = extractJsonField(challenge_response, "challenge_id") orelse {
        std.debug.print("{s}Error: No challenge_id in 428 response{s}\n", .{ RED, RESET });
        return null;
    };

    // Never read an OTP from piped / redirected stdin: a non-interactive
    // caller cannot see the emailed code, and stdin may be request data.
    if (!std.posix.isatty(std.io.getStdIn().handle)) {
        std.debug.print("{s}Error: Confirmation required (HTTP 428) but stdin is not a TTY; re-run interactively to enter the one-time code{s}\n", .{ RED, RESET });
        return null;
    }

    // Prompt for OTP
    std.debug.print("{s}Confirmation required. Check your email for a one-time code.{s}\n", .{ YELLOW, RESET });
    std.debug.print("Enter OTP: ", .{});

    // Read OTP from stdin
    const stdin = std.io.getStdIn().reader();
    var otp_buf: [64]u8 = undefined;
    const otp_line = stdin.readUntilDelimiterOrEof(&otp_buf, '\n') catch null;
    if (otp_line == null or otp_line.?.len == 0) {
        std.debug.print("{s}Error: No OTP provided{s}\n", .{ RED, RESET });
        return null;
    }
    const otp = mem.trim(u8, otp_line.?, &std.ascii.whitespace);
    if (otp.len == 0) {
        std.debug.print("{s}Error: No OTP provided{s}\n", .{ RED, RESET });
        return null;
    }

    // Build sudo headers (written to a private 0600 curl -K config, never argv)
    const otp_hdr = try std.fmt.allocPrint(allocator, "X-Sudo-OTP: {s}", .{otp});
    defer allocator.free(otp_hdr);
    const challenge_hdr = try std.fmt.allocPrint(allocator, "X-Sudo-Challenge: {s}", .{challenge_id});
    defer allocator.free(challenge_hdr);

    // Retry with sudo headers
    return try execCurlWithStatus(allocator, method, endpoint, body, public_key, secret_key, &[_][]const u8{ otp_hdr, challenge_hdr });
}

fn handleSudoChallenge(allocator: std.mem.Allocator, method: []const u8, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8, challenge_response: []const u8) !bool {
    const result = (try sudoRetry(allocator, method, endpoint, body, public_key, secret_key, challenge_response)) orelse return false;
    defer allocator.free(result.body);

    if (result.status >= 200 and result.status < 300) {
        return true;
    } else {
        std.debug.print("{s}", .{result.body});
        return false;
    }
}

fn execDestructiveCurl(allocator: std.mem.Allocator, method: []const u8, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8, success_msg: []const u8) !bool {
    const result = try execCurlWithStatus(allocator, method, endpoint, body, public_key, secret_key, &.{});

    if (result.status == 428) {
        // Handle sudo challenge
        const success = try handleSudoChallenge(allocator, method, endpoint, body, public_key, secret_key, result.body);
        allocator.free(result.body);
        if (success) {
            std.debug.print("{s}{s}{s}\n", .{ GREEN, success_msg, RESET });
        }
        return success;
    } else if (result.status >= 200 and result.status < 300) {
        allocator.free(result.body);
        std.debug.print("{s}{s}{s}\n", .{ GREEN, success_msg, RESET });
        return true;
    } else {
        // 402 / 429 / credit-403 were already reported by execCurlWithStatus.
        if (!isPaymentRateError(result.status, result.body)) {
            std.debug.print("{s}\n", .{result.body});
        }
        allocator.free(result.body);
        return false;
    }
}

fn execCurlPut(allocator: std.mem.Allocator, endpoint: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8) !bool {
    // Body goes through a private 0600 temp file (no shell escaping).
    const r = try execCurlWithStatusCt(allocator, "PUT", endpoint, body, public_key, secret_key, &.{}, "text/plain");
    defer allocator.free(r.body);
    if (r.status >= 200 and r.status < 300) return true;
    if (r.status == 0) {
        std.debug.print("{s}Error: PUT {s} failed (no HTTP response){s}\n", .{ RED, endpoint, RESET });
    } else if (!isPaymentRateError(r.status, r.body)) {
        std.debug.print("{s}Error: HTTP {d}{s}\n{s}\n", .{ RED, r.status, RESET, r.body });
    }
    return false;
}

// ============================================================================
// Library Functions for Zig SDK (matching C reference un.h)
// ============================================================================

pub const SDK_VERSION = "4.4.0";

/// Library response check: returns our owned body on 2xx. Any other status
/// frees our body and returns an ApiError (never an error body dressed up as
/// success), reporting details to stderr and lastError().
fn checkApiResult(allocator: std.mem.Allocator, method: []const u8, path: []const u8, result: CurlResult) ![]const u8 {
    // 402 / 429 / credit-403 details were already printed to stderr by execCurlWithStatus.
    if (isPaymentRateError(result.status, result.body)) {
        allocator.free(result.body);
        return if (result.status == 429) ApiError.RateLimited else ApiError.PaymentRequired;
    }
    if (result.status < 200 or result.status >= 300) {
        defer allocator.free(result.body);
        if (result.status == 0) {
            std.debug.print("{s}Error: {s} {s} failed (no HTTP response){s}\n", .{ RED, method, path, RESET });
            setLastError("request failed (no HTTP response)");
        } else {
            std.debug.print("{s}Error: {s} {s} returned HTTP {d}{s}\n", .{ RED, method, path, result.status, RESET });
            if (result.body.len > 0) std.debug.print("{s}\n", .{result.body});
            setLastError(if (result.status == 428) "sudo confirmation required (HTTP 428)" else "HTTP error (non-2xx response)");
        }
        return ApiError.HttpError;
    }
    return result.body;
}

// Generic API request helper: owned body on 2xx, ApiError otherwise.
fn makeApiRequest(allocator: std.mem.Allocator, method: []const u8, path: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    const result = try execCurlWithStatus(allocator, method, path, body, public_key, secret_key, &.{});
    return checkApiResult(allocator, method, path, result);
}

/// makeApiRequest for destructive / unlock calls: an HTTP 428 sudo challenge
/// prompts for our emailed one-time code (TTY only) and retries once with
/// X-Sudo-OTP / X-Sudo-Challenge. Returns ApiError.SudoRequired when no code
/// could be collected; our retried response goes through checkApiResult.
fn makeApiRequestWithSudo(allocator: std.mem.Allocator, method: []const u8, path: []const u8, body: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    const first = try execCurlWithStatus(allocator, method, path, body, public_key, secret_key, &.{});
    if (first.status != 428) return checkApiResult(allocator, method, path, first);

    const retried = blk: {
        defer allocator.free(first.body);
        break :blk try sudoRetry(allocator, method, path, body, public_key, secret_key, first.body);
    };
    const result = retried orelse {
        setLastError("sudo confirmation (HTTP 428) not completed");
        return ApiError.SudoRequired;
    };
    return checkApiResult(allocator, method, path, result);
}

/// Write `v` as a JSON string body (no surrounding quotes), escaping quotes,
/// backslashes and every control character (< 0x20, 0x7f) per RFC 8259.
/// Version-independent replacement for std.json's string encoder.
fn writeJsonEscaped(writer: anytype, v: []const u8) !void {
    for (v) |c| {
        switch (c) {
            '"' => try writer.writeAll("\\\""),
            '\\' => try writer.writeAll("\\\\"),
            '\n' => try writer.writeAll("\\n"),
            '\r' => try writer.writeAll("\\r"),
            '\t' => try writer.writeAll("\\t"),
            0x08 => try writer.writeAll("\\b"),
            0x0c => try writer.writeAll("\\f"),
            0x00...0x07, 0x0b, 0x0e...0x1f, 0x7f => try writer.print("\\u{x:0>4}", .{c}),
            else => try writer.writeByte(c),
        }
    }
}

/// Caller-owned copy of `v` escaped as a JSON string body (no quotes).
fn jsonEscapeAlloc(allocator: std.mem.Allocator, v: []const u8) ![]u8 {
    var list = std.ArrayList(u8).init(allocator);
    errdefer list.deinit();
    try writeJsonEscaped(list.writer(), v);
    return list.toOwnedSlice();
}

/// Write a comma-separated port list ("80,443") as a JSON int array
/// ("[80,443]"). Every token must be all digits within 1..65535; returns
/// false (writing nothing usable) on any invalid token so raw input never
/// lands inside our JSON body.
fn writePortsJson(writer: anytype, csv: []const u8) !bool {
    var buf: [8192]u8 = undefined;
    var fbs = std.io.fixedBufferStream(&buf);
    const w = fbs.writer();
    w.writeByte('[') catch return false;
    var it = mem.splitScalar(u8, csv, ',');
    var first = true;
    while (it.next()) |raw| {
        const tok = mem.trim(u8, raw, " \t");
        if (tok.len == 0 or tok.len > 5) return false;
        for (tok) |c| {
            if (c < '0' or c > '9') return false;
        }
        const v = std.fmt.parseInt(u32, tok, 10) catch return false;
        if (v < 1 or v > 65535) return false;
        if (!first) w.writeByte(',') catch return false;
        w.print("{d}", .{v}) catch return false;
        first = false;
    }
    w.writeByte(']') catch return false;
    try writer.writeAll(fbs.getWritten());
    return true;
}

/// Reject resource IDs that could change our URL path or query.
/// Only [A-Za-z0-9._-] is allowed, max 256 chars, no "..".
fn validPathId(id: []const u8) bool {
    if (id.len == 0 or id.len > 256) return false;
    if (mem.indexOf(u8, id, "..") != null) return false;
    for (id) |c| {
        const ok = (c >= 'A' and c <= 'Z') or (c >= 'a' and c <= 'z') or (c >= '0' and c <= '9') or c == '.' or c == '_' or c == '-';
        if (!ok) return false;
    }
    return true;
}

/// CLI guard: print an error for a bad resource ID; caller exits 1.
fn cliRequirePathId(id: []const u8) bool {
    if (validPathId(id)) return true;
    std.debug.print("{s}Error: invalid resource ID: {s}{s}\n", .{ RED, id, RESET });
    return false;
}

/// Append `"key":"<escaped value>"` (with a leading comma when `comma`).
// Comma-separated custom domains ("a.com, b.com") as a JSON string array.
fn writeDomainsJson(writer: anytype, csv: []const u8) !void {
    try writer.writeByte('[');
    var first = true;
    var it = mem.splitScalar(u8, csv, ',');
    while (it.next()) |raw| {
        const d = mem.trim(u8, raw, " \t\r\n");
        if (d.len == 0) continue;
        if (!first) try writer.writeByte(',');
        try writer.writeByte('"');
        try writeJsonEscaped(writer, d);
        try writer.writeByte('"');
        first = false;
    }
    try writer.writeByte(']');
}

// Body for POST /sessions/:id/snapshot and /services/:id/snapshot;
// hot = live snapshot without freezing. Caller frees.
fn snapshotBody(allocator: std.mem.Allocator, name: ?[]const u8, hot: bool) ![]u8 {
    var body = std.ArrayList(u8).init(allocator);
    errdefer body.deinit();
    try body.append('{');
    var comma = false;
    if (name) |n| {
        try appendJsonField(&body, false, "name", n);
        comma = true;
    }
    if (hot) {
        if (comma) try body.append(',');
        try body.appendSlice("\"hot\":true");
    }
    try body.append('}');
    return body.toOwnedSlice();
}

fn appendJsonField(list: *std.ArrayList(u8), comma: bool, key: []const u8, value: []const u8) !void {
    const writer = list.writer();
    if (comma) try writer.writeByte(',');
    try writer.writeByte('"');
    try writeJsonEscaped(writer, key);
    try writer.writeAll("\":\"");
    try writeJsonEscaped(writer, value);
    try writer.writeByte('"');
}

// Execute code synchronously
pub fn execute(allocator: std.mem.Allocator, language: []const u8, code: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return executeWithOs(allocator, language, code, null, public_key, secret_key);
}

// Execute code synchronously on a target OS: null (API default), "linux" or "freebsd"
pub fn executeWithOs(allocator: std.mem.Allocator, language: []const u8, code: []const u8, os: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    const os_field = try osJsonField(os);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.append('{');
    try appendJsonField(&body, false, "language", language);
    try appendJsonField(&body, true, "code", code);
    try body.appendSlice(os_field);
    try body.append('}');
    return try makeApiRequest(allocator, "POST", "/execute", body.items, public_key, secret_key);
}

// Execute code asynchronously (returns job_id)
pub fn executeAsync(allocator: std.mem.Allocator, language: []const u8, code: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return executeAsyncWithOs(allocator, language, code, null, public_key, secret_key);
}

// Execute code asynchronously on a target OS: null (API default), "linux" or "freebsd"
pub fn executeAsyncWithOs(allocator: std.mem.Allocator, language: []const u8, code: []const u8, os: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    const os_field = try osJsonField(os);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.append('{');
    try appendJsonField(&body, false, "language", language);
    try appendJsonField(&body, true, "code", code);
    try body.appendSlice(",\"async\":true");
    try body.appendSlice(os_field);
    try body.append('}');
    return try makeApiRequest(allocator, "POST", "/execute/async", body.items, public_key, secret_key);
}

// Get job status
pub fn getJob(allocator: std.mem.Allocator, job_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(job_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/jobs/{s}", .{job_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

// Wait for job completion
pub fn waitForJob(allocator: std.mem.Allocator, job_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    const poll_delays = [_]u64{ 300, 450, 700, 900, 650, 1600, 2000 };
    var delay_idx: usize = 0;
    const deadline_ms: i64 = std.time.milliTimestamp() + 600 * std.time.ms_per_s;

    while (true) {
        if (std.time.milliTimestamp() >= deadline_ms) {
            std.debug.print("{s}Error: timed out waiting for job {s} after 600 seconds{s}\n", .{ RED, job_id, RESET });
            return error.JobTimeout;
        }
        const result = try getJob(allocator, job_id, public_key, secret_key);

        // Check for terminal states on the parsed top-level "status"
        // (whitespace-safe, never fooled by "status" text inside stdout).
        var terminal = false;
        if (std.json.parseFromSlice(std.json.Value, allocator, result, .{})) |parsed| {
            defer parsed.deinit();
            const status = jsonStr(parsed.value, "status") orelse "";
            terminal = mem.eql(u8, status, "completed") or mem.eql(u8, status, "failed") or
                mem.eql(u8, status, "timeout") or mem.eql(u8, status, "cancelled");
        } else |_| {}
        if (terminal) return result;

        allocator.free(result);
        std.time.sleep(poll_delays[delay_idx] * std.time.ns_per_ms);
        if (delay_idx < poll_delays.len - 1) delay_idx += 1;
    }
}

// Cancel a job
pub fn cancelJob(allocator: std.mem.Allocator, job_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    // DELETE /jobs/:id cancels (there is no POST /jobs/:id/cancel route)
    if (!validPathId(job_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/jobs/{s}", .{job_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "DELETE", path, "", public_key, secret_key);
}

// List all jobs
pub fn listJobs(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return try makeApiRequest(allocator, "GET", "/jobs", "", public_key, secret_key);
}

// Get supported languages
pub fn getLanguages(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return try makeApiRequest(allocator, "GET", "/languages", "", public_key, secret_key);
}

// Detect language from filename
pub fn detectLanguage(filename: []const u8) ?[]const u8 {
    const lang_map = [_]struct { ext: []const u8, lang: []const u8 }{
        .{ .ext = ".py", .lang = "python" },
        .{ .ext = ".js", .lang = "javascript" },
        .{ .ext = ".mjs", .lang = "javascript" },
        .{ .ext = ".cjs", .lang = "javascript" },
        .{ .ext = ".ts", .lang = "typescript" },
        .{ .ext = ".rb", .lang = "ruby" },
        .{ .ext = ".php", .lang = "php" },
        .{ .ext = ".pl", .lang = "perl" },
        .{ .ext = ".pm", .lang = "perl" },
        .{ .ext = ".raku", .lang = "raku" },
        .{ .ext = ".rakumod", .lang = "raku" },
        .{ .ext = ".p6", .lang = "raku" },
        .{ .ext = ".pl6", .lang = "raku" },
        .{ .ext = ".sh", .lang = "bash" },
        .{ .ext = ".bash", .lang = "bash" },
        .{ .ext = ".r", .lang = "r" },
        .{ .ext = ".R", .lang = "r" },
        .{ .ext = ".lua", .lang = "lua" },
        .{ .ext = ".go", .lang = "go" },
        .{ .ext = ".rs", .lang = "rust" },
        .{ .ext = ".c", .lang = "c" },
        .{ .ext = ".cpp", .lang = "cpp" },
        .{ .ext = ".cc", .lang = "cpp" },
        .{ .ext = ".cxx", .lang = "cpp" },
        .{ .ext = ".java", .lang = "java" },
        .{ .ext = ".kt", .lang = "kotlin" },
        .{ .ext = ".kts", .lang = "kotlin" },
        .{ .ext = ".m", .lang = "objc" },
        .{ .ext = ".cs", .lang = "csharp" },
        .{ .ext = ".fs", .lang = "fsharp" },
        .{ .ext = ".fsx", .lang = "fsharp" },
        .{ .ext = ".hs", .lang = "haskell" },
        .{ .ext = ".ml", .lang = "ocaml" },
        .{ .ext = ".clj", .lang = "clojure" },
        .{ .ext = ".scm", .lang = "scheme" },
        .{ .ext = ".ss", .lang = "scheme" },
        .{ .ext = ".erl", .lang = "erlang" },
        .{ .ext = ".ex", .lang = "elixir" },
        .{ .ext = ".exs", .lang = "elixir" },
        .{ .ext = ".jl", .lang = "julia" },
        .{ .ext = ".d", .lang = "d" },
        .{ .ext = ".nim", .lang = "nim" },
        .{ .ext = ".zig", .lang = "zig" },
        .{ .ext = ".v", .lang = "v" },
        .{ .ext = ".cr", .lang = "crystal" },
        .{ .ext = ".dart", .lang = "dart" },
        .{ .ext = ".groovy", .lang = "groovy" },
        .{ .ext = ".f", .lang = "fortran" },
        .{ .ext = ".f90", .lang = "fortran" },
        .{ .ext = ".f95", .lang = "fortran" },
        .{ .ext = ".f03", .lang = "fortran" },
        .{ .ext = ".f08", .lang = "fortran" },
        .{ .ext = ".lisp", .lang = "commonlisp" },
        .{ .ext = ".cl", .lang = "commonlisp" },
        .{ .ext = ".lsp", .lang = "lumbda" },
        .{ .ext = ".cob", .lang = "cobol" },
        .{ .ext = ".cbl", .lang = "cobol" },
        .{ .ext = ".tcl", .lang = "tcl" },
        .{ .ext = ".awk", .lang = "awk" },
        .{ .ext = ".pro", .lang = "prolog" },
        .{ .ext = ".p", .lang = "prolog" },
        .{ .ext = ".4th", .lang = "forth" },
        .{ .ext = ".forth", .lang = "forth" },
        .{ .ext = ".fth", .lang = "forth" },
        .{ .ext = ".ps1", .lang = "powershell" },
    };

    // Compound extensions win over our single-extension table
    if (mem.endsWith(u8, filename, ".deno.ts")) return "deno";
    if (mem.endsWith(u8, filename, ".dotnet.cs")) return "dotnet";

    const idx = mem.lastIndexOfScalar(u8, filename, '.') orelse return null;
    const ext = filename[idx..];

    for (lang_map) |entry| {
        if (mem.eql(u8, ext, entry.ext)) {
            return entry.lang;
        }
    }
    return null;
}

// Session functions
pub fn sessionList(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return try makeApiRequest(allocator, "GET", "/sessions", "", public_key, secret_key);
}

pub fn sessionGet(allocator: std.mem.Allocator, session_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}", .{session_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

pub fn sessionCreate(allocator: std.mem.Allocator, shell: ?[]const u8, network: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return sessionCreateWithOptions(allocator, shell, network, null, null, public_key, secret_key);
}

// Create a session on a target OS: null (API default), "linux" or "freebsd"
pub fn sessionCreateWithOs(allocator: std.mem.Allocator, shell: ?[]const u8, network: ?[]const u8, os: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return sessionCreateWithOptions(allocator, shell, network, os, null, public_key, secret_key);
}

// Create a session with optional target OS ("linux"/"freebsd") and multiplexer ("tmux"/"screen")
pub fn sessionCreateWithOptions(allocator: std.mem.Allocator, shell: ?[]const u8, network: ?[]const u8, os: ?[]const u8, multiplexer: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    const os_field = try osJsonField(os);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.append('{');
    try appendJsonField(&body, false, "shell", shell orelse "bash");
    if (network) |n| try appendJsonField(&body, true, "network_mode", n);
    if (multiplexer) |m| {
        if (m.len > 0) try appendJsonField(&body, true, "multiplexer", m);
    }
    try body.appendSlice(os_field);
    try body.append('}');
    return try makeApiRequest(allocator, "POST", "/sessions", body.items, public_key, secret_key);
}

pub fn sessionDestroy(allocator: std.mem.Allocator, session_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}", .{session_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "DELETE", path, "", public_key, secret_key);
}

pub fn sessionFreeze(allocator: std.mem.Allocator, session_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}/freeze", .{session_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn sessionUnfreeze(allocator: std.mem.Allocator, session_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}/unfreeze", .{session_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn sessionBoost(allocator: std.mem.Allocator, session_id: []const u8, vcpu: ?u32, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}/boost", .{session_id});
    defer allocator.free(path);
    const body = if (vcpu) |v|
        try std.fmt.allocPrint(allocator, "{{\"vcpu\":{d}}}", .{v})
    else
        try allocator.dupe(u8, "{}");
    defer allocator.free(body);
    return try makeApiRequest(allocator, "POST", path, body, public_key, secret_key);
}

pub fn sessionUnboost(allocator: std.mem.Allocator, session_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}/unboost", .{session_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn sessionExecute(allocator: std.mem.Allocator, session_id: []const u8, command: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}/execute", .{session_id});
    defer allocator.free(path);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.append('{');
    try appendJsonField(&body, false, "language", "bash");
    try appendJsonField(&body, true, "code", command);
    try body.append('}');
    const resp = try makeApiRequest(allocator, "POST", path, body.items, public_key, secret_key);

    // HTTP 202: command was handed off to a job (job_id without stdout, or pending/running/queued),
    // so poll GET /jobs/:id until a terminal status and return that job body.
    var job_id_copy: ?[]u8 = null;
    {
        const first = std.json.parseFromSlice(std.json.Value, allocator, resp, .{}) catch null;
        defer if (first) |f| f.deinit();
        if (first) |f| {
            if (f.value == .object) {
                const st = jsonStr(f.value, "status") orelse "";
                const is_pending = mem.eql(u8, st, "pending") or mem.eql(u8, st, "running") or mem.eql(u8, st, "queued");
                if (f.value.object.get("stdout") == null or is_pending) {
                    if (jsonStr(f.value, "job_id")) |pending| {
                        if (pending.len > 0) {
                            job_id_copy = allocator.dupe(u8, pending) catch |err| {
                                allocator.free(resp);
                                return err;
                            };
                        }
                    }
                }
            }
        }
    }
    const jid = job_id_copy orelse return resp;
    defer allocator.free(jid);
    allocator.free(resp);
    const job_body = (try cliPollServiceJob(allocator, jid, public_key, secret_key)) orelse {
        setLastError("session execute job did not reach a terminal status");
        return ApiError.HttpError;
    };
    return job_body;
}

// Service functions
pub fn serviceList(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return try makeApiRequest(allocator, "GET", "/services", "", public_key, secret_key);
}

pub fn serviceGet(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

pub fn serviceDestroy(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{service_id});
    defer allocator.free(path);
    return try makeApiRequestWithSudo(allocator, "DELETE", path, "", public_key, secret_key);
}

pub fn serviceFreeze(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/freeze", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn serviceUnfreeze(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/unfreeze", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn serviceLock(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/lock", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

fn hasAnyDomain(csv: []const u8) bool {
    var it = mem.splitScalar(u8, csv, ',');
    while (it.next()) |raw| {
        if (mem.trim(u8, raw, " \t\r\n").len > 0) return true;
    }
    return false;
}

pub fn updateServiceDomains(allocator: std.mem.Allocator, service_id: []const u8, action: []const u8, domains_csv: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    if (!mem.eql(u8, action, "custom_domains") and !mem.eql(u8, action, "add") and !mem.eql(u8, action, "remove")) {
        return error.InvalidDomainAction;
    }
    if ((mem.eql(u8, action, "add") or mem.eql(u8, action, "remove")) and !hasAnyDomain(domains_csv)) {
        return error.EmptyDomains;
    }
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/domains", .{service_id});
    defer allocator.free(path);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.appendSlice("{\"");
    try body.appendSlice(action);
    try body.appendSlice("\":");
    try writeDomainsJson(body.writer(), domains_csv);
    try body.append('}');
    return try makeApiRequest(allocator, "PUT", path, body.items, public_key, secret_key);
}

pub fn serviceUnlock(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/unlock", .{service_id});
    defer allocator.free(path);
    return try makeApiRequestWithSudo(allocator, "POST", path, "", public_key, secret_key);
}

pub fn serviceRedeploy(allocator: std.mem.Allocator, service_id: []const u8, bootstrap: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/redeploy", .{service_id});
    defer allocator.free(path);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.append('{');
    if (bootstrap) |b| try appendJsonField(&body, false, "bootstrap", b);
    try body.append('}');
    return try makeApiRequest(allocator, "POST", path, body.items, public_key, secret_key);
}

fn buildServiceForkBody(allocator: std.mem.Allocator, name: ?[]const u8, ports_csv: ?[]const u8, vcpu: ?i32, network_mode: ?[]const u8, start: ?bool) ![]u8 {
    if (vcpu) |v| {
        if (v < 1 or v > 8) return error.InvalidVcpu;
    }
    if (network_mode) |net| {
        if (!mem.eql(u8, net, "zerotrust") and !mem.eql(u8, net, "semitrusted")) {
            return error.InvalidNetworkMode;
        }
    }
    var body = std.ArrayList(u8).init(allocator);
    errdefer body.deinit();
    try body.append('{');
    var has_field = false;
    if (name) |n| {
        if (n.len > 0) {
            try appendJsonField(&body, has_field, "name", n);
            has_field = true;
        }
    }
    if (ports_csv) |p| {
        if (has_field) try body.append(',');
        try body.appendSlice("\"ports\":");
        if (!try writePortsJson(body.writer(), p)) return error.InvalidPorts;
        has_field = true;
    }
    if (vcpu) |v| {
        if (has_field) try body.append(',');
        try body.writer().print("\"vcpu\":{d}", .{v});
        has_field = true;
    }
    if (network_mode) |net| {
        try appendJsonField(&body, has_field, "network_mode", net);
        has_field = true;
    }
    if (start) |s| {
        if (has_field) try body.append(',');
        try body.appendSlice(if (s) "\"start\":true" else "\"start\":false");
    }
    try body.append('}');
    return try body.toOwnedSlice();
}

pub fn serviceFork(allocator: std.mem.Allocator, service_id: []const u8, name: ?[]const u8, ports_csv: ?[]const u8, vcpu: ?i32, network_mode: ?[]const u8, start: ?bool, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const body = try buildServiceForkBody(allocator, name, ports_csv, vcpu, network_mode, start);
    defer allocator.free(body);
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/fork", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, body, public_key, secret_key);
}

fn validateMaxUnattendedZig(max_unattended: ?i32) !void {
    if (max_unattended) |n| {
        if (n < 1 or n > 100) return error.InvalidMaxUnattended;
    }
}

fn buildCronSetBody(allocator: std.mem.Allocator, schedule: []const u8, command: []const u8, max_unattended: ?i32) ![]u8 {
    if (schedule.len == 0 or command.len == 0) return error.InvalidCronInput;
    try validateMaxUnattendedZig(max_unattended);
    var body = std.ArrayList(u8).init(allocator);
    errdefer body.deinit();
    try body.appendSlice("{\"entries\":[{");
    try appendJsonField(&body, false, "schedule", schedule);
    try appendJsonField(&body, true, "command", command);
    try body.appendSlice("}]");
    if (max_unattended) |n| {
        try body.writer().print(",\"max_unattended\":{d}", .{n});
    }
    try body.append('}');
    return try body.toOwnedSlice();
}

fn buildCronSyncBody(allocator: std.mem.Allocator, max_unattended: ?i32) ![]u8 {
    try validateMaxUnattendedZig(max_unattended);
    var body = std.ArrayList(u8).init(allocator);
    errdefer body.deinit();
    try body.appendSlice("{\"sync_crontab\":true");
    if (max_unattended) |n| {
        try body.writer().print(",\"max_unattended\":{d}", .{n});
    }
    try body.append('}');
    return try body.toOwnedSlice();
}

pub fn serviceCronGet(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

pub fn serviceCronSet(allocator: std.mem.Allocator, service_id: []const u8, schedule: []const u8, command: []const u8, max_unattended: ?i32, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const body = try buildCronSetBody(allocator, schedule, command, max_unattended);
    defer allocator.free(body);
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "PUT", path, body, public_key, secret_key);
}

pub fn serviceCronSync(allocator: std.mem.Allocator, service_id: []const u8, max_unattended: ?i32, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const body = try buildCronSyncBody(allocator, max_unattended);
    defer allocator.free(body);
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "PUT", path, body, public_key, secret_key);
}

pub fn serviceCronClear(allocator: std.mem.Allocator, service_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "DELETE", path, "", public_key, secret_key);
}

fn printServiceCronState(allocator: std.mem.Allocator, resp: []const u8, service_id: []const u8, updated: bool) void {
    const stdout = std.io.getStdOut().writer();
    if (updated) stdout.print("{s}Cron updated{s}\n", .{ GREEN, RESET }) catch {};
    const parsed = std.json.parseFromSlice(std.json.Value, allocator, resp, .{}) catch {
        stdout.print("Cron for {s}\n", .{service_id}) catch {};
        return;
    };
    defer parsed.deinit();
    var c = parsed.value;
    var has_nested = false;
    if (parsed.value == .object) {
        if (parsed.value.object.get("cron")) |nested| {
            if (nested == .object) {
                c = nested;
                has_nested = true;
            }
        }
    }
    if (updated and !has_nested) {
        if (c != .object or c.object.get("entries") == null) return;
    }
    stdout.print("Cron for {s}\n", .{service_id}) catch {};
    if (c != .object) return;
    if (c.object.get("paused")) |pv| {
        if (pv == .bool) {
            if (pv.bool) {
                const why = jsonStr(c, "pause_reason") orelse jsonStr(c, "paused_reason");
                if (why) |w| {
                    if (w.len > 0) stdout.print("  Paused: yes ({s})\n", .{w}) catch {} else stdout.print("  Paused: yes\n", .{}) catch {};
                } else {
                    stdout.print("  Paused: yes\n", .{}) catch {};
                }
            } else {
                stdout.print("  Paused: no\n", .{}) catch {};
            }
        }
    }
    const runs_v = c.object.get("unattended_runs");
    const max_v = c.object.get("max_unattended");
    const has_runs = runs_v != null and runs_v.? != .null;
    const has_max = max_v != null and max_v.? != .null;
    if (has_runs or has_max) {
        stdout.print("  Unattended runs: ", .{}) catch {};
        if (has_runs and runs_v.? == .integer) stdout.print("{d}", .{runs_v.?.integer}) catch {} else stdout.print("0", .{}) catch {};
        stdout.print("/", .{}) catch {};
        if (has_max and max_v.? == .integer) stdout.print("{d}\n", .{max_v.?.integer}) catch {} else stdout.print("N/A\n", .{}) catch {};
    }
    const next_run = jsonStr(c, "next_run_at") orelse jsonStr(c, "next_run");
    stdout.print("  Next run: {s}\n", .{if (next_run != null and next_run.?.len > 0) next_run.? else "N/A"}) catch {};
    if (c.object.get("entries")) |ev| {
        if (ev == .array and ev.array.items.len > 0) {
            stdout.print("  Entries:\n", .{}) catch {};
            for (ev.array.items) |item| {
                if (item != .object) continue;
                const sched = jsonStr(item, "schedule") orelse "?";
                const cmd_s = jsonStr(item, "command") orelse "";
                const enext = jsonStr(item, "next_run_at");
                if (enext) |en| {
                    if (en.len > 0) {
                        stdout.print("    {s}  {s}   (next {s})\n", .{ sched, cmd_s, en }) catch {};
                        continue;
                    }
                }
                stdout.print("    {s}  {s}\n", .{ sched, cmd_s }) catch {};
            }
        } else {
            stdout.print("  Entries: none\n", .{}) catch {};
        }
    } else {
        stdout.print("  Entries: none\n", .{}) catch {};
    }
    const rec = c.object.get("recent_runs") orelse c.object.get("runs");
    if (rec) |rv| {
        if (rv == .array and rv.array.items.len > 0) {
            stdout.print("  Recent runs:\n", .{}) catch {};
            for (rv.array.items) |item| {
                if (item != .object) continue;
                const at = jsonStr(item, "started_at") orelse jsonStr(item, "ran_at") orelse jsonStr(item, "at") orelse "?";
                stdout.print("    {s}", .{at}) catch {};
                if (jsonStr(item, "status")) |st| {
                    if (st.len > 0) stdout.print("  {s}", .{st}) catch {};
                }
                if (item.object.get("exit_code")) |ex| {
                    if (ex == .integer) stdout.print("  exit {d}", .{ex.integer}) catch {};
                }
                const dur = item.object.get("duration_ms") orelse item.object.get("ms");
                if (dur) |dv| {
                    if (dv == .integer) stdout.print("  {d}ms", .{dv.integer}) catch {};
                }
                if (jsonStr(item, "command")) |cmd_s| {
                    if (cmd_s.len > 0) stdout.print("  {s}", .{cmd_s}) catch {};
                }
                stdout.print("\n", .{}) catch {};
            }
        }
    }
}

pub fn serviceLogs(allocator: std.mem.Allocator, service_id: []const u8, all: bool, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = if (all)
        try std.fmt.allocPrint(allocator, "/services/{s}/logs?all=true", .{service_id})
    else
        try std.fmt.allocPrint(allocator, "/services/{s}/logs", .{service_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

pub fn serviceExecute(allocator: std.mem.Allocator, service_id: []const u8, command: []const u8, timeout_ms: ?u32, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/execute", .{service_id});
    defer allocator.free(path);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.append('{');
    try appendJsonField(&body, false, "command", command);
    if (timeout_ms) |t| try body.writer().print(",\"timeout\":{d}", .{t});
    try body.append('}');
    const resp = try makeApiRequest(allocator, "POST", path, body.items, public_key, secret_key);

    // HTTP 202: our command was handed off to a job (job_id, no stdout yet),
    // so poll GET /jobs/:id until a terminal status and return that job body.
    var job_id_copy: ?[]u8 = null;
    {
        const first = std.json.parseFromSlice(std.json.Value, allocator, resp, .{}) catch null;
        defer if (first) |f| f.deinit();
        if (first) |f| {
            if (f.value == .object and f.value.object.get("stdout") == null) {
                if (jsonStr(f.value, "job_id")) |pending| {
                    job_id_copy = allocator.dupe(u8, pending) catch |err| {
                        allocator.free(resp);
                        return err;
                    };
                }
            }
        }
    }
    const jid = job_id_copy orelse return resp;
    defer allocator.free(jid);
    allocator.free(resp);
    const job_body = (try cliPollServiceJob(allocator, jid, public_key, secret_key)) orelse {
        setLastError("service execute job did not reach a terminal status");
        return ApiError.HttpError;
    };
    return job_body;
}

pub fn serviceResize(allocator: std.mem.Allocator, service_id: []const u8, vcpu: u32, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    // PATCH /services/:id with {"vcpu": N} (there is no /resize route)
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{service_id});
    defer allocator.free(path);
    const body = try std.fmt.allocPrint(allocator, "{{\"vcpu\":{d}}}", .{vcpu});
    defer allocator.free(body);
    return try makeApiRequest(allocator, "PATCH", path, body, public_key, secret_key);
}

// Snapshot functions
pub fn snapshotList(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return try makeApiRequest(allocator, "GET", "/snapshots", "", public_key, secret_key);
}

pub fn snapshotGet(allocator: std.mem.Allocator, snapshot_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(snapshot_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}", .{snapshot_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

pub fn snapshotRestore(allocator: std.mem.Allocator, snapshot_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(snapshot_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/restore", .{snapshot_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn snapshotDelete(allocator: std.mem.Allocator, snapshot_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(snapshot_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}", .{snapshot_id});
    defer allocator.free(path);
    return try makeApiRequestWithSudo(allocator, "DELETE", path, "", public_key, secret_key);
}

pub fn snapshotLock(allocator: std.mem.Allocator, snapshot_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(snapshot_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/lock", .{snapshot_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn snapshotUnlock(allocator: std.mem.Allocator, snapshot_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(snapshot_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/unlock", .{snapshot_id});
    defer allocator.free(path);
    return try makeApiRequestWithSudo(allocator, "POST", path, "", public_key, secret_key);
}

pub fn snapshotClone(allocator: std.mem.Allocator, snapshot_id: []const u8, clone_type: []const u8, name: ?[]const u8, shell: ?[]const u8, ports: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(snapshot_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/clone", .{snapshot_id});
    defer allocator.free(path);
    var body = std.ArrayList(u8).init(allocator);
    defer body.deinit();
    try body.append('{');
    const ct = if (clone_type.len > 0) clone_type else "session";
    try appendJsonField(&body, false, "type", ct);
    if (name) |n| {
        if (n.len > 0) try appendJsonField(&body, true, "name", n);
    }
    if (shell) |s| {
        if (s.len > 0) try appendJsonField(&body, true, "shell", s);
    }
    if (ports) |p| {
        if (p.len > 0) {
            try body.appendSlice(",\"ports\":");
            if (!try writePortsJson(body.writer(), p)) return error.InvalidPorts;
        }
    }
    try body.append('}');
    return try makeApiRequest(allocator, "POST", path, body.items, public_key, secret_key);
}

pub fn snapshotSession(allocator: std.mem.Allocator, session_id: []const u8, name: ?[]const u8, hot: bool, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(session_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/sessions/{s}/snapshot", .{session_id});
    defer allocator.free(path);
    const body = try snapshotBody(allocator, name, hot);
    defer allocator.free(body);
    return try makeApiRequest(allocator, "POST", path, body, public_key, secret_key);
}

pub fn snapshotService(allocator: std.mem.Allocator, service_id: []const u8, name: ?[]const u8, hot: bool, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/snapshot", .{service_id});
    defer allocator.free(path);
    const body = try snapshotBody(allocator, name, hot);
    defer allocator.free(body);
    return try makeApiRequest(allocator, "POST", path, body, public_key, secret_key);
}

// Image functions
pub fn imageList(allocator: std.mem.Allocator, filter: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (filter) |fl| {
        if (fl.len > 0 and !validPathId(fl)) return error.InvalidPathId;
    }
    const path = if (filter != null and filter.?.len > 0)
        try std.fmt.allocPrint(allocator, "/images/{s}", .{filter.?})
    else
        try allocator.dupe(u8, "/images");
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

pub fn imageGet(allocator: std.mem.Allocator, image_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(image_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/images/{s}", .{image_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "GET", path, "", public_key, secret_key);
}

pub fn imageDelete(allocator: std.mem.Allocator, image_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(image_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/images/{s}", .{image_id});
    defer allocator.free(path);
    return try makeApiRequestWithSudo(allocator, "DELETE", path, "", public_key, secret_key);
}

pub fn imageLock(allocator: std.mem.Allocator, image_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(image_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/images/{s}/lock", .{image_id});
    defer allocator.free(path);
    return try makeApiRequest(allocator, "POST", path, "", public_key, secret_key);
}

pub fn imageUnlock(allocator: std.mem.Allocator, image_id: []const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    if (!validPathId(image_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/images/{s}/unlock", .{image_id});
    defer allocator.free(path);
    return try makeApiRequestWithSudo(allocator, "POST", path, "", public_key, secret_key);
}

// PaaS Logs (CLI_SPEC.md "PaaS Logs Command"): GET {portal}/logs/{source}[/stream],
// query percent-encoded, HMAC over "ts:GET:/logs/{source}:" (path only).

fn pctAppend(list: *std.ArrayList(u8), v: []const u8) !void {
    for (v) |c| {
        if (std.ascii.isAlphanumeric(c) or c == '-' or c == '_' or c == '.' or c == '~') {
            try list.append(c);
        } else {
            try list.writer().print("%{X:0>2}", .{c});
        }
    }
}

fn addQuery(list: *std.ArrayList(u8), key: []const u8, val: ?[]const u8) !void {
    const v = val orelse return;
    if (v.len == 0) return;
    try list.append(if (mem.indexOfScalar(u8, list.items, '?') != null) '&' else '?');
    try list.appendSlice(key);
    try list.append('=');
    try pctAppend(list, v);
}

fn logsPath(allocator: std.mem.Allocator, source: []const u8, stream: bool) ![]u8 {
    const src = if (source.len == 0) "all" else source;
    return if (stream) try std.fmt.allocPrint(allocator, "/logs/{s}/stream", .{src}) else try std.fmt.allocPrint(allocator, "/logs/{s}", .{src});
}

const PortalAuth = struct {
    auth: []u8,
    ts: []u8,
    sig: []u8,
    fn deinit(self: PortalAuth, allocator: std.mem.Allocator) void {
        allocator.free(self.auth);
        allocator.free(self.ts);
        allocator.free(self.sig);
    }
};

// Auth header lines for a private curl -K config (see portalAuthConfig).
// Secret key stays in-process; only the signature leaves.
fn portalAuth(allocator: std.mem.Allocator, path: []const u8, public_key: []const u8, secret_key: []const u8) !PortalAuth {
    const ts = try getTimestamp(allocator);
    defer allocator.free(ts);
    const message = try std.fmt.allocPrint(allocator, "{s}:GET:{s}:", .{ ts, path });
    defer allocator.free(message);
    const sig = try computeHmac(allocator, secret_key, message);
    defer allocator.free(sig);
    return .{
        .auth = try std.fmt.allocPrint(allocator, "Authorization: Bearer {s}", .{public_key}),
        .ts = try std.fmt.allocPrint(allocator, "X-Timestamp: {s}", .{ts}),
        .sig = try std.fmt.allocPrint(allocator, "X-Signature: {s}", .{sig}),
    };
}

/// Write portal auth headers (plus `extra`) to a private 0600 curl -K config.
/// Caller deinits the returned TempFile after curl exits.
fn portalAuthConfig(allocator: std.mem.Allocator, h: PortalAuth, extra: []const []const u8) !TempFile {
    var cfg = std.ArrayList(u8).init(allocator);
    defer cfg.deinit();
    for (extra) |x| try appendCfgHeader(&cfg, x);
    try appendCfgHeader(&cfg, h.auth);
    try appendCfgHeader(&cfg, h.ts);
    try appendCfgHeader(&cfg, h.sig);
    return try createPrivateTemp(allocator, "cfg", cfg.items);
}

/// Raw portal logs fetch. Caller frees .body.
fn logsFetchRaw(allocator: std.mem.Allocator, source: []const u8, lines: u32, since: ?[]const u8, grep: ?[]const u8, level: ?[]const u8, public_key: []const u8, secret_key: []const u8) !CurlResult {
    const path = try logsPath(allocator, source, false);
    defer allocator.free(path);
    var url = std.ArrayList(u8).init(allocator);
    defer url.deinit();
    try url.writer().print("{s}{s}?lines={d}", .{ portalBase(), path, lines });
    try addQuery(&url, "since", since);
    try addQuery(&url, "grep", grep);
    try addQuery(&url, "level", level);
    const h = try portalAuth(allocator, path, public_key, secret_key);
    defer h.deinit(allocator);
    const cfg_file = try portalAuthConfig(allocator, h, &.{});
    defer cfg_file.deinit(allocator);
    // -D dumps response headers to a private temp file for Retry-After.
    const header_file = try createPrivateTemp(allocator, "hdr", "");
    defer header_file.deinit(allocator);
    const run = std.process.Child.run(.{
        .allocator = allocator,
        .argv = &[_][]const u8{ "curl", "-s", "--connect-timeout", "30", "--max-time", "120", "-X", "GET", url.items, "-K", cfg_file.path, "-A", "un-cli/2.0", "-D", header_file.path, "-w", "\n%{http_code}" },
        .max_output_bytes = 64 * 1024 * 1024,
    }) catch return CurlResult{ .body = try allocator.dupe(u8, ""), .status = 0 };
    defer allocator.free(run.stdout);
    defer allocator.free(run.stderr);
    const split = mem.lastIndexOfScalar(u8, run.stdout, '\n');
    const status_str = mem.trim(u8, if (split) |i| run.stdout[i + 1 ..] else run.stdout, &std.ascii.whitespace);
    const status = std.fmt.parseInt(i32, status_str, 10) catch 0;
    const resp_body = try allocator.dupe(u8, if (split) |i| run.stdout[0..i] else "");
    if (isPaymentRateError(status, resp_body)) {
        printPaymentRateError(status, resp_body, retryAfterFromHeaders(allocator, header_file.path));
        setLastError(paymentRateLastError(status));
    }
    return CurlResult{ .body = resp_body, .status = status };
}

// PaaS Logs functions
pub fn logsFetch(allocator: std.mem.Allocator, source: ?[]const u8, lines: ?u32, since: ?[]const u8, grep: ?[]const u8, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    const r = try logsFetchRaw(allocator, source orelse "all", std.math.clamp(lines orelse 100, 1, 10000), since, grep, null, public_key, secret_key);
    return r.body;
}

fn paasCursorPath(allocator: std.mem.Allocator) !?[]u8 {
    const home = std.posix.getenv("HOME") orelse return null;
    if (home.len == 0) return null;
    return try std.fmt.allocPrint(allocator, "{s}/.unsandbox/paas_log_cursor", .{home});
}

// A non-empty --cursor-file wins and never consults HOME; null/empty falls
// back to the default ~/.unsandbox/paas_log_cursor. Caller frees.
fn resolvePaasCursorPath(allocator: std.mem.Allocator, cursor_file: ?[]const u8) !?[]u8 {
    if (cursor_file) |c| {
        if (c.len > 0) return try allocator.dupe(u8, c);
    }
    return try paasCursorPath(allocator);
}

// Seconds since the last successful fetch as "Ns" (min 5), or null. Caller frees.
fn readPaasCursor(allocator: std.mem.Allocator, cursor_file: ?[]const u8) !?[]u8 {
    const p = (try resolvePaasCursorPath(allocator, cursor_file)) orelse return null;
    defer allocator.free(p);
    // O_NOFOLLOW: a symlinked cursor is refused.
    const data = readFileNoFollow(allocator, p, 64) orelse return null;
    defer allocator.free(data);
    const ts = std.fmt.parseInt(i64, mem.trim(u8, data, &std.ascii.whitespace), 10) catch return null;
    if (ts <= 0) return null;
    var ago = std.time.timestamp() - ts;
    if (ago < 5) ago = 5;
    return try std.fmt.allocPrint(allocator, "{d}s", .{ago});
}

/// Open path read-only with O_NOFOLLOW (a symlink at the final component is
/// refused by the kernel with ELOOP) and require a regular file.
fn openNoFollow(path: []const u8) ?fs.File {
    const fd = std.posix.open(path, .{ .ACCMODE = .RDONLY, .NOFOLLOW = true, .CLOEXEC = true }, 0) catch return null;
    const f = fs.File{ .handle = fd };
    const st = f.stat() catch {
        f.close();
        return null;
    };
    if (st.kind != .file) {
        f.close();
        return null;
    }
    return f;
}

/// Read a whole regular file without following a symlink. Caller frees.
fn readFileNoFollow(allocator: std.mem.Allocator, path: []const u8, max_bytes: usize) ?[]u8 {
    const f = openNoFollow(path) orelse return null;
    defer f.close();
    return f.readToEndAlloc(allocator, max_bytes) catch null;
}

/// Atomic, symlink-safe, private write. Refuses a symlink at path (readLink
/// succeeds on any symlink, dangling ones too), creates a random temp file in
/// the same directory with O_CREAT|O_EXCL and mode 0600 before any byte is
/// written, syncs, then renames it over path. The temp file is removed on any
/// failure. Returns true on success.
fn writePrivateAtomic(allocator: std.mem.Allocator, path: []const u8, contents: []const u8) bool {
    return writePrivateAtomicMode(allocator, path, contents, 0o600);
}

/// writePrivateAtomic with a final `mode` (e.g. 0o700 for an executable
/// bootstrap) applied to our temp fd after writing and before our rename.
fn writePrivateAtomicMode(allocator: std.mem.Allocator, path: []const u8, contents: []const u8, mode: u32) bool {
    var link_buf: [4096]u8 = undefined;
    if (fs.cwd().readLink(path, &link_buf)) |_| {
        return false;
    } else |err| switch (err) {
        error.NotLink, error.FileNotFound => {},
        else => return false,
    }
    const dir = fs.path.dirname(path) orelse ".";
    var attempt: u8 = 0;
    while (attempt < 16) : (attempt += 1) {
        const tmp = std.fmt.allocPrint(allocator, "{s}/.{s}.{x}.tmp", .{ dir, fs.path.basename(path), std.crypto.random.int(u64) }) catch return false;
        defer allocator.free(tmp);
        const f = fs.cwd().createFile(tmp, .{ .exclusive = true, .mode = 0o600 }) catch |err| {
            if (err == error.PathAlreadyExists) continue;
            return false;
        };
        var ok = true;
        f.writeAll(contents) catch {
            ok = false;
        };
        if (ok and @import("builtin").os.tag != .windows and mode != 0o600) f.chmod(@intCast(mode)) catch {
            ok = false;
        };
        if (ok) f.sync() catch {
            ok = false;
        };
        f.close();
        if (ok) fs.cwd().rename(tmp, path) catch {
            ok = false;
        };
        if (!ok) fs.cwd().deleteFile(tmp) catch {};
        return ok;
    }
    return false;
}

fn writePaasCursor(allocator: std.mem.Allocator, cursor_file: ?[]const u8) void {
    const custom = if (cursor_file) |c| c.len > 0 else false;
    const p = (resolvePaasCursorPath(allocator, cursor_file) catch return) orelse return;
    defer allocator.free(p);
    if (!custom) {
        // Default path only: create/chmod ~/.unsandbox as 0700. A custom
        // --cursor-file never creates or chmods its parent directory.
        if (fs.path.dirname(p)) |d| {
            std.posix.mkdir(d, 0o700) catch |err| switch (err) {
                error.PathAlreadyExists => {},
                else => return,
            };
            var dir = fs.cwd().openDir(d, .{ .no_follow = true }) catch return;
            defer dir.close();
            dir.chmod(0o700) catch {};
        }
    }
    var buf: [32]u8 = undefined;
    const line = std.fmt.bufPrint(&buf, "{d}\n", .{std.time.timestamp()}) catch return;
    _ = writePrivateAtomic(allocator, p, line);
}

fn jsonStr(v: std.json.Value, key: []const u8) ?[]const u8 {
    if (v != .object) return null;
    const x = v.object.get(key) orelse return null;
    return if (x == .string) x.string else null;
}

fn printPaasError(allocator: std.mem.Allocator, status: i32, body: []const u8) void {
    const stderr = std.io.getStdErr().writer();
    if (std.json.parseFromSlice(std.json.Value, allocator, body, .{})) |parsed| {
        defer parsed.deinit();
        if (jsonStr(parsed.value, "error")) |e| {
            stderr.print("Error: HTTP {d} \u{2014} {s}\n", .{ status, e }) catch {};
            return;
        }
    } else |_| {}
    stderr.print("Error: HTTP {d}\n", .{status}) catch {};
}

fn paasLogsHelp() void {
    std.debug.print(
        \\Usage: un paas logs [options]
        \\
        \\Fetch or stream PaaS production logs.
        \\
        \\Sources:
        \\  --all              All sources (default)
        \\  --api              API server logs
        \\  --portal           Portal server logs
        \\  --pool NODE        Pool node logs (e.g., cammy, ai)
        \\  --source SOURCE    Source string (api, portal, pool/cammy, all)
        \\
        \\Options:
        \\  --lines N, -n N    Number of lines (default: 100, max: 10000)
        \\  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)
        \\  --grep PATTERN     Filter log lines by pattern
        \\  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
        \\  --follow, -f       Follow logs in real-time (Ctrl+C to stop)
        \\  --json             Output raw JSON response
        \\  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
        \\  -p KEY             Public key
        \\  -k KEY             Secret key
        \\  -h                 Show this help
        \\
        \\Examples:
        \\  un paas logs                             # last 100 lines from all sources
        \\  un paas logs --api --lines 500           # last 500 API log lines
        \\  un paas logs --portal --grep error       # portal logs matching 'error'
        \\  un paas logs --pool cammy --since 1h     # cammy pool logs from last hour
        \\  un paas logs -l warning                  # warnings and above from all sources
        \\  un paas logs --follow                    # follow all logs in real-time
        \\  un paas logs --follow -l warning         # follow warnings+ in real-time
        \\
        \\Requires a partner API key with log access enabled.
        \\
    , .{});
}

/// `un paas ...`; args[0] is the program, args[1] == "paas".
fn cmdPaas(allocator: std.mem.Allocator, args: []const [:0]u8, public_key: []const u8, secret_key: []const u8) !u8 {
    if (args.len < 3) {
        std.debug.print("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.\n", .{});
        return 1;
    }
    if (!mem.eql(u8, args[2], "logs")) {
        std.debug.print("Error: Unknown paas command '{s}'\nRun 'un paas' for available commands.\n", .{args[2]});
        return 1;
    }
    var source: []const u8 = "all";
    var pool_buf: [256]u8 = undefined;
    var lines: u32 = 100;
    var since: ?[]const u8 = null;
    var grep: ?[]const u8 = null;
    var level: ?[]const u8 = null;
    var cursor_file: ?[]const u8 = null;
    var follow = false;
    var json_out = false;
    var i: usize = 3;
    while (i < args.len) : (i += 1) {
        const a = args[i];
        const has_next = i + 1 < args.len;
        if ((mem.eql(u8, a, "-p") or mem.eql(u8, a, "-k") or mem.eql(u8, a, "--account")) and has_next) {
            i += 1; // resolved by main's pre-scan
        } else if (mem.eql(u8, a, "--source") and has_next) {
            i += 1;
            source = args[i];
        } else if (mem.eql(u8, a, "--all")) {
            source = "all";
        } else if (mem.eql(u8, a, "--api")) {
            source = "api";
        } else if (mem.eql(u8, a, "--portal")) {
            source = "portal";
        } else if (mem.eql(u8, a, "--pool") and has_next) {
            i += 1;
            source = std.fmt.bufPrint(&pool_buf, "pool/{s}", .{args[i]}) catch "all";
        } else if ((mem.eql(u8, a, "--lines") or mem.eql(u8, a, "-n")) and has_next) {
            i += 1;
            const n = std.fmt.parseInt(i64, args[i], 10) catch 0;
            lines = @intCast(std.math.clamp(n, 1, 10000));
        } else if (mem.eql(u8, a, "--since") and has_next) {
            i += 1;
            since = args[i];
        } else if (mem.eql(u8, a, "--grep") and has_next) {
            i += 1;
            grep = args[i];
        } else if ((mem.eql(u8, a, "--level") or mem.eql(u8, a, "-l")) and has_next) {
            i += 1;
            level = args[i];
        } else if (mem.eql(u8, a, "--follow") or mem.eql(u8, a, "-f")) {
            follow = true;
        } else if (mem.eql(u8, a, "--json")) {
            json_out = true;
        } else if (mem.eql(u8, a, "--cursor-file") and has_next) {
            i += 1;
            cursor_file = args[i];
        } else if (mem.startsWith(u8, a, "--cursor-file=")) {
            cursor_file = a["--cursor-file=".len..];
        } else if (mem.eql(u8, a, "-h") or mem.eql(u8, a, "--help")) {
            paasLogsHelp();
            return 0;
        }
    }
    if (public_key.len == 0) {
        std.debug.print("Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n", .{});
        return 1;
    }
    if (follow) return try streamPaasLogs(allocator, source, grep, level, public_key, secret_key);

    const cursor = if (since == null) try readPaasCursor(allocator, cursor_file) else null;
    defer if (cursor) |c| allocator.free(c);
    const eff_since: []const u8 = since orelse (cursor orelse "5m");
    const r = try logsFetchRaw(allocator, source, lines, eff_since, grep, level, public_key, secret_key);
    defer allocator.free(r.body);
    if (r.status == 0) {
        std.debug.print("Error: Network error fetching logs\n", .{});
        return 1;
    }
    if (r.status != 200) {
        // 402 / 429 / credit-403 were already reported (with Retry-After) by logsFetchRaw.
        if (!isPaymentRateError(r.status, r.body)) printPaasError(allocator, r.status, r.body);
        return 1;
    }
    writePaasCursor(allocator, cursor_file);
    const stdout = std.io.getStdOut().writer();
    if (json_out) {
        try stdout.print("{s}\n", .{r.body});
        return 0;
    }
    const parsed = std.json.parseFromSlice(std.json.Value, allocator, r.body, .{}) catch {
        std.debug.print("Error: Invalid response format\n", .{});
        return 1;
    };
    defer parsed.deinit();
    const root = parsed.value;
    const arr = if (root == .object) root.object.get("lines") else null;
    if (arr == null or arr.? != .array) {
        std.debug.print("Error: Invalid response format\n", .{});
        return 1;
    }
    const is_all = root.object.get("sources") != null;
    for (arr.?.array.items) |item| {
        if (item == .string) {
            try stdout.print("{s}\n", .{item.string});
        } else if (jsonStr(item, "line")) |ln| {
            if (is_all) {
                if (jsonStr(item, "source")) |src| {
                    try stdout.print("\x1b[36m{s: <12}\x1b[0m {s}\n", .{ src, ln });
                    continue;
                }
            }
            try stdout.print("{s}\n", .{ln});
        }
    }
    return 0;
}

const STATUS_MARK = "__UNSB_HTTP_STATUS__";

// Follow {portal}/logs/{source}/stream via curl -N; reconnects (2s doubling to 30s)
// with since= covering the gap and a fresh signature. 401/403 is fatal.
fn streamPaasLogs(allocator: std.mem.Allocator, source: []const u8, grep: ?[]const u8, level: ?[]const u8, public_key: []const u8, secret_key: []const u8) !u8 {
    const path = try logsPath(allocator, source, true);
    defer allocator.free(path);
    var base = std.ArrayList(u8).init(allocator);
    defer base.deinit();
    try base.writer().print("{s}{s}", .{ portalBase(), path });
    try addQuery(&base, "grep", grep);
    try addQuery(&base, "level", level);
    std.debug.print("Streaming {s} logs... (Ctrl+C to stop)\n", .{source});
    const stdout = std.io.getStdOut().writer();
    var delay: u64 = 2;
    var last_recv: i64 = 0;
    var reconnect = false;
    while (true) {
        var url = std.ArrayList(u8).init(allocator);
        defer url.deinit();
        try url.appendSlice(base.items);
        if (reconnect and last_recv > 0) {
            var gap = std.time.timestamp() - last_recv + 5;
            if (gap < 10) gap = 10;
            try url.writer().print("{c}since={d}s", .{ @as(u8, if (mem.indexOfScalar(u8, url.items, '?') != null) '&' else '?'), gap });
        }
        const h = try portalAuth(allocator, path, public_key, secret_key);
        defer h.deinit(allocator);
        const connected_at = std.time.timestamp();
        // -D dumps response headers to a private temp file for Retry-After.
        const header_file = try createPrivateTemp(allocator, "hdr", "");
        defer header_file.deinit(allocator);
        // Auth headers via a private 0600 -K config; deleted at the end of
        // this iteration, after child.wait().
        const cfg_file = try portalAuthConfig(allocator, h, &.{});
        defer cfg_file.deinit(allocator);
        // Bounded capture of non-SSE body bytes (402/429/403 JSON error body).
        var err_body = std.ArrayList(u8).init(allocator);
        defer err_body.deinit();
        var child = std.process.Child.init(&[_][]const u8{ "curl", "-s", "-N", "--http1.1", "-H", "Accept: text/event-stream", "-K", cfg_file.path, "-A", "un-cli/2.0", "-D", header_file.path, "-w", "\n" ++ STATUS_MARK ++ "%{http_code}\n", url.items }, allocator);
        child.stdout_behavior = .Pipe;
        child.stderr_behavior = .Ignore;
        try child.spawn();
        var status: i32 = 0;
        var br = std.io.bufferedReader(child.stdout.?.reader());
        const reader = br.reader();
        var line_buf = std.ArrayList(u8).init(allocator);
        defer line_buf.deinit();
        while (true) {
            line_buf.clearRetainingCapacity();
            reader.streamUntilDelimiter(line_buf.writer(), '\n', null) catch break;
            const line = line_buf.items;
            if (mem.startsWith(u8, line, STATUS_MARK)) {
                status = std.fmt.parseInt(i32, mem.trim(u8, line[STATUS_MARK.len..], &std.ascii.whitespace), 10) catch 0;
                continue;
            }
            if (!mem.startsWith(u8, line, "data:")) {
                const room = 4096 - err_body.items.len;
                if (room > 0) {
                    const take = @min(room, line.len);
                    try err_body.appendSlice(line[0..take]);
                    if (err_body.items.len < 4096) try err_body.append('\n');
                }
                continue;
            }
            const data = mem.trimLeft(u8, line[5..], " ");
            if (data.len == 0 or mem.eql(u8, data, ":keepalive")) continue;
            if (std.json.parseFromSlice(std.json.Value, allocator, data, .{})) |parsed| {
                defer parsed.deinit();
                if (jsonStr(parsed.value, "line")) |ln| {
                    try stdout.print("\x1b[36m{s: <12}\x1b[0m {s}\n", .{ jsonStr(parsed.value, "source") orelse source, ln });
                    last_recv = std.time.timestamp();
                }
            } else |_| {
                try stdout.print("{s}\n", .{data});
                last_recv = std.time.timestamp();
            }
        }
        _ = child.wait() catch {};
        if (isPaymentRateError(status, err_body.items)) {
            printPaymentRateError(status, err_body.items, retryAfterFromHeaders(allocator, header_file.path));
            setLastError(paymentRateLastError(status));
            return 1;
        }
        if (status == 401 or status == 403) {
            std.debug.print("Error: HTTP {d} (auth failed)\n", .{status});
            return 1;
        }
        if (status != 0 and status != 200 and status < 500) {
            std.debug.print("Error: HTTP {d}\n", .{status});
            return 1;
        }
        if (status == 0 and !reconnect and last_recv == 0) {
            std.debug.print("Error: Stream error: could not connect\n", .{});
            return 1;
        }
        if (std.time.timestamp() - connected_at > 30) delay = 2;
        std.time.sleep(delay * std.time.ns_per_s);
        delay = @min(delay * 2, 30);
        reconnect = true;
    }
}

// Key validation
pub fn validateKeys(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8) ![]const u8 {
    return try makeApiRequest(allocator, "POST", "/keys/validate", "", public_key, secret_key);
}

// Utility functions
pub fn hmacSign(allocator: std.mem.Allocator, secret_key: []const u8, message: []const u8) ![]const u8 {
    return try computeHmac(allocator, secret_key, message);
}

pub fn healthCheck(allocator: std.mem.Allocator) !bool {
    const url = try std.fmt.allocPrint(allocator, "{s}/health", .{apiBase()});
    defer allocator.free(url);

    // curl argv directly (no shell), so apiBase() is never shell-interpreted;
    // bounded so an unreachable API cannot hang our caller.
    const result = try std.process.Child.run(.{
        .allocator = allocator,
        .argv = &[_][]const u8{ "curl", "-s", "--connect-timeout", "10", "--max-time", "10", "-o", "/dev/null", "-w", "%{http_code}", url },
    });
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    const trimmed = mem.trim(u8, result.stdout, &std.ascii.whitespace);
    return mem.eql(u8, trimmed, "200");
}

pub fn version() []const u8 {
    return SDK_VERSION;
}

var last_error_msg: []const u8 = "";

pub fn setLastError(msg: []const u8) void {
    last_error_msg = msg;
}

pub fn lastError() []const u8 {
    return last_error_msg;
}

fn cmdServiceEnv(allocator: std.mem.Allocator, action: []const u8, target: []const u8, envs: std.ArrayList([]const u8), env_file: ?[]const u8, public_key: []const u8, secret_key: []const u8) !u8 {
    if (mem.eql(u8, action, "status")) {
        if (!cliRequirePathId(target)) return 1;
        const path = try std.fmt.allocPrint(allocator, "/services/{s}/env", .{target});
        defer allocator.free(path);
        if (!try cliCall(allocator, "GET", path, "", public_key, secret_key)) return 1;
    } else if (mem.eql(u8, action, "set")) {
        if (envs.items.len == 0 and env_file == null) {
            std.debug.print("{s}Error: No environment variables specified. Use -e KEY=VALUE or --env-file FILE{s}\n", .{ RED, RESET });
            return 1;
        }
        const content = try buildEnvContent(allocator, envs, env_file);
        defer allocator.free(content);

        if (content.len > MAX_ENV_CONTENT_SIZE) {
            std.debug.print("{s}Error: Environment content exceeds 64KB limit{s}\n", .{ RED, RESET });
            return 1;
        }

        if (!cliRequirePathId(target)) return 1;
        const path = try std.fmt.allocPrint(allocator, "/services/{s}/env", .{target});
        defer allocator.free(path);

        if (!try execCurlPut(allocator, path, content, public_key, secret_key)) return 1;
        std.debug.print("{s}Vault updated for service {s}{s}\n", .{ GREEN, target, RESET });
    } else if (mem.eql(u8, action, "export")) {
        if (!cliRequirePathId(target)) return 1;
        const path = try std.fmt.allocPrint(allocator, "/services/{s}/env/export", .{target});
        defer allocator.free(path);
        if (!try cliCall(allocator, "POST", path, "", public_key, secret_key)) return 1;
    } else if (mem.eql(u8, action, "delete")) {
        if (!cliRequirePathId(target)) return 1;
        const path = try std.fmt.allocPrint(allocator, "/services/{s}/env", .{target});
        defer allocator.free(path);
        const resp = (try cliFetch(allocator, "DELETE", path, "", public_key, secret_key)) orelse return 1;
        allocator.free(resp);
        std.debug.print("{s}Vault deleted for service {s}{s}\n", .{ GREEN, target, RESET });
    } else {
        std.debug.print("{s}Error: Unknown env action: {s}{s}\n", .{ RED, action, RESET });
        std.debug.print("Usage: un service env <status|set|export|delete> <service_id>\n", .{});
        return 1;
    }
    return 0;
}

fn serviceEnvSet(allocator: std.mem.Allocator, service_id: []const u8, content: []const u8, public_key: []const u8, secret_key: []const u8) !bool {
    if (!validPathId(service_id)) return error.InvalidPathId;
    const path = try std.fmt.allocPrint(allocator, "/services/{s}/env", .{service_id});
    defer allocator.free(path);
    return try execCurlPut(allocator, path, content, public_key, secret_key);
}

const InputFileArg = struct {
    path: []const u8,
    preserve_path: bool,
};

fn buildInputFilesJson(allocator: std.mem.Allocator, files: std.ArrayList(InputFileArg)) ![]u8 {
    if (files.items.len == 0) {
        return try allocator.dupe(u8, "");
    }

    var list = std.ArrayList(u8).init(allocator);
    defer list.deinit();

    try list.appendSlice(",\"input_files\":[");

    for (files.items, 0..) |item, i| {
        if (i > 0) try list.append(',');

        var filename: []const u8 = item.path;
        if (!item.preserve_path) {
            if (mem.lastIndexOfScalar(u8, item.path, '/')) |idx| {
                filename = item.path[idx + 1 ..];
            }
        }

        // Base64 encode file content
        const content = try base64EncodeFile(allocator, item.path);
        defer allocator.free(content);

        const filename_esc = try jsonEscapeAlloc(allocator, filename);
        defer allocator.free(filename_esc);
        const entry = try std.fmt.allocPrint(allocator, "{{\"filename\":\"{s}\",\"content\":\"{s}\"}}", .{ filename_esc, content });
        defer allocator.free(entry);

        try list.appendSlice(entry);
    }

    try list.append(']');

    return list.toOwnedSlice();
}

/// Strict basename check for a server-supplied artifact filename: non-empty,
/// at most 255 bytes, not "." or "..", no leading "-", no "/" or "\\", and
/// no control bytes (< 0x20) or DEL (0x7F).
fn isSafeArtifactFilename(name: []const u8) bool {
    if (name.len == 0 or name.len > 255) return false;
    if (mem.eql(u8, name, ".") or mem.eql(u8, name, "..")) return false;
    if (name[0] == '-') return false;
    for (name) |c| {
        if (c < 0x20 or c == 0x7F or c == '/' or c == '\\') return false;
    }
    return true;
}

/// Ensure our artifact output directory exists (created 0700 when missing)
/// and is a directory. Returns false on any failure.
fn ensureArtifactDir(dir: []const u8) bool {
    std.posix.mkdir(dir, 0o700) catch |err| switch (err) {
        error.PathAlreadyExists => {},
        error.FileNotFound => {
            if (fs.path.dirname(dir)) |parent| fs.cwd().makePath(parent) catch return false;
            std.posix.mkdir(dir, 0o700) catch |err2| switch (err2) {
                error.PathAlreadyExists => {},
                else => return false,
            };
        },
        else => return false,
    };
    var d = fs.cwd().openDir(dir, .{}) catch return false;
    d.close();
    return true;
}

/// Decode standard base64, ignoring ASCII whitespace (line-wrapped payloads).
/// Caller frees.
fn decodeBase64Alloc(allocator: std.mem.Allocator, encoded: []const u8) ![]u8 {
    var clean = std.ArrayList(u8).init(allocator);
    defer clean.deinit();
    for (encoded) |c| {
        if (!std.ascii.isWhitespace(c)) try clean.append(c);
    }
    const decoder = std.base64.standard.Decoder;
    const size = try decoder.calcSizeForSlice(clean.items);
    const out = try allocator.alloc(u8, size);
    errdefer allocator.free(out);
    try decoder.decode(out, clean.items);
    return out;
}

/// Save `artifacts` from an execute response into out_dir. Unsafe filenames
/// are skipped, a symlink at our target is refused, and each file goes to an
/// O_EXCL temp file in out_dir that is renamed into place with mode 0700
/// (writePrivateAtomicMode). Returns our count of artifacts not saved.
fn saveArtifacts(allocator: std.mem.Allocator, response: []const u8, out_dir: []const u8) usize {
    const parsed = std.json.parseFromSlice(std.json.Value, allocator, response, .{}) catch {
        std.debug.print("{s}Error: cannot parse execute response for artifacts{s}\n", .{ RED, RESET });
        return 1;
    };
    defer parsed.deinit();
    if (parsed.value != .object) return 0;
    // Artifacts live at top level; fall back to a nested "result" object (job responses).
    const arts_v = parsed.value.object.get("artifacts") orelse blk: {
        const inner = parsed.value.object.get("result") orelse return 0;
        if (inner != .object) return 0;
        break :blk inner.object.get("artifacts") orelse return 0;
    };
    if (arts_v != .array) return 0;
    const arts = arts_v.array.items;
    if (arts.len == 0) return 0;

    if (!ensureArtifactDir(out_dir)) {
        std.debug.print("{s}Error: cannot create artifact directory {s}{s}\n", .{ RED, out_dir, RESET });
        return arts.len;
    }

    var failures: usize = 0;
    for (arts) |art| {
        const filename = jsonStr(art, "filename") orelse "";
        if (!isSafeArtifactFilename(filename)) {
            std.debug.print("{s}Warning: skipping artifact with unsafe filename{s}\n", .{ YELLOW, RESET });
            failures += 1;
            continue;
        }
        const encoded = jsonStr(art, "content_base64") orelse jsonStr(art, "content") orelse {
            std.debug.print("{s}Warning: skipping artifact {s} with no content{s}\n", .{ YELLOW, filename, RESET });
            failures += 1;
            continue;
        };
        const data = decodeBase64Alloc(allocator, encoded) catch {
            std.debug.print("{s}Warning: skipping artifact {s}: invalid base64{s}\n", .{ YELLOW, filename, RESET });
            failures += 1;
            continue;
        };
        defer allocator.free(data);
        const target = std.fmt.allocPrint(allocator, "{s}/{s}", .{ out_dir, filename }) catch {
            failures += 1;
            continue;
        };
        defer allocator.free(target);
        if (!writePrivateAtomicMode(allocator, target, data, 0o700)) {
            std.debug.print("{s}Error: could not write artifact {s} (symlink or I/O error){s}\n", .{ RED, target, RESET });
            failures += 1;
            continue;
        }
        std.debug.print("Saved: {s}\n", .{target});
    }
    return failures;
}

/// Cap on how long we poll an async service execute job before failing.
const SERVICE_JOB_MAX_WAIT_S: i64 = 600;

/// Poll GET /jobs/:id after an async (HTTP 202) service execute until our job
/// reaches a terminal status (completed/failed/timeout/cancelled), then print
/// stdout/stderr. Transient errors (no response, 429, 5xx) are retried until
/// our cap; exceeding it fails loudly. Returns our process exit code.
/// Poll GET /jobs/:id (1s growing to 5s, capped at SERVICE_JOB_MAX_WAIT_S)
/// until our job reaches a terminal status. Returns our owned terminal job
/// body (caller frees), or null after reporting an error to stderr.
fn cliPollServiceJob(allocator: std.mem.Allocator, job_id: []const u8, public_key: []const u8, secret_key: []const u8) !?[]const u8 {
    if (!cliRequirePathId(job_id)) return null;
    const path = try std.fmt.allocPrint(allocator, "/jobs/{s}", .{job_id});
    defer allocator.free(path);
    std.debug.print("{s}Command running as job {s}, waiting...{s}\n", .{ YELLOW, job_id, RESET });

    const start = std.time.timestamp();
    var delay_s: u64 = 1;
    while (true) {
        if (std.time.timestamp() - start >= SERVICE_JOB_MAX_WAIT_S) {
            std.debug.print("{s}Error: job {s} did not finish within {d}s (it may still be running){s}\n", .{ RED, job_id, SERVICE_JOB_MAX_WAIT_S, RESET });
            return null;
        }
        std.time.sleep(delay_s * std.time.ns_per_s);
        if (delay_s < 5) delay_s += 1;

        const r = try execCurlWithStatus(allocator, "GET", path, "", public_key, secret_key, &.{});
        var keep_body = false;
        defer if (!keep_body) allocator.free(r.body);
        if (r.status == 0 or r.status == 429 or r.status >= 500) continue; // transient: retry
        if (r.status < 200 or r.status >= 300) {
            if (!isPaymentRateError(r.status, r.body)) {
                std.debug.print("{s}Error: HTTP {d} polling job {s}{s}\n", .{ RED, r.status, job_id, RESET });
                if (r.body.len > 0) std.debug.print("{s}\n", .{r.body});
            }
            return null;
        }

        const parsed = std.json.parseFromSlice(std.json.Value, allocator, r.body, .{}) catch {
            std.debug.print("{s}Error: cannot parse job response{s}\n{s}\n", .{ RED, RESET, r.body });
            return null;
        };
        defer parsed.deinit();
        const status = jsonStr(parsed.value, "status") orelse "";
        const terminal = mem.eql(u8, status, "completed") or mem.eql(u8, status, "failed") or
            mem.eql(u8, status, "timeout") or mem.eql(u8, status, "cancelled");
        if (!terminal) continue;
        keep_body = true;
        return r.body;
    }
}

/// Job output nests under "result" on some responses; prefer top level.
fn jobOutputObject(v: std.json.Value) std.json.Value {
    if (jsonStr(v, "stdout") == null and jsonStr(v, "stderr") == null and v == .object) {
        if (v.object.get("result")) |inner| {
            if (inner == .object) return inner;
        }
    }
    return v;
}

fn cliWaitServiceJob(allocator: std.mem.Allocator, job_id: []const u8, public_key: []const u8, secret_key: []const u8) !u8 {
    const body = (try cliPollServiceJob(allocator, job_id, public_key, secret_key)) orelse return 1;
    defer allocator.free(body);
    const parsed = std.json.parseFromSlice(std.json.Value, allocator, body, .{}) catch {
        std.debug.print("{s}Error: cannot parse job response{s}\n{s}\n", .{ RED, RESET, body });
        return 1;
    };
    defer parsed.deinit();
    const status = jsonStr(parsed.value, "status") orelse "";

    // Output lives at top level; fall back to a nested "result" object.
    const res = jobOutputObject(parsed.value);
    if (jsonStr(res, "stdout")) |so| std.io.getStdOut().writer().writeAll(so) catch {};
    if (jsonStr(res, "stderr")) |se| std.io.getStdErr().writer().writeAll(se) catch {};

    var code: i64 = 0;
    if (res == .object) {
        if (res.object.get("exit_code")) |ec| {
            if (ec == .integer) code = ec.integer;
        }
    }
    if (!mem.eql(u8, status, "completed")) {
        std.debug.print("{s}Job {s} ended with status: {s}{s}\n", .{ RED, job_id, status, RESET });
        if (code == 0) code = 1;
    }
    if (code == 0) return 0;
    if (code < 0 or code > 255) return 1;
    const code_u8: u8 = @intCast(code);
    return code_u8;
}

/// Load credentials from a CSV file at the given 0-based row index,
/// skipping blank lines and lines starting with '#'.
/// Returns allocated pk and sk slices, or null if not found.
fn loadCsvRow(allocator: std.mem.Allocator, csv_path: []const u8, row_index: usize) !?struct { pk: []const u8, sk: []const u8 } {
    const file = openNoFollow(csv_path) orelse return null;
    defer file.close();

    var buf_reader = std.io.bufferedReader(file.reader());
    var reader = buf_reader.reader();
    var line_buf: [4096]u8 = undefined;
    var data_index: usize = 0;

    while (true) {
        const line = reader.readUntilDelimiterOrEof(&line_buf, '\n') catch break orelse break;
        const trimmed = std.mem.trim(u8, line, " \t\r\n");
        if (trimmed.len == 0 or trimmed[0] == '#') continue;
        if (data_index == row_index) {
            if (std.mem.indexOfScalar(u8, trimmed, ',')) |comma_pos| {
                const pk = std.mem.trim(u8, trimmed[0..comma_pos], " \t");
                // Extra columns (e.g. a label) follow the secret; stop at the next comma.
                const rest = trimmed[comma_pos + 1 ..];
                const sk_end = std.mem.indexOfScalar(u8, rest, ',') orelse rest.len;
                const sk = std.mem.trim(u8, rest[0..sk_end], " \t");
                if (pk.len > 0 and sk.len > 0) {
                    return .{ .pk = try allocator.dupe(u8, pk), .sk = try allocator.dupe(u8, sk) };
                }
            }
            return null;
        }
        data_index += 1;
    }
    return null;
}

/// Resolve credentials using 5-tier priority:
///   1. arg_pk / arg_sk (explicit -p/-k flags) if both non-empty
///   2. account_index >= 0 -> accounts.csv row N (bypasses env vars)
///   3. UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY env vars
///   4. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
///   5. ./accounts.csv row 0
/// Returns allocated pk and sk slices.
fn resolveCredentials(allocator: std.mem.Allocator, arg_pk: []const u8, arg_sk: []const u8, account_index: i64) !struct { pk: []u8, sk: []u8 } {
    // Tier 1: explicit key flags
    if (arg_pk.len > 0 and arg_sk.len > 0) {
        return .{ .pk = try allocator.dupe(u8, arg_pk), .sk = try allocator.dupe(u8, arg_sk) };
    }

    // Tier 2: --account N bypasses env vars
    if (account_index >= 0) {
        const acct_idx: usize = @intCast(account_index);
        // try ~/.unsandbox/accounts.csv
        const home_opt = process.getEnvVarOwned(allocator, "HOME") catch null;
        if (home_opt) |home| {
            defer allocator.free(home);
            if (home.len > 0) {
                const home_csv = try std.fmt.allocPrint(allocator, "{s}/.unsandbox/accounts.csv", .{home});
                defer allocator.free(home_csv);
                if (try loadCsvRow(allocator, home_csv, acct_idx)) |creds| {
                    return .{ .pk = @constCast(creds.pk), .sk = @constCast(creds.sk) };
                }
            }
        }
        // try ./accounts.csv
        if (try loadCsvRow(allocator, "accounts.csv", acct_idx)) |creds| {
            return .{ .pk = @constCast(creds.pk), .sk = @constCast(creds.sk) };
        }
        const stderr = std.io.getStdErr().writer();
        try stderr.print("{s}Error: No credentials found for account index {d} in accounts.csv{s}\n", .{ RED, account_index, RESET });
        std.process.exit(1);
    }

    // Tier 3: env vars
    const env_pk = process.getEnvVarOwned(allocator, "UNSANDBOX_PUBLIC_KEY") catch blk: {
        break :blk process.getEnvVarOwned(allocator, "UNSANDBOX_API_KEY") catch try allocator.dupe(u8, "");
    };
    const env_sk = process.getEnvVarOwned(allocator, "UNSANDBOX_SECRET_KEY") catch try allocator.dupe(u8, "");
    if (env_pk.len > 0 and env_sk.len > 0) {
        return .{ .pk = env_pk, .sk = env_sk };
    }

    // Tier 4: ~/.unsandbox/accounts.csv (default row)
    const default_index_str = process.getEnvVarOwned(allocator, "UNSANDBOX_ACCOUNT") catch try allocator.dupe(u8, "0");
    defer allocator.free(default_index_str);
    const default_index = std.fmt.parseInt(usize, std.mem.trim(u8, default_index_str, " \t"), 10) catch 0;

    const home_opt = process.getEnvVarOwned(allocator, "HOME") catch null;
    if (home_opt) |home| {
        defer allocator.free(home);
        if (home.len > 0) {
            const home_csv = try std.fmt.allocPrint(allocator, "{s}/.unsandbox/accounts.csv", .{home});
            defer allocator.free(home_csv);
            if (try loadCsvRow(allocator, home_csv, default_index)) |creds| {
                allocator.free(env_pk);
                allocator.free(env_sk);
                return .{ .pk = @constCast(creds.pk), .sk = @constCast(creds.sk) };
            }
        }
    }

    // Tier 5: ./accounts.csv
    if (try loadCsvRow(allocator, "accounts.csv", default_index)) |creds| {
        allocator.free(env_pk);
        allocator.free(env_sk);
        return .{ .pk = @constCast(creds.pk), .sk = @constCast(creds.sk) };
    }

    if (env_pk.len > 0) {
        return .{ .pk = env_pk, .sk = env_sk };
    }

    allocator.free(env_pk);
    allocator.free(env_sk);
    const stderr = std.io.getStdErr().writer();
    try stderr.print("{s}Error: No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY{s}\n", .{ RED, RESET });
    std.process.exit(1);
}

/// The accounts.csv the credentials came from (caller frees), or null for
/// flags / env vars. Mirrors resolveCredentials' tiers.
fn credentialsCsvPath(allocator: std.mem.Allocator, arg_pk: []const u8, arg_sk: []const u8, account_index: i64) !?[]u8 {
    if (arg_pk.len > 0 and arg_sk.len > 0) return null;
    var index: usize = 0;
    if (account_index >= 0) {
        index = @intCast(account_index);
    } else {
        const env_pk = std.posix.getenv("UNSANDBOX_PUBLIC_KEY") orelse (std.posix.getenv("UNSANDBOX_API_KEY") orelse "");
        const env_sk = std.posix.getenv("UNSANDBOX_SECRET_KEY") orelse "";
        if (env_pk.len > 0 and env_sk.len > 0) return null;
        const acct = std.posix.getenv("UNSANDBOX_ACCOUNT") orelse "0";
        index = std.fmt.parseInt(usize, mem.trim(u8, acct, " \t"), 10) catch 0;
    }
    const home = std.posix.getenv("HOME") orelse "";
    if (home.len > 0) {
        const home_csv = try std.fmt.allocPrint(allocator, "{s}/.unsandbox/accounts.csv", .{home});
        if (try loadCsvRow(allocator, home_csv, index)) |row| {
            allocator.free(row.pk);
            allocator.free(row.sk);
            return home_csv;
        }
        allocator.free(home_csv);
    }
    if (try loadCsvRow(allocator, "accounts.csv", index)) |row| {
        allocator.free(row.pk);
        allocator.free(row.sk);
        return try allocator.dupe(u8, "accounts.csv");
    }
    return null;
}

/// Replace the secret on the line whose first field is public_key. Every other
/// line, field, comment and the order stay as they are. Temp file (0600) + rename.
fn rewriteAccountsCsv(allocator: std.mem.Allocator, path: []const u8, public_key: []const u8, new_secret: []const u8) !bool {
    const content = fs.cwd().readFileAlloc(allocator, path, 16 * 1024 * 1024) catch return false;
    defer allocator.free(content);

    var out = std.ArrayList(u8).init(allocator);
    defer out.deinit();
    var changed = false;
    var lines = mem.splitScalar(u8, content, '\n');
    var first = true;
    while (lines.next()) |line| {
        if (!first) try out.append('\n');
        first = false;
        const stripped = mem.trim(u8, line, " \t\r");
        if (!changed and stripped.len > 0 and stripped[0] != '#') {
            if (mem.indexOfScalar(u8, line, ',')) |c1| {
                if (mem.eql(u8, mem.trim(u8, line[0..c1], " \t\r"), public_key)) {
                    const rest = line[c1 + 1 ..];
                    const c2 = mem.indexOfScalar(u8, rest, ',') orelse rest.len;
                    try out.appendSlice(line[0 .. c1 + 1]);
                    try out.appendSlice(new_secret);
                    try out.appendSlice(rest[c2..]);
                    changed = true;
                    continue;
                }
            }
        }
        try out.appendSlice(line);
    }
    if (!changed) return false;
    return writePrivateAtomic(allocator, path, out.items);
}

/// Raw (unescaped-as-is) string value of "field" in a flat JSON object,
/// tolerating whitespace around the colon. Null when absent or not a string.
fn jsonStringField(json: []const u8, field: []const u8) ?[]const u8 {
    var pos: usize = 0;
    while (pos < json.len) {
        const q = mem.indexOfPos(u8, json, pos, "\"") orelse return null;
        if (q + 1 + field.len + 1 <= json.len and mem.eql(u8, json[q + 1 .. q + 1 + field.len], field) and json[q + 1 + field.len] == '"') {
            var i = q + field.len + 2;
            while (i < json.len and std.ascii.isWhitespace(json[i])) i += 1;
            if (i < json.len and json[i] == ':') {
                i += 1;
                while (i < json.len and std.ascii.isWhitespace(json[i])) i += 1;
                if (i >= json.len or json[i] != '"') return null;
                const value_start = i + 1;
                var j = value_start;
                while (j < json.len and json[j] != '"') : (j += 1) {
                    if (json[j] == '\\') j += 1;
                }
                if (j >= json.len) return null;
                return json[value_start..j];
            }
        }
        pos = q + 1;
    }
    return null;
}

/// Only [A-Za-z0-9_-] may reach the curl command line (OTP / challenge id).
fn isSafeToken(v: []const u8) bool {
    if (v.len == 0) return false;
    for (v) |ch| {
        if (!(std.ascii.isAlphanumeric(ch) or ch == '-' or ch == '_')) return false;
    }
    return true;
}

fn postRotateSecret(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8, otp: ?[]const u8, challenge: []const u8) !CurlResult {
    if (otp) |code| {
        if (!isSafeToken(code) or !isSafeToken(challenge)) {
            std.debug.print("Error: invalid one-time code or challenge\n", .{});
            std.process.exit(2);
        }
        const otp_hdr = try std.fmt.allocPrint(allocator, "X-Sudo-OTP: {s}", .{code});
        defer allocator.free(otp_hdr);
        const challenge_hdr = try std.fmt.allocPrint(allocator, "X-Sudo-Challenge: {s}", .{challenge});
        defer allocator.free(challenge_hdr);
        return try execCurlWithStatus(allocator, "POST", "/keys/self/rotate-secret", "{}", public_key, secret_key, &[_][]const u8{ otp_hdr, challenge_hdr });
    }
    return try execCurlWithStatus(allocator, "POST", "/keys/self/rotate-secret", "{}", public_key, secret_key, &.{});
}

// JSON number for key ("key": 123), tolerating whitespace; null when absent.
fn jsonNumberField(json: []const u8, key: []const u8) ?i64 {
    var buf: [128]u8 = undefined;
    const needle = std.fmt.bufPrint(&buf, "\"{s}\"", .{key}) catch return null;
    var from: usize = 0;
    while (mem.indexOfPos(u8, json, from, needle)) |p| {
        from = p + 1;
        var q = p + needle.len;
        while (q < json.len and std.ascii.isWhitespace(json[q])) q += 1;
        if (q >= json.len or json[q] != ':') continue;
        q += 1;
        while (q < json.len and std.ascii.isWhitespace(json[q])) q += 1;
        var e = q;
        if (e < json.len and json[e] == '-') e += 1;
        while (e < json.len and std.ascii.isDigit(json[e])) e += 1;
        return std.fmt.parseInt(i64, json[q..e], 10) catch null;
    }
    return null;
}

/// un key: POST /keys/validate, display per CLI_SPEC.md "`un key` output".
/// The payload carries no public key: print the one we signed with.
fn cmdKeyValidate(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8) !u8 {
    const stdout = std.io.getStdOut().writer();
    const res = try execCurlWithStatus(allocator, "POST", "/keys/validate", "", public_key, secret_key, &[_][]const u8{"Content-Type: application/json"});
    defer allocator.free(res.body);
    const body = res.body;

    var state: []const u8 = "invalid";
    var reason_buf: [256]u8 = undefined;
    var reason: []const u8 = "unauthorized";
    if (res.status >= 200 and res.status < 300) {
        if (jsonStringField(body, "status")) |st| {
            state = st;
        } else {
            const v = mem.indexOf(u8, body, "\"valid\": true") != null or mem.indexOf(u8, body, "\"valid\":true") != null;
            state = if (v) "active" else "invalid";
        }
        reason = std.fmt.bufPrint(&reason_buf, "status {s}", .{state}) catch "status";
    } else if (res.status == 401) {
        if (jsonStringField(body, "error")) |e| reason = e;
        if (mem.eql(u8, reason, ":expired") or mem.eql(u8, reason, "expired")) {
            state = "expired";
        } else if (mem.eql(u8, reason, ":suspended") or mem.eql(u8, reason, "suspended")) {
            state = "suspended";
        } else {
            state = "invalid";
        }
    } else if (res.status == 0) {
        std.debug.print("{s}Error: request to {s}/keys/validate failed{s}\n", .{ RED, apiBase(), RESET });
        return 1;
    } else {
        const msg = jsonStringField(body, "error") orelse (jsonStringField(body, "message") orelse body);
        std.debug.print("{s}Error: HTTP {d} {s}{s}\n", .{ RED, res.status, msg, RESET });
        return 4;
    }

    if (mem.eql(u8, state, "expired")) {
        try stdout.print("{s}Expired{s}\nPublic Key: {s}\n{s}To buy credit: Visit {s}/buy-credit?key={s}{s}\n", .{ RED, RESET, public_key, YELLOW, portalBase(), public_key, RESET });
        return 3;
    } else if (mem.eql(u8, state, "suspended")) {
        try stdout.print("{s}Suspended{s}\nPublic Key: {s}\n", .{ RED, RESET, public_key });
        return 3;
    } else if (!mem.eql(u8, state, "active")) {
        try stdout.print("{s}Invalid{s}\nPublic Key: {s}\nReason: {s}\n", .{ RED, RESET, public_key, reason });
        return 3;
    }

    // Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
    // (-1 free, 0 demo, other credit). Tier itself is never printed.
    var billing: []const u8 = "N/A";
    if (jsonStringField(body, "billing")) |b| {
        if (b.len > 0) billing = b;
    }
    if (mem.eql(u8, billing, "N/A")) {
        if (jsonNumberField(body, "tier")) |t| {
            billing = if (t == -1) "free" else if (t == 0) "demo" else "credit";
        }
    }
    var conc_buf: [32]u8 = undefined;
    const concurrency: []const u8 = if (jsonNumberField(body, "concurrency")) |c| (std.fmt.bufPrint(&conc_buf, "{d}", .{c}) catch "N/A") else "N/A";
    const credit_usd: ?[]const u8 = if (mem.eql(u8, billing, "credit")) jsonStringField(body, "credit_balance_usd") else null;
    const status = jsonStringField(body, "status") orelse "N/A";
    var exp_buf: [32]u8 = undefined;
    var rem_buf: [64]u8 = undefined;
    var expires: []const u8 = "N/A";
    var remaining: []const u8 = "N/A";
    if (jsonNumberField(body, "valid_through")) |ms| {
        const secs: i64 = @divFloor(ms, 1000);
        const es = std.time.epoch.EpochSeconds{ .secs = @intCast(@max(secs, 0)) };
        const yd = es.getEpochDay().calculateYearDay();
        const md = yd.calculateMonthDay();
        const ds = es.getDaySeconds();
        expires = std.fmt.bufPrint(&exp_buf, "{d:0>4}-{d:0>2}-{d:0>2}T{d:0>2}:{d:0>2}:{d:0>2}Z", .{
            yd.year, md.month.numeric(), md.day_index + 1, ds.getHoursIntoDay(), ds.getMinutesIntoHour(), ds.getSecondsIntoMinute(),
        }) catch "N/A";
        const left: i64 = secs - std.time.timestamp();
        if (left <= 0) {
            remaining = "expired";
        } else {
            remaining = std.fmt.bufPrint(&rem_buf, "{d}d {d}h {d}m", .{ @divFloor(left, 86400), @divFloor(@mod(left, 86400), 3600), @divFloor(@mod(left, 3600), 60) }) catch "N/A";
        }
    }
    try stdout.print("{s}Valid{s}\nPublic Key: {s}\nBilling: {s}\nConcurrency: {s}\n", .{ GREEN, RESET, public_key, billing, concurrency });
    if (credit_usd) |cu| try stdout.print("Credit: ${s}\n", .{cu});
    try stdout.print("Status: {s}\nExpires: {s}\nTime Remaining: {s}\n", .{ status, expires, remaining });
    return 0;
}

/// un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
fn cmdKeyRotate(allocator: std.mem.Allocator, public_key: []const u8, secret_key: []const u8, otp_flag: ?[]const u8, arg_pk: []const u8, arg_sk: []const u8, account_index: i64) !u8 {
    const stdout = std.io.getStdOut().writer();
    const home = std.posix.getenv("HOME") orelse "";
    if (home.len == 0) {
        std.debug.print("Error: HOME not set\n", .{});
        return 1;
    }
    const unsandbox_dir = try std.fmt.allocPrint(allocator, "{s}/.unsandbox", .{home});
    defer allocator.free(unsandbox_dir);
    var digest: [32]u8 = undefined;
    std.crypto.hash.sha2.Sha256.hash(public_key, &digest, .{});
    const challenge_file = try std.fmt.allocPrint(allocator, "{s}/rotate-{s}.challenge", .{ unsandbox_dir, std.fmt.fmtSliceHexLower(digest[0..8]) });
    defer allocator.free(challenge_file);

    var result: CurlResult = undefined;
    if (otp_flag) |otp_raw| {
        const saved = fs.cwd().readFileAlloc(allocator, challenge_file, 4096) catch {
            std.debug.print("Error: no rotation in progress; run: un key --rotate\n", .{});
            return 2;
        };
        defer allocator.free(saved);
        result = try postRotateSecret(allocator, public_key, secret_key, mem.trim(u8, otp_raw, &std.ascii.whitespace), mem.trim(u8, saved, &std.ascii.whitespace));
        // Drop the challenge only once spent (2xx) or gone (404 / 410); keep it
        // on 400/401/403/429/5xx/0 so a mistyped code or rate limit can retry.
        if ((result.status >= 200 and result.status < 300) or result.status == 404 or result.status == 410)
            fs.cwd().deleteFile(challenge_file) catch {};
    } else {
        result = try postRotateSecret(allocator, public_key, secret_key, null, "");
        if (result.status == 428) {
            const challenge_body = result.body;
            defer allocator.free(challenge_body);
            const challenge = jsonStringField(challenge_body, "challenge_id") orelse "";
            if (std.posix.isatty(std.io.getStdIn().handle)) {
                std.debug.print("One-time code emailed to the key owner.\n", .{});
                std.debug.print("Code: ", .{});
                var otp_buf: [128]u8 = undefined;
                const line = std.io.getStdIn().reader().readUntilDelimiterOrEof(&otp_buf, '\n') catch null;
                const otp = if (line) |l| mem.trim(u8, l, &std.ascii.whitespace) else "";
                if (otp.len == 0) {
                    std.debug.print("Error: cancelled\n", .{});
                    return 1;
                }
                result = try postRotateSecret(allocator, public_key, secret_key, otp, challenge);
            } else {
                std.posix.mkdir(unsandbox_dir, 0o700) catch |err| switch (err) {
                    error.PathAlreadyExists => {},
                    else => {
                        std.debug.print("Error: cannot create {s}\n", .{unsandbox_dir});
                        return 1;
                    },
                };
                if (!writePrivateAtomic(allocator, challenge_file, challenge)) {
                    std.debug.print("Error: cannot write {s}\n", .{challenge_file});
                    return 1;
                }
                try stdout.print("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n", .{});
                return 0;
            }
        }
    }
    defer allocator.free(result.body);

    if (result.status != 200) {
        // 402 / 429 / credit-403 (Retry-After + buy-credit hints) were already
        // reported to stderr by execCurlWithStatus via printPaymentRateError.
        if (isPaymentRateError(result.status, result.body)) return 4;
        const err_field = jsonStringField(result.body, "error") orelse "";
        if (result.status == 403 and mem.eql(u8, err_field, "email_required")) {
            std.debug.print("Error: this key has no email; add one or use POST /keys/recover\n", .{});
            return 3;
        }
        if (result.status == 401) {
            std.debug.print("Error: authentication failed\n", .{});
            return 3;
        }
        if (jsonStringField(result.body, "message")) |msg| {
            std.debug.print("Error: {s}\n", .{msg});
        } else if (err_field.len > 0) {
            std.debug.print("Error: {s}\n", .{err_field});
        } else {
            std.debug.print("Error: HTTP {d}\n", .{result.status});
        }
        return 4;
    }
    const new_secret = jsonStringField(result.body, "secret") orelse "";
    if (new_secret.len == 0) {
        std.debug.print("Error: API returned no secret\n", .{});
        return 4;
    }

    if (try credentialsCsvPath(allocator, arg_pk, arg_sk, account_index)) |csv_path| {
        defer allocator.free(csv_path);
        if (try rewriteAccountsCsv(allocator, csv_path, public_key, new_secret)) {
            try stdout.print("Secret rotated. Updated {s} (public key {s}).\n", .{ csv_path, public_key });
            return 0;
        }
    }
    try stdout.print("New secret (shown once, store it now): {s}\n", .{new_secret});
    try stdout.print("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n", .{});
    return 0;
}

fn parseAccountIndex(val: []const u8) ?i64 {
    if (val.len == 0) return null;
    for (val) |c| {
        if (c < '0' or c > '9') return null;
    }
    const parsed = std.fmt.parseInt(i64, val, 10) catch return null;
    if (parsed < 0) return null;
    return parsed;
}

pub fn main() !u8 {
    var gpa = std.heap.GeneralPurposeAllocator(.{}){};
    defer _ = gpa.deinit();
    const allocator = gpa.allocator();

    const raw_args = try process.argsAlloc(allocator);
    defer process.argsFree(allocator, raw_args);

    // Global --os OS / --os=OS: validated before credentials or any request
    const args_buf = try allocator.alloc([:0]u8, raw_args.len);
    defer allocator.free(args_buf);
    const os_args = extractOsFlag(raw_args, args_buf) orelse return 1;

    // Pre-scan for --account N / --account=N (stripped from args), -p, and -k before subcommand dispatch
    var account_index: i64 = -1;
    var arg_pk: []const u8 = "";
    var arg_sk: []const u8 = "";
    var filtered_len: usize = if (os_args.len > 0) 1 else 0;
    {
        var scan_i: usize = 1;
        while (scan_i < os_args.len) : (scan_i += 1) {
            if (mem.eql(u8, os_args[scan_i], "--account")) {
                if (scan_i + 1 >= os_args.len) {
                    std.debug.print("{s}Error: --account requires a non-negative integer{s}\n", .{ RED, RESET });
                    return 1;
                }
                scan_i += 1;
                account_index = parseAccountIndex(os_args[scan_i]) orelse {
                    std.debug.print("{s}Error: --account requires a non-negative integer, got: {s}{s}\n", .{ RED, os_args[scan_i], RESET });
                    return 1;
                };
            } else if (mem.startsWith(u8, os_args[scan_i], "--account=")) {
                const val = os_args[scan_i][10..];
                account_index = parseAccountIndex(val) orelse {
                    std.debug.print("{s}Error: --account requires a non-negative integer, got: {s}{s}\n", .{ RED, val, RESET });
                    return 1;
                };
            } else if (mem.eql(u8, os_args[scan_i], "-p") and scan_i + 1 < os_args.len) {
                os_args[filtered_len] = os_args[scan_i];
                filtered_len += 1;
                scan_i += 1;
                arg_pk = os_args[scan_i];
                os_args[filtered_len] = os_args[scan_i];
                filtered_len += 1;
            } else if (mem.eql(u8, os_args[scan_i], "-k") and scan_i + 1 < os_args.len) {
                os_args[filtered_len] = os_args[scan_i];
                filtered_len += 1;
                scan_i += 1;
                arg_sk = os_args[scan_i];
                os_args[filtered_len] = os_args[scan_i];
                filtered_len += 1;
            } else {
                os_args[filtered_len] = os_args[scan_i];
                filtered_len += 1;
            }
        }
    }
    const args = os_args[0..filtered_len];

    if (args.len < 2) {
        std.debug.print("Usage: {s} [options] <source_file>\n", .{args[0]});
        std.debug.print("       {s} session [--list|--kill ID|--boost ID [--vcpu N]|--unboost ID|--snapshot ID|--tmux|--screen]\n", .{args[0]});
        std.debug.print("       {s} service [options]\n", .{args[0]});
        std.debug.print("       {s} service env <action> <service_id> [options]\n", .{args[0]});
        std.debug.print("       {s} snapshot [options]\n", .{args[0]});
        std.debug.print("       {s} image [options]\n", .{args[0]});
        std.debug.print("       {s} key [--buy-credit]   (buy credit)\n", .{args[0]});
        std.debug.print("       {s} key --rotate [--otp CODE]\n", .{args[0]});
        std.debug.print("       {s} languages [--json]\n", .{args[0]});
        std.debug.print("\nVault commands:\n", .{});
        std.debug.print("  service env status <id>   Check vault status\n", .{});
        std.debug.print("  service env set <id>      Set vault (-e KEY=VAL or --env-file FILE)\n", .{});
        std.debug.print("  service env export <id>   Export vault contents\n", .{});
        std.debug.print("  service env delete <id>   Delete vault\n", .{});
        std.debug.print("\nService domain commands:\n", .{});
        std.debug.print("  service --add-domain ID --domains D     Add custom domains\n", .{});
        std.debug.print("  service --remove-domain ID --domains D  Remove custom domains\n", .{});
        std.debug.print("  service --set-domains ID --domains D    Replace all custom domains\n", .{});
        std.debug.print("  service --auto-unfreeze ID              Enable auto-unfreeze on HTTP request\n", .{});
        std.debug.print("  service --no-auto-unfreeze ID           Disable auto-unfreeze\n", .{});
        std.debug.print("  service --show-freeze-page ID           Show freeze page when frozen (default)\n", .{});
        std.debug.print("  service --no-show-freeze-page ID        Return JSON error when frozen\n", .{});
        std.debug.print("  service --fork ID [--name N] [--ports P] [-v N] [-n MODE] [--no-start] [--json]  Fork a service\n", .{});
        std.debug.print("  service --cron ID [--json]               Show cron entries and run state\n", .{});
        std.debug.print("  service --cron-set ID \"SCHED\" \"CMD\" [--max-unattended N] [--json]  Set cron entry\n", .{});
        std.debug.print("  service --cron-sync ID [--max-unattended N] [--json]               Sync /etc/crontabs/root\n", .{});
        std.debug.print("  service --cron-clear ID [--json]         Remove all cron entries\n", .{});
        std.debug.print("\nSnapshot commands:\n", .{});
        std.debug.print("  snapshot --list           List all snapshots\n", .{});
        std.debug.print("  snapshot --info ID        Get snapshot details\n", .{});
        std.debug.print("  snapshot --delete ID      Delete a snapshot\n", .{});
        std.debug.print("  snapshot --lock ID        Lock snapshot to prevent deletion\n", .{});
        std.debug.print("  snapshot --unlock ID      Unlock snapshot\n", .{});
        std.debug.print("  snapshot --restore ID     Restore a snapshot\n", .{});
        std.debug.print("  snapshot --clone ID [--type session|service] [--name NAME] [--shell SHELL] [--ports PORTS]\n", .{});
        std.debug.print("\nImage commands:\n", .{});
        std.debug.print("  image --list              List all images\n", .{});
        std.debug.print("  image --owned             List images you own\n", .{});
        std.debug.print("  image --shared            List images shared with you\n", .{});
        std.debug.print("  image --public            List public images\n", .{});
        std.debug.print("  image --info ID           Get image details\n", .{});
        std.debug.print("  image --delete ID         Delete an image\n", .{});
        std.debug.print("  image --lock ID           Lock image to prevent deletion\n", .{});
        std.debug.print("  image --unlock ID         Unlock image\n", .{});
        std.debug.print("  image --publish ID --source-type TYPE [--name N] [--description TEXT]  Publish from service/snapshot\n", .{});
        std.debug.print("  image --visibility ID MODE  Set visibility (private/unlisted/public)\n", .{});
        std.debug.print("  image --spawn ID --name NAME  Spawn service from image\n", .{});
        std.debug.print("  image --clone ID --name NAME [--description TEXT]  Clone an image\n", .{});
        std.debug.print("  image --grant ID KEY      Grant an API key access to an image\n", .{});
        std.debug.print("  image --revoke ID KEY     Revoke an API key's access to an image\n", .{});
        std.debug.print("  image --trusted ID        List API keys trusted for an image\n", .{});
        std.debug.print("  image --transfer ID KEY   Transfer image ownership to an API key\n", .{});
        std.debug.print("\nCredential options (global):\n", .{});
        std.debug.print("  -p PUBLIC_KEY       Explicit public key\n", .{});
        std.debug.print("  -k SECRET_KEY       Explicit secret key\n", .{});
        std.debug.print("  --account N         Use row N from accounts.csv (bypasses env vars)\n", .{});
        std.debug.print("  --os OS             Target OS: linux (default) or freebsd (execute, session, service)\n", .{});
        return 1;
    }

    const creds = try resolveCredentials(allocator, arg_pk, arg_sk, account_index);
    var public_key = creds.pk;
    defer allocator.free(public_key);
    const secret_key = creds.sk;
    defer allocator.free(secret_key);

    // Handle paas command (portal platform logs)
    if (mem.eql(u8, args[1], "paas")) {
        return try cmdPaas(allocator, args, public_key, secret_key);
    }

    // Handle session command
    if (mem.eql(u8, args[1], "session")) {
        var list = false;
        var kill: ?[]const u8 = null;
        var freeze_id: ?[]const u8 = null;
        var unfreeze_id: ?[]const u8 = null;
        var boost_id: ?[]const u8 = null;
        var unboost_id: ?[]const u8 = null;
        var shell: ?[]const u8 = null;
        var snapshot_id: ?[]const u8 = null;
        var snapshot_name: ?[]const u8 = null;
        var snapshot_hot = false;
        var session_vcpu: ?u32 = null;
        var session_network: ?[]const u8 = null;
        var session_tmux = false;
        var session_screen = false;
        var input_files = std.ArrayList(InputFileArg).init(allocator);
        defer input_files.deinit();
        var i: usize = 2;
        while (i < args.len) : (i += 1) {
            if (mem.eql(u8, args[i], "--list")) {
                list = true;
            } else if ((mem.eql(u8, args[i], "-v") or mem.eql(u8, args[i], "--vcpu")) and i + 1 < args.len) {
                i += 1;
                const n = std.fmt.parseInt(u32, args[i], 10) catch 0;
                if (n < 1 or n > 8) {
                    std.debug.print("{s}Error: {s} requires an integer 1-8, got: {s}{s}\n", .{ RED, args[i - 1], args[i], RESET });
                    return 2;
                }
                session_vcpu = n;
            } else if (mem.eql(u8, args[i], "-v") or mem.eql(u8, args[i], "--vcpu")) {
                std.debug.print("{s}Error: {s} requires an integer 1-8{s}\n", .{ RED, args[i], RESET });
                return 2;
            } else if (mem.eql(u8, args[i], "--snapshot") and i + 1 < args.len) {
                i += 1;
                snapshot_id = args[i];
            } else if (mem.eql(u8, args[i], "--snapshot-name") and i + 1 < args.len) {
                i += 1;
                snapshot_name = args[i];
            } else if (mem.eql(u8, args[i], "--hot")) {
                snapshot_hot = true;
            } else if (mem.eql(u8, args[i], "--kill") and i + 1 < args.len) {
                i += 1;
                kill = args[i];
            } else if (mem.eql(u8, args[i], "--freeze")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --freeze requires a session ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                freeze_id = args[i];
            } else if (mem.eql(u8, args[i], "--unfreeze")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --unfreeze requires a session ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                unfreeze_id = args[i];
            } else if (mem.eql(u8, args[i], "--boost")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --boost requires a session ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                boost_id = args[i];
            } else if (mem.eql(u8, args[i], "--unboost")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --unboost requires a session ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                unboost_id = args[i];
            } else if (mem.eql(u8, args[i], "--shell") and i + 1 < args.len) {
                i += 1;
                shell = args[i];
            } else if (mem.eql(u8, args[i], "--tmux")) {
                session_tmux = true;
            } else if (mem.eql(u8, args[i], "--screen")) {
                session_screen = true;
            } else if ((mem.eql(u8, args[i], "-n") or mem.eql(u8, args[i], "--network")) and i + 1 < args.len) {
                i += 1;
                session_network = args[i];
            } else if (mem.eql(u8, args[i], "-k") and i + 1 < args.len) {
                i += 1;
                if (secret_key.len == 0) {
                    allocator.free(public_key);
                    public_key = try allocator.dupe(u8, args[i]);
                }
            } else if (mem.eql(u8, args[i], "-f") or mem.eql(u8, args[i], "--file") or mem.eql(u8, args[i], "-F") or mem.eql(u8, args[i], "--file-path")) {
                const preserve_path = mem.eql(u8, args[i], "-F") or mem.eql(u8, args[i], "--file-path");
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: {s} requires a file path{s}\n", .{ RED, args[i], RESET });
                    return 1;
                }
                i += 1;
                const file = args[i];
                // Check if file exists
                fs.cwd().access(file, .{}) catch {
                    std.debug.print("Error: File not found: {s}\n", .{file});
                    return 1;
                };
                try input_files.append(InputFileArg{ .path = file, .preserve_path = preserve_path });
            }
        }

        if (snapshot_id) |sid| {
            // --hot takes a live snapshot without freezing the session
            if (!cliRequirePathId(sid)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/sessions/{s}/snapshot", .{sid});
            defer allocator.free(path);
            const body = try snapshotBody(allocator, snapshot_name, snapshot_hot);
            defer allocator.free(body);
            if (!try cliCall(allocator, "POST", path, body, public_key, secret_key)) return 1;
            return 0;
        }

        if (freeze_id) |fid| {
            if (!cliRequirePathId(fid)) return 1;
            const resp = sessionFreeze(allocator, fid, public_key, secret_key) catch return 1;
            defer allocator.free(resp);
            const out = std.io.getStdOut().writer();
            out.print("{s}\n", .{resp}) catch {};
            return 0;
        }

        if (unfreeze_id) |ufid| {
            if (!cliRequirePathId(ufid)) return 1;
            const resp = sessionUnfreeze(allocator, ufid, public_key, secret_key) catch return 1;
            defer allocator.free(resp);
            const out = std.io.getStdOut().writer();
            out.print("{s}\n", .{resp}) catch {};
            return 0;
        }

        if (boost_id) |bid| {
            if (!cliRequirePathId(bid)) return 1;
            const boost_vcpu: u32 = session_vcpu orelse 2;
            const resp = sessionBoost(allocator, bid, boost_vcpu, public_key, secret_key) catch return 1;
            defer allocator.free(resp);
            const out = std.io.getStdOut().writer();
            out.print("{s}\n", .{resp}) catch {};
            return 0;
        }

        if (unboost_id) |uid| {
            if (!cliRequirePathId(uid)) return 1;
            const resp = sessionUnboost(allocator, uid, public_key, secret_key) catch return 1;
            defer allocator.free(resp);
            const out = std.io.getStdOut().writer();
            out.print("{s}\n", .{resp}) catch {};
            return 0;
        }

        if (list) {
            if (!try cliCall(allocator, "GET", "/sessions", "", public_key, secret_key)) return 1;
        } else if (kill) |k| {
            if (!cliRequirePathId(k)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/sessions/{s}", .{k});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "DELETE", path, "", public_key, secret_key)) orelse return 1;
            allocator.free(resp);
            std.debug.print("\x1b[32mSession terminated: {s}\x1b[0m\n", .{k});
        } else {
            const sh = shell orelse "bash";
            const input_files_json = try buildInputFilesJson(allocator, input_files);
            defer allocator.free(input_files_json);
            var json_buf = std.ArrayList(u8).init(allocator);
            defer json_buf.deinit();
            const writer = json_buf.writer();
            try writer.writeAll("{\"shell\":\"");
            try writeJsonEscaped(writer, sh);
            try writer.writeByte('"');
            if (session_vcpu) |vc| try writer.print(",\"vcpu\":{d}", .{vc});
            if (session_network) |nm| {
                if (nm.len > 0) {
                    try writer.writeAll(",\"network_mode\":\"");
                    try writeJsonEscaped(writer, nm);
                    try writer.writeByte('"');
                }
            }
            if (session_tmux) {
                try writer.writeAll(",\"multiplexer\":\"tmux\"");
            } else if (session_screen) {
                try writer.writeAll(",\"multiplexer\":\"screen\"");
            }
            try writer.writeAll(input_files_json);
            try writer.writeAll(osJsonField(g_target_os) catch "");
            try writer.writeByte('}');
            std.debug.print("\x1b[33mCreating session...\x1b[0m\n", .{});
            if (!try cliCall(allocator, "POST", "/sessions", json_buf.items, public_key, secret_key)) return 1;
        }
        return 0;
    }

    // Handle service command
    if (mem.eql(u8, args[1], "service")) {
        var list = false;
        var name: ?[]const u8 = null;
        var ports: ?[]const u8 = null;
        var service_type: ?[]const u8 = null;
        var bootstrap: ?[]const u8 = null;
        var bootstrap_file: ?[]const u8 = null;
        var info: ?[]const u8 = null;
        var destroy: ?[]const u8 = null;
        var freeze: ?[]const u8 = null;
        var unfreeze: ?[]const u8 = null;
        var lock: ?[]const u8 = null;
        var unlock: ?[]const u8 = null;
        var add_domain: ?[]const u8 = null;
        var remove_domain: ?[]const u8 = null;
        var set_domains: ?[]const u8 = null;
        var redeploy: ?[]const u8 = null;
        var logs: ?[]const u8 = null;
        var tail: ?[]const u8 = null;
        var network: ?[]const u8 = null;
        var execute_id: ?[]const u8 = null;
        var command: ?[]const u8 = null;
        var dump_bootstrap: ?[]const u8 = null;
        var dump_file: ?[]const u8 = null;
        var resize: ?[]const u8 = null;
        var vcpu: i32 = 0;
        var unfreeze_on_demand = false;
        var set_unfreeze_on_demand_id: ?[]const u8 = null;
        var set_unfreeze_on_demand_enabled: ?[]const u8 = null;
        var show_freeze_page_id: ?[]const u8 = null;
        var show_freeze_page_enabled = true;
        var fork_id: ?[]const u8 = null;
        var no_start = false;
        var cron_id: ?[]const u8 = null;
        var cron_set_id: ?[]const u8 = null;
        var cron_schedule: ?[]const u8 = null;
        var cron_command: ?[]const u8 = null;
        var cron_sync_id: ?[]const u8 = null;
        var cron_clear_id: ?[]const u8 = null;
        var max_unattended: ?i32 = null;
        var service_json = false;
        var input_files = std.ArrayList(InputFileArg).init(allocator);
        defer input_files.deinit();
        var svc_envs = std.ArrayList([]const u8).init(allocator);
        defer svc_envs.deinit();
        var svc_env_file: ?[]const u8 = null;
        var env_action: ?[]const u8 = null;
        var env_target: ?[]const u8 = null;
        var domains: ?[]const u8 = null;
        var snapshot_id: ?[]const u8 = null;
        var snapshot_name: ?[]const u8 = null;
        var snapshot_hot = false;
        var i: usize = 2;
        while (i < args.len) : (i += 1) {
            if (mem.eql(u8, args[i], "--list")) {
                list = true;
            } else if (mem.eql(u8, args[i], "--domains")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --domains requires a value{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                domains = args[i];
            } else if (mem.eql(u8, args[i], "--snapshot") and i + 1 < args.len) {
                i += 1;
                snapshot_id = args[i];
            } else if (mem.eql(u8, args[i], "--snapshot-name") and i + 1 < args.len) {
                i += 1;
                snapshot_name = args[i];
            } else if (mem.eql(u8, args[i], "--hot")) {
                snapshot_hot = true;
            } else if (mem.eql(u8, args[i], "env") and i + 2 < args.len) {
                // service env <action> <service_id>
                i += 1;
                env_action = args[i];
                i += 1;
                env_target = args[i];
            } else if (mem.eql(u8, args[i], "--name") and i + 1 < args.len) {
                i += 1;
                name = args[i];
            } else if (mem.eql(u8, args[i], "--ports")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --ports requires a value{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                ports = args[i];
            } else if (mem.startsWith(u8, args[i], "--ports=")) {
                ports = args[i]["--ports=".len..];
            } else if (mem.eql(u8, args[i], "--fork")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --fork requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                fork_id = args[i];
            } else if (mem.startsWith(u8, args[i], "--fork=")) {
                const val = args[i]["--fork=".len..];
                if (val.len == 0) {
                    std.debug.print("{s}Error: --fork requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                fork_id = val;
            } else if (mem.eql(u8, args[i], "--no-start")) {
                no_start = true;
            } else if (mem.eql(u8, args[i], "--cron")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --cron requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                cron_id = args[i];
            } else if (mem.startsWith(u8, args[i], "--cron=")) {
                const val = args[i]["--cron=".len..];
                if (val.len == 0) {
                    std.debug.print("{s}Error: --cron requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                cron_id = val;
            } else if (mem.eql(u8, args[i], "--cron-set")) {
                if (i + 3 >= args.len) {
                    std.debug.print("{s}Error: usage: un service --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N]{s}\n", .{ RED, RESET });
                    return 1;
                }
                cron_set_id = args[i + 1];
                cron_schedule = args[i + 2];
                cron_command = args[i + 3];
                i += 3;
            } else if (mem.eql(u8, args[i], "--cron-sync")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --cron-sync requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                cron_sync_id = args[i];
            } else if (mem.startsWith(u8, args[i], "--cron-sync=")) {
                const val = args[i]["--cron-sync=".len..];
                if (val.len == 0) {
                    std.debug.print("{s}Error: --cron-sync requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                cron_sync_id = val;
            } else if (mem.eql(u8, args[i], "--cron-clear")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --cron-clear requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                cron_clear_id = args[i];
            } else if (mem.startsWith(u8, args[i], "--cron-clear=")) {
                const val = args[i]["--cron-clear=".len..];
                if (val.len == 0) {
                    std.debug.print("{s}Error: --cron-clear requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                cron_clear_id = val;
            } else if (mem.eql(u8, args[i], "--max-unattended") or mem.startsWith(u8, args[i], "--max-unattended=")) {
                const raw_mu = if (mem.eql(u8, args[i], "--max-unattended")) blk: {
                    if (i + 1 >= args.len) {
                        std.debug.print("{s}Error: --max-unattended must be an integer between 1 and 100 (got ''){s}\n", .{ RED, RESET });
                        return 1;
                    }
                    i += 1;
                    break :blk args[i];
                } else args[i]["--max-unattended=".len..];
                var all_digits = raw_mu.len > 0;
                for (raw_mu) |ch| {
                    if (ch < '0' or ch > '9') all_digits = false;
                }
                const n: i32 = if (all_digits) (std.fmt.parseInt(i32, raw_mu, 10) catch 0) else 0;
                if (n < 1 or n > 100) {
                    std.debug.print("{s}Error: --max-unattended must be an integer between 1 and 100 (got '{s}'){s}\n", .{ RED, raw_mu, RESET });
                    return 1;
                }
                max_unattended = n;
            } else if (mem.eql(u8, args[i], "--json")) {
                service_json = true;
            } else if (mem.eql(u8, args[i], "--type") and i + 1 < args.len) {
                i += 1;
                service_type = args[i];
            } else if (mem.eql(u8, args[i], "--bootstrap") and i + 1 < args.len) {
                i += 1;
                bootstrap = args[i];
            } else if (mem.eql(u8, args[i], "--bootstrap-file") and i + 1 < args.len) {
                i += 1;
                bootstrap_file = args[i];
            } else if (mem.eql(u8, args[i], "--info") and i + 1 < args.len) {
                i += 1;
                info = args[i];
            } else if (mem.eql(u8, args[i], "--destroy") and i + 1 < args.len) {
                i += 1;
                destroy = args[i];
            } else if (mem.eql(u8, args[i], "--freeze") and i + 1 < args.len) {
                i += 1;
                freeze = args[i];
            } else if (mem.eql(u8, args[i], "--unfreeze") and i + 1 < args.len) {
                i += 1;
                unfreeze = args[i];
            } else if (mem.eql(u8, args[i], "--lock") and i + 1 < args.len) {
                i += 1;
                lock = args[i];
            } else if (mem.eql(u8, args[i], "--unlock") and i + 1 < args.len) {
                i += 1;
                unlock = args[i];
            } else if (mem.eql(u8, args[i], "--add-domain")) {
                if (i + 1 >= args.len or args[i + 1].len == 0) {
                    std.debug.print("{s}Error: --add-domain requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                add_domain = args[i];
            } else if (mem.eql(u8, args[i], "--remove-domain")) {
                if (i + 1 >= args.len or args[i + 1].len == 0) {
                    std.debug.print("{s}Error: --remove-domain requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                remove_domain = args[i];
            } else if (mem.eql(u8, args[i], "--set-domains")) {
                if (i + 1 >= args.len or args[i + 1].len == 0) {
                    std.debug.print("{s}Error: --set-domains requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                set_domains = args[i];
            } else if (mem.eql(u8, args[i], "--redeploy") and i + 1 < args.len) {
                i += 1;
                redeploy = args[i];
            } else if (mem.eql(u8, args[i], "--logs")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --logs requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                logs = args[i];
            } else if (mem.eql(u8, args[i], "--tail")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: --tail requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                tail = args[i];
            } else if (mem.eql(u8, args[i], "--all")) {
                // compat no-op: --logs always requests ?all=true
            } else if (mem.eql(u8, args[i], "-n") or mem.eql(u8, args[i], "--network")) {
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: {s} requires a network mode (zerotrust or semitrusted){s}\n", .{ RED, args[i], RESET });
                    return 1;
                }
                i += 1;
                network = args[i];
            } else if (mem.startsWith(u8, args[i], "--network=")) {
                network = args[i]["--network=".len..];
            } else if (mem.eql(u8, args[i], "--execute") and i + 1 < args.len) {
                i += 1;
                execute_id = args[i];
            } else if (mem.eql(u8, args[i], "--command") and i + 1 < args.len) {
                i += 1;
                command = args[i];
            } else if (mem.eql(u8, args[i], "--dump-bootstrap") and i + 1 < args.len) {
                i += 1;
                dump_bootstrap = args[i];
            } else if (mem.eql(u8, args[i], "--dump-file") and i + 1 < args.len) {
                i += 1;
                dump_file = args[i];
            } else if (mem.eql(u8, args[i], "--resize") and i + 1 < args.len) {
                i += 1;
                resize = args[i];
            } else if ((mem.eql(u8, args[i], "-v") or mem.eql(u8, args[i], "--vcpu")) and i + 1 < args.len) {
                i += 1;
                var all_digits = args[i].len > 0;
                for (args[i]) |ch| {
                    if (ch < '0' or ch > '9') all_digits = false;
                }
                const n: i32 = if (all_digits) (std.fmt.parseInt(i32, args[i], 10) catch 0) else 0;
                if (n < 1 or n > 8) {
                    std.debug.print("{s}Error: {s} requires an integer 1-8, got: {s}{s}\n", .{ RED, args[i - 1], args[i], RESET });
                    return 2;
                }
                vcpu = n;
            } else if (mem.eql(u8, args[i], "-v") or mem.eql(u8, args[i], "--vcpu")) {
                std.debug.print("{s}Error: {s} requires an integer 1-8{s}\n", .{ RED, args[i], RESET });
                return 2;
            } else if (mem.startsWith(u8, args[i], "--vcpu=")) {
                const raw_v = args[i]["--vcpu=".len..];
                var all_digits = raw_v.len > 0;
                for (raw_v) |ch| {
                    if (ch < '0' or ch > '9') all_digits = false;
                }
                const n: i32 = if (all_digits) (std.fmt.parseInt(i32, raw_v, 10) catch 0) else 0;
                if (n < 1 or n > 8) {
                    std.debug.print("{s}Error: --vcpu requires an integer 1-8, got: {s}{s}\n", .{ RED, raw_v, RESET });
                    return 2;
                }
                vcpu = n;
            } else if ((mem.eql(u8, args[i], "-e") or mem.eql(u8, args[i], "--env")) and i + 1 < args.len) {
                i += 1;
                try svc_envs.append(args[i]);
            } else if (mem.eql(u8, args[i], "--env-file") and i + 1 < args.len) {
                i += 1;
                svc_env_file = args[i];
            } else if (mem.eql(u8, args[i], "--unfreeze-on-demand")) {
                unfreeze_on_demand = true;
            } else if (mem.eql(u8, args[i], "--set-unfreeze-on-demand")) {
                if (i + 2 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-' or args[i + 2].len == 0) {
                    std.debug.print("{s}Error: --set-unfreeze-on-demand requires <service_id> <true|false>{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                set_unfreeze_on_demand_id = args[i];
                i += 1;
                set_unfreeze_on_demand_enabled = args[i];
            } else if (mem.eql(u8, args[i], "--auto-unfreeze")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --auto-unfreeze requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                set_unfreeze_on_demand_id = args[i];
                set_unfreeze_on_demand_enabled = "true";
            } else if (mem.eql(u8, args[i], "--no-auto-unfreeze")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --no-auto-unfreeze requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                set_unfreeze_on_demand_id = args[i];
                set_unfreeze_on_demand_enabled = "false";
            } else if (mem.eql(u8, args[i], "--show-freeze-page")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --show-freeze-page requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                show_freeze_page_id = args[i];
                show_freeze_page_enabled = true;
            } else if (mem.eql(u8, args[i], "--no-show-freeze-page")) {
                if (i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-') {
                    std.debug.print("{s}Error: --no-show-freeze-page requires a service ID{s}\n", .{ RED, RESET });
                    return 1;
                }
                i += 1;
                show_freeze_page_id = args[i];
                show_freeze_page_enabled = false;
            } else if (mem.eql(u8, args[i], "-k") and i + 1 < args.len) {
                i += 1;
                if (secret_key.len == 0) {
                    allocator.free(public_key);
                    public_key = try allocator.dupe(u8, args[i]);
                }
            } else if (mem.eql(u8, args[i], "-f") or mem.eql(u8, args[i], "--file") or mem.eql(u8, args[i], "-F") or mem.eql(u8, args[i], "--file-path")) {
                const preserve_path = mem.eql(u8, args[i], "-F") or mem.eql(u8, args[i], "--file-path");
                if (i + 1 >= args.len) {
                    std.debug.print("{s}Error: {s} requires a file path{s}\n", .{ RED, args[i], RESET });
                    return 1;
                }
                i += 1;
                const file = args[i];
                // Check if file exists
                fs.cwd().access(file, .{}) catch {
                    std.debug.print("Error: File not found: {s}\n", .{file});
                    return 1;
                };
                try input_files.append(InputFileArg{ .path = file, .preserve_path = preserve_path });
            }
        }

        // Handle env subcommand
        if (env_action) |action| {
            if (env_target) |target| {
                return try cmdServiceEnv(allocator, action, target, svc_envs, svc_env_file, public_key, secret_key);
            }
        }

        var fork_cron_actions: usize = 0;
        if (fork_id != null) fork_cron_actions += 1;
        if (cron_id != null) fork_cron_actions += 1;
        if (cron_set_id != null) fork_cron_actions += 1;
        if (cron_sync_id != null) fork_cron_actions += 1;
        if (cron_clear_id != null) fork_cron_actions += 1;
        if (fork_cron_actions > 1) {
            std.debug.print("{s}Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear{s}\n", .{ RED, RESET });
            return 1;
        }
        if (max_unattended != null and cron_set_id == null and cron_sync_id == null) {
            std.debug.print("{s}Error: --max-unattended applies to --cron-set or --cron-sync{s}\n", .{ RED, RESET });
            return 1;
        }
        if (no_start and fork_id == null) {
            std.debug.print("{s}Error: --no-start applies to --fork{s}\n", .{ RED, RESET });
            return 1;
        }
        if (fork_id) |fid| {
            if (!cliRequirePathId(fid)) return 1;
            const vcpu_opt: ?i32 = if (vcpu > 0) vcpu else null;
            const start_opt: ?bool = if (no_start) false else null;
            const body = buildServiceForkBody(allocator, name, ports, vcpu_opt, network, start_opt) catch |err| {
                switch (err) {
                    error.InvalidVcpu => std.debug.print("{s}Error: --vcpu must be between 1 and 8{s}\n", .{ RED, RESET }),
                    error.InvalidNetworkMode => std.debug.print("{s}Error: --network must be zerotrust or semitrusted{s}\n", .{ RED, RESET }),
                    error.InvalidPorts => std.debug.print("{s}Error: --ports must be comma-separated port numbers 1-65535{s}\n", .{ RED, RESET }),
                    else => return err,
                }
                return 1;
            };
            defer allocator.free(body);
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/fork", .{fid});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "POST", path, body, public_key, secret_key)) orelse return 1;
            defer allocator.free(resp);
            const stdout = std.io.getStdOut().writer();
            if (service_json) {
                stdout.print("{s}\n", .{resp}) catch {};
                return 0;
            }
            stdout.print("{s}Service forked{s}\n", .{ GREEN, RESET }) catch {};
            if (std.json.parseFromSlice(std.json.Value, allocator, resp, .{})) |parsed| {
                defer parsed.deinit();
                var svc = parsed.value;
                if (parsed.value == .object) {
                    if (parsed.value.object.get("service")) |nested| {
                        if (nested == .object) svc = nested;
                    }
                }
                if (jsonStr(svc, "id") orelse jsonStr(svc, "service_id")) |sid| {
                    if (sid.len > 0) stdout.print("Service ID: {s}\n", .{sid}) catch {};
                }
                if (jsonStr(svc, "name")) |fname| {
                    if (fname.len > 0) stdout.print("Name: {s}\n", .{fname}) catch {};
                }
                const from = jsonStr(svc, "forked_from") orelse jsonStr(parsed.value, "forked_from") orelse fid;
                stdout.print("Forked from: {s}\n", .{from}) catch {};
                if (jsonStr(svc, "state") orelse jsonStr(svc, "status")) |st| {
                    if (st.len > 0) stdout.print("State: {s}\n", .{st}) catch {};
                }
                if (jsonStr(svc, "url")) |url| {
                    if (url.len > 0) stdout.print("URL: {s}\n", .{url}) catch {};
                }
                const ms_val = (if (svc == .object) svc.object.get("fork_ms") else null) orelse
                    (if (parsed.value == .object) parsed.value.object.get("fork_ms") else null);
                if (ms_val) |mv| {
                    if (mv == .integer) stdout.print("Fork time: {d} ms\n", .{mv.integer}) catch {};
                }
            } else |_| {
                stdout.print("Forked from: {s}\n", .{fid}) catch {};
            }
            return 0;
        }
        if (cron_id) |cid| {
            if (!cliRequirePathId(cid)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{cid});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "GET", path, "", public_key, secret_key)) orelse return 1;
            defer allocator.free(resp);
            if (service_json) {
                std.io.getStdOut().writer().print("{s}\n", .{resp}) catch {};
            } else {
                printServiceCronState(allocator, resp, cid, false);
            }
            return 0;
        }
        if (cron_set_id) |cid| {
            if (!cliRequirePathId(cid)) return 1;
            const sched = cron_schedule orelse "";
            const cmd_s = cron_command orelse "";
            if (sched.len == 0 or cmd_s.len == 0) {
                std.debug.print("{s}Error: --cron-set needs a non-empty schedule and command{s}\n", .{ RED, RESET });
                return 1;
            }
            const body = buildCronSetBody(allocator, sched, cmd_s, max_unattended) catch |err| {
                switch (err) {
                    error.InvalidCronInput => std.debug.print("{s}Error: --cron-set needs a non-empty schedule and command{s}\n", .{ RED, RESET }),
                    error.InvalidMaxUnattended => std.debug.print("{s}Error: max_unattended must be between 1 and 100{s}\n", .{ RED, RESET }),
                    else => return err,
                }
                return 1;
            };
            defer allocator.free(body);
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{cid});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "PUT", path, body, public_key, secret_key)) orelse return 1;
            defer allocator.free(resp);
            if (service_json) {
                std.io.getStdOut().writer().print("{s}\n", .{resp}) catch {};
            } else {
                printServiceCronState(allocator, resp, cid, true);
            }
            return 0;
        }
        if (cron_sync_id) |cid| {
            if (!cliRequirePathId(cid)) return 1;
            const body = buildCronSyncBody(allocator, max_unattended) catch |err| {
                switch (err) {
                    error.InvalidMaxUnattended => std.debug.print("{s}Error: max_unattended must be between 1 and 100{s}\n", .{ RED, RESET }),
                    else => return err,
                }
                return 1;
            };
            defer allocator.free(body);
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{cid});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "PUT", path, body, public_key, secret_key)) orelse return 1;
            defer allocator.free(resp);
            if (service_json) {
                std.io.getStdOut().writer().print("{s}\n", .{resp}) catch {};
            } else {
                printServiceCronState(allocator, resp, cid, true);
            }
            return 0;
        }
        if (cron_clear_id) |cid| {
            if (!cliRequirePathId(cid)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/cron", .{cid});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "DELETE", path, "", public_key, secret_key)) orelse return 1;
            defer allocator.free(resp);
            const stdout = std.io.getStdOut().writer();
            if (service_json) {
                stdout.print("{s}\n", .{if (resp.len > 0) resp else "{}"}) catch {};
            } else {
                stdout.print("{s}Cron cleared for {s}{s}\n", .{ GREEN, cid, RESET }) catch {};
            }
            return 0;
        }

        if (snapshot_id) |sid| {
            // --hot takes a live snapshot without freezing the service
            if (!cliRequirePathId(sid)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/snapshot", .{sid});
            defer allocator.free(path);
            const body = try snapshotBody(allocator, snapshot_name, snapshot_hot);
            defer allocator.free(body);
            if (!try cliCall(allocator, "POST", path, body, public_key, secret_key)) return 1;
            return 0;
        }

        if (list) {
            if (!try cliCall(allocator, "GET", "/services", "", public_key, secret_key)) return 1;
        } else if (info) |inf| {
            if (!cliRequirePathId(inf)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{inf});
            defer allocator.free(path);
            if (!try cliCall(allocator, "GET", path, "", public_key, secret_key)) return 1;
        } else if (destroy) |del_id| {
            if (!cliRequirePathId(del_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{del_id});
            defer allocator.free(path);
            const success_msg = try std.fmt.allocPrint(allocator, "Service destroyed: {s}", .{del_id});
            defer allocator.free(success_msg);
            if (!try execDestructiveCurl(allocator, "DELETE", path, "", public_key, secret_key, success_msg)) return 1;
        } else if (freeze) |frz_id| {
            if (!cliRequirePathId(frz_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/freeze", .{frz_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, "", public_key, secret_key)) return 1;
        } else if (unfreeze) |unfrz_id| {
            if (!cliRequirePathId(unfrz_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/unfreeze", .{unfrz_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, "", public_key, secret_key)) return 1;
        } else if (lock) |lock_id| {
            if (!cliRequirePathId(lock_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/lock", .{lock_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, "", public_key, secret_key)) return 1;
        } else if (unlock) |unlock_id| {
            if (!cliRequirePathId(unlock_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/unlock", .{unlock_id});
            defer allocator.free(path);
            const success_msg = try std.fmt.allocPrint(allocator, "Service unlocked: {s}", .{unlock_id});
            defer allocator.free(success_msg);
            if (!try execDestructiveCurl(allocator, "POST", path, "", public_key, secret_key, success_msg)) return 1;
        } else if (add_domain != null or remove_domain != null or set_domains != null) {
            const target_id = add_domain orelse remove_domain orelse set_domains.?;
            const action: []const u8 = if (add_domain != null) "add" else if (remove_domain != null) "remove" else "custom_domains";
            const flag_name: []const u8 = if (add_domain != null) "--add-domain" else if (remove_domain != null) "--remove-domain" else "--set-domains";
            if (!cliRequirePathId(target_id)) return 1;
            const domains_csv = domains orelse {
                std.debug.print("{s}Error: --domains required with {s}{s}\n", .{ RED, flag_name, RESET });
                return 1;
            };
            if ((mem.eql(u8, action, "add") or mem.eql(u8, action, "remove")) and !hasAnyDomain(domains_csv)) {
                std.debug.print("{s}Error: --domains must contain at least one domain with {s}{s}\n", .{ RED, flag_name, RESET });
                return 1;
            }
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.appendSlice("{\"");
            try body.appendSlice(action);
            try body.appendSlice("\":");
            try writeDomainsJson(body.writer(), domains_csv);
            try body.append('}');
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/domains", .{target_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "PUT", path, body.items, public_key, secret_key)) return 1;
        } else if (redeploy) |redeploy_id| {
            if (!cliRequirePathId(redeploy_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/redeploy", .{redeploy_id});
            defer allocator.free(path);
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.append('{');
            var has_field = false;
            if (bootstrap) |b| {
                try appendJsonField(&body, false, "bootstrap", b);
                has_field = true;
            }
            if (bootstrap_file) |bf| {
                const boot_content = fs.cwd().readFileAlloc(allocator, bf, 10 * 1024 * 1024) catch |err| {
                    std.debug.print("\x1b[31mError: Bootstrap file not found: {s} ({})\x1b[0m\n", .{ bf, err });
                    return 1;
                };
                defer allocator.free(boot_content);
                try appendJsonField(&body, has_field, "bootstrap_content", boot_content);
                has_field = true;
            }
            if (input_files.items.len > 0) {
                const input_files_json = try buildInputFilesJson(allocator, input_files);
                defer allocator.free(input_files_json);
                if (input_files_json.len > 0) {
                    if (!has_field and input_files_json[0] == ',') {
                        try body.appendSlice(input_files_json[1..]);
                    } else {
                        try body.appendSlice(input_files_json);
                    }
                }
            }
            try body.append('}');
            if (!try cliCall(allocator, "POST", path, body.items, public_key, secret_key)) return 1;
        } else if (logs) |logs_id| {
            if (!cliRequirePathId(logs_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/logs?all=true", .{logs_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "GET", path, "", public_key, secret_key)) return 1;
        } else if (tail) |tail_id| {
            if (!cliRequirePathId(tail_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/logs", .{tail_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "GET", path, "", public_key, secret_key)) return 1;
        } else if (execute_id) |exec_id| {
            const cmd_text = command orelse "";
            var json = std.ArrayList(u8).init(allocator);
            defer json.deinit();
            try json.append('{');
            try appendJsonField(&json, false, "command", cmd_text);
            try json.append('}');
            if (!cliRequirePathId(exec_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/execute", .{exec_id});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "POST", path, json.items, public_key, secret_key)) orelse return 1;
            defer allocator.free(resp);
            // HTTP 202: a long-running command was handed off to a job
            // (job_id, no stdout yet), so poll it to a terminal status.
            const parsed = std.json.parseFromSlice(std.json.Value, allocator, resp, .{}) catch {
                std.debug.print("{s}Error: cannot parse execute response{s}\n{s}\n", .{ RED, RESET, resp });
                return 1;
            };
            defer parsed.deinit();
            if (parsed.value != .object) {
                std.debug.print("{s}Error: unexpected execute response{s}\n{s}\n", .{ RED, RESET, resp });
                return 1;
            }
            if (jsonStr(parsed.value, "job_id")) |jid| {
                if (parsed.value.object.get("stdout") == null) {
                    return try cliWaitServiceJob(allocator, jid, public_key, secret_key);
                }
            }
            // Synchronous result: print stdout/stderr, propagate exit_code.
            if (jsonStr(parsed.value, "stdout")) |so| std.io.getStdOut().writer().writeAll(so) catch {};
            if (jsonStr(parsed.value, "stderr")) |se| std.io.getStdErr().writer().writeAll(se) catch {};
            var exec_rc: i64 = 0;
            if (parsed.value.object.get("exit_code")) |ec| {
                if (ec == .integer) exec_rc = ec.integer;
            }
            if (exec_rc != 0) {
                if (exec_rc < 0 or exec_rc > 255) return 1;
                const exec_rc_u8: u8 = @intCast(exec_rc);
                return exec_rc_u8;
            }
            if (jsonStr(parsed.value, "status")) |st| {
                if (mem.eql(u8, st, "failed") or mem.eql(u8, st, "timeout") or mem.eql(u8, st, "cancelled")) {
                    if (jsonStr(parsed.value, "error")) |err_msg| {
                        std.debug.print("{s}Error: execute {s}: {s}{s}\n", .{ RED, st, err_msg, RESET });
                    } else {
                        std.debug.print("{s}Error: execute ended with status: {s}{s}\n", .{ RED, st, RESET });
                    }
                    return 1;
                }
            }
        } else if (dump_bootstrap) |bootstrap_id| {
            std.debug.print("Fetching bootstrap script from {s}...\n", .{bootstrap_id});
            // Plain literal, not a format string: single braces.
            const json = "{\"command\":\"cat /tmp/bootstrap.sh\"}";
            if (!cliRequirePathId(bootstrap_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}/execute", .{bootstrap_id});
            defer allocator.free(path);
            var json_content = (try cliFetch(allocator, "POST", path, json, public_key, secret_key)) orelse return 1;
            defer allocator.free(json_content);

            // HTTP 202: our command was handed off to a job (job_id, no
            // stdout yet), so poll GET /jobs/:id to a terminal status.
            var polled = false;
            {
                const first = std.json.parseFromSlice(std.json.Value, allocator, json_content, .{}) catch null;
                defer if (first) |f| f.deinit();
                var pending_job: ?[]const u8 = null;
                if (first) |f| {
                    if (f.value == .object and f.value.object.get("stdout") == null) {
                        pending_job = jsonStr(f.value, "job_id");
                    }
                }
                if (pending_job) |jid| {
                    const job_body = (try cliPollServiceJob(allocator, jid, public_key, secret_key)) orelse return 1;
                    allocator.free(json_content);
                    json_content = job_body;
                    polled = true;
                }
            }

            // Parse our response with std.json so escapes (\" \\ \n \uXXXX ...)
            // are decoded and an embedded quote never truncates our script.
            const parsed = std.json.parseFromSlice(std.json.Value, allocator, json_content, .{}) catch {
                std.debug.print("\x1b[31mError: Failed to parse bootstrap response\x1b[0m\n", .{});
                return 1;
            };
            defer parsed.deinit();
            if (polled) {
                const job_status = jsonStr(parsed.value, "status") orelse "";
                if (!mem.eql(u8, job_status, "completed")) {
                    std.debug.print("{s}Error: bootstrap fetch job ended with status: {s}{s}\n", .{ RED, job_status, RESET });
                    return 1;
                }
            }
            if (jsonStr(jobOutputObject(parsed.value), "stdout")) |bootstrap_content| {
                if (dump_file) |file_path| {
                    // Symlink-refusing, O_EXCL temp + atomic rename, owner-only 0700
                    if (!writePrivateAtomicMode(allocator, file_path, bootstrap_content, 0o700)) {
                        std.debug.print("\x1b[31mError: cannot write {s} (symlink or I/O error)\x1b[0m\n", .{file_path});
                        return 1;
                    }
                    std.debug.print("Bootstrap saved to {s}\n", .{file_path});
                } else {
                    std.io.getStdOut().writer().writeAll(bootstrap_content) catch {};
                }
            } else {
                std.debug.print("\x1b[31mError: Failed to fetch bootstrap (service not running or no bootstrap file)\x1b[0m\n", .{});
                return 1;
            }
        } else if (resize) |resize_id| {
            // Validate vcpu
            if (vcpu < 1 or vcpu > 8) {
                std.debug.print("{s}Error: --resize requires -v/--vcpu N (1-8){s}\n", .{ RED, RESET });
                return 1;
            }

            // Build JSON body
            var vcpu_buf: [16]u8 = undefined;
            const vcpu_str = std.fmt.bufPrint(&vcpu_buf, "{d}", .{vcpu}) catch "0";
            const json = try std.fmt.allocPrint(allocator, "{{\"vcpu\":{s}}}", .{vcpu_str});
            defer allocator.free(json);

            // Build path
            if (!cliRequirePathId(resize_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{resize_id});
            defer allocator.free(path);

            // Execute PATCH request
            if (!try cliCall(allocator, "PATCH", path, json, public_key, secret_key)) return 1;

            // Calculate RAM
            const ram = vcpu * 2;
            std.debug.print("\n{s}Service resized to {d} vCPU, {d} GB RAM{s}\n", .{ GREEN, vcpu, ram, RESET });
        } else if (set_unfreeze_on_demand_id) |svc_id| {
            // Handle set-unfreeze-on-demand
            const enabled_arg = set_unfreeze_on_demand_enabled orelse {
                std.debug.print("{s}Error: --set-unfreeze-on-demand requires <service_id> <true|false>{s}\n", .{ RED, RESET });
                return 1;
            };
            const enabled = if (std.ascii.eqlIgnoreCase(enabled_arg, "true") or mem.eql(u8, enabled_arg, "1"))
                true
            else if (std.ascii.eqlIgnoreCase(enabled_arg, "false") or mem.eql(u8, enabled_arg, "0"))
                false
            else {
                std.debug.print("{s}Error: --set-unfreeze-on-demand requires true or false, got: {s}{s}\n", .{ RED, enabled_arg, RESET });
                return 1;
            };
            const enabled_str = if (enabled) "true" else "false";
            const json = try std.fmt.allocPrint(allocator, "{{\"unfreeze_on_demand\":{s}}}", .{enabled_str});
            defer allocator.free(json);

            if (!cliRequirePathId(svc_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{svc_id});
            defer allocator.free(path);

            if (!try cliCall(allocator, "PATCH", path, json, public_key, secret_key)) return 1;

            if (enabled) {
                std.debug.print("\n{s}Unfreeze-on-demand enabled for service {s}{s}\n", .{ GREEN, svc_id, RESET });
            } else {
                std.debug.print("\n{s}Unfreeze-on-demand disabled for service {s}{s}\n", .{ GREEN, svc_id, RESET });
            }
        } else if (show_freeze_page_id) |svc_id| {
            const enabled_str = if (show_freeze_page_enabled) "true" else "false";
            const json = try std.fmt.allocPrint(allocator, "{{\"show_freeze_page\":{s}}}", .{enabled_str});
            defer allocator.free(json);

            if (!cliRequirePathId(svc_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/services/{s}", .{svc_id});
            defer allocator.free(path);

            if (!try cliCall(allocator, "PATCH", path, json, public_key, secret_key)) return 1;

            if (show_freeze_page_enabled) {
                std.debug.print("\n{s}Show-freeze-page enabled for service {s}{s}\n", .{ GREEN, svc_id, RESET });
            } else {
                std.debug.print("\n{s}Show-freeze-page disabled for service {s}{s}\n", .{ GREEN, svc_id, RESET });
            }
        } else if (name) |n| {
            var json_buf: [65536]u8 = undefined;
            var json_stream = std.io.fixedBufferStream(&json_buf);
            const writer = json_stream.writer();
            try writer.writeAll("{\"name\":\"");
            try writeJsonEscaped(writer, n);
            try writer.writeAll("\"");
            if (ports) |p| {
                try writer.writeAll(",\"ports\":");
                if (!try writePortsJson(writer, p)) {
                    std.debug.print("{s}Error: invalid --ports (comma-separated integers 1-65535): {s}{s}\n", .{ RED, p, RESET });
                    return 1;
                }
            }
            if (service_type) |t| {
                try writer.writeAll(",\"service_type\":\"");
                try writeJsonEscaped(writer, t);
                try writer.writeAll("\"");
            }
            if (bootstrap) |b| {
                try writer.writeAll(",\"bootstrap\":\"");
                try writeJsonEscaped(writer, b);
                try writer.writeAll("\"");
            }
            if (bootstrap_file) |bf| {
                const boot_content = fs.cwd().readFileAlloc(allocator, bf, 10 * 1024 * 1024) catch |err| {
                    std.debug.print("\x1b[31mError: Bootstrap file not found: {s} ({})\x1b[0m\n", .{ bf, err });
                    return 1;
                };
                defer allocator.free(boot_content);
                try writer.writeAll(",\"bootstrap_content\":\"");
                try writeJsonEscaped(writer, boot_content);
                try writer.writeAll("\"");
            }
            if (domains) |d| {
                try writer.writeAll(",\"custom_domains\":");
                try writeDomainsJson(writer, d);
            }
            if (vcpu > 0) {
                try writer.print(",\"vcpu\":{d}", .{vcpu});
            }
            if (network) |net| {
                try writer.writeAll(",\"network_mode\":\"");
                try writeJsonEscaped(writer, net);
                try writer.writeAll("\"");
            }
            if (unfreeze_on_demand) {
                try writer.writeAll(",\"unfreeze_on_demand\":true");
            }
            try writer.writeAll(osJsonField(g_target_os) catch "");
            // Add input_files JSON
            const input_files_json = try buildInputFilesJson(allocator, input_files);
            defer allocator.free(input_files_json);
            try writer.writeAll(input_files_json);
            try writer.writeAll("}");
            const json_str = json_stream.getWritten();

            // Check if we need auto-vault
            const has_env = svc_envs.items.len > 0 or svc_env_file != null;

            if (has_env) {
                // Keep our response in memory to extract service_id
                std.debug.print("{s}Creating service...{s}\n", .{ YELLOW, RESET });
                const response_content = (try cliFetch(allocator, "POST", "/services", json_str, public_key, secret_key)) orelse return 1;
                defer allocator.free(response_content);

                // Print the response
                std.debug.print("{s}\n", .{response_content});

                // Extract service_id and auto-set vault
                if (extractJsonField(response_content, "service_id")) |service_id| {
                    const env_content = try buildEnvContent(allocator, svc_envs, svc_env_file);
                    defer allocator.free(env_content);

                    if (env_content.len > 0) {
                        if (try serviceEnvSet(allocator, service_id, env_content, public_key, secret_key)) {
                            std.debug.print("\n{s}Vault configured for service {s}{s}\n", .{ GREEN, service_id, RESET });
                        } else {
                            return 1;
                        }
                    }
                }
            } else {
                std.debug.print("{s}Creating service...{s}\n", .{ YELLOW, RESET });
                if (!try cliCall(allocator, "POST", "/services", json_str, public_key, secret_key)) return 1;
            }
        }
        return 0;
    }

    // Handle languages command
    if (mem.eql(u8, args[1], "languages")) {
        var json_output = false;
        var i: usize = 2;
        while (i < args.len) : (i += 1) {
            if (mem.eql(u8, args[i], "--json")) {
                json_output = true;
            } else if (mem.eql(u8, args[i], "-k") and i + 1 < args.len) {
                i += 1;
                if (secret_key.len == 0) {
                    allocator.free(public_key);
                    public_key = try allocator.dupe(u8, args[i]);
                }
            }
        }

        // Cache path (~/.unsandbox/languages.json). Empty or unset HOME means
        // no cache at all: never fall back to a shared directory like /tmp,
        // where another local user could plant or clobber the file.
        const home_raw = std.process.getEnvVarOwned(allocator, "HOME") catch try allocator.dupe(u8, "");
        defer allocator.free(home_raw);
        const cache_dir: ?[]u8 = if (home_raw.len > 0) try std.fmt.allocPrint(allocator, "{s}/.unsandbox", .{home_raw}) else null;
        defer if (cache_dir) |d| allocator.free(d);
        const cache_file: ?[]u8 = if (cache_dir) |d| try std.fmt.allocPrint(allocator, "{s}/languages.json", .{d}) else null;
        defer if (cache_file) |f| allocator.free(f);

        // Ensure the private (0700) cache directory exists
        if (cache_dir) |d| {
            std.posix.mkdir(d, 0o700) catch {};
        }

        // Check cache first (refusing symlinks)
        var use_cache = false;
        const cache_content: ?[]u8 = if (cache_file) |f| readFileNoFollow(allocator, f, 1024 * 1024) else null;
        defer if (cache_content) |cc| allocator.free(cc);

        if (cache_content) |cc| {
            // Check timestamp
            const ts_prefix = "\"timestamp\":";
            if (mem.indexOf(u8, cc, ts_prefix)) |ts_start_idx| {
                const ts_value_start = ts_start_idx + ts_prefix.len;
                var ts_value_end = ts_value_start;
                while (ts_value_end < cc.len and (cc[ts_value_end] >= '0' and cc[ts_value_end] <= '9')) {
                    ts_value_end += 1;
                }
                if (ts_value_end > ts_value_start) {
                    const ts_str = cc[ts_value_start..ts_value_end];
                    const cache_timestamp = std.fmt.parseInt(i64, ts_str, 10) catch 0;
                    const current_timestamp = std.time.timestamp();
                    if (current_timestamp - cache_timestamp < LANGUAGES_CACHE_TTL) {
                        use_cache = true;
                    }
                }
            }
        }

        var json_content: []const u8 = undefined;
        var json_content_owned = false;

        if (use_cache) {
            json_content = cache_content.?;
        } else {
            // Fetch languages from API
            const api_content = (try cliFetch(allocator, "GET", "/languages", "", public_key, secret_key)) orelse return 1;
            json_content = api_content;
            json_content_owned = true;

            // Save to cache with timestamp
            const arr_prefix = "\"languages\":[";
            if (mem.indexOf(u8, api_content, arr_prefix)) |start_idx| {
                const arr_start = start_idx + arr_prefix.len - 1; // Include the '['
                if (mem.indexOfPos(u8, api_content, arr_start, "]")) |end_idx| {
                    const languages_array = api_content[arr_start .. end_idx + 1];
                    const current_ts = std.time.timestamp();
                    const cache_data = try std.fmt.allocPrint(allocator, "{{\"languages\":{s},\"timestamp\":{d}}}", .{ languages_array, current_ts });
                    defer allocator.free(cache_data);

                    // Write cache file atomically (0600 temp + rename, refuses symlinks)
                    if (cache_file) |f| _ = writePrivateAtomic(allocator, f, cache_data);
                }
            }
        }

        defer if (json_content_owned) allocator.free(json_content);
        const lang_out = std.io.getStdOut().writer();

        if (json_output) {
            // Find and print just the languages array
            const arr_prefix = "\"languages\":[";
            if (mem.indexOf(u8, json_content, arr_prefix)) |start_idx| {
                const arr_start = start_idx + arr_prefix.len - 1; // Include the '['
                if (mem.indexOfPos(u8, json_content, arr_start, "]")) |end_idx| {
                    try lang_out.print("{s}\n", .{json_content[arr_start .. end_idx + 1]});
                } else {
                    try lang_out.print("{s}\n", .{json_content});
                }
            } else {
                try lang_out.print("{s}\n", .{json_content});
            }
        } else {
            // Parse and print one language per line
            const arr_prefix = "\"languages\":[";
            if (mem.indexOf(u8, json_content, arr_prefix)) |start_idx| {
                const arr_start = start_idx + arr_prefix.len;
                if (mem.indexOfPos(u8, json_content, arr_start, "]")) |end_idx| {
                    const arr_content = json_content[arr_start..end_idx];
                    // Split by comma and extract language names
                    var it = mem.splitSequence(u8, arr_content, ",");
                    while (it.next()) |item| {
                        // Trim whitespace and quotes
                        const trimmed = mem.trim(u8, item, &std.ascii.whitespace);
                        if (trimmed.len > 2 and trimmed[0] == '"') {
                            // Remove quotes
                            const lang = trimmed[1 .. trimmed.len - 1];
                            try lang_out.print("{s}\n", .{lang});
                        }
                    }
                } else {
                    try lang_out.print("{s}\n", .{json_content});
                }
            } else {
                try lang_out.print("{s}\n", .{json_content});
            }
        }
        return 0;
    }

    // Handle image command
    if (mem.eql(u8, args[1], "image")) {
        var list = false;
        var info: ?[]const u8 = null;
        var delete: ?[]const u8 = null;
        var lock: ?[]const u8 = null;
        var unlock: ?[]const u8 = null;
        var publish: ?[]const u8 = null;
        var source_type: ?[]const u8 = null;
        var visibility_id: ?[]const u8 = null;
        var visibility_mode: ?[]const u8 = null;
        var spawn: ?[]const u8 = null;
        var clone: ?[]const u8 = null;
        var name: ?[]const u8 = null;
        var ports: ?[]const u8 = null;
        var description: ?[]const u8 = null;
        var list_filter: ?[]const u8 = null;
        var grant_id: ?[]const u8 = null;
        var grant_key: ?[]const u8 = null;
        var revoke_id: ?[]const u8 = null;
        var revoke_key: ?[]const u8 = null;
        var trusted_id: ?[]const u8 = null;
        var transfer_id: ?[]const u8 = null;
        var transfer_key: ?[]const u8 = null;
        var i: usize = 2;
        while (i < args.len) : (i += 1) {
            if (mem.eql(u8, args[i], "--list") or mem.eql(u8, args[i], "-l")) {
                list = true;
            } else if (mem.eql(u8, args[i], "--owned")) {
                list = true;
                list_filter = "owned";
            } else if (mem.eql(u8, args[i], "--shared")) {
                list = true;
                list_filter = "shared";
            } else if (mem.eql(u8, args[i], "--public")) {
                list = true;
                list_filter = "public";
            } else if (mem.eql(u8, args[i], "--grant") and i + 2 < args.len) {
                i += 1;
                grant_id = args[i];
                i += 1;
                grant_key = args[i];
            } else if (mem.eql(u8, args[i], "--revoke") and i + 2 < args.len) {
                i += 1;
                revoke_id = args[i];
                i += 1;
                revoke_key = args[i];
            } else if (mem.eql(u8, args[i], "--trusted") and i + 1 < args.len) {
                i += 1;
                trusted_id = args[i];
            } else if (mem.eql(u8, args[i], "--transfer") and i + 2 < args.len) {
                i += 1;
                transfer_id = args[i];
                i += 1;
                transfer_key = args[i];
            } else if (mem.eql(u8, args[i], "--description") and i + 1 < args.len) {
                i += 1;
                description = args[i];
            } else if (mem.eql(u8, args[i], "--info") and i + 1 < args.len) {
                i += 1;
                info = args[i];
            } else if (mem.eql(u8, args[i], "--delete") and i + 1 < args.len) {
                i += 1;
                delete = args[i];
            } else if (mem.eql(u8, args[i], "--lock") and i + 1 < args.len) {
                i += 1;
                lock = args[i];
            } else if (mem.eql(u8, args[i], "--unlock") and i + 1 < args.len) {
                i += 1;
                unlock = args[i];
            } else if (mem.eql(u8, args[i], "--publish") and i + 1 < args.len) {
                i += 1;
                publish = args[i];
            } else if (mem.eql(u8, args[i], "--source-type") and i + 1 < args.len) {
                i += 1;
                source_type = args[i];
            } else if (mem.eql(u8, args[i], "--visibility") and i + 2 < args.len) {
                i += 1;
                visibility_id = args[i];
                i += 1;
                visibility_mode = args[i];
            } else if (mem.eql(u8, args[i], "--spawn") and i + 1 < args.len) {
                i += 1;
                spawn = args[i];
            } else if (mem.eql(u8, args[i], "--clone") and i + 1 < args.len) {
                i += 1;
                clone = args[i];
            } else if (mem.eql(u8, args[i], "--name") and i + 1 < args.len) {
                i += 1;
                name = args[i];
            } else if (mem.eql(u8, args[i], "--ports") and i + 1 < args.len) {
                i += 1;
                ports = args[i];
            } else if (mem.eql(u8, args[i], "-k") and i + 1 < args.len) {
                i += 1;
                if (secret_key.len == 0) {
                    allocator.free(public_key);
                    public_key = try allocator.dupe(u8, args[i]);
                }
            }
        }

        // Every image ID we splice into a URL path must be a plain segment.
        for ([_]?[]const u8{ info, delete, lock, unlock, publish, visibility_id, spawn, clone, grant_id, revoke_id, trusted_id, transfer_id }) |maybe_id| {
            if (maybe_id) |id| {
                if (!validPathId(id)) {
                    std.debug.print("{s}Error: invalid resource ID: {s}{s}\n", .{ RED, id, RESET });
                    return 1;
                }
            }
        }

        if (grant_id != null or revoke_id != null) {
            // POST /images/:id/grant|revoke with {"api_key": KEY}
            const is_grant = grant_id != null;
            const img_id = if (is_grant) grant_id.? else revoke_id.?;
            const key = if (is_grant) grant_key.? else revoke_key.?;
            if (!cliRequirePathId(img_id)) return 1;
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.append('{');
            try appendJsonField(&body, false, "api_key", key);
            try body.append('}');
            const action: []const u8 = if (is_grant) "grant" else "revoke";
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/{s}", .{ img_id, action });
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "POST", path, body.items, public_key, secret_key)) orelse return 1;
            allocator.free(resp);
            if (is_grant) {
                std.debug.print("{s}Image {s} access granted to {s}{s}\n", .{ GREEN, img_id, key, RESET });
            } else {
                std.debug.print("{s}Image {s} access revoked from {s}{s}\n", .{ GREEN, img_id, key, RESET });
            }
        } else if (trusted_id) |tid| {
            if (!cliRequirePathId(tid)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/trusted", .{tid});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "GET", path, "", public_key, secret_key)) orelse return 1;
            defer allocator.free(resp);
            const parsed = std.json.parseFromSlice(std.json.Value, allocator, resp, .{}) catch {
                std.debug.print("{s}Error: Failed to parse trusted keys response{s}\n", .{ RED, RESET });
                return 1;
            };
            defer parsed.deinit();
            // Prefer trusted_keys, fall back to trusted.
            var keys: ?std.json.Value = null;
            if (parsed.value == .object) {
                keys = parsed.value.object.get("trusted_keys") orelse parsed.value.object.get("trusted");
            }
            const out = std.io.getStdOut().writer();
            if (keys != null and keys.? == .array and keys.?.array.items.len > 0) {
                for (keys.?.array.items) |k| {
                    if (k == .string) {
                        out.print("{s}\n", .{k.string}) catch {};
                    } else if (jsonStr(k, "api_key")) |ak| {
                        out.print("{s}\n", .{ak}) catch {};
                    } else if (jsonStr(k, "trusted_api_key")) |tak| {
                        out.print("{s}\n", .{tak}) catch {};
                    }
                }
            } else {
                out.print("No trusted API keys.\n", .{}) catch {};
            }
        } else if (transfer_id) |xid| {
            if (!cliRequirePathId(xid)) return 1;
            // POST /images/:id/transfer with {"to_api_key": KEY}
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.append('{');
            try appendJsonField(&body, false, "to_api_key", transfer_key.?);
            try body.append('}');
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/transfer", .{xid});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "POST", path, body.items, public_key, secret_key)) orelse return 1;
            allocator.free(resp);
            std.debug.print("{s}Image {s} transferred to {s}{s}\n", .{ GREEN, xid, transfer_key.?, RESET });
        } else if (list) {
            if (list_filter) |lf| {
                if (!cliRequirePathId(lf)) return 1;
                const path = try std.fmt.allocPrint(allocator, "/images/{s}", .{lf});
                defer allocator.free(path);
                if (!try cliCall(allocator, "GET", path, "", public_key, secret_key)) return 1;
            } else {
                if (!try cliCall(allocator, "GET", "/images", "", public_key, secret_key)) return 1;
            }
        } else if (info) |inf| {
            if (!cliRequirePathId(inf)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/images/{s}", .{inf});
            defer allocator.free(path);
            if (!try cliCall(allocator, "GET", path, "", public_key, secret_key)) return 1;
        } else if (delete) |del_id| {
            if (!cliRequirePathId(del_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/images/{s}", .{del_id});
            defer allocator.free(path);
            const success_msg = try std.fmt.allocPrint(allocator, "Image deleted: {s}", .{del_id});
            defer allocator.free(success_msg);
            if (!try execDestructiveCurl(allocator, "DELETE", path, "", public_key, secret_key, success_msg)) return 1;
        } else if (lock) |lock_id| {
            if (!cliRequirePathId(lock_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/lock", .{lock_id});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "POST", path, "", public_key, secret_key)) orelse return 1;
            allocator.free(resp);
            std.debug.print("{s}Image locked: {s}{s}\n", .{ GREEN, lock_id, RESET });
        } else if (unlock) |unlock_id| {
            if (!cliRequirePathId(unlock_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/unlock", .{unlock_id});
            defer allocator.free(path);
            const success_msg = try std.fmt.allocPrint(allocator, "Image unlocked: {s}", .{unlock_id});
            defer allocator.free(success_msg);
            if (!try execDestructiveCurl(allocator, "POST", path, "", public_key, secret_key, success_msg)) return 1;
        } else if (publish) |pub_id| {
            if (!cliRequirePathId(pub_id)) return 1;
            if (source_type == null) {
                std.debug.print("{s}Error: --publish requires --source-type (service or snapshot){s}\n", .{ RED, RESET });
                return 1;
            }
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.append('{');
            try appendJsonField(&body, false, "source_type", source_type.?);
            try appendJsonField(&body, true, "source_id", pub_id);
            if (name) |n| if (n.len > 0) try appendJsonField(&body, true, "name", n);
            if (description) |d| try appendJsonField(&body, true, "description", d);
            try body.append('}');
            if (!try cliCall(allocator, "POST", "/images", body.items, public_key, secret_key)) return 1;
        } else if (visibility_id) |vis_id| {
            if (!cliRequirePathId(vis_id)) return 1;
            if (visibility_mode == null) {
                std.debug.print("{s}Error: --visibility requires a mode (private, unlisted, or public){s}\n", .{ RED, RESET });
                return 1;
            }
            const vis_esc = try jsonEscapeAlloc(allocator, visibility_mode.?);
            defer allocator.free(vis_esc);
            const json = try std.fmt.allocPrint(allocator, "{{\"visibility\":\"{s}\"}}", .{vis_esc});
            defer allocator.free(json);
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/visibility", .{vis_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, json, public_key, secret_key)) return 1;
            std.debug.print("{s}Image visibility set to {s}: {s}{s}\n", .{ GREEN, visibility_mode.?, vis_id, RESET });
        } else if (spawn) |spawn_id| {
            if (!cliRequirePathId(spawn_id)) return 1;
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.append('{');
            var has_field = false;
            if (name) |n| {
                if (n.len > 0) {
                    try appendJsonField(&body, false, "name", n);
                    has_field = true;
                }
            }
            if (ports) |p| {
                if (has_field) try body.append(',');
                try body.appendSlice("\"ports\":");
                if (!try writePortsJson(body.writer(), p)) {
                    std.debug.print("{s}Error: invalid --ports (comma-separated integers 1-65535): {s}{s}\n", .{ RED, p, RESET });
                    return 1;
                }
            }
            try body.append('}');
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/spawn", .{spawn_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, body.items, public_key, secret_key)) return 1;
        } else if (clone) |clone_id| {
            if (!cliRequirePathId(clone_id)) return 1;
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.append('{');
            var has_field = false;
            if (name) |n| {
                if (n.len > 0) {
                    try appendJsonField(&body, false, "name", n);
                    has_field = true;
                }
            }
            if (description) |d| try appendJsonField(&body, has_field, "description", d);
            try body.append('}');
            const path = try std.fmt.allocPrint(allocator, "/images/{s}/clone", .{clone_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, body.items, public_key, secret_key)) return 1;
        } else {
            std.debug.print("{s}Error: No image action specified. Use --list, --info, --delete, --publish, etc.{s}\n", .{ RED, RESET });
            return 1;
        }
        return 0;
    }

    // Handle snapshot command
    if (mem.eql(u8, args[1], "snapshot")) {
        var list = false;
        var info: ?[]const u8 = null;
        var delete: ?[]const u8 = null;
        var lock: ?[]const u8 = null;
        var unlock: ?[]const u8 = null;
        var restore: ?[]const u8 = null;
        var clone: ?[]const u8 = null;
        var clone_type: ?[]const u8 = null;
        var name: ?[]const u8 = null;
        var shell: ?[]const u8 = null;
        var ports: ?[]const u8 = null;
        var show_help = false;
        var i: usize = 2;
        while (i < args.len) : (i += 1) {
            if (mem.eql(u8, args[i], "--list") or mem.eql(u8, args[i], "-l")) {
                list = true;
            } else if (mem.eql(u8, args[i], "--help") or mem.eql(u8, args[i], "-h")) {
                show_help = true;
            } else if (mem.eql(u8, args[i], "--info") and i + 1 < args.len) {
                i += 1;
                info = args[i];
            } else if (mem.eql(u8, args[i], "--delete") and i + 1 < args.len) {
                i += 1;
                delete = args[i];
            } else if (mem.eql(u8, args[i], "--lock") and i + 1 < args.len) {
                i += 1;
                lock = args[i];
            } else if (mem.eql(u8, args[i], "--unlock") and i + 1 < args.len) {
                i += 1;
                unlock = args[i];
            } else if (mem.eql(u8, args[i], "--restore") and i + 1 < args.len) {
                i += 1;
                restore = args[i];
            } else if (mem.eql(u8, args[i], "--clone") and i + 1 < args.len) {
                i += 1;
                clone = args[i];
            } else if (mem.eql(u8, args[i], "--type") and i + 1 < args.len) {
                i += 1;
                clone_type = args[i];
            } else if (mem.eql(u8, args[i], "--name") and i + 1 < args.len) {
                i += 1;
                name = args[i];
            } else if (mem.eql(u8, args[i], "--shell") and i + 1 < args.len) {
                i += 1;
                shell = args[i];
            } else if (mem.eql(u8, args[i], "--ports") and i + 1 < args.len) {
                i += 1;
                ports = args[i];
            } else if ((mem.eql(u8, args[i], "-k") or mem.eql(u8, args[i], "--key")) and i + 1 < args.len) {
                i += 1;
                if (secret_key.len == 0) {
                    allocator.free(public_key);
                    public_key = try allocator.dupe(u8, args[i]);
                }
            } else if ((mem.eql(u8, args[i], "-p") or mem.eql(u8, args[i], "--account")) and i + 1 < args.len) {
                i += 1;
            }
        }

        if (show_help) {
            std.debug.print("Usage: {s} snapshot [options]\n", .{args[0]});
            std.debug.print("  -l, --list               List all snapshots\n", .{});
            std.debug.print("  --info ID                Get snapshot details\n", .{});
            std.debug.print("  --delete ID              Delete a snapshot\n", .{});
            std.debug.print("  --lock ID                Lock snapshot to prevent deletion\n", .{});
            std.debug.print("  --unlock ID              Unlock snapshot\n", .{});
            std.debug.print("  --restore ID             Restore a snapshot\n", .{});
            std.debug.print("  --clone ID [--type session|service] [--name NAME] [--shell SHELL] [--ports PORTS]\n", .{});
            return 0;
        }

        for ([_]?[]const u8{ info, delete, lock, unlock, restore, clone }) |maybe_id| {
            if (maybe_id) |id| {
                if (!validPathId(id)) {
                    std.debug.print("{s}Error: invalid resource ID: {s}{s}\n", .{ RED, id, RESET });
                    return 1;
                }
            }
        }

        if (list) {
            if (!try cliCall(allocator, "GET", "/snapshots", "", public_key, secret_key)) return 1;
        } else if (info) |inf| {
            if (!cliRequirePathId(inf)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}", .{inf});
            defer allocator.free(path);
            if (!try cliCall(allocator, "GET", path, "", public_key, secret_key)) return 1;
        } else if (delete) |del_id| {
            if (!cliRequirePathId(del_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}", .{del_id});
            defer allocator.free(path);
            const success_msg = try std.fmt.allocPrint(allocator, "Snapshot deleted: {s}", .{del_id});
            defer allocator.free(success_msg);
            if (!try execDestructiveCurl(allocator, "DELETE", path, "", public_key, secret_key, success_msg)) return 1;
        } else if (lock) |lock_id| {
            if (!cliRequirePathId(lock_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/lock", .{lock_id});
            defer allocator.free(path);
            const resp = (try cliFetch(allocator, "POST", path, "", public_key, secret_key)) orelse return 1;
            allocator.free(resp);
            std.debug.print("{s}Snapshot locked: {s}{s}\n", .{ GREEN, lock_id, RESET });
        } else if (unlock) |unlock_id| {
            if (!cliRequirePathId(unlock_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/unlock", .{unlock_id});
            defer allocator.free(path);
            const success_msg = try std.fmt.allocPrint(allocator, "Snapshot unlocked: {s}", .{unlock_id});
            defer allocator.free(success_msg);
            if (!try execDestructiveCurl(allocator, "POST", path, "", public_key, secret_key, success_msg)) return 1;
        } else if (restore) |restore_id| {
            if (!cliRequirePathId(restore_id)) return 1;
            const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/restore", .{restore_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, "", public_key, secret_key)) return 1;
        } else if (clone) |clone_id| {
            if (!cliRequirePathId(clone_id)) return 1;
            const ct = clone_type orelse "session";
            if (!mem.eql(u8, ct, "session") and !mem.eql(u8, ct, "service")) {
                std.debug.print("{s}Error: --type must be 'session' or 'service', got: {s}{s}\n", .{ RED, ct, RESET });
                return 1;
            }
            var body = std.ArrayList(u8).init(allocator);
            defer body.deinit();
            try body.append('{');
            try appendJsonField(&body, false, "type", ct);
            if (name) |n| {
                if (n.len > 0) try appendJsonField(&body, true, "name", n);
            }
            if (shell) |s| {
                if (s.len > 0) try appendJsonField(&body, true, "shell", s);
            }
            if (ports) |p| {
                if (p.len > 0) {
                    try body.appendSlice(",\"ports\":");
                    if (!try writePortsJson(body.writer(), p)) {
                        std.debug.print("{s}Error: invalid --ports (comma-separated integers 1-65535): {s}{s}\n", .{ RED, p, RESET });
                        return 1;
                    }
                }
            }
            try body.append('}');
            const path = try std.fmt.allocPrint(allocator, "/snapshots/{s}/clone", .{clone_id});
            defer allocator.free(path);
            if (!try cliCall(allocator, "POST", path, body.items, public_key, secret_key)) return 1;
        } else {
            std.debug.print("{s}Error: No snapshot action specified. Use --list, --info, --delete, --lock, --unlock, --restore, or --clone.{s}\n", .{ RED, RESET });
            return 1;
        }
        return 0;
    }

    // Handle key command
    if (mem.eql(u8, args[1], "key")) {
        var buy_credit = false;
        var rotate = false;
        var otp_flag: ?[]const u8 = null;
        var i: usize = 2;
        while (i < args.len) : (i += 1) {
            if (mem.eql(u8, args[i], "--buy-credit")) {
                buy_credit = true;
            } else if (mem.eql(u8, args[i], "--rotate")) {
                rotate = true;
            } else if (mem.eql(u8, args[i], "--otp") and i + 1 < args.len) {
                i += 1;
                otp_flag = args[i];
            } else if (mem.eql(u8, args[i], "-k") and i + 1 < args.len) {
                i += 1;
                if (secret_key.len == 0) {
                    allocator.free(public_key);
                    public_key = try allocator.dupe(u8, args[i]);
                }
            }
        }

        if (rotate) {
            return try cmdKeyRotate(allocator, public_key, secret_key, otp_flag, arg_pk, arg_sk, account_index);
        }

        if (buy_credit) {
            var url_list = std.ArrayList(u8).init(allocator);
            defer url_list.deinit();
            try url_list.appendSlice(portalBase());
            try url_list.appendSlice("/buy-credit?key=");
            try pctAppend(&url_list, public_key);
            const url = url_list.items;
            if (!isSafeBrowserUrl(url)) {
                std.debug.print("{s}Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters){s}\n", .{ RED, RESET });
                return 1;
            }
            const out = std.io.getStdOut().writer();
            try out.print("Opening buy credit page in browser...\nIf browser doesn't open, visit: {s}\n", .{url});
            // Spawn our opener directly with url as a lone argv element (no shell).
            if (!runArgv(allocator, &[_][]const u8{ "xdg-open", url })) {
                _ = runArgv(allocator, &[_][]const u8{ "open", url });
            }
            return 0;
        }
        return try cmdKeyValidate(allocator, public_key, secret_key);
    }

    // Execute mode - collect our flags (-e/-n/-v/-a/-o/-f) and find our source file
    var source_file: ?[]const u8 = null;
    var exec_envs = std.ArrayList([]const u8).init(allocator);
    defer exec_envs.deinit();
    var exec_files = std.ArrayList(InputFileArg).init(allocator);
    defer exec_files.deinit();
    var network_mode: ?[]const u8 = null;
    var exec_vcpu: ?u32 = null;
    var return_artifact = false;
    var artifact_dir: ?[]const u8 = null;
    {
        const stderr = std.io.getStdErr().writer();
        var exec_i: usize = 1;
        while (exec_i < args.len) : (exec_i += 1) {
            const arg = args[exec_i];
            const takes_value = mem.eql(u8, arg, "--account") or mem.eql(u8, arg, "-p") or
                mem.eql(u8, arg, "-k") or mem.eql(u8, arg, "-e") or mem.eql(u8, arg, "--env") or
                mem.eql(u8, arg, "-n") or mem.eql(u8, arg, "--network") or mem.eql(u8, arg, "-v") or mem.eql(u8, arg, "--vcpu") or
                mem.eql(u8, arg, "-o") or mem.eql(u8, arg, "--output") or mem.eql(u8, arg, "-f") or mem.eql(u8, arg, "--file") or
                mem.eql(u8, arg, "-F") or mem.eql(u8, arg, "--file-path");
            if (takes_value) {
                if (exec_i + 1 >= args.len) {
                    stderr.print("{s}Error: {s} requires a value{s}\n", .{ RED, arg, RESET }) catch {};
                    return 2;
                }
                exec_i += 1;
                const val = args[exec_i];
                if (mem.eql(u8, arg, "-e") or mem.eql(u8, arg, "--env")) {
                    const eq = mem.indexOfScalar(u8, val, '=') orelse 0;
                    if (eq == 0) {
                        stderr.print("{s}Error: -e expects KEY=VALUE, got: {s}{s}\n", .{ RED, val, RESET }) catch {};
                        return 2;
                    }
                    try exec_envs.append(val);
                } else if (mem.eql(u8, arg, "-n") or mem.eql(u8, arg, "--network")) {
                    network_mode = val;
                } else if (mem.eql(u8, arg, "-v") or mem.eql(u8, arg, "--vcpu")) {
                    const n = std.fmt.parseInt(u32, val, 10) catch 0;
                    if (n < 1 or n > 8) {
                        stderr.print("{s}Error: {s} requires an integer 1-8, got: {s}{s}\n", .{ RED, arg, val, RESET }) catch {};
                        return 2;
                    }
                    exec_vcpu = n;
                } else if (mem.eql(u8, arg, "-o") or mem.eql(u8, arg, "--output")) {
                    artifact_dir = val;
                    return_artifact = true;
                } else if (mem.eql(u8, arg, "-f") or mem.eql(u8, arg, "--file") or mem.eql(u8, arg, "-F") or mem.eql(u8, arg, "--file-path")) {
                    const preserve_path = mem.eql(u8, arg, "-F") or mem.eql(u8, arg, "--file-path");
                    fs.cwd().access(val, .{}) catch {
                        stderr.print("{s}Error: File not found: {s}{s}\n", .{ RED, val, RESET }) catch {};
                        return 1;
                    };
                    try exec_files.append(InputFileArg{ .path = val, .preserve_path = preserve_path });
                }
                // --account / -p / -k were consumed by our credential pre-scan
            } else if (mem.eql(u8, arg, "-a") or mem.eql(u8, arg, "--artifacts")) {
                return_artifact = true;
            } else if (mem.startsWith(u8, arg, "-")) {
                stderr.print("{s}Unknown option: {s}{s}\n", .{ RED, arg, RESET }) catch {};
                std.process.exit(1);
            } else if (source_file == null) {
                source_file = arg;
            } else {
                stderr.print("{s}Error: unexpected argument: {s}{s}\n", .{ RED, arg, RESET }) catch {};
                return 2;
            }
        }
    }

    if (source_file == null) {
        std.debug.print("\x1b[31mError: No source file specified\x1b[0m\n", .{});
        return 1;
    }

    const filename = source_file.?;

    // Detect language
    // Same extension table as the library's detectLanguage (C parity).
    const lang = detectLanguage(filename) orelse {
        std.debug.print("\x1b[31mError: Cannot detect language\x1b[0m\n", .{});
        return 1;
    };

    // Read source file
    const code = fs.cwd().readFileAlloc(allocator, filename, 10 * 1024 * 1024) catch |err| {
        std.debug.print("\x1b[31mError reading file: {}\x1b[0m\n", .{err});
        return 1;
    };
    defer allocator.free(code);

    // Build JSON in memory with full RFC 8259 string escaping.
    // execCurlWithStatus hands it to curl via a private 0600 temp file.
    var json_buf = std.ArrayList(u8).init(allocator);
    defer json_buf.deinit();
    const writer = json_buf.writer();
    try writer.writeByte('{');
    try appendJsonField(&json_buf, false, "language", lang);
    try appendJsonField(&json_buf, true, "code", code);
    if (exec_envs.items.len > 0) {
        // Every entry was checked for a non-empty KEY before '=' while parsing
        try writer.writeAll(",\"env\":{");
        var first_env = true;
        for (exec_envs.items) |kv| {
            const eq = mem.indexOfScalar(u8, kv, '=') orelse continue;
            if (!first_env) try writer.writeByte(',');
            first_env = false;
            try writer.writeByte('"');
            try writeJsonEscaped(writer, kv[0..eq]);
            try writer.writeAll("\":\"");
            try writeJsonEscaped(writer, kv[eq + 1 ..]);
            try writer.writeByte('"');
        }
        try writer.writeByte('}');
    }
    if (network_mode) |nm| try appendJsonField(&json_buf, true, "network_mode", nm);
    if (exec_vcpu) |vc| try writer.print(",\"vcpu\":{d}", .{vc});
    if (return_artifact) try writer.writeAll(",\"return_artifact\":true");
    const exec_files_json = try buildInputFilesJson(allocator, exec_files);
    defer allocator.free(exec_files_json);
    try writer.writeAll(exec_files_json);
    try writer.writeAll(osJsonField(g_target_os) catch "");
    try writer.writeAll("}");

    const result = try execCurlWithStatus(allocator, "POST", "/execute", json_buf.items, public_key, secret_key, &.{});
    const response_content = result.body;
    defer allocator.free(response_content);
    const http_status = result.status;

    if (http_status == 0) {
        std.debug.print("\x1b[31mError: request to POST /execute failed (no HTTP response)\x1b[0m\n", .{});
        return 1;
    }

    // Check for clock drift errors
    if (mem.indexOf(u8, response_content, "timestamp") != null and
        (mem.indexOf(u8, response_content, "401") != null or
         mem.indexOf(u8, response_content, "expired") != null or
         mem.indexOf(u8, response_content, "invalid") != null))
    {
        std.debug.print("\x1b[31mError: Request timestamp expired (must be within 5 minutes of server time)\x1b[0m\n", .{});
        std.debug.print("\x1b[33mYour computer's clock may have drifted.\x1b[0m\n", .{});
        std.debug.print("\x1b[33mCheck your system time and sync with NTP if needed:\x1b[0m\n", .{});
        std.debug.print("\x1b[33m  Linux:   sudo ntpdate -s time.nist.gov\x1b[0m\n", .{});
        std.debug.print("\x1b[33m  macOS:   sudo sntp -sS time.apple.com\x1b[0m\n", .{});
        std.debug.print("\x1b[33m  Windows: w32tm /resync\x1b[0m\n", .{});
        return 1;
    }

    // 402 / 429 / credit-403 were already reported (with Retry-After) by execCurlWithStatus.
    if (isPaymentRateError(http_status, response_content)) return 1;

    if (http_status < 200 or http_status >= 300) {
        std.debug.print("\x1b[31mError: HTTP {d}\x1b[0m\n{s}\n", .{ http_status, response_content });
        return 1;
    }

    // HTTP 202 / async-style response: poll the job until it reaches a terminal state.
    var polled_body: ?[]const u8 = null;
    defer if (polled_body) |pb| allocator.free(pb);
    var job_failed = false;
    {
        const first = std.json.parseFromSlice(std.json.Value, allocator, response_content, .{}) catch {
            std.debug.print("{s}Error: cannot parse execute response{s}\n{s}\n", .{ RED, RESET, response_content });
            return 1;
        };
        defer first.deinit();
        const has_stdout = jsonStr(jobOutputObject(first.value), "stdout") != null;
        if (!has_stdout) {
            if (jsonStr(first.value, "job_id")) |jid| {
                polled_body = (try cliPollServiceJob(allocator, jid, public_key, secret_key)) orelse return 1;
            } else if (http_status == 202) {
                std.debug.print("{s}Error: HTTP 202 without job_id{s}\n{s}\n", .{ RED, RESET, response_content });
                return 1;
            }
        }
    }
    const final_body: []const u8 = polled_body orelse response_content;

    const parsed = std.json.parseFromSlice(std.json.Value, allocator, final_body, .{}) catch {
        std.debug.print("{s}Error: cannot parse execute response{s}\n{s}\n", .{ RED, RESET, final_body });
        return 1;
    };
    defer parsed.deinit();

    if (polled_body != null) {
        const status = jsonStr(parsed.value, "status") orelse "";
        if (!mem.eql(u8, status, "completed")) {
            job_failed = true;
            const jid = jsonStr(parsed.value, "job_id") orelse "";
            std.debug.print("{s}Job {s} ended with status: {s}{s}\n", .{ RED, jid, status, RESET });
        }
    }

    // Output lives at top level; fall back to a nested "result" object.
    const res = jobOutputObject(parsed.value);
    if (jsonStr(res, "stdout")) |so| std.io.getStdOut().writer().writeAll(so) catch {};
    if (jsonStr(res, "stderr")) |se| std.io.getStdErr().writer().writeAll(se) catch {};

    var exit_code: i64 = 0;
    if (res == .object) {
        if (res.object.get("exit_code")) |ec| {
            if (ec == .integer) exit_code = ec.integer;
        }
    }

    if (return_artifact) {
        const failures = saveArtifacts(allocator, final_body, artifact_dir orelse ".");
        if (failures > 0) {
            std.debug.print("{s}Error: {d} artifact(s) not saved{s}\n", .{ RED, failures, RESET });
            return 1;
        }
    }

    if (job_failed and exit_code == 0) return 1;
    if (exit_code == 0) return 0;
    if (exit_code < 1 or exit_code > 255) return 1;
    const code_u8: u8 = @intCast(exit_code);
    return code_u8;
}
