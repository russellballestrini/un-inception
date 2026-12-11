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


// UN CLI - D Implementation (using curl subprocess for simplicity)
// Compile: dmd un.d -of=un_d
// Or with LDC: ldc2 un.d -of=un_d
// Usage:
//   un_d script.py
//   un_d -e KEY=VALUE script.py
//   un_d session --list
//   un_d service --name web --ports 8080

import std.stdio;
import std.file;
import std.path;
import std.process;
import std.string;
import std.conv;
import std.array;
import std.algorithm;
import std.typecons;
import std.json;
import core.stdc.stdlib : exit;

// API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com, no trailing slash)
string API_BASE() {
    static string cached;
    if (cached is null) {
        string base = environment.get("UNSANDBOX_API_URL", "");
        if (base.empty) base = "https://api.unsandbox.com";
        while (base.length > 0 && base[$-1] == '/') base = base[0 .. $-1];
        cached = base;
    }
    return cached;
}
// Target OS from the global --os flag: "" (field omitted, API default linux),
// "linux" or "freebsd". Sent as "os" in POST /execute, /sessions, /services.
string g_targetOs = "";

// Normalize a target OS name: "linux" or "freebsd", case-insensitive.
// Returns null for any other value (including the empty string).
string normalizeOs(string os) {
    string v = os.toLower;
    if (v == "linux" || v == "freebsd") return v;
    return null;
}

// JSON fragment `,"os":"..."` for a request body, "" when os is empty.
// Throws on an invalid value so library callers fail before any request.
string osJsonField(string os) {
    if (os.empty) return "";
    string v = normalizeOs(os);
    if (v is null) throw new Exception(format("invalid os '%s' (expected linux or freebsd)", os));
    return format(`,"os":"%s"`, v);
}

// Remove the global --os OS / --os=OS flag from args (any position) and
// validate it into g_targetOs before any request is made. Returns false
// after printing an error to stderr.
bool extractOsFlag(ref string[] args) {
    string[] kept = args.length > 0 ? [args[0]] : [];
    for (size_t i = 1; i < args.length; i++) {
        string val;
        if (args[i] == "--os") {
            if (i + 1 >= args.length) {
                stderr.writeln("Error: --os requires a value: linux or freebsd");
                return false;
            }
            val = args[++i];
        } else if (args[i].startsWith("--os=")) {
            val = args[i][5 .. $];
        } else {
            kept ~= args[i];
            continue;
        }
        string v = normalizeOs(val);
        if (v is null) {
            stderr.writefln("Error: invalid --os '%s' (expected linux or freebsd)", val);
            return false;
        }
        g_targetOs = v;
    }
    args = kept;
    return true;
}

// Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash).
// Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
string PORTAL_BASE() {
    static string cached;
    if (cached is null) {
        string base = environment.get("UNSANDBOX_PORTAL_URL", "");
        if (base.empty) base = "https://unsandbox.com";
        while (base.length > 0 && base[$-1] == '/') base = base[0 .. $-1];
        cached = base;
    }
    return cached;
}
immutable string BLUE = "\033[34m";
immutable string RED = "\033[31m";
immutable string GREEN = "\033[32m";
immutable string YELLOW = "\033[33m";
immutable string RESET = "\033[0m";
immutable size_t MAX_ENV_CONTENT_SIZE = 65536;
immutable int LANGUAGES_CACHE_TTL = 3600; // 1 hour in seconds

string detectLanguage(string filename) {
    string[string] langMap = [
        ".py": "python", ".js": "javascript", ".mjs": "javascript", ".cjs": "javascript",
        ".ts": "typescript", ".rb": "ruby", ".php": "php", ".pl": "perl", ".pm": "perl",
        ".raku": "raku", ".rakumod": "raku", ".p6": "raku", ".pl6": "raku",
        ".sh": "bash", ".bash": "bash", ".r": "r", ".R": "r", ".lua": "lua",
        ".go": "go", ".rs": "rust", ".c": "c",
        ".cpp": "cpp", ".cc": "cpp", ".cxx": "cpp", ".java": "java",
        ".kt": "kotlin", ".kts": "kotlin", ".m": "objc", ".cs": "csharp",
        ".fs": "fsharp", ".fsx": "fsharp", ".hs": "haskell", ".ml": "ocaml",
        ".clj": "clojure", ".scm": "scheme", ".ss": "scheme", ".erl": "erlang",
        ".ex": "elixir", ".exs": "elixir", ".jl": "julia", ".d": "d",
        ".nim": "nim", ".zig": "zig", ".v": "v", ".cr": "crystal",
        ".dart": "dart", ".groovy": "groovy",
        ".f": "fortran", ".f90": "fortran", ".f95": "fortran", ".f03": "fortran", ".f08": "fortran",
        ".lisp": "commonlisp", ".cl": "commonlisp", ".lsp": "lumbda",
        ".cob": "cobol", ".cbl": "cobol", ".tcl": "tcl", ".awk": "awk",
        ".pro": "prolog", ".p": "prolog",
        ".4th": "forth", ".forth": "forth", ".fth": "forth", ".ps1": "powershell"
    ];

    // Compound extensions first: our single-extension lookup would see
    // only ".ts" / ".cs" and pick our wrong runtime.
    if (filename.endsWith(".deno.ts")) return "deno";
    if (filename.endsWith(".dotnet.cs")) return "dotnet";

    string ext = extension(filename);
    return langMap.get(ext, "");
}

string escapeJson(string s) {
    string result;
    foreach (c; s) {
        switch (c) {
            case '"': result ~= "\\\""; break;
            case '\\': result ~= "\\\\"; break;
            case '\n': result ~= "\\n"; break;
            case '\r': result ~= "\\r"; break;
            case '\t': result ~= "\\t"; break;
            case '\b': result ~= "\\b"; break;
            case '\f': result ~= "\\f"; break;
            default:
                // Remaining C0 control chars (and DEL) are invalid raw in JSON strings
                if (c < 0x20 || c == 0x7f) result ~= format("\\u%04x", cast(uint) c);
                else result ~= c;
                break;
        }
    }
    return result;
}

string readAndBase64(string filepath) {
    import std.base64 : Base64;
    try {
        auto content = readText(filepath);
        return Base64.encode(cast(ubyte[])content);
    } catch (Exception e) {
        stderr.writefln("%sError: Cannot read file: %s%s", RED, filepath, RESET);
        return "";
    }
}

string buildInputFilesJson(string[] files, string[] filesPath = null) {
    if (files.length == 0 && filesPath.length == 0) return "";
    string[] fileJsons;
    foreach (f; files) {
        string b64 = readAndBase64(f);
        if (b64.empty) continue;
        string basename = baseName(f);
        fileJsons ~= format(`{"filename":"%s","content":"%s"}`, escapeJson(basename), b64);
    }
    foreach (f; filesPath) {
        string b64 = readAndBase64(f);
        if (b64.empty) continue;
        fileJsons ~= format(`{"filename":"%s","content":"%s"}`, escapeJson(f), b64);
    }
    if (fileJsons.length == 0) return "";
    import std.array : join;
    return format(`,"input_files":[%s]`, fileJsons.join(","));
}

// HMAC-SHA256 computed in-process, returned as lowercase hex.
// Never shell out for this: a subprocess would expose secretKey in argv (ps)
// and interpolate message into a shell.
string computeHmac(string secretKey, string message) {
    import std.digest.hmac : hmac;
    import std.digest.sha : SHA256;
    import std.digest : toHexString, LetterCase;

    auto mac = hmac!SHA256(cast(const(ubyte)[]) secretKey);
    mac.put(cast(const(ubyte)[]) message);
    auto digest = mac.finish();
    return toHexString!(LetterCase.lower)(digest).idup;
}

string getTimestamp() {
    import std.datetime.systime : Clock;
    return format("%d", Clock.currTime.toUnixTime());
}

string getLanguagesCachePath() {
    string dir = unsandboxDir();
    if (dir.empty) return "";
    return buildPath(dir, "languages.json");
}

string loadLanguagesCache() {
    import std.datetime.systime : Clock;
    string cachePath = getLanguagesCachePath();
    if (cachePath.empty) return "";

    try {
        string content;
        if (!readNoFollow(cachePath, content)) return "";
        // Parse timestamp from JSON
        import std.algorithm : findSplitAfter;
        auto tsSearch = content.findSplitAfter(`"timestamp":`);
        if (tsSearch[0].length == 0) return "";

        // Find the end of the number
        string remaining = tsSearch[1];
        size_t numEnd = 0;
        while (numEnd < remaining.length && (remaining[numEnd] >= '0' && remaining[numEnd] <= '9')) {
            numEnd++;
        }
        if (numEnd == 0) return "";

        long cachedTime = to!long(remaining[0..numEnd]);
        long currentTime = Clock.currTime.toUnixTime();

        // Check if cache is still valid (within TTL)
        if (currentTime - cachedTime < LANGUAGES_CACHE_TTL) {
            return content;
        }
    } catch (Exception e) {
        // Cache read failed, return empty to fetch fresh
    }
    return "";
}

void saveLanguagesCache(string response) {
    import std.datetime.systime : Clock;
    string cachePath = getLanguagesCachePath();
    if (cachePath.empty) return;

    try {
        // Ensure directory exists
        if (!ensurePrivateDir(dirName(cachePath))) return;

        // Extract languages array from response
        import std.algorithm : findSplitAfter;

        // Find the languages array
        auto langSearch = response.findSplitAfter(`"languages":`);
        if (langSearch[0].length == 0) return;

        // Find the array brackets
        auto bracketStart = langSearch[1].findSplitAfter("[");
        if (bracketStart[0].length == 0) return;

        // Find matching closing bracket
        string rest = "[" ~ bracketStart[1];
        int depth = 1;
        size_t endPos = 1;
        while (endPos < rest.length && depth > 0) {
            if (rest[endPos] == '[') depth++;
            else if (rest[endPos] == ']') depth--;
            endPos++;
        }
        string languagesArray = rest[0..endPos];

        // Build cache JSON with timestamp
        long timestamp = Clock.currTime.toUnixTime();
        string cacheJson = format(`{"languages":%s,"timestamp":%d}`, languagesArray, timestamp);
        writePrivateFile(cachePath, cacheJson);
    } catch (Exception e) {
        // Cache write failed, ignore
    }
}

// Request bodies never get pasted into a shell string (a ' in the body broke
// the quoting). Each body goes into a 0600 file inside a private 0700 mktemp
// dir; curl reads it with --data-binary @file (exact bytes, so the HMAC over
// the body still matches). runShell deletes every pending body after the call.
string[] pendingBodyDirs;

string shellQuote(string s) {
    return "'" ~ s.replace("'", `'\''`) ~ "'";
}

// Fresh 0700 mkdtemp dir (exits if none can be made). Our caller owns cleanup.
string makePrivateDir() {
    import core.sys.posix.stdlib : mkdtemp;
    import core.sys.posix.sys.stat : umask, chmod;
    import std.file : tempDir;
    import std.string : toStringz, fromStringz;
    char[] tmpl = (buildPath(tempDir(), "un-d.XXXXXX") ~ "\0").dup;
    auto old = umask(octal!"077");
    scope(exit) umask(old);
    if (mkdtemp(tmpl.ptr) is null) {
        stderr.writefln("%sError: cannot create a private temp directory%s", RED, RESET);
        exit(1);
    }
    string dir = fromStringz(tmpl.ptr).idup;
    chmod(dir.toStringz, octal!"700");
    return dir;
}

string bodyFile(string body) {
    import core.sys.posix.sys.stat : chmod;
    import std.string : toStringz;
    string dir = makePrivateDir();
    pendingBodyDirs ~= dir;
    string f = buildPath(dir, "body");
    std.file.write(f, body);
    chmod(f.toStringz, octal!"600");
    return shellQuote(f);
}

// Auth (Authorization / X-Timestamp / X-Signature) and sudo OTP / challenge
// headers never go on curl's argv (visible in ps): they land in a 0600 curl
// config file inside a private 0700 dir, read via -K and deleted with the
// request bodies after the call (and at process exit). Control chars (CR, LF,
// NUL, DEL, ...) are stripped and \ / " escaped so a value cannot inject extra
// config directives.
string curlConfigQuote(string v) {
    string r;
    foreach (char c; v) {
        if (c < 0x20 || c == 0x7f) continue;
        if (c == '\\' || c == '"') r ~= '\\';
        r ~= c;
    }
    return "\"" ~ r ~ "\"";
}

// Remove any private temp dirs still pending when the process exits, even
// via core.stdc.stdlib.exit (which skips D scope(exit) handlers).
extern(C) void unCleanupAtExit() nothrow {
    try { if (pendingBodyDirs.length) cleanupBodies(); } catch (Throwable) {}
}

alias UnAtExitFn = extern(C) void function() nothrow @nogc;

shared static this() {
    import core.stdc.stdlib : atexit;
    atexit(cast(UnAtExitFn) &unCleanupAtExit);
}

// Write header lines into a fresh 0600 curl config file inside a private
// 0700 dir (registered for cleanup). Returns its path.
string writeHeaderConfig(string name, string[] headers) {
    string dir = makePrivateDir();
    pendingBodyDirs ~= dir;
    string f = buildPath(dir, name);
    string cfg;
    foreach (h; headers) cfg ~= "header = " ~ curlConfigQuote(h) ~ "\n";
    if (!writePrivateFile(f, cfg)) {
        stderr.writefln("%sError: cannot write private curl config%s", RED, RESET);
        exit(1);
    }
    return f;
}

string[] sudoHeaderLines(string otp, string challengeId) {
    string[] h = ["X-Sudo-OTP: " ~ otp];
    if (!challengeId.empty) h ~= "X-Sudo-Challenge: " ~ challengeId;
    return h;
}

void cleanupBodies() {
    foreach (d; pendingBodyDirs) {
        try { std.file.rmdirRecurse(d); } catch (Exception e) {}
    }
    pendingBodyDirs = [];
}

auto runShell(string cmd) {
    scope(exit) cleanupBodies();
    return executeShell(cmd);
}

string[] authHeaderLines(string method, string path, string body, string publicKey, string secretKey) {
    string[] h = ["Authorization: Bearer " ~ publicKey];
    if (secretKey.empty) return h;  // Legacy mode: public_key as bearer token
    // HMAC mode. Server verifies HMAC against our path without its query string.
    string timestamp = getTimestamp();
    string message = format("%s:%s:%s:%s", timestamp, method, path.findSplitBefore("?")[0], body);
    h ~= "X-Timestamp: " ~ timestamp;
    h ~= "X-Signature: " ~ computeHmac(secretKey, message);
    return h;
}

// Returns "-K '<cfg>'" for a curl shell command line. Extra header lines (sudo
// OTP / challenge) are merged into our same private config file.
string buildAuthHeaders(string method, string path, string body, string publicKey, string secretKey, string[] extraHeaders = null) {
    string[] h = authHeaderLines(method, path, body, publicKey, secretKey) ~ extraHeaders;
    return "-K " ~ shellQuote(writeHeaderConfig("auth.cfg", h));
}

// Resource IDs are interpolated into URL paths: reject anything that could
// change our path (empty, ".", "..", separators, query/fragment, whitespace,
// control chars). Exits non-zero with a clear error, like our other checks.
bool validPathId(string id) {
    if (id.empty || id == "." || id == "..") return false;
    foreach (char c; id) {
        if (c < 0x20 || c == 0x7f || c == ' ' || c == '/' || c == '\\' ||
            c == '?' || c == '#' || c == '%') return false;
    }
    return true;
}

string pathId(string id) {
    if (!validPathId(id)) {
        stderr.writefln("%sError: invalid resource ID: %s%s", RED, curlConfigQuote(id), RESET);
        exit(1);
    }
    return id;
}

// Parse a comma-separated port list ("80,443") into a JSON int array
// ("[80,443]"). Every token must be all digits within 1..65535; anything
// else is rejected so raw input never lands inside our JSON body.
string portsJson(string ports) {
    string[] outPorts;
    foreach (tok; ports.split(",")) {
        string t = tok.strip();
        bool ok = t.length > 0 && t.length <= 5;
        foreach (char c; t) {
            if (c < '0' || c > '9') { ok = false; break; }
        }
        if (ok) {
            int v = to!int(t);
            if (v < 1 || v > 65535) ok = false;
            else outPorts ~= to!string(v);
        }
        if (!ok) {
            stderr.writefln("%sError: invalid port (must be 1-65535): %s%s", RED, curlConfigQuote(t), RESET);
            exit(1);
        }
    }
    return "[" ~ outPorts.join(",") ~ "]";
}

// $HOME/.unsandbox, or "" when HOME is unset or empty (never "." or "/").
string unsandboxDir() {
    string home = environment.get("HOME", "");
    if (home.empty) return "";
    return buildPath(home, ".unsandbox");
}

// Read a regular file without following symlinks (O_NOFOLLOW). Returns false
// (content empty) when missing, a symlink, not a regular file, or unreadable.
bool readNoFollow(string path, out string content) {
    import core.sys.posix.fcntl : open, O_RDONLY, O_NOFOLLOW;
    import core.sys.posix.unistd : read, close;
    import core.sys.posix.sys.stat : fstat, stat_t, S_IFMT, S_IFREG;
    import std.string : toStringz;
    if (path.empty) return false;
    int fd = open(path.toStringz, O_RDONLY | O_NOFOLLOW);
    if (fd < 0) return false;
    scope(exit) close(fd);
    stat_t st;
    if (fstat(fd, &st) != 0 || (st.st_mode & S_IFMT) != S_IFREG) return false;
    ubyte[] buf;
    ubyte[4096] chunk;
    while (true) {
        auto n = read(fd, chunk.ptr, chunk.length);
        if (n < 0) return false;
        if (n == 0) break;
        buf ~= chunk[0 .. cast(size_t) n];
    }
    content = cast(string) buf.idup;
    return true;
}

// True if path exists as a symlink (lstat; does not follow).
bool isSymlinkPath(string path) {
    import core.sys.posix.sys.stat : lstat, stat_t, S_IFMT, S_IFLNK;
    import std.string : toStringz;
    stat_t st;
    return lstat(path.toStringz, &st) == 0 && (st.st_mode & S_IFMT) == S_IFLNK;
}

// Create dir (0700) if missing; refuse a symlink there. False on failure.
bool ensurePrivateDir(string dir) {
    import core.sys.posix.sys.stat : mkdir;
    import std.string : toStringz;
    if (dir.empty || isSymlinkPath(dir)) return false;
    if (exists(dir)) return isDir(dir);
    try { mkdirRecurse(dirName(dir)); } catch (Exception) { return false; }
    return mkdir(dir.toStringz, octal!"700") == 0 || (exists(dir) && !isSymlinkPath(dir) && isDir(dir));
}

// buy_credit_url, else fund.card_url, else topup_url ("" if none).
string buyCreditUrlOf(JSONValue root) {
    string buyUrl = jStr(root, "buy_credit_url");
    if (buyUrl.empty && root.type == JSONType.object) {
        auto fund = "fund" in root.object;
        if (fund !is null) buyUrl = jStr(*fund, "card_url");
    }
    if (buyUrl.empty) buyUrl = jStr(root, "topup_url");
    return buyUrl;
}

// HTTP 403 whose body says credit is required (credit_required, out_of_credit,
// payment_required, insufficient_credit, or a buy-credit URL is present).
bool isCredit403(int status, string body_) {
    if (status != 403) return false;
    JSONValue root;
    try { root = parseJSON(body_); } catch (Exception) {}
    string error = jStr(root, "error");
    if (error == "credit_required" || error == "out_of_credit" ||
        error == "payment_required" || error == "insufficient_credit") return true;
    return !buyCreditUrlOf(root).empty;
}

// 402, 429, or a credit-required 403.
bool isPaymentRateStatus(int status, string body_) {
    return status == 402 || status == 429 || isCredit403(status, body_);
}

// Print a structured 402 / 429 / credit-403 error to stderr (mirrors C print_http_error).
// retryAfterHeader is the Retry-After response header in seconds (0 if unknown).
void printPaymentRateError(int status, string body_, long retryAfterHeader = 0) {
    if (!isPaymentRateStatus(status, body_)) return;
    JSONValue root;
    try { root = parseJSON(body_); } catch (Exception) {}

    long jNumber(JSONValue v, string key) {
        if (v.type != JSONType.object) return 0;
        auto p = key in v.object;
        if (p is null) return 0;
        if (p.type == JSONType.integer) return p.integer;
        if (p.type == JSONType.uinteger) return cast(long) p.uinteger;
        if (p.type == JSONType.float_) return cast(long) p.floating;
        return 0;
    }

    string error = jStr(root, "error");
    string message = jStr(root, "message");
    string buyUrl = buyCreditUrlOf(root);

    if (status == 403) {
        if (error == "out_of_credit") stderr.writeln("Error: Out of credit (HTTP 403)");
        else stderr.writeln("Error: Credit required (HTTP 403)");
        if (!message.empty) stderr.writefln("  %s", message);
        else if (!error.empty) stderr.writefln("  %s", error);
    } else if (status == 402) {
        if (error == "out_of_credit") stderr.writeln("Error: Out of credit (HTTP 402)");
        else if (error == "deep_freeze") stderr.writeln("Error: Account in deep freeze (HTTP 402)");
        else stderr.writeln("Error: Payment required (HTTP 402)");
        if (!message.empty) stderr.writefln("  %s", message);
        else if (!error.empty) stderr.writefln("  %s", error);
    } else {
        if (!message.empty) stderr.writefln("Error: Rate limit exceeded (HTTP 429): %s", message);
        else if (!error.empty) stderr.writefln("Error: Rate limit exceeded (HTTP 429): %s", error);
        else stderr.writeln("Error: Too many requests (HTTP 429). Please wait and try again.");
        long retryAfter = retryAfterHeader;
        if (retryAfter <= 0) retryAfter = jNumber(root, "retry_after_s");
        if (retryAfter <= 0) retryAfter = jNumber(root, "retry_after");
        if (retryAfter > 0) stderr.writefln("  Retry after %d seconds.", retryAfter);
    }
    if (!buyUrl.empty) stderr.writefln("  Buy credit: %s", buyUrl);
}

// Marker appended (via curl -w) by curlCapture so it can see the HTTP status.
immutable string UN_STATUS_MARK = "\n__UN_STATUS__";

// Execute curl and get HTTP status code along with response body.
// retryAfter is our parsed Retry-After header in seconds (0 if absent).
struct CurlResult {
    string body;
    int status;
    long retryAfter;
}

// Retry-After as delta-seconds from a curl -D header dump (0 if absent or an
// HTTP-date). Our last occurrence wins.
long parseRetryAfter(string headers) {
    long retry = 0;
    foreach (line; headers.splitLines()) {
        auto colon = line.indexOf(':');
        if (colon <= 0) continue;
        if (line[0 .. colon].strip().toLower() != "retry-after") continue;
        try { retry = to!long(line[colon + 1 .. $].strip()); } catch (Exception) { retry = 0; }
    }
    return retry > 0 ? retry : 0;
}

void cleanupDir(string dir) {
    try { std.file.rmdirRecurse(dir); } catch (Exception) {}
}

// Run one plain curl invocation with --max-time, a status trailer (-w) and a
// header dump (-D) into a private 0700 mkdtemp dir removed on exit. HTTP 402 /
// 429 / credit-403 are reported (honoring Retry-After) and exit non-zero,
// unless reportAndExit is false (our caller handles them).
CurlResult curlCapture(string cmd, bool reportAndExit = true) {
    string dir = makePrivateDir();
    scope(exit) cleanupDir(dir);
    string hdrFile = buildPath(dir, "headers");
    auto result = runShell(cmd ~ " --connect-timeout 30 --max-time 120 -D " ~ shellQuote(hdrFile) ~
                           " -w '\\n__UN_STATUS__%{http_code}'");
    string output = result.output;
    int status = 0;
    auto idx = output.lastIndexOf(UN_STATUS_MARK);
    if (idx >= 0) {
        size_t m = cast(size_t) idx;
        try { status = to!int(output[m + UN_STATUS_MARK.length .. $].strip()); } catch (Exception) {}
        output = output[0 .. m];
    }
    long retryAfter = 0;
    try {
        if (exists(hdrFile)) retryAfter = parseRetryAfter(readText(hdrFile));
    } catch (Exception) {}
    if (reportAndExit && isPaymentRateStatus(status, output)) {
        printPaymentRateError(status, output, retryAfter);
        exit(1);
    }
    return CurlResult(output, status, retryAfter);
}

string execCurl(string cmd) {
    // Capture status + headers for API curl calls that don't already set -w.
    bool trackStatus = cmd.startsWith("curl ") && !cmd.canFind(" -w ");
    string output;
    int status = 200;
    if (trackStatus) {
        auto r = curlCapture(cmd);
        output = r.body;
        status = r.status;
    } else {
        output = runShell(cmd).output;
    }

    // Check for timestamp authentication errors
    import std.algorithm : canFind;
    if (output.canFind("timestamp") &&
        (output.canFind("401") || output.canFind("expired") || output.canFind("invalid"))) {
        stderr.writefln("%sError: Request timestamp expired (must be within 5 minutes of server time)%s", RED, RESET);
        stderr.writefln("%sYour computer's clock may have drifted.%s", YELLOW, RESET);
        stderr.writeln("Check your system time and sync with NTP if needed:");
        stderr.writeln("  Linux:   sudo ntpdate -s time.nist.gov");
        stderr.writeln("  macOS:   sudo sntp -sS time.apple.com");
        stderr.writeln("  Windows: w32tm /resync");
        exit(1);
    }

    // Fail loudly on any non-2xx (status 0 = no HTTP response at all).
    if (status < 200 || status >= 300) {
        if (status == 0) {
            stderr.writefln("%sError: request failed (no HTTP response from server)%s", RED, RESET);
        } else {
            stderr.writefln("%sError: HTTP %d%s", RED, status, RESET);
        }
        if (!output.strip().empty) stderr.writeln(output.strip());
        exit(1);
    }

    return output;
}

CurlResult execCurlWithStatus(string cmd) {
    return curlCapture(cmd);
}

// Handle 428 sudo OTP challenge - prompts user for OTP and retries request
bool handleSudoChallenge(string method, string path, string bodyContent, string publicKey, string secretKey, string response,
                         string* outResponse = null) {
    // Extract challenge_id from response
    string challengeId = extractJsonField(response, "challenge_id");

    // Never block on (or consume) piped stdin for an OTP: fail cleanly.
    import core.sys.posix.unistd : isatty;
    if (!isatty(0)) {
        stderr.writefln("%sError: Confirmation required but stdin is not a terminal; re-run interactively to enter the OTP%s", RED, RESET);
        return false;
    }

    stderr.writefln("%sConfirmation required. Check your email for a one-time code.%s", YELLOW, RESET);
    stderr.write("Enter OTP: ");
    stderr.flush();

    import std.stdio : stdin;
    string otp;
    try {
        otp = stdin.readln();
        if (otp is null) {
            stderr.writefln("%sError: Failed to read OTP%s", RED, RESET);
            return false;
        }
        otp = otp.strip();
    } catch (Exception e) {
        stderr.writefln("%sError: Failed to read OTP%s", RED, RESET);
        return false;
    }

    if (otp.empty) {
        stderr.writefln("%sError: Operation cancelled%s", RED, RESET);
        return false;
    }

    // Retry the request with sudo headers
    string authHeaders = buildAuthHeaders(method, path, bodyContent, publicKey, secretKey,
                                          sudoHeaderLines(otp, challengeId));

    string cmd;
    if (method == "DELETE") {
        cmd = format(`curl -s -X DELETE %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    } else if (method == "POST") {
        cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(bodyContent));
    } else {
        cmd = format(`curl -s -X %s %s %s`, method, shellQuote(API_BASE ~ path), authHeaders);
    }

    auto retryResult = execCurlWithStatus(cmd);
    if (outResponse !is null) *outResponse = retryResult.body;

    if (retryResult.status >= 200 && retryResult.status < 300) {
        writefln("%sOperation completed successfully%s", GREEN, RESET);
        return true;
    }

    // Extract error message if available
    string errorMsg = extractJsonField(retryResult.body, "error");
    if (!errorMsg.empty) {
        stderr.writefln("%sError: %s%s", RED, errorMsg, RESET);
    } else {
        stderr.writefln("%sError: HTTP %d%s", RED, retryResult.status, RESET);
        if (!retryResult.body.empty) stderr.writeln(retryResult.body);
    }
    return false;
}

// Execute a destructive operation that may require sudo OTP confirmation
bool execDestructiveCurl(string method, string path, string bodyContent, string publicKey, string secretKey, string successMsg,
                         string* outResponse = null) {
    string authHeaders = buildAuthHeaders(method, path, bodyContent, publicKey, secretKey);

    string cmd;
    if (method == "DELETE") {
        cmd = format(`curl -s -X DELETE %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    } else if (method == "POST" && !bodyContent.empty) {
        cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(bodyContent));
    } else if (method == "POST") {
        cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    } else {
        cmd = format(`curl -s -X %s %s %s`, method, shellQuote(API_BASE ~ path), authHeaders);
    }

    auto result = execCurlWithStatus(cmd);
    if (outResponse !is null) *outResponse = result.body;

    // Handle 428 sudo challenge
    if (result.status == 428) {
        return handleSudoChallenge(method, path, bodyContent, publicKey, secretKey, result.body, outResponse);
    }

    if (result.status == 0) {
        stderr.writefln("%sError: request failed (no HTTP response from server)%s", RED, RESET);
        return false;
    }

    if (result.status >= 200 && result.status < 300) {
        if (!successMsg.empty) {
            writefln("%s%s%s", GREEN, successMsg, RESET);
        }
        return true;
    }

    if (result.status == 404) {
        stderr.writefln("%sError: Not found%s", RED, RESET);
    } else {
        stderr.writefln("%sError: HTTP %d%s", RED, result.status, RESET);
        if (!result.body.empty) stderr.writeln(result.body);
    }
    return false;
}

// Library form of execDestructiveCurl: handles 428 sudo OTP, returns our
// final response body on 2xx, and exits non-zero (error already on stderr)
// on any other status.
string libDestructiveCurl(string method, string path, string publicKey, string secretKey) {
    string response;
    if (!execDestructiveCurl(method, path, "", publicKey, secretKey, "", &response)) exit(1);
    return response;
}

bool execCurlPut(string endpoint, string body, string publicKey, string secretKey) {
    string authHeaders = buildAuthHeaders("PUT", endpoint, body, publicKey, secretKey);
    string cmd = format(`curl -s -X PUT %s -H 'Content-Type: text/plain' %s --data-binary @%s`, shellQuote(API_BASE ~ endpoint), authHeaders, bodyFile(body));
    auto result = curlCapture(cmd);
    if (result.status >= 200 && result.status < 300) return true;
    stderr.writefln("%sError: HTTP %d%s", RED, result.status, RESET);
    if (!result.body.strip().empty) stderr.writeln(result.body.strip());
    return false;
}

string readEnvFile(string path) {
    if (!exists(path)) {
        stderr.writefln("%sError: Env file not found: %s%s", RED, path, RESET);
        exit(1);
    }
    return readText(path);
}

string buildEnvContent(string[] envs, string envFile) {
    string[] lines = envs.dup;
    if (!envFile.empty) {
        string content = readEnvFile(envFile);
        foreach (line; content.split("\n")) {
            string trimmed = line.strip();
            if (!trimmed.empty && !trimmed.startsWith("#")) {
                lines ~= trimmed;
            }
        }
    }
    import std.array : join;
    return lines.join("\n");
}

string extractJsonField(string response, string field) {
    import std.algorithm : findSplitAfter;
    auto search = response.findSplitAfter(format(`"%s":"`, field));
    if (search[0].length > 0 && search[1].length > 0) {
        auto endSearch = search[1].findSplitAfter(`"`);
        if (endSearch[0].length > 1) {
            return endSearch[0][0..$-1];
        }
    }
    return "";
}

// ============================================================================
// Library Functions for D SDK (matching C reference un.h)
// ============================================================================

immutable string SDK_VERSION = "4.4.0";

// Execute code synchronously
// os: "" (API default), "linux" or "freebsd"
string execute(string language, string code, string publicKey, string secretKey, string os = "") {
    string body_ = format(`{"language":"%s","code":"%s"%s}`, escapeJson(language), escapeJson(code), osJsonField(os));
    string authHeaders = buildAuthHeaders("POST", "/execute", body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/execute"), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

// Execute code asynchronously (returns job_id)
string executeAsync(string language, string code, string publicKey, string secretKey, string os = "") {
    string body_ = format(`{"language":"%s","code":"%s"%s}`, escapeJson(language), escapeJson(code), osJsonField(os));
    string authHeaders = buildAuthHeaders("POST", "/execute/async", body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/execute/async"), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

// Get job status
string getJob(string jobId, string publicKey, string secretKey) {
    string path = format("/jobs/%s", pathId(jobId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

// Wait for job completion
string waitForJob(string jobId, string publicKey, string secretKey) {
    import core.thread : Thread;
    import core.time : msecs;
    int[7] pollDelays = [300, 450, 700, 900, 650, 1600, 2000];
    import core.time : seconds, MonoTime;
    int delayIdx = 0;
    auto deadline = MonoTime.currTime + 600.seconds;

    while (true) {
        if (MonoTime.currTime >= deadline) {
            stderr.writefln("%sError: timed out waiting for job %s after 600 seconds%s", RED, jobId, RESET);
            return format(`{"error":"timed out waiting for job %s after 600 seconds","job_id":"%s","status":"timeout"}`,
                          escapeJson(jobId), escapeJson(jobId));
        }
        string result = getJob(jobId, publicKey, secretKey);
        string st;
        try { st = jStr(parseJSON(result), "status"); } catch (Exception) {}
        if (st == "completed" || st == "failed" || st == "timeout" || st == "cancelled") {
            return result;
        }
        Thread.sleep(msecs(pollDelays[delayIdx % 7]));
        if (delayIdx < 6) delayIdx++;
    }
}

// Cancel a job
string cancelJob(string jobId, string publicKey, string secretKey) {
    // DELETE /jobs/:id cancels (there is no POST /jobs/:id/cancel route)
    string path = format("/jobs/%s", pathId(jobId));
    string authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X DELETE %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

// List all jobs
string listJobs(string publicKey, string secretKey) {
    string authHeaders = buildAuthHeaders("GET", "/jobs", "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/jobs"), authHeaders);
    return execCurl(cmd);
}

// Get supported languages
string getLanguages(string publicKey, string secretKey) {
    string authHeaders = buildAuthHeaders("GET", "/languages", "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/languages"), authHeaders);
    return execCurl(cmd);
}

// Session functions
string sessionList(string publicKey, string secretKey) {
    string authHeaders = buildAuthHeaders("GET", "/sessions", "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/sessions"), authHeaders);
    return execCurl(cmd);
}

string sessionGet(string sessionId, string publicKey, string secretKey) {
    string path = format("/sessions/%s", pathId(sessionId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string sessionCreate(string shell, string network, string publicKey, string secretKey, string os = "") {
    string body_ = format(`{"shell":"%s"`, escapeJson(shell.empty ? "bash" : shell));
    if (!network.empty) body_ ~= format(`,"network_mode":"%s"`, escapeJson(network));
    body_ ~= osJsonField(os);
    body_ ~= "}";
    string authHeaders = buildAuthHeaders("POST", "/sessions", body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/sessions"), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string sessionDestroy(string sessionId, string publicKey, string secretKey) {
    string path = format("/sessions/%s", pathId(sessionId));
    return libDestructiveCurl("DELETE", path, publicKey, secretKey);
}

string sessionFreeze(string sessionId, string publicKey, string secretKey) {
    string path = format("/sessions/%s/freeze", pathId(sessionId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string sessionUnfreeze(string sessionId, string publicKey, string secretKey) {
    string path = format("/sessions/%s/unfreeze", pathId(sessionId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string sessionBoost(string sessionId, int vcpu, string publicKey, string secretKey) {
    string path = format("/sessions/%s/boost", pathId(sessionId));
    string body_ = vcpu > 0 ? format(`{"vcpu":%d}`, vcpu) : "{}";
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string sessionUnboost(string sessionId, string publicKey, string secretKey) {
    string path = format("/sessions/%s/unboost", pathId(sessionId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string sessionExecute(string sessionId, string command, string publicKey, string secretKey) {
    string path = format("/sessions/%s/execute", pathId(sessionId));
    string body_ = format(`{"language":"bash","code":"%s"}`, escapeJson(command));
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    string result = execCurl(cmd);
    // HTTP 202 {"job_id": ...} without stdout (or pending/running/queued): poll GET /jobs/:id until terminal.
    JSONValue root;
    try { root = parseJSON(result); } catch (Exception) { return result; }
    if (root.type == JSONType.object) {
        string jid = jStr(root, "job_id");
        string st = jStr(root, "status");
        bool pending = st == "pending" || st == "running" || st == "queued";
        if (!jid.empty && (("stdout" in root.object) is null || pending)) {
            return pollServiceJob(jid, publicKey, secretKey).toString();
        }
    }
    return result;
}

// Service functions
string serviceListFn(string publicKey, string secretKey) {
    string authHeaders = buildAuthHeaders("GET", "/services", "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/services"), authHeaders);
    return execCurl(cmd);
}

string serviceGet(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s", pathId(serviceId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

// Comma-separated custom domains ("a.com, b.com") as a JSON string array.
string domainsJson(string domains) {
    string arr = "[";
    bool first = true;
    foreach (d; domains.split(",")) {
        string t = d.strip;
        if (t.empty) continue;
        if (!first) arr ~= ",";
        arr ~= format(`"%s"`, escapeJson(t));
        first = false;
    }
    return arr ~ "]";
}

string serviceCreate(string name, string ports, string bootstrap, string network, string publicKey, string secretKey, string os = "", string domains = "") {
    string body_ = format(`{"name":"%s"`, escapeJson(name));
    if (!ports.empty) body_ ~= `,"ports":` ~ portsJson(ports);
    if (!bootstrap.empty) body_ ~= format(`,"bootstrap":"%s"`, escapeJson(bootstrap));
    if (!network.empty) body_ ~= format(`,"network_mode":"%s"`, escapeJson(network));
    if (!domains.empty) body_ ~= `,"custom_domains":` ~ domainsJson(domains);
    body_ ~= osJsonField(os);
    body_ ~= "}";
    string authHeaders = buildAuthHeaders("POST", "/services", body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/services"), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string serviceDestroy(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s", pathId(serviceId));
    return libDestructiveCurl("DELETE", path, publicKey, secretKey);
}

string serviceFreeze(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s/freeze", pathId(serviceId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string serviceUnfreeze(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s/unfreeze", pathId(serviceId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string serviceLock(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s/lock", pathId(serviceId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string serviceUnlock(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s/unlock", pathId(serviceId));
    return libDestructiveCurl("POST", path, publicKey, secretKey);
}

string updateServiceDomains(string serviceId, string action, string domains, string publicKey, string secretKey) {
    if (action != "custom_domains" && action != "add" && action != "remove") {
        stderr.writefln("%sError: invalid domain action '%s' (allowed: custom_domains, add, remove)%s", RED, action, RESET);
        exit(1);
    }
    string path = format("/services/%s/domains", pathId(serviceId));
    string domainsArr = domainsJson(domains);
    if ((action == "add" || action == "remove") && domainsArr == "[]") {
        stderr.writefln("%sError: --domains must contain at least one domain%s", RED, RESET);
        exit(1);
    }
    string body_ = format(`{"%s":%s}`, action, domainsArr);
    string authHeaders = buildAuthHeaders("PUT", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X PUT %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string serviceRedeploy(string serviceId, string bootstrap, string publicKey, string secretKey) {
    string path = format("/services/%s/redeploy", pathId(serviceId));
    string body_ = bootstrap.empty ? "{}" : format(`{"bootstrap":"%s"}`, escapeJson(bootstrap));
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string buildServiceForkBody(string name, string ports, int vcpu, string network, int start,
                            bool portsSpecified = false, bool networkSpecified = false) {
    if (vcpu != 0 && (vcpu < 1 || vcpu > 8)) {
        stderr.writefln("%sError: --vcpu must be between 1 and 8%s", RED, RESET);
        exit(1);
    }
    if ((networkSpecified || !network.empty) && network != "zerotrust" && network != "semitrusted") {
        stderr.writefln("%sError: --network must be zerotrust or semitrusted%s", RED, RESET);
        exit(1);
    }
    string portsArr;
    if (portsSpecified || !ports.empty) {
        if (ports.strip().empty) {
            stderr.writefln("%sError: --ports must be comma-separated port numbers 1-65535 (got '%s')%s", RED, ports, RESET);
            exit(1);
        }
        portsArr = portsJson(ports);
    }
    string[] fields;
    if (!name.empty) fields ~= format(`"name":"%s"`, escapeJson(name));
    if (!portsArr.empty) fields ~= format(`"ports":%s`, portsArr);
    if (vcpu > 0) fields ~= format(`"vcpu":%d`, vcpu);
    if (!network.empty) fields ~= format(`"network_mode":"%s"`, escapeJson(network));
    if (start == 0) fields ~= `"start":false`;
    else if (start == 1) fields ~= `"start":true`;
    return "{" ~ fields.join(",") ~ "}";
}

string serviceFork(string serviceId, string name, string ports, int vcpu, string network, int start, string publicKey, string secretKey) {
    string path = format("/services/%s/fork", pathId(serviceId));
    string body_ = buildServiceForkBody(name, ports, vcpu, network, start);
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

int cmdServiceFork(string serviceId, string name, string ports, bool portsSpecified, int vcpu,
                   string network, bool networkSpecified, int start, bool jsonOut,
                   string publicKey, string secretKey) {
    string path = format("/services/%s/fork", pathId(serviceId));
    string body_ = buildServiceForkBody(name, ports, vcpu, network, start, portsSpecified, networkSpecified);
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    auto res = execCurlWithStatus(cmd);
    if (res.status < 200 || res.status >= 300) {
        stderr.writefln("%sError: HTTP %d: %s%s", RED, res.status, res.body, RESET);
        return 1;
    }
    if (jsonOut) {
        writeln(res.body);
        return 0;
    }
    JSONValue root;
    try { root = parseJSON(res.body); } catch (Exception) {}
    JSONValue svc = root;
    if (root.type == JSONType.object) {
        auto sp = "service" in root.object;
        if (sp !is null && sp.type == JSONType.object) svc = *sp;
    }
    writefln("%sService forked%s", GREEN, RESET);
    string sid = jStr(svc, "id");
    if (sid.empty) sid = jStr(svc, "service_id");
    if (!sid.empty) writefln("Service ID: %s", sid);
    string fname = jStr(svc, "name");
    if (!fname.empty) writefln("Name: %s", fname);
    string from = jStr(svc, "forked_from");
    if (from.empty) from = jStr(root, "forked_from");
    writefln("Forked from: %s", from.empty ? serviceId : from);
    string st = jStr(svc, "state");
    if (st.empty) st = jStr(svc, "status");
    if (!st.empty) writefln("State: %s", st);
    string url = jStr(svc, "url");
    if (!url.empty) writefln("URL: %s", url);
    if (svc.type == JSONType.object && "fork_ms" in svc.object &&
        (svc["fork_ms"].type == JSONType.integer || svc["fork_ms"].type == JSONType.uinteger)) {
        writefln("Fork time: %s ms", svc["fork_ms"].toString());
    } else if (root.type == JSONType.object && "fork_ms" in root.object &&
               (root["fork_ms"].type == JSONType.integer || root["fork_ms"].type == JSONType.uinteger)) {
        writefln("Fork time: %s ms", root["fork_ms"].toString());
    }
    return 0;
}

void validateMaxUnattendedD(int maxUnattended) {
    if (maxUnattended >= 0 && (maxUnattended < 1 || maxUnattended > 100)) {
        stderr.writefln("%sError: max_unattended must be between 1 and 100 (got %d)%s", RED, maxUnattended, RESET);
        exit(1);
    }
}

string buildCronSetBody(string schedule, string command, int maxUnattended) {
    if (schedule.empty || command.empty) {
        stderr.writefln("%sError: schedule and command are required%s", RED, RESET);
        exit(1);
    }
    validateMaxUnattendedD(maxUnattended);
    string body_ = format(`{"entries":[{"schedule":"%s","command":"%s"}]`, escapeJson(schedule), escapeJson(command));
    if (maxUnattended >= 1) body_ ~= format(`,"max_unattended":%d`, maxUnattended);
    body_ ~= "}";
    return body_;
}

string buildCronSyncBody(int maxUnattended) {
    validateMaxUnattendedD(maxUnattended);
    string body_ = `{"sync_crontab":true`;
    if (maxUnattended >= 1) body_ ~= format(`,"max_unattended":%d`, maxUnattended);
    body_ ~= "}";
    return body_;
}

string serviceCronGet(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s/cron", pathId(serviceId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string serviceCronSet(string serviceId, string schedule, string command, int maxUnattended, string publicKey, string secretKey) {
    string path = format("/services/%s/cron", pathId(serviceId));
    string body_ = buildCronSetBody(schedule, command, maxUnattended);
    string authHeaders = buildAuthHeaders("PUT", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X PUT %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string serviceCronSync(string serviceId, int maxUnattended, string publicKey, string secretKey) {
    string path = format("/services/%s/cron", pathId(serviceId));
    string body_ = buildCronSyncBody(maxUnattended);
    string authHeaders = buildAuthHeaders("PUT", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X PUT %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string serviceCronClear(string serviceId, string publicKey, string secretKey) {
    string path = format("/services/%s/cron", pathId(serviceId));
    string authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X DELETE %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

void printServiceCronState(string respBody, string serviceId, bool updated) {
    if (updated) writefln("%sCron updated%s", GREEN, RESET);
    JSONValue root;
    try { root = parseJSON(respBody); } catch (Exception) {}
    JSONValue c = root;
    bool hasNested = false;
    if (root.type == JSONType.object) {
        auto cp = "cron" in root.object;
        if (cp !is null && cp.type == JSONType.object) {
            c = *cp;
            hasNested = true;
        }
    }
    if (updated && !hasNested && (c.type != JSONType.object || ("entries" in c.object) is null)) {
        return;
    }
    writefln("Cron for %s", serviceId);
    if (c.type == JSONType.object) {
        auto pp = "paused" in c.object;
        if (pp !is null) {
            if (pp.type == JSONType.true_) {
                string why = jStr(c, "pause_reason");
                if (why.empty) why = jStr(c, "paused_reason");
                if (!why.empty) writefln("  Paused: yes (%s)", why);
                else writeln("  Paused: yes");
            } else if (pp.type == JSONType.false_) {
                writeln("  Paused: no");
            }
        }
        auto rp = "unattended_runs" in c.object;
        auto mp = "max_unattended" in c.object;
        if ((rp !is null && rp.type != JSONType.null_) || (mp !is null && mp.type != JSONType.null_)) {
            string rStr = (rp !is null && rp.type != JSONType.null_) ? rp.toString() : "0";
            string mStr = (mp !is null && mp.type != JSONType.null_) ? mp.toString() : "N/A";
            writefln("  Unattended runs: %s/%s", rStr, mStr);
        }
        string nextRun = jStr(c, "next_run_at");
        if (nextRun.empty) nextRun = jStr(c, "next_run");
        writefln("  Next run: %s", nextRun.empty ? "N/A" : nextRun);
        auto ep = "entries" in c.object;
        if (ep !is null && ep.type == JSONType.array && ep.array.length > 0) {
            writeln("  Entries:");
            foreach (e; ep.array) {
                if (e.type != JSONType.object) continue;
                string sched = jStr(e, "schedule");
                if (sched.empty) sched = "?";
                string cmdS = jStr(e, "command");
                string enext = jStr(e, "next_run_at");
                if (!enext.empty) writefln("    %-16s %s   (next %s)", sched, cmdS, enext);
                else writefln("    %-16s %s", sched, cmdS);
            }
        } else {
            writeln("  Entries: none");
        }
        auto rec = "recent_runs" in c.object;
        if (rec is null || rec.type != JSONType.array) rec = "runs" in c.object;
        if (rec !is null && rec.type == JSONType.array && rec.array.length > 0) {
            writeln("  Recent runs:");
            foreach (e; rec.array) {
                if (e.type != JSONType.object) continue;
                string at = jStr(e, "started_at");
                if (at.empty) at = jStr(e, "ran_at");
                if (at.empty) at = jStr(e, "at");
                if (at.empty) at = "?";
                string line = "    " ~ at;
                string st = jStr(e, "status");
                if (!st.empty) line ~= "  " ~ st;
                auto ex = "exit_code" in e.object;
                if (ex !is null && ex.type != JSONType.null_) line ~= "  exit " ~ ex.toString();
                auto dur = "duration_ms" in e.object;
                if (dur is null || dur.type == JSONType.null_) dur = "ms" in e.object;
                if (dur !is null && dur.type != JSONType.null_) line ~= "  " ~ dur.toString() ~ "ms";
                string cmdS = jStr(e, "command");
                if (!cmdS.empty) line ~= "  " ~ cmdS;
                writeln(line);
            }
        }
    }
}

int cmdServiceCronGet(string serviceId, bool jsonOut, string publicKey, string secretKey) {
    string path = format("/services/%s/cron", pathId(serviceId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    auto res = execCurlWithStatus(cmd);
    if (res.status < 200 || res.status >= 300) {
        stderr.writefln("%sError: HTTP %d: %s%s", RED, res.status, res.body, RESET);
        return 1;
    }
    if (jsonOut) writeln(res.body);
    else printServiceCronState(res.body, serviceId, false);
    return 0;
}

int cmdServiceCronPut(string serviceId, string body_, bool jsonOut, string publicKey, string secretKey) {
    string path = format("/services/%s/cron", pathId(serviceId));
    string authHeaders = buildAuthHeaders("PUT", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X PUT %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    auto res = execCurlWithStatus(cmd);
    if (res.status < 200 || res.status >= 300) {
        stderr.writefln("%sError: HTTP %d: %s%s", RED, res.status, res.body, RESET);
        return 1;
    }
    if (jsonOut) writeln(res.body);
    else printServiceCronState(res.body, serviceId, true);
    return 0;
}

int cmdServiceCronClear(string serviceId, bool jsonOut, string publicKey, string secretKey) {
    string path = format("/services/%s/cron", pathId(serviceId));
    string authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X DELETE %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    auto res = execCurlWithStatus(cmd);
    if (res.status < 200 || res.status >= 300) {
        stderr.writefln("%sError: HTTP %d: %s%s", RED, res.status, res.body, RESET);
        return 1;
    }
    if (jsonOut) writeln(res.body.empty ? "{}" : res.body);
    else writefln("%sCron cleared for %s%s", GREEN, serviceId, RESET);
    return 0;
}

string serviceLogs(string serviceId, bool all, string publicKey, string secretKey) {
    string path = format("/services/%s/logs%s", pathId(serviceId), all ? "?all=true" : "");
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string serviceExecute(string serviceId, string command, int timeoutMs, string publicKey, string secretKey) {
    string path = format("/services/%s/execute", pathId(serviceId));
    string body_ = format(`{"command":"%s"`, escapeJson(command));
    if (timeoutMs > 0) body_ ~= format(`,"timeout":%d`, timeoutMs);
    body_ ~= "}";
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    string result = execCurl(cmd);
    // HTTP 202 {"job_id": ...} without stdout: poll GET /jobs/:id until terminal.
    JSONValue root;
    try { root = parseJSON(result); } catch (Exception) { return result; }
    if (root.type == JSONType.object && !jStr(root, "job_id").empty &&
        ("stdout" in root.object) is null) {
        return pollServiceJob(jStr(root, "job_id"), publicKey, secretKey).toString();
    }
    return result;
}

string serviceResize(string serviceId, int vcpu, string publicKey, string secretKey) {
    // PATCH /services/:id with {"vcpu": N} (there is no /resize route)
    string path = format("/services/%s", pathId(serviceId));
    string body_ = format(`{"vcpu":%d}`, vcpu);
    string authHeaders = buildAuthHeaders("PATCH", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X PATCH %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

// Snapshot functions
string snapshotList(string publicKey, string secretKey) {
    string authHeaders = buildAuthHeaders("GET", "/snapshots", "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/snapshots"), authHeaders);
    return execCurl(cmd);
}

string snapshotGet(string snapshotId, string publicKey, string secretKey) {
    string path = format("/snapshots/%s", pathId(snapshotId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string snapshotSession(string sessionId, string name, bool hot, string publicKey, string secretKey) {
    string path = format("/sessions/%s/snapshot", pathId(sessionId));
    string body_ = "{";
    if (!name.empty) body_ ~= format(`"name":"%s",`, escapeJson(name));
    body_ ~= format(`"hot":%s}`, hot ? "true" : "false");
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string snapshotService(string serviceId, string name, bool hot, string publicKey, string secretKey) {
    string path = format("/services/%s/snapshot", pathId(serviceId));
    string body_ = "{";
    if (!name.empty) body_ ~= format(`"name":"%s",`, escapeJson(name));
    body_ ~= format(`"hot":%s}`, hot ? "true" : "false");
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string snapshotRestore(string snapshotId, string publicKey, string secretKey) {
    string path = format("/snapshots/%s/restore", pathId(snapshotId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string snapshotDelete(string snapshotId, string publicKey, string secretKey) {
    string path = format("/snapshots/%s", pathId(snapshotId));
    return libDestructiveCurl("DELETE", path, publicKey, secretKey);
}

string snapshotLock(string snapshotId, string publicKey, string secretKey) {
    string path = format("/snapshots/%s/lock", pathId(snapshotId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string snapshotUnlock(string snapshotId, string publicKey, string secretKey) {
    string path = format("/snapshots/%s/unlock", pathId(snapshotId));
    return libDestructiveCurl("POST", path, publicKey, secretKey);
}

string snapshotClone(string snapshotId, string cloneType, string name, string ports, string shell, string publicKey, string secretKey) {
    string path = format("/snapshots/%s/clone", pathId(snapshotId));
    string body_ = format(`{"type":"%s"`, escapeJson(cloneType));
    if (!name.empty) body_ ~= format(`,"name":"%s"`, escapeJson(name));
    if (!ports.empty) body_ ~= `,"ports":` ~ portsJson(ports);
    if (!shell.empty) body_ ~= format(`,"shell":"%s"`, escapeJson(shell));
    body_ ~= "}";
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

// Image functions
string imageList(string filter, string publicKey, string secretKey) {
    string path = filter.empty ? "/images" : "/images/" ~ pctEncode(pathId(filter));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string imageGetFn(string imageId, string publicKey, string secretKey) {
    string path = format("/images/%s", pathId(imageId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string imagePublish(string sourceType, string sourceId, string name, string description, string publicKey, string secretKey) {
    string body_ = format(`{"source_type":"%s","source_id":"%s"`, escapeJson(sourceType), escapeJson(sourceId));
    if (!name.empty) body_ ~= format(`,"name":"%s"`, escapeJson(name));
    if (!description.empty) body_ ~= format(`,"description":"%s"`, escapeJson(description));
    body_ ~= "}";
    string authHeaders = buildAuthHeaders("POST", "/images", body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/images"), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string imageDelete(string imageId, string publicKey, string secretKey) {
    string path = format("/images/%s", pathId(imageId));
    return libDestructiveCurl("DELETE", path, publicKey, secretKey);
}

string imageLock(string imageId, string publicKey, string secretKey) {
    string path = format("/images/%s/lock", pathId(imageId));
    string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string imageUnlock(string imageId, string publicKey, string secretKey) {
    string path = format("/images/%s/unlock", pathId(imageId));
    return libDestructiveCurl("POST", path, publicKey, secretKey);
}

string imageSetVisibility(string imageId, string visibility, string publicKey, string secretKey) {
    string path = format("/images/%s/visibility", pathId(imageId));
    string body_ = format(`{"visibility":"%s"}`, escapeJson(visibility));
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string imageGrantAccess(string imageId, string trustedKey, string publicKey, string secretKey) {
    string path = format("/images/%s/grant", pathId(imageId));
    string body_ = format(`{"api_key":"%s"}`, escapeJson(trustedKey));
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string imageRevokeAccess(string imageId, string trustedKey, string publicKey, string secretKey) {
    string path = format("/images/%s/revoke", pathId(imageId));
    string body_ = format(`{"api_key":"%s"}`, escapeJson(trustedKey));
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string imageListTrusted(string imageId, string publicKey, string secretKey) {
    string path = format("/images/%s/trusted", pathId(imageId));
    string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
    return execCurl(cmd);
}

string imageTransfer(string imageId, string toApiKey, string publicKey, string secretKey) {
    string path = format("/images/%s/transfer", pathId(imageId));
    string body_ = format(`{"to_api_key":"%s"}`, escapeJson(toApiKey));
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string imageSpawn(string imageId, string name, string ports, string bootstrap, string network, string publicKey, string secretKey) {
    string path = format("/images/%s/spawn", pathId(imageId));
    string body_ = "{";
    string[] fields;
    if (!name.empty) fields ~= format(`"name":"%s"`, escapeJson(name));
    if (!ports.empty) fields ~= `"ports":` ~ portsJson(ports);
    if (!bootstrap.empty) fields ~= format(`"bootstrap":"%s"`, escapeJson(bootstrap));
    if (!network.empty) fields ~= format(`"network_mode":"%s"`, escapeJson(network));
    import std.array : join;
    body_ ~= fields.join(",") ~ "}";
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

string imageCloneFn(string imageId, string name, string description, string publicKey, string secretKey) {
    string path = format("/images/%s/clone", pathId(imageId));
    string body_ = "{";
    string[] fields;
    if (!name.empty) fields ~= format(`"name":"%s"`, escapeJson(name));
    if (!description.empty) fields ~= format(`"description":"%s"`, escapeJson(description));
    import std.array : join;
    body_ ~= fields.join(",") ~ "}";
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return execCurl(cmd);
}

// PaaS Logs (CLI_SPEC.md "PaaS Logs Command"): GET {PORTAL}/logs/{source}[/stream].
// HMAC covers "ts:GET:/logs/{source}:" (path only). curl runs from an argv array
// (no shell); the secret stays in-process, only its signature leaves.

string pctEncode(string v) {
    import std.ascii : isAlphaNum;
    string r;
    foreach (char c; v) {
        if (isAlphaNum(c) || c == '-' || c == '_' || c == '.' || c == '~') r ~= c;
        else r ~= format("%%%02X", cast(ubyte) c);
    }
    return r;
}

void addQuery(ref string url, string key, string val) {
    import std.algorithm : canFind;
    if (val.empty) return;
    url ~= (url.canFind('?') ? "&" : "?") ~ key ~ "=" ~ pctEncode(val);
}

string logsPath(string source, bool stream) {
    string src = source.empty ? "all" : source;
    return "/logs/" ~ src ~ (stream ? "/stream" : "");
}

// Auth headers go into a private 0600 -K config (never argv). Our caller must
// run cleanupBodies() once curl is done (scope(exit)).
string[] portalAuthArgs(string path, string publicKey, string secretKey) {
    return ["-K", writeHeaderConfig("auth.cfg", authHeaderLines("GET", path, "", publicKey, secretKey))];
}

immutable string STATUS_MARK = "__UNSB_HTTP_STATUS__";

// Raw portal fetch; status 0 = no HTTP response.
CurlResult logsFetchRaw(string source, int lines, string since, string grep, string level, string publicKey, string secretKey) {
    import std.string : lastIndexOf;
    string path = logsPath(source, false);
    string url = PORTAL_BASE ~ path ~ format("?lines=%d", lines);
    addQuery(url, "since", since);
    addQuery(url, "grep", grep);
    addQuery(url, "level", level);
    scope(exit) cleanupBodies();
    string[] argv = ["curl", "-s", "--max-time", "120", "-X", "GET", url] ~ portalAuthArgs(path, publicKey, secretKey)
                  ~ ["-A", "un-cli/2.0", "-w", "\n" ~ STATUS_MARK ~ "%{http_code}"];
    string output;
    try {
        output = std.process.execute(argv).output;
    } catch (Exception) {
        return CurlResult("", 0);
    }
    auto idx = output.lastIndexOf("\n" ~ STATUS_MARK);
    if (idx < 0) return CurlResult(output, 0);
    int status = 0;
    try { status = to!int(output[idx + 1 + STATUS_MARK.length .. $].strip()); } catch (Exception) {}
    return CurlResult(output[0 .. idx], status);
}

// PaaS Logs functions
string logsFetch(string source, int lines, string since, string grep, string publicKey, string secretKey) {
    int n = lines > 0 ? (lines > 10000 ? 10000 : lines) : 100;
    return logsFetchRaw(source, n, since, grep, "", publicKey, secretKey).body;
}

string paasCursorPath() {
    string dir = unsandboxDir();
    return dir.empty ? "" : buildPath(dir, "paas_log_cursor");
}

// A non-empty --cursor-file wins and never consults HOME; an empty value
// falls back to the default ~/.unsandbox/paas_log_cursor.
string resolvePaasCursorPath(string cursorFile) {
    return cursorFile.empty ? paasCursorPath() : cursorFile;
}

string readPaasCursor(string cursorFile = "") {
    import std.datetime.systime : Clock;
    string p = resolvePaasCursorPath(cursorFile);
    if (p.empty) return "";
    try {
        string content;
        if (!readNoFollow(p, content)) return "";
        long ts = to!long(content.strip());
        if (ts <= 0) return "";
        long ago = Clock.currTime.toUnixTime() - ts;
        if (ago < 5) ago = 5;
        return format("%ds", ago);
    } catch (Exception) {
        return "";
    }
}

void writePaasCursor(string cursorFile = "") {
    import std.datetime.systime : Clock;
    string p = resolvePaasCursorPath(cursorFile);
    if (p.empty) return;
    try {
        // Default path only: create/chmod ~/.unsandbox as 0700. A custom
        // --cursor-file never creates or chmods its parent directory.
        if (cursorFile.empty && !ensurePrivateDir(dirName(p))) return;
        writePrivateFile(p, format("%d\n", Clock.currTime.toUnixTime()));
    } catch (Exception) {}
}

string jStr(JSONValue v, string key) {
    if (v.type != JSONType.object) return "";
    auto p = key in v.object;
    if (p is null || p.type != JSONType.string) return "";
    return p.str;
}

void printPaasError(int status, string body_) {
    if (isPaymentRateStatus(status, body_)) { printPaymentRateError(status, body_); return; }
    string msg;
    try { msg = jStr(parseJSON(body_), "error"); } catch (Exception) {}
    if (!msg.empty) stderr.writefln("Error: HTTP %d — %s", status, msg);
    else stderr.writefln("Error: HTTP %d", status);
}

int fetchPaasLogs(string source, int lines, string since, string grep, bool jsonOut, string level, string publicKey, string secretKey, string cursorFile = "") {
    auto r = logsFetchRaw(source, lines, since, grep, level, publicKey, secretKey);
    if (r.status == 0) {
        stderr.writeln("Error: Network error fetching logs");
        return 1;
    }
    if (r.status != 200) {
        printPaasError(r.status, r.body);
        return 1;
    }
    writePaasCursor(cursorFile);
    if (jsonOut) {
        writeln(r.body);
        return 0;
    }
    JSONValue root;
    try { root = parseJSON(r.body); } catch (Exception) {
        stderr.writeln("Error: Invalid response format");
        return 1;
    }
    if (root.type != JSONType.object || ("lines" in root.object) is null || root["lines"].type != JSONType.array) {
        stderr.writeln("Error: Invalid response format");
        return 1;
    }
    bool isAll = ("sources" in root.object) !is null;
    foreach (item; root["lines"].array) {
        if (item.type == JSONType.string) {
            writeln(item.str);
        } else if (item.type == JSONType.object) {
            string src = jStr(item, "source");
            if (isAll && !src.empty) writefln("\033[36m%-12s\033[0m %s", src, jStr(item, "line"));
            else writeln(jStr(item, "line"));
        }
    }
    return 0;
}

// Follow {PORTAL}/logs/{source}/stream; reconnect (2s doubling to 30s) with since=
// covering the gap and a fresh signature. 401/403 is fatal.
int streamPaasLogs(string source, string grep, string level, string publicKey, string secretKey) {
    import std.datetime.systime : Clock;
    import core.thread : Thread;
    import core.time : seconds;
    import std.algorithm : canFind;
    string path = logsPath(source, true);
    string base = PORTAL_BASE ~ path;
    addQuery(base, "grep", grep);
    addQuery(base, "level", level);
    stderr.writefln("Streaming %s logs... (Ctrl+C to stop)", source);
    int delay = 2;
    long lastRecv = 0;
    bool reconnect = false;
    while (true) {
        string url = base;
        if (reconnect && lastRecv > 0) {
            long gap = Clock.currTime.toUnixTime() - lastRecv + 5;
            if (gap < 10) gap = 10;
            url ~= format("%ssince=%ds", url.canFind('?') ? "&" : "?", gap);
        }
        string[] argv = ["curl", "-s", "-N", "--http1.1", "-H", "Accept: text/event-stream"]
                      ~ portalAuthArgs(path, publicKey, secretKey)
                      ~ ["-A", "un-cli/2.0", "-w", "\n" ~ STATUS_MARK ~ "%{http_code}\n", url];
        scope(exit) cleanupBodies();  // per connection: fresh signature each time
        long connectedAt = Clock.currTime.toUnixTime();
        int status = 0;
        ProcessPipes pp;
        try {
            pp = pipeProcess(argv, Redirect.stdout);
        } catch (Exception) {
            stderr.writeln("Error: Stream error: cannot run curl");
            return 1;
        }
        foreach (rawLine; pp.stdout.byLine()) {
            string line = rawLine.idup;
            if (line.startsWith(STATUS_MARK)) {
                try { status = to!int(line[STATUS_MARK.length .. $].strip()); } catch (Exception) {}
                continue;
            }
            if (!line.startsWith("data:")) continue;
            string data = line[5 .. $].stripLeft();
            if (data.empty || data == ":keepalive") continue;
            try {
                auto n = parseJSON(data);
                if (n.type == JSONType.object && ("line" in n.object) !is null) {
                    string src = jStr(n, "source");
                    writefln("\033[36m%-12s\033[0m %s", src.empty ? source : src, jStr(n, "line"));
                } else {
                    writeln(data);
                }
            } catch (Exception) {
                writeln(data);
            }
            stdout.flush();
            lastRecv = Clock.currTime.toUnixTime();
        }
        wait(pp.pid);
        if (status == 401 || status == 403) {
            stderr.writefln("Error: HTTP %d (auth failed)", status);
            return 1;
        }
        if (status != 0 && status != 200 && status < 500) {
            stderr.writefln("Error: HTTP %d", status);
            return 1;
        }
        if (status == 0 && !reconnect && lastRecv == 0) {
            stderr.writeln("Error: Stream error: could not connect");
            return 1;
        }
        if (Clock.currTime.toUnixTime() - connectedAt > 30) delay = 2;
        Thread.sleep(delay.seconds);
        delay = delay * 2 > 30 ? 30 : delay * 2;
        reconnect = true;
    }
}

void paasLogsHelp() {
    stderr.write(`Usage: un paas logs [options]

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
  un paas logs --portal --grep error       # portal logs matching 'error'
  un paas logs --pool cammy --since 1h     # cammy pool logs from last hour
  un paas logs -l warning                  # warnings and above from all sources
  un paas logs --follow                    # follow all logs in real-time
  un paas logs --follow -l warning         # follow warnings+ in real-time

Requires a partner API key with log access enabled.
`);
}

// `un paas logs ...` (args after "logs"); -p/--account resolved by main's first pass.
int cmdPaasLogs(string[] args, string publicKey, string secretKey) {
    string source = "all";
    int lines = 100;
    string since, grep, level, cursorFile;
    bool follow = false, jsonOut = false;
    for (size_t i = 0; i < args.length; i++) {
        string a = args[i];
        bool hasNext = i + 1 < args.length;
        if ((a == "-p" || a == "-k" || a == "--account") && hasNext) { i++; }
        else if (a == "--source" && hasNext) { source = args[++i]; }
        else if (a == "--all") { source = "all"; }
        else if (a == "--api") { source = "api"; }
        else if (a == "--portal") { source = "portal"; }
        else if (a == "--pool" && hasNext) { source = "pool/" ~ pathId(args[++i]); }
        else if ((a == "--lines" || a == "-n") && hasNext) {
            int n = 0;
            try { n = to!int(args[++i]); } catch (Exception) {}
            lines = n < 1 ? 1 : (n > 10000 ? 10000 : n);
        }
        else if (a == "--since" && hasNext) { since = args[++i]; }
        else if (a == "--grep" && hasNext) { grep = args[++i]; }
        else if ((a == "--level" || a == "-l") && hasNext) { level = args[++i]; }
        else if (a == "--follow" || a == "-f") { follow = true; }
        else if (a == "--json") { jsonOut = true; }
        else if (a == "--cursor-file" && hasNext) { cursorFile = args[++i]; }
        else if (a.startsWith("--cursor-file=")) { cursorFile = a["--cursor-file=".length .. $]; }
        else if (a == "-h" || a == "--help") { paasLogsHelp(); return 0; }
    }
    if (publicKey.empty) {
        stderr.writeln("Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key");
        return 1;
    }
    if (follow) return streamPaasLogs(source, grep, level, publicKey, secretKey);
    if (since.empty) {
        since = readPaasCursor(cursorFile);
        if (since.empty) since = "5m";
    }
    return fetchPaasLogs(source, lines, since, grep, jsonOut, level, publicKey, secretKey, cursorFile);
}

// Key validation
string validateKeysFn(string publicKey, string secretKey) {
    string authHeaders = buildAuthHeaders("POST", "/keys/validate", "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ "/keys/validate"), authHeaders);
    // Status-inspecting caller: return our body for any status (401/403 mean
    // invalid keys); 402 / 429 / credit-403 still exit via curlCapture.
    return curlCapture(cmd).body;
}

// Utility functions
string hmacSign(string secretKey, string message) {
    return computeHmac(secretKey, message);
}

bool healthCheck() {
    string cmd = format(`curl -s --max-time 120 -o /dev/null -w '%%{http_code}' %s 2>/dev/null`, shellQuote(API_BASE ~ "/health"));
    auto result = runShell(cmd);
    try {
        return to!int(result.output.strip()) == 200;
    } catch (Exception e) {
        return false;
    }
}

string sdkVersion() {
    return SDK_VERSION;
}

__gshared string lastErrorMsg;

void setLastError(string msg) {
    lastErrorMsg = msg;
}

string lastError() {
    return lastErrorMsg;
}

void cmdServiceEnv(string action, string target, string[] svcEnvs, string svcEnvFile, string publicKey, string secretKey) {
    if (action == "status") {
        if (target.empty) {
            stderr.writefln("%sError: service env status requires service ID%s", RED, RESET);
            exit(1);
        }
        string path = format("/services/%s/env", pathId(target));
        string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/services/" ~ target ~ "/env"), authHeaders);
        string response = execCurl(cmd);

        import std.algorithm : canFind;
        if (response.canFind(`"has_vault":true`)) {
            writefln("%sVault: configured%s", GREEN, RESET);
            string envCount = extractJsonField(response, "env_count");
            if (!envCount.empty) writefln("Variables: %s", envCount);
            string updatedAt = extractJsonField(response, "updated_at");
            if (!updatedAt.empty) writefln("Updated: %s", updatedAt);
        } else {
            writefln("%sVault: not configured%s", YELLOW, RESET);
        }
        return;
    }

    if (action == "set") {
        if (target.empty) {
            stderr.writefln("%sError: service env set requires service ID%s", RED, RESET);
            exit(1);
        }
        if (svcEnvs.length == 0 && svcEnvFile.empty) {
            stderr.writefln("%sError: service env set requires -e or --env-file%s", RED, RESET);
            exit(1);
        }
        string envContent = buildEnvContent(svcEnvs, svcEnvFile);
        if (envContent.length > MAX_ENV_CONTENT_SIZE) {
            stderr.writefln("%sError: Env content exceeds maximum size of 64KB%s", RED, RESET);
            exit(1);
        }
        if (execCurlPut(format("/services/%s/env", pathId(target)), envContent, publicKey, secretKey)) {
            writefln("%sVault updated for service %s%s", GREEN, target, RESET);
        } else {
            stderr.writefln("%sError: Failed to update vault%s", RED, RESET);
            exit(1);
        }
        return;
    }

    if (action == "export") {
        if (target.empty) {
            stderr.writefln("%sError: service env export requires service ID%s", RED, RESET);
            exit(1);
        }
        string path = format("/services/%s/env/export", pathId(target));
        string authHeaders = buildAuthHeaders("POST", path, "{}", publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s -d '{}'`, shellQuote(API_BASE ~ "/services/" ~ target ~ "/env/export"), authHeaders);
        string response = execCurl(cmd);
        // API returns "env"; older servers used "content".
        JSONValue root;
        try { root = parseJSON(response); } catch (Exception) {}
        string content = jStr(root, "env");
        if (content.empty) content = jStr(root, "content");
        if (!content.empty) {
            write(content);
            if (!content.endsWith("\n")) writeln();
        } else {
            stderr.writefln("%sVault is empty%s", YELLOW, RESET);
        }
        return;
    }

    if (action == "delete") {
        if (target.empty) {
            stderr.writefln("%sError: service env delete requires service ID%s", RED, RESET);
            exit(1);
        }
        string path = format("/services/%s/env", pathId(target));
        string authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X DELETE %s %s`, shellQuote(API_BASE ~ "/services/" ~ target ~ "/env"), authHeaders);
        auto result = curlCapture(cmd);
        if (result.status >= 200 && result.status < 300) {
            writefln("%sVault deleted for service %s%s", GREEN, target, RESET);
        } else {
            stderr.writefln("%sError: Failed to delete vault (HTTP %d)%s", RED, result.status, RESET);
            if (!result.body.strip().empty) stderr.writeln(result.body.strip());
            exit(1);
        }
        return;
    }

    stderr.writefln("%sError: Unknown env action: %s%s", RED, action, RESET);
    stderr.writeln("Usage: un.d service env <status|set|export|delete> <service_id>");
    exit(1);
}

// Poll GET /jobs/:id for a service execute that came back as a job (HTTP 202)
// until it reaches a terminal status. Sleeps 1s growing to 5s, retries 429 /
// 5xx / network errors, and gives up loudly after 10 minutes: never fakes a
// result. Returns our parsed terminal job object.
JSONValue pollServiceJob(string jobId, string publicKey, string secretKey) {
    import core.thread : Thread;
    import core.time : seconds, MonoTime;

    bool ok = validPathId(jobId) && jobId.length <= 128;
    foreach (char c; jobId) {
        if (!((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
              (c >= '0' && c <= '9') || c == '_' || c == '-')) { ok = false; break; }
    }
    if (!ok) {
        stderr.writefln("%sError: invalid job_id in service execute response: %s%s", RED, curlConfigQuote(jobId), RESET);
        exit(1);
    }

    string path = "/jobs/" ~ jobId;
    auto deadline = MonoTime.currTime + 600.seconds;
    long delay = 1;
    while (true) {
        if (MonoTime.currTime >= deadline) {
            stderr.writefln("%sError: job %s did not finish within 10 minutes (it may still be running)%s", RED, jobId, RESET);
            exit(1);
        }
        Thread.sleep(delay.seconds);
        if (delay < 5) delay++;

        string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
        auto r = curlCapture(cmd, false);
        if (r.status == 0 || r.status == 429 || r.status >= 500) {
            stderr.writefln("%sWarning: polling job %s got HTTP %d, retrying%s", YELLOW, jobId, r.status, RESET);
            if (r.retryAfter > 0) Thread.sleep((r.retryAfter > 60 ? 60 : r.retryAfter).seconds);
            continue;
        }
        if (r.status < 200 || r.status >= 300) {
            printPaasError(r.status, r.body);
            stderr.writefln("%sError: could not poll job %s%s", RED, jobId, RESET);
            exit(1);
        }
        JSONValue job;
        try { job = parseJSON(r.body); } catch (Exception) {
            stderr.writefln("%sWarning: unparseable job response, retrying%s", YELLOW, RESET);
            continue;
        }
        string st = jStr(job, "status");
        if (st == "completed" || st == "failed" || st == "timeout" || st == "cancelled") return job;
    }
}

// Resolve an execute-style response: parse it, poll HTTP 202 {"job_id":...}
// (no stdout) to a terminal job, and pick our output object (nested
// "result" when top-level stdout is absent). Sets status and a clamped
// exit code (1..255 for any non-zero remote code; 1 on failed/timeout/
// cancelled jobs without a code). Exits on an unparseable response.
JSONValue resolveServiceExec(string result, string publicKey, string secretKey,
                             out JSONValue root, out string status, out int code) {
    try { root = parseJSON(result); } catch (Exception) {}
    if (root.type == JSONType.object && !jStr(root, "job_id").empty &&
        ("stdout" in root.object) is null) {
        root = pollServiceJob(jStr(root, "job_id"), publicKey, secretKey);
    }
    if (root.type != JSONType.object) {
        stderr.writefln("%sError: unexpected response: %s%s", RED, result, RESET);
        exit(1);
    }
    JSONValue out_ = root;
    if (("stdout" in root.object) is null && ("result" in root.object) !is null &&
        root.object["result"].type == JSONType.object) out_ = root.object["result"];

    status = jStr(root, "status");
    long raw = 0;
    foreach (src; [out_, root]) {
        if (src.type != JSONType.object) continue;
        auto ec = "exit_code" in src.object;
        if (ec is null) continue;
        if (ec.type == JSONType.integer) { raw = ec.integer; break; }
        if (ec.type == JSONType.uinteger) { raw = cast(long) ec.uinteger; break; }
    }
    if (raw == 0) code = 0;
    else if (raw >= 1 && raw <= 255) code = cast(int) raw;
    else code = 1;
    if (code == 0 && (status == "failed" || status == "timeout" || status == "cancelled")) code = 1;
    return out_;
}

// Strict basename check for a server-supplied artifact filename: non-empty,
// at most 255 bytes, not "." or "..", no leading "-", no "/" or "\\", and no
// control bytes (< 0x20) or DEL (0x7F).
bool isSafeArtifactFilename(string name) {
    if (name.empty || name.length > 255) return false;
    if (name == "." || name == ".." || name[0] == '-') return false;
    foreach (char c; name) {
        if (c < 0x20 || c == 0x7F || c == '/' || c == '\\') return false;
    }
    return true;
}

// Write execute-response artifacts into outDir ("." if empty; created 0700 if
// missing). Unsafe names are skipped, a symlink at our target is refused, and
// each file goes to a random mkstemp sibling (0700) renamed into place by
// writePrivateFile. Returns our count of artifacts not saved.
int saveArtifacts(JSONValue root, string outDir) {
    import std.base64 : Base64;
    import core.sys.posix.sys.stat : chmod;
    import std.string : toStringz;

    if (root.type != JSONType.object) return 0;
    auto arr = "artifacts" in root.object;
    if (arr is null || arr.type != JSONType.array || arr.array.length == 0) return 0;
    int total = cast(int) arr.array.length;

    string dir = outDir.empty ? "." : outDir;
    if (!exists(dir)) {
        try {
            mkdirRecurse(dir);
            chmod(dir.toStringz, octal!"700");
        } catch (Exception e) {
            stderr.writefln("%sError: cannot create artifact directory %s: %s%s", RED, dir, e.msg, RESET);
            return total;
        }
    } else if (!isDir(dir)) {
        stderr.writefln("%sError: artifact output path is not a directory: %s%s", RED, dir, RESET);
        return total;
    }

    int failures = 0;
    foreach (art; arr.array) {
        string filename = jStr(art, "filename");
        if (!isSafeArtifactFilename(filename)) {
            stderr.writefln("%sWarning: skipping artifact with unsafe filename %s%s", YELLOW, curlConfigQuote(filename), RESET);
            failures++;
            continue;
        }
        string encoded;
        bool haveContent = false;
        foreach (key; ["content_base64", "content"]) {
            if (art.type == JSONType.object) {
                auto p = key in art.object;
                if (p !is null && p.type == JSONType.string) {
                    encoded = p.str;
                    haveContent = true;
                    break;
                }
            }
        }
        if (!haveContent) {
            stderr.writefln("%sWarning: skipping artifact %s with no content%s", YELLOW, filename, RESET);
            failures++;
            continue;
        }
        ubyte[] data;
        try {
            string clean;
            foreach (char c; encoded) {
                if (c != '\n' && c != '\r' && c != ' ' && c != '\t') clean ~= c;
            }
            data = Base64.decode(clean);
        } catch (Exception e) {
            stderr.writefln("%sWarning: skipping artifact %s: invalid base64 (%s)%s", YELLOW, filename, e.msg, RESET);
            failures++;
            continue;
        }

        string target = buildPath(dir, filename);
        bool ok = false;
        try {
            // isSymlink uses lstat (also catches a dangling link); it throws
            // only when nothing exists at target, which is our normal case.
            bool isLink = false;
            try { isLink = isSymlink(target); } catch (Exception) {}
            if (isLink) {
                stderr.writefln("%sError: refusing to write artifact through symlink %s%s", RED, target, RESET);
            } else {
                // mkstemp sibling + fchmod 0700 + atomic rename (also re-checks symlink via lstat)
                ok = writePrivateFile(target, cast(string) data, octal!"700");
                if (!ok) stderr.writefln("%sError: could not write artifact %s%s", RED, target, RESET);
            }
        } catch (Exception e) {
            stderr.writefln("%sError: could not write artifact %s: %s%s", RED, target, e.msg, RESET);
            ok = false;
        }
        if (ok) stderr.writefln("Saved: %s", target);
        else failures++;
    }
    return failures;
}

void cmdExecute(string sourceFile, string[] envs, bool artifacts, string outputDir, string network, int vcpu, string publicKey, string secretKey, string[] inputFiles = null, string[] inputFilesPath = null) {
    string lang = detectLanguage(sourceFile);
    if (lang.empty) {
        stderr.writefln("%sError: Cannot detect language%s", RED, RESET);
        exit(1);
    }

    string code = readText(sourceFile);
    string json = format(`{"language":"%s","code":"%s"`, escapeJson(lang), escapeJson(code));

    if (envs.length > 0) {
        json ~= `,"env":{`;
        foreach (i, e; envs) {
            auto parts = e.split("=");
            if (parts.length == 2) {
                if (i > 0) json ~= ",";
                json ~= format(`"%s":"%s"`, escapeJson(parts[0]), escapeJson(parts[1]));
            }
        }
        json ~= "}";
    }

    if (artifacts) json ~= `,"return_artifact":true`;
    if (!network.empty) json ~= format(`,"network_mode":"%s"`, escapeJson(network));
    if (vcpu > 0) json ~= format(`,"vcpu":%d`, vcpu);
    json ~= osJsonField(g_targetOs);
    json ~= buildInputFilesJson(inputFiles, inputFilesPath);
    json ~= "}";

    string authHeaders = buildAuthHeaders("POST", "/execute", json, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/execute"), authHeaders, bodyFile(json));
    string result = execCurl(cmd);

    JSONValue root;
    string status;
    int exitCode;
    JSONValue out_ = resolveServiceExec(result, publicKey, secretKey, root, status, exitCode);
    write(jStr(out_, "stdout"));
    stdout.flush();
    stderr.write(jStr(out_, "stderr"));
    stderr.flush();

    if (status == "failed" || status == "timeout" || status == "cancelled") {
        string err = jStr(root, "error");
        stderr.writefln("%sError: execute job %s%s%s", RED, status,
                        err.empty ? "" : ": " ~ err, RESET);
    }

    if (artifacts) {
        // Artifacts may sit at top level or nested under "result".
        JSONValue artSrc = root;
        auto top = "artifacts" in root.object;
        if ((top is null || top.type != JSONType.array) && out_.type == JSONType.object &&
            ("artifacts" in out_.object) !is null) artSrc = out_;
        int failures = saveArtifacts(artSrc, outputDir);
        if (failures > 0) {
            stderr.writefln("%sError: %d artifact(s) could not be saved%s", RED, failures, RESET);
            exit((exitCode >= 1 && exitCode <= 255) ? exitCode : 1);
        }
    }
    if (exitCode != 0) {
        int finalCode = (exitCode >= 1 && exitCode <= 255) ? exitCode : 1;
        exit(finalCode);
    }
}

void cmdSession(bool list, string kill, string shell, string network, int vcpu, bool tmux, bool screen, string[] inputFiles, string publicKey, string secretKey, string snapshot = "", string snapshotName = "", bool hot = false, string[] inputFilesPath = null) {
    if (list) {
        string authHeaders = buildAuthHeaders("GET", "/sessions", "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/sessions"), authHeaders);
        writeln(execCurl(cmd));
        return;
    }

    if (!kill.empty) {
        string path = format("/sessions/%s", pathId(kill));
        if (!execDestructiveCurl("DELETE", path, "", publicKey, secretKey,
                                 format("Session terminated: %s", kill))) exit(1);
        return;
    }

    if (!snapshot.empty) {
        writeln(snapshotSession(snapshot, snapshotName, hot, publicKey, secretKey));
        return;
    }

    string json = format(`{"shell":"%s"`, escapeJson(shell.empty ? "bash" : shell));
    if (!network.empty) json ~= format(`,"network_mode":"%s"`, escapeJson(network));
    if (vcpu > 0) json ~= format(`,"vcpu":%d`, vcpu);
    json ~= osJsonField(g_targetOs);
    if (tmux) json ~= `,"multiplexer":"tmux"`;
    if (screen) json ~= `,"multiplexer":"screen"`;
    json ~= buildInputFilesJson(inputFiles, inputFilesPath);
    json ~= "}";

    writefln("%sCreating session...%s", YELLOW, RESET);
    string authHeaders = buildAuthHeaders("POST", "/sessions", json, publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/sessions"), authHeaders, bodyFile(json));
    writeln(execCurl(cmd));
}

void cmdService(string name, string ports, string bootstrap, string bootstrapFile, string type, bool list, string info, string logs, string tail, string sleep, string wake, string destroy, string resize, int resizeVcpu, string execute, string command, string dumpBootstrap, string dumpFile, string unfreezeOnDemand, bool unfreezeOnDemandEnabled, bool createUnfreezeOnDemand, string network, int vcpu, string[] inputFiles, string[] svcEnvs, string svcEnvFile, string envAction, string envTarget, string publicKey, string secretKey, string domains = "", string snapshot = "", string snapshotName = "", bool hot = false, string redeploy = "", string lock = "", string unlock = "", string[] inputFilesPath = null, string addDomain = "", string removeDomain = "", string setDomains = "", bool domainsSpecified = false, string showFreezePage = "", bool showFreezePageEnabled = true) {
    // Handle env subcommand
    if (!envAction.empty) {
        cmdServiceEnv(envAction, envTarget, svcEnvs, svcEnvFile, publicKey, secretKey);
        return;
    }

    if (list) {
        string authHeaders = buildAuthHeaders("GET", "/services", "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/services"), authHeaders);
        writeln(execCurl(cmd));
        return;
    }

    if (!info.empty) {
        string path = format("/services/%s", pathId(info));
        string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/services/" ~ info), authHeaders);
        writeln(execCurl(cmd));
        return;
    }

    if (!logs.empty || !tail.empty) {
        // --logs: full history (?all=true); --tail: API default recent lines.
        bool allLogs = !logs.empty;
        string response = serviceLogs(allLogs ? logs : tail, allLogs, publicKey, secretKey);
        JSONValue root;
        try { root = parseJSON(response); } catch (Exception) {}
        string logText = jStr(root, "log");
        if (logText.empty) logText = jStr(root, "logs");
        write(logText);
        if (!logText.empty && !logText.endsWith("\n")) writeln();
        return;
    }

    if (!sleep.empty) {
        string path = format("/services/%s/freeze", pathId(sleep));
        string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ "/services/" ~ sleep ~ "/freeze"), authHeaders);
        execCurl(cmd);
        writefln("%sService frozen: %s%s", GREEN, sleep, RESET);
        return;
    }

    if (!wake.empty) {
        string path = format("/services/%s/unfreeze", pathId(wake));
        string authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s %s`, shellQuote(API_BASE ~ "/services/" ~ wake ~ "/unfreeze"), authHeaders);
        execCurl(cmd);
        writefln("%sService unfreezing: %s%s", GREEN, wake, RESET);
        return;
    }

    if (!lock.empty) {
        writeln(serviceLock(lock, publicKey, secretKey));
        return;
    }

    if (!unlock.empty) {
        writeln(serviceUnlock(unlock, publicKey, secretKey));
        return;
    }

    if (!addDomain.empty) {
        if (!domainsSpecified) {
            stderr.writefln("%sError: --domains required with --add-domain%s", RED, RESET);
            exit(1);
        }
        writeln(updateServiceDomains(addDomain, "add", domains, publicKey, secretKey));
        return;
    }

    if (!removeDomain.empty) {
        if (!domainsSpecified) {
            stderr.writefln("%sError: --domains required with --remove-domain%s", RED, RESET);
            exit(1);
        }
        writeln(updateServiceDomains(removeDomain, "remove", domains, publicKey, secretKey));
        return;
    }

    if (!setDomains.empty) {
        if (!domainsSpecified) {
            stderr.writefln("%sError: --domains required with --set-domains%s", RED, RESET);
            exit(1);
        }
        writeln(updateServiceDomains(setDomains, "custom_domains", domains, publicKey, secretKey));
        return;
    }

    if (!unfreezeOnDemand.empty) {
        string json = format(`{"unfreeze_on_demand":%s}`, unfreezeOnDemandEnabled ? "true" : "false");
        string path = format("/services/%s", pathId(unfreezeOnDemand));
        string authHeaders = buildAuthHeaders("PATCH", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X PATCH %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(json));
        execCurl(cmd);
        string status = unfreezeOnDemandEnabled ? "enabled" : "disabled";
        writefln("%sUnfreeze-on-demand %s for service: %s%s", GREEN, status, unfreezeOnDemand, RESET);
        return;
    }

    if (!showFreezePage.empty) {
        string json = format(`{"show_freeze_page":%s}`, showFreezePageEnabled ? "true" : "false");
        string path = format("/services/%s", pathId(showFreezePage));
        string authHeaders = buildAuthHeaders("PATCH", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X PATCH %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(json));
        execCurl(cmd);
        string status = showFreezePageEnabled ? "enabled" : "disabled";
        writefln("%sShow-freeze-page %s for service: %s%s", GREEN, status, showFreezePage, RESET);
        return;
    }

    if (!destroy.empty) {
        string path = format("/services/%s", pathId(destroy));
        execDestructiveCurl("DELETE", path, "", publicKey, secretKey, format("Service destroyed: %s", destroy));
        return;
    }

    if (!snapshot.empty) {
        writeln(snapshotService(snapshot, snapshotName, hot, publicKey, secretKey));
        return;
    }

    if (!resize.empty) {
        if (resizeVcpu < 1 || resizeVcpu > 8) {
            stderr.writefln("%sError: --vcpu must be between 1 and 8%s", RED, RESET);
            exit(1);
        }
        string json = format(`{"vcpu":%d}`, resizeVcpu);
        string path = format("/services/%s", pathId(resize));
        string authHeaders = buildAuthHeaders("PATCH", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X PATCH %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/services/" ~ resize), authHeaders, bodyFile(json));
        execCurl(cmd);
        int ram = resizeVcpu * 2;
        writefln("%sService resized to %d vCPU, %d GB RAM%s", GREEN, resizeVcpu, ram, RESET);
        return;
    }

    if (!redeploy.empty) {
        string[] fields;
        if (!bootstrap.empty) {
            fields ~= format(`"bootstrap":"%s"`, escapeJson(bootstrap));
        }
        if (!bootstrapFile.empty) {
            if (exists(bootstrapFile)) {
                string bootCode = readText(bootstrapFile);
                fields ~= format(`"bootstrap_content":"%s"`, escapeJson(bootCode));
            } else {
                stderr.writefln("%sError: Bootstrap file not found: %s%s", RED, bootstrapFile, RESET);
                exit(1);
            }
        }
        string inputFilesJson = buildInputFilesJson(inputFiles, inputFilesPath);
        if (!inputFilesJson.empty) {
            fields ~= inputFilesJson[1 .. $];
        }
        string json = "{" ~ fields.join(",") ~ "}";
        string path = format("/services/%s/redeploy", pathId(redeploy));
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ path), authHeaders, bodyFile(json));
        execCurl(cmd);
        writefln("%sService redeploying: %s%s", GREEN, redeploy, RESET);
        return;
    }

    if (!execute.empty) {
        string json = format(`{"command":"%s"}`, escapeJson(command));
        string path = format("/services/%s/execute", pathId(execute));
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/services/" ~ execute ~ "/execute"), authHeaders, bodyFile(json));
        string result = execCurl(cmd);

        JSONValue root;
        try { root = parseJSON(result); } catch (Exception) {}
        // HTTP 202: our command runs as a job ({"job_id":...} with no stdout).
        if (root.type == JSONType.object && !jStr(root, "job_id").empty &&
            ("stdout" in root.object) is null) {
            root = pollServiceJob(jStr(root, "job_id"), publicKey, secretKey);
        }
        if (root.type != JSONType.object) {
            stderr.writefln("%sError: unexpected response from service execute: %s%s", RED, result, RESET);
            exit(1);
        }
        // Job responses may nest output under "result".
        JSONValue out_ = root;
        if (("stdout" in root.object) is null && ("result" in root.object) !is null &&
            root.object["result"].type == JSONType.object) out_ = root.object["result"];
        write(jStr(out_, "stdout"));
        stdout.flush();
        stderr.write(jStr(out_, "stderr"));

        string status = jStr(root, "status");
        long code = 0;
        foreach (src; [out_, root]) {
            if (src.type != JSONType.object) continue;
            auto ec = "exit_code" in src.object;
            if (ec is null) continue;
            if (ec.type == JSONType.integer) { code = ec.integer; break; }
            if (ec.type == JSONType.uinteger) { code = cast(long) ec.uinteger; break; }
        }
        if (status == "failed" || status == "timeout" || status == "cancelled") {
            string err = jStr(root, "error");
            stderr.writefln("%sError: service execute job %s%s%s", RED, status,
                            err.empty ? "" : ": " ~ err, RESET);
            exit((code >= 1 && code <= 255) ? cast(int) code : 1);
        }
        if (code != 0) exit((code >= 1 && code <= 255) ? cast(int) code : 1);
        return;
    }

    if (!dumpBootstrap.empty) {
        stderr.writefln("Fetching bootstrap script from %s...", dumpBootstrap);
        string json = `{"command":"cat /tmp/bootstrap.sh"}`;
        string path = format("/services/%s/execute", pathId(dumpBootstrap));
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/services/" ~ dumpBootstrap ~ "/execute"), authHeaders, bodyFile(json));
        string result = execCurl(cmd);

        JSONValue root;
        try { root = parseJSON(result); } catch (Exception) {}
        // HTTP 202: our command runs as a job ({"job_id":...} with no stdout).
        if (root.type == JSONType.object && !jStr(root, "job_id").empty &&
            ("stdout" in root.object) is null) {
            root = pollServiceJob(jStr(root, "job_id"), publicKey, secretKey);
            string status = jStr(root, "status");
            if (status != "completed") {
                string err = jStr(root, "error");
                stderr.writefln("%sError: bootstrap fetch job %s%s%s", RED, status,
                                err.empty ? "" : ": " ~ err, RESET);
                exit(1);
            }
        }
        // Job responses may nest output under "result".
        JSONValue out_ = root;
        if (root.type == JSONType.object && ("stdout" in root.object) is null &&
            ("result" in root.object) !is null &&
            root.object["result"].type == JSONType.object) out_ = root.object["result"];

        string bootstrapScript = jStr(out_, "stdout");
        if (!bootstrapScript.empty) {
            if (!dumpFile.empty) {
                try {
                    // 0700 (owner-only executable), via mkstemp + rename; never
                    // writes through a symlink at dumpFile.
                    if (!writePrivateFile(dumpFile, bootstrapScript, octal!"700"))
                        throw new Exception("write failed");
                    writefln("Bootstrap saved to %s", dumpFile);
                } catch (Exception e) {
                    stderr.writefln("%sError: Could not write to %s: %s%s", RED, dumpFile, e.msg, RESET);
                    exit(1);
                }
            } else {
                write(bootstrapScript);
            }
        } else {
            stderr.writefln("%sError: Failed to fetch bootstrap (service not running or no bootstrap file)%s", RED, RESET);
            exit(1);
        }
        return;
    }

    if (!name.empty) {
        string json = format(`{"name":"%s"`, escapeJson(name));
        if (!ports.empty) json ~= `,"ports":` ~ portsJson(ports);
        if (!type.empty) json ~= format(`,"service_type":"%s"`, escapeJson(type));
        if (!bootstrap.empty) {
            json ~= format(`,"bootstrap":"%s"`, escapeJson(bootstrap));
        }
        if (!bootstrapFile.empty) {
            if (exists(bootstrapFile)) {
                string bootCode = readText(bootstrapFile);
                json ~= format(`,"bootstrap_content":"%s"`, escapeJson(bootCode));
            } else {
                stderr.writefln("%sError: Bootstrap file not found: %s%s", RED, bootstrapFile, RESET);
                exit(1);
            }
        }
        if (!network.empty) json ~= format(`,"network_mode":"%s"`, escapeJson(network));
        if (!domains.empty) json ~= `,"custom_domains":` ~ domainsJson(domains);
        if (vcpu > 0) json ~= format(`,"vcpu":%d`, vcpu);
        json ~= osJsonField(g_targetOs);
        if (createUnfreezeOnDemand) json ~= `,"unfreeze_on_demand":true`;
        json ~= buildInputFilesJson(inputFiles, inputFilesPath);
        json ~= "}";

        writefln("%sCreating service...%s", YELLOW, RESET);
        string authHeaders = buildAuthHeaders("POST", "/services", json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/services"), authHeaders, bodyFile(json));
        string response = execCurl(cmd);
        writeln(response);

        // Auto-set vault if -e or --env-file provided
        if (svcEnvs.length > 0 || !svcEnvFile.empty) {
            string serviceId = extractJsonField(response, "service_id");
            if (serviceId.empty) serviceId = extractJsonField(response, "id");
            if (!serviceId.empty) {
                string envContent = buildEnvContent(svcEnvs, svcEnvFile);
                if (execCurlPut(format("/services/%s/env", pathId(serviceId)), envContent, publicKey, secretKey)) {
                    writefln("%sVault configured for service %s%s", GREEN, serviceId, RESET);
                } else {
                    stderr.writefln("%sWarning: Failed to set vault%s", YELLOW, RESET);
                }
            }
        }
        return;
    }

    stderr.writefln("%sError: Specify --name to create a service%s", RED, RESET);
    exit(1);
}

void printImageHelp(string prog) {
    writefln("Usage: %s image [options]", prog);
    writeln();
    writeln("Image options:");
    writeln("  -l, --list               List all images");
    writeln("  --owned                  List images we own (filter; implies --list)");
    writeln("  --shared                 List images shared with us (filter; implies --list)");
    writeln("  --public                 List public images (filter; implies --list)");
    writeln("  --info ID                Get image details");
    writeln("  --delete ID              Delete an image");
    writeln("  --lock ID                Lock image to prevent deletion");
    writeln("  --unlock ID              Unlock image");
    writeln("  --publish ID             Publish image from service/snapshot (requires --source-type)");
    writeln("  --source-type TYPE       Source type: service or snapshot");
    writeln("  --description TEXT       Image description (for --publish / --clone)");
    writeln("  --visibility ID MODE     Set visibility: private, unlisted, public");
    writeln("  --spawn ID               Spawn new service from image");
    writeln("  --clone ID               Clone an image");
    writeln("  --grant ID KEY           Grant API key access to image");
    writeln("  --revoke ID KEY          Revoke API key access to image");
    writeln("  --trusted ID             List API keys trusted for image");
    writeln("  --transfer ID KEY        Transfer image ownership to API key");
    writeln("  --name NAME              Name for spawned service, published or cloned image");
    writeln("  --ports PORTS            Ports for spawned service");
}

void cmdImage(bool list, string filter, string info, string del, string lock, string unlock,
              string publish, string sourceType, string visibilityId, string visibility,
              string spawn, string clone, string name, string ports, string description,
              string grantId, string grantKey, string revokeId, string revokeKey,
              string trusted, string transferId, string transferKey,
              string publicKey, string secretKey) {
    if (!filter.empty && filter != "owned" && filter != "shared" && filter != "public") {
        stderr.writefln("%sError: image list filter must be owned, shared, or public%s", RED, RESET);
        exit(1);
    }
    string listPath = filter.empty ? "/images" : "/images/" ~ filter;

    if (list) {
        string authHeaders = buildAuthHeaders("GET", listPath, "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ listPath), authHeaders);
        writeln(execCurl(cmd));
        return;
    }

    if (!info.empty) {
        string path = format("/images/%s", pathId(info));
        string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/images/" ~ info), authHeaders);
        writeln(execCurl(cmd));
        return;
    }

    if (!del.empty) {
        string path = format("/images/%s", pathId(del));
        execDestructiveCurl("DELETE", path, "", publicKey, secretKey, format("Image deleted: %s", del));
        return;
    }

    if (!lock.empty) {
        string path = format("/images/%s/lock", pathId(lock));
        string json = "{}";
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/images/" ~ lock ~ "/lock"), authHeaders, bodyFile(json));
        execCurl(cmd);
        writefln("%sImage locked: %s%s", GREEN, lock, RESET);
        return;
    }

    if (!unlock.empty) {
        string path = format("/images/%s/unlock", pathId(unlock));
        execDestructiveCurl("POST", path, "{}", publicKey, secretKey, format("Image unlocked: %s", unlock));
        return;
    }

    if (!publish.empty) {
        if (sourceType.empty) {
            stderr.writefln("%sError: --publish requires --source-type (service or snapshot)%s", RED, RESET);
            exit(1);
        }
        string json = format(`{"source_type":"%s","source_id":"%s"`, escapeJson(sourceType), escapeJson(pathId(publish)));
        if (!name.empty) {
            json ~= format(`,"name":"%s"`, escapeJson(name));
        }
        if (!description.empty) {
            json ~= format(`,"description":"%s"`, escapeJson(description));
        }
        json ~= "}";
        string path = "/images";
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/images"), authHeaders, bodyFile(json));
        writefln("%sImage published%s", GREEN, RESET);
        writeln(execCurl(cmd));
        return;
    }

    if (!visibilityId.empty) {
        if (visibility.empty) {
            stderr.writefln("%sError: --visibility requires visibility mode (private, unlisted, public)%s", RED, RESET);
            exit(1);
        }
        string json = format(`{"visibility":"%s"}`, escapeJson(visibility));
        string path = format("/images/%s/visibility", pathId(visibilityId));
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/images/" ~ visibilityId ~ "/visibility"), authHeaders, bodyFile(json));
        execCurl(cmd);
        writefln("%sImage visibility set to: %s%s", GREEN, visibility, RESET);
        return;
    }

    if (!spawn.empty) {
        string json = "{";
        bool hasField = false;
        if (!name.empty) {
            json ~= format(`"name":"%s"`, escapeJson(name));
            hasField = true;
        }
        if (!ports.empty) {
            if (hasField) json ~= ",";
            json ~= `"ports":` ~ portsJson(ports);
        }
        json ~= "}";
        string path = format("/images/%s/spawn", pathId(spawn));
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/images/" ~ spawn ~ "/spawn"), authHeaders, bodyFile(json));
        writefln("%sService spawned from image%s", GREEN, RESET);
        writeln(execCurl(cmd));
        return;
    }

    if (!clone.empty) {
        string json = "{";
        if (!name.empty) {
            json ~= format(`"name":"%s"`, escapeJson(name));
        }
        if (!description.empty) {
            if (!name.empty) json ~= ",";
            json ~= format(`"description":"%s"`, escapeJson(description));
        }
        json ~= "}";
        string path = format("/images/%s/clone", pathId(clone));
        string authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey);
        string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`, shellQuote(API_BASE ~ "/images/" ~ clone ~ "/clone"), authHeaders, bodyFile(json));
        writefln("%sImage cloned%s", GREEN, RESET);
        writeln(execCurl(cmd));
        return;
    }

    if (!grantId.empty) {
        string path = format("/images/%s/grant", pathId(grantId));
        string json = format(`{"api_key":"%s"}`, escapeJson(grantKey));
        if (!execDestructiveCurl("POST", path, json, publicKey, secretKey,
                                 format("Image %s access granted to %s", grantId, grantKey))) exit(1);
        return;
    }

    if (!revokeId.empty) {
        string path = format("/images/%s/revoke", pathId(revokeId));
        string json = format(`{"api_key":"%s"}`, escapeJson(revokeKey));
        if (!execDestructiveCurl("POST", path, json, publicKey, secretKey,
                                 format("Image %s access revoked from %s", revokeId, revokeKey))) exit(1);
        return;
    }

    if (!trusted.empty) {
        string path = format("/images/%s/trusted", pathId(trusted));
        string authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ path), authHeaders);
        auto result = execCurlWithStatus(cmd);
        if (result.status < 200 || result.status >= 300) {
            stderr.writefln("%sError: HTTP %d%s", RED, result.status, RESET);
            if (!result.body.empty) stderr.writeln(result.body);
            exit(1);
        }
        JSONValue root;
        try { root = parseJSON(result.body); } catch (Exception) {}
        JSONValue[] entries;
        if (root.type == JSONType.object) {
            foreach (field; ["trusted_keys", "trusted"]) {
                auto p = field in root.object;
                if (p !is null && p.type == JSONType.array && p.array.length > 0) {
                    entries = p.array;
                    break;
                }
            }
        }
        if (entries.length == 0) {
            writeln("No trusted API keys.");
            return;
        }
        foreach (e; entries) {
            if (e.type == JSONType.string) {
                writeln(e.str);
            } else {
                string k = jStr(e, "api_key");
                if (k.empty) k = jStr(e, "trusted_api_key");
                writeln(k.empty ? e.toString() : k);
            }
        }
        return;
    }

    if (!transferId.empty) {
        string path = format("/images/%s/transfer", pathId(transferId));
        string json = format(`{"to_api_key":"%s"}`, escapeJson(transferKey));
        if (!execDestructiveCurl("POST", path, json, publicKey, secretKey,
                                 format("Image %s transferred to %s", transferId, transferKey))) exit(1);
        return;
    }

    // Default: list images (honoring --owned / --shared / --public)
    string authHeaders = buildAuthHeaders("GET", listPath, "", publicKey, secretKey);
    string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ listPath), authHeaders);
    writeln(execCurl(cmd));
}

void cmdLanguages(bool jsonOutput, string publicKey, string secretKey) {
    // Try to load from cache first
    string cachedResponse = loadLanguagesCache();
    string result;

    if (!cachedResponse.empty) {
        result = cachedResponse;
    } else {
        // Fetch from API
        string authHeaders = buildAuthHeaders("GET", "/languages", "", publicKey, secretKey);
        string cmd = format(`curl -s -X GET %s %s`, shellQuote(API_BASE ~ "/languages"), authHeaders);
        result = execCurl(cmd);

        // Save to cache
        saveLanguagesCache(result);
    }

    if (jsonOutput) {
        // Extract language names and output as JSON array
        string[] names;
        import std.algorithm : findSplitAfter;
        string remaining = result;
        while (true) {
            auto search = remaining.findSplitAfter(`"name":"`);
            if (search[0].length == 0) break;
            auto endSearch = search[1].findSplitAfter(`"`);
            if (endSearch[0].length > 1) {
                names ~= endSearch[0][0..$-1];
            }
            remaining = endSearch[1];
        }
        import std.array : join;
        writefln("[%s]", names.map!(n => format(`"%s"`, n)).join(","));
    } else {
        // Output one language per line
        import std.algorithm : findSplitAfter;
        string remaining = result;
        while (true) {
            auto search = remaining.findSplitAfter(`"name":"`);
            if (search[0].length == 0) break;
            auto endSearch = search[1].findSplitAfter(`"`);
            if (endSearch[0].length > 1) {
                writeln(endSearch[0][0..$-1]);
            }
            remaining = endSearch[1];
        }
    }
}

// Strict browser URL check: http(s) scheme, non-empty host, and no
// whitespace / control characters anywhere in our url.
bool isSafeBrowserURL(string url) {
    string rest;
    auto lower = url.toLower;
    if (lower.startsWith("https://")) rest = url[8 .. $];
    else if (lower.startsWith("http://")) rest = url[7 .. $];
    else return false;
    foreach (char c; url) {
        if (c <= 0x20 || c >= 0x7f) return false;
    }
    size_t hostLen = 0;
    while (hostLen < rest.length && rest[hostLen] != '/' && rest[hostLen] != '?' && rest[hostLen] != '#') hostLen++;
    return hostLen > 0;
}

// Spawn our opener directly (argv, never a shell): url is one argument and
// cannot inject commands. Windows uses rundll32 url.dll,FileProtocolHandler
// (never explorer / cmd /c start). Not waited on, matching our old call.
void openBrowser(string url) {
    if (!isSafeBrowserURL(url)) {
        stderr.writefln("%sError: refusing to open unexpected URL%s", RED, RESET);
        return;
    }
    version(OSX) {
        immutable string[][] openers = [["open"]];
    } else version(Windows) {
        immutable string[][] openers = [["rundll32", "url.dll,FileProtocolHandler"]];
    } else {
        immutable string[][] openers = [["xdg-open"], ["open"]];
    }
    foreach (opener; openers) {
        try {
            string[] argv;
            foreach (a; opener) argv ~= a;
            argv ~= url;
            version(Posix) {
                auto devNull = File("/dev/null", "r+");
                spawnProcess(argv, devNull, devNull, devNull);
            } else {
                spawnProcess(argv);
            }
            return;
        } catch (Exception e) {
            continue;
        }
    }
    stderr.writefln("%sError: could not launch a browser%s", RED, RESET);
}

string formatDuration(long totalMinutes) {
    long days = totalMinutes / (24 * 60);
    long hours = (totalMinutes % (24 * 60)) / 60;
    long minutes = totalMinutes % 60;

    if (days > 0) {
        return format("%dd %dh %dm", days, hours, minutes);
    } else if (hours > 0) {
        return format("%dh %dm", hours, minutes);
    } else {
        return format("%dm", minutes);
    }
}

void validateKey(string publicKey, string secretKey, bool buyCredit) {
    import std.json;
    import std.datetime;

    if (buyCredit) {
        // --buy-credit: open our portal's buy credit page
        string buyCreditURL = PORTAL_BASE ~ "/buy-credit?key=" ~ pctEncode(publicKey);
        writeln("Opening buy credit page in browser...");
        writefln("If browser doesn't open, visit: %s", buyCreditURL);
        openBrowser(buyCreditURL);
        return;
    }

    // POST /keys/validate, empty body, signed; see CLI_SPEC.md "un key output".
    string authHeaders = buildAuthHeaders("POST", "/keys/validate", "", publicKey, secretKey);
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s`, shellQuote(API_BASE ~ "/keys/validate"), authHeaders);
    auto res = curlCapture(cmd);
    string body = res.body;
    int code = res.status;
    if (code == 0) {
        stderr.writefln("%sError: request to %s/keys/validate failed%s", RED, API_BASE, RESET);
        exit(1);
    }

    JSONValue result;
    try { result = parseJSON(body); } catch (Exception e) { result = JSONValue((JSONValue[string]).init); }
    string field(string k) {
        if (result.type != JSONType.object || !(k in result)) return "";
        auto v = result[k];
        switch (v.type) {
            case JSONType.string: return v.str;
            case JSONType.integer: return std.conv.to!string(v.integer);
            case JSONType.uinteger: return std.conv.to!string(v.uinteger);
            case JSONType.float_: return std.conv.to!string(cast(long) v.floating);
            case JSONType.true_: return "true";
            case JSONType.false_: return "false";
            default: return "";
        }
    }

    string state, reason;
    if (code == 200) {
        state = field("status");
        if (state.empty) state = field("valid") == "true" ? "active" : "invalid";
        reason = "status " ~ state;
    } else if (code == 401) {
        reason = field("error");
        if (reason.empty) reason = "unauthorized";
        if (reason == ":expired" || reason == "expired") state = "expired";
        else if (reason == ":suspended" || reason == "suspended") state = "suspended";
        else state = "invalid";
    } else {
        string msg = field("error");
        if (msg.empty) msg = field("message");
        stderr.writefln("%sError: HTTP %d %s%s", RED, code, msg, RESET);
        exit(4);
    }

    if (state == "expired") {
        writefln("%sExpired%s", RED, RESET);
        writefln("Public Key: %s", publicKey);
        writefln("%sTo buy credit: Visit %s/buy-credit?key=%s%s", YELLOW, PORTAL_BASE, publicKey, RESET);
        exit(3);
    } else if (state == "suspended") {
        writefln("%sSuspended%s", RED, RESET);
        writefln("Public Key: %s", publicKey);
        exit(3);
    } else if (state != "active") {
        writefln("%sInvalid%s", RED, RESET);
        writefln("Public Key: %s", publicKey);
        writefln("Reason: %s", reason);
        exit(3);
    }

    // Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
    string tier = field("tier"), status = field("status"), vt = field("valid_through");
    string billing = field("billing");
    if (billing.empty) {
        if (tier == "-1") billing = "free";
        else if (tier == "0") billing = "demo";
        else if (!tier.empty) billing = "credit";
        else billing = "N/A";
    }
    string concurrency = field("concurrency");
    string credit = field("credit_balance_usd");
    string expires = "N/A", remaining = "N/A";
    if (!vt.empty) {
        long secs = std.conv.to!long(vt) / 1000;
        auto t = SysTime.fromUnixTime(secs, UTC());
        expires = format("%04d-%02d-%02dT%02d:%02d:%02dZ", t.year, cast(int) t.month, t.day, t.hour, t.minute, t.second);
        long left = secs - Clock.currTime.toUnixTime();
        remaining = left <= 0 ? "expired"
            : format("%dd %dh %dm", left / 86400, left % 86400 / 3600, left % 3600 / 60);
    }
    writefln("%sValid%s", GREEN, RESET);
    writefln("Public Key: %s", publicKey);
    writefln("Billing: %s", billing);
    writefln("Concurrency: %s", concurrency.empty ? "N/A" : concurrency);
    if (billing == "credit" && !credit.empty) writefln("Credit: $%s", credit);
    writefln("Status: %s", status.empty ? "N/A" : status);
    writefln("Expires: %s", expires);
    writefln("Time Remaining: %s", remaining);
}

// Load a row from an accounts.csv file (format: public_key,secret_key per line).
// Lines starting with '#' and blank lines are skipped. Returns the Nth data row.
Tuple!(string, string) loadAccountsCSV(string path, int index) {
    import std.range : empty;
    string content;
    if (path.empty || !readNoFollow(path, content)) return tuple("", "");
    int row = 0;
    foreach (line; content.splitLines()) {
        string stripped = line.strip();
        if (stripped.empty || stripped[0] == '#') continue;
        if (row == index) {
            auto parts = stripped.findSplit(",");
            // Extra columns (e.g. a label) follow the secret; stop at the next comma.
            if (!parts[1].empty) return tuple(parts[0], parts[2].findSplit(",")[0]);
            return tuple("", "");
        }
        row++;
    }
    return tuple("", "");
}

// ---------------------------------------------------------------------------
// un key --rotate [--otp CODE] — rotate this key's secret (see CLI_SPEC.md)
// ---------------------------------------------------------------------------

// String field from a JSON object body ("" when absent or not JSON).
string rotateJsonField(string body_, string field) {
    import std.json : parseJSON, JSONType;
    try {
        auto j = parseJSON(body_);
        if (j.type == JSONType.object) {
            if (auto v = field in j.object) {
                if (v.type == JSONType.string) return v.str;
            }
        }
    } catch (Exception e) {}
    return "";
}

// Header values go into a curl shell command: allow only a safe alphabet.
bool safeHeaderToken(string s) {
    import std.ascii : isAlphaNum;
    if (s.empty || s.length > 200) return false;
    foreach (c; s) {
        if (!isAlphaNum(c) && c != '-' && c != '_' && c != '.') return false;
    }
    return true;
}

// Atomically write data to path with mode 0600. Refuses a symlink at path
// (never writes through one), creates an O_EXCL mkstemp sibling under umask
// 077, fchmods it 0600, then rename()s it over path (rename replaces the
// directory entry; it never follows a link planted there afterwards).
bool writePrivateFile(string path, string data, uint mode = octal!"600") {
    import core.sys.posix.stdlib : mkstemp;
    import core.sys.posix.unistd : write, close, unlink;
    import core.sys.posix.sys.stat : fchmod, umask, lstat, stat_t, S_IFMT, S_IFLNK;
    import core.stdc.stdio : rename;
    import std.string : toStringz;
    stat_t st;
    if (lstat(path.toStringz, &st) == 0 && (st.st_mode & S_IFMT) == S_IFLNK) {
        stderr.writefln("Error: refusing to write through symlink %s", path);
        return false;
    }
    char[] tmpl = (buildPath(dirName(path), "." ~ baseName(path) ~ ".XXXXXX") ~ "\0").dup;
    auto oldMask = umask(octal!"077");
    int fd = mkstemp(tmpl.ptr);
    umask(oldMask);
    if (fd < 0) return false;
    bool ok = true;
    size_t off = 0;
    while (off < data.length) {
        auto n = write(fd, data.ptr + off, data.length - off);
        if (n <= 0) { ok = false; break; }
        off += cast(size_t) n;
    }
    if (fchmod(fd, cast(typeof(stat_t.st_mode)) mode) != 0) ok = false;
    if (close(fd) != 0) ok = false;
    if (ok && rename(tmpl.ptr, path.toStringz) != 0) ok = false;
    if (!ok) unlink(tmpl.ptr);
    return ok;
}

// POST /keys/self/rotate-secret, body {}, fresh signature each call.
// 402 / 429 / credit-403 come back to our caller (rotateFail reports them).
CurlResult rotateSecretPost(string publicKey, string secretKey, string otp, string challenge) {
    immutable string path = "/keys/self/rotate-secret";
    immutable string body_ = "{}";
    string authHeaders = buildAuthHeaders("POST", path, body_, publicKey, secretKey,
                                          otp.empty ? null : sudoHeaderLines(otp, challenge));
    string cmd = format(`curl -s -X POST %s -H 'Content-Type: application/json' %s --data-binary @%s`,
                        shellQuote(API_BASE ~ path), authHeaders, bodyFile(body_));
    return curlCapture(cmd, false);
}

// Replace the secret (2nd field) on the line whose 1st field equals publicKey.
// Every other line, field, comment and the order stay as they are.
// writePrivateFile: 0600 mkstemp sibling, then atomic rename; symlinks refused.
bool rewriteAccountsCSV(string path, string publicKey, string newSecret) {
    string content;
    if (path.empty || !readNoFollow(path, content)) return false;
    string[] lines = content.split("\n");
    bool changed = false;
    foreach (ref line; lines) {
        string t = line.strip();
        if (t.empty || t[0] == '#') continue;
        auto parts = line.findSplit(",");
        if (parts[1].empty || parts[0].strip() != publicKey) continue;
        string rest = parts[2];
        size_t cut = rest.length;
        foreach (i, c; rest) {
            if (c == ',' || c == '\r') { cut = i; break; }
        }
        line = parts[0] ~ "," ~ newSecret ~ rest[cut .. $];
        changed = true;
        break;
    }
    if (!changed) return false;
    return writePrivateFile(path, lines.join("\n"));
}

int rotateFail(CurlResult r) {
    if (isPaymentRateStatus(r.status, r.body)) {
        printPaymentRateError(r.status, r.body, r.retryAfter);
        return 4;
    }
    string error = rotateJsonField(r.body, "error");
    string message = rotateJsonField(r.body, "message");
    if (r.status == 403 && error == "email_required") {
        stderr.writeln("Error: this key has no email; add one or use POST /keys/recover");
        return 3;
    }
    if (r.status == 401) {
        stderr.writeln("Error: authentication failed");
        return 3;
    }
    if (!message.empty) stderr.writefln("Error: %s", message);
    else if (!error.empty) stderr.writefln("Error: %s", error);
    else stderr.writefln("Error: HTTP %d", r.status);
    return 4;
}

// csvPath: the accounts.csv the credentials came from ("" for flags / env vars).
int rotateKey(string publicKey, string secretKey, string otpArg, string csvPath) {
    import std.digest.sha : sha256Of;
    import std.digest : toHexString, LetterCase;
    import std.file : exists, readText, remove, mkdirRecurse;
    import core.sys.posix.unistd : isatty;
    import core.sys.posix.sys.stat : chmod;
    import std.string : toStringz;

    if (publicKey.empty || secretKey.empty) {
        stderr.writeln("Error: API credentials required");
        return 3;
    }
    string dir = unsandboxDir();
    if (dir.empty) {
        stderr.writeln("Error: HOME is not set; cannot locate ~/.unsandbox");
        return 1;
    }
    auto digest = sha256Of(publicKey);
    string prefix = toHexString!(LetterCase.lower)(digest).idup[0 .. 16];
    string challengeFile = dir ~ "/rotate-" ~ prefix ~ ".challenge";

    CurlResult r;
    if (!otpArg.empty) {
        string challenge;
        if (!readNoFollow(challengeFile, challenge)) {
            stderr.writeln("Error: no rotation in progress; run: un key --rotate");
            return 2;
        }
        challenge = challenge.strip();
        string otp = otpArg.strip();
        if (!safeHeaderToken(otp) || !safeHeaderToken(challenge)) {
            stderr.writeln("Error: invalid code or challenge");
            return 2;
        }
        r = rotateSecretPost(publicKey, secretKey, otp, challenge);
        // Drop the challenge only once spent (2xx) or gone (404 / 410); keep it
        // on 400/401/403/429/5xx/0 so the user can retry.
        if ((r.status >= 200 && r.status < 300) || r.status == 404 || r.status == 410) {
            try { remove(challengeFile); } catch (Exception e) {}
        }
    } else {
        r = rotateSecretPost(publicKey, secretKey, "", "");
        if (r.status == 428) {
            string challenge = rotateJsonField(r.body, "challenge_id");
            if (isatty(0)) {
                stderr.writeln("One-time code emailed to the key owner.");
                stderr.write("Code: ");
                stderr.flush();
                string line = stdin.readln();
                string otp = line is null ? "" : line.strip();
                if (otp.empty) {
                    stderr.writeln("Error: cancelled");
                    return 1;
                }
                if (!safeHeaderToken(otp) || !safeHeaderToken(challenge)) {
                    stderr.writeln("Error: invalid code or challenge");
                    return 2;
                }
                r = rotateSecretPost(publicKey, secretKey, otp, challenge);
            } else {
                if (!ensurePrivateDir(dir) || !writePrivateFile(challengeFile, challenge)) {
                    stderr.writefln("Error: cannot save challenge to %s", challengeFile);
                    return 1;
                }
                writeln("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE");
                return 0;
            }
        }
    }

    if (r.status != 200) return rotateFail(r);
    string newSecret = rotateJsonField(r.body, "secret");
    if (newSecret.empty) {
        stderr.writeln("Error: API returned no secret");
        return 4;
    }
    if (!csvPath.empty && rewriteAccountsCSV(csvPath, publicKey, newSecret)) {
        writefln("Secret rotated. Updated %s (public key %s).", csvPath, publicKey);
    } else {
        writefln("New secret (shown once, store it now): %s", newSecret);
        writeln("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.");
    }
    return 0;
}

int parseVcpuCli(string flag, string[] args, ref size_t i) {
    if (i + 1 >= args.length) {
        stderr.writefln("%sError: %s requires an integer 1-8%s", RED, flag, RESET);
        exit(1);
    }
    string val = args[++i];
    int parsed = 0;
    try {
        parsed = to!int(val);
    } catch (ConvException) {
        stderr.writefln("%sError: %s requires an integer 1-8, got: %s%s", RED, flag, val, RESET);
        exit(1);
    }
    if (parsed < 1 || parsed > 8) {
        stderr.writefln("%sError: %s requires an integer 1-8, got: %s%s", RED, flag, val, RESET);
        exit(1);
    }
    return parsed;
}

int main(string[] args) {
    if (!extractOsFlag(args)) return 1;

    string publicKey;
    string secretKey;
    int accountIndex = -1;  // -1 = not set
    string explicitPublicKey;
    string credsCsvPath;  // accounts.csv the credentials came from ("" = flags / env)

    // First pass: strip --account N / --account=N from args (any position) and scan -p
    string[] filteredArgs = args.length > 0 ? [args[0]] : [];
    for (size_t i = 1; i < args.length; i++) {
        if (args[i] == "--account" || args[i].startsWith("--account=")) {
            string val;
            if (args[i] == "--account") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --account requires a non-negative integer%s", RED, RESET);
                    return 1;
                }
                val = args[++i];
            } else {
                val = args[i][10 .. $];
            }
            if (val.length == 0) {
                stderr.writefln("%sError: --account requires a non-negative integer, got: %s%s", RED, val, RESET);
                return 1;
            }
            foreach (char ch; val) {
                if (ch < '0' || ch > '9') {
                    stderr.writefln("%sError: --account requires a non-negative integer, got: %s%s", RED, val, RESET);
                    return 1;
                }
            }
            try {
                accountIndex = to!int(val);
            } catch (ConvException) {
                stderr.writefln("%sError: --account requires a non-negative integer, got: %s%s", RED, val, RESET);
                return 1;
            }
            if (accountIndex < 0) {
                stderr.writefln("%sError: --account requires a non-negative integer, got: %s%s", RED, val, RESET);
                return 1;
            }
        } else if (args[i] == "-p" && i + 1 < args.length) {
            filteredArgs ~= args[i];
            explicitPublicKey = args[++i];
            filteredArgs ~= args[i];
        } else {
            filteredArgs ~= args[i];
        }
    }
    args = filteredArgs;

    if (accountIndex >= 0) {
        // --account N: load from ~/.unsandbox/accounts.csv, bypassing env vars
        string udir = unsandboxDir();
        string csvPath = udir.empty ? "" : buildPath(udir, "accounts.csv");
        auto creds = loadAccountsCSV(csvPath, accountIndex);
        if (creds[0].empty) {
            csvPath = "accounts.csv";
            creds = loadAccountsCSV(csvPath, accountIndex);
        }
        if (!creds[0].empty) {
            publicKey = explicitPublicKey.empty ? creds[0] : explicitPublicKey;
            secretKey = creds[1];
            credsCsvPath = csvPath;
        }
    } else {
        publicKey = explicitPublicKey.empty
            ? environment.get("UNSANDBOX_PUBLIC_KEY", "")
            : explicitPublicKey;
        secretKey = environment.get("UNSANDBOX_SECRET_KEY", "");

        // Fall back to UNSANDBOX_API_KEY for backwards compatibility
        if (publicKey.empty) {
            publicKey = environment.get("UNSANDBOX_API_KEY", "");
        }

        // Try UNSANDBOX_ACCOUNT env var to pick a row
        int envAccount = 0;
        string envAcct = environment.get("UNSANDBOX_ACCOUNT", "");
        if (!envAcct.empty) {
            try {
                envAccount = to!int(envAcct);
            } catch (ConvException) {
                envAccount = 0;
            }
            if (envAccount < 0) envAccount = 0;
        }

        if (publicKey.empty) {
            string udir = unsandboxDir();
            string csvPath = udir.empty ? "" : buildPath(udir, "accounts.csv");
            auto creds = loadAccountsCSV(csvPath, envAccount >= 0 ? envAccount : 0);
            if (creds[0].empty) {
                csvPath = "accounts.csv";
                creds = loadAccountsCSV(csvPath, envAccount >= 0 ? envAccount : 0);
            }
            if (!creds[0].empty) {
                publicKey = creds[0];
                secretKey = creds[1];
                credsCsvPath = csvPath;
            }
        }
    }

    if (args.length < 2) {
        stderr.writefln("Usage: %s [options] <source_file>", args[0]);
        stderr.writefln("       %s languages [--json]", args[0]);
        stderr.writefln("       %s session [--list|--kill ID|--boost ID [--vcpu N]|--unboost ID|--snapshot ID [--snapshot-name NAME] [--hot]]", args[0]);
        stderr.writefln("       %s service [options]", args[0]);
        stderr.writefln("       %s service env <action> <service_id> [options]", args[0]);
        stderr.writefln("       %s snapshot [options]", args[0]);
        stderr.writefln("       %s image [options]", args[0]);
        stderr.writefln("       %s key [options]", args[0]);
        stderr.writefln("       %s key --buy-credit        (buy credit)", args[0]);
        stderr.writeln("");
        stderr.writeln("Global options:");
        stderr.writeln("  --os OS             Target OS: linux (default) or freebsd (execute, session, service)");
        stderr.writeln("");
        stderr.writeln("Service env commands:");
        stderr.writeln("  env status <id>     Show vault status");
        stderr.writeln("  env set <id>        Set vault (-e KEY=VALUE or --env-file FILE)");
        stderr.writeln("  env export <id>     Export vault contents");
        stderr.writeln("  env delete <id>     Delete vault");
        return 1;
    }

    if (args[1] == "paas") {
        if (args.length < 3) {
            stderr.writeln("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.");
            return 1;
        }
        if (args[2] != "logs") {
            stderr.writefln("Error: Unknown paas command '%s'\nRun 'un paas' for available commands.", args[2]);
            return 1;
        }
        return cmdPaasLogs(args[3 .. $], publicKey, secretKey);
    }

    if (args[1] == "session") {
        bool list = false;
        string kill, shell, network;
        string freeze, unfreeze;
        string boost, unboost;
        string snapshot, snapshotName;
        bool hot = false;
        int vcpu = 0;
        bool vcpuSet = false;
        bool tmux = false, screen = false;
        string[] inputFiles;
        string[] inputFilesPath;

        for (size_t i = 2; i < args.length; i++) {
            if (args[i] == "--list") list = true;
            else if (args[i] == "--kill" && i+1 < args.length) kill = args[++i];
            else if (args[i] == "--freeze") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --freeze requires a session ID%s", RED, RESET);
                    return 1;
                }
                freeze = args[++i];
            }
            else if (args[i] == "--unfreeze") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --unfreeze requires a session ID%s", RED, RESET);
                    return 1;
                }
                unfreeze = args[++i];
            }
            else if (args[i] == "--boost") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --boost requires a session ID%s", RED, RESET);
                    return 1;
                }
                boost = args[++i];
            }
            else if (args[i] == "--unboost") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --unboost requires a session ID%s", RED, RESET);
                    return 1;
                }
                unboost = args[++i];
            }
            else if (args[i] == "--snapshot") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --snapshot requires a session ID%s", RED, RESET);
                    return 1;
                }
                snapshot = args[++i];
            }
            else if (args[i] == "--snapshot-name") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --snapshot-name requires a name%s", RED, RESET);
                    return 1;
                }
                snapshotName = args[++i];
            }
            else if (args[i] == "--hot") hot = true;
            else if (args[i] == "--shell" && i+1 < args.length) shell = args[++i];
            else if ((args[i] == "-n" || args[i] == "--network") && i+1 < args.length) network = args[++i];
            else if (args[i] == "-v" || args[i] == "--vcpu") {
                vcpu = parseVcpuCli(args[i], args, i);
                vcpuSet = true;
            }
            else if (args[i] == "--tmux") tmux = true;
            else if (args[i] == "--screen") screen = true;
            else if (args[i] == "-f" || args[i] == "--file") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: %s requires a file path%s", RED, args[i], RESET);
                    return 1;
                }
                inputFiles ~= args[++i];
            }
            else if (args[i] == "-F" || args[i] == "--file-path") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: %s requires a file path%s", RED, args[i], RESET);
                    return 1;
                }
                inputFilesPath ~= args[++i];
            }
            else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) publicKey = kv; }
            else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
        }

        if (!freeze.empty) {
            writeln(sessionFreeze(freeze, publicKey, secretKey));
            return 0;
        }
        if (!unfreeze.empty) {
            writeln(sessionUnfreeze(unfreeze, publicKey, secretKey));
            return 0;
        }
        if (!boost.empty) {
            int boostVcpu = vcpuSet ? vcpu : 2;
            writeln(sessionBoost(boost, boostVcpu, publicKey, secretKey));
            return 0;
        }
        if (!unboost.empty) {
            writeln(sessionUnboost(unboost, publicKey, secretKey));
            return 0;
        }

        cmdSession(list, kill, shell, network, vcpu, tmux, screen, inputFiles, publicKey, secretKey, snapshot, snapshotName, hot, inputFilesPath);
        return 0;
    }

    if (args[1] == "service") {
        string name, ports, bootstrap, bootstrapFile, type;
        bool list = false;
        string info, logs, tail, sleep, wake, destroy, resize, execute, command, dumpBootstrap, dumpFile, unfreezeOnDemand, network;
        bool unfreezeOnDemandEnabled = true;
        bool createUnfreezeOnDemand = false;
        int vcpu = 0;
        int resizeVcpu = 0;
        string[] inputFiles;
        string[] inputFilesPath;
        string[] svcEnvs;
        string svcEnvFile;
        string envAction, envTarget;
        string domains;
        bool domainsSpecified = false;
        string snapshot, snapshotName, redeploy;
        string lock, unlock;
        string addDomain, removeDomain, setDomains;
        string showFreezePage;
        bool showFreezePageEnabled = true;
        string forkId;
        bool noStart = false;
        string cronId, cronSetId, cronSchedule, cronCommand, cronSyncId, cronClearId;
        bool doCronSet = false;
        int maxUnattended = -1;
        bool maxUnattendedSet = false;
        bool serviceJson = false;
        bool portsSpecified = false;
        bool networkSpecified = false;
        bool hot = false;

        // Check for env subcommand
        if (args.length > 2 && args[2] == "env") {
            if (args.length > 3) envAction = args[3];
            if (args.length > 4 && !args[4].startsWith("-")) envTarget = args[4];
            for (size_t i = 5; i < args.length; i++) {
                if ((args[i] == "-e" || args[i] == "--env") && i+1 < args.length) svcEnvs ~= args[++i];
                else if (args[i] == "--env-file" && i+1 < args.length) svcEnvFile = args[++i];
                else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) publicKey = kv; }
                else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
            }
            cmdService(name, ports, bootstrap, bootstrapFile, type, list, info, logs, tail, sleep, wake, destroy, resize, resizeVcpu, execute, command, dumpBootstrap, dumpFile, unfreezeOnDemand, unfreezeOnDemandEnabled, createUnfreezeOnDemand, network, vcpu, inputFiles, svcEnvs, svcEnvFile, envAction, envTarget, publicKey, secretKey);
            return 0;
        }

        for (size_t i = 2; i < args.length; i++) {
            if (args[i] == "--help" || args[i] == "-h") {
                writefln("Usage: %s service [options]", args[0]);
                writeln();
                writeln("Service options:");
                writeln("  --name NAME                    Create new service");
                writeln("  --ports PORTS                  Comma-separated ports");
                writeln("  --domains DOMAINS              Comma-separated custom domains");
                writeln("  --list                         List all services");
                writeln("  --info ID                      Get service details");
                writeln("  --logs ID                      Get all bootstrap logs");
                writeln("  --tail ID                      Get recent bootstrap logs");
                writeln("  --freeze ID                    Freeze a service");
                writeln("  --unfreeze ID                  Unfreeze a service");
                writeln("  --lock ID                      Lock service to prevent deletion");
                writeln("  --unlock ID                    Unlock service");
                writeln("  --add-domain ID                Add custom domains (requires --domains)");
                writeln("  --remove-domain ID             Remove custom domains (requires --domains)");
                writeln("  --set-domains ID               Replace all custom domains (requires --domains)");
                writeln("  --destroy ID                   Destroy a service");
                writeln("  --resize ID                    Resize service (requires -v/--vcpu)");
                writeln("  --set-unfreeze-on-demand ID true|false  Set auto-unfreeze on HTTP request");
                writeln("  --auto-unfreeze ID             Enable auto-unfreeze on HTTP request");
                writeln("  --no-auto-unfreeze ID          Disable auto-unfreeze");
                writeln("  --show-freeze-page ID          Show freeze page when frozen (default)");
                writeln("  --no-show-freeze-page ID       Return JSON error when frozen");
                writeln("  --execute ID --command CMD     Execute command in service");
                writeln("  --redeploy ID                  Re-run bootstrap script");
                writeln("  --snapshot ID                  Create snapshot of service");
                writeln("  --fork ID                      Fork a running service into a new service");
                writeln("  --no-start                     Create the fork without starting it (with --fork)");
                writeln("  --cron ID                      Show cron entries and run state for a service");
                writeln("  --cron-set ID \"SCHED\" \"CMD\"    Set a service's cron entry");
                writeln("  --cron-sync ID                 Sync cron entries from /etc/crontabs/root");
                writeln("  --cron-clear ID                Remove all cron entries from a service");
                writeln("  --max-unattended N             Max unattended cron runs (1-100, with --cron-set/--cron-sync)");
                writeln("  --json                         Output raw JSON (with --fork or --cron*)");
                return 0;
            }
            else if (args[i] == "--name" && i+1 < args.length) name = args[++i];
            else if (args[i] == "--ports") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --ports requires a value%s", RED, RESET);
                    return 1;
                }
                ports = args[++i];
                portsSpecified = true;
            }
            else if (args[i].startsWith("--ports=")) {
                ports = args[i][8 .. $];
                portsSpecified = true;
            }
            else if (args[i] == "--fork") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --fork requires a service ID%s", RED, RESET);
                    return 1;
                }
                forkId = args[++i];
            }
            else if (args[i].startsWith("--fork=")) {
                string val = args[i][7 .. $];
                if (val.empty) {
                    stderr.writefln("%sError: --fork requires a service ID%s", RED, RESET);
                    return 1;
                }
                forkId = val;
            }
            else if (args[i] == "--no-start") noStart = true;
            else if (args[i] == "--cron") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --cron requires a service ID%s", RED, RESET);
                    return 1;
                }
                cronId = args[++i];
            }
            else if (args[i].startsWith("--cron=")) {
                string val = args[i][7 .. $];
                if (val.empty) {
                    stderr.writefln("%sError: --cron requires a service ID%s", RED, RESET);
                    return 1;
                }
                cronId = val;
            }
            else if (args[i] == "--cron-set") {
                if (i + 3 >= args.length) {
                    stderr.writefln(`%sError: usage: %s service --cron-set ID "SCHEDULE" "COMMAND" [--max-unattended N]%s`, RED, args[0], RESET);
                    return 1;
                }
                doCronSet = true;
                cronSetId = args[++i];
                cronSchedule = args[++i];
                cronCommand = args[++i];
            }
            else if (args[i] == "--cron-sync") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --cron-sync requires a service ID%s", RED, RESET);
                    return 1;
                }
                cronSyncId = args[++i];
            }
            else if (args[i].startsWith("--cron-sync=")) {
                string val = args[i][12 .. $];
                if (val.empty) {
                    stderr.writefln("%sError: --cron-sync requires a service ID%s", RED, RESET);
                    return 1;
                }
                cronSyncId = val;
            }
            else if (args[i] == "--cron-clear") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --cron-clear requires a service ID%s", RED, RESET);
                    return 1;
                }
                cronClearId = args[++i];
            }
            else if (args[i].startsWith("--cron-clear=")) {
                string val = args[i][13 .. $];
                if (val.empty) {
                    stderr.writefln("%sError: --cron-clear requires a service ID%s", RED, RESET);
                    return 1;
                }
                cronClearId = val;
            }
            else if (args[i] == "--max-unattended" || args[i].startsWith("--max-unattended=")) {
                string val;
                if (args[i] == "--max-unattended") {
                    if (i + 1 >= args.length) {
                        stderr.writefln("%sError: --max-unattended must be an integer between 1 and 100 (got '')%s", RED, RESET);
                        return 1;
                    }
                    val = args[++i];
                } else {
                    val = args[i][17 .. $];
                }
                bool ok = val.length > 0 && val.length <= 3;
                foreach (char ch; val) {
                    if (ch < '0' || ch > '9') { ok = false; break; }
                }
                int parsed = ok ? to!int(val) : -1;
                if (!ok || parsed < 1 || parsed > 100) {
                    stderr.writefln("%sError: --max-unattended must be an integer between 1 and 100 (got '%s')%s", RED, val, RESET);
                    return 1;
                }
                maxUnattended = parsed;
                maxUnattendedSet = true;
            }
            else if (args[i] == "--json") serviceJson = true;
            else if (args[i] == "--domains") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --domains requires a value%s", RED, RESET);
                    return 1;
                }
                domains = args[++i];
                domainsSpecified = true;
            }
            else if (args[i] == "--bootstrap" && i+1 < args.length) bootstrap = args[++i];
            else if (args[i] == "--bootstrap-file" && i+1 < args.length) bootstrapFile = args[++i];
            else if (args[i] == "--type" && i+1 < args.length) type = args[++i];
            else if (args[i] == "--list") list = true;
            else if (args[i] == "--info" && i+1 < args.length) info = args[++i];
            else if (args[i] == "--logs" && i+1 < args.length) logs = args[++i];
            else if (args[i] == "--tail" && i+1 < args.length) tail = args[++i];
            else if (args[i] == "--freeze" && i+1 < args.length) sleep = args[++i];
            else if (args[i] == "--unfreeze" && i+1 < args.length) wake = args[++i];
            else if (args[i] == "--lock") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --lock requires a service ID%s", RED, RESET);
                    return 1;
                }
                lock = args[++i];
            }
            else if (args[i] == "--unlock") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --unlock requires a service ID%s", RED, RESET);
                    return 1;
                }
                unlock = args[++i];
            }
            else if (args[i] == "--add-domain") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --add-domain requires a service ID%s", RED, RESET);
                    return 1;
                }
                addDomain = args[++i];
            }
            else if (args[i] == "--remove-domain") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --remove-domain requires a service ID%s", RED, RESET);
                    return 1;
                }
                removeDomain = args[++i];
            }
            else if (args[i] == "--set-domains") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --set-domains requires a service ID%s", RED, RESET);
                    return 1;
                }
                setDomains = args[++i];
            }
            else if (args[i] == "--destroy" && i+1 < args.length) destroy = args[++i];
            else if (args[i] == "--snapshot") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --snapshot requires a service ID%s", RED, RESET);
                    return 1;
                }
                snapshot = args[++i];
            }
            else if (args[i] == "--snapshot-name") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: --snapshot-name requires a name%s", RED, RESET);
                    return 1;
                }
                snapshotName = args[++i];
            }
            else if (args[i] == "--hot") hot = true;
            else if (args[i] == "--resize" && i+1 < args.length) resize = args[++i];
            else if (args[i] == "--redeploy" && i+1 < args.length) redeploy = args[++i];
            else if (args[i] == "--execute" && i+1 < args.length) execute = args[++i];
            else if (args[i] == "--command" && i+1 < args.length) command = args[++i];
            else if (args[i] == "--dump-bootstrap" && i+1 < args.length) dumpBootstrap = args[++i];
            else if (args[i] == "--dump-file" && i+1 < args.length) dumpFile = args[++i];
            else if (args[i] == "--unfreeze-on-demand" || args[i] == "--with-unfreeze-on-demand") createUnfreezeOnDemand = true;
            else if (args[i] == "--set-unfreeze-on-demand") {
                if (i + 2 >= args.length) {
                    stderr.writefln("%sError: --set-unfreeze-on-demand requires ID and true|false%s", RED, RESET);
                    return 1;
                }
                unfreezeOnDemand = pathId(args[++i]);
                string rawBool = args[++i];
                string lowerBool = rawBool.toLower;
                if (lowerBool == "true" || lowerBool == "1") {
                    unfreezeOnDemandEnabled = true;
                } else if (lowerBool == "false" || lowerBool == "0") {
                    unfreezeOnDemandEnabled = false;
                } else {
                    stderr.writefln("%sError: --set-unfreeze-on-demand requires true|false (or 1|0), got: %s%s", RED, rawBool, RESET);
                    return 1;
                }
            }
            else if (args[i] == "--auto-unfreeze") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --auto-unfreeze requires a service ID%s", RED, RESET);
                    return 1;
                }
                unfreezeOnDemand = pathId(args[++i]);
                unfreezeOnDemandEnabled = true;
            }
            else if (args[i] == "--no-auto-unfreeze") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --no-auto-unfreeze requires a service ID%s", RED, RESET);
                    return 1;
                }
                unfreezeOnDemand = pathId(args[++i]);
                unfreezeOnDemandEnabled = false;
            }
            else if (args[i] == "--show-freeze-page") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --show-freeze-page requires a service ID%s", RED, RESET);
                    return 1;
                }
                showFreezePage = pathId(args[++i]);
                showFreezePageEnabled = true;
            }
            else if (args[i] == "--no-show-freeze-page") {
                if (i + 1 >= args.length || args[i + 1].empty || args[i + 1].startsWith("-")) {
                    stderr.writefln("%sError: --no-show-freeze-page requires a service ID%s", RED, RESET);
                    return 1;
                }
                showFreezePage = pathId(args[++i]);
                showFreezePageEnabled = false;
            }
            else if (args[i] == "-n" || args[i] == "--network") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: %s requires a network mode (zerotrust or semitrusted)%s", RED, args[i], RESET);
                    return 1;
                }
                network = args[++i];
                networkSpecified = true;
            }
            else if (args[i].startsWith("--network=")) {
                network = args[i][10 .. $];
                networkSpecified = true;
            }
            else if (args[i] == "-v" || args[i] == "--vcpu") {
                vcpu = parseVcpuCli(args[i], args, i);
                resizeVcpu = vcpu;
            }
            else if (args[i].startsWith("--vcpu=")) {
                string rawV = args[i][7 .. $];
                int parsedV = 0;
                try { parsedV = to!int(rawV); } catch (ConvException) {
                    stderr.writefln("%sError: --vcpu requires an integer 1-8, got: %s%s", RED, rawV, RESET);
                    return 1;
                }
                if (parsedV < 1 || parsedV > 8) {
                    stderr.writefln("%sError: --vcpu requires an integer 1-8, got: %s%s", RED, rawV, RESET);
                    return 1;
                }
                vcpu = parsedV;
                resizeVcpu = vcpu;
            }
            else if (args[i] == "-f" || args[i] == "--file") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: %s requires a file path%s", RED, args[i], RESET);
                    return 1;
                }
                inputFiles ~= args[++i];
            }
            else if (args[i] == "-F" || args[i] == "--file-path") {
                if (i + 1 >= args.length) {
                    stderr.writefln("%sError: %s requires a file path%s", RED, args[i], RESET);
                    return 1;
                }
                inputFilesPath ~= args[++i];
            }
            else if ((args[i] == "-e" || args[i] == "--env") && i+1 < args.length) svcEnvs ~= args[++i];
            else if (args[i] == "--env-file" && i+1 < args.length) svcEnvFile = args[++i];
            else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) publicKey = kv; }
            else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
        }

        int forkCronActions = (!forkId.empty ? 1 : 0) + (!cronId.empty ? 1 : 0)
                            + (doCronSet ? 1 : 0) + (!cronSyncId.empty ? 1 : 0)
                            + (!cronClearId.empty ? 1 : 0);
        if (forkCronActions > 1) {
            stderr.writefln("%sError: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear%s", RED, RESET);
            return 1;
        }
        if (maxUnattendedSet && !doCronSet && cronSyncId.empty) {
            stderr.writefln("%sError: --max-unattended applies to --cron-set or --cron-sync%s", RED, RESET);
            return 1;
        }
        if (noStart && forkId.empty) {
            stderr.writefln("%sError: --no-start applies to --fork%s", RED, RESET);
            return 1;
        }
        if (!forkId.empty) {
            return cmdServiceFork(forkId, name, ports, portsSpecified, vcpu, network, networkSpecified,
                                  noStart ? 0 : -1, serviceJson, publicKey, secretKey);
        }
        if (!cronId.empty) {
            return cmdServiceCronGet(cronId, serviceJson, publicKey, secretKey);
        }
        if (doCronSet) {
            if (!validPathId(cronSetId)) {
                stderr.writefln("%sError: invalid resource ID: %s%s", RED, curlConfigQuote(cronSetId), RESET);
                return 1;
            }
            if (cronSchedule.empty || cronCommand.empty) {
                stderr.writefln("%sError: --cron-set needs a non-empty schedule and command%s", RED, RESET);
                return 1;
            }
            string body_ = buildCronSetBody(cronSchedule, cronCommand, maxUnattended);
            return cmdServiceCronPut(cronSetId, body_, serviceJson, publicKey, secretKey);
        }
        if (!cronSyncId.empty) {
            if (!validPathId(cronSyncId)) {
                stderr.writefln("%sError: invalid resource ID: %s%s", RED, curlConfigQuote(cronSyncId), RESET);
                return 1;
            }
            string body_ = buildCronSyncBody(maxUnattended);
            return cmdServiceCronPut(cronSyncId, body_, serviceJson, publicKey, secretKey);
        }
        if (!cronClearId.empty) {
            return cmdServiceCronClear(cronClearId, serviceJson, publicKey, secretKey);
        }

        cmdService(name, ports, bootstrap, bootstrapFile, type, list, info, logs, tail, sleep, wake, destroy, resize, resizeVcpu, execute, command, dumpBootstrap, dumpFile, unfreezeOnDemand, unfreezeOnDemandEnabled, createUnfreezeOnDemand, network, vcpu, inputFiles, svcEnvs, svcEnvFile, envAction, envTarget, publicKey, secretKey, domains, snapshot, snapshotName, hot, redeploy, lock, unlock, inputFilesPath, addDomain, removeDomain, setDomains, domainsSpecified, showFreezePage, showFreezePageEnabled);
        return 0;
    }

    if (args[1] == "snapshot") {
        bool list = false;
        string info, del, lock, unlock, restore;
        string clone, cloneType, name, ports, shell;

        for (size_t i = 2; i < args.length; i++) {
            if (args[i] == "--help" || args[i] == "-h") {
                writefln("Usage: %s snapshot [options]", args[0]);
                writeln("");
                writeln("Snapshot options:");
                writeln("  -l, --list               List all snapshots");
                writeln("  --info ID                Get snapshot details");
                writeln("  --delete ID              Delete a snapshot");
                writeln("  --lock ID                Lock snapshot to prevent deletion");
                writeln("  --unlock ID              Unlock snapshot");
                writeln("  --restore ID             Restore from snapshot");
                writeln("  --clone ID               Clone snapshot (requires --type session|service)");
                writeln("  --type TYPE              Clone target type: session or service");
                writeln("  --name NAME              Name for cloned session or service");
                writeln("  --ports PORTS            Comma-separated ports for cloned service");
                writeln("  --shell SHELL            Shell for cloned session");
                return 0;
            }
            else if (args[i] == "--list" || args[i] == "-l") list = true;
            else if (args[i] == "--info") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --info requires a snapshot ID%s", RED, RESET); return 1; }
                info = args[++i];
            }
            else if (args[i] == "--delete") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --delete requires a snapshot ID%s", RED, RESET); return 1; }
                del = args[++i];
            }
            else if (args[i] == "--lock") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --lock requires a snapshot ID%s", RED, RESET); return 1; }
                lock = args[++i];
            }
            else if (args[i] == "--unlock") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --unlock requires a snapshot ID%s", RED, RESET); return 1; }
                unlock = args[++i];
            }
            else if (args[i] == "--restore") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --restore requires a snapshot ID%s", RED, RESET); return 1; }
                restore = args[++i];
            }
            else if (args[i] == "--clone") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --clone requires a snapshot ID%s", RED, RESET); return 1; }
                clone = args[++i];
            }
            else if (args[i] == "--type" || args[i] == "--clone-type") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: %s requires a type (session or service)%s", RED, args[i], RESET); return 1; }
                cloneType = args[++i];
            }
            else if (args[i] == "--name") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --name requires a name%s", RED, RESET); return 1; }
                name = args[++i];
            }
            else if (args[i] == "--ports") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --ports requires a port list%s", RED, RESET); return 1; }
                ports = args[++i];
            }
            else if (args[i] == "--shell") {
                if (i + 1 >= args.length) { stderr.writefln("%sError: --shell requires a shell name%s", RED, RESET); return 1; }
                shell = args[++i];
            }
            else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) publicKey = kv; }
            else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
        }

        if (publicKey.empty) {
            stderr.writefln("%sError: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set%s", RED, RESET);
            return 1;
        }

        if (list) {
            writeln(snapshotList(publicKey, secretKey));
            return 0;
        }
        if (!info.empty) {
            writeln(snapshotGet(info, publicKey, secretKey));
            return 0;
        }
        if (!del.empty) {
            writeln(snapshotDelete(del, publicKey, secretKey));
            return 0;
        }
        if (!lock.empty) {
            writeln(snapshotLock(lock, publicKey, secretKey));
            return 0;
        }
        if (!unlock.empty) {
            writeln(snapshotUnlock(unlock, publicKey, secretKey));
            return 0;
        }
        if (!restore.empty) {
            writeln(snapshotRestore(restore, publicKey, secretKey));
            return 0;
        }
        if (!clone.empty) {
            if (cloneType.empty) {
                stderr.writefln("%sError: --clone requires --type (session or service)%s", RED, RESET);
                return 1;
            }
            writeln(snapshotClone(clone, cloneType, name, ports, shell, publicKey, secretKey));
            return 0;
        }

        stderr.writefln("%sError: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --restore ID, or --clone ID --type TYPE%s", RED, RESET);
        return 1;
    }

    if (args[1] == "key") {
        bool buyCredit = false;
        bool rotate = false;
        string otp;

        for (size_t i = 2; i < args.length; i++) {
            if (args[i] == "--buy-credit") buyCredit = true;
            else if (args[i] == "--rotate") rotate = true;
            else if (args[i] == "--otp" && i+1 < args.length) otp = args[++i];
            else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) { publicKey = kv; credsCsvPath = ""; } }
            else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
        }

        if (publicKey.empty) {
            stderr.writefln("%sError: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set%s", RED, RESET);
            return 1;
        }

        if (rotate) return rotateKey(publicKey, secretKey, otp, credsCsvPath);

        validateKey(publicKey, secretKey, buyCredit);
        return 0;
    }

    if (args[1] == "languages") {
        bool jsonOutput = false;

        for (size_t i = 2; i < args.length; i++) {
            if (args[i] == "--json") jsonOutput = true;
            else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) publicKey = kv; }
            else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
        }

        if (publicKey.empty) {
            stderr.writefln("%sError: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set%s", RED, RESET);
            return 1;
        }

        cmdLanguages(jsonOutput, publicKey, secretKey);
        return 0;
    }

    if (args[1] == "image") {
        bool list = false;
        string filter, info, del, lock, unlock, publish, sourceType, visibilityId, visibility;
        string spawn, clone, name, ports, description;
        string grantId, grantKey, revokeId, revokeKey, trusted, transferId, transferKey;

        for (size_t i = 2; i < args.length; i++) {
            if (args[i] == "--help" || args[i] == "-h") { printImageHelp(args[0]); return 0; }
            else if (args[i] == "--list" || args[i] == "-l") list = true;
            else if (args[i] == "--owned") filter = "owned";
            else if (args[i] == "--shared") filter = "shared";
            else if (args[i] == "--public") filter = "public";
            else if (args[i] == "--description" && i+1 < args.length) description = args[++i];
            else if (args[i] == "--grant" && i+2 < args.length) {
                grantId = args[++i];
                grantKey = args[++i];
            }
            else if (args[i] == "--revoke" && i+2 < args.length) {
                revokeId = args[++i];
                revokeKey = args[++i];
            }
            else if (args[i] == "--trusted" && i+1 < args.length) trusted = args[++i];
            else if (args[i] == "--transfer" && i+2 < args.length) {
                transferId = args[++i];
                transferKey = args[++i];
            }
            else if (args[i] == "--info" && i+1 < args.length) info = args[++i];
            else if (args[i] == "--delete" && i+1 < args.length) del = args[++i];
            else if (args[i] == "--lock" && i+1 < args.length) lock = args[++i];
            else if (args[i] == "--unlock" && i+1 < args.length) unlock = args[++i];
            else if (args[i] == "--publish" && i+1 < args.length) publish = args[++i];
            else if (args[i] == "--source-type" && i+1 < args.length) sourceType = args[++i];
            else if (args[i] == "--visibility" && i+2 < args.length) {
                visibilityId = args[++i];
                visibility = args[++i];
            }
            else if (args[i] == "--spawn" && i+1 < args.length) spawn = args[++i];
            else if (args[i] == "--clone" && i+1 < args.length) clone = args[++i];
            else if (args[i] == "--name" && i+1 < args.length) name = args[++i];
            else if (args[i] == "--ports" && i+1 < args.length) ports = args[++i];
            else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) publicKey = kv; }
            else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
        }

        if (publicKey.empty) {
            stderr.writefln("%sError: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set%s", RED, RESET);
            return 1;
        }

        cmdImage(list, filter, info, del, lock, unlock, publish, sourceType, visibilityId, visibility, spawn, clone, name, ports,
                 description, grantId, grantKey, revokeId, revokeKey, trusted, transferId, transferKey,
                 publicKey, secretKey);
        return 0;
    }

    // Execute mode
    string[] envs;
    string[] inputFiles;
    string[] inputFilesPath;
    bool artifacts = false;
    string network, sourceFile, outputDir;
    int vcpu = 0;

    for (size_t i = 1; i < args.length; i++) {
        if ((args[i] == "-e" || args[i] == "--env") && i+1 < args.length) envs ~= args[++i];
        else if (args[i] == "-f" || args[i] == "--file") {
            if (i + 1 >= args.length) {
                stderr.writefln("%sError: %s requires a file path%s", RED, args[i], RESET);
                return 1;
            }
            inputFiles ~= args[++i];
        }
        else if (args[i] == "-F" || args[i] == "--file-path") {
            if (i + 1 >= args.length) {
                stderr.writefln("%sError: %s requires a file path%s", RED, args[i], RESET);
                return 1;
            }
            inputFilesPath ~= args[++i];
        }
        else if (args[i] == "-a" || args[i] == "--artifacts") artifacts = true;
        else if ((args[i] == "-o" || args[i] == "--output") && i+1 < args.length) { outputDir = args[++i]; artifacts = true; }
        else if ((args[i] == "-n" || args[i] == "--network") && i+1 < args.length) network = args[++i];
        else if (args[i] == "-v" || args[i] == "--vcpu") vcpu = parseVcpuCli(args[i], args, i);
        else if (args[i] == "-k" && i+1 < args.length) { string kv = args[++i]; if (secretKey.empty) publicKey = kv; }
        else if (args[i] == "--account" && i+1 < args.length) i++;  // already handled in first pass
        else if (args[i].startsWith("-")) {
            stderr.writefln("%sUnknown option: %s%s", RED, args[i], RESET);
            return 1;
        }
        else sourceFile = args[i];
    }

    if (sourceFile.empty) {
        stderr.writefln("%sError: No source file specified%s", RED, RESET);
        return 1;
    }

    cmdExecute(sourceFile, envs, artifacts, outputDir, network, vcpu, publicKey, secretKey, inputFiles, inputFilesPath);
    return 0;
}
