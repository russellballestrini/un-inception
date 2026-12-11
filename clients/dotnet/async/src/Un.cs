// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// Un.cs - Unsandbox CLI Client (.NET 10 Implementation)
// Build: dotnet build
// Run: dotnet run -- [options] <source_file>
// Requires: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY environment variables

using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Text.Json.Serialization;

// API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com, no trailing slash)
var API_BASE = (Environment.GetEnvironmentVariable("UNSANDBOX_API_URL") is { Length: > 0 } apiUrlEnv ? apiUrlEnv : "https://api.unsandbox.com").TrimEnd('/');
// Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash)
var PORTAL_BASE = (Environment.GetEnvironmentVariable("UNSANDBOX_PORTAL_URL") is { Length: > 0 } portalUrlEnv ? portalUrlEnv : "https://unsandbox.com").TrimEnd('/');
const string VERSION = "4.4.0";

// ANSI colors
const string BLUE = "\x1B[34m";
const string RED = "\x1B[31m";
const string GREEN = "\x1B[32m";
const string YELLOW = "\x1B[33m";
const string RESET = "\x1B[0m";

// Extension map aligned with un.c (case-sensitive: ".R" and ".r")
var extMap = new Dictionary<string, string>
{
    [".py"] = "python",
    [".js"] = "javascript", [".mjs"] = "javascript", [".cjs"] = "javascript",
    [".ts"] = "typescript",
    [".rb"] = "ruby",
    [".php"] = "php",
    [".pl"] = "perl", [".pm"] = "perl",
    [".raku"] = "raku", [".rakumod"] = "raku", [".p6"] = "raku", [".pl6"] = "raku",
    [".sh"] = "bash", [".bash"] = "bash",
    [".r"] = "r", [".R"] = "r",
    [".lua"] = "lua",
    [".go"] = "go",
    [".rs"] = "rust",
    [".c"] = "c",
    [".cpp"] = "cpp", [".cc"] = "cpp", [".cxx"] = "cpp",
    [".java"] = "java",
    [".kt"] = "kotlin", [".kts"] = "kotlin",
    [".m"] = "objc",
    [".cs"] = "csharp",
    [".fs"] = "fsharp", [".fsx"] = "fsharp",
    [".hs"] = "haskell",
    [".ml"] = "ocaml",
    [".clj"] = "clojure",
    [".scm"] = "scheme", [".ss"] = "scheme",
    [".erl"] = "erlang",
    [".ex"] = "elixir", [".exs"] = "elixir",
    [".jl"] = "julia",
    [".d"] = "d",
    [".nim"] = "nim",
    [".zig"] = "zig",
    [".v"] = "v",
    [".cr"] = "crystal",
    [".dart"] = "dart",
    [".groovy"] = "groovy",
    [".f"] = "fortran", [".f90"] = "fortran", [".f95"] = "fortran",
    [".f03"] = "fortran", [".f08"] = "fortran",
    [".lisp"] = "commonlisp", [".cl"] = "commonlisp",
    [".lsp"] = "lumbda",
    [".cob"] = "cobol", [".cbl"] = "cobol",
    [".tcl"] = "tcl",
    [".awk"] = "awk",
    [".pro"] = "prolog", [".p"] = "prolog",
    [".4th"] = "forth", [".forth"] = "forth", [".fth"] = "forth",
    [".ps1"] = "powershell"
};

var jsonOptions = new JsonSerializerOptions
{
    PropertyNamingPolicy = JsonNamingPolicy.SnakeCaseLower,
    PropertyNameCaseInsensitive = true,
    DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull
};

using var httpClient = new HttpClient(new HttpClientHandler { AllowAutoRedirect = false }) { BaseAddress = new Uri(API_BASE), Timeout = TimeSpan.FromMinutes(5) };

try
{
    var preIdx = 0;
    var preAccount = -1;
    while (preIdx < args.Length)
    {
        var a = args[preIdx];
        if (a == "--account")
        {
            if (preIdx + 1 >= args.Length)
            {
                Console.Error.WriteLine($"{RED}Error: --account requires a non-negative integer{RESET}");
                return 1;
            }
            if (!TryParseAccountIndex(args[preIdx + 1], out var parsedAcct))
            {
                Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                return 1;
            }
            preAccount = parsedAcct;
            preIdx += 2;
        }
        else if (a.StartsWith("--account="))
        {
            if (!TryParseAccountIndex(a["--account=".Length..], out var parsedAcct))
            {
                Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                return 1;
            }
            preAccount = parsedAcct;
            preIdx += 1;
        }
        else
        {
            break;
        }
    }

    // `un paas logs ...` (portal /logs/{source}); `un logs ...` kept as an alias
    if (preIdx < args.Length && (args[preIdx] == "paas" || args[preIdx] == "logs"))
        return await CmdPaasAsync(args[preIdx] == "paas" ? args[(preIdx + 1)..] : args[preIdx..], preAccount);

    var parsedArgs = ParseArgs(args);

    if (parsedArgs.ShowHelp)
    {
        PrintHelp();
        return 0;
    }

    if (parsedArgs.ShowVersion)
    {
        Console.WriteLine($"un {VERSION} (.NET 10)");
        return 0;
    }

    await (parsedArgs.Command switch
    {
        "session" => CmdSessionAsync(parsedArgs),
        "service" => CmdServiceAsync(parsedArgs),
        "snapshot" => CmdSnapshotAsync(parsedArgs),
        "image" => CmdImageAsync(parsedArgs),
        "languages" => CmdLanguagesAsync(parsedArgs),
        "key" => parsedArgs.KeyRotate ? CmdKeyRotateAsync(parsedArgs) : CmdKeyAsync(parsedArgs),
        _ when parsedArgs.SourceFile != null => CmdExecuteAsync(parsedArgs),
        _ => Task.Run(() => { PrintHelp(); Environment.Exit(1); })
    });

    return 0;
}
catch (Exception ex)
{
    Console.Error.WriteLine($"{RED}Error: {ex.Message}{RESET}");
    return 1;
}

async Task CmdExecuteAsync(Args args)
{
    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);
    var code = await File.ReadAllTextAsync(args.SourceFile!);
    var language = DetectLanguage(args.SourceFile!);

    var payload = new Dictionary<string, object> { ["language"] = language, ["code"] = code };

    if (args.Env.Count > 0)
    {
        var envVars = args.Env
            .Select(e => e.Split('=', 2))
            .Where(p => p.Length == 2)
            .ToDictionary(p => p[0], p => p[1]);
        if (envVars.Count > 0) payload["env"] = envVars;
    }

    if (args.Files.Count > 0 || args.FilePaths.Count > 0)
    {
        payload["input_files"] = await BuildInputFilesAsync(args.Files, args.FilePaths);
    }

    // -o DIR implies -a: ask the API to return artifacts
    var wantArtifacts = args.Artifacts || args.OutputDir != null;
    if (wantArtifacts) payload["return_artifact"] = true;
    if (args.Network != null) payload["network_mode"] = args.Network;
    if (args.Os != null) payload["os"] = args.Os;
    if (args.Vcpu > 0) payload["vcpu"] = args.Vcpu;

    var result = await ApiRequestAsync("/execute", HttpMethod.Post, payload, publicKey, secretKey);
    // HTTP 202 answers with only a job_id: poll until terminal
    result = await AwaitServiceExecJobAsync(result, publicKey, secretKey);
    var artifactErrors = 0;

    if (result.TryGetValue("stdout", out var stdout) && stdout is JsonElement stdoutEl)
        Console.Write($"{BLUE}{stdoutEl.GetString()}{RESET}");
    if (result.TryGetValue("stderr", out var stderr) && stderr is JsonElement stderrEl)
        Console.Error.Write($"{RED}{stderrEl.GetString()}{RESET}");

    if (wantArtifacts && result.TryGetValue("artifacts", out var artifacts) && artifacts is JsonElement artifactsEl)
    {
        var outDir = args.OutputDir ?? ".";
        Directory.CreateDirectory(outDir);
        foreach (var artifact in artifactsEl.EnumerateArray())
        {
            var rawName = artifact.TryGetProperty("filename", out var fnEl) && fnEl.ValueKind == JsonValueKind.String ? fnEl.GetString() : null;
            var filename = SafeArtifactFilename(rawName);
            if (filename == null)
            {
                // Server-supplied names never pick our destination: no separators, "..", or absolute paths
                Console.Error.WriteLine($"{RED}Error: refusing unsafe artifact filename {JsonSerializer.Serialize(rawName)}{RESET}");
                artifactErrors++;
                continue;
            }
            var contentB64 = artifact.TryGetProperty("content_base64", out var cEl) && cEl.ValueKind == JsonValueKind.String ? cEl.GetString() ?? "" : "";
            var path = Path.Combine(outDir, filename);
            // Random O_EXCL temp + atomic rename (0700: artifacts are usually binaries); symlinks refused.
            WritePrivateBytes(path, Convert.FromBase64String(contentB64),
                UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
            Console.Error.WriteLine($"{GREEN}Saved: {path}{RESET}");
        }
    }

    long rawExit = 0;
    if (result.TryGetValue("exit_code", out var ec) && ec is JsonElement ecEl)
    {
        if (ecEl.ValueKind == JsonValueKind.Number)
            rawExit = ecEl.TryGetInt64(out var ecLong) ? ecLong : 1;
        else if (ecEl.ValueKind != JsonValueKind.Null)
            rawExit = 1;
    }
    // A failed/timed-out/cancelled job never exits 0, even when exit_code is missing or 0
    var terminalStatus = result.TryGetValue("status", out var stObj) && stObj is JsonElement stEl && stEl.ValueKind == JsonValueKind.String ? stEl.GetString() : null;
    if (rawExit == 0 && terminalStatus is "failed" or "timeout" or "cancelled") rawExit = 1;
    int exitCode = (rawExit >= 1 && rawExit <= 255) ? (int)rawExit : (rawExit == 0 ? 0 : 1);
    if (artifactErrors > 0 && exitCode == 0) exitCode = 1;
    int finalExit = (exitCode == 0) ? 0 : ((exitCode >= 1 && exitCode <= 255) ? exitCode : 1);
    Environment.Exit(finalExit);
}

async Task CmdSessionAsync(Args args)
{
    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

    if (args.SessionList)
    {
        var result = await ApiRequestAsync("/sessions", HttpMethod.Get, null, publicKey, secretKey);
        if (result.TryGetValue("sessions", out var sessions) && sessions is JsonElement sessionsEl)
        {
            var sessionList = sessionsEl.EnumerateArray().ToList();
            if (sessionList.Count == 0) { Console.WriteLine("No active sessions"); return; }
            Console.WriteLine($"{"ID",-40} {"Shell",-10} {"Status",-10} {"Created"}");
            foreach (var s in sessionList)
            {
                Console.WriteLine($"{GetStr(s, "id"),-40} {GetStr(s, "shell"),-10} {GetStr(s, "status"),-10} {GetStr(s, "created_at")}");
            }
        }
        return;
    }

    if (args.SessionKill != null)
    {
        await ApiRequestAsync($"/sessions/{ValidatePathSegment(args.SessionKill)}", HttpMethod.Delete, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Session terminated: {args.SessionKill}{RESET}");
        return;
    }

    if (args.SessionFreeze != null)
    {
        await ApiRequestAsync($"/sessions/{ValidatePathSegment(args.SessionFreeze)}/freeze", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Session frozen: {args.SessionFreeze}{RESET}");
        return;
    }

    if (args.SessionUnfreeze != null)
    {
        await ApiRequestAsync($"/sessions/{ValidatePathSegment(args.SessionUnfreeze)}/unfreeze", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Session unfreezing: {args.SessionUnfreeze}{RESET}");
        return;
    }

    if (args.SessionBoost != null)
    {
        if (args.VcpuSpecified && (args.Vcpu < 1 || args.Vcpu > 8))
        {
            Console.Error.WriteLine($"{RED}Error: --vcpu must be between 1 and 8{RESET}");
            Environment.Exit(1);
        }
        var boostPayload = args.Vcpu > 0
            ? new Dictionary<string, object> { ["vcpu"] = args.Vcpu }
            : new Dictionary<string, object>();
        await ApiRequestAsync($"/sessions/{ValidatePathSegment(args.SessionBoost)}/boost", HttpMethod.Post, boostPayload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Session boosted: {args.SessionBoost}{RESET}");
        return;
    }

    if (args.SessionUnboost != null)
    {
        await ApiRequestAsync($"/sessions/{ValidatePathSegment(args.SessionUnboost)}/unboost", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Session unboosted: {args.SessionUnboost}{RESET}");
        return;
    }

    if (args.SessionSnapshot != null)
    {
        var payload = new Dictionary<string, object>();
        if (args.SnapshotName != null) payload["name"] = args.SnapshotName;
        if (args.SnapshotHot) payload["hot"] = true;

        var result = await ApiRequestAsync($"/sessions/{ValidatePathSegment(args.SessionSnapshot)}/snapshot", HttpMethod.Post, payload, publicKey, secretKey);
        var id = result.TryGetValue("id", out var idObj) && idObj is JsonElement idEl ? idEl.GetString() : "unknown";
        Console.WriteLine($"{GREEN}Snapshot created: {id}{RESET}");
        return;
    }

    var payload = new Dictionary<string, object> { ["shell"] = args.SessionShell ?? "bash" };
    if (args.Network != null) payload["network_mode"] = args.Network;
    if (args.Os != null) payload["os"] = args.Os;
    if (args.Vcpu > 0) payload["vcpu"] = args.Vcpu;
    if (args.SessionTmux) payload["multiplexer"] = "tmux";
    else if (args.SessionScreen) payload["multiplexer"] = "screen";
    if (args.Files.Count > 0 || args.FilePaths.Count > 0)
    {
        payload["input_files"] = await BuildInputFilesAsync(args.Files, args.FilePaths);
    }

    Console.WriteLine($"{YELLOW}Creating session...{RESET}");
    var createResult = await ApiRequestAsync("/sessions", HttpMethod.Post, payload, publicKey, secretKey);
    var sessionId = FirstString(createResult, "session_id", "id") ?? "unknown";
    Console.WriteLine($"{GREEN}Session created: {sessionId}{RESET}");
    Console.WriteLine($"{YELLOW}(Interactive sessions require WebSocket - use un2 for full support){RESET}");
}

async Task CmdKeyAsync(Args args)
{
    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

    if (args.KeyBuyCredit)
    {
        // key --buy-credit: open our portal's buy credit page
        var buyCreditUrl = BuyCreditUrl(publicKey);
        Console.WriteLine("Opening buy credit page in browser...");
        Console.WriteLine($"If browser doesn't open, visit: {buyCreditUrl}");
        try { OpenBrowser(buyCreditUrl); } catch (Exception) { }
        return;
    }

    int code;
    JsonElement result;
    try
    {
        (code, result, _, _) = await SignedPostRawAsync(publicKey, secretKey ?? "", "/keys/validate", "", null, null);
    }
    catch (HttpRequestException ex)
    {
        Console.Error.WriteLine($"{RED}Error: {ex.Message}{RESET}");
        Environment.Exit(1);
        return;
    }

    string state, reason;
    if (code == 200)
    {
        state = JsonField(result, "status") ?? (result.TryGetProperty("valid", out var v) && v.ValueKind == JsonValueKind.True ? "active" : "invalid");
        reason = $"status {state}";
    }
    else if (code == 401)
    {
        reason = JsonField(result, "error") ?? "unauthorized";
        state = reason is ":expired" or "expired" ? "expired" : reason is ":suspended" or "suspended" ? "suspended" : "invalid";
    }
    else
    {
        var msg = JsonField(result, "error") ?? JsonField(result, "message");
        Console.Error.WriteLine($"{RED}Error: HTTP {code}{(msg != null ? " " + msg : "")}{RESET}");
        Environment.Exit(4);
        return;
    }

    if (state == "expired")
    {
        Console.WriteLine($"{RED}Expired{RESET}");
        Console.WriteLine($"Public Key: {publicKey}");
        Console.WriteLine($"{YELLOW}To buy credit: Visit {BuyCreditUrl(publicKey)}{RESET}");
        Environment.Exit(3);
    }
    else if (state == "suspended")
    {
        Console.WriteLine($"{RED}Suspended{RESET}");
        Console.WriteLine($"Public Key: {publicKey}");
        Environment.Exit(3);
    }
    else if (state != "active")
    {
        Console.WriteLine($"{RED}Invalid{RESET}");
        Console.WriteLine($"Public Key: {publicKey}");
        Console.WriteLine($"Reason: {reason}");
        Environment.Exit(3);
    }

    string expires = "N/A", remaining = "N/A";
    if (result.TryGetProperty("valid_through", out var vt) && vt.ValueKind == JsonValueKind.Number)
    {
        long secs = (long)vt.GetDouble() / 1000;
        expires = DateTimeOffset.FromUnixTimeSeconds(secs).UtcDateTime.ToString("yyyy-MM-dd'T'HH:mm:ss'Z'", System.Globalization.CultureInfo.InvariantCulture);
        long left = secs - DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        remaining = left <= 0 ? "expired" : $"{left / 86400}d {left % 86400 / 3600}h {left % 3600 / 60}m";
    }

    Console.WriteLine($"{GREEN}Valid{RESET}");
    Console.WriteLine($"Public Key: {publicKey}");
    var billing = KeyBilling(result);
    Console.WriteLine($"Billing: {billing}");
    Console.WriteLine($"Concurrency: {JsonField(result, "concurrency") ?? "N/A"}");
    var creditUsd = JsonField(result, "credit_balance_usd");
    if (billing == "credit" && creditUsd != null) Console.WriteLine($"Credit: ${creditUsd}");
    Console.WriteLine($"Status: {JsonField(result, "status") ?? "N/A"}");
    Console.WriteLine($"Expires: {expires}");
    Console.WriteLine($"Time Remaining: {remaining}");
}

// Billing from a /keys/validate payload: "billing" when set, else derived from
// the deprecated "tier" (-1 free, 0 demo, other credit), else "N/A".
string KeyBilling(JsonElement data)
{
    if (data.ValueKind == JsonValueKind.Object)
    {
        if (data.TryGetProperty("billing", out var b) && b.ValueKind == JsonValueKind.String && !string.IsNullOrEmpty(b.GetString()))
            return b.GetString()!;
        if (data.TryGetProperty("tier", out var t) && t.ValueKind == JsonValueKind.Number)
        {
            var tier = t.GetDouble();
            return tier == -1 ? "free" : tier == 0 ? "demo" : "credit";
        }
    }
    return "N/A";
}

// The accounts.csv the CLI's credentials came from, or null (env vars / legacy key).
// Mirrors GetApiKeys' tiers.
string? CredentialsCsvPath(Args args)
{
    var index = args.Account;
    if (index < 0)
    {
        if (!string.IsNullOrEmpty(Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY")) &&
            !string.IsNullOrEmpty(Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY")))
            return null;
        index = 0;
        var acctEnv = Environment.GetEnvironmentVariable("UNSANDBOX_ACCOUNT");
        if (!string.IsNullOrEmpty(acctEnv) && int.TryParse(acctEnv, out var parsedIdx))
            index = parsedIdx;
    }
    var home = GetHomeDir();
    var paths = new List<string>();
    if (home != null) paths.Add(Path.Combine(home, ".unsandbox", "accounts.csv"));
    paths.Add("accounts.csv");
    foreach (var path in paths)
    {
        var (pk, sk) = LoadAccountsCSV(path, index);
        if (!string.IsNullOrEmpty(pk) && !string.IsNullOrEmpty(sk)) return path;
    }
    return null;
}

// Atomically write a 0600 file. Refuses a symlink at path (never writes
// through one), creates a random sibling with FileMode.CreateNew (O_EXCL, so
// a planted file or link there fails instead of being followed), then
// File.Move()s it over path (rename replaces the entry, never follows it).
// Throws IOException on any failure; our temp file is removed.
void WritePrivateFile(string path, string content, UnixFileMode mode = UnixFileMode.UserRead | UnixFileMode.UserWrite) =>
    WritePrivateBytes(path, new UTF8Encoding(false).GetBytes(content), mode);

// Byte-level WritePrivateFile: same symlink refusal, O_EXCL random temp and
// atomic rename; mode is applied to our temp file before it is renamed.
void WritePrivateBytes(string path, byte[] content, UnixFileMode mode = UnixFileMode.UserRead | UnixFileMode.UserWrite)
{
    var full = Path.GetFullPath(path);
    // LinkTarget uses lstat: non-null for any symlink, dangling ones included.
    if (IsSymlinkPath(full))
        throw new IOException($"refusing to write through symlink {full}");
    var dir = Path.GetDirectoryName(full)!;
    var tmp = Path.Combine(dir, $".{Path.GetFileName(full)}.{RandomNumberGenerator.GetHexString(16, lowercase: true)}.tmp");
    var options = new FileStreamOptions { Mode = FileMode.CreateNew, Access = FileAccess.Write, Share = FileShare.None };
    if (!OperatingSystem.IsWindows()) options.UnixCreateMode = UnixFileMode.UserRead | UnixFileMode.UserWrite;
    try
    {
        using (var stream = new FileStream(tmp, options))
        {
            stream.Write(content, 0, content.Length);
            stream.Flush(true);
        }
        if (!OperatingSystem.IsWindows()) File.SetUnixFileMode(tmp, mode);
        File.Move(tmp, full, overwrite: true);
    }
    catch
    {
        try { File.Delete(tmp); } catch { }
        throw;
    }
}

// True when path itself is a symlink / reparse point (dangling links included); never follows it.
static bool IsSymlinkPath(string path)
{
    try
    {
        var fi = new FileInfo(path);
        if (fi.LinkTarget != null) return true;
        return fi.Exists && (fi.Attributes & FileAttributes.ReparsePoint) != 0;
    }
    catch (FileNotFoundException) { return false; }
    catch (DirectoryNotFoundException) { return false; }
}

// Validate a resource ID before interpolating it into a URL path: rejects
// empty, "." / "..", separators ("/" "\"), "?" / "#" / "%" and control/whitespace,
// so an ID can never retarget our request at another endpoint. Returns id.
static string ValidatePathSegment(string? id)
{
    if (string.IsNullOrEmpty(id) || id == "." || id == "..")
        throw new ArgumentException($"Invalid resource ID: '{id}'");
    foreach (var c in id)
    {
        if (c == '/' || c == '\\' || c == '?' || c == '#' || c == '%' || char.IsControl(c) || char.IsWhiteSpace(c))
            throw new ArgumentException($"Invalid resource ID: '{id}'");
    }
    return id;
}

// .deno.ts -> deno, .dotnet.cs -> dotnet (case-insensitive), else null.
static string? CompoundLanguage(string? filename)
{
    if (filename == null) return null;
    var lower = filename.ToLowerInvariant();
    if (lower.EndsWith(".deno.ts")) return "deno";
    if (lower.EndsWith(".dotnet.cs")) return "dotnet";
    return null;
}

// First non-empty string value among keys, or null when none is present.
static string? FirstString(Dictionary<string, object>? result, params string[] keys)
{
    if (result == null) return null;
    foreach (var k in keys)
    {
        if (result.TryGetValue(k, out var v) && v is JsonElement el && el.ValueKind == JsonValueKind.String)
        {
            var str = el.GetString();
            if (!string.IsNullOrEmpty(str)) return str;
        }
    }
    return null;
}

// POST /services/:id/execute may answer 202 with only a job_id; poll
// GET /jobs/:job_id until a terminal status before reading stdout/stderr.
// Bounded by a 600s deadline; a job whose output sits under a nested "result"
// object is flattened so stdout/stderr/exit_code read the same either way.
async Task<Dictionary<string, object>> AwaitServiceExecJobAsync(Dictionary<string, object> result, string publicKey, string secretKey)
{
    if (result.ContainsKey("stdout")) return result;
    var jobId = FirstString(result, "job_id");
    if (jobId == null) return UnwrapJobResult(result);
    var jobPath = $"/jobs/{ValidatePathSegment(jobId)}";
    int[] pollDelays = { 300, 450, 700, 900, 650, 1600, 2000 };
    int pollCount = 0;
    var deadline = DateTime.UtcNow.AddSeconds(600);
    while (true)
    {
        if (DateTime.UtcNow >= deadline)
            throw new TimeoutException($"Job {jobId} did not finish within 600s");
        await Task.Delay(pollDelays[Math.Min(pollCount, pollDelays.Length - 1)]);
        pollCount++;
        var job = await ApiRequestAsync(jobPath, HttpMethod.Get, null, publicKey, secretKey);
        var status = FirstString(job, "status");
        if (status == "completed" || status == "failed" || status == "timeout" || status == "cancelled")
            return UnwrapJobResult(job);
    }
}

// Merge a nested "result" object up to top level when "stdout" is absent.
static Dictionary<string, object> UnwrapJobResult(Dictionary<string, object> job)
{
    if (job.ContainsKey("stdout")) return job;
    if (!job.TryGetValue("result", out var inner) || inner is not JsonElement innerEl || innerEl.ValueKind != JsonValueKind.Object)
        return job;
    var merged = new Dictionary<string, object>(job);
    foreach (var prop in innerEl.EnumerateObject()) merged[prop.Name] = prop.Value.Clone();
    return merged;
}

// A server-returned artifact filename, or null when it is unsafe to join onto
// our output directory: null/empty, ".", "..", leading "-", any "/" or "\",
// NUL/control characters, rooted paths (Path.Combine would drop outDir) or
// longer than 255 characters.
static string? SafeArtifactFilename(string? name)
{
    if (string.IsNullOrEmpty(name) || name.Length > 255 || name == "." || name == ".." || name[0] == '-')
        return null;
    foreach (var c in name)
    {
        if (c == '/' || c == '\\' || c == '\0' || char.IsControl(c)) return null;
    }
    if (Path.IsPathRooted(name) || Path.GetFileName(name) != name) return null;
    return name;
}

// Replace the secret on the line whose first field is publicKey. Every other
// line, field, comment and the order stay as they are. Temp file (0600) + rename.
bool RewriteAccountsCsv(string path, string publicKey, string newSecret)
{
    var lines = File.ReadAllText(path).Split('\n');
    var changed = false;
    for (var j = 0; j < lines.Length; j++)
    {
        var stripped = lines[j].Trim();
        if (stripped.Length == 0 || stripped.StartsWith("#")) continue;
        var fields = lines[j].Split(',');
        if (fields.Length >= 2 && fields[0].Trim() == publicKey)
        {
            fields[1] = newSecret;
            lines[j] = string.Join(",", fields);
            changed = true;
            break;
        }
    }
    if (!changed) return false;
    try
    {
        // Random O_EXCL 0600 temp + atomic rename; symlinks refused.
        WritePrivateFile(path, string.Join("\n", lines));
    }
    catch (Exception writeEx) when (writeEx is IOException || writeEx is UnauthorizedAccessException)
    {
        // Our caller then prints the new secret so it is never lost.
        Console.Error.WriteLine($"{RED}Error: cannot update {path}: {writeEx.Message}{RESET}");
        return false;
    }
    return true;
}

// Signed POST; returns (status, json, raw body, Retry-After) for any status
// (non-2xx bodies included) so 402 / credit-403 / 429 can be surfaced via
// UnsandboxApiException.
async Task<(int Status, JsonElement Data, string Body, string? RetryAfter)> SignedPostRawAsync(string publicKey, string secretKey, string path, string body, string? otp, string? challenge)
{
    using var request = new HttpRequestMessage(HttpMethod.Post, path);
    request.Content = new StringContent(body, Encoding.UTF8, "application/json");
    request.Content.Headers.ContentType = new System.Net.Http.Headers.MediaTypeHeaderValue("application/json");
    var timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
    using var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey));
    var signature = Convert.ToHexString(hmac.ComputeHash(Encoding.UTF8.GetBytes($"{timestamp}:POST:{path.Split('?')[0]}:{body}"))).ToLowerInvariant();
    request.Headers.Add("Authorization", $"Bearer {publicKey}");
    request.Headers.Add("X-Timestamp", timestamp.ToString());
    request.Headers.Add("X-Signature", signature);
    if (otp != null)
    {
        request.Headers.Add("X-Sudo-OTP", otp);
        request.Headers.Add("X-Sudo-Challenge", challenge ?? "");
    }
    using var response = await httpClient.SendAsync(request);
    var text = await response.Content.ReadAsStringAsync();
    JsonElement data;
    try { data = JsonDocument.Parse(text).RootElement.Clone(); }
    catch { data = JsonDocument.Parse("{}").RootElement.Clone(); }
    if (data.ValueKind != JsonValueKind.Object) data = JsonDocument.Parse("{}").RootElement.Clone();
    return ((int)response.StatusCode, data, text, UnsandboxApiException.RetryAfterHeader(response));
}

// POST /keys/self/rotate-secret with body {}.
Task<(int Status, JsonElement Data, string Body, string? RetryAfter)> RotatePostAsync(string publicKey, string secretKey, string? otp, string? challenge) =>
    SignedPostRawAsync(publicKey, secretKey, "/keys/self/rotate-secret", "{}", otp, challenge);

string? JsonField(JsonElement data, string key) =>
    data.TryGetProperty(key, out var v) && v.ValueKind != JsonValueKind.Null ? (v.ValueKind == JsonValueKind.String ? v.GetString() : v.ToString()) : null;

// un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
async Task CmdKeyRotateAsync(Args args)
{
    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);
    if (string.IsNullOrEmpty(secretKey))
    {
        Console.Error.WriteLine($"{RED}Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set{RESET}");
        Environment.Exit(1);
    }
    var home = GetHomeDir();
    if (home == null)
    {
        Console.Error.WriteLine($"{RED}Error: HOME is not set; cannot store our rotation challenge{RESET}");
        Environment.Exit(2);
        return;
    }
    var unsandboxDir = Path.Combine(home, ".unsandbox");
    var hex = Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(publicKey))).ToLowerInvariant();
    var challengeFile = Path.Combine(unsandboxDir, $"rotate-{hex[..16]}.challenge");

    int status;
    JsonElement data;
    string rawBody;
    string? retryAfter;
    if (args.KeyOtp != null)
    {
        if (!File.Exists(challengeFile))
        {
            Console.Error.WriteLine("Error: no rotation in progress; run: un key --rotate");
            Environment.Exit(2);
        }
        if (new FileInfo(challengeFile).LinkTarget != null)
        {
            Console.Error.WriteLine($"{RED}Error: refusing to read symlinked challenge file {challengeFile}{RESET}");
            Environment.Exit(1);
        }
        var challenge = (await File.ReadAllTextAsync(challengeFile)).Trim();
        (status, data, rawBody, retryAfter) = await RotatePostAsync(publicKey, secretKey, args.KeyOtp.Trim(), challenge);
        // Keep our challenge on 400/401/403/429/5xx/0 so a mistyped OTP or a
        // rate limit can be retried; drop it once consumed or gone.
        if ((status >= 200 && status < 300) || status == 404 || status == 410)
            File.Delete(challengeFile);
    }
    else
    {
        (status, data, rawBody, retryAfter) = await RotatePostAsync(publicKey, secretKey, null, null);
        if (status == 428)
        {
            var challenge = JsonField(data, "challenge_id") ?? "";
            if (!Console.IsInputRedirected)
            {
                Console.Error.WriteLine("One-time code emailed to the key owner.");
                Console.Error.Write("Code: ");
                Console.Error.Flush();
                var code = (Console.ReadLine() ?? "").Trim();
                if (code.Length == 0)
                {
                    Console.Error.WriteLine("Error: cancelled");
                    Environment.Exit(1);
                }
                (status, data, rawBody, retryAfter) = await RotatePostAsync(publicKey, secretKey, code, challenge);
            }
            else
            {
                Directory.CreateDirectory(unsandboxDir);
                if (!OperatingSystem.IsWindows())
                    File.SetUnixFileMode(unsandboxDir, UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
                try
                {
                    WritePrivateFile(challengeFile, challenge);
                }
                catch (Exception writeEx) when (writeEx is IOException || writeEx is UnauthorizedAccessException)
                {
                    Console.Error.WriteLine($"{RED}Error: cannot save challenge to {challengeFile}: {writeEx.Message}{RESET}");
                    Environment.Exit(1);
                }
                Console.WriteLine("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE");
                return;
            }
        }
    }

    if (status != 200)
    {
        if (status == 403 && JsonField(data, "error") == "email_required")
        {
            Console.Error.WriteLine("Error: this key has no email; add one or use POST /keys/recover");
            Environment.Exit(3);
        }
        if (status == 401)
        {
            Console.Error.WriteLine("Error: authentication failed");
            Environment.Exit(3);
        }
        if (status == 402 || status == 403 || status == 429)
        {
            // 402 / credit-required 403 / 429: API message, top-up URL, retry hint
            var apiErr = new UnsandboxApiException(status, rawBody, retryAfter);
            if (status != 403 || apiErr.CreditRequired)
            {
                Console.Error.WriteLine($"{RED}Error: {apiErr.Message}{RESET}");
                Environment.Exit(4);
            }
        }
        Console.Error.WriteLine($"Error: {JsonField(data, "message") ?? JsonField(data, "error") ?? "HTTP " + status}");
        Environment.Exit(4);
    }
    var newSecret = JsonField(data, "secret");
    if (string.IsNullOrEmpty(newSecret))
    {
        Console.Error.WriteLine("Error: API returned no secret");
        Environment.Exit(4);
    }
    var csvPath = CredentialsCsvPath(args);
    if (csvPath != null && RewriteAccountsCsv(csvPath, publicKey, newSecret!))
    {
        Console.WriteLine($"Secret rotated. Updated {csvPath} (public key {publicKey}).");
    }
    else
    {
        Console.WriteLine($"New secret (shown once, store it now): {newSecret}");
        Console.WriteLine("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.");
    }
}

// {PORTAL_BASE}/buy-credit?key={percent-encoded public key}, or
// {PORTAL_BASE}/buy-credit when no key is known.
string BuyCreditUrl(string? publicKey) =>
    string.IsNullOrEmpty(publicKey)
        ? $"{PORTAL_BASE}/buy-credit"
        : $"{PORTAL_BASE}/buy-credit?key={Uri.EscapeDataString(publicKey)}";

// Only absolute http(s) URLs with no control or whitespace characters are
// handed to a browser launcher (a shell or ShellExecute would otherwise run
// files, file:// or custom protocol handlers, and spaces could split arguments).
bool IsSafeBrowserUrl(string url)
{
    if (string.IsNullOrEmpty(url)) return false;
    foreach (var ch in url)
        if (char.IsControl(ch) || char.IsWhiteSpace(ch)) return false;
    return Uri.TryCreate(url, UriKind.Absolute, out var u)
        && (u.Scheme == Uri.UriSchemeHttp || u.Scheme == Uri.UriSchemeHttps)
        && !string.IsNullOrEmpty(u.Host);
}

void OpenBrowser(string url)
{
    if (!IsSafeBrowserUrl(url))
    {
        Console.Error.WriteLine($"{RED}Error: refusing to open unsafe URL in browser{RESET}");
        return;
    }
    try
    {
        // argv-only launches: no shell ever sees the URL
        if (OperatingSystem.IsWindows())
            System.Diagnostics.Process.Start(new System.Diagnostics.ProcessStartInfo("rundll32") { ArgumentList = { "url.dll,FileProtocolHandler", url }, UseShellExecute = false });
        else if (OperatingSystem.IsLinux() || OperatingSystem.IsFreeBSD())
            System.Diagnostics.Process.Start(new System.Diagnostics.ProcessStartInfo("xdg-open") { ArgumentList = { url }, UseShellExecute = false });
        else if (OperatingSystem.IsMacOS())
            System.Diagnostics.Process.Start(new System.Diagnostics.ProcessStartInfo("open") { ArgumentList = { url }, UseShellExecute = false });
    }
    catch (Exception ex) { Console.Error.WriteLine($"{RED}Failed to open browser: {ex.Message}{RESET}"); }
}

void PrintServiceCronResult(string heading, Dictionary<string, object> result, bool asJson)
{
    if (asJson)
    {
        Console.WriteLine(JsonSerializer.Serialize(result));
        return;
    }
    Console.WriteLine($"{GREEN}{heading}{RESET}");
    if (result.TryGetValue("service_id", out var sidVal) && sidVal != null) Console.WriteLine($"Service ID: {sidVal}");
    else if (result.TryGetValue("id", out var idVal) && idVal != null) Console.WriteLine($"Service ID: {idVal}");
    if (result.TryGetValue("entries", out var entriesVal) && entriesVal is JsonElement entriesEl && entriesEl.ValueKind == JsonValueKind.Array)
    {
        var count = entriesEl.GetArrayLength();
        if (count == 0) Console.WriteLine("Entries: (none)");
        else
        {
            Console.WriteLine($"Entries ({count}):");
            foreach (var item in entriesEl.EnumerateArray())
            {
                if (item.ValueKind == JsonValueKind.Object)
                {
                    var sched = item.TryGetProperty("schedule", out var sp) ? sp.ToString() : "";
                    var cmd = item.TryGetProperty("command", out var cp) ? cp.ToString() : "";
                    Console.WriteLine($"  {sched}  {cmd}");
                }
                else
                {
                    Console.WriteLine($"  {item}");
                }
            }
        }
    }
    if (result.TryGetValue("next_run", out var nrVal) && nrVal != null) Console.WriteLine($"Next run: {nrVal}");
    if (result.TryGetValue("unattended_runs", out var urVal) && urVal != null) Console.WriteLine($"Unattended runs: {urVal}");
    if (result.TryGetValue("max_unattended", out var muVal) && muVal != null) Console.WriteLine($"Max unattended: {muVal}");
    if (result.TryGetValue("paused", out var pVal) && pVal != null) Console.WriteLine($"Paused: {pVal}");
    if (result.TryGetValue("status", out var stVal) && stVal != null) Console.WriteLine($"Status: {stVal}");
    if (result.TryGetValue("message", out var msgVal) && msgVal != null) Console.WriteLine($"Message: {msgVal}");
}

async Task CmdServiceAsync(Args args)
{
    int forkCronCount = 0;
    if (args.ServiceFork != null) forkCronCount++;
    if (args.ServiceCron != null) forkCronCount++;
    if (args.ServiceCronSet != null) forkCronCount++;
    if (args.ServiceCronSync != null) forkCronCount++;
    if (args.ServiceCronClear != null) forkCronCount++;
    if (forkCronCount > 1)
    {
        Console.Error.WriteLine($"{RED}Error: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive{RESET}");
        Environment.Exit(1);
    }

    int? parsedMaxUnattended = null;
    if (args.ServiceMaxUnattended != null)
    {
        if (args.ServiceCronSet == null && args.ServiceCronSync == null)
        {
            Console.Error.WriteLine($"{RED}Error: --max-unattended applies only to --cron-set or --cron-sync{RESET}");
            Environment.Exit(1);
        }
        var trimmedMax = args.ServiceMaxUnattended.Trim();
        if (!int.TryParse(trimmedMax, System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, out var maxVal)
            || maxVal < 1 || maxVal > 100)
        {
            Console.Error.WriteLine($"{RED}Error: --max-unattended must be an integer between 1 and 100{RESET}");
            Environment.Exit(1);
        }
        parsedMaxUnattended = maxVal;
    }

    if (args.ServiceNoStart && args.ServiceFork == null)
    {
        Console.Error.WriteLine($"{RED}Error: --no-start applies to --fork{RESET}");
        Environment.Exit(1);
    }

    if (args.ServiceCron != null || args.ServiceCronSet != null || args.ServiceCronSync != null || args.ServiceCronClear != null)
    {
        var targetId = args.ServiceCron ?? args.ServiceCronSet ?? args.ServiceCronSync ?? args.ServiceCronClear!;
        try
        {
            ValidatePathSegment(targetId);
            if (args.ServiceCronSet != null)
            {
                if (string.IsNullOrWhiteSpace(args.ServiceCronSchedule) || string.IsNullOrWhiteSpace(args.ServiceCronCommand))
                    throw new ArgumentException("Schedule and command are required");
            }
        }
        catch (ArgumentException ex)
        {
            Console.Error.WriteLine($"{RED}Error: {ex.Message}{RESET}");
            Environment.Exit(1);
        }
        var (cronPk, cronSk) = GetApiKeys(args.ApiKey, args.Account);
        if (args.ServiceCron != null)
        {
            var res = await UnsandboxAsync.ServiceCronGetAsync(args.ServiceCron, cronPk, cronSk);
            PrintServiceCronResult("Service cron", res, args.LanguagesJson);
        }
        else if (args.ServiceCronSet != null)
        {
            var res = await UnsandboxAsync.ServiceCronSetAsync(args.ServiceCronSet, args.ServiceCronSchedule!, args.ServiceCronCommand!, parsedMaxUnattended, cronPk, cronSk);
            PrintServiceCronResult("Service cron updated", res, args.LanguagesJson);
        }
        else if (args.ServiceCronSync != null)
        {
            var res = await UnsandboxAsync.ServiceCronSyncAsync(args.ServiceCronSync, parsedMaxUnattended, cronPk, cronSk);
            PrintServiceCronResult("Service cron synced", res, args.LanguagesJson);
        }
        else
        {
            var res = await UnsandboxAsync.ServiceCronClearAsync(args.ServiceCronClear!, cronPk, cronSk);
            PrintServiceCronResult("Service cron cleared", res, args.LanguagesJson);
        }
        return;
    }

    if (args.ServiceFork != null)
    {
        ValidatePathSegment(args.ServiceFork);
        if (args.ServicePorts != null)
        {
            UnsandboxAsync.ParsePorts(args.ServicePorts);
        }
        if (args.Network != null && args.Network != "zerotrust" && args.Network != "semitrusted")
        {
            Console.Error.WriteLine($"{RED}Error: --network must be zerotrust or semitrusted{RESET}");
            Environment.Exit(1);
        }
        var (forkPk, forkSk) = GetApiKeys(args.ApiKey, args.Account);
        var forkResult = await UnsandboxAsync.ServiceForkAsync(
            args.ServiceFork,
            args.ServiceName,
            args.ServicePorts,
            args.VcpuSpecified ? args.Vcpu : null,
            args.Network,
            args.ServiceNoStart ? false : null,
            forkPk,
            forkSk);
        if (args.LanguagesJson)
        {
            Console.WriteLine(JsonSerializer.Serialize(forkResult));
        }
        else
        {
            var newId = forkResult.TryGetValue("service_id", out var sidVal) ? sidVal?.ToString()
                : (forkResult.TryGetValue("id", out var idVal) ? idVal?.ToString() : "N/A");
            Console.WriteLine($"{GREEN}Service forked: {newId}{RESET}");
            if (forkResult.TryGetValue("name", out var nameVal)) Console.WriteLine($"Name: {nameVal}");
            if (forkResult.TryGetValue("forked_from", out var fromVal)) Console.WriteLine($"Forked from: {fromVal}");
            if (forkResult.TryGetValue("status", out var stVal)) Console.WriteLine($"Status: {stVal}");
            if (forkResult.TryGetValue("url", out var urlVal)) Console.WriteLine($"URL: {urlVal}");
        }
        return;
    }

    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

    if (!string.IsNullOrEmpty(args.EnvAction))
    {
        await CmdServiceEnvAsync(args, publicKey, secretKey);
        return;
    }

    if (args.ServiceList)
    {
        var result = await ApiRequestAsync("/services", HttpMethod.Get, null, publicKey, secretKey);
        if (result.TryGetValue("services", out var services) && services is JsonElement servicesEl)
        {
            var serviceList = servicesEl.EnumerateArray().ToList();
            if (serviceList.Count == 0) { Console.WriteLine("No services"); return; }
            Console.WriteLine($"{"ID",-20} {"Name",-15} {"Status",-10} {"Ports",-15} {"Domains"}");
            foreach (var s in serviceList)
            {
                var ports = s.TryGetProperty("ports", out var p) ? string.Join(",", p.EnumerateArray().Select(x => x.GetInt32())) : "";
                var domains = (s.TryGetProperty("custom_domains", out var d) && d.ValueKind == JsonValueKind.Array) || (s.TryGetProperty("domains", out d) && d.ValueKind == JsonValueKind.Array) ? string.Join(",", d.EnumerateArray().Select(x => x.GetString())) : "";
                Console.WriteLine($"{GetStr(s, "id"),-20} {GetStr(s, "name"),-15} {GetStr(s, "status"),-10} {ports,-15} {domains}");
            }
        }
        return;
    }

    if (args.ServiceInfo != null)
    {
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceInfo)}", HttpMethod.Get, null, publicKey, secretKey);
        Console.WriteLine(JsonSerializer.Serialize(result, new JsonSerializerOptions { WriteIndented = true }));
        return;
    }

    if (args.ServiceLogs != null)
    {
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceLogs)}/logs?all=true", HttpMethod.Get, null, publicKey, secretKey);
        if ((result.TryGetValue("log", out var logs) || result.TryGetValue("logs", out logs)) && logs is JsonElement logsEl) Console.WriteLine(logsEl.GetString());
        return;
    }

    if (args.ServiceTail != null)
    {
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceTail)}/logs", HttpMethod.Get, null, publicKey, secretKey);
        if ((result.TryGetValue("log", out var logs) || result.TryGetValue("logs", out logs)) && logs is JsonElement logsEl) Console.WriteLine(logsEl.GetString());
        return;
    }

    if (args.ServiceSleep != null)
    {
        await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceSleep)}/freeze", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service frozen: {args.ServiceSleep}{RESET}");
        return;
    }

    if (args.ServiceWake != null)
    {
        await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceWake)}/unfreeze", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service unfreezing: {args.ServiceWake}{RESET}");
        return;
    }

    if (args.ServiceUnfreezeOnDemand != null)
    {
        var payload = new Dictionary<string, object> { ["unfreeze_on_demand"] = args.ServiceUnfreezeOnDemandEnabled };
        await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceUnfreezeOnDemand)}", new HttpMethod("PATCH"), payload, publicKey, secretKey);
        string status = args.ServiceUnfreezeOnDemandEnabled ? "enabled" : "disabled";
        Console.WriteLine($"{GREEN}Unfreeze-on-demand {status} for service: {args.ServiceUnfreezeOnDemand}{RESET}");
        return;
    }

    if (args.ServiceShowFreezePage != null)
    {
        var payload = new Dictionary<string, object> { ["show_freeze_page"] = args.ServiceShowFreezePageEnabled };
        await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceShowFreezePage)}", new HttpMethod("PATCH"), payload, publicKey, secretKey);
        string status = args.ServiceShowFreezePageEnabled ? "enabled" : "disabled";
        Console.WriteLine($"{GREEN}Show-freeze-page {status} for service: {args.ServiceShowFreezePage}{RESET}");
        return;
    }

    if (args.ServiceDestroy != null)
    {
        await ApiRequestWithSudoAsync($"/services/{ValidatePathSegment(args.ServiceDestroy)}", HttpMethod.Delete, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service destroyed: {args.ServiceDestroy}{RESET}");
        return;
    }

    if (args.ServiceLock != null)
    {
        await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceLock)}/lock", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service locked: {args.ServiceLock}{RESET}");
        return;
    }

    if (args.ServiceUnlock != null)
    {
        await ApiRequestWithSudoAsync($"/services/{ValidatePathSegment(args.ServiceUnlock)}/unlock", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service unlocked: {args.ServiceUnlock}{RESET}");
        return;
    }

    if (args.ServiceResize != null)
    {
        if (args.Vcpu <= 0)
        {
            Console.Error.WriteLine($"{RED}Error: --resize requires --vcpu N{RESET}");
            Environment.Exit(1);
        }
        var payload = new Dictionary<string, object> { ["vcpu"] = args.Vcpu };

        // PATCH /services/:id with {"vcpu": N} (there is no /resize route)
        await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceResize)}", new HttpMethod("PATCH"), payload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service resized: {args.ServiceResize}{RESET}");
        return;
    }

    if (args.ServiceAddDomain != null || args.ServiceRemoveDomain != null || args.ServiceSetDomains != null)
    {
        var targetId = args.ServiceAddDomain ?? args.ServiceRemoveDomain ?? args.ServiceSetDomains!;
        var flag = args.ServiceAddDomain != null ? "--add-domain"
            : (args.ServiceRemoveDomain != null ? "--remove-domain" : "--set-domains");
        var action = args.ServiceAddDomain != null ? "add"
            : (args.ServiceRemoveDomain != null ? "remove" : "custom_domains");
        if (args.ServiceDomains == null)
        {
            Console.Error.WriteLine($"{RED}Error: --domains required with {flag}{RESET}");
            Environment.Exit(1);
        }
        var domainList = args.ServiceDomains.Split(',').Select(d => d.Trim()).Where(d => d.Length > 0).ToList();
        if (action != "custom_domains" && domainList.Count == 0)
        {
            Console.Error.WriteLine($"{RED}Error: --domains requires at least one domain with {flag}{RESET}");
            Environment.Exit(1);
        }
        var payload = new Dictionary<string, object> { [action] = domainList };
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(targetId)}/domains", HttpMethod.Put, payload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service domains updated: {targetId}{RESET}");
        Console.WriteLine(JsonSerializer.Serialize(result, new JsonSerializerOptions { WriteIndented = true }));
        return;
    }

    if (args.ServiceRedeploy != null)
    {
        var payload = new Dictionary<string, object>();
        if (args.ServiceBootstrap != null)
            payload["bootstrap"] = args.ServiceBootstrap;
        if (args.ServiceBootstrapFile != null)
        {
            if (!File.Exists(args.ServiceBootstrapFile))
            {
                Console.Error.WriteLine($"{RED}Error: Bootstrap file not found: {args.ServiceBootstrapFile}{RESET}");
                Environment.Exit(1);
            }
            try
            {
                payload["bootstrap_content"] = File.ReadAllText(args.ServiceBootstrapFile, Encoding.UTF8);
            }
            catch (Exception ex)
            {
                Console.Error.WriteLine($"{RED}Error: cannot read bootstrap file {args.ServiceBootstrapFile}: {ex.Message}{RESET}");
                Environment.Exit(1);
            }
        }
        if (args.Files.Count > 0 || args.FilePaths.Count > 0)
        {
            payload["input_files"] = await BuildInputFilesAsync(args.Files, args.FilePaths);
        }
        await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceRedeploy)}/redeploy", HttpMethod.Post, payload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Service redeploying: {args.ServiceRedeploy}{RESET}");
        return;
    }

    if (args.ServiceSnapshot != null)
    {
        var payload = new Dictionary<string, object>();
        if (args.SnapshotName != null) payload["name"] = args.SnapshotName;
        if (args.SnapshotHot) payload["hot"] = true;

        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceSnapshot)}/snapshot", HttpMethod.Post, payload, publicKey, secretKey);
        var id = result.TryGetValue("id", out var idObj) && idObj is JsonElement idEl ? idEl.GetString() : "unknown";
        Console.WriteLine($"{GREEN}Snapshot created: {id}{RESET}");
        return;
    }

    if (args.ServiceExecute != null)
    {
        var payload = new Dictionary<string, object> { ["command"] = args.ServiceCommand ?? "" };
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceExecute)}/execute", HttpMethod.Post, payload, publicKey, secretKey);
        result = await AwaitServiceExecJobAsync(result, publicKey, secretKey);
        if (result.TryGetValue("stdout", out var stdout) && stdout is JsonElement stdoutEl) Console.Write($"{BLUE}{stdoutEl.GetString()}{RESET}");
        if (result.TryGetValue("stderr", out var stderr) && stderr is JsonElement stderrEl) Console.Error.Write($"{RED}{stderrEl.GetString()}{RESET}");
        var svcExit = 0;
        if (result.TryGetValue("exit_code", out var svcEc) && svcEc is JsonElement svcEcEl && svcEcEl.ValueKind == JsonValueKind.Number)
        {
            svcExit = svcEcEl.TryGetInt32(out var svcRc) ? svcRc : 1;
        }
        string? svcStatus = null;
        if (result.TryGetValue("status", out var svcSt) && svcSt is JsonElement svcStEl && svcStEl.ValueKind == JsonValueKind.String)
        {
            svcStatus = svcStEl.GetString();
        }
        else if (result.TryGetValue("result", out var svcNested) && svcNested is JsonElement svcNestedEl && svcNestedEl.ValueKind == JsonValueKind.Object
            && svcNestedEl.TryGetProperty("status", out var svcNestedSt) && svcNestedSt.ValueKind == JsonValueKind.String)
        {
            svcStatus = svcNestedSt.GetString();
        }
        if (svcExit == 0 && (svcStatus == "failed" || svcStatus == "timeout" || svcStatus == "cancelled"))
        {
            Console.Error.WriteLine($"{RED}Error: service execute job {svcStatus}{RESET}");
            svcExit = 1;
        }
        if (svcExit != 0)
        {
            int clamped = (svcExit >= 1 && svcExit <= 255) ? svcExit : 1;
            Environment.Exit(clamped);
        }
        return;
    }

    if (args.ServiceDumpBootstrap != null)
    {
        Console.Error.WriteLine($"Fetching bootstrap script from {args.ServiceDumpBootstrap}...");
        var payload = new Dictionary<string, object> { ["command"] = "cat /tmp/bootstrap.sh" };
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(args.ServiceDumpBootstrap)}/execute", HttpMethod.Post, payload, publicKey, secretKey);
        result = await AwaitServiceExecJobAsync(result, publicKey, secretKey);
        var bootstrap = result.TryGetValue("stdout", out var bs) && bs is JsonElement bsEl ? bsEl.GetString() : null;
        if (!string.IsNullOrEmpty(bootstrap))
        {
            if (args.ServiceDumpFile != null)
            {
                try
                {
                    // Random O_EXCL 0600 temp + atomic rename; symlinks refused.
                    WritePrivateFile(args.ServiceDumpFile, bootstrap);
                }
                catch (Exception writeEx) when (writeEx is IOException || writeEx is UnauthorizedAccessException)
                {
                    Console.Error.WriteLine($"{RED}Error: cannot write {args.ServiceDumpFile}: {writeEx.Message}{RESET}");
                    Environment.Exit(1);
                }
                Console.WriteLine($"Bootstrap saved to {args.ServiceDumpFile}");
            }
            else Console.Write(bootstrap);
        }
        else
        {
            Console.Error.WriteLine($"{RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file){RESET}");
            Environment.Exit(1);
        }
        return;
    }

    if (args.ServiceName != null)
    {
        var payload = new Dictionary<string, object> { ["name"] = args.ServiceName };
        if (args.ServicePorts != null)
            payload["ports"] = UnsandboxAsync.ParsePorts(args.ServicePorts);
        if (args.ServiceDomains != null)
            payload["custom_domains"] = args.ServiceDomains.Split(',').Select(d => d.Trim()).Where(d => d.Length > 0).ToList();
        if (args.ServiceType != null) payload["service_type"] = args.ServiceType;
        if (args.ServiceBootstrap != null) payload["bootstrap"] = args.ServiceBootstrap;
        else if (args.ServiceBootstrapFile != null) payload["bootstrap"] = File.ReadAllText(args.ServiceBootstrapFile);
        if (args.Network != null) payload["network_mode"] = args.Network;
        if (args.Os != null) payload["os"] = args.Os;
        if (args.Vcpu > 0) payload["vcpu"] = args.Vcpu;
        if (args.ServiceCreateUnfreezeOnDemand) payload["unfreeze_on_demand"] = true;
        if (args.Files.Count > 0 || args.FilePaths.Count > 0)
        {
            payload["input_files"] = await BuildInputFilesAsync(args.Files, args.FilePaths);
        }

        var result = await ApiRequestAsync("/services", HttpMethod.Post, payload, publicKey, secretKey);
        var serviceId = FirstString(result, "service_id", "id");
        Console.WriteLine($"{GREEN}Service created: {serviceId}{RESET}");
        var svcName = FirstString(result, "name");
        if (svcName != null) Console.WriteLine($"Name: {svcName}");
        var svcUrl = FirstString(result, "url");
        if (svcUrl != null) Console.WriteLine($"URL: {svcUrl}");

        if (!string.IsNullOrEmpty(serviceId) && (args.Env.Count > 0 || !string.IsNullOrEmpty(args.EnvFile)))
        {
            var envContent = BuildEnvContent(args.Env, args.EnvFile);
            if (!string.IsNullOrEmpty(envContent))
            {
                if (await ServiceEnvSetAsync(serviceId, envContent, publicKey, secretKey))
                    Console.WriteLine($"{GREEN}Vault configured with environment variables{RESET}");
                else
                    Console.Error.WriteLine($"{YELLOW}Warning: Failed to set vault{RESET}");
            }
        }
        return;
    }

    Console.Error.WriteLine($"{RED}Error: Specify --name to create a service, or use --list, --info, etc.{RESET}");
    Environment.Exit(1);
}

async Task CmdServiceEnvAsync(Args args, string publicKey, string secretKey)
{
    var action = args.EnvAction;
    var target = args.EnvTarget;

    if (action == "status")
    {
        if (string.IsNullOrEmpty(target)) { Console.Error.WriteLine($"{RED}Error: service env status requires service ID{RESET}"); Environment.Exit(1); }
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(target)}/env", HttpMethod.Get, null, publicKey, secretKey);
        if (result.TryGetValue("has_vault", out var hv) && hv is JsonElement hvEl && hvEl.GetBoolean())
        {
            Console.WriteLine($"{GREEN}Vault: configured{RESET}");
            if (result.TryGetValue("env_count", out var ec) && ec is JsonElement ecEl) Console.WriteLine($"Variables: {ecEl.GetInt32()}");
            if (result.TryGetValue("updated_at", out var ua) && ua is JsonElement uaEl) Console.WriteLine($"Updated: {uaEl.GetString()}");
        }
        else Console.WriteLine($"{YELLOW}Vault: not configured{RESET}");
    }
    else if (action == "set")
    {
        if (string.IsNullOrEmpty(target)) { Console.Error.WriteLine($"{RED}Error: service env set requires service ID{RESET}"); Environment.Exit(1); }
        if (args.Env.Count == 0 && string.IsNullOrEmpty(args.EnvFile)) { Console.Error.WriteLine($"{RED}Error: service env set requires -e or --env-file{RESET}"); Environment.Exit(1); }
        var envContent = BuildEnvContent(args.Env, args.EnvFile);
        if (await ServiceEnvSetAsync(target, envContent, publicKey, secretKey))
            Console.WriteLine($"{GREEN}Vault updated for service {target}{RESET}");
        else { Console.Error.WriteLine($"{RED}Error: Failed to update vault{RESET}"); Environment.Exit(1); }
    }
    else if (action == "export")
    {
        if (string.IsNullOrEmpty(target)) { Console.Error.WriteLine($"{RED}Error: service env export requires service ID{RESET}"); Environment.Exit(1); }
        var result = await ApiRequestAsync($"/services/{ValidatePathSegment(target)}/env/export", HttpMethod.Post, null, publicKey, secretKey);
        if ((result.TryGetValue("env", out var content) || result.TryGetValue("content", out content)) && content is JsonElement contentEl) Console.Write(contentEl.GetString());
    }
    else if (action == "delete")
    {
        if (string.IsNullOrEmpty(target)) { Console.Error.WriteLine($"{RED}Error: service env delete requires service ID{RESET}"); Environment.Exit(1); }
        await ApiRequestAsync($"/services/{ValidatePathSegment(target)}/env", HttpMethod.Delete, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Vault deleted for service {target}{RESET}");
    }
}

async Task CmdSnapshotAsync(Args args)
{
    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

    if (args.SnapshotList)
    {
        var result = await ApiRequestAsync("/snapshots", HttpMethod.Get, null, publicKey, secretKey);
        if (result.TryGetValue("snapshots", out var snapshots) && snapshots is JsonElement snapshotsEl)
        {
            var snapshotList = snapshotsEl.EnumerateArray().ToList();
            if (snapshotList.Count == 0) { Console.WriteLine("No snapshots"); return; }
            Console.WriteLine($"{"ID",-40} {"Name",-20} {"Type",-10} {"Status",-10} {"Created"}");
            foreach (var s in snapshotList)
            {
                Console.WriteLine($"{GetStr(s, "id"),-40} {GetStr(s, "name"),-20} {GetStr(s, "source_type"),-10} {GetStr(s, "status"),-10} {GetStr(s, "created_at")}");
            }
        }
        return;
    }

    if (args.SnapshotInfo != null)
    {
        var result = await ApiRequestAsync($"/snapshots/{ValidatePathSegment(args.SnapshotInfo)}", HttpMethod.Get, null, publicKey, secretKey);
        Console.WriteLine(JsonSerializer.Serialize(result, new JsonSerializerOptions { WriteIndented = true }));
        return;
    }

    if (args.SnapshotDelete != null)
    {
        await ApiRequestWithSudoAsync($"/snapshots/{ValidatePathSegment(args.SnapshotDelete)}", HttpMethod.Delete, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Snapshot deleted: {args.SnapshotDelete}{RESET}");
        return;
    }

    if (args.SnapshotLock != null)
    {
        await ApiRequestAsync($"/snapshots/{ValidatePathSegment(args.SnapshotLock)}/lock", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Snapshot locked: {args.SnapshotLock}{RESET}");
        return;
    }

    if (args.SnapshotUnlock != null)
    {
        await ApiRequestWithSudoAsync($"/snapshots/{ValidatePathSegment(args.SnapshotUnlock)}/unlock", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Snapshot unlocked: {args.SnapshotUnlock}{RESET}");
        return;
    }

    if (args.SnapshotRestore != null)
    {
        var result = await ApiRequestAsync($"/snapshots/{ValidatePathSegment(args.SnapshotRestore)}/restore", HttpMethod.Post, null, publicKey, secretKey);
        var id = FirstString(result, "service_id", "session_id", "id") ?? "unknown";
        Console.WriteLine($"{GREEN}Restored from snapshot: {id}{RESET}");
        return;
    }

    if (args.SnapshotClone != null)
    {
        var payload = new Dictionary<string, object> { ["type"] = args.SnapshotCloneType ?? "session" };
        if (args.ServiceName != null) payload["name"] = args.ServiceName;
        if (args.SessionShell != null) payload["shell"] = args.SessionShell;
        if (args.ServicePorts != null) payload["ports"] = UnsandboxAsync.ParsePorts(args.ServicePorts);
        if (args.Network != null) payload["network_mode"] = args.Network;

        var result = await ApiRequestAsync($"/snapshots/{ValidatePathSegment(args.SnapshotClone)}/clone", HttpMethod.Post, payload, publicKey, secretKey);
        var id = FirstString(result, "service_id", "session_id", "id") ?? "unknown";
        Console.WriteLine($"{GREEN}Cloned to {args.SnapshotCloneType ?? "session"}: {id}{RESET}");
        return;
    }

    Console.Error.WriteLine($"{RED}Error: Use --list, --info, --delete, --lock, --unlock, --restore, or --clone{RESET}");
    Environment.Exit(1);
}

async Task CmdImageAsync(Args args)
{
    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

    if (args.ImageList || args.ImageFilter != null)
    {
        if (args.ImageFilter != null && args.ImageFilter != "owned" && args.ImageFilter != "shared" && args.ImageFilter != "public")
        {
            Console.Error.WriteLine($"{RED}Error: invalid image filter '{args.ImageFilter}' (use owned, shared, or public){RESET}");
            Environment.Exit(1);
        }
        var listPath = args.ImageFilter != null ? $"/images/{args.ImageFilter}" : "/images";
        var result = await ApiRequestAsync(listPath, HttpMethod.Get, null, publicKey, secretKey);
        if (result.TryGetValue("images", out var images) && images is JsonElement imagesEl)
        {
            var imageList = imagesEl.EnumerateArray().ToList();
            if (imageList.Count == 0) { Console.WriteLine("No images"); return; }
            Console.WriteLine($"{"ID",-40} {"Name",-20} {"Visibility",-12} {"Status",-10} {"Created"}");
            foreach (var img in imageList)
            {
                Console.WriteLine($"{GetStr(img, "id"),-40} {GetStr(img, "name"),-20} {GetStr(img, "visibility"),-12} {GetStr(img, "status"),-10} {GetStr(img, "created_at")}");
            }
        }
        return;
    }

    if (args.ImageInfo != null)
    {
        var result = await ApiRequestAsync($"/images/{ValidatePathSegment(args.ImageInfo)}", HttpMethod.Get, null, publicKey, secretKey);
        Console.WriteLine(JsonSerializer.Serialize(result, new JsonSerializerOptions { WriteIndented = true }));
        return;
    }

    if (args.ImageDelete != null)
    {
        await ApiRequestWithSudoAsync($"/images/{ValidatePathSegment(args.ImageDelete)}", HttpMethod.Delete, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Image deleted: {args.ImageDelete}{RESET}");
        return;
    }

    if (args.ImageLock != null)
    {
        await ApiRequestAsync($"/images/{ValidatePathSegment(args.ImageLock)}/lock", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Image locked: {args.ImageLock}{RESET}");
        return;
    }

    if (args.ImageUnlock != null)
    {
        await ApiRequestWithSudoAsync($"/images/{ValidatePathSegment(args.ImageUnlock)}/unlock", HttpMethod.Post, null, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Image unlocked: {args.ImageUnlock}{RESET}");
        return;
    }

    if (args.ImagePublish != null)
    {
        var payload = new Dictionary<string, object> { ["source_id"] = args.ImagePublish };
        if (args.ImageSourceType != null) payload["source_type"] = args.ImageSourceType;
        if (args.ServiceName != null) payload["name"] = args.ServiceName;
        if (!string.IsNullOrEmpty(args.ImageDescription)) payload["description"] = args.ImageDescription;

        var result = await ApiRequestAsync("/images", HttpMethod.Post, payload, publicKey, secretKey);
        var id = FirstString(result, "job_id", "id", "image_id") ?? "unknown";
        Console.WriteLine($"{GREEN}Image published: {id}{RESET}");
        return;
    }

    if (args.ImageVisibility != null)
    {
        var payload = new Dictionary<string, object> { ["visibility"] = args.ImageVisibilityMode ?? "private" };
        await ApiRequestAsync($"/images/{ValidatePathSegment(args.ImageVisibility)}/visibility", HttpMethod.Post, payload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Image visibility set to {args.ImageVisibilityMode}: {args.ImageVisibility}{RESET}");
        return;
    }

    if (args.ImageGrant != null || args.ImageRevoke != null)
    {
        var action = args.ImageGrant != null ? "grant" : "revoke";
        var imageId = args.ImageGrant ?? args.ImageRevoke!;
        var payload = new Dictionary<string, object> { ["api_key"] = args.ImageAccessKey! };
        await ApiRequestAsync($"/images/{ValidatePathSegment(imageId)}/{action}", HttpMethod.Post, payload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Access {(action == "grant" ? "granted" : "revoked")} for image {imageId}{RESET}");
        return;
    }

    if (args.ImageTrusted != null)
    {
        var result = await ApiRequestAsync($"/images/{ValidatePathSegment(args.ImageTrusted)}/trusted", HttpMethod.Get, null, publicKey, secretKey);
        object? keysObj = null;
        if (!result.TryGetValue("trusted_keys", out keysObj)) result.TryGetValue("trusted", out keysObj);
        var count = 0;
        if (keysObj is JsonElement keysEl && keysEl.ValueKind == JsonValueKind.Array)
        {
            foreach (var k in keysEl.EnumerateArray())
            {
                Console.WriteLine(k.ValueKind == JsonValueKind.String ? k.GetString()
                    : k.ValueKind == JsonValueKind.Object && k.TryGetProperty("api_key", out var ak) ? ak.ToString()
                    : k.GetRawText());
                count++;
            }
        }
        if (count == 0) Console.WriteLine("No trusted keys");
        return;
    }

    if (args.ImageTransfer != null)
    {
        var payload = new Dictionary<string, object> { ["to_api_key"] = args.ImageAccessKey! };
        await ApiRequestWithSudoAsync($"/images/{ValidatePathSegment(args.ImageTransfer)}/transfer", HttpMethod.Post, payload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Image {args.ImageTransfer} transferred{RESET}");
        return;
    }

    if (args.ImageSpawn != null)
    {
        var payload = new Dictionary<string, object>();
        if (args.ServiceName != null) payload["name"] = args.ServiceName;
        if (args.ServicePorts != null) payload["ports"] = UnsandboxAsync.ParsePorts(args.ServicePorts);
        if (args.Network != null) payload["network_mode"] = args.Network;

        var result = await ApiRequestAsync($"/images/{ValidatePathSegment(args.ImageSpawn)}/spawn", HttpMethod.Post, payload, publicKey, secretKey);
        var id = FirstString(result, "service_id", "id") ?? "unknown";
        Console.WriteLine($"{GREEN}Service spawned: {id}{RESET}");
        if (result.TryGetValue("url", out var url) && url is JsonElement urlEl) Console.WriteLine($"URL: {urlEl.GetString()}");
        return;
    }

    if (args.ImageClone != null)
    {
        var payload = new Dictionary<string, object>();
        if (args.ServiceName != null) payload["name"] = args.ServiceName;

        var result = await ApiRequestAsync($"/images/{ValidatePathSegment(args.ImageClone)}/clone", HttpMethod.Post, payload, publicKey, secretKey);
        var id = result.TryGetValue("id", out var idObj) && idObj is JsonElement idEl ? idEl.GetString() : "unknown";
        Console.WriteLine($"{GREEN}Image cloned: {id}{RESET}");
        return;
    }

    Console.Error.WriteLine($"{RED}Error: Use --list, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --owned, --shared, --public, --grant, --revoke, --trusted, or --transfer{RESET}");
    Environment.Exit(1);
}

async Task CmdLanguagesAsync(Args args)
{
    var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

    // Check cache first
    // No HOME/USERPROFILE: skip our cache entirely (never fall back to CWD).
    var cacheHome = GetHomeDir();
    var cacheDir = cacheHome == null ? null : Path.Combine(cacheHome, ".unsandbox");
    var cachePath = cacheDir == null ? null : Path.Combine(cacheDir, "languages.json");
    var cacheMaxAge = TimeSpan.FromHours(1);

    List<string>? languages = null;

    if (cachePath != null && !IsSymlinkPath(cachePath) && File.Exists(cachePath))
    {
        var cacheAge = DateTime.UtcNow - File.GetLastWriteTimeUtc(cachePath);
        if (cacheAge < cacheMaxAge)
        {
            try
            {
                var cacheContent = await File.ReadAllTextAsync(cachePath);
                languages = JsonSerializer.Deserialize<List<string>>(cacheContent);
            }
            catch { /* Cache corrupted, fetch fresh */ }
        }
    }

    if (languages == null)
    {
        var result = await ApiRequestAsync("/languages", HttpMethod.Get, null, publicKey, secretKey);
        if (result.TryGetValue("languages", out var langsObj) && langsObj is JsonElement langsEl)
        {
            languages = langsEl.EnumerateArray().Select(l => l.GetString() ?? "").Where(l => !string.IsNullOrEmpty(l)).ToList();

            // Save to cache
            try
            {
                if (cacheDir != null && cachePath != null)
                {
                    if (!Directory.Exists(cacheDir))
                    {
                        if (OperatingSystem.IsWindows()) Directory.CreateDirectory(cacheDir);
                        else Directory.CreateDirectory(cacheDir, UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
                    }
                    // Random O_EXCL 0600 temp + atomic rename; symlinks refused.
                    WritePrivateFile(cachePath, JsonSerializer.Serialize(languages));
                }
            }
            catch { /* Cache write failed, continue anyway */ }
        }
        else
        {
            Console.Error.WriteLine($"{RED}Error: Failed to fetch languages{RESET}");
            Environment.Exit(1);
            return;
        }
    }

    if (args.LanguagesJson)
    {
        Console.WriteLine(JsonSerializer.Serialize(languages));
    }
    else
    {
        foreach (var lang in languages)
        {
            Console.WriteLine(lang);
        }
    }
}

async Task<Dictionary<string, object>> ApiRequestAsync(string endpoint, HttpMethod method, Dictionary<string, object>? data, string publicKey, string secretKey, string? sudoOtp = null, string? sudoChallengeId = null)
{
    var body = data != null ? JsonSerializer.Serialize(data, jsonOptions) : "";

    using var request = new HttpRequestMessage(method, endpoint);
    if (data != null) request.Content = new StringContent(body, Encoding.UTF8, "application/json");

    // HMAC Authentication
    if (!string.IsNullOrEmpty(secretKey))
    {
        var timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        // Server verifies HMAC against our path without its query string
        var message = $"{timestamp}:{method.Method}:{endpoint.Split('?')[0]}:{body}";
        using var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey));
        var signature = Convert.ToHexString(hmac.ComputeHash(Encoding.UTF8.GetBytes(message))).ToLowerInvariant();
        request.Headers.Add("Authorization", $"Bearer {publicKey}");
        request.Headers.Add("X-Timestamp", timestamp.ToString());
        request.Headers.Add("X-Signature", signature);
    }
    else
    {
        request.Headers.Add("Authorization", $"Bearer {publicKey}");
    }

    // Add sudo OTP headers if provided
    if (!string.IsNullOrEmpty(sudoOtp))
        request.Headers.Add("X-Sudo-OTP", sudoOtp);
    if (!string.IsNullOrEmpty(sudoChallengeId))
        request.Headers.Add("X-Sudo-Challenge", sudoChallengeId);

    var response = await httpClient.SendAsync(request);
    var responseBody = await response.Content.ReadAsStringAsync();

    if (!response.IsSuccessStatusCode)
    {
        if (responseBody.Contains("timestamp") && ((int)response.StatusCode == 401 || responseBody.ToLower().Contains("expired")))
        {
            Console.Error.WriteLine($"{RED}Error: Request timestamp expired (must be within 5 minutes of server time){RESET}");
            Console.Error.WriteLine($"{YELLOW}Your computer's clock may have drifted.{RESET}");
            Environment.Exit(1);
        }
        throw UnsandboxApiException.FromResponse(response, responseBody);
    }

    if (string.IsNullOrWhiteSpace(responseBody)) return new Dictionary<string, object>();

    try
    {
        var doc = JsonDocument.Parse(responseBody);
        return doc.RootElement.EnumerateObject().ToDictionary(p => p.Name, p => (object)p.Value.Clone());
    }
    catch
    {
        return new Dictionary<string, object> { ["raw"] = responseBody };
    }
}

// Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
async Task<Dictionary<string, object>> HandleSudoChallengeAsync(string responseBody, string endpoint, HttpMethod method, Dictionary<string, object>? data, string publicKey, string secretKey)
{
    string? challengeId = null;
    try
    {
        var doc = JsonDocument.Parse(responseBody);
        if (doc.RootElement.TryGetProperty("challenge_id", out var cid))
            challengeId = cid.GetString();
    }
    catch { }

    Console.Error.WriteLine($"{YELLOW}Confirmation required. Check your email for a one-time code.{RESET}");
    Console.Error.Write("Enter OTP: ");

    var otp = Console.ReadLine()?.Trim();
    if (string.IsNullOrEmpty(otp))
        throw new Exception("Operation cancelled");

    return await ApiRequestAsync(endpoint, method, data, publicKey, secretKey, otp, challengeId);
}

// Wrapper for destructive operations that may require 428 sudo OTP
async Task<Dictionary<string, object>> ApiRequestWithSudoAsync(string endpoint, HttpMethod method, Dictionary<string, object>? data, string publicKey, string secretKey)
{
    try
    {
        return await ApiRequestAsync(endpoint, method, data, publicKey, secretKey);
    }
    catch (UnsandboxApiException ex) when (ex.StatusCode == 428)
    {
        return await HandleSudoChallengeAsync(ex.ResponseBody, endpoint, method, data, publicKey, secretKey);
    }
}

async Task<bool> ServiceEnvSetAsync(string serviceId, string envContent, string publicKey, string secretKey)
{
    if (envContent.Length > 65536) { Console.Error.WriteLine($"{RED}Error: Env content exceeds maximum size of 64KB{RESET}"); return false; }

    try
    {
        using var request = new HttpRequestMessage(HttpMethod.Put, $"/services/{ValidatePathSegment(serviceId)}/env");
        request.Content = new StringContent(envContent, Encoding.UTF8, "text/plain");

        var timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        var message = $"{timestamp}:PUT:/services/{serviceId}/env:{envContent}";
        using var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey));
        var signature = Convert.ToHexString(hmac.ComputeHash(Encoding.UTF8.GetBytes(message))).ToLowerInvariant();
        request.Headers.Add("Authorization", $"Bearer {publicKey}");
        request.Headers.Add("X-Timestamp", timestamp.ToString());
        request.Headers.Add("X-Signature", signature);

        var response = await httpClient.SendAsync(request);
        return response.IsSuccessStatusCode;
    }
    catch { return false; }
}

(string, string) LoadAccountsCSV(string path, int index)
{
    if (!File.Exists(path)) return (null!, null!);
    var row = 0;
    foreach (var rawLine in File.ReadAllLines(path))
    {
        var line = rawLine.Trim();
        if (line.Length == 0 || line.StartsWith("#")) continue;
        if (row == index)
        {
            var parts = line.Split(',');
            if (parts.Length >= 2)
                return (parts[0].Trim(), parts[1].Trim());
        }
        row++;
    }
    return (null!, null!);
}

(string, string) GetApiKeys(string? argsKey, int accountIndex = -1)
{
    // Tier 2: --account N → accounts.csv row N (bypasses env vars)
    if (accountIndex >= 0)
    {
        var home = GetHomeDir();
        if (home != null)
        {
            var (pk1, sk1) = LoadAccountsCSV(Path.Combine(home, ".unsandbox", "accounts.csv"), accountIndex);
            if (!string.IsNullOrEmpty(pk1) && !string.IsNullOrEmpty(sk1)) return (pk1, sk1);
        }
        var (pk2, sk2) = LoadAccountsCSV("accounts.csv", accountIndex);
        if (!string.IsNullOrEmpty(pk2) && !string.IsNullOrEmpty(sk2)) return (pk2, sk2);
        Console.Error.WriteLine($"{RED}Error: No account at index {accountIndex} in accounts.csv{RESET}");
        Environment.Exit(1);
    }

    // Tier 3: environment variables
    var publicKey = Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY");
    var secretKey = Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY");
    if (!string.IsNullOrEmpty(publicKey) && !string.IsNullOrEmpty(secretKey))
        return (publicKey, secretKey);

    // Tier 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
    var defaultIdx = 0;
    var acctEnv = Environment.GetEnvironmentVariable("UNSANDBOX_ACCOUNT");
    if (!string.IsNullOrEmpty(acctEnv) && int.TryParse(acctEnv, out var parsedIdx))
        defaultIdx = parsedIdx;
    var home2 = GetHomeDir();
    if (home2 != null)
    {
        var (pk3, sk3) = LoadAccountsCSV(Path.Combine(home2, ".unsandbox", "accounts.csv"), defaultIdx);
        if (!string.IsNullOrEmpty(pk3) && !string.IsNullOrEmpty(sk3)) return (pk3, sk3);
    }

    // Tier 5: ./accounts.csv row 0
    var (pk4, sk4) = LoadAccountsCSV("accounts.csv", defaultIdx);
    if (!string.IsNullOrEmpty(pk4) && !string.IsNullOrEmpty(sk4)) return (pk4, sk4);

    // Fall back to UNSANDBOX_API_KEY for backwards compatibility
    var legacyKey = argsKey ?? Environment.GetEnvironmentVariable("UNSANDBOX_API_KEY");
    if (string.IsNullOrEmpty(legacyKey))
    {
        Console.Error.WriteLine($"{RED}Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set{RESET}");
        Environment.Exit(1);
    }
    return (legacyKey!, "");
}

string DetectLanguage(string filename)
{
    // Compound extensions win over their single-extension suffix (.ts / .cs)
    var compound = CompoundLanguage(filename);
    if (compound != null) return compound;
    var ext = Path.GetExtension(filename);
    if (string.IsNullOrEmpty(ext) || !extMap.TryGetValue(ext, out var language))
        throw new Exception($"Unsupported file extension: {ext}");
    return language;
}

string BuildEnvContent(List<string> envs, string? envFile)
{
    var lines = new List<string>(envs);
    if (!string.IsNullOrEmpty(envFile))
    {
        var content = File.ReadAllText(envFile);
        lines.AddRange(content.Split('\n').Select(l => l.Trim()).Where(l => !string.IsNullOrEmpty(l) && !l.StartsWith("#")));
    }
    return string.Join("\n", lines);
}

string GetStr(JsonElement el, string prop) => el.TryGetProperty(prop, out var p) ? p.GetString() ?? "N/A" : "N/A";

// Validate a target OS name case-insensitively and return its canonical
// form, "linux" or "freebsd". Anything else (including "") throws.
string NormalizeOs(string? os)
{
    var lower = (os ?? "").ToLowerInvariant();
    if (lower == "linux" || lower == "freebsd") return lower;
    if (string.IsNullOrEmpty(os)) throw new ArgumentException("--os requires a value: linux or freebsd");
    throw new ArgumentException($"invalid --os '{os}' (expected linux or freebsd)");
}

async Task<List<Dictionary<string, string>>> BuildInputFilesAsync(List<string> files, List<string> filePaths)
{
    var inputFiles = new List<Dictionary<string, string>>();
    foreach (var filepath in files)
    {
        var content = await File.ReadAllBytesAsync(filepath);
        inputFiles.Add(new Dictionary<string, string>
        {
            ["filename"] = Path.GetFileName(filepath),
            ["content"] = Convert.ToBase64String(content)
        });
    }
    foreach (var filepath in filePaths)
    {
        var content = await File.ReadAllBytesAsync(filepath);
        inputFiles.Add(new Dictionary<string, string>
        {
            ["filename"] = filepath,
            ["content"] = Convert.ToBase64String(content)
        });
    }
    return inputFiles;
}

static string RequireArg(string[] args, ref int i, string flag)
{
    if (i + 1 >= args.Length)
    {
        Console.Error.WriteLine($"{RED}Error: {flag} requires a value{RESET}");
        Environment.Exit(1);
    }
    return args[++i];
}

Args ParseArgs(string[] args)
{
    var result = new Args();
    for (var i = 0; i < args.Length; i++)
    {
        var arg = args[i];
        if (arg == "-h" || arg == "--help") result.ShowHelp = true;
        else if (arg == "--version") result.ShowVersion = true;
        else if (arg == "session") result.Command = "session";
        else if (arg == "service") result.Command = "service";
        else if (arg == "snapshot") result.Command = "snapshot";
        else if (arg == "image") result.Command = "image";
        else if (arg == "languages") result.Command = "languages";
        else if (arg == "key") result.Command = "key";
        else if (arg == "env" && result.Command == "service")
        {
            if (i + 1 < args.Length && !args[i + 1].StartsWith("-"))
            {
                result.EnvAction = args[++i];
                if (i + 1 < args.Length && !args[i + 1].StartsWith("-")) result.EnvTarget = args[++i];
            }
        }
        else if (arg == "-k" || arg == "--api-key") result.ApiKey = RequireArg(args, ref i, arg);
        else if (arg == "-n" || arg == "--network") result.Network = RequireArg(args, ref i, arg);
        else if (arg == "--os") result.Os = NormalizeOs(i + 1 < args.Length ? args[++i] : "");
        else if (arg.StartsWith("--os=")) result.Os = NormalizeOs(arg[5..]);
        else if (arg == "-v" || arg == "--vcpu")
        {
            result.VcpuSpecified = true;
            if (i + 1 >= args.Length || !int.TryParse(args[++i], out result.Vcpu) || result.Vcpu < 1 || result.Vcpu > 8)
            {
                Console.Error.WriteLine($"{RED}Error: --vcpu must be an integer between 1 and 8{RESET}");
                Environment.Exit(1);
            }
        }
        else if (arg == "-e" || arg == "--env") result.Env.Add(RequireArg(args, ref i, arg));
        else if (arg == "--env-file") result.EnvFile = RequireArg(args, ref i, arg);
        else if (arg == "-f" || arg == "--file" || arg == "--files") result.Files.Add(RequireArg(args, ref i, arg));
        else if (arg == "-F" || arg == "--file-path") result.FilePaths.Add(RequireArg(args, ref i, arg));
        else if (arg == "-a" || arg == "--artifacts") result.Artifacts = true;
        else if (arg == "-o" || arg == "--output" || arg == "--output-dir")
        {
            if (i + 1 >= args.Length)
            {
                Console.Error.WriteLine($"Error: {arg} requires a directory argument");
                Environment.Exit(1);
            }
            result.OutputDir = args[++i];
            // -o DIR implies -a: ask the API to return artifacts
            result.Artifacts = true;
        }
        else if (arg == "-l" || arg == "--list")
        {
            if (result.Command == "session") result.SessionList = true;
            else if (result.Command == "service") result.ServiceList = true;
            else if (result.Command == "snapshot") result.SnapshotList = true;
            else if (result.Command == "image") result.ImageList = true;
        }
        else if (arg == "-s" || arg == "--shell") result.SessionShell = RequireArg(args, ref i, arg);
        else if (arg == "--tmux") result.SessionTmux = true;
        else if (arg == "--screen") result.SessionScreen = true;
        else if (arg == "--kill") result.SessionKill = RequireArg(args, ref i, arg);
        else if (arg == "--name") result.ServiceName = RequireArg(args, ref i, arg);
        else if (arg == "--snapshot-name") result.SnapshotName = RequireArg(args, ref i, arg);
        else if (arg == "--hot") result.SnapshotHot = true;
        else if (arg == "--ports") result.ServicePorts = RequireArg(args, ref i, arg);
        else if (arg == "--domains") result.ServiceDomains = RequireArg(args, ref i, arg);
        else if (arg == "--type")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "snapshot") result.SnapshotCloneType = val;
            else result.ServiceType = val;
        }
        else if (arg == "--bootstrap") result.ServiceBootstrap = RequireArg(args, ref i, arg);
        else if (arg == "--bootstrap-file") result.ServiceBootstrapFile = RequireArg(args, ref i, arg);
        else if (arg == "--info")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "service") result.ServiceInfo = val;
            else if (result.Command == "snapshot") result.SnapshotInfo = val;
            else if (result.Command == "image") result.ImageInfo = val;
        }
        else if (arg == "--logs") result.ServiceLogs = RequireArg(args, ref i, arg);
        else if (arg == "--tail") result.ServiceTail = RequireArg(args, ref i, arg);
        else if (arg == "--freeze")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "session") result.SessionFreeze = val;
            else result.ServiceSleep = val;
        }
        else if (arg == "--unfreeze")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "session") result.SessionUnfreeze = val;
            else result.ServiceWake = val;
        }
        else if (arg == "--boost") result.SessionBoost = RequireArg(args, ref i, arg);
        else if (arg == "--unboost") result.SessionUnboost = RequireArg(args, ref i, arg);
        else if (arg == "--snapshot")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "session") result.SessionSnapshot = val;
            else if (result.Command == "service") result.ServiceSnapshot = val;
        }
        else if (arg == "--destroy") result.ServiceDestroy = RequireArg(args, ref i, arg);
        else if (arg == "--lock")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "service") result.ServiceLock = val;
            else if (result.Command == "snapshot") result.SnapshotLock = val;
            else if (result.Command == "image") result.ImageLock = val;
        }
        else if (arg == "--unlock")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "service") result.ServiceUnlock = val;
            else if (result.Command == "snapshot") result.SnapshotUnlock = val;
            else if (result.Command == "image") result.ImageUnlock = val;
        }
        else if (arg == "--resize") result.ServiceResize = RequireArg(args, ref i, arg);
        else if (arg == "--fork")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --fork requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceFork = args[++i];
        }
        else if (arg.StartsWith("--fork="))
        {
            var forkVal = arg["--fork=".Length..];
            if (string.IsNullOrEmpty(forkVal))
            {
                Console.Error.WriteLine($"{RED}Error: --fork requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceFork = forkVal;
        }
        else if (arg == "--no-start") result.ServiceNoStart = true;
        else if (arg == "--cron")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --cron requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceCron = args[++i];
        }
        else if (arg.StartsWith("--cron="))
        {
            var cronVal = arg["--cron=".Length..];
            if (string.IsNullOrEmpty(cronVal))
            {
                Console.Error.WriteLine($"{RED}Error: --cron requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceCron = cronVal;
        }
        else if (arg == "--cron-set")
        {
            if (i + 3 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND{RESET}");
                Environment.Exit(1);
            }
            result.ServiceCronSet = args[i + 1];
            result.ServiceCronSchedule = args[i + 2];
            result.ServiceCronCommand = args[i + 3];
            i += 3;
        }
        else if (arg == "--cron-sync")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --cron-sync requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceCronSync = args[++i];
        }
        else if (arg.StartsWith("--cron-sync="))
        {
            var syncVal = arg["--cron-sync=".Length..];
            if (string.IsNullOrEmpty(syncVal))
            {
                Console.Error.WriteLine($"{RED}Error: --cron-sync requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceCronSync = syncVal;
        }
        else if (arg == "--cron-clear")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --cron-clear requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceCronClear = args[++i];
        }
        else if (arg.StartsWith("--cron-clear="))
        {
            var clearVal = arg["--cron-clear=".Length..];
            if (string.IsNullOrEmpty(clearVal))
            {
                Console.Error.WriteLine($"{RED}Error: --cron-clear requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceCronClear = clearVal;
        }
        else if (arg == "--max-unattended")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]))
            {
                Console.Error.WriteLine($"{RED}Error: --max-unattended requires an integer between 1 and 100{RESET}");
                Environment.Exit(1);
            }
            result.ServiceMaxUnattended = args[++i];
        }
        else if (arg.StartsWith("--max-unattended="))
        {
            var muVal = arg["--max-unattended=".Length..];
            if (string.IsNullOrEmpty(muVal))
            {
                Console.Error.WriteLine($"{RED}Error: --max-unattended requires an integer between 1 and 100{RESET}");
                Environment.Exit(1);
            }
            result.ServiceMaxUnattended = muVal;
        }
        else if (arg.StartsWith("--name=")) result.ServiceName = arg["--name=".Length..];
        else if (arg.StartsWith("--ports=")) result.ServicePorts = arg["--ports=".Length..];
        else if (arg.StartsWith("--network=")) result.Network = arg["--network=".Length..];
        else if (arg.StartsWith("--vcpu="))
        {
            if (!int.TryParse(arg["--vcpu=".Length..], System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, out var parsedVcpu) || parsedVcpu < 1 || parsedVcpu > 8)
            {
                Console.Error.WriteLine($"{RED}Error: vCPU must be an integer between 1 and 8{RESET}");
                Environment.Exit(1);
            }
            result.Vcpu = parsedVcpu;
            result.VcpuSpecified = true;
        }
        else if (arg == "--add-domain") result.ServiceAddDomain = RequireArg(args, ref i, arg);
        else if (arg == "--remove-domain") result.ServiceRemoveDomain = RequireArg(args, ref i, arg);
        else if (arg == "--set-domains") result.ServiceSetDomains = RequireArg(args, ref i, arg);
        else if (arg == "--redeploy") result.ServiceRedeploy = RequireArg(args, ref i, arg);
        else if (arg == "--execute") result.ServiceExecute = RequireArg(args, ref i, arg);
        else if (arg == "--command") result.ServiceCommand = RequireArg(args, ref i, arg);
        else if (arg == "--dump-bootstrap") result.ServiceDumpBootstrap = RequireArg(args, ref i, arg);
        else if (arg == "--dump-file") result.ServiceDumpFile = RequireArg(args, ref i, arg);
        else if (arg == "--unfreeze-on-demand" || arg == "--with-unfreeze-on-demand") result.ServiceCreateUnfreezeOnDemand = true;
        else if (arg == "--set-unfreeze-on-demand")
        {
            if (i + 2 >= args.Length)
            {
                Console.Error.WriteLine($"{RED}Error: --set-unfreeze-on-demand requires ID and true|false{RESET}");
                Environment.Exit(1);
            }
            result.ServiceUnfreezeOnDemand = args[++i];
            string rawBool = args[++i];
            string lowerBool = rawBool.ToLowerInvariant();
            if (lowerBool == "true" || lowerBool == "1")
            {
                result.ServiceUnfreezeOnDemandEnabled = true;
            }
            else if (lowerBool == "false" || lowerBool == "0")
            {
                result.ServiceUnfreezeOnDemandEnabled = false;
            }
            else
            {
                Console.Error.WriteLine($"{RED}Error: --set-unfreeze-on-demand requires true|false (or 1|0), got: {rawBool}{RESET}");
                Environment.Exit(1);
            }
        }
        else if (arg == "--auto-unfreeze")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --auto-unfreeze requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceUnfreezeOnDemand = args[++i];
            result.ServiceUnfreezeOnDemandEnabled = true;
        }
        else if (arg == "--no-auto-unfreeze")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --no-auto-unfreeze requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceUnfreezeOnDemand = args[++i];
            result.ServiceUnfreezeOnDemandEnabled = false;
        }
        else if (arg == "--show-freeze-page")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --show-freeze-page requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceShowFreezePage = args[++i];
            result.ServiceShowFreezePageEnabled = true;
        }
        else if (arg == "--no-show-freeze-page")
        {
            if (i + 1 >= args.Length || string.IsNullOrEmpty(args[i + 1]) || args[i + 1].StartsWith("-"))
            {
                Console.Error.WriteLine($"{RED}Error: --no-show-freeze-page requires a service ID{RESET}");
                Environment.Exit(1);
            }
            result.ServiceShowFreezePage = args[++i];
            result.ServiceShowFreezePageEnabled = false;
        }
        else if (arg == "--buy-credit") result.KeyBuyCredit = true;
        else if (arg == "--rotate") result.KeyRotate = true;
        else if (arg == "--otp") result.KeyOtp = RequireArg(args, ref i, arg);
        else if (arg == "--account")
        {
            if (!TryParseAccountIndex(RequireArg(args, ref i, arg), out var acct))
            {
                Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                Environment.Exit(1);
            }
            result.Account = acct;
        }
        else if (arg.StartsWith("--account="))
        {
            if (!TryParseAccountIndex(arg["--account=".Length..], out var acct))
            {
                Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                Environment.Exit(1);
            }
            result.Account = acct;
        }
        // Snapshot options
        else if (arg == "--delete")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "snapshot") result.SnapshotDelete = val;
            else if (result.Command == "image") result.ImageDelete = val;
        }
        else if (arg == "--clone")
        {
            var val = RequireArg(args, ref i, arg);
            if (result.Command == "snapshot") result.SnapshotClone = val;
            else if (result.Command == "image") result.ImageClone = val;
        }
        else if (arg == "--clone-type") result.SnapshotCloneType = RequireArg(args, ref i, arg);
        else if (arg == "--restore" && result.Command == "snapshot") result.SnapshotRestore = RequireArg(args, ref i, arg);
        // Image options
        else if (arg == "--publish") result.ImagePublish = RequireArg(args, ref i, arg);
        else if (arg == "--source-type") result.ImageSourceType = RequireArg(args, ref i, arg);
        else if (arg == "--description") result.ImageDescription = RequireArg(args, ref i, arg);
        else if (arg == "--visibility")
        {
            result.ImageVisibility = RequireArg(args, ref i, arg);
            if (i + 1 < args.Length && !args[i + 1].StartsWith("-")) result.ImageVisibilityMode = args[++i];
        }
        else if (arg == "--spawn") result.ImageSpawn = RequireArg(args, ref i, arg);
        else if (result.Command == "image" && (arg == "--owned" || arg == "--shared" || arg == "--public"))
            result.ImageFilter = arg.Substring(2);
        else if (result.Command == "image" && (arg == "--grant" || arg == "--revoke" || arg == "--transfer"))
        {
            if (i + 2 >= args.Length)
            {
                Console.Error.WriteLine($"{RED}Error: {arg} requires ID and KEY{RESET}");
                Environment.Exit(1);
            }
            var imgId = args[++i];
            result.ImageAccessKey = args[++i];
            if (arg == "--grant") result.ImageGrant = imgId;
            else if (arg == "--revoke") result.ImageRevoke = imgId;
            else result.ImageTransfer = imgId;
        }
        else if (result.Command == "image" && arg == "--trusted") result.ImageTrusted = RequireArg(args, ref i, arg);
        // Languages options
        else if (arg == "--json") result.LanguagesJson = true;
        else if (!arg.StartsWith("-")) result.SourceFile = arg;
    }
    return result;
}

// =============================================================================
// un paas logs: portal GET /logs/{source}[/stream] (partner log access)
// =============================================================================

bool TryParseAccountIndex(string raw, out int value)
{
    value = -1;
    if (string.IsNullOrEmpty(raw)) return false;
    foreach (var ch in raw)
    {
        if (ch < '0' || ch > '9') return false;
    }
    return int.TryParse(raw, out value) && value >= 0;
}

async Task<int> CmdPaasAsync(string[] rest, int preAccount = -1)
{
    if (rest.Length == 0)
    {
        Console.Error.WriteLine("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs");
        return 1;
    }
    if (rest[0] != "logs")
    {
        Console.Error.WriteLine($"Error: Unknown paas command '{rest[0]}'");
        return 1;
    }
    string source = "all";
    string? since = null, grep = null, level = null, cliPk = null, cliSk = null, cursorFile = null;
    int lines = 100, account = preAccount;
    bool follow = false, json = false;
    for (var i = 1; i < rest.Length; i++)
    {
        var a = rest[i];
        var hasNext = i + 1 < rest.Length;
        if (a == "-p" && hasNext) cliPk = rest[++i];
        else if (a == "-k" && hasNext) cliSk = rest[++i];
        else if (a == "--account")
        {
            if (!hasNext)
            {
                Console.Error.WriteLine($"{RED}Error: --account requires a non-negative integer{RESET}");
                return 1;
            }
            if (!TryParseAccountIndex(rest[++i], out var n))
            {
                Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                return 1;
            }
            account = n;
        }
        else if (a.StartsWith("--account="))
        {
            if (!TryParseAccountIndex(a["--account=".Length..], out var n))
            {
                Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                return 1;
            }
            account = n;
        }
        else if (a == "--source" && hasNext) source = rest[++i];
        else if (a == "--all") source = "all";
        else if (a == "--api") source = "api";
        else if (a == "--portal") source = "portal";
        else if (a == "--pool" && hasNext) source = "pool/" + rest[++i];
        else if ((a == "--lines" || a == "-n") && hasNext) lines = Math.Clamp(int.TryParse(rest[++i], out var l) ? l : 1, 1, 10000);
        else if (a == "--since" && hasNext) since = rest[++i];
        else if (a == "--grep" && hasNext) grep = rest[++i];
        else if ((a == "--level" || a == "-l") && hasNext) level = rest[++i];
        else if (a == "--cursor-file" && hasNext) { var v = rest[++i]; if (v.Length > 0) cursorFile = Path.GetFullPath(v); }
        else if (a.StartsWith("--cursor-file=")) { var v = a["--cursor-file=".Length..]; if (v.Length > 0) cursorFile = Path.GetFullPath(v); }
        else if (a == "--follow" || a == "-f") follow = true;
        else if (a == "--json") json = true;
        else if (a == "-h" || a == "--help") { PrintPaasLogsHelp(); return 0; }
    }
    var logPath = PaasLogsPath(source);
    if (logPath == null)
    {
        Console.Error.WriteLine($"Error: Invalid log source: '{source}'");
        return 1;
    }
    var (pk, sk) = !string.IsNullOrEmpty(cliPk) && !string.IsNullOrEmpty(cliSk) ? (cliPk, cliSk) : GetApiKeys(null, account);
    if (follow) return await PaasLogsStreamAsync(source, logPath + "/stream", grep, level, pk, sk);

    since ??= PaasCursorRead(cursorFile) ?? "5m";
    int status;
    string body;
    string? retryAfter;
    try
    {
        // Connect timeout 30s, whole-request (read) timeout 120s; never follow redirects
        using var client = new HttpClient(new SocketsHttpHandler { AllowAutoRedirect = false, ConnectTimeout = TimeSpan.FromSeconds(30) }) { Timeout = TimeSpan.FromSeconds(120) };
        using var request = PortalRequest(logPath, PaasLogsQuery(lines, since, grep, level), pk, sk);
        using var response = await client.SendAsync(request);
        status = (int)response.StatusCode;
        body = await response.Content.ReadAsStringAsync();
        retryAfter = UnsandboxApiException.RetryAfterHeader(response);
    }
    catch (Exception ex) when (ex is HttpRequestException || ex is TaskCanceledException || ex is IOException)
    {
        Console.Error.WriteLine($"Error: Network error fetching logs: {ex.Message}");
        return 1;
    }
    if (status != 200)
    {
        Console.Error.WriteLine(PaasHttpError(status, body, retryAfter));
        return 1;
    }
    PaasCursorWrite(cursorFile);
    if (json) { Console.WriteLine(body); return 0; }
    JsonElement? root = null;
    try { root = JsonDocument.Parse(body).RootElement; } catch { }
    if (root is not { ValueKind: JsonValueKind.Object } obj || !obj.TryGetProperty("lines", out var arr) || arr.ValueKind != JsonValueKind.Array)
    {
        Console.Error.WriteLine("Error: Invalid response format");
        return 1;
    }
    foreach (var entry in arr.EnumerateArray())
    {
        if (entry.ValueKind == JsonValueKind.String) Console.WriteLine(entry.GetString());
        else if (entry.ValueKind == JsonValueKind.Object && entry.TryGetProperty("line", out var ln) && ln.ValueKind == JsonValueKind.String)
        {
            if (entry.TryGetProperty("source", out var src) && src.ValueKind == JsonValueKind.String) PaasTagged(src.GetString()!, ln.GetString()!);
            else Console.WriteLine(ln.GetString());
        }
    }
    return 0;
}

// "/logs/{all|api|portal|pool/NODE}", or null for an invalid source (pool
// node must be a single safe path segment).
string? PaasLogsPath(string source)
{
    var raw = string.IsNullOrEmpty(source) ? "all" : source;
    if (raw is "all" or "api" or "portal") return $"/logs/{raw}";
    if (raw.StartsWith("pool/"))
    {
        var node = raw[5..];
        if (node.Length == 0 || node == "." || node == ".." || node.Length > 128) return null;
        foreach (var ch in node)
            if (!(char.IsAsciiLetterOrDigit(ch) || ch == '-' || ch == '_' || ch == '.')) return null;
        return $"/logs/pool/{node}";
    }
    return null;
}

// "?lines=..&since=..&grep=..&level=.." percent-encoded, empty values omitted
string PaasLogsQuery(int? lines, string? since, string? grep, string? level)
{
    var parts = new List<string>();
    if (lines.HasValue) parts.Add($"lines={lines.Value}");
    foreach (var (k, v) in new[] { ("since", since), ("grep", grep), ("level", level) })
        if (!string.IsNullOrEmpty(v)) parts.Add($"{k}={Uri.EscapeDataString(v)}");
    return parts.Count > 0 ? "?" + string.Join("&", parts) : "";
}

// Signed GET on our portal; HMAC covers the path only (no query, empty body)
HttpRequestMessage PortalRequest(string path, string query, string publicKey, string secretKey)
{
    var request = new HttpRequestMessage(HttpMethod.Get, PORTAL_BASE + path + query);
    var timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
    using var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey));
    var signature = Convert.ToHexString(hmac.ComputeHash(Encoding.UTF8.GetBytes($"{timestamp}:GET:{path}:"))).ToLowerInvariant();
    request.Headers.Add("Authorization", $"Bearer {publicKey}");
    request.Headers.Add("X-Timestamp", timestamp.ToString());
    request.Headers.Add("X-Signature", signature);
    return request;
}

// Error line for a non-200 portal response: 401/non-credit 403 are auth
// failures; 402 / credit-required 403 carry a top-up URL; 429 a retry hint.
string PaasHttpError(int status, string body, string? retryAfter)
{
    var apiErr = new UnsandboxApiException(status, body, retryAfter);
    if (status == 401 || (status == 403 && !apiErr.CreditRequired))
        return $"Error: HTTP {status} (auth failed){(apiErr.ApiMessage != null ? " — " + apiErr.ApiMessage : "")}";
    return $"Error: {apiErr.Message}";
}

void PaasTagged(string src, string line) => Console.WriteLine($"\x1B[36m{src,-12}\x1B[0m {line}");

// HOME (or USERPROFILE), or null when neither is set or both are empty:
// never fall back to CWD or "/.unsandbox".
static string? GetHomeDir()
{
    var home = Environment.GetEnvironmentVariable("HOME");
    if (!string.IsNullOrEmpty(home)) return home;
    home = Environment.GetEnvironmentVariable("USERPROFILE");
    return string.IsNullOrEmpty(home) ? null : home;
}

// Cursor file: --cursor-file PATH when given, else ~/.unsandbox/paas_log_cursor
// (null when there is no home directory).
string? PaasCursorPath(string? cursorFile)
{
    if (!string.IsNullOrEmpty(cursorFile)) return cursorFile;
    var home = GetHomeDir();
    return home == null ? null : Path.Combine(home, ".unsandbox", "paas_log_cursor");
}

// Read the cursor as a since= window, or null. A symlinked cursor is refused, never followed.
string? PaasCursorRead(string? cursorFile)
{
    try
    {
        var p = PaasCursorPath(cursorFile);
        if (p == null || IsSymlinkPath(p) || !File.Exists(p) || !long.TryParse(File.ReadAllText(p).Trim(), out var ts) || ts <= 0) return null;
        return $"{Math.Max(DateTimeOffset.UtcNow.ToUnixTimeSeconds() - ts, 5)}s";
    }
    catch { return null; }
}

// Record now in the cursor file. ~/.unsandbox is created 0700 only for our
// default path; the parent of a user-specified --cursor-file is never created
// or chmodded.
void PaasCursorWrite(string? cursorFile)
{
    try
    {
        var p = PaasCursorPath(cursorFile);
        if (p == null) return;
        var dir = Path.GetDirectoryName(Path.GetFullPath(p))!;
        if (string.IsNullOrEmpty(cursorFile) && !Directory.Exists(dir))
        {
            if (OperatingSystem.IsWindows()) Directory.CreateDirectory(dir);
            else Directory.CreateDirectory(dir, UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
        }
        // Random O_EXCL 0600 temp + atomic rename; symlinks refused.
        WritePrivateFile(p, $"{DateTimeOffset.UtcNow.ToUnixTimeSeconds()}\n");
    }
    catch { }
}

async Task<int> PaasLogsStreamAsync(string source, string path, string? grep, string? level, string pk, string sk)
{
    Console.Error.WriteLine($"Streaming {source} logs... (Ctrl+C to stop)");
    var delay = 2;
    DateTimeOffset? lastRecv = null;
    var reconnect = false;
    var readTimeout = TimeSpan.FromSeconds(120);
    // Connect timeout 30s; per-read idle timeout via CancellationToken below; no redirects
    using var client = new HttpClient(new SocketsHttpHandler { AllowAutoRedirect = false, ConnectTimeout = TimeSpan.FromSeconds(30) }) { Timeout = Timeout.InfiniteTimeSpan };
    while (true)
    {
        string? since = null;
        if (reconnect && lastRecv is { } lr) since = $"{Math.Max((int)(DateTimeOffset.UtcNow - lr).TotalSeconds + 5, 10)}s";
        // Fresh HMAC headers each connection (timestamps expire)
        using var request = PortalRequest(path, PaasLogsQuery(null, since, grep, level), pk, sk);
        request.Headers.Add("Accept", "text/event-stream");
        var status = 0;
        string? errorBody = null, retryAfter = null;
        var started = DateTimeOffset.UtcNow;
        using var cts = new CancellationTokenSource();
        try
        {
            cts.CancelAfter(readTimeout);
            using var response = await client.SendAsync(request, HttpCompletionOption.ResponseHeadersRead, cts.Token);
            status = (int)response.StatusCode;
            if (status == 200)
            {
                using var reader = new StreamReader(await response.Content.ReadAsStreamAsync(cts.Token));
                while (true)
                {
                    cts.CancelAfter(readTimeout);
                    var line = await reader.ReadLineAsync(cts.Token);
                    if (line == null) break;
                    if (!line.StartsWith("data: ")) continue;
                    var payload = line[6..];
                    if (payload == ":keepalive") continue;
                    lastRecv = DateTimeOffset.UtcNow;
                    try
                    {
                        var ev = JsonDocument.Parse(payload).RootElement;
                        if (ev.ValueKind == JsonValueKind.Object && ev.TryGetProperty("line", out var ln) && ln.ValueKind == JsonValueKind.String)
                        {
                            if (ev.TryGetProperty("source", out var src) && src.ValueKind == JsonValueKind.String) PaasTagged(src.GetString()!, ln.GetString()!);
                            else Console.WriteLine(ln.GetString());
                        }
                    }
                    catch (JsonException) { Console.WriteLine(payload); }
                }
            }
            else if (status < 500)
            {
                cts.CancelAfter(readTimeout);
                errorBody = await response.Content.ReadAsStringAsync(cts.Token);
                retryAfter = UnsandboxApiException.RetryAfterHeader(response);
            }
        }
        catch (Exception)
        {
            // Dropped / timed out: reconnect silently
            if (status == 200) status = 0;
            else if (status > 0 && status < 500 && errorBody == null) errorBody = "";
        }
        if ((DateTimeOffset.UtcNow - started).TotalSeconds > 30) delay = 2;
        if (status == 200 || status == 0 || status >= 500)
        {
            await Task.Delay(delay * 1000);
            delay = Math.Min(delay * 2, 30);
            reconnect = true;
            continue;
        }
        // 401/403 (auth or credit), 402, 429 and other 4xx are fatal
        Console.Error.WriteLine(PaasHttpError(status, errorBody ?? "", retryAfter));
        return 1;
    }
}

void PrintPaasLogsHelp()
{
    Console.Error.WriteLine(@"Usage: un paas logs [options]

Fetch or stream PaaS production logs.

Sources:
  --all              All sources (default)
  --api              API server logs
  --portal           Portal server logs
  --pool NODE        Pool node logs (e.g., cammy, ai)
  --source SOURCE    Source string (api, portal, pool/cammy, all)

Options:
  --lines N, -n N    Number of lines (default: 100, max: 10000)
  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: since last run, else 5m)
  --grep PATTERN     Filter log lines by pattern
  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
  --follow, -f       Follow logs in real-time (Ctrl+C to stop)
  --json             Output raw JSON response
  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
  --account N        Use accounts.csv row N
  -p KEY             Public key
  -k KEY             Secret key
  -h                 Show this help

Requires a partner API key with log access enabled.");
}

void PrintHelp()
{
    Console.WriteLine($@"un {VERSION} (.NET 10) - Unsandbox CLI

Usage: dotnet run -- [options] <source_file>
       dotnet run -- session [options]
       dotnet run -- service [options]
       dotnet run -- service env <action> <service_id> [options]
       dotnet run -- snapshot [options]
       dotnet run -- image [options]
       dotnet run -- languages [options]
       dotnet run -- key [options]
       dotnet run -- paas logs [options]   (platform logs, partner keys)

Execute options:
  -e KEY=VALUE      Set environment variable
  -f, --file FILE   Add input file
  -F, --file-path FILE  Add input file with path preserved
  -a                Return artifacts
  -o DIR            Output directory for artifacts
  -n MODE           Network mode (zerotrust/semitrusted)
  --os OS           Target OS: linux (default) or freebsd (execute, session, service)
  -v N              vCPU count (1-8)
  -k KEY            API key

Session options:
  --list            List active sessions
  --shell NAME      Shell/REPL to use
  --tmux            Enable persistence with tmux
  --screen          Enable persistence with screen
  --kill ID         Terminate session
  --freeze ID       Freeze session
  --unfreeze ID     Unfreeze session
  --boost ID        Boost session resources
  --unboost ID      Remove session boost
  --snapshot ID     Create snapshot from session
  --snapshot-name   Name for snapshot
  --hot             Live snapshot (no freeze)

Service options:
  --list            List services
  --name NAME       Create service with name
  --ports PORTS     Comma-separated ports
  --domains LIST    Comma-separated custom domains
  --type TYPE       Service type (minecraft/mumble/teamspeak/source/tcp/udp)
  --bootstrap CMD   Bootstrap command
  --bootstrap-file FILE   Bootstrap from file
  --info ID         Get service details
  --logs ID         Get all logs
  --tail ID         Get last 9000 lines
  --freeze ID       Freeze service
  --unfreeze ID     Unfreeze service
  --lock ID         Prevent deletion
  --unlock ID       Allow deletion
  --resize ID       Resize (use with -v)
  --fork ID         Fork service into a new service
  --no-start        Create fork without starting it (with --fork)
  --cron ID         Get service cron configuration and recent runs
  --cron-set ID SCHEDULE COMMAND  Set service cron entry
  --cron-sync ID    Sync cron entries from /etc/crontabs/root
  --cron-clear ID   Clear all cron entries for service
  --max-unattended N  Max unattended cron runs 1-100 (with --cron-set/--cron-sync)
  --json            Output raw JSON (with --fork/--cron*)
  --add-domain ID   Add custom domains (requires --domains)
  --remove-domain ID  Remove custom domains (requires --domains)
  --set-domains ID  Replace all custom domains (requires --domains)
  --redeploy ID     Re-run bootstrap
  --snapshot ID     Create snapshot from service
  --set-unfreeze-on-demand ID true|false  Set unfreeze-on-demand for service
  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID     Disable auto-unfreeze
  --show-freeze-page ID     Show freeze page when frozen (default)
  --no-show-freeze-page ID  Return JSON error when frozen
  --unfreeze-on-demand      Enable unfreeze-on-demand when creating service (alias: --with-unfreeze-on-demand)
  --destroy ID      Destroy service
  --execute ID      Execute command in service
  --command CMD     Command to execute (with --execute)
  --dump-bootstrap ID   Dump bootstrap script
  --dump-file FILE      File to save bootstrap (with --dump-bootstrap)
  -e KEY=VALUE      Set vault env var (with --name or env set)
  --env-file FILE   Load vault vars from file

Service env commands:
  env status ID     Check vault status
  env set ID        Set vault (use -e or --env-file)
  env export ID     Export vault contents
  env delete ID     Delete vault

Snapshot options:
  --list            List all snapshots
  --info ID         Get snapshot details
  --delete ID       Delete snapshot
  --lock ID         Prevent deletion
  --unlock ID       Allow deletion
  --restore ID      Restore from snapshot
  --clone ID        Clone snapshot to session/service
  --clone-type TYPE Clone type: session or service
  --name NAME       Name for cloned resource
  --ports PORTS     Ports for cloned service

Image options:
  --list            List all images
  --info ID         Get image details
  --delete ID       Delete image
  --lock ID         Prevent deletion
  --unlock ID       Allow deletion
  --publish ID      Publish from service/snapshot
  --source-type TYPE   Source type: service or snapshot
  --description TEXT   Description for published image (with --publish)
  --visibility ID MODE   Set visibility (private/unlisted/public)
  --spawn ID        Spawn new service from image
  --clone ID        Clone image
  --owned           List images you own
  --shared          List images shared with you
  --public          List public images
  --grant ID KEY    Grant API key access to image
  --revoke ID KEY   Revoke API key access to image
  --trusted ID      List API keys trusted on image
  --transfer ID KEY Transfer image ownership to API key

Languages options:
  --json            Output as JSON array

Key options:
  --buy-credit      Open browser to buy credit
  --rotate          Rotate the key's secret (emailed one-time code)
  --otp CODE        Finish a rotation started without a terminal
  --account N       Use accounts.csv row N for credentials

Environment:
  UNSANDBOX_PUBLIC_KEY   Your public API key
  UNSANDBOX_SECRET_KEY   Your secret API key");
}

class Args
{
    public bool ShowHelp, ShowVersion;
    public string? Command, SourceFile, ApiKey, Network, OutputDir;
    public string? Os;  // --os, normalized: null (omitted), "linux" or "freebsd"
    public int Vcpu;
    public bool VcpuSpecified;
    public List<string> Env = new(), Files = new(), FilePaths = new();
    public bool Artifacts, SessionList, ServiceList;
    public bool SessionTmux, SessionScreen;
    public string? SessionShell, SessionKill;
    public string? SessionFreeze, SessionUnfreeze, SessionBoost, SessionUnboost, SessionSnapshot;
    public string? ServiceName, ServicePorts, ServiceBootstrap, ServiceBootstrapFile, ServiceType;
    public string? ServiceInfo, ServiceLogs, ServiceTail, ServiceSleep, ServiceWake, ServiceDestroy;
    public string? ServiceLock, ServiceUnlock, ServiceResize, ServiceRedeploy, ServiceSnapshot;
    public string? ServiceFork;
    public bool ServiceNoStart;
    public string? ServiceCron, ServiceCronSet, ServiceCronSchedule, ServiceCronCommand, ServiceCronSync, ServiceCronClear, ServiceMaxUnattended;
    public string? ServiceExecute, ServiceCommand;
    public string? ServiceDumpBootstrap, ServiceDumpFile;
    public string? ServiceUnfreezeOnDemand;
    public bool ServiceUnfreezeOnDemandEnabled = true;
    public bool ServiceCreateUnfreezeOnDemand;
    public string? ServiceShowFreezePage;
    public bool ServiceShowFreezePageEnabled = true;
    public string? ServiceDomains;
    public string? ServiceAddDomain, ServiceRemoveDomain, ServiceSetDomains;
    public string? EnvFile, EnvAction, EnvTarget;
    public bool KeyBuyCredit, KeyRotate;
    public string? KeyOtp;
    public int Account = -1;  // --account N: accounts.csv row (-1 = default resolution)
    // Snapshot command
    public bool SnapshotList;
    public string? SnapshotInfo, SnapshotDelete, SnapshotLock, SnapshotUnlock, SnapshotClone;
    public string? SnapshotCloneType, SnapshotName, SnapshotRestore;
    public bool SnapshotHot;
    // Image command
    public bool ImageList;
    public string? ImageInfo, ImageDelete, ImageLock, ImageUnlock;
    public string? ImagePublish, ImageSourceType, ImageVisibility, ImageVisibilityMode;
    public string? ImageDescription;
    public string? ImageSpawn, ImageClone;
    public string? ImageFilter, ImageGrant, ImageRevoke, ImageAccessKey, ImageTrusted, ImageTransfer;
    // Languages command
    public bool LanguagesJson;
}

// API error: non-2xx response from our API. Carries our API's own message, a
// top-up URL on 402 / credit-required 403 (buy_credit_url, fund.card_url, or
// topup_url), and a retry hint on 429 (Retry-After header, else body
// retry_after_s / retry_after).
public class UnsandboxApiException : Exception
{
    public int StatusCode { get; }
    public string ResponseBody { get; }
    /// <summary>Body "message", else "error", or null.</summary>
    public string? ApiMessage { get; }
    /// <summary>buy_credit_url, else fund.card_url, else topup_url, or null.</summary>
    public string? UpgradeUrl { get; }
    /// <summary>Retry hint in seconds, or -1 when unknown.</summary>
    public int RetryAfterSeconds { get; }
    /// <summary>True for 402, and for 403 responses that ask for credit/payment.</summary>
    public bool CreditRequired { get; }
    /// <summary>True for HTTP 429 (rate limited / concurrency limit).</summary>
    public bool IsRateLimited => StatusCode == 429;

    public UnsandboxApiException(int statusCode, string? responseBody, string? retryAfterHeader = null)
        : this(statusCode, responseBody ?? "", ParseBody(responseBody), retryAfterHeader)
    {
    }

    private UnsandboxApiException(int statusCode, string body, JsonElement json, string? retryAfterHeader)
        : base(Describe(statusCode, body, json, retryAfterHeader))
    {
        StatusCode = statusCode;
        ResponseBody = body;
        ApiMessage = ExtractMessage(json);
        UpgradeUrl = ExtractUpgradeUrl(json);
        RetryAfterSeconds = ExtractRetryAfter(retryAfterHeader, json);
        CreditRequired = IsCreditRequired(statusCode, json);
    }

    /// <summary>Build from an error response and its already-read body.</summary>
    public static UnsandboxApiException FromResponse(HttpResponseMessage response, string body) =>
        new((int)response.StatusCode, body, RetryAfterHeader(response));

    /// <summary>Retry-After as whole seconds (delta or HTTP-date form), or null.</summary>
    public static string? RetryAfterHeader(HttpResponseMessage response)
    {
        var ra = response.Headers.RetryAfter;
        if (ra?.Delta is { } d) return ((int)Math.Ceiling(Math.Max(0, d.TotalSeconds))).ToString();
        if (ra?.Date is { } dt) return ((int)Math.Ceiling(Math.Max(0, (dt - DateTimeOffset.UtcNow).TotalSeconds))).ToString();
        return null;
    }

    private static JsonElement ParseBody(string? body)
    {
        if (!string.IsNullOrWhiteSpace(body))
        {
            try
            {
                using var doc = JsonDocument.Parse(body);
                if (doc.RootElement.ValueKind == JsonValueKind.Object) return doc.RootElement.Clone();
            }
            catch (JsonException) { }
        }
        using var empty = JsonDocument.Parse("{}");
        return empty.RootElement.Clone();
    }

    private static string? Str(JsonElement obj, string key) =>
        obj.ValueKind == JsonValueKind.Object && obj.TryGetProperty(key, out var v)
            && v.ValueKind == JsonValueKind.String && !string.IsNullOrEmpty(v.GetString()) ? v.GetString() : null;

    private static string? ExtractMessage(JsonElement json) => Str(json, "message") ?? Str(json, "error");

    private static string? ExtractUpgradeUrl(JsonElement json) =>
        Str(json, "buy_credit_url")
        ?? (json.TryGetProperty("fund", out var fund) ? Str(fund, "card_url") : null)
        ?? Str(json, "topup_url");

    private static int ExtractRetryAfter(string? header, JsonElement json)
    {
        if (!string.IsNullOrEmpty(header) && int.TryParse(header.Trim(), out var h) && h >= 0) return h;
        foreach (var key in new[] { "retry_after_s", "retry_after" })
        {
            if (!json.TryGetProperty(key, out var v)) continue;
            if (v.ValueKind == JsonValueKind.Number && v.TryGetDouble(out var d)) return Math.Max(0, (int)Math.Ceiling(d));
            if (v.ValueKind == JsonValueKind.String && double.TryParse(v.GetString(), System.Globalization.NumberStyles.Float,
                    System.Globalization.CultureInfo.InvariantCulture, out var ds)) return Math.Max(0, (int)Math.Ceiling(ds));
        }
        return -1;
    }

    private static bool IsCreditRequired(int status, JsonElement json)
    {
        if (status == 402) return true;
        if (status != 403) return false;
        if (ExtractUpgradeUrl(json) != null) return true;
        foreach (var key in new[] { "error", "code" })
        {
            var s = Str(json, key)?.ToLowerInvariant();
            if (s != null && (s.Contains("credit") || s.Contains("payment") || s.Contains("insufficient"))) return true;
        }
        return false;
    }

    private static string Describe(int status, string body, JsonElement json, string? retryAfterHeader)
    {
        var msg = ExtractMessage(json);
        if (msg == null && !string.IsNullOrWhiteSpace(body) && !body.TrimStart().StartsWith("{")) msg = body.Trim();
        var sb = new StringBuilder(status switch
        {
            402 => "Payment required (HTTP 402)",
            429 => "Rate limit exceeded (HTTP 429)",
            _ => $"HTTP {status}"
        });
        if (msg != null) sb.Append(": ").Append(msg);
        if (status is (402 or 403 or 429) && ExtractUpgradeUrl(json) is { } url)
            sb.Append("\nTop up credit: ").Append(url).Append(" (or: un key --buy-credit)");
        if (status == 429 && ExtractRetryAfter(retryAfterHeader, json) is var retry and >= 0)
            sb.Append($"\nRetry after {retry}s");
        return sb.ToString();
    }
}

// --- Async Library API ---
//
// Embeddable async counterparts of our dotnet/sync Unsandbox library methods.
// Same argument order and defaults as sync; each returns a Task and records
// failures in LastError() instead of throwing, matching sync conventions.

public class JobInfo
{
    public string? Id { get; set; }
    public string? Language { get; set; }
    public string? Status { get; set; }
    public long CreatedAt { get; set; }
    public long CompletedAt { get; set; }
    public string? ErrorMessage { get; set; }
}

public class ExecuteResult
{
    public string? Stdout { get; set; }
    public string? Stderr { get; set; }
    public int ExitCode { get; set; }
    public string? Language { get; set; }
    public double ExecutionTime { get; set; }
    public bool Success { get; set; }
    public string? ErrorMessage { get; set; }
}

public class SessionInfo
{
    public string? Id { get; set; }
    public string? ContainerName { get; set; }
    public string? Status { get; set; }
    public string? NetworkMode { get; set; }
    public int Vcpu { get; set; }
    public long CreatedAt { get; set; }
    public long LastActivity { get; set; }
}

public class ServiceInfo
{
    public string? Id { get; set; }
    public string? Name { get; set; }
    public string? Status { get; set; }
    public string? ContainerName { get; set; }
    public string? NetworkMode { get; set; }
    public string? Ports { get; set; }
    public string? Domains { get; set; }
    public int Vcpu { get; set; }
    public bool Locked { get; set; }
    public bool UnfreezeOnDemand { get; set; }
    public long CreatedAt { get; set; }
    public long LastActivity { get; set; }
}

public class SnapshotInfo
{
    public string? Id { get; set; }
    public string? Name { get; set; }
    public string? Type { get; set; }
    public string? SourceId { get; set; }
    public bool Hot { get; set; }
    public bool Locked { get; set; }
    public long CreatedAt { get; set; }
    public long SizeBytes { get; set; }
}

public class ImageInfo
{
    public string? Id { get; set; }
    public string? Name { get; set; }
    public string? Description { get; set; }
    public string? Visibility { get; set; }
    public string? SourceType { get; set; }
    public string? SourceId { get; set; }
    public string? OwnerApiKey { get; set; }
    public bool Locked { get; set; }
    public long CreatedAt { get; set; }
    public long SizeBytes { get; set; }
}

public class KeyInfo
{
    public bool Valid { get; set; }
    /// <summary>Deprecated (tiers retired, ticket #155): read Billing.</summary>
    public string? Tier { get; set; }
    /// <summary>"free", "credit" (prepaid credit) or "demo".</summary>
    public string? Billing { get; set; }
    public int RateLimitPerMinute { get; set; }
    public int RateLimitBurst { get; set; }
    public int ConcurrencyLimit { get; set; }
    public string? ErrorMessage { get; set; }
}

public static class UnsandboxAsync
{
    private static readonly HttpClient _httpClient = new(new HttpClientHandler { AllowAutoRedirect = false }) { BaseAddress = new Uri((Environment.GetEnvironmentVariable("UNSANDBOX_API_URL") is { Length: > 0 } u ? u : "https://api.unsandbox.com").TrimEnd('/')), Timeout = TimeSpan.FromMinutes(5) };
    private static readonly JsonSerializerOptions _jsonOptions = new()
    {
        PropertyNamingPolicy = JsonNamingPolicy.SnakeCaseLower,
        PropertyNameCaseInsensitive = true
    };
    private static string? _lastError;

    /// <summary>SDK version string.</summary>
    public static string Version() => "4.4.0";

    /// <summary>Last error message recorded by a library call, or null.</summary>
    public static string? LastError() => _lastError;

    /// <summary>
    /// Validate one resource ID before it is interpolated into an API path. Rejects
    /// empty, "." / "..", separators, "?" / "#" / "%" and control/whitespace.
    /// </summary>
    public static string ValidatePathSegment(string? id)
    {
        if (string.IsNullOrEmpty(id) || id == "." || id == "..")
            throw new ArgumentException($"Invalid resource ID: '{id}'");
        foreach (var c in id)
        {
            if (c == '/' || c == '\\' || c == '?' || c == '#' || c == '%' || char.IsControl(c) || char.IsWhiteSpace(c))
                throw new ArgumentException($"Invalid resource ID: '{id}'");
        }
        return id;
    }

    /// <summary>Validate and lowercase an OS name: "linux" or "freebsd".</summary>
    public static string NormalizeOs(string? os)
    {
        var lower = (os ?? "").ToLowerInvariant();
        if (lower == "linux" || lower == "freebsd") return lower;
        if (string.IsNullOrEmpty(os)) throw new ArgumentException("--os requires a value: linux or freebsd");
        throw new ArgumentException($"invalid --os '{os}' (expected linux or freebsd)");
    }

    /// <summary>Parse a comma-separated list of ports, validating each is an integer in 1..65535.</summary>
    public static List<int> ParsePorts(string raw)
    {
        if (string.IsNullOrEmpty(raw))
            throw new ArgumentException("invalid port '' (must be 1-65535)");
        var ports = new List<int>();
        foreach (var rawPort in raw.Split(','))
        {
            var trimmed = rawPort.Trim();
            if (!int.TryParse(trimmed, System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, out var portNum) || portNum < 1 || portNum > 65535)
                throw new ArgumentException($"invalid port '{trimmed}' (must be 1-65535)");
            ports.Add(portNum);
        }
        return ports;
    }

    /// <summary>Submit code for asynchronous execution, returns job ID (null on failure)</summary>
    /// <param name="os">Optional target OS: "linux" or "freebsd" (null = API default linux)</param>
    public static async Task<string?> ExecuteAsync(string language, string code, string? publicKey = null, string? secretKey = null, string? os = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["language"] = language, ["code"] = code, ["async"] = true };
        try
        {
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = await ApiCallAsync("/execute/async", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return GetString(result, "job_id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    /// <summary>List all jobs</summary>
    public static async Task<List<JobInfo>> ListJobsAsync(string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync("/jobs", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            var jobs = new List<JobInfo>();
            if ((result.TryGetValue("jobs", out var obj) || result.TryGetValue("items", out obj)) && obj is JsonElement el && el.ValueKind == JsonValueKind.Array)
                foreach (var j in el.EnumerateArray())
                {
                    var jobId = GetStr(j, "job_id");
                    jobs.Add(new JobInfo { Id = jobId.Length > 0 ? jobId : GetStr(j, "id"), Status = GetStr(j, "status"), Language = GetStr(j, "language") });
                }
            return jobs;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<JobInfo>(); }
    }

    /// <summary>Show or hide our freeze page when a frozen service is visited</summary>
    public static Task<bool> SetShowFreezePageAsync(string serviceId, bool enabled, string? publicKey = null, string? secretKey = null)
        => ServiceSetShowFreezePageAsync(serviceId, enabled, publicKey, secretKey);

    // --- Execution, Session, Service, Snapshot, Image, Logs, Key Functions ---
    // Async ports of our dotnet/sync Unsandbox methods (sync Name -> NameAsync;
    // sync Execute -> ExecuteCodeAsync since ExecuteAsync submits a job).

    /// <summary>Execute code and await its result (POST /execute)</summary>
    /// <param name="os">Optional target OS: "linux" or "freebsd" (null = API default linux)</param>
    public static async Task<ExecuteResult> ExecuteCodeAsync(string language, string code, string? publicKey = null, string? secretKey = null, string? os = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["language"] = language, ["code"] = code };
        try
        {
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = await ApiCallAsync("/execute", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            result = await AwaitServiceExecJobAsync(result, pk, sk).ConfigureAwait(false);
            return new ExecuteResult
            {
                Stdout = GetString(result, "stdout"),
                Stderr = GetString(result, "stderr"),
                ExitCode = GetInt(result, "exit_code"),
                Language = language,
                ExecutionTime = GetDouble(result, "execution_time"),
                Success = true
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return new ExecuteResult { Success = false, ErrorMessage = ex.Message }; }
    }

    /// <summary>Wait for async job to complete</summary>
    public static async Task<ExecuteResult?> WaitJobAsync(string jobId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            // There is no GET /jobs/:id/wait route: poll GET /jobs/:id with
            // backoff until our job reaches a terminal status.
            int[] pollDelays = { 300, 450, 700, 900, 650, 1600, 2000 };
            int pollCount = 0;
            string path = $"/jobs/{ValidatePathSegment(jobId)}";
            Dictionary<string, object> result;
            string? status;
            var deadline = System.Diagnostics.Stopwatch.StartNew();
            while (true)
            {
                if (deadline.Elapsed.TotalSeconds >= 600)
                    throw new TimeoutException($"Job {jobId} did not finish within 600s");
                await Task.Delay(pollDelays[Math.Min(pollCount, pollDelays.Length - 1)]).ConfigureAwait(false);
                pollCount++;
                result = await ApiCallAsync(path, HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
                status = GetString(result, "status");
                if (status == "completed" || status == "failed" || status == "timeout" || status == "cancelled")
                    break;
            }
            // Terminal jobs may nest stdout/stderr/exit_code under "result"; flatten when absent.
            result = UnwrapJobResult(result);
            return new ExecuteResult
            {
                Stdout = GetString(result, "stdout"),
                Stderr = GetString(result, "stderr"),
                ExitCode = GetInt(result, "exit_code"),
                ExecutionTime = GetDouble(result, "execution_time"),
                Success = status == "completed"
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    /// <summary>Get job status</summary>
    public static async Task<JobInfo?> GetJobAsync(string jobId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/jobs/{ValidatePathSegment(jobId)}", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            return new JobInfo
            {
                Id = GetString(result, "id"),
                Language = GetString(result, "language"),
                Status = GetString(result, "status"),
                CreatedAt = GetLong(result, "created_at"),
                CompletedAt = GetLong(result, "completed_at")
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    /// <summary>Cancel a running job</summary>
    public static async Task<bool> CancelJobAsync(string jobId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        // DELETE /jobs/:id cancels (there is no POST /jobs/:id/cancel route)
        try { await ApiCallAsync($"/jobs/{ValidatePathSegment(jobId)}", HttpMethod.Delete, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    /// <summary>Get available programming languages</summary>
    public static async Task<List<string>> GetLanguagesAsync(string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync("/languages", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            if (result.TryGetValue("languages", out var obj) && obj is JsonElement el)
                return el.EnumerateArray().Select(x => x.GetString() ?? "").Where(x => !string.IsNullOrEmpty(x)).ToList();
            return new List<string>();
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<string>(); }
    }

    // --- Session Functions (9) ---

    public static async Task<List<SessionInfo>> SessionListAsync(string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync("/sessions", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            var sessions = new List<SessionInfo>();
            if (result.TryGetValue("sessions", out var obj) && obj is JsonElement el)
                foreach (var s in el.EnumerateArray())
                    sessions.Add(new SessionInfo { Id = GetStr(s, "id"), Status = GetStr(s, "status"), NetworkMode = GetStr(s, "network_mode") });
            return sessions;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<SessionInfo>(); }
    }

    public static async Task<SessionInfo?> SessionGetAsync(string sessionId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/sessions/{ValidatePathSegment(sessionId)}", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            return new SessionInfo { Id = GetString(result, "id"), Status = GetString(result, "status"), NetworkMode = GetString(result, "network_mode") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<SessionInfo?> SessionCreateAsync(string? networkMode = null, string? shell = null, string? publicKey = null, string? secretKey = null, string? os = null, string? multiplexer = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["shell"] = shell ?? "bash" };
        if (networkMode != null) payload["network_mode"] = networkMode;
        if (!string.IsNullOrEmpty(multiplexer)) payload["multiplexer"] = multiplexer;
        try
        {
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = await ApiCallAsync("/sessions", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return new SessionInfo { Id = FirstString(result, "session_id", "id"), Status = "running" };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<bool> SessionDestroyAsync(string sessionId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallWithSudoAsync($"/sessions/{ValidatePathSegment(sessionId)}", HttpMethod.Delete, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> SessionFreezeAsync(string sessionId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/sessions/{ValidatePathSegment(sessionId)}/freeze", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> SessionUnfreezeAsync(string sessionId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/sessions/{ValidatePathSegment(sessionId)}/unfreeze", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> SessionBoostAsync(string sessionId, int vcpu = 2, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["vcpu"] = vcpu };
        try { await ApiCallAsync($"/sessions/{ValidatePathSegment(sessionId)}/boost", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> SessionUnboostAsync(string sessionId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/sessions/{ValidatePathSegment(sessionId)}/unboost", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<ExecuteResult?> SessionExecuteAsync(string sessionId, string command, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["language"] = "bash", ["code"] = command };
        try
        {
            var result = await ApiCallAsync($"/sessions/{ValidatePathSegment(sessionId)}/execute", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            result = await AwaitServiceExecJobAsync(result, pk, sk).ConfigureAwait(false);
            var status = GetString(result, "status");
            var failedStatus = status == "failed" || status == "timeout" || status == "cancelled";
            var exitCode = GetInt(result, "exit_code");
            if (exitCode == 0 && failedStatus) exitCode = 1;
            return new ExecuteResult
            {
                Stdout = GetString(result, "stdout"),
                Stderr = GetString(result, "stderr"),
                ExitCode = exitCode,
                Success = exitCode == 0 && !failedStatus
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    // --- Service Functions (17) ---

    public static async Task<List<ServiceInfo>> ServiceListAsync(string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync("/services", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            var services = new List<ServiceInfo>();
            if (result.TryGetValue("services", out var obj) && obj is JsonElement el)
                foreach (var s in el.EnumerateArray())
                    services.Add(new ServiceInfo { Id = GetStr(s, "id"), Name = GetStr(s, "name"), Status = GetStr(s, "status") });
            return services;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<ServiceInfo>(); }
    }

    public static async Task<ServiceInfo?> ServiceGetAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            return new ServiceInfo { Id = GetString(result, "id"), Name = GetString(result, "name"), Status = GetString(result, "status") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<string?> ServiceCreateAsync(string name, string? ports = null, string? domains = null, string? bootstrap = null, string? networkMode = null, List<Dictionary<string, string>>? inputFiles = null, string? publicKey = null, string? secretKey = null, string? os = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["name"] = name };
        if (domains != null) payload["custom_domains"] = domains.Split(',').Select(d => d.Trim()).Where(d => d.Length > 0).ToList();
        if (bootstrap != null) payload["bootstrap"] = bootstrap;
        if (networkMode != null) payload["network_mode"] = networkMode;
        if (inputFiles != null && inputFiles.Count > 0) payload["input_files"] = inputFiles;
        try
        {
            if (ports != null) payload["ports"] = ParsePorts(ports);
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = await ApiCallAsync("/services", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return FirstString(result, "service_id", "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<bool> ServiceDestroyAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallWithSudoAsync($"/services/{ValidatePathSegment(serviceId)}", HttpMethod.Delete, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ServiceFreezeAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/freeze", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ServiceUnfreezeAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/unfreeze", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ServiceLockAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/lock", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ServiceUnlockAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallWithSudoAsync($"/services/{ValidatePathSegment(serviceId)}/unlock", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ServiceSetUnfreezeOnDemandAsync(string serviceId, bool enabled, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["unfreeze_on_demand"] = enabled };
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}", new HttpMethod("PATCH"), payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    /// <summary>Show or hide our freeze page when a frozen service is visited</summary>
    public static async Task<bool> ServiceSetShowFreezePageAsync(string serviceId, bool enabled, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["show_freeze_page"] = enabled };
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}", new HttpMethod("PATCH"), payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ServiceRedeployAsync(string serviceId, string? bootstrap = null, List<Dictionary<string, string>>? inputFiles = null, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        Dictionary<string, object>? payload = null;
        if (bootstrap != null || inputFiles != null)
        {
            payload = new Dictionary<string, object>();
            if (bootstrap != null) payload["bootstrap"] = bootstrap;
            if (inputFiles != null && inputFiles.Count > 0) payload["input_files"] = inputFiles;
        }
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/redeploy", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<string?> ServiceLogsAsync(string serviceId, bool allLogs = false, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var endpoint = allLogs ? $"/services/{ValidatePathSegment(serviceId)}/logs?all=true" : $"/services/{ValidatePathSegment(serviceId)}/logs";
            var result = await ApiCallAsync(endpoint, HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            return result.ContainsKey("log") ? GetString(result, "log") : GetString(result, "logs");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<ExecuteResult?> ServiceExecuteAsync(string serviceId, string command, int timeoutMs = 30000, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["command"] = command, ["timeout"] = timeoutMs };
        try
        {
            var result = await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/execute", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            result = await AwaitServiceExecJobAsync(result, pk, sk).ConfigureAwait(false);
            var status = GetString(result, "status");
            var failedStatus = status == "failed" || status == "timeout" || status == "cancelled";
            var exitCode = GetInt(result, "exit_code");
            if (exitCode == 0 && failedStatus) exitCode = 1;
            return new ExecuteResult
            {
                Stdout = GetString(result, "stdout"),
                Stderr = GetString(result, "stderr"),
                ExitCode = exitCode,
                Success = exitCode == 0 && !failedStatus
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<string?> ServiceEnvGetAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/env", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            return GetString(result, "content");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<bool> ServiceEnvSetAsync(string serviceId, string envContent, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallTextAsync($"/services/{ValidatePathSegment(serviceId)}/env", HttpMethod.Put, envContent, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ServiceEnvDeleteAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/env", HttpMethod.Delete, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<string?> ServiceEnvExportAsync(string serviceId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/env/export", HttpMethod.Post, null, pk, sk).ConfigureAwait(false);
            return result.ContainsKey("env") ? GetString(result, "env") : GetString(result, "content");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<bool> ServiceResizeAsync(string serviceId, int vcpu, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["vcpu"] = vcpu };
        // PATCH /services/:id with {"vcpu": N} (there is no /resize route)
        try { await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}", new HttpMethod("PATCH"), payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<Dictionary<string, object>> ServiceForkAsync(
        string serviceId,
        string? name = null,
        string? ports = null,
        int? vcpu = null,
        string? networkMode = null,
        bool? start = null,
        string? publicKey = null,
        string? secretKey = null)
    {
        var sid = ValidatePathSegment(serviceId);
        var payload = new Dictionary<string, object>();
        if (!string.IsNullOrEmpty(name)) payload["name"] = name;
        if (ports != null && ports.Length > 0) payload["ports"] = ParsePorts(ports);
        if (vcpu.HasValue)
        {
            if (vcpu.Value < 1 || vcpu.Value > 8)
                throw new ArgumentException("vcpu must be between 1 and 8", nameof(vcpu));
            payload["vcpu"] = vcpu.Value;
        }
        if (!string.IsNullOrEmpty(networkMode))
        {
            if (networkMode != "zerotrust" && networkMode != "semitrusted")
                throw new ArgumentException("network_mode must be zerotrust or semitrusted", nameof(networkMode));
            payload["network_mode"] = networkMode;
        }
        if (start.HasValue) payload["start"] = start.Value;
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return await ApiCallAsync($"/services/{sid}/fork", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
    }

    private static int? ValidateMaxUnattended(int? maxUnattended)
    {
        if (!maxUnattended.HasValue) return null;
        if (maxUnattended.Value < 1 || maxUnattended.Value > 100)
            throw new ArgumentException("max_unattended must be an integer between 1 and 100", nameof(maxUnattended));
        return maxUnattended.Value;
    }

    public static async Task<Dictionary<string, object>> ServiceCronGetAsync(
        string serviceId,
        string? publicKey = null,
        string? secretKey = null)
    {
        var sid = ValidatePathSegment(serviceId);
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return await ApiCallAsync($"/services/{sid}/cron", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
    }

    public static async Task<Dictionary<string, object>> ServiceCronSetAsync(
        string serviceId,
        string schedule,
        string command,
        int? maxUnattended = null,
        string? publicKey = null,
        string? secretKey = null)
    {
        var sid = ValidatePathSegment(serviceId);
        if (string.IsNullOrWhiteSpace(schedule) || string.IsNullOrWhiteSpace(command))
            throw new ArgumentException("Schedule and command are required");
        var validatedMax = ValidateMaxUnattended(maxUnattended);
        var payload = new Dictionary<string, object>
        {
            ["entries"] = new List<Dictionary<string, object>>
            {
                new Dictionary<string, object> { ["schedule"] = schedule, ["command"] = command }
            }
        };
        if (validatedMax.HasValue) payload["max_unattended"] = validatedMax.Value;
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return await ApiCallAsync($"/services/{sid}/cron", HttpMethod.Put, payload, pk, sk).ConfigureAwait(false);
    }

    public static async Task<Dictionary<string, object>> ServiceCronSyncAsync(
        string serviceId,
        int? maxUnattended = null,
        string? publicKey = null,
        string? secretKey = null)
    {
        var sid = ValidatePathSegment(serviceId);
        var validatedMax = ValidateMaxUnattended(maxUnattended);
        var payload = new Dictionary<string, object> { ["sync_crontab"] = true };
        if (validatedMax.HasValue) payload["max_unattended"] = validatedMax.Value;
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return await ApiCallAsync($"/services/{sid}/cron", HttpMethod.Put, payload, pk, sk).ConfigureAwait(false);
    }

    public static async Task<Dictionary<string, object>> ServiceCronClearAsync(
        string serviceId,
        string? publicKey = null,
        string? secretKey = null)
    {
        var sid = ValidatePathSegment(serviceId);
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return await ApiCallAsync($"/services/{sid}/cron", HttpMethod.Delete, null, pk, sk).ConfigureAwait(false);
    }

    public static async Task<Dictionary<string, object>> ServiceForkAsync(
        string serviceId,
        string? name,
        IEnumerable<int> ports,
        int? vcpu = null,
        string? networkMode = null,
        bool? start = null,
        string? publicKey = null,
        string? secretKey = null)
    {
        var sid = ValidatePathSegment(serviceId);
        var payload = new Dictionary<string, object>();
        if (!string.IsNullOrEmpty(name)) payload["name"] = name;
        if (ports != null)
        {
            var list = new List<int>();
            foreach (var p in ports)
            {
                if (p < 1 || p > 65535)
                    throw new ArgumentException($"invalid port '{p}' (must be 1-65535)", nameof(ports));
                list.Add(p);
            }
            if (list.Count > 0) payload["ports"] = list;
        }
        if (vcpu.HasValue)
        {
            if (vcpu.Value < 1 || vcpu.Value > 8)
                throw new ArgumentException("vcpu must be between 1 and 8", nameof(vcpu));
            payload["vcpu"] = vcpu.Value;
        }
        if (!string.IsNullOrEmpty(networkMode))
        {
            if (networkMode != "zerotrust" && networkMode != "semitrusted")
                throw new ArgumentException("network_mode must be zerotrust or semitrusted", nameof(networkMode));
            payload["network_mode"] = networkMode;
        }
        if (start.HasValue) payload["start"] = start.Value;
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return await ApiCallAsync($"/services/{sid}/fork", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
    }

    public static async Task<Dictionary<string, object>> UpdateServiceDomainsAsync(string serviceId, List<string> domains, string action = "custom_domains", string? publicKey = null, string? secretKey = null)
    {
        var key = string.IsNullOrEmpty(action) ? "custom_domains" : action;
        if (key != "custom_domains" && key != "add" && key != "remove")
            throw new ArgumentException("action must be custom_domains, add, or remove", nameof(action));
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { [key] = domains ?? new List<string>() };
        return await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/domains", HttpMethod.Put, payload, pk, sk).ConfigureAwait(false);
    }

    // --- Snapshot Functions (9) ---

    public static async Task<List<SnapshotInfo>> SnapshotListAsync(string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync("/snapshots", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            var snapshots = new List<SnapshotInfo>();
            if (result.TryGetValue("snapshots", out var obj) && obj is JsonElement el)
                foreach (var s in el.EnumerateArray())
                    snapshots.Add(new SnapshotInfo { Id = GetStr(s, "id"), Name = GetStr(s, "name"), Type = GetStr(s, "source_type") });
            return snapshots;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<SnapshotInfo>(); }
    }

    public static async Task<SnapshotInfo?> SnapshotGetAsync(string snapshotId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/snapshots/{ValidatePathSegment(snapshotId)}", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            return new SnapshotInfo { Id = GetString(result, "id"), Name = GetString(result, "name"), Type = GetString(result, "source_type") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<string?> SnapshotSessionAsync(string sessionId, string? name = null, bool hot = false, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (hot) payload["hot"] = true;
        try
        {
            var result = await ApiCallAsync($"/sessions/{ValidatePathSegment(sessionId)}/snapshot", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<string?> SnapshotServiceAsync(string serviceId, string? name = null, bool hot = false, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (hot) payload["hot"] = true;
        try
        {
            var result = await ApiCallAsync($"/services/{ValidatePathSegment(serviceId)}/snapshot", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<string?> SnapshotRestoreAsync(string snapshotId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/snapshots/{ValidatePathSegment(snapshotId)}/restore", HttpMethod.Post, null, pk, sk).ConfigureAwait(false);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<bool> SnapshotDeleteAsync(string snapshotId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallWithSudoAsync($"/snapshots/{ValidatePathSegment(snapshotId)}", HttpMethod.Delete, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> SnapshotLockAsync(string snapshotId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/snapshots/{ValidatePathSegment(snapshotId)}/lock", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> SnapshotUnlockAsync(string snapshotId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallWithSudoAsync($"/snapshots/{ValidatePathSegment(snapshotId)}/unlock", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<string?> SnapshotCloneAsync(string snapshotId, string cloneType, string? name = null, string? ports = null, string? shell = null, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["type"] = cloneType };
        if (name != null) payload["name"] = name;
        if (shell != null) payload["shell"] = shell;
        try
        {
            if (ports != null) payload["ports"] = ParsePorts(ports);
            var result = await ApiCallAsync($"/snapshots/{ValidatePathSegment(snapshotId)}/clone", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return FirstString(result, "service_id", "session_id", "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    // --- Image Functions (13) ---

    public static async Task<List<ImageInfo>> ImageListAsync(string? filter = null, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var endpoint = !string.IsNullOrEmpty(filter) ? "/images/" + Uri.EscapeDataString(filter) : "/images";
        try
        {
            var result = await ApiCallAsync(endpoint, HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            var images = new List<ImageInfo>();
            if (result.TryGetValue("images", out var obj) && obj is JsonElement el)
                foreach (var img in el.EnumerateArray())
                    images.Add(new ImageInfo { Id = GetStr(img, "id"), Name = GetStr(img, "name"), Visibility = GetStr(img, "visibility") });
            return images;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<ImageInfo>(); }
    }

    public static async Task<ImageInfo?> ImageGetAsync(string imageId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            return new ImageInfo { Id = GetString(result, "id"), Name = GetString(result, "name"), Visibility = GetString(result, "visibility") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<string?> ImagePublishAsync(string sourceType, string sourceId, string? name = null, string? description = null, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["source_type"] = sourceType, ["source_id"] = sourceId };
        if (name != null) payload["name"] = name;
        if (description != null) payload["description"] = description;
        try
        {
            var result = await ApiCallAsync("/images", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return FirstString(result, "job_id", "id", "image_id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<bool> ImageDeleteAsync(string imageId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallWithSudoAsync($"/images/{ValidatePathSegment(imageId)}", HttpMethod.Delete, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ImageLockAsync(string imageId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}/lock", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ImageUnlockAsync(string imageId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { await ApiCallWithSudoAsync($"/images/{ValidatePathSegment(imageId)}/unlock", HttpMethod.Post, null, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ImageSetVisibilityAsync(string imageId, string visibility, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["visibility"] = visibility };
        try { await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}/visibility", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ImageGrantAccessAsync(string imageId, string trustedApiKey, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["api_key"] = trustedApiKey };
        try { await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}/grant", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<bool> ImageRevokeAccessAsync(string imageId, string trustedApiKey, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["api_key"] = trustedApiKey };
        try { await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}/revoke", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<List<string>> ImageListTrustedAsync(string imageId, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}/trusted", HttpMethod.Get, null, pk, sk).ConfigureAwait(false);
            if ((result.TryGetValue("trusted_keys", out var obj) || result.TryGetValue("trusted", out obj)) && obj is JsonElement el && el.ValueKind == JsonValueKind.Array)
                return el.EnumerateArray().Select(x =>
                    x.ValueKind == JsonValueKind.String ? x.GetString() ?? ""
                    : x.ValueKind == JsonValueKind.Object && x.TryGetProperty("api_key", out var ak) && ak.ValueKind == JsonValueKind.String ? ak.GetString() ?? ""
                    : "").Where(x => !string.IsNullOrEmpty(x)).ToList();
            return new List<string>();
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<string>(); }
    }

    public static async Task<bool> ImageTransferAsync(string imageId, string toApiKey, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["to_api_key"] = toApiKey };
        try { await ApiCallWithSudoAsync($"/images/{ValidatePathSegment(imageId)}/transfer", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static async Task<string?> ImageSpawnAsync(string imageId, string? name = null, string? ports = null, string? bootstrap = null, string? networkMode = null, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (bootstrap != null) payload["bootstrap"] = bootstrap;
        if (networkMode != null) payload["network_mode"] = networkMode;
        try
        {
            if (ports != null) payload["ports"] = ParsePorts(ports);
            var result = await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}/spawn", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return FirstString(result, "service_id", "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static async Task<string?> ImageCloneAsync(string imageId, string? name = null, string? description = null, string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (description != null) payload["description"] = description;
        try
        {
            var result = await ApiCallAsync($"/images/{ValidatePathSegment(imageId)}/clone", HttpMethod.Post, payload, pk, sk).ConfigureAwait(false);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    // --- PaaS Logs ---

    /// <summary>Fetch platform logs: GET {portal}/logs/{source} (all, api, portal, pool/NODE). Returns the raw JSON.</summary>
    public static async Task<string?> LogsFetchAsync(string source, int lines = 100, string? since = null, string? grep = null, string? publicKey = null, string? secretKey = null, string? level = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var (status, body) = await PortalGetAsync($"/logs/{ValidateLogSource(source)}", PaasLogsQuery(lines, since, grep, level), pk, sk).ConfigureAwait(false);
            if (status != 200) { _lastError = $"HTTP {status}: {body}"; return null; }
            return body;
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    // --- Utilities ---

    // Billing from a /keys/validate payload: "billing" when set, else derived from
    // the deprecated "tier" (-1 free, 0 demo, other credit), else "N/A".
    private static string BillingOf(Dictionary<string, object> result)
    {
        if (result.TryGetValue("billing", out var b) && b is JsonElement be && be.ValueKind == JsonValueKind.String && !string.IsNullOrEmpty(be.GetString()))
            return be.GetString()!;
        if (result.TryGetValue("tier", out var t) && t is JsonElement te && te.ValueKind == JsonValueKind.Number)
        {
            var tier = te.GetDouble();
            return tier == -1 ? "free" : tier == 0 ? "demo" : "credit";
        }
        return "N/A";
    }

    public static async Task<KeyInfo?> ValidateKeysAsync(string? publicKey = null, string? secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = await ApiCallAsync("/keys/validate", HttpMethod.Post, null, pk, sk).ConfigureAwait(false);
            return new KeyInfo
            {
                Valid = result.TryGetValue("valid", out var v) && v is JsonElement ve && ve.GetBoolean(),
                Tier = result.TryGetValue("tier", out var t) && t is JsonElement te && te.ValueKind != JsonValueKind.Null ? te.ToString() : null,
                Billing = BillingOf(result),
                RateLimitPerMinute = GetInt(result, "rate_limit"),
                ConcurrencyLimit = GetInt(result, "concurrency")
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }


    /// <summary>File extension to language, aligned with un.c (case-sensitive: ".R" and ".r")</summary>
    public static readonly IReadOnlyDictionary<string, string> ExtMap = new Dictionary<string, string>
    {
        [".py"] = "python",
        [".js"] = "javascript", [".mjs"] = "javascript", [".cjs"] = "javascript",
        [".ts"] = "typescript",
        [".rb"] = "ruby",
        [".php"] = "php",
        [".pl"] = "perl", [".pm"] = "perl",
        [".raku"] = "raku", [".rakumod"] = "raku", [".p6"] = "raku", [".pl6"] = "raku",
        [".sh"] = "bash", [".bash"] = "bash",
        [".r"] = "r", [".R"] = "r",
        [".lua"] = "lua",
        [".go"] = "go",
        [".rs"] = "rust",
        [".c"] = "c",
        [".cpp"] = "cpp", [".cc"] = "cpp", [".cxx"] = "cpp",
        [".java"] = "java",
        [".kt"] = "kotlin", [".kts"] = "kotlin",
        [".m"] = "objc",
        [".cs"] = "csharp",
        [".fs"] = "fsharp", [".fsx"] = "fsharp",
        [".hs"] = "haskell",
        [".ml"] = "ocaml",
        [".clj"] = "clojure",
        [".scm"] = "scheme", [".ss"] = "scheme",
        [".erl"] = "erlang",
        [".ex"] = "elixir", [".exs"] = "elixir",
        [".jl"] = "julia",
        [".d"] = "d",
        [".nim"] = "nim",
        [".zig"] = "zig",
        [".v"] = "v",
        [".cr"] = "crystal",
        [".dart"] = "dart",
        [".groovy"] = "groovy",
        [".f"] = "fortran", [".f90"] = "fortran", [".f95"] = "fortran",
        [".f03"] = "fortran", [".f08"] = "fortran",
        [".lisp"] = "commonlisp", [".cl"] = "commonlisp",
        [".lsp"] = "lumbda",
        [".cob"] = "cobol", [".cbl"] = "cobol",
        [".tcl"] = "tcl",
        [".awk"] = "awk",
        [".pro"] = "prolog", [".p"] = "prolog",
        [".4th"] = "forth", [".forth"] = "forth", [".fth"] = "forth",
        [".ps1"] = "powershell"
    };

    /// <summary>Detect language from filename extension</summary>
    public static string? DetectLanguage(string filename)
    {
        var compound = CompoundLanguage(filename);
        if (compound != null) return compound;
        var ext = Path.GetExtension(filename);
        return ExtMap.TryGetValue(ext, out var lang) ? lang : null;
    }

    // --- Async helpers shared by our library methods ---

    /// <summary>.deno.ts -> deno, .dotnet.cs -> dotnet (case-insensitive), else null.</summary>
    public static string? CompoundLanguage(string? filename)
    {
        if (filename == null) return null;
        var lower = filename.ToLowerInvariant();
        if (lower.EndsWith(".deno.ts")) return "deno";
        if (lower.EndsWith(".dotnet.cs")) return "dotnet";
        return null;
    }

    /// <summary>First non-empty string value among keys, or null when none is present.</summary>
    public static string? FirstString(Dictionary<string, object>? result, params string[] keys)
    {
        if (result == null) return null;
        foreach (var k in keys)
        {
            if (result.TryGetValue(k, out var v) && v is JsonElement el && el.ValueKind == JsonValueKind.String)
            {
                var str = el.GetString();
                if (!string.IsNullOrEmpty(str)) return str;
            }
        }
        return null;
    }

    /// <summary>Validate a platform log source: all, api, portal or pool/NODE (NODE a safe path segment).</summary>
    public static string ValidateLogSource(string? source)
    {
        var raw = source ?? "";
        if (raw == "all" || raw == "api" || raw == "portal") return raw;
        if (raw.StartsWith("pool/"))
        {
            ValidatePathSegment(raw.Substring(5));
            return raw;
        }
        throw new ArgumentException($"Invalid log source: '{source}'");
    }

    /// <summary>
    /// POST /services/:id/execute may answer 202 with only a job_id; poll
    /// GET /jobs/:job_id until a terminal status before reading stdout/stderr.
    /// </summary>
    private static async Task<Dictionary<string, object>> AwaitServiceExecJobAsync(Dictionary<string, object> result, string publicKey, string secretKey)
    {
        if (result.ContainsKey("stdout")) return result;
        var jobId = FirstString(result, "job_id");
        if (jobId == null) return UnwrapJobResult(result);
        var path = $"/jobs/{ValidatePathSegment(jobId)}";
        int[] pollDelays = { 300, 450, 700, 900, 650, 1600, 2000 };
        int pollCount = 0;
        var deadline = System.Diagnostics.Stopwatch.StartNew();
        while (true)
        {
            if (deadline.Elapsed.TotalSeconds >= 600)
                throw new TimeoutException($"Job {jobId} did not finish within 600s");
            await Task.Delay(pollDelays[Math.Min(pollCount, pollDelays.Length - 1)]).ConfigureAwait(false);
            pollCount++;
            var job = await ApiCallAsync(path, HttpMethod.Get, null, publicKey, secretKey).ConfigureAwait(false);
            var status = FirstString(job, "status");
            if (status == "completed" || status == "failed" || status == "timeout" || status == "cancelled")
                return UnwrapJobResult(job);
        }
    }

    /// <summary>Merge a nested "result" object up to top level when "stdout" is absent.</summary>
    private static Dictionary<string, object> UnwrapJobResult(Dictionary<string, object> job)
    {
        if (job.ContainsKey("stdout")) return job;
        if (!job.TryGetValue("result", out var inner) || inner is not JsonElement innerEl || innerEl.ValueKind != JsonValueKind.Object)
            return job;
        var merged = new Dictionary<string, object>(job);
        foreach (var prop in innerEl.EnumerateObject()) merged[prop.Name] = prop.Value.Clone();
        return merged;
    }

    /// <summary>Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash)</summary>
    public static string PortalBase { get; } = (Environment.GetEnvironmentVariable("UNSANDBOX_PORTAL_URL") is { Length: > 0 } portalEnv ? portalEnv : "https://unsandbox.com").TrimEnd('/');
    private static readonly HttpClient _portalClient = new(new HttpClientHandler { AllowAutoRedirect = false }) { Timeout = TimeSpan.FromMinutes(5) };

    /// <summary>"?lines=..&amp;since=..&amp;grep=..&amp;level=.." percent-encoded, empty values omitted</summary>
    public static string PaasLogsQuery(int? lines, string? since, string? grep, string? level)
    {
        var parts = new List<string>();
        if (lines.HasValue) parts.Add($"lines={lines.Value}");
        foreach (var (k, v) in new[] { ("since", since), ("grep", grep), ("level", level) })
            if (!string.IsNullOrEmpty(v)) parts.Add($"{k}={Uri.EscapeDataString(v)}");
        return parts.Count > 0 ? "?" + string.Join("&", parts) : "";
    }

    /// <summary>Signed GET request on the portal; HMAC covers the path only (no query)</summary>
    public static HttpRequestMessage PortalRequest(string path, string query, string publicKey, string secretKey)
    {
        var request = new HttpRequestMessage(HttpMethod.Get, PortalBase + path + query);
        var timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        request.Headers.Add("Authorization", $"Bearer {publicKey}");
        request.Headers.Add("X-Timestamp", timestamp.ToString());
        request.Headers.Add("X-Signature", HmacSign(secretKey, $"{timestamp}:GET:{path}:"));
        return request;
    }

    public static async Task<(int, string)> PortalGetAsync(string path, string query, string publicKey, string secretKey)
    {
        using var request = PortalRequest(path, query, publicKey, secretKey);
        using var response = await _portalClient.SendAsync(request).ConfigureAwait(false);
        var body = await response.Content.ReadAsStringAsync().ConfigureAwait(false);
        return ((int)response.StatusCode, body);
    }

    public static string HmacSign(string secretKey, string message)
    {
        using var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey));
        return Convert.ToHexString(hmac.ComputeHash(Encoding.UTF8.GetBytes(message))).ToLowerInvariant();
    }

    /// <summary>True when GET /health answers 2xx</summary>
    public static async Task<bool> HealthCheckAsync()
    {
        try
        {
            using var request = new HttpRequestMessage(HttpMethod.Get, "/health");
            using var response = await _httpClient.SendAsync(request).ConfigureAwait(false);
            return response.IsSuccessStatusCode;
        }
        catch { return false; }
    }

    // --- Internal Helpers ---

    // Credential resolution (same tiers as our CLI and sync SDK):
    //   1. explicit publicKey/secretKey arguments
    //   2. UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY environment variables
    //   3. ~/.unsandbox/accounts.csv (row UNSANDBOX_ACCOUNT, default 0)
    //   4. ./accounts.csv (same row)
    // Falls back to whatever partial values exist (legacy UNSANDBOX_API_KEY as public key).
    private static (string, string) ResolveKeys(string? publicKey, string? secretKey)
    {
        if (!string.IsNullOrEmpty(publicKey) && !string.IsNullOrEmpty(secretKey))
            return (publicKey, secretKey);

        var envPk = Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY");
        var envSk = Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY");
        if (!string.IsNullOrEmpty(envPk) && !string.IsNullOrEmpty(envSk))
            return (envPk, envSk);

        var index = 0;
        var acctEnv = Environment.GetEnvironmentVariable("UNSANDBOX_ACCOUNT");
        if (!string.IsNullOrEmpty(acctEnv) && int.TryParse(acctEnv, out var parsed) && parsed >= 0)
            index = parsed;

        var home = Environment.GetEnvironmentVariable("HOME");
        if (string.IsNullOrEmpty(home)) home = Environment.GetEnvironmentVariable("USERPROFILE");
        if (!string.IsNullOrEmpty(home))
        {
            var homeCreds = LoadAccountsCsv(Path.Combine(home, ".unsandbox", "accounts.csv"), index);
            if (homeCreds is { } hc) return hc;
        }
        var localCreds = LoadAccountsCsv("accounts.csv", index);
        if (localCreds is { } lc) return lc;

        var pk = publicKey ?? envPk ?? Environment.GetEnvironmentVariable("UNSANDBOX_API_KEY") ?? "";
        var sk = secretKey ?? envSk ?? "";
        return (pk, sk);
    }

    /// <summary>Row <paramref name="index"/> (skipping blanks and # comments) of an accounts.csv as (public, secret), or null.</summary>
    private static (string, string)? LoadAccountsCsv(string path, int index)
    {
        try
        {
            if (!File.Exists(path)) return null;
            var row = 0;
            foreach (var rawLine in File.ReadLines(path))
            {
                var line = rawLine.Trim();
                if (line.Length == 0 || line.StartsWith("#")) continue;
                if (row == index)
                {
                    var parts = line.Split(',');
                    if (parts.Length >= 2)
                    {
                        var pk = parts[0].Trim();
                        var sk = parts[1].Trim();
                        if (pk.Length > 0 && sk.Length > 0) return (pk, sk);
                    }
                    return null;
                }
                row++;
            }
        }
        catch (IOException) { }
        catch (UnauthorizedAccessException) { }
        return null;
    }

    // Destructive/unlock operations may answer HTTP 428 with a sudo OTP
    // challenge. Interactive callers are prompted for our emailed one-time
    // code and our request is retried with X-Sudo-OTP / X-Sudo-Challenge;
    // non-interactive callers get a clear error instead of a hang.
    private static async Task<Dictionary<string, object>> ApiCallWithSudoAsync(string endpoint, HttpMethod method, Dictionary<string, object>? data, string publicKey, string secretKey)
    {
        try
        {
            return await ApiCallAsync(endpoint, method, data, publicKey, secretKey).ConfigureAwait(false);
        }
        catch (UnsandboxApiException ex) when (ex.StatusCode == 428)
        {
            string? challengeId = null;
            try
            {
                using var doc = JsonDocument.Parse(ex.ResponseBody);
                if (doc.RootElement.ValueKind == JsonValueKind.Object
                    && doc.RootElement.TryGetProperty("challenge_id", out var cid)
                    && cid.ValueKind == JsonValueKind.String)
                    challengeId = cid.GetString();
            }
            catch { }

            if (Console.IsInputRedirected)
                throw new Exception("Sudo confirmation required (HTTP 428) but no interactive terminal is available to enter our one-time code");

            Console.Error.WriteLine("Confirmation required. Check your email for a one-time code.");
            Console.Error.Write("Enter OTP: ");
            var otp = Console.ReadLine()?.Trim();
            if (string.IsNullOrEmpty(otp))
                throw new Exception("Sudo confirmation cancelled (no OTP entered)");

            return await ApiCallAsync(endpoint, method, data, publicKey, secretKey, otp, challengeId).ConfigureAwait(false);
        }
    }

    private static async Task ApiCallTextAsync(string endpoint, HttpMethod method, string body, string publicKey, string secretKey)
    {
        using var request = new HttpRequestMessage(method, endpoint);
        request.Content = new StringContent(body, Encoding.UTF8, "text/plain");

        var timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        // Server verifies HMAC against our path without its query string
        request.Headers.Add("Authorization", $"Bearer {publicKey}");
        request.Headers.Add("X-Timestamp", timestamp.ToString());
        request.Headers.Add("X-Signature", HmacSign(secretKey, $"{timestamp}:{method.Method}:{endpoint.Split('?')[0]}:{body}"));

        using var response = await _httpClient.SendAsync(request).ConfigureAwait(false);
        if (!response.IsSuccessStatusCode)
        {
            var responseBody = await response.Content.ReadAsStringAsync().ConfigureAwait(false);
            throw UnsandboxApiException.FromResponse(response, responseBody);
        }
    }

    private static async Task<Dictionary<string, object>> ApiCallAsync(string endpoint, HttpMethod method, Dictionary<string, object>? data, string publicKey, string secretKey, string? sudoOtp = null, string? sudoChallengeId = null)
    {
        var body = data != null ? JsonSerializer.Serialize(data, _jsonOptions) : "";
        using var request = new HttpRequestMessage(method, endpoint);
        if (data != null) request.Content = new StringContent(body, Encoding.UTF8, "application/json");

        if (!string.IsNullOrEmpty(secretKey))
        {
            var timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            // Server verifies HMAC against our path without its query string
            var message = $"{timestamp}:{method.Method}:{endpoint.Split('?')[0]}:{body}";
            using var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey));
            var signature = Convert.ToHexString(hmac.ComputeHash(Encoding.UTF8.GetBytes(message))).ToLowerInvariant();
            request.Headers.Add("Authorization", $"Bearer {publicKey}");
            request.Headers.Add("X-Timestamp", timestamp.ToString());
            request.Headers.Add("X-Signature", signature);
        }
        else
        {
            request.Headers.Add("Authorization", $"Bearer {publicKey}");
        }

        if (!string.IsNullOrEmpty(sudoOtp))
        {
            request.Headers.Add("X-Sudo-OTP", sudoOtp);
            if (!string.IsNullOrEmpty(sudoChallengeId))
                request.Headers.Add("X-Sudo-Challenge", sudoChallengeId);
        }

        using var response = await _httpClient.SendAsync(request).ConfigureAwait(false);
        var responseBody = await response.Content.ReadAsStringAsync().ConfigureAwait(false);

        if (!response.IsSuccessStatusCode)
            throw UnsandboxApiException.FromResponse(response, responseBody);

        if (string.IsNullOrWhiteSpace(responseBody)) return new Dictionary<string, object>();
        using var doc = JsonDocument.Parse(responseBody);
        if (doc.RootElement.ValueKind == JsonValueKind.Array)
            return new Dictionary<string, object> { ["items"] = doc.RootElement.Clone() };
        if (doc.RootElement.ValueKind != JsonValueKind.Object)
            return new Dictionary<string, object>();
        return doc.RootElement.EnumerateObject().ToDictionary(p => p.Name, p => (object)p.Value.Clone());
    }

    private static string? GetString(Dictionary<string, object> result, string key)
        => result.TryGetValue(key, out var v) && v is JsonElement el && el.ValueKind == JsonValueKind.String ? el.GetString() : null;

    private static string GetStr(JsonElement el, string prop)
        => el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var p) && p.ValueKind == JsonValueKind.String ? p.GetString() ?? "" : "";

    private static int GetInt(Dictionary<string, object> result, string key)
        => result.TryGetValue(key, out var v) && v is JsonElement el && el.ValueKind == JsonValueKind.Number && el.TryGetInt32(out var i) ? i : 0;

    private static long GetLong(Dictionary<string, object> result, string key)
        => result.TryGetValue(key, out var v) && v is JsonElement el && el.ValueKind == JsonValueKind.Number && el.TryGetInt64(out var i) ? i : 0;

    private static double GetDouble(Dictionary<string, object> result, string key)
        => result.TryGetValue(key, out var v) && v is JsonElement el && el.ValueKind == JsonValueKind.Number && el.TryGetDouble(out var d) ? d : 0;
}
