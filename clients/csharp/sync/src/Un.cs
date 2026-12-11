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


// Un.cs - Unsandbox CLI Client (C# Implementation)
// Compile: csc Un.cs (or mcs Un.cs on Linux)
// Run: Un.exe [options] <source_file>
// Requires: UNSANDBOX_API_KEY environment variable

using System;
using System.Collections.Generic;
using System.IO;
using System.Net;
using System.Text;
using System.Security.Cryptography;

class Un
{
    private static readonly string API_BASE = ResolveApiBase();

    internal static string ResolveApiBase()
    {
        string url = Environment.GetEnvironmentVariable("UNSANDBOX_API_URL");
        if (string.IsNullOrEmpty(url)) url = "https://api.unsandbox.com";
        return url.TrimEnd('/');
    }
    private const string PORTAL_BASE = "https://unsandbox.com";
    private const string BLUE = "\x1B[34m";
    private const string RED = "\x1B[31m";
    private const string GREEN = "\x1B[32m";
    private const string YELLOW = "\x1B[33m";
    private const string RESET = "\x1B[0m";

    private static readonly Dictionary<string, string> ExtMap = new Dictionary<string, string>
    {
        {".py", "python"},
        {".js", "javascript"}, {".mjs", "javascript"}, {".cjs", "javascript"},
        {".ts", "typescript"},
        {".rb", "ruby"},
        {".php", "php"},
        {".pl", "perl"}, {".pm", "perl"},
        {".raku", "raku"}, {".rakumod", "raku"}, {".p6", "raku"}, {".pl6", "raku"},
        {".sh", "bash"}, {".bash", "bash"},
        {".r", "r"}, {".R", "r"},
        {".lua", "lua"},
        {".go", "go"},
        {".rs", "rust"},
        {".c", "c"},
        {".cpp", "cpp"}, {".cc", "cpp"}, {".cxx", "cpp"},
        {".java", "java"},
        {".kt", "kotlin"}, {".kts", "kotlin"},
        {".m", "objc"},
        {".cs", "csharp"},
        {".fs", "fsharp"}, {".fsx", "fsharp"},
        {".hs", "haskell"},
        {".ml", "ocaml"},
        {".clj", "clojure"},
        {".scm", "scheme"}, {".ss", "scheme"},
        {".erl", "erlang"},
        {".ex", "elixir"}, {".exs", "elixir"},
        {".jl", "julia"},
        {".d", "d"},
        {".nim", "nim"},
        {".zig", "zig"},
        {".v", "v"},
        {".cr", "crystal"},
        {".dart", "dart"},
        {".groovy", "groovy"},
        {".f", "fortran"}, {".f90", "fortran"}, {".f95", "fortran"},
        {".f03", "fortran"}, {".f08", "fortran"},
        {".lisp", "commonlisp"}, {".cl", "commonlisp"},
        {".lsp", "lumbda"},
        {".cob", "cobol"}, {".cbl", "cobol"},
        {".tcl", "tcl"},
        {".awk", "awk"},
        {".pro", "prolog"}, {".p", "prolog"},
        {".4th", "forth"}, {".forth", "forth"}, {".fth", "forth"},
        {".ps1", "powershell"}
    };

    static bool TryParseAccountIndex(string raw, out int value)
    {
        value = -1;
        if (string.IsNullOrEmpty(raw)) return false;
        for (int idx = 0; idx < raw.Length; idx++)
        {
            if (raw[idx] < '0' || raw[idx] > '9') return false;
        }
        return int.TryParse(raw, out value) && value >= 0;
    }

    static void Main(string[] args)
    {
        try
        {
            int preIdx = 0;
            int preAccount = -1;
            while (preIdx < args.Length)
            {
                string a = args[preIdx];
                if (a == "--account")
                {
                    if (preIdx + 1 >= args.Length)
                    {
                        Console.Error.WriteLine($"{RED}Error: --account requires a non-negative integer{RESET}");
                        Environment.Exit(1);
                    }
                    int parsedAcct;
                    if (!TryParseAccountIndex(args[preIdx + 1], out parsedAcct))
                    {
                        Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                        Environment.Exit(1);
                    }
                    preAccount = parsedAcct;
                    preIdx += 2;
                }
                else if (a.StartsWith("--account="))
                {
                    int parsedAcct;
                    if (!TryParseAccountIndex(a.Substring("--account=".Length), out parsedAcct))
                    {
                        Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                        Environment.Exit(1);
                    }
                    preAccount = parsedAcct;
                    preIdx += 1;
                }
                else
                {
                    break;
                }
            }

            if (preIdx < args.Length && args[preIdx] == "paas")
            {
                var rest = new string[args.Length - preIdx - 1];
                Array.Copy(args, preIdx + 1, rest, 0, rest.Length);
                Environment.Exit(CmdPaas(rest, preAccount));
            }

            var parsedArgs = ParseArgs(args);

            if (parsedArgs.Command == "session")
            {
                CmdSession(parsedArgs);
            }
            else if (parsedArgs.Command == "service")
            {
                CmdService(parsedArgs);
            }
            else if (parsedArgs.Command == "snapshot")
            {
                CmdSnapshot(parsedArgs);
            }
            else if (parsedArgs.Command == "image")
            {
                CmdImage(parsedArgs);
            }
            else if (parsedArgs.Command == "key")
            {
                if (parsedArgs.KeyRotate) CmdKeyRotate(parsedArgs);
                else CmdKey(parsedArgs);
            }
            else if (parsedArgs.Command == "languages")
            {
                CmdLanguages(parsedArgs);
            }
            else if (parsedArgs.SourceFile != null)
            {
                CmdExecute(parsedArgs);
            }
            else
            {
                PrintHelp();
                Environment.Exit(1);
            }
        }
        catch (Exception ex)
        {
            Console.Error.WriteLine($"{RED}Error: {ex.Message}{RESET}");
            Environment.Exit(1);
        }
    }

    static void CmdExecute(Args args)
    {
        var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);
        string code = File.ReadAllText(args.SourceFile);
        string language = DetectLanguage(args.SourceFile);

        var payload = new Dictionary<string, object>
        {
            ["language"] = language,
            ["code"] = code
        };

        if (args.Env.Count > 0)
        {
            var envVars = new Dictionary<string, string>();
            foreach (var e in args.Env)
            {
                var parts = e.Split(new[] { '=' }, 2);
                if (parts.Length == 2)
                {
                    envVars[parts[0]] = parts[1];
                }
            }
            if (envVars.Count > 0)
            {
                payload["env"] = envVars;
            }
        }

        if (args.Files.Count > 0 || args.FilePaths.Count > 0)
        {
            payload["input_files"] = BuildInputFiles(args.Files, args.FilePaths);
        }

        if (args.Artifacts)
        {
            payload["return_artifact"] = true;
        }
        if (args.Network != null)
        {
            payload["network_mode"] = args.Network;
        }
        if (args.Os != null)
        {
            payload["os"] = args.Os;
        }
        if (args.Vcpu > 0)
        {
            payload["vcpu"] = args.Vcpu;
        }

        var result = ApiRequest("/execute", "POST", payload, publicKey, secretKey);
        // HTTP 202 answers with only a job_id: poll until terminal
        result = AwaitServiceExecJob(result, p => ApiRequest(p, "GET", null, publicKey, secretKey));

        if (result.ContainsKey("stdout") && !string.IsNullOrEmpty((string)result["stdout"]))
        {
            Console.Write($"{BLUE}{result["stdout"]}{RESET}");
        }
        if (result.ContainsKey("stderr") && !string.IsNullOrEmpty((string)result["stderr"]))
        {
            Console.Error.Write($"{RED}{result["stderr"]}{RESET}");
        }

        if (args.Artifacts && result.ContainsKey("artifacts"))
        {
            var artifacts = result["artifacts"] as List<object>;
            string outDir = args.OutputDir ?? ".";
            Directory.CreateDirectory(outDir);
            foreach (Dictionary<string, object> artifact in artifacts)
            {
                string filename = artifact.ContainsKey("filename") ? artifact["filename"] as string : null;
                if (!IsSafeArtifactFilename(filename))
                {
                    Console.Error.WriteLine($"{RED}Error: refusing unsafe artifact filename '{filename ?? "(null)"}'{RESET}");
                    Environment.Exit(1);
                }
                byte[] content = Convert.FromBase64String((string)artifact["content_base64"]);
                // filename is a validated basename, so our path stays inside outDir
                string path = Path.Combine(outDir, filename);
                try
                {
                    // Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
                    WritePrivateFile(path, content, "700");
                }
                catch (Exception e)
                {
                    Console.Error.WriteLine($"{RED}Error: could not write artifact {path}: {e.Message}{RESET}");
                    Environment.Exit(1);
                }
                Console.Error.WriteLine($"{GREEN}Saved: {path}{RESET}");
            }
        }

        int exitCode = 0;
        if (result.ContainsKey("exit_code") && result["exit_code"] != null)
        {
            try
            {
                double raw = Convert.ToDouble(result["exit_code"], System.Globalization.CultureInfo.InvariantCulture);
                exitCode = (raw == Math.Floor(raw) && raw >= int.MinValue && raw <= int.MaxValue) ? (int)raw : 1;
            }
            catch (Exception)
            {
                exitCode = 1;
            }
        }
        string jobStatus = result.ContainsKey("status") ? result["status"] as string : null;
        if (exitCode == 0 && (jobStatus == "failed" || jobStatus == "timeout" || jobStatus == "cancelled"))
        {
            exitCode = 1;
        }
        int finalExit = (exitCode == 0) ? 0 : ((exitCode >= 1 && exitCode <= 255) ? exitCode : 1);
        Environment.Exit(finalExit);
    }

    static void CmdSession(Args args)
    {
        var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

        if (args.SessionList)
        {
            var result = ApiRequest("/sessions", "GET", null, publicKey, secretKey);
            var sessions = result.ContainsKey("sessions") ? result["sessions"] as List<object> : null;
            if (sessions == null || sessions.Count == 0)
            {
                Console.WriteLine("No active sessions");
            }
            else
            {
                Console.WriteLine("{0,-40} {1,-10} {2,-10} {3}", "ID", "Shell", "Status", "Created");
                foreach (Dictionary<string, object> s in sessions)
                {
                    Console.WriteLine("{0,-40} {1,-10} {2,-10} {3}",
                        s.ContainsKey("id") ? s["id"] : "N/A",
                        s.ContainsKey("shell") ? s["shell"] : "N/A",
                        s.ContainsKey("status") ? s["status"] : "N/A",
                        s.ContainsKey("created_at") ? s["created_at"] : "N/A");
                }
            }
            return;
        }

        if (args.SessionKill != null)
        {
            ApiRequest($"/sessions/{Un.Seg(args.SessionKill)}", "DELETE", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Session terminated: {args.SessionKill}{RESET}");
            return;
        }

        if (args.SessionBoost != null)
        {
            int vcpu = args.VcpuSpecified ? args.Vcpu : 2;
            if (vcpu < 1 || vcpu > 8)
            {
                Console.Error.WriteLine($"{RED}Error: vCPU must be between 1 and 8{RESET}");
                Environment.Exit(1);
            }
            var boostPayload = new Dictionary<string, object> { ["vcpu"] = vcpu };
            ApiRequest($"/sessions/{Un.Seg(args.SessionBoost)}/boost", "POST", boostPayload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Session boosted to {vcpu} vCPU: {args.SessionBoost}{RESET}");
            return;
        }

        if (args.SessionUnboost != null)
        {
            ApiRequest($"/sessions/{Un.Seg(args.SessionUnboost)}/unboost", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Session unboosted: {args.SessionUnboost}{RESET}");
            return;
        }

        if (args.SessionSnapshot != null)
        {
            var snapPayload = new Dictionary<string, object> { ["hot"] = args.SnapshotHot };
            if (args.SnapshotName != null) snapPayload["name"] = args.SnapshotName;
            var snapResult = ApiRequest($"/sessions/{Un.Seg(args.SessionSnapshot)}/snapshot", "POST", snapPayload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Snapshot created: {IdFrom(snapResult, "snapshot_id", "id")}{RESET}");
            return;
        }

        if (args.ServiceSleep != null)
        {
            ApiRequest($"/sessions/{Un.Seg(args.ServiceSleep)}/freeze", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Session frozen: {args.ServiceSleep}{RESET}");
            return;
        }

        if (args.ServiceWake != null)
        {
            ApiRequest($"/sessions/{Un.Seg(args.ServiceWake)}/unfreeze", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Session unfreezing: {args.ServiceWake}{RESET}");
            return;
        }

        var payload = new Dictionary<string, object>
        {
            ["shell"] = args.SessionShell ?? "bash"
        };
        if (args.Network != null)
        {
            payload["network_mode"] = args.Network;
        }
        if (args.Os != null)
        {
            payload["os"] = args.Os;
        }
        if (args.Vcpu > 0)
        {
            payload["vcpu"] = args.Vcpu;
        }
        if (args.SessionTmux)
        {
            payload["multiplexer"] = "tmux";
        }
        else if (args.SessionScreen)
        {
            payload["multiplexer"] = "screen";
        }
        if (args.Files.Count > 0 || args.FilePaths.Count > 0)
        {
            payload["input_files"] = BuildInputFiles(args.Files, args.FilePaths);
        }

        Console.WriteLine($"{YELLOW}Creating session...{RESET}");
        var createResult = ApiRequest("/sessions", "POST", payload, publicKey, secretKey);
        Console.WriteLine($"{GREEN}Session created: {IdFrom(createResult, "session_id", "id")}{RESET}");
        Console.WriteLine($"{YELLOW}(Interactive sessions require WebSocket - use un2 for full support){RESET}");
    }

    static void CmdKey(Args args)
    {
        var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

        if (args.KeyBuyCredit)
        {
            // key --buy-credit: open our portal's buy credit page
            string url = $"{PORTAL_BASE}/buy-credit?key={Uri.EscapeDataString(publicKey ?? "")}";
            Console.WriteLine("Opening buy credit page in browser...");
            Console.WriteLine($"If browser doesn't open, visit: {url}");
            try { OpenBrowser(url); } catch (Exception) { }
            return;
        }

        int code;
        Dictionary<string, object> result;
        try
        {
            (code, result) = SignedPost(publicKey, secretKey ?? "", "/keys/validate", "", null, null);
        }
        catch (WebException ex)
        {
            Console.Error.WriteLine($"{RED}Error: {ex.Message}{RESET}");
            Environment.Exit(1);
            return;
        }

        string state, reason;
        if (code == 200)
        {
            state = Field(result, "status") ?? (result.ContainsKey("valid") && result["valid"] is bool v && v ? "active" : "invalid");
            reason = $"status {state}";
        }
        else if (code == 401)
        {
            reason = Field(result, "error") ?? "unauthorized";
            state = (reason == ":expired" || reason == "expired") ? "expired"
                : (reason == ":suspended" || reason == "suspended") ? "suspended" : "invalid";
        }
        else
        {
            string msg = Field(result, "error") ?? Field(result, "message");
            Console.Error.WriteLine($"{RED}Error: HTTP {code}{(msg != null ? " " + msg : "")}{RESET}");
            Environment.Exit(4);
            return;
        }

        if (state == "expired")
        {
            Console.WriteLine($"{RED}Expired{RESET}");
            Console.WriteLine($"Public Key: {publicKey}");
            Console.WriteLine($"{YELLOW}To buy credit: Visit {PORTAL_BASE}/buy-credit?key={publicKey}{RESET}");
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
        if (result.ContainsKey("valid_through") && (result["valid_through"] is int || result["valid_through"] is long || result["valid_through"] is double))
        {
            long secs = Convert.ToInt64(result["valid_through"]) / 1000;
            expires = DateTimeOffset.FromUnixTimeSeconds(secs).UtcDateTime.ToString("yyyy-MM-dd'T'HH:mm:ss'Z'", System.Globalization.CultureInfo.InvariantCulture);
            long left = secs - DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            remaining = left <= 0 ? "expired" : $"{left / 86400}d {left % 86400 / 3600}h {left % 3600 / 60}m";
        }

        Console.WriteLine($"{GREEN}Valid{RESET}");
        Console.WriteLine($"Public Key: {publicKey}");
        string billing = Unsandbox.BillingOf(result);
        Console.WriteLine($"Billing: {billing}");
        Console.WriteLine($"Concurrency: {Field(result, "concurrency") ?? "N/A"}");
        string creditUsd = Field(result, "credit_balance_usd");
        if (billing == "credit" && creditUsd != null) Console.WriteLine($"Credit: ${creditUsd}");
        Console.WriteLine($"Status: {Field(result, "status") ?? "N/A"}");
        Console.WriteLine($"Expires: {expires}");
        Console.WriteLine($"Time Remaining: {remaining}");
    }

    [System.Runtime.InteropServices.DllImport("libc", SetLastError = true)]
    static extern int chmod(string path, uint mode);

    [System.Runtime.InteropServices.DllImport("libc", SetLastError = true)]
    static extern int rename(string oldpath, string newpath);

    [System.Runtime.InteropServices.DllImport("libc")]
    static extern uint umask(uint mask);

    // The accounts.csv the CLI's credentials came from, or null (flags / env vars).
    // Mirrors GetApiKeys' tiers.
    static string CredentialsCsvPath(Args args)
    {
        int index = args.Account;
        if (index < 0)
        {
            if (!string.IsNullOrEmpty(Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY")) &&
                !string.IsNullOrEmpty(Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY")))
                return null;
            index = 0;
            string acctEnv = Environment.GetEnvironmentVariable("UNSANDBOX_ACCOUNT");
            if (!string.IsNullOrEmpty(acctEnv) && int.TryParse(acctEnv, out int parsedIdx))
                index = parsedIdx;
        }
        string home = GetHomeDir();
        var paths = new List<string>();
        if (home != null) paths.Add(Path.Combine(home, ".unsandbox", "accounts.csv"));
        paths.Add("accounts.csv");
        foreach (string path in paths)
        {
            var (pk, sk) = LoadAccountsCSV(path, index);
            if (!string.IsNullOrEmpty(pk) && !string.IsNullOrEmpty(sk))
                return path;
        }
        return null;
    }

    // Replace the secret on the line whose first field is publicKey. Every other
    // line, field, comment and the order stay as they are. Atomic 0600 write (WritePrivateFile).
    static bool RewriteAccountsCsv(string path, string publicKey, string newSecret)
    {
        string[] lines = File.ReadAllText(path).Split('\n');
        bool changed = false;
        for (int j = 0; j < lines.Length; j++)
        {
            string stripped = lines[j].Trim();
            if (stripped.Length == 0 || stripped.StartsWith("#")) continue;
            string[] fields = lines[j].Split(',');
            if (fields.Length >= 2 && fields[0].Trim() == publicKey)
            {
                fields[1] = newSecret;
                lines[j] = string.Join(",", fields);
                changed = true;
                break;
            }
        }
        if (!changed) return false;
        WritePrivateFile(path, string.Join("\n", lines));
        return true;
    }

    [System.Runtime.InteropServices.DllImport("libc", SetLastError = true)]
    static extern IntPtr readlink(string path, byte[] buf, IntPtr bufsiz);

    static bool IsUnixLike()
    {
        return Environment.OSVersion.Platform == PlatformID.Unix || Environment.OSVersion.Platform == PlatformID.MacOSX;
    }

    // Validate one resource ID before it is interpolated into an API path. Rejects
    // empty, "." / "..", separators ("/" "\\"), "?" / "#" and control/whitespace, so an
    // ID can never retarget our request at another endpoint.
    internal static string Seg(string id)
    {
        if (string.IsNullOrEmpty(id) || id == "." || id == "..")
            throw new ArgumentException($"Invalid resource ID: '{id}'");
        foreach (char c in id)
        {
            if (c == '/' || c == '\\' || c == '?' || c == '#' || c == '%' || char.IsControl(c) || char.IsWhiteSpace(c))
                throw new ArgumentException($"Invalid resource ID: '{id}'");
        }
        return id;
    }

    // Read a file, refusing it when our path itself is a symlink.
    internal static string ReadPrivateFile(string path)
    {
        if (IsSymlink(path)) throw new IOException($"refusing to read through symlink: {path}");
        return File.ReadAllText(path);
    }

    // True when path itself is a symlink (dangling ones included); never follows it.
    internal static bool IsSymlink(string path)
    {
        if (IsUnixLike())
        {
            try
            {
                if (readlink(path, new byte[1], new IntPtr(1)).ToInt64() >= 0) return true;
            }
            catch (Exception) { } // libc unavailable: fall back to our attributes check
        }
        try
        {
            return (File.GetAttributes(path) & FileAttributes.ReparsePoint) != 0;
        }
        catch (FileNotFoundException) { return false; }
        catch (DirectoryNotFoundException) { return false; }
    }

    // Write a private (0600) file atomically: refuse a symlinked target, create a
    // random temp name in our target's directory with CreateNew (O_EXCL) under
    // umask 077, write + flush to disk, then rename over our target. Our temp is
    // removed on any failure, so a crash never leaves a half-written file behind.
    internal static void WritePrivateFile(string path, string content)
    {
        WritePrivateFile(path, content, "600");
    }

    // Same as above with an explicit octal mode (e.g. "700" for scripts).
    internal static void WritePrivateFile(string path, string content, string octalMode)
    {
        WritePrivateFile(path, new UTF8Encoding(false).GetBytes(content), octalMode);
    }

    // Strict basename check for server-supplied artifact filenames (matches C's
    // is_safe_artifact_filename): rejects null/empty, ".", "..", a leading '-',
    // path separators ('/', '\\'), control characters (< 0x20, 0x7F) and names
    // longer than 255 bytes. Path.Combine would otherwise drop our output dir
    // for a rooted name.
    internal static bool IsSafeArtifactFilename(string name)
    {
        if (string.IsNullOrEmpty(name)) return false;
        if (name == "." || name == "..") return false;
        if (name[0] == '-') return false;
        if (new UTF8Encoding(false).GetByteCount(name) > 255) return false;
        foreach (char c in name)
        {
            if (c == '/' || c == '\\' || c < (char)0x20 || c == (char)0x7F) return false;
        }
        return true;
    }

    // Binary variant: our bytes are written as-is.
    internal static void WritePrivateFile(string path, byte[] bytes, string octalMode)
    {
        string full = Path.GetFullPath(path);
        if (IsSymlink(full)) throw new IOException($"refusing to write through symlink: {full}");
        string tmp = Path.Combine(Path.GetDirectoryName(full),
            "." + Path.GetFileName(full) + "." + Path.GetRandomFileName() + ".tmp");
        bool unix = IsUnixLike();
        try
        {
            uint old = unix ? umask(Convert.ToUInt32("077", 8)) : 0;
            try
            {
                using (var fs = new FileStream(tmp, FileMode.CreateNew, FileAccess.Write, FileShare.None))
                {
                    fs.Write(bytes, 0, bytes.Length);
                    fs.Flush(true);
                }
            }
            finally
            {
                if (unix) umask(old);
            }
            if (unix)
            {
                chmod(tmp, Convert.ToUInt32(octalMode, 8));
                if (rename(tmp, full) != 0) throw new IOException($"rename failed for {full}");
            }
            else if (File.Exists(full))
            {
                File.Replace(tmp, full, null);
            }
            else
            {
                File.Move(tmp, full);
            }
        }
        catch
        {
            try { if (File.Exists(tmp)) File.Delete(tmp); } catch (Exception) { }
            throw;
        }
    }

    // POST /keys/self/rotate-secret with body {}; returns (status, json).
    static (int, Dictionary<string, object>) RotatePost(string publicKey, string secretKey, string otp, string challenge)
    {
        return SignedPost(publicKey, secretKey, "/keys/self/rotate-secret", "{}", otp, challenge);
    }

    // Raw body and Retry-After header of our last SignedPost response, so
    // callers can surface 402 / credit-403 / 429 details via UnsandboxApiException.
    static string _lastSignedBody = "";
    static string _lastSignedRetryAfter = null;

    // Signed POST; returns (status, json) for any status (non-2xx bodies included).
    static (int, Dictionary<string, object>) SignedPost(string publicKey, string secretKey, string path, string body, string otp, string challenge)
    {
        HttpWebRequest request = (HttpWebRequest)WebRequest.Create(API_BASE + path);
        request.AllowAutoRedirect = false; // never forward HMAC headers to a redirect target
        request.Method = "POST";
        request.ContentType = "application/json";
        request.Timeout = 120000;
        long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        using (var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey)))
        {
            byte[] hash = hmac.ComputeHash(Encoding.UTF8.GetBytes($"{timestamp}:POST:{path.Split('?')[0]}:{body}"));
            request.Headers.Add("Authorization", $"Bearer {publicKey}");
            request.Headers.Add("X-Timestamp", timestamp.ToString());
            request.Headers.Add("X-Signature", BitConverter.ToString(hash).Replace("-", "").ToLower());
        }
        if (otp != null)
        {
            request.Headers.Add("X-Sudo-OTP", otp);
            request.Headers.Add("X-Sudo-Challenge", challenge ?? "");
        }
        byte[] bytes = Encoding.UTF8.GetBytes(body);
        request.ContentLength = bytes.Length;
        using (Stream stream = request.GetRequestStream())
        {
            stream.Write(bytes, 0, bytes.Length);
        }
        int status;
        string text = "";
        _lastSignedRetryAfter = null;
        try
        {
            using (HttpWebResponse response = (HttpWebResponse)request.GetResponse())
            using (StreamReader reader = new StreamReader(response.GetResponseStream()))
            {
                status = (int)response.StatusCode;
                text = reader.ReadToEnd();
            }
        }
        catch (WebException ex) when (ex.Response is HttpWebResponse errResponse)
        {
            status = (int)errResponse.StatusCode;
            _lastSignedRetryAfter = errResponse.Headers["Retry-After"];
            using (StreamReader reader = new StreamReader(errResponse.GetResponseStream()))
            {
                text = reader.ReadToEnd();
            }
        }
        _lastSignedBody = text ?? "";
        Dictionary<string, object> data;
        try { data = ParseJson(text) ?? new Dictionary<string, object>(); }
        catch { data = new Dictionary<string, object>(); }
        return (status, data);
    }

    static string Field(Dictionary<string, object> data, string key)
    {
        return data.ContainsKey(key) && data[key] != null ? data[key].ToString() : null;
    }

    // un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
    static void CmdKeyRotate(Args args)
    {
        var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);
        if (string.IsNullOrEmpty(secretKey))
        {
            Console.Error.WriteLine($"{RED}Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set{RESET}");
            Environment.Exit(1);
        }
        string home = GetHomeDir();
        if (home == null)
        {
            Console.Error.WriteLine($"{RED}Error: HOME is not set; cannot store our rotation challenge{RESET}");
            Environment.Exit(2);
        }
        string unsandboxDir = Path.Combine(home, ".unsandbox");
        string hex;
        using (var sha = SHA256.Create())
        {
            hex = BitConverter.ToString(sha.ComputeHash(Encoding.UTF8.GetBytes(publicKey))).Replace("-", "").ToLower();
        }
        string challengeFile = Path.Combine(unsandboxDir, $"rotate-{hex.Substring(0, 16)}.challenge");

        int status;
        Dictionary<string, object> data;
        if (args.KeyOtp != null)
        {
            if (IsSymlink(challengeFile))
            {
                Console.Error.WriteLine($"Error: refusing to read through symlink: {challengeFile}");
                Environment.Exit(2);
            }
            if (!File.Exists(challengeFile))
            {
                Console.Error.WriteLine("Error: no rotation in progress; run: un key --rotate");
                Environment.Exit(2);
            }
            string challenge = ReadPrivateFile(challengeFile).Trim();
            (status, data) = RotatePost(publicKey, secretKey, args.KeyOtp.Trim(), challenge);
            // Keep our challenge on 400/401/403/429/5xx/0 so a mistyped OTP or a
            // rate limit can be retried; drop it once consumed or gone.
            if ((status >= 200 && status < 300) || status == 404 || status == 410)
                File.Delete(challengeFile);
        }
        else
        {
            (status, data) = RotatePost(publicKey, secretKey, null, null);
            if (status == 428)
            {
                string challenge = Field(data, "challenge_id") ?? "";
                if (!Console.IsInputRedirected)
                {
                    Console.Error.WriteLine("One-time code emailed to the key owner.");
                    Console.Error.Write("Code: ");
                    Console.Error.Flush();
                    string code = (Console.ReadLine() ?? "").Trim();
                    if (code.Length == 0)
                    {
                        Console.Error.WriteLine("Error: cancelled");
                        Environment.Exit(1);
                    }
                    (status, data) = RotatePost(publicKey, secretKey, code, challenge);
                }
                else
                {
                    Directory.CreateDirectory(unsandboxDir);
                    chmod(unsandboxDir, Convert.ToUInt32("700", 8));
                    WritePrivateFile(challengeFile, challenge);
                    Console.WriteLine("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE");
                    return;
                }
            }
        }

        if (status != 200)
        {
            if (status == 403 && Field(data, "error") == "email_required")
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
                var apiErr = new UnsandboxApiException(status, _lastSignedBody, _lastSignedRetryAfter);
                if (status != 403 || apiErr.CreditRequired)
                {
                    Console.Error.WriteLine($"{RED}Error: {apiErr.Message}{RESET}");
                    Environment.Exit(4);
                }
            }
            Console.Error.WriteLine($"Error: {Field(data, "message") ?? Field(data, "error") ?? "HTTP " + status}");
            Environment.Exit(4);
        }
        string newSecret = Field(data, "secret");
        if (string.IsNullOrEmpty(newSecret))
        {
            Console.Error.WriteLine("Error: API returned no secret");
            Environment.Exit(4);
        }
        string csvPath = CredentialsCsvPath(args);
        bool csvUpdated = false;
        if (csvPath != null)
        {
            // Our secret is already rotated server-side: never lose it to a write error
            try { csvUpdated = RewriteAccountsCsv(csvPath, publicKey, newSecret); }
            catch (Exception ex) { Console.Error.WriteLine($"Warning: could not update {csvPath}: {ex.Message}"); }
        }
        if (csvUpdated)
        {
            Console.WriteLine($"Secret rotated. Updated {csvPath} (public key {publicKey}).");
        }
        else
        {
            Console.WriteLine($"New secret (shown once, store it now): {newSecret}");
            Console.WriteLine("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.");
        }
    }

    // Strict browser URL check: http(s) scheme, non-empty host, and no
    // whitespace, control characters, quotes or backslashes (our url becomes a
    // single token in ProcessStartInfo.Arguments, so it must never need quoting).
    static bool IsSafeBrowserUrl(string url)
    {
        if (string.IsNullOrEmpty(url)) return false;
        string rest;
        if (url.StartsWith("https://", StringComparison.OrdinalIgnoreCase)) rest = url.Substring(8);
        else if (url.StartsWith("http://", StringComparison.OrdinalIgnoreCase)) rest = url.Substring(7);
        else return false;
        foreach (char c in url)
        {
            if (c <= ' ' || c >= '\u007f' || c == '"' || c == '\\') return false;
        }
        int hostEnd = rest.IndexOfAny(new[] { '/', '?', '#' });
        string host = hostEnd < 0 ? rest : rest.Substring(0, hostEnd);
        return host.Length > 0;
    }

    // Launch our opener directly (UseShellExecute = false, never cmd.exe / a
    // shell / explorer). Windows: rundll32 url.dll,FileProtocolHandler;
    // macOS: open; Linux: xdg-open. Mono-friendly (no ArgumentList).
    static void OpenBrowser(string url)
    {
        if (!IsSafeBrowserUrl(url))
        {
            Console.Error.WriteLine($"{RED}Error: refusing to open unexpected URL{RESET}");
            return;
        }
        try
        {
            var platform = Environment.OSVersion.Platform;
            string fileName;
            string arguments;
            if (platform == PlatformID.MacOSX || (platform == PlatformID.Unix && Directory.Exists("/System/Library/CoreServices")))
            {
                fileName = "open";
                arguments = url;
            }
            else if (platform == PlatformID.Unix)
            {
                fileName = "xdg-open";
                arguments = url;
            }
            else
            {
                fileName = "rundll32";
                arguments = "url.dll,FileProtocolHandler " + url;
            }
            var psi = new System.Diagnostics.ProcessStartInfo(fileName, arguments) { UseShellExecute = false };
            using (var proc = System.Diagnostics.Process.Start(psi))
            {
                if (proc != null) proc.WaitForExit();
            }
        }
        catch (Exception ex)
        {
            Console.Error.WriteLine($"{RED}Failed to open browser: {ex.Message}{RESET}");
        }
    }

    // First non-empty value among keys (default "id"), or "unknown".
    static string IdFrom(Dictionary<string, object> result, params string[] keys)
    {
        return FirstOf(result, keys.Length > 0 ? keys : new[] { "id" }) ?? "unknown";
    }

    // First non-empty string value among keys, or null when none is present.
    internal static string FirstOf(Dictionary<string, object> result, params string[] keys)
    {
        if (result == null) return null;
        foreach (var k in keys)
        {
            if (result.ContainsKey(k) && result[k] != null)
            {
                string v = result[k].ToString();
                if (v.Length > 0) return v;
            }
        }
        return null;
    }

    static readonly string[] JobTerminalStatuses = { "completed", "failed", "timeout", "cancelled" };

    // POST /services/:id/execute may answer 202 with only a job_id; poll
    // GET /jobs/:job_id until a terminal status before reading stdout/stderr.
    internal static Dictionary<string, object> AwaitServiceExecJob(Dictionary<string, object> result, Func<string, Dictionary<string, object>> getJob)
    {
        if (result == null || result.ContainsKey("stdout")) return result;
        string jobId = FirstOf(result, "job_id");
        if (jobId == null) return UnwrapJobResult(result);
        string path = $"/jobs/{Seg(jobId)}";
        int[] pollDelays = { 300, 450, 700, 900, 650, 1600, 2000 };
        int pollCount = 0;
        var deadline = System.Diagnostics.Stopwatch.StartNew();
        while (true)
        {
            if (deadline.Elapsed.TotalSeconds >= 600)
                throw new TimeoutException($"Job {jobId} did not finish within 600s");
            System.Threading.Thread.Sleep(pollDelays[Math.Min(pollCount, pollDelays.Length - 1)]);
            pollCount++;
            var job = getJob(path);
            string status = FirstOf(job, "status");
            if (status != null && Array.IndexOf(JobTerminalStatuses, status) >= 0) return UnwrapJobResult(job);
        }
    }

    // Merge a nested "result" object up to top level when "stdout" is absent.
    internal static Dictionary<string, object> UnwrapJobResult(Dictionary<string, object> job)
    {
        if (job == null || job.ContainsKey("stdout")) return job;
        object inner;
        if (!job.TryGetValue("result", out inner)) return job;
        var innerObj = inner as Dictionary<string, object>;
        if (innerObj == null) return job;
        var merged = new Dictionary<string, object>(job);
        foreach (var kv in innerObj) merged[kv.Key] = kv.Value;
        return merged;
    }

    static string FieldOf(Dictionary<string, object> obj, string key)
    {
        return obj != null && obj.ContainsKey(key) && obj[key] != null ? obj[key].ToString() : "";
    }

    static List<int> ParsePorts(string raw)
    {
        return Unsandbox.ParsePorts(raw);
    }

    static void CmdSnapshot(Args args)
    {
        var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

        if (args.SnapshotList)
        {
            var result = ApiRequest("/snapshots", "GET", null, publicKey, secretKey);
            var snapshots = result.ContainsKey("snapshots") ? result["snapshots"] as List<object> : null;
            if (snapshots == null || snapshots.Count == 0)
            {
                Console.WriteLine("No snapshots");
                return;
            }
            Console.WriteLine("{0,-40} {1,-20} {2,-10} {3,-10} {4}", "ID", "Name", "Type", "Status", "Created");
            foreach (var item in snapshots)
            {
                var s = item as Dictionary<string, object>;
                if (s == null) continue;
                Console.WriteLine("{0,-40} {1,-20} {2,-10} {3,-10} {4}",
                    FieldOf(s, "id"), FieldOf(s, "name"), FieldOf(s, "source_type"), FieldOf(s, "status"), FieldOf(s, "created_at"));
            }
            return;
        }

        if (args.SnapshotInfo != null)
        {
            var result = ApiRequest($"/snapshots/{Un.Seg(args.SnapshotInfo)}", "GET", null, publicKey, secretKey);
            Console.WriteLine(ToJson(result));
            return;
        }

        if (args.SnapshotDelete != null)
        {
            ApiRequestWithSudo($"/snapshots/{Un.Seg(args.SnapshotDelete)}", "DELETE", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Snapshot deleted: {args.SnapshotDelete}{RESET}");
            return;
        }

        if (args.SnapshotLock != null)
        {
            ApiRequest($"/snapshots/{Un.Seg(args.SnapshotLock)}/lock", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Snapshot locked: {args.SnapshotLock}{RESET}");
            return;
        }

        if (args.SnapshotUnlock != null)
        {
            ApiRequestWithSudo($"/snapshots/{Un.Seg(args.SnapshotUnlock)}/unlock", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Snapshot unlocked: {args.SnapshotUnlock}{RESET}");
            return;
        }

        if (args.SnapshotRestore != null)
        {
            var result = ApiRequest($"/snapshots/{Un.Seg(args.SnapshotRestore)}/restore", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Restored from snapshot: {IdFrom(result)}{RESET}");
            return;
        }

        if (args.SnapshotClone != null)
        {
            string cloneType = args.SnapshotCloneType ?? "session";
            var payload = new Dictionary<string, object> { ["type"] = cloneType };
            if (args.ServiceName != null) payload["name"] = args.ServiceName;
            if (args.SessionShell != null) payload["shell"] = args.SessionShell;
            if (args.ServicePorts != null) payload["ports"] = ParsePorts(args.ServicePorts);
            if (args.Network != null) payload["network_mode"] = args.Network;

            var result = ApiRequest($"/snapshots/{Un.Seg(args.SnapshotClone)}/clone", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Cloned to {cloneType}: {IdFrom(result)}{RESET}");
            return;
        }

        Console.Error.WriteLine($"{RED}Error: Use --list, --info, --delete, --lock, --unlock, --restore, or --clone{RESET}");
        Environment.Exit(1);
    }

    static void CmdImage(Args args)
    {
        var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

        bool imageOtherAction = args.ImageInfo != null || args.ImageDelete != null || args.ImageLock != null
            || args.ImageUnlock != null || args.ImagePublish != null || args.ImageVisibility != null
            || args.ImageSpawn != null || args.ImageClone != null || args.ImageGrant != null
            || args.ImageRevoke != null || args.ImageTrusted != null || args.ImageTransfer != null;
        if (args.ImageList || (args.ImageFilter != null && !imageOtherAction))
        {
            string listPath = "/images";
            if (args.ImageFilter != null)
            {
                if (args.ImageFilter != "owned" && args.ImageFilter != "shared" && args.ImageFilter != "public")
                {
                    Console.Error.WriteLine($"{RED}Error: image list filter must be owned, shared, or public{RESET}");
                    Environment.Exit(1);
                }
                listPath = "/images/" + args.ImageFilter;
            }
            var result = ApiRequest(listPath, "GET", null, publicKey, secretKey);
            var images = result.ContainsKey("images") ? result["images"] as List<object> : null;
            if (images == null || images.Count == 0)
            {
                Console.WriteLine("No images");
                return;
            }
            Console.WriteLine("{0,-40} {1,-20} {2,-12} {3,-10} {4}", "ID", "Name", "Visibility", "Status", "Created");
            foreach (var item in images)
            {
                var img = item as Dictionary<string, object>;
                if (img == null) continue;
                Console.WriteLine("{0,-40} {1,-20} {2,-12} {3,-10} {4}",
                    FieldOf(img, "id"), FieldOf(img, "name"), FieldOf(img, "visibility"), FieldOf(img, "status"), FieldOf(img, "created_at"));
            }
            return;
        }

        if (args.ImageInfo != null)
        {
            var result = ApiRequest($"/images/{Un.Seg(args.ImageInfo)}", "GET", null, publicKey, secretKey);
            Console.WriteLine(ToJson(result));
            return;
        }

        if (args.ImageDelete != null)
        {
            ApiRequestWithSudo($"/images/{Un.Seg(args.ImageDelete)}", "DELETE", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image deleted: {args.ImageDelete}{RESET}");
            return;
        }

        if (args.ImageLock != null)
        {
            ApiRequest($"/images/{Un.Seg(args.ImageLock)}/lock", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image locked: {args.ImageLock}{RESET}");
            return;
        }

        if (args.ImageUnlock != null)
        {
            ApiRequestWithSudo($"/images/{Un.Seg(args.ImageUnlock)}/unlock", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image unlocked: {args.ImageUnlock}{RESET}");
            return;
        }

        if (args.ImagePublish != null)
        {
            if (args.ImageSourceType == null)
            {
                Console.Error.WriteLine($"{RED}Error: --publish requires --source-type (service or snapshot){RESET}");
                Environment.Exit(1);
            }
            var payload = new Dictionary<string, object>
            {
                ["source_type"] = args.ImageSourceType,
                ["source_id"] = args.ImagePublish
            };
            if (args.ServiceName != null) payload["name"] = args.ServiceName;
            if (args.ImageDescription != null) payload["description"] = args.ImageDescription;

            var result = ApiRequest("/images", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image published: {IdFrom(result, "job_id", "id", "image_id")}{RESET}");
            return;
        }

        if (args.ImageVisibility != null)
        {
            if (args.ImageVisibilityMode == null)
            {
                Console.Error.WriteLine($"{RED}Error: --visibility requires ID and MODE (private, unlisted, public){RESET}");
                Environment.Exit(1);
            }
            var payload = new Dictionary<string, object> { ["visibility"] = args.ImageVisibilityMode };
            ApiRequest($"/images/{Un.Seg(args.ImageVisibility)}/visibility", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image visibility set to {args.ImageVisibilityMode}: {args.ImageVisibility}{RESET}");
            return;
        }

        if (args.ImageSpawn != null)
        {
            var payload = new Dictionary<string, object>();
            if (args.ServiceName != null) payload["name"] = args.ServiceName;
            if (args.ServicePorts != null) payload["ports"] = ParsePorts(args.ServicePorts);
            if (args.Network != null) payload["network_mode"] = args.Network;

            var result = ApiRequest($"/images/{Un.Seg(args.ImageSpawn)}/spawn", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service spawned: {IdFrom(result, "service_id", "id")}{RESET}");
            string url = FieldOf(result, "url");
            if (url.Length > 0) Console.WriteLine($"URL: {url}");
            return;
        }

        if (args.ImageClone != null)
        {
            var payload = new Dictionary<string, object>();
            if (args.ServiceName != null) payload["name"] = args.ServiceName;
            if (args.ImageDescription != null) payload["description"] = args.ImageDescription;

            var result = ApiRequest($"/images/{Un.Seg(args.ImageClone)}/clone", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image cloned: {IdFrom(result)}{RESET}");
            return;
        }

        if (args.ImageGrant != null)
        {
            if (args.ImageGrantKey == null)
            {
                Console.Error.WriteLine($"{RED}Error: --grant requires ID and KEY{RESET}");
                Environment.Exit(1);
            }
            var payload = new Dictionary<string, object> { ["api_key"] = args.ImageGrantKey };
            ApiRequest($"/images/{Un.Seg(args.ImageGrant)}/grant", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image {args.ImageGrant} access granted to {args.ImageGrantKey}{RESET}");
            return;
        }

        if (args.ImageRevoke != null)
        {
            if (args.ImageRevokeKey == null)
            {
                Console.Error.WriteLine($"{RED}Error: --revoke requires ID and KEY{RESET}");
                Environment.Exit(1);
            }
            var payload = new Dictionary<string, object> { ["api_key"] = args.ImageRevokeKey };
            ApiRequest($"/images/{Un.Seg(args.ImageRevoke)}/revoke", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image {args.ImageRevoke} access revoked from {args.ImageRevokeKey}{RESET}");
            return;
        }

        if (args.ImageTrusted != null)
        {
            var result = ApiRequest($"/images/{Un.Seg(args.ImageTrusted)}/trusted", "GET", null, publicKey, secretKey);
            List<object> keys = null;
            if (result.ContainsKey("trusted_keys")) keys = result["trusted_keys"] as List<object>;
            if (keys == null && result.ContainsKey("trusted")) keys = result["trusted"] as List<object>;
            if (keys == null || keys.Count == 0)
            {
                Console.WriteLine("No trusted API keys.");
                return;
            }
            foreach (var k in keys)
            {
                if (k is Dictionary<string, object> kd)
                {
                    string key = FieldOf(kd, "api_key");
                    if (key.Length == 0) key = FieldOf(kd, "trusted_api_key");
                    Console.WriteLine(key);
                }
                else if (k != null)
                {
                    Console.WriteLine(k.ToString());
                }
            }
            return;
        }

        if (args.ImageTransfer != null)
        {
            if (args.ImageTransferKey == null)
            {
                Console.Error.WriteLine($"{RED}Error: --transfer requires ID and KEY{RESET}");
                Environment.Exit(1);
            }
            var payload = new Dictionary<string, object> { ["to_api_key"] = args.ImageTransferKey };
            ApiRequestWithSudo($"/images/{Un.Seg(args.ImageTransfer)}/transfer", "POST", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Image {args.ImageTransfer} transferred to {args.ImageTransferKey}{RESET}");
            return;
        }

        Console.Error.WriteLine($"{RED}Error: Use --list, --owned, --shared, --public, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --grant, --revoke, --trusted, or --transfer{RESET}");
        Environment.Exit(1);
    }

    static void PrintServiceCronResult(string heading, Dictionary<string, object> result, bool asJson)
    {
        if (asJson)
        {
            Console.WriteLine(ToJson(result));
            return;
        }
        Console.WriteLine($"{GREEN}{heading}{RESET}");
        if (result.ContainsKey("service_id") && result["service_id"] != null) Console.WriteLine($"Service ID: {result["service_id"]}");
        else if (result.ContainsKey("id") && result["id"] != null) Console.WriteLine($"Service ID: {result["id"]}");
        if (result.ContainsKey("entries") && result["entries"] is List<object> entries)
        {
            if (entries.Count == 0) Console.WriteLine("Entries: (none)");
            else
            {
                Console.WriteLine($"Entries ({entries.Count}):");
                foreach (var item in entries)
                {
                    if (item is Dictionary<string, object> entryDict)
                    {
                        string sched = entryDict.ContainsKey("schedule") && entryDict["schedule"] != null ? entryDict["schedule"].ToString() : "";
                        string cmd = entryDict.ContainsKey("command") && entryDict["command"] != null ? entryDict["command"].ToString() : "";
                        Console.WriteLine($"  {sched}  {cmd}");
                    }
                    else
                    {
                        Console.WriteLine($"  {item}");
                    }
                }
            }
        }
        if (result.ContainsKey("next_run") && result["next_run"] != null) Console.WriteLine($"Next run: {result["next_run"]}");
        if (result.ContainsKey("unattended_runs") && result["unattended_runs"] != null) Console.WriteLine($"Unattended runs: {result["unattended_runs"]}");
        if (result.ContainsKey("max_unattended") && result["max_unattended"] != null) Console.WriteLine($"Max unattended: {result["max_unattended"]}");
        if (result.ContainsKey("paused") && result["paused"] != null) Console.WriteLine($"Paused: {result["paused"]}");
        if (result.ContainsKey("status") && result["status"] != null) Console.WriteLine($"Status: {result["status"]}");
        if (result.ContainsKey("message") && result["message"] != null) Console.WriteLine($"Message: {result["message"]}");
    }

    static void CmdService(Args args)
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
            string trimmedMax = args.ServiceMaxUnattended.Trim();
            int maxVal;
            if (!int.TryParse(trimmedMax, System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, out maxVal)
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
            string targetId = args.ServiceCron ?? args.ServiceCronSet ?? args.ServiceCronSync ?? args.ServiceCronClear;
            try
            {
                Un.Seg(targetId);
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
                var res = Unsandbox.ServiceCronGet(args.ServiceCron, cronPk, cronSk);
                PrintServiceCronResult("Service cron", res, args.LanguagesJson);
            }
            else if (args.ServiceCronSet != null)
            {
                var res = Unsandbox.ServiceCronSet(args.ServiceCronSet, args.ServiceCronSchedule, args.ServiceCronCommand, parsedMaxUnattended, cronPk, cronSk);
                PrintServiceCronResult("Service cron updated", res, args.LanguagesJson);
            }
            else if (args.ServiceCronSync != null)
            {
                var res = Unsandbox.ServiceCronSync(args.ServiceCronSync, parsedMaxUnattended, cronPk, cronSk);
                PrintServiceCronResult("Service cron synced", res, args.LanguagesJson);
            }
            else
            {
                var res = Unsandbox.ServiceCronClear(args.ServiceCronClear, cronPk, cronSk);
                PrintServiceCronResult("Service cron cleared", res, args.LanguagesJson);
            }
            return;
        }

        if (args.ServiceFork != null)
        {
            Un.Seg(args.ServiceFork);
            if (args.ServicePorts != null)
            {
                ParsePorts(args.ServicePorts);
            }
            if (args.Network != null && args.Network != "zerotrust" && args.Network != "semitrusted")
            {
                Console.Error.WriteLine($"{RED}Error: --network must be zerotrust or semitrusted{RESET}");
                Environment.Exit(1);
            }
            var (forkPk, forkSk) = GetApiKeys(args.ApiKey, args.Account);
            var forkResult = Unsandbox.ServiceFork(
                args.ServiceFork,
                args.ServiceName,
                args.ServicePorts,
                args.VcpuSpecified ? (int?)args.Vcpu : null,
                args.Network,
                args.ServiceNoStart ? (bool?)false : null,
                forkPk,
                forkSk);
            if (args.LanguagesJson)
            {
                Console.WriteLine(ToJson(forkResult));
            }
            else
            {
                string newId = forkResult.ContainsKey("service_id") ? forkResult["service_id"]?.ToString()
                    : (forkResult.ContainsKey("id") ? forkResult["id"]?.ToString() : "N/A");
                Console.WriteLine($"{GREEN}Service forked: {newId}{RESET}");
                if (forkResult.ContainsKey("name")) Console.WriteLine($"Name: {forkResult["name"]}");
                if (forkResult.ContainsKey("forked_from")) Console.WriteLine($"Forked from: {forkResult["forked_from"]}");
                if (forkResult.ContainsKey("status")) Console.WriteLine($"Status: {forkResult["status"]}");
                if (forkResult.ContainsKey("url")) Console.WriteLine($"URL: {forkResult["url"]}");
            }
            return;
        }

        var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);

        // Handle env subcommand
        if (!string.IsNullOrEmpty(args.EnvAction))
        {
            CmdServiceEnv(args, publicKey, secretKey);
            return;
        }

        if (args.ServiceList)
        {
            var result = ApiRequest("/services", "GET", null, publicKey, secretKey);
            var services = result.ContainsKey("services") ? result["services"] as List<object> : null;
            if (services == null || services.Count == 0)
            {
                Console.WriteLine("No services");
            }
            else
            {
                Console.WriteLine("{0,-20} {1,-15} {2,-10} {3,-15} {4}", "ID", "Name", "Status", "Ports", "Domains");
                foreach (Dictionary<string, object> s in services)
                {
                    var ports = s.ContainsKey("ports") ? s["ports"] as List<object> : null;
                    var domains = s.ContainsKey("custom_domains") ? s["custom_domains"] as List<object> : null;
                    if (domains == null && s.ContainsKey("domains")) domains = s["domains"] as List<object>;
                    string portsStr = ports != null ? string.Join(",", ports) : "";
                    string domainsStr = domains != null ? string.Join(",", domains) : "";
                    Console.WriteLine("{0,-20} {1,-15} {2,-10} {3,-15} {4}",
                        s.ContainsKey("id") ? s["id"] : "N/A",
                        s.ContainsKey("name") ? s["name"] : "N/A",
                        s.ContainsKey("status") ? s["status"] : "N/A",
                        portsStr, domainsStr);
                }
            }
            return;
        }

        if (args.ServiceInfo != null)
        {
            var result = ApiRequest($"/services/{Un.Seg(args.ServiceInfo)}", "GET", null, publicKey, secretKey);
            Console.WriteLine(ToJson(result));
            return;
        }

        if (args.ServiceLogs != null)
        {
            var result = ApiRequest($"/services/{Un.Seg(args.ServiceLogs)}/logs?all=true", "GET", null, publicKey, secretKey);
            Console.WriteLine(result.ContainsKey("log") ? result["log"] : (result.ContainsKey("logs") ? result["logs"] : ""));
            return;
        }

        if (args.ServiceTail != null)
        {
            var result = ApiRequest($"/services/{Un.Seg(args.ServiceTail)}/logs", "GET", null, publicKey, secretKey);
            Console.WriteLine(result.ContainsKey("log") ? result["log"] : (result.ContainsKey("logs") ? result["logs"] : ""));
            return;
        }

        if (args.ServiceSleep != null)
        {
            ApiRequest($"/services/{Un.Seg(args.ServiceSleep)}/freeze", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service frozen: {args.ServiceSleep}{RESET}");
            return;
        }

        if (args.ServiceWake != null)
        {
            ApiRequest($"/services/{Un.Seg(args.ServiceWake)}/unfreeze", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service unfreezing: {args.ServiceWake}{RESET}");
            return;
        }

        if (args.ServiceUnfreezeOnDemand != null)
        {
            var payload = new Dictionary<string, object>
            {
                ["unfreeze_on_demand"] = args.ServiceUnfreezeOnDemandEnabled
            };
            ApiRequest($"/services/{Un.Seg(args.ServiceUnfreezeOnDemand)}", "PATCH", payload, publicKey, secretKey);
            string status = args.ServiceUnfreezeOnDemandEnabled ? "enabled" : "disabled";
            Console.WriteLine($"{GREEN}Unfreeze-on-demand {status} for service: {args.ServiceUnfreezeOnDemand}{RESET}");
            return;
        }

        if (args.ServiceShowFreezePage != null)
        {
            var payload = new Dictionary<string, object>
            {
                ["show_freeze_page"] = args.ServiceShowFreezePageEnabled
            };
            ApiRequest($"/services/{Un.Seg(args.ServiceShowFreezePage)}", "PATCH", payload, publicKey, secretKey);
            string status = args.ServiceShowFreezePageEnabled ? "enabled" : "disabled";
            Console.WriteLine($"{GREEN}Show-freeze-page {status} for service: {args.ServiceShowFreezePage}{RESET}");
            return;
        }

        if (args.ServiceDestroy != null)
        {
            ApiRequestWithSudo($"/services/{Un.Seg(args.ServiceDestroy)}", "DELETE", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service destroyed: {args.ServiceDestroy}{RESET}");
            return;
        }

        if (args.ServiceSnapshot != null)
        {
            var snapPayload = new Dictionary<string, object> { ["hot"] = args.SnapshotHot };
            if (args.SnapshotName != null) snapPayload["name"] = args.SnapshotName;
            var snapResult = ApiRequest($"/services/{Un.Seg(args.ServiceSnapshot)}/snapshot", "POST", snapPayload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Snapshot created: {IdFrom(snapResult, "snapshot_id", "id")}{RESET}");
            return;
        }

        if (args.ServiceLock != null)
        {
            ApiRequest($"/services/{Un.Seg(args.ServiceLock)}/lock", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service locked: {args.ServiceLock}{RESET}");
            return;
        }

        if (args.ServiceUnlock != null)
        {
            ApiRequestWithSudo($"/services/{Un.Seg(args.ServiceUnlock)}/unlock", "POST", null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service unlocked: {args.ServiceUnlock}{RESET}");
            return;
        }

        if (args.ServiceResize != null)
        {
            if (args.Vcpu < 1 || args.Vcpu > 8)
            {
                Console.Error.WriteLine($"{RED}Error: --resize requires --vcpu N (1-8){RESET}");
                Environment.Exit(1);
            }
            var payload = new Dictionary<string, object> { ["vcpu"] = args.Vcpu };
            ApiRequest($"/services/{Un.Seg(args.ServiceResize)}", "PATCH", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service resized to {args.Vcpu} vCPU, {args.Vcpu * 2} GB RAM{RESET}");
            return;
        }

        if (args.ServiceAddDomain != null || args.ServiceRemoveDomain != null || args.ServiceSetDomains != null)
        {
            string targetId = args.ServiceAddDomain ?? args.ServiceRemoveDomain ?? args.ServiceSetDomains;
            string flag = args.ServiceAddDomain != null ? "--add-domain"
                : (args.ServiceRemoveDomain != null ? "--remove-domain" : "--set-domains");
            string action = args.ServiceAddDomain != null ? "add"
                : (args.ServiceRemoveDomain != null ? "remove" : "custom_domains");
            if (args.ServiceDomains == null)
            {
                Console.Error.WriteLine($"{RED}Error: --domains required with {flag}{RESET}");
                Environment.Exit(1);
            }
            var domainList = new List<string>();
            foreach (var d in args.ServiceDomains.Split(','))
            {
                var trimmed = d.Trim();
                if (!string.IsNullOrEmpty(trimmed)) domainList.Add(trimmed);
            }
            if (action != "custom_domains" && domainList.Count == 0)
            {
                Console.Error.WriteLine($"{RED}Error: --domains requires at least one domain with {flag}{RESET}");
                Environment.Exit(1);
            }
            var payload = new Dictionary<string, object> { [action] = domainList };
            var result = ApiRequest($"/services/{Un.Seg(targetId)}/domains", "PUT", payload, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service domains updated: {targetId}{RESET}");
            Console.WriteLine(ToJson(result));
            return;
        }

        if (args.ServiceRedeploy != null)
        {
            var payload = new Dictionary<string, object>();
            if (args.ServiceBootstrap != null)
            {
                payload["bootstrap"] = args.ServiceBootstrap;
            }
            if (args.ServiceBootstrapFile != null)
            {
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
                payload["input_files"] = BuildInputFiles(args.Files, args.FilePaths);
            }
            ApiRequest($"/services/{Un.Seg(args.ServiceRedeploy)}/redeploy", "POST", payload.Count > 0 ? payload : null, publicKey, secretKey);
            Console.WriteLine($"{GREEN}Service redeployed: {args.ServiceRedeploy}{RESET}");
            return;
        }

        if (args.ServiceExecute != null)
        {
            var payload = new Dictionary<string, object>
            {
                ["command"] = args.ServiceCommand
            };
            var result = ApiRequest($"/services/{Un.Seg(args.ServiceExecute)}/execute", "POST", payload, publicKey, secretKey);
            result = AwaitServiceExecJob(result, p => ApiRequest(p, "GET", null, publicKey, secretKey));
            if (result.ContainsKey("stdout") && !string.IsNullOrEmpty((string)result["stdout"]))
            {
                Console.Write($"{BLUE}{result["stdout"]}{RESET}");
            }
            if (result.ContainsKey("stderr") && !string.IsNullOrEmpty((string)result["stderr"]))
            {
                Console.Error.Write($"{RED}{result["stderr"]}{RESET}");
            }
            int svcExit = 0;
            if (result.ContainsKey("exit_code") && result["exit_code"] != null)
            {
                try { svcExit = Convert.ToInt32(result["exit_code"]); } catch (Exception) { svcExit = 1; }
            }
            string svcStatus = result.ContainsKey("status") ? result["status"] as string : null;
            if (svcStatus == null && result.ContainsKey("result"))
            {
                var nestedResult = result["result"] as Dictionary<string, object>;
                if (nestedResult != null && nestedResult.ContainsKey("status")) svcStatus = nestedResult["status"] as string;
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
            var payload = new Dictionary<string, object>
            {
                ["command"] = "cat /tmp/bootstrap.sh"
            };
            var result = ApiRequest($"/services/{Un.Seg(args.ServiceDumpBootstrap)}/execute", "POST", payload, publicKey, secretKey);
            result = AwaitServiceExecJob(result, p => ApiRequest(p, "GET", null, publicKey, secretKey));

            var bootstrap = result.ContainsKey("stdout") ? (string)result["stdout"] : null;
            if (!string.IsNullOrEmpty(bootstrap))
            {
                if (args.ServiceDumpFile != null)
                {
                    try
                    {
                        WritePrivateFile(args.ServiceDumpFile, bootstrap, "700");
                        Console.WriteLine($"Bootstrap saved to {args.ServiceDumpFile}");
                    }
                    catch (Exception e)
                    {
                        Console.Error.WriteLine($"{RED}Error: Could not write to {args.ServiceDumpFile}: {e.Message}{RESET}");
                        Environment.Exit(1);
                    }
                }
                else
                {
                    Console.Write(bootstrap);
                }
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
            var payload = new Dictionary<string, object>
            {
                ["name"] = args.ServiceName
            };
            if (args.ServicePorts != null)
            {
                payload["ports"] = ParsePorts(args.ServicePorts);
            }
            if (args.ServiceDomains != null)
            {
                var domainList = new List<string>();
                foreach (var d in args.ServiceDomains.Split(','))
                {
                    var t = d.Trim();
                    if (t.Length > 0) domainList.Add(t);
                }
                if (domainList.Count > 0) payload["custom_domains"] = domainList;
            }
            if (args.ServiceType != null)
            {
                payload["service_type"] = args.ServiceType;
            }
            if (args.ServiceBootstrap != null)
            {
                payload["bootstrap"] = args.ServiceBootstrap;
            }
            if (args.ServiceBootstrapFile != null)
            {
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
            if (args.Network != null)
            {
                payload["network_mode"] = args.Network;
            }
            if (args.Os != null)
            {
                payload["os"] = args.Os;
            }
            if (args.Vcpu > 0)
            {
                payload["vcpu"] = args.Vcpu;
            }
            if (args.ServiceCreateUnfreezeOnDemand)
            {
                payload["unfreeze_on_demand"] = true;
            }
            if (args.Files.Count > 0 || args.FilePaths.Count > 0)
            {
                payload["input_files"] = BuildInputFiles(args.Files, args.FilePaths);
            }

            var result = ApiRequest("/services", "POST", payload, publicKey, secretKey);
            string serviceId = FirstOf(result, "service_id", "id");
            Console.WriteLine($"{GREEN}Service created: {serviceId}{RESET}");
            Console.WriteLine($"Name: {FieldOf(result, "name")}");
            if (result.ContainsKey("url"))
            {
                Console.WriteLine($"URL: {result["url"]}");
            }

            // Auto-set vault if env vars were provided
            if (!string.IsNullOrEmpty(serviceId) && (args.Env.Count > 0 || !string.IsNullOrEmpty(args.EnvFile)))
            {
                string envContent = BuildEnvContent(args.Env, args.EnvFile);
                if (!string.IsNullOrEmpty(envContent))
                {
                    if (ServiceEnvSet(serviceId, envContent, publicKey, secretKey))
                    {
                        Console.WriteLine($"{GREEN}Vault configured with environment variables{RESET}");
                    }
                    else
                    {
                        Console.Error.WriteLine($"{YELLOW}Warning: Failed to set vault{RESET}");
                    }
                }
            }
            return;
        }

        Console.Error.WriteLine($"{RED}Error: Specify --name to create a service, or use --list, --info, etc.{RESET}");
        Environment.Exit(1);
    }

    static (string, string) LoadAccountsCSV(string path, int index)
    {
        if (!File.Exists(path)) return (null, null);
        int row = 0;
        foreach (string rawLine in File.ReadAllLines(path))
        {
            string line = rawLine.Trim();
            if (line.Length == 0 || line.StartsWith("#")) continue;
            if (row == index)
            {
                string[] parts = line.Split(',');
                if (parts.Length >= 2)
                    return (parts[0].Trim(), parts[1].Trim());
            }
            row++;
        }
        return (null, null);
    }

    static (string, string) GetApiKeys(string argsKey, int accountIndex = -1)
    {
        // Tier 1: explicit -p/-k flags (argsKey covers legacy -k/--api-key)
        // (handled by callers that pass explicit keys directly to ApiRequest)

        // Tier 2: --account N → accounts.csv row N (bypasses env vars)
        if (accountIndex >= 0)
        {
            string home = GetHomeDir();
            if (home != null)
            {
                string homeCsv = Path.Combine(home, ".unsandbox", "accounts.csv");
                var (pk1, sk1) = LoadAccountsCSV(homeCsv, accountIndex);
                if (!string.IsNullOrEmpty(pk1) && !string.IsNullOrEmpty(sk1))
                    return (pk1, sk1);
            }
            var (pk2, sk2) = LoadAccountsCSV("accounts.csv", accountIndex);
            if (!string.IsNullOrEmpty(pk2) && !string.IsNullOrEmpty(sk2))
                return (pk2, sk2);
            Console.Error.WriteLine($"{RED}Error: No account at index {accountIndex} in accounts.csv{RESET}");
            Environment.Exit(1);
        }

        // Tier 3: environment variables
        string publicKey = Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY");
        string secretKey = Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY");
        if (!string.IsNullOrEmpty(publicKey) && !string.IsNullOrEmpty(secretKey))
            return (publicKey, secretKey);

        // Tier 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
        int defaultIdx = 0;
        string acctEnv = Environment.GetEnvironmentVariable("UNSANDBOX_ACCOUNT");
        if (!string.IsNullOrEmpty(acctEnv) && int.TryParse(acctEnv, out int parsedIdx))
            defaultIdx = parsedIdx;
        string home2 = GetHomeDir();
        if (home2 != null)
        {
            string homeCsv2 = Path.Combine(home2, ".unsandbox", "accounts.csv");
            var (pk3, sk3) = LoadAccountsCSV(homeCsv2, defaultIdx);
            if (!string.IsNullOrEmpty(pk3) && !string.IsNullOrEmpty(sk3))
                return (pk3, sk3);
        }

        // Tier 5: ./accounts.csv row 0
        var (pk4, sk4) = LoadAccountsCSV("accounts.csv", defaultIdx);
        if (!string.IsNullOrEmpty(pk4) && !string.IsNullOrEmpty(sk4))
            return (pk4, sk4);

        // Fall back to UNSANDBOX_API_KEY for backwards compatibility
        string legacyKey = argsKey ?? Environment.GetEnvironmentVariable("UNSANDBOX_API_KEY");
        if (string.IsNullOrEmpty(legacyKey))
        {
            Console.Error.WriteLine($"{RED}Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set{RESET}");
            Environment.Exit(1);
        }
        return (legacyKey, null);
    }

    static string DetectLanguage(string filename)
    {
        // Compound extensions win over their single-extension suffix (.ts / .cs)
        string compound = CompoundLanguage(filename);
        if (compound != null) return compound;
        int dotIndex = filename.LastIndexOf('.');
        if (dotIndex == -1)
        {
            throw new Exception("Cannot detect language: no file extension");
        }
        string ext = filename.Substring(dotIndex);
        // A dot in a directory name ("pkg.d/run") is not an extension
        if (ext.Contains("/"))
        {
            throw new Exception("Cannot detect language: no file extension");
        }
        if (!ExtMap.ContainsKey(ext))
        {
            throw new Exception($"Unsupported file extension: {ext}");
        }
        return ExtMap[ext];
    }

    // .deno.ts -> deno, .dotnet.cs -> dotnet (case-insensitive), else null
    internal static string CompoundLanguage(string filename)
    {
        if (filename == null) return null;
        string lower = filename.ToLowerInvariant();
        if (lower.EndsWith(".deno.ts")) return "deno";
        if (lower.EndsWith(".dotnet.cs")) return "dotnet";
        return null;
    }

    static Dictionary<string, object> ApiRequest(string endpoint, string method, Dictionary<string, object> data, string publicKey, string secretKey, string sudoOtp = null, string sudoChallengeId = null)
    {
        ServicePointManager.SecurityProtocol = SecurityProtocolType.Tls12 | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls;

        HttpWebRequest request = (HttpWebRequest)WebRequest.Create(API_BASE + endpoint);
        request.AllowAutoRedirect = false; // never forward HMAC headers to a redirect target
        request.Method = method;
        request.ContentType = "application/json";
        request.Timeout = 300000;

        string body = "";
        if (data != null)
        {
            body = ToJson(data);
        }

        // Add HMAC authentication headers if secretKey is provided
        if (!string.IsNullOrEmpty(secretKey))
        {
            long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            // Server verifies HMAC against our path without its query string
            string message = $"{timestamp}:{method}:{endpoint.Split('?')[0]}:{body}";

            using (var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey)))
            {
                byte[] hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message));
                string signature = BitConverter.ToString(hash).Replace("-", "").ToLower();

                request.Headers.Add("Authorization", $"Bearer {publicKey}");
                request.Headers.Add("X-Timestamp", timestamp.ToString());
                request.Headers.Add("X-Signature", signature);
            }
        }
        else
        {
            // Legacy API key authentication
            request.Headers.Add("Authorization", $"Bearer {publicKey}");
        }

        // Add sudo OTP headers if provided
        if (!string.IsNullOrEmpty(sudoOtp))
        {
            request.Headers.Add("X-Sudo-OTP", sudoOtp);
        }
        if (!string.IsNullOrEmpty(sudoChallengeId))
        {
            request.Headers.Add("X-Sudo-Challenge", sudoChallengeId);
        }

        if (data != null)
        {
            byte[] bytes = Encoding.UTF8.GetBytes(body);
            request.ContentLength = bytes.Length;
            using (Stream stream = request.GetRequestStream())
            {
                stream.Write(bytes, 0, bytes.Length);
            }
        }

        try
        {
            using (HttpWebResponse response = (HttpWebResponse)request.GetResponse())
            {
                using (StreamReader reader = new StreamReader(response.GetResponseStream()))
                {
                    string responseText = reader.ReadToEnd();
                    return ParseJson(responseText);
                }
            }
        }
        catch (WebException ex)
        {
            string error = "";
            int statusCode = 0;
            string retryAfter = null;
            if (ex.Response == null) throw;
            using (StreamReader reader = new StreamReader(ex.Response.GetResponseStream()))
            {
                error = reader.ReadToEnd();
            }
            if (ex.Response is HttpWebResponse httpResponse)
            {
                statusCode = (int)httpResponse.StatusCode;
                retryAfter = httpResponse.Headers["Retry-After"];
            }

            // Check for clock drift errors
            if (error.Contains("timestamp") && (statusCode == 401 || error.ToLower().Contains("expired") || error.ToLower().Contains("invalid")))
            {
                Console.Error.WriteLine($"{RED}Error: Request timestamp expired (must be within 5 minutes of server time){RESET}");
                Console.Error.WriteLine($"{YELLOW}Your computer's clock may have drifted.{RESET}");
                Console.Error.WriteLine("Check your system time and sync with NTP if needed:");
                Console.Error.WriteLine("  Linux:   sudo ntpdate -s time.nist.gov");
                Console.Error.WriteLine("  macOS:   sudo sntp -sS time.apple.com");
                Console.Error.WriteLine("  Windows: w32tm /resync");
                Environment.Exit(1);
            }

            throw new HttpException(statusCode, error, retryAfter);
        }
    }

    // Custom exception to preserve HTTP status code; 402/403/429 details come
    // from UnsandboxApiException (API message, top-up URL, retry hint)
    class HttpException : UnsandboxApiException
    {
        public HttpException(int statusCode, string responseBody, string retryAfterHeader = null)
            : base(statusCode, responseBody, retryAfterHeader)
        {
        }
    }

    // Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
    static Dictionary<string, object> HandleSudoChallenge(string responseBody, string endpoint, string method, Dictionary<string, object> data, string publicKey, string secretKey)
    {
        var response = ParseJson(responseBody);
        string challengeId = response.ContainsKey("challenge_id") ? (string)response["challenge_id"] : null;

        Console.Error.WriteLine($"{YELLOW}Confirmation required. Check your email for a one-time code.{RESET}");
        Console.Error.Write("Enter OTP: ");

        string otp = Console.ReadLine();
        if (string.IsNullOrEmpty(otp))
        {
            throw new Exception("Operation cancelled");
        }

        otp = otp.Trim();

        // Retry the request with sudo headers
        return ApiRequest(endpoint, method, data, publicKey, secretKey, otp, challengeId);
    }

    // Wrapper for destructive operations that may require 428 sudo OTP
    static Dictionary<string, object> ApiRequestWithSudo(string endpoint, string method, Dictionary<string, object> data, string publicKey, string secretKey)
    {
        try
        {
            return ApiRequest(endpoint, method, data, publicKey, secretKey);
        }
        catch (HttpException ex) when (ex.StatusCode == 428)
        {
            return HandleSudoChallenge(ex.ResponseBody, endpoint, method, data, publicKey, secretKey);
        }
    }

    static string ApiRequestText(string endpoint, string method, string body, string publicKey, string secretKey)
    {
        ServicePointManager.SecurityProtocol = SecurityProtocolType.Tls12 | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls;

        HttpWebRequest request = (HttpWebRequest)WebRequest.Create(API_BASE + endpoint);
        request.AllowAutoRedirect = false; // never forward HMAC headers to a redirect target
        request.Method = method;
        request.ContentType = "text/plain";
        request.Timeout = 300000;

        if (body == null) body = "";

        // Add HMAC authentication headers
        if (!string.IsNullOrEmpty(secretKey))
        {
            long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            // Server verifies HMAC against our path without its query string
            string message = $"{timestamp}:{method}:{endpoint.Split('?')[0]}:{body}";

            using (var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey)))
            {
                byte[] hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message));
                string signature = BitConverter.ToString(hash).Replace("-", "").ToLower();

                request.Headers.Add("Authorization", $"Bearer {publicKey}");
                request.Headers.Add("X-Timestamp", timestamp.ToString());
                request.Headers.Add("X-Signature", signature);
            }
        }
        else
        {
            request.Headers.Add("Authorization", $"Bearer {publicKey}");
        }

        if (!string.IsNullOrEmpty(body))
        {
            byte[] bytes = Encoding.UTF8.GetBytes(body);
            request.ContentLength = bytes.Length;
            using (Stream stream = request.GetRequestStream())
            {
                stream.Write(bytes, 0, bytes.Length);
            }
        }

        try
        {
            using (HttpWebResponse response = (HttpWebResponse)request.GetResponse())
            {
                using (StreamReader reader = new StreamReader(response.GetResponseStream()))
                {
                    return reader.ReadToEnd();
                }
            }
        }
        catch (WebException ex) when (ex.Response is HttpWebResponse errResponse)
        {
            string error;
            using (StreamReader reader = new StreamReader(errResponse.GetResponseStream()))
            {
                error = reader.ReadToEnd();
            }
            throw new HttpException((int)errResponse.StatusCode, error, errResponse.Headers["Retry-After"]);
        }
    }

    static string ReadEnvFile(string path)
    {
        if (!File.Exists(path))
        {
            throw new Exception($"Env file not found: {path}");
        }
        return File.ReadAllText(path);
    }

    static string BuildEnvContent(List<string> envs, string envFile)
    {
        var lines = new List<string>();

        // Add from -e flags
        foreach (var env in envs)
        {
            lines.Add(env);
        }

        // Add from --env-file
        if (!string.IsNullOrEmpty(envFile))
        {
            string content = ReadEnvFile(envFile);
            foreach (var line in content.Split('\n'))
            {
                string trimmed = line.Trim();
                if (!string.IsNullOrEmpty(trimmed) && !trimmed.StartsWith("#"))
                {
                    lines.Add(trimmed);
                }
            }
        }

        return string.Join("\n", lines);
    }

    static Dictionary<string, object> ServiceEnvStatus(string serviceId, string publicKey, string secretKey)
    {
        return ApiRequest($"/services/{Un.Seg(serviceId)}/env", "GET", null, publicKey, secretKey);
    }

    static bool ServiceEnvSet(string serviceId, string envContent, string publicKey, string secretKey)
    {
        const int MAX_ENV_CONTENT_SIZE = 65536;
        if (envContent.Length > MAX_ENV_CONTENT_SIZE)
        {
            Console.Error.WriteLine($"{RED}Error: Env content exceeds maximum size of 64KB{RESET}");
            return false;
        }

        try
        {
            ApiRequestText($"/services/{Un.Seg(serviceId)}/env", "PUT", envContent, publicKey, secretKey);
            return true;
        }
        catch
        {
            return false;
        }
    }

    static Dictionary<string, object> ServiceEnvExport(string serviceId, string publicKey, string secretKey)
    {
        return ApiRequest($"/services/{Un.Seg(serviceId)}/env/export", "POST", null, publicKey, secretKey);
    }

    static bool ServiceEnvDelete(string serviceId, string publicKey, string secretKey)
    {
        try
        {
            ApiRequest($"/services/{Un.Seg(serviceId)}/env", "DELETE", null, publicKey, secretKey);
            return true;
        }
        catch
        {
            return false;
        }
    }

    static void CmdServiceEnv(Args args, string publicKey, string secretKey)
    {
        string action = args.EnvAction;
        string target = args.EnvTarget;

        if (action == "status")
        {
            if (string.IsNullOrEmpty(target))
            {
                Console.Error.WriteLine($"{RED}Error: service env status requires service ID{RESET}");
                Environment.Exit(1);
            }
            var result = ServiceEnvStatus(target, publicKey, secretKey);
            if (result.ContainsKey("has_vault") && (bool)result["has_vault"])
            {
                Console.WriteLine($"{GREEN}Vault: configured{RESET}");
                if (result.ContainsKey("env_count"))
                {
                    Console.WriteLine($"Variables: {result["env_count"]}");
                }
                if (result.ContainsKey("updated_at"))
                {
                    Console.WriteLine($"Updated: {result["updated_at"]}");
                }
            }
            else
            {
                Console.WriteLine($"{YELLOW}Vault: not configured{RESET}");
            }
        }
        else if (action == "set")
        {
            if (string.IsNullOrEmpty(target))
            {
                Console.Error.WriteLine($"{RED}Error: service env set requires service ID{RESET}");
                Environment.Exit(1);
            }
            if (args.Env.Count == 0 && string.IsNullOrEmpty(args.EnvFile))
            {
                Console.Error.WriteLine($"{RED}Error: service env set requires -e or --env-file{RESET}");
                Environment.Exit(1);
            }
            string envContent = BuildEnvContent(args.Env, args.EnvFile);
            if (ServiceEnvSet(target, envContent, publicKey, secretKey))
            {
                Console.WriteLine($"{GREEN}Vault updated for service {target}{RESET}");
            }
            else
            {
                Console.Error.WriteLine($"{RED}Error: Failed to update vault{RESET}");
                Environment.Exit(1);
            }
        }
        else if (action == "export")
        {
            if (string.IsNullOrEmpty(target))
            {
                Console.Error.WriteLine($"{RED}Error: service env export requires service ID{RESET}");
                Environment.Exit(1);
            }
            var result = ServiceEnvExport(target, publicKey, secretKey);
            if (result.ContainsKey("env"))
            {
                Console.Write(result["env"]);
            }
            else if (result.ContainsKey("content"))
            {
                Console.Write(result["content"]);
            }
        }
        else if (action == "delete")
        {
            if (string.IsNullOrEmpty(target))
            {
                Console.Error.WriteLine($"{RED}Error: service env delete requires service ID{RESET}");
                Environment.Exit(1);
            }
            if (ServiceEnvDelete(target, publicKey, secretKey))
            {
                Console.WriteLine($"{GREEN}Vault deleted for service {target}{RESET}");
            }
            else
            {
                Console.Error.WriteLine($"{RED}Error: Failed to delete vault{RESET}");
                Environment.Exit(1);
            }
        }
        else
        {
            Console.Error.WriteLine($"{RED}Error: Unknown env action: {action}{RESET}");
            Console.Error.WriteLine("Usage: Un service env <status|set|export|delete> <service_id>");
            Environment.Exit(1);
        }
    }

    static string ToJson(object obj)
    {
        if (obj == null) return "null";
        if (obj is string s) return JsonEscape(s);
        if (obj is int || obj is long || obj is double || obj is float) return obj.ToString();
        if (obj is bool b) return b.ToString().ToLower();
        if (obj is Dictionary<string, object> dict)
        {
            var sb = new StringBuilder("{");
            bool first = true;
            foreach (var kv in dict)
            {
                if (!first) sb.Append(",");
                first = false;
                sb.Append(JsonEscape(kv.Key)).Append(":").Append(ToJson(kv.Value));
            }
            sb.Append("}");
            return sb.ToString();
        }
        if (obj is Dictionary<string, string> strDict)
        {
            var sb = new StringBuilder("{");
            bool first = true;
            foreach (var kv in strDict)
            {
                if (!first) sb.Append(",");
                first = false;
                sb.Append(JsonEscape(kv.Key)).Append(":").Append(JsonEscape(kv.Value));
            }
            sb.Append("}");
            return sb.ToString();
        }
        if (obj is List<object> list)
        {
            var sb = new StringBuilder("[");
            for (int i = 0; i < list.Count; i++)
            {
                if (i > 0) sb.Append(",");
                sb.Append(ToJson(list[i]));
            }
            sb.Append("]");
            return sb.ToString();
        }
        if (obj is List<int> intList)
        {
            var sb = new StringBuilder("[");
            for (int i = 0; i < intList.Count; i++)
            {
                if (i > 0) sb.Append(",");
                sb.Append(intList[i]);
            }
            sb.Append("]");
            return sb.ToString();
        }
        if (obj is List<Dictionary<string, string>> dictList)
        {
            var sb = new StringBuilder("[");
            for (int i = 0; i < dictList.Count; i++)
            {
                if (i > 0) sb.Append(",");
                sb.Append(ToJson(dictList[i]));
            }
            sb.Append("]");
            return sb.ToString();
        }
        // Any other map (after string): keys are escaped as JSON strings
        if (obj is System.Collections.IDictionary anyDict)
        {
            var sb = new StringBuilder("{");
            bool first = true;
            foreach (System.Collections.DictionaryEntry de in anyDict)
            {
                if (!first) sb.Append(",");
                first = false;
                sb.Append(JsonEscape(Convert.ToString(de.Key))).Append(":").Append(ToJson(de.Value));
            }
            sb.Append("}");
            return sb.ToString();
        }
        // Any other list/array/seq (List<string>, string[], ...) -> JSON array
        if (obj is System.Collections.IEnumerable seq)
        {
            var sb = new StringBuilder("[");
            bool first = true;
            foreach (object item in seq)
            {
                if (!first) sb.Append(",");
                first = false;
                sb.Append(ToJson(item));
            }
            sb.Append("]");
            return sb.ToString();
        }
        return JsonEscape(obj.ToString());
    }

    internal static string JsonEscape(string s)
    {
        var sb = new StringBuilder("\"");
        foreach (char c in s)
        {
            switch (c)
            {
                case '"': sb.Append("\\\""); break;
                case '\\': sb.Append("\\\\"); break;
                case '\n': sb.Append("\\n"); break;
                case '\r': sb.Append("\\r"); break;
                case '\t': sb.Append("\\t"); break;
                case '\b': sb.Append("\\b"); break;
                case '\f': sb.Append("\\f"); break;
                default:
                    if (c < 0x20) sb.Append("\\u").Append(((int)c).ToString("x4"));
                    else sb.Append(c);
                    break;
            }
        }
        sb.Append("\"");
        return sb.ToString();
    }

    static Dictionary<string, object> ParseJson(string json)
    {
        json = json.Trim();
        if (json.StartsWith("["))
        {
            var arr = ParseJsonValue(json, 0).Item1;
            return new Dictionary<string, object> { ["items"] = arr };
        }
        if (!json.StartsWith("{")) return new Dictionary<string, object>();

        var result = new Dictionary<string, object>();
        int i = 1;

        while (i < json.Length)
        {
            while (i < json.Length && char.IsWhiteSpace(json[i])) i++;
            if (json[i] == '}') break;

            if (json[i] == '"')
            {
                int keyStart = ++i;
                while (i < json.Length && json[i] != '"')
                {
                    if (json[i] == '\\') i++;
                    i++;
                }
                string key = json.Substring(keyStart, i - keyStart).Replace("\\\"", "\"").Replace("\\\\", "\\");
                i++;

                while (i < json.Length && (char.IsWhiteSpace(json[i]) || json[i] == ':')) i++;

                var valuePair = ParseJsonValue(json, i);
                result[key] = valuePair.Item1;
                i = valuePair.Item2;

                while (i < json.Length && (char.IsWhiteSpace(json[i]) || json[i] == ',')) i++;
            }
            else
            {
                i++;
            }
        }
        return result;
    }

    static Tuple<object, int> ParseJsonValue(string json, int start)
    {
        int i = start;
        while (i < json.Length && char.IsWhiteSpace(json[i])) i++;

        if (json[i] == '"')
        {
            i++;
            var sb = new StringBuilder();
            bool escaped = false;
            while (i < json.Length)
            {
                char c = json[i];
                if (escaped)
                {
                    switch (c)
                    {
                        case 'n': sb.Append('\n'); break;
                        case 'r': sb.Append('\r'); break;
                        case 't': sb.Append('\t'); break;
                        case '"': sb.Append('"'); break;
                        case '\\': sb.Append('\\'); break;
                        case 'u':
                            if (i + 4 < json.Length && int.TryParse(json.Substring(i + 1, 4), System.Globalization.NumberStyles.HexNumber, null, out int cp))
                            {
                                sb.Append((char)cp);
                                i += 4;
                            }
                            else sb.Append(c);
                            break;
                        default: sb.Append(c); break;
                    }
                    escaped = false;
                }
                else if (c == '\\')
                {
                    escaped = true;
                }
                else if (c == '"')
                {
                    return Tuple.Create((object)sb.ToString(), i + 1);
                }
                else
                {
                    sb.Append(c);
                }
                i++;
            }
        }
        else if (json[i] == '{')
        {
            int depth = 1;
            int objStart = i++;
            bool inString = false;
            while (i < json.Length && depth > 0)
            {
                // Braces inside string values (log lines, messages) do not nest
                if (inString)
                {
                    if (json[i] == '\\') i++;
                    else if (json[i] == '"') inString = false;
                }
                else if (json[i] == '"') inString = true;
                else if (json[i] == '{') depth++;
                else if (json[i] == '}') depth--;
                i++;
            }
            return Tuple.Create((object)ParseJson(json.Substring(objStart, i - objStart)), i);
        }
        else if (json[i] == '[')
        {
            var list = new List<object>();
            i++;
            while (i < json.Length)
            {
                while (i < json.Length && char.IsWhiteSpace(json[i])) i++;
                if (json[i] == ']')
                {
                    i++;
                    break;
                }
                var item = ParseJsonValue(json, i);
                list.Add(item.Item1);
                i = item.Item2;
                while (i < json.Length && (char.IsWhiteSpace(json[i]) || json[i] == ',')) i++;
            }
            return Tuple.Create((object)list, i);
        }
        else if (char.IsDigit(json[i]) || json[i] == '-')
        {
            int numStart = i;
            while (i < json.Length && (char.IsDigit(json[i]) || json[i] == '.' || json[i] == '-')) i++;
            string num = json.Substring(numStart, i - numStart);
            return Tuple.Create((object)(num.Contains(".") ? (object)double.Parse(num, System.Globalization.CultureInfo.InvariantCulture) : (int.TryParse(num, out int iv) ? (object)iv : (object)long.Parse(num))), i);
        }
        else if (json.Substring(i).StartsWith("true"))
        {
            return Tuple.Create((object)true, i + 4);
        }
        else if (json.Substring(i).StartsWith("false"))
        {
            return Tuple.Create((object)false, i + 5);
        }
        else if (json.Substring(i).StartsWith("null"))
        {
            return Tuple.Create((object)null, i + 4);
        }
        return Tuple.Create((object)null, i);
    }

    class Args
    {
        public string Command = null;
        public string SourceFile = null;
        public string ApiKey = null;
        public string Network = null;
        public string Os = null;  // --os, normalized: null (omitted), "linux" or "freebsd"
        public int Vcpu = 0;
        public bool VcpuSpecified = false;
        public List<string> Env = new List<string>();
        public List<string> Files = new List<string>();
        public List<string> FilePaths = new List<string>();
        public bool Artifacts = false;
        public string OutputDir = null;
        public bool SessionList = false;
        public string SessionShell = null;
        public string SessionKill = null;
        public string SessionBoost = null;
        public string SessionUnboost = null;
        public string SessionSnapshot = null;
        public bool SessionTmux = false;
        public bool SessionScreen = false;
        public bool ServiceList = false;
        public string ServiceName = null;
        public string ServicePorts = null;
        public string ServiceDomains = null;
        public string ServiceAddDomain = null;
        public string ServiceRemoveDomain = null;
        public string ServiceSetDomains = null;
        public string ServiceBootstrap = null;
        public string ServiceBootstrapFile = null;
        public string ServiceInfo = null;
        public string ServiceLogs = null;
        public string ServiceTail = null;
        public string ServiceSleep = null;
        public string ServiceWake = null;
        public string ServiceDestroy = null;
        public string ServiceResize = null;
        public string ServiceFork = null;
        public bool ServiceNoStart = false;
        public string ServiceCron = null;
        public string ServiceCronSet = null;
        public string ServiceCronSchedule = null;
        public string ServiceCronCommand = null;
        public string ServiceCronSync = null;
        public string ServiceCronClear = null;
        public string ServiceMaxUnattended = null;
        public string ServiceType = null;
        public string ServiceExecute = null;
        public string ServiceCommand = null;
        public string ServiceDumpBootstrap = null;
        public string ServiceDumpFile = null;
        public string ServiceUnfreezeOnDemand = null;
        public bool ServiceUnfreezeOnDemandEnabled = true;
        public string ServiceShowFreezePage = null;
        public bool ServiceShowFreezePageEnabled = true;
        public bool ServiceCreateUnfreezeOnDemand = false;
        public string ServiceRedeploy = null;
        public string ServiceSnapshot = null;
        public string ServiceLock = null;
        public string ServiceUnlock = null;
        public string SnapshotName = null;
        public bool SnapshotHot = false;
        public string EnvFile = null;
        public string EnvAction = null;
        public string EnvTarget = null;
        public bool SnapshotList = false;
        public string SnapshotInfo = null;
        public string SnapshotDelete = null;
        public string SnapshotLock = null;
        public string SnapshotUnlock = null;
        public string SnapshotRestore = null;
        public string SnapshotClone = null;
        public string SnapshotCloneType = null;
        public bool ImageList = false;
        public string ImageInfo = null;
        public string ImageDelete = null;
        public string ImageLock = null;
        public string ImageUnlock = null;
        public string ImagePublish = null;
        public string ImageSourceType = null;
        public string ImageVisibility = null;
        public string ImageVisibilityMode = null;
        public string ImageSpawn = null;
        public string ImageClone = null;
        public string ImageFilter = null;
        public string ImageGrant = null;
        public string ImageGrantKey = null;
        public string ImageRevoke = null;
        public string ImageRevokeKey = null;
        public string ImageTrusted = null;
        public string ImageTransfer = null;
        public string ImageTransferKey = null;
        public string ImageDescription = null;
        public bool KeyBuyCredit = false;
        public bool KeyRotate = false;
        public string KeyOtp = null;
        public bool LanguagesJson = false;
        public int Account = -1;
    }

    static List<Dictionary<string, string>> BuildInputFiles(List<string> files, List<string> filePaths)
    {
        var inputFiles = new List<Dictionary<string, string>>();
        foreach (var filepath in files)
        {
            var content = File.ReadAllBytes(filepath);
            inputFiles.Add(new Dictionary<string, string>
            {
                ["filename"] = Path.GetFileName(filepath),
                ["content"] = Convert.ToBase64String(content)
            });
        }
        foreach (var filepath in filePaths)
        {
            var content = File.ReadAllBytes(filepath);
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

    static Args ParseArgs(string[] args)
    {
        var result = new Args();
        for (int i = 0; i < args.Length; i++)
        {
            string arg = args[i];
            if (arg == "session") result.Command = "session";
            else if (arg == "service") result.Command = "service";
            else if (arg == "key") result.Command = "key";
            else if (arg == "languages") result.Command = "languages";
            else if (arg == "snapshot" && result.Command == null) result.Command = "snapshot";
            else if (arg == "image" && result.Command == null) result.Command = "image";
            else if (arg == "env" && result.Command == "service")
            {
                // Parse: service env <action> <target>
                if (i + 1 < args.Length && !args[i + 1].StartsWith("-"))
                {
                    result.EnvAction = args[++i];
                    if (i + 1 < args.Length && !args[i + 1].StartsWith("-"))
                    {
                        result.EnvTarget = args[++i];
                    }
                }
            }
            else if (arg == "-k" || arg == "--api-key") result.ApiKey = RequireArg(args, ref i, arg);
            else if (arg == "-n" || arg == "--network") result.Network = RequireArg(args, ref i, arg);
            else if (arg == "--os") result.Os = Unsandbox.NormalizeOs(i + 1 < args.Length ? args[++i] : "");
            else if (arg.StartsWith("--os=")) result.Os = Unsandbox.NormalizeOs(arg.Substring(5));
            else if (arg == "-v" || arg == "--vcpu")
            {
                if (i + 1 >= args.Length)
                {
                    Console.Error.WriteLine($"{RED}Error: {arg} requires a vCPU count (1-8){RESET}");
                    Environment.Exit(1);
                }
                int parsedVcpu;
                if (!int.TryParse(args[++i], out parsedVcpu) || parsedVcpu < 1 || parsedVcpu > 8)
                {
                    Console.Error.WriteLine($"{RED}Error: vCPU must be an integer between 1 and 8{RESET}");
                    Environment.Exit(1);
                }
                result.Vcpu = parsedVcpu;
                result.VcpuSpecified = true;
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
                    Environment.Exit(2);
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
            else if (arg == "--boost")
            {
                if (i + 1 >= args.Length)
                {
                    Console.Error.WriteLine($"{RED}Error: --boost requires a session ID{RESET}");
                    Environment.Exit(1);
                }
                result.SessionBoost = args[++i];
            }
            else if (arg == "--unboost")
            {
                if (i + 1 >= args.Length)
                {
                    Console.Error.WriteLine($"{RED}Error: --unboost requires a session ID{RESET}");
                    Environment.Exit(1);
                }
                result.SessionUnboost = args[++i];
            }
            else if (arg == "--name") result.ServiceName = RequireArg(args, ref i, arg);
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
                if (result.Command == "snapshot") result.SnapshotInfo = val;
                else if (result.Command == "image") result.ImageInfo = val;
                else result.ServiceInfo = val;
            }
            else if (arg == "--delete")
            {
                var val = RequireArg(args, ref i, arg);
                if (result.Command == "snapshot") result.SnapshotDelete = val;
                else if (result.Command == "image") result.ImageDelete = val;
            }
            else if (arg == "--lock")
            {
                var val = RequireArg(args, ref i, arg);
                if (result.Command == "snapshot") result.SnapshotLock = val;
                else if (result.Command == "image") result.ImageLock = val;
                else if (result.Command == "service") result.ServiceLock = val;
            }
            else if (arg == "--unlock")
            {
                var val = RequireArg(args, ref i, arg);
                if (result.Command == "snapshot") result.SnapshotUnlock = val;
                else if (result.Command == "image") result.ImageUnlock = val;
                else if (result.Command == "service") result.ServiceUnlock = val;
            }
            else if (arg == "--snapshot")
            {
                if (i + 1 >= args.Length)
                {
                    Console.Error.WriteLine($"{RED}Error: --snapshot requires an ID{RESET}");
                    Environment.Exit(1);
                }
                var val = args[++i];
                if (result.Command == "session") result.SessionSnapshot = val;
                else if (result.Command == "service") result.ServiceSnapshot = val;
            }
            else if (arg == "--snapshot-name")
            {
                if (i + 1 >= args.Length)
                {
                    Console.Error.WriteLine($"{RED}Error: --snapshot-name requires a name{RESET}");
                    Environment.Exit(1);
                }
                result.SnapshotName = args[++i];
            }
            else if (arg == "--hot") result.SnapshotHot = true;
            else if (arg == "--clone")
            {
                var val = RequireArg(args, ref i, arg);
                if (result.Command == "snapshot") result.SnapshotClone = val;
                else if (result.Command == "image") result.ImageClone = val;
            }
            else if (arg == "--clone-type") result.SnapshotCloneType = RequireArg(args, ref i, arg);
            else if (arg == "--restore") result.SnapshotRestore = RequireArg(args, ref i, arg);
            else if (arg == "--publish") result.ImagePublish = RequireArg(args, ref i, arg);
            else if (arg == "--source-type") result.ImageSourceType = RequireArg(args, ref i, arg);
            else if (arg == "--visibility")
            {
                result.ImageVisibility = RequireArg(args, ref i, arg);
                if (i + 1 < args.Length && !args[i + 1].StartsWith("-")) result.ImageVisibilityMode = args[++i];
            }
            else if (arg == "--spawn") result.ImageSpawn = RequireArg(args, ref i, arg);
            else if (arg == "--owned" && result.Command == "image") result.ImageFilter = "owned";
            else if (arg == "--shared" && result.Command == "image") result.ImageFilter = "shared";
            else if (arg == "--public" && result.Command == "image") result.ImageFilter = "public";
            else if (arg == "--description") result.ImageDescription = RequireArg(args, ref i, arg);
            else if (arg == "--trusted") result.ImageTrusted = RequireArg(args, ref i, arg);
            else if (arg == "--grant")
            {
                result.ImageGrant = RequireArg(args, ref i, arg);
                if (i + 1 < args.Length && !args[i + 1].StartsWith("-")) result.ImageGrantKey = args[++i];
            }
            else if (arg == "--revoke")
            {
                result.ImageRevoke = RequireArg(args, ref i, arg);
                if (i + 1 < args.Length && !args[i + 1].StartsWith("-")) result.ImageRevokeKey = args[++i];
            }
            else if (arg == "--transfer")
            {
                result.ImageTransfer = RequireArg(args, ref i, arg);
                if (i + 1 < args.Length && !args[i + 1].StartsWith("-")) result.ImageTransferKey = args[++i];
            }
            else if (arg == "--logs") result.ServiceLogs = RequireArg(args, ref i, arg);
            else if (arg == "--tail") result.ServiceTail = RequireArg(args, ref i, arg);
            else if (arg == "--freeze") result.ServiceSleep = RequireArg(args, ref i, arg);
            else if (arg == "--unfreeze") result.ServiceWake = RequireArg(args, ref i, arg);
            else if (arg == "--destroy") result.ServiceDestroy = RequireArg(args, ref i, arg);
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
                string forkVal = arg.Substring("--fork=".Length);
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
                string cronVal = arg.Substring("--cron=".Length);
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
                string syncVal = arg.Substring("--cron-sync=".Length);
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
                string clearVal = arg.Substring("--cron-clear=".Length);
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
                string muVal = arg.Substring("--max-unattended=".Length);
                if (string.IsNullOrEmpty(muVal))
                {
                    Console.Error.WriteLine($"{RED}Error: --max-unattended requires an integer between 1 and 100{RESET}");
                    Environment.Exit(1);
                }
                result.ServiceMaxUnattended = muVal;
            }
            else if (arg.StartsWith("--name=")) result.ServiceName = arg.Substring("--name=".Length);
            else if (arg.StartsWith("--ports=")) result.ServicePorts = arg.Substring("--ports=".Length);
            else if (arg.StartsWith("--network=")) result.Network = arg.Substring("--network=".Length);
            else if (arg.StartsWith("--vcpu="))
            {
                int parsedVcpu;
                if (!int.TryParse(arg.Substring("--vcpu=".Length), System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, out parsedVcpu) || parsedVcpu < 1 || parsedVcpu > 8)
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
            else if (arg == "--redeploy") result.ServiceRedeploy = RequireArg(args, ref i, arg);
            else if (arg == "--buy-credit") result.KeyBuyCredit = true;
            else if (arg == "--rotate") result.KeyRotate = true;
            else if (arg == "--otp") result.KeyOtp = RequireArg(args, ref i, arg);
            else if (arg == "--json") result.LanguagesJson = true;
            else if (arg == "--account")
            {
                string rawAcct = RequireArg(args, ref i, arg);
                int parsedAcct;
                if (!TryParseAccountIndex(rawAcct, out parsedAcct))
                {
                    Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                    Environment.Exit(1);
                }
                result.Account = parsedAcct;
            }
            else if (arg.StartsWith("--account="))
            {
                int parsedAcct;
                if (!TryParseAccountIndex(arg.Substring("--account=".Length), out parsedAcct))
                {
                    Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                    Environment.Exit(1);
                }
                result.Account = parsedAcct;
            }
            else if (!arg.StartsWith("-")) result.SourceFile = arg;
        }
        return result;
    }

    // HOME (or USERPROFILE), or null when neither is set or both are empty:
    // never fall back to CWD or "/.unsandbox".
    internal static string GetHomeDir()
    {
        string home = Environment.GetEnvironmentVariable("HOME");
        if (!string.IsNullOrEmpty(home)) return home;
        home = Environment.GetEnvironmentVariable("USERPROFILE");
        return string.IsNullOrEmpty(home) ? null : home;
    }

    static string GetLanguagesCachePath()
    {
        string home = GetHomeDir();
        return home == null ? null : Path.Combine(home, ".unsandbox", "languages.json");
    }

    static List<string> LoadLanguagesCache()
    {
        string cachePath = GetLanguagesCachePath();
        if (cachePath == null || !File.Exists(cachePath)) return null;

        try
        {
            string content = Un.ReadPrivateFile(cachePath);
            double mtime = new DateTimeOffset(File.GetLastWriteTimeUtc(cachePath)).ToUnixTimeSeconds();
            double now = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            if (now - mtime < 3600)
            {
                var data = ParseJson(content);
                if (data.ContainsKey("languages") && data["languages"] is List<object> langs)
                    return langs.ConvertAll(x => x.ToString());
            }
        }
        catch { }
        return null;
    }

    static void SaveLanguagesCache(List<string> languages)
    {
        try
        {
            string cachePath = GetLanguagesCachePath();
            if (cachePath == null) return;
            string cacheDir = Path.GetDirectoryName(cachePath);
            if (!Directory.Exists(cacheDir)) Directory.CreateDirectory(cacheDir);
            if (Un.IsSymlink(cachePath)) return;

            long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            var sb = new StringBuilder();
            sb.Append("{\"languages\":[");
            for (int i = 0; i < languages.Count; i++)
            {
                if (i > 0) sb.Append(",");
                sb.Append(Un.JsonEscape(languages[i]));
            }
            sb.Append("],\"timestamp\":").Append(timestamp).Append("}");
            Un.WritePrivateFile(cachePath, sb.ToString());
        }
        catch { }
    }

    static void CmdLanguages(Args args)
    {
        // Try cache first
        var languages = LoadLanguagesCache();

        if (languages == null)
        {
            var (publicKey, secretKey) = GetApiKeys(args.ApiKey, args.Account);
            var result = ApiRequest("/languages", "GET", null, publicKey, secretKey);
            languages = new List<string>();
            if (result.ContainsKey("languages") && result["languages"] is List<object> langs)
                languages = langs.ConvertAll(x => x.ToString());
            SaveLanguagesCache(languages);
        }

        if (args.LanguagesJson)
        {
            var sb = new StringBuilder("[");
            for (int i = 0; i < languages.Count; i++)
            {
                if (i > 0) sb.Append(",");
                sb.Append("\"").Append(languages[i]).Append("\"");
            }
            sb.Append("]");
            Console.WriteLine(sb.ToString());
        }
        else
        {
            foreach (var lang in languages)
                Console.WriteLine(lang);
        }
    }

    // =========================================================================
    // un paas logs: portal GET /logs/{source}[/stream] (partner log access)
    // =========================================================================

    const string PAAS_LOGS_HELP = @"Usage: Un paas logs [options] [SOURCE]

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

Requires a partner API key with log access enabled.";

    static int CmdPaas(string[] rest, int preAccount = -1)
    {
        if (rest.Length == 0)
        {
            Console.Error.WriteLine("Usage: Un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs");
            return 1;
        }
        if (rest[0] != "logs")
        {
            Console.Error.WriteLine($"Error: Unknown paas command '{rest[0]}'");
            Console.Error.WriteLine("Usage: Un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs");
            return 1;
        }
        string source = "all";
        string since = null, grep = null, level = null, cliPk = null, cliSk = null, cursorFile = null;
        int lines = 100, account = preAccount;
        bool follow = false, json = false;
        for (int i = 1; i < rest.Length; i++)
        {
            string a = rest[i];
            bool hasNext = i + 1 < rest.Length;
            if (a == "-p" && hasNext) cliPk = rest[++i];
            else if (a == "-k" && hasNext) cliSk = rest[++i];
            else if (a == "--account")
            {
                if (!hasNext)
                {
                    Console.Error.WriteLine($"{RED}Error: --account requires a non-negative integer{RESET}");
                    return 1;
                }
                int parsedAcct;
                if (!TryParseAccountIndex(rest[++i], out parsedAcct))
                {
                    Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                    return 1;
                }
                account = parsedAcct;
            }
            else if (a.StartsWith("--account="))
            {
                int parsedAcct;
                if (!TryParseAccountIndex(a.Substring("--account=".Length), out parsedAcct))
                {
                    Console.Error.WriteLine($"{RED}Error: --account must be a non-negative integer{RESET}");
                    return 1;
                }
                account = parsedAcct;
            }
            else if (a == "--source" && hasNext) source = rest[++i];
            else if (a == "--all") source = "all";
            else if (a == "--api") source = "api";
            else if (a == "--portal") source = "portal";
            else if (a == "--pool" && hasNext) source = "pool/" + rest[++i];
            else if ((a == "--lines" || a == "-n") && hasNext)
                lines = Math.Max(1, Math.Min(10000, int.TryParse(rest[++i], out int l) ? l : 1));
            else if (a == "--since" && hasNext) since = rest[++i];
            else if (a == "--grep" && hasNext) grep = rest[++i];
            else if ((a == "--level" || a == "-l") && hasNext) level = rest[++i];
            else if (a == "--cursor-file" && hasNext) cursorFile = rest[++i];
            else if (a.StartsWith("--cursor-file=")) cursorFile = a.Substring("--cursor-file=".Length); // empty -> default
            else if (a == "--follow" || a == "-f") follow = true;
            else if (a == "--json") json = true;
            else if (a == "-h" || a == "--help") { Console.Error.WriteLine(PAAS_LOGS_HELP); return 0; }
            else if (!a.StartsWith("-")) source = a; // bare positional source: paas logs api
        }

        string path;
        try { path = Unsandbox.LogsPath(source, follow); }
        catch (ArgumentException ex) { Console.Error.WriteLine($"Error: {ex.Message}"); return 1; }

        string pk, sk;
        if (!string.IsNullOrEmpty(cliPk) && !string.IsNullOrEmpty(cliSk)) { pk = cliPk; sk = cliSk; }
        else
        {
            (pk, sk) = GetApiKeys(null, account);
            if (!string.IsNullOrEmpty(cliPk)) pk = cliPk;
            if (!string.IsNullOrEmpty(cliSk)) sk = cliSk;
        }
        if (string.IsNullOrEmpty(pk) || string.IsNullOrEmpty(sk))
        {
            Console.Error.WriteLine("Error: paas logs needs HMAC keys (UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY, -p/-k, or accounts.csv)");
            return 1;
        }

        string cursorPath = PaasCursorPath(cursorFile);
        if (follow) return PaasLogsStream(source, path, grep, level, pk, sk, cursorPath);

        if (since == null) since = PaasCursorRead(cursorPath) ?? "5m";
        int status; string body; string retryAfter;
        try { (status, body, retryAfter) = Unsandbox.PortalGet(path, Unsandbox.PaasLogsQuery(lines, since, grep, level), pk, sk); }
        catch (Exception ex) { Console.Error.WriteLine($"Error: Network error fetching logs: {ex.Message}"); return 1; }
        if (status != 200)
        {
            PaasHttpError(status, body, retryAfter);
            return 1;
        }
        PaasCursorWrite(cursorPath);
        if (json) { Console.WriteLine(body); return 0; }
        List<object> entries = null;
        try
        {
            var root = ParseJson(body ?? "");
            if (root.ContainsKey("lines")) entries = root["lines"] as List<object>;
        }
        catch (Exception) { entries = null; }
        if (entries == null)
        {
            Console.Error.WriteLine("Error: Invalid response format");
            return 1;
        }
        foreach (var entry in entries) PaasPrintEntry(entry);
        return 0;
    }

    // String entries print as-is; {source,line} objects as "%-12s %s"; {line} alone as line.
    static void PaasPrintEntry(object entry)
    {
        if (entry is Dictionary<string, object> d)
        {
            string line = d.ContainsKey("line") && d["line"] != null ? d["line"].ToString() : "";
            if (d.ContainsKey("source") && d["source"] != null)
                Console.WriteLine($"{d["source"].ToString().PadRight(12)} {line}");
            else
                Console.WriteLine(line);
        }
        else if (entry is bool b) Console.WriteLine(b ? "true" : "false");
        else if (entry != null) Console.WriteLine(Convert.ToString(entry, System.Globalization.CultureInfo.InvariantCulture));
    }

    // 401 auth / 402 + credit-403 buy-credit hint / 403 log access / 429 retry / other HTTP N.
    static void PaasHttpError(int status, string body, string retryAfter)
    {
        var err = new UnsandboxApiException(status, body, retryAfter);
        var parsed = Unsandbox.ParseErrorBody(body);
        string apiErr = parsed.ContainsKey("error") && parsed["error"] is string es && es.Length > 0 ? es : err.ApiMessage;
        if (status == 401)
        {
            Console.Error.WriteLine("Error: HTTP 401 — authentication failed (check your public/secret key)");
        }
        else if (status == 402 || (status == 403 && err.CreditRequired))
        {
            Console.Error.WriteLine($"{RED}Error: {err.Message}{RESET}");
            if (err.UpgradeUrl == null)
                Console.Error.WriteLine($"Payment required: Visit {Unsandbox.PortalBase}/buy-credit (or: un key --buy-credit)");
        }
        else if (status == 403)
        {
            Console.Error.WriteLine("Error: HTTP 403 — forbidden (log access not enabled for this key)");
        }
        else if (status == 429)
        {
            Console.Error.WriteLine(err.RetryAfterSeconds >= 0
                ? $"Error: HTTP 429 — rate limited, retry later (retry after {err.RetryAfterSeconds}s)"
                : "Error: HTTP 429 — rate limited, retry later");
        }
        else
        {
            Console.Error.WriteLine(apiErr != null ? $"Error: HTTP {status} — {apiErr}" : $"Error: HTTP {status}");
        }
    }

    // Cursor shared with every other SDK: $HOME/.unsandbox/paas_log_cursor (or --cursor-file).
    static string PaasCursorPath(string overridePath)
    {
        if (!string.IsNullOrEmpty(overridePath)) return overridePath;
        string home = GetHomeDir();
        return home == null ? null : Path.Combine(home, ".unsandbox", "paas_log_cursor");
    }

    static string PaasCursorRead(string path)
    {
        try
        {
            if (path == null || !File.Exists(path)) return null;
            if (!long.TryParse(Un.ReadPrivateFile(path).Trim(), out long ts) || ts <= 0) return null;
            return $"{Math.Max(DateTimeOffset.UtcNow.ToUnixTimeSeconds() - ts, 5)}s";
        }
        catch (Exception) { return null; }
    }

    // Best effort: atomic 0600 write (symlinks refused); failures stay silent.
    static void PaasCursorWrite(string path)
    {
        try
        {
            if (path == null) return;
            string dir = Path.GetDirectoryName(Path.GetFullPath(path));
            string defaultPath = PaasCursorPath(null);
            bool ownDir = defaultPath != null && dir == Path.GetDirectoryName(Path.GetFullPath(defaultPath));
            // Only our own ~/.unsandbox is created / tightened to 0700; a custom
            // --cursor-file parent is never created or chmod'ed.
            if (ownDir)
            {
                if (!Directory.Exists(dir)) Directory.CreateDirectory(dir);
                if (IsUnixLike()) chmod(dir, Convert.ToUInt32("700", 8));
            }
            WritePrivateFile(path, $"{DateTimeOffset.UtcNow.ToUnixTimeSeconds()}\n");
        }
        catch (Exception) { }
    }

    // SSE follow loop: fresh HMAC per connection, reconnect with since / since_id,
    // backoff 2s doubling to 30s (reset after a connection that lived > 30s).
    static int PaasLogsStream(string source, string path, string grep, string level, string pk, string sk, string cursorPath)
    {
        Console.Error.WriteLine($"Streaming {source} logs... (Ctrl+C to stop)");
        Console.CancelKeyPress += (sender, e) => PaasCursorWrite(cursorPath);
        int delay = 2;
        DateTime? lastRecv = null;
        string lastId = null;
        bool reconnect = false;
        while (true)
        {
            string since = null;
            if (reconnect && lastRecv.HasValue)
                since = $"{Math.Max((int)(DateTime.UtcNow - lastRecv.Value).TotalSeconds + 5, 10)}s";
            string sinceId = reconnect ? lastId : null;
            // Fresh HMAC headers each connection (timestamps expire)
            HttpWebRequest request = Unsandbox.PortalRequest(path, Unsandbox.PaasLogsQuery(null, since, grep, level, sinceId), pk, sk, true);
            if (sinceId != null) request.Headers.Add("Last-Event-ID", sinceId);
            int status = 0;
            string errBody = "";
            string retryAfter = null;
            DateTime started = DateTime.UtcNow;
            try
            {
                using (var response = (HttpWebResponse)request.GetResponse())
                {
                    status = (int)response.StatusCode;
                    if (status == 200)
                    {
                        using (var reader = new StreamReader(response.GetResponseStream(), new UTF8Encoding(false)))
                        {
                            string line;
                            while ((line = reader.ReadLine()) != null)
                            {
                                if (line.StartsWith("id:"))
                                {
                                    string id = line.Substring(3).Trim();
                                    if (id.Length > 0) lastId = id;
                                    continue;
                                }
                                if (!line.StartsWith("data:")) continue;
                                string payload = line.Substring(5);
                                if (payload.StartsWith(" ")) payload = payload.Substring(1);
                                if (payload == ":keepalive") continue;
                                lastRecv = DateTime.UtcNow;
                                PaasPrintEvent(payload);
                            }
                        }
                        PaasCursorWrite(cursorPath);
                    }
                }
            }
            catch (WebException ex) when (ex.Response is HttpWebResponse errResponse)
            {
                status = (int)errResponse.StatusCode;
                retryAfter = errResponse.Headers["Retry-After"];
                try
                {
                    using (var reader = new StreamReader(errResponse.GetResponseStream()))
                        errBody = reader.ReadToEnd();
                }
                catch (Exception) { }
            }
            catch (Exception)
            {
                // Dropped connection, connect timeout or idle read timeout: reconnect
                if (status == 200) PaasCursorWrite(cursorPath);
            }
            if ((DateTime.UtcNow - started).TotalSeconds > 30) delay = 2;
            if (status == 200 || status == 0 || status == 429 || status >= 500)
            {
                System.Threading.Thread.Sleep(delay * 1000);
                delay = Math.Min(delay * 2, 30);
                reconnect = true;
                continue;
            }
            PaasHttpError(status, errBody, retryAfter);
            return 1;
        }
    }

    // One SSE data payload: JSON {source,line} like batch output, other JSON
    // objects skipped, non-JSON printed raw.
    static void PaasPrintEvent(string payload)
    {
        if (!payload.TrimStart().StartsWith("{"))
        {
            Console.WriteLine(payload);
            return;
        }
        Dictionary<string, object> ev;
        try { ev = ParseJson(payload); }
        catch (Exception) { Console.WriteLine(payload); return; }
        if (ev.ContainsKey("line")) PaasPrintEntry(ev);
    }

    static void PrintHelp()
    {
        Console.WriteLine(@"Usage: Un [options] <source_file>
       Un session [options]
       Un service [options]
       Un service env <action> <service_id> [options]
       Un snapshot [options]
       Un image [options]
       Un key [options]
       Un languages [--json]
       Un paas logs [options]

Commands:
  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)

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
  --boost ID        Boost session vCPU (optional -v/--vcpu N, default 2, range 1-8)
  --unboost ID      Unboost session back to 1 vCPU

Service options:
  --list            List services
  --name NAME       Service name
  --ports PORTS     Comma-separated ports
  --domains DOMAINS Comma-separated custom domains
  --type TYPE       Service type (minecraft/mumble/teamspeak/source/tcp/udp)
  --bootstrap CMD   Bootstrap command
  --bootstrap-file FILE   Upload local file as bootstrap script
  --info ID         Get service details
  --logs ID         Get all logs
  --tail ID         Get last 9000 lines
  --freeze ID       Freeze service
  --unfreeze ID     Unfreeze service
  --set-unfreeze-on-demand ID true|false  Set unfreeze-on-demand for service
  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID     Disable auto-unfreeze
  --show-freeze-page ID     Show freeze page when frozen (default)
  --no-show-freeze-page ID  Return JSON error when frozen
  --unfreeze-on-demand      Enable unfreeze-on-demand when creating service (alias: --with-unfreeze-on-demand)
  --destroy ID      Destroy service
  --resize ID       Resize service (requires --vcpu N)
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
  --redeploy ID     Re-run bootstrap (with optional --bootstrap, -f)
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
  --shell NAME      Shell for cloned session
  --ports PORTS     Ports for cloned service

Image options:
  --list            List all images
  --owned           List only images you own
  --shared          List only images shared with you
  --public          List only public images
  --info ID         Get image details
  --delete ID       Delete image
  --lock ID         Prevent deletion
  --unlock ID       Allow deletion
  --publish ID      Publish from service/snapshot (requires --source-type)
  --source-type TYPE   Source type: service or snapshot
  --description TEXT   Description for published / cloned image
  --name NAME       Name for published image / spawned service / clone
  --visibility ID MODE   Set visibility (private/unlisted/public)
  --spawn ID        Spawn new service from image
  --clone ID        Clone image
  --grant ID KEY    Grant an API key access to an image
  --revoke ID KEY   Revoke an API key's access to an image
  --trusted ID      List API keys trusted for an image
  --transfer ID KEY Transfer image ownership to another API key

Key options:
  --buy-credit      Open browser to buy credit
  --rotate          Rotate the key's secret (emailed one-time code)
  --otp CODE        Finish a rotation started without a terminal

Languages options:
  --json            Output as JSON array");
    }
}

// =============================================================================
// Library API - For embedding in other .NET applications
// =============================================================================

/// <summary>
/// Unsandbox SDK for C# (Mono) - Full library API matching the C reference implementation
/// </summary>
public static class Unsandbox
{
    private static readonly string API_BASE = Un.ResolveApiBase();
    private const string VERSION = "4.4.0";
    private static string _lastError;

    /// <summary>Extension map for language detection</summary>
    public static readonly Dictionary<string, string> ExtMap = new Dictionary<string, string>
    {
        {".py", "python"},
        {".js", "javascript"}, {".mjs", "javascript"}, {".cjs", "javascript"},
        {".ts", "typescript"},
        {".rb", "ruby"},
        {".php", "php"},
        {".pl", "perl"}, {".pm", "perl"},
        {".raku", "raku"}, {".rakumod", "raku"}, {".p6", "raku"}, {".pl6", "raku"},
        {".sh", "bash"}, {".bash", "bash"},
        {".r", "r"}, {".R", "r"},
        {".lua", "lua"},
        {".go", "go"},
        {".rs", "rust"},
        {".c", "c"},
        {".cpp", "cpp"}, {".cc", "cpp"}, {".cxx", "cpp"},
        {".java", "java"},
        {".kt", "kotlin"}, {".kts", "kotlin"},
        {".m", "objc"},
        {".cs", "csharp"},
        {".fs", "fsharp"}, {".fsx", "fsharp"},
        {".hs", "haskell"},
        {".ml", "ocaml"},
        {".clj", "clojure"},
        {".scm", "scheme"}, {".ss", "scheme"},
        {".erl", "erlang"},
        {".ex", "elixir"}, {".exs", "elixir"},
        {".jl", "julia"},
        {".d", "d"},
        {".nim", "nim"},
        {".zig", "zig"},
        {".v", "v"},
        {".cr", "crystal"},
        {".dart", "dart"},
        {".groovy", "groovy"},
        {".f", "fortran"}, {".f90", "fortran"}, {".f95", "fortran"},
        {".f03", "fortran"}, {".f08", "fortran"},
        {".lisp", "commonlisp"}, {".cl", "commonlisp"},
        {".lsp", "lumbda"},
        {".cob", "cobol"}, {".cbl", "cobol"},
        {".tcl", "tcl"},
        {".awk", "awk"},
        {".pro", "prolog"}, {".p", "prolog"},
        {".4th", "forth"}, {".forth", "forth"}, {".fth", "forth"},
        {".ps1", "powershell"}
    };

    /// <summary>
    /// Validate a target OS name case-insensitively and return its canonical
    /// form, "linux" or "freebsd". Anything else (including "") throws.
    /// </summary>
    public static string NormalizeOs(string os)
    {
        string lower = (os ?? "").ToLowerInvariant();
        if (lower == "linux" || lower == "freebsd") return lower;
        if (string.IsNullOrEmpty(os)) throw new ArgumentException("--os requires a value: linux or freebsd");
        throw new ArgumentException($"invalid --os '{os}' (expected linux or freebsd)");
    }

    /// <summary>Parse a comma-separated list of ports, validating each is an integer in 1..65535.</summary>
    public static List<int> ParsePorts(string raw)
    {
        if (string.IsNullOrEmpty(raw))
            throw new ArgumentException("invalid port '' (must be 1-65535)");
        var list = new List<int>();
        foreach (var p in raw.Split(','))
        {
            string trimmed = p.Trim();
            int port;
            if (!int.TryParse(trimmed, System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, out port) || port < 1 || port > 65535)
                throw new ArgumentException($"invalid port '{trimmed}' (must be 1-65535)");
            list.Add(port);
        }
        return list;
    }

    // --- Execution Functions (8) ---

    /// <summary>Execute code synchronously</summary>
    /// <param name="os">Optional target OS: "linux" or "freebsd" (null = API default linux)</param>
    public static ExecuteResult Execute(string language, string code, string publicKey = null, string secretKey = null, string os = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["language"] = language, ["code"] = code };
        try
        {
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = ApiCall("/execute", "POST", payload, pk, sk);
            result = Un.AwaitServiceExecJob(result, p => ApiCall(p, "GET", null, pk, sk));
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

    /// <summary>Execute code asynchronously, returns job ID</summary>
    public static string ExecuteAsync(string language, string code, string publicKey = null, string secretKey = null, string os = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["language"] = language, ["code"] = code, ["async"] = true };
        try
        {
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = ApiCall("/execute/async", "POST", payload, pk, sk);
            return GetString(result, "job_id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    /// <summary>Wait for async job to complete</summary>
    public static ExecuteResult WaitJob(string jobId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            // There is no GET /jobs/:id/wait route: poll GET /jobs/:id with
            // backoff until our job reaches a terminal status.
            int[] pollDelays = { 300, 450, 700, 900, 650, 1600, 2000 };
            int pollCount = 0;
            var stopwatch = System.Diagnostics.Stopwatch.StartNew();
            var maxWait = TimeSpan.FromSeconds(600);
            Dictionary<string, object> result;
            while (true)
            {
                if (stopwatch.Elapsed >= maxWait)
                    throw new TimeoutException($"Timed out waiting for job {jobId} after 600 seconds");
                System.Threading.Thread.Sleep(pollDelays[Math.Min(pollCount, pollDelays.Length - 1)]);
                pollCount++;
                result = ApiCall($"/jobs/{Un.Seg(jobId)}", "GET", null, pk, sk);
                string status = GetString(result, "status");
                if (status == "completed" || status == "failed" || status == "timeout" || status == "cancelled")
                    break;
            }
            // GET /jobs/:id nests program output under "result": lift its keys
            // to the top level when the top level carries no stdout.
            if (!result.ContainsKey("stdout"))
            {
                object nestedObj;
                var nested = result.TryGetValue("result", out nestedObj) ? nestedObj as Dictionary<string, object> : null;
                if (nested != null)
                {
                    var flat = new Dictionary<string, object>(result);
                    foreach (var kv in nested)
                    {
                        if (kv.Key == "status" && flat.ContainsKey("status")) continue;
                        flat[kv.Key] = kv.Value;
                    }
                    result = flat;
                }
            }
            return new ExecuteResult
            {
                Stdout = GetString(result, "stdout"),
                Stderr = GetString(result, "stderr"),
                ExitCode = GetInt(result, "exit_code"),
                ExecutionTime = GetDouble(result, "execution_time"),
                Success = GetString(result, "status") == "completed"
            };
        }
        catch (TimeoutException ex) { _lastError = ex.Message; throw; }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    /// <summary>Get job status</summary>
    public static JobInfo GetJob(string jobId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/jobs/{Un.Seg(jobId)}", "GET", null, pk, sk);
            return new JobInfo
            {
                Id = GetString(result, "id"),
                Language = GetString(result, "language"),
                Status = GetString(result, "status")
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    /// <summary>Cancel a running job</summary>
    public static bool CancelJob(string jobId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        // DELETE /jobs/:id cancels (there is no POST /jobs/:id/cancel route)
        try { ApiCall($"/jobs/{Un.Seg(jobId)}", "DELETE", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    /// <summary>List all jobs</summary>
    public static List<JobInfo> ListJobs(string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall("/jobs", "GET", null, pk, sk);
            var jobs = new List<JobInfo>();
            object rawList = null;
            if (result.ContainsKey("jobs")) rawList = result["jobs"];
            else if (result.ContainsKey("items")) rawList = result["items"];
            if (rawList is List<object> jobList)
                foreach (Dictionary<string, object> j in jobList)
                    jobs.Add(new JobInfo { Id = j.ContainsKey("job_id") ? (string)j["job_id"] : (j.ContainsKey("id") ? (string)j["id"] : null), Status = j.ContainsKey("status") ? (string)j["status"] : null });
            return jobs;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<JobInfo>(); }
    }

    private const int LANGUAGES_CACHE_TTL = 3600; // 1 hour

    private static string GetLanguagesCachePath()
    {
        string home = Un.GetHomeDir();
        return home == null ? null : Path.Combine(home, ".unsandbox", "languages.json");
    }

    private static List<string> LoadLanguagesCache()
    {
        string cachePath = GetLanguagesCachePath();
        if (cachePath == null || !File.Exists(cachePath)) return null;

        try
        {
            string content = Un.ReadPrivateFile(cachePath);
            double mtime = new DateTimeOffset(File.GetLastWriteTimeUtc(cachePath)).ToUnixTimeSeconds();
            double now = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            if (now - mtime < LANGUAGES_CACHE_TTL)
            {
                var data = ParseJson(content);
                if (data.ContainsKey("languages") && data["languages"] is List<object> langs)
                    return langs.ConvertAll(x => x.ToString());
            }
        }
        catch { }
        return null;
    }

    private static void SaveLanguagesCache(List<string> languages)
    {
        try
        {
            string cachePath = GetLanguagesCachePath();
            if (cachePath == null) return;
            string cacheDir = Path.GetDirectoryName(cachePath);
            if (!Directory.Exists(cacheDir)) Directory.CreateDirectory(cacheDir);
            if (Un.IsSymlink(cachePath)) return;

            long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            var sb = new StringBuilder();
            sb.Append("{\"languages\":[");
            for (int i = 0; i < languages.Count; i++)
            {
                if (i > 0) sb.Append(",");
                sb.Append(Un.JsonEscape(languages[i]));
            }
            sb.Append("],\"timestamp\":").Append(timestamp).Append("}");
            Un.WritePrivateFile(cachePath, sb.ToString());
        }
        catch { }
    }

    /// <summary>Get available programming languages (cached for 1 hour)</summary>
    public static List<string> GetLanguages(string publicKey = null, string secretKey = null)
    {
        // Try cache first
        var cached = LoadLanguagesCache();
        if (cached != null) return cached;

        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall("/languages", "GET", null, pk, sk);
            if (result.ContainsKey("languages") && result["languages"] is List<object> langs)
            {
                var languages = langs.ConvertAll(x => x.ToString());
                SaveLanguagesCache(languages);
                return languages;
            }
            return new List<string>();
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<string>(); }
    }

    /// <summary>Detect language from filename extension</summary>
    public static string DetectLanguage(string filename)
    {
        string compound = Un.CompoundLanguage(filename);
        if (compound != null) return compound;
        int dotIndex = filename.LastIndexOf('.');
        if (dotIndex == -1) return null;
        string ext = filename.Substring(dotIndex);
        // A dot in a directory name ("pkg.d/run") is not an extension
        if (ext.Contains("/")) return null;
        return ExtMap.ContainsKey(ext) ? ExtMap[ext] : null;
    }

    // --- Session Functions (9) ---

    public static List<SessionInfo> SessionList(string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall("/sessions", "GET", null, pk, sk);
            var sessions = new List<SessionInfo>();
            if (result.ContainsKey("sessions") && result["sessions"] is List<object> sessionList)
                foreach (Dictionary<string, object> s in sessionList)
                    sessions.Add(new SessionInfo { Id = s.ContainsKey("id") ? (string)s["id"] : null, Status = s.ContainsKey("status") ? (string)s["status"] : null });
            return sessions;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<SessionInfo>(); }
    }

    public static SessionInfo SessionGet(string sessionId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/sessions/{Un.Seg(sessionId)}", "GET", null, pk, sk);
            return new SessionInfo { Id = GetString(result, "id"), Status = GetString(result, "status") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static SessionInfo SessionCreate(string networkMode = null, string shell = null, string publicKey = null, string secretKey = null, string os = null, string multiplexer = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["shell"] = shell ?? "bash" };
        if (networkMode != null) payload["network_mode"] = networkMode;
        if (!string.IsNullOrEmpty(multiplexer)) payload["multiplexer"] = multiplexer;
        try
        {
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = ApiCall("/sessions", "POST", payload, pk, sk);
            return new SessionInfo { Id = Un.FirstOf(result, "session_id", "id"), Status = "running" };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static bool SessionDestroy(string sessionId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallWithSudo($"/sessions/{Un.Seg(sessionId)}", "DELETE", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool SessionFreeze(string sessionId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/sessions/{Un.Seg(sessionId)}/freeze", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool SessionUnfreeze(string sessionId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/sessions/{Un.Seg(sessionId)}/unfreeze", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool SessionBoost(string sessionId, int vcpu = 2, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["vcpu"] = vcpu };
        try { ApiCall($"/sessions/{Un.Seg(sessionId)}/boost", "POST", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool SessionUnboost(string sessionId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/sessions/{Un.Seg(sessionId)}/unboost", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static ExecuteResult SessionExecute(string sessionId, string command, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["language"] = "bash", ["code"] = command };
        try
        {
            var result = ApiCall($"/sessions/{Un.Seg(sessionId)}/execute", "POST", payload, pk, sk);
            result = Un.AwaitServiceExecJob(result, p => ApiCall(p, "GET", null, pk, sk));
            string status = GetString(result, "status");
            bool failedStatus = status == "failed" || status == "timeout" || status == "cancelled";
            int exitCode = GetInt(result, "exit_code");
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

    public static List<ServiceInfo> ServiceList(string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall("/services", "GET", null, pk, sk);
            var services = new List<ServiceInfo>();
            if (result.ContainsKey("services") && result["services"] is List<object> serviceList)
                foreach (Dictionary<string, object> s in serviceList)
                    services.Add(new ServiceInfo { Id = s.ContainsKey("id") ? (string)s["id"] : null, Name = s.ContainsKey("name") ? (string)s["name"] : null, Status = s.ContainsKey("status") ? (string)s["status"] : null });
            return services;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<ServiceInfo>(); }
    }

    public static ServiceInfo ServiceGet(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/services/{Un.Seg(serviceId)}", "GET", null, pk, sk);
            return new ServiceInfo { Id = GetString(result, "id"), Name = GetString(result, "name"), Status = GetString(result, "status") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static string ServiceCreate(string name, string ports = null, string domains = null, string bootstrap = null, string networkMode = null, List<Dictionary<string, string>> inputFiles = null, string publicKey = null, string secretKey = null, string os = null, string bootstrapContent = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["name"] = name };
        if (domains != null)
        {
            var domainList = new List<string>();
            foreach (var d in domains.Split(','))
            {
                var t = d.Trim();
                if (t.Length > 0) domainList.Add(t);
            }
            if (domainList.Count > 0) payload["custom_domains"] = domainList;
        }
        if (bootstrap != null) payload["bootstrap"] = bootstrap;
        if (bootstrapContent != null) payload["bootstrap_content"] = bootstrapContent;
        if (networkMode != null) payload["network_mode"] = networkMode;
        if (inputFiles != null && inputFiles.Count > 0) payload["input_files"] = inputFiles;
        try
        {
            if (ports != null) payload["ports"] = ParsePorts(ports);
            if (os != null) payload["os"] = NormalizeOs(os);
            var result = ApiCall("/services", "POST", payload, pk, sk);
            return Un.FirstOf(result, "service_id", "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static bool ServiceDestroy(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallWithSudo($"/services/{Un.Seg(serviceId)}", "DELETE", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceFreeze(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/services/{Un.Seg(serviceId)}/freeze", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceUnfreeze(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/services/{Un.Seg(serviceId)}/unfreeze", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceLock(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/services/{Un.Seg(serviceId)}/lock", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceUnlock(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallWithSudo($"/services/{Un.Seg(serviceId)}/unlock", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceSetUnfreezeOnDemand(string serviceId, bool enabled, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["unfreeze_on_demand"] = enabled };
        try { ApiCall($"/services/{Un.Seg(serviceId)}", "PATCH", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceSetShowFreezePage(string serviceId, bool enabled, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["show_freeze_page"] = enabled };
        try { ApiCall($"/services/{Un.Seg(serviceId)}", "PATCH", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceRedeploy(string serviceId, string bootstrap = null, List<Dictionary<string, string>> inputFiles = null, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        Dictionary<string, object> payload = null;
        if (bootstrap != null || (inputFiles != null && inputFiles.Count > 0))
        {
            payload = new Dictionary<string, object>();
            if (bootstrap != null) payload["bootstrap"] = bootstrap;
            if (inputFiles != null && inputFiles.Count > 0) payload["input_files"] = inputFiles;
        }
        try { ApiCall($"/services/{Un.Seg(serviceId)}/redeploy", "POST", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static string ServiceLogs(string serviceId, bool allLogs = false, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var endpoint = allLogs ? $"/services/{Un.Seg(serviceId)}/logs?all=true" : $"/services/{Un.Seg(serviceId)}/logs";
            var result = ApiCall(endpoint, "GET", null, pk, sk);
            return GetString(result, "log") ?? GetString(result, "logs");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static ExecuteResult ServiceExecute(string serviceId, string command, int timeoutMs = 30000, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["command"] = command };
        try
        {
            var result = ApiCall($"/services/{Un.Seg(serviceId)}/execute", "POST", payload, pk, sk);
            result = Un.AwaitServiceExecJob(result, p => ApiCall(p, "GET", null, pk, sk));
            string status = GetString(result, "status");
            bool failedStatus = status == "failed" || status == "timeout" || status == "cancelled";
            int exitCode = GetInt(result, "exit_code");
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

    public static string ServiceEnvGet(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/services/{Un.Seg(serviceId)}/env", "GET", null, pk, sk);
            return GetString(result, "content");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static bool ServiceEnvSet(string serviceId, string envContent, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallText($"/services/{Un.Seg(serviceId)}/env", "PUT", envContent, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ServiceEnvDelete(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/services/{Un.Seg(serviceId)}/env", "DELETE", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static string ServiceEnvExport(string serviceId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/services/{Un.Seg(serviceId)}/env/export", "POST", null, pk, sk);
            return GetString(result, "env") ?? GetString(result, "content");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static bool ServiceResize(string serviceId, int vcpu, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["vcpu"] = vcpu };
        // PATCH /services/:id with {"vcpu": N} (there is no /resize route)
        try { ApiCall($"/services/{Un.Seg(serviceId)}", "PATCH", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static Dictionary<string, object> ServiceFork(
        string serviceId,
        string name = null,
        string ports = null,
        int? vcpu = null,
        string networkMode = null,
        bool? start = null,
        string publicKey = null,
        string secretKey = null)
    {
        string sid = Un.Seg(serviceId);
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
        return ApiCall($"/services/{sid}/fork", "POST", payload, pk, sk);
    }

    private static int? ValidateMaxUnattended(int? maxUnattended)
    {
        if (!maxUnattended.HasValue) return null;
        if (maxUnattended.Value < 1 || maxUnattended.Value > 100)
            throw new ArgumentException("max_unattended must be an integer between 1 and 100", nameof(maxUnattended));
        return maxUnattended.Value;
    }

    public static Dictionary<string, object> ServiceCronGet(string serviceId, string publicKey = null, string secretKey = null)
    {
        string sid = Un.Seg(serviceId);
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return ApiCall($"/services/{sid}/cron", "GET", null, pk, sk);
    }

    public static Dictionary<string, object> ServiceCronSet(
        string serviceId,
        string schedule,
        string command,
        int? maxUnattended = null,
        string publicKey = null,
        string secretKey = null)
    {
        string sid = Un.Seg(serviceId);
        if (string.IsNullOrWhiteSpace(schedule) || string.IsNullOrWhiteSpace(command))
            throw new ArgumentException("Schedule and command are required");
        int? validatedMax = ValidateMaxUnattended(maxUnattended);
        var payload = new Dictionary<string, object>
        {
            ["entries"] = new List<Dictionary<string, object>>
            {
                new Dictionary<string, object> { ["schedule"] = schedule, ["command"] = command }
            }
        };
        if (validatedMax.HasValue) payload["max_unattended"] = validatedMax.Value;
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return ApiCall($"/services/{sid}/cron", "PUT", payload, pk, sk);
    }

    public static Dictionary<string, object> ServiceCronSync(
        string serviceId,
        int? maxUnattended = null,
        string publicKey = null,
        string secretKey = null)
    {
        string sid = Un.Seg(serviceId);
        int? validatedMax = ValidateMaxUnattended(maxUnattended);
        var payload = new Dictionary<string, object> { ["sync_crontab"] = true };
        if (validatedMax.HasValue) payload["max_unattended"] = validatedMax.Value;
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return ApiCall($"/services/{sid}/cron", "PUT", payload, pk, sk);
    }

    public static Dictionary<string, object> ServiceCronClear(string serviceId, string publicKey = null, string secretKey = null)
    {
        string sid = Un.Seg(serviceId);
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        return ApiCall($"/services/{sid}/cron", "DELETE", null, pk, sk);
    }

    public static Dictionary<string, object> ServiceFork(
        string serviceId,
        string name,
        IEnumerable<int> ports,
        int? vcpu = null,
        string networkMode = null,
        bool? start = null,
        string publicKey = null,
        string secretKey = null)
    {
        string sid = Un.Seg(serviceId);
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
        return ApiCall($"/services/{sid}/fork", "POST", payload, pk, sk);
    }

    public static Dictionary<string, object> UpdateServiceDomains(string serviceId, List<string> domains, string action = "custom_domains", string publicKey = null, string secretKey = null)
    {
        string key = string.IsNullOrEmpty(action) ? "custom_domains" : action;
        if (key != "custom_domains" && key != "add" && key != "remove")
            throw new ArgumentException("action must be custom_domains, add, or remove", nameof(action));
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { [key] = domains ?? new List<string>() };
        return ApiCall($"/services/{Un.Seg(serviceId)}/domains", "PUT", payload, pk, sk);
    }

    // --- Snapshot Functions (9) ---

    public static List<SnapshotInfo> SnapshotList(string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall("/snapshots", "GET", null, pk, sk);
            var snapshots = new List<SnapshotInfo>();
            if (result.ContainsKey("snapshots") && result["snapshots"] is List<object> snapshotList)
                foreach (Dictionary<string, object> s in snapshotList)
                    snapshots.Add(new SnapshotInfo { Id = s.ContainsKey("id") ? (string)s["id"] : null, Name = s.ContainsKey("name") ? (string)s["name"] : null });
            return snapshots;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<SnapshotInfo>(); }
    }

    public static SnapshotInfo SnapshotGet(string snapshotId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/snapshots/{Un.Seg(snapshotId)}", "GET", null, pk, sk);
            return new SnapshotInfo { Id = GetString(result, "id"), Name = GetString(result, "name"), Type = GetString(result, "source_type") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static string SnapshotSession(string sessionId, string name = null, bool hot = false, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (hot) payload["hot"] = true;
        try
        {
            var result = ApiCall($"/sessions/{Un.Seg(sessionId)}/snapshot", "POST", payload, pk, sk);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static string SnapshotService(string serviceId, string name = null, bool hot = false, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (hot) payload["hot"] = true;
        try
        {
            var result = ApiCall($"/services/{Un.Seg(serviceId)}/snapshot", "POST", payload, pk, sk);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static string SnapshotRestore(string snapshotId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/snapshots/{Un.Seg(snapshotId)}/restore", "POST", null, pk, sk);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static bool SnapshotDelete(string snapshotId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallWithSudo($"/snapshots/{Un.Seg(snapshotId)}", "DELETE", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool SnapshotLock(string snapshotId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/snapshots/{Un.Seg(snapshotId)}/lock", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool SnapshotUnlock(string snapshotId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallWithSudo($"/snapshots/{Un.Seg(snapshotId)}/unlock", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static string SnapshotClone(string snapshotId, string cloneType, string name = null, string ports = null, string shell = null, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["type"] = cloneType };
        if (name != null) payload["name"] = name;
        if (shell != null) payload["shell"] = shell;
        try
        {
            if (ports != null) payload["ports"] = ParsePorts(ports);
            var result = ApiCall($"/snapshots/{Un.Seg(snapshotId)}/clone", "POST", payload, pk, sk);
            return GetString(result, "service_id") ?? GetString(result, "session_id") ?? GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    // --- Image Functions (13) ---

    public static List<ImageInfo> ImageList(string filter = null, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        if (!string.IsNullOrEmpty(filter) && filter != "owned" && filter != "shared" && filter != "public")
        {
            _lastError = $"Invalid image filter: '{filter}' (must be owned, shared, or public)";
            return new List<ImageInfo>();
        }
        var endpoint = !string.IsNullOrEmpty(filter) ? "/images/" + filter : "/images";
        try
        {
            var result = ApiCall(endpoint, "GET", null, pk, sk);
            var images = new List<ImageInfo>();
            if (result.ContainsKey("images") && result["images"] is List<object> imageList)
                foreach (Dictionary<string, object> img in imageList)
                    images.Add(new ImageInfo { Id = img.ContainsKey("id") ? (string)img["id"] : null, Name = img.ContainsKey("name") ? (string)img["name"] : null });
            return images;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<ImageInfo>(); }
    }

    public static ImageInfo ImageGet(string imageId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/images/{Un.Seg(imageId)}", "GET", null, pk, sk);
            return new ImageInfo { Id = GetString(result, "id"), Name = GetString(result, "name"), Visibility = GetString(result, "visibility") };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static string ImagePublish(string sourceType, string sourceId, string name = null, string description = null, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["source_type"] = sourceType, ["source_id"] = sourceId };
        if (name != null) payload["name"] = name;
        if (description != null) payload["description"] = description;
        try
        {
            var result = ApiCall("/images", "POST", payload, pk, sk);
            return Un.FirstOf(result, "job_id", "id", "image_id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static bool ImageDelete(string imageId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallWithSudo($"/images/{Un.Seg(imageId)}", "DELETE", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ImageLock(string imageId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCall($"/images/{Un.Seg(imageId)}/lock", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ImageUnlock(string imageId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try { ApiCallWithSudo($"/images/{Un.Seg(imageId)}/unlock", "POST", null, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ImageSetVisibility(string imageId, string visibility, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["visibility"] = visibility };
        try { ApiCall($"/images/{Un.Seg(imageId)}/visibility", "POST", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ImageGrantAccess(string imageId, string trustedApiKey, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["api_key"] = trustedApiKey };
        try { ApiCall($"/images/{Un.Seg(imageId)}/grant", "POST", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static bool ImageRevokeAccess(string imageId, string trustedApiKey, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["api_key"] = trustedApiKey };
        try { ApiCall($"/images/{Un.Seg(imageId)}/revoke", "POST", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static List<string> ImageListTrusted(string imageId, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall($"/images/{Un.Seg(imageId)}/trusted", "GET", null, pk, sk);
            List<object> keys = null;
            if (result.ContainsKey("trusted_keys")) keys = result["trusted_keys"] as List<object>;
            if (keys == null && result.ContainsKey("trusted")) keys = result["trusted"] as List<object>;
            var trusted = new List<string>();
            if (keys == null) return trusted;
            foreach (var k in keys)
            {
                if (k is Dictionary<string, object> kd)
                {
                    var key = GetString(kd, "api_key") ?? GetString(kd, "trusted_api_key");
                    if (key != null) trusted.Add(key);
                }
                else if (k != null) trusted.Add(k.ToString());
            }
            return trusted;
        }
        catch (Exception ex) { _lastError = ex.Message; return new List<string>(); }
    }

    public static bool ImageTransfer(string imageId, string toApiKey, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object> { ["to_api_key"] = toApiKey };
        try { ApiCallWithSudo($"/images/{Un.Seg(imageId)}/transfer", "POST", payload, pk, sk); return true; }
        catch (Exception ex) { _lastError = ex.Message; return false; }
    }

    public static string ImageSpawn(string imageId, string name = null, string ports = null, string bootstrap = null, string networkMode = null, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (bootstrap != null) payload["bootstrap"] = bootstrap;
        if (networkMode != null) payload["network_mode"] = networkMode;
        try
        {
            if (ports != null) payload["ports"] = ParsePorts(ports);
            var result = ApiCall($"/images/{Un.Seg(imageId)}/spawn", "POST", payload, pk, sk);
            return Un.FirstOf(result, "service_id", "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static string ImageClone(string imageId, string name = null, string description = null, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        var payload = new Dictionary<string, object>();
        if (name != null) payload["name"] = name;
        if (description != null) payload["description"] = description;
        try
        {
            var result = ApiCall($"/images/{Un.Seg(imageId)}/clone", "POST", payload, pk, sk);
            return GetString(result, "id");
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    // --- PaaS Logs ---

    /// <summary>Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash)</summary>
    public static readonly string PortalBase = ResolvePortalBase();

    private static string ResolvePortalBase()
    {
        string url = Environment.GetEnvironmentVariable("UNSANDBOX_PORTAL_URL");
        if (string.IsNullOrEmpty(url)) url = "https://unsandbox.com";
        return url.TrimEnd('/');
    }

    /// <summary>
    /// "/logs/{source}" (or ".../stream") for all, api, portal or pool/NODE, where
    /// NODE is [A-Za-z0-9._-]+ and not "." / "..". Throws ArgumentException otherwise.
    /// </summary>
    public static string LogsPath(string source, bool stream = false)
    {
        string raw = string.IsNullOrEmpty(source) ? "all" : source;
        bool ok = raw == "all" || raw == "api" || raw == "portal";
        if (!ok && raw.StartsWith("pool/"))
        {
            string node = raw.Substring(5);
            ok = node.Length > 0 && node != "." && node != "..";
            foreach (char c in node)
            {
                if (!((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '.' || c == '_' || c == '-'))
                {
                    ok = false;
                    break;
                }
            }
        }
        if (!ok) throw new ArgumentException($"Invalid log source: {source}");
        return "/logs/" + raw + (stream ? "/stream" : "");
    }

    /// <summary>"?lines=..&amp;since=..&amp;grep=..&amp;level=..&amp;since_id=.." percent-encoded, empty values omitted</summary>
    public static string PaasLogsQuery(int? lines, string since, string grep, string level, string sinceId = null)
    {
        var parts = new List<string>();
        if (lines.HasValue) parts.Add($"lines={lines.Value}");
        var pairs = new[] { new[] { "since", since }, new[] { "grep", grep }, new[] { "level", level }, new[] { "since_id", sinceId } };
        foreach (var kv in pairs)
            if (!string.IsNullOrEmpty(kv[1])) parts.Add($"{kv[0]}={Uri.EscapeDataString(kv[1])}");
        return parts.Count > 0 ? "?" + string.Join("&", parts) : "";
    }

    /// <summary>
    /// Signed GET on our portal; HMAC covers "{ts}:GET:{path}:" (path only, no query).
    /// Redirects are never followed. Batch: 120s timeout. Stream (SSE): 30s to
    /// response headers, then a 120s idle read guard and no overall limit.
    /// </summary>
    public static HttpWebRequest PortalRequest(string path, string query, string publicKey, string secretKey, bool stream = false)
    {
        ServicePointManager.SecurityProtocol = SecurityProtocolType.Tls12 | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls;
        var request = (HttpWebRequest)WebRequest.Create(PortalBase + path + query);
        request.AllowAutoRedirect = false; // never forward HMAC headers to a redirect target
        request.Method = "GET";
        request.Timeout = stream ? 30000 : 120000;
        request.ReadWriteTimeout = 120000;
        long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        request.Headers.Add("Authorization", $"Bearer {publicKey}");
        request.Headers.Add("X-Timestamp", timestamp.ToString());
        request.Headers.Add("X-Signature", HmacSign(secretKey, $"{timestamp}:GET:{path}:"));
        if (stream) request.Accept = "text/event-stream";
        return request;
    }

    /// <summary>Signed batch GET; returns (status, body, Retry-After header) for any status.</summary>
    public static (int, string, string) PortalGet(string path, string query, string publicKey, string secretKey)
    {
        var request = PortalRequest(path, query, publicKey, secretKey, false);
        try
        {
            using (var response = (HttpWebResponse)request.GetResponse())
            using (var reader = new StreamReader(response.GetResponseStream()))
                return ((int)response.StatusCode, reader.ReadToEnd(), response.Headers["Retry-After"]);
        }
        catch (WebException ex) when (ex.Response is HttpWebResponse errResponse)
        {
            string body = "";
            try
            {
                using (var reader = new StreamReader(errResponse.GetResponseStream()))
                    body = reader.ReadToEnd();
            }
            catch (Exception) { }
            return ((int)errResponse.StatusCode, body, errResponse.Headers["Retry-After"]);
        }
    }

    /// <summary>
    /// Fetch platform logs (partner keys with log access): GET {portal}/logs/{source}
    /// with source all, api, portal or pool/NODE. Returns our raw JSON body
    /// ({"lines":[...]}), or null with LastError() set (402 / credit-403 / 429
    /// carry our API message and top-up hint).
    /// </summary>
    public static string LogsFetch(string source = "all", int lines = 100, string since = "5m", string grep = null, string level = null, string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            string path = LogsPath(source, false);
            int clamped = Math.Max(1, Math.Min(10000, lines));
            var (status, body, retryAfter) = PortalGet(path, PaasLogsQuery(clamped, string.IsNullOrEmpty(since) ? "5m" : since, grep, level), pk, sk);
            if (status != 200)
            {
                _lastError = new UnsandboxApiException(status, body, retryAfter).Message;
                return null;
            }
            return body;
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    // --- Utilities ---

    /// <summary>
    /// Billing from a /keys/validate payload: "billing" when set, else derived from
    /// the deprecated "tier" (-1 free, 0 demo, other credit), else "N/A".
    /// </summary>
    public static string BillingOf(Dictionary<string, object> data)
    {
        if (data.ContainsKey("billing") && data["billing"] is string b && b.Length > 0) return b;
        if (data.ContainsKey("tier") && data["tier"] != null &&
            double.TryParse(Convert.ToString(data["tier"], System.Globalization.CultureInfo.InvariantCulture),
                System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture, out double t))
        {
            return t == -1 ? "free" : t == 0 ? "demo" : "credit";
        }
        return "N/A";
    }

    public static KeyInfo ValidateKeys(string publicKey = null, string secretKey = null)
    {
        var (pk, sk) = ResolveKeys(publicKey, secretKey);
        try
        {
            var result = ApiCall("/keys/validate", "POST", null, pk, sk);
            return new KeyInfo
            {
                Valid = result.ContainsKey("valid") && result["valid"] is bool v && v,
                Tier = GetString(result, "tier"),
                Billing = BillingOf(result),
                RateLimitPerMinute = GetInt(result, "rate_limit"),
                ConcurrencyLimit = GetInt(result, "concurrency")
            };
        }
        catch (Exception ex) { _lastError = ex.Message; return null; }
    }

    public static string HmacSign(string secretKey, string message)
    {
        using (var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey)))
        {
            var hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message));
            return BitConverter.ToString(hash).Replace("-", "").ToLower();
        }
    }

    public static bool HealthCheck()
    {
        try
        {
            ServicePointManager.SecurityProtocol = SecurityProtocolType.Tls12 | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls;
            var request = (HttpWebRequest)WebRequest.Create(API_BASE + "/health");
            request.AllowAutoRedirect = false; // never forward HMAC headers to a redirect target
            request.Method = "GET";
            request.Timeout = 10000;
            using (var response = (HttpWebResponse)request.GetResponse())
                return response.StatusCode == HttpStatusCode.OK;
        }
        catch { return false; }
    }

    public static string Version() => VERSION;

    public static string LastError() => _lastError;

    /// <summary>Build environment content from list of env vars and optional env file</summary>
    public static string BuildEnvContent(List<string> envs, string envFile)
    {
        var lines = new List<string>(envs);
        if (!string.IsNullOrEmpty(envFile) && File.Exists(envFile))
        {
            var content = File.ReadAllText(envFile);
            foreach (var line in content.Split('\n'))
            {
                var trimmed = line.Trim();
                if (!string.IsNullOrEmpty(trimmed) && !trimmed.StartsWith("#"))
                    lines.Add(trimmed);
            }
        }
        return string.Join("\n", lines);
    }

    // --- Internal Helpers ---

    private static (string, string) ResolveKeys(string publicKey, string secretKey)
    {
        var pk = publicKey ?? Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY") ?? "";
        var sk = secretKey ?? Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY") ?? "";
        return (pk, sk);
    }

    // Destructive/unlock operations may answer HTTP 428 with a sudo OTP
    // challenge. Interactive callers are prompted for our emailed one-time
    // code and our request is retried with X-Sudo-OTP / X-Sudo-Challenge;
    // non-interactive callers get a clear error instead of a hang.
    private static Dictionary<string, object> ApiCallWithSudo(string endpoint, string method, Dictionary<string, object> data, string publicKey, string secretKey)
    {
        try
        {
            return ApiCall(endpoint, method, data, publicKey, secretKey);
        }
        catch (UnsandboxApiException ex) when (ex.StatusCode == 428)
        {
            var challenge = ParseErrorBody(ex.ResponseBody);
            string challengeId = challenge != null && challenge.ContainsKey("challenge_id") ? challenge["challenge_id"] as string : null;

            if (Console.IsInputRedirected)
                throw new Exception("Sudo confirmation required (HTTP 428) but no interactive terminal is available to enter our one-time code");

            Console.Error.WriteLine("Confirmation required. Check your email for a one-time code.");
            Console.Error.Write("Enter OTP: ");
            string otp = Console.ReadLine();
            if (string.IsNullOrWhiteSpace(otp))
                throw new Exception("Sudo confirmation cancelled (no OTP entered)");

            return ApiCall(endpoint, method, data, publicKey, secretKey, otp.Trim(), challengeId);
        }
    }

    private static Dictionary<string, object> ApiCall(string endpoint, string method, Dictionary<string, object> data, string publicKey, string secretKey, string sudoOtp = null, string sudoChallengeId = null)
    {
        ServicePointManager.SecurityProtocol = SecurityProtocolType.Tls12 | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls;

        var request = (HttpWebRequest)WebRequest.Create(API_BASE + endpoint);
        request.AllowAutoRedirect = false; // never forward HMAC headers to a redirect target
        request.Method = method;
        request.ContentType = "application/json";
        request.Timeout = 300000;

        string body = data != null ? ToJson(data) : "";

        if (!string.IsNullOrEmpty(secretKey))
        {
            long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            // Server verifies HMAC against our path without its query string
            string message = $"{timestamp}:{method}:{endpoint.Split('?')[0]}:{body}";
            using (var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey)))
            {
                byte[] hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message));
                string signature = BitConverter.ToString(hash).Replace("-", "").ToLower();
                request.Headers.Add("Authorization", $"Bearer {publicKey}");
                request.Headers.Add("X-Timestamp", timestamp.ToString());
                request.Headers.Add("X-Signature", signature);
            }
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

        if (data != null)
        {
            byte[] bytes = Encoding.UTF8.GetBytes(body);
            request.ContentLength = bytes.Length;
            using (Stream stream = request.GetRequestStream())
                stream.Write(bytes, 0, bytes.Length);
        }

        try
        {
            using (var response = (HttpWebResponse)request.GetResponse())
            using (var reader = new StreamReader(response.GetResponseStream()))
            {
                var responseText = reader.ReadToEnd();
                return ParseJson(responseText);
            }
        }
        catch (WebException ex) when (ex.Response is HttpWebResponse errResponse)
        {
            throw UnsandboxApiException.FromResponse(errResponse);
        }
    }

    private static void ApiCallText(string endpoint, string method, string body, string publicKey, string secretKey)
    {
        ServicePointManager.SecurityProtocol = SecurityProtocolType.Tls12 | SecurityProtocolType.Tls11 | SecurityProtocolType.Tls;

        var request = (HttpWebRequest)WebRequest.Create(API_BASE + endpoint);
        request.AllowAutoRedirect = false; // never forward HMAC headers to a redirect target
        request.Method = method;
        request.ContentType = "text/plain";
        request.Timeout = 300000;

        if (!string.IsNullOrEmpty(secretKey))
        {
            long timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
            // Server verifies HMAC against our path without its query string
            string message = $"{timestamp}:{method}:{endpoint.Split('?')[0]}:{body}";
            using (var hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey)))
            {
                byte[] hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message));
                string signature = BitConverter.ToString(hash).Replace("-", "").ToLower();
                request.Headers.Add("Authorization", $"Bearer {publicKey}");
                request.Headers.Add("X-Timestamp", timestamp.ToString());
                request.Headers.Add("X-Signature", signature);
            }
        }
        else
        {
            request.Headers.Add("Authorization", $"Bearer {publicKey}");
        }

        byte[] bytes = Encoding.UTF8.GetBytes(body);
        request.ContentLength = bytes.Length;
        using (Stream stream = request.GetRequestStream())
            stream.Write(bytes, 0, bytes.Length);

        try
        {
            using (var response = (HttpWebResponse)request.GetResponse()) { }
        }
        catch (WebException ex) when (ex.Response is HttpWebResponse errResponse)
        {
            throw UnsandboxApiException.FromResponse(errResponse);
        }
    }

    private static string ToJson(Dictionary<string, object> dict)
    {
        var sb = new StringBuilder("{");
        bool first = true;
        foreach (var kv in dict)
        {
            if (!first) sb.Append(",");
            first = false;
            sb.Append(Un.JsonEscape(kv.Key)).Append(":");
            sb.Append(ValueToJson(kv.Value));
        }
        sb.Append("}");
        return sb.ToString();
    }

    private static string ValueToJson(object val)
    {
        if (val == null) return "null";
        if (val is string s) return Un.JsonEscape(s);
        if (val is bool b) return b.ToString().ToLower();
        if (val is int || val is long || val is double || val is float) return val.ToString();
        if (val is List<int> intList)
        {
            var sb = new StringBuilder("[");
            for (int i = 0; i < intList.Count; i++)
            {
                if (i > 0) sb.Append(",");
                sb.Append(intList[i]);
            }
            sb.Append("]");
            return sb.ToString();
        }
        if (val is Dictionary<string, object> dict) return ToJson(dict);
        // Any other map (Dictionary<string, string>, ...): keys escaped
        if (val is System.Collections.IDictionary anyDict)
        {
            var sb = new StringBuilder("{");
            bool first = true;
            foreach (System.Collections.DictionaryEntry de in anyDict)
            {
                if (!first) sb.Append(",");
                first = false;
                sb.Append(Un.JsonEscape(Convert.ToString(de.Key))).Append(":").Append(ValueToJson(de.Value));
            }
            sb.Append("}");
            return sb.ToString();
        }
        // Any other list/array (List<string>, List<object>,
        // List<Dictionary<string, string>>, ...) -> JSON array
        if (val is System.Collections.IEnumerable seq)
        {
            var sb = new StringBuilder("[");
            bool first = true;
            foreach (object item in seq)
            {
                if (!first) sb.Append(",");
                first = false;
                sb.Append(ValueToJson(item));
            }
            sb.Append("]");
            return sb.ToString();
        }
        return Un.JsonEscape(val.ToString());
    }

    /// <summary>Parse an error body as a JSON object; empty on anything else.</summary>
    internal static Dictionary<string, object> ParseErrorBody(string body)
    {
        if (string.IsNullOrWhiteSpace(body)) return new Dictionary<string, object>();
        try { return ParseJson(body) ?? new Dictionary<string, object>(); }
        catch { return new Dictionary<string, object>(); }
    }

    private static Dictionary<string, object> ParseJson(string json)
    {
        json = json.Trim();
        // Bare JSON arrays (e.g. GET /jobs) are wrapped as {"items": [...]}
        if (json.StartsWith("["))
        {
            var arr = ParseJsonValue(json, 0).Item1;
            return new Dictionary<string, object> { ["items"] = arr };
        }
        if (!json.StartsWith("{")) return new Dictionary<string, object>();

        var result = new Dictionary<string, object>();
        int i = 1;

        while (i < json.Length)
        {
            while (i < json.Length && char.IsWhiteSpace(json[i])) i++;
            if (json[i] == '}') break;

            if (json[i] == '"')
            {
                int keyStart = ++i;
                while (i < json.Length && json[i] != '"')
                {
                    if (json[i] == '\\') i++;
                    i++;
                }
                string key = json.Substring(keyStart, i - keyStart).Replace("\\\"", "\"").Replace("\\\\", "\\");
                i++;

                while (i < json.Length && (char.IsWhiteSpace(json[i]) || json[i] == ':')) i++;

                var valuePair = ParseJsonValue(json, i);
                result[key] = valuePair.Item1;
                i = valuePair.Item2;

                while (i < json.Length && (char.IsWhiteSpace(json[i]) || json[i] == ',')) i++;
            }
            else
            {
                i++;
            }
        }
        return result;
    }

    private static Tuple<object, int> ParseJsonValue(string json, int start)
    {
        int i = start;
        while (i < json.Length && char.IsWhiteSpace(json[i])) i++;

        if (json[i] == '"')
        {
            i++;
            var sb = new StringBuilder();
            bool escaped = false;
            while (i < json.Length)
            {
                char c = json[i];
                if (escaped)
                {
                    switch (c)
                    {
                        case 'n': sb.Append('\n'); break;
                        case 'r': sb.Append('\r'); break;
                        case 't': sb.Append('\t'); break;
                        case '"': sb.Append('"'); break;
                        case '\\': sb.Append('\\'); break;
                        default: sb.Append(c); break;
                    }
                    escaped = false;
                }
                else if (c == '\\') escaped = true;
                else if (c == '"') return Tuple.Create((object)sb.ToString(), i + 1);
                else sb.Append(c);
                i++;
            }
        }
        else if (json[i] == '{')
        {
            int depth = 1;
            int objStart = i++;
            while (i < json.Length && depth > 0)
            {
                if (json[i] == '{') depth++;
                else if (json[i] == '}') depth--;
                i++;
            }
            return Tuple.Create((object)ParseJson(json.Substring(objStart, i - objStart)), i);
        }
        else if (json[i] == '[')
        {
            var list = new List<object>();
            i++;
            while (i < json.Length)
            {
                while (i < json.Length && char.IsWhiteSpace(json[i])) i++;
                if (json[i] == ']') { i++; break; }
                var item = ParseJsonValue(json, i);
                list.Add(item.Item1);
                i = item.Item2;
                while (i < json.Length && (char.IsWhiteSpace(json[i]) || json[i] == ',')) i++;
            }
            return Tuple.Create((object)list, i);
        }
        else if (char.IsDigit(json[i]) || json[i] == '-')
        {
            int numStart = i;
            while (i < json.Length && (char.IsDigit(json[i]) || json[i] == '.' || json[i] == '-')) i++;
            string num = json.Substring(numStart, i - numStart);
            return Tuple.Create((object)(num.Contains(".") ? (object)double.Parse(num, System.Globalization.CultureInfo.InvariantCulture) : (int.TryParse(num, out int iv) ? (object)iv : (object)long.Parse(num))), i);
        }
        else if (json.Substring(i).StartsWith("true")) return Tuple.Create((object)true, i + 4);
        else if (json.Substring(i).StartsWith("false")) return Tuple.Create((object)false, i + 5);
        else if (json.Substring(i).StartsWith("null")) return Tuple.Create((object)null, i + 4);

        return Tuple.Create((object)null, i);
    }

    private static string GetString(Dictionary<string, object> result, string key)
        => result.ContainsKey(key) ? result[key]?.ToString() : null;

    private static int GetInt(Dictionary<string, object> result, string key)
        => result.ContainsKey(key) && result[key] is int i ? i : 0;

    private static double GetDouble(Dictionary<string, object> result, string key)
        => result.ContainsKey(key) && result[key] is double d ? d : 0;
}

// --- API Errors ---

/// <summary>
/// Thrown when our API answers with a non-2xx status. Carries our API's own
/// message, a top-up URL on 402 / credit-required 403 (buy_credit_url,
/// fund.card_url, or topup_url), and a retry hint on 429 (Retry-After header
/// or body retry_after_s / retry_after).
/// </summary>
public class UnsandboxApiException : Exception
{
    public int StatusCode { get; }
    public string ResponseBody { get; }
    /// <summary>Body "message", else "error", or null.</summary>
    public string ApiMessage { get; }
    /// <summary>buy_credit_url, else fund.card_url, else topup_url, or null.</summary>
    public string UpgradeUrl { get; }
    /// <summary>Retry hint in seconds, or -1 when unknown.</summary>
    public int RetryAfterSeconds { get; }
    /// <summary>True for 402, and for 403 responses that ask for credit/payment.</summary>
    public bool CreditRequired { get; }
    /// <summary>True for HTTP 429 (rate limited / concurrency limit).</summary>
    public bool IsRateLimited => StatusCode == 429;

    public UnsandboxApiException(int statusCode, string responseBody, string retryAfterHeader = null)
        : this(statusCode, responseBody, Unsandbox.ParseErrorBody(responseBody), retryAfterHeader)
    {
    }

    private UnsandboxApiException(int statusCode, string responseBody, Dictionary<string, object> json, string retryAfterHeader)
        : base(Describe(statusCode, responseBody, json, retryAfterHeader))
    {
        StatusCode = statusCode;
        ResponseBody = responseBody ?? "";
        ApiMessage = ExtractMessage(json);
        UpgradeUrl = ExtractUpgradeUrl(json);
        RetryAfterSeconds = ExtractRetryAfter(retryAfterHeader, json);
        CreditRequired = IsCreditRequired(statusCode, json);
    }

    /// <summary>Build from an error HttpWebResponse (reads body and Retry-After).</summary>
    public static UnsandboxApiException FromResponse(HttpWebResponse response)
    {
        string body = "";
        try
        {
            using (var reader = new StreamReader(response.GetResponseStream()))
                body = reader.ReadToEnd();
        }
        catch (Exception) { }
        return new UnsandboxApiException((int)response.StatusCode, body, response.Headers["Retry-After"]);
    }

    private static string NonEmpty(object v) => v is string s && s.Length > 0 ? s : null;

    private static string ExtractMessage(Dictionary<string, object> json)
    {
        json.TryGetValue("message", out var m);
        json.TryGetValue("error", out var e);
        return NonEmpty(m) ?? NonEmpty(e);
    }

    private static string ExtractUpgradeUrl(Dictionary<string, object> json)
    {
        json.TryGetValue("buy_credit_url", out var b);
        string url = NonEmpty(b);
        if (url == null && json.TryGetValue("fund", out var f) && f is Dictionary<string, object> fund)
        {
            fund.TryGetValue("card_url", out var c);
            url = NonEmpty(c);
        }
        if (url == null)
        {
            json.TryGetValue("topup_url", out var t);
            url = NonEmpty(t);
        }
        return url;
    }

    private static int ExtractRetryAfter(string header, Dictionary<string, object> json)
    {
        if (!string.IsNullOrEmpty(header) && int.TryParse(header.Trim(), out int h) && h >= 0) return h;
        foreach (var key in new[] { "retry_after_s", "retry_after" })
        {
            if (!json.TryGetValue(key, out var v) || v == null) continue;
            if (double.TryParse(Convert.ToString(v, System.Globalization.CultureInfo.InvariantCulture),
                    System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture, out double d))
                return Math.Max(0, (int)Math.Ceiling(d));
        }
        return -1;
    }

    private static bool IsCreditRequired(int status, Dictionary<string, object> json)
    {
        if (status == 402) return true;
        if (status != 403) return false;
        if (ExtractUpgradeUrl(json) != null) return true;
        foreach (var key in new[] { "error", "code" })
        {
            if (!json.TryGetValue(key, out var v) || v == null) continue;
            string s = v.ToString().ToLowerInvariant();
            if (s.Contains("credit") || s.Contains("payment") || s.Contains("insufficient")) return true;
        }
        return false;
    }

    private static string Describe(int status, string body, Dictionary<string, object> json, string retryAfterHeader)
    {
        string msg = ExtractMessage(json);
        if (msg == null && !string.IsNullOrWhiteSpace(body) && !body.TrimStart().StartsWith("{")) msg = body.Trim();
        var sb = new StringBuilder();
        if (status == 402) sb.Append("Payment required (HTTP 402)");
        else if (status == 429) sb.Append("Rate limit exceeded (HTTP 429)");
        else sb.Append($"HTTP {status}");
        if (msg != null) sb.Append(": ").Append(msg);
        if (status == 402 || status == 403 || status == 429)
        {
            string url = ExtractUpgradeUrl(json);
            if (url != null) sb.Append("\nTop up credit: ").Append(url).Append(" (or: un key --buy-credit)");
        }
        if (status == 429)
        {
            int retry = ExtractRetryAfter(retryAfterHeader, json);
            if (retry >= 0) sb.Append($"\nRetry after {retry}s");
        }
        return sb.ToString();
    }
}

// --- Data Types ---

public class ExecuteResult
{
    public string Stdout { get; set; }
    public string Stderr { get; set; }
    public int ExitCode { get; set; }
    public string Language { get; set; }
    public double ExecutionTime { get; set; }
    public bool Success { get; set; }
    public string ErrorMessage { get; set; }
}

public class JobInfo
{
    public string Id { get; set; }
    public string Language { get; set; }
    public string Status { get; set; }
    public long CreatedAt { get; set; }
    public long CompletedAt { get; set; }
    public string ErrorMessage { get; set; }
}

public class SessionInfo
{
    public string Id { get; set; }
    public string ContainerName { get; set; }
    public string Status { get; set; }
    public string NetworkMode { get; set; }
    public int Vcpu { get; set; }
    public long CreatedAt { get; set; }
    public long LastActivity { get; set; }
}

public class ServiceInfo
{
    public string Id { get; set; }
    public string Name { get; set; }
    public string Status { get; set; }
    public string ContainerName { get; set; }
    public string NetworkMode { get; set; }
    public string Ports { get; set; }
    public string Domains { get; set; }
    public int Vcpu { get; set; }
    public bool Locked { get; set; }
    public bool UnfreezeOnDemand { get; set; }
    public long CreatedAt { get; set; }
    public long LastActivity { get; set; }
}

public class SnapshotInfo
{
    public string Id { get; set; }
    public string Name { get; set; }
    public string Type { get; set; }
    public string SourceId { get; set; }
    public bool Hot { get; set; }
    public bool Locked { get; set; }
    public long CreatedAt { get; set; }
    public long SizeBytes { get; set; }
}

public class ImageInfo
{
    public string Id { get; set; }
    public string Name { get; set; }
    public string Description { get; set; }
    public string Visibility { get; set; }
    public string SourceType { get; set; }
    public string SourceId { get; set; }
    public string OwnerApiKey { get; set; }
    public bool Locked { get; set; }
    public long CreatedAt { get; set; }
    public long SizeBytes { get; set; }
}

public class KeyInfo
{
    public bool Valid { get; set; }
    /// <summary>Deprecated (tiers retired, ticket #155): read Billing.</summary>
    public string Tier { get; set; }
    /// <summary>"free", "credit" (prepaid credit) or "demo".</summary>
    public string Billing { get; set; }
    public int RateLimitPerMinute { get; set; }
    public int RateLimitBurst { get; set; }
    public int ConcurrencyLimit { get; set; }
    public string ErrorMessage { get; set; }
}
