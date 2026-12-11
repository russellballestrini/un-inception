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


// un.fs - Unsandbox CLI Client (F# Implementation)
// Compile: fsharpc un.fs
// Run: mono un.exe [options] <source_file>
// Requires: UNSANDBOX_API_KEY environment variable

// Explicit module so un.fs can be compiled/#load-ed alongside other files
// (tests, via --define:UNSANDBOX_LIBRARY) or built as a single-file exe.
// Standalone script execution (dotnet fsi un.fs / un.fsx) omits our module
// declaration so fsi runs top-level code without a named-module wrapper.
#if !INTERACTIVE || UNSANDBOX_LIBRARY
module Un
#endif

open System
open System.IO
open System.Net
open System.Text
open System.Security.Cryptography

let apiBase =
    let fromEnv = Environment.GetEnvironmentVariable("UNSANDBOX_API_URL")
    (if String.IsNullOrEmpty(fromEnv) then "https://api.unsandbox.com" else fromEnv).TrimEnd('/')
let portalBase = "https://unsandbox.com"
let sdkVersion = "4.4.0"
let languagesCacheTtl = 3600 // 1 hour in seconds

let blue = "\x1B[34m"
let red = "\x1B[31m"
let green = "\x1B[32m"
let yellow = "\x1B[33m"
let reset = "\x1B[0m"

// Reject resource IDs that could escape their URL path segment: empty,
// longer than 256 chars, containing "..", or any char outside [A-Za-z0-9._-].
let validatePathId (id: string) : string =
    let okChar (c: char) =
        (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
        || c = '.' || c = '_' || c = '-'
    if String.IsNullOrEmpty(id) || id.Length > 256 || id.Contains("..")
       || not (Seq.forall okChar id) then
        eprintfn "%sError: invalid resource ID: %s%s" red (if isNull id then "" else id) reset
        exit 1
    id

let parsePorts (raw: string) : obj[] =
    let isAsciiDigit (c: char) = c >= '0' && c <= '9'
    if String.IsNullOrWhiteSpace(raw) then
        eprintfn "%sError: invalid ports list '%s' (expected comma-separated integers in 1..65535)%s" red (if isNull raw then "" else raw) reset
        exit 1
    let parts = raw.Split(',')
    parts
    |> Array.map (fun p ->
        let token = p.Trim()
        if String.IsNullOrEmpty(token) || not (Seq.forall isAsciiDigit token) then
            eprintfn "%sError: invalid port '%s' (expected integer in 1..65535)%s" red token reset
            exit 1
        match Int32.TryParse(token) with
        | true, port when port >= 1 && port <= 65535 -> box port
        | _ ->
            eprintfn "%sError: invalid port '%s' (expected integer in 1..65535)%s" red token reset
            exit 1)

// Mirrors detect_language_from_extension in clients/c/src/un.c
let extMap =
    Map.ofList [
        (".py", "python")
        (".js", "javascript"); (".mjs", "javascript"); (".cjs", "javascript")
        (".ts", "typescript")
        (".rb", "ruby")
        (".php", "php")
        (".pl", "perl"); (".pm", "perl")
        (".raku", "raku"); (".rakumod", "raku"); (".p6", "raku"); (".pl6", "raku")
        (".sh", "bash"); (".bash", "bash")
        (".r", "r"); (".R", "r")
        (".lua", "lua")
        (".go", "go")
        (".rs", "rust")
        (".c", "c")
        (".cpp", "cpp"); (".cc", "cpp"); (".cxx", "cpp")
        (".java", "java")
        (".kt", "kotlin"); (".kts", "kotlin")
        (".m", "objc")
        (".cs", "csharp")
        (".fs", "fsharp"); (".fsx", "fsharp")
        (".hs", "haskell")
        (".ml", "ocaml")
        (".clj", "clojure")
        (".scm", "scheme"); (".ss", "scheme")
        (".erl", "erlang")
        (".ex", "elixir"); (".exs", "elixir")
        (".jl", "julia")
        (".d", "d")
        (".nim", "nim")
        (".zig", "zig")
        (".v", "v")
        (".cr", "crystal")
        (".dart", "dart")
        (".groovy", "groovy")
        (".f", "fortran"); (".f90", "fortran"); (".f95", "fortran")
        (".f03", "fortran"); (".f08", "fortran")
        (".lisp", "commonlisp"); (".cl", "commonlisp")
        (".lsp", "lumbda")
        (".cob", "cobol"); (".cbl", "cobol")
        (".tcl", "tcl")
        (".awk", "awk")
        (".pro", "prolog"); (".p", "prolog")
        (".4th", "forth"); (".forth", "forth"); (".fth", "forth")
        (".ps1", "powershell")
    ]

type Args = {
    mutable Command: string option
    mutable SourceFile: string option
    mutable ApiKey: string option
    mutable AccountIndex: int option
    mutable Network: string option
    mutable Os: string option  // --os, normalized: "linux" or "freebsd"; None = omitted
    mutable Vcpu: int
    Env: ResizeArray<string>
    Files: ResizeArray<string>
    FilePaths: ResizeArray<string>
    mutable Artifacts: bool
    mutable OutputDir: string option
    mutable SessionList: bool
    mutable SessionShell: string option
    mutable SessionKill: string option
    mutable SessionBoost: string option
    mutable SessionUnboost: string option
    mutable SessionExecute: string option
    mutable SessionCommand: string option
    mutable SessionSnapshot: string option
    mutable SessionRestore: string option
    mutable SessionFrom: string option
    mutable SessionSnapshotName: string option
    mutable SessionHot: bool
    mutable SessionTmux: bool
    mutable SessionScreen: bool
    mutable ServiceList: bool
    mutable LanguagesJson: bool
    mutable ServiceName: string option
    mutable ServicePorts: string option
    mutable ServiceType: string option
    mutable ServiceBootstrap: string option
    mutable ServiceBootstrapFile: string option
    mutable ServiceDomains: string option
    mutable ServiceAddDomain: string option
    mutable ServiceRemoveDomain: string option
    mutable ServiceSetDomains: string option
    mutable ServiceInfo: string option
    mutable ServiceLogs: string option
    mutable ServiceTail: string option
    mutable ServiceSleep: string option
    mutable ServiceWake: string option
    mutable ServiceDestroy: string option
    mutable ServiceLock: string option
    mutable ServiceUnlock: string option
    mutable ServiceExecute: string option
    mutable ServiceCommand: string option
    mutable ServiceDumpBootstrap: string option
    mutable ServiceDumpFile: string option
    mutable ServiceResize: string option
    mutable ServiceFork: string option
    mutable ServiceNoStart: bool
    mutable ServiceCron: string option
    mutable ServiceCronSet: string option
    mutable ServiceCronSchedule: string option
    mutable ServiceCronCommand: string option
    mutable ServiceCronSync: string option
    mutable ServiceCronClear: string option
    mutable ServiceMaxUnattended: string option
    mutable ServiceJson: bool
    mutable ServiceRedeploy: string option
    mutable ServiceSetUnfreezeOnDemand: string option
    mutable ServiceUnfreezeOnDemandValue: string option
    mutable ServiceSetShowFreezePage: string option
    mutable ServiceShowFreezePageValue: bool option
    mutable ServiceUnfreezeOnDemand: bool
    mutable ServiceSnapshot: string option
    mutable ServiceRestore: string option
    mutable ServiceFrom: string option
    mutable ServiceSnapshotName: string option
    mutable ServiceHot: bool
    mutable SnapshotList: bool
    mutable SnapshotInfo: string option
    mutable SnapshotDelete: string option
    mutable SnapshotLock: string option
    mutable SnapshotUnlock: string option
    mutable SnapshotRestore: string option
    mutable SnapshotClone: string option
    mutable SnapshotType: string option
    mutable SnapshotName: string option
    mutable SnapshotShell: string option
    mutable SnapshotPorts: string option
    mutable EnvFile: string option
    mutable EnvAction: string option
    mutable EnvTarget: string option
    mutable KeyBuyCredit: bool
    mutable KeyRotate: bool
    mutable KeyOtp: string option
    // Image command options
    mutable ImageList: bool
    mutable ImageInfo: string option
    mutable ImageDelete: string option
    mutable ImageLock: string option
    mutable ImageUnlock: string option
    mutable ImagePublish: string option
    mutable ImageSourceType: string option
    mutable ImageDescription: string option
    mutable ImageVisibility: string option
    mutable ImageVisibilityMode: string option
    mutable ImageSpawn: string option
    mutable ImageClone: string option
    mutable ImageName: string option
    mutable ImagePorts: string option
    mutable ImageFilter: string option
    mutable ImageGrant: string option
    mutable ImageRevoke: string option
    mutable ImageAccessKey: string option
    mutable ImageTrusted: string option
    mutable ImageTransfer: string option
}

let loadCredentialsFromCsv (csvPath: string) (accountIndex: int) =
    if File.Exists(csvPath) then
        try
            let lines = File.ReadAllLines(csvPath)
            let accounts =
                lines
                |> Array.map (fun l -> l.Trim())
                |> Array.filter (fun l -> l.Length > 0 && not (l.StartsWith("#")))
                |> Array.choose (fun line ->
                    let parts = line.Split(',')
                    if parts.Length >= 2 then
                        let pk = parts.[0].Trim()
                        let sk = parts.[1].Trim()
                        if pk.Length > 8 && sk.Length > 8 then Some (pk, sk)
                        else None
                    else None)
            if accountIndex < accounts.Length then Some accounts.[accountIndex]
            else None
        with _ -> None
    else None

let getApiKeys (argsKey: string option) (accountIndex: int option) =
    let home = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile)
    let homeCsv = Path.Combine(home, ".unsandbox", "accounts.csv")

    // Priority 1: --account N -> accounts.csv row N (bypasses env vars)
    match accountIndex with
    | Some idx ->
        let creds =
            match loadCredentialsFromCsv homeCsv idx with
            | Some c -> Some c
            | None -> loadCredentialsFromCsv "accounts.csv" idx
        match creds with
        | Some (pk, sk) -> (pk, sk)
        | None ->
            eprintfn "%sError: No credentials found for account index %d in accounts.csv%s" red idx reset
            exit 1
    | None ->
        let publicKey = Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY")
        let secretKey = Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY")

        // Priority 2: environment variables
        if not (String.IsNullOrEmpty(publicKey)) && not (String.IsNullOrEmpty(secretKey)) then
            (publicKey, secretKey)
        else
            // Fall back to legacy UNSANDBOX_API_KEY
            let legacyKey = match argsKey with | Some k -> k | None -> Environment.GetEnvironmentVariable("UNSANDBOX_API_KEY")
            if not (String.IsNullOrEmpty(legacyKey)) then
                (legacyKey, null)
            else
                // Priority 3: ~/.unsandbox/accounts.csv (or UNSANDBOX_ACCOUNT index)
                let defaultIndex =
                    let envIdx = Environment.GetEnvironmentVariable("UNSANDBOX_ACCOUNT")
                    if String.IsNullOrEmpty(envIdx) then 0
                    else match System.Int32.TryParse(envIdx) with | (true, n) -> n | _ -> 0
                let creds =
                    match loadCredentialsFromCsv homeCsv defaultIndex with
                    | Some c -> Some c
                    | None -> loadCredentialsFromCsv "accounts.csv" defaultIndex
                match creds with
                | Some (pk, sk) -> (pk, sk)
                | None ->
                    eprintfn "%sError: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set%s" red reset
                    exit 1

// Compound extensions win over their single-extension suffix (.ts / .cs):
// .deno.ts -> deno, .dotnet.cs -> dotnet (case-insensitive)
let compoundLanguage (filename: string) : string option =
    let lower = filename.ToLowerInvariant()
    if lower.EndsWith(".deno.ts") then Some "deno"
    elif lower.EndsWith(".dotnet.cs") then Some "dotnet"
    else None

let detectLanguage (filename: string) =
    match compoundLanguage filename with
    | Some lang -> lang
    | None ->
        let dotIndex = filename.LastIndexOf('.')
        if dotIndex = -1 then
            failwith "Cannot detect language: no file extension"
        let ext = filename.Substring(dotIndex)
        // A dot in a directory name ("pkg.d/run") is not an extension
        if ext.Contains("/") then
            failwith "Cannot detect language: no file extension"
        match Map.tryFind ext extMap with
        | Some lang -> lang
        | None ->
            match Map.tryFind (ext.ToLower()) extMap with
            | Some lang -> lang
            | None -> failwithf "Unsupported file extension: %s" ext

let jsonEscape (s: string) =
    let sb = StringBuilder("\"")
    for c in s do
        match c with
        | '"' -> sb.Append("\\\"") |> ignore
        | '\\' -> sb.Append("\\\\") |> ignore
        | '\n' -> sb.Append("\\n") |> ignore
        | '\r' -> sb.Append("\\r") |> ignore
        | '\t' -> sb.Append("\\t") |> ignore
        | '\b' -> sb.Append("\\b") |> ignore
        | '\u000C' -> sb.Append("\\f") |> ignore
        | c when c < ' ' || c = '\u007F' ->
            // Remaining control chars are invalid raw inside JSON strings
            sb.Append("\\u").Append((int c).ToString("x4")) |> ignore
        | _ -> sb.Append(c) |> ignore
    sb.Append("\"") |> ignore
    sb.ToString()

let rec toJson (obj: obj) =
    match obj with
    | null -> "null"
    | :? string as s -> jsonEscape s
    | :? int as i -> i.ToString()
    | :? float as f -> f.ToString()
    | :? bool as b -> b.ToString().ToLower()
    | :? Map<string, obj> as m ->
        let entries = m |> Map.toSeq |> Seq.map (fun (k, v) -> sprintf "%s:%s" (jsonEscape k) (toJson v)) |> String.concat ","
        sprintf "{%s}" entries
    | :? ResizeArray<obj> as lst ->
        let items = lst |> Seq.map toJson |> String.concat ","
        sprintf "[%s]" items
    | :? list<string * obj> as lst ->
        let entries = lst |> List.map (fun (k, v) -> sprintf "%s:%s" (jsonEscape k) (toJson v)) |> String.concat ","
        sprintf "{%s}" entries
    | :? System.Collections.IEnumerable as sq ->
        // Any other list/array/seq (e.g. input_files list<list<...>>, ports obj[])
        let items = sq |> Seq.cast<obj> |> Seq.map toJson |> String.concat ","
        sprintf "[%s]" items
    | _ -> jsonEscape (obj.ToString())

let extractJsonValue (json: string) (key: string) =
    let pattern = sprintf "\"%s\":" key
    let startIndex = json.IndexOf(pattern)
    if startIndex = -1 then None
    else
        let mutable idx = startIndex + pattern.Length
        while idx < json.Length && Char.IsWhiteSpace(json.[idx]) do
            idx <- idx + 1

        if json.[idx] = '"' then
            idx <- idx + 1
            let sb = StringBuilder()
            let mutable escaped = false
            let mutable found = false
            let mutable i = idx
            while i < json.Length && not found do
                let c = json.[i]
                if escaped then
                    match c with
                    | 'n' -> sb.Append('\n') |> ignore
                    | 'r' -> sb.Append('\r') |> ignore
                    | 't' -> sb.Append('\t') |> ignore
                    | '"' -> sb.Append('"') |> ignore
                    | '\\' -> sb.Append('\\') |> ignore
                    | _ -> sb.Append(c) |> ignore
                    escaped <- false
                else if c = '\\' then
                    escaped <- true
                else if c = '"' then
                    found <- true
                else
                    sb.Append(c) |> ignore
                i <- i + 1
            Some (sb.ToString())
        else
            let sb = StringBuilder()
            let mutable i = idx
            while i < json.Length && (Char.IsDigit(json.[i]) || json.[i] = '-') do
                sb.Append(json.[i]) |> ignore
                i <- i + 1
            Some (sb.ToString())

let parseJson (json: string) =
    let trimmed = json.Trim()
    if not (trimmed.StartsWith("{")) then Map.empty
    else
        let result = ResizeArray<string * obj>()
        let mutable i = 1

        while i < trimmed.Length do
            while i < trimmed.Length && Char.IsWhiteSpace(trimmed.[i]) do i <- i + 1
            if trimmed.[i] = '}' then i <- trimmed.Length
            elif trimmed.[i] = '"' then
                let keyStart = i + 1
                i <- i + 1
                while i < trimmed.Length && trimmed.[i] <> '"' do
                    if trimmed.[i] = '\\' then i <- i + 1
                    i <- i + 1
                let key = trimmed.Substring(keyStart, i - keyStart).Replace("\\\"", "\"").Replace("\\\\", "\\")
                i <- i + 1

                while i < trimmed.Length && (Char.IsWhiteSpace(trimmed.[i]) || trimmed.[i] = ':') do i <- i + 1

                let value = extractJsonValue trimmed key
                match value with
                | Some v -> result.Add((key, box v))
                | None -> ()

                while i < trimmed.Length && (Char.IsWhiteSpace(trimmed.[i]) || trimmed.[i] = ',' || trimmed.[i] = '"' || Char.IsLetterOrDigit(trimmed.[i]) || trimmed.[i] = '\\') do i <- i + 1
            else
                i <- i + 1

        result |> Seq.map (fun (k, v) -> k, v) |> Map.ofSeq

// Index just past the JSON value starting at `start` (string, number, literal,
// object or array). Stops before a top-level ',', '}' or ']'.
let skipJsonValue (s: string) (start: int) =
    let mutable i = start
    let mutable depth = 0
    let mutable inStr = false
    let mutable escaped = false
    let mutable fin = false
    while i < s.Length && not fin do
        let c = s.[i]
        if inStr then
            if escaped then escaped <- false
            elif c = '\\' then escaped <- true
            elif c = '"' then
                inStr <- false
                if depth = 0 then fin <- true
            i <- i + 1
        elif depth = 0 && (c = ',' || c = '}' || c = ']') then
            fin <- true
        else
            if c = '"' then inStr <- true
            elif c = '{' || c = '[' then depth <- depth + 1
            elif c = '}' || c = ']' then
                depth <- depth - 1
                if depth = 0 then fin <- true
            i <- i + 1
    i

// Raw JSON text of a top-level key in an object (nested keys are ignored).
let jsonTopRaw (json: string) (key: string) =
    let s = if isNull json then "" else json.Trim()
    if not (s.StartsWith("{")) then None
    else
        let mutable i = 1
        let mutable result = None
        let mutable fin = false
        while i < s.Length && not fin do
            while i < s.Length && (Char.IsWhiteSpace(s.[i]) || s.[i] = ',') do i <- i + 1
            if i >= s.Length || s.[i] <> '"' then fin <- true
            else
                let keyEnd = skipJsonValue s i
                let k = s.Substring(i + 1, max 0 (keyEnd - i - 2))
                i <- keyEnd
                while i < s.Length && (Char.IsWhiteSpace(s.[i]) || s.[i] = ':') do i <- i + 1
                let valEnd = max (skipJsonValue s i) i
                if k = key then
                    result <- Some (s.Substring(i, valEnd - i).Trim())
                    fin <- true
                i <- if valEnd > i then valEnd else i + 1
        result

// Decode a raw JSON scalar: strings are unquoted/unescaped, null becomes "".
let jsonUnquote (raw: string) =
    if raw.Length >= 2 && raw.[0] = '"' then
        let sb = StringBuilder()
        let mutable i = 1
        while i < raw.Length - 1 do
            let c = raw.[i]
            if c = '\\' && i + 1 < raw.Length - 1 then
                let n = raw.[i + 1]
                if n = 'u' && i + 5 < raw.Length - 1 then
                    sb.Append(char (Convert.ToInt32(raw.Substring(i + 2, 4), 16))) |> ignore
                    i <- i + 6
                else
                    (match n with
                     | 'n' -> sb.Append('\n')
                     | 'r' -> sb.Append('\r')
                     | 't' -> sb.Append('\t')
                     | _ -> sb.Append(n)) |> ignore
                    i <- i + 2
            else
                sb.Append(c) |> ignore
                i <- i + 1
        sb.ToString()
    elif raw = "null" then ""
    else raw

// Top-level key as text; None when absent, null or empty.
let jsonTopText (json: string) (key: string) =
    jsonTopRaw json key |> Option.map jsonUnquote |> Option.filter (fun v -> v <> "")

// Raw JSON text of each element of an array.
let jsonArrayItems (raw: string) =
    let s = if isNull raw then "" else raw.Trim()
    let items = ResizeArray<string>()
    if s.StartsWith("[") then
        let mutable i = 1
        let mutable fin = false
        while i < s.Length && not fin do
            while i < s.Length && (Char.IsWhiteSpace(s.[i]) || s.[i] = ',') do i <- i + 1
            if i >= s.Length || s.[i] = ']' then fin <- true
            else
                let e = skipJsonValue s i
                items.Add(s.Substring(i, e - i).Trim())
                i <- max e (i + 1)
    List.ofSeq items

// Elements of the list under `key`, or of a bare top-level JSON array.
let jsonListItems (json: string) (key: string) =
    let s = if isNull json then "" else json.Trim()
    if s.StartsWith("[") then jsonArrayItems s
    else
        match jsonTopRaw s key with
        | Some raw -> jsonArrayItems raw
        | None -> []

// 402 out_of_credit / deep_freeze, 403 credit_required, 429 rate limit or free
// cap: print the API message, where to buy credit (buy_credit_url, else
// fund.card_url, else topup_url) and when to retry. Returns true if handled.
let printCreditOrRateError (status: int) (body: string) (retryAfterHeader: string) =
    let text k = jsonTopText body k
    let error = text "error"
    let message = text "message"
    let detail () =
        match message, error with
        | Some m, _ -> eprintfn "  %s" m
        | None, Some e -> eprintfn "  %s" e
        | _ -> ()
    let buyUrl =
        match text "buy_credit_url" with
        | Some u -> Some u
        | None ->
            match jsonTopRaw body "fund" |> Option.bind (fun f -> jsonTopText f "card_url") with
            | Some u -> Some u
            | None -> text "topup_url"
    let credit403 =
        status = 403
        && (buyUrl.IsSome
            || error = Some "credit_required"
            || error = Some "out_of_credit"
            || error = Some "payment_required"
            || error = Some "insufficient_credit"
            || error = Some "free_cap_reached")
    if status = 402 then
        let title =
            match error with
            | Some "deep_freeze" -> "Account in deep freeze"
            | Some "out_of_credit" -> "Out of credit"
            | _ -> "Payment required"
        eprintfn "%sError: %s (HTTP 402)%s" red title reset
        detail ()
        match text "credit_balance_usd" |> Option.orElse (text "balance") with
        | Some b -> eprintfn "  Balance: %s%s" (if b.StartsWith("$") then "" else "$") b
        | None -> ()
    elif status = 403 && credit403 then
        eprintfn "%sError: Credit required (HTTP 403)%s" red reset
        detail ()
    elif status = 429 then
        match message, error with
        | Some m, _ -> eprintfn "%sError: Rate limit exceeded (HTTP 429): %s%s" red m reset
        | None, Some e -> eprintfn "%sError: Rate limit exceeded (HTTP 429): %s%s" red e reset
        | _ -> eprintfn "%sError: Too many requests (HTTP 429). Please wait and try again.%s" red reset
        let retry =
            if not (String.IsNullOrWhiteSpace(retryAfterHeader)) then Some (retryAfterHeader.Trim())
            else text "retry_after_s" |> Option.orElse (text "retry_after")
        match retry with
        | Some r ->
            (match Int64.TryParse(r) with
             | true, n -> eprintfn "  Retry after %d seconds." n
             | _ -> eprintfn "  Retry after %s." r)
        | None -> ()
    if status = 402 || status = 429 || credit403 then
        match buyUrl with
        | Some u ->
            eprintfn "  Buy credit: %s" u
            eprintfn "Hint: add credit with 'un key --buy-credit' or open %s" u
        | None -> ()
        true
    else
        false

// (status, body, Retry-After header) from a failed HttpWebRequest.
let webErrorDetails (ex: WebException) =
    match ex.Response with
    | :? HttpWebResponse as r ->
        let retryAfter = match r.Headers.["Retry-After"] with | null -> "" | h -> h
        use reader = new StreamReader(r.GetResponseStream())
        (int r.StatusCode, reader.ReadToEnd(), retryAfter)
    | _ -> (0, ex.Message, "")

// Surface 402/403-credit/429 cleanly and exit; other statuses fall through.
let exitOnCreditOrRateError (status: int) (body: string) (retryAfter: string) =
    if printCreditOrRateError status body retryAfter then exit 1

// Fail on non-2xx (redirects are not followed, so 3xx lands here too).
let ensureSuccess (response: HttpWebResponse) =
    let code = int response.StatusCode
    if code < 200 || code >= 300 then
        let location = match response.Headers.["Location"] with | null -> "" | l -> sprintf " (redirect to %s not followed)" l
        failwithf "HTTP %d%s" code location

// Custom exception for HTTP errors with status code
exception HttpException of int * string

let apiRequestRawWithHeaders (endpoint: string) (method: string) (data: (string * obj) list option) (publicKey: string) (secretKey: string) (sudoOtp: string option) (sudoChallengeId: string option) =
    ServicePointManager.SecurityProtocol <- SecurityProtocolType.Tls12 ||| SecurityProtocolType.Tls11 ||| SecurityProtocolType.Tls

    let request = WebRequest.Create(apiBase + endpoint) :?> HttpWebRequest
    // Never follow redirects: HMAC auth headers must not leak cross-origin
    request.AllowAutoRedirect <- false
    request.Method <- method
    request.ContentType <- "application/json"
    request.Timeout <- 300000

    let body = match data with | Some d -> toJson (box d) | None -> ""

    // Add HMAC authentication headers if secretKey is provided
    if not (String.IsNullOrEmpty(secretKey)) then
        let timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds()
        // Server verifies against the request path without its query string (conn.request_path)
        let signPath = endpoint.Split([|'?'|], 2).[0]
        let message = sprintf "%d:%s:%s:%s" timestamp method signPath body

        use hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey))
        let hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message))
        let signature = BitConverter.ToString(hash).Replace("-", "").ToLower()

        request.Headers.Add("Authorization", sprintf "Bearer %s" publicKey)
        request.Headers.Add("X-Timestamp", timestamp.ToString())
        request.Headers.Add("X-Signature", signature)
    else
        // Legacy API key authentication
        request.Headers.Add("Authorization", sprintf "Bearer %s" publicKey)

    // Add sudo OTP headers if provided
    match sudoOtp with
    | Some otp -> request.Headers.Add("X-Sudo-OTP", otp)
    | None -> ()

    match sudoChallengeId with
    | Some cid -> request.Headers.Add("X-Sudo-Challenge", cid)
    | None -> ()

    match data with
    | Some d ->
        let bytes = Encoding.UTF8.GetBytes(body)
        request.ContentLength <- int64 bytes.Length
        use stream = request.GetRequestStream()
        stream.Write(bytes, 0, bytes.Length)
    | None -> ()

    try
        use response = request.GetResponse() :?> HttpWebResponse
        ensureSuccess response
        use reader = new StreamReader(response.GetResponseStream())
        reader.ReadToEnd()
    with
    | :? WebException as ex ->
        let (statusCode, errorMsg, retryAfter) = webErrorDetails ex
        exitOnCreditOrRateError statusCode errorMsg retryAfter

        // Check for clock drift error
        if errorMsg.Contains("timestamp") && (errorMsg.Contains("401") || errorMsg.Contains("expired") || errorMsg.Contains("invalid")) then
            eprintfn "%sError: Request timestamp expired (must be within 5 minutes of server time)%s" red reset
            eprintfn "%sYour computer's clock may have drifted.%s" yellow reset
            eprintfn "Check your system time and sync with NTP if needed:"
            eprintfn "  Linux:   sudo ntpdate -s time.nist.gov"
            eprintfn "  macOS:   sudo sntp -sS time.apple.com"
            eprintfn "  Windows: w32tm /resync%s" reset
            exit 1

        raise (HttpException(statusCode, errorMsg))

let apiRequestWithHeaders (endpoint: string) (method: string) (data: (string * obj) list option) (publicKey: string) (secretKey: string) (sudoOtp: string option) (sudoChallengeId: string option) =
    parseJson (apiRequestRawWithHeaders endpoint method data publicKey secretKey sudoOtp sudoChallengeId)

// Raw JSON response body (for nested values parseJson does not keep, e.g. artifacts).
let apiRequestRaw (endpoint: string) (method: string) (data: (string * obj) list option) (publicKey: string) (secretKey: string) =
    apiRequestRawWithHeaders endpoint method data publicKey secretKey None None

let apiRequest (endpoint: string) (method: string) (data: (string * obj) list option) (publicKey: string) (secretKey: string) =
    apiRequestWithHeaders endpoint method data publicKey secretKey None None

// First non-empty value among keys in a parsed response, or None.
let firstOf (result: Map<string, obj>) (keys: string list) : string option =
    keys
    |> List.tryPick (fun k ->
        match result.TryFind k with
        | Some v when not (isNull v) && v.ToString() <> "" -> Some (v.ToString())
        | _ -> None)

// Job payloads may nest stdout/stderr/exit_code under "result": when our raw
// body has no top-level stdout and "result" is an object, its fields win.
let unwrapJobResult (raw: string) (job: Map<string, obj>) : Map<string, obj> =
    if (jsonTopRaw raw "stdout").IsSome then job
    else
        match jsonTopRaw raw "result" with
        | Some r when r.StartsWith("{") ->
            parseJson r |> Map.fold (fun acc k v -> Map.add k v acc) job
        | _ -> job

// POST /services/:id/execute may answer 202 with only a job_id; poll
// GET /jobs/:job_id until a terminal status before reading stdout/stderr.
// Bounded by a 600s deadline and a poll cap: a job that never finishes is a
// loud failure, never a hang.
let awaitServiceExecJob (result: Map<string, obj>) (publicKey: string) (secretKey: string) : Map<string, obj> =
    if result.ContainsKey "stdout" then result
    else
        match firstOf result ["job_id"] with
        | None -> result
        | Some jobId ->
            let jobPath = sprintf "/jobs/%s" (validatePathId jobId)
            let pollDelays = [| 300; 450; 700; 900; 650; 1600; 2000 |]
            let terminal = set [ "completed"; "failed"; "timeout"; "cancelled" ]
            let maxPolls = 900
            let deadline = TimeSpan.FromSeconds(600.0)
            let clock = System.Diagnostics.Stopwatch.StartNew()
            let mutable pollCount = 0
            let mutable finished : Map<string, obj> option = None
            while finished.IsNone do
                if pollCount >= maxPolls || clock.Elapsed >= deadline then
                    eprintfn "%sError: job %s did not finish within %.0fs (%d polls)%s" red jobId clock.Elapsed.TotalSeconds pollCount reset
                    exit 1
                System.Threading.Thread.Sleep(pollDelays.[min pollCount (pollDelays.Length - 1)])
                pollCount <- pollCount + 1
                let jobRaw = apiRequestRaw jobPath "GET" None publicKey secretKey
                let job = parseJson jobRaw
                match firstOf job ["status"] with
                | Some status when terminal.Contains status -> finished <- Some (unwrapJobResult jobRaw job)
                | _ -> ()
            finished.Value

// Execute code asynchronously with optional extra payload fields (e.g. network_mode, vcpu, os, env, input_files).
let executeAsyncWithOptions (language: string) (code: string) (options: (string * obj) list) (publicKey: string) (secretKey: string) : Map<string, obj> =
    let payload = [ ("language", box language); ("code", box code) ] @ options
    apiRequest "/execute/async" "POST" (Some payload) publicKey secretKey

// Execute code asynchronously. Returns response containing job_id.
let executeAsync (language: string) (code: string) (publicKey: string) (secretKey: string) : Map<string, obj> =
    executeAsyncWithOptions language code [] publicKey secretKey

// Get status and result of an async execution job.
let getJob (jobId: string) (publicKey: string) (secretKey: string) : Map<string, obj> =
    apiRequest (sprintf "/jobs/%s" (validatePathId jobId)) "GET" None publicKey secretKey

// Cancel a running async execution job.
let cancelJob (jobId: string) (publicKey: string) (secretKey: string) : Map<string, obj> =
    apiRequest (sprintf "/jobs/%s" (validatePathId jobId)) "DELETE" None publicKey secretKey

// Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
let handleSudoChallenge (responseBody: string) (endpoint: string) (method: string) (data: (string * obj) list option) (publicKey: string) (secretKey: string) =
    let challengeId = extractJsonValue responseBody "challenge_id"

    eprintfn "%sConfirmation required. Check your email for a one-time code.%s" yellow reset
    eprintf "Enter OTP: "

    let otp = Console.ReadLine()
    if String.IsNullOrEmpty(otp) then
        failwith "Operation cancelled"

    let otp = otp.Trim()

    // Retry the request with sudo headers
    apiRequestWithHeaders endpoint method data publicKey secretKey (Some otp) challengeId

// Wrapper for destructive operations that may require 428 sudo OTP
let apiRequestWithSudo (endpoint: string) (method: string) (data: (string * obj) list option) (publicKey: string) (secretKey: string) =
    try
        apiRequest endpoint method data publicKey secretKey
    with
    | HttpException(428, responseBody) ->
        handleSudoChallenge responseBody endpoint method data publicKey secretKey
    | HttpException(_, errorMsg) ->
        failwithf "HTTP error - %s" errorMsg

let apiRequestPatch (endpoint: string) (data: (string * obj) list) (publicKey: string) (secretKey: string) =
    ServicePointManager.SecurityProtocol <- SecurityProtocolType.Tls12 ||| SecurityProtocolType.Tls11 ||| SecurityProtocolType.Tls

    let request = WebRequest.Create(apiBase + endpoint) :?> HttpWebRequest
    // Never follow redirects: HMAC auth headers must not leak cross-origin
    request.AllowAutoRedirect <- false
    request.Method <- "PATCH"
    request.ContentType <- "application/json"
    request.Timeout <- 300000

    let body = toJson (box data)

    // Add HMAC authentication headers if secretKey is provided
    if not (String.IsNullOrEmpty(secretKey)) then
        let timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds()
        let signPath = endpoint.Split([|'?'|], 2).[0]
        let message = sprintf "%d:%s:%s:%s" timestamp "PATCH" signPath body

        use hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey))
        let hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message))
        let signature = BitConverter.ToString(hash).Replace("-", "").ToLower()

        request.Headers.Add("Authorization", sprintf "Bearer %s" publicKey)
        request.Headers.Add("X-Timestamp", timestamp.ToString())
        request.Headers.Add("X-Signature", signature)
    else
        request.Headers.Add("Authorization", sprintf "Bearer %s" publicKey)

    let bytes = Encoding.UTF8.GetBytes(body)
    request.ContentLength <- int64 bytes.Length
    use stream = request.GetRequestStream()
    stream.Write(bytes, 0, bytes.Length)

    try
        use response = request.GetResponse() :?> HttpWebResponse
        ensureSuccess response
        use reader = new StreamReader(response.GetResponseStream())
        let responseText = reader.ReadToEnd()
        parseJson responseText
    with
    | :? WebException as ex ->
        let (statusCode, errorMsg, retryAfter) = webErrorDetails ex
        exitOnCreditOrRateError statusCode errorMsg retryAfter

        // Check for clock drift error
        if errorMsg.Contains("timestamp") && (errorMsg.Contains("401") || errorMsg.Contains("expired") || errorMsg.Contains("invalid")) then
            eprintfn "%sError: Request timestamp expired (must be within 5 minutes of server time)%s" red reset
            eprintfn "%sYour computer's clock may have drifted.%s" yellow reset
            eprintfn "Check your system time and sync with NTP if needed:"
            eprintfn "  Linux:   sudo ntpdate -s time.nist.gov"
            eprintfn "  macOS:   sudo sntp -sS time.apple.com"
            eprintfn "  Windows: w32tm /resync%s" reset
            exit 1

        failwithf "HTTP error - %s" errorMsg

let apiRequestText (endpoint: string) (method: string) (body: string) (publicKey: string) (secretKey: string) =
    ServicePointManager.SecurityProtocol <- SecurityProtocolType.Tls12 ||| SecurityProtocolType.Tls11 ||| SecurityProtocolType.Tls

    let request = WebRequest.Create(apiBase + endpoint) :?> HttpWebRequest
    // Never follow redirects: HMAC auth headers must not leak cross-origin
    request.AllowAutoRedirect <- false
    request.Method <- method
    request.ContentType <- "text/plain"
    request.Timeout <- 300000

    let bodyContent = if body = null then "" else body

    // Add HMAC authentication headers if secretKey is provided
    if not (String.IsNullOrEmpty(secretKey)) then
        let timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds()
        let signPath = endpoint.Split([|'?'|], 2).[0]
        let message = sprintf "%d:%s:%s:%s" timestamp method signPath bodyContent

        use hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey))
        let hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(message))
        let signature = BitConverter.ToString(hash).Replace("-", "").ToLower()

        request.Headers.Add("Authorization", sprintf "Bearer %s" publicKey)
        request.Headers.Add("X-Timestamp", timestamp.ToString())
        request.Headers.Add("X-Signature", signature)
    else
        request.Headers.Add("Authorization", sprintf "Bearer %s" publicKey)

    if not (String.IsNullOrEmpty(bodyContent)) then
        let bytes = Encoding.UTF8.GetBytes(bodyContent)
        request.ContentLength <- int64 bytes.Length
        use stream = request.GetRequestStream()
        stream.Write(bytes, 0, bytes.Length)

    try
        use response = request.GetResponse() :?> HttpWebResponse
        ensureSuccess response
        use reader = new StreamReader(response.GetResponseStream())
        reader.ReadToEnd()
    with
    | :? WebException as ex ->
        let (statusCode, errorMsg, retryAfter) = webErrorDetails ex
        exitOnCreditOrRateError statusCode errorMsg retryAfter
        failwithf "HTTP error - %s" errorMsg

let readEnvFile (path: string) =
    if not (File.Exists(path)) then
        failwithf "Env file not found: %s" path
    File.ReadAllText(path)

let buildEnvContent (envs: ResizeArray<string>) (envFile: string option) =
    let lines = ResizeArray<string>()

    // Add from -e flags
    for env in envs do
        lines.Add(env)

    // Add from --env-file
    match envFile with
    | Some path ->
        let content = readEnvFile path
        for line in content.Split('\n') do
            let trimmed = line.Trim()
            if not (String.IsNullOrEmpty(trimmed)) && not (trimmed.StartsWith("#")) then
                lines.Add(trimmed)
    | None -> ()

    String.Join("\n", lines)

let serviceEnvStatus (serviceId: string) (publicKey: string) (secretKey: string) =
    apiRequest (sprintf "/services/%s/env" (validatePathId serviceId)) "GET" None publicKey secretKey

let serviceEnvSet (serviceId: string) (envContent: string) (publicKey: string) (secretKey: string) =
    let maxEnvContentSize = 65536
    if envContent.Length > maxEnvContentSize then
        eprintfn "%sError: Env content exceeds maximum size of 64KB%s" red reset
        false
    else
        try
            apiRequestText (sprintf "/services/%s/env" (validatePathId serviceId)) "PUT" envContent publicKey secretKey |> ignore
            true
        with _ ->
            false

let serviceEnvExport (serviceId: string) (publicKey: string) (secretKey: string) =
    apiRequest (sprintf "/services/%s/env/export" (validatePathId serviceId)) "POST" None publicKey secretKey

let serviceEnvDelete (serviceId: string) (publicKey: string) (secretKey: string) =
    try
        apiRequest (sprintf "/services/%s/env" (validatePathId serviceId)) "DELETE" None publicKey secretKey |> ignore
        true
    with _ ->
        false

let updateServiceDomains (serviceId: string) (domains: string list) (action: string) (publicKey: string) (secretKey: string) =
    let key = if String.IsNullOrEmpty(action) then "custom_domains" else action
    if key <> "custom_domains" && key <> "add" && key <> "remove" then
        failwith "action must be custom_domains, add, or remove"
    let boxed = domains |> List.map box
    let payload = [(key, box (ResizeArray<obj>(boxed)))]
    apiRequest (sprintf "/services/%s/domains" (validatePathId serviceId)) "PUT" (Some payload) publicKey secretKey

let buildServiceForkPayload
    (name: string option)
    (ports: int list option)
    (vcpu: int option)
    (networkMode: string option)
    (start: bool option) : (string * obj) list =
    let mutable payload : (string * obj) list = []
    match name with
    | Some n when not (String.IsNullOrEmpty(n)) ->
        payload <- payload @ [("name", box n)]
    | _ -> ()
    match ports with
    | Some ps when not (List.isEmpty ps) ->
        for p in ps do
            if p < 1 || p > 65535 then
                invalidArg "ports" (sprintf "invalid port %d (must be 1-65535)" p)
        let boxed = ps |> List.map box |> List.toArray
        payload <- payload @ [("ports", box boxed)]
    | _ -> ()
    match vcpu with
    | Some v ->
        if v < 1 || v > 8 then
            invalidArg "vcpu" "vcpu must be between 1 and 8"
        payload <- payload @ [("vcpu", box v)]
    | None -> ()
    match networkMode with
    | Some net when not (String.IsNullOrEmpty(net)) ->
        if net <> "zerotrust" && net <> "semitrusted" then
            invalidArg "networkMode" "network_mode must be zerotrust or semitrusted"
        payload <- payload @ [("network_mode", box net)]
    | _ -> ()
    match start with
    | Some s -> payload <- payload @ [("start", box s)]
    | None -> ()
    payload

let serviceFork
    (serviceId: string)
    (name: string option)
    (ports: int list option)
    (vcpu: int option)
    (networkMode: string option)
    (start: bool option)
    (publicKey: string)
    (secretKey: string) =
    let sid = validatePathId serviceId
    let payload = buildServiceForkPayload name ports vcpu networkMode start
    apiRequest (sprintf "/services/%s/fork" sid) "POST" (Some payload) publicKey secretKey

let validateMaxUnattended (maxUnattended: int option) : int option =
    match maxUnattended with
    | None -> None
    | Some v ->
        if v < 1 || v > 100 then
            invalidArg "maxUnattended" "max_unattended must be an integer between 1 and 100"
        Some v

let buildServiceCronSetPayload (schedule: string) (command: string) (maxUnattended: int option) : (string * obj) list =
    if String.IsNullOrWhiteSpace(schedule) || String.IsNullOrWhiteSpace(command) then
        invalidArg "schedule" "Schedule and command are required"
    let validatedMax = validateMaxUnattended maxUnattended
    let entry : (string * obj) list = [("schedule", box schedule); ("command", box command)]
    let mutable payload : (string * obj) list = [("entries", box [| box entry |])]
    match validatedMax with
    | Some v -> payload <- payload @ [("max_unattended", box v)]
    | None -> ()
    payload

let buildServiceCronSyncPayload (maxUnattended: int option) : (string * obj) list =
    let validatedMax = validateMaxUnattended maxUnattended
    let mutable payload : (string * obj) list = [("sync_crontab", box true)]
    match validatedMax with
    | Some v -> payload <- payload @ [("max_unattended", box v)]
    | None -> ()
    payload

let serviceCronGet (serviceId: string) (publicKey: string) (secretKey: string) =
    let sid = validatePathId serviceId
    apiRequest (sprintf "/services/%s/cron" sid) "GET" None publicKey secretKey

let serviceCronSet
    (serviceId: string)
    (schedule: string)
    (command: string)
    (maxUnattended: int option)
    (publicKey: string)
    (secretKey: string) =
    let sid = validatePathId serviceId
    let payload = buildServiceCronSetPayload schedule command maxUnattended
    apiRequest (sprintf "/services/%s/cron" sid) "PUT" (Some payload) publicKey secretKey

let serviceCronSync
    (serviceId: string)
    (maxUnattended: int option)
    (publicKey: string)
    (secretKey: string) =
    let sid = validatePathId serviceId
    let payload = buildServiceCronSyncPayload maxUnattended
    apiRequest (sprintf "/services/%s/cron" sid) "PUT" (Some payload) publicKey secretKey

let serviceCronClear (serviceId: string) (publicKey: string) (secretKey: string) =
    let sid = validatePathId serviceId
    apiRequest (sprintf "/services/%s/cron" sid) "DELETE" None publicKey secretKey

let cmdServiceEnv (args: Args) (publicKey: string) (secretKey: string) =
    match args.EnvAction with
    | Some "status" ->
        match args.EnvTarget with
        | Some target ->
            let result = serviceEnvStatus target publicKey secretKey
            match result.TryFind "has_vault" with
            | Some hasVault when hasVault.ToString() = "True" ->
                printfn "%sVault: configured%s" green reset
                match result.TryFind "env_count" with
                | Some count -> printfn "Variables: %s" (count.ToString())
                | None -> ()
                match result.TryFind "updated_at" with
                | Some updated -> printfn "Updated: %s" (updated.ToString())
                | None -> ()
            | _ ->
                printfn "%sVault: not configured%s" yellow reset
        | None ->
            eprintfn "%sError: service env status requires service ID%s" red reset
            exit 1
    | Some "set" ->
        match args.EnvTarget with
        | Some target ->
            if args.Env.Count = 0 && args.EnvFile.IsNone then
                eprintfn "%sError: service env set requires -e or --env-file%s" red reset
                exit 1
            let envContent = buildEnvContent args.Env args.EnvFile
            if serviceEnvSet target envContent publicKey secretKey then
                printfn "%sVault updated for service %s%s" green target reset
            else
                eprintfn "%sError: Failed to update vault%s" red reset
                exit 1
        | None ->
            eprintfn "%sError: service env set requires service ID%s" red reset
            exit 1
    | Some "export" ->
        match args.EnvTarget with
        | Some target ->
            let result = serviceEnvExport target publicKey secretKey
            match result.TryFind "env" with
            | Some content -> printf "%s" (content.ToString())
            | None -> ()
        | None ->
            eprintfn "%sError: service env export requires service ID%s" red reset
            exit 1
    | Some "delete" ->
        match args.EnvTarget with
        | Some target ->
            if serviceEnvDelete target publicKey secretKey then
                printfn "%sVault deleted for service %s%s" green target reset
            else
                eprintfn "%sError: Failed to delete vault%s" red reset
                exit 1
        | None ->
            eprintfn "%sError: service env delete requires service ID%s" red reset
            exit 1
    | Some action ->
        eprintfn "%sError: Unknown env action: %s%s" red action reset
        eprintfn "Usage: un.fs service env <status|set|export|delete> <service_id>"
        exit 1
    | None ->
        eprintfn "%sError: env action required%s" red reset
        exit 1

[<System.Runtime.InteropServices.DllImport("libc", SetLastError = true)>]
extern int chmod(string path, uint32 mode)

[<System.Runtime.InteropServices.DllImport("libc", SetLastError = true)>]
extern uint32 umask(uint32 mask)

[<System.Runtime.InteropServices.DllImport("libc", SetLastError = true)>]
extern int rename(string oldpath, string newpath)

[<System.Runtime.InteropServices.DllImport("libc", SetLastError = true)>]
extern nativeint readlink(string path, byte[] buf, nativeint bufsiz)

let isUnixLike () =
    Environment.OSVersion.Platform = PlatformID.Unix || Environment.OSVersion.Platform = PlatformID.MacOSX

// True when path itself is a symlink (dangling ones included); never follows it.
let isSymlink (path: string) =
    let unixHit =
        if isUnixLike () then
            try
                let buf = Array.zeroCreate<byte> 1
                int64 (readlink(path, buf, nativeint 1)) >= 0L
            with _ -> false
        else
            false
    if unixHit then true
    else
        try
            (File.GetAttributes(path) &&& FileAttributes.ReparsePoint) <> enum<FileAttributes> 0
        with
        | :? FileNotFoundException -> false
        | :? DirectoryNotFoundException -> false

// Write a private (0600) file atomically: refuse a symlinked target, create a
// random temp name in our target's directory with CreateNew (O_EXCL) under
// umask 077, write + flush to disk, then rename over our target.
// Our temp is removed on any failure, so a crash never leaves a partial file.
// mode (octal string, e.g. "600" / "700") is set on our temp BEFORE our rename,
// so our target never exists with a looser mode.
let writePrivateBytesMode (path: string) (bytes: byte[]) (mode: string) =
    let full = Path.GetFullPath(path)
    if isSymlink full then raise (IOException(sprintf "refusing to write through symlink: %s" full))
    let tmp =
        Path.Combine(Path.GetDirectoryName(full),
                     sprintf ".%s.%s.tmp" (Path.GetFileName(full)) (Path.GetRandomFileName()))
    let unix = isUnixLike ()
    try
        let oldMask = if unix then umask(Convert.ToUInt32("077", 8)) else 0u
        try
            use fs = new FileStream(tmp, FileMode.CreateNew, FileAccess.Write, FileShare.None)
            fs.Write(bytes, 0, bytes.Length)
            fs.Flush(true)
        finally
            if unix then umask(oldMask) |> ignore
        if unix then
            if chmod(tmp, Convert.ToUInt32(mode, 8)) <> 0 then
                raise (IOException(sprintf "chmod failed for %s" tmp))
            if rename(tmp, full) <> 0 then
                raise (IOException(sprintf "rename failed for %s" full))
        elif File.Exists(full) then
            File.Replace(tmp, full, null)
        else
            File.Move(tmp, full)
    with _ ->
        (try (if File.Exists(tmp) then File.Delete(tmp)) with _ -> ())
        reraise ()

// Text variant: UTF-8 (no BOM) bytes of content.
let writePrivateFileMode (path: string) (content: string) (mode: string) =
    writePrivateBytesMode path (UTF8Encoding(false).GetBytes(content)) mode

let writePrivateFile (path: string) (content: string) =
    writePrivateFileMode path content "600"

// Strict basename check for server-supplied artifact filenames (matches C's
// is_safe_artifact_filename): rejects null/empty, ".", "..", a leading '-',
// path separators ('/', '\\'), control characters (< 0x20, 0x7F) and names
// longer than 255 bytes. Path.Combine would otherwise drop our output dir
// for a rooted name.
let isSafeArtifactFilename (name: string) =
    if String.IsNullOrEmpty(name) then false
    elif name = "." || name = ".." then false
    elif name.[0] = '-' then false
    elif UTF8Encoding(false).GetByteCount(name) > 255 then false
    else name |> Seq.forall (fun c -> c <> '/' && c <> '\\' && c >= ' ' && c <> '\u007F')

let buildInputFiles (files: ResizeArray<string>) (filePaths: ResizeArray<string>) =
    let fromFiles =
        files
        |> Seq.map (fun filepath ->
            let content = File.ReadAllBytes(filepath)
            [("filename", box (Path.GetFileName(filepath))); ("content", box (Convert.ToBase64String(content)))])
    let fromPaths =
        filePaths
        |> Seq.map (fun filepath ->
            let content = File.ReadAllBytes(filepath)
            [("filename", box filepath); ("content", box (Convert.ToBase64String(content)))])
    Seq.append fromFiles fromPaths |> Seq.toList

let cmdExecute (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex
    let code = File.ReadAllText(args.SourceFile.Value)
    let language = detectLanguage args.SourceFile.Value

    let mutable payload = [("language", box language); ("code", box code)]

    if args.Env.Count > 0 then
        let envVars =
            args.Env
            |> Seq.choose (fun e ->
                let parts = e.Split([|'='|], 2)
                if parts.Length = 2 then Some (parts.[0], box parts.[1]) else None)
            |> Seq.toList
        if not (List.isEmpty envVars) then
            payload <- payload @ [("env", box envVars)]

    if args.Files.Count > 0 || args.FilePaths.Count > 0 then
        let inputFiles = buildInputFiles args.Files args.FilePaths
        payload <- payload @ [("input_files", box inputFiles)]

    // -o DIR implies -a: an output directory only makes sense with artifacts
    let wantArtifacts = args.Artifacts || args.OutputDir.IsSome
    if wantArtifacts then
        payload <- payload @ [("return_artifact", box true)]
    if args.Network.IsSome then
        payload <- payload @ [("network_mode", box args.Network.Value)]
    if args.Os.IsSome then
        payload <- payload @ [("os", box args.Os.Value)]
    if args.Vcpu > 0 then
        payload <- payload @ [("vcpu", box args.Vcpu)]

    let initialRaw = apiRequestRaw "/execute" "POST" (Some payload) publicKey secretKey
    let initial = parseJson initialRaw
    // POST /execute may answer 202 {"job_id", "status": "pending"}; poll
    // GET /jobs/:job_id (raw, so artifacts survive) until a terminal status.
    let rawResponse =
        if initial.ContainsKey "stdout" then initialRaw
        else
            match firstOf initial ["job_id"] with
            | None -> initialRaw
            | Some jobId ->
                let jobPath = sprintf "/jobs/%s" (validatePathId jobId)
                let pollDelays = [| 300; 450; 700; 900; 650; 1600; 2000 |]
                let terminal = set [ "completed"; "failed"; "timeout"; "cancelled" ]
                let maxPolls = 900
                let mutable pollCount = 0
                let mutable finished : string option = None
                while finished.IsNone do
                    if pollCount >= maxPolls then
                        eprintfn "%sError: job %s did not finish after %d polls%s" red jobId maxPolls reset
                        exit 1
                    System.Threading.Thread.Sleep(pollDelays.[min pollCount (pollDelays.Length - 1)])
                    pollCount <- pollCount + 1
                    let jobRaw = apiRequestRaw jobPath "GET" None publicKey secretKey
                    match firstOf (parseJson jobRaw) ["status"] with
                    | Some status when terminal.Contains status -> finished <- Some jobRaw
                    | _ -> ()
                finished.Value
    // Job payloads may nest stdout/stderr/exit_code/artifacts under "result"
    let result = unwrapJobResult rawResponse (parseJson rawResponse)

    match result.TryFind "stdout" with
    | Some stdout when not (String.IsNullOrEmpty(stdout.ToString())) ->
        printf "%s%s%s" blue (stdout.ToString()) reset
    | _ -> ()

    match result.TryFind "stderr" with
    | Some stderr when not (String.IsNullOrEmpty(stderr.ToString())) ->
        eprintf "%s%s%s" red (stderr.ToString()) reset
    | _ -> ()

    let artifactsTop =
        match jsonTopRaw rawResponse "artifacts" with
        | Some a -> Some a
        | None ->
            match jsonTopRaw rawResponse "result" with
            | Some r when r.StartsWith("{") -> jsonTopRaw r "artifacts"
            | _ -> None
    match (if wantArtifacts then artifactsTop else None) with
    | Some artifactsRaw ->
        let outDir = match args.OutputDir with | Some d -> d | None -> "."
        Directory.CreateDirectory(outDir) |> ignore
        for artifact in jsonArrayItems artifactsRaw do
            let filename = defaultArg (jsonTopText artifact "filename") ""
            if not (isSafeArtifactFilename filename) then
                eprintfn "%sError: refusing unsafe artifact filename '%s'%s" red (if filename = "" then "(null)" else filename) reset
                exit 1
            // filename is a validated basename, so our path stays inside outDir
            let path = Path.Combine(outDir, filename)
            try
                let b64 =
                    match jsonTopRaw artifact "content_base64" with
                    | Some raw -> jsonUnquote raw
                    | None -> raise (InvalidDataException("missing content_base64"))
                let content = Convert.FromBase64String(b64)
                // Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
                writePrivateBytesMode path content "700"
            with e ->
                eprintfn "%sError: could not write artifact %s: %s%s" red path e.Message reset
                exit 1
            eprintfn "%sSaved: %s%s" green path reset
    | None -> ()

    let exitCode = match result.TryFind "exit_code" with | Some ec -> int (ec.ToString()) | None -> 0
    // failed / timeout / cancelled is never a success, whatever exit_code says
    let exitCode =
        match firstOf result ["status"] with
        | Some st when exitCode = 0 && (st = "failed" || st = "timeout" || st = "cancelled") -> 1
        | _ -> exitCode
    if exitCode <> 0 then
        // clamp into 1..255: a negative / >255 code must never wrap to 0
        let finalExit = if exitCode >= 1 && exitCode <= 255 then exitCode else 1
        exit finalExit
    exit 0

let cmdSession (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex

    if args.SessionSnapshot.IsSome then
        let mutable payload = []
        if args.SessionSnapshotName.IsSome then
            payload <- payload @ [("name", box args.SessionSnapshotName.Value)]
        if args.SessionHot then
            payload <- payload @ [("hot", box true)]
        let result = apiRequest (sprintf "/sessions/%s/snapshot" (validatePathId args.SessionSnapshot.Value)) "POST" (Some payload) publicKey secretKey
        printfn "%sSnapshot created%s" green reset
        printfn "%s" (toJson (box result))
    elif args.SessionRestore.IsSome then
        // --restore takes snapshot ID directly, calls /snapshots/:id/restore
        let result = apiRequest (sprintf "/snapshots/%s/restore" (validatePathId args.SessionRestore.Value)) "POST" None publicKey secretKey
        printfn "%sSession restored from snapshot%s" green reset
        printfn "%s" (toJson (box result))
    elif args.SessionList then
        let text = apiRequestText "/sessions" "GET" "" publicKey secretKey
        let sessions = jsonListItems text "sessions"
        if List.isEmpty sessions then
            printfn "No active sessions"
        else
            printfn "%-40s %-10s %-10s %s" "ID" "Shell" "Status" "Created"
            for s in sessions do
                let f k = defaultArg (jsonTopText s k) "N/A"
                printfn "%-40s %-10s %-10s %s" (f "id") (f "shell") (f "status") (f "created_at")
    elif args.SessionKill.IsSome then
        let result = apiRequestWithSudo (sprintf "/sessions/%s" (validatePathId args.SessionKill.Value)) "DELETE" None publicKey secretKey
        printfn "%sSession terminated: %s%s" green args.SessionKill.Value reset
    elif args.SessionBoost.IsSome then
        let id = args.SessionBoost.Value
        let payload : (string * obj) list =
            if args.Vcpu > 0 then
                if args.Vcpu > 8 then
                    eprintfn "%sError: vCPU must be between 1 and 8%s" red reset
                    exit 1
                [("vcpu", box args.Vcpu)]
            else
                []
        let _ = apiRequest (sprintf "/sessions/%s/boost" (validatePathId id)) "POST" (Some payload) publicKey secretKey
        printfn "%sSession boosted: %s%s" green id reset
    elif args.SessionUnboost.IsSome then
        let id = args.SessionUnboost.Value
        let _ = apiRequest (sprintf "/sessions/%s/unboost" (validatePathId id)) "POST" (Some ([] : (string * obj) list)) publicKey secretKey
        printfn "%sSession unboosted: %s%s" green id reset
    elif args.SessionExecute.IsSome then
        if args.SessionCommand.IsNone || String.IsNullOrEmpty(args.SessionCommand.Value) then
            eprintfn "%sError: --execute requires ID and CMD (or --command CMD)%s" red reset
            exit 1
        let payload = [("language", box "bash"); ("code", box args.SessionCommand.Value)]
        let result = apiRequest (sprintf "/sessions/%s/execute" (validatePathId args.SessionExecute.Value)) "POST" (Some payload) publicKey secretKey
        let result = awaitServiceExecJob result publicKey secretKey
        match result.TryFind "stdout" with
        | Some stdout when not (String.IsNullOrEmpty(stdout.ToString())) ->
            printf "%s%s%s" blue (stdout.ToString()) reset
        | _ -> ()
        match result.TryFind "stderr" with
        | Some stderr when not (String.IsNullOrEmpty(stderr.ToString())) ->
            eprintf "%s%s%s" red (stderr.ToString()) reset
        | _ -> ()
        let sessExitCode =
            match result.TryFind "exit_code" with
            | Some ec when not (isNull ec) ->
                match Double.TryParse(ec.ToString(), System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture) with
                | true, v -> int v
                | _ -> 0
            | _ -> 0
        // failed / timeout / cancelled is never a success, whatever exit_code says
        let sessExitCode =
            match firstOf result ["status"] with
            | Some st when sessExitCode = 0 && (st = "failed" || st = "timeout" || st = "cancelled") -> 1
            | _ -> sessExitCode
        if sessExitCode <> 0 then
            // clamp into 1..255: a negative / >255 code must never wrap to 0
            let finalExit = if sessExitCode >= 1 && sessExitCode <= 255 then sessExitCode else 1
            exit finalExit
    elif args.ServiceSleep.IsSome then
        let id = args.ServiceSleep.Value
        let _ = apiRequest (sprintf "/sessions/%s/freeze" (validatePathId id)) "POST" None publicKey secretKey
        printfn "%sSession frozen: %s%s" green id reset
    elif args.ServiceWake.IsSome then
        let id = args.ServiceWake.Value
        let _ = apiRequest (sprintf "/sessions/%s/unfreeze" (validatePathId id)) "POST" None publicKey secretKey
        printfn "%sSession unfreezing: %s%s" green id reset
    else
        let mutable payload = [("shell", box (match args.SessionShell with | Some s -> s | None -> "bash"))]
        if args.Network.IsSome then
            payload <- payload @ [("network_mode", box args.Network.Value)]
        if args.Os.IsSome then
            payload <- payload @ [("os", box args.Os.Value)]
        if args.Vcpu > 0 then
            payload <- payload @ [("vcpu", box args.Vcpu)]
        if args.SessionTmux then
            payload <- payload @ [("multiplexer", box "tmux")]
        elif args.SessionScreen then
            payload <- payload @ [("multiplexer", box "screen")]

        if args.Files.Count > 0 || args.FilePaths.Count > 0 then
            let inputFiles = buildInputFiles args.Files args.FilePaths
            payload <- payload @ [("input_files", box inputFiles)]

        printfn "%sCreating session...%s" yellow reset
        let result = apiRequest "/sessions" "POST" (Some payload) publicKey secretKey
        match firstOf result ["session_id"; "id"] with
        | Some id -> printfn "%sSession created: %s%s" green id reset
        | None -> printfn "%sSession created%s" green reset
        printfn "%s(Interactive sessions require WebSocket - use un2 for full support)%s" yellow reset

// Strict browser URL check: http(s) scheme, non-empty host, and no whitespace,
// control characters, quotes or backslashes (our url becomes one argument in a
// ProcessStartInfo.Arguments string, so it must never need quoting).
let isSafeBrowserUrl (url: string) =
    if isNull url then false
    else
        let lower = url.ToLowerInvariant()
        let rest =
            if lower.StartsWith("https://") then Some (url.Substring(8))
            elif lower.StartsWith("http://") then Some (url.Substring(7))
            else None
        let clean = url |> Seq.forall (fun c -> c > ' ' && c < '\u007f' && c <> '"' && c <> '\\')
        match rest with
        | Some r when clean ->
            let hostEnd = r.IndexOfAny([| '/'; '?'; '#' |])
            let host = if hostEnd < 0 then r else r.Substring(0, hostEnd)
            host.Length > 0
        | _ -> false

// Launch our opener directly (UseShellExecute = false, never cmd.exe / a shell).
// Windows: rundll32 url.dll,FileProtocolHandler; macOS: open; Linux: xdg-open.
// Mono / .NET Framework friendly: Environment.OSVersion only, no ArgumentList.
let openBrowser (url: string) =
    if not (isSafeBrowserUrl url) then
        eprintfn "%sError: refusing to open unexpected URL%s" red reset
    else
        try
            let os = Environment.OSVersion.Platform
            let (fileName, arguments) =
                if os = PlatformID.MacOSX || (os = PlatformID.Unix && Directory.Exists("/System/Library/CoreServices")) then
                    ("open", url)
                elif os = PlatformID.Unix then
                    ("xdg-open", url)
                else
                    ("rundll32", "url.dll,FileProtocolHandler " + url)
            let psi = System.Diagnostics.ProcessStartInfo(fileName, arguments)
            psi.UseShellExecute <- false
            use launched = System.Diagnostics.Process.Start(psi)
            if not (isNull launched) then launched.WaitForExit()
        with ex ->
            eprintfn "%sError opening browser: %s%s" red ex.Message reset

// Signed POST; returns (status, raw JSON body, Retry-After header) for any
// status (non-2xx bodies included).
let signedPostRaw (publicKey: string) (secretKey: string) (path: string) (body: string) (otp: string option) (challenge: string) =
    let request = WebRequest.Create(apiBase + path) :?> HttpWebRequest
    // Never follow redirects: HMAC auth headers must not leak cross-origin
    request.AllowAutoRedirect <- false
    request.Method <- "POST"
    request.ContentType <- "application/json"
    request.Timeout <- 120000
    let timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds()
    use hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey))
    let signPath = path.Split([|'?'|], 2).[0]
    let hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(sprintf "%d:POST:%s:%s" timestamp signPath body))
    request.Headers.Add("Authorization", sprintf "Bearer %s" publicKey)
    request.Headers.Add("X-Timestamp", timestamp.ToString())
    request.Headers.Add("X-Signature", BitConverter.ToString(hash).Replace("-", "").ToLower())
    match otp with
    | Some code ->
        request.Headers.Add("X-Sudo-OTP", code)
        request.Headers.Add("X-Sudo-Challenge", challenge)
    | None -> ()
    let bytes = Encoding.UTF8.GetBytes(body)
    request.ContentLength <- int64 bytes.Length
    using (request.GetRequestStream()) (fun stream -> stream.Write(bytes, 0, bytes.Length))
    try
        use response = request.GetResponse() :?> HttpWebResponse
        use reader = new StreamReader(response.GetResponseStream())
        (int response.StatusCode, reader.ReadToEnd(), "")
    with
    | :? WebException as ex when ex.Response <> null ->
        let httpResponse = ex.Response :?> HttpWebResponse
        let retryAfter = match httpResponse.Headers.["Retry-After"] with | null -> "" | h -> h
        use reader = new StreamReader(httpResponse.GetResponseStream())
        (int httpResponse.StatusCode, reader.ReadToEnd(), retryAfter)

// Signed POST; returns (status, raw JSON body) for any status (non-2xx bodies included).
let signedPost (publicKey: string) (secretKey: string) (path: string) (body: string) (otp: string option) (challenge: string) =
    let (status, text, _) = signedPostRaw publicKey secretKey path body otp challenge
    (status, text)

let cmdKey (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex

    if args.KeyBuyCredit then
        // key --buy-credit: open our portal's buy credit page
        let url = sprintf "%s/buy-credit?key=%s" portalBase (Uri.EscapeDataString(publicKey))
        printfn "Opening buy credit page in browser..."
        printfn "If browser doesn't open, visit: %s" url
        openBrowser url
    else
        ServicePointManager.SecurityProtocol <- SecurityProtocolType.Tls12 ||| SecurityProtocolType.Tls11 ||| SecurityProtocolType.Tls
        let (code, text) =
            try
                signedPost publicKey (if isNull secretKey then "" else secretKey) "/keys/validate" "" None ""
            with
            | :? WebException as ex ->
                eprintfn "%sError: %s%s" red ex.Message reset
                exit 1
        let field key =
            match extractJsonValue text key with
            | Some v when v <> "" && v <> "null" -> Some v
            | _ -> None
        let (state, reason) =
            if code = 200 then
                let st = defaultArg (field "status") (if text.Contains("\"valid\":true") || text.Contains("\"valid\": true") then "active" else "invalid")
                (st, "status " + st)
            elif code = 401 then
                let r = defaultArg (field "error") "unauthorized"
                let st =
                    match r with
                    | ":expired" | "expired" -> "expired"
                    | ":suspended" | "suspended" -> "suspended"
                    | _ -> "invalid"
                (st, r)
            else
                let msg = match field "error" with | Some m -> " " + m | None -> (match field "message" with | Some m -> " " + m | None -> "")
                eprintfn "%sError: HTTP %d%s%s" red code msg reset
                exit 4
        match state with
        | "active" -> ()
        | "expired" ->
            printfn "%sExpired%s" red reset
            printfn "Public Key: %s" publicKey
            printfn "%sTo buy credit: Visit %s/buy-credit?key=%s%s" yellow portalBase publicKey reset
            exit 3
        | "suspended" ->
            printfn "%sSuspended%s" red reset
            printfn "Public Key: %s" publicKey
            exit 3
        | _ ->
            printfn "%sInvalid%s" red reset
            printfn "Public Key: %s" publicKey
            printfn "Reason: %s" reason
            exit 3
        let mutable expires = "N/A"
        let mutable remaining = "N/A"
        match field "valid_through" |> Option.bind (fun v -> match Int64.TryParse v with | true, n -> Some n | _ -> None) with
        | Some ms ->
            let secs = ms / 1000L
            expires <- DateTimeOffset.FromUnixTimeSeconds(secs).UtcDateTime.ToString("yyyy-MM-dd'T'HH:mm:ss'Z'", System.Globalization.CultureInfo.InvariantCulture)
            let left = secs - DateTimeOffset.UtcNow.ToUnixTimeSeconds()
            remaining <- if left <= 0L then "expired" else sprintf "%dd %dh %dm" (left / 86400L) (left % 86400L / 3600L) (left % 3600L / 60L)
        | None -> ()
        printfn "%sValid%s" green reset
        printfn "Public Key: %s" publicKey
        // Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
        // (-1 free, 0 demo, other credit). Tier itself is never printed.
        let billing =
            match field "billing" with
            | Some b -> b
            | None ->
                match field "tier" |> Option.bind (fun v -> match Double.TryParse(v, System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture) with | true, n -> Some n | _ -> None) with
                | Some t when t = -1.0 -> "free"
                | Some t when t = 0.0 -> "demo"
                | Some _ -> "credit"
                | None -> "N/A"
        printfn "Billing: %s" billing
        printfn "Concurrency: %s" (defaultArg (field "concurrency") "N/A")
        match field "credit_balance_usd" with
        | Some usd when billing = "credit" -> printfn "Credit: $%s" usd
        | _ -> ()
        printfn "Status: %s" (defaultArg (field "status") "N/A")
        printfn "Expires: %s" expires
        printfn "Time Remaining: %s" remaining

// The accounts.csv the CLI's credentials came from, or None (env vars / legacy key).
// Mirrors getApiKeys' tiers.
let credentialsCsvPath (args: Args) =
    let home = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile)
    let homeCsv = Path.Combine(home, ".unsandbox", "accounts.csv")
    let findIn idx =
        [ homeCsv; "accounts.csv" ]
        |> List.tryFind (fun path -> (loadCredentialsFromCsv path idx).IsSome)
    match args.AccountIndex with
    | Some idx -> findIn idx
    | None ->
        let envPk = Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY")
        let envSk = Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY")
        let legacyKey = match args.ApiKey with | Some k -> k | None -> Environment.GetEnvironmentVariable("UNSANDBOX_API_KEY")
        if not (String.IsNullOrEmpty(envPk)) && not (String.IsNullOrEmpty(envSk)) then None
        elif not (String.IsNullOrEmpty(legacyKey)) then None
        else
            let envIdx = Environment.GetEnvironmentVariable("UNSANDBOX_ACCOUNT")
            let idx =
                if String.IsNullOrEmpty(envIdx) then 0
                else match System.Int32.TryParse(envIdx) with | (true, n) -> n | _ -> 0
            findIn idx

// Home directory: $HOME, then the platform profile folder; None when neither is set.
let getHomeDir () =
    let envHome = Environment.GetEnvironmentVariable("HOME")
    if not (String.IsNullOrEmpty(envHome)) then Some envHome
    else
        let profile = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile)
        if String.IsNullOrEmpty(profile) then None else Some profile

// None when there is no home directory: our cache is then skipped entirely.
let getLanguagesCachePath () =
    getHomeDir () |> Option.map (fun home -> Path.Combine(home, ".unsandbox", "languages.json"))

let loadLanguagesCache () =
    match getLanguagesCachePath () with
    | Some cachePath when not (isSymlink cachePath) && File.Exists(cachePath) ->
        try
            let content = File.ReadAllText(cachePath)
            let timestamp = extractJsonValue content "timestamp"
            match timestamp with
            | Some ts ->
                let cacheTime = int64 ts
                let now = DateTimeOffset.UtcNow.ToUnixTimeSeconds()
                if now - cacheTime < int64 languagesCacheTtl then
                    Some content
                else
                    None
            | None -> None
        with _ -> None
    | _ -> None

// Best effort: atomic 0600 write (symlinks refused); failures stay silent.
let saveLanguagesCache (languages: string) =
    match getLanguagesCachePath () with
    | Some cachePath ->
        try
            let cacheDir = Path.GetDirectoryName(cachePath)
            if isSymlink cacheDir then raise (IOException(sprintf "refusing symlinked directory: %s" cacheDir))
            if not (Directory.Exists(cacheDir)) then
                Directory.CreateDirectory(cacheDir) |> ignore
                if isUnixLike () then chmod(cacheDir, Convert.ToUInt32("700", 8)) |> ignore
            let timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds()
            let cacheContent = sprintf "{\"languages\":%s,\"timestamp\":%d}" languages timestamp
            writePrivateFile cachePath cacheContent
        with _ -> ()
    | None -> ()

// Replace the secret on the line whose first field is publicKey. Every other
// line, field, comment and the order stay as they are. Atomic 0600 write (writePrivateFile).
let rewriteAccountsCsv (path: string) (publicKey: string) (newSecret: string) =
    let lines = File.ReadAllText(path).Split('\n')
    let target =
        lines
        |> Array.tryFindIndex (fun line ->
            let stripped = line.Trim()
            let fields = line.Split(',')
            stripped.Length > 0 && not (stripped.StartsWith("#")) && fields.Length >= 2 && fields.[0].Trim() = publicKey)
    match target with
    | None -> false
    | Some j ->
        let fields = lines.[j].Split(',')
        fields.[1] <- newSecret
        lines.[j] <- String.Join(",", fields)
        writePrivateFile path (String.Join("\n", lines))
        true

// POST /keys/self/rotate-secret with body {}; returns (status, raw JSON body,
// Retry-After header) so 402 / credit-403 / 429 hints can be shown.
let rotatePost (publicKey: string) (secretKey: string) (otp: string option) (challenge: string) =
    signedPostRaw publicKey secretKey "/keys/self/rotate-secret" "{}" otp challenge

// un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
let cmdKeyRotate (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex
    if String.IsNullOrEmpty(secretKey) then
        eprintfn "%sError: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set%s" red reset
        exit 1
    let home = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile)
    let unsandboxDir = Path.Combine(home, ".unsandbox")
    let hex =
        use sha = SHA256.Create()
        BitConverter.ToString(sha.ComputeHash(Encoding.UTF8.GetBytes(publicKey))).Replace("-", "").ToLower()
    let challengeFile = Path.Combine(unsandboxDir, sprintf "rotate-%s.challenge" (hex.Substring(0, 16)))
    let field (json: string) (key: string) = extractJsonValue json key

    let finalResponse =
        match args.KeyOtp with
        | Some code ->
            if not (File.Exists(challengeFile)) then
                eprintfn "Error: no rotation in progress; run: un key --rotate"
                exit 2
            let challenge = File.ReadAllText(challengeFile).Trim()
            let resp = rotatePost publicKey secretKey (Some (code.Trim())) challenge
            let (otpStatus, _, _) = resp
            // Keep our challenge on 400/401/403/429/5xx/0 so a mistyped OTP or a
            // rate limit can be retried; drop it once consumed or gone.
            if (otpStatus >= 200 && otpStatus < 300) || otpStatus = 404 || otpStatus = 410 then
                File.Delete(challengeFile)
            Some resp
        | None ->
            let (status, text, retryAfter) = rotatePost publicKey secretKey None ""
            if status <> 428 then Some (status, text, retryAfter)
            else
                let challenge = defaultArg (field text "challenge_id") ""
                if not Console.IsInputRedirected then
                    eprintfn "One-time code emailed to the key owner."
                    eprintf "Code: "
                    Console.Error.Flush()
                    let line = Console.ReadLine()
                    let code = if isNull line then "" else line.Trim()
                    if code.Length = 0 then
                        eprintfn "Error: cancelled"
                        exit 1
                    Some (rotatePost publicKey secretKey (Some code) challenge)
                else
                    Directory.CreateDirectory(unsandboxDir) |> ignore
                    chmod(unsandboxDir, Convert.ToUInt32("700", 8)) |> ignore
                    writePrivateFile challengeFile challenge
                    printfn "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
                    None

    match finalResponse with
    | None -> ()
    | Some (status, text, retryAfter) ->
        if status <> 200 then
            exitOnCreditOrRateError status text retryAfter
            if status = 403 && field text "error" = Some "email_required" then
                eprintfn "Error: this key has no email; add one or use POST /keys/recover"
                exit 3
            if status = 401 then
                eprintfn "Error: authentication failed"
                exit 3
            let msg =
                match field text "message", field text "error" with
                | Some m, _ when m <> "" -> m
                | _, Some e when e <> "" -> e
                | _ -> sprintf "HTTP %d" status
            eprintfn "Error: %s" msg
            exit 4
        match field text "secret" with
        | None | Some "" ->
            eprintfn "Error: API returned no secret"
            exit 4
        | Some newSecret ->
            // Our secret is already rotated server-side: never lose it to a write error
            let updated =
                match credentialsCsvPath args with
                | Some csvPath ->
                    (try (if rewriteAccountsCsv csvPath publicKey newSecret then Some csvPath else None)
                     with ex ->
                        eprintfn "Warning: could not update %s: %s" csvPath ex.Message
                        None)
                | None -> None
            match updated with
            | Some csvPath ->
                printfn "Secret rotated. Updated %s (public key %s)." csvPath publicKey
            | None ->
                printfn "New secret (shown once, store it now): %s" newSecret
                printfn "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."

// =============================================================================
// un paas logs: portal GET /logs/{source}[/stream] (partner log access)
// =============================================================================

// Portal base for platform logs: UNSANDBOX_PORTAL_URL (default https://unsandbox.com)
let logsPortalBase =
    let fromEnv = Environment.GetEnvironmentVariable("UNSANDBOX_PORTAL_URL")
    (if String.IsNullOrEmpty(fromEnv) then "https://unsandbox.com" else fromEnv).TrimEnd('/')

// "/logs/{source}" (or ".../stream") for all, api, portal or pool/NODE, where NODE
// is [A-Za-z0-9._-]+ and not "." / "..". Raises ArgumentException otherwise.
let logsPath (source: string) (stream: bool) =
    let raw = if String.IsNullOrEmpty(source) then "all" else source
    let nodeChar (c: char) =
        (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '.' || c = '_' || c = '-'
    let validNode (n: string) =
        n.Length > 0 && n <> "." && n <> ".." && Seq.forall nodeChar n
    let ok =
        raw = "all" || raw = "api" || raw = "portal"
        || (raw.StartsWith("pool/") && validNode (raw.Substring(5)))
    if not ok then raise (ArgumentException(sprintf "Invalid log source: %s" source))
    "/logs/" + raw + (if stream then "/stream" else "")

// "?lines=..&since=..&grep=..&level=..&since_id=.." percent-encoded, empty values omitted.
let paasLogsQuery (lines: int option) (since: string option) (grep: string option) (level: string option) (sinceId: string option) =
    let parts = ResizeArray<string>()
    lines |> Option.iter (fun n -> parts.Add(sprintf "lines=%d" n))
    for (k, v) in [ ("since", since); ("grep", grep); ("level", level); ("since_id", sinceId) ] do
        match v with
        | Some text when text <> "" -> parts.Add(sprintf "%s=%s" k (Uri.EscapeDataString(text)))
        | _ -> ()
    if parts.Count = 0 then "" else "?" + String.Join("&", parts)

// Signed GET on our portal using HttpWebRequest (Mono/.NET compatible);
// HMAC covers "{ts}:GET:{path}:" (path only, no query). Redirects never followed.
let portalRequest (path: string) (query: string) (publicKey: string) (secretKey: string) (stream: bool) (timeoutMs: int) (readWriteTimeoutMs: int) =
    ServicePointManager.SecurityProtocol <- SecurityProtocolType.Tls12 ||| SecurityProtocolType.Tls11 ||| SecurityProtocolType.Tls
    let request = WebRequest.Create(logsPortalBase + path + query) :?> HttpWebRequest
    request.Method <- "GET"
    request.AllowAutoRedirect <- false
    request.Timeout <- timeoutMs
    request.ReadWriteTimeout <- readWriteTimeoutMs
    let timestamp = DateTimeOffset.UtcNow.ToUnixTimeSeconds()
    use hmac = new HMACSHA256(Encoding.UTF8.GetBytes(secretKey))
    let hash = hmac.ComputeHash(Encoding.UTF8.GetBytes(sprintf "%d:GET:%s:" timestamp path))
    request.Headers.["Authorization"] <- sprintf "Bearer %s" publicKey
    request.Headers.["X-Timestamp"] <- timestamp.ToString()
    request.Headers.["X-Signature"] <- BitConverter.ToString(hash).Replace("-", "").ToLower()
    if stream then request.Accept <- "text/event-stream"
    request

// Signed batch GET; (status, body, Retry-After header) for any status.
let portalGet (path: string) (query: string) (publicKey: string) (secretKey: string) =
    let request = portalRequest path query publicKey secretKey false 120000 120000
    try
        use response = request.GetResponse() :?> HttpWebResponse
        let retryAfter = match response.Headers.["Retry-After"] with | null -> "" | h -> h
        use reader = new StreamReader(response.GetResponseStream(), UTF8Encoding(false))
        (int response.StatusCode, reader.ReadToEnd(), retryAfter)
    with
    | :? WebException as ex ->
        webErrorDetails ex

/// Library: fetch platform logs (partner keys with log access) from
/// GET {portal}/logs/{source}, source = all, api, portal or pool/NODE.
/// Returns our raw JSON body ({"lines":[...]}); raises HttpException(status, body)
/// on any non-200 and ArgumentException on an invalid source.
let logsFetch (source: string) (lines: int) (since: string option) (grep: string option) (level: string option) (publicKey: string) (secretKey: string) =
    let path = logsPath source false
    let clamped = max 1 (min 10000 lines)
    let window = match since with | Some w when w <> "" -> w | _ -> "5m"
    let (status, body, _) = portalGet path (paasLogsQuery (Some clamped) (Some window) grep level None) publicKey secretKey
    if status <> 200 then raise (HttpException(status, body))
    body

// 401 auth / 402 + credit-403 buy-credit hint / 403 log access / 429 retry / other HTTP N.
let paasHttpError (status: int) (body: string) (retryAfter: string) =
    let body = if isNull body then "" else body
    if status = 401 then
        eprintfn "Error: HTTP 401 — authentication failed (check your public/secret key)"
    elif printCreditOrRateError status body retryAfter then
        let hasUrl =
            (jsonTopText body "buy_credit_url").IsSome || (jsonTopRaw body "fund").IsSome || (jsonTopText body "topup_url").IsSome
        if status <> 429 && not hasUrl then
            eprintfn "  Payment required: Visit %s/buy-credit (or: un key --buy-credit)" logsPortalBase
    elif status = 403 then
        eprintfn "Error: HTTP 403 — forbidden (log access not enabled for this key)"
    else
        match jsonTopText body "error" |> Option.orElse (jsonTopText body "message") with
        | Some e -> eprintfn "Error: HTTP %d — %s" status e
        | None -> eprintfn "Error: HTTP %d" status

// Cursor shared with every other SDK: $HOME/.unsandbox/paas_log_cursor (or --cursor-file).
let paasCursorPath (overridePath: string option) =
    match overridePath with
    | Some p when p <> "" -> Some p
    | _ ->
        getHomeDir () |> Option.map (fun home -> Path.Combine(home, ".unsandbox", "paas_log_cursor"))

let paasCursorRead (path: string option) =
    try
        match path with
        | Some p when File.Exists(p) && not (isSymlink p) ->
            (match Int64.TryParse(File.ReadAllText(p).Trim()) with
             | true, ts when ts > 0L -> Some (sprintf "%ds" (max 5L (DateTimeOffset.UtcNow.ToUnixTimeSeconds() - ts)))
             | _ -> None)
        | _ -> None
    with _ -> None

// Best effort: atomic 0600 write (symlinks refused); failures stay silent.
let paasCursorWrite (path: string option) =
    try
        match path with
        | Some p ->
            let dir = Path.GetDirectoryName(Path.GetFullPath(p))
            let ownDir =
                match paasCursorPath None with
                | Some d -> dir = Path.GetDirectoryName(Path.GetFullPath(d))
                | None -> false
            // Only our own ~/.unsandbox is created / tightened to 0700; a custom
            // --cursor-file parent is never created or chmod'ed.
            if ownDir then
                if not (Directory.Exists(dir)) then Directory.CreateDirectory(dir) |> ignore
                if isUnixLike () then chmod(dir, Convert.ToUInt32("700", 8)) |> ignore
            writePrivateFile p (sprintf "%d\n" (DateTimeOffset.UtcNow.ToUnixTimeSeconds()))
        | None -> ()
    with _ -> ()

// String entries print as-is; {source,line} objects as "%-12s %s"; {line} alone as line.
let paasPrintEntry (raw: string) =
    let r = raw.Trim()
    if r.StartsWith("{") then
        let line = jsonTopRaw r "line" |> Option.map jsonUnquote |> Option.defaultValue ""
        match jsonTopRaw r "source" with
        | Some src when src <> "null" -> printfn "%-12s %s" (jsonUnquote src) line
        | _ -> printfn "%s" line
    elif r.StartsWith("\"") then printfn "%s" (jsonUnquote r)
    elif r <> "" && r <> "null" then printfn "%s" r

// One SSE data payload: JSON {source,line} like batch output, other JSON
// objects skipped, non-JSON printed raw.
let paasPrintEvent (payload: string) =
    let p = payload.Trim()
    if p.StartsWith("{") && p.EndsWith("}") then
        if (jsonTopRaw p "line").IsSome then paasPrintEntry p
    else printfn "%s" payload

// SSE follow loop: fresh HMAC per connection, reconnect with since / since_id,
// backoff 2s doubling to 30s (reset after a connection that lived > 30s).
let paasLogsStream (source: string) (path: string) (grep: string option) (level: string option) (publicKey: string) (secretKey: string) (cursorPath: string option) =
    eprintfn "Streaming %s logs... (Ctrl+C to stop)" source
    Console.CancelKeyPress.Add(fun _ -> paasCursorWrite cursorPath)
    let mutable delay = 2
    let mutable lastRecv : DateTime option = None
    let mutable lastId : string option = None
    let mutable reconnect = false
    let mutable result : int option = None
    while result.IsNone do
        let since =
            match lastRecv with
            | Some lr when reconnect -> Some (sprintf "%ds" (max 10 (int (DateTime.UtcNow - lr).TotalSeconds + 5)))
            | _ -> None
        let sinceId = if reconnect then lastId else None
        let started = DateTime.UtcNow
        let mutable status = 0
        let mutable errBody = ""
        let mutable retryAfter = ""
        try
            // Fresh HMAC headers each connection (timestamps expire); 30s connect/headers, 120s idle read
            let request = portalRequest path (paasLogsQuery None since grep level sinceId) publicKey secretKey true 30000 120000
            match sinceId with
            | Some id -> request.Headers.["Last-Event-ID"] <- id
            | None -> ()
            use response = request.GetResponse() :?> HttpWebResponse
            status <- int response.StatusCode
            if status = 200 then
                use reader = new StreamReader(response.GetResponseStream(), UTF8Encoding(false))
                let mutable fin = false
                while not fin do
                    let line = reader.ReadLine()
                    if isNull line then fin <- true
                    elif line.StartsWith("id:") then
                        let id = line.Substring(3).Trim()
                        if id <> "" then lastId <- Some id
                    elif line.StartsWith("data:") then
                        let rawPayload = line.Substring(5)
                        let payload = if rawPayload.StartsWith(" ") then rawPayload.Substring(1) else rawPayload
                        if payload <> ":keepalive" then
                            lastRecv <- Some DateTime.UtcNow
                            paasPrintEvent payload
                paasCursorWrite cursorPath
            else
                retryAfter <- match response.Headers.["Retry-After"] with | null -> "" | h -> h
                use reader = new StreamReader(response.GetResponseStream(), UTF8Encoding(false))
                errBody <- reader.ReadToEnd()
        with
        | :? WebException as ex ->
            let (code, body, ra) = webErrorDetails ex
            if code > 0 then
                status <- code
                errBody <- body
                retryAfter <- ra
            elif status = 200 then
                paasCursorWrite cursorPath
        | _ ->
            // Dropped connection, connect / header timeout or idle timeout: reconnect
            if status = 200 then paasCursorWrite cursorPath
        if (DateTime.UtcNow - started).TotalSeconds > 30.0 then delay <- 2
        if status = 200 || status = 0 || status = 429 || status >= 500 then
            System.Threading.Thread.Sleep(delay * 1000)
            delay <- min (delay * 2) 30
            reconnect <- true
        else
            paasHttpError status errBody retryAfter
            result <- Some 1
    defaultArg result 1

let paasLogsHelp = """Usage: un paas logs [options] [SOURCE]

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

Requires a partner API key with log access enabled."""

let paasUsage () =
    eprintfn "Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs"

let parseAccountIndex (raw: string) : int option =
    if String.IsNullOrEmpty(raw) || not (Seq.forall (fun c -> c >= '0' && c <= '9') raw) then
        None
    else
        match Int32.TryParse(raw) with
        | true, n when n >= 0 -> Some n
        | _ -> None

// un paas logs [options]: batch fetch (cursor-aware) or SSE follow; returns exit code.
let cmdPaasWithAccount (preAccount: int option) (rest: string[]) =
    if rest.Length = 0 then
        paasUsage ()
        1
    elif rest.[0] <> "logs" then
        eprintfn "Error: Unknown paas command '%s'" rest.[0]
        paasUsage ()
        1
    else
        let mutable source = "all"
        let mutable since : string option = None
        let mutable grep : string option = None
        let mutable level : string option = None
        let mutable cliPk : string option = None
        let mutable cliSk : string option = None
        let mutable cursorFile : string option = None
        let mutable account : int option = preAccount
        let mutable lines = 100
        let mutable follow = false
        let mutable json = false
        let mutable help = false
        let mutable errMsg : string option = None
        let mutable i = 1
        while i < rest.Length && errMsg.IsNone do
            let a = rest.[i]
            let hasNext = i + 1 < rest.Length
            match a with
            | "-p" when hasNext -> i <- i + 1; cliPk <- Some rest.[i]
            | "-k" when hasNext -> i <- i + 1; cliSk <- Some rest.[i]
            | "--account" ->
                if not hasNext then
                    errMsg <- Some "Error: --account requires a non-negative integer argument"
                else
                    i <- i + 1
                    match parseAccountIndex rest.[i] with
                    | Some n -> account <- Some n
                    | None -> errMsg <- Some "Error: --account requires a non-negative integer argument"
            | _ when a.StartsWith("--account=") ->
                match parseAccountIndex (a.Substring("--account=".Length)) with
                | Some n -> account <- Some n
                | None -> errMsg <- Some "Error: --account requires a non-negative integer argument"
            | "--source" when hasNext -> i <- i + 1; source <- rest.[i]
            | "--all" -> source <- "all"
            | "--api" -> source <- "api"
            | "--portal" -> source <- "portal"
            | "--pool" when hasNext -> i <- i + 1; source <- "pool/" + rest.[i]
            | "--lines" | "-n" when hasNext ->
                i <- i + 1
                lines <- (match Int32.TryParse(rest.[i]) with | true, n -> max 1 (min 10000 n) | _ -> 1)
            | "--since" when hasNext -> i <- i + 1; since <- Some rest.[i]
            | "--grep" when hasNext -> i <- i + 1; grep <- Some rest.[i]
            | "--level" | "-l" when hasNext -> i <- i + 1; level <- Some rest.[i]
            | "--cursor-file" when hasNext -> i <- i + 1; cursorFile <- Some rest.[i]
            | _ when a.StartsWith("--cursor-file=") ->
                cursorFile <- Some (a.Substring("--cursor-file=".Length)) // empty -> default
            | "--follow" | "-f" -> follow <- true
            | "--json" -> json <- true
            | "-h" | "--help" -> help <- true
            | _ when not (a.StartsWith("-")) -> source <- a // bare positional source: paas logs api
            | _ -> ()
            i <- i + 1
        if errMsg.IsSome then
            eprintfn "%s%s%s" red errMsg.Value reset
            1
        elif help then
            eprintfn "%s" paasLogsHelp
            0
        else
            match (try Ok (logsPath source follow) with ex -> Error ex.Message) with
            | Error msg ->
                eprintfn "Error: %s" msg
                1
            | Ok path ->
                let (pk, sk) =
                    match cliPk, cliSk with
                    | Some p, Some k -> (p, k)
                    | _ ->
                        let (p0, k0) = getApiKeys None account
                        (defaultArg cliPk p0, defaultArg cliSk k0)
                if String.IsNullOrEmpty(pk) || String.IsNullOrEmpty(sk) then
                    eprintfn "Error: paas logs needs HMAC keys (UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY, -p/-k, or accounts.csv)"
                    1
                else
                    let cursorPath = paasCursorPath cursorFile
                    if follow then
                        paasLogsStream source path grep level pk sk cursorPath
                    else
                        let window =
                            match since with
                            | Some w -> w
                            | None -> defaultArg (paasCursorRead cursorPath) "5m"
                        let query = paasLogsQuery (Some lines) (Some window) grep level None
                        match (try Ok (portalGet path query pk sk) with ex -> Error ex.Message) with
                        | Error msg ->
                            eprintfn "Error: Network error fetching logs: %s" msg
                            1
                        | Ok (status, body, retryAfter) when status <> 200 ->
                            paasHttpError status body retryAfter
                            1
                        | Ok (_, body, _) ->
                            paasCursorWrite cursorPath
                            if json then
                                printfn "%s" body
                                0
                            else
                                match jsonTopRaw body "lines" with
                                | Some raw when raw.StartsWith("[") ->
                                    for item in jsonArrayItems raw do paasPrintEntry item
                                    0
                                | _ ->
                                    eprintfn "Error: Invalid response format"
                                    1

let cmdPaas (rest: string[]) = cmdPaasWithAccount None rest

let cmdLanguages (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex

    // Try to load from cache first
    let cachedResponse = loadLanguagesCache ()
    let response =
        match cachedResponse with
        | Some cached -> cached
        | None ->
            // Fetch from API and cache the result
            let result = apiRequest "/languages" "GET" None publicKey secretKey
            // Extract the languages array as a string for caching
            match result.TryFind "languages" with
            | Some langs ->
                let langStr = langs.ToString()
                let languagesJson =
                    if langStr.StartsWith("[") && langStr.EndsWith("]") then
                        langStr
                    else
                        sprintf "[\"%s\"]" langStr
                saveLanguagesCache languagesJson
            | None -> ()
            // Return the result as a formatted string
            sprintf "{\"languages\":%s}" (match result.TryFind "languages" with | Some l -> l.ToString() | None -> "[]")

    // Parse the response (either from cache or fresh)
    let langStr =
        match extractJsonValue response "languages" with
        | Some l -> l
        | None ->
            // Try to find the array directly
            let start = response.IndexOf("[")
            let endIdx = response.LastIndexOf("]")
            if start >= 0 && endIdx > start then
                response.Substring(start, endIdx - start + 1)
            else
                "[]"

    let languages =
        if langStr.StartsWith("[") && langStr.EndsWith("]") then
            langStr.Substring(1, langStr.Length - 2).Split(',')
            |> Array.map (fun s -> s.Trim().Trim('"'))
            |> Array.filter (fun s -> not (String.IsNullOrEmpty(s)))
        else
            [| langStr |]

    if args.LanguagesJson then
        // Output as JSON array
        let jsonArray = sprintf "[%s]" (languages |> Array.map (sprintf "\"%s\"") |> String.concat ",")
        printfn "%s" jsonArray
    else
        // Output one language per line
        for lang in languages do
            printfn "%s" lang

let cmdImage (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex

    if args.ImageList then
        let result = apiRequest "/images" "GET" None publicKey secretKey
        printfn "%s" (toJson (box result))
    elif args.ImageFilter.IsSome then
        let raw = apiRequestRaw (sprintf "/images/%s" (validatePathId args.ImageFilter.Value)) "GET" None publicKey secretKey
        printfn "%s" raw
    elif args.ImageGrant.IsSome || args.ImageRevoke.IsSome then
        let action = if args.ImageGrant.IsSome then "grant" else "revoke"
        let imageId = if args.ImageGrant.IsSome then args.ImageGrant.Value else args.ImageRevoke.Value
        let payload = [("api_key", box args.ImageAccessKey.Value)]
        apiRequest (sprintf "/images/%s/%s" (validatePathId imageId) action) "POST" (Some payload) publicKey secretKey |> ignore
        printfn "%sAccess %s for image %s%s" green (if action = "grant" then "granted" else "revoked") imageId reset
    elif args.ImageTrusted.IsSome then
        let raw = apiRequestRaw (sprintf "/images/%s/trusted" (validatePathId args.ImageTrusted.Value)) "GET" None publicKey secretKey
        let keys =
            match jsonTopRaw raw "trusted_keys" with
            | Some k -> k
            | None -> defaultArg (jsonTopRaw raw "trusted") "[]"
        printfn "%s" keys
    elif args.ImageTransfer.IsSome then
        let payload = [("to_api_key", box args.ImageAccessKey.Value)]
        apiRequestWithSudo (sprintf "/images/%s/transfer" (validatePathId args.ImageTransfer.Value)) "POST" (Some payload) publicKey secretKey |> ignore
        printfn "%sImage %s transferred%s" green args.ImageTransfer.Value reset
    elif args.ImageInfo.IsSome then
        let result = apiRequest (sprintf "/images/%s" (validatePathId args.ImageInfo.Value)) "GET" None publicKey secretKey
        printfn "%s" (toJson (box result))
    elif args.ImageDelete.IsSome then
        let result = apiRequestWithSudo (sprintf "/images/%s" (validatePathId args.ImageDelete.Value)) "DELETE" None publicKey secretKey
        printfn "%sImage deleted: %s%s" green args.ImageDelete.Value reset
    elif args.ImageLock.IsSome then
        let result = apiRequest (sprintf "/images/%s/lock" (validatePathId args.ImageLock.Value)) "POST" None publicKey secretKey
        printfn "%sImage locked: %s%s" green args.ImageLock.Value reset
    elif args.ImageUnlock.IsSome then
        let result = apiRequestWithSudo (sprintf "/images/%s/unlock" (validatePathId args.ImageUnlock.Value)) "POST" None publicKey secretKey
        printfn "%sImage unlocked: %s%s" green args.ImageUnlock.Value reset
    elif args.ImagePublish.IsSome then
        if args.ImageSourceType.IsNone then
            eprintfn "%sError: --source-type required (service or snapshot)%s" red reset
            exit 1
        let mutable payload = [("source_type", box args.ImageSourceType.Value); ("source_id", box args.ImagePublish.Value)]
        if args.ImageName.IsSome then
            payload <- payload @ [("name", box args.ImageName.Value)]
        if args.ImageDescription.IsSome then
            payload <- payload @ [("description", box args.ImageDescription.Value)]
        let result = apiRequest "/images" "POST" (Some payload) publicKey secretKey
        printfn "%sImage published%s" green reset
        printfn "%s" (toJson (box result))
    elif args.ImageVisibility.IsSome then
        if args.ImageVisibilityMode.IsNone then
            eprintfn "%sError: --visibility requires MODE (private, unlisted, or public)%s" red reset
            exit 1
        let payload = [("visibility", box args.ImageVisibilityMode.Value)]
        let result = apiRequest (sprintf "/images/%s/visibility" (validatePathId args.ImageVisibility.Value)) "POST" (Some payload) publicKey secretKey
        printfn "%sImage visibility set to %s%s" green args.ImageVisibilityMode.Value reset
    elif args.ImageSpawn.IsSome then
        let mutable payload = []
        if args.ImageName.IsSome then
            payload <- payload @ [("name", box args.ImageName.Value)]
        if args.ImagePorts.IsSome then
            let ports = parsePorts args.ImagePorts.Value
            payload <- payload @ [("ports", box ports)]
        let result = apiRequest (sprintf "/images/%s/spawn" (validatePathId args.ImageSpawn.Value)) "POST" (Some payload) publicKey secretKey
        printfn "%sService spawned from image%s" green reset
        printfn "%s" (toJson (box result))
    elif args.ImageClone.IsSome then
        let mutable payload = []
        if args.ImageName.IsSome then
            payload <- payload @ [("name", box args.ImageName.Value)]
        let result = apiRequest (sprintf "/images/%s/clone" (validatePathId args.ImageClone.Value)) "POST" (Some payload) publicKey secretKey
        printfn "%sImage cloned%s" green reset
        printfn "%s" (toJson (box result))
    else
        eprintfn "%sError: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --owned, --shared, --public, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY%s" red reset
        exit 1

let cmdSnapshot (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex

    if args.SnapshotList then
        let result = apiRequest "/snapshots" "GET" None publicKey secretKey
        printfn "%s" (toJson (box result))
    elif args.SnapshotInfo.IsSome then
        let result = apiRequest (sprintf "/snapshots/%s" (validatePathId args.SnapshotInfo.Value)) "GET" None publicKey secretKey
        printfn "%s" (toJson (box result))
    elif args.SnapshotDelete.IsSome then
        let result = apiRequestWithSudo (sprintf "/snapshots/%s" (validatePathId args.SnapshotDelete.Value)) "DELETE" None publicKey secretKey
        printfn "%sSnapshot deleted: %s%s" green args.SnapshotDelete.Value reset
    elif args.SnapshotLock.IsSome then
        let result = apiRequest (sprintf "/snapshots/%s/lock" (validatePathId args.SnapshotLock.Value)) "POST" None publicKey secretKey
        printfn "%sSnapshot locked: %s%s" green args.SnapshotLock.Value reset
    elif args.SnapshotUnlock.IsSome then
        let result = apiRequestWithSudo (sprintf "/snapshots/%s/unlock" (validatePathId args.SnapshotUnlock.Value)) "POST" None publicKey secretKey
        printfn "%sSnapshot unlocked: %s%s" green args.SnapshotUnlock.Value reset
    elif args.SnapshotRestore.IsSome then
        let result = apiRequest (sprintf "/snapshots/%s/restore" (validatePathId args.SnapshotRestore.Value)) "POST" None publicKey secretKey
        printfn "%sSnapshot restored: %s%s" green args.SnapshotRestore.Value reset
        printfn "%s" (toJson (box result))
    elif args.SnapshotClone.IsSome then
        if args.SnapshotType.IsNone then
            eprintfn "%sError: --type required (session or service)%s" red reset
            exit 1
        let mutable payload = [("type", box args.SnapshotType.Value)]
        if args.SnapshotName.IsSome then
            payload <- payload @ [("name", box args.SnapshotName.Value)]
        if args.SnapshotShell.IsSome then
            payload <- payload @ [("shell", box args.SnapshotShell.Value)]
        if args.SnapshotPorts.IsSome then
            let ports = parsePorts args.SnapshotPorts.Value
            payload <- payload @ [("ports", box ports)]
        let result = apiRequest (sprintf "/snapshots/%s/clone" (validatePathId args.SnapshotClone.Value)) "POST" (Some payload) publicKey secretKey
        printfn "%sCreated from snapshot%s" green reset
        printfn "%s" (toJson (box result))
    else
        eprintfn "%sError: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --restore ID, or --clone ID --type TYPE%s" red reset
        exit 1

let private cmdServiceFork (args: Args) =
    let sid = validatePathId args.ServiceFork.Value
    let forkPorts =
        match args.ServicePorts with
        | Some raw -> Some (parsePorts raw |> Array.map (fun x -> unbox<int> x) |> Array.toList)
        | None -> None
    let forkVcpu = if args.Vcpu > 0 then Some args.Vcpu else None
    let forkNetwork =
        match args.Network with
        | Some net ->
            if net <> "zerotrust" && net <> "semitrusted" then
                eprintfn "%sError: --network must be zerotrust or semitrusted%s" red reset
                exit 1
            Some net
        | None -> None
    let forkStart = if args.ServiceNoStart then Some false else None
    let payload = buildServiceForkPayload args.ServiceName forkPorts forkVcpu forkNetwork forkStart
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex
    if args.ServiceJson then
        let raw = apiRequestRaw (sprintf "/services/%s/fork" sid) "POST" (Some payload) publicKey secretKey
        printfn "%s" raw
    else
        let result = serviceFork sid args.ServiceName forkPorts forkVcpu forkNetwork forkStart publicKey secretKey
        let newId = defaultArg (firstOf result ["service_id"; "id"]) "N/A"
        printfn "%sService forked: %s%s" green newId reset
        match firstOf result ["name"] with | Some n -> printfn "Name: %s" n | None -> ()
        match firstOf result ["forked_from"] with | Some f -> printfn "Forked from: %s" f | None -> ()
        match firstOf result ["status"] with | Some s -> printfn "Status: %s" s | None -> ()
        match firstOf result ["url"] with | Some u -> printfn "URL: %s" u | None -> ()

let private printServiceCronSummary (heading: string) (result: Map<string, obj>) =
    printfn "%s%s%s" green heading reset
    match firstOf result ["service_id"; "id"] with | Some sid -> printfn "Service ID: %s" sid | None -> ()
    match firstOf result ["next_run"] with | Some nr -> printfn "Next run: %s" nr | None -> ()
    match firstOf result ["unattended_runs"] with | Some ur -> printfn "Unattended runs: %s" ur | None -> ()
    match firstOf result ["max_unattended"] with | Some mu -> printfn "Max unattended: %s" mu | None -> ()
    match firstOf result ["paused"] with | Some p -> printfn "Paused: %s" p | None -> ()
    match firstOf result ["status"] with | Some s -> printfn "Status: %s" s | None -> ()
    match firstOf result ["message"] with | Some m -> printfn "Message: %s" m | None -> ()

let private cmdServiceCron (args: Args) (parsedMaxUnattended: int option) =
    let targetId =
        match args.ServiceCron, args.ServiceCronSet, args.ServiceCronSync, args.ServiceCronClear with
        | Some id, _, _, _ -> id
        | _, Some id, _, _ -> id
        | _, _, Some id, _ -> id
        | _, _, _, Some id -> id
        | _ -> ""
    let sid =
        try validatePathId targetId
        with ex ->
            eprintfn "%sError: %s%s" red ex.Message reset
            exit 1
    let setPayload =
        if args.ServiceCronSet.IsSome then
            try
                Some (buildServiceCronSetPayload (defaultArg args.ServiceCronSchedule "") (defaultArg args.ServiceCronCommand "") parsedMaxUnattended)
            with ex ->
                eprintfn "%sError: %s%s" red ex.Message reset
                exit 1
        else None
    let syncPayload =
        if args.ServiceCronSync.IsSome then
            try
                Some (buildServiceCronSyncPayload parsedMaxUnattended)
            with ex ->
                eprintfn "%sError: %s%s" red ex.Message reset
                exit 1
        else None
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex
    if args.ServiceCron.IsSome then
        if args.ServiceJson then
            let raw = apiRequestRaw (sprintf "/services/%s/cron" sid) "GET" None publicKey secretKey
            printfn "%s" raw
        else
            let result = serviceCronGet sid publicKey secretKey
            printServiceCronSummary "Service cron" result
    elif args.ServiceCronSet.IsSome then
        if args.ServiceJson then
            let raw = apiRequestRaw (sprintf "/services/%s/cron" sid) "PUT" setPayload publicKey secretKey
            printfn "%s" raw
        else
            let result = serviceCronSet sid (defaultArg args.ServiceCronSchedule "") (defaultArg args.ServiceCronCommand "") parsedMaxUnattended publicKey secretKey
            printServiceCronSummary "Service cron updated" result
    elif args.ServiceCronSync.IsSome then
        if args.ServiceJson then
            let raw = apiRequestRaw (sprintf "/services/%s/cron" sid) "PUT" syncPayload publicKey secretKey
            printfn "%s" raw
        else
            let result = serviceCronSync sid parsedMaxUnattended publicKey secretKey
            printServiceCronSummary "Service cron synced" result
    else
        if args.ServiceJson then
            let raw = apiRequestRaw (sprintf "/services/%s/cron" sid) "DELETE" None publicKey secretKey
            printfn "%s" raw
        else
            let result = serviceCronClear sid publicKey secretKey
            printServiceCronSummary "Service cron cleared" result

let private cmdServiceActions (args: Args) =
    let (publicKey, secretKey) = getApiKeys args.ApiKey args.AccountIndex

    // Handle env subcommand
    if args.EnvAction.IsSome then
        cmdServiceEnv args publicKey secretKey
    elif args.ServiceSnapshot.IsSome then
        let mutable payload = []
        if args.ServiceSnapshotName.IsSome then
            payload <- payload @ [("name", box args.ServiceSnapshotName.Value)]
        if args.ServiceHot then
            payload <- payload @ [("hot", box true)]
        let result = apiRequest (sprintf "/services/%s/snapshot" (validatePathId args.ServiceSnapshot.Value)) "POST" (Some payload) publicKey secretKey
        printfn "%sSnapshot created%s" green reset
        printfn "%s" (toJson (box result))
    elif args.ServiceRestore.IsSome then
        // --restore takes snapshot ID directly, calls /snapshots/:id/restore
        let result = apiRequest (sprintf "/snapshots/%s/restore" (validatePathId args.ServiceRestore.Value)) "POST" None publicKey secretKey
        printfn "%sService restored from snapshot%s" green reset
        printfn "%s" (toJson (box result))
    elif args.ServiceList then
        let text = apiRequestText "/services" "GET" "" publicKey secretKey
        let services = jsonListItems text "services"
        if List.isEmpty services then
            printfn "No services"
        else
            printfn "%-20s %-15s %-10s %-15s %s" "ID" "Name" "Status" "Ports" "Domains"
            for s in services do
                let f k = defaultArg (jsonTopText s k) "N/A"
                let joined k =
                    match jsonTopRaw s k with
                    | Some raw -> jsonArrayItems raw |> List.map jsonUnquote |> String.concat ","
                    | None -> ""
                let status = defaultArg (jsonTopText s "status" |> Option.orElse (jsonTopText s "state")) "N/A"
                printfn "%-20s %-15s %-10s %-15s %s" (f "id") (f "name") status (joined "ports") (joined "domains")
    elif args.ServiceInfo.IsSome then
        let result = apiRequest (sprintf "/services/%s" (validatePathId args.ServiceInfo.Value)) "GET" None publicKey secretKey
        printfn "%s" (toJson (box result))
    elif args.ServiceLogs.IsSome then
        let result = apiRequest (sprintf "/services/%s/logs?all=true" (validatePathId args.ServiceLogs.Value)) "GET" None publicKey secretKey
        match result.TryFind "log" with
        | Some logs -> printfn "%s" (logs.ToString())
        | None ->
            match result.TryFind "logs" with
            | Some logs -> printfn "%s" (logs.ToString())
            | None -> ()
    elif args.ServiceTail.IsSome then
        let result = apiRequest (sprintf "/services/%s/logs" (validatePathId args.ServiceTail.Value)) "GET" None publicKey secretKey
        match result.TryFind "log" with
        | Some logs -> printfn "%s" (logs.ToString())
        | None ->
            match result.TryFind "logs" with
            | Some logs -> printfn "%s" (logs.ToString())
            | None -> ()
    elif args.ServiceSleep.IsSome then
        let result = apiRequest (sprintf "/services/%s/freeze" (validatePathId args.ServiceSleep.Value)) "POST" None publicKey secretKey
        printfn "%sService frozen: %s%s" green args.ServiceSleep.Value reset
    elif args.ServiceWake.IsSome then
        let result = apiRequest (sprintf "/services/%s/unfreeze" (validatePathId args.ServiceWake.Value)) "POST" None publicKey secretKey
        printfn "%sService unfreezing: %s%s" green args.ServiceWake.Value reset
    elif args.ServiceDestroy.IsSome then
        let result = apiRequestWithSudo (sprintf "/services/%s" (validatePathId args.ServiceDestroy.Value)) "DELETE" None publicKey secretKey
        printfn "%sService destroyed: %s%s" green args.ServiceDestroy.Value reset
    elif args.ServiceLock.IsSome then
        let result = apiRequest (sprintf "/services/%s/lock" (validatePathId args.ServiceLock.Value)) "POST" None publicKey secretKey
        printfn "%sService locked: %s%s" green args.ServiceLock.Value reset
    elif args.ServiceUnlock.IsSome then
        let result = apiRequestWithSudo (sprintf "/services/%s/unlock" (validatePathId args.ServiceUnlock.Value)) "POST" None publicKey secretKey
        printfn "%sService unlocked: %s%s" green args.ServiceUnlock.Value reset
    elif args.ServiceResize.IsSome then
        if args.Vcpu <= 0 then
            eprintfn "%sError: --resize requires --vcpu N (1-8)%s" red reset
            exit 1
        let payload = [("vcpu", box args.Vcpu)]
        let result = apiRequestPatch (sprintf "/services/%s" (validatePathId args.ServiceResize.Value)) payload publicKey secretKey
        let ram = args.Vcpu * 2
        printfn "%sService resized to %d vCPU, %d GB RAM%s" green args.Vcpu ram reset
    elif args.ServiceAddDomain.IsSome || args.ServiceRemoveDomain.IsSome || args.ServiceSetDomains.IsSome then
        let (targetId, flag, action) =
            if args.ServiceAddDomain.IsSome then (args.ServiceAddDomain.Value, "--add-domain", "add")
            elif args.ServiceRemoveDomain.IsSome then (args.ServiceRemoveDomain.Value, "--remove-domain", "remove")
            else (args.ServiceSetDomains.Value, "--set-domains", "custom_domains")
        if args.ServiceDomains.IsNone then
            eprintfn "%sError: --domains required with %s%s" red flag reset
            exit 1
        let domainList =
            args.ServiceDomains.Value.Split(',')
            |> Array.map (fun d -> d.Trim())
            |> Array.filter (fun d -> d <> "")
            |> Array.toList
        if action <> "custom_domains" && domainList.IsEmpty then
            eprintfn "%sError: --domains requires at least one domain with %s%s" red flag reset
            exit 1
        let result = updateServiceDomains targetId domainList action publicKey secretKey
        printfn "%sService domains updated: %s%s" green targetId reset
        printfn "%s" (toJson (box result))
    elif args.ServiceRedeploy.IsSome then
        let mutable payload : list<string * obj> = []
        if args.ServiceBootstrap.IsSome then
            payload <- payload @ [("bootstrap", box args.ServiceBootstrap.Value)]
        if args.ServiceBootstrapFile.IsSome then
            if File.Exists(args.ServiceBootstrapFile.Value) then
                let content = File.ReadAllText(args.ServiceBootstrapFile.Value)
                payload <- payload @ [("bootstrap_content", box content)]
            else
                eprintfn "%sError: Bootstrap file not found: %s%s" red args.ServiceBootstrapFile.Value reset
                exit 1
        if args.Files.Count > 0 || args.FilePaths.Count > 0 then
            let inputFiles = buildInputFiles args.Files args.FilePaths
            payload <- payload @ [("input_files", box inputFiles)]
        let result = apiRequest (sprintf "/services/%s/redeploy" (validatePathId args.ServiceRedeploy.Value)) "POST" (Some payload) publicKey secretKey
        printfn "%sService redeployed: %s%s" green args.ServiceRedeploy.Value reset
        printfn "%s" (toJson (box result))
    elif args.ServiceSetUnfreezeOnDemand.IsSome then
        let rawVal =
            match args.ServiceUnfreezeOnDemandValue with
            | Some v -> v
            | None ->
                eprintfn "%sError: --set-unfreeze-on-demand requires ID and true|false%s" red reset
                exit 1
        let enabled =
            match rawVal.ToLowerInvariant() with
            | "true" | "1" -> true
            | "false" | "0" -> false
            | _ ->
                eprintfn "%sError: --set-unfreeze-on-demand requires true|false (or 1|0), got: %s%s" red rawVal reset
                exit 1
        let payload = [("unfreeze_on_demand", box enabled)]
        let result = apiRequestPatch (sprintf "/services/%s" (validatePathId args.ServiceSetUnfreezeOnDemand.Value)) payload publicKey secretKey
        printfn "%sService unfreeze_on_demand set to %b: %s%s" green enabled args.ServiceSetUnfreezeOnDemand.Value reset
    elif args.ServiceSetShowFreezePage.IsSome then
        let enabled = defaultArg args.ServiceShowFreezePageValue true
        let payload = [("show_freeze_page", box enabled)]
        let _ = apiRequestPatch (sprintf "/services/%s" (validatePathId args.ServiceSetShowFreezePage.Value)) payload publicKey secretKey
        printfn "%sService show_freeze_page set to %b: %s%s" green enabled args.ServiceSetShowFreezePage.Value reset
    elif args.ServiceExecute.IsSome then
        if args.ServiceCommand.IsNone then
            eprintfn "%sError: --execute requires --command CMD%s" red reset
            exit 1
        let payload = [("command", box args.ServiceCommand.Value)]
        let result = apiRequest (sprintf "/services/%s/execute" (validatePathId args.ServiceExecute.Value)) "POST" (Some payload) publicKey secretKey
        let result = awaitServiceExecJob result publicKey secretKey
        match result.TryFind "stdout" with
        | Some stdout when not (String.IsNullOrEmpty(stdout.ToString())) ->
            printf "%s%s%s" blue (stdout.ToString()) reset
        | _ -> ()
        match result.TryFind "stderr" with
        | Some stderr when not (String.IsNullOrEmpty(stderr.ToString())) ->
            eprintf "%s%s%s" red (stderr.ToString()) reset
        | _ -> ()
        let svcExitCode =
            match result.TryFind "exit_code" with
            | Some ec when not (isNull ec) ->
                match Double.TryParse(ec.ToString(), System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture) with
                | true, v -> int v
                | _ -> 0
            | _ -> 0
        // failed / timeout / cancelled is never a success, whatever exit_code says
        let svcExitCode =
            match firstOf result ["status"] with
            | Some st when svcExitCode = 0 && (st = "failed" || st = "timeout" || st = "cancelled") -> 1
            | _ -> svcExitCode
        if svcExitCode <> 0 then
            // clamp into 1..255: a negative / >255 code must never wrap to 0
            let finalExit = if svcExitCode >= 1 && svcExitCode <= 255 then svcExitCode else 1
            exit finalExit
    elif args.ServiceDumpBootstrap.IsSome then
        eprintfn "Fetching bootstrap script from %s..." args.ServiceDumpBootstrap.Value
        let payload = [("command", box "cat /tmp/bootstrap.sh")]
        let result = apiRequest (sprintf "/services/%s/execute" (validatePathId args.ServiceDumpBootstrap.Value)) "POST" (Some payload) publicKey secretKey
        let result = awaitServiceExecJob result publicKey secretKey

        match result.TryFind "stdout" with
        | Some bootstrap when not (String.IsNullOrEmpty(bootstrap.ToString())) ->
            let bootstrapText = bootstrap.ToString()
            if args.ServiceDumpFile.IsSome then
                try
                    // bootstrap scripts are meant to be run: owner-only rwx (0700),
                    // set on our temp before our rename (no post-rename chmod window)
                    writePrivateFileMode args.ServiceDumpFile.Value bootstrapText "700"
                    printfn "Bootstrap saved to %s" args.ServiceDumpFile.Value
                with ex ->
                    eprintfn "%sError: Could not write to %s: %s%s" red args.ServiceDumpFile.Value ex.Message reset
                    exit 1
            else
                printf "%s" bootstrapText
        | _ ->
            eprintfn "%sError: Failed to fetch bootstrap (service not running or no bootstrap file)%s" red reset
            exit 1
    elif args.ServiceName.IsSome then
        let mutable payload = [("name", box args.ServiceName.Value)]
        if args.ServicePorts.IsSome then
            let ports = parsePorts args.ServicePorts.Value
            payload <- payload @ [("ports", box (ResizeArray<obj>(ports)))]
        if args.ServiceDomains.IsSome then
            // --domains a.com,b.com -> "custom_domains": ["a.com", "b.com"]
            let domains =
                args.ServiceDomains.Value.Split(',')
                |> Array.map (fun d -> d.Trim())
                |> Array.filter (fun d -> d <> "")
                |> Array.map box
            if domains.Length > 0 then
                payload <- payload @ [("custom_domains", box (ResizeArray<obj>(domains)))]
        if args.ServiceType.IsSome then
            payload <- payload @ [("service_type", box args.ServiceType.Value)]
        if args.ServiceBootstrap.IsSome then
            payload <- payload @ [("bootstrap", box args.ServiceBootstrap.Value)]
        if args.ServiceBootstrapFile.IsSome then
            if File.Exists(args.ServiceBootstrapFile.Value) then
                let content = File.ReadAllText(args.ServiceBootstrapFile.Value)
                payload <- payload @ [("bootstrap_content", box content)]
            else
                eprintfn "%sError: Bootstrap file not found: %s%s" red args.ServiceBootstrapFile.Value reset
                exit 1
        if args.Files.Count > 0 || args.FilePaths.Count > 0 then
            let inputFiles = buildInputFiles args.Files args.FilePaths
            payload <- payload @ [("input_files", box inputFiles)]
        if args.Network.IsSome then
            payload <- payload @ [("network_mode", box args.Network.Value)]
        if args.Os.IsSome then
            payload <- payload @ [("os", box args.Os.Value)]
        if args.Vcpu > 0 then
            payload <- payload @ [("vcpu", box args.Vcpu)]
        if args.ServiceUnfreezeOnDemand then
            payload <- payload @ [("unfreeze_on_demand", box true)]

        let result = apiRequest "/services" "POST" (Some payload) publicKey secretKey
        let serviceId = firstOf result ["service_id"; "id"]
        match serviceId with
        | Some id -> printfn "%sService created: %s%s" green id reset
        | None -> printfn "%sService created%s" green reset
        match result.TryFind "name" with
        | Some name -> printfn "Name: %s" (name.ToString())
        | None -> ()
        match result.TryFind "url" with
        | Some url -> printfn "URL: %s" (url.ToString())
        | None -> ()

        // Auto-set vault if env vars were provided
        match serviceId with
        | Some id when args.Env.Count > 0 || args.EnvFile.IsSome ->
            let envContent = buildEnvContent args.Env args.EnvFile
            if not (String.IsNullOrEmpty(envContent)) then
                if serviceEnvSet id envContent publicKey secretKey then
                    printfn "%sVault configured with environment variables%s" green reset
                else
                    eprintfn "%sWarning: Failed to set vault%s" yellow reset
        | _ -> ()
    else
        eprintfn "%sError: Specify --name to create a service, or use --list, --info, etc.%s" red reset
        exit 1

let cmdService (args: Args) =
    let forkCronCount =
        (if args.ServiceFork.IsSome then 1 else 0)
        + (if args.ServiceCron.IsSome then 1 else 0)
        + (if args.ServiceCronSet.IsSome then 1 else 0)
        + (if args.ServiceCronSync.IsSome then 1 else 0)
        + (if args.ServiceCronClear.IsSome then 1 else 0)
    if forkCronCount > 1 then
        eprintfn "%sError: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive%s" red reset
        exit 1
    let parsedMaxUnattended =
        match args.ServiceMaxUnattended with
        | None -> None
        | Some rawMax ->
            if args.ServiceCronSet.IsNone && args.ServiceCronSync.IsNone then
                eprintfn "%sError: --max-unattended applies only to --cron-set or --cron-sync%s" red reset
                exit 1
            let trimmed = rawMax.Trim()
            let mutable parsed = 0
            if not (Int32.TryParse(trimmed, System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, &parsed))
               || parsed < 1 || parsed > 100 then
                eprintfn "%sError: --max-unattended must be an integer between 1 and 100%s" red reset
                exit 1
            Some parsed
    if args.ServiceNoStart && args.ServiceFork.IsNone then
        eprintfn "%sError: --no-start applies to --fork%s" red reset
        exit 1
    if args.ServiceCron.IsSome || args.ServiceCronSet.IsSome || args.ServiceCronSync.IsSome || args.ServiceCronClear.IsSome then
        cmdServiceCron args parsedMaxUnattended
    elif args.ServiceFork.IsSome then
        cmdServiceFork args
    else
        cmdServiceActions args

/// Validate a target OS name case-insensitively and return its canonical
/// form, "linux" or "freebsd". Anything else (including "") fails.
let normalizeOs (os: string) =
    match (if isNull os then "" else os.ToLowerInvariant()) with
    | "linux" -> "linux"
    | "freebsd" -> "freebsd"
    | _ when String.IsNullOrEmpty(os) -> raise (ArgumentException("--os requires a value: linux or freebsd"))
    | _ -> raise (ArgumentException(sprintf "invalid --os '%s' (expected linux or freebsd)" os))

let parseArgs (argv: string[]) =
    let args = {
        Command = None
        SourceFile = None
        ApiKey = None
        AccountIndex = None
        Network = None
        Os = None
        Vcpu = 0
        Env = ResizeArray<string>()
        Files = ResizeArray<string>()
        FilePaths = ResizeArray<string>()
        Artifacts = false
        OutputDir = None
        SessionList = false
        SessionShell = None
        SessionKill = None
        SessionBoost = None
        SessionUnboost = None
        SessionExecute = None
        SessionCommand = None
        SessionSnapshot = None
        SessionRestore = None
        SessionFrom = None
        SessionSnapshotName = None
        SessionHot = false
        SessionTmux = false
        SessionScreen = false
        ServiceList = false
        LanguagesJson = false
        ServiceName = None
        ServicePorts = None
        ServiceType = None
        ServiceBootstrap = None
        ServiceBootstrapFile = None
        ServiceDomains = None
        ServiceAddDomain = None
        ServiceRemoveDomain = None
        ServiceSetDomains = None
        ServiceInfo = None
        ServiceLogs = None
        ServiceTail = None
        ServiceSleep = None
        ServiceWake = None
        ServiceDestroy = None
        ServiceLock = None
        ServiceUnlock = None
        ServiceExecute = None
        ServiceCommand = None
        ServiceDumpBootstrap = None
        ServiceDumpFile = None
        ServiceResize = None
        ServiceFork = None
        ServiceNoStart = false
        ServiceCron = None
        ServiceCronSet = None
        ServiceCronSchedule = None
        ServiceCronCommand = None
        ServiceCronSync = None
        ServiceCronClear = None
        ServiceMaxUnattended = None
        ServiceJson = false
        ServiceRedeploy = None
        ServiceSetUnfreezeOnDemand = None
        ServiceUnfreezeOnDemandValue = None
        ServiceSetShowFreezePage = None
        ServiceShowFreezePageValue = None
        ServiceUnfreezeOnDemand = false
        ServiceSnapshot = None
        ServiceRestore = None
        ServiceFrom = None
        ServiceSnapshotName = None
        ServiceHot = false
        SnapshotList = false
        SnapshotInfo = None
        SnapshotDelete = None
        SnapshotLock = None
        SnapshotUnlock = None
        SnapshotRestore = None
        SnapshotClone = None
        SnapshotType = None
        SnapshotName = None
        SnapshotShell = None
        SnapshotPorts = None
        EnvFile = None
        EnvAction = None
        EnvTarget = None
        KeyBuyCredit = false
        KeyRotate = false
        KeyOtp = None
        ImageList = false
        ImageInfo = None
        ImageDelete = None
        ImageLock = None
        ImageUnlock = None
        ImagePublish = None
        ImageSourceType = None
        ImageDescription = None
        ImageVisibility = None
        ImageVisibilityMode = None
        ImageSpawn = None
        ImageClone = None
        ImageName = None
        ImagePorts = None
        ImageFilter = None
        ImageGrant = None
        ImageRevoke = None
        ImageAccessKey = None
        ImageTrusted = None
        ImageTransfer = None
    }

    let i = ref 0
    let requireArg (flag: string) =
        if i.Value + 1 >= argv.Length then
            eprintfn "%sError: %s requires a value%s" red flag reset
            exit 1
        else
            i.Value <- i.Value + 1
            argv.[i.Value]

    while i.Value < argv.Length do
        match argv.[i.Value] with
        | "session" -> args.Command <- Some "session"
        | "service" -> args.Command <- Some "service"
        | "snapshot" -> args.Command <- Some "snapshot"
        | "image" -> args.Command <- Some "image"
        | "key" -> args.Command <- Some "key"
        | "languages" -> args.Command <- Some "languages"
        | "--json" ->
            args.LanguagesJson <- true
            args.ServiceJson <- true
        | "env" when args.Command = Some "service" ->
            // Parse: service env <action> <target>
            if i.Value + 1 < argv.Length && not (argv.[i.Value + 1].StartsWith("-")) then
                i.Value <- i.Value + 1
                args.EnvAction <- Some argv.[i.Value]
                if i.Value + 1 < argv.Length && not (argv.[i.Value + 1].StartsWith("-")) then
                    i.Value <- i.Value + 1
                    args.EnvTarget <- Some argv.[i.Value]
        | ("-k" | "--api-key") as flag -> args.ApiKey <- Some (requireArg flag)
        | "--account" ->
            let raw = requireArg "--account"
            match parseAccountIndex raw with
            | Some n -> args.AccountIndex <- Some n
            | None ->
                eprintfn "%sError: --account requires a non-negative integer argument%s" red reset
                Environment.Exit(1)
        | arg when arg.StartsWith("--account=") ->
            match parseAccountIndex (arg.Substring("--account=".Length)) with
            | Some n -> args.AccountIndex <- Some n
            | None ->
                eprintfn "%sError: --account requires a non-negative integer argument%s" red reset
                Environment.Exit(1)
        | ("-n" | "--network") as flag -> args.Network <- Some (requireArg flag)
        | "--os" ->
            let raw =
                if i.Value + 1 < argv.Length then
                    i.Value <- i.Value + 1
                    argv.[i.Value]
                else
                    ""
            args.Os <- Some (normalizeOs raw)
        | arg when arg.StartsWith("--os=") -> args.Os <- Some (normalizeOs (arg.Substring(5)))
        | "-v" | "--vcpu" ->
            if i.Value + 1 < argv.Length then
                i.Value <- i.Value + 1
                let raw = argv.[i.Value]
                let isAsciiDigit (c: char) = c >= '0' && c <= '9'
                if String.IsNullOrEmpty(raw) || not (Seq.forall isAsciiDigit raw) then
                    eprintfn "%sError: --vcpu must be an integer between 1 and 8%s" red reset
                    exit 1
                match Int32.TryParse(raw) with
                | true, n when n >= 1 && n <= 8 -> args.Vcpu <- n
                | _ ->
                    eprintfn "%sError: --vcpu must be an integer between 1 and 8%s" red reset
                    exit 1
            else
                eprintfn "%sError: --vcpu requires an integer between 1 and 8%s" red reset
                exit 1
        | ("-e" | "--env") as flag -> args.Env.Add(requireArg flag)
        | "--env-file" -> args.EnvFile <- Some (requireArg "--env-file")
        | ("-f" | "--file" | "--files") as flag -> args.Files.Add(requireArg flag)
        | ("-F" | "--file-path") as flag -> args.FilePaths.Add(requireArg flag)
        | "-a" | "--artifacts" -> args.Artifacts <- true
        | ("-o" | "--output" | "--output-dir") as flag ->
            args.OutputDir <- Some (requireArg flag)
            args.Artifacts <- true
        | "-l" | "--list" ->
            match args.Command with
            | Some "session" -> args.SessionList <- true
            | Some "service" -> args.ServiceList <- true
            | Some "image" -> args.ImageList <- true
            | Some "snapshot" -> args.SnapshotList <- true
            | _ -> ()
        | ("-s" | "--shell") as flag ->
            let value = requireArg flag
            match args.Command with
            | Some "snapshot" -> args.SnapshotShell <- Some value
            | _ -> args.SessionShell <- Some value
        | "--kill" -> args.SessionKill <- Some (requireArg "--kill")
        | "--boost" ->
            if i.Value + 1 < argv.Length then
                i.Value <- i.Value + 1
                args.SessionBoost <- Some argv.[i.Value]
            else
                eprintfn "%sError: --boost requires a session ID%s" red reset
                exit 1
        | "--unboost" ->
            if i.Value + 1 < argv.Length then
                i.Value <- i.Value + 1
                args.SessionUnboost <- Some argv.[i.Value]
            else
                eprintfn "%sError: --unboost requires a session ID%s" red reset
                exit 1
        | "--snapshot" ->
            let value = requireArg "--snapshot"
            match args.Command with
            | Some "session" -> args.SessionSnapshot <- Some value
            | Some "service" -> args.ServiceSnapshot <- Some value
            | _ -> ()
        | "--restore" ->
            let value = requireArg "--restore"
            match args.Command with
            | Some "session" -> args.SessionRestore <- Some value
            | Some "service" -> args.ServiceRestore <- Some value
            | Some "snapshot" -> args.SnapshotRestore <- Some value
            | _ -> ()
        | "--from" ->
            let value = requireArg "--from"
            match args.Command with
            | Some "session" -> args.SessionFrom <- Some value
            | Some "service" -> args.ServiceFrom <- Some value
            | _ -> ()
        | "--snapshot-name" ->
            let value = requireArg "--snapshot-name"
            match args.Command with
            | Some "session" -> args.SessionSnapshotName <- Some value
            | Some "service" -> args.ServiceSnapshotName <- Some value
            | _ -> ()
        | "--hot" ->
            match args.Command with
            | Some "session" -> args.SessionHot <- true
            | Some "service" -> args.ServiceHot <- true
            | _ -> ()
        | "--tmux" -> args.SessionTmux <- true
        | "--screen" -> args.SessionScreen <- true
        | "--info" ->
            let value = requireArg "--info"
            match args.Command with
            | Some "snapshot" -> args.SnapshotInfo <- Some value
            | Some "image" -> args.ImageInfo <- Some value
            | _ -> args.ServiceInfo <- Some value
        | "--delete" ->
            let value = requireArg "--delete"
            match args.Command with
            | Some "snapshot" -> args.SnapshotDelete <- Some value
            | Some "image" -> args.ImageDelete <- Some value
            | _ -> ()
        | "--clone" ->
            let value = requireArg "--clone"
            match args.Command with
            | Some "image" -> args.ImageClone <- Some value
            | _ -> args.SnapshotClone <- Some value
        | "--type" ->
            let value = requireArg "--type"
            match args.Command with
            | Some "snapshot" -> args.SnapshotType <- Some value
            | _ -> args.ServiceType <- Some value
        | "--name" ->
            let value = requireArg "--name"
            match args.Command with
            | Some "snapshot" -> args.SnapshotName <- Some value
            | Some "image" -> args.ImageName <- Some value
            | _ -> args.ServiceName <- Some value
        | "--ports" ->
            let value = requireArg "--ports"
            match args.Command with
            | Some "snapshot" -> args.SnapshotPorts <- Some value
            | Some "image" -> args.ImagePorts <- Some value
            | _ -> args.ServicePorts <- Some value
        | "--bootstrap" -> args.ServiceBootstrap <- Some (requireArg "--bootstrap")
        | "--bootstrap-file" -> args.ServiceBootstrapFile <- Some (requireArg "--bootstrap-file")
        | "--domains" -> args.ServiceDomains <- Some (requireArg "--domains")
        | "--logs" -> args.ServiceLogs <- Some (requireArg "--logs")
        | "--tail" -> args.ServiceTail <- Some (requireArg "--tail")
        | "--freeze" -> args.ServiceSleep <- Some (requireArg "--freeze")
        | "--unfreeze" -> args.ServiceWake <- Some (requireArg "--unfreeze")
        | "--destroy" -> args.ServiceDestroy <- Some (requireArg "--destroy")
        | "--resize" -> args.ServiceResize <- Some (requireArg "--resize")
        | "--fork" ->
            if i.Value + 1 >= argv.Length || String.IsNullOrEmpty(argv.[i.Value + 1]) || argv.[i.Value + 1].StartsWith("-") then
                eprintfn "%sError: --fork requires a service ID%s" red reset
                exit 1
            i.Value <- i.Value + 1
            args.ServiceFork <- Some argv.[i.Value]
        | arg when arg.StartsWith("--fork=") ->
            let forkVal = arg.Substring("--fork=".Length)
            if String.IsNullOrEmpty(forkVal) then
                eprintfn "%sError: --fork requires a service ID%s" red reset
                exit 1
            args.ServiceFork <- Some forkVal
        | "--no-start" -> args.ServiceNoStart <- true
        | "--cron" ->
            if i.Value + 1 >= argv.Length || String.IsNullOrEmpty(argv.[i.Value + 1]) || argv.[i.Value + 1].StartsWith("-") then
                eprintfn "%sError: --cron requires a service ID%s" red reset
                exit 1
            i.Value <- i.Value + 1
            args.ServiceCron <- Some argv.[i.Value]
        | arg when arg.StartsWith("--cron=") ->
            let cronVal = arg.Substring("--cron=".Length)
            if String.IsNullOrEmpty(cronVal) then
                eprintfn "%sError: --cron requires a service ID%s" red reset
                exit 1
            args.ServiceCron <- Some cronVal
        | "--cron-set" ->
            if i.Value + 3 >= argv.Length || String.IsNullOrEmpty(argv.[i.Value + 1]) || argv.[i.Value + 1].StartsWith("-") then
                eprintfn "%sError: --cron-set requires ID, SCHEDULE, and COMMAND%s" red reset
                exit 1
            args.ServiceCronSet <- Some argv.[i.Value + 1]
            args.ServiceCronSchedule <- Some argv.[i.Value + 2]
            args.ServiceCronCommand <- Some argv.[i.Value + 3]
            i.Value <- i.Value + 3
        | "--cron-sync" ->
            if i.Value + 1 >= argv.Length || String.IsNullOrEmpty(argv.[i.Value + 1]) || argv.[i.Value + 1].StartsWith("-") then
                eprintfn "%sError: --cron-sync requires a service ID%s" red reset
                exit 1
            i.Value <- i.Value + 1
            args.ServiceCronSync <- Some argv.[i.Value]
        | arg when arg.StartsWith("--cron-sync=") ->
            let syncVal = arg.Substring("--cron-sync=".Length)
            if String.IsNullOrEmpty(syncVal) then
                eprintfn "%sError: --cron-sync requires a service ID%s" red reset
                exit 1
            args.ServiceCronSync <- Some syncVal
        | "--cron-clear" ->
            if i.Value + 1 >= argv.Length || String.IsNullOrEmpty(argv.[i.Value + 1]) || argv.[i.Value + 1].StartsWith("-") then
                eprintfn "%sError: --cron-clear requires a service ID%s" red reset
                exit 1
            i.Value <- i.Value + 1
            args.ServiceCronClear <- Some argv.[i.Value]
        | arg when arg.StartsWith("--cron-clear=") ->
            let clearVal = arg.Substring("--cron-clear=".Length)
            if String.IsNullOrEmpty(clearVal) then
                eprintfn "%sError: --cron-clear requires a service ID%s" red reset
                exit 1
            args.ServiceCronClear <- Some clearVal
        | "--max-unattended" ->
            if i.Value + 1 >= argv.Length || String.IsNullOrEmpty(argv.[i.Value + 1]) then
                eprintfn "%sError: --max-unattended requires an integer between 1 and 100%s" red reset
                exit 1
            i.Value <- i.Value + 1
            args.ServiceMaxUnattended <- Some argv.[i.Value]
        | arg when arg.StartsWith("--max-unattended=") ->
            let muVal = arg.Substring("--max-unattended=".Length)
            if String.IsNullOrEmpty(muVal) then
                eprintfn "%sError: --max-unattended requires an integer between 1 and 100%s" red reset
                exit 1
            args.ServiceMaxUnattended <- Some muVal
        | arg when arg.StartsWith("--name=") ->
            let value = arg.Substring("--name=".Length)
            match args.Command with
            | Some "snapshot" -> args.SnapshotName <- Some value
            | Some "image" -> args.ImageName <- Some value
            | _ -> args.ServiceName <- Some value
        | arg when arg.StartsWith("--ports=") ->
            let value = arg.Substring("--ports=".Length)
            match args.Command with
            | Some "snapshot" -> args.SnapshotPorts <- Some value
            | Some "image" -> args.ImagePorts <- Some value
            | _ -> args.ServicePorts <- Some value
        | arg when arg.StartsWith("--network=") ->
            args.Network <- Some (arg.Substring("--network=".Length))
        | arg when arg.StartsWith("--vcpu=") ->
            let raw = arg.Substring("--vcpu=".Length)
            let isAsciiDigit (c: char) = c >= '0' && c <= '9'
            if String.IsNullOrEmpty(raw) || not (Seq.forall isAsciiDigit raw) then
                eprintfn "%sError: --vcpu must be an integer between 1 and 8%s" red reset
                exit 1
            match Int32.TryParse(raw) with
            | true, n when n >= 1 && n <= 8 -> args.Vcpu <- n
            | _ ->
                eprintfn "%sError: --vcpu must be an integer between 1 and 8%s" red reset
                exit 1
        | "--add-domain" -> args.ServiceAddDomain <- Some (requireArg "--add-domain")
        | "--remove-domain" -> args.ServiceRemoveDomain <- Some (requireArg "--remove-domain")
        | "--set-domains" -> args.ServiceSetDomains <- Some (requireArg "--set-domains")
        | "--redeploy" -> args.ServiceRedeploy <- Some (requireArg "--redeploy")
        | "--unfreeze-on-demand" -> args.ServiceUnfreezeOnDemand <- true
        | "--set-unfreeze-on-demand" ->
            if i.Value + 2 >= argv.Length then
                eprintfn "%sError: --set-unfreeze-on-demand requires ID and true|false%s" red reset
                exit 1
            args.ServiceSetUnfreezeOnDemand <- Some argv.[i.Value + 1]
            args.ServiceUnfreezeOnDemandValue <- Some argv.[i.Value + 2]
            i.Value <- i.Value + 2
        | "--show-freeze-page" | "--no-show-freeze-page" | "--auto-unfreeze" | "--no-auto-unfreeze" as flag ->
            if i.Value + 1 >= argv.Length || String.IsNullOrEmpty(argv.[i.Value + 1]) then
                eprintfn "%sError: %s requires a service ID%s" red flag reset
                exit 1
            i.Value <- i.Value + 1
            let svcId = argv.[i.Value]
            match flag with
            | "--show-freeze-page" ->
                args.ServiceSetShowFreezePage <- Some svcId
                args.ServiceShowFreezePageValue <- Some true
            | "--no-show-freeze-page" ->
                args.ServiceSetShowFreezePage <- Some svcId
                args.ServiceShowFreezePageValue <- Some false
            | "--auto-unfreeze" ->
                args.ServiceSetUnfreezeOnDemand <- Some svcId
                args.ServiceUnfreezeOnDemandValue <- Some "true"
            | _ ->
                args.ServiceSetUnfreezeOnDemand <- Some svcId
                args.ServiceUnfreezeOnDemandValue <- Some "false"
        | "--execute" ->
            let id = requireArg "--execute"
            match args.Command with
            | Some "session" ->
                if id = "--command" then
                    eprintfn "%sError: --execute requires ID and CMD%s" red reset
                    exit 1
                args.SessionExecute <- Some id
                if i.Value + 1 < argv.Length && not (argv.[i.Value + 1].StartsWith("-")) then
                    i.Value <- i.Value + 1
                    args.SessionCommand <- Some argv.[i.Value]
            | _ -> args.ServiceExecute <- Some id
        | "--command" ->
            let value = requireArg "--command"
            match args.Command with
            | Some "session" -> args.SessionCommand <- Some value
            | _ -> args.ServiceCommand <- Some value
        | "--dump-bootstrap" -> args.ServiceDumpBootstrap <- Some (requireArg "--dump-bootstrap")
        | "--dump-file" -> args.ServiceDumpFile <- Some (requireArg "--dump-file")
        | "--buy-credit" -> args.KeyBuyCredit <- true
        | "--rotate" -> args.KeyRotate <- true
        | "--otp" -> args.KeyOtp <- Some (requireArg "--otp")
        | "--lock" ->
            let value = requireArg "--lock"
            match args.Command with
            | Some "image" -> args.ImageLock <- Some value
            | Some "snapshot" -> args.SnapshotLock <- Some value
            | Some "service" -> args.ServiceLock <- Some value
            | _ -> ()
        | "--unlock" ->
            let value = requireArg "--unlock"
            match args.Command with
            | Some "image" -> args.ImageUnlock <- Some value
            | Some "snapshot" -> args.SnapshotUnlock <- Some value
            | Some "service" -> args.ServiceUnlock <- Some value
            | _ -> ()
        | "--publish" ->
            let value = requireArg "--publish"
            if args.Command = Some "image" then
                args.ImagePublish <- Some value
        | "--source-type" -> args.ImageSourceType <- Some (requireArg "--source-type")
        | "--description" ->
            let value = requireArg "--description"
            if args.Command = Some "image" then
                args.ImageDescription <- Some value
        | "--visibility" ->
            if i.Value + 2 >= argv.Length then
                eprintfn "%sError: --visibility requires ID and MODE%s" red reset
                exit 1
            let visId = argv.[i.Value + 1]
            let visMode = argv.[i.Value + 2]
            i.Value <- i.Value + 2
            if args.Command = Some "image" then
                args.ImageVisibility <- Some visId
                args.ImageVisibilityMode <- Some visMode
        | "--spawn" ->
            let value = requireArg "--spawn"
            if args.Command = Some "image" then
                args.ImageSpawn <- Some value
        | ("--owned" | "--shared" | "--public") as flag when args.Command = Some "image" ->
            args.ImageFilter <- Some (flag.Substring(2))
        | ("--grant" | "--revoke" | "--transfer") as flag when args.Command = Some "image" ->
            if i.Value + 2 >= argv.Length then
                eprintfn "%sError: %s requires ID and KEY%s" red flag reset
                exit 1
            let imageId = argv.[i.Value + 1]
            args.ImageAccessKey <- Some argv.[i.Value + 2]
            i.Value <- i.Value + 2
            match flag with
            | "--grant" -> args.ImageGrant <- Some imageId
            | "--revoke" -> args.ImageRevoke <- Some imageId
            | _ -> args.ImageTransfer <- Some imageId
        | "--trusted" when args.Command = Some "image" ->
            args.ImageTrusted <- Some (requireArg "--trusted")
        | arg when not (arg.StartsWith("-")) -> args.SourceFile <- Some arg
        | arg ->
            if arg.StartsWith("-") && args.Command = Some "session" then
                eprintfn "Unknown option: %s" arg
                eprintfn "Usage: un.fs session [options]"
                Environment.Exit(1)
        i.Value <- i.Value + 1

    args

let printHelp () =
    printfn "Usage: un [options] <source_file>"
    printfn "       un session [options]"
    printfn "       un service [options]"
    printfn "       un service env <action> <service_id> [options]"
    printfn "       un snapshot [options]"
    printfn "       un image [options]"
    printfn "       un key [options]"
    printfn "       un languages [--json]"
    printfn "       un paas logs [options]"
    printfn ""
    printfn "Commands:"
    printfn "  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)"
    printfn ""
    printfn "Execute options:"
    printfn "  -e KEY=VALUE      Set environment variable"
    printfn "  -f, --file FILE   Add input file"
    printfn "  -F, --file-path FILE  Add input file with path preserved"
    printfn "  -a                Return artifacts"
    printfn "  -o DIR            Output directory for artifacts"
    printfn "  -n MODE           Network mode (zerotrust/semitrusted)"
    printfn "  --os OS           Target OS: linux (default) or freebsd (execute, session, service)"
    printfn "  -v N              vCPU count (1-8)"
    printfn "  -k KEY            API key"
    printfn "  --account N       Use accounts.csv row N (bypasses env vars)"
    printfn ""
    printfn "Session options:"
    printfn "  --list            List active sessions"
    printfn "  --shell NAME      Shell/REPL to use"
    printfn "  --tmux            Enable persistence with tmux"
    printfn "  --screen          Enable persistence with screen"
    printfn "  --kill ID         Terminate session"
    printfn ""
    printfn "Service options:"
    printfn "  --list            List services"
    printfn "  --name NAME       Service name"
    printfn "  --ports PORTS     Comma-separated ports"
    printfn "  --domains DOMAINS Comma-separated custom domains"
    printfn "  --type TYPE       Service type (minecraft/mumble/teamspeak/source/tcp/udp)"
    printfn "  --bootstrap CMD   Bootstrap command"
    printfn "  --info ID         Get service details"
    printfn "  --logs ID         Get all logs"
    printfn "  --tail ID         Get last 9000 lines"
    printfn "  --freeze ID       Freeze service"
    printfn "  --unfreeze ID     Unfreeze service"
    printfn "  --destroy ID      Destroy service"
    printfn "  --lock ID         Lock service to prevent deletion"
    printfn "  --unlock ID       Unlock service"
    printfn "  --resize ID       Resize service (requires --vcpu N)"
    printfn "  --fork ID         Fork service into a new service"
    printfn "  --no-start        Create fork without starting it (with --fork)"
    printfn "  --cron ID         Get service cron configuration and recent runs"
    printfn "  --cron-set ID SCHEDULE COMMAND  Set service cron entry"
    printfn "  --cron-sync ID    Sync cron entries from /etc/crontabs/root"
    printfn "  --cron-clear ID   Clear all cron entries for service"
    printfn "  --max-unattended N  Max unattended cron runs 1-100 (with --cron-set/--cron-sync)"
    printfn "  --json            Output raw JSON (with --fork/--cron*)"
    printfn "  --add-domain ID   Add custom domains (requires --domains)"
    printfn "  --remove-domain ID  Remove custom domains (requires --domains)"
    printfn "  --set-domains ID  Replace all custom domains (requires --domains)"
    printfn "  --unfreeze-on-demand  Enable auto-unfreeze on HTTP request (with --name)"
    printfn "  --set-unfreeze-on-demand ID true|false"
    printfn "                    Set unfreeze_on_demand for service"
    printfn "  --show-freeze-page ID     Show freeze page when service is frozen"
    printfn "  --no-show-freeze-page ID  Hide freeze page when service is frozen"
    printfn "  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request"
    printfn "  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request"
    printfn "  --execute ID      Execute command in service"
    printfn "  --command CMD     Command to execute (with --execute)"
    printfn "  --dump-bootstrap ID   Dump bootstrap script"
    printfn "  --dump-file FILE      File to save bootstrap (with --dump-bootstrap)"
    printfn "  -e KEY=VALUE      Set vault env var (with --name or env set)"
    printfn "  --env-file FILE   Load vault vars from file"
    printfn ""
    printfn "Service env commands:"
    printfn "  env status ID     Check vault status"
    printfn "  env set ID        Set vault (use -e or --env-file)"
    printfn "  env export ID     Export vault contents"
    printfn "  env delete ID     Delete vault"
    printfn ""
    printfn "Snapshot options:"
    printfn "  -l, --list            List all snapshots"
    printfn "  --info ID             Get snapshot details"
    printfn "  --delete ID           Delete a snapshot"
    printfn "  --lock ID             Lock snapshot to prevent deletion"
    printfn "  --unlock ID           Unlock snapshot"
    printfn "  --restore ID          Restore snapshot"
    printfn "  --clone ID            Clone snapshot (requires --type)"
    printfn ""
    printfn "Image options:"
    printfn "  -l, --list            List all images"
    printfn "  --info ID             Get image details"
    printfn "  --delete ID           Delete an image"
    printfn "  --lock ID             Lock image to prevent deletion"
    printfn "  --unlock ID           Unlock image"
    printfn "  --publish ID          Publish image (requires --source-type)"
    printfn "  --source-type TYPE    Source type: service or snapshot"
    printfn "  --description TEXT    Image description (with --publish)"
    printfn "  --visibility ID MODE  Set visibility: private, unlisted, or public"
    printfn "  --spawn ID            Spawn new service from image"
    printfn "  --clone ID            Clone an image"
    printfn "  --owned               List images you own"
    printfn "  --shared              List images shared with you"
    printfn "  --public              List public images"
    printfn "  --grant ID KEY        Grant API key access to image"
    printfn "  --revoke ID KEY       Revoke API key access to image"
    printfn "  --trusted ID          List API keys trusted on image"
    printfn "  --transfer ID KEY     Transfer image ownership to API key"
    printfn "  --name NAME           Name for spawned service or cloned image"
    printfn "  --ports PORTS         Ports for spawned service"
    printfn ""
    printfn "Key options:"
    printfn "  --buy-credit      Open browser to buy credit"
    printfn "  --rotate          Rotate the key's secret (emailed one-time code)"
    printfn "  --otp CODE        Finish a rotation started without a terminal"
    printfn "  -k KEY            API key to validate"
    printfn ""
    printfn "Languages options:"
    printfn "  --json            Output as JSON array"

// Script mode (dotnet fsi / fsharpi un.fs) never calls an [<EntryPoint>]
// and rejects one that is not last; the block at the end calls main there.
// Define UNSANDBOX_LIBRARY to embed un.fs as a library (e.g. #load from
// clients/fsharp/tests/UnsandboxTests.fs): no entry point, no auto-run.
#if !INTERACTIVE && !UNSANDBOX_LIBRARY
[<EntryPoint>]
#endif
let main (argv: string[]) =
    try
        let mutable preIdx = 0
        let mutable preAccount : int option = None
        let mutable preErr : string option = None
        let mutable scanning = true
        while scanning && preIdx < argv.Length && preErr.IsNone do
            let a = argv.[preIdx]
            if a = "--account" then
                if preIdx + 1 >= argv.Length then
                    preErr <- Some "Error: --account requires a non-negative integer argument"
                else
                    match parseAccountIndex argv.[preIdx + 1] with
                    | Some n ->
                        preAccount <- Some n
                        preIdx <- preIdx + 2
                    | None ->
                        preErr <- Some "Error: --account requires a non-negative integer argument"
            elif a.StartsWith("--account=") then
                match parseAccountIndex (a.Substring("--account=".Length)) with
                | Some n ->
                    preAccount <- Some n
                    preIdx <- preIdx + 1
                | None ->
                    preErr <- Some "Error: --account requires a non-negative integer argument"
            else
                scanning <- false

        if preErr.IsSome then
            eprintfn "%s%s%s" red preErr.Value reset
            1
        elif preIdx < argv.Length && argv.[preIdx] = "paas" then
            cmdPaasWithAccount preAccount (Array.skip (preIdx + 1) argv)
        else
            let args = parseArgs argv

            match args.Command with
            | Some "session" -> cmdSession args; 0
            | Some "service" -> cmdService args; 0
            | Some "snapshot" -> cmdSnapshot args; 0
            | Some "image" -> cmdImage args; 0
            | Some "key" -> (if args.KeyRotate then cmdKeyRotate args else cmdKey args); 0
            | Some "languages" -> cmdLanguages args; 0
            | _ ->
                match args.SourceFile with
                | Some _ -> cmdExecute args; 0
                | None -> printHelp(); 1
    with ex ->
        eprintfn "%sError: %s%s" red ex.Message reset
        1

#if INTERACTIVE && !UNSANDBOX_LIBRARY
exit (main (fsi.CommandLineArgs |> Array.skip 1))
#endif
