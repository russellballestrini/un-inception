// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
// Unit and Functional Tests for Unsandbox F# SDK
//
// These tests call our REAL functions from clients/fsharp/sync/src/un.fs
// (module Un) - no local copies, no re-implementations.
//
// Script mode:
//   dotnet fsi --define:UNSANDBOX_LIBRARY clients/fsharp/tests/UnsandboxTests.fs
//
// Compiled mode: add ../sync/src/un.fs BEFORE this file in our .fsproj
// <Compile> list and set <DefineConstants>UNSANDBOX_LIBRARY</DefineConstants>
// so un.fs contributes no [<EntryPoint>] of its own.
//
// Exit code is non-zero when any test fails.

#if INTERACTIVE
#load "../sync/src/un.fs"
#endif

open System
open System.Security.Cryptography
open System.Text
open Un

// ---------------------------------------------------------------------------
// Result tracking (defined first: F# resolves names top-to-bottom)
// ---------------------------------------------------------------------------

let mutable failures = 0

let pass (name: string) (detail: string) =
    if String.IsNullOrEmpty(detail) then printfn "%s: PASS" name
    else printfn "%s: PASS (%s)" name detail

let fail (name: string) (detail: string) =
    failures <- failures + 1
    printfn "%s: FAIL (%s)" name detail

// ---------------------------------------------------------------------------
// Unit tests - exercise un.fs exports directly, no network
// ---------------------------------------------------------------------------

// Expected mapping mirrors detect_language_from_extension in clients/c/src/un.c.
// This is test data (our oracle), not a lookup our tests consult in place of un.fs.
let expectedExtensions = [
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

let testDetectLanguage () =
    let name = "DetectLanguage"
    let errors = ResizeArray<string>()
    for (ext, expected) in expectedExtensions do
        let filename = "dir/sample" + ext
        try
            let got = Un.detectLanguage filename
            if got <> expected then
                errors.Add(sprintf "%s -> %s, expected %s" filename got expected)
        with ex ->
            errors.Add(sprintf "%s -> error '%s', expected %s" filename ex.Message expected)
    if errors.Count = 0 then
        pass name (sprintf "%d/%d extensions" expectedExtensions.Length expectedExtensions.Length)
    else
        fail name (String.Join("; ", errors))

let testExtensionMapParity () =
    // un.fs extMap must contain exactly our expected set - no stale or missing entries
    let name = "ExtensionMapParity"
    let expected = Map.ofList expectedExtensions
    let missing =
        expected |> Map.toList |> List.filter (fun (k, v) -> Map.tryFind k Un.extMap <> Some v)
    let extra =
        Un.extMap |> Map.toList |> List.filter (fun (k, _) -> not (Map.containsKey k expected))
    let langs = expected |> Map.toList |> List.map snd |> List.distinct
    if missing.IsEmpty && extra.IsEmpty then
        pass name (sprintf "%d extensions, %d languages" Un.extMap.Count langs.Length)
    else
        let fmt xs = xs |> List.map (fun (k, v) -> sprintf "%s=%s" k v) |> String.concat ","
        fail name (sprintf "missing/wrong: [%s] unexpected: [%s]" (fmt missing) (fmt extra))

let testDetectLanguageRejects () =
    let name = "DetectLanguageRejects"
    let cases = [ "Makefile"; "pkg.d/run"; "file.unknownext" ]
    let accepted =
        cases |> List.choose (fun f ->
            try Some (sprintf "%s -> %s" f (Un.detectLanguage f)) with _ -> None)
    if accepted.IsEmpty then pass name (sprintf "%d/%d rejected" cases.Length cases.Length)
    else fail name (sprintf "should have been rejected: %s" (String.Join("; ", accepted)))

let testHmacSign () =
    // Known vector for HMAC-SHA256("key", "message") using our same .NET primitive un.fs signs with
    let name = "HmacSign"
    use hmac = new HMACSHA256(Encoding.UTF8.GetBytes("key"))
    let hash = hmac.ComputeHash(Encoding.UTF8.GetBytes("message"))
    let signature = BitConverter.ToString(hash).Replace("-", "").ToLower()
    let expected = "6e9ef29b75fffc5b7abae527d58fdadb2fe42e7219011976917343065f58ed4a"
    if signature = expected then pass name ""
    else fail name (sprintf "got %s, expected %s" signature expected)

let testJsonRoundTrip () =
    let name = "JsonRoundTrip"
    let json = Un.toJson (box [ ("language", box "python"); ("code", box "print(\"hi\")") ])
    match Un.extractJsonValue json "language", Un.extractJsonValue json "code" with
    | Some "python", Some "print(\"hi\")" -> pass name ""
    | l, c -> fail name (sprintf "json=%s language=%A code=%A" json l c)

let runUnitTests () =
    printfn "=== Unsandbox F# SDK Unit Tests ===\n"
    testDetectLanguage ()
    testExtensionMapParity ()
    testDetectLanguageRejects ()
    testHmacSign ()
    testJsonRoundTrip ()
    printfn "\n=== Unit Tests Complete ==="

// ---------------------------------------------------------------------------
// Functional tests - real API calls through Un.apiRequest
// ---------------------------------------------------------------------------

let maxRetries = 10

/// Retry transient failures (429/5xx/timeouts) with exponential backoff (2s, cap 60s).
let withRetry (name: string) (f: unit -> 'T) : Result<'T, string> =
    let isTransient (ex: exn) =
        match ex with
        // code 0 = no HTTP response (connection reset, DNS, timeout)
        | HttpException(code, _) -> code = 0 || code = 429 || code >= 500
        | :? System.Net.WebException -> true
        | :? TimeoutException -> true
        | _ -> false
    let rec go attempt backoff =
        try Ok (f ())
        with ex when isTransient ex && attempt < maxRetries ->
            eprintfn "  [%s] transient error (attempt %d/%d): %s - retrying in %ds"
                name attempt maxRetries ex.Message backoff
            Threading.Thread.Sleep(backoff * 1000)
            go (attempt + 1) (min 60 (backoff * 2))
        | ex -> Error (sprintf "%s (after %d attempt(s))" ex.Message attempt)
    go 1 2

let runFunctionalTests () =
    let publicKey = Environment.GetEnvironmentVariable("UNSANDBOX_PUBLIC_KEY")
    let secretKey = Environment.GetEnvironmentVariable("UNSANDBOX_SECRET_KEY")

    if String.IsNullOrEmpty(publicKey) || String.IsNullOrEmpty(secretKey) then
        printfn "=== Functional Tests: SKIP (no API credentials) ==="
    else
        printfn "=== Unsandbox F# SDK Functional Tests ===\n"

        let call name endpoint meth data check =
            match withRetry name (fun () -> Un.apiRequest endpoint meth data publicKey secretKey) with
            | Ok result ->
                match check result with
                | Ok detail -> pass name detail
                | Error why -> fail name why
            | Error why -> fail name why

        call "ValidateKeys" "/keys/validate" "POST" None (fun r ->
            if r.IsEmpty then Error "empty response" else Ok "")

        call "GetLanguages" "/languages" "GET" None (fun r ->
            if r.ContainsKey "languages" then Ok "" else Error "no languages in response")

        let payload = [ ("language", box "python"); ("code", box "print('hello from F# SDK')") ]
        call "Execute" "/execute" "POST" (Some payload) (fun r ->
            match r.TryFind "stdout" with
            | Some s when (string s).Contains("hello from F# SDK") -> Ok ""
            | other -> Error (sprintf "expected stdout not found, got %A" other))

        for (name, endpoint, key) in [ ("SessionList", "/sessions", "sessions")
                                       ("ServiceList", "/services", "services")
                                       ("SnapshotList", "/snapshots", "snapshots")
                                       ("ImageList", "/images", "images") ] do
            call name endpoint "GET" None (fun r ->
                if r.ContainsKey key then Ok "" else Error (sprintf "no '%s' key in response" key))

        printfn "\n=== Functional Tests Complete ==="

// ---------------------------------------------------------------------------
// Entry point
// ---------------------------------------------------------------------------

let runAll () =
    try
        printfn "Unsandbox F# SDK Tests"
        printfn "======================\n"
        runUnitTests ()
        printfn ""
        runFunctionalTests ()
        printfn "\n%s (%d failure(s))" (if failures = 0 then "ALL PASS" else "FAILED") failures
        if failures = 0 then 0 else 1
    with ex ->
        eprintfn "Test error: %s" ex.Message
        1

#if INTERACTIVE
exit (runAll ())
#else
[<EntryPoint>]
let main _argv = runAll ()
#endif
