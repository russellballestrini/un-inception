#!/usr/bin/env julia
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


#!/usr/bin/env julia

using HTTP
using JSON
using Base64
using ArgParse
using Printf
using Dates
using SHA

# Extension to language mapping
const EXT_MAP = Dict(
    ".py" => "python", ".js" => "javascript", ".mjs" => "javascript", ".cjs" => "javascript",
    ".ts" => "typescript", ".rb" => "ruby", ".php" => "php", ".pl" => "perl",
    ".pm" => "perl", ".raku" => "raku", ".rakumod" => "raku", ".p6" => "raku",
    ".pl6" => "raku", ".sh" => "bash", ".bash" => "bash", ".r" => "r",
    ".R" => "r", ".lua" => "lua", ".go" => "go", ".rs" => "rust",
    ".c" => "c", ".cpp" => "cpp", ".cc" => "cpp", ".cxx" => "cpp",
    ".java" => "java", ".kt" => "kotlin", ".kts" => "kotlin", ".m" => "objc",
    ".cs" => "csharp", ".fs" => "fsharp", ".fsx" => "fsharp", ".hs" => "haskell",
    ".ml" => "ocaml", ".clj" => "clojure", ".scm" => "scheme", ".ss" => "scheme",
    ".erl" => "erlang", ".ex" => "elixir", ".exs" => "elixir", ".jl" => "julia",
    ".d" => "d", ".nim" => "nim", ".zig" => "zig", ".v" => "v",
    ".cr" => "crystal", ".dart" => "dart", ".groovy" => "groovy", ".f" => "fortran",
    ".f90" => "fortran", ".f95" => "fortran", ".f03" => "fortran", ".f08" => "fortran",
    ".lisp" => "commonlisp", ".cl" => "commonlisp", ".lsp" => "lumbda", ".cob" => "cobol",
    ".cbl" => "cobol", ".tcl" => "tcl", ".awk" => "awk", ".pro" => "prolog",
    ".p" => "prolog", ".4th" => "forth", ".forth" => "forth", ".fth" => "forth",
    ".ps1" => "powershell"
)

# ANSI color codes
const BLUE = "\033[34m"
const RED = "\033[31m"
const GREEN = "\033[32m"
const YELLOW = "\033[33m"
const RESET = "\033[0m"

# API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash
const API_BASE = let u = get(ENV, "UNSANDBOX_API_URL", "")
    isempty(u) ? "https://api.unsandbox.com" : String(rstrip(u, '/'))
end
# Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com), no trailing slash.
# Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
const PORTAL_BASE = let u = get(ENV, "UNSANDBOX_PORTAL_URL", "")
    isempty(u) ? "https://unsandbox.com" : String(rstrip(u, '/'))
end
const LANGUAGES_CACHE_TTL = 3600

# Target OS from the global --os flag: nothing = API default (linux)
const TARGET_OS = Ref{Union{String,Nothing}}(nothing)

# Account index from the global --account flag: -1 = unset
const CLI_ACCOUNT_INDEX = Ref{Int}(-1)

"""
    normalize_os(value) -> String

Target OS name, case-insensitive: returns "linux" or "freebsd", throws
ArgumentError for any other value.
"""
function normalize_os(value::AbstractString)::String
    v = lowercase(value)
    v in ("linux", "freebsd") && return v
    throw(ArgumentError("invalid os '$value' (expected linux or freebsd)"))
end

"""
    validate_resource_id(id) -> String

Resource ID (job, session, service, snapshot, image) safe to place in a URL
path segment: non-empty, at most 256 chars, only [A-Za-z0-9._-], and no "..".
Returns our ID unchanged; throws ArgumentError otherwise.
"""
function validate_resource_id(id)::String
    id isa AbstractString || throw(ArgumentError("invalid resource id: expected a string"))
    sid = String(id)
    if isempty(sid) || length(sid) > 256 || occursin("..", sid) ||
       !occursin(r"^[A-Za-z0-9._-]+$", sid)
        throw(ArgumentError("invalid resource id '$(escape_string(sid))' (expected 1-256 chars of [A-Za-z0-9._-], no '..')"))
    end
    return sid
end

"""
    parse_ports(raw::AbstractString) -> Vector{Int}

Parse a comma-separated list of ports, enforcing non-empty ASCII-digit tokens
in 1..65535. Prints an error to stderr and exits 1 on invalid input.
"""
function parse_ports(raw::AbstractString)::Vector{Int}
    parts = split(raw, ',')
    ports = Int[]
    for part in parts
        s = strip(part)
        if isempty(s) || !occursin(r"^[0-9]+$", s)
            println(stderr, "$(RED)Error: invalid port '$(s)' (expected integer in 1..65535)$(RESET)")
            exit(1)
        end
        p = tryparse(Int, s)
        if p === nothing || p < 1 || p > 65535
            println(stderr, "$(RED)Error: invalid port '$(s)' (expected integer in 1..65535)$(RESET)")
            exit(1)
        end
        push!(ports, p)
    end
    if isempty(ports)
        println(stderr, "$(RED)Error: invalid ports list '$(raw)' (expected comma-separated integers in 1..65535)$(RESET)")
        exit(1)
    end
    return ports
end

# Add "os" to a request payload when a target OS is given
function with_os!(payload::Dict, os)
    if os !== nothing
        payload["os"] = normalize_os(os)
    end
    return payload
end

function detect_language(filename::String)::String
    # Compound extensions win over their single-extension suffix (.ts / .cs)
    lower = lowercase(filename)
    endswith(lower, ".deno.ts") && return "deno"
    endswith(lower, ".dotnet.cs") && return "dotnet"
    ext = lowercase(match(r"\.[^.]+$", filename).match)
    return get(EXT_MAP, ext, "unknown")
end

# First non-empty value among keys in a JSON object response, or nothing.
function first_id(result, keys::String...)
    result isa AbstractDict || return nothing
    for k in keys
        v = get(result, k, nothing)
        if v !== nothing
            sv = string(v)
            isempty(sv) || return sv
        end
    end
    return nothing
end

const JOB_TERMINAL_STATUSES = ("completed", "failed", "timeout", "cancelled")

# POST /services/:id/execute may answer 202 with only a job_id; poll
# GET /jobs/:job_id until a terminal status before reading stdout/stderr.
function await_service_exec_job(result, pk, sk)
    result isa AbstractDict || return result
    initial_status = first_id(result, "status")
    in_flight = initial_status !== nothing && initial_status in ("pending", "running", "queued")
    if haskey(result, "stdout") && result["stdout"] !== nothing && !in_flight
        return result
    end
    job_id = first_id(result, "job_id")
    job_id === nothing && return result
    path = "/jobs/$(validate_resource_id(job_id))"
    delays = (0.3, 0.45, 0.7, 0.9, 0.65, 1.6, 2.0)
    polls = 0
    deadline = time() + 600.0
    while true
        if time() >= deadline
            println(stderr, "$(RED)Error: timed out waiting for job $(job_id) after 600s$(RESET)")
            exit(1)
        end
        sleep(delays[min(polls + 1, length(delays))])
        polls += 1
        job = api_request(path, pk, sk)
        status = first_id(job, "status")
        if status !== nothing && status in JOB_TERMINAL_STATUSES
            # Some job payloads nest stdout/stderr/exit_code under "result";
            # flatten them to top level, keeping our job's status & job_id.
            if job isa AbstractDict && !haskey(job, "stdout") && haskey(job, "result") && job["result"] isa AbstractDict
                merged = Dict{String,Any}()
                for (k, v) in job
                    merged[string(k)] = v
                end
                for (k, v) in job["result"]
                    merged[string(k)] = v
                end
                haskey(job, "status") && (merged["status"] = job["status"])
                haskey(job, "job_id") && (merged["job_id"] = job["job_id"])
                return merged
            end
            return job
        end
    end
end

function load_accounts_csv(path::String)::Vector{Tuple{String,String}}
    accounts = Tuple{String,String}[]
    isfile(path) || return accounts
    try
        for line in eachline(path)
            trimmed = strip(line)
            isempty(trimmed) && continue
            startswith(trimmed, "#") && continue
            parts = split(trimmed, ",")
            length(parts) >= 2 || continue
            pk = strip(parts[1])
            sk = strip(parts[2])
            if startswith(pk, "unsb-pk-") && startswith(sk, "unsb-sk-")
                push!(accounts, (pk, sk))
            end
        end
    catch
    end
    return accounts
end

function parse_env_account_index()::Int
    raw = strip(get(ENV, "UNSANDBOX_ACCOUNT", ""))
    isempty(raw) && return 0
    occursin(r"^[0-9]+$", raw) || return 0
    parsed = tryparse(Int, raw)
    return (parsed !== nothing && parsed >= 0) ? parsed : 0
end

function parse_cli_account_index(raw::AbstractString)::Int
    if !occursin(r"^[0-9]+$", raw)
        println(stderr, "$(RED)Error: --account requires a non-negative integer, got: $raw$(RESET)")
        exit(1)
    end
    parsed = tryparse(Int, raw)
    if parsed === nothing || parsed < 0
        println(stderr, "$(RED)Error: --account requires a non-negative integer, got: $raw$(RESET)")
        exit(1)
    end
    return parsed
end

function get_credentials(; account_index::Int=-1)::Tuple{String,String}
    effective_idx = account_index >= 0 ? account_index : CLI_ACCOUNT_INDEX[]
    # Priority 2: --account N => accounts.csv row N (bypasses env vars)
    if effective_idx >= 0
        for path in [joinpath(homedir(), ".unsandbox", "accounts.csv"), "accounts.csv"]
            accts = load_accounts_csv(path)
            if 0 <= effective_idx && effective_idx < length(accts)
                return accts[effective_idx + 1]
            end
        end
        println(stderr, "$(RED)Error: No account at index $effective_idx in accounts.csv$(RESET)")
        exit(1)
    end

    # Priority 3: Environment variables
    public_key = get(ENV, "UNSANDBOX_PUBLIC_KEY", "")
    secret_key = get(ENV, "UNSANDBOX_SECRET_KEY", "")
    if !isempty(public_key) && !isempty(secret_key)
        return (public_key, secret_key)
    end

    # Priority 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
    default_idx = parse_env_account_index()
    for path in [joinpath(homedir(), ".unsandbox", "accounts.csv"), "accounts.csv"]
        accts = load_accounts_csv(path)
        if 0 <= default_idx && default_idx < length(accts)
            return accts[default_idx + 1]
        end
    end

    # Legacy fallback
    old_key = get(ENV, "UNSANDBOX_API_KEY", "")
    if !isempty(old_key)
        return (old_key, old_key)
    end

    println(stderr, "$(RED)Error: UNSANDBOX_PUBLIC_KEY/UNSANDBOX_SECRET_KEY or UNSANDBOX_API_KEY not set$(RESET)")
    exit(1)
end

function get_api_keys(args_key=nothing; account_index::Int=-1)::Tuple{String,String}
    # Priority 1: explicit -k flag
    if args_key !== nothing && !isempty(string(args_key))
        public_key = string(args_key)
        secret_key = get(ENV, "UNSANDBOX_SECRET_KEY", "")
        if !isempty(secret_key)
            return (public_key, secret_key)
        end
    end
    return get_credentials(account_index=account_index)
end

function hmac_sha256_hex(key::String, message::String)::String
    h = hmac_sha256(Vector{UInt8}(key), Vector{UInt8}(message))
    return bytes2hex(h)
end

function compute_signature(secret_key::String, timestamp::Int64, method::String, path::String, body::String)::String
    # The server verifies against the request path without the query string
    # (conn.request_path), so sign only the part before '?'.
    path = String(split(path, '?'; limit=2)[1])
    message = "$(timestamp):$(method):$(path):$(body)"
    return hmac_sha256_hex(secret_key, message)
end

"""
    UnsandboxAPIError <: Exception

Raised for HTTP 402 (credit / payment required) and 429 (rate limited).

Fields: `status` (HTTP code), `message` (our API's human message),
`url` (top-up link from `buy_credit_url` / `fund.card_url` / `topup_url`,
or `nothing`), `retry_after` (seconds from `Retry-After` / `retry_after_s`
on 429, or `nothing`).
"""
struct UnsandboxAPIError <: Exception
    status::Int
    message::String
    url::Union{String,Nothing}
    retry_after::Union{Int,Nothing}
end

function Base.showerror(io::IO, e::UnsandboxAPIError)
    print(io, "UnsandboxAPIError: HTTP $(e.status): $(e.message)")
    e.url !== nothing && print(io, " (top up credit: $(e.url))")
    e.retry_after !== nothing && print(io, " (retry after $(e.retry_after)s)")
end

# True for statuses that surface as UnsandboxAPIError (status alone; see
# is_credit_or_rate_response for the 403 credit-required body check)
is_credit_or_rate_status(status::Integer) = status == 402 || status == 429

const CREDIT_REQUIRED_ERRORS = ("credit_required", "out_of_credit", "payment_required", "insufficient_credit")

# True for 402 / 429, and for a 403 whose JSON body names a credit error
# (error/code in CREDIT_REQUIRED_ERRORS) or carries a buy URL
# (buy_credit_url, fund.card_url, topup_url) — matches Python/Go/Rust/JS.
function is_credit_or_rate_response(status::Integer, body::AbstractString)
    is_credit_or_rate_status(status) && return true
    status == 403 || return false
    data = try
        JSON.parse(body)
    catch
        nothing
    end
    data isa AbstractDict || return false
    nonempty(v) = v isa AbstractString && !isempty(strip(v))
    for k in ("error", "code")
        v = get(data, k, nothing)
        v isa AbstractString && strip(v) in CREDIT_REQUIRED_ERRORS && return true
    end
    fund = get(data, "fund", nothing)
    fund_url = fund isa AbstractDict ? get(fund, "card_url", nothing) : nothing
    return nonempty(get(data, "buy_credit_url", nothing)) || nonempty(fund_url) ||
           nonempty(get(data, "topup_url", nothing))
end

is_credit_or_rate_response(resp::HTTP.Response) =
    is_credit_or_rate_response(resp.status, String(copy(resp.body)))

function api_error_from_response(status::Integer, body::AbstractString, retry_after_header)::UnsandboxAPIError
    data = try
        d = JSON.parse(body)
        d isa AbstractDict ? d : Dict{String,Any}()
    catch
        Dict{String,Any}()
    end
    nonempty(v) = v isa AbstractString && !isempty(strip(v))
    msg = get(data, "message", nothing)
    nonempty(msg) || (msg = get(data, "error", nothing))
    msg = nonempty(msg) ? String(msg) : "HTTP $status"
    fund = get(data, "fund", nothing)
    fund isa AbstractDict || (fund = Dict{String,Any}())
    url = nothing
    for v in (get(data, "buy_credit_url", nothing), get(fund, "card_url", nothing), get(data, "topup_url", nothing))
        if nonempty(v)
            url = String(v)
            break
        end
    end
    retry_s = nothing
    if status == 429
        h = retry_after_header === nothing ? "" : strip(String(retry_after_header))
        if occursin(r"^\d+$", h)
            retry_s = parse(Int, h)
        else
            ra = get(data, "retry_after_s", nothing)
            (ra isa Real && !(ra isa Bool)) || (ra = get(data, "retry_after", nothing))
            (ra isa Real && !(ra isa Bool)) && (retry_s = Int(ceil(ra)))
        end
    end
    return UnsandboxAPIError(Int(status), msg, url, retry_s)
end

api_error_from_response(resp::HTTP.Response) =
    api_error_from_response(resp.status, String(copy(resp.body)), HTTP.header(resp, "Retry-After", ""))

# CLI rendering of a 402 / 429 failure on stderr
function print_api_error(e::UnsandboxAPIError)
    println(stderr, "Error: $(e.message)")
    e.url !== nothing && println(stderr, "Top up credit: $(e.url)")
    (e.status == 429 && e.retry_after !== nothing) && println(stderr, "Retry after $(e.retry_after)s")
end

function api_request(endpoint::String, public_key::String, secret_key::String; method="GET", data=nothing, sudo_otp=nothing, sudo_challenge=nothing)
    url = API_BASE * endpoint

    # Prepare body
    # Sign exactly the body we send: a GET sends none
    body = (data !== nothing && method != "GET") ? JSON.json(data) : ""

    # Generate timestamp and signature
    timestamp = Int64(floor(time()))
    signature = compute_signature(secret_key, timestamp, method, endpoint, body)

    headers = [
        "Authorization" => "Bearer $public_key",
        "X-Timestamp" => string(timestamp),
        "X-Signature" => signature,
        "Content-Type" => "application/json"
    ]

    # Add sudo headers if provided
    if sudo_otp !== nothing
        push!(headers, "X-Sudo-OTP" => sudo_otp)
    end
    if sudo_challenge !== nothing
        push!(headers, "X-Sudo-Challenge" => sudo_challenge)
    end

    try
        if method == "GET"
            response = HTTP.get(url, headers, redirect=false, connect_timeout=30, readtimeout=300)
        elseif method == "POST"
            response = HTTP.post(url, headers, body, redirect=false, connect_timeout=30, readtimeout=300)
        elseif method == "PUT"
            response = HTTP.put(url, headers, body, redirect=false, connect_timeout=30, readtimeout=300)
        elseif method == "DELETE"
            response = HTTP.delete(url, headers, body, redirect=false, connect_timeout=30, readtimeout=300)
        else
            error("Unsupported method: $method")
        end

        return JSON.parse(String(response.body))
    catch e
        if isa(e, HTTP.ExceptionRequest.StatusError)
            is_credit_or_rate_response(e.response) && throw(api_error_from_response(e.response))
            error_body = String(e.response.body)
            if e.status == 401 && occursin("timestamp", lowercase(error_body))
                println(stderr, "$(RED)Error: Request timestamp expired (must be within 5 minutes of server time)$(RESET)")
                println(stderr, "$(YELLOW)Your computer's clock may have drifted.$(RESET)")
                println(stderr, "Check your system time and sync with NTP if needed:")
                println(stderr, "  Linux:   sudo ntpdate -s time.nist.gov")
                println(stderr, "  macOS:   sudo sntp -sS time.apple.com")
                println(stderr, "  Windows: w32tm /resync")
            else
                println(stderr, "$(RED)Error: HTTP $(e.status) - $(error_body)$(RESET)")
            end
        else
            println(stderr, "$(RED)Error: Request failed: $e$(RESET)")
        end
        exit(1)
    end
end

# Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
function handle_sudo_challenge(endpoint::String, public_key::String, secret_key::String, method::String, data, response_body::String)
    # Extract challenge_id from response
    parsed = JSON.parse(response_body)
    challenge_id = get(parsed, "challenge_id", nothing)

    println(stderr, "$(YELLOW)Confirmation required. Check your email for a one-time code.$(RESET)")
    # Never consume piped input as an OTP: require an interactive terminal.
    if !(stdin isa Base.TTY)
        println(stderr, "$(RED)Error: sudo OTP required but stdin is not a terminal; re-run interactively$(RESET)")
        exit(1)
    end
    print(stderr, "Enter OTP: ")
    otp = readline()

    if isempty(strip(otp))
        println(stderr, "$(RED)Error: Operation cancelled$(RESET)")
        exit(1)
    end

    # Retry the request with sudo headers
    return api_request(endpoint, public_key, secret_key, method=method, data=data, sudo_otp=strip(otp), sudo_challenge=challenge_id)
end

# API request that handles 428 sudo challenges for destructive operations
function api_request_with_sudo(endpoint::String, public_key::String, secret_key::String; method="DELETE", data=nothing)
    url = API_BASE * endpoint

    # Prepare body
    # Sign exactly the body we send: a GET sends none
    body = (data !== nothing && method != "GET") ? JSON.json(data) : ""

    # Generate timestamp and signature
    timestamp = Int64(floor(time()))
    signature = compute_signature(secret_key, timestamp, method, endpoint, body)

    headers = [
        "Authorization" => "Bearer $public_key",
        "X-Timestamp" => string(timestamp),
        "X-Signature" => signature,
        "Content-Type" => "application/json"
    ]

    try
        if method == "GET"
            response = HTTP.get(url, headers, redirect=false, connect_timeout=30, readtimeout=300, status_exception=false)
        elseif method == "POST"
            response = HTTP.post(url, headers, body, redirect=false, connect_timeout=30, readtimeout=300, status_exception=false)
        elseif method == "DELETE"
            response = HTTP.delete(url, headers, body, redirect=false, connect_timeout=30, readtimeout=300, status_exception=false)
        else
            error("Unsupported method: $method")
        end

        response_body = String(response.body)

        # Handle 428 - sudo OTP required
        if response.status == 428
            return handle_sudo_challenge(endpoint, public_key, secret_key, method, data, response_body)
        end

        # 402 credit required / 403 credit / 429 rate limited: typed error with details.
        # response.body was consumed by String() above, so reuse response_body.
        if is_credit_or_rate_response(response.status, response_body)
            throw(api_error_from_response(response.status, response_body, HTTP.header(response, "Retry-After", "")))
        end

        # Handle other errors
        if response.status >= 400
            if response.status == 401 && occursin("timestamp", lowercase(response_body))
                println(stderr, "$(RED)Error: Request timestamp expired (must be within 5 minutes of server time)$(RESET)")
                println(stderr, "$(YELLOW)Your computer's clock may have drifted.$(RESET)")
                println(stderr, "Check your system time and sync with NTP if needed:")
                println(stderr, "  Linux:   sudo ntpdate -s time.nist.gov")
                println(stderr, "  macOS:   sudo sntp -sS time.apple.com")
                println(stderr, "  Windows: w32tm /resync")
            else
                println(stderr, "$(RED)Error: HTTP $(response.status) - $(response_body)$(RESET)")
            end
            exit(1)
        end

        return JSON.parse(response_body)
    catch e
        e isa UnsandboxAPIError && rethrow()
        println(stderr, "$(RED)Error: Request failed: $e$(RESET)")
        exit(1)
    end
end

function api_request_patch(endpoint::String, public_key::String, secret_key::String; data=nothing)
    url = API_BASE * endpoint

    # Prepare body
    body = data !== nothing ? JSON.json(data) : ""

    # Generate timestamp and signature
    timestamp = Int64(floor(time()))
    signature = compute_signature(secret_key, timestamp, "PATCH", endpoint, body)

    headers = [
        "Authorization" => "Bearer $public_key",
        "X-Timestamp" => string(timestamp),
        "X-Signature" => signature,
        "Content-Type" => "application/json"
    ]

    try
        response = HTTP.request("PATCH", url, headers, body, redirect=false, connect_timeout=30, readtimeout=300)
        return JSON.parse(String(response.body))
    catch e
        if isa(e, HTTP.ExceptionRequest.StatusError)
            is_credit_or_rate_response(e.response) && throw(api_error_from_response(e.response))
            error_body = String(e.response.body)
            if e.status == 401 && occursin("timestamp", lowercase(error_body))
                println(stderr, "$(RED)Error: Request timestamp expired (must be within 5 minutes of server time)$(RESET)")
                println(stderr, "$(YELLOW)Your computer's clock may have drifted.$(RESET)")
                println(stderr, "Check your system time and sync with NTP if needed:")
                println(stderr, "  Linux:   sudo ntpdate -s time.nist.gov")
                println(stderr, "  macOS:   sudo sntp -sS time.apple.com")
                println(stderr, "  Windows: w32tm /resync")
            else
                println(stderr, "$(RED)Error: HTTP $(e.status) - $(error_body)$(RESET)")
            end
        else
            println(stderr, "$(RED)Error: Request failed: $e$(RESET)")
        end
        exit(1)
    end
end

function api_request_text(endpoint::String, public_key::String, secret_key::String, body::String)::Bool
    url = API_BASE * endpoint
    timestamp = Int64(floor(time()))
    signature = compute_signature(secret_key, timestamp, "PUT", endpoint, body)

    headers = [
        "Authorization" => "Bearer $public_key",
        "X-Timestamp" => string(timestamp),
        "X-Signature" => signature,
        "Content-Type" => "text/plain"
    ]

    try
        response = HTTP.put(url, headers, body, redirect=false, connect_timeout=30, readtimeout=300)
        return response.status >= 200 && response.status < 300
    catch e
        if e isa HTTP.ExceptionRequest.StatusError && is_credit_or_rate_response(e.response)
            throw(api_error_from_response(e.response))
        end
        return false
    end
end

const MAX_ENV_CONTENT_SIZE = 65536

function read_env_file(path::String)::String
    if !isfile(path)
        println(stderr, "$(RED)Error: Env file not found: $path$(RESET)")
        exit(1)
    end
    return read(path, String)
end

function build_env_content(envs::Vector{String}, env_file::Union{String,Nothing})::String
    lines = copy(envs)
    if env_file !== nothing
        content = read_env_file(env_file)
        for line in split(content, '\n')
            trimmed = strip(line)
            if !isempty(trimmed) && !startswith(trimmed, "#")
                push!(lines, trimmed)
            end
        end
    end
    return join(lines, "\n")
end

function service_env_status(service_id::String, public_key::String, secret_key::String)
    return api_request("/services/$(validate_resource_id(service_id))/env", public_key, secret_key)
end

function service_env_set(service_id::String, env_content::String, public_key::String, secret_key::String)::Bool
    if length(env_content) > MAX_ENV_CONTENT_SIZE
        println(stderr, "$(RED)Error: Env content exceeds maximum size of 64KB$(RESET)")
        return false
    end
    return api_request_text("/services/$(validate_resource_id(service_id))/env", public_key, secret_key, env_content)
end

function service_env_export(service_id::String, public_key::String, secret_key::String)
    return api_request("/services/$(validate_resource_id(service_id))/env/export", public_key, secret_key, method="POST", data=Dict())
end

function service_env_delete(service_id::String, public_key::String, secret_key::String)::Bool
    try
        api_request("/services/$(validate_resource_id(service_id))/env", public_key, secret_key, method="DELETE")
        return true
    catch e
        e isa UnsandboxAPIError && rethrow()
        return false
    end
end

function cmd_service_env(args)
    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))

    action = get(args, "env-action", nothing)
    target = get(args, "env-target", nothing)

    if action == "status"
        if target === nothing
            println(stderr, "$(RED)Error: service env status requires service ID$(RESET)")
            exit(1)
        end
        result = service_env_status(target, public_key, secret_key)
        has_vault = get(result, "has_vault", false)
        if has_vault
            println("$(GREEN)Vault: configured$(RESET)")
            env_count = get(result, "env_count", nothing)
            if env_count !== nothing
                println("Variables: $env_count")
            end
            updated_at = get(result, "updated_at", nothing)
            if updated_at !== nothing
                println("Updated: $updated_at")
            end
        else
            println("$(YELLOW)Vault: not configured$(RESET)")
        end
    elseif action == "set"
        if target === nothing
            println(stderr, "$(RED)Error: service env set requires service ID$(RESET)")
            exit(1)
        end
        envs = something(args["vault-env"], String[])
        env_file = get(args, "env-file", nothing)
        if isempty(envs) && env_file === nothing
            println(stderr, "$(RED)Error: service env set requires -e or --env-file$(RESET)")
            exit(1)
        end
        env_content = build_env_content(envs, env_file)
        if service_env_set(target, env_content, public_key, secret_key)
            println("$(GREEN)Vault updated for service $target$(RESET)")
        else
            println(stderr, "$(RED)Error: Failed to update vault$(RESET)")
            exit(1)
        end
    elseif action == "export"
        if target === nothing
            println(stderr, "$(RED)Error: service env export requires service ID$(RESET)")
            exit(1)
        end
        result = service_env_export(target, public_key, secret_key)
        content = get(result, "env", get(result, "content", nothing))
        if content !== nothing
            print(content)
        end
    elseif action == "delete"
        if target === nothing
            println(stderr, "$(RED)Error: service env delete requires service ID$(RESET)")
            exit(1)
        end
        if service_env_delete(target, public_key, secret_key)
            println("$(GREEN)Vault deleted for service $target$(RESET)")
        else
            println(stderr, "$(RED)Error: Failed to delete vault$(RESET)")
            exit(1)
        end
    else
        println(stderr, "$(RED)Error: Unknown env action: $action$(RESET)")
        println(stderr, "Usage: un.jl service env <status|set|export|delete> <service_id>")
        exit(1)
    end
end

function cmd_execute(args)
    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))

    if args["language"] !== nothing
        # -s LANGUAGE CODE: inline code
        language = args["language"]
        code = args["source_file"]
    else
        filename = args["source_file"]
        if !isfile(filename)
            println(stderr, "$(RED)Error: File not found: $filename$(RESET)")
            exit(1)
        end

        language = detect_language(filename)
        if language == "unknown"
            println(stderr, "$(RED)Error: Cannot detect language for $filename$(RESET)")
            exit(1)
        end

        code = read(filename, String)
    end

    # Build request payload
    payload = with_os!(Dict{String,Any}("language" => language, "code" => code), TARGET_OS[])

    # Add environment variables
    if args["env"] !== nothing
        env_vars = Dict{String,String}()
        for e in args["env"]
            if occursin('=', e)
                k, v = split(e, '=', limit=2)
                env_vars[k] = v
            end
        end
        if !isempty(env_vars)
            payload["env"] = env_vars
        end
    end

    # Add input files
    input_files = collect_input_files(args)
    if !isempty(input_files)
        payload["input_files"] = input_files
    end

    # Add options (-o DIR implies -a)
    want_artifacts = args["artifacts"] === true || get(args, "output-dir", nothing) !== nothing
    if want_artifacts
        payload["return_artifact"] = true
    end
    if args["network"] !== nothing
        payload["network_mode"] = args["network"]
    end

    # Execute
    result = api_request("/execute", public_key, secret_key, method="POST", data=payload)
    # HTTP 202 Accepted: our code runs as a job; poll its job_id until done
    result = await_service_exec_job(result, public_key, secret_key)

    # Print output
    if haskey(result, "stdout") && !isempty(result["stdout"])
        print(BLUE, result["stdout"], RESET)
    end
    if haskey(result, "stderr") && !isempty(result["stderr"])
        print(stderr, RED, result["stderr"], RESET)
    end

    # Save artifacts
    if want_artifacts && haskey(result, "artifacts")
        out_dir = something(args["output-dir"], ".")
        mkpath(out_dir)
        for artifact in result["artifacts"]
            filename = get(artifact, "filename", nothing)
            if !is_safe_artifact_filename(filename)
                println(stderr, "$(RED)Error: refusing unsafe artifact filename $(repr(filename))$(RESET)")
                exit(1)
            end
            content = base64decode(artifact["content_base64"])
            # filename is a validated basename, so joinpath stays inside out_dir
            path = joinpath(out_dir, filename)
            try
                # Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
                write_private_atomic(path, content; mode=0o700)
            catch e
                println(stderr, "$(RED)Error: could not write artifact $path: $e$(RESET)")
                exit(1)
            end
            println(stderr, "$(GREEN)Saved: $path$(RESET)")
        end
    end

    raw_code = get(result, "exit_code", 0)
    exit_code = raw_code === nothing ? 0 :
        raw_code isa Integer ? Int(raw_code) :
        raw_code isa AbstractFloat ? (isinteger(raw_code) ? Int(raw_code) : 1) :
        something(tryparse(Int, string(raw_code)), 1)
    status = get(result, "status", nothing)
    if exit_code == 0 && status !== nothing && string(status) in ("failed", "timeout", "cancelled")
        exit_code = 1
    end
    final_code = exit_code == 0 ? 0 : (1 <= exit_code <= 255 ? exit_code : 1)
    exit(final_code)
end

function cmd_session(args)
    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))

    if args["list"]
        result = api_request("/sessions", public_key, secret_key)
        sessions = get(result, "sessions", [])
        if isempty(sessions)
            println("No active sessions")
        else
            @printf("%-40s %-10s %-10s %s\n", "ID", "Shell", "Status", "Created")
            for s in sessions
                @printf("%-40s %-10s %-10s %s\n",
                    get(s, "id", "N/A"),
                    get(s, "shell", "N/A"),
                    get(s, "status", "N/A"),
                    get(s, "created_at", "N/A"))
            end
        end
        return
    end

    if args["kill"] !== nothing
        api_request("/sessions/$(validate_resource_id(args["kill"]))", public_key, secret_key, method="DELETE")
        println("$(GREEN)Session terminated: $(args["kill"])$(RESET)")
        return
    end

    if args["freeze"] !== nothing
        session_freeze(String(args["freeze"]); public_key=public_key, secret_key=secret_key)
        println("$(GREEN)Session frozen: $(args["freeze"])$(RESET)")
        return
    end

    if args["unfreeze"] !== nothing
        session_unfreeze(String(args["unfreeze"]); public_key=public_key, secret_key=secret_key)
        println("$(GREEN)Session unfreezing: $(args["unfreeze"])$(RESET)")
        return
    end

    if args["boost"] !== nothing
        vcpu = args["vcpu"] !== nothing ? args["vcpu"] : 2
        if vcpu < 1 || vcpu > 8
            println(stderr, "$(RED)Error: vCPU must be between 1 and 8$(RESET)")
            exit(1)
        end
        session_boost(args["boost"], vcpu; public_key=public_key, secret_key=secret_key)
        println("$(GREEN)Session boosted: $(args["boost"])$(RESET)")
        return
    end

    if args["unboost"] !== nothing
        session_unboost(args["unboost"]; public_key=public_key, secret_key=secret_key)
        println("$(GREEN)Session unboosted: $(args["unboost"])$(RESET)")
        return
    end

    if args["snapshot"] !== nothing
        snap_name = args["snapshot-name"]
        hot = args["hot"] == true
        snap_id = snapshot_session(String(args["snapshot"]);
            name=snap_name === nothing ? nothing : String(snap_name),
            hot=hot,
            public_key=public_key,
            secret_key=secret_key)
        println("$(GREEN)Snapshot created: $(snap_id)$(RESET)")
        return
    end

    # Create new session
    payload = with_os!(Dict{String,Any}("shell" => something(args["shell"], "bash")), TARGET_OS[])

    if args["network"] !== nothing
        payload["network_mode"] = args["network"]
    end

    if args["vcpu"] !== nothing
        payload["vcpu"] = args["vcpu"]
    end

    if get(args, "tmux", false)
        payload["multiplexer"] = "tmux"
    elseif get(args, "screen", false)
        payload["multiplexer"] = "screen"
    end

    # Add input files
    input_files = collect_input_files(args)
    if !isempty(input_files)
        payload["input_files"] = input_files
    end

    println("$(YELLOW)Creating session...$(RESET)")
    result = api_request("/sessions", public_key, secret_key, method="POST", data=payload)
    println("$(GREEN)Session created: $(something(first_id(result, "session_id", "id"), "N/A"))$(RESET)")
    println("$(YELLOW)(Interactive sessions require WebSocket - use un2 for full support)$(RESET)")
end

function print_cron_state(result, service_id::AbstractString)
    c = (result isa AbstractDict && haskey(result, "cron") && result["cron"] isa AbstractDict) ? result["cron"] : (result isa AbstractDict ? result : Dict{String,Any}())
    println("Cron for $(service_id)")
    if haskey(c, "paused") && c["paused"] !== nothing
        paused = c["paused"] == true
        why = get(c, "pause_reason", get(c, "paused_reason", nothing))
        if paused && why !== nothing && !isempty(string(why))
            println("  Paused: yes ($(why))")
        else
            println("  Paused: $(paused ? "yes" : "no")")
        end
    end
    if haskey(c, "unattended_runs") || haskey(c, "max_unattended")
        runs = get(c, "unattended_runs", nothing)
        max_u = get(c, "max_unattended", nothing)
        println("  Unattended runs: $(runs === nothing ? 0 : runs)/$(max_u === nothing ? "N/A" : max_u)")
    end
    nxt = get(c, "next_run_at", get(c, "next_run", nothing))
    println("  Next run: $((nxt !== nothing && !isempty(string(nxt))) ? nxt : "N/A")")
    entries = get(c, "entries", nothing)
    if entries isa AbstractVector && !isempty(entries)
        println("  Entries:")
        for e in entries
            if !(e isa AbstractDict)
                continue
            end
            sched = string(get(e, "schedule", "?"))
            cmd = string(get(e, "command", ""))
            enext = get(e, "next_run_at", nothing)
            suffix = (enext !== nothing && !isempty(string(enext))) ? "   (next $(enext))" : ""
            println("    $(rpad(sched, 16)) $(cmd)$(suffix)")
        end
    else
        println("  Entries: none")
    end
end

function cmd_service(args)
    cron_set_tuple = get(args, "cron-set-tuple", nothing)
    max_unattended_val = get(args, "max-unattended-val", nothing)
    fork_cron_count = get(args, "fork-cron-count", 0)
    if fork_cron_count > 1
        println(stderr, "$(RED)Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear$(RESET)")
        exit(1)
    end
    if max_unattended_val !== nothing && cron_set_tuple === nothing && get(args, "cron-sync", nothing) === nothing
        println(stderr, "$(RED)Error: --max-unattended applies to --cron-set or --cron-sync$(RESET)")
        exit(1)
    end
    if get(args, "no-start", false) && get(args, "fork", nothing) === nothing
        println(stderr, "$(RED)Error: --no-start applies to --fork$(RESET)")
        exit(1)
    end

    if get(args, "fork", nothing) !== nothing
        fork_id = try
            validate_resource_id(args["fork"])
        catch e
            println(stderr, "$(RED)Error: $(e)$(RESET)")
            exit(1)
        end
        fork_ports = if get(args, "ports", nothing) !== nothing
            parse_ports(args["ports"])
        else
            nothing
        end
        fork_vcpu = get(args, "vcpu", nothing)
        fork_network = get(args, "network", nothing)
        if fork_network !== nothing && !(fork_network in ("zerotrust", "semitrusted"))
            println(stderr, "$(RED)Error: --network must be zerotrust or semitrusted$(RESET)")
            exit(1)
        end
        fork_start = get(args, "no-start", false) ? false : nothing
        (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))
        result = service_fork(
            fork_id;
            name=get(args, "name", nothing),
            ports=fork_ports,
            vcpu=fork_vcpu,
            network_mode=fork_network,
            start=fork_start,
            public_key=public_key,
            secret_key=secret_key
        )
        if get(args, "json", false)
            println(JSON.json(result))
        else
            new_id = get(result, "service_id", get(result, "id", "N/A"))
            println("$(GREEN)Service forked: $(new_id)$(RESET)")
            if haskey(result, "name") && result["name"] !== nothing
                println("Name: $(result["name"])")
            end
            if haskey(result, "forked_from") && result["forked_from"] !== nothing
                println("Forked from: $(result["forked_from"])")
            end
            if haskey(result, "status") && result["status"] !== nothing
                println("Status: $(result["status"])")
            end
            if haskey(result, "url") && result["url"] !== nothing
                println("URL: $(result["url"])")
            end
        end
        return
    end

    if get(args, "cron", nothing) !== nothing
        cid = try
            validate_resource_id(args["cron"])
        catch e
            println(stderr, "$(RED)Error: $(e)$(RESET)")
            exit(1)
        end
        (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))
        result = service_cron_get(cid; public_key=public_key, secret_key=secret_key)
        if get(args, "json", false)
            println(JSON.json(result))
        else
            print_cron_state(result, cid)
        end
        return
    end

    if cron_set_tuple !== nothing
        (raw_id, sched, cmd) = cron_set_tuple
        cid = try
            validate_resource_id(raw_id)
        catch e
            println(stderr, "$(RED)Error: $(e)$(RESET)")
            exit(1)
        end
        if isempty(sched) || isempty(cmd)
            println(stderr, "$(RED)Error: --cron-set needs a non-empty schedule and command$(RESET)")
            exit(1)
        end
        (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))
        result = service_cron_set(cid, sched, cmd; max_unattended=max_unattended_val, public_key=public_key, secret_key=secret_key)
        if get(args, "json", false)
            println(JSON.json(result))
        else
            println("$(GREEN)Cron updated$(RESET)")
            print_cron_state(result, cid)
        end
        return
    end

    if get(args, "cron-sync", nothing) !== nothing
        cid = try
            validate_resource_id(args["cron-sync"])
        catch e
            println(stderr, "$(RED)Error: $(e)$(RESET)")
            exit(1)
        end
        (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))
        result = service_cron_sync(cid; max_unattended=max_unattended_val, public_key=public_key, secret_key=secret_key)
        if get(args, "json", false)
            println(JSON.json(result))
        else
            println("$(GREEN)Cron updated$(RESET)")
            print_cron_state(result, cid)
        end
        return
    end

    if get(args, "cron-clear", nothing) !== nothing
        cid = try
            validate_resource_id(args["cron-clear"])
        catch e
            println(stderr, "$(RED)Error: $(e)$(RESET)")
            exit(1)
        end
        (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))
        result = service_cron_clear(cid; public_key=public_key, secret_key=secret_key)
        if get(args, "json", false)
            println(JSON.json(result))
        else
            println("$(GREEN)Cron cleared for $(cid)$(RESET)")
        end
        return
    end

    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))

    # Handle env subcommand
    if get(args, "env-action", nothing) !== nothing
        cmd_service_env(args)
        return
    end

    if args["list"]
        result = api_request("/services", public_key, secret_key)
        services = get(result, "services", [])
        if isempty(services)
            println("No services")
        else
            @printf("%-20s %-15s %-10s %-15s %s\n", "ID", "Name", "Status", "Ports", "Domains")
            for s in services
                ports = join(get(s, "ports", []), ',')
                domains = join(get(s, "custom_domains", get(s, "domains", [])), ',')
                @printf("%-20s %-15s %-10s %-15s %s\n",
                    get(s, "id", "N/A"),
                    get(s, "name", "N/A"),
                    get(s, "status", "N/A"),
                    ports, domains)
            end
        end
        return
    end

    if args["info"] !== nothing
        result = api_request("/services/$(validate_resource_id(args["info"]))", public_key, secret_key)
        println(JSON.json(result, 2))
        return
    end

    if args["logs"] !== nothing
        result = api_request("/services/$(validate_resource_id(args["logs"]))/logs?all=true", public_key, secret_key)
        println(get(result, "log", get(result, "logs", "")))
        return
    end

    if get(args, "tail", nothing) !== nothing
        result = api_request("/services/$(validate_resource_id(args["tail"]))/logs", public_key, secret_key)
        println(get(result, "log", get(result, "logs", "")))
        return
    end

    if args["sleep"] !== nothing
        api_request("/services/$(validate_resource_id(args["sleep"]))/freeze", public_key, secret_key, method="POST")
        println("$(GREEN)Service frozen: $(args["sleep"])$(RESET)")
        return
    end

    if args["wake"] !== nothing
        api_request("/services/$(validate_resource_id(args["wake"]))/unfreeze", public_key, secret_key, method="POST")
        println("$(GREEN)Service unfreezing: $(args["wake"])$(RESET)")
        return
    end

    if args["destroy"] !== nothing
        api_request_with_sudo("/services/$(validate_resource_id(args["destroy"]))", public_key, secret_key, method="DELETE")
        println("$(GREEN)Service destroyed: $(args["destroy"])$(RESET)")
        return
    end

    if args["lock"] !== nothing
        service_lock(String(args["lock"]); public_key=public_key, secret_key=secret_key)
        println("$(GREEN)Service locked: $(args["lock"])$(RESET)")
        return
    end

    if args["unlock"] !== nothing
        service_unlock(String(args["unlock"]); public_key=public_key, secret_key=secret_key)
        println("$(GREEN)Service unlocked: $(args["unlock"])$(RESET)")
        return
    end

    if args["redeploy"] !== nothing
        payload = Dict{String,Any}()
        if args["bootstrap"] !== nothing
            payload["bootstrap"] = args["bootstrap"]
        end
        if args["bootstrap-file"] !== nothing
            bootstrap_file = args["bootstrap-file"]
            if isfile(bootstrap_file)
                payload["bootstrap_content"] = read(bootstrap_file, String)
            else
                println(stderr, "$(RED)Error: Bootstrap file not found: $bootstrap_file$(RESET)")
                exit(1)
            end
        end
        input_files = collect_input_files(args)
        if !isempty(input_files)
            payload["input_files"] = input_files
        end
        api_request("/services/$(validate_resource_id(args["redeploy"]))/redeploy", public_key, secret_key, method="POST", data=payload)
        println("$(GREEN)Service redeploying: $(args["redeploy"])$(RESET)")
        return
    end

    if args["snapshot"] !== nothing
        snap_name = args["snapshot-name"]
        hot = args["hot"] == true
        snap_id = snapshot_service(String(args["snapshot"]);
            name=snap_name === nothing ? nothing : String(snap_name),
            hot=hot,
            public_key=public_key,
            secret_key=secret_key)
        println("$(GREEN)Snapshot created: $(snap_id)$(RESET)")
        return
    end

    if args["resize"] !== nothing
        vcpu = args["vcpu"]
        if vcpu === nothing || vcpu <= 0
            println(stderr, "$(RED)Error: --resize requires --vcpu N (1-8)$(RESET)")
            exit(1)
        end
        api_request_patch("/services/$(validate_resource_id(args["resize"]))", public_key, secret_key, data=Dict("vcpu" => vcpu))
        ram = vcpu * 2
        println("$(GREEN)Service resized to $(vcpu) vCPU, $(ram) GB RAM$(RESET)")
        return
    end

    add_domain_id = get(args, "add-domain", nothing)
    remove_domain_id = get(args, "remove-domain", nothing)
    set_domains_id = get(args, "set-domains", nothing)
    if add_domain_id !== nothing || remove_domain_id !== nothing || set_domains_id !== nothing
        target_id = add_domain_id !== nothing ? add_domain_id : (remove_domain_id !== nothing ? remove_domain_id : set_domains_id)
        flag = add_domain_id !== nothing ? "--add-domain" : (remove_domain_id !== nothing ? "--remove-domain" : "--set-domains")
        action = add_domain_id !== nothing ? "add" : (remove_domain_id !== nothing ? "remove" : "custom_domains")
        if args["domains"] === nothing
            println(stderr, "$(RED)Error: --domains required with $flag$(RESET)")
            exit(1)
        end
        domain_list = String[String(strip(d)) for d in split(args["domains"], ',') if !isempty(strip(d))]
        if action != "custom_domains" && isempty(domain_list)
            println(stderr, "$(RED)Error: --domains requires at least one domain with $flag$(RESET)")
            exit(1)
        end
        result = api_request("/services/$(validate_resource_id(target_id))/domains", public_key, secret_key, method="PUT", data=Dict(action => domain_list))
        println("$(GREEN)Service domains updated: $target_id$(RESET)")
        println(JSON.json(result, 2))
        return
    end

    set_uod = get(args, "set-unfreeze-on-demand", nothing)
    if set_uod !== nothing && !isempty(set_uod)
        if length(set_uod) != 2 || isempty(string(set_uod[1])) || isempty(string(set_uod[2]))
            println(stderr, "$(RED)Error: --set-unfreeze-on-demand requires <service_id> <true|false>$(RESET)")
            exit(1)
        end
        svc_id = String(set_uod[1])
        val_lower = lowercase(String(set_uod[2]))
        if val_lower == "true" || val_lower == "1"
            enabled = true
        elseif val_lower == "false" || val_lower == "0"
            enabled = false
        else
            println(stderr, "$(RED)Error: --set-unfreeze-on-demand requires true or false, got: $(set_uod[2])$(RESET)")
            exit(1)
        end
        api_request_patch("/services/$(validate_resource_id(svc_id))", public_key, secret_key, data=Dict("unfreeze_on_demand" => enabled))
        println("$(GREEN)Service unfreeze_on_demand set to $(enabled): $(svc_id)$(RESET)")
        return
    end

    for (opt_name, field_name, enabled_val) in (
        ("show-freeze-page", "show_freeze_page", true),
        ("no-show-freeze-page", "show_freeze_page", false),
        ("auto-unfreeze", "unfreeze_on_demand", true),
        ("no-auto-unfreeze", "unfreeze_on_demand", false),
    )
        toggle_id = get(args, opt_name, nothing)
        if toggle_id !== nothing
            svc_id = String(toggle_id)
            if isempty(svc_id)
                println(stderr, "$(RED)Error: --$(opt_name) requires a service ID$(RESET)")
                exit(1)
            end
            api_request_patch("/services/$(validate_resource_id(svc_id))", public_key, secret_key, data=Dict(field_name => enabled_val))
            println("$(GREEN)Service $(field_name) set to $(enabled_val): $(svc_id)$(RESET)")
            return
        end
    end

    exec_arg = get(args, "execute", nothing)
    if exec_arg !== nothing && !isempty(exec_arg)
        if length(exec_arg) != 2 || isempty(string(exec_arg[1])) || isempty(string(exec_arg[2]))
            println(stderr, "$(RED)Error: --execute requires service ID and command$(RESET)")
            exit(1)
        end
        result = service_execute(String(exec_arg[1]), String(exec_arg[2]); public_key=public_key, secret_key=secret_key)
        if result isa AbstractDict && (!haskey(result, "stdout") || result["stdout"] === nothing) && haskey(result, "result") && result["result"] isa AbstractDict
            merged = Dict{String,Any}()
            for (k, v) in result
                merged[string(k)] = v
            end
            for (k, v) in result["result"]
                merged[string(k)] = v
            end
            haskey(result, "status") && (merged["status"] = result["status"])
            haskey(result, "job_id") && (merged["job_id"] = result["job_id"])
            result = merged
        end
        out = result isa AbstractDict ? get(result, "stdout", nothing) : nothing
        err = result isa AbstractDict ? get(result, "stderr", nothing) : nothing
        if out !== nothing && !isempty(string(out))
            print(string(out))
        end
        if err !== nothing && !isempty(string(err))
            print(stderr, string(err))
        end
        raw_code = result isa AbstractDict ? get(result, "exit_code", 0) : 1
        exit_code = raw_code === nothing ? 0 :
            raw_code isa Integer ? Int(raw_code) :
            raw_code isa AbstractFloat ? (isinteger(raw_code) ? Int(raw_code) : 1) :
            something(tryparse(Int, string(raw_code)), 1)
        status = result isa AbstractDict ? get(result, "status", nothing) : nothing
        if status !== nothing && string(status) in ("failed", "timeout", "cancelled")
            println(stderr, "$(RED)Error: job $(status)$(RESET)")
            if exit_code == 0
                exit_code = 1
            end
        end
        final_code = exit_code == 0 ? 0 : (1 <= exit_code <= 255 ? exit_code : 1)
        exit(final_code)
    end

    if args["dump-bootstrap"] !== nothing
        println(stderr, "Fetching bootstrap script from $(args["dump-bootstrap"])...")
        payload = Dict("command" => "cat /tmp/bootstrap.sh")
        result = api_request("/services/$(validate_resource_id(args["dump-bootstrap"]))/execute", public_key, secret_key, method="POST", data=payload)
        result = await_service_exec_job(result, public_key, secret_key)

        if haskey(result, "stdout") && !isempty(result["stdout"])
            bootstrap = result["stdout"]
            if args["dump-file"] !== nothing
                # Write to file
                try
                    # Atomic write (symlinks refused); bootstrap is a script: owner-only 0700
                    write_private_atomic(args["dump-file"], bootstrap; mode=0o700)
                    println("Bootstrap saved to $(args["dump-file"])")
                catch e
                    println(stderr, "$(RED)Error: Could not write to $(args["dump-file"]): $e$(RESET)")
                    exit(1)
                end
            else
                # Print to stdout
                print(bootstrap)
            end
        else
            println(stderr, "$(RED)Error: Failed to fetch bootstrap (service not running or no bootstrap file)$(RESET)")
            exit(1)
        end
        return
    end

    # Create new service
    if args["name"] !== nothing
        payload = with_os!(Dict{String,Any}("name" => args["name"]), TARGET_OS[])

        if args["ports"] !== nothing
            ports = parse_ports(args["ports"])
            payload["ports"] = ports
        end

        if args["domains"] !== nothing
            domains = [strip(d) for d in split(args["domains"], ',')]
            payload["custom_domains"] = domains
        end

        if args["type"] !== nothing
            payload["service_type"] = args["type"]
        end

        if args["bootstrap"] !== nothing
            payload["bootstrap"] = args["bootstrap"]
        end

        if args["bootstrap-file"] !== nothing
            bootstrap_file = args["bootstrap-file"]
            if isfile(bootstrap_file)
                payload["bootstrap_content"] = read(bootstrap_file, String)
            else
                println(stderr, "$(RED)Error: Bootstrap file not found: $bootstrap_file$(RESET)")
                exit(1)
            end
        end

        if args["network"] !== nothing
            payload["network_mode"] = args["network"]
        end

        if args["vcpu"] !== nothing
            payload["vcpu"] = args["vcpu"]
        end

        if get(args, "unfreeze-on-demand", false)
            payload["unfreeze_on_demand"] = true
        end

        # Add input files
        input_files = collect_input_files(args)
        if !isempty(input_files)
            payload["input_files"] = input_files
        end

        result = api_request("/services", public_key, secret_key, method="POST", data=payload)
        service_id = first_id(result, "service_id", "id")
        println("$(GREEN)Service created: $(something(service_id, "N/A"))$(RESET)")
        println("Name: $(get(result, "name", "N/A"))")
        if haskey(result, "url")
            println("URL: $(result["url"])")
        end

        # Auto-set vault if env vars were provided
        vault_envs = something(args["vault-env"], String[])
        vault_env_file = get(args, "env-file", nothing)
        if service_id !== nothing && (!isempty(vault_envs) || vault_env_file !== nothing)
            env_content = build_env_content(vault_envs, vault_env_file)
            if !isempty(env_content)
                if service_env_set(service_id, env_content, public_key, secret_key)
                    println("$(GREEN)Vault configured with environment variables$(RESET)")
                else
                    println("$(YELLOW)Warning: Failed to set vault$(RESET)")
                end
            end
        end
        return
    end

    println(stderr, "$(RED)Error: Use --name to create, or --list, --info, --logs, --tail, --freeze, --unfreeze, --destroy$(RESET)")
    exit(1)
end

# Headers for POST /keys/validate with an empty body, HMAC-signed when we hold a secret.
function key_validate_headers(public_key::String, secret_key)
    headers = ["Authorization" => "Bearer $public_key", "Content-Type" => "application/json"]
    if secret_key !== nothing && !isempty(secret_key)
        ts = Int64(floor(time()))
        push!(headers, "X-Timestamp" => string(ts))
        push!(headers, "X-Signature" => compute_signature(secret_key, ts, "POST", "/keys/validate", ""))
    end
    return headers
end

function validate_key(api_key::String, secret_key=nothing)
    url = API_BASE * "/keys/validate"
    headers = key_validate_headers(api_key, secret_key)

    response = try
        HTTP.post(url, headers, "", redirect=false, connect_timeout=30, readtimeout=300, status_exception=false, retry=false)
    catch e
        println(stderr, "$(RED)Error: request to $url failed: $e$(RESET)")
        return 1
    end
    code = response.status
    data = try
        d = JSON.parse(String(response.body))
        d isa AbstractDict ? d : Dict{String,Any}()
    catch
        Dict{String,Any}()
    end

    if code == 200
        state = string(get(data, "status", get(data, "valid", false) == true ? "active" : "invalid"))
        reason = "status $state"
    elseif code == 401
        reason = string(get(data, "error", "unauthorized"))
        state = reason in (":expired", "expired") ? "expired" :
                reason in (":suspended", "suspended") ? "suspended" : "invalid"
    elseif is_credit_or_rate_response(code, JSON.json(data))
        # response.body was consumed by String() above; rebuild from parsed data
        print_api_error(api_error_from_response(code, JSON.json(data), HTTP.header(response, "Retry-After", "")))
        return 4
    else
        msg = get(data, "error", get(data, "message", nothing))
        println(stderr, "$(RED)Error: HTTP $code$(msg === nothing ? "" : " $msg")$(RESET)")
        return 4
    end

    if state == "expired"
        println("$(RED)Expired$(RESET)")
        println("Public Key: $api_key")
        println("$(YELLOW)To buy credit: Visit $(PORTAL_BASE)/buy-credit?key=$(api_key)$(RESET)")
        return 3
    elseif state == "suspended"
        println("$(RED)Suspended$(RESET)")
        println("Public Key: $api_key")
        return 3
    elseif state != "active"
        println("$(RED)Invalid$(RESET)")
        println("Public Key: $api_key")
        println("Reason: $reason")
        return 3
    end

    expires = "N/A"
    remaining = "N/A"
    vt = get(data, "valid_through", nothing)
    if vt isa Real
        secs = Int64(fld(Int64(round(vt)), 1000))
        expires = Dates.format(Dates.unix2datetime(secs), "yyyy-mm-ddTHH:MM:SS") * "Z"
        left = secs - Int64(floor(time()))
        remaining = left <= 0 ? "expired" :
            "$(div(left, 86400))d $(div(rem(left, 86400), 3600))h $(div(rem(left, 3600), 60))m"
    end
    # Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
    b = get(data, "billing", nothing)
    tier = get(data, "tier", nothing)
    billing = (b isa AbstractString && !isempty(b)) ? String(b) :
              tier isa Real ? (tier == -1 ? "free" : tier == 0 ? "demo" : "credit") : "N/A"
    conc = get(data, "concurrency", nothing)
    credit = get(data, "credit_balance_usd", nothing)
    status = get(data, "status", nothing)
    println("$(GREEN)Valid$(RESET)")
    println("Public Key: $api_key")
    println("Billing: $billing")
    println("Concurrency: $(conc isa Real ? Int64(round(conc)) : "N/A")")
    if billing == "credit" && credit isa AbstractString
        println("Credit: \$$(credit)")
    end
    println("Status: $(status === nothing ? "N/A" : status)")
    println("Expires: $expires")
    println("Time Remaining: $remaining")
    return 0
end

# nothing when HOME is unset/empty: our cache is skipped (no "." fallback).
function get_languages_cache_path()::Union{String, Nothing}
    home = get(ENV, "HOME", "")
    isempty(home) && return nothing
    return joinpath(home, ".unsandbox", "languages.json")
end

function load_languages_cache()::Union{Vector{String}, Nothing}
    cache_path = get_languages_cache_path()

    if cache_path === nothing || islink(cache_path) || !isfile(cache_path)
        return nothing
    end

    try
        content = read(cache_path, String)
        data = JSON.parse(content)
        timestamp = get(data, "timestamp", 0)
        now = Int64(floor(time()))

        if now - timestamp < LANGUAGES_CACHE_TTL
            langs = get(data, "languages", [])
            return [string(l) for l in langs]
        else
            return nothing
        end
    catch
        return nothing
    end
end

function save_languages_cache(languages::Vector)
    cache_path = get_languages_cache_path()
    cache_path === nothing && return nothing
    cache_dir = dirname(cache_path)

    timestamp = Int64(floor(time()))
    data = Dict("languages" => languages, "timestamp" => timestamp)

    try
        islink(cache_dir) && error("Refusing symlinked directory: $cache_dir")
        if !isdir(cache_dir)
            mkpath(cache_dir)
            chmod(cache_dir, 0o700)
        end
        # Atomic 0600 temp + rename; symlinked targets refused
        write_private_atomic(cache_path, JSON.json(data))
    catch
        # Ignore write errors (best-effort cache)
    end
end

function cmd_languages(args)
    # Try to load from cache first
    langs = load_languages_cache()

    if langs === nothing
        # Cache miss or expired, fetch from API
        (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))
        result = api_request("/languages", public_key, secret_key)
        langs = get(result, "languages", [])
        save_languages_cache(langs)
    end

    if args["json"]
        println(JSON.json(langs))
    else
        for lang in langs
            println(lang)
        end
    end
end

# The accounts.csv the credentials came from, or nothing (flags / environment
# variables). Mirrors get_api_keys / get_credentials tiers.
function credentials_csv_path(args_key, account_index::Int)
    if args_key !== nothing && !isempty(string(args_key)) && !isempty(get(ENV, "UNSANDBOX_SECRET_KEY", ""))
        return nothing
    end
    idx = account_index >= 0 ? account_index : CLI_ACCOUNT_INDEX[]
    if idx < 0
        if !isempty(get(ENV, "UNSANDBOX_PUBLIC_KEY", "")) && !isempty(get(ENV, "UNSANDBOX_SECRET_KEY", ""))
            return nothing
        end
        idx = parse_env_account_index()
    end
    for path in [joinpath(homedir(), ".unsandbox", "accounts.csv"), "accounts.csv"]
        accts = load_accounts_csv(path)
        if 0 <= idx && idx < length(accts)
            return path
        end
    end
    return nothing
end

# Strict basename check for server-supplied artifact filenames (matches C's
# is_safe_artifact_filename): rejects nothing/non-strings, empty, ".", "..", a
# leading '-', path separators ('/', '\\'), control characters (< 0x20, 0x7F)
# and names longer than 255 bytes. joinpath would otherwise drop out_dir for a
# rooted name.
function is_safe_artifact_filename(name)
    name isa AbstractString || return false
    (isempty(name) || name == "." || name == "..") && return false
    startswith(name, "-") && return false
    ncodeunits(name) > 255 && return false
    for b in codeunits(name)
        (b == 0x2f || b == 0x5c || b < 0x20 || b == 0x7f) && return false
    end
    return true
end

# Atomic private write: refuse symlinks (dangling ones too), create a random
# temp in our target's directory via mktemp (mkstemp: O_CREAT|O_EXCL, 0600)
# BEFORE any content is written, flush/close, chmod to mode (0600 default,
# 0700 for executables), then rename over our target. Content may be a string
# or raw bytes. Our temp is removed on any error. Throws on failure.
function write_private_atomic(path::AbstractString,
                              content::Union{AbstractString,AbstractVector{UInt8}};
                              mode::Integer=0o600)
    islink(path) && error("Refusing to follow symlink: $path")
    (tmp_path, tmp_io) = mktemp(dirname(abspath(path)); cleanup=false)
    try
        chmod(tmp_path, 0o600)
        write(tmp_io, content)
        flush(tmp_io)
        close(tmp_io)
        mode == 0o600 || chmod(tmp_path, mode)
        mv(tmp_path, path; force=true)
    catch
        isopen(tmp_io) && close(tmp_io)
        rm(tmp_path; force=true)
        rethrow()
    end
    return nothing
end

# Replace the secret on the line whose first field equals public_key. Every other
# line, field, comment and the order stay as they are. Refuses symlinks; random
# O_EXCL 0600 temp + rename (write_private_atomic).
function rewrite_accounts_csv(path::String, public_key::String, new_secret::String)::Bool
    lines = split(read(path, String), "\n")
    idx = findfirst(lines) do line
        t = strip(line)
        fields = split(line, ",")
        !isempty(t) && !startswith(t, "#") && length(fields) >= 2 && strip(fields[1]) == public_key
    end
    idx === nothing && return false
    fields = split(lines[idx], ",")
    fields[2] = new_secret
    lines[idx] = join(fields, ",")
    try
        write_private_atomic(path, join(lines, "\n"))
    catch
        return false
    end
    return true
end

# un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
function cmd_key_rotate(args)
    account_index = something(get(args, "account", nothing), -1)
    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=account_index)
    path = "/keys/self/rotate-secret"
    body = "{}"
    unsandbox_dir = joinpath(homedir(), ".unsandbox")
    challenge_file = joinpath(unsandbox_dir, "rotate-" * bytes2hex(sha256(public_key))[1:16] * ".challenge")

    function post(otp=nothing, challenge=nothing)
        ts = Int64(floor(time()))
        headers = [
            "Authorization" => "Bearer $public_key",
            "X-Timestamp" => string(ts),
            "X-Signature" => compute_signature(secret_key, ts, "POST", path, body),
            "Content-Type" => "application/json"
        ]
        if otp !== nothing
            push!(headers, "X-Sudo-OTP" => otp)
            push!(headers, "X-Sudo-Challenge" => something(challenge, ""))
        end
        return HTTP.post(API_BASE * path, headers, body; redirect=false, connect_timeout=30, readtimeout=120, status_exception=false)
    end

    function parse_body(resp)
        try
            data = JSON.parse(String(copy(resp.body)))
            return data isa AbstractDict ? data : Dict{String,Any}()
        catch
            return Dict{String,Any}()
        end
    end

    function fail(resp)
        data = parse_body(resp)
        if resp.status == 403 && get(data, "error", nothing) == "email_required"
            println(stderr, "Error: this key has no email; add one or use POST /keys/recover")
            exit(3)
        end
        if resp.status == 401
            println(stderr, "Error: authentication failed")
            exit(3)
        end
        if is_credit_or_rate_response(resp)
            print_api_error(api_error_from_response(resp))
            exit(4)
        end
        msg = something(get(data, "message", nothing), get(data, "error", nothing), "HTTP $(resp.status)")
        println(stderr, "Error: $msg")
        exit(4)
    end

    otp_arg = get(args, "otp", nothing)
    if otp_arg !== nothing
        if !isfile(challenge_file)
            println(stderr, "Error: no rotation in progress; run: un key --rotate")
            exit(2)
        end
        challenge = strip(read(challenge_file, String))
        resp = post(String(strip(otp_arg)), String(challenge))
        # Keep the challenge on 400/401/403/429/5xx so the user can retry; only
        # drop it on success or when the server says it is gone (404/410).
        if (200 <= resp.status < 300) || resp.status == 404 || resp.status == 410
            rm(challenge_file; force=true)
        end
    else
        resp = post()
        if resp.status == 428
            challenge = string(something(get(parse_body(resp), "challenge_id", nothing), ""))
            if stdin isa Base.TTY
                println(stderr, "One-time code emailed to the key owner.")
                print(stderr, "Code: ")
                flush(stderr)
                otp = String(strip(something(readline(stdin), "")))
                if isempty(otp)
                    println(stderr, "Error: cancelled")
                    exit(1)
                end
                resp = post(otp, challenge)
            else
                mkpath(unsandbox_dir; mode=0o700)
                chmod(unsandbox_dir, 0o700)
                # Refuses symlinks; random O_EXCL 0600 temp in our same dir,
                # then atomic rename into place
                try
                    write_private_atomic(challenge_file, challenge)
                catch e
                    println(stderr, "Error: cannot write $challenge_file: $e")
                    exit(1)
                end
                println("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
                exit(0)
            end
        end
    end

    resp.status == 200 || fail(resp)
    new_secret = get(parse_body(resp), "secret", nothing)
    if new_secret === nothing || isempty(string(new_secret))
        println(stderr, "Error: API returned no secret")
        exit(4)
    end
    new_secret = string(new_secret)

    csv_path = credentials_csv_path(args["api-key"], account_index)
    if csv_path !== nothing && rewrite_accounts_csv(csv_path, public_key, new_secret)
        println("Secret rotated. Updated $csv_path (public key $public_key).")
    else
        println("New secret (shown once, store it now): $new_secret")
        println("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")
    end
    exit(0)
end

function cmd_key(args)
    if get(args, "rotate", false)
        cmd_key_rotate(args)
    end
    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))
    api_key = public_key

    # Handle --buy-credit: open our portal's buy credit page
    if args["buy-credit"]
        try
            buy_credit_url = "$(PORTAL_BASE)/buy-credit?key=$(HTTP.URIs.escapeuri(public_key))"

            println("Opening buy credit page in browser...")
            println("If browser doesn't open, visit: $buy_credit_url")

            # Only plain http(s) URLs with a non-empty host and no whitespace /
            # control characters reach an opener, and never through a shell
            # (Windows: rundll32, not cmd /c start; backtick cmds are argv).
            if !occursin(r"\Ahttps?://[^/?#]+"i, buy_credit_url) || occursin(r"[\s\x00-\x1f\x7f]", buy_credit_url)
                println(stderr, "$(RED)Error: refusing to open unexpected URL$(RESET)")
                exit(1)
            end

            # Try to open browser
            if Sys.isapple()
                run(`open $buy_credit_url`)
            elseif Sys.islinux()
                try
                    run(`xdg-open $buy_credit_url`)
                catch
                    try
                        run(`sensible-browser $buy_credit_url`)
                    catch
                        # Already printed the URL
                    end
                end
            elseif Sys.iswindows()
                run(`rundll32 url.dll,FileProtocolHandler $buy_credit_url`)
            end

            exit(0)
        catch e
            println(stderr, "$(RED)Error: Failed to validate key: $e$(RESET)")
            exit(1)
        end
    end

    # Default: validate and display key info
    exit(validate_key(api_key, secret_key))
end

function collect_input_files(args)
    input_files = Dict{String,Any}[]
    files = get(args, "files", nothing)
    if files !== nothing
        for filepath in files
            if !isfile(filepath)
                println(stderr, "$(RED)Error: Input file not found: $filepath$(RESET)")
                exit(1)
            end
            push!(input_files, Dict{String,Any}(
                "filename" => basename(filepath),
                "content" => base64encode(read(filepath))
            ))
        end
    end
    file_paths = get(args, "file-path", nothing)
    if file_paths !== nothing
        for filepath in file_paths
            if !isfile(filepath)
                println(stderr, "$(RED)Error: Input file not found: $filepath$(RESET)")
                exit(1)
            end
            push!(input_files, Dict{String,Any}(
                "filename" => filepath,
                "content" => base64encode(read(filepath))
            ))
        end
    end
    return input_files
end

# First positional token of argv, skipping global options and their values.
function first_positional(argv)
    takes_value = ("-k", "--api-key", "--account", "-n", "--network", "-e", "--env", "-f", "--file", "--files", "-F", "--file-path", "-o", "--output", "--output-dir", "-s", "--language")
    i = 1
    while i <= length(argv)
        a = argv[i]
        if a in takes_value
            i += 2
        elseif startswith(a, "-")
            i += 1
        else
            return a
        end
    end
    return nothing
end

# Consume leading global --os OS / --os=OS: validates and sets TARGET_OS,
# exits non-zero on a missing or invalid value. Returns the remaining args.
function take_os_flag(argv::Vector{String})::Vector{String}
    rest = copy(argv)
    while !isempty(rest) && (rest[1] == "--os" || startswith(rest[1], "--os="))
        if rest[1] == "--os"
            if length(rest) < 2
                println(stderr, "$(RED)Error: --os requires a value: linux or freebsd$(RESET)")
                exit(1)
            end
            value = rest[2]
            rest = rest[3:end]
        else
            value = rest[1][6:end]
            rest = rest[2:end]
        end
        try
            TARGET_OS[] = normalize_os(value)
        catch
            println(stderr, "$(RED)Error: invalid --os '$value' (expected linux or freebsd)$(RESET)")
            exit(1)
        end
    end
    return rest
end

# Strip --account N / --account=N from argv before subcommand dispatch (including paas),
# validating strictly as a non-negative integer and recording CLI_ACCOUNT_INDEX.
function take_account_flag(argv::Vector{String})::Vector{String}
    rest = String[]
    i = 1
    while i <= length(argv)
        arg = argv[i]
        if arg == "--"
            append!(rest, argv[i:end])
            break
        elseif arg == "--account"
            if i + 1 > length(argv)
                println(stderr, "$(RED)Error: --account requires a non-negative integer$(RESET)")
                exit(1)
            end
            CLI_ACCOUNT_INDEX[] = parse_cli_account_index(argv[i + 1])
            i += 2
        elseif startswith(arg, "--account=")
            val = arg[length("--account=") + 1:end]
            CLI_ACCOUNT_INDEX[] = parse_cli_account_index(val)
            i += 1
        else
            push!(rest, arg)
            i += 1
        end
    end
    return rest
end

function main()
    argv = take_os_flag(take_account_flag(collect(String, ARGS)))
    if !isempty(argv) && argv[1] == "paas"
        exit(cmd_paas(argv[2:end]; account_index=CLI_ACCOUNT_INDEX[]))
    end
    cron_set_extracted = nothing
    max_unattended_extracted = nothing
    fork_cron_count = 0
    if first_positional(argv) == "service"
        cleaned_argv = String[]
        idx = 1
        while idx <= length(argv)
            tok = argv[idx]
            if tok == "--"
                while idx <= length(argv)
                    push!(cleaned_argv, argv[idx])
                    idx += 1
                end
                break
            elseif tok == "--fork"
                if idx + 1 > length(argv) || isempty(argv[idx + 1]) || startswith(argv[idx + 1], "-")
                    println(stderr, "$(RED)Error: --fork requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok, argv[idx + 1])
                idx += 2
            elseif startswith(tok, "--fork=")
                if isempty(tok[length("--fork=") + 1:end])
                    println(stderr, "$(RED)Error: --fork requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok)
                idx += 1
            elseif tok == "--cron"
                if idx + 1 > length(argv) || isempty(argv[idx + 1]) || startswith(argv[idx + 1], "-")
                    println(stderr, "$(RED)Error: --cron requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok, argv[idx + 1])
                idx += 2
            elseif startswith(tok, "--cron=")
                if isempty(tok[length("--cron=") + 1:end])
                    println(stderr, "$(RED)Error: --cron requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok)
                idx += 1
            elseif tok == "--cron-set"
                if idx + 3 > length(argv) || isempty(argv[idx + 1]) || startswith(argv[idx + 1], "-")
                    println(stderr, "$(RED)Error: --cron-set requires ID, SCHEDULE, and COMMAND$(RESET)")
                    exit(1)
                end
                cron_set_extracted = (argv[idx + 1], argv[idx + 2], argv[idx + 3])
                fork_cron_count += 1
                idx += 4
            elseif startswith(tok, "--cron-set=")
                val = tok[length("--cron-set=") + 1:end]
                if isempty(val) || idx + 2 > length(argv)
                    println(stderr, "$(RED)Error: --cron-set requires ID, SCHEDULE, and COMMAND$(RESET)")
                    exit(1)
                end
                cron_set_extracted = (val, argv[idx + 1], argv[idx + 2])
                fork_cron_count += 1
                idx += 3
            elseif tok == "--cron-sync"
                if idx + 1 > length(argv) || isempty(argv[idx + 1]) || startswith(argv[idx + 1], "-")
                    println(stderr, "$(RED)Error: --cron-sync requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok, argv[idx + 1])
                idx += 2
            elseif startswith(tok, "--cron-sync=")
                if isempty(tok[length("--cron-sync=") + 1:end])
                    println(stderr, "$(RED)Error: --cron-sync requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok)
                idx += 1
            elseif tok == "--cron-clear"
                if idx + 1 > length(argv) || isempty(argv[idx + 1]) || startswith(argv[idx + 1], "-")
                    println(stderr, "$(RED)Error: --cron-clear requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok, argv[idx + 1])
                idx += 2
            elseif startswith(tok, "--cron-clear=")
                if isempty(tok[length("--cron-clear=") + 1:end])
                    println(stderr, "$(RED)Error: --cron-clear requires a service ID$(RESET)")
                    exit(1)
                end
                fork_cron_count += 1
                push!(cleaned_argv, tok)
                idx += 1
            elseif tok == "--max-unattended" || startswith(tok, "--max-unattended=")
                raw_mu = if tok == "--max-unattended"
                    if idx + 1 > length(argv)
                        println(stderr, "$(RED)Error: --max-unattended requires an integer between 1 and 100$(RESET)")
                        exit(1)
                    end
                    idx += 1
                    argv[idx]
                else
                    tok[length("--max-unattended=") + 1:end]
                end
                mu_val = occursin(r"^[0-9]+$", raw_mu) ? tryparse(Int, raw_mu) : nothing
                if mu_val === nothing || mu_val < 1 || mu_val > 100
                    println(stderr, "$(RED)Error: --max-unattended must be an integer between 1 and 100 (got '$(raw_mu)')$(RESET)")
                    exit(1)
                end
                max_unattended_extracted = mu_val
                idx += 1
            else
                push!(cleaned_argv, tok)
                idx += 1
            end
        end
        argv = cleaned_argv
    end
    s = ArgParseSettings(description="Unsandbox CLI - Execute code in secure sandboxes")

    # ArgParse binds an optional positional before any command, so `un.jl key`
    # would land in source_file; declare source_file only when no command leads.
    if !(first_positional(argv) in ("session", "service", "languages", "key", "image", "snapshot"))
        @add_arg_table! s begin
            "source_file"
                help = "Source file to execute"
                required = false
        end
    end

    @add_arg_table! s begin
        "--api-key", "-k"
            help = "API key (or set UNSANDBOX_API_KEY)"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
        "--language", "-s"
            help = "Language for inline code (source_file is then the code)"
        "--os"
            help = "Target OS: linux (default) or freebsd (execute, session, service); global, before any command"
        "--network", "-n"
            help = "Network mode"
            arg_type = String
            range_tester = x -> x in ["zerotrust", "semitrusted"]
        "--env", "-e"
            help = "Set environment variable (KEY=VALUE)"
            action = :append_arg
        "--files", "--file", "-f"
            help = "Add input file"
            action = :append_arg
            dest_name = "files"
        "--file-path", "-F"
            help = "Add input file preserving relative path"
            action = :append_arg
            dest_name = "file-path"
        "--artifacts", "-a"
            help = "Return artifacts"
            action = :store_true
        "--output-dir", "--output", "-o"
            help = "Output directory for artifacts"
        "session"
            help = "Manage interactive sessions"
            action = :command
        "service"
            help = "Manage persistent services"
            action = :command
        "languages"
            help = "List available programming languages"
            action = :command
        "key"
            help = "Check API key validity and expiration"
            action = :command
        "image"
            help = "Manage images"
            action = :command
        "snapshot"
            help = "Manage snapshots"
            action = :command
    end

    @add_arg_table! s["snapshot"] begin
        "--list", "-l"
            help = "List all snapshots"
            action = :store_true
        "--info"
            help = "Get snapshot details"
        "--delete"
            help = "Delete a snapshot"
        "--lock"
            help = "Lock snapshot to prevent deletion"
        "--unlock"
            help = "Unlock snapshot"
        "--restore"
            help = "Restore from snapshot"
        "--clone"
            help = "Clone snapshot to session/service (requires --type)"
        "--type"
            help = "Clone type: session or service"
        "--name"
            help = "Name for cloned resource"
        "--shell"
            help = "Shell for cloned session"
        "--ports"
            help = "Comma-separated ports for cloned service"
        "--api-key", "-k"
            help = "API key"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
    end

    @add_arg_table! s["session"] begin
        "--list", "-l"
            help = "List active sessions"
            action = :store_true
        "--shell", "-s"
            help = "Shell for session (default: bash)"
        "--tmux"
            help = "Start session with tmux multiplexer"
            action = :store_true
        "--screen"
            help = "Start session with screen multiplexer"
            action = :store_true
        "--kill"
            help = "Terminate session"
        "--freeze"
            help = "Freeze (pause) session"
        "--unfreeze"
            help = "Unfreeze (resume) session"
        "--boost"
            help = "Boost session vCPU (1-8, default 2; combine with --vcpu/-v)"
        "--unboost"
            help = "Remove session vCPU boost"
        "--snapshot"
            help = "Create snapshot of session"
        "--snapshot-name"
            help = "Name for snapshot"
        "--hot"
            help = "Take live snapshot without freezing"
            action = :store_true
        "--vcpu", "-v"
            help = "vCPU count (1-8)"
            arg_type = Int
            range_tester = x -> x >= 1 && x <= 8
        "--files", "--file", "-f"
            help = "Add input file"
            action = :append_arg
            dest_name = "files"
        "--file-path", "-F"
            help = "Add input file preserving relative path"
            action = :append_arg
            dest_name = "file-path"
        "--network", "-n"
            help = "Network mode"
            arg_type = String
            range_tester = x -> x in ["zerotrust", "semitrusted"]
        "--api-key", "-k"
            help = "API key"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
    end

    @add_arg_table! s["service"] begin
        "--name"
            help = "Service name"
        "--ports"
            help = "Comma-separated ports"
        "--domains"
            help = "Comma-separated custom domains"
        "--type"
            help = "Service type for SRV records (minecraft, mumble, teamspeak, source, tcp, udp)"
        "--bootstrap"
            help = "Bootstrap command or URI"
        "--bootstrap-file"
            help = "Upload local file as bootstrap script"
        "--files", "--file", "-f"
            help = "Add input file"
            action = :append_arg
            dest_name = "files"
        "--file-path", "-F"
            help = "Add input file preserving relative path"
            action = :append_arg
            dest_name = "file-path"
        "--env", "--vault-env", "-e"
            help = "Environment variable for vault (KEY=VALUE)"
            action = :append_arg
            dest_name = "vault-env"
        "--env-file"
            help = "Load vault variables from file"
        "--network", "-n"
            help = "Network mode"
            arg_type = String
            range_tester = x -> x in ["zerotrust", "semitrusted"]
        "--vcpu", "-v"
            help = "vCPU count (1-8)"
            arg_type = Int
            range_tester = x -> x >= 1 && x <= 8
        "--list", "-l"
            help = "List services"
            action = :store_true
        "--info"
            help = "Get service details"
        "--logs"
            help = "Get all logs"
        "--tail"
            help = "Get last 9000 lines of logs"
        "--freeze"
            help = "Freeze service"
        "--unfreeze"
            help = "Unfreeze service"
        "--destroy"
            help = "Destroy service"
        "--lock"
            help = "Lock service to prevent deletion"
        "--unlock"
            help = "Unlock service"
        "--redeploy"
            help = "Redeploy service"
        "--snapshot"
            help = "Create snapshot of service"
        "--snapshot-name"
            help = "Name for snapshot"
        "--hot"
            help = "Take live snapshot without freezing"
            action = :store_true
        "--resize"
            help = "Resize service (requires --vcpu N)"
        "--fork"
            help = "Fork service into a new service"
        "--no-start"
            help = "Create fork without starting it (with --fork)"
            action = :store_true
        "--cron"
            help = "Show service cron schedule and entries (ID)"
        "--cron-set"
            help = "Replace service cron entries (ID SCHEDULE COMMAND)"
            nargs = 3
        "--cron-sync"
            help = "Sync service cron entries from /etc/crontabs/root (ID)"
        "--cron-clear"
            help = "Remove all service cron entries (ID)"
        "--max-unattended"
            help = "Max unattended cron runs 1-100 (--cron-set/--cron-sync)"
            arg_type = Int
        "--json"
            help = "Output raw JSON (with --fork/--cron*)"
            action = :store_true
        "--add-domain"
            help = "Add custom domains (requires --domains)"
        "--remove-domain"
            help = "Remove custom domains (requires --domains)"
        "--set-domains"
            help = "Replace all custom domains (requires --domains)"
        "--unfreeze-on-demand"
            help = "Enable auto-unfreeze on HTTP request when creating service"
            action = :store_true
        "--set-unfreeze-on-demand"
            help = "Enable/disable auto-unfreeze on HTTP request (ID true|false)"
            nargs = 2
        "--show-freeze-page"
            help = "Show freeze page when service is frozen (ID)"
        "--no-show-freeze-page"
            help = "Hide freeze page when service is frozen (ID)"
        "--auto-unfreeze"
            help = "Enable auto-unfreeze on HTTP request (ID)"
        "--no-auto-unfreeze"
            help = "Disable auto-unfreeze on HTTP request (ID)"
        "--execute"
            help = "Execute command in service (ID CMD)"
            nargs = 2
        "--dump-bootstrap"
            help = "Dump bootstrap script from service"
        "--dump-file"
            help = "File to save bootstrap (with --dump-bootstrap)"
        "--env-action"
            help = "Env action (status, set, export, delete)"
        "--env-target"
            help = "Service ID for env commands"
        "--api-key", "-k"
            help = "API key"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
        "env"
            help = "Manage service environment vault"
            action = :command
    end

    @add_arg_table! s["service"]["env"] begin
        "action"
            help = "Env action: status, set, export, delete"
            required = true
        "service_id"
            help = "Service ID"
            required = false
        "--env", "-e"
            help = "Environment variable (KEY=VALUE)"
            action = :append_arg
            dest_name = "vault-env"
        "--env-file"
            help = "Load vault variables from file"
        "--api-key", "-k"
            help = "API key"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
    end

    @add_arg_table! s["key"] begin
        "--buy-credit"
            help = "Open browser to buy credit"
            action = :store_true
        "--rotate"
            help = "Rotate this key's secret (sudo OTP); updates accounts.csv in place"
            action = :store_true
        "--otp"
            help = "Finish a rotation started without a terminal"
            arg_type = String
        "--api-key", "-k"
            help = "API key"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
    end

    @add_arg_table! s["languages"] begin
        "--json"
            help = "Output as JSON array"
            action = :store_true
        "--api-key", "-k"
            help = "API key"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
    end

    @add_arg_table! s["image"] begin
        "--list", "-l"
            help = "List all images"
            action = :store_true
        "--owned"
            help = "List only images you own"
            action = :store_true
        "--shared"
            help = "List only images shared with you"
            action = :store_true
        "--public"
            help = "List only public images"
            action = :store_true
        "--grant"
            help = "Grant API key access to image (ID KEY)"
            nargs = 2
        "--revoke"
            help = "Revoke API key access from image (ID KEY)"
            nargs = 2
        "--trusted"
            help = "List trusted API keys for image"
        "--transfer"
            help = "Transfer image ownership to API key (ID KEY)"
            nargs = 2
        "--description"
            help = "Description for published or cloned image"
        "--info"
            help = "Get image details"
        "--delete"
            help = "Delete an image"
        "--lock"
            help = "Lock image to prevent deletion"
        "--unlock"
            help = "Unlock image"
        "--publish"
            help = "Publish image from service/snapshot (requires --source-type)"
        "--source-type"
            help = "Source type: service or snapshot"
        "--visibility"
            help = "Image ID to set visibility for"
        "--visibility-mode"
            help = "Visibility mode: private, unlisted, or public"
        "--spawn"
            help = "Spawn new service from image"
        "--clone"
            help = "Clone an image"
        "--name"
            help = "Name for spawned service or cloned image"
        "--ports"
            help = "Comma-separated ports for spawned service"
        "--api-key", "-k"
            help = "API key"
        "--account"
            help = "Account index in ~/.unsandbox/accounts.csv (bypasses env vars)"
            arg_type = Int
    end

    args = parse_args(argv, s)
    # --os given after other top-level options: validate it the same way
    if get(args, "os", nothing) !== nothing
        take_os_flag(["--os", args["os"]])
    end

    if args["%COMMAND%"] == "session"
        cmd_session(args["session"])
    elseif args["%COMMAND%"] == "service"
        service_args = args["service"]
        service_args["cron-set-tuple"] = cron_set_extracted
        service_args["max-unattended-val"] = max_unattended_extracted
        service_args["fork-cron-count"] = fork_cron_count
        if get(service_args, "network", nothing) === nothing && get(args, "network", nothing) !== nothing
            service_args["network"] = args["network"]
        end
        # Check if env subcommand was used
        if get(service_args, "%COMMAND%", nothing) == "env"
            env_args = service_args["env"]
            # Copy env args to service args
            service_args["env-action"] = get(env_args, "action", nothing)
            service_args["env-target"] = get(env_args, "service_id", nothing)
            service_args["vault-env"] = get(env_args, "vault-env", nothing)
            service_args["env-file"] = get(env_args, "env-file", nothing)
            service_args["api-key"] = get(env_args, "api-key", nothing)
            service_args["account"] = get(env_args, "account", nothing)
        end
        cmd_service(service_args)
    elseif args["%COMMAND%"] == "languages"
        cmd_languages(args["languages"])
    elseif args["%COMMAND%"] == "key"
        cmd_key(args["key"])
    elseif args["%COMMAND%"] == "image"
        cmd_image(args["image"])
    elseif args["%COMMAND%"] == "snapshot"
        cmd_snapshot(args["snapshot"])
    elseif args["source_file"] !== nothing
        cmd_execute(args)
    else
        println(stderr, "$(RED)Error: Provide source_file or use 'session'/'service'/'snapshot'/'languages'/'key'/'image' subcommand$(RESET)")
        exit(1)
    end
end

function cmd_image(args)
    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))

    list_filter = args["owned"] ? "owned" : args["shared"] ? "shared" : args["public"] ? "public" : nothing
    if args["list"] || list_filter !== nothing
        endpoint = "/images"
        if list_filter !== nothing
            if !(list_filter in ("owned", "shared", "public"))
                println(stderr, "$(RED)Error: invalid image filter '$(list_filter)' (expected owned, shared, or public)$(RESET)")
                exit(1)
            end
            endpoint = "/images/$(list_filter)"
        end
        result = api_request(endpoint, public_key, secret_key)
        println(JSON.json(result, 2))
        return
    end

    # Two-argument flags (ID KEY): nothing or empty when not given
    two_args(name) = begin
        v = get(args, name, nothing)
        (v === nothing || isempty(v)) && return nothing
        if length(v) != 2
            println(stderr, "$(RED)Error: --$(name) requires ID and KEY$(RESET)")
            exit(1)
        end
        (String(v[1]), String(v[2]))
    end

    grant = two_args("grant")
    if grant !== nothing
        (image_id, key) = grant
        api_request("/images/$(validate_resource_id(image_id))/grant", public_key, secret_key, method="POST", data=Dict("api_key" => key))
        println("$(GREEN)Image $(image_id) access granted to $(key)$(RESET)")
        return
    end

    revoke = two_args("revoke")
    if revoke !== nothing
        (image_id, key) = revoke
        api_request("/images/$(validate_resource_id(image_id))/revoke", public_key, secret_key, method="POST", data=Dict("api_key" => key))
        println("$(GREEN)Image $(image_id) access revoked from $(key)$(RESET)")
        return
    end

    transfer = two_args("transfer")
    if transfer !== nothing
        (image_id, key) = transfer
        api_request_with_sudo("/images/$(validate_resource_id(image_id))/transfer", public_key, secret_key, method="POST", data=Dict("to_api_key" => key))
        println("$(GREEN)Image $(image_id) transferred to $(key)$(RESET)")
        return
    end

    if args["trusted"] !== nothing
        result = api_request("/images/$(validate_resource_id(args["trusted"]))/trusted", public_key, secret_key)
        keys_list = get(result, "trusted_keys", get(result, "trusted", []))
        if keys_list === nothing || isempty(keys_list)
            println("No trusted API keys.")
        else
            for k in keys_list
                println(k isa AbstractDict ? get(k, "api_key", "") : k)
            end
        end
        return
    end

    if args["info"] !== nothing
        result = api_request("/images/$(validate_resource_id(args["info"]))", public_key, secret_key)
        println(JSON.json(result, 2))
        return
    end

    if args["delete"] !== nothing
        api_request_with_sudo("/images/$(validate_resource_id(args["delete"]))", public_key, secret_key, method="DELETE")
        println("$(GREEN)Image deleted: $(args["delete"])$(RESET)")
        return
    end

    if args["lock"] !== nothing
        api_request("/images/$(validate_resource_id(args["lock"]))/lock", public_key, secret_key, method="POST")
        println("$(GREEN)Image locked: $(args["lock"])$(RESET)")
        return
    end

    if args["unlock"] !== nothing
        api_request_with_sudo("/images/$(validate_resource_id(args["unlock"]))/unlock", public_key, secret_key, method="POST", data=Dict())
        println("$(GREEN)Image unlocked: $(args["unlock"])$(RESET)")
        return
    end

    if args["publish"] !== nothing
        source_type = args["source-type"]
        if source_type === nothing
            println(stderr, "$(RED)Error: --source-type required (service or snapshot)$(RESET)")
            exit(1)
        end
        payload = Dict("source_type" => source_type, "source_id" => args["publish"])
        if args["name"] !== nothing
            payload["name"] = args["name"]
        end
        if args["description"] !== nothing
            payload["description"] = args["description"]
        end
        result = api_request("/images", public_key, secret_key, method="POST", data=payload)
        println("$(GREEN)Image published: $(something(first_id(result, "job_id", "id", "image_id"), "N/A"))$(RESET)")
        println(JSON.json(result, 2))
        return
    end

    if args["visibility"] !== nothing
        mode = args["visibility-mode"]
        if mode === nothing
            println(stderr, "$(RED)Error: --visibility requires MODE (private, unlisted, or public)$(RESET)")
            exit(1)
        end
        payload = Dict("visibility" => mode)
        api_request("/images/$(validate_resource_id(args["visibility"]))/visibility", public_key, secret_key, method="POST", data=payload)
        println("$(GREEN)Image visibility set to $(mode): $(args["visibility"])$(RESET)")
        return
    end

    if args["spawn"] !== nothing
        payload = Dict()
        if args["name"] !== nothing
            payload["name"] = args["name"]
        end
        if args["ports"] !== nothing
            ports = parse_ports(args["ports"])
            payload["ports"] = ports
        end
        result = api_request("/images/$(validate_resource_id(args["spawn"]))/spawn", public_key, secret_key, method="POST", data=payload)
        println("$(GREEN)Service spawned from image: $(something(first_id(result, "service_id", "id"), "N/A"))$(RESET)")
        println(JSON.json(result, 2))
        return
    end

    if args["clone"] !== nothing
        payload = Dict()
        if args["name"] !== nothing
            payload["name"] = args["name"]
        end
        if args["description"] !== nothing
            payload["description"] = args["description"]
        end
        result = api_request("/images/$(validate_resource_id(args["clone"]))/clone", public_key, secret_key, method="POST", data=payload)
        println("$(GREEN)Image cloned$(RESET)")
        println(JSON.json(result, 2))
        return
    end

    println(stderr, "$(RED)Error: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID [--description TEXT], --visibility ID, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY$(RESET)")
    exit(1)
end

function cmd_snapshot(args)
    (public_key, secret_key) = get_api_keys(args["api-key"]; account_index=something(get(args, "account", nothing), -1))

    if args["list"]
        result = api_request("/snapshots", public_key, secret_key)
        snapshots = get(result, "snapshots", [])
        if isempty(snapshots)
            println("No snapshots found")
        else
            @printf("%-40s %-20s %-12s %-30s %s\n", "ID", "Name", "Type", "Source ID", "Size")
            for s in snapshots
                @printf("%-40s %-20s %-12s %-30s %s\n",
                    get(s, "id", "N/A"),
                    get(s, "name", "-"),
                    get(s, "source_type", "N/A"),
                    get(s, "source_id", "N/A"),
                    get(s, "size", "N/A"))
            end
        end
        return
    end

    if args["info"] !== nothing
        result = api_request("/snapshots/$(validate_resource_id(args["info"]))", public_key, secret_key)
        println(JSON.json(result, 2))
        return
    end

    if args["delete"] !== nothing
        api_request_with_sudo("/snapshots/$(validate_resource_id(args["delete"]))", public_key, secret_key, method="DELETE")
        println("$(GREEN)Snapshot deleted: $(args["delete"])$(RESET)")
        return
    end

    if args["lock"] !== nothing
        api_request("/snapshots/$(validate_resource_id(args["lock"]))/lock", public_key, secret_key, method="POST")
        println("$(GREEN)Snapshot locked: $(args["lock"])$(RESET)")
        return
    end

    if args["unlock"] !== nothing
        api_request_with_sudo("/snapshots/$(validate_resource_id(args["unlock"]))/unlock", public_key, secret_key, method="POST", data=Dict())
        println("$(GREEN)Snapshot unlocked: $(args["unlock"])$(RESET)")
        return
    end

    if args["restore"] !== nothing
        api_request("/snapshots/$(validate_resource_id(args["restore"]))/restore", public_key, secret_key, method="POST", data=Dict())
        println("$(GREEN)Snapshot restored: $(args["restore"])$(RESET)")
        return
    end

    if args["clone"] !== nothing
        clone_type = args["type"]
        if clone_type === nothing
            println(stderr, "$(RED)Error: --type required for --clone (session or service)$(RESET)")
            exit(1)
        end
        payload = Dict("type" => clone_type)
        if args["name"] !== nothing
            payload["name"] = args["name"]
        end
        if args["shell"] !== nothing
            payload["shell"] = args["shell"]
        end
        if args["ports"] !== nothing
            ports = parse_ports(args["ports"])
            payload["ports"] = ports
        end
        result = api_request("/snapshots/$(validate_resource_id(args["clone"]))/clone", public_key, secret_key, method="POST", data=payload)
        println("$(GREEN)Cloned from snapshot$(RESET)")
        println(JSON.json(result, 2))
        return
    end

    println(stderr, "$(RED)Error: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --restore ID, or --clone ID$(RESET)")
    exit(1)
end

# =============================================================================
# Library API Functions (for import/use as a module)
# =============================================================================

const VERSION = "4.4.0"

"""
    execute(language::String, code::String; kwargs...) -> Dict

Execute code synchronously and return the result.

# Arguments
- `language`: Programming language (e.g., "python", "javascript")
- `code`: Source code to execute

# Keyword Arguments
- `env::Dict{String,String}`: Environment variables
- `network::String`: Network mode ("zerotrust" or "semitrusted")
- `public_key::String`: API public key (optional)
- `secret_key::String`: API secret key (optional)

# Returns
Dict with `stdout`, `stderr`, `exit_code`, `success`

# Example
```julia
result = execute("python", "print('Hello, World!')")
println(result["stdout"])
```
"""
function execute(language::String, code::String;
                 env::Union{Dict{String,String}, Nothing}=nothing,
                 network::String="zerotrust",
                 os::Union{String,Nothing}=nothing,
                 public_key::Union{String,Nothing}=nothing,
                 secret_key::Union{String,Nothing}=nothing)
    payload = with_os!(Dict{String,Any}("language" => language, "code" => code), os)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    if env !== nothing
        payload["env"] = env
    end
    if network != "zerotrust"
        payload["network_mode"] = network
    end

    return api_request("/execute", pk, sk, method="POST", data=payload)
end

"""
    execute_async(language::String, code::String; kwargs...) -> String

Execute code asynchronously and return job ID.

# Returns
Job ID string for polling with `wait_job` or `get_job`.
"""
function execute_async(language::String, code::String;
                       env::Union{Dict{String,String}, Nothing}=nothing,
                       network::String="zerotrust",
                       os::Union{String,Nothing}=nothing,
                       public_key::Union{String,Nothing}=nothing,
                       secret_key::Union{String,Nothing}=nothing)
    payload = with_os!(Dict{String,Any}("language" => language, "code" => code, "async" => true), os)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    if env !== nothing
        payload["env"] = env
    end
    if network != "zerotrust"
        payload["network_mode"] = network
    end

    result = api_request("/execute/async", pk, sk, method="POST", data=payload)
    return get(result, "job_id", "")
end

"""
    wait_job(job_id::String; kwargs...) -> Dict

Wait for an async job to complete and return results.
"""
function wait_job(job_id::String;
                  poll_interval::Int=1,
                  max_wait::Int=300,
                  public_key::Union{String,Nothing}=nothing,
                  secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    start_time = time()
    while true
        result = get_job(job_id, public_key=pk, secret_key=sk)
        status = get(result, "status", "")
        if status in ["completed", "failed", "timeout", "cancelled"]
            return result
        end
        if time() - start_time >= max_wait
            error("Job $job_id did not complete within $max_wait seconds")
        end
        sleep(poll_interval)
    end
end

"""
    get_job(job_id::String; kwargs...) -> Dict

Get the status of an async job.
"""
function get_job(job_id::String;
                 public_key::Union{String,Nothing}=nothing,
                 secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    return api_request("/jobs/$(validate_resource_id(job_id))", pk, sk)
end

"""
    cancel_job(job_id::String; kwargs...) -> Bool

Cancel a running job.
"""
function cancel_job(job_id::String;
                    public_key::Union{String,Nothing}=nothing,
                    secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/jobs/$(validate_resource_id(job_id))", pk, sk, method="DELETE")
    return true
end

"""
    list_jobs(; kwargs...) -> Vector{Dict}

List all jobs for the account.
"""
function list_jobs(;
                   public_key::Union{String,Nothing}=nothing,
                   secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/jobs", pk, sk)
    if result isa AbstractVector
        return result
    end
    return get(result, "jobs", [])
end

"""
    get_languages(; kwargs...) -> Vector{String}

Get list of supported programming languages.
"""
function get_languages(;
                       public_key::Union{String,Nothing}=nothing,
                       secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/languages", pk, sk)
    return get(result, "languages", [])
end

"""
    session_list(; kwargs...) -> Vector{Dict}

List all active sessions.
"""
function session_list(;
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/sessions", pk, sk)
    return get(result, "sessions", [])
end

"""
    session_get(session_id::String; kwargs...) -> Dict

Get details of a session.
"""
function session_get(session_id::String;
                     public_key::Union{String,Nothing}=nothing,
                     secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    return api_request("/sessions/$(validate_resource_id(session_id))", pk, sk)
end

"""
    session_create(; kwargs...) -> Dict

Create a new interactive session.
"""
function session_create(;
                        shell::String="bash",
                        network::String="zerotrust",
                        vcpu::Union{Integer,Nothing}=nothing,
                        input_files::Union{AbstractVector,Nothing}=nothing,
                        multiplexer::Union{String,Nothing}=nothing,
                        tmux::Bool=false,
                        screen::Bool=false,
                        os::Union{String,Nothing}=nothing,
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    payload = with_os!(Dict{String,Any}("shell" => shell), os)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    if network != "zerotrust"
        payload["network_mode"] = network
    end
    if vcpu !== nothing
        payload["vcpu"] = vcpu
    end
    mux = if multiplexer !== nothing && !isempty(multiplexer)
        multiplexer
    elseif tmux
        "tmux"
    elseif screen
        "screen"
    else
        nothing
    end
    if mux !== nothing
        payload["multiplexer"] = mux
    end
    if input_files !== nothing && !isempty(input_files)
        payload["input_files"] = input_files
    end

    return api_request("/sessions", pk, sk, method="POST", data=payload)
end

"""
    session_destroy(session_id::String; kwargs...) -> Bool

Destroy a session.
"""
function session_destroy(session_id::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/sessions/$(validate_resource_id(session_id))", pk, sk, method="DELETE")
    return true
end

"""
    session_freeze(session_id::String; kwargs...) -> Bool

Freeze (pause) a session.
"""
function session_freeze(session_id::String;
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/sessions/$(validate_resource_id(session_id))/freeze", pk, sk, method="POST")
    return true
end

"""
    session_unfreeze(session_id::String; kwargs...) -> Bool

Unfreeze (resume) a session.
"""
function session_unfreeze(session_id::String;
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/sessions/$(validate_resource_id(session_id))/unfreeze", pk, sk, method="POST")
    return true
end

"""
    session_boost(session_id::String, vcpu::Int; kwargs...) -> Bool

Boost session resources.
"""
function session_boost(session_id::String, vcpu::Int;
                       public_key::Union{String,Nothing}=nothing,
                       secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/sessions/$(validate_resource_id(session_id))/boost", pk, sk, method="POST", data=Dict("vcpu" => vcpu))
    return true
end

"""
    session_unboost(session_id::String; kwargs...) -> Bool

Remove session boost.
"""
function session_unboost(session_id::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/sessions/$(validate_resource_id(session_id))/unboost", pk, sk, method="POST", data=Dict())
    return true
end

"""
    session_execute(session_id::String, command::String; kwargs...) -> Dict

Execute a command in a session.
"""
function session_execute(session_id::String, command::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/sessions/$(validate_resource_id(session_id))/execute", pk, sk, method="POST", data=Dict("language" => "bash", "code" => command))
    return await_service_exec_job(result, pk, sk)
end

"""
    service_list(; kwargs...) -> Vector{Dict}

List all services.
"""
function service_list(;
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/services", pk, sk)
    return get(result, "services", [])
end

"""
    service_get(service_id::String; kwargs...) -> Dict

Get details of a service.
"""
function service_get(service_id::String;
                     public_key::Union{String,Nothing}=nothing,
                     secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    return api_request("/services/$(validate_resource_id(service_id))", pk, sk)
end

"""
    service_create(name::String; kwargs...) -> Dict

Create a new service.
"""
function service_create(name::String;
                        ports::Union{Vector{Int}, Nothing}=nothing,
                        domains::Union{Vector{String}, Nothing}=nothing,
                        bootstrap::Union{String, Nothing}=nothing,
                        network::String="semitrusted",
                        vcpu::Union{Integer,Nothing}=nothing,
                        input_files::Union{AbstractVector,Nothing}=nothing,
                        os::Union{String,Nothing}=nothing,
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    payload = with_os!(Dict{String,Any}("name" => name), os)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    if ports !== nothing
        payload["ports"] = ports
    end
    if domains !== nothing
        payload["custom_domains"] = domains
    end
    if bootstrap !== nothing
        payload["bootstrap"] = bootstrap
    end
    if network != "semitrusted"
        payload["network_mode"] = network
    end
    if vcpu !== nothing
        payload["vcpu"] = vcpu
    end
    if input_files !== nothing && !isempty(input_files)
        payload["input_files"] = input_files
    end

    return api_request("/services", pk, sk, method="POST", data=payload)
end

"""
    service_destroy(service_id::String; kwargs...) -> Bool

Destroy a service.
"""
function service_destroy(service_id::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_with_sudo("/services/$(validate_resource_id(service_id))", pk, sk, method="DELETE")
    return true
end

"""
    service_freeze(service_id::String; kwargs...) -> Bool

Freeze (pause) a service.
"""
function service_freeze(service_id::String;
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/services/$(validate_resource_id(service_id))/freeze", pk, sk, method="POST")
    return true
end

"""
    service_unfreeze(service_id::String; kwargs...) -> Bool

Unfreeze (resume) a service.
"""
function service_unfreeze(service_id::String;
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/services/$(validate_resource_id(service_id))/unfreeze", pk, sk, method="POST")
    return true
end

"""
    service_lock(service_id::String; kwargs...) -> Bool

Lock a service to prevent deletion.
"""
function service_lock(service_id::String;
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/services/$(validate_resource_id(service_id))/lock", pk, sk, method="POST")
    return true
end

"""
    service_unlock(service_id::String; kwargs...) -> Bool

Unlock a service.
"""
function service_unlock(service_id::String;
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_with_sudo("/services/$(validate_resource_id(service_id))/unlock", pk, sk, method="POST", data=Dict())
    return true
end

"""
    service_set_unfreeze_on_demand(service_id::String, enabled::Bool; kwargs...) -> Bool

Set unfreeze-on-demand for a service.
"""
function service_set_unfreeze_on_demand(service_id::String, enabled::Bool;
                                        public_key::Union{String,Nothing}=nothing,
                                        secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_patch("/services/$(validate_resource_id(service_id))", pk, sk, data=Dict("unfreeze_on_demand" => enabled))
    return true
end

"""
    service_set_show_freeze_page(service_id::String, enabled::Bool; kwargs...) -> Bool

Set show-freeze-page for a service.
"""
function service_set_show_freeze_page(service_id::String, enabled::Bool;
                                      public_key::Union{String,Nothing}=nothing,
                                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_patch("/services/$(validate_resource_id(service_id))", pk, sk, data=Dict("show_freeze_page" => enabled))
    return true
end

"""
    service_redeploy(service_id::String; kwargs...) -> Bool

Redeploy a service (re-run bootstrap).
"""
function service_redeploy(service_id::String;
                          bootstrap::Union{String, Nothing}=nothing,
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    payload = bootstrap !== nothing ? Dict("bootstrap" => bootstrap) : Dict()
    api_request("/services/$(validate_resource_id(service_id))/redeploy", pk, sk, method="POST", data=payload)
    return true
end

"""
    service_logs(service_id::String; kwargs...) -> String

Get service logs.
"""
function service_logs(service_id::String;
                      all_logs::Bool=false,
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    endpoint = all_logs ? "/services/$(validate_resource_id(service_id))/logs?all=true" : "/services/$(validate_resource_id(service_id))/logs"
    result = api_request(endpoint, pk, sk)
    return get(result, "log", get(result, "logs", ""))
end

"""
    service_execute(service_id::String, command::String; kwargs...) -> Dict

Execute a command in a service.
"""
function service_execute(service_id::String, command::String;
                         timeout::Int=30000,
                         timeout_ms::Union{Int,Nothing}=nothing,
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    # timeout_ms is the pre-W29 keyword name; keep accepting it.
    if timeout_ms !== nothing
        timeout = timeout_ms
    end
    timeout > 0 || throw(ArgumentError("invalid timeout $timeout (expected a positive integer)"))
    result = api_request("/services/$(validate_resource_id(service_id))/execute", pk, sk, method="POST",
                         data=Dict("command" => command, "timeout" => timeout))
    return await_service_exec_job(result, pk, sk)
end

"""
    service_resize(service_id::String, vcpu::Int; kwargs...) -> Bool

Resize a service.
"""
function service_resize(service_id::String, vcpu::Int;
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_patch("/services/$(validate_resource_id(service_id))", pk, sk, data=Dict("vcpu" => vcpu))
    return true
end

"""
    service_fork(service_id::String; name=nothing, ports=nothing, vcpu=nothing,
                 network_mode=nothing, start=nothing, public_key=nothing, secret_key=nothing) -> Dict

Fork a service into a new service (POST /services/{id}/fork).
"""
function service_fork(service_id::String;
                      name::Union{AbstractString,Nothing}=nothing,
                      ports=nothing,
                      vcpu=nothing,
                      network_mode::Union{AbstractString,Nothing}=nothing,
                      start=nothing,
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    sid = validate_resource_id(service_id)
    payload = Dict{String, Any}()
    if name !== nothing && !isempty(name)
        payload["name"] = String(name)
    end
    if ports !== nothing
        if ports isa AbstractString
            if !isempty(ports)
                parts = split(ports, ',')
                parsed = Int[]
                for part in parts
                    s = strip(part)
                    if isempty(s) || !occursin(r"^[0-9]+$", s)
                        throw(ArgumentError("invalid port '$(s)' (expected integer in 1..65535)"))
                    end
                    p = tryparse(Int, s)
                    if p === nothing || p < 1 || p > 65535
                        throw(ArgumentError("invalid port '$(s)' (expected integer in 1..65535)"))
                    end
                    push!(parsed, p)
                end
                payload["ports"] = parsed
            end
        elseif ports isa AbstractVector
            parsed = Int[]
            for item in ports
                if item isa Bool || !(item isa Integer)
                    throw(ArgumentError("invalid port '$(item)' (expected integer in 1..65535)"))
                end
                p = Int(item)
                if p < 1 || p > 65535
                    throw(ArgumentError("invalid port '$(p)' (expected integer in 1..65535)"))
                end
                push!(parsed, p)
            end
            if !isempty(parsed)
                payload["ports"] = parsed
            end
        else
            throw(ArgumentError("ports must be a comma-separated string or vector of integers"))
        end
    end
    if vcpu !== nothing
        if vcpu isa Bool || !(vcpu isa Integer) || vcpu < 1 || vcpu > 8
            throw(ArgumentError("vcpu must be an integer between 1 and 8"))
        end
        payload["vcpu"] = Int(vcpu)
    end
    if network_mode !== nothing && !isempty(network_mode)
        net = String(network_mode)
        if !(net in ("zerotrust", "semitrusted"))
            throw(ArgumentError("network_mode must be zerotrust or semitrusted"))
        end
        payload["network_mode"] = net
    end
    if start !== nothing
        if !(start isa Bool)
            throw(ArgumentError("start must be a boolean"))
        end
        payload["start"] = start
    end
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end
    return api_request("/services/$(sid)/fork", pk, sk, method="POST", data=payload)
end

function _validate_max_unattended(max_unattended)
    if max_unattended === nothing
        return nothing
    end
    if max_unattended isa Bool || !(max_unattended isa Integer)
        throw(ArgumentError("max_unattended must be an integer between 1 and 100"))
    end
    val = Int(max_unattended)
    if val < 1 || val > 100
        throw(ArgumentError("max_unattended must be an integer between 1 and 100"))
    end
    return val
end

"""
    service_cron_get(service_id::String; public_key=nothing, secret_key=nothing) -> Dict

Get a service's cron entries (GET /services/{id}/cron).
"""
function service_cron_get(service_id::String;
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    sid = validate_resource_id(service_id)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end
    return api_request("/services/$(sid)/cron", pk, sk, method="GET")
end

"""
    service_cron_set(service_id::String, schedule, command=nothing;
                     max_unattended=nothing, public_key=nothing, secret_key=nothing) -> Dict

Set a service's cron entries (PUT /services/{id}/cron).
`schedule` may be a cron expression string (with `command`) or a vector of Dict entries.
"""
function service_cron_set(service_id::String, schedule, command=nothing;
                          max_unattended=nothing,
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    sid = validate_resource_id(service_id)
    entries = Vector{Dict{String,String}}()
    if schedule isa AbstractVector
        for e in schedule
            if !(e isa AbstractDict)
                throw(ArgumentError("Schedule and command are required"))
            end
            s = get(e, "schedule", get(e, :schedule, nothing))
            c = get(e, "command", get(e, :command, nothing))
            if s === nothing || c === nothing || isempty(string(s)) || isempty(string(c))
                throw(ArgumentError("Schedule and command are required"))
            end
            push!(entries, Dict("schedule" => string(s), "command" => string(c)))
        end
    else
        if schedule === nothing || command === nothing || isempty(string(schedule)) || isempty(string(command))
            throw(ArgumentError("Schedule and command are required"))
        end
        push!(entries, Dict("schedule" => string(schedule), "command" => string(command)))
    end
    if isempty(entries)
        throw(ArgumentError("Schedule and command are required"))
    end
    mu = _validate_max_unattended(max_unattended)
    payload = Dict{String,Any}("entries" => entries)
    if mu !== nothing
        payload["max_unattended"] = mu
    end
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end
    return api_request("/services/$(sid)/cron", pk, sk, method="PUT", data=payload)
end

"""
    service_cron_sync(service_id::String; max_unattended=nothing,
                      public_key=nothing, secret_key=nothing) -> Dict

Sync cron entries from /etc/crontabs/root (PUT /services/{id}/cron with {"sync_crontab": true}).
"""
function service_cron_sync(service_id::String;
                           max_unattended=nothing,
                           public_key::Union{String,Nothing}=nothing,
                           secret_key::Union{String,Nothing}=nothing)
    sid = validate_resource_id(service_id)
    mu = _validate_max_unattended(max_unattended)
    payload = Dict{String,Any}("sync_crontab" => true)
    if mu !== nothing
        payload["max_unattended"] = mu
    end
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end
    return api_request("/services/$(sid)/cron", pk, sk, method="PUT", data=payload)
end

"""
    service_cron_clear(service_id::String; public_key=nothing, secret_key=nothing) -> Dict

Remove all cron entries for a service (DELETE /services/{id}/cron).
"""
function service_cron_clear(service_id::String;
                            public_key::Union{String,Nothing}=nothing,
                            secret_key::Union{String,Nothing}=nothing)
    sid = validate_resource_id(service_id)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end
    return api_request("/services/$(sid)/cron", pk, sk, method="DELETE")
end

"""
    update_service_domains(service_id::String, domains::Vector{String}; action="custom_domains", kwargs...) -> Dict

Update a service's custom domains (PUT /services/{id}/domains).
`action` must be `"custom_domains"` (replace), `"add"`, or `"remove"`.
"""
function update_service_domains(service_id::String, domains::Vector{String};
                                action::String="custom_domains",
                                public_key::Union{String,Nothing}=nothing,
                                secret_key::Union{String,Nothing}=nothing)
    key = isempty(action) ? "custom_domains" : action
    if !(key in ("custom_domains", "add", "remove"))
        throw(ArgumentError("action must be custom_domains, add, or remove"))
    end
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    return api_request("/services/$(validate_resource_id(service_id))/domains", pk, sk,
                       method="PUT", data=Dict(key => domains))
end

"""
    service_env_get(service_id::String; kwargs...) -> String

Get service environment variables.
"""
function service_env_get(service_id::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/services/$(validate_resource_id(service_id))/env", pk, sk)
    return get(result, "env", "")
end

"""
    service_env_set(service_id::String, env_content::String; kwargs...) -> Bool

Set service environment variables.
"""
function service_env_set(service_id::String, env_content::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    # PUT /services/{id}/env takes the .env text as text/plain
    return api_request_text("/services/$(validate_resource_id(service_id))/env", pk, sk, env_content)
end

"""
    service_env_delete(service_id::String; kwargs...) -> Bool

Delete service environment variables.
"""
function service_env_delete(service_id::String;
                            public_key::Union{String,Nothing}=nothing,
                            secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/services/$(validate_resource_id(service_id))/env", pk, sk, method="DELETE")
    return true
end

"""
    service_env_export(service_id::String; kwargs...) -> String

Export service environment variables as shell format.
"""
function service_env_export(service_id::String;
                            public_key::Union{String,Nothing}=nothing,
                            secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/services/$(validate_resource_id(service_id))/env/export", pk, sk, method="POST", data=Dict())
    return get(result, "env", get(result, "export", ""))
end

"""
    snapshot_list(; kwargs...) -> Vector{Dict}

List all snapshots.
"""
function snapshot_list(;
                       public_key::Union{String,Nothing}=nothing,
                       secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/snapshots", pk, sk)
    return get(result, "snapshots", [])
end

"""
    snapshot_get(snapshot_id::String; kwargs...) -> Dict

Get details of a snapshot.
"""
function snapshot_get(snapshot_id::String;
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    return api_request("/snapshots/$(validate_resource_id(snapshot_id))", pk, sk)
end

"""
    snapshot_session(session_id::String; kwargs...) -> String

Create a snapshot from a session. Returns snapshot ID.
"""
function snapshot_session(session_id::String;
                          name::Union{String, Nothing}=nothing,
                          hot::Bool=false,
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    payload = Dict()
    if name !== nothing
        payload["name"] = name
    end
    if hot
        payload["hot"] = true
    end

    result = api_request("/sessions/$(validate_resource_id(session_id))/snapshot", pk, sk, method="POST", data=payload)
    return get(result, "id", get(result, "snapshot_id", ""))
end

"""
    snapshot_service(service_id::String; kwargs...) -> String

Create a snapshot from a service. Returns snapshot ID.
"""
function snapshot_service(service_id::String;
                          name::Union{String, Nothing}=nothing,
                          hot::Bool=false,
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    payload = Dict()
    if name !== nothing
        payload["name"] = name
    end
    if hot
        payload["hot"] = true
    end

    result = api_request("/services/$(validate_resource_id(service_id))/snapshot", pk, sk, method="POST", data=payload)
    return get(result, "id", get(result, "snapshot_id", ""))
end

"""
    snapshot_restore(snapshot_id::String; kwargs...) -> Bool

Restore from a snapshot.
"""
function snapshot_restore(snapshot_id::String;
                          public_key::Union{String,Nothing}=nothing,
                          secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/snapshots/$(validate_resource_id(snapshot_id))/restore", pk, sk, method="POST", data=Dict())
    return true
end

"""
    snapshot_delete(snapshot_id::String; kwargs...) -> Bool

Delete a snapshot.
"""
function snapshot_delete(snapshot_id::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_with_sudo("/snapshots/$(validate_resource_id(snapshot_id))", pk, sk, method="DELETE")
    return true
end

"""
    snapshot_lock(snapshot_id::String; kwargs...) -> Bool

Lock a snapshot to prevent deletion.
"""
function snapshot_lock(snapshot_id::String;
                       public_key::Union{String,Nothing}=nothing,
                       secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/snapshots/$(validate_resource_id(snapshot_id))/lock", pk, sk, method="POST")
    return true
end

"""
    snapshot_unlock(snapshot_id::String; kwargs...) -> Bool

Unlock a snapshot.
"""
function snapshot_unlock(snapshot_id::String;
                         public_key::Union{String,Nothing}=nothing,
                         secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_with_sudo("/snapshots/$(validate_resource_id(snapshot_id))/unlock", pk, sk, method="POST", data=Dict())
    return true
end

"""
    snapshot_clone(snapshot_id::String, clone_type::String; kwargs...) -> String

Clone a snapshot to a new session or service. Returns the new resource ID.
"""
function snapshot_clone(snapshot_id::String, clone_type::String;
                        name::Union{String, Nothing}=nothing,
                        ports::Union{Vector{Int}, Nothing}=nothing,
                        shell::Union{String, Nothing}=nothing,
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    payload = Dict("type" => clone_type)
    if name !== nothing
        payload["name"] = name
    end
    if ports !== nothing
        payload["ports"] = ports
    end
    if shell !== nothing
        payload["shell"] = shell
    end

    result = api_request("/snapshots/$(validate_resource_id(snapshot_id))/clone", pk, sk, method="POST", data=payload)
    return get(result, "service_id", get(result, "session_id", get(result, "id", "")))
end

"""
    image_list(; kwargs...) -> Vector{Dict}

List all images.
"""
function image_list(;
                    filter::Union{String, Nothing}=nothing,
                    public_key::Union{String,Nothing}=nothing,
                    secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    if filter !== nothing && !isempty(filter) && !(filter in ("owned", "shared", "public"))
        throw(ArgumentError("invalid image filter '$(escape_string(filter))' (expected owned, shared, or public)"))
    end
    endpoint = (filter === nothing || isempty(filter)) ? "/images" : "/images/$(filter)"
    result = api_request(endpoint, pk, sk)
    return get(result, "images", [])
end

"""
    image_get(image_id::String; kwargs...) -> Dict

Get details of an image.
"""
function image_get(image_id::String;
                   public_key::Union{String,Nothing}=nothing,
                   secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    return api_request("/images/$(validate_resource_id(image_id))", pk, sk)
end

"""
    image_publish(source_type::String, source_id::String; kwargs...) -> String

Publish an image from a service or snapshot. Returns image ID.
"""
function image_publish(source_type::String, source_id::String;
                       name::Union{String, Nothing}=nothing,
                       description::Union{String, Nothing}=nothing,
                       public_key::Union{String,Nothing}=nothing,
                       secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    payload = Dict("source_type" => source_type, "source_id" => source_id)
    if name !== nothing
        payload["name"] = name
    end
    if description !== nothing
        payload["description"] = description
    end

    result = api_request("/images", pk, sk, method="POST", data=payload)
    return something(first_id(result, "job_id", "id", "image_id"), "")
end

"""
    image_delete(image_id::String; kwargs...) -> Bool

Delete an image.
"""
function image_delete(image_id::String;
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_with_sudo("/images/$(validate_resource_id(image_id))", pk, sk, method="DELETE")
    return true
end

"""
    image_lock(image_id::String; kwargs...) -> Bool

Lock an image to prevent deletion.
"""
function image_lock(image_id::String;
                    public_key::Union{String,Nothing}=nothing,
                    secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/images/$(validate_resource_id(image_id))/lock", pk, sk, method="POST")
    return true
end

"""
    image_unlock(image_id::String; kwargs...) -> Bool

Unlock an image.
"""
function image_unlock(image_id::String;
                      public_key::Union{String,Nothing}=nothing,
                      secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_with_sudo("/images/$(validate_resource_id(image_id))/unlock", pk, sk, method="POST", data=Dict())
    return true
end

"""
    image_set_visibility(image_id::String, visibility::String; kwargs...) -> Bool

Set image visibility (private, unlisted, or public).
"""
function image_set_visibility(image_id::String, visibility::String;
                              public_key::Union{String,Nothing}=nothing,
                              secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/images/$(validate_resource_id(image_id))/visibility", pk, sk, method="POST", data=Dict("visibility" => visibility))
    return true
end

"""
    image_grant_access(image_id::String, trusted_api_key::String; kwargs...) -> Bool

Grant access to an image.
"""
function image_grant_access(image_id::String, trusted_api_key::String;
                            public_key::Union{String,Nothing}=nothing,
                            secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/images/$(validate_resource_id(image_id))/grant", pk, sk, method="POST", data=Dict("api_key" => trusted_api_key))
    return true
end

"""
    image_revoke_access(image_id::String, trusted_api_key::String; kwargs...) -> Bool

Revoke access to an image.
"""
function image_revoke_access(image_id::String, trusted_api_key::String;
                             public_key::Union{String,Nothing}=nothing,
                             secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request("/images/$(validate_resource_id(image_id))/revoke", pk, sk, method="POST", data=Dict("api_key" => trusted_api_key))
    return true
end

"""
    image_list_trusted(image_id::String; kwargs...) -> Vector{String}

List trusted API keys for an image.
"""
function image_list_trusted(image_id::String;
                            public_key::Union{String,Nothing}=nothing,
                            secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    result = api_request("/images/$(validate_resource_id(image_id))/trusted", pk, sk)
    return get(result, "trusted_keys", get(result, "trusted", []))
end

"""
    image_transfer(image_id::String, to_api_key::String; kwargs...) -> Bool

Transfer ownership of an image.
"""
function image_transfer(image_id::String, to_api_key::String;
                        public_key::Union{String,Nothing}=nothing,
                        secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    api_request_with_sudo("/images/$(validate_resource_id(image_id))/transfer", pk, sk, method="POST", data=Dict("to_api_key" => to_api_key))
    return true
end

"""
    image_spawn(image_id::String; kwargs...) -> String

Spawn a new service from an image. Returns service ID.
"""
function image_spawn(image_id::String;
                     name::Union{String, Nothing}=nothing,
                     ports::Union{Vector{Int}, Nothing}=nothing,
                     bootstrap::Union{String, Nothing}=nothing,
                     network::Union{String, Nothing}=nothing,
                     public_key::Union{String,Nothing}=nothing,
                     secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    payload = Dict()
    if name !== nothing
        payload["name"] = name
    end
    if ports !== nothing
        payload["ports"] = ports
    end
    if bootstrap !== nothing
        payload["bootstrap"] = bootstrap
    end
    if network !== nothing
        payload["network_mode"] = network
    end

    result = api_request("/images/$(validate_resource_id(image_id))/spawn", pk, sk, method="POST", data=payload)
    return something(first_id(result, "service_id", "id"), "")
end

"""
    image_clone(image_id::String; kwargs...) -> String

Clone an image. Returns new image ID.
"""
function image_clone(image_id::String;
                     name::Union{String, Nothing}=nothing,
                     description::Union{String, Nothing}=nothing,
                     public_key::Union{String,Nothing}=nothing,
                     secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    payload = Dict()
    if name !== nothing
        payload["name"] = name
    end
    if description !== nothing
        payload["description"] = description
    end

    result = api_request("/images/$(validate_resource_id(image_id))/clone", pk, sk, method="POST", data=payload)
    return get(result, "id", "")
end

# PaaS logs: GET {PORTAL_BASE}/logs/{source}[/stream], HMAC over the path only.
# Partner keys with log access; anything else answers 401/403.
function logs_url_encode(v::AbstractString)::String
    io = IOBuffer()
    for b in codeunits(v)
        c = Char(b)
        if b < 0x80 && (isletter(c) || isdigit(c) || c in ('-', '_', '.', '~'))
            write(io, c)
        else
            write(io, "%" * uppercase(string(b, base=16, pad=2)))
        end
    end
    return String(take!(io))
end

function logs_query(base::String, params)::String
    parts = String[]
    for (k, v) in params
        (v === nothing || isempty(v)) && continue
        push!(parts, "$k=$(logs_url_encode(v))")
    end
    return isempty(parts) ? base : base * "?" * join(parts, "&")
end

# Cursor path: a non-empty custom cursor_file (--cursor-file) is used as-is,
# relative to CWD, and never consults HOME; nothing/"" falls back to
# ~/.unsandbox/paas_log_cursor, or nothing when HOME is unset or empty.
function logs_cursor_path(cursor_file=nothing)
    if cursor_file !== nothing && !isempty(cursor_file)
        return String(cursor_file)
    end
    home = get(ENV, "HOME", "")
    isempty(home) && return nothing
    return joinpath(home, ".unsandbox", "paas_log_cursor")
end

function read_log_cursor(cursor_file=nothing)
    try
        p = logs_cursor_path(cursor_file)
        p === nothing && return nothing
        # Refuse symlinks: never read through a link planted at our cursor path
        islink(p) && return nothing
        isfile(p) || return nothing
        ts = parse(Int64, strip(read(p, String)))
        ts > 0 || return nothing
        return "$(max(5, Int64(floor(time())) - ts))s"
    catch
        return nothing
    end
end

# Only our default ~/.unsandbox is created (0700); a custom cursor_file never
# creates or chmods its parent directory.
function write_log_cursor(cursor_file=nothing)
    try
        p = logs_cursor_path(cursor_file)
        p === nothing && return
        if cursor_file === nothing || isempty(cursor_file)
            d = dirname(p)
            isdir(d) || mkpath(d; mode=0o700)
        end
        write_private_atomic(p, "$(Int64(floor(time())))\n")
    catch
    end
end

function logs_headers(public_key::String, secret_key, path::String)
    headers = ["Authorization" => "Bearer $public_key", "User-Agent" => "un-cli/2.0"]
    if secret_key !== nothing && !isempty(secret_key)
        ts = Int64(floor(time()))
        push!(headers, "X-Timestamp" => string(ts))
        push!(headers, "X-Signature" => compute_signature(secret_key, ts, "GET", path, ""))
    end
    return headers
end

function logs_print_line(source, line)
    if source isa AbstractString && !isempty(source)
        println(rpad(source, 12), " ", line)
    else
        println(line)
    end
    flush(stdout)
end

function logs_error_text(body::String)
    try
        e = get(JSON.parse(body), "error", nothing)
        return e isa AbstractString ? " — $e" : ""
    catch
        return ""
    end
end

"""
    paas_logs_fetch(public_key, secret_key, source, lines, since, grep, level, json_output; cursor_file=nothing) -> Int

Batch fetch from the portal; prints lines (or raw JSON). Returns an exit code.
"""
function paas_logs_fetch(public_key::String, secret_key, source::String, lines::Int, since, grep, level, json_output::Bool;
                         cursor_file=nothing)
    path = "/logs/$source"
    url = logs_query(PORTAL_BASE * path, [("lines", string(lines)), ("since", since), ("grep", grep), ("level", level)])
    local resp
    try
        resp = HTTP.get(url, logs_headers(public_key, secret_key, path); status_exception=false, retry=false, redirect=false,
                        connect_timeout=30, readtimeout=120)
    catch e
        println(stderr, "Error: Network error fetching logs: $(sprint(showerror, e))")
        return 1
    end
    if is_credit_or_rate_response(resp)
        print_api_error(api_error_from_response(resp))
        return 1
    end
    body = String(resp.body)
    if resp.status != 200
        println(stderr, "Error: HTTP $(resp.status)$(logs_error_text(body))")
        return 1
    end
    write_log_cursor(cursor_file)
    if json_output
        println(body)
        return 0
    end
    j = try JSON.parse(body) catch; nothing end
    ls = j isa AbstractDict ? get(j, "lines", nothing) : nothing
    if !(ls isa AbstractVector)
        println(stderr, "Error: Invalid response format")
        return 1
    end
    is_all = haskey(j, "sources")
    for e in ls
        if e isa AbstractString
            logs_print_line(nothing, e)
        elseif e isa AbstractDict && get(e, "line", nothing) isa AbstractString
            logs_print_line(is_all ? get(e, "source", nothing) : nothing, e["line"])
        end
    end
    return 0
end

"""
    paas_logs_stream(public_key, secret_key, source, grep, level; cursor_file=nothing) -> Int

Follow via SSE; reconnects with backoff (2 s doubling to 30 s), re-signing each time.
"""
function paas_logs_stream(public_key::String, secret_key, source::String, grep, level; cursor_file=nothing)
    path = "/logs/$source/stream"
    println(stderr, "Streaming $source logs... (Ctrl+C to stop)")
    delay = 2
    last_recv = 0
    reconnect = false
    while true
        since = (reconnect && last_recv > 0) ? "$(max(10, Int64(floor(time())) - last_recv + 5))s" : nothing
        url = logs_query(PORTAL_BASE * path, [("grep", grep), ("level", level), ("since", since)])
        started = time()
        code = 0
        err_body = ""
        retry_after_hdr = ""
        try
            HTTP.open("GET", url, vcat(logs_headers(public_key, secret_key, path), ["Accept" => "text/event-stream"]);
                      status_exception=false, retry=false, redirect=false, connect_timeout=30) do http
                r = HTTP.startread(http)
                code = r.status
                if code == 200
                    while !eof(http)
                        line = readline(http)
                        startswith(line, "data: ") || continue
                        payload = line[7:end]
                        payload == ":keepalive" && continue
                        j = try JSON.parse(payload) catch; nothing end
                        if j isa AbstractDict && get(j, "line", nothing) isa AbstractString
                            logs_print_line(get(j, "source", nothing), j["line"])
                            last_recv = Int64(floor(time()))
                        elseif j isa AbstractDict && haskey(j, "event")
                        else
                            logs_print_line(nothing, payload)
                            last_recv = Int64(floor(time()))
                        end
                    end
                else
                    retry_after_hdr = HTTP.header(r, "Retry-After", "")
                    err_body = String(read(http))
                end
            end
        catch e
            if e isa InterruptException
                write_log_cursor(cursor_file)
                println(stderr, "\nStream stopped.")
                return 0
            end
        end
        if is_credit_or_rate_response(code, err_body)
            print_api_error(api_error_from_response(code, err_body, retry_after_hdr))
            return 1
        end
        if code == 401 || code == 403
            println(stderr, "Error: HTTP $code (auth failed)")
            return 1
        elseif code == 0 || code == 200 || code >= 500
            time() - started > 30 && (delay = 2)
            sleep(delay)
            delay = min(30, delay * 2)
            reconnect = true
        else
            println(stderr, "Error: HTTP $code$(logs_error_text(err_body))")
            return 1
        end
    end
end

const PAAS_LOGS_HELP = """Usage: un.jl paas logs [options]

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
  --account N        Account index in ~/.unsandbox/accounts.csv
  -h                 Show this help

Requires a partner API key with log access enabled."""

function cmd_paas(argv; account_index::Int=-1)::Int
    if isempty(argv)
        println(stderr, "Usage: un.jl paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs")
        return 1
    end
    if argv[1] != "logs"
        println(stderr, "Error: Unknown paas command '$(argv[1])'")
        return 1
    end
    source = "all"; lines = 100; since = nothing; grep = nothing; level = nothing
    follow = false; json_output = false; pk = nothing; sk = nothing; account = account_index
    cursor_file = nothing
    i = 2
    while i <= length(argv)
        opt = argv[i]
        val = i < length(argv) ? argv[i + 1] : nothing
        if opt in ("-h", "--help")
            println(stderr, PAAS_LOGS_HELP)
            return 0
        elseif opt == "--all"; source = "all"
        elseif opt == "--api"; source = "api"
        elseif opt == "--portal"; source = "portal"
        elseif opt in ("--follow", "-f"); follow = true
        elseif opt == "--json"; json_output = true
        elseif startswith(opt, "--cursor-file=")
            cursor_file = opt[length("--cursor-file=") + 1:end]
        elseif startswith(opt, "--account=")
            account = parse_cli_account_index(opt[length("--account=") + 1:end])
        elseif opt == "--account"
            if val === nothing
                println(stderr, "$(RED)Error: --account requires a non-negative integer$(RESET)")
                exit(1)
            end
            account = parse_cli_account_index(val)
            i += 1
        elseif val === nothing
        elseif opt == "--pool"; source = "pool/$val"; i += 1
        elseif opt == "--source"; source = val; i += 1
        elseif opt in ("--lines", "-n")
            lines = clamp(something(tryparse(Int, val), 1), 1, 10000); i += 1
        elseif opt == "--since"; since = val; i += 1
        elseif opt == "--grep"; grep = val; i += 1
        elseif opt in ("--level", "-l"); level = val; i += 1
        elseif opt == "-p"; pk = val; i += 1
        elseif opt == "-k"; sk = val; i += 1
        elseif opt == "--cursor-file"; cursor_file = val; i += 1
        end
        i += 1
    end
    (cursor_file !== nothing && isempty(cursor_file)) && (cursor_file = nothing)
    (public_key, secret_key) = (pk !== nothing && sk !== nothing) ? (pk, sk) : get_credentials(account_index=account)
    if follow
        return paas_logs_stream(public_key, secret_key, source, grep, level; cursor_file=cursor_file)
    end
    return paas_logs_fetch(public_key, secret_key, source, lines, something(since, read_log_cursor(cursor_file), "5m"), grep, level, json_output;
                           cursor_file=cursor_file)
end

"""
    logs_fetch(source::String; kwargs...) -> String

Fetch PaaS logs from the portal (`GET {PORTAL_BASE}/logs/{source}`); returns the
log lines joined by newlines ("source line" for `all`).
"""
function logs_fetch(source::String;
                    lines::Int=100,
                    since::String="5m",
                    grep::Union{String, Nothing}=nothing,
                    level::Union{String, Nothing}=nothing,
                    public_key::Union{String,Nothing}=nothing,
                    secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end
    path = "/logs/$source"
    url = logs_query(PORTAL_BASE * path, [("lines", string(lines)), ("since", since), ("grep", grep), ("level", level)])
    resp = HTTP.get(url, logs_headers(pk, sk, path); status_exception=false, retry=false, redirect=false,
                    connect_timeout=30, readtimeout=120)
    if is_credit_or_rate_response(resp)
        throw(api_error_from_response(resp))
    end
    if resp.status != 200
        set_last_error("HTTP $(resp.status)$(logs_error_text(String(resp.body)))")
        return ""
    end
    ls = get(JSON.parse(String(resp.body)), "lines", [])
    return join([e isa AbstractDict ? "$(get(e, "source", "")) $(get(e, "line", ""))" : string(e) for e in ls], "\n")
end

"""
    validate_keys(; kwargs...) -> Dict

Validate API keys and return account info.
"""
function validate_keys(;
                       public_key::Union{String,Nothing}=nothing,
                       secret_key::Union{String,Nothing}=nothing)
    (pk, sk) = if public_key !== nothing && secret_key !== nothing
        (public_key, secret_key)
    else
        get_api_keys(nothing)
    end

    url = API_BASE * "/keys/validate"
    timestamp = Int64(floor(time()))
    body = ""
    signature = compute_signature(sk, timestamp, "POST", "/keys/validate", body)

    headers = [
        "Authorization" => "Bearer $pk",
        "X-Timestamp" => string(timestamp),
        "X-Signature" => signature,
        "Content-Type" => "application/json"
    ]

    try
        response = HTTP.post(url, headers, body, redirect=false, connect_timeout=30, readtimeout=30)
        return JSON.parse(String(response.body))
    catch e
        return Dict("valid" => false, "error" => string(e))
    end
end

"""
    health_check() -> Bool

Check if the API is healthy.
"""
function health_check()
    try
        response = HTTP.get("$API_BASE/health", redirect=false, connect_timeout=10, readtimeout=10)
        return response.status == 200
    catch
        return false
    end
end

"""
    version() -> String

Get SDK version.
"""
function version()
    return VERSION
end

# Thread-local error storage
const _last_error = Ref{String}("")

"""
    last_error() -> String

Get the last error message.
"""
function last_error()
    return _last_error[]
end

"""
    set_last_error(msg::String)

Set the last error message (internal use).
"""
function set_last_error(msg::String)
    _last_error[] = msg
end

"""
    hmac_sign(secret_key::String, message::String) -> String

Compute HMAC-SHA256 signature.
"""
function hmac_sign(secret_key::String, message::String)
    return bytes2hex(SHA.hmac_sha256(Vector{UInt8}(secret_key), Vector{UInt8}(message)))
end

# Run the CLI only when executed as a script, not when included as a library
if abspath(PROGRAM_FILE) == @__FILE__
    try
        main()
    catch e
        if e isa ArgumentError
            println(stderr, "Error: $(e.msg)")
            exit(1)
        end
        e isa UnsandboxAPIError || rethrow()
        print_api_error(e)
        exit(1)
    end
end
