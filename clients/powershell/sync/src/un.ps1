#!/usr/bin/env pwsh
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

#!/usr/bin/env pwsh
# un.ps1 - Unsandbox CLI Client (PowerShell Implementation)
#
# Usage:
#   pwsh un.ps1 [options] <source_file>
#   pwsh un.ps1 session [options]
#   pwsh un.ps1 service [options]

$API_BASE = $(if ($env:UNSANDBOX_API_URL) { $env:UNSANDBOX_API_URL } else { "https://api.unsandbox.com" }).TrimEnd("/")
# Portal: UNSANDBOX_PORTAL_URL (default https://unsandbox.com), serves /buy-credit?key= (buy credit)
$PORTAL_BASE = $(if ($env:UNSANDBOX_PORTAL_URL) { $env:UNSANDBOX_PORTAL_URL } else { "https://unsandbox.com" }).TrimEnd("/")
$LANGUAGES_CACHE_TTL = 3600  # 1 hour in seconds
$SDK_VERSION = "4.4.0"  # kept in sync with VERSION by scripts/set-version.sh

# Extension map: kept in sync with detect_language_from_extension() in clients/c/src/un.c
$EXT_MAP = @{
    ".py" = "python"; ".js" = "javascript"; ".mjs" = "javascript"; ".cjs" = "javascript"
    ".ts" = "typescript"; ".rb" = "ruby"; ".php" = "php"
    ".pl" = "perl"; ".pm" = "perl"
    ".raku" = "raku"; ".rakumod" = "raku"; ".p6" = "raku"; ".pl6" = "raku"
    ".sh" = "bash"; ".bash" = "bash"; ".r" = "r"; ".lua" = "lua"
    ".go" = "go"; ".rs" = "rust"; ".c" = "c"
    ".cpp" = "cpp"; ".cc" = "cpp"; ".cxx" = "cpp"; ".java" = "java"
    ".kt" = "kotlin"; ".kts" = "kotlin"; ".m" = "objc"; ".cs" = "csharp"
    ".fs" = "fsharp"; ".fsx" = "fsharp"; ".hs" = "haskell"; ".ml" = "ocaml"
    ".clj" = "clojure"; ".scm" = "scheme"; ".ss" = "scheme"
    ".erl" = "erlang"; ".ex" = "elixir"; ".exs" = "elixir"; ".jl" = "julia"
    ".d" = "d"; ".nim" = "nim"; ".zig" = "zig"; ".v" = "v"; ".cr" = "crystal"
    ".dart" = "dart"; ".groovy" = "groovy"
    ".f" = "fortran"; ".f90" = "fortran"; ".f95" = "fortran"; ".f03" = "fortran"; ".f08" = "fortran"
    ".lisp" = "commonlisp"; ".cl" = "commonlisp"; ".lsp" = "lumbda"
    ".cob" = "cobol"; ".cbl" = "cobol"; ".tcl" = "tcl"; ".awk" = "awk"
    ".pro" = "prolog"; ".p" = "prolog"
    ".4th" = "forth"; ".forth" = "forth"; ".fth" = "forth"
    ".ps1" = "powershell"
}

# Compound suffixes, checked before the single extension (mirrors C
# detect_language_from_extension): x.deno.ts -> deno, x.ts -> typescript.
$COMPOUND_EXT_MAP = [ordered]@{
    ".deno.ts" = "deno"
    ".dotnet.cs" = "dotnet"
}

# Language for a compound suffix (case-insensitive), or $null. A stem is
# required: "x.deno.ts" matches, ".deno.ts" alone does not.
function Get-CompoundLanguage {
    param([string]$Path)
    $base = [System.IO.Path]::GetFileName($Path)
    if (-not $base) { return $null }
    $lower = $base.ToLowerInvariant()
    foreach ($suffix in $COMPOUND_EXT_MAP.Keys) {
        if ($base.Length -gt $suffix.Length -and $lower.EndsWith($suffix)) {
            return $COMPOUND_EXT_MAP[$suffix]
        }
    }
    return $null
}

$script:AccountIndex = $null
# Target OS from the global --os flag: $null = API default (linux)
$script:TargetOs = $null

# Normalize a target OS name, case-insensitive: "linux" or "freebsd"; throws otherwise
function ConvertTo-TargetOs {
    param($Value)
    $os = "$Value".ToLower()
    if ($os -eq "linux" -or $os -eq "freebsd") { return $os }
    throw "invalid os '$Value' (expected linux or freebsd)"
}

# Add "os" to a request payload when a target OS is given
function Add-TargetOs {
    param($Payload, $TargetOs = $script:TargetOs)
    if ($null -ne $TargetOs) { $Payload["os"] = ConvertTo-TargetOs $TargetOs }
    return $Payload
}

function Load-AccountsCSV {
    param($Path, $Index)
    if (-not (Test-Path $Path)) { return $null }
    try {
        $rows = @()
        Get-Content $Path | Where-Object {
            $_.Trim() -ne "" -and -not $_.TrimStart().StartsWith("#")
        } | ForEach-Object {
            $parts = $_ -split ","
            if ($parts.Count -ge 2) {
                $rows += ,@($parts[0].Trim(), $parts[1].Trim())
            }
        }
        if ($Index -lt $rows.Count) {
            return $rows[$Index]
        }
    } catch {}
    return $null
}

function Get-ApiKeys {
    $homeDir = $env:HOME
    if (-not $homeDir) { $homeDir = $env:USERPROFILE }

    # --account N: load row N from accounts.csv, bypasses env vars
    if ($null -ne $script:AccountIndex) {
        $result = Load-AccountsCSV -Path "$homeDir/.unsandbox/accounts.csv" -Index $script:AccountIndex
        if (-not $result) {
            $result = Load-AccountsCSV -Path "./accounts.csv" -Index $script:AccountIndex
        }
        if ($result) { return $result }
        Write-Error "Error: account $($script:AccountIndex) not found in accounts.csv"
        exit 1
    }

    $publicKey = $env:UNSANDBOX_PUBLIC_KEY
    $secretKey = $env:UNSANDBOX_SECRET_KEY

    # Fallback to old UNSANDBOX_API_KEY for backwards compat
    if (-not $publicKey -and $env:UNSANDBOX_API_KEY) {
        $publicKey = $env:UNSANDBOX_API_KEY
        $secretKey = ""
    }

    if ($publicKey -and $secretKey) {
        return @($publicKey, $secretKey)
    }

    if ($publicKey) {
        return @($publicKey, "")
    }

    # accounts.csv fallback (row 0 or UNSANDBOX_ACCOUNT env var)
    $rowIdx = 0
    if ($env:UNSANDBOX_ACCOUNT) {
        try { $rowIdx = [int]$env:UNSANDBOX_ACCOUNT } catch {}
    }
    $result = Load-AccountsCSV -Path "$homeDir/.unsandbox/accounts.csv" -Index $rowIdx
    if (-not $result) {
        $result = Load-AccountsCSV -Path "./accounts.csv" -Index $rowIdx
    }
    if ($result) { return $result }

    Write-Error "Error: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set"
    exit 1
}

# HMAC signs the path only: strip any "?query" so query-string endpoints
# sign identically to clients/c/src/un.c ("timestamp:METHOD:path:body").
function Get-SignPath {
    param($Endpoint)
    return ("$Endpoint" -split '\?', 2)[0]
}

# HttpClient that never follows redirects, so the signed Authorization /
# X-Signature headers can never be replayed to another origin.
function New-UnHttpClient {
    param([int]$TimeoutSeconds = 120)
    $handler = New-Object System.Net.Http.HttpClientHandler
    $handler.AllowAutoRedirect = $false
    $client = New-Object System.Net.Http.HttpClient($handler)
    $client.Timeout = [TimeSpan]::FromSeconds($TimeoutSeconds)
    return $client
}

# Pull status code, body and Retry-After out of an Invoke-RestMethod error
# record (works on both PowerShell 7 HttpResponseMessage and 5.1 WebResponse).
function Get-HttpErrorInfo {
    param($ErrorRecord)
    $info = @{ StatusCode = 0; Body = ""; RetryAfter = $null }
    $resp = $ErrorRecord.Exception.Response
    if ($resp) {
        try { $info.StatusCode = [int]$resp.StatusCode } catch {}
        try {
            if ($resp.Headers -and $resp.Headers.RetryAfter) {
                $ra = $resp.Headers.RetryAfter
                if ($ra.Delta) { $info.RetryAfter = [int]$ra.Delta.TotalSeconds }
            } elseif ($resp.Headers -and $resp.Headers["Retry-After"]) {
                $info.RetryAfter = "$($resp.Headers["Retry-After"])"
            }
        } catch {}
        if ($resp -is [System.Net.WebResponse]) {
            try {
                $reader = New-Object System.IO.StreamReader($resp.GetResponseStream())
                $info.Body = $reader.ReadToEnd()
            } catch {}
        }
    }
    if (-not $info.Body -and $ErrorRecord.ErrorDetails -and $ErrorRecord.ErrorDetails.Message) {
        $info.Body = $ErrorRecord.ErrorDetails.Message
    }
    return $info
}

# Print API message, buy-credit URL and Retry-After for 402 / 403 / 429
# responses, matching print_http_error() in clients/c/src/un.c.
# Returns $true when it printed something.
function Write-HttpErrorDetail {
    param([int]$StatusCode, [string]$Body, $RetryAfter = $null)
    if ($StatusCode -ne 402 -and $StatusCode -ne 403 -and $StatusCode -ne 429) { return $false }
    $data = $null
    try { if ($Body) { $data = $Body | ConvertFrom-Json } } catch {}
    $err = if ($data -and $data.error) { "$($data.error)" } else { "" }
    $msg = if ($data -and $data.message) { "$($data.message)" } else { "" }
    if ($StatusCode -eq 402) {
        if ($err -eq "deep_freeze") { [Console]::Error.WriteLine("Error: Account in deep freeze (HTTP 402)") }
        elseif ($err -eq "out_of_credit") { [Console]::Error.WriteLine("Error: Out of credit (HTTP 402)") }
        else { [Console]::Error.WriteLine("Error: Payment required (HTTP 402)") }
        if ($msg) { [Console]::Error.WriteLine("  $msg") } elseif ($err) { [Console]::Error.WriteLine("  $err") }
        if ($data) {
            $bal = if ($null -ne $data.credit_balance_usd) { "$($data.credit_balance_usd)" } elseif ($null -ne $data.balance) { "$($data.balance)" } else { "" }
            if ($bal) { [Console]::Error.WriteLine("  Balance: " + $(if ($bal.StartsWith('$')) { "" } else { '$' }) + $bal) }
        }
    } elseif ($StatusCode -eq 429) {
        if ($msg) { [Console]::Error.WriteLine("Error: Rate limit exceeded (HTTP 429): $msg") }
        elseif ($err) { [Console]::Error.WriteLine("Error: Rate limit exceeded (HTTP 429): $err") }
        else { [Console]::Error.WriteLine("Error: Too many requests (HTTP 429). Please wait and try again.") }
        # A numeric Retry-After header wins, then body retry_after_s / retry_after
        # (matching clients/c/src/un.c)
        $ra = $null
        if ($null -ne $RetryAfter -and "$RetryAfter".Trim() -match '^\d+(\.\d+)?$') { $ra = "$RetryAfter".Trim() }
        elseif ($data -and "$($data.retry_after_s)" -match '^\d+(\.\d+)?$') { $ra = $data.retry_after_s }
        elseif ($data -and "$($data.retry_after)" -match '^\d+(\.\d+)?$') { $ra = $data.retry_after }
        if ($null -ne $ra -and "$ra" -ne "" -and "$ra" -ne "0") { [Console]::Error.WriteLine("  Retry after $ra seconds.") }
    } else {
        if ($msg) { [Console]::Error.WriteLine("Error: HTTP 403: $msg") }
        elseif ($err) { [Console]::Error.WriteLine("Error: HTTP 403: $err") }
        else { [Console]::Error.WriteLine("Error: HTTP 403 Forbidden") }
    }
    $url = $null
    if ($data) {
        if ($data.buy_credit_url) { $url = "$($data.buy_credit_url)" }
        elseif ($data.fund -and $data.fund.card_url) { $url = "$($data.fund.card_url)" }
        elseif ($data.topup_url) { $url = "$($data.topup_url)" }
    }
    if ($url) {
        [Console]::Error.WriteLine("  Buy credit: $url")
        [Console]::Error.WriteLine("Hint: add credit with 'un key --buy-credit' or open $url")
    }
    return $true
}

# True for HTTP 402, 429, or a 403 whose body says credit is required (error /
# code in credit_required, out_of_credit, payment_required, insufficient_credit,
# or a buy_credit_url / fund.card_url / topup_url).
function Test-PaymentRateResponse {
    param([int]$StatusCode, [string]$Body)
    if ($StatusCode -eq 402 -or $StatusCode -eq 429) { return $true }
    if ($StatusCode -ne 403) { return $false }
    $data = $null
    try { if ($Body) { $data = $Body | ConvertFrom-Json } } catch {}
    if (-not $data) { return $false }
    $creditErrors = @("credit_required", "out_of_credit", "payment_required", "insufficient_credit")
    if ($creditErrors -contains "$($data.error)" -or $creditErrors -contains "$($data.code)") { return $true }
    if ($data.buy_credit_url -or $data.topup_url) { return $true }
    return [bool]($data.fund -and $data.fund.card_url)
}

function Invoke-Api {
    param($Endpoint, $Method = "GET", $Body = $null, $BaseUrl = $null)

    $publicKey, $secretKey = Get-ApiKeys
    $headers = @{
        "Authorization" = "Bearer $publicKey"
        "Content-Type" = "application/json"
    }

    # Add HMAC signature if secret key exists
    if ($secretKey) {
        $timestamp = [int][double]::Parse((Get-Date -UFormat %s))
        $bodyContent = if ($Body) { $Body } else { "" }
        $signPath = Get-SignPath $Endpoint
        $sigInput = "${timestamp}:${Method}:${signPath}:${bodyContent}"

        $hmac = New-Object System.Security.Cryptography.HMACSHA256
        $hmac.Key = [System.Text.Encoding]::UTF8.GetBytes($secretKey)
        $hash = $hmac.ComputeHash([System.Text.Encoding]::UTF8.GetBytes($sigInput))
        $signature = [System.BitConverter]::ToString($hash).Replace("-", "").ToLower()

        $headers["X-Timestamp"] = $timestamp.ToString()
        $headers["X-Signature"] = $signature
    }

    $base = if ($BaseUrl) { $BaseUrl } else { $API_BASE }
    $uri = "$base$Endpoint"

    try {
        if ($Body) {
            $response = Invoke-RestMethod -Uri $uri -Method $Method -Headers $headers -MaximumRedirection 0 -TimeoutSec 120 -Body $Body
        } else {
            $response = Invoke-RestMethod -Uri $uri -Method $Method -Headers $headers -MaximumRedirection 0 -TimeoutSec 120
        }
        return $response
    } catch {
        $errorMsg = $_.Exception.Message
        $httpErr = Get-HttpErrorInfo $_
        if (Write-HttpErrorDetail -StatusCode $httpErr.StatusCode -Body $httpErr.Body -RetryAfter $httpErr.RetryAfter) {
            exit 1
        }
        if ($errorMsg -match "401" -and $errorMsg -match "timestamp") {
            Write-Host "`e[31mError: Request timestamp expired (must be within 5 minutes of server time)`e[0m" -ForegroundColor Red
            Write-Host "`e[33mYour computer's clock may have drifted.`e[0m" -ForegroundColor Yellow
            Write-Host "Check your system time and sync with NTP if needed:"
            Write-Host "  Linux:   sudo ntpdate -s time.nist.gov"
            Write-Host "  macOS:   sudo sntp -sS time.apple.com"
            Write-Host "  Windows: w32tm /resync"
        } else {
            Write-Error "Error: $errorMsg"
        }
        exit 1
    }
}

# Internal API request function that returns status code info for sudo handling
function Invoke-ApiInternal {
    param($Endpoint, $Method = "GET", $Body = $null, $SudoOtp = $null, $SudoChallengeId = $null)

    $publicKey, $secretKey = Get-ApiKeys
    $headers = @{
        "Authorization" = "Bearer $publicKey"
        "Content-Type" = "application/json"
    }

    # Add HMAC signature if secret key exists
    if ($secretKey) {
        $timestamp = [int][double]::Parse((Get-Date -UFormat %s))
        $bodyContent = if ($Body) { $Body } else { "" }
        $signPath = Get-SignPath $Endpoint
        $sigInput = "${timestamp}:${Method}:${signPath}:${bodyContent}"

        $hmac = New-Object System.Security.Cryptography.HMACSHA256
        $hmac.Key = [System.Text.Encoding]::UTF8.GetBytes($secretKey)
        $hash = $hmac.ComputeHash([System.Text.Encoding]::UTF8.GetBytes($sigInput))
        $signature = [System.BitConverter]::ToString($hash).Replace("-", "").ToLower()

        $headers["X-Timestamp"] = $timestamp.ToString()
        $headers["X-Signature"] = $signature
    }

    # Add sudo OTP headers if provided
    if ($SudoOtp) {
        $headers["X-Sudo-OTP"] = $SudoOtp
    }
    if ($SudoChallengeId) {
        $headers["X-Sudo-Challenge"] = $SudoChallengeId
    }

    $uri = "$API_BASE$Endpoint"

    try {
        if ($Body) {
            $response = Invoke-RestMethod -Uri $uri -Method $Method -Headers $headers -MaximumRedirection 0 -TimeoutSec 120 -Body $Body
        } else {
            $response = Invoke-RestMethod -Uri $uri -Method $Method -Headers $headers -MaximumRedirection 0 -TimeoutSec 120
        }
        return @{ Success = $true; Response = $response; StatusCode = 200 }
    } catch {
        $statusCode = 0
        $responseBody = ""

        $httpErr = Get-HttpErrorInfo $_
        $statusCode = $httpErr.StatusCode
        $responseBody = $httpErr.Body

        return @{ Success = $false; StatusCode = $statusCode; ResponseBody = $responseBody; RetryAfter = $httpErr.RetryAfter; Error = $_.Exception.Message }
    }
}

# Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
function Invoke-SudoChallenge {
    param($ResponseBody, $Endpoint, $Method, $Body)

    # Extract challenge_id from response
    $challengeId = $null
    try {
        $parsed = $ResponseBody | ConvertFrom-Json
        $challengeId = $parsed.challenge_id
    } catch {}

    Write-Host "`e[33mConfirmation required. Check your email for a one-time code.`e[0m" -ForegroundColor Yellow
    # Never consume piped input as an OTP: require an interactive terminal.
    if ([Console]::IsInputRedirected) {
        [Console]::Error.WriteLine("Error: sudo OTP required but stdin is not a terminal; re-run interactively")
        exit 1
    }
    $otp = Read-Host "Enter OTP"

    if (-not $otp) {
        Write-Error "Operation cancelled"
        exit 1
    }

    $otp = $otp.Trim()

    # Retry the request with sudo headers
    return Invoke-ApiInternal -Endpoint $Endpoint -Method $Method -Body $Body -SudoOtp $otp -SudoChallengeId $challengeId
}

# Wrapper for destructive operations that may require 428 sudo OTP
function Invoke-ApiWithSudo {
    param($Endpoint, $Method = "GET", $Body = $null)

    $result = Invoke-ApiInternal -Endpoint $Endpoint -Method $Method -Body $Body

    if (-not $result.Success -and $result.StatusCode -eq 428) {
        $retryResult = Invoke-SudoChallenge -ResponseBody $result.ResponseBody -Endpoint $Endpoint -Method $Method -Body $Body
        if (-not $retryResult.Success) {
            if (Write-HttpErrorDetail -StatusCode $retryResult.StatusCode -Body $retryResult.ResponseBody -RetryAfter $retryResult.RetryAfter) { exit 1 }
            Write-Error "Error: $($retryResult.Error)"
            exit 1
        }
        return $retryResult.Response
    }

    if (-not $result.Success) {
        if (Write-HttpErrorDetail -StatusCode $result.StatusCode -Body $result.ResponseBody -RetryAfter $result.RetryAfter) { exit 1 }
        Write-Error "Error: $($result.Error)"
        exit 1
    }

    return $result.Response
}

function Invoke-ApiText {
    param($Endpoint, $Method, $Body, $BaseUrl = $null)

    $publicKey, $secretKey = Get-ApiKeys
    $headers = @{
        "Authorization" = "Bearer $publicKey"
        "Content-Type" = "text/plain"
    }

    # Add HMAC signature if secret key exists
    if ($secretKey) {
        $timestamp = [int][double]::Parse((Get-Date -UFormat %s))
        $bodyContent = if ($Body) { $Body } else { "" }
        $signPath = Get-SignPath $Endpoint
        $sigInput = "${timestamp}:${Method}:${signPath}:${bodyContent}"

        $hmac = New-Object System.Security.Cryptography.HMACSHA256
        $hmac.Key = [System.Text.Encoding]::UTF8.GetBytes($secretKey)
        $hash = $hmac.ComputeHash([System.Text.Encoding]::UTF8.GetBytes($sigInput))
        $signature = [System.BitConverter]::ToString($hash).Replace("-", "").ToLower()

        $headers["X-Timestamp"] = $timestamp.ToString()
        $headers["X-Signature"] = $signature
    }

    $base = if ($BaseUrl) { $BaseUrl } else { $API_BASE }
    $uri = "$base$Endpoint"

    try {
        $response = Invoke-RestMethod -Uri $uri -Method $Method -Headers $headers -MaximumRedirection 0 -TimeoutSec 120 -Body $Body
        return @{ Success = $true; Data = $response }
    } catch {
        $httpErr = Get-HttpErrorInfo $_
        Write-HttpErrorDetail -StatusCode $httpErr.StatusCode -Body $httpErr.Body -RetryAfter $httpErr.RetryAfter | Out-Null
        return @{ Success = $false; StatusCode = $httpErr.StatusCode; Error = $_.Exception.Message }
    }
}

function Read-EnvFile {
    param($Path)

    if (-not (Test-Path $Path)) {
        Write-Error "Error: Env file not found: $Path"
        exit 1
    }
    return Get-Content -Raw $Path
}

function Build-EnvContent {
    param($Envs, $EnvFile)

    $lines = @()

    # Add from -e flags
    foreach ($env in $Envs) {
        $lines += $env
    }

    # Add from --env-file
    if ($EnvFile) {
        $content = Read-EnvFile -Path $EnvFile
        foreach ($line in ($content -split "`n")) {
            $trimmed = $line.Trim()
            if ($trimmed -and -not $trimmed.StartsWith("#")) {
                $lines += $trimmed
            }
        }
    }

    return $lines -join "`n"
}

$MAX_ENV_CONTENT_SIZE = 65536

function Invoke-ServiceRedeploy {
    param($ServiceId, $Bootstrap = $null, $BootstrapContent = $null, $InputFiles = $null)

    $payload = @{}
    if ($Bootstrap) { $payload["bootstrap"] = $Bootstrap }
    if ($BootstrapContent) { $payload["bootstrap_content"] = $BootstrapContent }
    if ($InputFiles -and $InputFiles.Count -gt 0) { $payload["input_files"] = @($InputFiles) }
    $body = if ($payload.Count -gt 0) { $payload | ConvertTo-Json -Depth 10 -Compress } else { "{}" }
    return Invoke-Api -Endpoint "/services/$(Assert-PathId $ServiceId)/redeploy" -Method "POST" -Body $body
}

function Invoke-ServiceLock {
    param($ServiceId)

    return Invoke-Api -Endpoint "/services/$(Assert-PathId $ServiceId)/lock" -Method "POST" -Body "{}"
}

function Invoke-ServiceUnlock {
    param($ServiceId)

    return Invoke-ApiWithSudo -Endpoint "/services/$(Assert-PathId $ServiceId)/unlock" -Method "POST" -Body "{}"
}

function Invoke-ServiceUpdateDomains {
    param(
        [Parameter(Mandatory=$true)][string]$ServiceId,
        [AllowEmptyCollection()][string[]]$Domains = @(),
        [string]$Action = "custom_domains"
    )
    if (@("custom_domains", "add", "remove") -notcontains $Action) {
        throw "Invalid domains action '$Action': must be 'custom_domains', 'add', or 'remove'"
    }
    $safeId = Assert-PathId $ServiceId
    $domainList = @($Domains | ForEach-Object { $_.Trim() } | Where-Object { $_ -ne "" })
    $payload = @{}
    $payload[$Action] = @($domainList)
    $body = $payload | ConvertTo-Json -Compress -Depth 5
    return Invoke-Api -Endpoint "/services/$safeId/domains" -Method "PUT" -Body $body
}

function Invoke-ServiceFork {
    param(
        [Parameter(Mandatory=$true)][string]$ServiceId,
        [string]$Name = $null,
        $Ports = $null,
        $Vcpu = $null,
        [string]$NetworkMode = $null,
        $Start = $null
    )

    if ([string]::IsNullOrEmpty($ServiceId) -or $ServiceId.Length -gt 256 -or $ServiceId.Contains("..") -or $ServiceId -cnotmatch '^[A-Za-z0-9._-]+\z') {
        throw "Invalid service ID: $ServiceId"
    }

    $payload = @{}
    if (-not [string]::IsNullOrEmpty($Name)) {
        $payload["name"] = $Name
    }
    if ($null -ne $Ports) {
        $portList = @()
        if ($Ports -is [string]) {
            if ($Ports.Length -gt 0) {
                foreach ($tok in ($Ports -split ",")) {
                    $t = $tok.Trim()
                    if ($t -notmatch '^[0-9]{1,5}\z' -or [int]$t -lt 1 -or [int]$t -gt 65535) {
                        throw "Invalid ports list: $Ports"
                    }
                    $portList += [int]$t
                }
            }
        } elseif ($Ports -is [System.Collections.IEnumerable]) {
            foreach ($item in $Ports) {
                if ($item -is [bool]) {
                    throw "Invalid port: $item"
                }
                if ($item -is [int] -or $item -is [long]) {
                    $p = [int]$item
                } elseif ($item -is [string]) {
                    $t = $item.Trim()
                    if ($t -notmatch '^[0-9]{1,5}\z') {
                        throw "Invalid port: $item"
                    }
                    $p = [int]$t
                } else {
                    throw "Invalid port: $item"
                }
                if ($p -lt 1 -or $p -gt 65535) {
                    throw "Invalid port (must be 1-65535): $p"
                }
                $portList += $p
            }
        } else {
            throw "Invalid ports: must be comma-separated string or integer array"
        }
        if ($portList.Count -gt 0) {
            $payload["ports"] = @($portList)
        }
    }
    if ($null -ne $Vcpu) {
        if ($Vcpu -is [bool] -or -not ($Vcpu -is [int] -or $Vcpu -is [long])) {
            throw "vcpu must be an integer between 1 and 8"
        }
        $vInt = [int]$Vcpu
        if ($vInt -lt 1 -or $vInt -gt 8) {
            throw "vcpu must be an integer between 1 and 8"
        }
        $payload["vcpu"] = $vInt
    }
    if (-not [string]::IsNullOrEmpty($NetworkMode)) {
        if ($NetworkMode -cne "zerotrust" -and $NetworkMode -cne "semitrusted") {
            throw "network_mode must be zerotrust or semitrusted"
        }
        $payload["network_mode"] = $NetworkMode
    }
    if ($null -ne $Start) {
        if (-not ($Start -is [bool])) {
            throw "start must be a boolean"
        }
        $payload["start"] = $Start
    }

    $body = if ($payload.Count -gt 0) { $payload | ConvertTo-Json -Depth 10 -Compress } else { "{}" }
    return Invoke-Api -Endpoint "/services/$ServiceId/fork" -Method "POST" -Body $body
}

function Test-CronMaxUnattended {
    param($MaxUnattended)
    if ($null -eq $MaxUnattended) { return $null }
    if ($MaxUnattended -is [bool] -or -not ($MaxUnattended -is [int] -or $MaxUnattended -is [long])) {
        throw "max_unattended must be an integer between 1 and 100"
    }
    $val = [int]$MaxUnattended
    if ($val -lt 1 -or $val -gt 100) {
        throw "max_unattended must be an integer between 1 and 100"
    }
    return $val
}

function Invoke-ServiceCronGet {
    param([string]$ServiceId)

    $sid = Assert-PathId $ServiceId
    return Invoke-Api -Endpoint "/services/$sid/cron" -Method "GET"
}

function Invoke-ServiceCronSet {
    param(
        [string]$ServiceId,
        $Schedule,
        [string]$Command = $null,
        $MaxUnattended = $null
    )

    $sid = Assert-PathId $ServiceId
    $entryList = @()
    if ($Schedule -is [System.Collections.IEnumerable] -and -not ($Schedule -is [string])) {
        foreach ($e in $Schedule) {
            $s = if ($e -is [hashtable]) { $e["schedule"] } else { $e.schedule }
            $c = if ($e -is [hashtable]) { $e["command"] } else { $e.command }
            if ([string]::IsNullOrEmpty("$s") -or [string]::IsNullOrEmpty("$c")) {
                throw "Schedule and command are required"
            }
            $entryList += @{ schedule = "$s"; command = "$c" }
        }
    } else {
        if ([string]::IsNullOrEmpty("$Schedule") -or [string]::IsNullOrEmpty("$Command")) {
            throw "Schedule and command are required"
        }
        $entryList += @{ schedule = "$Schedule"; command = "$Command" }
    }
    if ($entryList.Count -eq 0) {
        throw "Schedule and command are required"
    }
    $payload = [ordered]@{ entries = @($entryList) }
    $mu = Test-CronMaxUnattended $MaxUnattended
    if ($null -ne $mu) {
        $payload["max_unattended"] = $mu
    }
    $body = $payload | ConvertTo-Json -Depth 10 -Compress
    return Invoke-Api -Endpoint "/services/$sid/cron" -Method "PUT" -Body $body
}

function Invoke-ServiceCronSync {
    param(
        [string]$ServiceId,
        $MaxUnattended = $null
    )

    $sid = Assert-PathId $ServiceId
    $payload = [ordered]@{ sync_crontab = $true }
    $mu = Test-CronMaxUnattended $MaxUnattended
    if ($null -ne $mu) {
        $payload["max_unattended"] = $mu
    }
    $body = $payload | ConvertTo-Json -Depth 10 -Compress
    return Invoke-Api -Endpoint "/services/$sid/cron" -Method "PUT" -Body $body
}

function Invoke-ServiceCronClear {
    param([string]$ServiceId)

    $sid = Assert-PathId $ServiceId
    return Invoke-Api -Endpoint "/services/$sid/cron" -Method "DELETE"
}

function Write-CronState {
    param($Result, [string]$ServiceId)

    $c = if ($null -ne $Result -and $null -ne $Result.cron) { $Result.cron } else { $Result }
    Write-Host "Cron for $ServiceId"
    if ($null -ne $c -and $null -ne $c.paused) {
        $paused = [bool]$c.paused
        $why = if ($c.pause_reason) { "$($c.pause_reason)" } elseif ($c.paused_reason) { "$($c.paused_reason)" } else { "" }
        if ($paused -and -not [string]::IsNullOrEmpty($why)) {
            Write-Host "  Paused: yes ($why)"
        } else {
            Write-Host "  Paused: $(if ($paused) { 'yes' } else { 'no' })"
        }
    }
    if ($null -ne $c -and ($null -ne $c.unattended_runs -or $null -ne $c.max_unattended)) {
        $runs = if ($null -ne $c.unattended_runs) { $c.unattended_runs } else { 0 }
        $maxU = if ($null -ne $c.max_unattended) { $c.max_unattended } else { "N/A" }
        Write-Host "  Unattended runs: $runs/$maxU"
    }
    $nxt = if ($null -ne $c -and $c.next_run_at) { "$($c.next_run_at)" } elseif ($null -ne $c -and $c.next_run) { "$($c.next_run)" } else { "N/A" }
    Write-Host "  Next run: $nxt"
    $entries = if ($null -ne $c -and $null -ne $c.entries) { @($c.entries) } else { @() }
    if ($entries.Count -gt 0) {
        Write-Host "  Entries:"
        foreach ($e in $entries) {
            if ($null -eq $e) { continue }
            $sched = if ($e.schedule) { "$($e.schedule)" } else { "?" }
            $ecmd = if ($e.command) { "$($e.command)" } else { "" }
            $enext = if ($e.next_run_at) { "   (next $($e.next_run_at))" } else { "" }
            Write-Host ("    {0,-16} {1}{2}" -f $sched, $ecmd, $enext)
        }
    } else {
        Write-Host "  Entries: none"
    }
}

function Invoke-ServiceEnvStatus {
    param($ServiceId)

    return Invoke-Api -Endpoint "/services/$(Assert-PathId $ServiceId)/env"
}

function Invoke-ServiceEnvSet {
    param($ServiceId, $EnvContent)

    if ($EnvContent.Length -gt $MAX_ENV_CONTENT_SIZE) {
        Write-Host "`e[31mError: Env content exceeds maximum size of 64KB`e[0m"
        return $false
    }

    $result = Invoke-ApiText -Endpoint "/services/$(Assert-PathId $ServiceId)/env" -Method "PUT" -Body $EnvContent
    return $result.Success
}

function Invoke-ServiceEnvExport {
    param($ServiceId)

    return Invoke-Api -Endpoint "/services/$(Assert-PathId $ServiceId)/env/export" -Method "POST" -Body "{}"
}

function Invoke-ServiceEnvDelete {
    param($ServiceId)

    try {
        Invoke-Api -Endpoint "/services/$(Assert-PathId $ServiceId)/env" -Method "DELETE"
        return $true
    } catch {
        return $false
    }
}

function Invoke-ServiceEnv {
    param($Action, $Target, $Envs, $EnvFile)

    switch ($Action) {
        "status" {
            if (-not $Target) {
                Write-Error "Error: service env status requires service ID"
                exit 1
            }
            $result = Invoke-ServiceEnvStatus -ServiceId $Target
            if ($result.has_vault) {
                Write-Host "`e[32mVault: configured`e[0m"
                if ($result.env_count) {
                    Write-Host "Variables: $($result.env_count)"
                }
                if ($result.updated_at) {
                    Write-Host "Updated: $($result.updated_at)"
                }
            } else {
                Write-Host "`e[33mVault: not configured`e[0m"
            }
        }
        "set" {
            if (-not $Target) {
                Write-Error "Error: service env set requires service ID"
                exit 1
            }
            if ($Envs.Count -eq 0 -and -not $EnvFile) {
                Write-Error "Error: service env set requires -e or --env-file"
                exit 1
            }
            $envContent = Build-EnvContent -Envs $Envs -EnvFile $EnvFile
            if (Invoke-ServiceEnvSet -ServiceId $Target -EnvContent $envContent) {
                Write-Host "`e[32mVault updated for service $Target`e[0m"
            } else {
                Write-Error "Error: Failed to update vault"
                exit 1
            }
        }
        "export" {
            if (-not $Target) {
                Write-Error "Error: service env export requires service ID"
                exit 1
            }
            $result = Invoke-ServiceEnvExport -ServiceId $Target
            $exported = if ($null -ne $result.env) { $result.env } else { $result.content }
            if ($exported) {
                Write-Host $exported -NoNewline
            }
        }
        "delete" {
            if (-not $Target) {
                Write-Error "Error: service env delete requires service ID"
                exit 1
            }
            if (Invoke-ServiceEnvDelete -ServiceId $Target) {
                Write-Host "`e[32mVault deleted for service $Target`e[0m"
            } else {
                Write-Error "Error: Failed to delete vault"
                exit 1
            }
        }
        default {
            Write-Error "Error: Unknown env action: $Action"
            Write-Host "Usage: pwsh un.ps1 service env <status|set|export|delete> <service_id>"
            exit 1
        }
    }
}

# Strict artifact basename: non-empty, not . / .., no leading -, no / or \,
# no NUL / control chars, <= 255 UTF-8 bytes.
function Test-SafeArtifactName {
    param([string]$Name)
    if ([string]::IsNullOrEmpty($Name)) { return $false }
    if ($Name -eq "." -or $Name -eq "..") { return $false }
    if ($Name.StartsWith("-")) { return $false }
    if ($Name.Contains("/") -or $Name.Contains("\")) { return $false }
    if ($Name -match '[\x00-\x1f\x7f]') { return $false }
    if ([System.Text.Encoding]::UTF8.GetByteCount($Name) -gt 255) { return $false }
    return $true
}

# Save each result.artifacts entry into $OutDir: strict basename, decode
# content_base64 (falling back to content), refuse a symlink / reparse point at
# our target, O_EXCL temp file in $OutDir + rename, owner rwx (0700),
# "Saved: <path>" on stderr. Returns the number of artifacts that failed.
function Save-UnArtifacts {
    param($Result, [string]$OutDir = ".")
    $artifacts = @()
    if ($null -ne $Result -and @($Result.PSObject.Properties.Name) -contains "artifacts" -and $null -ne $Result.artifacts) {
        $artifacts = @($Result.artifacts)
    }
    if ($artifacts.Count -eq 0) { return 0 }
    if (-not $OutDir) { $OutDir = "." }
    try {
        if (-not (Test-Path -LiteralPath $OutDir)) {
            [void](New-Item -ItemType Directory -Path $OutDir -Force -ErrorAction Stop)
        } elseif (-not (Test-Path -LiteralPath $OutDir -PathType Container)) {
            [Console]::Error.WriteLine("Error: artifact output path is not a directory: $OutDir")
            return $artifacts.Count
        }
    } catch {
        [Console]::Error.WriteLine("Error: cannot create artifact directory: ${OutDir}: $_")
        return $artifacts.Count
    }
    $dirFull = [System.IO.Path]::GetFullPath($OutDir)
    $failures = 0
    foreach ($a in $artifacts) {
        $name = "$($a.filename)"
        if (-not (Test-SafeArtifactName $name)) {
            $shown = $name -replace '[\x00-\x1f\x7f]', '?'
            [Console]::Error.WriteLine("Warning: skipping artifact with unsafe filename: $shown")
            $failures++
            continue
        }
        $b64 = if ($a.content_base64) { "$($a.content_base64)" } else { "$($a.content)" }
        if (-not $b64) {
            [Console]::Error.WriteLine("Warning: skipping artifact $name with no content")
            $failures++
            continue
        }
        try {
            $bytes = [System.Convert]::FromBase64String($b64)
        } catch {
            [Console]::Error.WriteLine("Error: invalid base64 content for artifact $name")
            $failures++
            continue
        }
        $target = Join-Path $dirFull $name
        if (Test-UnLink $target) {
            [Console]::Error.WriteLine("Error: refusing to write artifact through symlink: $target")
            $failures++
            continue
        }
        $tmp = Join-Path $dirFull (".un-artifact." + [System.IO.Path]::GetRandomFileName())
        $fs = $null
        try {
            $opts = [System.IO.FileStreamOptions]::new()
            $opts.Mode = [System.IO.FileMode]::CreateNew
            $opts.Access = [System.IO.FileAccess]::Write
            $opts.Share = [System.IO.FileShare]::None
            if (-not $IsWindows) {
                $opts.UnixCreateMode = [System.IO.UnixFileMode]"UserRead, UserWrite"
            }
            $fs = [System.IO.FileStream]::new($tmp, $opts)
            $fs.Write($bytes, 0, $bytes.Length)
            $fs.Flush($true)
            $fs.Dispose()
            $fs = $null
            if (-not $IsWindows) {
                [System.IO.File]::SetUnixFileMode($tmp, [System.IO.UnixFileMode]"UserRead, UserWrite, UserExecute")
            }
            [System.IO.File]::Move($tmp, $target, $true)
            [Console]::Error.WriteLine("Saved: $target")
        } catch {
            if ($fs) { try { $fs.Dispose() } catch {} }
            try { [System.IO.File]::Delete($tmp) } catch {}
            [Console]::Error.WriteLine("Error: could not write artifact ${target}: $_")
            $failures++
        }
    }
    return $failures
}

function Invoke-Execute {
    param($SourceFile, $EnvVars = @{}, $Network = $null, $Language = $null, $TargetOs = $script:TargetOs,
          [switch]$Artifacts, [string]$OutputDir = $null, $InputFiles = @(), $Vcpu = $null)

    # -o/--output DIR implies -a
    if ($OutputDir) { $Artifacts = $true }

    if ($Language) {
        # -s LANGUAGE CODE: SourceFile holds the inline code
        $language = $Language
        $code = $SourceFile
    } else {
        if (-not (Test-Path $SourceFile)) {
            Write-Error "Error: File not found: $SourceFile"
            exit 1
        }

        $ext = [System.IO.Path]::GetExtension($SourceFile).ToLower()
        $language = Get-CompoundLanguage $SourceFile
        if (-not $language) {
            $language = $EXT_MAP[$ext]
        }

        if (-not $language) {
            Write-Error "Error: Unknown extension: $ext"
            exit 1
        }

        $code = Get-Content -Raw $SourceFile
    }

    $payload = Add-TargetOs -Payload @{
        language = $language
        code = $code
    } -TargetOs $TargetOs

    if ($EnvVars.Count -gt 0) {
        $payload["env"] = $EnvVars
    }
    if ($Network) {
        $payload["network_mode"] = $Network
    }
    if ($InputFiles -and @($InputFiles).Count -gt 0) {
        $payload["input_files"] = @($InputFiles)
    }
    if ($Vcpu) {
        $payload["vcpu"] = [int]$Vcpu
    }
    if ($Artifacts) {
        $payload["return_artifact"] = $true
    }

    $body = $payload | ConvertTo-Json -Depth 10
    $result = Invoke-Api -Endpoint "/execute" -Method "POST" -Body $body
    # HTTP 202 {"job_id","status":"pending"|"running"} without stdout: poll
    # GET /jobs/:id until it finishes (exits 1 on timeout / bad job id).
    $result = Resolve-ServiceExecResult $result

    if ($result.stdout) {
        [Console]::Out.Write("$($result.stdout)")
    }
    if ($result.stderr) {
        [Console]::Error.Write("$($result.stderr)")
    }

    # Remote exit code: exit_code when present, else 1 for a failed / timeout /
    # cancelled job or a response with no stdout (nothing was verified).
    $names = @($result.PSObject.Properties.Name)
    $rc = 0
    $hasExit = ($names -contains "exit_code" -and $null -ne $result.exit_code)
    if ($hasExit) {
        try { $rc = [long]$result.exit_code } catch { $rc = 1 }
        # Clamp a non-zero remote exit code into 1..255 so it never wraps to 0
        if ($rc -ne 0 -and ($rc -lt 1 -or $rc -gt 255)) { $rc = 1 }
        $rc = [int]$rc
    }
    # A failed / timeout / cancelled job is never a success, even with exit_code 0
    if ($rc -eq 0 -and @("failed", "timeout", "cancelled") -contains "$($result.status)") {
        [Console]::Error.WriteLine("Error: job $($result.status)")
        $rc = 1
    } elseif ($rc -eq 0 -and -not $hasExit -and -not ($names -contains "stdout")) {
        [Console]::Error.WriteLine("Error: unexpected execute response")
        $rc = 1
    }

    # Save artifacts even when the run failed; remote exit code wins, then
    # any artifact failure exits 1.
    $artifactFailures = 0
    if ($Artifacts) {
        $dir = if ($OutputDir) { $OutputDir } else { "." }
        $artifactFailures = Save-UnArtifacts -Result $result -OutDir $dir
    }
    if ($rc -ne 0) { exit $rc }
    if ($artifactFailures -gt 0) { exit 1 }
    exit 0
}

function Invoke-ExecuteAsync {
    param(
        [Parameter(Mandatory=$true)][string]$Language,
        [Parameter(Mandatory=$true)][string]$Code,
        $EnvVars = @{},
        $Network = $null,
        $TargetOs = $script:TargetOs,
        [switch]$Artifacts,
        $InputFiles = @(),
        $Vcpu = $null,
        [int]$Ttl = 300
    )

    $payload = Add-TargetOs -Payload @{
        language = $Language
        code = $Code
        ttl = $Ttl
    } -TargetOs $TargetOs

    if ($EnvVars -and $EnvVars.Count -gt 0) {
        $payload["env"] = $EnvVars
    }
    if ($Network) {
        $payload["network_mode"] = $Network
    }
    if ($InputFiles -and @($InputFiles).Count -gt 0) {
        $payload["input_files"] = @($InputFiles)
    }
    if ($Vcpu) {
        $payload["vcpu"] = [int]$Vcpu
    }
    if ($Artifacts) {
        $payload["return_artifact"] = $true
    }

    $body = $payload | ConvertTo-Json -Depth 10
    return Invoke-Api -Endpoint "/execute/async" -Method "POST" -Body $body
}

function Get-UnsandboxJob {
    param([Parameter(Mandatory=$true)][string]$JobId)
    $safeId = Assert-PathId $JobId
    return Invoke-Api -Endpoint "/jobs/$safeId" -Method "GET"
}

function Cancel-UnsandboxJob {
    param([Parameter(Mandatory=$true)][string]$JobId)
    $safeId = Assert-PathId $JobId
    return Invoke-Api -Endpoint "/jobs/$safeId" -Method "DELETE"
}

function Invoke-Jobs {
    param($CmdArgs)
    $CmdArgs = @($CmdArgs)
    if ($CmdArgs.Count -eq 0) {
        [Console]::Error.WriteLine("Usage: pwsh un.ps1 jobs --get ID | --cancel ID")
        exit 1
    }
    if ($CmdArgs -contains "--get") {
        $idx = [array]::IndexOf($CmdArgs, "--get")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or "$($CmdArgs[$idx + 1])".StartsWith("-")) {
            [Console]::Error.WriteLine("Error: --get requires a job ID")
            exit 1
        }
        $jobId = "$($CmdArgs[$idx + 1])"
        $result = Get-UnsandboxJob -JobId $jobId
        $result | ConvertTo-Json -Depth 10
        return
    }
    if ($CmdArgs -contains "--cancel") {
        $idx = [array]::IndexOf($CmdArgs, "--cancel")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or "$($CmdArgs[$idx + 1])".StartsWith("-")) {
            [Console]::Error.WriteLine("Error: --cancel requires a job ID")
            exit 1
        }
        $jobId = "$($CmdArgs[$idx + 1])"
        $result = Cancel-UnsandboxJob -JobId $jobId
        if ($null -ne $result) {
            $result | ConvertTo-Json -Depth 10
        }
        return
    }
    [Console]::Error.WriteLine("Usage: pwsh un.ps1 jobs --get ID | --cancel ID")
    exit 1
}

# Create a snapshot of a session or service: --snapshot ID [--snapshot-name NAME] [--hot]
# --hot takes a live snapshot without freezing ("hot": true).
function Invoke-LiveSnapshot {
    param($CmdArgs, [string]$Kind)
    $idx = [array]::IndexOf($CmdArgs, "--snapshot")
    if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
        Write-Error "Error: --snapshot requires an ID"
        exit 1
    }
    $targetId = $CmdArgs[$idx + 1]
    $payload = @{ "hot" = [bool]($CmdArgs -contains "--hot") }
    if ($CmdArgs -contains "--snapshot-name") {
        $nIdx = [array]::IndexOf($CmdArgs, "--snapshot-name")
        if ($nIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$nIdx + 1]) {
            Write-Error "Error: --snapshot-name requires a name"
            exit 1
        }
        $payload["name"] = $CmdArgs[$nIdx + 1]
    }
    $body = $payload | ConvertTo-Json -Compress
    $result = Invoke-Api -Endpoint "/$Kind/$(Assert-PathId $targetId)/snapshot" -Method "POST" -Body $body
    Write-Host "`e[32mSnapshot created`e[0m"
    $result | ConvertTo-Json -Depth 5
}

function Invoke-Session {
    param($CmdArgs)

    if ($CmdArgs -contains "--list" -or $CmdArgs -contains "-l") {
        $result = Invoke-Api -Endpoint "/sessions"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($CmdArgs -contains "--kill") {
        $idx = [array]::IndexOf($CmdArgs, "--kill")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --kill requires a session ID"
            exit 1
        }
        $sessionId = $CmdArgs[$idx + 1]
        Invoke-Api -Endpoint "/sessions/$(Assert-PathId $sessionId)" -Method "DELETE"
        Write-Host "`e[32mSession terminated: $sessionId`e[0m"
        return
    }

    if ($CmdArgs -contains "--freeze") {
        $idx = [array]::IndexOf($CmdArgs, "--freeze")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or "$($CmdArgs[$idx + 1])".StartsWith("-")) {
            Write-Error "Error: --freeze requires a session ID"
            exit 1
        }
        $sessionId = $CmdArgs[$idx + 1]
        Invoke-Api -Endpoint "/sessions/$(Assert-PathId $sessionId)/freeze" -Method "POST" -Body "{}" | Out-Null
        Write-Host "`e[32mSession frozen: $sessionId`e[0m"
        return
    }

    if ($CmdArgs -contains "--unfreeze") {
        $idx = [array]::IndexOf($CmdArgs, "--unfreeze")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or "$($CmdArgs[$idx + 1])".StartsWith("-")) {
            Write-Error "Error: --unfreeze requires a session ID"
            exit 1
        }
        $sessionId = $CmdArgs[$idx + 1]
        Invoke-Api -Endpoint "/sessions/$(Assert-PathId $sessionId)/unfreeze" -Method "POST" -Body "{}" | Out-Null
        Write-Host "`e[32mSession unfreezing: $sessionId`e[0m"
        return
    }

    if ($CmdArgs -contains "--boost") {
        $idx = [array]::IndexOf($CmdArgs, "--boost")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --boost requires a session ID"
            exit 1
        }
        $sessionId = $CmdArgs[$idx + 1]
        $payload = @{}
        if ($CmdArgs -contains "--vcpu" -or $CmdArgs -contains "-v") {
            $vIdx = if ($CmdArgs -contains "--vcpu") { [array]::IndexOf($CmdArgs, "--vcpu") } else { [array]::IndexOf($CmdArgs, "-v") }
            if ($vIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$vIdx + 1]) {
                Write-Error "Error: --vcpu requires a value"
                exit 1
            }
            $vStr = "$($CmdArgs[$vIdx + 1])"
            $vcpuValue = 0
            if ($vStr -match '^\d+$') {
                try { $vcpuValue = [int]$vStr } catch { $vcpuValue = 0 }
            }
            if ($vcpuValue -lt 1 -or $vcpuValue -gt 8) {
                Write-Error "Error: vCPU must be between 1 and 8"
                exit 1
            }
            $payload["vcpu"] = $vcpuValue
        }
        $body = $payload | ConvertTo-Json -Compress
        Invoke-Api -Endpoint "/sessions/$(Assert-PathId $sessionId)/boost" -Method "POST" -Body $body | Out-Null
        Write-Host "`e[32mSession boosted: $sessionId`e[0m"
        return
    }

    if ($CmdArgs -contains "--unboost") {
        $idx = [array]::IndexOf($CmdArgs, "--unboost")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --unboost requires a session ID"
            exit 1
        }
        $sessionId = $CmdArgs[$idx + 1]
        Invoke-Api -Endpoint "/sessions/$(Assert-PathId $sessionId)/unboost" -Method "POST" -Body "{}" | Out-Null
        Write-Host "`e[32mSession unboosted: $sessionId`e[0m"
        return
    }

    if ($CmdArgs -contains "--execute") {
        $idx = [array]::IndexOf($CmdArgs, "--execute")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or "$($CmdArgs[$idx + 1])" -eq "--command") {
            [Console]::Error.WriteLine("Error: --execute requires ID and CMD")
            exit 1
        }
        $sessionId = $CmdArgs[$idx + 1]
        $execCmd = $null
        if ($CmdArgs -contains "--command") {
            $cIdx = [array]::IndexOf($CmdArgs, "--command")
            if (($cIdx + 1) -ge $CmdArgs.Count -or -not $CmdArgs[$cIdx + 1]) {
                [Console]::Error.WriteLine("Error: --command requires a value")
                exit 1
            }
            $execCmd = $CmdArgs[$cIdx + 1]
        } else {
            if (($idx + 2) -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 2]) {
                [Console]::Error.WriteLine("Error: --execute requires ID and CMD")
                exit 1
            }
            $execCmd = $CmdArgs[$idx + 2]
        }
        $payload = @{ language = "bash"; code = $execCmd } | ConvertTo-Json -Compress
        $result = Invoke-Api -Endpoint "/sessions/$(Assert-PathId $sessionId)/execute" -Method "POST" -Body $payload
        $result = Resolve-ServiceExecResult $result

        if ($result.stdout) {
            [Console]::Out.Write("$($result.stdout)")
        }
        if ($result.stderr) {
            [Console]::Error.Write("$($result.stderr)")
        }

        $names = @($result.PSObject.Properties.Name)
        $rc = 0
        $hasExit = ($names -contains "exit_code" -and $null -ne $result.exit_code)
        if ($hasExit) {
            try { $rc = [long]$result.exit_code } catch { $rc = 1 }
            if ($rc -ne 0 -and ($rc -lt 1 -or $rc -gt 255)) { $rc = 1 }
            $rc = [int]$rc
        }
        if ($rc -eq 0 -and @("failed", "timeout", "cancelled") -contains "$($result.status)") {
            [Console]::Error.WriteLine("Error: job $($result.status)")
            $rc = 1
        }
        exit $rc
    }

    if ($CmdArgs -contains "--snapshot") {
        Invoke-LiveSnapshot -CmdArgs $CmdArgs -Kind "sessions"
        return
    }

    # Create session
    $shell = "bash"
    if ($CmdArgs -contains "--shell" -or $CmdArgs -contains "-s") {
        $idx = if ($CmdArgs -contains "--shell") { [array]::IndexOf($CmdArgs, "--shell") } else { [array]::IndexOf($CmdArgs, "-s") }
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --shell requires a shell name"
            exit 1
        }
        $shell = $CmdArgs[$idx + 1]
    }

    # Parse input files and multiplexer flags
    $inputFiles = @()
    $multiplexer = $null
    for ($i = 0; $i -lt $CmdArgs.Count; $i++) {
        if ($CmdArgs[$i] -eq "--tmux") {
            $multiplexer = "tmux"
        } elseif ($CmdArgs[$i] -eq "--screen") {
            $multiplexer = "screen"
        } elseif ($CmdArgs[$i] -eq "-f" -and ($i + 1) -lt $CmdArgs.Count) {
            $filepath = $CmdArgs[$i + 1]
            if (-not (Test-Path $filepath)) {
                Write-Error "Error: Input file not found: $filepath"
                exit 1
            }
            $content = [System.IO.File]::ReadAllBytes($filepath)
            $b64Content = [Convert]::ToBase64String($content)
            $inputFiles += @{
                filename = [System.IO.Path]::GetFileName($filepath)
                content = $b64Content
            }
            $i++
        }
    }

    $payload = Add-TargetOs -Payload @{ shell = $shell }
    if ($multiplexer) {
        $payload["multiplexer"] = $multiplexer
    }
    if ($CmdArgs -contains "--network" -or $CmdArgs -contains "-n") {
        $nIdx = if ($CmdArgs -contains "--network") { [array]::IndexOf($CmdArgs, "--network") } else { [array]::IndexOf($CmdArgs, "-n") }
        if ($nIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$nIdx + 1]) {
            Write-Error "Error: --network requires a mode"
            exit 1
        }
        $payload["network_mode"] = $CmdArgs[$nIdx + 1]
    }
    if ($CmdArgs -contains "--vcpu" -or $CmdArgs -contains "-v") {
        $vIdx = if ($CmdArgs -contains "--vcpu") { [array]::IndexOf($CmdArgs, "--vcpu") } else { [array]::IndexOf($CmdArgs, "-v") }
        if ($vIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$vIdx + 1]) {
            Write-Error "Error: --vcpu requires a value"
            exit 1
        }
        $vStr = "$($CmdArgs[$vIdx + 1])"
        $vcpuValue = 0
        if ($vStr -match '^[0-9]+$') {
            try { $vcpuValue = [int]$vStr } catch { $vcpuValue = 0 }
        }
        if ($vcpuValue -lt 1 -or $vcpuValue -gt 8) {
            Write-Error "Error: vCPU must be between 1 and 8"
            exit 1
        }
        $payload["vcpu"] = $vcpuValue
    }
    if ($inputFiles.Count -gt 0) {
        $payload["input_files"] = $inputFiles
    }

    $body = $payload | ConvertTo-Json -Depth 10
    $result = Invoke-Api -Endpoint "/sessions" -Method "POST" -Body $body
    Write-Host "`e[33mSession created (WebSocket required for interactive)`e[0m"
    $result | ConvertTo-Json -Depth 5
}

# Resolve our home directory: $env:HOME, then $env:USERPROFILE, else $null
# (callers skip on-disk caching when no home is available).
function Get-HomeDir {
    if ($env:HOME) { return $env:HOME }
    if ($env:USERPROFILE) { return $env:USERPROFILE }
    return $null
}

function Test-IsSymlink {
    param([string]$Path)
    try {
        $item = Get-Item -LiteralPath $Path -Force -ErrorAction Stop
    } catch {
        return $false
    }
    if ($item.LinkType) { return $true }
    return [bool]($item.Attributes -band [System.IO.FileAttributes]::ReparsePoint)
}

function Test-IsUnixHost {
    return ((Get-Variable -Name IsLinux -ValueOnly -ErrorAction SilentlyContinue) -or
            (Get-Variable -Name IsMacOS -ValueOnly -ErrorAction SilentlyContinue))
}

function Get-LanguagesCachePath {
    $homeDir = Get-HomeDir
    if (-not $homeDir) { return $null }
    $cacheDir = Join-Path $homeDir ".unsandbox"
    if (Test-IsSymlink $cacheDir) { return $null }
    if (-not (Test-Path -LiteralPath $cacheDir)) {
        try {
            New-Item -ItemType Directory -Path $cacheDir -Force -ErrorAction Stop | Out-Null
            if (Test-IsUnixHost) { & chmod 700 -- $cacheDir 2>$null }
        } catch {
            return $null
        }
    }
    return Join-Path $cacheDir "languages.json"
}

function Get-CachedLanguages {
    $cachePath = Get-LanguagesCachePath
    if (-not $cachePath) {
        return $null
    }
    if (-not (Test-Path -LiteralPath $cachePath)) {
        return $null
    }
    if (Test-IsSymlink $cachePath) {
        return $null
    }

    try {
        $cacheContent = Get-Content -Raw -LiteralPath $cachePath | ConvertFrom-Json
        $currentTime = [int][double]::Parse((Get-Date -UFormat %s))

        if ($cacheContent.timestamp -and ($currentTime - $cacheContent.timestamp) -lt $LANGUAGES_CACHE_TTL) {
            return $cacheContent.languages
        }
    } catch {
        # Cache is invalid, return null
    }
    return $null
}

function Save-LanguagesCache {
    param($Languages)

    $cachePath = Get-LanguagesCachePath
    if (-not $cachePath) {
        return
    }
    if (Test-IsSymlink $cachePath) {
        return
    }
    $timestamp = [int][double]::Parse((Get-Date -UFormat %s))

    $cacheData = @{
        languages = $Languages
        timestamp = $timestamp
    }

    $tmpPath = Join-Path (Split-Path -Parent $cachePath) (".languages.json." + [guid]::NewGuid().ToString("N") + ".tmp")
    try {
        $json = $cacheData | ConvertTo-Json -Compress
        # CreateNew fails if our temp path already exists (no clobbering a planted file)
        $fs = [System.IO.File]::Open($tmpPath, [System.IO.FileMode]::CreateNew, [System.IO.FileAccess]::Write)
        try {
            if (Test-IsUnixHost) { & chmod 600 -- $tmpPath 2>$null }
            $bytes = [System.Text.Encoding]::UTF8.GetBytes($json)
            $fs.Write($bytes, 0, $bytes.Length)
        } finally {
            $fs.Dispose()
        }
        Move-Item -LiteralPath $tmpPath -Destination $cachePath -Force -ErrorAction Stop
    } catch {
        # Silently fail if we can't write cache
        Remove-Item -LiteralPath $tmpPath -Force -ErrorAction SilentlyContinue
    }
}

function Invoke-Languages {
    param($CmdArgs)

    $jsonOutput = $CmdArgs -contains "--json"

    # Check cache first
    $languages = Get-CachedLanguages

    if (-not $languages) {
        # Fetch from API
        $result = Invoke-Api -Endpoint "/languages"
        $languages = $result.languages

        # Save to cache
        if ($languages) {
            Save-LanguagesCache -Languages $languages
        }
    }

    if ($jsonOutput) {
        # Output as JSON array
        $languages | ConvertTo-Json -Compress
    } else {
        # Output one language per line
        foreach ($lang in $languages) {
            Write-Output $lang
        }
    }
}

# The accounts.csv the credentials came from, or $null (env vars). Mirrors Get-ApiKeys.
function Get-CredentialsCsvPath {
    $homeDir = $env:HOME
    if (-not $homeDir) { $homeDir = $env:USERPROFILE }
    $idx = $script:AccountIndex
    if ($null -eq $idx) {
        if ($env:UNSANDBOX_PUBLIC_KEY -and $env:UNSANDBOX_SECRET_KEY) { return $null }
        $idx = 0
        if ($env:UNSANDBOX_ACCOUNT) { try { $idx = [int]$env:UNSANDBOX_ACCOUNT } catch {} }
    }
    foreach ($p in @("$homeDir/.unsandbox/accounts.csv", "./accounts.csv")) {
        if (Load-AccountsCSV -Path $p -Index $idx) { return $p }
    }
    return $null
}

function Set-PrivateMode {
    param($Path, [switch]$Directory)
    if ($IsWindows) { return }
    $mode = if ($Directory) { "UserRead, UserWrite, UserExecute" } else { "UserRead, UserWrite" }
    [System.IO.File]::SetUnixFileMode($Path, [System.IO.UnixFileMode]$mode)
}

# True when $Path is a symlink / reparse point (dangling links included).
function Test-UnLink {
    param([string]$Path)
    $fi = [System.IO.FileInfo]::new($Path)
    try { if ($fi.LinkTarget) { return $true } } catch {}
    try {
        $attr = [int]$fi.Attributes
        if ($attr -ne -1 -and ($attr -band [int][System.IO.FileAttributes]::ReparsePoint)) { return $true }
    } catch {}
    try {
        $item = Get-Item -LiteralPath $Path -Force -ErrorAction Stop
        if ($item.LinkType -or ($item.Attributes -band [System.IO.FileAttributes]::ReparsePoint)) { return $true }
    } catch {}
    return $false
}

# Write $Content to $Path atomically with mode 0600: refuse a symlink at our
# target, create a random temp file in our same directory (CreateNew = O_EXCL,
# created 0600 on Unix), fsync, then rename it over our target. Our temp file
# is removed on any failure; errors are rethrown. -Mode (octal, e.g. "700")
# is applied to our temp BEFORE our rename, so our target never has a looser mode.
function Write-PrivateFileAtomic {
    param([string]$Path, [string]$Content, [string]$Mode = "600")
    $full = [System.IO.Path]::GetFullPath($Path)
    if (Test-UnLink $full) { throw "Refusing to write through symlink: $full" }
    $dir = [System.IO.Path]::GetDirectoryName($full)
    $tmp = Join-Path $dir (".$([System.IO.Path]::GetFileName($full)).$([System.IO.Path]::GetRandomFileName()).tmp")
    $fs = $null
    try {
        $opts = [System.IO.FileStreamOptions]::new()
        $opts.Mode = [System.IO.FileMode]::CreateNew
        $opts.Access = [System.IO.FileAccess]::Write
        $opts.Share = [System.IO.FileShare]::None
        if (-not $IsWindows) {
            $opts.UnixCreateMode = [System.IO.UnixFileMode]"UserRead, UserWrite"
        }
        $fs = [System.IO.FileStream]::new($tmp, $opts)
        $bytes = (New-Object System.Text.UTF8Encoding($false)).GetBytes($Content)
        $fs.Write($bytes, 0, $bytes.Length)
        $fs.Flush($true)
        $fs.Dispose()
        $fs = $null
        if ($Mode -eq "600" -or $IsWindows) {
            Set-PrivateMode $tmp
        } else {
            & chmod -- $Mode $tmp
            if ($LASTEXITCODE -ne 0) { throw "chmod $Mode failed for $tmp" }
        }
        [System.IO.File]::Move($tmp, $full, $true)
    } catch {
        if ($fs) { try { $fs.Dispose() } catch {} }
        try { [System.IO.File]::Delete($tmp) } catch {}
        throw
    }
}

# Replace the secret (2nd field) on the line whose 1st field is the public key.
# Every other line, field, comment and the order stay as they are. Temp file (0600) + rename.
function Update-AccountsCsv {
    param($Path, $PublicKey, $NewSecret)
    $full = [System.IO.Path]::GetFullPath($Path)
    $lines = [System.IO.File]::ReadAllText($full) -split "`n"
    $changed = $false
    for ($i = 0; $i -lt $lines.Count; $i++) {
        $t = $lines[$i].Trim()
        if (-not $t -or $t.StartsWith("#")) { continue }
        $fields = $lines[$i] -split ","
        if ($fields.Count -ge 2 -and $fields[0].Trim() -eq $PublicKey) {
            $fields[1] = $NewSecret
            $lines[$i] = $fields -join ","
            $changed = $true
            break
        }
    }
    if (-not $changed) { return $false }
    try {
        Write-PrivateFileAtomic -Path $full -Content ($lines -join "`n")
    } catch {
        [Console]::Error.WriteLine("Error: cannot update ${full}: $($_.Exception.Message)")
        return $false
    }
    return $true
}

# un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
function Invoke-KeyRotate {
    param($Otp)
    $publicKey, $secretKey = Get-ApiKeys
    $path = "/keys/self/rotate-secret"
    $body = "{}"
    $homeDir = $env:HOME
    if (-not $homeDir) { $homeDir = $env:USERPROFILE }
    $dir = "$homeDir/.unsandbox"
    $sha = [System.Security.Cryptography.SHA256]::Create()
    $pkHash = [System.BitConverter]::ToString($sha.ComputeHash([System.Text.Encoding]::UTF8.GetBytes($publicKey))).Replace("-", "").ToLower()
    $challengeFile = "$dir/rotate-$($pkHash.Substring(0, 16)).challenge"

    $post = {
        param($code, $challenge)
        $timestamp = [DateTimeOffset]::UtcNow.ToUnixTimeSeconds()
        $hmac = New-Object System.Security.Cryptography.HMACSHA256
        $hmac.Key = [System.Text.Encoding]::UTF8.GetBytes($secretKey)
        $hash = $hmac.ComputeHash([System.Text.Encoding]::UTF8.GetBytes("${timestamp}:POST:${path}:${body}"))
        $signature = [System.BitConverter]::ToString($hash).Replace("-", "").ToLower()
        $client = New-UnHttpClient -TimeoutSeconds 120
        $req = New-Object System.Net.Http.HttpRequestMessage([System.Net.Http.HttpMethod]::Post, "$API_BASE$path")
        $req.Content = New-Object System.Net.Http.StringContent($body, [System.Text.Encoding]::UTF8, "application/json")
        $req.Content.Headers.ContentType = [System.Net.Http.Headers.MediaTypeHeaderValue]::new("application/json")
        $req.Headers.TryAddWithoutValidation("Authorization", "Bearer $publicKey") | Out-Null
        $req.Headers.Add("X-Timestamp", "$timestamp")
        $req.Headers.Add("X-Signature", $signature)
        if ($code) {
            $req.Headers.Add("X-Sudo-OTP", $code)
            $req.Headers.Add("X-Sudo-Challenge", "$challenge")
        }
        try {
            $resp = $client.SendAsync($req).GetAwaiter().GetResult()
            $text = $resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()
        } catch {
            [Console]::Error.WriteLine("Error: $($_.Exception.Message)")
            exit 4
        }
        $data = $null
        try { $data = $text | ConvertFrom-Json } catch {}
        $retryAfter = $null
        try {
            $ra = $resp.Headers.RetryAfter
            if ($ra -and $ra.Delta) { $retryAfter = [int]$ra.Delta.TotalSeconds }
        } catch {}
        return @{ Status = [int]$resp.StatusCode; Data = $data; Body = $text; RetryAfter = $retryAfter }
    }

    if ($Otp) {
        # Refuse to follow a symlink planted at our challenge path
        if ((Test-UnLink $challengeFile) -or -not (Test-Path -LiteralPath $challengeFile -PathType Leaf)) {
            [Console]::Error.WriteLine("Error: no rotation in progress; run: un key --rotate")
            exit 2
        }
        $challenge = ([System.IO.File]::ReadAllText($challengeFile)).Trim()
        $result = & $post $Otp.Trim() $challenge
        # Spent on success, gone on 404/410; kept on 400/401/403/429/5xx so a
        # mistyped code or a rate limit can be retried.
        $st = $result.Status
        if (($st -ge 200 -and $st -lt 300) -or $st -eq 404 -or $st -eq 410) {
            Remove-Item -Force -ErrorAction SilentlyContinue $challengeFile
        }
    } else {
        $result = & $post $null $null
        if ($result.Status -eq 428) {
            $challenge = "$($result.Data.challenge_id)"
            if (-not [Console]::IsInputRedirected) {
                [Console]::Error.WriteLine("One-time code emailed to the key owner.")
                [Console]::Error.Write("Code: ")
                $code = [Console]::In.ReadLine()
                if (-not $code -or -not $code.Trim()) {
                    [Console]::Error.WriteLine("Error: cancelled")
                    exit 1
                }
                $result = & $post $code.Trim() $challenge
            } else {
                if (-not (Test-Path $dir)) {
                    New-Item -ItemType Directory -Path $dir -Force | Out-Null
                    Set-PrivateMode $dir -Directory
                }
                try {
                    Write-PrivateFileAtomic -Path $challengeFile -Content $challenge
                } catch {
                    [Console]::Error.WriteLine("Error: cannot save challenge to ${challengeFile}: $($_.Exception.Message)")
                    exit 1
                }
                Write-Output "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
                exit 0
            }
        }
    }

    if ($result.Status -ne 200) {
        $err = "$($result.Data.error)"
        if ($result.Status -eq 403 -and $err -eq "email_required") {
            [Console]::Error.WriteLine("Error: this key has no email; add one or use POST /keys/recover")
            exit 3
        }
        if ($result.Status -eq 401) {
            [Console]::Error.WriteLine("Error: authentication failed")
            exit 3
        }
        if (Test-PaymentRateResponse -StatusCode $result.Status -Body $result.Body) {
            Write-HttpErrorDetail -StatusCode $result.Status -Body $result.Body -RetryAfter $result.RetryAfter | Out-Null
            exit 4
        }
        $msg = if ($result.Data.message) { $result.Data.message } elseif ($err) { $err } else { "HTTP $($result.Status)" }
        [Console]::Error.WriteLine("Error: $msg")
        exit 4
    }
    $newSecret = "$($result.Data.secret)"
    if (-not $newSecret) {
        [Console]::Error.WriteLine("Error: API returned no secret")
        exit 4
    }

    $csvPath = Get-CredentialsCsvPath
    if ($csvPath -and (Update-AccountsCsv -Path $csvPath -PublicKey $publicKey -NewSecret $newSecret)) {
        Write-Output "Secret rotated. Updated $csvPath (public key $publicKey)."
    } else {
        Write-Output "New secret (shown once, store it now): $newSecret"
        Write-Output "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."
    }
    exit 0
}

# Strict browser-launch URL check: http(s) scheme, non-empty host, no userinfo,
# and no whitespace or control characters anywhere.
function Test-SafeBrowserUrl {
    param([string]$Url)
    if ([string]::IsNullOrEmpty($Url)) { return $false }
    if ($Url -match '[\x00-\x20\x7f-\x9f]') { return $false }
    if ($Url -notmatch '^(?i)https?://([^/?#]*)') { return $false }
    $authority = $Matches[1]
    if ($authority.Contains('@')) { return $false }
    $hostPart = $authority -replace ':[0-9]*$', ''
    if ([string]::IsNullOrEmpty($hostPart)) { return $false }
    $parsed = $null
    if (-not [Uri]::TryCreate($Url, [UriKind]::Absolute, [ref]$parsed)) { return $false }
    return ($parsed.Scheme -eq 'http' -or $parsed.Scheme -eq 'https') -and -not [string]::IsNullOrEmpty($parsed.Host)
}

function Invoke-Key {
    param($CmdArgs)

    # --buy-credit: buy credit page
    $buyCredit = ($CmdArgs -contains "--buy-credit")
    $publicKey, $secretKey = Get-ApiKeys

    if ($buyCredit) {
        $url = "$PORTAL_BASE/buy-credit?key=$([Uri]::EscapeDataString("$publicKey"))"
        if (-not (Test-SafeBrowserUrl $url)) {
            Write-Host "Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)" -ForegroundColor Red
            exit 1
        }
        Write-Host "Opening buy credit page in browser..."
        Write-Host "If browser doesn't open, visit: $url"
        try {
            if ($IsWindows) {
                # Hand our URL to the URL protocol handler as one argument; never
                # ShellExecute a raw string (it could name a local program).
                Start-Process -FilePath "rundll32.exe" -ArgumentList @("url.dll,FileProtocolHandler", $url)
            } elseif ($IsMacOS) {
                & open $url 2>$null
            } elseif ($IsLinux) {
                & xdg-open $url 2>$null
            }
        } catch { }
        return
    }

    # POST /keys/validate, signed in-process; read the status even on 401
    $path = "/keys/validate"
    $client = New-UnHttpClient -TimeoutSeconds 30
    $req = New-Object System.Net.Http.HttpRequestMessage([System.Net.Http.HttpMethod]::Post, "$API_BASE$path")
    $req.Content = New-Object System.Net.Http.StringContent("", [System.Text.Encoding]::UTF8, "application/json")
    $req.Content.Headers.ContentType = [System.Net.Http.Headers.MediaTypeHeaderValue]::new("application/json")
    $req.Headers.TryAddWithoutValidation("Authorization", "Bearer $publicKey") | Out-Null
    if ($secretKey) {
        $timestamp = [DateTimeOffset]::UtcNow.ToUnixTimeSeconds()
        $hmac = New-Object System.Security.Cryptography.HMACSHA256
        $hmac.Key = [System.Text.Encoding]::UTF8.GetBytes($secretKey)
        $hash = $hmac.ComputeHash([System.Text.Encoding]::UTF8.GetBytes("${timestamp}:POST:${path}:"))
        $req.Headers.Add("X-Timestamp", "$timestamp")
        $req.Headers.Add("X-Signature", [System.BitConverter]::ToString($hash).Replace("-", "").ToLower())
    }
    try {
        $resp = $client.SendAsync($req).GetAwaiter().GetResult()
        $text = $resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()
        $code = [int]$resp.StatusCode
    } catch {
        [Console]::Error.WriteLine("Error: request to $API_BASE$path failed: $($_.Exception.Message)")
        exit 1
    }
    $result = $null
    try { $result = $text | ConvertFrom-Json } catch {}
    if ($null -eq $result -or $result -isnot [psobject]) { $result = [pscustomobject]@{} }

    if ($code -eq 200) {
        $state = if ($null -ne $result.status) { "$($result.status)" } elseif ($result.valid -eq $true) { "active" } else { "invalid" }
        $reason = "status $state"
    } elseif ($code -eq 401) {
        $reason = if ($null -ne $result.error) { "$($result.error)" } else { "unauthorized" }
        $state = if ($reason -in @(":expired", "expired")) { "expired" } elseif ($reason -in @(":suspended", "suspended")) { "suspended" } else { "invalid" }
    } else {
        $ra = $null
        try { if ($resp.Headers.RetryAfter -and $resp.Headers.RetryAfter.Delta) { $ra = [int]$resp.Headers.RetryAfter.Delta.TotalSeconds } } catch {}
        if (Write-HttpErrorDetail -StatusCode $code -Body $text -RetryAfter $ra) { exit 4 }
        $msg = if ($null -ne $result.error) { " $($result.error)" } elseif ($null -ne $result.message) { " $($result.message)" } else { "" }
        [Console]::Error.WriteLine("Error: HTTP $code$msg")
        exit 4
    }

    switch ($state) {
        "active" { }
        "expired" {
            Write-Host "`e[31mExpired`e[0m"
            Write-Host "Public Key: $publicKey"
            Write-Host "`e[33mTo buy credit: Visit $PORTAL_BASE/buy-credit?key=$publicKey`e[0m"
            exit 3
        }
        "suspended" {
            Write-Host "`e[31mSuspended`e[0m"
            Write-Host "Public Key: $publicKey"
            exit 3
        }
        default {
            Write-Host "`e[31mInvalid`e[0m"
            Write-Host "Public Key: $publicKey"
            Write-Host "Reason: $reason"
            exit 3
        }
    }

    $expires = "N/A"
    $remaining = "N/A"
    if ($null -ne $result.valid_through) {
        $secs = [long][math]::Floor([double]$result.valid_through / 1000)
        $expires = [DateTimeOffset]::FromUnixTimeSeconds($secs).UtcDateTime.ToString("yyyy-MM-dd'T'HH:mm:ss'Z'", [System.Globalization.CultureInfo]::InvariantCulture)
        $left = $secs - [DateTimeOffset]::UtcNow.ToUnixTimeSeconds()
        if ($left -le 0) {
            $remaining = "expired"
        } else {
            $remaining = "{0}d {1}h {2}m" -f [math]::Floor($left / 86400), [math]::Floor(($left % 86400) / 3600), [math]::Floor(($left % 3600) / 60)
        }
    }
    Write-Host "`e[32mValid`e[0m"
    Write-Host "Public Key: $publicKey"
    # Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
    # (-1 free, 0 demo, other credit). Tier itself is never printed.
    $billing = "N/A"
    if ($result.billing -is [string] -and $result.billing -ne "") {
        $billing = $result.billing
    } elseif ($null -ne $result.tier) {
        $t = [long]$result.tier
        $billing = if ($t -eq -1) { "free" } elseif ($t -eq 0) { "demo" } else { "credit" }
    }
    Write-Host "Billing: $billing"
    Write-Host "Concurrency: $(if ($null -ne $result.concurrency) { $result.concurrency } else { 'N/A' })"
    if ($billing -eq "credit" -and $null -ne $result.credit_balance_usd) {
        Write-Host ('Credit: $' + $result.credit_balance_usd)
    }
    Write-Host "Status: $(if ($null -ne $result.status) { $result.status } else { 'N/A' })"
    Write-Host "Expires: $expires"
    Write-Host "Time Remaining: $remaining"
}

# Parse a comma-separated port list ("80,443") into an int array. Every
# token must be all digits within 1..65535; anything else fails cleanly.
function ConvertTo-PortList {
    param([string]$Ports)
    $list = @()
    foreach ($tok in ($Ports -split ",")) {
        $t = $tok.Trim()
        if ($t -notmatch '^[0-9]{1,5}\z' -or [int]$t -lt 1 -or [int]$t -gt 65535) {
            Write-Host "`e[31mError: invalid port (must be 1-65535): $t`e[0m"
            exit 1
        }
        $list += [int]$t
    }
    return ,$list
}

# Reject resource IDs that could change our URL path or query:
# empty, over 256 chars, containing "..", or any char outside [A-Za-z0-9._-].
function Assert-PathId {
    param([string]$Id)
    if ([string]::IsNullOrEmpty($Id) -or $Id.Length -gt 256 -or $Id.Contains("..") -or $Id -cnotmatch '^[A-Za-z0-9._-]+\z') {
        Write-Host "`e[31mError: invalid resource ID: $Id`e[0m"
        exit 1
    }
    return $Id
}

function Get-RequiredArg {
    param($Arr, [int]$Idx, [string]$Flag)
    if ($null -eq $Arr -or $Idx -ge $Arr.Count) {
        [Console]::Error.WriteLine("Error: $Flag requires a value")
        exit 1
    }
    return $Arr[$Idx]
}

function Invoke-Image {
    param($CmdArgs)

    # Parse arguments
    $listMode = $CmdArgs -contains "--list" -or $CmdArgs -contains "-l"
    $infoId = $null
    $deleteId = $null
    $lockId = $null
    $unlockId = $null
    $publishId = $null
    $sourceType = $null
    $visibilityId = $null
    $visibilityMode = $null
    $spawnId = $null
    $cloneId = $null
    $name = $null
    $ports = $null
    $description = $null
    $listFilter = $null
    $grantId = $null
    $grantKey = $null
    $revokeId = $null
    $revokeKey = $null
    $trustedId = $null
    $transferId = $null
    $transferKey = $null

    for ($i = 0; $i -lt $CmdArgs.Count; $i++) {
        $flag = $CmdArgs[$i]
        switch ($flag) {
            "--owned" { $listFilter = "owned" }
            "--shared" { $listFilter = "shared" }
            "--public" { $listFilter = "public" }
            "--grant" {
                $grantId = Get-RequiredArg $CmdArgs ($i + 1) $flag
                $grantKey = Get-RequiredArg $CmdArgs ($i + 2) $flag
                $i += 2
            }
            "--revoke" {
                $revokeId = Get-RequiredArg $CmdArgs ($i + 1) $flag
                $revokeKey = Get-RequiredArg $CmdArgs ($i + 2) $flag
                $i += 2
            }
            "--trusted" { $trustedId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--transfer" {
                $transferId = Get-RequiredArg $CmdArgs ($i + 1) $flag
                $transferKey = Get-RequiredArg $CmdArgs ($i + 2) $flag
                $i += 2
            }
            "--description" { $description = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--info" { $infoId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--delete" { $deleteId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--lock" { $lockId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--unlock" { $unlockId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--publish" { $publishId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--source-type" { $sourceType = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--visibility" {
                $visibilityId = Get-RequiredArg $CmdArgs ($i + 1) $flag
                $visibilityMode = Get-RequiredArg $CmdArgs ($i + 2) $flag
                $i += 2
            }
            "--spawn" { $spawnId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--clone" { $cloneId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--name" { $name = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--ports" { $ports = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
        }
    }

    foreach ($imgId in @($infoId, $deleteId, $lockId, $unlockId, $publishId, $visibilityId, $spawnId, $cloneId, $grantId, $revokeId, $trustedId, $transferId)) {
        if ($null -ne $imgId) { [void](Assert-PathId $imgId) }
    }

    if ($grantId -or $revokeId) {
        # POST /images/:id/grant|revoke with {"api_key": KEY}
        $isGrant = [bool]$grantId
        $imgId = if ($isGrant) { $grantId } else { $revokeId }
        $key = if ($isGrant) { $grantKey } else { $revokeKey }
        if (-not $key) {
            Write-Host "`e[31mError: --grant/--revoke require ID KEY`e[0m"
            exit 1
        }
        $action = if ($isGrant) { "grant" } else { "revoke" }
        $body = @{ api_key = $key } | ConvertTo-Json
        Invoke-Api -Endpoint "/images/$(Assert-PathId $imgId)/$action" -Method "POST" -Body $body | Out-Null
        if ($isGrant) {
            Write-Host "`e[32mAccess granted to $key for image $imgId`e[0m"
        } else {
            Write-Host "`e[32mAccess revoked from $key for image $imgId`e[0m"
        }
        return
    }

    if ($trustedId) {
        $result = Invoke-Api -Endpoint "/images/$(Assert-PathId $trustedId)/trusted"
        # Prefer trusted_keys, fall back to trusted.
        $keys = $result.trusted_keys
        if ($null -eq $keys) { $keys = $result.trusted }
        $keys = @($keys | Where-Object { $null -ne $_ })
        if ($keys.Count -eq 0) {
            Write-Host "No trusted keys for image $trustedId"
        } else {
            Write-Host "Trusted keys for image ${trustedId}:"
            foreach ($k in $keys) {
                if ($k -is [string]) { Write-Host "  $k" } elseif ($k.api_key) { Write-Host "  $($k.api_key)" }
            }
        }
        return
    }

    if ($transferId) {
        if (-not $transferKey) {
            Write-Host "`e[31mError: --transfer requires ID KEY`e[0m"
            exit 1
        }
        # POST /images/:id/transfer with {"to_api_key": KEY}
        $body = @{ to_api_key = $transferKey } | ConvertTo-Json
        Invoke-ApiWithSudo -Endpoint "/images/$(Assert-PathId $transferId)/transfer" -Method "POST" -Body $body | Out-Null
        Write-Host "`e[32mImage $transferId transferred to $transferKey`e[0m"
        return
    }

    if ($listFilter) {
        $result = Invoke-Api -Endpoint "/images/$listFilter"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($listMode) {
        $result = Invoke-Api -Endpoint "/images"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($infoId) {
        $result = Invoke-Api -Endpoint "/images/$(Assert-PathId $infoId)"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($deleteId) {
        Invoke-ApiWithSudo -Endpoint "/images/$(Assert-PathId $deleteId)" -Method "DELETE"
        Write-Host "`e[32mImage deleted: $deleteId`e[0m"
        return
    }

    if ($lockId) {
        Invoke-Api -Endpoint "/images/$(Assert-PathId $lockId)/lock" -Method "POST" -Body "{}"
        Write-Host "`e[32mImage locked: $lockId`e[0m"
        return
    }

    if ($unlockId) {
        Invoke-ApiWithSudo -Endpoint "/images/$(Assert-PathId $unlockId)/unlock" -Method "POST" -Body "{}"
        Write-Host "`e[32mImage unlocked: $unlockId`e[0m"
        return
    }

    if ($publishId) {
        if (-not $sourceType) {
            Write-Error "Error: --publish requires --source-type (service or snapshot)"
            exit 1
        }
        $payload = @{
            source_type = $sourceType
            source_id = $publishId
        }
        if ($name) { $payload["name"] = $name }
        if ($description) { $payload["description"] = $description }
        $body = $payload | ConvertTo-Json
        $result = Invoke-Api -Endpoint "/images" -Method "POST" -Body $body
        Write-Host "`e[32mImage published`e[0m"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($visibilityId -and $visibilityMode) {
        $payload = @{ visibility = $visibilityMode } | ConvertTo-Json
        Invoke-Api -Endpoint "/images/$(Assert-PathId $visibilityId)/visibility" -Method "POST" -Body $payload
        Write-Host "`e[32mImage visibility set to $visibilityMode`: $visibilityId`e[0m"
        return
    }

    if ($spawnId) {
        $payload = @{}
        if ($name) { $payload["name"] = $name }
        if ($ports) {
            # @(...) so a single port still serializes as a JSON array ([8080])
            $portList = ConvertTo-PortList $ports
            $payload["ports"] = @($portList)
        }
        $body = $payload | ConvertTo-Json
        $result = Invoke-Api -Endpoint "/images/$(Assert-PathId $spawnId)/spawn" -Method "POST" -Body $body
        Write-Host "`e[32mService spawned from image`e[0m"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($cloneId) {
        $payload = @{}
        if ($name) { $payload["name"] = $name }
        $body = $payload | ConvertTo-Json
        $result = Invoke-Api -Endpoint "/images/$(Assert-PathId $cloneId)/clone" -Method "POST" -Body $body
        Write-Host "`e[32mImage cloned`e[0m"
        $result | ConvertTo-Json -Depth 5
        return
    }

    Write-Error "Error: Use --list, --owned, --shared, --public, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --grant, --revoke, --trusted, or --transfer"
    exit 1
}

function Invoke-Snapshot {
    param($CmdArgs)

    # Parse arguments
    $listMode = $CmdArgs -contains "--list" -or $CmdArgs -contains "-l"
    $infoId = $null
    $deleteId = $null
    $lockId = $null
    $unlockId = $null
    $restoreId = $null
    $cloneId = $null
    $cloneType = $null
    $name = $null
    $shell = $null
    $ports = $null

    for ($i = 0; $i -lt $CmdArgs.Count; $i++) {
        $flag = $CmdArgs[$i]
        switch ($flag) {
            "--info" { $infoId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--delete" { $deleteId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--lock" { $lockId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--unlock" { $unlockId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--restore" { $restoreId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--clone" { $cloneId = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--type" { $cloneType = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--name" { $name = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--shell" { $shell = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "-s" { $shell = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
            "--ports" { $ports = Get-RequiredArg $CmdArgs ($i + 1) $flag; $i++ }
        }
    }

    if ($listMode) {
        $result = Invoke-Api -Endpoint "/snapshots"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($infoId) {
        $result = Invoke-Api -Endpoint "/snapshots/$(Assert-PathId $infoId)"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($deleteId) {
        Invoke-ApiWithSudo -Endpoint "/snapshots/$(Assert-PathId $deleteId)" -Method "DELETE"
        Write-Host "`e[32mSnapshot deleted: $deleteId`e[0m"
        return
    }

    if ($lockId) {
        Invoke-Api -Endpoint "/snapshots/$(Assert-PathId $lockId)/lock" -Method "POST" -Body "{}"
        Write-Host "`e[32mSnapshot locked: $lockId`e[0m"
        return
    }

    if ($unlockId) {
        Invoke-ApiWithSudo -Endpoint "/snapshots/$(Assert-PathId $unlockId)/unlock" -Method "POST" -Body "{}"
        Write-Host "`e[32mSnapshot unlocked: $unlockId`e[0m"
        return
    }

    if ($restoreId) {
        $result = Invoke-Api -Endpoint "/snapshots/$(Assert-PathId $restoreId)/restore" -Method "POST" -Body "{}"
        Write-Host "`e[32mRestored from snapshot`e[0m"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($cloneId) {
        if (-not $cloneType) {
            $cloneType = "session"
        }
        $payload = @{ type = $cloneType }
        if ($name) { $payload["name"] = $name }
        if ($shell) { $payload["shell"] = $shell }
        if ($ports) {
            # @(...) so a single port still serializes as a JSON array ([8080])
            $portList = ConvertTo-PortList $ports
            $payload["ports"] = @($portList)
        }
        $body = $payload | ConvertTo-Json
        $result = Invoke-Api -Endpoint "/snapshots/$(Assert-PathId $cloneId)/clone" -Method "POST" -Body $body
        Write-Host "`e[32mCloned to $cloneType`e[0m"
        $result | ConvertTo-Json -Depth 5
        return
    }

    Write-Error "Error: Use --list, --info, --delete, --lock, --unlock, --restore, or --clone"
    exit 1
}

$JOB_TERMINAL_STATUSES = @("completed", "failed", "timeout", "cancelled")
$JOB_POLL_MAX_SECONDS = 900

# Some job responses nest stdout / stderr / exit_code / artifacts under a
# "result" object: when top-level stdout is absent, lift them to our top level.
function Expand-NestedJobResult {
    param($Job)
    if ($null -eq $Job) { return $Job }
    $names = @($Job.PSObject.Properties.Name)
    if ($names -contains "stdout" -or -not ($names -contains "result")) { return $Job }
    $nested = $Job.result
    if ($nested -isnot [System.Management.Automation.PSCustomObject]) { return $Job }
    foreach ($p in $nested.PSObject.Properties) {
        $Job | Add-Member -NotePropertyName $p.Name -NotePropertyValue $p.Value -Force
    }
    return $Job
}

# POST /services/:id/execute answers a synchronous run with stdout, but an
# async run (HTTP 202) with only {job_id}. Then we poll GET /jobs/:job_id
# until a terminal status and return our job result. Exits non-zero on an
# unsafe job id, a non-retryable HTTP error, or when polling gives up.
function Resolve-ServiceExecResult {
    param($Result)
    if ($null -eq $Result) {
        [Console]::Error.WriteLine("Error: empty service execute response")
        exit 1
    }
    $names = @($Result.PSObject.Properties.Name)
    if ($names -contains "stdout" -or -not ($names -contains "job_id")) {
        return (Expand-NestedJobResult $Result)
    }
    $jobId = "$($Result.job_id)"
    if ($jobId.Length -eq 0 -or $jobId.Length -gt 128 -or $jobId -cnotmatch '^[A-Za-z0-9_-]+\z') {
        [Console]::Error.WriteLine("Error: invalid job_id in service execute response (expected 1-128 chars of A-Z a-z 0-9 _ -)")
        exit 1
    }
    $deadline = (Get-Date).AddSeconds($JOB_POLL_MAX_SECONDS)
    $delayMs = 500
    while ($true) {
        $r = Invoke-ApiInternal -Endpoint "/jobs/$jobId" -Method "GET"
        if ($r.Success) {
            $job = $r.Response
            if ($job -and $JOB_TERMINAL_STATUSES -contains "$($job.status)") {
                return (Expand-NestedJobResult $job)
            }
        } else {
            $code = [int]$r.StatusCode
            if (Test-PaymentRateResponse -StatusCode $code -Body $r.ResponseBody) {
                [void](Write-HttpErrorDetail -StatusCode $code -Body $r.ResponseBody -RetryAfter $r.RetryAfter)
                exit 1
            }
            if ($code -ge 400 -and $code -lt 500) {
                [Console]::Error.WriteLine("Error: polling job $jobId failed: HTTP $code")
                if ($r.ResponseBody) { [Console]::Error.WriteLine("$($r.ResponseBody)") }
                exit 1
            }
        }
        if ((Get-Date) -ge $deadline) {
            [Console]::Error.WriteLine("Error: job $jobId did not finish within ${JOB_POLL_MAX_SECONDS}s; giving up")
            exit 1
        }
        Start-Sleep -Milliseconds $delayMs
        $delayMs = [Math]::Min($delayMs * 2, 5000)
    }
}

function Invoke-Service {
    param($CmdArgs)

    $CmdArgs = @($CmdArgs)

    # Parse env subcommand and -e/--env-file
    $envAction = $null
    $envTarget = $null
    $envs = @()
    $envFile = $null

    for ($i = 0; $i -lt $CmdArgs.Count; $i++) {
        if ($CmdArgs[$i] -eq "env" -and ($i + 1) -lt $CmdArgs.Count) {
            $next = $CmdArgs[$i + 1]
            if (-not $next.StartsWith("-")) {
                $envAction = $next
                $i++
                if (($i + 1) -lt $CmdArgs.Count) {
                    $next2 = $CmdArgs[$i + 1]
                    if (-not $next2.StartsWith("-")) {
                        $envTarget = $next2
                        $i++
                    }
                }
            }
        } elseif (($CmdArgs[$i] -eq "-e" -or $CmdArgs[$i] -eq "--env") -and ($i + 1) -lt $CmdArgs.Count) {
            $envs += $CmdArgs[$i + 1]
            $i++
        } elseif ($CmdArgs[$i] -eq "--env-file" -and ($i + 1) -lt $CmdArgs.Count) {
            $envFile = $CmdArgs[$i + 1]
            $i++
        }
    }

    # Handle env subcommand
    if ($envAction) {
        Invoke-ServiceEnv -Action $envAction -Target $envTarget -Envs $envs -EnvFile $envFile
        return
    }

    # Check --fork / --no-start / --cron* / --max-unattended before any network/auth or --name service creation
    $forkCount = 0
    $cronCount = 0
    $cronSetCount = 0
    $cronSyncCount = 0
    $cronClearCount = 0
    $hasNoStartFlag = $false
    $hasMaxUnattendedFlag = $false
    for ($fi = 0; $fi -lt $CmdArgs.Count; $fi++) {
        $fa = "$($CmdArgs[$fi])"
        if ($fa -ceq "--") {
            break
        } elseif ($fa -ceq "--fork") {
            $forkCount++
            if (($fi + 1) -lt $CmdArgs.Count) { $fi++ }
        } elseif ($fa.StartsWith("--fork=")) {
            $forkCount++
        } elseif ($fa -ceq "--no-start") {
            $hasNoStartFlag = $true
        } elseif ($fa -ceq "--cron") {
            $cronCount++
            if (($fi + 1) -lt $CmdArgs.Count) { $fi++ }
        } elseif ($fa.StartsWith("--cron=")) {
            $cronCount++
        } elseif ($fa -ceq "--cron-set") {
            $cronSetCount++
            if (($fi + 3) -lt $CmdArgs.Count) { $fi += 3 } else { break }
        } elseif ($fa.StartsWith("--cron-set=")) {
            $cronSetCount++
            if (($fi + 2) -lt $CmdArgs.Count) { $fi += 2 } else { break }
        } elseif ($fa -ceq "--cron-sync") {
            $cronSyncCount++
            if (($fi + 1) -lt $CmdArgs.Count) { $fi++ }
        } elseif ($fa.StartsWith("--cron-sync=")) {
            $cronSyncCount++
        } elseif ($fa -ceq "--cron-clear") {
            $cronClearCount++
            if (($fi + 1) -lt $CmdArgs.Count) { $fi++ }
        } elseif ($fa.StartsWith("--cron-clear=")) {
            $cronClearCount++
        } elseif ($fa -ceq "--max-unattended") {
            $hasMaxUnattendedFlag = $true
            if (($fi + 1) -lt $CmdArgs.Count) { $fi++ }
        } elseif ($fa.StartsWith("--max-unattended=")) {
            $hasMaxUnattendedFlag = $true
        }
    }

    $forkCronTotal = $forkCount + $cronCount + $cronSetCount + $cronSyncCount + $cronClearCount
    if ($forkCronTotal -gt 1) {
        [Console]::Error.WriteLine("Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear")
        exit 1
    }

    if ($hasMaxUnattendedFlag -and $cronSetCount -eq 0 -and $cronSyncCount -eq 0) {
        [Console]::Error.WriteLine("Error: --max-unattended applies to --cron-set or --cron-sync")
        exit 1
    }

    if ($hasNoStartFlag -and $forkCount -eq 0) {
        [Console]::Error.WriteLine("Error: --no-start applies to --fork")
        exit 1
    }

    if ($forkCount -gt 0) {
        $forkId = $null
        $forkName = $null
        $forkPorts = $null
        $hasForkPorts = $false
        $forkVcpu = $null
        $forkNetwork = $null
        $hasForkNetwork = $false
        $forkNoStart = $false
        $forkJson = $false

        for ($idx = 0; $idx -lt $CmdArgs.Count; $idx++) {
            $tok = "$($CmdArgs[$idx])"
            if ($tok -ceq "--fork") {
                if (($idx + 1) -ge $CmdArgs.Count -or [string]::IsNullOrEmpty("$($CmdArgs[$idx + 1])") -or "$($CmdArgs[$idx + 1])".StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --fork requires a service ID")
                    exit 1
                }
                $idx++
                $forkId = "$($CmdArgs[$idx])"
            } elseif ($tok.StartsWith("--fork=")) {
                $forkId = $tok.Substring(7)
                if ([string]::IsNullOrEmpty($forkId)) {
                    [Console]::Error.WriteLine("Error: --fork requires a service ID")
                    exit 1
                }
            } elseif ($tok -ceq "--name") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --name requires a value")
                    exit 1
                }
                $idx++
                $forkName = "$($CmdArgs[$idx])"
            } elseif ($tok.StartsWith("--name=")) {
                $forkName = $tok.Substring(7)
            } elseif ($tok -ceq "--ports") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --ports requires a value")
                    exit 1
                }
                $idx++
                $forkPorts = "$($CmdArgs[$idx])"
                $hasForkPorts = $true
            } elseif ($tok.StartsWith("--ports=")) {
                $forkPorts = $tok.Substring(8)
                $hasForkPorts = $true
            } elseif ($tok -ceq "-v" -or $tok -ceq "--vcpu") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: $tok requires an integer between 1 and 8")
                    exit 1
                }
                $idx++
                $vRaw = "$($CmdArgs[$idx])"
                if ($vRaw -notmatch '^[0-9]+\z' -or [int]$vRaw -lt 1 -or [int]$vRaw -gt 8) {
                    [Console]::Error.WriteLine("Error: --vcpu must be an integer between 1 and 8")
                    exit 1
                }
                $forkVcpu = [int]$vRaw
            } elseif ($tok.StartsWith("--vcpu=")) {
                $vRaw = $tok.Substring(7)
                if ($vRaw -notmatch '^[0-9]+\z' -or [int]$vRaw -lt 1 -or [int]$vRaw -gt 8) {
                    [Console]::Error.WriteLine("Error: --vcpu must be an integer between 1 and 8")
                    exit 1
                }
                $forkVcpu = [int]$vRaw
            } elseif ($tok -ceq "-n" -or $tok -ceq "--network") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: $tok requires an argument")
                    exit 1
                }
                $idx++
                $forkNetwork = "$($CmdArgs[$idx])"
                $hasForkNetwork = $true
            } elseif ($tok.StartsWith("--network=")) {
                $forkNetwork = $tok.Substring(10)
                $hasForkNetwork = $true
            } elseif ($tok -ceq "--no-start") {
                $forkNoStart = $true
            } elseif ($tok -ceq "--json") {
                $forkJson = $true
            }
        }

        if ([string]::IsNullOrEmpty($forkId)) {
            [Console]::Error.WriteLine("Error: --fork requires a service ID")
            exit 1
        }
        if ($hasForkPorts -and [string]::IsNullOrEmpty($forkPorts)) {
            [Console]::Error.WriteLine("Error: --ports must be comma-separated port numbers 1-65535")
            exit 1
        }
        if ($hasForkNetwork -and ($forkNetwork -cne "zerotrust" -and $forkNetwork -cne "semitrusted")) {
            [Console]::Error.WriteLine("Error: --network must be zerotrust or semitrusted")
            exit 1
        }

        $forkParams = @{ ServiceId = $forkId }
        if (-not [string]::IsNullOrEmpty($forkName)) { $forkParams["Name"] = $forkName }
        if ($hasForkPorts) { $forkParams["Ports"] = $forkPorts }
        if ($null -ne $forkVcpu) { $forkParams["Vcpu"] = $forkVcpu }
        if ($hasForkNetwork) { $forkParams["NetworkMode"] = $forkNetwork }
        if ($forkNoStart) { $forkParams["Start"] = $false }

        try {
            $result = Invoke-ServiceFork @forkParams
        } catch {
            [Console]::Error.WriteLine("Error: $_")
            exit 1
        }

        if ($forkJson) {
            $result | ConvertTo-Json -Depth 10 -Compress
        } else {
            $newId = if ($result.service_id) { $result.service_id } elseif ($result.id) { $result.id } else { "N/A" }
            Write-Host "`e[32mService forked: $newId`e[0m"
            if ($result.name) { Write-Host "Name: $($result.name)" }
            if ($result.forked_from) { Write-Host "Forked from: $($result.forked_from)" }
            if ($result.status) { Write-Host "Status: $($result.status)" }
            if ($result.url) { Write-Host "URL: $($result.url)" }
        }
        return
    }

    if (($cronCount + $cronSetCount + $cronSyncCount + $cronClearCount) -gt 0) {
        $cronAction = $null
        $cronServiceId = $null
        $cronSchedule = $null
        $cronCommand = $null
        $cronMaxUnattended = $null
        $cronJson = $false

        for ($idx = 0; $idx -lt $CmdArgs.Count; $idx++) {
            $tok = "$($CmdArgs[$idx])"
            if ($tok -ceq "--cron") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --cron requires a service ID")
                    exit 1
                }
                $nextId = "$($CmdArgs[$idx + 1])"
                if ([string]::IsNullOrEmpty($nextId) -or $nextId.StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --cron requires a service ID")
                    exit 1
                }
                $cronAction = "cron"
                $cronServiceId = $nextId
                $idx += 1
            } elseif ($tok.StartsWith("--cron=")) {
                $val = $tok.Substring(7)
                if ([string]::IsNullOrEmpty($val) -or $val.StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --cron requires a service ID")
                    exit 1
                }
                $cronAction = "cron"
                $cronServiceId = $val
            } elseif ($tok -ceq "--cron-set") {
                if (($idx + 3) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --cron-set requires ID, SCHEDULE, and COMMAND")
                    exit 1
                }
                $nextId = "$($CmdArgs[$idx + 1])"
                if ([string]::IsNullOrEmpty($nextId) -or $nextId.StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --cron-set requires ID, SCHEDULE, and COMMAND")
                    exit 1
                }
                $cronAction = "cron_set"
                $cronServiceId = $nextId
                $cronSchedule = "$($CmdArgs[$idx + 2])"
                $cronCommand = "$($CmdArgs[$idx + 3])"
                $idx += 3
            } elseif ($tok.StartsWith("--cron-set=")) {
                $val = $tok.Substring(11)
                if ([string]::IsNullOrEmpty($val) -or $val.StartsWith("-") -or ($idx + 2) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --cron-set requires ID, SCHEDULE, and COMMAND")
                    exit 1
                }
                $cronAction = "cron_set"
                $cronServiceId = $val
                $cronSchedule = "$($CmdArgs[$idx + 1])"
                $cronCommand = "$($CmdArgs[$idx + 2])"
                $idx += 2
            } elseif ($tok -ceq "--cron-sync") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --cron-sync requires a service ID")
                    exit 1
                }
                $nextId = "$($CmdArgs[$idx + 1])"
                if ([string]::IsNullOrEmpty($nextId) -or $nextId.StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --cron-sync requires a service ID")
                    exit 1
                }
                $cronAction = "cron_sync"
                $cronServiceId = $nextId
                $idx += 1
            } elseif ($tok.StartsWith("--cron-sync=")) {
                $val = $tok.Substring(12)
                if ([string]::IsNullOrEmpty($val) -or $val.StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --cron-sync requires a service ID")
                    exit 1
                }
                $cronAction = "cron_sync"
                $cronServiceId = $val
            } elseif ($tok -ceq "--cron-clear") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --cron-clear requires a service ID")
                    exit 1
                }
                $nextId = "$($CmdArgs[$idx + 1])"
                if ([string]::IsNullOrEmpty($nextId) -or $nextId.StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --cron-clear requires a service ID")
                    exit 1
                }
                $cronAction = "cron_clear"
                $cronServiceId = $nextId
                $idx += 1
            } elseif ($tok.StartsWith("--cron-clear=")) {
                $val = $tok.Substring(13)
                if ([string]::IsNullOrEmpty($val) -or $val.StartsWith("-")) {
                    [Console]::Error.WriteLine("Error: --cron-clear requires a service ID")
                    exit 1
                }
                $cronAction = "cron_clear"
                $cronServiceId = $val
            } elseif ($tok -ceq "--max-unattended") {
                if (($idx + 1) -ge $CmdArgs.Count) {
                    [Console]::Error.WriteLine("Error: --max-unattended requires an integer between 1 and 100")
                    exit 1
                }
                $idx += 1
                $muRaw = "$($CmdArgs[$idx])"
                if ($muRaw -notmatch '^[0-9]+\z' -or [int]$muRaw -lt 1 -or [int]$muRaw -gt 100) {
                    [Console]::Error.WriteLine("Error: --max-unattended must be an integer between 1 and 100 (got '$muRaw')")
                    exit 1
                }
                $cronMaxUnattended = [int]$muRaw
            } elseif ($tok.StartsWith("--max-unattended=")) {
                $muRaw = $tok.Substring(17)
                if ($muRaw -notmatch '^[0-9]+\z' -or [int]$muRaw -lt 1 -or [int]$muRaw -gt 100) {
                    [Console]::Error.WriteLine("Error: --max-unattended must be an integer between 1 and 100 (got '$muRaw')")
                    exit 1
                }
                $cronMaxUnattended = [int]$muRaw
            } elseif ($tok -ceq "--json") {
                $cronJson = $true
            }
        }

        try {
            $null = Assert-PathId $cronServiceId
        } catch {
            [Console]::Error.WriteLine("Error: $_")
            exit 1
        }

        if ($cronAction -ceq "cron_set") {
            if ([string]::IsNullOrEmpty($cronSchedule) -or [string]::IsNullOrEmpty($cronCommand)) {
                [Console]::Error.WriteLine("Error: --cron-set needs a non-empty schedule and command")
                exit 1
            }
        }

        try {
            if ($cronAction -ceq "cron") {
                $result = Invoke-ServiceCronGet -ServiceId $cronServiceId
            } elseif ($cronAction -ceq "cron_set") {
                $result = Invoke-ServiceCronSet -ServiceId $cronServiceId -Schedule $cronSchedule -Command $cronCommand -MaxUnattended $cronMaxUnattended
            } elseif ($cronAction -ceq "cron_sync") {
                $result = Invoke-ServiceCronSync -ServiceId $cronServiceId -MaxUnattended $cronMaxUnattended
            } else {
                $result = Invoke-ServiceCronClear -ServiceId $cronServiceId
            }
        } catch {
            [Console]::Error.WriteLine("Error: $_")
            exit 1
        }

        if ($cronJson) {
            $result | ConvertTo-Json -Depth 10 -Compress
        } elseif ($cronAction -ceq "cron") {
            Write-CronState -Result $result -ServiceId $cronServiceId
        } elseif ($cronAction -ceq "cron_clear") {
            Write-Host "`e[32mCron cleared for $cronServiceId`e[0m"
        } else {
            Write-Host "`e[32mCron updated`e[0m"
            Write-CronState -Result $result -ServiceId $cronServiceId
        }
        return
    }

    if ($CmdArgs -contains "--list" -or $CmdArgs -contains "-l") {
        $result = Invoke-Api -Endpoint "/services"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($CmdArgs -contains "--info") {
        $idx = [array]::IndexOf($CmdArgs, "--info")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            [Console]::Error.WriteLine("Error: --info requires a service ID")
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        $result = Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)"
        $result | ConvertTo-Json -Depth 5
        return
    }

    if ($CmdArgs -contains "--logs") {
        $idx = [array]::IndexOf($CmdArgs, "--logs")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            [Console]::Error.WriteLine("Error: --logs requires a service ID")
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        $result = Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)/logs?all=true"
        Write-Host $(if ($null -ne $result.log) { $result.log } else { $result.logs })
        return
    }

    if ($CmdArgs -contains "--tail") {
        $idx = [array]::IndexOf($CmdArgs, "--tail")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            [Console]::Error.WriteLine("Error: --tail requires a service ID")
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        $result = Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)/logs"
        Write-Host $(if ($null -ne $result.log) { $result.log } else { $result.logs })
        return
    }

    if ($CmdArgs -contains "--snapshot") {
        Invoke-LiveSnapshot -CmdArgs $CmdArgs -Kind "services"
        return
    }

    if ($CmdArgs -contains "--freeze") {
        $idx = [array]::IndexOf($CmdArgs, "--freeze")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            [Console]::Error.WriteLine("Error: --freeze requires a service ID")
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)/freeze" -Method "POST" -Body "{}"
        Write-Host "`e[32mService frozen: $serviceId`e[0m"
        return
    }

    if ($CmdArgs -contains "--unfreeze") {
        $idx = [array]::IndexOf($CmdArgs, "--unfreeze")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            [Console]::Error.WriteLine("Error: --unfreeze requires a service ID")
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)/unfreeze" -Method "POST" -Body "{}"
        Write-Host "`e[32mService unfreezing: $serviceId`e[0m"
        return
    }

    if ($CmdArgs -contains "--destroy") {
        $idx = [array]::IndexOf($CmdArgs, "--destroy")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            [Console]::Error.WriteLine("Error: --destroy requires a service ID")
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        Invoke-ApiWithSudo -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "DELETE"
        Write-Host "`e[32mService destroyed: $serviceId`e[0m"
        return
    }

    if ($CmdArgs -contains "--lock") {
        $idx = [array]::IndexOf($CmdArgs, "--lock")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --lock requires a service ID"
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        Invoke-ServiceLock -ServiceId $serviceId | Out-Null
        Write-Host "`e[32mService locked: $serviceId`e[0m"
        return
    }

    if ($CmdArgs -contains "--unlock") {
        $idx = [array]::IndexOf($CmdArgs, "--unlock")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --unlock requires a service ID"
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        Invoke-ServiceUnlock -ServiceId $serviceId | Out-Null
        Write-Host "`e[32mService unlocked: $serviceId`e[0m"
        return
    }

    foreach ($domainFlag in @("--add-domain", "--remove-domain", "--set-domains")) {
        if ($CmdArgs -contains $domainFlag) {
            $idx = [array]::IndexOf($CmdArgs, $domainFlag)
            if (($idx + 1) -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or "$($CmdArgs[$idx + 1])".StartsWith("-")) {
                [Console]::Error.WriteLine("Error: $domainFlag requires a service ID")
                exit 1
            }
            $serviceId = "$($CmdArgs[$idx + 1])"
            if (-not ($CmdArgs -contains "--domains")) {
                [Console]::Error.WriteLine("Error: --domains required with $domainFlag")
                exit 1
            }
            $dIdx = [array]::IndexOf($CmdArgs, "--domains")
            if (($dIdx + 1) -ge $CmdArgs.Count -or $null -eq $CmdArgs[$dIdx + 1]) {
                [Console]::Error.WriteLine("Error: --domains requires a value")
                exit 1
            }
            $rawDomains = "$($CmdArgs[$dIdx + 1])"
            $domains = @($rawDomains -split "," | ForEach-Object { $_.Trim() } | Where-Object { $_ -ne "" })
            $action = switch ($domainFlag) {
                "--add-domain" { "add" }
                "--remove-domain" { "remove" }
                "--set-domains" { "custom_domains" }
            }
            if (($action -eq "add" -or $action -eq "remove") -and $domains.Count -eq 0) {
                [Console]::Error.WriteLine("Error: --domains must specify at least one domain with $domainFlag")
                exit 1
            }
            $result = Invoke-ServiceUpdateDomains -ServiceId $serviceId -Domains $domains -Action $action
            $verb = switch ($action) {
                "add" { "added to" }
                "remove" { "removed from" }
                "custom_domains" { "set for" }
            }
            Write-Host "`e[32mDomains $verb ${serviceId}`e[0m"
            $outDomains = if ($result -and $result.custom_domains) { ($result.custom_domains -join ", ") } else { "" }
            Write-Host "Domains: $outDomains"
            return
        }
    }

    if ($CmdArgs -contains "--redeploy") {
        $idx = [array]::IndexOf($CmdArgs, "--redeploy")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --redeploy requires a service ID"
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        $bootstrap = $null
        if ($CmdArgs -contains "--bootstrap") {
            $bIdx = [array]::IndexOf($CmdArgs, "--bootstrap")
            if ($bIdx + 1 -ge $CmdArgs.Count) {
                Write-Error "Error: --bootstrap requires a command"
                exit 1
            }
            $bootstrap = $CmdArgs[$bIdx + 1]
        }
        $bootstrapContent = $null
        if ($CmdArgs -contains "--bootstrap-file") {
            $bfIdx = [array]::IndexOf($CmdArgs, "--bootstrap-file")
            if ($bfIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$bfIdx + 1]) {
                Write-Error "Error: --bootstrap-file requires a path"
                exit 1
            }
            $bootstrapFile = $CmdArgs[$bfIdx + 1]
            if (Test-Path $bootstrapFile) {
                $bootstrapContent = Get-Content -Raw $bootstrapFile
            } else {
                Write-Error "Error: Bootstrap file not found: $bootstrapFile"
                exit 1
            }
        }
        $inputFiles = @()
        for ($i = 0; $i -lt $CmdArgs.Count; $i++) {
            if ($CmdArgs[$i] -ceq "-f" -or $CmdArgs[$i] -eq "--file") {
                if (($i + 1) -ge $CmdArgs.Count -or -not $CmdArgs[$i + 1]) {
                    Write-Error "Error: $($CmdArgs[$i]) requires a file"
                    exit 1
                }
                $filepath = $CmdArgs[$i + 1]
                if (-not (Test-Path $filepath)) {
                    Write-Error "Error: Input file not found: $filepath"
                    exit 1
                }
                $content = [System.IO.File]::ReadAllBytes((Resolve-Path -LiteralPath $filepath -ErrorAction Stop).ProviderPath)
                $b64Content = [Convert]::ToBase64String($content)
                $inputFiles += @{
                    filename = [System.IO.Path]::GetFileName($filepath)
                    content = $b64Content
                }
                $i++
            }
        }
        Invoke-ServiceRedeploy -ServiceId $serviceId -Bootstrap $bootstrap -BootstrapContent $bootstrapContent -InputFiles $inputFiles | Out-Null
        Write-Host "`e[32mService redeployed: $serviceId`e[0m"
        return
    }

    if ($CmdArgs -contains "--execute") {
        $idx = [array]::IndexOf($CmdArgs, "--execute")
        if ($idx + 2 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or -not $CmdArgs[$idx + 2]) {
            Write-Error "Error: --execute requires ID and CMD"
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        $execCmd = $CmdArgs[$idx + 2]
        $payload = @{ command = $execCmd } | ConvertTo-Json -Compress
        $result = Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)/execute" -Method "POST" -Body $payload
        $result = Resolve-ServiceExecResult $result

        if ($result.stdout) {
            [Console]::Out.Write("$($result.stdout)")
        }
        if ($result.stderr) {
            [Console]::Error.Write("$($result.stderr)")
        }

        $names = @($result.PSObject.Properties.Name)
        $rc = 0
        $hasExit = ($names -contains "exit_code" -and $null -ne $result.exit_code)
        if ($hasExit) {
            try { $rc = [long]$result.exit_code } catch { $rc = 1 }
            if ($rc -ne 0 -and ($rc -lt 1 -or $rc -gt 255)) { $rc = 1 }
            $rc = [int]$rc
        }
        if ($rc -eq 0 -and @("failed", "timeout", "cancelled") -contains "$($result.status)") {
            [Console]::Error.WriteLine("Error: job $($result.status)")
            $rc = 1
        }
        exit $rc
    }

    if ($CmdArgs -contains "--resize") {
        $idx = [array]::IndexOf($CmdArgs, "--resize")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --resize requires a service ID"
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]

        # Get vcpu value from --vcpu or -v
        $vcpuValue = 0
        if ($CmdArgs -contains "--vcpu" -or $CmdArgs -contains "-v") {
            $vIdx = if ($CmdArgs -contains "--vcpu") { [array]::IndexOf($CmdArgs, "--vcpu") } else { [array]::IndexOf($CmdArgs, "-v") }
            if ($vIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$vIdx + 1]) {
                Write-Error "Error: --vcpu requires a value"
                exit 1
            }
            $vStr = "$($CmdArgs[$vIdx + 1])"
            if ($vStr -match '^\d+$') {
                try { $vcpuValue = [int]$vStr } catch { $vcpuValue = 0 }
            }
            if ($vcpuValue -lt 1 -or $vcpuValue -gt 8) {
                Write-Error "Error: vCPU must be between 1 and 8"
                exit 1
            }
        } else {
            Write-Error "Error: --resize requires --vcpu or -v"
            exit 1
        }

        $payload = @{ vcpu = $vcpuValue } | ConvertTo-Json
        Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "PATCH" -Body $payload
        $ram = $vcpuValue * 2
        Write-Host "`e[32mService resized to $vcpuValue vCPU, $ram GB RAM`e[0m"
        return
    }

    if ($CmdArgs -contains "--set-unfreeze-on-demand") {
        $idx = [array]::IndexOf($CmdArgs, "--set-unfreeze-on-demand")
        if (($idx + 2) -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1] -or -not $CmdArgs[$idx + 2]) {
            Write-Error "Error: --set-unfreeze-on-demand requires ID and true/false"
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        $enabled = $CmdArgs[$idx + 2]

        if ($enabled -eq "true" -or $enabled -eq "1") {
            $payload = @{ unfreeze_on_demand = $true } | ConvertTo-Json
            Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "PATCH" -Body $payload
            Write-Host "`e[32mUnfreeze-on-demand enabled for service: $serviceId`e[0m"
        } elseif ($enabled -eq "false" -or $enabled -eq "0") {
            $payload = @{ unfreeze_on_demand = $false } | ConvertTo-Json
            Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "PATCH" -Body $payload
            Write-Host "`e[32mUnfreeze-on-demand disabled for service: $serviceId`e[0m"
        } else {
            Write-Error "Error: --set-unfreeze-on-demand requires true/false or 1/0"
            exit 1
        }
        return
    }

    foreach ($toggleFlag in @("--show-freeze-page", "--no-show-freeze-page", "--auto-unfreeze", "--no-auto-unfreeze")) {
        if ($CmdArgs -contains $toggleFlag) {
            $idx = [array]::IndexOf($CmdArgs, $toggleFlag)
            if ($idx -lt 0 -or ($idx + 1) -ge $CmdArgs.Count -or [string]::IsNullOrEmpty($CmdArgs[$idx + 1])) {
                Write-Error "Error: $toggleFlag requires a service ID"
                exit 1
            }
            $serviceId = $CmdArgs[$idx + 1]
            switch ($toggleFlag) {
                "--show-freeze-page" {
                    $payload = @{ show_freeze_page = $true } | ConvertTo-Json
                    Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "PATCH" -Body $payload
                    Write-Host "`e[32mShow-freeze-page enabled for service: $serviceId`e[0m"
                }
                "--no-show-freeze-page" {
                    $payload = @{ show_freeze_page = $false } | ConvertTo-Json
                    Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "PATCH" -Body $payload
                    Write-Host "`e[32mShow-freeze-page disabled for service: $serviceId`e[0m"
                }
                "--auto-unfreeze" {
                    $payload = @{ unfreeze_on_demand = $true } | ConvertTo-Json
                    Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "PATCH" -Body $payload
                    Write-Host "`e[32mUnfreeze-on-demand enabled for service: $serviceId`e[0m"
                }
                "--no-auto-unfreeze" {
                    $payload = @{ unfreeze_on_demand = $false } | ConvertTo-Json
                    Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)" -Method "PATCH" -Body $payload
                    Write-Host "`e[32mUnfreeze-on-demand disabled for service: $serviceId`e[0m"
                }
            }
            return
        }
    }

    if ($CmdArgs -contains "--dump-bootstrap") {
        $idx = [array]::IndexOf($CmdArgs, "--dump-bootstrap")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --dump-bootstrap requires a service ID"
            exit 1
        }
        $serviceId = $CmdArgs[$idx + 1]
        Write-Host "Fetching bootstrap script from $serviceId..." -ForegroundColor Yellow

        $payload = @{ command = "cat /tmp/bootstrap.sh" } | ConvertTo-Json
        $result = Invoke-Api -Endpoint "/services/$(Assert-PathId $serviceId)/execute" -Method "POST" -Body $payload
        $result = Resolve-ServiceExecResult $result

        if ($result.stdout -and $result.stdout.Length -gt 0) {
            $bootstrap = $result.stdout
            if ($CmdArgs -contains "--dump-file") {
                $dumpIdx = [array]::IndexOf($CmdArgs, "--dump-file")
                if ($dumpIdx + 1 -ge $CmdArgs.Length -or -not $CmdArgs[$dumpIdx + 1]) {
                    Write-Error "Error: --dump-file requires a path"
                    exit 1
                }
                $dumpFile = "$($CmdArgs[$dumpIdx + 1])"
                # Atomic owner-only write (symlink refused); bootstrap scripts are
                # meant to be run, so 0700 is set on our temp before our rename.
                try {
                    Write-PrivateFileAtomic -Path $dumpFile -Content "$bootstrap" -Mode "700"
                } catch {
                    Write-Error "Error: Could not write to ${dumpFile}: $_"
                    exit 1
                }
                Write-Host "Bootstrap saved to $dumpFile"
            } else {
                # Print to stdout
                Write-Host $bootstrap -NoNewline
            }
        } else {
            Write-Error "Error: Failed to fetch bootstrap (service not running or no bootstrap file)"
            exit 1
        }
        return
    }

    # Create service
    if ($CmdArgs -contains "--name") {
        $idx = [array]::IndexOf($CmdArgs, "--name")
        if ($idx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$idx + 1]) {
            Write-Error "Error: --name requires a service name"
            exit 1
        }
        $name = $CmdArgs[$idx + 1]

        $payload = Add-TargetOs -Payload @{ name = $name }

        if ($CmdArgs -contains "--ports") {
            $pIdx = [array]::IndexOf($CmdArgs, "--ports")
            if ($pIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$pIdx + 1]) {
                Write-Error "Error: --ports requires a port list"
                exit 1
            }
            # @(...) so a single port still serializes as a JSON array ([8080])
            $ports = ConvertTo-PortList $CmdArgs[$pIdx + 1]
            $payload["ports"] = @($ports)
        }

        if ($CmdArgs -contains "--bootstrap") {
            $bIdx = [array]::IndexOf($CmdArgs, "--bootstrap")
            if ($bIdx + 1 -ge $CmdArgs.Count) {
                Write-Error "Error: --bootstrap requires a command"
                exit 1
            }
            $payload["bootstrap"] = $CmdArgs[$bIdx + 1]
        }

        if ($CmdArgs -contains "--bootstrap-file") {
            $bfIdx = [array]::IndexOf($CmdArgs, "--bootstrap-file")
            if ($bfIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$bfIdx + 1]) {
                Write-Error "Error: --bootstrap-file requires a path"
                exit 1
            }
            $bootstrapFile = $CmdArgs[$bfIdx + 1]
            if (Test-Path $bootstrapFile) {
                $payload["bootstrap_content"] = Get-Content -Raw $bootstrapFile
            } else {
                Write-Error "Error: Bootstrap file not found: $bootstrapFile"
                exit 1
            }
        }

        if ($CmdArgs -contains "--type") {
            $tIdx = [array]::IndexOf($CmdArgs, "--type")
            if ($tIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$tIdx + 1]) {
                Write-Error "Error: --type requires a service type"
                exit 1
            }
            $payload["service_type"] = $CmdArgs[$tIdx + 1]
        }

        if ($CmdArgs -contains "--unfreeze-on-demand") {
            $payload["unfreeze_on_demand"] = $true
        }

        if ($CmdArgs -contains "--domains") {
            $dIdx = [array]::IndexOf($CmdArgs, "--domains")
            if ($dIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$dIdx + 1]) {
                Write-Error "Error: --domains requires a comma-separated list"
                exit 1
            }
            $domains = @("$($CmdArgs[$dIdx + 1])" -split "," | ForEach-Object { $_.Trim() } | Where-Object { $_ })
            if ($domains.Count -gt 0) {
                # @(...) so a single domain still serializes as a JSON array
                $payload["custom_domains"] = @($domains)
            }
        }

        if ($CmdArgs -contains "--network" -or $CmdArgs -contains "-n") {
            $nIdx = if ($CmdArgs -contains "--network") { [array]::IndexOf($CmdArgs, "--network") } else { [array]::IndexOf($CmdArgs, "-n") }
            if ($nIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$nIdx + 1]) {
                Write-Error "Error: --network requires a mode"
                exit 1
            }
            $payload["network_mode"] = $CmdArgs[$nIdx + 1]
        }

        if ($CmdArgs -contains "--vcpu" -or $CmdArgs -contains "-v") {
            $vIdx = if ($CmdArgs -contains "--vcpu") { [array]::IndexOf($CmdArgs, "--vcpu") } else { [array]::IndexOf($CmdArgs, "-v") }
            if ($vIdx + 1 -ge $CmdArgs.Count -or -not $CmdArgs[$vIdx + 1]) {
                Write-Error "Error: --vcpu requires a value"
                exit 1
            }
            $vStr = "$($CmdArgs[$vIdx + 1])"
            $vcpuValue = 0
            if ($vStr -match '^[0-9]+$') {
                try { $vcpuValue = [int]$vStr } catch { $vcpuValue = 0 }
            }
            if ($vcpuValue -lt 1 -or $vcpuValue -gt 8) {
                Write-Error "Error: vCPU must be between 1 and 8"
                exit 1
            }
            $payload["vcpu"] = $vcpuValue
        }

        # Parse input files
        $inputFiles = @()
        for ($i = 0; $i -lt $CmdArgs.Count; $i++) {
            if ($CmdArgs[$i] -eq "-f" -and ($i + 1) -lt $CmdArgs.Count) {
                $filepath = $CmdArgs[$i + 1]
                if (-not (Test-Path $filepath)) {
                    Write-Error "Error: Input file not found: $filepath"
                    exit 1
                }
                $content = [System.IO.File]::ReadAllBytes($filepath)
                $b64Content = [Convert]::ToBase64String($content)
                $inputFiles += @{
                    filename = [System.IO.Path]::GetFileName($filepath)
                    content = $b64Content
                }
                $i++
            }
        }
        if ($inputFiles.Count -gt 0) {
            $payload["input_files"] = $inputFiles
        }

        $body = $payload | ConvertTo-Json -Depth 10
        $result = Invoke-Api -Endpoint "/services" -Method "POST" -Body $body
        $serviceId = if ($result.service_id) { "$($result.service_id)" } else { "$($result.id)" }
        Write-Host "`e[32mService created: $serviceId`e[0m"
        $result | ConvertTo-Json -Depth 5

        # Auto-set vault if env vars were provided
        if ($envs.Count -gt 0 -or $envFile) {
            $envContent = Build-EnvContent -Envs $envs -EnvFile $envFile
            if ($envContent) {
                if (Invoke-ServiceEnvSet -ServiceId $serviceId -EnvContent $envContent) {
                    Write-Host "`e[32mVault configured with environment variables`e[0m"
                } else {
                    Write-Host "`e[33mWarning: Failed to set vault`e[0m"
                }
            }
        }
        return
    }

    Write-Error "Error: Specify --name to create or use --list, --info, etc."
    exit 1
}

# =============================================================================
# PaaS logs (portal, partner keys): GET {PORTAL_BASE}/logs/{source}[/stream]
# HMAC signs our path only ("ts:GET:path:"), never our query string.
# =============================================================================

$script:PaasLogsHelp = @'
Usage: pwsh un.ps1 paas logs [options]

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

Requires a partner API key with log access enabled.
'@

# Validate a log source and return our request path; throws on anything else.
function Get-UnLogsPath {
    param([string]$Source, [switch]$Stream)
    $raw = if ([string]::IsNullOrEmpty($Source)) { "all" } else { $Source }
    if ($raw -ceq "all" -or $raw -ceq "api" -or $raw -ceq "portal") {
        $normalized = $raw
    } elseif ($raw.StartsWith("pool/", [System.StringComparison]::Ordinal)) {
        $node = $raw.Substring(5)
        if ($node -cnotmatch '^[A-Za-z0-9._-]+$' -or $node -eq "." -or $node -eq "..") {
            throw "Invalid log source: $raw"
        }
        $normalized = "pool/$node"
    } else {
        throw "Invalid log source: $raw"
    }
    $p = "/logs/$normalized"
    if ($Stream) { $p += "/stream" }
    return $p
}

# "?k=v&..." with RFC 3986 percent-encoding; empty / $null values dropped.
# $Pairs is a flat array: key, value, key, value, ...
function Get-UnLogsQuery {
    param([object[]]$Pairs)
    $parts = New-Object System.Collections.Generic.List[string]
    for ($i = 0; $i + 1 -lt $Pairs.Count; $i += 2) {
        $v = $Pairs[$i + 1]
        if ($null -eq $v -or "$v" -eq "") { continue }
        $parts.Add("$($Pairs[$i])=$([Uri]::EscapeDataString("$v"))")
    }
    if ($parts.Count -eq 0) { return "" }
    return "?" + ($parts -join "&")
}

function Get-UnLogsLines {
    param($Value)
    $n = 0
    if (-not [int]::TryParse("$Value", [ref]$n)) { $n = 1 }
    return [Math]::Max(1, [Math]::Min(10000, $n))
}

# HttpClient for our portal logs: never follows redirects, 30s connect
# timeout; $TotalSeconds = 0 means no overall deadline (SSE).
function New-UnLogsHttpClient {
    param([int]$TotalSeconds)
    $handler = New-Object System.Net.Http.SocketsHttpHandler
    $handler.AllowAutoRedirect = $false
    $handler.ConnectTimeout = [TimeSpan]::FromSeconds(30)
    $client = New-Object System.Net.Http.HttpClient($handler)
    if ($TotalSeconds -gt 0) {
        $client.Timeout = [TimeSpan]::FromSeconds($TotalSeconds)
    } else {
        $client.Timeout = [System.Threading.Timeout]::InfiniteTimeSpan
    }
    return $client
}

# Signed GET request message for our portal.
function New-UnLogsRequest {
    param([string]$LogPath, [string]$Query, [string]$PublicKey, [string]$SecretKey, [switch]$Stream, [string]$LastEventId)
    $timestamp = [DateTimeOffset]::UtcNow.ToUnixTimeSeconds()
    $hmac = New-Object System.Security.Cryptography.HMACSHA256
    $hmac.Key = [System.Text.Encoding]::UTF8.GetBytes($SecretKey)
    $hash = $hmac.ComputeHash([System.Text.Encoding]::UTF8.GetBytes("${timestamp}:GET:${LogPath}:"))
    $signature = [System.BitConverter]::ToString($hash).Replace("-", "").ToLower()
    $req = New-Object System.Net.Http.HttpRequestMessage([System.Net.Http.HttpMethod]::Get, "$PORTAL_BASE$LogPath$Query")
    $req.Headers.TryAddWithoutValidation("Authorization", "Bearer $PublicKey") | Out-Null
    $req.Headers.Add("X-Timestamp", "$timestamp")
    $req.Headers.Add("X-Signature", $signature)
    if ($Stream) {
        $req.Headers.TryAddWithoutValidation("Accept", "text/event-stream") | Out-Null
        if ($LastEventId) { $req.Headers.TryAddWithoutValidation("Last-Event-ID", $LastEventId) | Out-Null }
    }
    return $req
}

# Batch GET: @{ Status; Body; RetryAfter }. Throws on network errors / timeouts.
function Invoke-UnLogsGet {
    param([string]$LogPath, [string]$Query, [string]$PublicKey, [string]$SecretKey)
    $client = New-UnLogsHttpClient -TotalSeconds 120
    try {
        $req = New-UnLogsRequest -LogPath $LogPath -Query $Query -PublicKey $PublicKey -SecretKey $SecretKey
        $resp = $client.SendAsync($req).GetAwaiter().GetResult()
        $text = $resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()
        $retryAfter = $null
        try {
            $ra = $resp.Headers.RetryAfter
            if ($ra -and $ra.Delta) { $retryAfter = [int]$ra.Delta.TotalSeconds }
        } catch {}
        return @{ Status = [int]$resp.StatusCode; Body = $text; RetryAfter = $retryAfter }
    } finally {
        $client.Dispose()
    }
}

function Get-UnErrorText {
    param([string]$Body)
    try {
        $d = $Body | ConvertFrom-Json -ErrorAction Stop
        if ($d -is [System.Management.Automation.PSCustomObject]) {
            if ($d.message) { return "$($d.message)" }
            if ($d.error) { return "$($d.error)" }
        }
    } catch {}
    $t = "$Body".Trim()
    if ($t.Length -gt 500) { $t = $t.Substring(0, 500) }
    return $t
}

# Print our error for a non-200 logs response (to stderr).
function Write-UnLogsHttpError {
    param([int]$Status, [string]$Body, $RetryAfter = $null)
    if ($Status -eq 401) {
        [Console]::Error.WriteLine("Error: HTTP 401 (auth failed)")
    } elseif ($Status -eq 402 -or ($Status -eq 403 -and (Test-PaymentRateResponse -StatusCode $Status -Body $Body))) {
        Write-HttpErrorDetail -StatusCode $Status -Body $Body -RetryAfter $RetryAfter | Out-Null
        [Console]::Error.WriteLine("To buy credit: Visit $PORTAL_BASE/buy-credit")
    } elseif ($Status -eq 403) {
        [Console]::Error.WriteLine("Error: HTTP 403: forbidden (log access not enabled for this key)")
    } elseif ($Status -eq 429) {
        [Console]::Error.WriteLine("Error: HTTP 429: rate limited, retry later")
        if ($null -ne $RetryAfter -and "$RetryAfter" -match '^\d+$') {
            [Console]::Error.WriteLine("  Retry after $RetryAfter seconds.")
        }
    } else {
        $t = Get-UnErrorText $Body
        if (-not $t) { $t = "request failed" }
        [Console]::Error.WriteLine("Error: HTTP $Status $([char]0x2014) $t")
    }
}

# $null when there is no home directory: our cursor is then skipped.
function Get-UnLogCursorDefault {
    $homeDir = Get-HomeDir
    if (-not $homeDir) { return $null }
    return "$homeDir/.unsandbox/paas_log_cursor"
}

# "<now - cursor>s" (at least 5s) from our cursor file, or $null.
function Read-UnLogCursor {
    param([string]$Path)
    if (-not $Path) { return $null }
    try {
        if (Test-IsSymlink $Path) { return $null }
        $ts = [long]0
        if (-not [long]::TryParse(([System.IO.File]::ReadAllText($Path)).Trim(), [ref]$ts)) { return $null }
        if ($ts -le 0) { return $null }
        $age = [DateTimeOffset]::UtcNow.ToUnixTimeSeconds() - $ts
        return "$([Math]::Max([long]5, $age))s"
    } catch {
        return $null
    }
}

# Best effort: atomic 0600 write (symlink refused), ~/.unsandbox at 0700.
function Write-UnLogCursor {
    param([string]$Path)
    if (-not $Path) { return }
    try {
        if ($Path -eq (Get-UnLogCursorDefault)) {
            $dir = [System.IO.Path]::GetDirectoryName([System.IO.Path]::GetFullPath($Path))
            if (-not (Test-Path -LiteralPath $dir)) {
                New-Item -ItemType Directory -Path $dir -Force | Out-Null
            }
            try { Set-PrivateMode $dir -Directory } catch {}
        }
        Write-PrivateFileAtomic -Path $Path -Content "$([DateTimeOffset]::UtcNow.ToUnixTimeSeconds())`n"
    } catch {
        # cursor write failure is silent
    }
}

function Write-UnLogEntry {
    param($Entry)
    if ($Entry -is [System.Management.Automation.PSCustomObject]) {
        $line = if ($null -ne $Entry.line) { "$($Entry.line)" } else { "" }
        if ($null -ne $Entry.source) {
            [Console]::Out.WriteLine(("{0,-12} {1}" -f "$($Entry.source)", $line))
        } else {
            [Console]::Out.WriteLine($line)
        }
    } else {
        [Console]::Out.WriteLine("$Entry")
    }
}

# Library: fetch batch logs from our portal (partner log access).
# Source: all | api | portal | pool/NODE. Returns our parsed JSON body;
# throws on a non-200 status or network error.
function Get-UnsandboxLogs {
    param(
        [string]$Source = "all",
        [int]$Lines = 100,
        [string]$Since = "5m",
        [string]$Grep = $null,
        [string]$Level = $null,
        [string]$PublicKey = $null,
        [string]$SecretKey = $null
    )
    if (-not ($PublicKey -and $SecretKey)) { $PublicKey, $SecretKey = Get-ApiKeys }
    if (-not $SecretKey) { throw "A secret key is required to sign log requests" }
    $logPath = Get-UnLogsPath -Source $Source
    $query = Get-UnLogsQuery @("lines", (Get-UnLogsLines $Lines), "since", $Since, "grep", $Grep, "level", $Level)
    $r = Invoke-UnLogsGet -LogPath $logPath -Query $query -PublicKey $PublicKey -SecretKey $SecretKey
    if ($r.Status -ne 200) { throw "HTTP $($r.Status): $(Get-UnErrorText $r.Body)" }
    return ($r.Body | ConvertFrom-Json)
}

# SSE follow loop; returns our exit code.
function Invoke-UnLogsFollow {
    param([string]$Source, [string]$Grep, [string]$Level, [string]$PublicKey, [string]$SecretKey, [string]$CursorPath)
    [Console]::Error.WriteLine("Streaming $Source logs... (Ctrl+C to stop)")
    $logPath = Get-UnLogsPath -Source $Source -Stream
    $delay = 2
    $lastRecv = $null
    $lastId = $null
    $reconnect = $false
    try {
        while ($true) {
            $since = $null
            $sinceId = $null
            if ($reconnect -and $null -ne $lastRecv) {
                $gap = [int]([DateTime]::UtcNow - $lastRecv).TotalSeconds + 5
                $since = "$([Math]::Max(10, $gap))s"
                $sinceId = $lastId
            }
            $connected = [DateTime]::UtcNow
            $client = New-UnLogsHttpClient -TotalSeconds 0
            $resp = $null
            try {
                # fresh signature each connection (timestamps expire)
                $query = Get-UnLogsQuery @("grep", $Grep, "level", $Level, "since", $since, "since_id", $sinceId)
                $req = New-UnLogsRequest -LogPath $logPath -Query $query -PublicKey $PublicKey -SecretKey $SecretKey -Stream -LastEventId $lastId
                $resp = $client.SendAsync($req, [System.Net.Http.HttpCompletionOption]::ResponseHeadersRead).GetAwaiter().GetResult()
                $status = [int]$resp.StatusCode
                if ($status -ne 200) {
                    $body = $resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()
                    if ($status -eq 401 -or $status -eq 403) {
                        if ($status -eq 403 -and (Test-PaymentRateResponse -StatusCode $status -Body $body)) {
                            Write-UnLogsHttpError -Status $status -Body $body
                        } else {
                            [Console]::Error.WriteLine("Error: HTTP $status (auth failed)")
                        }
                        return 1
                    }
                    if ($status -lt 500 -and $status -ne 429) {
                        Write-UnLogsHttpError -Status $status -Body $body
                        return 1
                    }
                } else {
                    $stream = $resp.Content.ReadAsStreamAsync().GetAwaiter().GetResult()
                    $reader = New-Object System.IO.StreamReader($stream, [System.Text.Encoding]::UTF8)
                    $lastActivity = [DateTime]::UtcNow
                    while ($true) {
                        $task = $reader.ReadLineAsync()
                        # Short waits keep Ctrl+C responsive; 120s of silence = stalled
                        $stalled = $false
                        while (-not $task.Wait(500)) {
                            if (([DateTime]::UtcNow - $lastActivity).TotalSeconds -gt 120) { $stalled = $true; break }
                        }
                        if ($stalled) { break }
                        $raw = $task.Result
                        if ($null -eq $raw) { break }
                        $lastActivity = [DateTime]::UtcNow
                        if ($raw.StartsWith("id:")) {
                            $id = $raw.Substring(3).Trim()
                            if ($id) { $lastId = $id }
                            continue
                        }
                        if (-not $raw.StartsWith("data: ")) { continue }
                        $data = $raw.Substring(6)
                        if ($data -eq ":keepalive") { continue }
                        $lastRecv = [DateTime]::UtcNow
                        $entry = $null
                        $parsed = $false
                        try { $entry = $data | ConvertFrom-Json -ErrorAction Stop; $parsed = $true } catch {}
                        if (-not $parsed) {
                            [Console]::Out.WriteLine($data)
                        } elseif ($entry -is [System.Management.Automation.PSCustomObject]) {
                            if ($entry.PSObject.Properties["line"]) { Write-UnLogEntry $entry }
                        } else {
                            [Console]::Out.WriteLine($data)
                        }
                    }
                    if ($null -ne $lastRecv) { Write-UnLogCursor $CursorPath }
                }
            } catch {
                # dropped / timed out / refused: reconnect
            } finally {
                if ($resp) { try { $resp.Dispose() } catch {} }
                $client.Dispose()
            }
            if (([DateTime]::UtcNow - $connected).TotalSeconds -gt 30) { $delay = 2 }
            Start-Sleep -Seconds $delay
            $delay = [Math]::Min(30, $delay * 2)
            $reconnect = $true
        }
    } finally {
        # Also runs on Ctrl+C
        if ($null -ne $lastRecv) { Write-UnLogCursor $CursorPath }
    }
}

# un paas logs ...: flags, output and exit codes match our other SDKs.
# Returns our exit code.
function Invoke-Paas {
    param([object[]]$CmdArgs)
    $CmdArgs = @($CmdArgs | Where-Object { $null -ne $_ })
    if ($CmdArgs.Count -eq 0) {
        [Console]::Error.WriteLine("Usage: pwsh un.ps1 paas <command> [options]`n`nCommands:`n  logs    Fetch or stream production logs")
        return 1
    }
    if ("$($CmdArgs[0])" -ne "logs") {
        [Console]::Error.WriteLine("Error: Unknown paas command '$($CmdArgs[0])'")
        return 1
    }
    $source = "all"; $lines = 100; $since = $null; $grep = $null; $level = $null
    $follow = $false; $asJson = $false; $cursorPath = $null; $pk = $null; $sk = $null
    for ($i = 1; $i -lt $CmdArgs.Count; $i++) {
        $a = "$($CmdArgs[$i])"
        $has = ($i + 1) -lt $CmdArgs.Count
        if ($a -ceq "-p" -and $has) { $i++; $pk = "$($CmdArgs[$i])" }
        elseif ($a -ceq "-k" -and $has) { $i++; $sk = "$($CmdArgs[$i])" }
        elseif ($a -ceq "--source" -and $has) { $i++; $source = "$($CmdArgs[$i])" }
        elseif ($a -ceq "--all") { $source = "all" }
        elseif ($a -ceq "--api") { $source = "api" }
        elseif ($a -ceq "--portal") { $source = "portal" }
        elseif ($a -ceq "--pool" -and $has) { $i++; $source = "pool/$($CmdArgs[$i])" }
        elseif (($a -ceq "--lines" -or $a -ceq "-n") -and $has) { $i++; $lines = Get-UnLogsLines $CmdArgs[$i] }
        elseif ($a -ceq "--since" -and $has) { $i++; $since = "$($CmdArgs[$i])" }
        elseif ($a -ceq "--grep" -and $has) { $i++; $grep = "$($CmdArgs[$i])" }
        elseif (($a -ceq "--level" -or $a -ceq "-l") -and $has) { $i++; $level = "$($CmdArgs[$i])" }
        elseif ($a -ceq "--cursor-file" -and $has) { $i++; $cursorPath = "$($CmdArgs[$i])" }
        elseif ($a.StartsWith("--cursor-file=")) { $cursorPath = $a.Substring(14) }  # empty -> default
        elseif ($a -ceq "--follow" -or $a -ceq "-f") { $follow = $true }
        elseif ($a -ceq "--json") { $asJson = $true }
        elseif ($a -ceq "-h" -or $a -ceq "--help") {
            [Console]::Error.WriteLine($script:PaasLogsHelp)
            return 0
        }
        elseif (-not $a.StartsWith("-")) { $source = $a }
    }
    try {
        $logPath = Get-UnLogsPath -Source $source -Stream:$follow
    } catch {
        [Console]::Error.WriteLine("Error: $($_.Exception.Message)")
        return 1
    }
    if ($pk -and $sk) { $publicKey = $pk; $secretKey = $sk } else { $publicKey, $secretKey = Get-ApiKeys }
    if (-not $secretKey) {
        [Console]::Error.WriteLine("Error: a secret key is required to sign log requests (-k or UNSANDBOX_SECRET_KEY)")
        return 1
    }
    if (-not $cursorPath) { $cursorPath = Get-UnLogCursorDefault }
    if ($follow) {
        return (Invoke-UnLogsFollow -Source $source -Grep $grep -Level $level -PublicKey $publicKey -SecretKey $secretKey -CursorPath $cursorPath)
    }
    if (-not $since) {
        $since = Read-UnLogCursor $cursorPath
        if (-not $since) { $since = "5m" }
    }
    try {
        $query = Get-UnLogsQuery @("lines", $lines, "since", $since, "grep", $grep, "level", $level)
        $r = Invoke-UnLogsGet -LogPath $logPath -Query $query -PublicKey $publicKey -SecretKey $secretKey
    } catch {
        [Console]::Error.WriteLine("Error: Network error fetching logs: $($_.Exception.Message)")
        return 1
    }
    if ($r.Status -ne 200) {
        Write-UnLogsHttpError -Status $r.Status -Body $r.Body -RetryAfter $r.RetryAfter
        return 1
    }
    Write-UnLogCursor $cursorPath
    if ($asJson) {
        [Console]::Out.WriteLine($r.Body)
        return 0
    }
    $data = $null
    try { $data = $r.Body | ConvertFrom-Json -ErrorAction Stop } catch {}
    if (-not ($data -is [System.Management.Automation.PSCustomObject]) -or
        -not $data.PSObject.Properties["lines"] -or
        -not ($data.lines -is [array])) {
        [Console]::Error.WriteLine("Error: Invalid response format")
        return 1
    }
    foreach ($e in $data.lines) { Write-UnLogEntry $e }
    return 0
}

# Main
# Dot-sourced (. ./un.ps1) as a library: define functions only, skip the CLI
if ($MyInvocation.InvocationName -eq '.') { return }

if ($args.Count -eq 0 -or $args[0] -eq "--help" -or $args[0] -eq "-h") {
    Write-Host @"
Usage: pwsh un.ps1 [options] <source_file>
       pwsh un.ps1 -s <language> '<code>'
       pwsh un.ps1 session [options]
       pwsh un.ps1 service [options]
       pwsh un.ps1 snapshot [options]
       pwsh un.ps1 image [options]
       pwsh un.ps1 languages [--json]
       pwsh un.ps1 key [options]
       pwsh un.ps1 paas logs [options]

Commands:
  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)

Execute options:
  -a, --artifacts     Return and save artifacts
  -o, --output DIR    Artifact output directory (implies -a)

Global options:
  --os OS             Target OS: linux (default) or freebsd (execute, session, service)
  --account N         Use account N from accounts.csv

Languages options:
  --json              Output as JSON array

Image options:
  --list, -l          List all images
  --owned             List images you own
  --shared            List images shared with you
  --public            List public images
  --info ID           Get image details
  --delete ID         Delete an image
  --lock ID           Lock image to prevent deletion
  --unlock ID         Unlock image
  --publish ID        Publish image from service/snapshot
  --source-type TYPE  Source type: service or snapshot
  --description TEXT  Description for published image
  --visibility ID MODE  Set visibility: private, unlisted, or public
  --spawn ID          Spawn new service from image
  --clone ID          Clone an image
  --name NAME         Name for spawned service or cloned image
  --ports PORTS       Ports for spawned service
  --grant ID KEY      Grant an API key access to an image
  --revoke ID KEY     Revoke an API key's access to an image
  --trusted ID        List API keys trusted for an image
  --transfer ID KEY   Transfer image ownership to an API key

Execute options:
  -e KEY=VALUE    Environment variable
  -n MODE         Network mode (zerotrust|semitrusted)

Session options:
  --list, -l      List sessions
  --kill ID       Terminate session
  --shell NAME    Shell/REPL to use
  --tmux          Enable tmux multiplexer persistence
  --screen        Enable GNU screen multiplexer persistence
  -f FILE         Input file (can be repeated)

Service options:
  --name NAME          Service name
  --ports PORTS        Comma-separated ports
  --type TYPE          Service type (minecraft, mumble, teamspeak, source, tcp, udp)
  --bootstrap CMD      Bootstrap command
  --unfreeze-on-demand Enable unfreeze-on-demand for new service
  -f FILE              Input file (can be repeated)
  -e KEY=VALUE         Environment variable for vault (can be repeated)
  --env-file FILE      Load vault variables from file
  --list, -l           List services
  --info ID            Get service info
  --logs ID            Get logs
  --tail ID            Get last 9000 lines of logs
  --freeze ID          Freeze service
  --unfreeze ID        Unfreeze service
  --destroy ID         Destroy service
  --lock ID            Lock service to prevent deletion
  --unlock ID          Unlock service
  --add-domain ID      Add custom domains (requires --domains)
  --remove-domain ID   Remove custom domains (requires --domains)
  --set-domains ID     Replace all custom domains (requires --domains)
  --domains DOMAINS    Custom domains (comma-separated)
  --redeploy ID        Redeploy service (re-run bootstrap; optional --bootstrap CMD)
  --resize ID          Resize service (requires --vcpu or -v)
  --fork ID            Fork service into a new service
  --no-start           Create fork without starting it (with --fork)
  --cron ID            Show service cron schedule and entries
  --cron-set ID "SCHEDULE" "COMMAND"  Replace cron entries
  --cron-sync ID       Sync cron entries from /etc/crontabs/root
  --cron-clear ID      Remove all service cron entries
  --max-unattended N   Max unattended runs 1-100 (--cron-set/--cron-sync)
  --json               Output raw JSON (with --fork/--cron*)
  --set-unfreeze-on-demand ID true|false  Enable/disable unfreeze-on-demand
  --show-freeze-page ID      Show freeze page when service is frozen
  --no-show-freeze-page ID   Hide freeze page when service is frozen
  --auto-unfreeze ID         Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID      Disable auto-unfreeze on HTTP request
  --dump-bootstrap ID  Dump bootstrap script from service
  --dump-file FILE     Save bootstrap to file (with --dump-bootstrap)

Service env commands:
  env status ID        Show vault status
  env set ID           Set vault (-e KEY=VALUE or --env-file FILE)
  env export ID        Export vault contents
  env delete ID        Delete vault

Snapshot options:
  (create: session|service --snapshot ID [--snapshot-name NAME] [--hot])
  --list, -l          List all snapshots
  --info ID           Get snapshot details
  --delete ID         Delete snapshot
  --lock ID           Lock snapshot
  --unlock ID         Unlock snapshot
  --restore ID        Restore from snapshot
  --clone ID          Clone snapshot to session/service
  --type TYPE         Clone type: session or service
  --name NAME         Name for cloned resource
  --shell NAME        Shell for cloned session
  --ports PORTS       Ports for cloned service

Key options:
  --buy-credit    Open browser to buy credit
  --rotate        Rotate this key's secret (sudo OTP); updates accounts.csv
  --otp CODE      Finish a rotation started without a terminal
"@
    exit 0
}

# Pre-parse --account N from args, strip from effective arg list
$effectiveArgs = @()
for ($i = 0; $i -lt $args.Count; $i++) {
    if ($args[$i] -eq "--account") {
        if (($i + 1) -ge $args.Count) {
            [Console]::Error.WriteLine("Error: --account requires a non-negative integer")
            exit 1
        }
        $acctVal = "$($args[$i + 1])"
        $parsedAcct = 0
        if ($acctVal -notmatch '^\d+$' -or -not [int]::TryParse($acctVal, [ref]$parsedAcct)) {
            [Console]::Error.WriteLine("Error: --account requires a non-negative integer, got: $acctVal")
            exit 1
        }
        $script:AccountIndex = $parsedAcct
        $i++
    } elseif ($args[$i] -eq "--os" -or "$($args[$i])".StartsWith("--os=")) {
        if ($args[$i] -eq "--os") {
            if (($i + 1) -ge $args.Count) {
                [Console]::Error.WriteLine("Error: --os requires a value: linux or freebsd")
                exit 1
            }
            $osValue = "$($args[$i + 1])"
            $i++
        } else {
            $osValue = "$($args[$i])".Substring(5)
        }
        try {
            $script:TargetOs = ConvertTo-TargetOs $osValue
        } catch {
            [Console]::Error.WriteLine("Error: invalid --os '$osValue' (expected linux or freebsd)")
            exit 1
        }
    } else {
        $effectiveArgs += $args[$i]
    }
}

if ($effectiveArgs[0] -eq "session") {
    Invoke-Session -CmdArgs $effectiveArgs[1..($effectiveArgs.Count-1)]
} elseif ($effectiveArgs[0] -eq "service") {
    Invoke-Service -CmdArgs $effectiveArgs[1..($effectiveArgs.Count-1)]
} elseif ($effectiveArgs[0] -eq "snapshot") {
    Invoke-Snapshot -CmdArgs $effectiveArgs[1..($effectiveArgs.Count-1)]
} elseif ($effectiveArgs[0] -eq "image") {
    Invoke-Image -CmdArgs $effectiveArgs[1..($effectiveArgs.Count-1)]
} elseif ($effectiveArgs[0] -eq "jobs") {
    Invoke-Jobs -CmdArgs @($effectiveArgs | Select-Object -Skip 1)
} elseif ($effectiveArgs[0] -eq "paas") {
    exit (Invoke-Paas -CmdArgs @($effectiveArgs | Select-Object -Skip 1))
} elseif ($effectiveArgs[0] -eq "languages") {
    Invoke-Languages -CmdArgs $effectiveArgs[1..($effectiveArgs.Count-1)]
} elseif ($effectiveArgs[0] -eq "key" -and $effectiveArgs -contains "--rotate") {
    $otp = $null
    for ($i = 1; $i -lt $effectiveArgs.Count; $i++) {
        if ($effectiveArgs[$i] -eq "--otp" -and ($i + 1) -lt $effectiveArgs.Count) { $otp = $effectiveArgs[$i + 1] }
    }
    Invoke-KeyRotate -Otp $otp
} elseif ($effectiveArgs[0] -eq "key") {
    Invoke-Key -CmdArgs $effectiveArgs[1..($effectiveArgs.Count-1)]
} else {
    # Parse execute args
    $sourceFile = $null
    $envVars = @{}
    $network = $null
    $inlineLanguage = $null
    $artifacts = $false
    $outputDir = $null
    $inputFiles = @()
    $vcpu = $null

    for ($i = 0; $i -lt $effectiveArgs.Count; $i++) {
        # Case-sensitive: -f (basename into /tmp/) and -F (path preserved) differ
        switch -CaseSensitive ($effectiveArgs[$i]) {
            "-a" { $artifacts = $true }
            "--artifacts" { $artifacts = $true }
            { $_ -eq "-o" -or $_ -eq "--output" } {
                if (($i + 1) -ge $effectiveArgs.Count -or -not $effectiveArgs[$i+1]) {
                    [Console]::Error.WriteLine("Error: $($effectiveArgs[$i]) requires a directory")
                    exit 1
                }
                $outputDir = $effectiveArgs[$i+1]
                $artifacts = $true
                $i++
            }
            { $_ -eq "-e" -or $_ -eq "--env" } {
                $envArg = "$(Get-RequiredArg $effectiveArgs ($i + 1) $effectiveArgs[$i])"
                $kv = $envArg -split "=", 2
                if ($kv.Count -lt 2 -or -not $kv[0]) {
                    [Console]::Error.WriteLine("Error: Invalid env format '$envArg' (expected KEY=VAL)")
                    exit 2
                }
                $envVars[$kv[0]] = $kv[1]
                $i++
            }
            { $_ -ceq "-f" -or $_ -eq "--file" -or $_ -ceq "-F" -or $_ -eq "--file-path" } {
                $opt = $effectiveArgs[$i]
                if (($i + 1) -ge $effectiveArgs.Count -or -not $effectiveArgs[$i+1]) {
                    [Console]::Error.WriteLine("Error: $opt requires a file")
                    exit 1
                }
                $filepath = "$($effectiveArgs[$i+1])"
                try {
                    $bytes = [System.IO.File]::ReadAllBytes((Resolve-Path -LiteralPath $filepath -ErrorAction Stop).ProviderPath)
                } catch {
                    [Console]::Error.WriteLine("Error: Failed to read input file '${filepath}': $_")
                    exit 1
                }
                $fname = if ($opt -ceq "-F" -or $opt -eq "--file-path") { $filepath } else { [System.IO.Path]::GetFileName($filepath) }
                $inputFiles += @{
                    filename = $fname
                    content = [Convert]::ToBase64String($bytes)
                }
                $i++
            }
            { $_ -eq "-n" -or $_ -eq "--network" } { $network = Get-RequiredArg $effectiveArgs ($i + 1) $effectiveArgs[$i]; $i++ }
            { $_ -eq "-v" -or $_ -eq "--vcpu" } {
                if (($i + 1) -ge $effectiveArgs.Count -or -not $effectiveArgs[$i+1]) {
                    [Console]::Error.WriteLine("Error: $($effectiveArgs[$i]) requires a value")
                    exit 1
                }
                $v = "$($effectiveArgs[$i+1])"
                $vcpuVal = 0
                if ($v -match '^\d+$') {
                    try { $vcpuVal = [int]$v } catch { $vcpuVal = 0 }
                }
                if ($vcpuVal -lt 1 -or $vcpuVal -gt 8) {
                    [Console]::Error.WriteLine("Error: --vcpu must be an integer between 1 and 8")
                    exit 1
                }
                $vcpu = $vcpuVal
                $i++
            }
            { $_ -eq "-s" -or $_ -eq "--shell" } { $inlineLanguage = Get-RequiredArg $effectiveArgs ($i + 1) $effectiveArgs[$i]; $i++ }
            default {
                if ($effectiveArgs[$i].StartsWith("-")) {
                    Write-Error "${RED}Unknown option: $($effectiveArgs[$i])${RESET}"
                    exit 1
                } else {
                    $sourceFile = $effectiveArgs[$i]
                }
            }
        }
    }

    if (-not $sourceFile) {
        Write-Error "Error: No source file specified"
        exit 1
    }

    Invoke-Execute -SourceFile $sourceFile -EnvVars $envVars -Network $network -Language $inlineLanguage `
        -Artifacts:$artifacts -OutputDir $outputDir -InputFiles $inputFiles -Vcpu $vcpu
}
