#!/usr/bin/env groovy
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


/**
 * unsandbox SDK for Groovy - Execute code in secure sandboxes
 * https://unsandbox.com | https://api.unsandbox.com/openapi
 *
 * <h2>Library Usage:</h2>
 * <pre>{@code
 * import un
 *
 * // Simple execution
 * def result = un.execute("python", 'print("Hello")')
 * println result.stdout
 *
 * // Async execution
 * def job = un.executeAsync("python", longCode)
 * def result = un.wait(job.job_id)
 *
 * // Using Client class
 * def client = new un.Client(publicKey: "unsb-pk-...", secretKey: "unsb-sk-...")
 * def result = client.execute("python", code)
 * }</pre>
 *
 * <h2>CLI Usage:</h2>
 * <pre>
 * groovy un.groovy script.py
 * groovy un.groovy -s python 'print("Hello")'
 * groovy un.groovy session --shell python3
 * </pre>
 *
 * <h2>Authentication (in priority order):</h2>
 * <ol>
 *   <li>Function arguments: execute(..., publicKey: "...", secretKey: "...")</li>
 *   <li>Environment variables: UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY</li>
 *   <li>Config file: ~/.unsandbox/accounts.csv (public_key,secret_key per line)</li>
 * </ol>
 *
 * @author Permacomputer Project
 * @version 4.4.0
 */

import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import groovy.json.JsonSlurper
import groovy.json.JsonOutput

// ============================================================================
// Configuration
// ============================================================================

/** API base URL for unsandbox */
@groovy.transform.Field def API_BASE = (System.getenv('UNSANDBOX_API_URL') ?: 'https://api.unsandbox.com').replaceAll('/+$', '')

/** Portal base URL for unsandbox */
@groovy.transform.Field def PORTAL_BASE = (System.getenv('UNSANDBOX_PORTAL_URL') ?: 'https://unsandbox.com').replaceAll('/+$', '')

/** Default execution timeout in seconds */
@groovy.transform.Field def DEFAULT_TIMEOUT = 300

/** Default TTL for code execution */
@groovy.transform.Field def DEFAULT_TTL = 60

/** Maximum vault content size (64KB) */
@groovy.transform.Field def MAX_ENV_CONTENT_SIZE = 65536

/** Polling delays (ms) - exponential backoff */
@groovy.transform.Field def POLL_DELAYS = [300, 450, 700, 900, 650, 1600, 2000]

// ANSI colors
@groovy.transform.Field def BLUE = '\033[34m'
@groovy.transform.Field def RED = '\033[31m'
@groovy.transform.Field def GREEN = '\033[32m'
@groovy.transform.Field def YELLOW = '\033[33m'
@groovy.transform.Field def RESET = '\033[0m'

/** Extension to language mapping */
@groovy.transform.Field def EXT_MAP = [
    '.py': 'python',
    '.js': 'javascript', '.mjs': 'javascript', '.cjs': 'javascript',
    '.ts': 'typescript',
    '.rb': 'ruby',
    '.php': 'php',
    '.pl': 'perl', '.pm': 'perl',
    '.raku': 'raku', '.rakumod': 'raku', '.p6': 'raku', '.pl6': 'raku',
    '.sh': 'bash', '.bash': 'bash',
    '.r': 'r', '.R': 'r',
    '.lua': 'lua',
    '.go': 'go',
    '.rs': 'rust',
    '.c': 'c',
    '.cpp': 'cpp', '.cc': 'cpp', '.cxx': 'cpp',
    '.java': 'java',
    '.kt': 'kotlin', '.kts': 'kotlin',
    '.m': 'objc',
    '.cs': 'csharp',
    '.fs': 'fsharp', '.fsx': 'fsharp',
    '.hs': 'haskell',
    '.ml': 'ocaml',
    '.clj': 'clojure',
    '.scm': 'scheme', '.ss': 'scheme',
    '.erl': 'erlang',
    '.ex': 'elixir', '.exs': 'elixir',
    '.jl': 'julia',
    '.d': 'd',
    '.nim': 'nim',
    '.zig': 'zig',
    '.v': 'v',
    '.cr': 'crystal',
    '.dart': 'dart',
    '.groovy': 'groovy',
    '.f': 'fortran', '.f90': 'fortran', '.f95': 'fortran', '.f03': 'fortran', '.f08': 'fortran',
    '.lisp': 'commonlisp', '.cl': 'commonlisp',
    '.lsp': 'lumbda',
    '.cob': 'cobol', '.cbl': 'cobol',
    '.tcl': 'tcl',
    '.awk': 'awk',
    '.pro': 'prolog', '.p': 'prolog',
    '.4th': 'forth', '.forth': 'forth', '.fth': 'forth',
    '.ps1': 'powershell'
]

/** Shebang interpreter basename to language (matches un.c shebang_interpreter_language) */
@groovy.transform.Field def SHEBANG_MAP = [
    'perl6': 'raku', 'raku': 'raku', 'rakudo': 'raku',
    'perl': 'perl',
    'python': 'python', 'python2': 'python', 'python3': 'python',
    'pypy': 'python', 'pypy3': 'python',
    'node': 'javascript', 'nodejs': 'javascript',
    'tsx': 'typescript', 'ts-node': 'typescript',
    'deno': 'deno',
    'lumbda': 'lumbda', 'lumbda-py': 'lumbda', 'lumbda-asm': 'lumbda',
    'pwsh': 'powershell', 'powershell': 'powershell',
    'Rscript': 'r',
    'escript': 'erlang',
    'elixir': 'elixir',
    'ruby': 'ruby',
    'php': 'php',
    'lua': 'lua', 'luajit': 'lua',
    'bash': 'bash', 'sh': 'bash',
    'tclsh': 'tcl', 'wish': 'tcl',
    'guile': 'scheme', 'scheme': 'scheme',
    'sbcl': 'commonlisp', 'clisp': 'commonlisp',
    'clojure': 'clojure', 'bb': 'clojure',
    'crystal': 'crystal',
    'groovy': 'groovy',
    'awk': 'awk', 'gawk': 'awk', 'mawk': 'awk', 'nawk': 'awk',
    'julia': 'julia',
    'dart': 'dart',
    'kotlin': 'kotlin',
    'swipl': 'prolog',
    'gforth': 'forth',
    'ocaml': 'ocaml',
    'runhaskell': 'haskell', 'runghc': 'haskell'
]

// ============================================================================
// Exceptions
// ============================================================================

/**
 * Base exception for unsandbox errors.
 */
class UnsandboxError extends Exception {
    UnsandboxError(String message) {
        super(message)
    }
}

/**
 * Authentication failed - invalid or missing credentials.
 */
class AuthenticationError extends UnsandboxError {
    AuthenticationError(String message) {
        super(message)
    }
}

/**
 * Code execution failed.
 */
class ExecutionError extends UnsandboxError {
    Integer exitCode
    String stderr

    ExecutionError(String message, Integer exitCode = null, String stderr = null) {
        super(message)
        this.exitCode = exitCode
        this.stderr = stderr
    }
}

/**
 * API request failed.
 */
class APIError extends UnsandboxError {
    Integer statusCode
    String response
    /** Our API's message (body "message", else "error"), or null */
    String apiMessage
    /** Top-up URL (buy_credit_url, fund.card_url, or topup_url), or null */
    String upgradeUrl
    /** Retry hint in seconds (Retry-After header or body retry_after_s / retry_after), or -1 */
    int retryAfterSeconds = -1

    APIError(String message, Integer statusCode = null, String response = null, String retryAfterHeader = null) {
        super(message)
        this.statusCode = statusCode
        this.response = response
        def json = parseErrorBody(response)
        this.apiMessage = extractApiMessage(json)
        this.upgradeUrl = extractUpgradeUrl(json)
        this.retryAfterSeconds = extractRetryAfter(retryAfterHeader, json)
    }

    /** Build an error from an HTTP response, surfacing our API message. */
    static APIError fromResponse(int statusCode, String body, String retryAfterHeader = null) {
        def msg = extractApiMessage(parseErrorBody(body))
        return new APIError("HTTP ${statusCode}" + (msg ? ": ${msg}" : ''), statusCode, body, retryAfterHeader)
    }

    /** True for 402, and for 403 responses that ask for credit/payment. */
    boolean isCreditRequired() {
        if (statusCode == 402) return true
        if (statusCode != 403) return false
        if (upgradeUrl) return true
        def json = parseErrorBody(response)
        return ['error', 'code'].any { k ->
            def v = json[k]?.toString()?.toLowerCase(Locale.ROOT)
            v && (v.contains('credit') || v.contains('payment') || v.contains('insufficient'))
        }
    }

    /** True for HTTP 429 (rate limited / concurrency limit). */
    boolean isRateLimited() {
        return statusCode == 429
    }

    /** Human-readable CLI hint: "Error: msg" plus top-up and retry lines when known. */
    String formatHint() {
        def sb = new StringBuilder('Error: ')
        sb.append(apiMessage ?: "HTTP ${statusCode}")
        if (upgradeUrl) sb.append("\nTop up credit: ${upgradeUrl}")
        if (statusCode == 429 && retryAfterSeconds >= 0) sb.append("\nRetry after ${retryAfterSeconds}s")
        return sb.toString()
    }

    /** Parse an error body as a JSON object; empty map on anything else. */
    static Map parseErrorBody(String body) {
        if (!body || !body.trim().startsWith('{')) return [:]
        try {
            def v = new JsonSlurper().parseText(body)
            return v instanceof Map ? (Map) v : [:]
        } catch (Exception e) {
            return [:]
        }
    }

    private static String nonEmpty(v) {
        return (v instanceof String && v) ? (String) v : null
    }

    static String extractApiMessage(Map json) {
        return nonEmpty(json.message) ?: nonEmpty(json.error)
    }

    static String extractUpgradeUrl(Map json) {
        def url = nonEmpty(json.buy_credit_url)
        if (!url && json.fund instanceof Map) url = nonEmpty(((Map) json.fund).card_url)
        return url ?: nonEmpty(json.topup_url)
    }

    static int extractRetryAfter(String header, Map json) {
        if (header) {
            try {
                int v = Integer.parseInt(header.trim())
                if (v >= 0) return v
            } catch (NumberFormatException e) {
                // HTTP-date form: fall through to body hint
            }
        }
        for (k in ['retry_after_s', 'retry_after']) {
            def v = json[k]
            if (v instanceof Number) return Math.max(0, Math.ceil(((Number) v).doubleValue()) as int)
            if (v instanceof String) {
                try {
                    return Math.max(0, Math.ceil(Double.parseDouble((String) v)) as int)
                } catch (NumberFormatException e) {
                    // ignore
                }
            }
        }
        return -1
    }
}

/** Max consecutive 429 responses tolerated by poll loops before giving up. */
@groovy.transform.Field int MAX_RATE_LIMIT_RETRIES = 10

/** Sleep before retrying a 429: Retry-After hint, else 2s doubling backoff, capped at 60s. */
long rateLimitDelayMs(APIError e, int attempt) {
    int hinted = e.retryAfterSeconds
    long secs = hinted >= 0 ? hinted : Math.min(60L, 2L << Math.min(attempt, 5))
    return Math.min(60L, Math.max(1L, secs)) * 1000L
}

/**
 * Execution timed out.
 */
class TimeoutError extends UnsandboxError {
    TimeoutError(String message) {
        super(message)
    }
}

// ============================================================================
// HMAC Authentication
// ============================================================================

/**
 * Generate HMAC-SHA256 signature for API request.
 *
 * <p>Signature format: HMAC-SHA256(secretKey, "timestamp:METHOD:path:body")</p>
 *
 * @param secretKey The secret key for HMAC
 * @param timestamp Unix timestamp
 * @param method HTTP method (GET, POST, etc.)
 * @param path API endpoint path
 * @param body Request body (empty string if none)
 * @return Hex-encoded signature
 */
def signRequest(String secretKey, long timestamp, String method, String path, String body = "") {
    // Server verifies against the request path without its query string (conn.request_path)
    def signPath = path.split(/\?/, 2)[0]
    def message = "${timestamp}:${method}:${signPath}:${body}"
    def mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(secretKey.getBytes("UTF-8"), "HmacSHA256"))
    return mac.doFinal(message.getBytes("UTF-8")).encodeHex().toString()
}

/**
 * Get API credentials in priority order.
 *
 * <ol>
 *   <li>Function arguments</li>
 *   <li>Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)</li>
 *   <li>Config file (~/.unsandbox/accounts.csv)</li>
 * </ol>
 *
 * @param publicKey Optional public key argument
 * @param secretKey Optional secret key argument
 * @param accountIndex Account index in config file (default 0)
 * @return Tuple of [publicKey, secretKey]
 * @throws AuthenticationError if no credentials found
 */
def loadAccountsFromCsv(File path) {
    def validAccounts = []
    if (!path.exists()) return validAccounts
    try {
        def lines = path.text.trim().split('\n')
        lines.each { line ->
            def trimmed = line.trim()
            if (!trimmed || trimmed.startsWith('#')) return
            if (trimmed.contains(',')) {
                def parts = trimmed.split(',')
                def pk = parts[0].trim()
                def sk = parts[1].trim()
                if (pk.startsWith('unsb-pk-') && sk.startsWith('unsb-sk-')) {
                    validAccounts << [pk, sk]
                }
            }
        }
    } catch (Exception e) {
        // Ignore file read errors
    }
    return validAccounts
}

int parseEnvAccountIndex() {
    def raw = System.getenv('UNSANDBOX_ACCOUNT')
    if (!raw || !(raw ==~ /^\d+$/)) return 0
    try {
        return raw.toInteger()
    } catch (NumberFormatException ignored) {
        return 0
    }
}

def getCredentials(String publicKey = null, String secretKey = null, int accountIndex = -1) {
    // Priority 1: Function arguments
    if (publicKey && secretKey) {
        return [publicKey, secretKey]
    }

    // Priority 2: --account N => accounts.csv row N (bypasses env vars)
    if (accountIndex >= 0) {
        def searchPaths = [
            new File((System.getenv('HOME') ?: System.getProperty('user.home')), '.unsandbox/accounts.csv'),
            new File('accounts.csv')
        ]
        for (path in searchPaths) {
            def accts = loadAccountsFromCsv(path)
            if (accts && accountIndex < accts.size()) {
                return accts[accountIndex]
            }
        }
        throw new AuthenticationError("No account at index ${accountIndex} in accounts.csv")
    }

    // Priority 3: Environment variables
    def envPk = System.getenv('UNSANDBOX_PUBLIC_KEY')
    def envSk = System.getenv('UNSANDBOX_SECRET_KEY')
    if (envPk && envSk) {
        return [envPk, envSk]
    }

    // Priority 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
    def defaultIdx = parseEnvAccountIndex()
    def searchPaths = [
        new File((System.getenv('HOME') ?: System.getProperty('user.home')), '.unsandbox/accounts.csv'),
        new File('accounts.csv')
    ]
    for (path in searchPaths) {
        def accts = loadAccountsFromCsv(path)
        if (accts && defaultIdx < accts.size()) {
            return accts[defaultIdx]
        }
    }

    throw new AuthenticationError(
        "No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY, " +
        "or create ~/.unsandbox/accounts.csv, or pass credentials to function."
    )
}

// Legacy compatibility - now delegates to getCredentials for proper priority
def getApiKeys(argsKey, int accountIndex = -1) {
    try {
        return getCredentials(argsKey ?: null, null, accountIndex)
    } catch (AuthenticationError e) {
        System.err.println("${RED}Error: ${e.message}${RESET}")
        System.exit(1)
    }
}

// ============================================================================
// HTTP Client
// ============================================================================

/**
 * Create a private (0700 on POSIX) temp directory for request scratch files.
 * Everything a curl call needs on disk (body, -K header config, response,
 * header dump) lives here so no other local user can read or race it.
 */
java.nio.file.Path createPrivateTempDir(String prefix) {
    try {
        return java.nio.file.Files.createTempDirectory(prefix,
            java.nio.file.attribute.PosixFilePermissions.asFileAttribute(
                java.nio.file.attribute.PosixFilePermissions.fromString('rwx------')))
    } catch (UnsupportedOperationException e) {
        // Non-POSIX filesystem (Windows): per-user temp dir, random + exclusive name
        return java.nio.file.Files.createTempDirectory(prefix)
    }
}

/** Create an empty file named name inside dir with mode 0600 (exclusive create, before any write). */
File createPrivateFile(java.nio.file.Path dir, String name) {
    def p = dir.resolve(name)
    try {
        java.nio.file.Files.createFile(p,
            java.nio.file.attribute.PosixFilePermissions.asFileAttribute(
                java.nio.file.attribute.PosixFilePermissions.fromString('rw-------')))
    } catch (UnsupportedOperationException e) {
        java.nio.file.Files.createFile(p)
    }
    return p.toFile()
}

/** Remove a private temp dir created by createPrivateTempDir and its (flat) contents. Never throws. */
void deletePrivateTempDir(java.nio.file.Path dir) {
    if (dir == null) return
    try {
        dir.toFile().listFiles()?.each { f ->
            try { java.nio.file.Files.deleteIfExists(f.toPath()) } catch (Exception ignored) { }
        }
        java.nio.file.Files.deleteIfExists(dir)
    } catch (Exception ignored) { }
}

/**
 * Quote a value for a curl -K config file: drop CR/LF and every other control
 * character (< 0x20 and 0x7f) so a value can never start a new config line,
 * then escape backslash and double quote.
 */
String cfgQuote(String v) {
    def sb = new StringBuilder('"')
    for (char c : (v ?: '').toCharArray()) {
        int code = (int) c
        if (code < 0x20 || code == 0x7f) continue
        if (code == 0x5c || code == 0x22) sb.append('\\')
        sb.append(c)
    }
    return sb.append('"').toString()
}

/**
 * Write auth (and optional extra) headers into a 0600 curl -K config file in dir.
 * Authorization / X-Timestamp / X-Signature never appear on curl's argv, where
 * any local user could read them via ps or /proc.
 */
File writeCurlAuthConfig(java.nio.file.Path dir, String method, String endpoint, String body,
                         String publicKey, String secretKey, List<String> extraHeaders = []) {
    def headers = ["Authorization: Bearer ${publicKey}".toString()]
    if (secretKey) {
        def timestamp = (System.currentTimeMillis() / 1000) as long
        def signature = signRequest(secretKey, timestamp, method, endpoint, body ?: '')
        headers << "X-Timestamp: ${timestamp}".toString()
        headers << "X-Signature: ${signature}".toString()
    }
    headers.addAll(extraHeaders)
    def cfg = createPrivateFile(dir, 'curl.cfg')
    cfg.setText(headers.collect { 'header = ' + cfgQuote(it) }.join('\n') + '\n', 'UTF-8')
    return cfg
}

/**
 * Make authenticated API request with HMAC signature.
 *
 * @param endpoint API endpoint path
 * @param method HTTP method
 * @param data Request body data (will be JSON-encoded if Map)
 * @param publicKey API public key
 * @param secretKey API secret key
 * @param timeout Request timeout in seconds
 * @param contentType Content-Type header
 * @return Parsed JSON response as Map
 * @throws APIError on request failure
 */
def apiRequest(String endpoint, String method, data, String publicKey, String secretKey,
               int timeout = DEFAULT_TIMEOUT, String contentType = 'application/json') {
    def tmpDir = createPrivateTempDir('un_req_')
    try {
        def tempFile = createPrivateFile(tmpDir, 'request.json')
        def bodyFile = createPrivateFile(tmpDir, 'body.txt')
        def headerFile = createPrivateFile(tmpDir, 'headers.txt')
        def body = ""
        boolean hasBody = (data instanceof Map) || (data != null && !data.toString().isEmpty())
        if (hasBody) {
            body = data instanceof Map ? JsonOutput.toJson(data) : data.toString()
            tempFile.setText(body, 'UTF-8')
        }

        def authCfg = writeCurlAuthConfig(tmpDir, method, endpoint, body, publicKey, secretKey)

        // No -L: curl never follows redirects, so HMAC headers never leak cross-origin
        def curlCmd = ['curl', '-s', '--connect-timeout', '30', '--max-time', '120', '-X', method, "${API_BASE}${endpoint}",
                       '-H', "Content-Type: ${contentType}",
                       '-K', authCfg.absolutePath,
                       '-w', '%{http_code}',
                       '-o', bodyFile.absolutePath,
                       '-D', headerFile.absolutePath]

        if (hasBody) {
            curlCmd += ['--data-binary', "@${tempFile.absolutePath}"]
        }

        def proc = curlCmd.execute()
        def statusOutput = proc.text.trim()
        proc.waitFor()

        if (proc.exitValue() != 0) {
            throw new APIError("curl failed with exit code ${proc.exitValue()}")
        }

        def output = bodyFile.exists() ? bodyFile.getText('UTF-8') : ''
        int httpCode = 0
        try {
            httpCode = statusOutput.toInteger()
        } catch (Exception e) {
            // Failed to parse status code
        }

        // Check for timestamp authentication errors
        if (httpCode == 401 && output.toLowerCase().contains('timestamp')) {
            throw new AuthenticationError(
                "Request timestamp expired. Your system clock may be out of sync. " +
                "Run: sudo ntpdate -s time.nist.gov"
            )
        }

        if (httpCode < 200 || httpCode >= 300) {
            throw APIError.fromResponse(httpCode, output, retryAfterHeader(headerFile))
        }

        try {
            return new JsonSlurper().parseText(output)
        } catch (Exception e) {
            return [raw: output]
        }
    } finally {
        deletePrivateTempDir(tmpDir)
    }
}

/** Last Retry-After value in a curl -D header dump, or null. */
String retryAfterHeader(File headerFile) {
    if (!headerFile?.exists()) return null
    String value = null
    headerFile.getText('UTF-8').eachLine { line ->
        def idx = line.indexOf(':')
        if (idx > 0 && line.substring(0, idx).trim().equalsIgnoreCase('Retry-After')) {
            value = line.substring(idx + 1).trim()
        }
    }
    return value
}

def apiRequestPatch(endpoint, data, publicKey, secretKey) {
    return apiRequest(endpoint, 'PATCH', data, publicKey, secretKey)
}

/**
 * Exception for 428 Sudo Challenge requiring OTP confirmation.
 */
class SudoChallengeError extends UnsandboxError {
    String challengeId
    String responseBody

    SudoChallengeError(String challengeId, String responseBody) {
        super("Sudo challenge required")
        this.challengeId = challengeId
        this.responseBody = responseBody
    }
}

/**
 * Make API request for destructive operations with 428 handling.
 * Uses curl with -w to capture HTTP status code.
 */
def apiRequestDestructive(String endpoint, String method, data, String publicKey, String secretKey) {
    def tmpDir = createPrivateTempDir('un_req_')
    try {
        def tempFile = createPrivateFile(tmpDir, 'request.json')
        def statusFile = createPrivateFile(tmpDir, 'status.txt')
        def body = ""
        if (data) {
            body = data instanceof Map ? JsonOutput.toJson(data) : data.toString()
            tempFile.setText(body, 'UTF-8')
        }

        def authCfg = writeCurlAuthConfig(tmpDir, method, endpoint, body, publicKey, secretKey)

        def curlCmd = ['curl', '-s', '--connect-timeout', '30', '--max-time', '120', '-X', method, "${API_BASE}${endpoint}",
                       '-H', "Content-Type: application/json",
                       '-K', authCfg.absolutePath,
                       '-w', '\\n%{http_code}',
                       '-o', statusFile.absolutePath]

        if (data) {
            curlCmd += ['--data-binary', "@${tempFile.absolutePath}"]
        }

        def proc = curlCmd.execute()
        def statusOutput = proc.text.trim()
        proc.waitFor()

        def responseBody = statusFile.exists() ? statusFile.text : ""
        def httpCode = 0
        try {
            httpCode = statusOutput.toInteger()
        } catch (Exception e) {
            // Failed to parse status code
        }

        if (httpCode == 428) {
            // Extract challenge_id from response
            def challengeId = null
            try {
                def parsed = new JsonSlurper().parseText(responseBody)
                challengeId = parsed?.challenge_id
            } catch (Exception e) {
                // Ignore parse errors
            }
            throw new SudoChallengeError(challengeId, responseBody)
        }

        if (httpCode < 200 || httpCode >= 300) {
            throw APIError.fromResponse(httpCode, responseBody)
        }

        try {
            return new JsonSlurper().parseText(responseBody)
        } catch (Exception e) {
            return [raw: responseBody]
        }
    } finally {
        deletePrivateTempDir(tmpDir)
    }
}

/**
 * Make API request with sudo OTP headers.
 */
def apiRequestWithSudo(String endpoint, String method, data, String publicKey, String secretKey, String otp, String challengeId) {
    def tmpDir = createPrivateTempDir('un_req_')
    try {
        def tempFile = createPrivateFile(tmpDir, 'request.json')
        def statusFile = createPrivateFile(tmpDir, 'status.txt')
        def body = ""
        if (data) {
            body = data instanceof Map ? JsonOutput.toJson(data) : data.toString()
            tempFile.setText(body, 'UTF-8')
        }

        // Auth and sudo headers travel in a private (0600 on POSIX) curl -K
        // config file, never on curl's argv where any local user could read them via ps.
        def sudoHeaders = ["X-Sudo-OTP: ${otp}".toString()]
        if (challengeId) {
            sudoHeaders << "X-Sudo-Challenge: ${challengeId}".toString()
        }
        def authCfg = writeCurlAuthConfig(tmpDir, method, endpoint, body, publicKey, secretKey, sudoHeaders)

        def curlCmd = ['curl', '-s', '--connect-timeout', '30', '--max-time', '120', '-X', method, "${API_BASE}${endpoint}",
                       '-H', "Content-Type: application/json",
                       '-K', authCfg.absolutePath,
                       '-w', '\\n%{http_code}',
                       '-o', statusFile.absolutePath]

        if (data) {
            curlCmd += ['--data-binary', "@${tempFile.absolutePath}"]
        }

        def proc = curlCmd.execute()
        def statusOutput = proc.text.trim()
        proc.waitFor()

        def responseBody = statusFile.exists() ? statusFile.text : ""
        def httpCode = 0
        try {
            httpCode = statusOutput.toInteger()
        } catch (Exception e) {
            // Failed to parse status code
        }

        if (httpCode < 200 || httpCode >= 300) {
            throw APIError.fromResponse(httpCode, responseBody)
        }

        try {
            return new JsonSlurper().parseText(responseBody)
        } catch (Exception e) {
            return [raw: responseBody]
        }
    } finally {
        deletePrivateTempDir(tmpDir)
    }
}

/**
 * Handle sudo challenge by prompting for OTP and retrying.
 */
def handleSudoChallenge(String challengeId, String method, String endpoint, data, String publicKey, String secretKey) {
    // Never read an OTP from piped stdin: refuse rather than hang or
    // consume script input as the code.
    if (!stdinIsTerminal()) {
        def msg = 'sudo OTP required but stdin is not a terminal; re-run interactively'
        System.err.println("Error: ${msg}")
        throw new RuntimeException(msg)
    }
    System.err.println("${YELLOW}Confirmation required. Check your email for a one-time code.${RESET}")
    System.err.print("Enter OTP: ")
    System.err.flush()

    def reader = new BufferedReader(new InputStreamReader(System.in))
    def otp = reader.readLine()?.trim()

    if (!otp) {
        throw new RuntimeException("Operation cancelled - no OTP provided")
    }

    return apiRequestWithSudo(endpoint, method, data, publicKey, secretKey, otp, challengeId)
}

/**
 * Execute a destructive operation with 428 sudo challenge handling.
 */
def executeDestructive(String endpoint, String method, data, String publicKey, String secretKey) {
    try {
        return apiRequestDestructive(endpoint, method, data, publicKey, secretKey)
    } catch (SudoChallengeError e) {
        return handleSudoChallenge(e.challengeId, method, endpoint, data, publicKey, secretKey)
    }
}

def apiRequestText(endpoint, method, body, publicKey, secretKey) {
    // .env content is secret: keep it in a 0700 dir, in a file created 0600
    // before any byte is written; the whole dir is removed in finally.
    def tmpDir = createPrivateTempDir('un_env_')
    try {
        def tempFile = createPrivateFile(tmpDir, 'env.txt')
        if (body) {
            tempFile.setText(body, 'UTF-8')
        }

        def authCfg = writeCurlAuthConfig(tmpDir, method as String, endpoint as String,
                                          (body ?: '') as String, publicKey as String, secretKey as String)

        def curlCmd = ['curl', '-s', '--connect-timeout', '30', '--max-time', '120', '-X', method, "${API_BASE}${endpoint}",
                       '-H', 'Content-Type: text/plain',
                       '-K', authCfg.absolutePath]

        if (body) {
            curlCmd += ['--data-binary', "@${tempFile.absolutePath}"]
        }

        def proc = curlCmd.execute()
        def output = proc.text
        proc.waitFor()

        return proc.exitValue() == 0
    } finally {
        deletePrivateTempDir(tmpDir)
    }
}

// ============================================================================
// Core Library Functions
// ============================================================================

/**
 * Execute code synchronously and return results.
 *
 * @param language Programming language (python, javascript, go, rust, etc.)
 * @param code Source code to execute
 * @param options Optional parameters:
 *   <ul>
 *     <li>env: Map of environment variables</li>
 *     <li>inputFiles: List of [filename: "...", content: "..."] or [filename: "...", contentBase64: "..."]</li>
 *     <li>networkMode: "zerotrust" (no network) or "semitrusted" (internet access)</li>
 *     <li>ttl: Execution timeout in seconds (1-900, default 60)</li>
 *     <li>vcpu: Virtual CPUs (1-8, default 1)</li>
 *     <li>returnArtifact: Return compiled binary</li>
 *     <li>returnWasmArtifact: Compile to WebAssembly</li>
 *     <li>publicKey: API public key</li>
 *     <li>secretKey: API secret key</li>
 *   </ul>
 * @return Map with keys: success, stdout, stderr, exit_code, language, job_id, total_time_ms, network_mode, artifacts
 * @throws AuthenticationError Invalid or missing credentials
 * @throws ExecutionError Code execution failed
 * @throws APIError API request failed
 *
 * <pre>{@code
 * def result = un.execute("python", 'print("Hello World")')
 * println result.stdout  // "Hello World\n"
 * }</pre>
 */
/**
 * Validate a target OS name case-insensitively.
 *
 * @param value "linux" or "freebsd" in any case, or null when not given
 * @return the lowercase name, or null (field omitted, API default linux)
 * @throws IllegalArgumentException for any other value, including ""
 */
def normalizeOs(value) {
    if (value == null) return null
    def os = value.toString().toLowerCase()
    if (os == 'linux' || os == 'freebsd') return os
    throw new IllegalArgumentException("invalid os '${value}' (expected linux or freebsd)")
}

/**
 * Validate a resource ID before interpolating it into a URL path segment.
 *
 * @param id the ID to check
 * @param label human-readable name used in the error message
 * @return the id unchanged when valid
 * @throws IllegalArgumentException when null/empty, longer than 256 chars,
 *         containing "..", or containing any char outside [A-Za-z0-9._-]
 */
String pathId(id, String label = 'resource ID') {
    def s = id == null ? '' : id.toString()
    if (s.isEmpty() || s.length() > 256 || s.contains('..') || !(s ==~ /[A-Za-z0-9._-]+/)) {
        throw new IllegalArgumentException("invalid ${label} (expected 1-256 chars of [A-Za-z0-9._-], no '..')")
    }
    return s
}

/**
 * Parse and validate a comma-separated list of ports in 1..65535.
 *
 * @param raw comma-separated string of ASCII-digit port numbers
 * @return non-empty list of validated integer ports
 * @throws IllegalArgumentException if empty or any token is not an integer in 1..65535
 */
List<Integer> parsePorts(String raw) {
    if (raw == null || raw.trim().isEmpty()) {
        throw new IllegalArgumentException("invalid ports list '${raw ?: ''}' (expected comma-separated integers in 1..65535)")
    }
    List<Integer> result = []
    for (String part : raw.split(',', -1)) {
        String token = part.trim()
        if (!(token ==~ /^[0-9]+$/)) {
            throw new IllegalArgumentException("invalid port '${token}' (expected integer in 1..65535)")
        }
        int port
        try {
            port = Integer.parseInt(token)
        } catch (NumberFormatException e) {
            throw new IllegalArgumentException("invalid port '${token}' (expected integer in 1..65535)")
        }
        if (port < 1 || port > 65535) {
            throw new IllegalArgumentException("invalid port '${token}' (expected integer in 1..65535)")
        }
        result.add(port)
    }
    return result
}

def execute(String language, String code, Map options = [:]) {
    def targetOs = normalizeOs(options.os)
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )

    def payload = [
        language: language,
        code: code,
        network_mode: options.networkMode ?: 'zerotrust',
        ttl: options.ttl ?: DEFAULT_TTL,
        vcpu: options.vcpu ?: 1
    ]
    if (targetOs) payload.os = targetOs

    if (options.env) {
        payload.env = options.env
    }

    if (options.inputFiles) {
        payload.input_files = options.inputFiles.collect { f ->
            if ((f.containsKey('contentBase64') && f.contentBase64 != null) || (f.containsKey('content_base64') && f.content_base64 != null)) {
                return [filename: f.filename, content: (f.containsKey('contentBase64') && f.contentBase64 != null) ? f.contentBase64 : f.content_base64]
            } else if (f.containsKey('content') && f.content != null) {
                return [filename: f.filename, content: f.content.bytes.encodeBase64().toString()]
            }
            return f
        }
    }

    if (options.returnArtifact) payload.return_artifact = true
    if (options.returnWasmArtifact) payload.return_wasm_artifact = true

    def result = apiRequest('/execute', 'POST', payload, publicKey, secretKey)
    // HTTP 202 answers with only a job_id: poll GET /jobs/:id until terminal
    if (result instanceof Map && !result.containsKey('stdout') && result.job_id) {
        return wait(result.job_id.toString(), options + [publicKey: publicKey, secretKey: secretKey])
    }
    return result
}

/**
 * Execute code asynchronously. Returns immediately with job_id for polling.
 *
 * @param language Programming language
 * @param code Source code to execute
 * @param options Same options as execute()
 * @return Map with keys: job_id, status ("pending")
 *
 * <pre>{@code
 * def job = un.executeAsync("python", longRunningCode)
 * println "Job submitted: ${job.job_id}"
 * def result = un.wait(job.job_id)
 * }</pre>
 */
def executeAsync(String language, String code, Map options = [:]) {
    def targetOs = normalizeOs(options.os)
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )

    def payload = [
        language: language,
        code: code,
        network_mode: options.networkMode ?: 'zerotrust',
        ttl: options.ttl ?: DEFAULT_TTL,
        vcpu: options.vcpu ?: 1
    ]
    if (targetOs) payload.os = targetOs

    if (options.env) payload.env = options.env
    if (options.inputFiles) {
        payload.input_files = options.inputFiles.collect { f ->
            if ((f.containsKey('contentBase64') && f.contentBase64 != null) || (f.containsKey('content_base64') && f.content_base64 != null)) {
                return [filename: f.filename, content: (f.containsKey('contentBase64') && f.contentBase64 != null) ? f.contentBase64 : f.content_base64]
            } else if (f.containsKey('content') && f.content != null) {
                return [filename: f.filename, content: f.content.bytes.encodeBase64().toString()]
            }
            return f
        }
    }
    if (options.returnArtifact) payload.return_artifact = true
    if (options.returnWasmArtifact) payload.return_wasm_artifact = true

    return apiRequest('/execute/async', 'POST', payload, publicKey, secretKey)
}

/**
 * Execute code with automatic language detection from shebang.
 *
 * @param code Source code with shebang (e.g., #!/usr/bin/env python3)
 * @param options Optional parameters (env, networkMode, ttl, publicKey, secretKey)
 * @return Map with keys: success, stdout, stderr, exit_code, detected_language, ...
 *
 * <pre>{@code
 * def code = '''#!/usr/bin/env python3
 * print("Auto-detected!")
 * '''
 * def result = un.run(code)
 * println result.detected_language  // "python"
 * }</pre>
 */
def run(String code, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )

    def ttl = options.ttl ?: DEFAULT_TTL
    def networkMode = options.networkMode ?: 'zerotrust'
    def endpoint = "/run?ttl=${ttl}&network_mode=${networkMode}"

    if (options.env) {
        endpoint += "&env=${URLEncoder.encode(JsonOutput.toJson(options.env), 'UTF-8').replace('+', '%20')}"
    }

    return apiRequest(endpoint, 'POST', code, publicKey, secretKey, DEFAULT_TIMEOUT, 'text/plain')
}

/**
 * Execute code asynchronously with automatic language detection.
 *
 * @param code Source code with shebang
 * @param options Optional parameters
 * @return Map with keys: job_id, detected_language, status ("pending")
 */
def runAsync(String code, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )

    def ttl = options.ttl ?: DEFAULT_TTL
    def networkMode = options.networkMode ?: 'zerotrust'
    def endpoint = "/run/async?ttl=${ttl}&network_mode=${networkMode}"

    if (options.env) {
        endpoint += "&env=${URLEncoder.encode(JsonOutput.toJson(options.env), 'UTF-8').replace('+', '%20')}"
    }

    return apiRequest(endpoint, 'POST', code, publicKey, secretKey, DEFAULT_TIMEOUT, 'text/plain')
}

// ============================================================================
// Job Management
// ============================================================================

/**
 * Get job status and results.
 *
 * @param jobId Job ID from executeAsync or runAsync
 * @param options Optional parameters (publicKey, secretKey)
 * @return Map with keys: job_id, status, result (if completed), timestamps
 *
 * <p>Status values: pending, running, completed, failed, timeout, cancelled</p>
 */
def getJob(String jobId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/jobs/${pathId(jobId, 'job ID')}", 'GET', null, publicKey, secretKey)
}

/**
 * First non-empty value among keys of an API response map (e.g. ['session_id', 'id']), or null.
 */
def firstId(result, List keys) {
    if (!(result instanceof Map)) return null
    for (k in keys) {
        def v = result[k]
        if (v != null && v.toString()) return v.toString()
    }
    return null
}

/**
 * POST /services/:id/execute may answer 202 with only a job_id; poll
 * GET /jobs/:job_id until a terminal status before reading stdout/stderr.
 */
def awaitServiceExecJob(result, String publicKey, String secretKey, int maxPolls = 600) {
    if (!(result instanceof Map)) return result
    def initialStatus = (result.status ?: '').toString()
    if (result.containsKey('stdout') && result.stdout != null && !(initialStatus in ['pending', 'running', 'queued'])) return result
    def jobId = firstId(result, ['job_id'])
    if (!jobId) return result
    def path = "/jobs/${pathId(jobId, 'job ID')}"
    def terminalStates = ['completed', 'failed', 'timeout', 'cancelled'] as Set
    long deadline = System.nanoTime() + 600L * 1000000000L
    for (int i = 0; i < maxPolls; i++) {
        if (System.nanoTime() > deadline) break
        Thread.sleep(POLL_DELAYS[Math.min(i, POLL_DELAYS.size() - 1)])
        def job = apiRequest(path, 'GET', null, publicKey, secretKey)
        if ((job?.status ?: '') in terminalStates) {
            // Merge a nested "result" object up to top level when "stdout" is absent,
            // keeping top-level status/job_id authoritative
            if (job instanceof Map && !job.containsKey('stdout') && job.result instanceof Map) {
                def merged = job + job.result
                merged.status = job.status
                if (job.containsKey('job_id')) merged.job_id = job.job_id
                job = merged
            }
            return job
        }
    }
    throw new TimeoutError("Timed out waiting for service execute job ${jobId}")
}

/**
 * Wait for job completion with exponential backoff polling.
 *
 * @param jobId Job ID from executeAsync or runAsync
 * @param options Optional parameters:
 *   <ul>
 *     <li>maxPolls: Maximum number of poll attempts (default 100)</li>
 *     <li>publicKey: API public key</li>
 *     <li>secretKey: API secret key</li>
 *   </ul>
 * @return Final job result Map
 * @throws TimeoutError Max polls exceeded
 * @throws ExecutionError Job failed
 *
 * <pre>{@code
 * def job = un.executeAsync("python", code)
 * def result = un.wait(job.job_id)
 * println result.stdout
 * }</pre>
 */
def wait(String jobId, Map options = [:]) {
    def maxPolls = options.maxPolls ?: 100
    def terminalStates = ['completed', 'failed', 'timeout', 'cancelled'] as Set

    for (int i = 0; i < maxPolls; i++) {
        // Exponential backoff delay
        def delayIdx = Math.min(i, POLL_DELAYS.size() - 1)
        Thread.sleep(POLL_DELAYS[delayIdx])

        def result = null
        for (int rl = 0; ; rl++) {
            try {
                result = getJob(jobId, options)
                break
            } catch (APIError e) {
                if (!e.isRateLimited() || rl >= MAX_RATE_LIMIT_RETRIES) throw e
                Thread.sleep(rateLimitDelayMs(e, rl))
            }
        }
        def status = result.status ?: ''

        if (status in terminalStates) {
            // Merge a nested "result" object up to top level when "stdout" is absent
            if (result instanceof Map && !result.containsKey('stdout') && result.result instanceof Map) {
                result = result + result.result
            }
            if (status == 'failed') {
                throw new ExecutionError(
                    "Job failed: ${result.error ?: 'Unknown error'}",
                    result.exit_code,
                    result.stderr
                )
            }
            if (status == 'timeout') {
                throw new TimeoutError("Job timed out: ${jobId}")
            }
            return result
        }
    }

    throw new TimeoutError("Max polls (${maxPolls}) exceeded for job ${jobId}")
}

/**
 * Cancel a running job.
 *
 * @param jobId Job ID to cancel
 * @param options Optional parameters (publicKey, secretKey)
 * @return Partial output and artifacts collected before cancellation
 */
def cancelJob(String jobId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/jobs/${pathId(jobId, 'job ID')}", 'DELETE', null, publicKey, secretKey)
}

/**
 * List all active jobs for this API key.
 *
 * @param options Optional parameters (publicKey, secretKey)
 * @return List of job summary Maps with keys: job_id, language, status, submitted_at
 */
def listJobs(Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def result = apiRequest('/jobs', 'GET', null, publicKey, secretKey)
    if (result instanceof List) return result
    return (result instanceof Map ? result.jobs : null) ?: []
}

// ============================================================================
// Utility Functions
// ============================================================================

/** Cache max age for languages (1 hour in milliseconds) */
@groovy.transform.Field def LANGUAGES_CACHE_MAX_AGE = 3600000

/**
 * Get list of supported programming languages.
 *
 * <p>Results are cached in ~/.unsandbox/languages.json for 1 hour.</p>
 *
 * @param options Optional parameters:
 *   <ul>
 *     <li>forceRefresh: Bypass cache and fetch fresh data</li>
 *     <li>publicKey: API public key</li>
 *     <li>secretKey: API secret key</li>
 *   </ul>
 * @return Map with keys: languages (list), count, aliases (map)
 */
def languages(Map options = [:]) {
    def cachePath = new File((System.getenv('HOME') ?: System.getProperty('user.home')), '.unsandbox/languages.json')

    def cacheNio = cachePath.toPath()

    // Check cache unless force refresh. Only a regular file is trusted: a
    // symlink (planted or dangling) is never followed for read.
    if (!options.forceRefresh && !java.nio.file.Files.isSymbolicLink(cacheNio) &&
            java.nio.file.Files.isRegularFile(cacheNio, java.nio.file.LinkOption.NOFOLLOW_LINKS)) {
        try {
            def cacheAge = System.currentTimeMillis() -
                java.nio.file.Files.getLastModifiedTime(cacheNio, java.nio.file.LinkOption.NOFOLLOW_LINKS).toMillis()
            if (cacheAge < LANGUAGES_CACHE_MAX_AGE) {
                return new JsonSlurper().parseText(new String(java.nio.file.Files.readAllBytes(cacheNio), 'UTF-8'))
            }
        } catch (Exception e) {
            // Cache read failed, fetch from API
        }
    }

    // Fetch from API
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def result = apiRequest('/languages', 'GET', null, publicKey, secretKey)

    // Save to cache: writePrivateAtomic refuses a symlink target and writes
    // a 0600 temp file that is atomically renamed into place.
    try {
        cachePath.parentFile.mkdirs()
        writePrivateAtomic(cachePath, JsonOutput.toJson(result))
    } catch (Exception e) {
        // Cache write failed, continue anyway
    }

    return result
}

// ============================================================================
// Utility Functions
// ============================================================================

/**
 * Get SDK version string.
 */
def version() {
    return "4.4.0"
}

/**
 * Check API health status.
 */
def healthCheck() {
    try {
        def url = new URL("${API_BASE}/health")
        def connection = url.openConnection() as java.net.HttpURLConnection
        connection.instanceFollowRedirects = false
        connection.requestMethod = "GET"
        connection.connectTimeout = 5000
        connection.readTimeout = 5000
        return connection.responseCode == 200
    } catch (Exception e) {
        return false
    }
}

/**
 * Generate HMAC-SHA256 signature.
 */
def hmacSign(String secretKey, String message) {
    def mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(secretKey.getBytes("UTF-8"), "HmacSHA256"))
    return mac.doFinal(message.getBytes("UTF-8")).encodeHex().toString()
}

// ============================================================================
// Session Functions
// ============================================================================

/**
 * List all sessions.
 */
def sessionList(Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def result = apiRequest('/sessions', 'GET', null, publicKey, secretKey)
    return result.sessions ?: []
}

/**
 * Get session details.
 */
def sessionGet(String sessionId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/sessions/${pathId(sessionId, 'session ID')}", 'GET', null, publicKey, secretKey)
}

/**
 * Create a new session.
 */
def sessionCreate(Map options = [:]) {
    def targetOs = normalizeOs(options.os)
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = [
        network_mode: options.networkMode ?: 'zerotrust',
        shell: options.shell ?: 'bash'
    ]
    if (options.vcpu) payload.vcpu = options.vcpu
    if (targetOs) payload.os = targetOs
    if (options.multiplexer) payload.multiplexer = options.multiplexer
    return apiRequest('/sessions', 'POST', payload, publicKey, secretKey)
}

/**
 * Destroy a session.
 */
def sessionDestroy(String sessionId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/sessions/${pathId(sessionId, 'session ID')}", 'DELETE', null, publicKey, secretKey)
}

/**
 * Freeze a session.
 */
def sessionFreeze(String sessionId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/sessions/${pathId(sessionId, 'session ID')}/freeze", 'POST', null, publicKey, secretKey)
}

/**
 * Unfreeze a session.
 */
def sessionUnfreeze(String sessionId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/sessions/${pathId(sessionId, 'session ID')}/unfreeze", 'POST', null, publicKey, secretKey)
}

/**
 * Boost a session.
 */
def sessionBoost(String sessionId, int vcpu = 2, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/sessions/${pathId(sessionId, 'session ID')}/boost", 'POST', [vcpu: vcpu], publicKey, secretKey)
}

/**
 * Unboost a session.
 */
def sessionUnboost(String sessionId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/sessions/${pathId(sessionId, 'session ID')}/unboost", 'POST', null, publicKey, secretKey)
}

/**
 * Execute command in a session.
 */
def sessionExecute(String sessionId, String command, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def result = apiRequest("/sessions/${pathId(sessionId, 'session ID')}/execute", 'POST', [language: 'bash', code: command], publicKey, secretKey)
    return awaitServiceExecJob(result, publicKey, secretKey)
}

// ============================================================================
// Service Functions
// ============================================================================

/**
 * List all services.
 */
def serviceList(Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def result = apiRequest('/services', 'GET', null, publicKey, secretKey)
    return result.services ?: []
}

/**
 * Get service details.
 */
def serviceGet(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}", 'GET', null, publicKey, secretKey)
}

/**
 * Create a new service.
 */
def serviceCreate(String name, Map options = [:]) {
    def targetOs = normalizeOs(options.os)
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = [name: name]
    if (targetOs) payload.os = targetOs
    if (options.ports != null) payload.ports = parsePorts(options.ports.toString())
    if (options.domains) {
        def domainList = (options.domains instanceof Collection ? options.domains : options.domains.toString().split(','))
            .collect { it.toString().trim() }.findAll { it }
        if (domainList) payload.custom_domains = domainList
    }
    if (options.bootstrap) payload.bootstrap = options.bootstrap
    if (options.networkMode) payload.network_mode = options.networkMode
    if (options.unfreezeOnDemand) payload.unfreeze_on_demand = true
    def result = apiRequest('/services', 'POST', payload, publicKey, secretKey)
    return firstId(result, ['service_id', 'id'])
}

/**
 * Destroy a service.
 */
def serviceDestroy(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/services/${pathId(serviceId, 'service ID')}", 'DELETE', null, publicKey, secretKey)
}

/**
 * Freeze a service.
 */
def serviceFreeze(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/freeze", 'POST', null, publicKey, secretKey)
}

/**
 * Unfreeze a service.
 */
def serviceUnfreeze(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/unfreeze", 'POST', null, publicKey, secretKey)
}

/**
 * Lock a service.
 */
def serviceLock(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/lock", 'POST', null, publicKey, secretKey)
}

/**
 * Unlock a service.
 */
def serviceUnlock(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/services/${pathId(serviceId, 'service ID')}/unlock", 'POST', null, publicKey, secretKey)
}

/**
 * Set unfreeze on demand for a service.
 */
def serviceSetUnfreezeOnDemand(String serviceId, boolean enabled, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequestPatch("/services/${pathId(serviceId, 'service ID')}", [unfreeze_on_demand: enabled], publicKey, secretKey)
}

/**
 * Set show freeze page for a service.
 */
def serviceSetShowFreezePage(String serviceId, boolean enabled, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequestPatch("/services/${pathId(serviceId, 'service ID')}", [show_freeze_page: enabled], publicKey, secretKey)
}

/**
 * Redeploy a service.
 */
def serviceRedeploy(String serviceId, String bootstrap = null, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = bootstrap ? [bootstrap: bootstrap] : [:]
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/redeploy", 'POST', payload, publicKey, secretKey)
}

/**
 * Get service logs.
 */
def serviceLogs(String serviceId, boolean allLogs = false, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def path = allLogs ? "/services/${pathId(serviceId, 'service ID')}/logs?all=true" : "/services/${pathId(serviceId, 'service ID')}/logs"
    def result = apiRequest(path, 'GET', null, publicKey, secretKey)
    return result.log ?: result.logs
}

/**
 * Execute command in a service.
 */
def serviceExecute(String serviceId, String command, int timeoutMs = 0, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = [command: command]
    if (timeoutMs > 0) payload.timeout = timeoutMs
    def result = apiRequest("/services/${pathId(serviceId, 'service ID')}/execute", 'POST', payload, publicKey, secretKey)
    return awaitServiceExecJob(result, publicKey, secretKey)
}

/**
 * Get service environment vault status.
 */
def serviceEnvGet(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/env", 'GET', null, publicKey, secretKey)
}

/**
 * Set service environment vault.
 */
def serviceEnvSet(String serviceId, String envContent, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequestText("/services/${pathId(serviceId, 'service ID')}/env", 'PUT', envContent, publicKey, secretKey)
}

/**
 * Delete service environment vault.
 */
def serviceEnvDelete(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/env", 'DELETE', null, publicKey, secretKey)
}

/**
 * Export service environment vault.
 */
def serviceEnvExport(String serviceId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/env/export", 'POST', [:], publicKey, secretKey)
}

/**
 * Resize a service.
 */
def serviceResize(String serviceId, int vcpu, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequestPatch("/services/${pathId(serviceId, 'service ID')}", [vcpu: vcpu], publicKey, secretKey)
}

/**
 * Fork a service into a new service (POST /services/{id}/fork).
 */
def serviceFork(String serviceId, Map options = [:]) {
    def sid = pathId(serviceId, 'service ID')
    def payload = [:]
    if (options.containsKey('name') && options.name != null && !options.name.toString().isEmpty()) {
        payload.name = options.name.toString()
    }
    if (options.containsKey('ports') && options.ports != null) {
        def rawPorts = options.ports
        if (rawPorts instanceof String) {
            if (!rawPorts.isEmpty()) {
                payload.ports = parsePorts(rawPorts)
            }
        } else if (rawPorts instanceof Collection) {
            List<Integer> parsed = []
            for (def item : rawPorts) {
                if (item instanceof Boolean) {
                    throw new IllegalArgumentException("invalid port '${item}' (expected integer in 1..65535)")
                }
                int port
                if (item instanceof Integer || item instanceof Long) {
                    port = ((Number) item).intValue()
                } else if (item instanceof String) {
                    String token = item.trim()
                    if (!(token ==~ /^[0-9]+$/)) {
                        throw new IllegalArgumentException("invalid port '${token}' (expected integer in 1..65535)")
                    }
                    port = Integer.parseInt(token)
                } else {
                    throw new IllegalArgumentException("invalid port '${item}' (expected integer in 1..65535)")
                }
                if (port < 1 || port > 65535) {
                    throw new IllegalArgumentException("invalid port '${port}' (expected integer in 1..65535)")
                }
                parsed.add(port)
            }
            if (!parsed.isEmpty()) {
                payload.ports = parsed
            }
        } else {
            throw new IllegalArgumentException("ports must be a comma-separated string or list of integers")
        }
    }
    if (options.containsKey('vcpu') && options.vcpu != null) {
        def v = options.vcpu
        if (v instanceof Boolean || !(v instanceof Integer || v instanceof Long)) {
            throw new IllegalArgumentException("vcpu must be an integer between 1 and 8")
        }
        int vi = ((Number) v).intValue()
        if (vi < 1 || vi > 8) {
            throw new IllegalArgumentException("vcpu must be an integer between 1 and 8")
        }
        payload.vcpu = vi
    }
    def net = options.containsKey('network_mode') ? options.network_mode : options.network
    if (net != null && !net.toString().isEmpty()) {
        if (!(net instanceof String) || !(net in ['zerotrust', 'semitrusted'])) {
            throw new IllegalArgumentException("network_mode must be zerotrust or semitrusted")
        }
        payload.network_mode = net
    }
    if (options.containsKey('start') && options.start != null) {
        if (!(options.start instanceof Boolean)) {
            throw new IllegalArgumentException("start must be a boolean")
        }
        payload.start = options.start
    }
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )
    return apiRequest("/services/${sid}/fork", 'POST', payload, publicKey, secretKey)
}

/**
 * Validate max_unattended is null or an integer in 1..100.
 */
def validateMaxUnattended(def maxUnattended) {
    if (maxUnattended == null) return null
    if (maxUnattended instanceof Boolean) {
        throw new IllegalArgumentException("max_unattended must be an integer between 1 and 100")
    }
    int parsed
    if (maxUnattended instanceof Integer || maxUnattended instanceof Long) {
        parsed = ((Number) maxUnattended).intValue()
    } else if (maxUnattended instanceof String) {
        String trimmed = maxUnattended.trim()
        if (!(trimmed ==~ /^[0-9]+$/)) {
            throw new IllegalArgumentException("max_unattended must be an integer between 1 and 100")
        }
        try {
            parsed = Integer.parseInt(trimmed)
        } catch (NumberFormatException e) {
            throw new IllegalArgumentException("max_unattended must be an integer between 1 and 100")
        }
    } else {
        throw new IllegalArgumentException("max_unattended must be an integer between 1 and 100")
    }
    if (parsed < 1 || parsed > 100) {
        throw new IllegalArgumentException("max_unattended must be an integer between 1 and 100")
    }
    return parsed
}

/**
 * Get a service's cron configuration and recent runs (GET /services/{id}/cron).
 */
def serviceCronGet(String serviceId, Map options = [:]) {
    def sid = pathId(serviceId, 'service ID')
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )
    return apiRequest("/services/${sid}/cron", 'GET', null, publicKey, secretKey)
}

/**
 * Replace a service's cron entries with one schedule + command (PUT /services/{id}/cron).
 */
def serviceCronSet(String serviceId, String schedule, String command, Map options = [:]) {
    def sid = pathId(serviceId, 'service ID')
    if (schedule == null || schedule.trim().isEmpty() || command == null || command.trim().isEmpty()) {
        throw new IllegalArgumentException("Schedule and command are required")
    }
    def rawMax = options.containsKey('max_unattended') ? options.max_unattended : options.maxUnattended
    def validatedMax = validateMaxUnattended(rawMax)
    def payload = [entries: [[schedule: schedule, command: command]]]
    if (validatedMax != null) {
        payload.max_unattended = validatedMax
    }
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )
    return apiRequest("/services/${sid}/cron", 'PUT', payload, publicKey, secretKey)
}

/**
 * Sync cron entries from /etc/crontabs/root in the service (PUT /services/{id}/cron).
 */
def serviceCronSync(String serviceId, Map options = [:]) {
    def sid = pathId(serviceId, 'service ID')
    def rawMax = options.containsKey('max_unattended') ? options.max_unattended : options.maxUnattended
    def validatedMax = validateMaxUnattended(rawMax)
    def payload = [sync_crontab: true]
    if (validatedMax != null) {
        payload.max_unattended = validatedMax
    }
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )
    return apiRequest("/services/${sid}/cron", 'PUT', payload, publicKey, secretKey)
}

/**
 * Remove all cron entries from a service (DELETE /services/{id}/cron).
 */
def serviceCronClear(String serviceId, Map options = [:]) {
    def sid = pathId(serviceId, 'service ID')
    def (publicKey, secretKey) = getCredentials(
        options.publicKey,
        options.secretKey,
        options.accountIndex != null ? options.accountIndex : -1
    )
    return apiRequest("/services/${sid}/cron", 'DELETE', null, publicKey, secretKey)
}

/**
 * Update a service's custom domains (PUT /services/{id}/domains).
 *
 * @param action "custom_domains" (replace), "add" (merge), or "remove" (subtract)
 */
def updateServiceDomains(String serviceId, List<String> domains, String action = 'custom_domains', Map options = [:]) {
    def key = (action == null || action.isEmpty()) ? 'custom_domains' : action
    if (!(key in ['custom_domains', 'add', 'remove'])) {
        throw new IllegalArgumentException("action must be custom_domains, add, or remove")
    }
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/services/${pathId(serviceId, 'service ID')}/domains", 'PUT', [(key): (domains ?: [])], publicKey, secretKey)
}

// ============================================================================
// Snapshot Functions
// ============================================================================

/**
 * List all snapshots.
 */
def snapshotList(Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def result = apiRequest('/snapshots', 'GET', null, publicKey, secretKey)
    return result.snapshots ?: []
}

/**
 * Get snapshot details.
 */
def snapshotGet(String snapshotId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/snapshots/${pathId(snapshotId, 'snapshot ID')}", 'GET', null, publicKey, secretKey)
}

/**
 * Create snapshot from session.
 */
def snapshotSession(String sessionId, String name = null, boolean hot = false, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def path = "/sessions/${pathId(sessionId, 'session ID')}/snapshot"
    def payload = [hot: hot]
    if (name) payload.name = name
    def result = apiRequest(path, 'POST', payload, publicKey, secretKey)
    return result.id ?: result.snapshot_id
}

/**
 * Create snapshot from service.
 */
def snapshotService(String serviceId, String name = null, boolean hot = false, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def path = "/services/${pathId(serviceId, 'service ID')}/snapshot"
    def payload = [hot: hot]
    if (name) payload.name = name
    def result = apiRequest(path, 'POST', payload, publicKey, secretKey)
    return result.id ?: result.snapshot_id
}

/**
 * Restore a snapshot.
 */
def snapshotRestore(String snapshotId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/snapshots/${pathId(snapshotId, 'snapshot ID')}/restore", 'POST', [:], publicKey, secretKey)
}

/**
 * Delete a snapshot.
 */
def snapshotDelete(String snapshotId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/snapshots/${pathId(snapshotId, 'snapshot ID')}", 'DELETE', null, publicKey, secretKey)
}

/**
 * Lock a snapshot.
 */
def snapshotLock(String snapshotId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/snapshots/${pathId(snapshotId, 'snapshot ID')}/lock", 'POST', null, publicKey, secretKey)
}

/**
 * Unlock a snapshot.
 */
def snapshotUnlock(String snapshotId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/snapshots/${pathId(snapshotId, 'snapshot ID')}/unlock", 'POST', null, publicKey, secretKey)
}

/**
 * Clone a snapshot.
 */
def snapshotClone(String snapshotId, String cloneType, String name = null, String ports = null, String shell = null, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = [type: cloneType]
    if (name) payload.name = name
    if (ports != null && !ports.isEmpty()) payload.ports = parsePorts(ports)
    if (shell) payload.shell = shell
    def result = apiRequest("/snapshots/${pathId(snapshotId, 'snapshot ID')}/clone", 'POST', payload, publicKey, secretKey)
    return result.session_id ?: result.service_id
}

// ============================================================================
// Image Functions
// ============================================================================

/**
 * List all images.
 */
def imageList(String filter = null, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def path = filter ? "/images/${pathId(filter, 'image filter')}" : '/images'
    def result = apiRequest(path, 'GET', null, publicKey, secretKey)
    return result.images ?: []
}

/**
 * Get image details.
 */
def imageGet(String imageId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/images/${pathId(imageId, 'image ID')}", 'GET', null, publicKey, secretKey)
}

/**
 * Publish an image.
 */
def imagePublish(String sourceType, String sourceId, String name = null, String description = null, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = [source_type: sourceType, source_id: sourceId]
    if (name) payload.name = name
    if (description) payload.description = description
    def result = apiRequest('/images', 'POST', payload, publicKey, secretKey)
    return firstId(result, ['job_id', 'id', 'image_id'])
}

/**
 * Delete an image.
 */
def imageDelete(String imageId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/images/${pathId(imageId, 'image ID')}", 'DELETE', null, publicKey, secretKey)
}

/**
 * Lock an image.
 */
def imageLock(String imageId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/images/${pathId(imageId, 'image ID')}/lock", 'POST', null, publicKey, secretKey)
}

/**
 * Unlock an image.
 */
def imageUnlock(String imageId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/images/${pathId(imageId, 'image ID')}/unlock", 'POST', null, publicKey, secretKey)
}

/**
 * Set image visibility.
 */
def imageSetVisibility(String imageId, String visibility, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/images/${pathId(imageId, 'image ID')}/visibility", 'POST', [visibility: visibility], publicKey, secretKey)
}

/**
 * Grant access to an image.
 */
def imageGrantAccess(String imageId, String trustedApiKey, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/images/${pathId(imageId, 'image ID')}/grant", 'POST', [api_key: trustedApiKey], publicKey, secretKey)
}

/**
 * Revoke access to an image.
 */
def imageRevokeAccess(String imageId, String trustedApiKey, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return apiRequest("/images/${pathId(imageId, 'image ID')}/revoke", 'POST', [api_key: trustedApiKey], publicKey, secretKey)
}

/**
 * List trusted keys for an image.
 */
def imageListTrusted(String imageId, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def result = apiRequest("/images/${pathId(imageId, 'image ID')}/trusted", 'GET', null, publicKey, secretKey)
    return result.trusted_keys ?: result.trusted ?: []
}

/**
 * Transfer image ownership.
 */
def imageTransfer(String imageId, String toApiKey, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    return executeDestructive("/images/${pathId(imageId, 'image ID')}/transfer", 'POST', [to_api_key: toApiKey], publicKey, secretKey)
}

/**
 * Spawn a service from an image.
 */
def imageSpawn(String imageId, String name = null, String ports = null, String bootstrap = null, String networkMode = null, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = [:]
    if (name) payload.name = name
    if (ports != null && !ports.isEmpty()) payload.ports = parsePorts(ports)
    if (bootstrap) payload.bootstrap = bootstrap
    if (networkMode) payload.network_mode = networkMode
    def result = apiRequest("/images/${pathId(imageId, 'image ID')}/spawn", 'POST', payload, publicKey, secretKey)
    return result.service_id
}

/**
 * Clone an image.
 */
def imageClone(String imageId, String name = null, String description = null, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def payload = [:]
    if (name) payload.name = name
    if (description) payload.description = description
    def result = apiRequest("/images/${pathId(imageId, 'image ID')}/clone", 'POST', payload, publicKey, secretKey)
    return firstId(result, ['id', 'image_id'])
}

// ============================================================================
// PaaS Logs Functions
// ============================================================================

/** Portal logs path: /logs/{source}[/stream]. */
def logsPath(String source, boolean stream = false) {
    return "/logs/${source ?: 'all'}" + (stream ? '/stream' : '')
}

/** Query string from key/value pairs, percent-encoded, empty values skipped. */
def logsQuery(Map kv) {
    def q = kv.findAll { k, v -> v != null && v.toString() != '' }.collect { k, v ->
        "${k}=" + URLEncoder.encode(v.toString(), 'UTF-8').replace('+', '%20')
    }
    return q ? '?' + q.join('&') : ''
}

/** Signed GET to the portal; HMAC covers the path only (server checks conn.request_path). */
def portalGet(String path, String query, String publicKey, String secretKey, int readTimeout) {
    def timestamp = (System.currentTimeMillis() / 1000) as long
    def conn = new URL("${PORTAL_BASE}${path}${query}").openConnection() as java.net.HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    conn.instanceFollowRedirects = false
    conn.requestMethod = 'GET'
    conn.connectTimeout = 30000
    conn.readTimeout = readTimeout
    conn.setRequestProperty('Authorization', "Bearer ${publicKey}")
    conn.setRequestProperty('X-Timestamp', timestamp.toString())
    conn.setRequestProperty('X-Signature', signRequest(secretKey, timestamp, 'GET', path, ''))
    conn.setRequestProperty('User-Agent', 'un-groovy/2.0')
    return conn
}

/** GET {portal}/logs/{source}; returns [status, body]. */
def logsFetchRaw(String source, int lines, String since, String grep, String level, String publicKey, String secretKey) {
    def q = logsQuery([lines: (lines > 0 ? lines : 100), since: since, grep: grep, level: level])
    def conn = portalGet(logsPath(source), q, publicKey, secretKey, DEFAULT_TIMEOUT * 1000)
    def code = conn.responseCode
    def stream = code >= 400 ? conn.errorStream : conn.inputStream
    return [code, stream ? stream.getText('UTF-8') : '']
}

/**
 * Fetch batch logs from the portal: GET {portal}/logs/{source}.
 * options: publicKey, secretKey, level
 */
def logsFetch(String source = 'all', int lines = 100, String since = null, String grep = null, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def (code, body) = logsFetchRaw(source, lines, since, grep, options.level as String, publicKey, secretKey)
    if (code != 200) throw APIError.fromResponse(code as int, body as String)
    return new JsonSlurper().parseText(body)
}

/**
 * Callback interface for log streaming.
 */
interface LogCallback {
    void onLogLine(String source, String line)
}

/** One SSE connection to {portal}/logs/{source}/stream; returns HTTP status (0 on network error). */
def logsStreamOnce(String source, String grep, String level, String since, Closure cb, String publicKey, String secretKey) {
    try {
        def conn = portalGet(logsPath(source, true), logsQuery([grep: grep, level: level, since: since]), publicKey, secretKey, 0)
        conn.setRequestProperty('Accept', 'text/event-stream')
        def code = conn.responseCode
        if (code != 200) {
            conn.errorStream?.text
            return code
        }
        try {
            conn.inputStream.withReader('UTF-8') { reader ->
                def line
                while ((line = reader.readLine()) != null) {
                    if (!line.startsWith('data:')) continue
                    def data = line.substring(5).trim()
                    if (!data || data == ':keepalive') continue
                    if (data.startsWith('{')) {
                        def ev = new JsonSlurper().parseText(data)
                        if (ev.line instanceof String) cb(ev.source ? ev.source.toString() : '', ev.line)
                    } else {
                        cb('', data)
                    }
                }
            }
        } catch (IOException e) {
            // dropped connection: caller reconnects
        }
        return 200
    } catch (IOException e) {
        return 0
    }
}

/**
 * Stream until a 4xx, reconnecting on drops (2 s backoff doubling to 30 s,
 * since= overlap). Returns the HTTP status that ended the stream.
 */
def logsFollow(String source, String grep, String level, Closure cb, String publicKey, String secretKey) {
    int delay = 2
    long lastRecv = 0
    String since = null
    def wrap = { String src, String l -> lastRecv = (System.currentTimeMillis() / 1000) as long; cb(src, l) }
    while (true) {
        long start = System.currentTimeMillis()
        int code = logsStreamOnce(source, grep, level, since, wrap, publicKey, secretKey)
        if (System.currentTimeMillis() - start > 30000) delay = 2
        if (code >= 400 && code < 500) return code
        Thread.sleep(delay * 1000L)
        delay = Math.min(delay * 2, 30)
        if (lastRecv > 0) {
            long gap = ((System.currentTimeMillis() / 1000) as long) - lastRecv + 5
            since = "${Math.max(gap, 10L)}s"
        }
    }
}

/**
 * Stream logs via SSE from {portal}/logs/{source}/stream. Blocks until the
 * server ends the stream.
 *
 * @return true on clean shutdown, false on error
 */
def logsStream(String source = 'all', String grep = null, LogCallback callback, Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)
    def code = logsStreamOnce(source, grep, options.level as String, null, { String s, String l -> callback?.onLogLine(s, l) }, publicKey, secretKey)
    return code == 200
}

/**
 * Our log cursor (last successful fetch, Unix seconds): a non-empty
 * --cursor-file PATH as-is (HOME never consulted), else
 * ~/.unsandbox/paas_log_cursor, or null without a usable home.
 */
File logCursorFile(String cursorFile = null) {
    if (cursorFile) return new File(cursorFile)
    String home = System.getenv('HOME') ?: System.getProperty('user.home')
    if (!home) return null
    return new File(home, '.unsandbox/paas_log_cursor')
}

def readLogCursor(String cursorFile = null) {
    try {
        File f = logCursorFile(cursorFile)
        if (f == null) return null
        // Refuse symlinks (dangling ones too)
        if (java.nio.file.Files.isSymbolicLink(f.absoluteFile.toPath())) return null
        long ts = f.text.trim() as long
        if (ts <= 0) return null
        long ago = Math.max(((System.currentTimeMillis() / 1000) as long) - ts, 5L)
        return "${ago}s".toString()
    } catch (Exception e) {
        return null
    }
}

/**
 * Atomic 0600 symlink-refusing write. Only our default ~/.unsandbox is
 * created & tightened to 0700; a custom --cursor-file's parent is untouched.
 */
def writeLogCursor(String cursorFile = null) {
    try {
        File f = logCursorFile(cursorFile)
        if (f == null) return
        if (!cursorFile) {
            File d = f.absoluteFile.parentFile
            if (!d.exists()) {
                d.mkdirs()
                try {
                    java.nio.file.Files.setPosixFilePermissions(d.toPath(),
                        java.nio.file.attribute.PosixFilePermissions.fromString('rwx------'))
                } catch (UnsupportedOperationException ignored) {
                    // Non-POSIX filesystem: no permission bits to set
                }
            }
        }
        writePrivateAtomic(f, "${(System.currentTimeMillis() / 1000) as long}\n".toString())
    } catch (Exception e) {
        // best effort
    }
}

def printPaasLogsHelp() {
    System.err.print('''Usage: un paas logs [options]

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
''')
}

int parseAccountIndex(String raw) {
    if (raw == null || !raw.matches('\\A[0-9]+\\z')) return -1
    try {
        return Integer.parseInt(raw)
    } catch (NumberFormatException e) {
        return -1
    }
}

/** `un paas <command>`: currently `logs`. Returns the exit code. */
def cmdPaas(List argv, int preAccount = -1) {
    if (argv.size() < 2) {
        System.err.print("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.\n")
        return 1
    }
    if (argv[1] != 'logs') {
        System.err.println("Error: Unknown paas command '${argv[1]}'")
        System.err.println("Run 'un paas' for available commands.")
        return 1
    }
    String source = 'all', since = null, grep = null, level = null, pk = null, sk = null, cursorFile = null
    int lines = 100, account = preAccount
    boolean follow = false, json = false
    def clamp = { String v -> int n = (v.isInteger() ? v as int : 0); Math.max(1, Math.min(10000, n)) }
    for (int i = 2; i < argv.size(); i++) {
        String a = argv[i]
        boolean more = i + 1 < argv.size()
        if (a == '-p' && more) pk = argv[++i]
        else if (a == '-k' && more) sk = argv[++i]
        else if (a == '--account') {
            if (!more) {
                System.err.println("${RED}Error: --account requires a non-negative integer${RESET}")
                return 1
            }
            i++
            int parsed = parseAccountIndex(argv[i])
            if (parsed < 0) {
                System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                return 1
            }
            account = parsed
        }
        else if (a.startsWith('--account=')) {
            int parsed = parseAccountIndex(a.substring('--account='.length()))
            if (parsed < 0) {
                System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                return 1
            }
            account = parsed
        }
        else if (a == '--source' && more) source = argv[++i]
        else if (a == '--all') source = 'all'
        else if (a == '--api') source = 'api'
        else if (a == '--portal') source = 'portal'
        else if (a == '--pool' && more) source = "pool/${argv[++i]}".toString()
        else if ((a == '--lines' || a == '-n') && more) lines = clamp(argv[++i])
        else if (a == '--since' && more) since = argv[++i]
        else if (a == '--cursor-file' && more) cursorFile = argv[++i] ?: null
        else if (a.startsWith('--cursor-file=')) cursorFile = a.substring('--cursor-file='.length()) ?: null
        else if (a == '--grep' && more) grep = argv[++i]
        else if ((a == '--level' || a == '-l') && more) level = argv[++i]
        else if (a == '--follow' || a == '-f') follow = true
        else if (a == '--json') json = true
        else if (a == '-h' || a == '--help') { printPaasLogsHelp(); return 0 }
    }
    def creds = null
    try {
        creds = getCredentials(pk, sk, account)
    } catch (Exception e) {
        creds = null
    }
    if (!creds || !creds[0]) {
        System.err.print("Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n")
        return 1
    }
    String publicKey = creds[0]
    String secretKey = creds[1]
    if (follow) {
        System.err.println("Streaming ${source} logs... (Ctrl+C to stop)")
        int code = logsFollow(source, grep, level, { String src, String l ->
            println(src ? String.format('\033[36m%-12s\033[0m %s', src, l) : l)
            System.out.flush()
        }, publicKey, secretKey)
        if (code == 401 || code == 403) System.err.println("Error: HTTP ${code} (auth failed)")
        else if (code) System.err.println("Error: HTTP ${code}")
        return 1
    }
    if (!since) since = readLogCursor(cursorFile) ?: '5m'
    def res
    try {
        res = logsFetchRaw(source, lines, since, grep, level, publicKey, secretKey)
    } catch (IOException e) {
        System.err.println("Error: Network error fetching logs: ${e.message}")
        return 1
    }
    int code = res[0] as int
    String body = res[1]
    if (code != 200) {
        def msg = null
        try { msg = new JsonSlurper().parseText(body)?.error } catch (Exception e) { msg = null }
        System.err.println("Error: HTTP ${code}" + (msg instanceof String ? " — ${msg}" : ''))
        return 1
    }
    writeLogCursor(cursorFile)
    if (json) {
        println(body)
        return 0
    }
    def parsed = null
    try { parsed = new JsonSlurper().parseText(body) } catch (Exception e) { parsed = null }
    if (!(parsed instanceof Map) || !(parsed.lines instanceof List)) {
        System.err.println('Error: Invalid response format')
        return 1
    }
    parsed.lines.each { e ->
        if (e instanceof Map) println(String.format('\033[36m%-12s\033[0m %s', e.source.toString(), e.line.toString()))
        else println(e.toString())
    }
    return 0
}

/**
 * Validate API keys.
 */
def validateKeys(Map options = [:]) {
    def (publicKey, secretKey) = getCredentials(options.publicKey, options.secretKey)

    def timestamp = (System.currentTimeMillis() / 1000) as long
    // Empty body: sign "timestamp:POST:/keys/validate:" and send Content-Length: 0
    def signature = signRequest(secretKey, timestamp, 'POST', '/keys/validate', '')

    def url = new URL("${API_BASE}/keys/validate")
    def connection = url.openConnection() as java.net.HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    connection.instanceFollowRedirects = false

    connection.requestMethod = 'POST'
    connection.setRequestProperty('Authorization', "Bearer ${publicKey}")
    connection.setRequestProperty('X-Timestamp', timestamp.toString())
    connection.setRequestProperty('X-Signature', signature)
    connection.setRequestProperty('Content-Type', 'application/json')
    connection.connectTimeout = 30000
    connection.readTimeout = 30000
    connection.doOutput = true
    connection.setFixedLengthStreamingMode(0)
    connection.outputStream.close()

    int vcode = connection.responseCode
    if (!(vcode in 200..299)) {
        throw APIError.fromResponse(vcode, connection.errorStream?.getText('UTF-8') ?: '',
                                    connection.getHeaderField('Retry-After'))
    }

    return new JsonSlurper().parseText(connection.inputStream.text)
}

/**
 * Detect programming language from file extension or shebang.
 *
 * @param filename File path
 * @return Language name or null if undetected
 */
def detectLanguage(String filename) {
    // Compound extensions win over their single-extension suffix (.ts / .cs)
    def lowerName = filename.toLowerCase()
    if (lowerName.endsWith('.deno.ts')) return 'deno'
    if (lowerName.endsWith('.dotnet.cs')) return 'dotnet'
    def dotIndex = filename.lastIndexOf('.')
    // A dot in a directory name ("pkg.d/run") is not an extension
    if (dotIndex != -1 && filename.indexOf('/', dotIndex) == -1) {
        def language = EXT_MAP[filename.substring(dotIndex)]
        if (language) return language
    }

    // Try shebang
    try {
        def file = new File(filename)
        if (file.exists()) {
            def lines = file.readLines()
            if (lines) return detectLanguageFromShebang(lines[0])
        }
    } catch (Exception e) {
        // Ignore file read errors
    }

    return null
}

/**
 * Detect language from a shebang line (line 1 only), matching un.c.
 * Handles direct paths ("#!/usr/bin/python3") and env style
 * ("#!/usr/bin/env python3", "#!/usr/bin/env -S deno run").
 */
def detectLanguageFromShebang(String code) {
    if (!code?.startsWith('#!')) return null
    def line = code.substring(2).split(/[\r\n]/, 2)[0]
    boolean viaEnv = false
    for (String tok in line.trim().split(/[ \t]+/)) {
        if (!tok) return null
        if (viaEnv) {
            if (tok.startsWith('-')) {
                // "-S" may be glued to its command: "-Sdeno"
                if (tok.length() > 2 && tok.charAt(1) == ('S' as char)) tok = tok.substring(2)
                else continue
            } else if (tok.contains('=')) {
                continue  // env VAR=value assignment
            }
        }
        def base = tok.substring(tok.lastIndexOf('/') + 1)
        if (!base) return null
        if (!viaEnv && base == 'env') {
            viaEnv = true
            continue
        }
        def lang = SHEBANG_MAP[base]
        if (lang) return lang
        // Strip version suffix: "python3.12" -> python, "gforth-0.7" -> gforth
        def stripped = base.replaceAll(/[0-9.\-]+$/, '')
        return (stripped && stripped != base) ? SHEBANG_MAP[stripped] : null
    }
    return null
}

// ============================================================================
// Client Class
// ============================================================================

/**
 * Unsandbox API client with stored credentials.
 *
 * <p>Use the Client class when making multiple API calls to avoid
 * repeated credential resolution.</p>
 *
 * <pre>{@code
 * // With explicit credentials
 * def client = new un.Client(publicKey: "unsb-pk-...", secretKey: "unsb-sk-...")
 * def result = client.execute("python", 'print("Hello")')
 *
 * // Or load from environment/config automatically
 * def client = new un.Client()
 * def result = client.execute("python", code)
 * }</pre>
 *
 * @author Permacomputer Project
 */
class Client {
    String publicKey
    String secretKey

    /**
     * Initialize client with credentials.
     *
     * @param options Optional parameters:
     *   <ul>
     *     <li>publicKey: API public key (unsb-pk-...)</li>
     *     <li>secretKey: API secret key (unsb-sk-...)</li>
     *     <li>accountIndex: Account index in ~/.unsandbox/accounts.csv (default 0)</li>
     *   </ul>
     */
    Client(Map options = [:]) {
        def creds = getCredentialsStatic(
            options.publicKey,
            options.secretKey,
            options.accountIndex != null ? options.accountIndex : -1
        )
        this.publicKey = creds[0]
        this.secretKey = creds[1]
    }

    private static loadCsvAccounts(File path) {
        def accounts = []
        if (!path.exists()) return accounts
        try {
            path.text.trim().split('\n').each { line ->
                def trimmed = line.trim()
                if (!trimmed || trimmed.startsWith('#')) return
                if (trimmed.contains(',')) {
                    def parts = trimmed.split(',')
                    def pk = parts[0].trim()
                    def sk = parts[1].trim()
                    if (pk.startsWith('unsb-pk-') && sk.startsWith('unsb-sk-')) {
                        accounts << [pk, sk]
                    }
                }
            }
        } catch (Exception e) {
            // Ignore
        }
        return accounts
    }

    private static int parseEnvAccountIndex() {
        def raw = System.getenv('UNSANDBOX_ACCOUNT')
        if (!raw || !(raw ==~ /^\d+$/)) return 0
        try {
            return raw.toInteger()
        } catch (NumberFormatException ignored) {
            return 0
        }
    }

    private static getCredentialsStatic(String publicKey, String secretKey, int accountIndex) {
        // Priority 1: explicit arguments
        if (publicKey && secretKey) {
            return [publicKey, secretKey]
        }

        // Priority 2: --account N => CSV row N (bypasses env vars)
        if (accountIndex >= 0) {
            def searchPaths = [
                new File((System.getenv('HOME') ?: System.getProperty('user.home')), '.unsandbox/accounts.csv'),
                new File('accounts.csv')
            ]
            for (path in searchPaths) {
                def accts = loadCsvAccounts(path)
                if (accts && accountIndex < accts.size()) {
                    return accts[accountIndex]
                }
            }
            throw new AuthenticationError("No account at index ${accountIndex} in accounts.csv")
        }

        // Priority 3: Environment variables
        def envPk = System.getenv('UNSANDBOX_PUBLIC_KEY')
        def envSk = System.getenv('UNSANDBOX_SECRET_KEY')
        if (envPk && envSk) {
            return [envPk, envSk]
        }

        // Priority 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
        def defaultIdx = parseEnvAccountIndex()
        def searchPaths = [
            new File((System.getenv('HOME') ?: System.getProperty('user.home')), '.unsandbox/accounts.csv'),
            new File('accounts.csv')
        ]
        for (path in searchPaths) {
            def accts = loadCsvAccounts(path)
            if (accts && defaultIdx < accts.size()) {
                return accts[defaultIdx]
            }
        }

        throw new AuthenticationError(
            "No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY."
        )
    }

    /**
     * Execute code synchronously.
     * @see #execute(String, String, Map)
     */
    def execute(String language, String code, Map options = [:]) {
        options.publicKey = this.publicKey
        options.secretKey = this.secretKey
        return binding.execute(language, code, options)
    }

    /**
     * Execute code asynchronously.
     * @see #executeAsync(String, String, Map)
     */
    def executeAsync(String language, String code, Map options = [:]) {
        options.publicKey = this.publicKey
        options.secretKey = this.secretKey
        return binding.executeAsync(language, code, options)
    }

    /**
     * Execute with auto-detect.
     * @see #run(String, Map)
     */
    def run(String code, Map options = [:]) {
        options.publicKey = this.publicKey
        options.secretKey = this.secretKey
        return binding.run(code, options)
    }

    /**
     * Execute async with auto-detect.
     * @see #runAsync(String, Map)
     */
    def runAsync(String code, Map options = [:]) {
        options.publicKey = this.publicKey
        options.secretKey = this.secretKey
        return binding.runAsync(code, options)
    }

    /**
     * Get job status.
     * @see #getJob(String, Map)
     */
    def getJob(String jobId) {
        return binding.getJob(jobId, [publicKey: this.publicKey, secretKey: this.secretKey])
    }

    /**
     * Wait for job completion.
     * @see #wait(String, Map)
     */
    def wait(String jobId, Map options = [:]) {
        options.publicKey = this.publicKey
        options.secretKey = this.secretKey
        return binding.wait(jobId, options)
    }

    /**
     * Cancel a job.
     * @see #cancelJob(String, Map)
     */
    def cancelJob(String jobId) {
        return binding.cancelJob(jobId, [publicKey: this.publicKey, secretKey: this.secretKey])
    }

    /**
     * List active jobs.
     * @see #listJobs(Map)
     */
    def listJobs() {
        return binding.listJobs([publicKey: this.publicKey, secretKey: this.secretKey])
    }

    /**
     * Get supported languages.
     * @see #languages(Map)
     */
    def languages() {
        return binding.languages([publicKey: this.publicKey, secretKey: this.secretKey])
    }
}

// ============================================================================
// CLI Support Classes and Functions
// ============================================================================

class Args {
    String command = null
    String targetOs = null
    String sourceFile = null
    String inlineLang = null
    String apiKey = null
    Integer accountIndex = -1
    String network = null
    Integer vcpu = 0
    Boolean vcpuSpecified = false
    List<String> env = []
    List<String> files = []
    List<String> filePaths = []
    Boolean artifacts = false
    String outputDir = null
    Boolean sessionList = false
    String sessionShell = null
    String sessionKill = null
    String sessionBoost = null
    String sessionUnboost = null
    String sessionSnapshot = null
    String sessionRestore = null
    String sessionFrom = null
    String sessionSnapshotName = null
    Boolean sessionHot = false
    Boolean sessionTmux = false
    Boolean sessionScreen = false
    Boolean serviceList = false
    String serviceName = null
    String servicePorts = null
    String serviceDomains = null
    String serviceAddDomain = null
    String serviceRemoveDomain = null
    String serviceSetDomains = null
    String serviceType = null
    String serviceBootstrap = null
    String serviceBootstrapFile = null
    String serviceInfo = null
    String serviceLogs = null
    String serviceTail = null
    String serviceSleep = null
    String serviceWake = null
    String serviceLock = null
    String serviceUnlock = null
    String serviceDestroy = null
    String serviceRedeploy = null
    String serviceExecute = null
    String serviceCommand = null
    String serviceDumpBootstrap = null
    String serviceDumpFile = null
    String serviceResize = null
    String serviceFork = null
    Boolean serviceNoStart = false
    String serviceCron = null
    String serviceCronSet = null
    String serviceCronSchedule = null
    String serviceCronCommand = null
    String serviceCronSync = null
    String serviceCronClear = null
    String serviceMaxUnattended = null
    String serviceSetUnfreezeOnDemand = null
    String serviceUnfreezeOnDemandValue = null
    String serviceSetShowFreezePage = null
    Boolean serviceShowFreezePageValue = null
    Boolean serviceUnfreezeOnDemand = false
    String serviceSnapshot = null
    String serviceRestore = null
    String serviceFrom = null
    String serviceSnapshotName = null
    Boolean serviceHot = false
    Boolean snapshotList = false
    String snapshotInfo = null
    String snapshotDelete = null
    String snapshotLock = null
    String snapshotUnlock = null
    String snapshotClone = null
    String snapshotType = null
    String snapshotName = null
    String snapshotShell = null
    String snapshotPorts = null
    Boolean keyBuyCredit = false
    Boolean keyRotate = false
    String keyOtp = null
    Boolean imageList = false
    String imageInfo = null
    String imageDelete = null
    String imageLock = null
    String imageUnlock = null
    String imagePublish = null
    String imageSourceType = null
    String imageVisibility = null
    String imageVisibilityMode = null
    String imageSpawn = null
    String imageClone = null
    String imageName = null
    String imagePorts = null
    String imageFilter = null
    String imageDescription = null
    String imageGrant = null
    String imageGrantKey = null
    String imageRevoke = null
    String imageRevokeKey = null
    String imageTrusted = null
    String imageTransfer = null
    String imageTransferKey = null
    List<String> svcEnvs = []
    String svcEnvFile = null
    String envAction = null
    String envTarget = null
    Boolean jsonOutput = false
}

def readEnvFile(filename) {
    def file = new File(filename)
    if (!file.exists()) {
        System.err.println("${RED}Error: Cannot read env file: ${filename}${RESET}")
        return ''
    }
    return file.text
}

def buildEnvContent(envs, envFile) {
    def result = new StringBuilder()

    envs.each { env ->
        result.append(env).append('\n')
    }

    if (envFile) {
        def content = readEnvFile(envFile)
        content.split('\n').each { line ->
            def trimmed = line.trim()
            if (trimmed && !trimmed.startsWith('#')) {
                result.append(trimmed).append('\n')
            }
        }
    }

    return result.toString()
}

def serviceEnvSet(serviceId, content, publicKey, secretKey) {
    return apiRequestText("/services/${pathId(serviceId, 'service ID')}/env", 'PUT', content, publicKey, secretKey)
}

def cmdServiceEnv(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    switch (args.envAction) {
        case 'status':
            def output = apiRequest("/services/${pathId(args.envTarget, 'service ID')}/env", 'GET', null, publicKey, secretKey)
            println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
            break
        case 'set':
            if (!args.svcEnvs && !args.svcEnvFile) {
                System.err.println("${RED}Error: No environment variables specified. Use -e KEY=VALUE or --env-file FILE${RESET}")
                return
            }
            def content = buildEnvContent(args.svcEnvs, args.svcEnvFile)
            if (content.length() > MAX_ENV_CONTENT_SIZE) {
                System.err.println("${RED}Error: Environment content exceeds 64KB limit${RESET}")
                return
            }
            if (serviceEnvSet(args.envTarget, content, publicKey, secretKey)) {
                println("${GREEN}Vault updated for service ${args.envTarget}${RESET}")
            }
            break
        case 'export':
            def output = apiRequest("/services/${pathId(args.envTarget, 'service ID')}/env/export", 'POST', null, publicKey, secretKey)
            println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
            break
        case 'delete':
            apiRequest("/services/${pathId(args.envTarget, 'service ID')}/env", 'DELETE', null, publicKey, secretKey)
            println("${GREEN}Vault deleted for service ${args.envTarget}${RESET}")
            break
        default:
            System.err.println("${RED}Error: Unknown env action: ${args.envAction}${RESET}")
            System.err.println("Usage: un service env <status|set|export|delete> <service_id>")
    }
}

def cmdExecute(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    String code
    String language

    if (args.inlineLang) {
        language = args.inlineLang
        code = args.sourceFile ?: ""
    } else {
        def file = new File(args.sourceFile)
        if (!file.exists()) {
            System.err.println("${RED}Error: File not found: ${args.sourceFile}${RESET}")
            System.exit(1)
        }
        code = file.text
        language = detectLanguage(args.sourceFile)
        if (!language) {
            System.err.println("${RED}Error: Cannot detect language for ${args.sourceFile}${RESET}")
            System.exit(1)
        }
    }

    def options = [
        networkMode: args.network ?: 'zerotrust',
        vcpu: args.vcpu > 0 ? args.vcpu : 1,
        os: args.targetOs,
        publicKey: publicKey,
        secretKey: secretKey
    ]

    if (args.env) {
        def envMap = [:]
        args.env.each { e ->
            def parts = e.split('=', 2)
            if (parts.size() == 2) {
                envMap[parts[0]] = parts[1]
            }
        }
        if (envMap) options.env = envMap
    }

    if (args.files || args.filePaths) {
        options.inputFiles = buildInputFiles(args.files, args.filePaths, true)
    }

    // -o/--output/--output-dir imply -a
    def wantArtifacts = args.artifacts || args.outputDir != null
    if (wantArtifacts) {
        options.returnArtifact = true
    }

    def result = execute(language, code, options)

    if (result.stdout) {
        print("${BLUE}${result.stdout}${RESET}")
    }
    if (result.stderr) {
        System.err.print("${RED}${result.stderr}${RESET}")
    }

    if (wantArtifacts && result.artifacts) {
        def outDir = args.outputDir ?: '.'
        new File(outDir).mkdirs()
        result.artifacts.each { artifact ->
            def filename = artifact.filename instanceof String ? artifact.filename : null
            if (!isSafeArtifactFilename(filename)) {
                System.err.println("${RED}Error: refusing unsafe artifact filename '${filename ?: '(null)'}'${RESET}")
                System.exit(1)
            }
            def content = artifact.content_base64.decodeBase64()
            def filepath = new File(outDir, filename)
            try {
                // Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
                writePrivateAtomicBytes(filepath, content as byte[], 'rwx------')
            } catch (Exception e) {
                System.err.println("${RED}Error: could not write artifact ${filepath.absolutePath}: ${e.message}${RESET}")
                System.exit(1)
            }
            System.err.println("${GREEN}Saved: ${filepath.absolutePath}${RESET}")
        }
    }

    int exitCode = 0
    def ec = result.exit_code
    if (ec instanceof Number) {
        exitCode = ((Number) ec).intValue()
    } else if (ec != null) {
        try { exitCode = (ec.toString() as BigDecimal).intValue() } catch (Exception ignored) { exitCode = 1 }
    }
    def jobStatus = result.status?.toString() ?: ''
    if (exitCode == 0 && jobStatus in ['failed', 'timeout', 'cancelled']) {
        def err = result.error ? ": ${result.error}" : ''
        System.err.println("${RED}Error: execute job ${jobStatus}${err}${RESET}")
        exitCode = 1
    }
    int finalCode = exitCode == 0 ? 0 : ((exitCode >= 1 && exitCode <= 255) ? exitCode : 1)
    System.exit(finalCode)
}

def cmdSession(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    if (args.sessionSnapshot) {
        def payload = [:]
        if (args.sessionSnapshotName) payload.name = args.sessionSnapshotName
        if (args.sessionHot) payload.hot = true
        def output = apiRequest("/sessions/${pathId(args.sessionSnapshot, 'session ID')}/snapshot", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Snapshot created${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.sessionRestore) {
        def output = apiRequest("/snapshots/${pathId(args.sessionRestore, 'snapshot ID')}/restore", 'POST', [:], publicKey, secretKey)
        println("${GREEN}Session restored from snapshot${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.sessionList) {
        def output = apiRequest('/sessions', 'GET', null, publicKey, secretKey)
        def sessions = output.sessions ?: []
        if (sessions.isEmpty()) {
            println("No active sessions")
        } else {
            println(String.format("%-40s %-10s %-10s %s", "ID", "Shell", "Status", "Created"))
            sessions.each { s ->
                println(String.format("%-40s %-10s %-10s %s",
                    s.id ?: '', s.shell ?: '', s.status ?: '', s.created_at ?: ''))
            }
        }
        return
    }

    if (args.sessionKill) {
        executeDestructive("/sessions/${pathId(args.sessionKill, 'session ID')}", 'DELETE', null, publicKey, secretKey)
        println("${GREEN}Session terminated: ${args.sessionKill}${RESET}")
        return
    }

    if (args.serviceSleep) {
        apiRequest("/sessions/${pathId(args.serviceSleep, 'session ID')}/freeze", 'POST', null, publicKey, secretKey)
        println("${GREEN}Session frozen: ${args.serviceSleep}${RESET}")
        return
    }

    if (args.serviceWake) {
        apiRequest("/sessions/${pathId(args.serviceWake, 'session ID')}/unfreeze", 'POST', null, publicKey, secretKey)
        println("${GREEN}Session unfreezing: ${args.serviceWake}${RESET}")
        return
    }

    if (args.sessionBoost) {
        int vcpu = args.vcpuSpecified ? args.vcpu : 2
        if (vcpu < 1 || vcpu > 8) {
            System.err.println("${RED}Error: vCPU must be between 1 and 8${RESET}")
            System.exit(1)
        }
        apiRequest("/sessions/${pathId(args.sessionBoost, 'session ID')}/boost", 'POST', [vcpu: vcpu], publicKey, secretKey)
        println("${GREEN}Session boosted to ${vcpu} vCPU: ${args.sessionBoost}${RESET}")
        return
    }

    if (args.sessionUnboost) {
        apiRequest("/sessions/${pathId(args.sessionUnboost, 'session ID')}/unboost", 'POST', null, publicKey, secretKey)
        println("${GREEN}Session unboosted: ${args.sessionUnboost}${RESET}")
        return
    }

    def payload = [shell: args.sessionShell ?: 'bash']
    if (args.network) payload.network_mode = args.network
    if (args.vcpu > 0) payload.vcpu = args.vcpu
    if (args.targetOs) payload.os = args.targetOs
    if (args.sessionTmux) payload.multiplexer = 'tmux'
    else if (args.sessionScreen) payload.multiplexer = 'screen'

    if (args.files || args.filePaths) {
        payload.input_files = buildInputFiles(args.files, args.filePaths)
    }

    println("${YELLOW}Creating session...${RESET}")
    def output = apiRequest('/sessions', 'POST', payload, publicKey, secretKey)
    println("${GREEN}Session created: ${firstId(output, ['session_id', 'id']) ?: 'unknown'}${RESET}")
    println("${YELLOW}(Interactive sessions require WebSocket - use un2 for full support)${RESET}")
}

/** True when u is an http(s) URL with no whitespace or control characters. */
def isSafeBrowserUrl(String u) {
    if (u == null || !(u.startsWith('https://') || u.startsWith('http://'))) return false
    for (char c : u.toCharArray()) {
        if (Character.isWhitespace(c) || Character.isISOControl(c) || Character.isSpaceChar(c)) return false
    }
    return true
}

def openBrowser(url) {
    url = url?.toString()
    if (!isSafeBrowserUrl(url)) {
        System.err.println("${RED}Error: refusing to open unsafe URL${RESET}")
        return
    }
    def osName = System.getProperty('os.name').toLowerCase()
    try {
        if (osName.contains('linux')) {
            Runtime.runtime.exec(['xdg-open', url] as String[])
        } else if (osName.contains('mac')) {
            Runtime.runtime.exec(['open', url] as String[])
        } else if (osName.contains('win')) {
            // rundll32 takes the URL as a plain argument: no cmd.exe metacharacter parsing
            Runtime.runtime.exec(['rundll32', 'url.dll,FileProtocolHandler', url] as String[])
        }
    } catch (Exception e) {
        System.err.println("${RED}Error opening browser: ${e.message}${RESET}")
    }
}

def cmdSnapshot(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    if (args.snapshotList) {
        def output = apiRequest('/snapshots', 'GET', null, publicKey, secretKey)
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.snapshotInfo) {
        def output = apiRequest("/snapshots/${pathId(args.snapshotInfo, 'snapshot ID')}", 'GET', null, publicKey, secretKey)
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.snapshotDelete) {
        executeDestructive("/snapshots/${pathId(args.snapshotDelete, 'snapshot ID')}", 'DELETE', null, publicKey, secretKey)
        println("${GREEN}Snapshot deleted: ${args.snapshotDelete}${RESET}")
        return
    }

    if (args.snapshotLock) {
        snapshotLock(args.snapshotLock, [publicKey: publicKey, secretKey: secretKey])
        println("${GREEN}Snapshot locked: ${args.snapshotLock}${RESET}")
        return
    }

    if (args.snapshotUnlock) {
        snapshotUnlock(args.snapshotUnlock, [publicKey: publicKey, secretKey: secretKey])
        println("${GREEN}Snapshot unlocked: ${args.snapshotUnlock}${RESET}")
        return
    }

    if (args.snapshotClone) {
        if (!args.snapshotType) {
            System.err.println("${RED}Error: --type required (session or service)${RESET}")
            System.exit(1)
        }
        def payload = [type: args.snapshotType]
        if (args.snapshotName) payload.name = args.snapshotName
        if (args.snapshotShell) payload.shell = args.snapshotShell
        if (args.snapshotPorts != null) payload.ports = parsePorts(args.snapshotPorts)
        def output = apiRequest("/snapshots/${pathId(args.snapshotClone, 'snapshot ID')}/clone", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Created from snapshot${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    System.err.println("Error: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, or --clone ID --type TYPE")
    System.exit(1)
}

def cmdImage(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    def hasImageAction = args.imageInfo || args.imageDelete || args.imageLock || args.imageUnlock ||
        args.imagePublish || args.imageVisibility || args.imageSpawn || args.imageClone ||
        args.imageGrant || args.imageRevoke || args.imageTrusted || args.imageTransfer
    if (args.imageList || (args.imageFilter && !hasImageAction)) {
        def path = args.imageFilter ? "/images/${pathId(args.imageFilter, 'image filter')}" : '/images'
        def output = apiRequest(path, 'GET', null, publicKey, secretKey)
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.imageInfo) {
        def output = apiRequest("/images/${pathId(args.imageInfo, 'image ID')}", 'GET', null, publicKey, secretKey)
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.imageDelete) {
        executeDestructive("/images/${pathId(args.imageDelete, 'image ID')}", 'DELETE', null, publicKey, secretKey)
        println("${GREEN}Image deleted: ${args.imageDelete}${RESET}")
        return
    }

    if (args.imageLock) {
        apiRequest("/images/${pathId(args.imageLock, 'image ID')}/lock", 'POST', null, publicKey, secretKey)
        println("${GREEN}Image locked: ${args.imageLock}${RESET}")
        return
    }

    if (args.imageUnlock) {
        executeDestructive("/images/${pathId(args.imageUnlock, 'image ID')}/unlock", 'POST', null, publicKey, secretKey)
        println("${GREEN}Image unlocked: ${args.imageUnlock}${RESET}")
        return
    }

    if (args.imagePublish) {
        if (!args.imageSourceType) {
            System.err.println("${RED}Error: --source-type required (service or snapshot)${RESET}")
            System.exit(1)
        }
        def payload = [source_type: args.imageSourceType, source_id: args.imagePublish]
        if (args.imageName) payload.name = args.imageName
        if (args.imageDescription) payload.description = args.imageDescription
        def output = apiRequest("/images", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Image published: ${firstId(output, ['job_id', 'id', 'image_id']) ?: 'unknown'}${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.imageVisibility) {
        if (!args.imageVisibilityMode) {
            System.err.println("${RED}Error: --visibility requires MODE (private, unlisted, or public)${RESET}")
            System.exit(1)
        }
        def payload = [visibility: args.imageVisibilityMode]
        apiRequest("/images/${pathId(args.imageVisibility, 'image ID')}/visibility", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Image visibility set to ${args.imageVisibilityMode}: ${args.imageVisibility}${RESET}")
        return
    }

    if (args.imageSpawn) {
        def payload = [:]
        if (args.imageName) payload.name = args.imageName
        if (args.imagePorts != null) payload.ports = parsePorts(args.imagePorts)
        def output = apiRequest("/images/${pathId(args.imageSpawn, 'image ID')}/spawn", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Service spawned from image${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.imageClone) {
        def payload = [:]
        if (args.imageName) payload.name = args.imageName
        if (args.imageDescription) payload.description = args.imageDescription
        def output = apiRequest("/images/${pathId(args.imageClone, 'image ID')}/clone", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Image cloned: ${firstId(output, ['id', 'image_id']) ?: 'unknown'}${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    def creds = [publicKey: publicKey, secretKey: secretKey]

    if (args.imageGrant) {
        imageGrantAccess(pathId(args.imageGrant, 'image ID'), args.imageGrantKey, creds)
        println("${GREEN}Image ${args.imageGrant} access granted to ${args.imageGrantKey}${RESET}")
        return
    }

    if (args.imageRevoke) {
        imageRevokeAccess(pathId(args.imageRevoke, 'image ID'), args.imageRevokeKey, creds)
        println("${GREEN}Image ${args.imageRevoke} access revoked from ${args.imageRevokeKey}${RESET}")
        return
    }

    if (args.imageTrusted) {
        def keys = imageListTrusted(pathId(args.imageTrusted, 'image ID'), creds)
        if (!keys) {
            println('No trusted API keys.')
        }
        keys.each { k ->
            if (k instanceof Map) {
                println(k.api_key ?: k.trusted_api_key ?: JsonOutput.toJson(k))
            } else {
                println(k)
            }
        }
        return
    }

    if (args.imageTransfer) {
        imageTransfer(pathId(args.imageTransfer, 'image ID'), args.imageTransferKey, creds)
        println("${GREEN}Image ${args.imageTransfer} transferred to ${args.imageTransferKey}${RESET}")
        return
    }

    System.err.println("${RED}Error: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY${RESET}")
    System.exit(1)
}

def cmdLanguages(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    def result = languages([publicKey: publicKey, secretKey: secretKey, forceRefresh: true])
    def langList = result.languages ?: []

    if (args.jsonOutput) {
        println(JsonOutput.toJson(langList))
    } else {
        langList.each { lang ->
            println(lang)
        }
    }
}

/**
 * The accounts.csv the CLI's credentials came from, or null (env vars).
 * Mirrors getCredentials' tiers.
 */
def credentialsCsvPath(args) {
    int index = args.accountIndex ?: -1
    if (index < 0) {
        if (System.getenv('UNSANDBOX_PUBLIC_KEY') && System.getenv('UNSANDBOX_SECRET_KEY')) {
            return null
        }
        index = parseEnvAccountIndex()
    }
    def searchPaths = [
        new File((System.getenv('HOME') ?: System.getProperty('user.home')), '.unsandbox/accounts.csv'),
        new File('accounts.csv')
    ]
    for (path in searchPaths) {
        def accts = loadAccountsFromCsv(path)
        if (accts && index < accts.size()) {
            return path
        }
    }
    return null
}

/**
 * Replace the secret on the line whose first field is publicKey. Every other
 * line, field, comment and the order stay as they are. Temp file (0600) + rename.
 */
def rewriteAccountsCsv(File path, String publicKey, String newSecret) {
    def lines = path.getText('UTF-8').split('\n', -1) as List
    def changed = false
    for (int j = 0; j < lines.size(); j++) {
        def stripped = lines[j].trim()
        if (!stripped || stripped.startsWith('#')) continue
        def fields = lines[j].split(',', -1) as List
        if (fields.size() >= 2 && fields[0].trim() == publicKey) {
            fields[1] = newSecret
            lines[j] = fields.join(',')
            changed = true
            break
        }
    }
    if (!changed) return false
    writePrivateAtomic(path, lines.join('\n'))
    return true
}

/**
 * Write content to target atomically and privately: refuse a symlink at the
 * target (dangling ones too), create a random temp file in the same directory
 * with CREATE_NEW (O_CREAT|O_EXCL) and mode 0600 before any byte is written,
 * then ATOMIC_MOVE it over the target. The temp file is removed on error.
 */
def writePrivateAtomic(File target, String content) {
    writePrivateAtomicBytes(target, content.getBytes('UTF-8'), 'rw-------')
}

/**
 * Strict basename check for server-supplied artifact filenames (matches C's
 * is_safe_artifact_filename): rejects null/empty, '.', '..', a leading '-',
 * path separators ('/', '\\'), control characters (< 0x20, 0x7F) and names
 * longer than 255 bytes.
 */
boolean isSafeArtifactFilename(String name) {
    if (name == null || name.isEmpty()) return false
    if (name == '.' || name == '..') return false
    if (name.startsWith('-')) return false
    byte[] raw = name.getBytes('UTF-8')
    if (raw.length > 255) return false
    for (byte rb : raw) {
        int b = rb & 0xff
        if (b == 0x2f || b == 0x5c || b < 0x20 || b == 0x7f) return false
    }
    return true
}

/**
 * Binary variant of writePrivateAtomic: bytes are written as-is to a 0600
 * temp file, which is set to mode (e.g. 'rwx------' for executables) before
 * the ATOMIC_MOVE over our target.
 */
def writePrivateAtomicBytes(File target, byte[] bytes, String mode) {
    def targetPath = target.absoluteFile.toPath()
    if (java.nio.file.Files.isSymbolicLink(targetPath)) {
        throw new IOException("refusing to follow symlink at ${targetPath}")
    }
    def perms = java.nio.file.attribute.PosixFilePermissions.fromString('rw-------')
    def tmp
    try {
        tmp = java.nio.file.Files.createTempFile(targetPath.parent, ".${target.name}.", '.tmp',
            java.nio.file.attribute.PosixFilePermissions.asFileAttribute(perms))
    } catch (UnsupportedOperationException e) {
        // Non-POSIX filesystem (Windows): temp file is still random + exclusive
        tmp = java.nio.file.Files.createTempFile(targetPath.parent, ".${target.name}.", '.tmp')
    }
    try {
        java.nio.file.Files.write(tmp, bytes)
        if (mode != 'rw-------') {
            try {
                java.nio.file.Files.setPosixFilePermissions(tmp,
                    java.nio.file.attribute.PosixFilePermissions.fromString(mode))
            } catch (UnsupportedOperationException ignored) {
                // Non-POSIX filesystem: no permission bits to set
            }
        }
        java.nio.file.Files.move(tmp, targetPath, java.nio.file.StandardCopyOption.REPLACE_EXISTING,
            java.nio.file.StandardCopyOption.ATOMIC_MOVE)
    } catch (Exception e) {
        try { java.nio.file.Files.deleteIfExists(tmp) } catch (Exception ignored) { }
        throw e
    }
}

/** POST /keys/self/rotate-secret with body {}; returns [status, json map, raw body, Retry-After]. */
def rotatePost(String publicKey, String secretKey, String otp, String challenge) {
    return signedPost(publicKey, secretKey, '/keys/self/rotate-secret', '{}', otp, challenge)
}

/** Signed POST; returns [status, json map, raw body, Retry-After header] for any status (non-2xx bodies included). */
def signedPost(String publicKey, String secretKey, String path, String body, String otp, String challenge) {
    def timestamp = (System.currentTimeMillis() / 1000) as long
    def connection = new URL("${API_BASE}${path}").openConnection() as java.net.HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    connection.instanceFollowRedirects = false
    connection.requestMethod = 'POST'
    connection.connectTimeout = 120000
    connection.readTimeout = 120000
    connection.setRequestProperty('Authorization', "Bearer ${publicKey}")
    connection.setRequestProperty('X-Timestamp', timestamp.toString())
    connection.setRequestProperty('X-Signature', signRequest(secretKey, timestamp, 'POST', path, body))
    connection.setRequestProperty('Content-Type', 'application/json')
    if (otp) {
        connection.setRequestProperty('X-Sudo-OTP', otp)
        connection.setRequestProperty('X-Sudo-Challenge', challenge ?: '')
    }
    connection.doOutput = true
    connection.outputStream.withStream { it.write(body.getBytes('UTF-8')) }
    int code = connection.responseCode
    def stream = (code >= 200 && code < 300) ? connection.inputStream : connection.errorStream
    def text = stream ? stream.getText('UTF-8') : ''
    def data = [:]
    try {
        def parsed = new JsonSlurper().parseText(text)
        if (parsed instanceof Map) data = parsed
    } catch (Exception e) {
        // Non-JSON body
    }
    return [code, data, text, connection.getHeaderField('Retry-After')]
}

def stdinIsTerminal() {
    def console = System.console()
    if (console == null) return false
    try {
        // Java 22+: a Console may exist even when stdin is redirected.
        return console.class.getMethod('isTerminal').invoke(console) as boolean
    } catch (Exception e) {
        return true
    }
}

/** un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md). */
def cmdKeyRotate(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)
    def unsandboxDir = new File((System.getenv('HOME') ?: System.getProperty('user.home')), '.unsandbox')
    def hash = java.security.MessageDigest.getInstance('SHA-256').digest(publicKey.getBytes('UTF-8')).encodeHex().toString()
    def challengeFile = new File(unsandboxDir, "rotate-${hash.substring(0, 16)}.challenge")

    def resp
    if (args.keyOtp) {
        if (!challengeFile.exists()) {
            System.err.println('Error: no rotation in progress; run: un key --rotate')
            System.exit(2)
        }
        def challenge = challengeFile.getText('UTF-8').trim()
        resp = rotatePost(publicKey, secretKey, args.keyOtp.trim(), challenge)
        // Spent on success, gone on 404/410; kept on 400/401/403/429/5xx so a
        // mistyped code or a rate limit can be retried.
        int otpStatus = resp[0]
        if ((otpStatus >= 200 && otpStatus < 300) || otpStatus == 404 || otpStatus == 410) {
            challengeFile.delete()
        }
    } else {
        resp = rotatePost(publicKey, secretKey, null, null)
        if (resp[0] == 428) {
            def challenge = (resp[1].challenge_id ?: '').toString()
            if (stdinIsTerminal()) {
                System.err.println('One-time code emailed to the key owner.')
                System.err.print('Code: ')
                System.err.flush()
                def line = new BufferedReader(new InputStreamReader(System.in, 'UTF-8')).readLine()
                def code = line ? line.trim() : ''
                if (!code) {
                    System.err.println('Error: cancelled')
                    System.exit(1)
                }
                resp = rotatePost(publicKey, secretKey, code, challenge)
            } else {
                def dirPath = unsandboxDir.toPath()
                java.nio.file.Files.createDirectories(dirPath)
                java.nio.file.Files.setPosixFilePermissions(dirPath,
                    java.nio.file.attribute.PosixFilePermissions.fromString('rwx------'))
                try {
                    writePrivateAtomic(challengeFile, challenge)
                } catch (Exception e) {
                    System.err.println("Error: cannot save challenge to ${challengeFile}: ${e.message}")
                    System.exit(1)
                }
                println('One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE')
                return
            }
        }
    }

    int status = resp[0]
    def data = resp[1]
    if (status != 200) {
        if (status == 403 && data.error == 'email_required') {
            System.err.println('Error: this key has no email; add one or use POST /keys/recover')
            System.exit(3)
        }
        if (status == 401) {
            System.err.println('Error: authentication failed')
            System.exit(3)
        }
        def apiErr = APIError.fromResponse(status, resp[2] as String, resp[3] as String)
        if (apiErr.isCreditRequired() || apiErr.isRateLimited()) {
            System.err.println("${RED}${apiErr.formatHint()}${RESET}")
            System.exit(4)
        }
        System.err.println("Error: ${data.message ?: data.error ?: 'HTTP ' + status}")
        System.exit(4)
    }
    def newSecret = data.secret
    if (!newSecret) {
        System.err.println('Error: API returned no secret')
        System.exit(4)
    }
    def csvPath = credentialsCsvPath(args)
    if (csvPath && rewriteAccountsCsv(csvPath, publicKey, newSecret.toString())) {
        println("Secret rotated. Updated ${csvPath.path} (public key ${publicKey}).")
    } else {
        println("New secret (shown once, store it now): ${newSecret}")
        println('Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.')
    }
}

def cmdKey(args) {
    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    if (args.keyBuyCredit) {
        def buyCreditUrl = "${PORTAL_BASE}/buy-credit?key=${publicKey}"
        println("Opening buy credit page in browser...")
        println("If browser doesn't open, visit: ${buyCreditUrl}")
        openBrowser(buyCreditUrl)
        return
    }

    def resp
    try {
        resp = signedPost(publicKey, secretKey, '/keys/validate', '', null, null)
    } catch (IOException e) {
        System.err.println("${RED}Error: ${e.message}${RESET}")
        System.exit(1)
    }
    int code = resp[0]
    def result = resp[1]
    String state
    String reason
    if (code == 200) {
        state = result.status != null ? result.status.toString() : (result.valid == true ? 'active' : 'invalid')
        reason = "status ${state}"
    } else if (code == 401) {
        reason = result.error != null ? result.error.toString() : 'unauthorized'
        state = (reason in [':expired', 'expired']) ? 'expired' : ((reason in [':suspended', 'suspended']) ? 'suspended' : 'invalid')
    } else {
        def msg = result.error ?: result.message
        System.err.println("${RED}Error: HTTP ${code}${msg ? ' ' + msg : ''}${RESET}")
        System.exit(4)
    }

    if (state == 'expired') {
        println("${RED}Expired${RESET}")
        println("Public Key: ${publicKey}")
        println("${YELLOW}To buy credit: Visit ${PORTAL_BASE}/buy-credit?key=${publicKey}${RESET}")
        System.exit(3)
    } else if (state == 'suspended') {
        println("${RED}Suspended${RESET}")
        println("Public Key: ${publicKey}")
        System.exit(3)
    } else if (state != 'active') {
        println("${RED}Invalid${RESET}")
        println("Public Key: ${publicKey}")
        println("Reason: ${reason}")
        System.exit(3)
    }

    // Billing (ticket #155): billing, else derived from deprecated tier
    String billing = 'N/A'
    if (result.billing instanceof String && result.billing) {
        billing = result.billing
    } else if (result.tier instanceof Number) {
        long t = result.tier as long
        billing = t == -1 ? 'free' : (t == 0 ? 'demo' : 'credit')
    }
    def concurrency = result.concurrency != null ? (result.concurrency instanceof Number ? (result.concurrency as long).toString() : result.concurrency.toString()) : 'N/A'
    def status = result.status != null ? result.status.toString() : 'N/A'
    def expires = 'N/A'
    def remaining = 'N/A'
    if (result.valid_through instanceof Number) {
        long secs = ((result.valid_through as long) / 1000) as long
        expires = java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss'Z'")
            .withZone(java.time.ZoneOffset.UTC).format(java.time.Instant.ofEpochSecond(secs))
        long left = secs - ((System.currentTimeMillis() / 1000) as long)
        remaining = left <= 0 ? 'expired' : "${(left / 86400) as long}d ${((left % 86400) / 3600) as long}h ${((left % 3600) / 60) as long}m"
    }

    println("${GREEN}Valid${RESET}")
    println("Public Key: ${publicKey}")
    println("Billing: ${billing}")
    println("Concurrency: ${concurrency}")
    if (billing == 'credit' && result.credit_balance_usd != null) {
        println("Credit: \$${result.credit_balance_usd}")
    }
    println("Status: ${status}")
    println("Expires: ${expires}")
    println("Time Remaining: ${remaining}")
}

def printServiceCronResult(String heading, def output, boolean asJson) {
    if (asJson) {
        println(JsonOutput.toJson(output))
        return
    }
    println("${GREEN}${heading}${RESET}")
    if (output instanceof Map) {
        def sid = firstId(output, ['service_id', 'id'])
        if (sid != null) println("Service ID: ${sid}")
        if (output.entries instanceof List) {
            if (output.entries.isEmpty()) {
                println("Entries: (none)")
            } else {
                println("Entries (${output.entries.size()}):")
                output.entries.each { item ->
                    if (item instanceof Map) {
                        println("  ${item.schedule ?: ''}  ${item.command ?: ''}")
                    } else {
                        println("  ${item}")
                    }
                }
            }
        }
        if (output.next_run != null) println("Next run: ${output.next_run}")
        if (output.unattended_runs != null) println("Unattended runs: ${output.unattended_runs}")
        if (output.max_unattended != null) println("Max unattended: ${output.max_unattended}")
        if (output.paused != null) println("Paused: ${output.paused}")
        if (output.status != null) println("Status: ${output.status}")
        if (output.message != null) println("Message: ${output.message}")
    }
}

def cmdService(args) {
    int forkCronCount = 0
    if (args.serviceFork != null) forkCronCount++
    if (args.serviceCron != null) forkCronCount++
    if (args.serviceCronSet != null) forkCronCount++
    if (args.serviceCronSync != null) forkCronCount++
    if (args.serviceCronClear != null) forkCronCount++
    if (forkCronCount > 1) {
        System.err.println("${RED}Error: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive${RESET}")
        System.exit(1)
    }

    Integer parsedMaxUnattended = null
    if (args.serviceMaxUnattended != null) {
        if (args.serviceCronSet == null && args.serviceCronSync == null) {
            System.err.println("${RED}Error: --max-unattended applies only to --cron-set or --cron-sync${RESET}")
            System.exit(1)
        }
        try {
            parsedMaxUnattended = validateMaxUnattended(args.serviceMaxUnattended)
        } catch (IllegalArgumentException e) {
            System.err.println("${RED}Error: ${e.message}${RESET}")
            System.exit(1)
        }
    }

    if (args.serviceNoStart && !args.serviceFork) {
        System.err.println("${RED}Error: --no-start applies to --fork${RESET}")
        System.exit(1)
    }

    if (args.serviceCron != null || args.serviceCronSet != null || args.serviceCronSync != null || args.serviceCronClear != null) {
        def targetId = args.serviceCron ?: (args.serviceCronSet ?: (args.serviceCronSync ?: args.serviceCronClear))
        try {
            pathId(targetId, 'service ID')
            if (args.serviceCronSet != null) {
                if (args.serviceCronSchedule == null || args.serviceCronSchedule.trim().isEmpty()
                    || args.serviceCronCommand == null || args.serviceCronCommand.trim().isEmpty()) {
                    throw new IllegalArgumentException("Schedule and command are required")
                }
            }
        } catch (IllegalArgumentException e) {
            System.err.println("${RED}Error: ${e.message}${RESET}")
            System.exit(1)
        }
        def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)
        def cronOpts = [publicKey: publicKey, secretKey: secretKey]
        if (parsedMaxUnattended != null) cronOpts.max_unattended = parsedMaxUnattended
        if (args.serviceCron != null) {
            def output = serviceCronGet(args.serviceCron, cronOpts)
            printServiceCronResult("Service cron", output, args.jsonOutput)
        } else if (args.serviceCronSet != null) {
            def output = serviceCronSet(args.serviceCronSet, args.serviceCronSchedule, args.serviceCronCommand, cronOpts)
            printServiceCronResult("Service cron updated", output, args.jsonOutput)
        } else if (args.serviceCronSync != null) {
            def output = serviceCronSync(args.serviceCronSync, cronOpts)
            printServiceCronResult("Service cron synced", output, args.jsonOutput)
        } else {
            def output = serviceCronClear(args.serviceCronClear, cronOpts)
            printServiceCronResult("Service cron cleared", output, args.jsonOutput)
        }
        return
    }

    if (args.serviceFork != null) {
        try {
            pathId(args.serviceFork, 'service ID')
        } catch (IllegalArgumentException e) {
            System.err.println("${RED}Error: ${e.message}${RESET}")
            System.exit(1)
        }
        def forkOpts = [:]
        if (args.serviceName != null && !args.serviceName.isEmpty()) {
            forkOpts.name = args.serviceName
        }
        if (args.servicePorts != null) {
            try {
                forkOpts.ports = parsePorts(args.servicePorts)
            } catch (IllegalArgumentException e) {
                System.err.println("${RED}Error: ${e.message}${RESET}")
                System.exit(1)
            }
        }
        if (args.vcpuSpecified) {
            forkOpts.vcpu = args.vcpu
        }
        if (args.network != null) {
            if (!(args.network in ['zerotrust', 'semitrusted'])) {
                System.err.println("${RED}Error: --network must be zerotrust or semitrusted${RESET}")
                System.exit(1)
            }
            forkOpts.network_mode = args.network
        }
        if (args.serviceNoStart) {
            forkOpts.start = false
        }
        def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)
        forkOpts.publicKey = publicKey
        forkOpts.secretKey = secretKey
        def output = serviceFork(args.serviceFork, forkOpts)
        if (args.jsonOutput) {
            println(JsonOutput.toJson(output))
        } else {
            def newId = firstId(output, ['service_id', 'id'])
            println("${GREEN}Service forked: ${newId ?: 'N/A'}${RESET}")
            if (output.name != null) println("Name: ${output.name}")
            if (output.forked_from != null) println("Forked from: ${output.forked_from}")
            if (output.status != null) println("Status: ${output.status}")
            if (output.url != null) println("URL: ${output.url}")
        }
        return
    }

    def (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex ?: -1)

    if (args.serviceSnapshot) {
        def payload = [:]
        if (args.serviceSnapshotName) payload.name = args.serviceSnapshotName
        if (args.serviceHot) payload.hot = true
        def output = apiRequest("/services/${pathId(args.serviceSnapshot, 'service ID')}/snapshot", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Snapshot created${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.serviceRestore) {
        def output = apiRequest("/snapshots/${pathId(args.serviceRestore, 'snapshot ID')}/restore", 'POST', [:], publicKey, secretKey)
        println("${GREEN}Service restored from snapshot${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.serviceList) {
        def output = apiRequest('/services', 'GET', null, publicKey, secretKey)
        def services = output.services ?: []
        if (services.isEmpty()) {
            println("No services")
        } else {
            println(String.format("%-20s %-15s %-10s %-15s %s", "ID", "Name", "Status", "Ports", "Domains"))
            services.each { s ->
                def ports = (s.ports ?: []).join(',')
                def domains = (s.custom_domains ?: s.domains ?: []).join(',')
                println(String.format("%-20s %-15s %-10s %-15s %s",
                    s.id ?: '', s.name ?: '', s.status ?: '', ports, domains))
            }
        }
        return
    }

    if (args.serviceInfo) {
        def output = apiRequest("/services/${pathId(args.serviceInfo, 'service ID')}", 'GET', null, publicKey, secretKey)
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.serviceLogs) {
        def output = apiRequest("/services/${pathId(args.serviceLogs, 'service ID')}/logs?all=true", 'GET', null, publicKey, secretKey)
        println(output.log ?: output.logs ?: '')
        return
    }

    if (args.serviceTail) {
        def output = apiRequest("/services/${pathId(args.serviceTail, 'service ID')}/logs", 'GET', null, publicKey, secretKey)
        println(output.log ?: output.logs ?: '')
        return
    }

    if (args.serviceSleep) {
        apiRequest("/services/${pathId(args.serviceSleep, 'service ID')}/freeze", 'POST', null, publicKey, secretKey)
        println("${GREEN}Service frozen: ${args.serviceSleep}${RESET}")
        return
    }

    if (args.serviceWake) {
        apiRequest("/services/${pathId(args.serviceWake, 'service ID')}/unfreeze", 'POST', null, publicKey, secretKey)
        println("${GREEN}Service unfreezing: ${args.serviceWake}${RESET}")
        return
    }

    if (args.serviceLock) {
        serviceLock(args.serviceLock, [publicKey: publicKey, secretKey: secretKey])
        println("${GREEN}Service locked: ${args.serviceLock}${RESET}")
        return
    }

    if (args.serviceUnlock) {
        serviceUnlock(args.serviceUnlock, [publicKey: publicKey, secretKey: secretKey])
        println("${GREEN}Service unlocked: ${args.serviceUnlock}${RESET}")
        return
    }

    if (args.serviceDestroy) {
        executeDestructive("/services/${pathId(args.serviceDestroy, 'service ID')}", 'DELETE', null, publicKey, secretKey)
        println("${GREEN}Service destroyed: ${args.serviceDestroy}${RESET}")
        return
    }

    if (args.serviceRedeploy) {
        def payload = [:]
        if (args.serviceBootstrap) payload.bootstrap = args.serviceBootstrap
        if (args.serviceBootstrapFile) {
            def file = new File(args.serviceBootstrapFile)
            if (file.exists()) {
                payload.bootstrap_content = file.text
            } else {
                System.err.println("${RED}Error: Bootstrap file not found: ${args.serviceBootstrapFile}${RESET}")
                System.exit(1)
            }
        }
        if (args.files || args.filePaths) {
            payload.input_files = buildInputFiles(args.files, args.filePaths)
        }
        apiRequest("/services/${pathId(args.serviceRedeploy, 'service ID')}/redeploy", 'POST', payload, publicKey, secretKey)
        println("${GREEN}Service redeploying: ${args.serviceRedeploy}${RESET}")
        return
    }

    if (args.serviceResize) {
        if (args.vcpu < 1 || args.vcpu > 8) {
            System.err.println("${RED}Error: --resize requires --vcpu N (1-8)${RESET}")
            System.exit(1)
        }
        apiRequestPatch("/services/${pathId(args.serviceResize, 'service ID')}", [vcpu: args.vcpu], publicKey, secretKey)
        def ram = args.vcpu * 2
        println("${GREEN}Service resized to ${args.vcpu} vCPU, ${ram} GB RAM${RESET}")
        return
    }

    if (args.serviceAddDomain != null || args.serviceRemoveDomain != null || args.serviceSetDomains != null) {
        def targetId = args.serviceAddDomain != null ? args.serviceAddDomain
            : (args.serviceRemoveDomain != null ? args.serviceRemoveDomain : args.serviceSetDomains)
        def flag = args.serviceAddDomain != null ? '--add-domain'
            : (args.serviceRemoveDomain != null ? '--remove-domain' : '--set-domains')
        def action = args.serviceAddDomain != null ? 'add'
            : (args.serviceRemoveDomain != null ? 'remove' : 'custom_domains')
        if (args.serviceDomains == null) {
            System.err.println("${RED}Error: --domains required with ${flag}${RESET}")
            System.exit(1)
        }
        def domainList = args.serviceDomains.split(',').collect { it.trim() }.findAll { !it.isEmpty() }
        if (action != 'custom_domains' && domainList.isEmpty()) {
            System.err.println("${RED}Error: --domains requires at least one domain with ${flag}${RESET}")
            System.exit(1)
        }
        def output = apiRequest("/services/${pathId(targetId, 'service ID')}/domains", 'PUT', [(action): domainList], publicKey, secretKey)
        println("${GREEN}Service domains updated: ${targetId}${RESET}")
        println(JsonOutput.prettyPrint(JsonOutput.toJson(output)))
        return
    }

    if (args.serviceSetUnfreezeOnDemand != null) {
        if (args.serviceUnfreezeOnDemandValue == null) {
            System.err.println("${RED}Error: --set-unfreeze-on-demand requires ID and true|false${RESET}")
            System.exit(1)
        }
        def rawVal = args.serviceUnfreezeOnDemandValue
        def enabledStr = rawVal.toLowerCase(java.util.Locale.ROOT)
        boolean enabled
        if (enabledStr == 'true' || enabledStr == '1') {
            enabled = true
        } else if (enabledStr == 'false' || enabledStr == '0') {
            enabled = false
        } else {
            System.err.println("${RED}Error: --set-unfreeze-on-demand requires true|false (or 1|0), got: ${rawVal}${RESET}")
            System.exit(1)
        }
        apiRequestPatch("/services/${pathId(args.serviceSetUnfreezeOnDemand, 'service ID')}", [unfreeze_on_demand: enabled], publicKey, secretKey)
        println("${GREEN}Service unfreeze_on_demand set to ${enabled}: ${args.serviceSetUnfreezeOnDemand}${RESET}")
        return
    }

    if (args.serviceSetShowFreezePage != null) {
        boolean enabled = args.serviceShowFreezePageValue != null ? args.serviceShowFreezePageValue : true
        apiRequestPatch("/services/${pathId(args.serviceSetShowFreezePage, 'service ID')}", [show_freeze_page: enabled], publicKey, secretKey)
        println("${GREEN}Service show_freeze_page set to ${enabled}: ${args.serviceSetShowFreezePage}${RESET}")
        return
    }

    if (args.serviceExecute) {
        def output = apiRequest("/services/${pathId(args.serviceExecute, 'service ID')}/execute", 'POST',
            [command: args.serviceCommand], publicKey, secretKey)
        output = awaitServiceExecJob(output, publicKey, secretKey)
        if (output.stdout) print("${BLUE}${output.stdout}${RESET}")
        if (output.stderr) System.err.print("${RED}${output.stderr}${RESET}")
        def rc = (output.exit_code instanceof Number) ? ((Number) output.exit_code).intValue() : 0
        if (rc == 0 && (output.status?.toString() in ['failed', 'timeout', 'cancelled'])) rc = 1
        if (rc != 0) System.exit(rc > 0 && rc < 256 ? rc : 1)
        return
    }

    if (args.serviceDumpBootstrap) {
        System.err.println("Fetching bootstrap script from ${args.serviceDumpBootstrap}...")
        def output = apiRequest("/services/${pathId(args.serviceDumpBootstrap, 'service ID')}/execute", 'POST',
            [command: 'cat /tmp/bootstrap.sh'], publicKey, secretKey)
        output = awaitServiceExecJob(output, publicKey, secretKey)

        if (output.stdout) {
            if (args.serviceDumpFile) {
                try {
                    // Refuse symlinks; write atomically via a 0600 temp file that is
                    // set owner-executable (0700) BEFORE our rename (no post-rename chmod).
                    def dumpTarget = new File(args.serviceDumpFile.toString())
                    writePrivateAtomicBytes(dumpTarget, output.stdout.toString().getBytes('UTF-8'), 'rwx------')
                    println("Bootstrap saved to ${args.serviceDumpFile}")
                } catch (Exception e) {
                    System.err.println("${RED}Error: Could not write to ${args.serviceDumpFile}: ${e.message}${RESET}")
                    System.exit(1)
                }
            } else {
                print(output.stdout)
            }
        } else {
            System.err.println("${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}")
            System.exit(1)
        }
        return
    }

    if (args.serviceName) {
        def payload = [name: args.serviceName]

        if (args.servicePorts != null) {
            payload.ports = parsePorts(args.servicePorts)
        }
        if (args.serviceDomains) {
            def domainList = args.serviceDomains.split(',').collect { it.trim() }.findAll { it }
            if (domainList) payload.custom_domains = domainList
        }
        if (args.serviceType) payload.service_type = args.serviceType
        if (args.serviceBootstrap) payload.bootstrap = args.serviceBootstrap
        if (args.serviceBootstrapFile) {
            def file = new File(args.serviceBootstrapFile)
            if (file.exists()) {
                payload.bootstrap_content = file.text
            } else {
                System.err.println("${RED}Error: Bootstrap file not found: ${args.serviceBootstrapFile}${RESET}")
                System.exit(1)
            }
        }
        if (args.network) payload.network_mode = args.network
        if (args.vcpu > 0) payload.vcpu = args.vcpu
        if (args.targetOs) payload.os = args.targetOs
        if (args.serviceUnfreezeOnDemand) payload.unfreeze_on_demand = true

        if (args.files || args.filePaths) {
            payload.input_files = buildInputFiles(args.files, args.filePaths)
        }

        def output = apiRequest('/services', 'POST', payload, publicKey, secretKey)
        def serviceId = firstId(output, ['service_id', 'id'])
        println("${GREEN}Service created: ${serviceId ?: 'unknown'}${RESET}")
        println("Name: ${output.name ?: ''}")
        if (output.url) println("URL: ${output.url}")

        // Auto-set vault if -e or --env-file provided
        if (serviceId && (args.svcEnvs || args.svcEnvFile)) {
            def envContent = buildEnvContent(args.svcEnvs, args.svcEnvFile)
            if (envContent) {
                if (serviceEnvSet(serviceId, envContent, publicKey, secretKey)) {
                    println("${GREEN}Vault configured for service ${serviceId}${RESET}")
                }
            }
        }
        return
    }

    System.err.println("${RED}Error: Specify --name to create a service, or use --list, --info, etc.${RESET}")
    System.exit(1)
}

/** Parse a --os CLI value; exits non-zero with an error before any request when invalid. */
def parseOsFlag(value) {
    if (!value) {
        System.err.println("${RED}Error: --os requires a value: linux or freebsd${RESET}")
        System.exit(2)
    }
    try {
        return normalizeOs(value)
    } catch (IllegalArgumentException e) {
        System.err.println("${RED}Error: invalid --os '${value}' (expected linux or freebsd)${RESET}")
        System.exit(2)
    }
}

def buildInputFiles(List<String> files, List<String> filePaths, boolean useContentBase64 = false) {
    def result = []
    def contentKey = useContentBase64 ? 'contentBase64' : 'content'
    files.each { filepath ->
        def f = new File(filepath)
        if (!f.exists()) {
            System.err.println("${RED}Error: Input file not found: ${filepath}${RESET}")
            System.exit(1)
        }
        def entry = [filename: f.name]
        entry[contentKey] = f.bytes.encodeBase64().toString()
        result << entry
    }
    filePaths.each { filepath ->
        def f = new File(filepath)
        if (!f.exists()) {
            System.err.println("${RED}Error: Input file not found: ${filepath}${RESET}")
            System.exit(1)
        }
        def entry = [filename: filepath]
        entry[contentKey] = f.bytes.encodeBase64().toString()
        result << entry
    }
    return result
}

def parseArgs(argv) {
    def args = new Args()
    def i = 0
    def requireArg = { flagName ->
        if (i + 1 >= argv.size()) {
            System.err.println("${RED}Error: ${flagName} requires a value${RESET}")
            System.exit(1)
        }
        return argv[++i]
    }
    while (i < argv.size()) {
        def curFlag = argv[i]
        switch (curFlag) {
            case 'languages':
                args.command = 'languages'
                break
            case 'session':
                args.command = 'session'
                break
            case 'service':
                args.command = 'service'
                break
            case 'env':
                if (args.command == 'service' && i + 2 < argv.size()) {
                    args.envAction = argv[++i]
                    args.envTarget = argv[++i]
                }
                break
            case 'snapshot':
                args.command = 'snapshot'
                break
            case 'image':
                args.command = 'image'
                break
            case 'key':
                args.command = 'key'
                break
            case '-s':
                args.inlineLang = requireArg(curFlag)
                break
            case '-k':
            case '--api-key':
                args.apiKey = requireArg(curFlag)
                break
            case '-p':
            case '--public-key':
                args.apiKey = requireArg(curFlag)  // For compatibility
                break
            case '--account':
                def rawAcct = requireArg(curFlag)
                def parsedAcct = parseAccountIndex(rawAcct)
                if (parsedAcct < 0) {
                    System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                    System.exit(1)
                }
                args.accountIndex = parsedAcct
                break
            case '-n':
            case '--network':
                args.network = requireArg(curFlag)
                break
            case '-v':
            case '--vcpu':
                if (i + 1 >= argv.size()) {
                    System.err.println("${RED}Error: ${curFlag} requires a vCPU count (1-8)${RESET}")
                    System.exit(1)
                }
                def rawVcpu = argv[++i]
                if (!rawVcpu.isInteger()) {
                    System.err.println("${RED}Error: vCPU must be an integer between 1 and 8${RESET}")
                    System.exit(1)
                }
                def parsedVcpu = rawVcpu.toInteger()
                if (parsedVcpu < 1 || parsedVcpu > 8) {
                    System.err.println("${RED}Error: vCPU must be an integer between 1 and 8${RESET}")
                    System.exit(1)
                }
                args.vcpu = parsedVcpu
                args.vcpuSpecified = true
                break
            case '-e':
            case '--env':
                def envVal = requireArg(curFlag)
                args.env << envVal
                if (args.command == 'service') {
                    args.svcEnvs << envVal
                }
                break
            case '--env-file':
                args.svcEnvFile = requireArg(curFlag)
                break
            case '-f':
            case '--file':
            case '--files':
                args.files << requireArg(curFlag)
                break
            case '-F':
            case '--file-path':
                args.filePaths << requireArg(curFlag)
                break
            case '-a':
            case '--artifacts':
                args.artifacts = true
                break
            case '-o':
            case '--output':
            case '--output-dir':
                args.outputDir = requireArg(curFlag)
                break
            case '-l':
            case '--list':
                if (args.command == 'session') args.sessionList = true
                else if (args.command == 'service') args.serviceList = true
                else if (args.command == 'snapshot') args.snapshotList = true
                else if (args.command == 'image') args.imageList = true
                break
            case '--shell':
                def shellVal = requireArg(curFlag)
                if (args.command == 'snapshot') args.snapshotShell = shellVal
                else args.sessionShell = shellVal
                break
            case '--kill':
                args.sessionKill = requireArg(curFlag)
                break
            case '--tmux':
                args.sessionTmux = true
                break
            case '--screen':
                args.sessionScreen = true
                break
            case '--boost':
                if (i + 1 >= argv.size()) {
                    System.err.println("${RED}Error: --boost requires a session ID${RESET}")
                    System.exit(1)
                }
                args.sessionBoost = argv[++i]
                break
            case '--unboost':
                if (i + 1 >= argv.size()) {
                    System.err.println("${RED}Error: --unboost requires a session ID${RESET}")
                    System.exit(1)
                }
                args.sessionUnboost = argv[++i]
                break
            case '--snapshot':
                def snapId = requireArg(curFlag)
                if (args.command == 'session') args.sessionSnapshot = snapId
                else if (args.command == 'service') args.serviceSnapshot = snapId
                break
            case '--restore':
                def restoreId = requireArg(curFlag)
                if (args.command == 'session') args.sessionRestore = restoreId
                else if (args.command == 'service') args.serviceRestore = restoreId
                break
            case '--from':
                def fromId = requireArg(curFlag)
                if (args.command == 'session') args.sessionFrom = fromId
                else if (args.command == 'service') args.serviceFrom = fromId
                break
            case '--snapshot-name':
                def snapName = requireArg(curFlag)
                if (args.command == 'session') args.sessionSnapshotName = snapName
                else if (args.command == 'service') args.serviceSnapshotName = snapName
                break
            case '--hot':
                if (args.command == 'session') args.sessionHot = true
                else if (args.command == 'service') args.serviceHot = true
                break
            case '--info':
                def infoId = requireArg(curFlag)
                if (args.command == 'snapshot') args.snapshotInfo = infoId
                else if (args.command == 'image') args.imageInfo = infoId
                else args.serviceInfo = infoId
                break
            case '--delete':
                def deleteId = requireArg(curFlag)
                if (args.command == 'snapshot') args.snapshotDelete = deleteId
                else if (args.command == 'image') args.imageDelete = deleteId
                break
            case '--clone':
                def cloneId = requireArg(curFlag)
                if (args.command == 'image') args.imageClone = cloneId
                else args.snapshotClone = cloneId
                break
            case '--lock':
                if (i + 1 >= argv.size()) {
                    System.err.println("${RED}Error: --lock requires an ID${RESET}")
                    System.exit(1)
                }
                def lockId = argv[++i]
                if (args.command == 'service') args.serviceLock = lockId
                else if (args.command == 'snapshot') args.snapshotLock = lockId
                else if (args.command == 'image') args.imageLock = lockId
                break
            case '--unlock':
                if (i + 1 >= argv.size()) {
                    System.err.println("${RED}Error: --unlock requires an ID${RESET}")
                    System.exit(1)
                }
                def unlockId = argv[++i]
                if (args.command == 'service') args.serviceUnlock = unlockId
                else if (args.command == 'snapshot') args.snapshotUnlock = unlockId
                else if (args.command == 'image') args.imageUnlock = unlockId
                break
            case '--publish':
                if (args.command == 'image') args.imagePublish = requireArg(curFlag)
                break
            case '--source-type':
                args.imageSourceType = requireArg(curFlag)
                break
            case '--visibility':
                if (args.command == 'image') {
                    args.imageVisibility = requireArg(curFlag)
                    if (i + 1 < argv.size() && !argv[i + 1].startsWith('-')) {
                        args.imageVisibilityMode = argv[++i]
                    }
                }
                break
            case '--spawn':
                if (args.command == 'image') args.imageSpawn = requireArg(curFlag)
                break
            case '--owned':
            case '--shared':
            case '--public':
                if (args.command == 'image') args.imageFilter = curFlag.substring(2)
                break
            case '--description':
                args.imageDescription = requireArg(curFlag)
                break
            case '--grant':
            case '--revoke':
            case '--transfer':
                if (i + 2 >= argv.size()) {
                    System.err.println("${RED}Error: ${curFlag} requires ID and API key${RESET}")
                    System.exit(1)
                }
                def imgId = argv[++i]
                def imgKey = argv[++i]
                if (args.command == 'image') {
                    if (curFlag == '--grant') { args.imageGrant = imgId; args.imageGrantKey = imgKey }
                    else if (curFlag == '--revoke') { args.imageRevoke = imgId; args.imageRevokeKey = imgKey }
                    else { args.imageTransfer = imgId; args.imageTransferKey = imgKey }
                }
                break
            case '--trusted':
                if (args.command == 'image') args.imageTrusted = requireArg(curFlag)
                break
            case '--type':
                def typeVal = requireArg(curFlag)
                if (args.command == 'snapshot') args.snapshotType = typeVal
                else args.serviceType = typeVal
                break
            case '--name':
                def nameVal = requireArg(curFlag)
                if (args.command == 'snapshot') args.snapshotName = nameVal
                else if (args.command == 'image') args.imageName = nameVal
                else args.serviceName = nameVal
                break
            case '--ports':
                def portsVal = requireArg(curFlag)
                if (args.command == 'snapshot') args.snapshotPorts = portsVal
                else if (args.command == 'image') args.imagePorts = portsVal
                else args.servicePorts = portsVal
                break
            case '--domains':
                args.serviceDomains = requireArg(curFlag)
                break
            case '--bootstrap':
                args.serviceBootstrap = requireArg(curFlag)
                break
            case '--bootstrap-file':
                args.serviceBootstrapFile = requireArg(curFlag)
                break
            case '--logs':
                args.serviceLogs = requireArg(curFlag)
                break
            case '--tail':
                args.serviceTail = requireArg(curFlag)
                break
            case '--freeze':
                args.serviceSleep = requireArg(curFlag)
                break
            case '--unfreeze':
                args.serviceWake = requireArg(curFlag)
                break
            case '--destroy':
                args.serviceDestroy = requireArg(curFlag)
                break
            case '--redeploy':
                args.serviceRedeploy = requireArg(curFlag)
                break
            case '--resize':
                args.serviceResize = requireArg(curFlag)
                break
            case '--fork':
                if (i + 1 >= argv.size() || !argv[i + 1] || argv[i + 1].startsWith('-')) {
                    System.err.println("${RED}Error: --fork requires a service ID${RESET}")
                    System.exit(1)
                }
                args.serviceFork = argv[++i]
                break
            case '--no-start':
                args.serviceNoStart = true
                break
            case '--cron':
                if (i + 1 >= argv.size() || !argv[i + 1] || argv[i + 1].startsWith('-')) {
                    System.err.println("${RED}Error: --cron requires a service ID${RESET}")
                    System.exit(1)
                }
                args.serviceCron = argv[++i]
                break
            case '--cron-set':
                if (i + 3 >= argv.size() || !argv[i + 1] || argv[i + 1].startsWith('-')) {
                    System.err.println("${RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND${RESET}")
                    System.exit(1)
                }
                args.serviceCronSet = argv[i + 1]
                args.serviceCronSchedule = argv[i + 2]
                args.serviceCronCommand = argv[i + 3]
                i += 3
                break
            case '--cron-sync':
                if (i + 1 >= argv.size() || !argv[i + 1] || argv[i + 1].startsWith('-')) {
                    System.err.println("${RED}Error: --cron-sync requires a service ID${RESET}")
                    System.exit(1)
                }
                args.serviceCronSync = argv[++i]
                break
            case '--cron-clear':
                if (i + 1 >= argv.size() || !argv[i + 1] || argv[i + 1].startsWith('-')) {
                    System.err.println("${RED}Error: --cron-clear requires a service ID${RESET}")
                    System.exit(1)
                }
                args.serviceCronClear = argv[++i]
                break
            case '--max-unattended':
                if (i + 1 >= argv.size() || argv[i + 1] == '') {
                    System.err.println("${RED}Error: --max-unattended requires an integer between 1 and 100${RESET}")
                    System.exit(1)
                }
                args.serviceMaxUnattended = argv[++i]
                break
            case '--add-domain':
                args.serviceAddDomain = requireArg(curFlag)
                break
            case '--remove-domain':
                args.serviceRemoveDomain = requireArg(curFlag)
                break
            case '--set-domains':
                args.serviceSetDomains = requireArg(curFlag)
                break
            case '--unfreeze-on-demand':
                args.serviceUnfreezeOnDemand = true
                break
            case '--set-unfreeze-on-demand':
                if (i + 2 >= argv.size()) {
                    System.err.println("${RED}Error: --set-unfreeze-on-demand requires ID and true|false${RESET}")
                    System.exit(1)
                }
                args.serviceSetUnfreezeOnDemand = argv[++i]
                args.serviceUnfreezeOnDemandValue = argv[++i]
                break
            case '--show-freeze-page':
            case '--no-show-freeze-page':
            case '--auto-unfreeze':
            case '--no-auto-unfreeze':
                if (i + 1 >= argv.size() || !argv[i + 1]) {
                    System.err.println("${RED}Error: ${curFlag} requires a service ID${RESET}")
                    System.exit(1)
                }
                def svcId = argv[++i]
                if (curFlag == '--show-freeze-page') {
                    args.serviceSetShowFreezePage = svcId
                    args.serviceShowFreezePageValue = true
                } else if (curFlag == '--no-show-freeze-page') {
                    args.serviceSetShowFreezePage = svcId
                    args.serviceShowFreezePageValue = false
                } else if (curFlag == '--auto-unfreeze') {
                    args.serviceSetUnfreezeOnDemand = svcId
                    args.serviceUnfreezeOnDemandValue = 'true'
                } else {
                    args.serviceSetUnfreezeOnDemand = svcId
                    args.serviceUnfreezeOnDemandValue = 'false'
                }
                break
            case '--execute':
                args.serviceExecute = requireArg(curFlag)
                break
            case '--command':
                args.serviceCommand = requireArg(curFlag)
                break
            case '--dump-bootstrap':
                args.serviceDumpBootstrap = requireArg(curFlag)
                break
            case '--dump-file':
                args.serviceDumpFile = requireArg(curFlag)
                break
            case '--buy-credit':
                args.keyBuyCredit = true
                break
            case '--rotate':
                args.keyRotate = true
                break
            case '--otp':
                args.keyOtp = requireArg(curFlag)
                break
            case '--json':
                args.jsonOutput = true
                break
            case '--os':
                args.targetOs = parseOsFlag(i + 1 < argv.size() ? argv[++i] : null)
                break
            default:
                if (curFlag.startsWith('--os=')) {
                    args.targetOs = parseOsFlag(curFlag.substring('--os='.length()))
                } else if (curFlag.startsWith('--fork=')) {
                    def v = curFlag.substring('--fork='.length())
                    if (!v) {
                        System.err.println("${RED}Error: --fork requires a service ID${RESET}")
                        System.exit(1)
                    }
                    args.serviceFork = v
                } else if (curFlag.startsWith('--cron=')) {
                    def v = curFlag.substring('--cron='.length())
                    if (!v) {
                        System.err.println("${RED}Error: --cron requires a service ID${RESET}")
                        System.exit(1)
                    }
                    args.serviceCron = v
                } else if (curFlag.startsWith('--cron-sync=')) {
                    def v = curFlag.substring('--cron-sync='.length())
                    if (!v) {
                        System.err.println("${RED}Error: --cron-sync requires a service ID${RESET}")
                        System.exit(1)
                    }
                    args.serviceCronSync = v
                } else if (curFlag.startsWith('--cron-clear=')) {
                    def v = curFlag.substring('--cron-clear='.length())
                    if (!v) {
                        System.err.println("${RED}Error: --cron-clear requires a service ID${RESET}")
                        System.exit(1)
                    }
                    args.serviceCronClear = v
                } else if (curFlag.startsWith('--max-unattended=')) {
                    def v = curFlag.substring('--max-unattended='.length())
                    if (!v) {
                        System.err.println("${RED}Error: --max-unattended requires an integer between 1 and 100${RESET}")
                        System.exit(1)
                    }
                    args.serviceMaxUnattended = v
                } else if (curFlag.startsWith('--name=')) {
                    def v = curFlag.substring('--name='.length())
                    if (args.command == 'snapshot') args.snapshotName = v
                    else if (args.command == 'image') args.imageName = v
                    else args.serviceName = v
                } else if (curFlag.startsWith('--ports=')) {
                    def v = curFlag.substring('--ports='.length())
                    if (args.command == 'snapshot') args.snapshotPorts = v
                    else if (args.command == 'image') args.imagePorts = v
                    else args.servicePorts = v
                } else if (curFlag.startsWith('--network=')) {
                    args.network = curFlag.substring('--network='.length())
                } else if (curFlag.startsWith('--vcpu=')) {
                    def rawVcpu = curFlag.substring('--vcpu='.length())
                    if (!rawVcpu.isInteger()) {
                        System.err.println("${RED}Error: vCPU must be an integer between 1 and 8${RESET}")
                        System.exit(1)
                    }
                    def parsedVcpu = rawVcpu.toInteger()
                    if (parsedVcpu < 1 || parsedVcpu > 8) {
                        System.err.println("${RED}Error: vCPU must be an integer between 1 and 8${RESET}")
                        System.exit(1)
                    }
                    args.vcpu = parsedVcpu
                    args.vcpuSpecified = true
                } else if (curFlag.startsWith('--account=')) {
                    def parsedAcct = parseAccountIndex(curFlag.substring('--account='.length()))
                    if (parsedAcct < 0) {
                        System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                        System.exit(1)
                    }
                    args.accountIndex = parsedAcct
                } else if (curFlag.startsWith('-')) {
                    System.err.println("${RED}Unknown option: ${curFlag}${RESET}")
                    System.exit(1)
                } else {
                    args.sourceFile = curFlag
                }
        }
        i++
    }
    return args
}

def printHelp() {
    println '''unsandbox SDK for Groovy - Execute code in secure sandboxes
https://unsandbox.com | https://api.unsandbox.com/openapi

Usage: groovy un.groovy [options] <source_file>
       groovy un.groovy -s <language> '<code>'
       groovy un.groovy session [options]
       groovy un.groovy service [options]
       groovy un.groovy service env <action> <service_id> [options]
       groovy un.groovy image [options]
       groovy un.groovy languages [--json]
       groovy un.groovy key [options]

Execute options:
  -s LANG             Execute inline code with specified language
  -e KEY=VALUE        Set environment variable
  -f, --file FILE     Add input file
  -F, --file-path FILE  Add input file with path preserved
  -a                  Return artifacts
  -o, --output DIR    Output directory for artifacts (implies -a)
  -n MODE             Network mode (zerotrust/semitrusted)
  -v N                vCPU count (1-8)
  --os OS             Target OS: linux (default) or freebsd (execute, session, service)
  -k KEY              API key (legacy)
  -p KEY              Public key

Session options:
  --list              List active sessions
  --shell NAME        Shell/REPL to use
  --tmux              Enable persistence with tmux
  --screen            Enable persistence with screen
  --kill ID           Terminate session
  --boost ID          Boost session vCPU (optional -v/--vcpu N, default 2, range 1-8)
  --unboost ID        Unboost session back to 1 vCPU
  --snapshot ID       Create snapshot of session
  --restore ID        Restore session from snapshot

Service options:
  --list              List services
  --name NAME         Service name (creates service)
  --ports PORTS       Comma-separated ports
  --domains DOMAINS   Comma-separated custom domains
  --type TYPE         Service type
  --bootstrap CMD     Bootstrap command
  -e KEY=VALUE        Set env var in vault (when creating)
  --env-file FILE     Load env vars from file
  --info ID           Get service details
  --logs ID           Get all logs
  --tail ID           Get recent logs
  --freeze ID         Freeze service
  --unfreeze ID       Unfreeze service
  --destroy ID        Destroy service
  --redeploy ID       Redeploy service
  --resize ID         Resize service (requires --vcpu N)
  --fork ID           Fork service into a new service
  --no-start          Create fork without starting it (with --fork)
  --cron ID           Get service cron configuration and recent runs
  --cron-set ID SCHEDULE COMMAND  Set service cron entry
  --cron-sync ID      Sync cron entries from /etc/crontabs/root
  --cron-clear ID     Clear all cron entries for service
  --max-unattended N  Max unattended cron runs 1-100 (with --cron-set/--cron-sync)
  --json              Output raw JSON (with --fork/--cron*)
  --add-domain ID     Add custom domains (requires --domains)
  --remove-domain ID  Remove custom domains (requires --domains)
  --set-domains ID    Replace all custom domains (requires --domains)
  --unfreeze-on-demand
                      Enable auto-unfreeze on HTTP request (with --name)
  --set-unfreeze-on-demand ID true|false
                      Set unfreeze_on_demand for service
  --show-freeze-page ID
                      Show freeze page when service is frozen
  --no-show-freeze-page ID
                      Hide freeze page when service is frozen
  --auto-unfreeze ID  Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID
                      Disable auto-unfreeze on HTTP request
  --execute ID        Execute command in service
  --command CMD       Command to execute (with --execute)
  --dump-bootstrap ID Dump bootstrap script
  --dump-file FILE    File to save bootstrap

Vault commands:
  service env status <id>   Check vault status
  service env set <id>      Set vault (-e KEY=VAL or --env-file FILE)
  service env export <id>   Export vault contents
  service env delete <id>   Delete vault

Key options:
  --buy-credit        Open portal to buy credit
  --rotate            Rotate the key's secret (emailed one-time code)
  --otp CODE          Finish a rotation started without a terminal

Image options:
  --list              List images
  --owned             List images you own
  --shared            List images shared with you
  --public            List public images
  --info ID           Get image details
  --delete ID         Delete an image
  --lock ID           Lock image to prevent deletion
  --unlock ID         Unlock image
  --publish ID        Publish image from service/snapshot (requires --source-type)
  --source-type TYPE  Source type: service or snapshot
  --description TEXT  Image description (with --publish or --clone)
  --visibility ID MODE  Set visibility: private, unlisted, or public
  --spawn ID          Spawn new service from image
  --clone ID          Clone an image
  --grant ID KEY      Grant API key access to an image
  --revoke ID KEY     Revoke API key access to an image
  --trusted ID        List API keys trusted for an image
  --transfer ID KEY   Transfer image ownership to API key
  --name NAME         Name for spawned service or cloned image
  --ports PORTS       Ports for spawned service

Languages options:
  --json              Output as JSON array

Library Usage:
  import un
  def result = un.execute("python", 'print("Hello")')
  def client = new un.Client(publicKey: "unsb-pk-...", secretKey: "unsb-sk-...")
'''
}

// ============================================================================
// Main Execution (CLI)
// ============================================================================

// paas has its own flags (-n, -l, -f mean lines/level/follow there)
if (this.args) {
    int preIdx = 0
    int preAccount = -1
    while (preIdx < this.args.length) {
        String a = this.args[preIdx]
        if (a == '--account') {
            if (preIdx + 1 >= this.args.length) {
                System.err.println("${RED}Error: --account requires a non-negative integer${RESET}")
                System.exit(1)
            }
            int parsed = parseAccountIndex(this.args[preIdx + 1])
            if (parsed < 0) {
                System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                System.exit(1)
            }
            preAccount = parsed
            preIdx += 2
        } else if (a.startsWith('--account=')) {
            int parsed = parseAccountIndex(a.substring('--account='.length()))
            if (parsed < 0) {
                System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                System.exit(1)
            }
            preAccount = parsed
            preIdx += 1
        } else {
            break
        }
    }
    if (preIdx < this.args.length && this.args[preIdx] == 'paas') {
        System.exit(cmdPaas((this.args as List).subList(preIdx, this.args.length), preAccount))
    }
}

try {
    def args = parseArgs(this.args as List)

    if (args.command == 'languages') {
        cmdLanguages(args)
    } else if (args.command == 'session') {
        cmdSession(args)
    } else if (args.command == 'service') {
        if (args.envAction && args.envTarget) {
            cmdServiceEnv(args)
        } else {
            cmdService(args)
        }
    } else if (args.command == 'snapshot') {
        cmdSnapshot(args)
    } else if (args.command == 'image') {
        cmdImage(args)
    } else if (args.command == 'key') {
        if (args.keyRotate) {
            cmdKeyRotate(args)
        } else {
            cmdKey(args)
        }
    } else if (args.sourceFile || args.inlineLang) {
        cmdExecute(args)
    } else {
        printHelp()
        System.exit(1)
    }
} catch (APIError e) {
    System.err.println("${RED}${e.formatHint()}${RESET}")
    System.exit(1)
} catch (UnsandboxError e) {
    System.err.println("${RED}Error: ${e.message}${RESET}")
    System.exit(1)
} catch (Exception e) {
    System.err.println("${RED}Error: ${e.message}${RESET}")
    System.exit(1)
}
