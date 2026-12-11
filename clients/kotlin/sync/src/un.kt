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


// un.kt - Unsandbox CLI Client (Kotlin Implementation)
// Compile: kotlinc un.kt -include-runtime -d un.jar
// Run: java -jar un.jar [options] <source_file>
// Requires: UNSANDBOX_API_KEY environment variable

import java.io.File
import java.net.HttpURLConnection
import java.net.URL
import java.util.Base64
import kotlin.system.exitProcess
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

val API_BASE = (System.getenv("UNSANDBOX_API_URL")?.takeIf { it.isNotEmpty() } ?: "https://api.unsandbox.com").trimEnd('/')
val PORTAL_BASE = (System.getenv("UNSANDBOX_PORTAL_URL")?.takeIf { it.isNotEmpty() } ?: "https://unsandbox.com").trimEnd('/')
val LANGUAGES_CACHE_TTL = 3600L  // 1 hour in seconds
val BLUE = "\u001B[34m"
val RED = "\u001B[31m"
val GREEN = "\u001B[32m"
val YELLOW = "\u001B[33m"
val RESET = "\u001B[0m"

val EXT_MAP = mapOf(
    ".py" to "python",
    ".js" to "javascript", ".mjs" to "javascript", ".cjs" to "javascript",
    ".ts" to "typescript",
    ".rb" to "ruby",
    ".php" to "php",
    ".pl" to "perl", ".pm" to "perl",
    ".raku" to "raku", ".rakumod" to "raku", ".p6" to "raku", ".pl6" to "raku",
    ".sh" to "bash", ".bash" to "bash",
    ".r" to "r", ".R" to "r",
    ".lua" to "lua",
    ".go" to "go",
    ".rs" to "rust",
    ".c" to "c",
    ".cpp" to "cpp", ".cc" to "cpp", ".cxx" to "cpp",
    ".java" to "java",
    ".kt" to "kotlin", ".kts" to "kotlin",
    ".m" to "objc",
    ".cs" to "csharp",
    ".fs" to "fsharp", ".fsx" to "fsharp",
    ".hs" to "haskell",
    ".ml" to "ocaml",
    ".clj" to "clojure",
    ".scm" to "scheme", ".ss" to "scheme",
    ".erl" to "erlang",
    ".ex" to "elixir", ".exs" to "elixir",
    ".jl" to "julia",
    ".d" to "d",
    ".nim" to "nim",
    ".zig" to "zig",
    ".v" to "v",
    ".cr" to "crystal",
    ".dart" to "dart",
    ".groovy" to "groovy",
    ".f" to "fortran", ".f90" to "fortran", ".f95" to "fortran", ".f03" to "fortran", ".f08" to "fortran",
    ".lisp" to "commonlisp", ".cl" to "commonlisp",
    ".lsp" to "lumbda",
    ".cob" to "cobol", ".cbl" to "cobol",
    ".tcl" to "tcl",
    ".awk" to "awk",
    ".pro" to "prolog", ".p" to "prolog",
    ".4th" to "forth", ".forth" to "forth", ".fth" to "forth",
    ".ps1" to "powershell"
)

// Shebang interpreter basename to language (matches un.c shebang_interpreter_language)
val SHEBANG_MAP = mapOf(
    "perl6" to "raku", "raku" to "raku", "rakudo" to "raku",
    "perl" to "perl",
    "python" to "python", "python2" to "python", "python3" to "python",
    "pypy" to "python", "pypy3" to "python",
    "node" to "javascript", "nodejs" to "javascript",
    "tsx" to "typescript", "ts-node" to "typescript",
    "deno" to "deno",
    "lumbda" to "lumbda", "lumbda-py" to "lumbda", "lumbda-asm" to "lumbda",
    "pwsh" to "powershell", "powershell" to "powershell",
    "Rscript" to "r",
    "escript" to "erlang",
    "elixir" to "elixir",
    "ruby" to "ruby",
    "php" to "php",
    "lua" to "lua", "luajit" to "lua",
    "bash" to "bash", "sh" to "bash",
    "tclsh" to "tcl", "wish" to "tcl",
    "guile" to "scheme", "scheme" to "scheme",
    "sbcl" to "commonlisp", "clisp" to "commonlisp",
    "clojure" to "clojure", "bb" to "clojure",
    "crystal" to "crystal",
    "groovy" to "groovy",
    "awk" to "awk", "gawk" to "awk", "mawk" to "awk", "nawk" to "awk",
    "julia" to "julia",
    "dart" to "dart",
    "kotlin" to "kotlin",
    "swipl" to "prolog",
    "gforth" to "forth",
    "ocaml" to "ocaml",
    "runhaskell" to "haskell", "runghc" to "haskell"
)

/**
 * Exception thrown when an API request fails.
 *
 * Carries our API's own error message, an upgrade (top up credit) URL when
 * our API supplies one, and a retry hint (seconds) for 429 responses.
 */
class ApiException(
    message: String,
    val statusCode: Int,
    val responseBody: String,
    retryAfterHeader: String? = null
) : RuntimeException(message) {
    private val json: Map<String, Any> = parseErrorBody(responseBody)

    /** Our API's message (body "message", else "error"), or null. */
    val apiMessage: String? = nonEmptyString(json["message"]) ?: nonEmptyString(json["error"])

    /** Top-up URL (buy_credit_url, fund.card_url, or topup_url), or null. */
    val upgradeUrl: String? = nonEmptyString(json["buy_credit_url"])
        ?: nonEmptyString((json["fund"] as? Map<*, *>)?.get("card_url"))
        ?: nonEmptyString(json["topup_url"])

    /** Retry hint in seconds (Retry-After header or body retry_after_s / retry_after), or -1. */
    val retryAfterSeconds: Int = extractRetryAfter(retryAfterHeader, json)

    /** True for 402, and for 403 responses that ask for credit/payment. */
    val isCreditRequired: Boolean
        get() = statusCode == 402 || (statusCode == 403 && (upgradeUrl != null ||
            listOf("error", "code").any { k ->
                val v = json[k]?.toString()?.lowercase() ?: ""
                v.contains("credit") || v.contains("payment") || v.contains("insufficient")
            }))

    /** True for HTTP 429 (rate limited / concurrency limit). */
    val isRateLimited: Boolean
        get() = statusCode == 429

    /** Human-readable CLI hint: "Error: msg" plus top-up and retry lines when known. */
    fun formatHint(): String {
        val sb = StringBuilder("Error: ").append(apiMessage ?: "HTTP $statusCode")
        if (upgradeUrl != null) sb.append("\nTop up credit: ").append(upgradeUrl)
        if (statusCode == 429 && retryAfterSeconds >= 0) sb.append("\nRetry after ").append(retryAfterSeconds).append("s")
        return sb.toString()
    }

    companion object {
        /** Build an exception from an HTTP error response, surfacing our API message. */
        fun fromResponse(statusCode: Int, responseBody: String, retryAfterHeader: String? = null): ApiException {
            val json = parseErrorBody(responseBody)
            val msg = nonEmptyString(json["message"]) ?: nonEmptyString(json["error"])
            return ApiException("HTTP $statusCode" + (if (msg != null) " - $msg" else ""), statusCode, responseBody, retryAfterHeader)
        }

        private fun parseErrorBody(body: String): Map<String, Any> =
            if (body.trim().startsWith("{")) try { parseJson(body) } catch (e: Exception) { emptyMap() } else emptyMap()

        private fun nonEmptyString(v: Any?): String? = (v as? String)?.takeIf { it.isNotEmpty() }

        private fun extractRetryAfter(header: String?, json: Map<String, Any>): Int {
            header?.trim()?.toIntOrNull()?.let { if (it >= 0) return it }
            for (k in listOf("retry_after_s", "retry_after")) {
                val d = when (val v = json[k]) {
                    is Number -> v.toDouble()
                    is String -> v.toDoubleOrNull()
                    else -> null
                }
                if (d != null) return maxOf(0, Math.ceil(d).toInt())
            }
            return -1
        }
    }
}

/** Max consecutive 429 responses tolerated by poll loops before giving up. */
const val MAX_RATE_LIMIT_RETRIES = 10

/** Sleep before retrying a 429: Retry-After hint, else 2s doubling backoff, capped at 60s. */
fun rateLimitDelayMs(e: ApiException, attempt: Int): Long {
    val hinted = e.retryAfterSeconds
    val secs = if (hinted >= 0) hinted.toLong() else minOf(60L, 2L shl minOf(attempt, 5))
    return minOf(60L, maxOf(1L, secs)) * 1000L
}

/** Read an error response body ("" when absent) and raise an ApiException for it. */
fun httpError(connection: HttpURLConnection, body: String? = null): ApiException {
    val text = body ?: (connection.errorStream?.bufferedReader()?.readText() ?: "")
    return ApiException.fromResponse(connection.responseCode, text, connection.getHeaderField("Retry-After"))
}

data class Args(
    var command: String? = null,
    var sourceFile: String? = null,
    var apiKey: String? = null,
    var network: String? = null,
    var vcpu: Int = 0,
    var vcpuSpecified: Boolean = false,
    val env: MutableList<String> = mutableListOf(),
    val files: MutableList<String> = mutableListOf(),
    val filePaths: MutableList<String> = mutableListOf(),
    var artifacts: Boolean = false,
    var outputDir: String? = null,
    var sessionList: Boolean = false,
    var sessionShell: String? = null,
    var sessionKill: String? = null,
    var sessionBoost: String? = null,
    var sessionUnboost: String? = null,
    var sessionSnapshot: String? = null,
    var sessionTmux: Boolean = false,
    var sessionScreen: Boolean = false,
    var serviceList: Boolean = false,
    var serviceName: String? = null,
    var servicePorts: String? = null,
    var serviceDomains: String? = null,
    var serviceAddDomain: String? = null,
    var serviceRemoveDomain: String? = null,
    var serviceSetDomains: String? = null,
    var serviceType: String? = null,
    var serviceBootstrap: String? = null,
    var serviceBootstrapFile: String? = null,
    var serviceInfo: String? = null,
    var serviceLogs: String? = null,
    var serviceTail: String? = null,
    var serviceSleep: String? = null,
    var serviceWake: String? = null,
    var serviceLock: String? = null,
    var serviceUnlock: String? = null,
    var serviceDestroy: String? = null,
    var serviceRedeploy: String? = null,
    var serviceSnapshot: String? = null,
    var snapshotList: Boolean = false,
    var snapshotInfo: String? = null,
    var snapshotDelete: String? = null,
    var snapshotLock: String? = null,
    var snapshotUnlock: String? = null,
    var snapshotRestore: String? = null,
    var snapshotClone: String? = null,
    var snapshotType: String? = null,
    var snapshotName: String? = null,
    var snapshotShell: String? = null,
    var snapshotPorts: String? = null,
    var snapshotHot: Boolean = false,
    var serviceExecute: String? = null,
    var serviceCommand: String? = null,
    var serviceDumpBootstrap: String? = null,
    var serviceDumpFile: String? = null,
    var serviceResize: String? = null,
    var serviceFork: String? = null,
    var serviceNoStart: Boolean = false,
    var serviceCron: String? = null,
    var serviceCronSet: String? = null,
    var serviceCronSchedule: String? = null,
    var serviceCronCommand: String? = null,
    var serviceCronSync: String? = null,
    var serviceCronClear: String? = null,
    var serviceMaxUnattended: String? = null,
    var serviceUnfreezeOnDemand: String? = null,
    var serviceUnfreezeOnDemandValue: Boolean? = null,
    var serviceCreateUnfreezeOnDemand: Boolean = false,
    var serviceShowFreezePage: String? = null,
    var serviceshowFreezePageValue: Boolean? = null,
    var keyBuyCredit: Boolean = false,
    var keyRotate: Boolean = false,
    var keyOtp: String? = null,
    var envFile: String? = null,
    var envAction: String? = null,
    var envTarget: String? = null,
    var jsonOutput: Boolean = false,
    var imageList: Boolean = false,
    var imageInfo: String? = null,
    var imageDelete: String? = null,
    var imageLock: String? = null,
    var imageUnlock: String? = null,
    var imagePublish: String? = null,
    var imageSourceType: String? = null,
    var imageVisibility: String? = null,
    var imageVisibilityMode: String? = null,
    var imageSpawn: String? = null,
    var imageClone: String? = null,
    var imageName: String? = null,
    var imagePorts: String? = null,
    var imageFilter: String? = null,
    var imageDescription: String? = null,
    var imageGrant: String? = null,
    var imageGrantKey: String? = null,
    var imageRevoke: String? = null,
    var imageRevokeKey: String? = null,
    var imageTrusted: String? = null,
    var imageTransfer: String? = null,
    var imageTransferKey: String? = null,
    var accountIndex: Int = -1,
    var targetOs: String? = null
)

/**
 * Validate a target OS name case-insensitively: "linux" or "freebsd" (any case)
 * returns the lowercase name, null returns null (field omitted, API default linux),
 * anything else (including "") throws IllegalArgumentException.
 */
fun normalizeOs(value: String?): String? {
    if (value == null) return null
    val os = value.lowercase()
    if (os == "linux" || os == "freebsd") return os
    throw IllegalArgumentException("invalid os '$value' (expected linux or freebsd)")
}

/** Parse a --os CLI value; exits non-zero with an error before any request when invalid. */
fun parseOsFlag(value: String?): String {
    if (value.isNullOrEmpty()) {
        System.err.println("${RED}Error: --os requires a value: linux or freebsd${RESET}")
        exitProcess(2)
    }
    return try {
        normalizeOs(value)!!
    } catch (e: IllegalArgumentException) {
        System.err.println("${RED}Error: invalid --os '$value' (expected linux or freebsd)${RESET}")
        exitProcess(2)
    }
}

/** Parse a comma-separated list of ports, validating each is an integer in 1..65535. */
fun parsePorts(raw: String): List<Int> {
    val ports = mutableListOf<Int>()
    for (part in raw.split(",")) {
        val trimmed = part.trim()
        val port = if (trimmed.isNotEmpty() && trimmed.all { it in '0'..'9' }) trimmed.toIntOrNull() else null
        if (port == null || port !in 1..65535) {
            throw IllegalArgumentException("invalid port '$trimmed' (must be 1-65535)")
        }
        ports.add(port)
    }
    return ports
}

fun parseAccountIndex(raw: String): Int? {
    if (raw.isEmpty() || !raw.all { it in '0'..'9' }) return null
    val parsed = raw.toIntOrNull()
    return if (parsed != null && parsed >= 0) parsed else null
}

fun main(args: Array<String>) {
    var preIdx = 0
    var preAccount = -1
    while (preIdx < args.size) {
        val a = args[preIdx]
        if (a == "--account") {
            if (preIdx + 1 >= args.size) {
                System.err.println("${RED}Error: --account requires a non-negative integer${RESET}")
                exitProcess(1)
            }
            val parsed = parseAccountIndex(args[preIdx + 1])
            if (parsed == null) {
                System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                exitProcess(1)
            }
            preAccount = parsed
            preIdx += 2
        } else if (a.startsWith("--account=")) {
            val parsed = parseAccountIndex(a.substring("--account=".length))
            if (parsed == null) {
                System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                exitProcess(1)
            }
            preAccount = parsed
            preIdx += 1
        } else {
            break
        }
    }
    // paas has its own flags (-n, -l, -f mean lines/level/follow there)
    if (preIdx < args.size && args[preIdx] == "paas") exitProcess(cmdPaas(args.copyOfRange(preIdx, args.size), preAccount))
    try {
        val parsedArgs = parseArgs(args)

        when (parsedArgs.command) {
            "session" -> cmdSession(parsedArgs)
            "service" -> cmdService(parsedArgs)
            "snapshot" -> cmdSnapshot(parsedArgs)
            "languages" -> cmdLanguages(parsedArgs)
            "key" -> if (parsedArgs.keyRotate) cmdKeyRotate(parsedArgs) else cmdKey(parsedArgs)
            "image" -> cmdImage(parsedArgs)
            else -> if (parsedArgs.sourceFile != null) {
                cmdExecute(parsedArgs)
            } else {
                printHelp()
                exitProcess(1)
            }
        }
    } catch (e: ApiException) {
        System.err.println("${RED}${e.formatHint()}${RESET}")
        exitProcess(1)
    } catch (e: Exception) {
        System.err.println("${RED}Error: ${e.message}${RESET}")
        exitProcess(1)
    }
}

fun cmdExecute(args: Args) {
    val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)
    val code = File(args.sourceFile!!).readText()
    val language = detectLanguage(args.sourceFile!!)

    val payload = mutableMapOf<String, Any>(
        "language" to language,
        "code" to code
    )

    if (args.env.isNotEmpty()) {
        val envVars = mutableMapOf<String, String>()
        for (e in args.env) {
            val parts = e.split("=", limit = 2)
            if (parts.size == 2) {
                envVars[parts[0]] = parts[1]
            }
        }
        if (envVars.isNotEmpty()) {
            payload["env"] = envVars
        }
    }

    if (args.files.isNotEmpty() || args.filePaths.isNotEmpty()) {
        payload["input_files"] = buildInputFiles(args.files, args.filePaths)
    }

    if (args.artifacts) {
        payload["return_artifact"] = true
    }
    if (args.network != null) {
        payload["network_mode"] = args.network!!
    }
    if (args.vcpu > 0) {
        payload["vcpu"] = args.vcpu
    }
    args.targetOs?.let { payload["os"] = it }

    // HTTP 202 answers with only a job_id: poll GET /jobs/:id until terminal
    val result = awaitServiceExecJob(apiRequest("/execute", "POST", payload, publicKey, secretKey), publicKey, secretKey)

    val stdout = result["stdout"] as? String
    val stderr = result["stderr"] as? String
    if (!stdout.isNullOrEmpty()) {
        print("$BLUE$stdout$RESET")
    }
    if (!stderr.isNullOrEmpty()) {
        System.err.print("$RED$stderr$RESET")
    }

    if (args.artifacts && result.containsKey("artifacts")) {
        @Suppress("UNCHECKED_CAST")
        val artifacts = result["artifacts"] as? List<Map<String, String>>
        val outDir = args.outputDir ?: "."
        File(outDir).mkdirs()
        artifacts?.forEach { artifact ->
            val filename = (artifact as Map<*, *>)["filename"] as? String
            if (!isSafeArtifactFilename(filename)) {
                System.err.println("${RED}Error: refusing unsafe artifact filename '${filename ?: "(null)"}'${RESET}")
                exitProcess(1)
            }
            val content = Base64.getDecoder().decode(artifact["content_base64"])
            val file = File(outDir, filename!!)
            try {
                // Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
                writePrivateAtomic(file, content, "rwx------")
            } catch (e: Exception) {
                System.err.println("${RED}Error: could not write artifact ${file.path}: ${e.message}${RESET}")
                exitProcess(1)
            }
            System.err.println("${GREEN}Saved: ${file.path}${RESET}")
        }
    }

    val rawCode = result["exit_code"]
    var exitCode = when (rawCode) {
        null -> 0
        is Int -> rawCode
        is Long -> if (rawCode in 0L..255L) rawCode.toInt() else 1
        is Number -> {
            val d = rawCode.toDouble()
            if (d == Math.floor(d) && d >= 0.0 && d <= 255.0) d.toInt() else 1
        }
        else -> rawCode.toString().trim().toIntOrNull() ?: 1
    }
    val jobStatus = result["status"] as? String
    if (exitCode == 0 && (jobStatus == "failed" || jobStatus == "timeout" || jobStatus == "cancelled")) {
        exitCode = 1
    }
    val finalExit = if (exitCode == 0) 0 else if (exitCode in 1..255) exitCode else 1
    exitProcess(finalExit)
}

fun cmdSession(args: Args) {
    val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)

    if (args.sessionList) {
        val result = apiRequest("/sessions", "GET", null, publicKey, secretKey)
        @Suppress("UNCHECKED_CAST")
        val sessions = result["sessions"] as? List<Map<String, Any>>
        if (sessions.isNullOrEmpty()) {
            println("No active sessions")
        } else {
            println("%-40s %-10s %-10s %s".format("ID", "Shell", "Status", "Created"))
            for (s in sessions) {
                println("%-40s %-10s %-10s %s".format(
                    s["id"] ?: "N/A",
                    s["shell"] ?: "N/A",
                    s["status"] ?: "N/A",
                    s["created_at"] ?: "N/A"
                ))
            }
        }
        return
    }

    if (args.sessionKill != null) {
        apiRequestDestructive("/sessions/${pathSeg(args.sessionKill)}", "DELETE", null, publicKey, secretKey)
        println("${GREEN}Session terminated: ${args.sessionKill}${RESET}")
        return
    }

    if (args.sessionBoost != null) {
        val vcpu = if (args.vcpuSpecified) args.vcpu else 2
        if (vcpu < 1 || vcpu > 8) {
            System.err.println("${RED}Error: vCPU must be between 1 and 8${RESET}")
            exitProcess(1)
        }
        apiRequest("/sessions/${pathSeg(args.sessionBoost)}/boost", "POST", mapOf("vcpu" to vcpu), publicKey, secretKey)
        println("${GREEN}Session boosted to $vcpu vCPU: ${args.sessionBoost}${RESET}")
        return
    }

    if (args.sessionUnboost != null) {
        apiRequest("/sessions/${pathSeg(args.sessionUnboost)}/unboost", "POST", null, publicKey, secretKey)
        println("${GREEN}Session unboosted: ${args.sessionUnboost}${RESET}")
        return
    }

    if (args.sessionSnapshot != null) {
        val snapId = snapshotSession(args.sessionSnapshot!!, args.snapshotName, args.snapshotHot, publicKey, secretKey)
        println("${GREEN}Snapshot created: ${snapId ?: "N/A"}${RESET}")
        return
    }

    if (args.serviceSleep != null) {
        apiRequest("/sessions/${pathSeg(args.serviceSleep)}/freeze", "POST", null, publicKey, secretKey)
        println("${GREEN}Session frozen: ${args.serviceSleep}${RESET}")
        return
    }

    if (args.serviceWake != null) {
        apiRequest("/sessions/${pathSeg(args.serviceWake)}/unfreeze", "POST", null, publicKey, secretKey)
        println("${GREEN}Session unfreezing: ${args.serviceWake}${RESET}")
        return
    }

    val payload = mutableMapOf<String, Any>(
        "shell" to (args.sessionShell ?: "bash")
    )
    if (args.network != null) {
        payload["network_mode"] = args.network!!
    }
    if (args.vcpu > 0) {
        payload["vcpu"] = args.vcpu
    }
    if (args.sessionTmux) {
        payload["multiplexer"] = "tmux"
    } else if (args.sessionScreen) {
        payload["multiplexer"] = "screen"
    }

    // Add input files
    if (args.files.isNotEmpty() || args.filePaths.isNotEmpty()) {
        payload["input_files"] = buildInputFiles(args.files, args.filePaths)
    }

    args.targetOs?.let { payload["os"] = it }

    println("${YELLOW}Creating session...${RESET}")
    val result = apiRequest("/sessions", "POST", payload, publicKey, secretKey)
    println("${GREEN}Session created: ${firstId(result, "session_id", "id") ?: "N/A"}${RESET}")
    println("${YELLOW}(Interactive sessions require WebSocket - use un2 for full support)${RESET}")
}

fun printServiceCronResult(heading: String, result: Map<String, Any>, asJson: Boolean) {
    if (asJson) {
        println(toJson(result))
        return
    }
    println("${GREEN}${heading}${RESET}")
    val sid = firstId(result, "service_id", "id")
    if (sid != null) println("Service ID: $sid")
    val entriesObj = result["entries"]
    if (entriesObj is List<*>) {
        if (entriesObj.isEmpty()) {
            println("Entries: (none)")
        } else {
            println("Entries (${entriesObj.size}):")
            for (item in entriesObj) {
                if (item is Map<*, *>) {
                    val sched = item["schedule"]?.toString() ?: ""
                    val cmd = item["command"]?.toString() ?: ""
                    println("  $sched  $cmd")
                } else {
                    println("  $item")
                }
            }
        }
    }
    if (result["next_run"] != null) println("Next run: ${result["next_run"]}")
    if (result["unattended_runs"] != null) println("Unattended runs: ${result["unattended_runs"]}")
    if (result["max_unattended"] != null) println("Max unattended: ${result["max_unattended"]}")
    if (result["paused"] != null) println("Paused: ${result["paused"]}")
    if (result["status"] != null) println("Status: ${result["status"]}")
    if (result["message"] != null) println("Message: ${result["message"]}")
}

fun cmdService(args: Args) {
    var forkCronCount = 0
    if (args.serviceFork != null) forkCronCount++
    if (args.serviceCron != null) forkCronCount++
    if (args.serviceCronSet != null) forkCronCount++
    if (args.serviceCronSync != null) forkCronCount++
    if (args.serviceCronClear != null) forkCronCount++
    if (forkCronCount > 1) {
        System.err.println("${RED}Error: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive${RESET}")
        exitProcess(1)
    }

    var parsedMaxUnattended: Int? = null
    if (args.serviceMaxUnattended != null) {
        if (args.serviceCronSet == null && args.serviceCronSync == null) {
            System.err.println("${RED}Error: --max-unattended applies only to --cron-set or --cron-sync${RESET}")
            exitProcess(1)
        }
        val trimmedMax = args.serviceMaxUnattended!!.trim()
        val parsed = if (trimmedMax.isNotEmpty() && trimmedMax.all { it in '0'..'9' }) trimmedMax.toIntOrNull() else null
        if (parsed == null || parsed !in 1..100) {
            System.err.println("${RED}Error: --max-unattended must be an integer between 1 and 100${RESET}")
            exitProcess(1)
        }
        parsedMaxUnattended = parsed
    }

    if (args.serviceNoStart && args.serviceFork == null) {
        System.err.println("${RED}Error: --no-start applies to --fork${RESET}")
        exitProcess(1)
    }

    if (args.serviceCron != null || args.serviceCronSet != null || args.serviceCronSync != null || args.serviceCronClear != null) {
        val targetId = args.serviceCron ?: args.serviceCronSet ?: args.serviceCronSync ?: args.serviceCronClear!!
        try {
            pathSeg(targetId)
            if (args.serviceCronSet != null) {
                if (args.serviceCronSchedule.isNullOrBlank() || args.serviceCronCommand.isNullOrBlank()) {
                    throw IllegalArgumentException("Schedule and command are required")
                }
            }
        } catch (e: IllegalArgumentException) {
            System.err.println("${RED}Error: ${e.message}${RESET}")
            exitProcess(1)
        }
        val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)
        if (args.serviceCron != null) {
            val result = serviceCronGet(args.serviceCron!!, publicKey, secretKey)
            printServiceCronResult("Service cron", result, args.jsonOutput)
        } else if (args.serviceCronSet != null) {
            val result = serviceCronSet(
                args.serviceCronSet!!,
                args.serviceCronSchedule!!,
                args.serviceCronCommand!!,
                parsedMaxUnattended,
                publicKey,
                secretKey
            )
            printServiceCronResult("Service cron updated", result, args.jsonOutput)
        } else if (args.serviceCronSync != null) {
            val result = serviceCronSync(args.serviceCronSync!!, parsedMaxUnattended, publicKey, secretKey)
            printServiceCronResult("Service cron synced", result, args.jsonOutput)
        } else {
            val result = serviceCronClear(args.serviceCronClear!!, publicKey, secretKey)
            printServiceCronResult("Service cron cleared", result, args.jsonOutput)
        }
        return
    }

    if (args.serviceFork != null) {
        val forkId = args.serviceFork!!
        try {
            pathSeg(forkId)
        } catch (e: IllegalArgumentException) {
            System.err.println("${RED}Error: ${e.message}${RESET}")
            exitProcess(1)
        }
        val forkPorts: List<Int>? = if (args.servicePorts != null) {
            try {
                parsePorts(args.servicePorts!!)
            } catch (e: IllegalArgumentException) {
                System.err.println("${RED}Error: ${e.message}${RESET}")
                exitProcess(1)
            }
        } else null
        val forkVcpu: Int? = if (args.vcpuSpecified) args.vcpu else null
        val forkNetwork: String? = args.network
        if (forkNetwork != null && forkNetwork != "zerotrust" && forkNetwork != "semitrusted") {
            System.err.println("${RED}Error: --network must be zerotrust or semitrusted${RESET}")
            exitProcess(1)
        }
        val forkStart: Boolean? = if (args.serviceNoStart) false else null
        val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)
        val result = serviceFork(
            forkId,
            name = args.serviceName,
            ports = forkPorts,
            vcpu = forkVcpu,
            networkMode = forkNetwork,
            start = forkStart,
            publicKey = publicKey,
            secretKey = secretKey
        )
        if (args.jsonOutput) {
            println(toJson(result))
        } else {
            val newId = firstId(result, "service_id", "id")
            println("${GREEN}Service forked: ${newId ?: "N/A"}${RESET}")
            if (result.containsKey("name")) println("Name: ${result["name"]}")
            if (result.containsKey("forked_from")) println("Forked from: ${result["forked_from"]}")
            if (result.containsKey("status")) println("Status: ${result["status"]}")
            if (result.containsKey("url")) println("URL: ${result["url"]}")
        }
        return
    }

    val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)

    // Handle env subcommand
    if (args.envAction != null) {
        cmdServiceEnv(args)
        return
    }

    if (args.serviceList) {
        val result = apiRequest("/services", "GET", null, publicKey, secretKey)
        @Suppress("UNCHECKED_CAST")
        val services = result["services"] as? List<Map<String, Any>>
        if (services.isNullOrEmpty()) {
            println("No services")
        } else {
            println("%-20s %-15s %-10s %-15s %s".format("ID", "Name", "Status", "Ports", "Domains"))
            for (s in services) {
                @Suppress("UNCHECKED_CAST")
                val ports = (s["ports"] as? List<Int>)?.joinToString(",") ?: ""
                @Suppress("UNCHECKED_CAST")
                val domains = ((s["custom_domains"] as? List<String>) ?: (s["domains"] as? List<String>))?.joinToString(",") ?: ""
                println("%-20s %-15s %-10s %-15s %s".format(
                    s["id"] ?: "N/A",
                    s["name"] ?: "N/A",
                    s["status"] ?: "N/A",
                    ports, domains
                ))
            }
        }
        return
    }

    if (args.serviceInfo != null) {
        val result = apiRequest("/services/${pathSeg(args.serviceInfo)}", "GET", null, publicKey, secretKey)
        println(toJson(result))
        return
    }

    if (args.serviceLogs != null) {
        val result = apiRequest("/services/${pathSeg(args.serviceLogs)}/logs?all=true", "GET", null, publicKey, secretKey)
        println(result["log"] ?: result["logs"] ?: "")
        return
    }

    if (args.serviceTail != null) {
        val result = apiRequest("/services/${pathSeg(args.serviceTail)}/logs", "GET", null, publicKey, secretKey)
        println(result["log"] ?: result["logs"] ?: "")
        return
    }

    if (args.serviceSleep != null) {
        apiRequest("/services/${pathSeg(args.serviceSleep)}/freeze", "POST", null, publicKey, secretKey)
        println("${GREEN}Service frozen: ${args.serviceSleep}${RESET}")
        return
    }

    if (args.serviceWake != null) {
        apiRequest("/services/${pathSeg(args.serviceWake)}/unfreeze", "POST", null, publicKey, secretKey)
        println("${GREEN}Service unfreezing: ${args.serviceWake}${RESET}")
        return
    }

    if (args.serviceLock != null) {
        serviceLock(args.serviceLock!!, publicKey, secretKey)
        println("${GREEN}Service locked: ${args.serviceLock}${RESET}")
        return
    }

    if (args.serviceUnlock != null) {
        serviceUnlock(args.serviceUnlock!!, publicKey, secretKey)
        println("${GREEN}Service unlocked: ${args.serviceUnlock}${RESET}")
        return
    }

    if (args.serviceDestroy != null) {
        apiRequestDestructive("/services/${pathSeg(args.serviceDestroy)}", "DELETE", null, publicKey, secretKey)
        println("${GREEN}Service destroyed: ${args.serviceDestroy}${RESET}")
        return
    }

    if (args.serviceRedeploy != null) {
        val payload = mutableMapOf<String, Any>()
        if (args.serviceBootstrap != null) {
            payload["bootstrap"] = args.serviceBootstrap!!
        }
        if (args.serviceBootstrapFile != null) {
            val file = File(args.serviceBootstrapFile!!)
            if (file.exists()) {
                payload["bootstrap_content"] = file.readText()
            } else {
                System.err.println("${RED}Error: Bootstrap file not found: ${args.serviceBootstrapFile}${RESET}")
                exitProcess(1)
            }
        }
        if (args.files.isNotEmpty() || args.filePaths.isNotEmpty()) {
            payload["input_files"] = buildInputFiles(args.files, args.filePaths)
        }
        apiRequest("/services/${pathSeg(args.serviceRedeploy)}/redeploy", "POST", payload, publicKey, secretKey)
        println("${GREEN}Service redeploying: ${args.serviceRedeploy}${RESET}")
        return
    }

    if (args.serviceSnapshot != null) {
        val snapId = snapshotService(args.serviceSnapshot!!, args.snapshotName, args.snapshotHot, publicKey, secretKey)
        println("${GREEN}Snapshot created: ${snapId ?: "N/A"}${RESET}")
        return
    }

    if (args.serviceResize != null) {
        if (args.vcpu < 1 || args.vcpu > 8) {
            System.err.println("${RED}Error: --resize requires --vcpu N (1-8)${RESET}")
            exitProcess(1)
        }
        val payload = mapOf("vcpu" to args.vcpu)
        apiRequestPatch("/services/${pathSeg(args.serviceResize)}", payload, publicKey, secretKey)
        val ram = args.vcpu * 2
        println("${GREEN}Service resized to ${args.vcpu} vCPU, ${ram} GB RAM${RESET}")
        return
    }

    if (args.serviceAddDomain != null || args.serviceRemoveDomain != null || args.serviceSetDomains != null) {
        val targetId = args.serviceAddDomain ?: args.serviceRemoveDomain ?: args.serviceSetDomains!!
        val flag = when {
            args.serviceAddDomain != null -> "--add-domain"
            args.serviceRemoveDomain != null -> "--remove-domain"
            else -> "--set-domains"
        }
        val action = when {
            args.serviceAddDomain != null -> "add"
            args.serviceRemoveDomain != null -> "remove"
            else -> "custom_domains"
        }
        if (args.serviceDomains == null) {
            System.err.println("${RED}Error: --domains required with $flag${RESET}")
            exitProcess(1)
        }
        val domainList = args.serviceDomains!!.split(",").map { it.trim() }.filter { it.isNotEmpty() }
        if (action != "custom_domains" && domainList.isEmpty()) {
            System.err.println("${RED}Error: --domains requires at least one domain with $flag${RESET}")
            exitProcess(1)
        }
        val payload: Map<String, Any> = mapOf(action to domainList)
        val result = apiRequest("/services/${pathSeg(targetId)}/domains", "PUT", payload, publicKey, secretKey)
        println("${GREEN}Service domains updated: $targetId${RESET}")
        println(toJson(result))
        return
    }

    if (args.serviceUnfreezeOnDemand != null) {
        if (args.serviceUnfreezeOnDemandValue == null) {
            System.err.println("${RED}Error: --set-unfreeze-on-demand requires true or false${RESET}")
            exitProcess(1)
        }
        val payload = mapOf("unfreeze_on_demand" to args.serviceUnfreezeOnDemandValue!!)
        apiRequestPatch("/services/${pathSeg(args.serviceUnfreezeOnDemand)}", payload, publicKey, secretKey)
        println("${GREEN}Service unfreeze_on_demand set to ${args.serviceUnfreezeOnDemandValue}: ${args.serviceUnfreezeOnDemand}${RESET}")
        return
    }

    if (args.serviceShowFreezePage != null) {
        val enabled = args.serviceshowFreezePageValue ?: true
        val payload = mapOf("show_freeze_page" to enabled)
        apiRequestPatch("/services/${pathSeg(args.serviceShowFreezePage)}", payload, publicKey, secretKey)
        println("${GREEN}Service show_freeze_page set to $enabled: ${args.serviceShowFreezePage}${RESET}")
        return
    }

    if (args.serviceExecute != null) {
        if (args.serviceCommand == null) {
            System.err.println("${RED}Error: --execute requires --command CMD${RESET}")
            exitProcess(1)
        }
        val payload = mutableMapOf<String, Any>("command" to args.serviceCommand!!)
        val result = awaitServiceExecJob(
            apiRequest("/services/${pathSeg(args.serviceExecute)}/execute", "POST", payload, publicKey, secretKey),
            publicKey, secretKey)
        if (result.containsKey("stdout")) {
            val stdout = result["stdout"] as? String
            if (stdout != null && stdout.isNotEmpty()) {
                print("$BLUE$stdout$RESET")
            }
        }
        if (result.containsKey("stderr")) {
            val stderr = result["stderr"] as? String
            if (stderr != null && stderr.isNotEmpty()) {
                System.err.print("$RED$stderr$RESET")
            }
        }
        var svcExitCode = when (val ec = result["exit_code"]) {
            is Number -> ec.toInt()
            is String -> ec.toDoubleOrNull()?.toInt() ?: 0
            else -> 0
        }
        val svcStatus = result["status"]?.toString() ?: ""
        if (svcExitCode == 0 && svcStatus in setOf("failed", "timeout", "cancelled")) {
            System.err.println("${RED}Error: service execute job $svcStatus${RESET}")
            svcExitCode = 1
        }
        if (svcExitCode != 0) {
            val finalExit = if (svcExitCode in 1..255) svcExitCode else 1
            exitProcess(finalExit)
        }
        return
    }

    if (args.serviceDumpBootstrap != null) {
        System.err.println("Fetching bootstrap script from ${args.serviceDumpBootstrap}...")
        val payload = mutableMapOf<String, Any>("command" to "cat /tmp/bootstrap.sh")
        val result = awaitServiceExecJob(
            apiRequest("/services/${pathSeg(args.serviceDumpBootstrap)}/execute", "POST", payload, publicKey, secretKey),
            publicKey, secretKey)

        val bootstrap = result["stdout"] as? String
        if (bootstrap != null && bootstrap.isNotEmpty()) {
            if (args.serviceDumpFile != null) {
                try {
                    // Refuse symlinks; atomic temp+rename, owner-only rwx (0700)
                    writePrivateAtomic(java.io.File(args.serviceDumpFile!!), bootstrap, "rwx------")
                    println("Bootstrap saved to ${args.serviceDumpFile}")
                } catch (e: Exception) {
                    System.err.println("${RED}Error: Could not write to ${args.serviceDumpFile}: ${e.message}${RESET}")
                    exitProcess(1)
                }
            } else {
                print(bootstrap)
            }
        } else {
            System.err.println("${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}")
            exitProcess(1)
        }
        return
    }

    if (args.serviceName != null) {
        val payload = mutableMapOf<String, Any>("name" to args.serviceName!!)
        if (args.servicePorts != null) {
            try {
                payload["ports"] = parsePorts(args.servicePorts!!)
            } catch (e: IllegalArgumentException) {
                System.err.println("${RED}Error: ${e.message}${RESET}")
                exitProcess(1)
            }
        }
        args.serviceDomains?.let { d ->
            val domainList = d.split(",").map { it.trim() }.filter { it.isNotEmpty() }
            if (domainList.isNotEmpty()) payload["custom_domains"] = domainList
        }
        if (args.serviceType != null) {
            payload["service_type"] = args.serviceType!!
        }
        if (args.serviceBootstrap != null) {
            payload["bootstrap"] = args.serviceBootstrap!!
        }
        if (args.serviceBootstrapFile != null) {
            val file = File(args.serviceBootstrapFile!!)
            if (file.exists()) {
                payload["bootstrap_content"] = file.readText()
            } else {
                System.err.println("${RED}Error: Bootstrap file not found: ${args.serviceBootstrapFile}${RESET}")
                exitProcess(1)
            }
        }
        // Add input files
        if (args.files.isNotEmpty() || args.filePaths.isNotEmpty()) {
            payload["input_files"] = buildInputFiles(args.files, args.filePaths)
        }
        if (args.network != null) {
            payload["network_mode"] = args.network!!
        }
        if (args.vcpu > 0) {
            payload["vcpu"] = args.vcpu
        }
        if (args.serviceCreateUnfreezeOnDemand) {
            payload["unfreeze_on_demand"] = true
        }
        args.targetOs?.let { payload["os"] = it }

        val result = apiRequest("/services", "POST", payload, publicKey, secretKey)
        val serviceId = firstId(result, "service_id", "id")
        println("${GREEN}Service created: ${serviceId ?: "N/A"}${RESET}")
        println("Name: ${result["name"] ?: "N/A"}")
        if (result.containsKey("url")) {
            println("URL: ${result["url"]}")
        }

        // Auto-set vault if env vars were provided
        if (serviceId != null && (args.env.isNotEmpty() || args.envFile != null)) {
            val envContent = buildEnvContent(args.env, args.envFile)
            if (envContent.isNotEmpty()) {
                if (serviceEnvSet(serviceId, envContent, publicKey, secretKey)) {
                    println("${GREEN}Vault configured with environment variables${RESET}")
                } else {
                    println("${YELLOW}Warning: Failed to set vault${RESET}")
                }
            }
        }
        return
    }

    System.err.println("${RED}Error: Specify --name to create a service, or use --list, --info, etc.${RESET}")
    exitProcess(1)
}

// Validate a resource ID before interpolating it into an API path segment.
// Rejects empty, ".", "..", and any '/', '\\', '?', '#', control or whitespace
// char so an ID can never escape its segment or alter the signed path/query.
fun pathSeg(id: String?): String {
    if (id == null || id.isEmpty() || id == "." || id == "..") {
        throw IllegalArgumentException("invalid resource ID '${id ?: ""}': must be a non-empty single path segment")
    }
    for (c in id) {
        if (c == '/' || c == '\\' || c == '?' || c == '#' || c.isISOControl() || c.isWhitespace()) {
            throw IllegalArgumentException("invalid resource ID ${jsonQuote(id)}: contains forbidden character ${jsonQuote(c.toString())}")
        }
    }
    return id
}

// HOME (or user.home); blank values count as unset so we never resolve to "/.unsandbox/..."
fun unsandboxHomeDir(): String =
    System.getenv("HOME")?.takeIf { it.isNotBlank() }
        ?: System.getProperty("user.home")?.takeIf { it.isNotBlank() }
        ?: "."

// null when no usable home directory exists (skip caching rather than write into ".")
fun getLanguagesCachePath(): String? {
    val home = unsandboxHomeDir()
    if (home == ".") return null
    return "$home/.unsandbox/languages.json"
}

fun loadLanguagesCache(): List<String>? {
    try {
        val cachePath = getLanguagesCachePath() ?: return null
        val cacheFile = File(cachePath)
        val nioPath = cacheFile.toPath()
        // Refuse symlinks (dangling ones too); only trust a regular file
        if (java.nio.file.Files.isSymbolicLink(nioPath)) return null
        if (!java.nio.file.Files.isRegularFile(nioPath, java.nio.file.LinkOption.NOFOLLOW_LINKS)) return null

        // Check if cache is fresh (< 1 hour old)
        val ageSeconds = (System.currentTimeMillis() - cacheFile.lastModified()) / 1000
        if (ageSeconds >= LANGUAGES_CACHE_TTL) return null

        val content = String(java.nio.file.Files.readAllBytes(nioPath), Charsets.UTF_8)
        val parsed = parseJson(content)
        @Suppress("UNCHECKED_CAST")
        return parsed["languages"] as? List<String>
    } catch (e: Exception) {
        return null
    }
}

fun saveLanguagesCache(languages: List<String>) {
    try {
        val cachePath = getLanguagesCachePath() ?: return
        val cacheDir = File(cachePath).parentFile
        if (java.nio.file.Files.isSymbolicLink(cacheDir.toPath())) return
        if (!cacheDir.exists()) {
            cacheDir.mkdirs()
        }
        val timestamp = System.currentTimeMillis() / 1000
        val data = mapOf("languages" to languages, "timestamp" to timestamp)
        writePrivateAtomic(File(cachePath), toJson(data))
    } catch (e: Exception) {
        // Cache failures are non-fatal
    }
}

fun cmdLanguages(args: Args) {
    val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)

    // Try cache first
    var languages = loadLanguagesCache()
    if (languages == null) {
        val result = apiRequest("/languages", "GET", null, publicKey, secretKey)
        @Suppress("UNCHECKED_CAST")
        languages = result["languages"] as? List<String> ?: emptyList()
        // Save to cache
        saveLanguagesCache(languages)
    }

    if (args.jsonOutput) {
        println(toJson(languages))
    } else {
        for (lang in languages) {
            println(lang)
        }
    }
}

fun cmdSnapshot(args: Args) {
    val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)

    if (args.snapshotList) {
        val snapshots = snapshotList(publicKey, secretKey)
        println(toJson(mapOf("snapshots" to snapshots)))
        return
    }

    if (args.snapshotInfo != null) {
        val result = snapshotGet(args.snapshotInfo!!, publicKey, secretKey)
        println(toJson(result))
        return
    }

    if (args.snapshotDelete != null) {
        snapshotDelete(args.snapshotDelete!!, publicKey, secretKey)
        println("${GREEN}Snapshot deleted: ${args.snapshotDelete}${RESET}")
        return
    }

    if (args.snapshotLock != null) {
        snapshotLock(args.snapshotLock!!, publicKey, secretKey)
        println("${GREEN}Snapshot locked: ${args.snapshotLock}${RESET}")
        return
    }

    if (args.snapshotUnlock != null) {
        snapshotUnlock(args.snapshotUnlock!!, publicKey, secretKey)
        println("${GREEN}Snapshot unlocked: ${args.snapshotUnlock}${RESET}")
        return
    }

    if (args.snapshotRestore != null) {
        val result = snapshotRestore(args.snapshotRestore!!, publicKey, secretKey)
        println("${GREEN}Snapshot restored: ${args.snapshotRestore}${RESET}")
        println(toJson(result))
        return
    }

    if (args.snapshotClone != null) {
        if (args.snapshotType == null) {
            System.err.println("${RED}Error: --type required (session or service)${RESET}")
            exitProcess(1)
        }
        val clonedId = snapshotClone(
            args.snapshotClone!!,
            args.snapshotType!!,
            args.snapshotName,
            args.snapshotPorts,
            args.snapshotShell,
            publicKey,
            secretKey
        )
        println("${GREEN}Created from snapshot: ${clonedId ?: "N/A"}${RESET}")
        return
    }

    System.err.println("${RED}Error: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --restore ID, or --clone ID --type TYPE${RESET}")
    exitProcess(1)
}

fun cmdImage(args: Args) {
    val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)

    val hasImageAction = args.imageInfo != null || args.imageDelete != null || args.imageLock != null ||
        args.imageUnlock != null || args.imagePublish != null || args.imageVisibility != null ||
        args.imageSpawn != null || args.imageClone != null || args.imageGrant != null ||
        args.imageRevoke != null || args.imageTrusted != null || args.imageTransfer != null
    if (args.imageList || (args.imageFilter != null && !hasImageAction)) {
        val path = if (args.imageFilter != null) "/images/${pathSeg(args.imageFilter)}" else "/images"
        val result = apiRequest(path, "GET", null, publicKey, secretKey)
        println(toJson(result))
        return
    }

    if (args.imageInfo != null) {
        val result = apiRequest("/images/${pathSeg(args.imageInfo)}", "GET", null, publicKey, secretKey)
        println(toJson(result))
        return
    }

    if (args.imageDelete != null) {
        apiRequestDestructive("/images/${pathSeg(args.imageDelete)}", "DELETE", null, publicKey, secretKey)
        println("${GREEN}Image deleted: ${args.imageDelete}${RESET}")
        return
    }

    if (args.imageLock != null) {
        apiRequest("/images/${pathSeg(args.imageLock)}/lock", "POST", null, publicKey, secretKey)
        println("${GREEN}Image locked: ${args.imageLock}${RESET}")
        return
    }

    if (args.imageUnlock != null) {
        apiRequestDestructive("/images/${pathSeg(args.imageUnlock)}/unlock", "POST", null, publicKey, secretKey)
        println("${GREEN}Image unlocked: ${args.imageUnlock}${RESET}")
        return
    }

    if (args.imagePublish != null) {
        if (args.imageSourceType == null) {
            System.err.println("${RED}Error: --source-type required (service or snapshot)${RESET}")
            exitProcess(1)
        }
        val payload = mutableMapOf<String, Any>(
            "source_type" to args.imageSourceType!!,
            "source_id" to args.imagePublish!!
        )
        if (args.imageName != null) {
            payload["name"] = args.imageName!!
        }
        if (args.imageDescription != null) {
            payload["description"] = args.imageDescription!!
        }
        val result = apiRequest("/images", "POST", payload, publicKey, secretKey)
        println("${GREEN}Image published: ${firstId(result, "job_id", "id", "image_id") ?: "N/A"}${RESET}")
        println(toJson(result))
        return
    }

    if (args.imageVisibility != null) {
        if (args.imageVisibilityMode == null) {
            System.err.println("${RED}Error: --visibility requires MODE (private, unlisted, or public)${RESET}")
            exitProcess(1)
        }
        val payload = mapOf("visibility" to args.imageVisibilityMode!!)
        apiRequest("/images/${pathSeg(args.imageVisibility)}/visibility", "POST", payload, publicKey, secretKey)
        println("${GREEN}Image visibility set to ${args.imageVisibilityMode}: ${args.imageVisibility}${RESET}")
        return
    }

    if (args.imageSpawn != null) {
        val payload = mutableMapOf<String, Any>()
        if (args.imageName != null) {
            payload["name"] = args.imageName!!
        }
        if (args.imagePorts != null) {
            try {
                payload["ports"] = parsePorts(args.imagePorts!!)
            } catch (e: IllegalArgumentException) {
                System.err.println("${RED}Error: ${e.message}${RESET}")
                exitProcess(1)
            }
        }
        val result = apiRequest("/images/${pathSeg(args.imageSpawn)}/spawn", "POST", payload, publicKey, secretKey)
        println("${GREEN}Service spawned from image${RESET}")
        println(toJson(result))
        return
    }

    if (args.imageClone != null) {
        val payload = mutableMapOf<String, Any>()
        if (args.imageName != null) {
            payload["name"] = args.imageName!!
        }
        if (args.imageDescription != null) {
            payload["description"] = args.imageDescription!!
        }
        val result = apiRequest("/images/${pathSeg(args.imageClone)}/clone", "POST", payload, publicKey, secretKey)
        println("${GREEN}Image cloned: ${firstId(result, "id", "image_id") ?: "N/A"}${RESET}")
        println(toJson(result))
        return
    }

    if (args.imageGrant != null) {
        imageGrantAccess(pathSeg(args.imageGrant), args.imageGrantKey!!, publicKey, secretKey)
        println("${GREEN}Image ${args.imageGrant} access granted to ${args.imageGrantKey}${RESET}")
        return
    }

    if (args.imageRevoke != null) {
        imageRevokeAccess(pathSeg(args.imageRevoke), args.imageRevokeKey!!, publicKey, secretKey)
        println("${GREEN}Image ${args.imageRevoke} access revoked from ${args.imageRevokeKey}${RESET}")
        return
    }

    if (args.imageTrusted != null) {
        val result = apiRequest("/images/${pathSeg(args.imageTrusted)}/trusted", "GET", null, publicKey, secretKey)
        val keys = (result["trusted_keys"] ?: result["trusted"]) as? List<*> ?: emptyList<Any>()
        if (keys.isEmpty()) {
            println("No trusted API keys.")
        }
        for (k in keys) {
            if (k is Map<*, *>) {
                println(k["api_key"] ?: k["trusted_api_key"] ?: k.toString())
            } else {
                println(k)
            }
        }
        return
    }

    if (args.imageTransfer != null) {
        imageTransfer(pathSeg(args.imageTransfer), args.imageTransferKey!!, publicKey, secretKey)
        println("${GREEN}Image ${args.imageTransfer} transferred to ${args.imageTransferKey}${RESET}")
        return
    }

    System.err.println("${RED}Error: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY${RESET}")
    exitProcess(1)
}

/** Strict browser-launch check: http(s) scheme, non-empty host, no userinfo,
 *  and no whitespace or control characters anywhere in the URL. */
fun isSafeBrowserUrl(url: String): Boolean {
    if (url.any { it.code <= 0x20 || it.code == 0x7f }) return false
    val rest = when {
        url.startsWith("https://") -> url.substring(8)
        url.startsWith("http://") -> url.substring(7)
        else -> return false
    }
    val end = rest.indexOfAny(charArrayOf('/', '?', '#')).let { if (it < 0) rest.length else it }
    val authority = rest.substring(0, end)
    if (authority.contains('@')) return false
    val colon = authority.lastIndexOf(':')
    val host = if (colon >= 0) authority.substring(0, colon) else authority
    return host.isNotEmpty()
}

fun cmdKey(args: Args) {
    val (publicKeyOpt, secretKey) = getApiKeys(args.apiKey, args.accountIndex)
    val publicKey = publicKeyOpt ?: ""

    if (args.keyBuyCredit) {
        val encodedKey = java.net.URLEncoder.encode(publicKey, "UTF-8").replace("+", "%20")
        val buyCreditUrl = "$PORTAL_BASE/buy-credit?key=$encodedKey"
        if (!isSafeBrowserUrl(buyCreditUrl)) {
            System.err.println("${RED}Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)${RESET}")
            exitProcess(1)
        }
        println("Opening buy credit page in browser...")
        println("If browser doesn't open, visit: $buyCreditUrl")

        // Open the browser with the URL as a lone argv element (no shell).
        // "start" is a cmd.exe builtin, not an executable, so Windows uses
        // url.dll's FileProtocolHandler via rundll32 instead.
        val osName = System.getProperty("os.name").lowercase()
        val openArgv = when {
            osName.contains("mac") || osName.contains("darwin") -> arrayOf("open", buyCreditUrl)
            osName.contains("win") -> arrayOf("rundll32", "url.dll,FileProtocolHandler", buyCreditUrl)
            else -> arrayOf("xdg-open", buyCreditUrl)
        }

        try {
            Runtime.getRuntime().exec(openArgv)
        } catch (e: Exception) {
            // no browser: the URL above is enough
        }
        return
    }

    val (code, result) = try {
        signedPost(publicKey, secretKey, "/keys/validate", "", null, null)
    } catch (e: java.io.IOException) {
        System.err.println("${RED}Error: ${e.message}${RESET}")
        exitProcess(1)
    }
    val state: String
    val reason: String
    when (code) {
        200 -> {
            val st = result["status"]
            state = if (st is String && st != "null") st else if (result["valid"] == true) "active" else "invalid"
            reason = "status $state"
        }
        401 -> {
            val err = result["error"]
            reason = if (err is String && err != "null") err else "unauthorized"
            state = when (reason) {
                ":expired", "expired" -> "expired"
                ":suspended", "suspended" -> "suspended"
                else -> "invalid"
            }
        }
        else -> {
            val msg = (result["error"] ?: result["message"])?.toString()
            System.err.println("${RED}Error: HTTP $code${if (msg != null) " $msg" else ""}${RESET}")
            exitProcess(4)
        }
    }

    when (state) {
        "active" -> {}
        "expired" -> {
            println("${RED}Expired${RESET}")
            println("Public Key: $publicKey")
            println("${YELLOW}To buy credit: Visit $PORTAL_BASE/buy-credit?key=$publicKey${RESET}")
            exitProcess(3)
        }
        "suspended" -> {
            println("${RED}Suspended${RESET}")
            println("Public Key: $publicKey")
            exitProcess(3)
        }
        else -> {
            println("${RED}Invalid${RESET}")
            println("Public Key: $publicKey")
            println("Reason: $reason")
            exitProcess(3)
        }
    }

    // Billing (ticket #155): billing, else derived from deprecated tier
    val billingV = result["billing"]
    val tierV = result["tier"]
    val billing = when {
        billingV is String && billingV.isNotEmpty() && billingV != "null" -> billingV
        tierV is Number -> when (tierV.toLong()) { -1L -> "free"; 0L -> "demo"; else -> "credit" }
        else -> "N/A"
    }
    val concV = result["concurrency"]
    val concurrency = when (concV) {
        null, "null" -> "N/A"
        is Number -> concV.toLong().toString()
        else -> concV.toString()
    }
    val creditV = result["credit_balance_usd"]
    val statusV = result["status"]
    val status = if (statusV == null || statusV == "null") "N/A" else statusV.toString()
    var expires = "N/A"
    var remaining = "N/A"
    val vt = result["valid_through"]
    if (vt is Number) {
        val secs = vt.toLong() / 1000
        expires = java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss'Z'")
            .withZone(java.time.ZoneOffset.UTC).format(java.time.Instant.ofEpochSecond(secs))
        val left = secs - System.currentTimeMillis() / 1000
        remaining = if (left <= 0) "expired" else "${left / 86400}d ${left % 86400 / 3600}h ${left % 3600 / 60}m"
    }

    println("${GREEN}Valid${RESET}")
    println("Public Key: $publicKey")
    println("Billing: $billing")
    println("Concurrency: $concurrency")
    if (billing == "credit" && creditV != null && creditV != "null") {
        println("Credit: \$$creditV")
    }
    println("Status: $status")
    println("Expires: $expires")
    println("Time Remaining: $remaining")
}

// The accounts.csv the CLI's credentials came from, or null (flags / env vars).
// Mirrors getApiKeys' tiers.
fun credentialsCsvPath(args: Args): File? {
    val index: Int
    if (args.accountIndex >= 0) {
        index = args.accountIndex
    } else {
        if (args.apiKey != null) return null
        if (!System.getenv("UNSANDBOX_PUBLIC_KEY").isNullOrEmpty()) return null
        index = System.getenv("UNSANDBOX_ACCOUNT")?.toIntOrNull()?.takeIf { it >= 0 } ?: 0
    }
    val home = unsandboxHomeDir()
    for (path in listOf("$home/.unsandbox/accounts.csv", "accounts.csv")) {
        if (loadAccountsCSV(path, index) != null) return File(path)
    }
    return null
}

// Replace the secret on the line whose first field is publicKey. Every other
// line, field, comment and the order stay as they are. Temp file (0600) + rename.
fun rewriteAccountsCsv(path: File, publicKey: String, newSecret: String): Boolean {
    val lines = path.readText().split("\n").toMutableList()
    var changed = false
    for (j in lines.indices) {
        val stripped = lines[j].trim()
        if (stripped.isEmpty() || stripped.startsWith("#")) continue
        val fields = lines[j].split(",").toMutableList()
        if (fields.size >= 2 && fields[0].trim() == publicKey) {
            fields[1] = newSecret
            lines[j] = fields.joinToString(",")
            changed = true
            break
        }
    }
    if (!changed) return false
    writePrivateAtomic(path, lines.joinToString("\n"))
    return true
}

// Write content to target atomically and privately: refuse a symlink at the
// target (dangling ones too), create a random temp file in the same directory
// with CREATE_NEW (O_CREAT|O_EXCL) and mode 0600 before any byte is written,
// then ATOMIC_MOVE it over the target. The temp file is removed on error.
fun writePrivateAtomic(target: File, content: String, mode: String = "rw-------") {
    writePrivateAtomic(target, content.toByteArray(Charsets.UTF_8), mode)
}

// Strict basename check for server-supplied artifact filenames (matches C's
// is_safe_artifact_filename): rejects null/empty, ".", "..", a leading '-',
// path separators ('/', '\\'), control characters (< 0x20, 0x7F) and names
// longer than 255 bytes.
fun isSafeArtifactFilename(name: String?): Boolean {
    if (name.isNullOrEmpty()) return false
    if (name == "." || name == "..") return false
    if (name.startsWith("-")) return false
    val raw = name.toByteArray(Charsets.UTF_8)
    if (raw.size > 255) return false
    for (rb in raw) {
        val b = rb.toInt() and 0xff
        if (b == 0x2f || b == 0x5c || b < 0x20 || b == 0x7f) return false
    }
    return true
}

// Binary variant of writePrivateAtomic: bytes are written as-is.
fun writePrivateAtomic(target: File, bytes: ByteArray, mode: String = "rw-------") {
    val targetPath = target.absoluteFile.toPath()
    if (java.nio.file.Files.isSymbolicLink(targetPath)) {
        throw java.io.IOException("refusing to follow symlink at $targetPath")
    }
    val perms = java.nio.file.attribute.PosixFilePermissions.fromString(mode)
    val tmp = try {
        java.nio.file.Files.createTempFile(targetPath.parent, ".${target.name}.", ".tmp",
            java.nio.file.attribute.PosixFilePermissions.asFileAttribute(perms))
    } catch (e: UnsupportedOperationException) {
        // Non-POSIX filesystem (Windows): temp file is still random + exclusive
        java.nio.file.Files.createTempFile(targetPath.parent, ".${target.name}.", ".tmp")
    }
    try {
        java.nio.file.Files.write(tmp, bytes)
        java.nio.file.Files.move(tmp, targetPath, java.nio.file.StandardCopyOption.REPLACE_EXISTING,
            java.nio.file.StandardCopyOption.ATOMIC_MOVE)
    } catch (e: Exception) {
        try { java.nio.file.Files.deleteIfExists(tmp) } catch (ignored: Exception) { }
        throw e
    }
}

// POST /keys/self/rotate-secret with body {}. 402 / credit-403 / 429 are
// reported by cmdKeyRotate after our OTP challenge file is handled.
fun rotatePost(publicKey: String, secretKey: String, otp: String?, challenge: String?): SignedResponse =
    signedPostRaw(publicKey, secretKey, "/keys/self/rotate-secret", "{}", otp, challenge)

/** Status, parsed json, raw body and Retry-After header of a signed POST. */
data class SignedResponse(val status: Int, val data: Map<String, Any>, val body: String, val retryAfter: String?)

// Signed POST; returns (status, json map) for any status (non-2xx bodies included).
fun signedPost(publicKey: String, secretKey: String, path: String, body: String, otp: String?, challenge: String?): Pair<Int, Map<String, Any>> {
    val r = signedPostRaw(publicKey, secretKey, path, body, otp, challenge)
    return Pair(r.status, r.data)
}

fun signedPostRaw(publicKey: String, secretKey: String, path: String, body: String, otp: String?, challenge: String?): SignedResponse {
    val timestamp = System.currentTimeMillis() / 1000
    val connection = URL(API_BASE + path).openConnection() as HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    connection.instanceFollowRedirects = false
    connection.requestMethod = "POST"
    connection.connectTimeout = 120000
    connection.readTimeout = 120000
    connection.setRequestProperty("Authorization", "Bearer $publicKey")
    connection.setRequestProperty("X-Timestamp", timestamp.toString())
    connection.setRequestProperty("X-Signature", hmacSha256(secretKey, "$timestamp:POST:${signingPath(path)}:$body"))
    connection.setRequestProperty("Content-Type", "application/json")
    if (otp != null) {
        connection.setRequestProperty("X-Sudo-OTP", otp)
        connection.setRequestProperty("X-Sudo-Challenge", challenge ?: "")
    }
    connection.doOutput = true
    connection.outputStream.use { it.write(body.toByteArray(Charsets.UTF_8)) }
    val code = connection.responseCode
    val stream = if (code in 200..299) connection.inputStream else connection.errorStream
    val text = stream?.bufferedReader()?.readText() ?: ""
    val data = try { parseJson(text) } catch (e: Exception) { emptyMap<String, Any>() }
    return SignedResponse(code, data, text, connection.getHeaderField("Retry-After"))
}

fun stdinIsTerminal(): Boolean {
    val console = System.console() ?: return false
    return try {
        // Java 22+: a Console may exist even when stdin is redirected.
        console.javaClass.getMethod("isTerminal").invoke(console) as Boolean
    } catch (e: Exception) {
        true
    }
}

// un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
fun cmdKeyRotate(args: Args) {
    val (pk, secretKey) = getApiKeys(args.apiKey, args.accountIndex)
    if (pk.isNullOrEmpty()) {
        System.err.println("${RED}Error: UNSANDBOX_PUBLIC_KEY not set${RESET}")
        exitProcess(1)
    }
    val publicKey: String = pk
    val home = unsandboxHomeDir()
    val unsandboxDir = File("$home/.unsandbox")
    val hash = java.security.MessageDigest.getInstance("SHA-256")
        .digest(publicKey.toByteArray(Charsets.UTF_8)).joinToString("") { "%02x".format(it) }
    val challengeFile = File(unsandboxDir, "rotate-${hash.substring(0, 16)}.challenge")

    var resp: SignedResponse
    val otpArg = args.keyOtp
    if (otpArg != null) {
        if (!challengeFile.exists()) {
            System.err.println("Error: no rotation in progress; run: un key --rotate")
            exitProcess(2)
        }
        val challenge = challengeFile.readText().trim()
        resp = rotatePost(publicKey, secretKey, otpArg.trim(), challenge)
        // Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx
        // so a mistyped code or a rate limit can be retried.
        val st = resp.status
        if (st in 200..299 || st == 404 || st == 410) challengeFile.delete()
    } else {
        resp = rotatePost(publicKey, secretKey, null, null)
        if (resp.status == 428) {
            val challenge = resp.data["challenge_id"]?.toString() ?: ""
            if (stdinIsTerminal()) {
                System.err.println("One-time code emailed to the key owner.")
                System.err.print("Code: ")
                System.err.flush()
                val code = readLine()?.trim() ?: ""
                if (code.isEmpty()) {
                    System.err.println("Error: cancelled")
                    exitProcess(1)
                }
                resp = rotatePost(publicKey, secretKey, code, challenge)
            } else {
                val dirPath = unsandboxDir.toPath()
                java.nio.file.Files.createDirectories(dirPath)
                java.nio.file.Files.setPosixFilePermissions(dirPath,
                    java.nio.file.attribute.PosixFilePermissions.fromString("rwx------"))
                try {
                    writePrivateAtomic(challengeFile, challenge)
                } catch (e: Exception) {
                    System.err.println("Error: cannot save challenge to $challengeFile: ${e.message}")
                    exitProcess(1)
                }
                println("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
                return
            }
        }
    }

    val status = resp.status
    val data = resp.data
    if (status != 200) {
        val apiErr = ApiException.fromResponse(status, resp.body, resp.retryAfter)
        if (apiErr.isCreditRequired || apiErr.isRateLimited) {
            System.err.println("${RED}${apiErr.formatHint()}${RESET}")
            exitProcess(4)
        }
        if (status == 403 && data["error"] == "email_required") {
            System.err.println("Error: this key has no email; add one or use POST /keys/recover")
            exitProcess(3)
        }
        if (status == 401) {
            System.err.println("Error: authentication failed")
            exitProcess(3)
        }
        val msg = data["message"]?.toString() ?: data["error"]?.toString() ?: "HTTP $status"
        System.err.println("Error: $msg")
        exitProcess(4)
    }
    val newSecret = data["secret"]?.toString()
    if (newSecret.isNullOrEmpty()) {
        System.err.println("Error: API returned no secret")
        exitProcess(4)
    }
    val csvPath = credentialsCsvPath(args)
    if (csvPath != null && rewriteAccountsCsv(csvPath, publicKey, newSecret)) {
        println("Secret rotated. Updated ${csvPath.path} (public key $publicKey).")
    } else {
        println("New secret (shown once, store it now): $newSecret")
        println("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")
    }
}

fun validateKey(publicKey: String?, secretKey: String): Map<String, Any> {
    val timestamp = System.currentTimeMillis() / 1000
    val method = "POST"
    val path = "/keys/validate"
    val body = ""
    val signatureData = "$timestamp:$method:$path:$body"
    val signature = hmacSha256(secretKey, signatureData)

    val url = URL("$API_BASE$path")
    val connection = url.openConnection() as HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    connection.instanceFollowRedirects = false

    connection.requestMethod = method
    connection.setRequestProperty("Authorization", "Bearer $publicKey")
    connection.setRequestProperty("X-Timestamp", timestamp.toString())
    connection.setRequestProperty("X-Signature", signature)
    connection.setRequestProperty("Content-Type", "application/json")
    connection.connectTimeout = 30000
    connection.readTimeout = 30000

    if (connection.responseCode !in 200..299) {
        val error = connection.errorStream?.bufferedReader()?.readText() ?: ""
        throw httpError(connection, error)
    }

    val response = connection.inputStream.bufferedReader().readText()
    return parseJson(response)
}

// Load a row from an accounts.csv file (format: public_key,secret_key per line).
// Lines starting with '#' and blank lines are skipped. Returns the Nth data row, or null.
fun loadAccountsCSV(path: String, index: Int): Pair<String, String>? {
    val file = java.io.File(path)
    if (!file.exists()) return null
    var row = 0
    for (line in file.readLines()) {
        val stripped = line.trim()
        if (stripped.isEmpty() || stripped.startsWith("#")) continue
        if (row == index) {
            val fields = stripped.split(",")
            if (fields.size < 2) return null
            return Pair(fields[0].trim(), fields[1].trim())
        }
        row++
    }
    return null
}

fun getApiKeys(argsKey: String?, accountIndex: Int = -1): Pair<String?, String> {
    var publicKey: String? = null
    var secretKey: String? = null

    if (accountIndex >= 0) {
        // --account N: load from ~/.unsandbox/accounts.csv, bypassing env vars
        val home = unsandboxHomeDir()
        var creds = loadAccountsCSV("$home/.unsandbox/accounts.csv", accountIndex)
        if (creds == null) {
            creds = loadAccountsCSV("accounts.csv", accountIndex)
        }
        if (creds != null) {
            publicKey = creds.first
            secretKey = creds.second
        }
    } else if (argsKey != null) {
        secretKey = argsKey
        publicKey = System.getenv("UNSANDBOX_PUBLIC_KEY")
    } else {
        publicKey = System.getenv("UNSANDBOX_PUBLIC_KEY")
        secretKey = System.getenv("UNSANDBOX_SECRET_KEY")

        if (publicKey == null || secretKey == null) {
            val apiKey = System.getenv("UNSANDBOX_API_KEY")
            if (apiKey != null && apiKey.isNotEmpty()) {
                secretKey = apiKey
            }
        }

        // Try UNSANDBOX_ACCOUNT env var to pick a row
        val envAcct = System.getenv("UNSANDBOX_ACCOUNT")
        val envAccount = envAcct?.toIntOrNull() ?: -1

        if (publicKey.isNullOrEmpty()) {
            val home = unsandboxHomeDir()
            var creds = loadAccountsCSV("$home/.unsandbox/accounts.csv", if (envAccount >= 0) envAccount else 0)
            if (creds == null) {
                creds = loadAccountsCSV("accounts.csv", if (envAccount >= 0) envAccount else 0)
            }
            if (creds != null) {
                publicKey = creds.first
                secretKey = creds.second
            }
        }
    }

    if (secretKey.isNullOrEmpty()) {
        System.err.println("${RED}Error: UNSANDBOX_SECRET_KEY or UNSANDBOX_API_KEY not set${RESET}")
        exitProcess(1)
    }
    // HMAC auth needs the public key as the Bearer; never fall back to
    // sending the secret itself over the wire.
    if (publicKey.isNullOrEmpty()) {
        System.err.println("${RED}Error: UNSANDBOX_PUBLIC_KEY not set (HMAC signing needs the public key)${RESET}")
        exitProcess(1)
    }

    return Pair(publicKey, secretKey)
}

fun hmacSha256(secretKey: String, data: String): String {
    val mac = Mac.getInstance("HmacSHA256")
    val keySpec = SecretKeySpec(secretKey.toByteArray(Charsets.UTF_8), "HmacSHA256")
    mac.init(keySpec)
    val hash = mac.doFinal(data.toByteArray(Charsets.UTF_8))
    return hash.joinToString("") { "%02x".format(it) }
}

// The server verifies against the request path without the query string
// (conn.request_path), so sign only the part before '?'.
fun signingPath(path: String): String = path.substringBefore('?')

fun detectLanguage(filename: String): String {
    // Compound extensions win over their single-extension suffix (.ts / .cs)
    val lowerName = filename.lowercase()
    if (lowerName.endsWith(".deno.ts")) return "deno"
    if (lowerName.endsWith(".dotnet.cs")) return "dotnet"
    val ext = filename.substringAfterLast('.', "")
    // A dot in a directory name ("pkg.d/run") is not an extension
    if (ext.isNotEmpty() && !ext.contains('/')) {
        EXT_MAP[".$ext"]?.let { return it }
    }
    val firstLine = try {
        File(filename).bufferedReader().use { it.readLine() }
    } catch (e: Exception) {
        null
    }
    detectLanguageFromShebang(firstLine)?.let { return it }
    if (ext.isEmpty() || ext.contains('/')) {
        throw RuntimeException("Cannot detect language: no file extension or recognised shebang")
    }
    throw RuntimeException("Unsupported file extension: .$ext")
}

/**
 * Detect language from a shebang line (line 1 only), matching un.c.
 * Handles direct paths ("#!/usr/bin/python3") and env style
 * ("#!/usr/bin/env python3", "#!/usr/bin/env -S deno run").
 */
fun detectLanguageFromShebang(code: String?): String? {
    if (code == null || !code.startsWith("#!")) return null
    val line = code.substring(2).split('\n', '\r', limit = 2)[0]
    var viaEnv = false
    for (raw in line.trim().split(Regex("[ \t]+"))) {
        var tok = raw
        if (tok.isEmpty()) return null
        if (viaEnv) {
            if (tok.startsWith("-")) {
                // "-S" may be glued to its command: "-Sdeno"
                if (tok.length > 2 && tok[1] == 'S') tok = tok.substring(2) else continue
            } else if (tok.contains('=')) {
                continue  // env VAR=value assignment
            }
        }
        val base = tok.substringAfterLast('/')
        if (base.isEmpty()) return null
        if (!viaEnv && base == "env") {
            viaEnv = true
            continue
        }
        SHEBANG_MAP[base]?.let { return it }
        // Strip version suffix: "python3.12" -> python, "gforth-0.7" -> gforth
        val stripped = base.trimEnd { it.isDigit() || it == '.' || it == '-' }
        return if (stripped.isNotEmpty() && stripped != base) SHEBANG_MAP[stripped] else null
    }
    return null
}

// Exception for 428 Sudo Challenge
class SudoChallengeException(val challengeId: String?, val responseBody: String) : RuntimeException("Sudo challenge required")

fun apiRequest(endpoint: String, method: String, data: Map<String, Any>?, publicKey: String?, secretKey: String): Map<String, Any> {
    val timestamp = System.currentTimeMillis() / 1000
    val body = if (data != null) toJson(data) else ""
    val signatureData = "$timestamp:$method:${signingPath(endpoint)}:$body"
    val signature = hmacSha256(secretKey, signatureData)

    val url = URL(API_BASE + endpoint)
    val connection = url.openConnection() as HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    connection.instanceFollowRedirects = false

    connection.requestMethod = method
    connection.setRequestProperty("Authorization", "Bearer $publicKey")
    connection.setRequestProperty("X-Timestamp", timestamp.toString())
    connection.setRequestProperty("X-Signature", signature)
    connection.setRequestProperty("Content-Type", "application/json")
    connection.connectTimeout = 30000
    connection.readTimeout = 300000

    if (data != null) {
        connection.doOutput = true
        connection.outputStream.use { it.write(body.toByteArray()) }
    }

    if (connection.responseCode !in 200..299) {
        val error = connection.errorStream?.bufferedReader()?.readText() ?: ""
        if (connection.responseCode == 428) {
            // Extract challenge_id from response
            var challengeId: String? = null
            try {
                val errorJson = parseJson(error)
                challengeId = errorJson["challenge_id"]?.toString()
            } catch (e: Exception) {
                // Ignore parse errors
            }
            throw SudoChallengeException(challengeId, error)
        }
        if (connection.responseCode == 401 && error.lowercase().contains("timestamp")) {
            System.err.println("${RED}Error: Request timestamp expired (must be within 5 minutes of server time)${RESET}")
            System.err.println("${YELLOW}Your computer's clock may have drifted.${RESET}")
            System.err.println("Check your system time and sync with NTP if needed:")
            System.err.println("  Linux:   sudo ntpdate -s time.nist.gov")
            System.err.println("  macOS:   sudo sntp -sS time.apple.com")
            System.err.println("  Windows: w32tm /resync")
            exitProcess(1)
        }
        throw httpError(connection, error)
    }

    val response = connection.inputStream.bufferedReader().readText()
    return parseJson(response)
}

fun apiRequestWithSudo(endpoint: String, method: String, data: Map<String, Any>?, publicKey: String?, secretKey: String, otp: String, challengeId: String?): Map<String, Any> {
    val timestamp = System.currentTimeMillis() / 1000
    val body = if (data != null) toJson(data) else ""
    val signatureData = "$timestamp:$method:${signingPath(endpoint)}:$body"
    val signature = hmacSha256(secretKey, signatureData)

    val url = URL(API_BASE + endpoint)
    val connection = url.openConnection() as HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    connection.instanceFollowRedirects = false

    connection.requestMethod = method
    connection.setRequestProperty("Authorization", "Bearer $publicKey")
    connection.setRequestProperty("X-Timestamp", timestamp.toString())
    connection.setRequestProperty("X-Signature", signature)
    connection.setRequestProperty("Content-Type", "application/json")
    connection.setRequestProperty("X-Sudo-OTP", otp)
    if (challengeId != null) {
        connection.setRequestProperty("X-Sudo-Challenge", challengeId)
    }
    connection.connectTimeout = 30000
    connection.readTimeout = 300000

    if (data != null) {
        connection.doOutput = true
        connection.outputStream.use { it.write(body.toByteArray()) }
    }

    if (connection.responseCode !in 200..299) {
        val error = connection.errorStream?.bufferedReader()?.readText() ?: ""
        throw httpError(connection, error)
    }

    val response = connection.inputStream.bufferedReader().readText()
    return parseJson(response)
}

fun handleSudoChallenge(challengeId: String?, method: String, endpoint: String, data: Map<String, Any>?, publicKey: String?, secretKey: String): Map<String, Any> {
    // Never read an OTP from piped stdin: refuse rather than hang or
    // consume script input as the code.
    if (!stdinIsTerminal()) {
        val msg = "sudo OTP required but stdin is not a terminal; re-run interactively"
        System.err.println("Error: $msg")
        throw RuntimeException(msg)
    }
    System.err.println("${YELLOW}Confirmation required. Check your email for a one-time code.${RESET}")
    System.err.print("Enter OTP: ")
    System.err.flush()

    val reader = java.io.BufferedReader(java.io.InputStreamReader(System.`in`))
    val otp = reader.readLine()?.trim()

    if (otp.isNullOrEmpty()) {
        throw RuntimeException("Operation cancelled - no OTP provided")
    }

    return apiRequestWithSudo(endpoint, method, data, publicKey, secretKey, otp, challengeId)
}

fun apiRequestDestructive(endpoint: String, method: String, data: Map<String, Any>?, publicKey: String?, secretKey: String): Map<String, Any> {
    return try {
        apiRequest(endpoint, method, data, publicKey, secretKey)
    } catch (e: SudoChallengeException) {
        handleSudoChallenge(e.challengeId, method, endpoint, data, publicKey, secretKey)
    }
}

fun apiRequestPatch(endpoint: String, data: Map<String, Any>, publicKey: String?, secretKey: String): Map<String, Any> {
    val timestamp = System.currentTimeMillis() / 1000
    val body = toJson(data)
    val signatureData = "$timestamp:PATCH:${signingPath(endpoint)}:$body"
    val signature = hmacSha256(secretKey, signatureData)

    // HttpURLConnection refuses PATCH (ProtocolException); java.net.http.HttpClient
    // sends any method, with exactly the body we signed.
    val request = java.net.http.HttpRequest.newBuilder(java.net.URI.create(API_BASE + endpoint))
        .timeout(java.time.Duration.ofMillis(300000))
        .header("Authorization", "Bearer $publicKey")
        .header("X-Timestamp", timestamp.toString())
        .header("X-Signature", signature)
        .header("Content-Type", "application/json")
        .method("PATCH", java.net.http.HttpRequest.BodyPublishers.ofString(body, java.nio.charset.StandardCharsets.UTF_8))
        .build()
    val response = try {
        java.net.http.HttpClient.newBuilder()
            // Never follow redirects: HMAC headers must not leak to another host
            .followRedirects(java.net.http.HttpClient.Redirect.NEVER)
            .connectTimeout(java.time.Duration.ofMillis(30000))
            .build()
            .send(request, java.net.http.HttpResponse.BodyHandlers.ofString(java.nio.charset.StandardCharsets.UTF_8))
    } catch (e: InterruptedException) {
        Thread.currentThread().interrupt()
        throw java.io.IOException("Request interrupted", e)
    }

    val status = response.statusCode()
    val responseBody = response.body() ?: ""
    if (status !in 200..299) {
        if (status == 401 && responseBody.lowercase().contains("timestamp")) {
            System.err.println("${RED}Error: Request timestamp expired (must be within 5 minutes of server time)${RESET}")
            System.err.println("${YELLOW}Your computer's clock may have drifted.${RESET}")
            System.err.println("Check your system time and sync with NTP if needed:")
            System.err.println("  Linux:   sudo ntpdate -s time.nist.gov")
            System.err.println("  macOS:   sudo sntp -sS time.apple.com")
            System.err.println("  Windows: w32tm /resync")
            exitProcess(1)
        }
        throw ApiException.fromResponse(status, responseBody, response.headers().firstValue("Retry-After").orElse(null))
    }

    return parseJson(responseBody)
}

fun apiRequestText(endpoint: String, method: String, body: String, publicKey: String?, secretKey: String): Pair<Boolean, String> {
    val timestamp = System.currentTimeMillis() / 1000
    val signatureData = "$timestamp:$method:${signingPath(endpoint)}:$body"
    val signature = hmacSha256(secretKey, signatureData)

    val url = URL(API_BASE + endpoint)
    val connection = url.openConnection() as HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    connection.instanceFollowRedirects = false

    connection.requestMethod = method
    connection.setRequestProperty("Authorization", "Bearer $publicKey")
    connection.setRequestProperty("X-Timestamp", timestamp.toString())
    connection.setRequestProperty("X-Signature", signature)
    connection.setRequestProperty("Content-Type", "text/plain")
    connection.connectTimeout = 30000
    connection.readTimeout = 300000

    connection.doOutput = true
    connection.outputStream.use { it.write(body.toByteArray()) }

    return if (connection.responseCode in 200..299) {
        Pair(true, connection.inputStream.bufferedReader().readText())
    } else {
        Pair(false, connection.errorStream?.bufferedReader()?.readText() ?: "")
    }
}

const val MAX_ENV_CONTENT_SIZE = 65536

fun readEnvFile(path: String): String {
    val file = File(path)
    if (!file.exists()) {
        System.err.println("${RED}Error: Env file not found: $path${RESET}")
        exitProcess(1)
    }
    return file.readText()
}

fun buildEnvContent(envs: List<String>, envFile: String?): String {
    val lines = mutableListOf<String>()
    lines.addAll(envs)
    if (envFile != null) {
        val content = readEnvFile(envFile)
        for (line in content.lines()) {
            val trimmed = line.trim()
            if (trimmed.isNotEmpty() && !trimmed.startsWith("#")) {
                lines.add(trimmed)
            }
        }
    }
    return lines.joinToString("\n")
}

fun serviceEnvStatus(serviceId: String, publicKey: String?, secretKey: String): Map<String, Any> {
    return apiRequest("/services/${pathSeg(serviceId)}/env", "GET", null, publicKey, secretKey)
}

fun serviceEnvSet(serviceId: String, envContent: String, publicKey: String?, secretKey: String): Boolean {
    if (envContent.length > MAX_ENV_CONTENT_SIZE) {
        System.err.println("${RED}Error: Env content exceeds maximum size of 64KB${RESET}")
        return false
    }
    val (success, _) = apiRequestText("/services/${pathSeg(serviceId)}/env", "PUT", envContent, publicKey, secretKey)
    return success
}

fun serviceEnvExport(serviceId: String, publicKey: String?, secretKey: String): Map<String, Any> {
    return apiRequest("/services/${pathSeg(serviceId)}/env/export", "POST", emptyMap(), publicKey, secretKey)
}

fun serviceEnvDelete(serviceId: String, publicKey: String?, secretKey: String): Boolean {
    return try {
        apiRequest("/services/${pathSeg(serviceId)}/env", "DELETE", null, publicKey, secretKey)
        true
    } catch (e: Exception) {
        false
    }
}

fun cmdServiceEnv(args: Args) {
    val (publicKey, secretKey) = getApiKeys(args.apiKey, args.accountIndex)
    val action = args.envAction
    val target = args.envTarget

    when (action) {
        "status" -> {
            if (target == null) {
                System.err.println("${RED}Error: service env status requires service ID${RESET}")
                exitProcess(1)
            }
            val result = serviceEnvStatus(target, publicKey, secretKey)
            val hasVault = result["has_vault"] as? Boolean ?: false
            if (hasVault) {
                println("${GREEN}Vault: configured${RESET}")
                val envCount = result["env_count"]
                if (envCount != null) println("Variables: $envCount")
                val updatedAt = result["updated_at"]
                if (updatedAt != null) println("Updated: $updatedAt")
            } else {
                println("${YELLOW}Vault: not configured${RESET}")
            }
        }
        "set" -> {
            if (target == null) {
                System.err.println("${RED}Error: service env set requires service ID${RESET}")
                exitProcess(1)
            }
            if (args.env.isEmpty() && args.envFile == null) {
                System.err.println("${RED}Error: service env set requires -e or --env-file${RESET}")
                exitProcess(1)
            }
            val envContent = buildEnvContent(args.env, args.envFile)
            if (serviceEnvSet(target, envContent, publicKey, secretKey)) {
                println("${GREEN}Vault updated for service $target${RESET}")
            } else {
                System.err.println("${RED}Error: Failed to update vault${RESET}")
                exitProcess(1)
            }
        }
        "export" -> {
            if (target == null) {
                System.err.println("${RED}Error: service env export requires service ID${RESET}")
                exitProcess(1)
            }
            val result = serviceEnvExport(target, publicKey, secretKey)
            val content = (result["env"] ?: result["content"]) as? String
            if (content != null) print(content)
        }
        "delete" -> {
            if (target == null) {
                System.err.println("${RED}Error: service env delete requires service ID${RESET}")
                exitProcess(1)
            }
            if (serviceEnvDelete(target, publicKey, secretKey)) {
                println("${GREEN}Vault deleted for service $target${RESET}")
            } else {
                System.err.println("${RED}Error: Failed to delete vault${RESET}")
                exitProcess(1)
            }
        }
        else -> {
            System.err.println("${RED}Error: Unknown env action: $action${RESET}")
            System.err.println("Usage: kotlin UnKt service env <status|set|export|delete> <service_id>")
            exitProcess(1)
        }
    }
}

// RFC 8259 string quoting: escape quote, backslash and every control char < 0x20
fun jsonQuote(str: String): String {
    val sb = StringBuilder(str.length + 2)
    sb.append('"')
    for (c in str) {
        when (c) {
            '"' -> sb.append("\\\"")
            '\\' -> sb.append("\\\\")
            '\n' -> sb.append("\\n")
            '\r' -> sb.append("\\r")
            '\t' -> sb.append("\\t")
            '\b' -> sb.append("\\b")
            '\u000C' -> sb.append("\\f")
            else -> if (c < ' ') sb.append(String.format("\\u%04x", c.code)) else sb.append(c)
        }
    }
    sb.append('"')
    return sb.toString()
}

fun toJson(obj: Any?): String = when (obj) {
    null -> "null"
    is String -> jsonQuote(obj)
    is Number -> obj.toString()
    is Boolean -> obj.toString()
    is Map<*, *> -> {
        val entries = obj.entries.joinToString(",") { (k, v) ->
            "${toJson(k.toString())}:${toJson(v)}"
        }
        "{$entries}"
    }
    is List<*> -> {
        val items = obj.joinToString(",") { toJson(it) }
        "[$items]"
    }
    else -> toJson(obj.toString())
}

fun parseJson(json: String): Map<String, Any> {
    val trimmed = json.trim()
    if (trimmed.startsWith("[")) {
        val (arr, _) = parseJsonValue(trimmed, 0)
        return mapOf("items" to arr)
    }
    if (!trimmed.startsWith("{")) return emptyMap()

    val result = mutableMapOf<String, Any>()
    var i = 1

    while (i < trimmed.length) {
        while (i < trimmed.length && trimmed[i].isWhitespace()) i++
        if (trimmed[i] == '}') break

        if (trimmed[i] == '"') {
            val keyStart = ++i
            while (i < trimmed.length && trimmed[i] != '"') {
                if (trimmed[i] == '\\') i++
                i++
            }
            val key = trimmed.substring(keyStart, i).replace("\\\"", "\"").replace("\\\\", "\\")
            i++

            while (i < trimmed.length && (trimmed[i].isWhitespace() || trimmed[i] == ':')) i++

            val (value, endIdx) = parseJsonValue(trimmed, i)
            result[key] = value
            i = endIdx

            while (i < trimmed.length && (trimmed[i].isWhitespace() || trimmed[i] == ',')) i++
        } else {
            i++
        }
    }
    return result
}

fun parseJsonValue(json: String, start: Int): Pair<Any, Int> {
    var i = start
    while (i < json.length && json[i].isWhitespace()) i++

    return when {
        json[i] == '"' -> {
            i++
            val sb = StringBuilder()
            var escaped = false
            while (i < json.length) {
                val c = json[i]
                when {
                    escaped -> {
                        when (c) {
                            'n' -> sb.append('\n')
                            'r' -> sb.append('\r')
                            't' -> sb.append('\t')
                            '"' -> sb.append('"')
                            '\\' -> sb.append('\\')
                            else -> sb.append(c)
                        }
                        escaped = false
                    }
                    c == '\\' -> escaped = true
                    c == '"' -> return Pair(sb.toString(), i + 1)
                    else -> sb.append(c)
                }
                i++
            }
            Pair(sb.toString(), i)
        }
        json[i] == '{' -> {
            var depth = 1
            val objStart = i++
            while (i < json.length && depth > 0) {
                if (json[i] == '{') depth++
                else if (json[i] == '}') depth--
                i++
            }
            Pair(parseJson(json.substring(objStart, i)), i)
        }
        json[i] == '[' -> {
            val list = mutableListOf<Any>()
            i++
            while (i < json.length) {
                while (i < json.length && json[i].isWhitespace()) i++
                if (json[i] == ']') {
                    i++
                    break
                }
                val (item, endIdx) = parseJsonValue(json, i)
                list.add(item)
                i = endIdx
                while (i < json.length && (json[i].isWhitespace() || json[i] == ',')) i++
            }
            Pair(list, i)
        }
        json[i].isDigit() || json[i] == '-' -> {
            val numStart = i
            while (i < json.length && (json[i].isDigit() || json[i] == '.' || json[i] == '-')) i++
            val num = json.substring(numStart, i)
            Pair(if (num.contains(".")) num.toDouble() else (num.toIntOrNull() ?: num.toLongOrNull() ?: num.toDouble()), i)
        }
        json.startsWith("true", i) -> Pair(true, i + 4)
        json.startsWith("false", i) -> Pair(false, i + 5)
        json.startsWith("null", i) -> Pair("null", i + 4)
        else -> Pair("null", i)
    }
}

private fun buildInputFiles(files: List<String>, filePaths: List<String>): List<Map<String, String>> {
    val inputFiles = mutableListOf<Map<String, String>>()
    for (filepath in files) {
        val file = File(filepath)
        if (!file.exists()) {
            System.err.println("${RED}Error: Input file not found: $filepath${RESET}")
            exitProcess(1)
        }
        inputFiles.add(mapOf(
            "filename" to file.name,
            "content" to Base64.getEncoder().encodeToString(file.readBytes())
        ))
    }
    for (filepath in filePaths) {
        val file = File(filepath)
        if (!file.exists()) {
            System.err.println("${RED}Error: Input file not found: $filepath${RESET}")
            exitProcess(1)
        }
        inputFiles.add(mapOf(
            "filename" to filepath,
            "content" to Base64.getEncoder().encodeToString(file.readBytes())
        ))
    }
    return inputFiles
}

fun parseArgs(args: Array<String>): Args {
    val result = Args()
    var i = 0
    fun requireArg(flag: String): String {
        if (i + 1 >= args.size) {
            System.err.println("${RED}Error: $flag requires a value${RESET}")
            exitProcess(1)
        }
        return args[++i]
    }
    while (i < args.size) {
        val flag = args[i]
        when (flag) {
            "session" -> result.command = "session"
            "service" -> result.command = "service"
            "snapshot" -> result.command = "snapshot"
            "languages" -> result.command = "languages"
            "key" -> result.command = "key"
            "image" -> result.command = "image"
            "--json" -> result.jsonOutput = true
            "-k", "--api-key" -> result.apiKey = requireArg(flag)
            "-n", "--network" -> result.network = requireArg(flag)
            "-v", "--vcpu" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: $flag requires a vCPU count (1-8)${RESET}")
                    exitProcess(1)
                }
                val parsedVcpu = args[++i].toIntOrNull()
                if (parsedVcpu == null || parsedVcpu < 1 || parsedVcpu > 8) {
                    System.err.println("${RED}Error: vCPU must be an integer between 1 and 8${RESET}")
                    exitProcess(1)
                }
                result.vcpu = parsedVcpu
                result.vcpuSpecified = true
            }
            "-e", "--env" -> result.env.add(requireArg(flag))
            "-f", "--file", "--files" -> result.files.add(requireArg(flag))
            "-F", "--file-path" -> result.filePaths.add(requireArg(flag))
            "-a", "--artifacts" -> result.artifacts = true
            "-o", "--output", "--output-dir" -> {
                if (i + 1 >= args.size) {
                    System.err.println("Error: $flag requires a directory argument")
                    exitProcess(2)
                }
                result.outputDir = args[++i]
                // -o DIR implies -a: ask the API to return artifacts
                result.artifacts = true
            }
            "-l", "--list" -> {
                when (result.command) {
                    "session" -> result.sessionList = true
                    "service" -> result.serviceList = true
                    "image" -> result.imageList = true
                    "snapshot" -> result.snapshotList = true
                }
            }
            "-s", "--shell" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: $flag requires a shell name${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                if (result.command == "snapshot") result.snapshotShell = v
                else result.sessionShell = v
            }
            "--kill" -> result.sessionKill = requireArg(flag)
            "--tmux" -> result.sessionTmux = true
            "--screen" -> result.sessionScreen = true
            "--boost" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --boost requires a session ID${RESET}")
                    exitProcess(1)
                }
                result.sessionBoost = args[++i]
            }
            "--unboost" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --unboost requires a session ID${RESET}")
                    exitProcess(1)
                }
                result.sessionUnboost = args[++i]
            }
            "--snapshot" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --snapshot requires an ID${RESET}")
                    exitProcess(1)
                }
                val id = args[++i]
                when (result.command) {
                    "session" -> result.sessionSnapshot = id
                    "service" -> result.serviceSnapshot = id
                }
            }
            "--snapshot-name" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --snapshot-name requires a name${RESET}")
                    exitProcess(1)
                }
                result.snapshotName = args[++i]
            }
            "--hot" -> result.snapshotHot = true
            "--name" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --name requires a name${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                when (result.command) {
                    "image" -> result.imageName = v
                    "snapshot" -> result.snapshotName = v
                    else -> result.serviceName = v
                }
            }
            "--ports" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --ports requires a port list${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                when (result.command) {
                    "image" -> result.imagePorts = v
                    "snapshot" -> result.snapshotPorts = v
                    else -> result.servicePorts = v
                }
            }
            "--domains" -> result.serviceDomains = requireArg(flag)
            "--type", "--clone-type" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: $flag requires a type${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                if (result.command == "snapshot") result.snapshotType = v
                else result.serviceType = v
            }
            "--bootstrap" -> result.serviceBootstrap = requireArg(flag)
            "--bootstrap-file" -> result.serviceBootstrapFile = requireArg(flag)
            "--logs" -> result.serviceLogs = requireArg(flag)
            "--tail" -> result.serviceTail = requireArg(flag)
            "--freeze" -> result.serviceSleep = requireArg(flag)
            "--unfreeze" -> result.serviceWake = requireArg(flag)
            "--destroy" -> result.serviceDestroy = requireArg(flag)
            "--redeploy" -> result.serviceRedeploy = requireArg(flag)
            "--resize" -> result.serviceResize = requireArg(flag)
            "--fork" -> {
                if (i + 1 >= args.size || args[i + 1].isEmpty() || args[i + 1].startsWith("-")) {
                    System.err.println("${RED}Error: --fork requires a service ID${RESET}")
                    exitProcess(1)
                }
                result.serviceFork = args[++i]
            }
            "--no-start" -> result.serviceNoStart = true
            "--cron" -> {
                if (i + 1 >= args.size || args[i + 1].isEmpty() || args[i + 1].startsWith("-")) {
                    System.err.println("${RED}Error: --cron requires a service ID${RESET}")
                    exitProcess(1)
                }
                result.serviceCron = args[++i]
            }
            "--cron-set" -> {
                if (i + 3 >= args.size || args[i + 1].isEmpty() || args[i + 1].startsWith("-")) {
                    System.err.println("${RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND${RESET}")
                    exitProcess(1)
                }
                result.serviceCronSet = args[i + 1]
                result.serviceCronSchedule = args[i + 2]
                result.serviceCronCommand = args[i + 3]
                i += 3
            }
            "--cron-sync" -> {
                if (i + 1 >= args.size || args[i + 1].isEmpty() || args[i + 1].startsWith("-")) {
                    System.err.println("${RED}Error: --cron-sync requires a service ID${RESET}")
                    exitProcess(1)
                }
                result.serviceCronSync = args[++i]
            }
            "--cron-clear" -> {
                if (i + 1 >= args.size || args[i + 1].isEmpty() || args[i + 1].startsWith("-")) {
                    System.err.println("${RED}Error: --cron-clear requires a service ID${RESET}")
                    exitProcess(1)
                }
                result.serviceCronClear = args[++i]
            }
            "--max-unattended" -> {
                if (i + 1 >= args.size || args[i + 1].isEmpty()) {
                    System.err.println("${RED}Error: --max-unattended requires an integer between 1 and 100${RESET}")
                    exitProcess(1)
                }
                result.serviceMaxUnattended = args[++i]
            }
            "--add-domain" -> result.serviceAddDomain = requireArg(flag)
            "--remove-domain" -> result.serviceRemoveDomain = requireArg(flag)
            "--set-domains" -> result.serviceSetDomains = requireArg(flag)
            "--unfreeze-on-demand" -> result.serviceCreateUnfreezeOnDemand = true
            "--set-unfreeze-on-demand" -> {
                if (i + 2 >= args.size) {
                    System.err.println("${RED}Error: --set-unfreeze-on-demand requires ID and true|false${RESET}")
                    exitProcess(1)
                }
                result.serviceUnfreezeOnDemand = args[++i]
                val rawBool = args[++i]
                when (rawBool.lowercase()) {
                    "true", "1" -> result.serviceUnfreezeOnDemandValue = true
                    "false", "0" -> result.serviceUnfreezeOnDemandValue = false
                    else -> {
                        System.err.println("${RED}Error: --set-unfreeze-on-demand requires true|false (or 1|0), got: $rawBool${RESET}")
                        exitProcess(1)
                    }
                }
            }
            "--auto-unfreeze" -> {
                result.serviceUnfreezeOnDemand = requireArg(flag)
                result.serviceUnfreezeOnDemandValue = true
            }
            "--no-auto-unfreeze" -> {
                result.serviceUnfreezeOnDemand = requireArg(flag)
                result.serviceUnfreezeOnDemandValue = false
            }
            "--show-freeze-page" -> {
                result.serviceShowFreezePage = requireArg(flag)
                result.serviceshowFreezePageValue = true
            }
            "--no-show-freeze-page" -> {
                result.serviceShowFreezePage = requireArg(flag)
                result.serviceshowFreezePageValue = false
            }
            "--execute" -> result.serviceExecute = requireArg(flag)
            "--command" -> result.serviceCommand = requireArg(flag)
            "--dump-bootstrap" -> result.serviceDumpBootstrap = requireArg(flag)
            "--dump-file" -> result.serviceDumpFile = requireArg(flag)
            "--buy-credit" -> result.keyBuyCredit = true
            "--rotate" -> result.keyRotate = true
            "--otp" -> result.keyOtp = requireArg(flag)
            "--account" -> {
                val parsedAccount = parseAccountIndex(requireArg(flag))
                if (parsedAccount == null) {
                    System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                    exitProcess(1)
                }
                result.accountIndex = parsedAccount
            }
            "--os" -> result.targetOs = parseOsFlag(if (i + 1 < args.size) args[++i] else null)
            "--env-file" -> result.envFile = requireArg(flag)
            "--info" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --info requires an ID${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                when (result.command) {
                    "service" -> result.serviceInfo = v
                    "image" -> result.imageInfo = v
                    "snapshot" -> result.snapshotInfo = v
                }
            }
            "--delete" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --delete requires an ID${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                when (result.command) {
                    "image" -> result.imageDelete = v
                    "snapshot" -> result.snapshotDelete = v
                }
            }
            "--lock" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --lock requires an ID${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                when (result.command) {
                    "service" -> result.serviceLock = v
                    "snapshot" -> result.snapshotLock = v
                    "image" -> result.imageLock = v
                }
            }
            "--unlock" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --unlock requires an ID${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                when (result.command) {
                    "service" -> result.serviceUnlock = v
                    "snapshot" -> result.snapshotUnlock = v
                    "image" -> result.imageUnlock = v
                }
            }
            "--restore" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --restore requires a snapshot ID${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                if (result.command == "snapshot") result.snapshotRestore = v
            }
            "--publish" -> {
                if (result.command == "image") result.imagePublish = requireArg(flag)
            }
            "--source-type" -> result.imageSourceType = requireArg(flag)
            "--visibility" -> {
                if (result.command == "image") {
                    result.imageVisibility = requireArg(flag)
                    if (i + 1 < args.size && !args[i + 1].startsWith("-")) {
                        result.imageVisibilityMode = args[++i]
                    }
                }
            }
            "--spawn" -> {
                if (result.command == "image") result.imageSpawn = requireArg(flag)
            }
            "--clone" -> {
                if (i + 1 >= args.size) {
                    System.err.println("${RED}Error: --clone requires an ID${RESET}")
                    exitProcess(1)
                }
                val v = args[++i]
                when (result.command) {
                    "image" -> result.imageClone = v
                    "snapshot" -> result.snapshotClone = v
                }
            }
            "--owned", "--shared", "--public" -> {
                if (result.command == "image") result.imageFilter = flag.substring(2)
            }
            "--description" -> result.imageDescription = requireArg(flag)
            "--grant", "--revoke", "--transfer" -> {
                if (i + 2 >= args.size) {
                    System.err.println("${RED}Error: $flag requires ID and API key${RESET}")
                    kotlin.system.exitProcess(1)
                }
                val id = args[++i]
                val key = args[++i]
                if (result.command == "image") {
                    when (flag) {
                        "--grant" -> { result.imageGrant = id; result.imageGrantKey = key }
                        "--revoke" -> { result.imageRevoke = id; result.imageRevokeKey = key }
                        else -> { result.imageTransfer = id; result.imageTransferKey = key }
                    }
                }
            }
            "--trusted" -> {
                if (result.command == "image") result.imageTrusted = requireArg(flag)
            }
            "env" -> {
                if (result.command == "service" && i + 1 < args.size) {
                    result.envAction = args[++i]
                    if (i + 1 < args.size && !args[i + 1].startsWith("-")) {
                        result.envTarget = args[++i]
                    }
                }
            }
            else -> {
                if (flag.startsWith("--os=")) {
                    result.targetOs = parseOsFlag(flag.substring("--os=".length))
                } else if (flag.startsWith("--fork=")) {
                    val v = flag.substring("--fork=".length)
                    if (v.isEmpty()) {
                        System.err.println("${RED}Error: --fork requires a service ID${RESET}")
                        exitProcess(1)
                    }
                    result.serviceFork = v
                } else if (flag.startsWith("--cron=")) {
                    val v = flag.substring("--cron=".length)
                    if (v.isEmpty()) {
                        System.err.println("${RED}Error: --cron requires a service ID${RESET}")
                        exitProcess(1)
                    }
                    result.serviceCron = v
                } else if (flag.startsWith("--cron-sync=")) {
                    val v = flag.substring("--cron-sync=".length)
                    if (v.isEmpty()) {
                        System.err.println("${RED}Error: --cron-sync requires a service ID${RESET}")
                        exitProcess(1)
                    }
                    result.serviceCronSync = v
                } else if (flag.startsWith("--cron-clear=")) {
                    val v = flag.substring("--cron-clear=".length)
                    if (v.isEmpty()) {
                        System.err.println("${RED}Error: --cron-clear requires a service ID${RESET}")
                        exitProcess(1)
                    }
                    result.serviceCronClear = v
                } else if (flag.startsWith("--max-unattended=")) {
                    val v = flag.substring("--max-unattended=".length)
                    if (v.isEmpty()) {
                        System.err.println("${RED}Error: --max-unattended requires an integer between 1 and 100${RESET}")
                        exitProcess(1)
                    }
                    result.serviceMaxUnattended = v
                } else if (flag.startsWith("--name=")) {
                    val v = flag.substring("--name=".length)
                    when (result.command) {
                        "image" -> result.imageName = v
                        "snapshot" -> result.snapshotName = v
                        else -> result.serviceName = v
                    }
                } else if (flag.startsWith("--ports=")) {
                    val v = flag.substring("--ports=".length)
                    when (result.command) {
                        "image" -> result.imagePorts = v
                        "snapshot" -> result.snapshotPorts = v
                        else -> result.servicePorts = v
                    }
                } else if (flag.startsWith("--network=")) {
                    result.network = flag.substring("--network=".length)
                } else if (flag.startsWith("--vcpu=")) {
                    val raw = flag.substring("--vcpu=".length)
                    val parsedVcpu = if (raw.isNotEmpty() && raw.all { it in '0'..'9' }) raw.toIntOrNull() else null
                    if (parsedVcpu == null || parsedVcpu < 1 || parsedVcpu > 8) {
                        System.err.println("${RED}Error: vCPU must be an integer between 1 and 8${RESET}")
                        exitProcess(1)
                    }
                    result.vcpu = parsedVcpu
                    result.vcpuSpecified = true
                } else if (flag.startsWith("--account=")) {
                    val parsedAccount = parseAccountIndex(flag.substring("--account=".length))
                    if (parsedAccount == null) {
                        System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                        exitProcess(1)
                    }
                    result.accountIndex = parsedAccount
                } else if (flag.startsWith("-")) {
                    System.err.println("${RED}Unknown option: $flag${RESET}")
                    kotlin.system.exitProcess(1)
                } else {
                    result.sourceFile = flag
                }
            }
        }
        i++
    }
    return result
}

// ============================================================================
// Library Functions (for programmatic use)
// ============================================================================

/**
 * SDK version string.
 */
fun version(): String = "4.4.0"

/**
 * Check API health status.
 */
fun healthCheck(): Boolean {
    return try {
        val url = URL("$API_BASE/health")
        val connection = url.openConnection() as HttpURLConnection
        // Never follow redirects: HMAC headers must not leak to another host
        connection.instanceFollowRedirects = false
        connection.requestMethod = "GET"
        connection.connectTimeout = 5000
        connection.readTimeout = 5000
        connection.responseCode == 200
    } catch (e: Exception) {
        false
    }
}

/**
 * Generate HMAC-SHA256 signature.
 */
fun hmacSign(secretKey: String, message: String): String {
    val mac = Mac.getInstance("HmacSHA256")
    val keySpec = SecretKeySpec(secretKey.toByteArray(Charsets.UTF_8), "HmacSHA256")
    mac.init(keySpec)
    return mac.doFinal(message.toByteArray(Charsets.UTF_8)).joinToString("") { "%02x".format(it) }
}

/**
 * Execute code synchronously.
 * os: target OS, "linux" or "freebsd" (null = omitted, API default linux); invalid throws IllegalArgumentException.
 */
fun execute(language: String, code: String, publicKey: String? = null, secretKey: String? = null, os: String? = null): Map<String, Any> {
    val targetOs = normalizeOs(os)
    val (pk, sk) = if (publicKey != null && secretKey != null) {
        Pair(publicKey, secretKey)
    } else {
        getApiKeys(null)
    }
    val payload = mutableMapOf<String, Any>("language" to language, "code" to code)
    if (targetOs != null) payload["os"] = targetOs
    // POST /execute may answer 202 with only a job_id: poll GET /jobs/:id
    // (bounded to 600s) and lift any nested "result" to the top level.
    return awaitServiceExecJob(apiRequest("/execute", "POST", payload, pk, sk), pk, sk)
}

/**
 * Execute code asynchronously, returns job ID.
 */
fun executeAsync(language: String, code: String, publicKey: String? = null, secretKey: String? = null, os: String? = null): String? {
    val targetOs = normalizeOs(os)
    val (pk, sk) = if (publicKey != null && secretKey != null) {
        Pair(publicKey, secretKey)
    } else {
        getApiKeys(null)
    }
    val payload = mutableMapOf<String, Any>("language" to language, "code" to code)
    if (targetOs != null) payload["os"] = targetOs
    val result = apiRequest("/execute/async", "POST", payload, pk, sk)
    return result["job_id"]?.toString()
}

/**
 * Get job status and result.
 */
fun getJob(jobId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) {
        Pair(publicKey, secretKey)
    } else {
        getApiKeys(null)
    }
    return apiRequest("/jobs/${pathSeg(jobId)}", "GET", null, pk, sk)
}

/**
 * Get job status, retrying HTTP 429 up to MAX_RATE_LIMIT_RETRIES times
 * (honouring Retry-After) before giving up.
 */
fun getJobRateLimited(jobId: String, publicKey: String?, secretKey: String): Map<String, Any> {
    var attempt = 0
    while (true) {
        try {
            return getJob(jobId, publicKey, secretKey)
        } catch (e: ApiException) {
            if (!e.isRateLimited || attempt >= MAX_RATE_LIMIT_RETRIES) throw e
            Thread.sleep(rateLimitDelayMs(e, attempt++))
        }
    }
}

/**
 * First non-empty value among keys of an API response (e.g. "session_id", "id"), or null.
 */
fun firstId(result: Map<String, Any?>?, vararg keys: String): String? {
    if (result == null) return null
    for (k in keys) {
        val v = result[k]?.toString()
        if (!v.isNullOrEmpty()) return v
    }
    return null
}

/**
 * POST /services/:id/execute may answer 202 with only a job_id; poll
 * GET /jobs/:job_id (path-segment validated) until a terminal status
 * before reading stdout/stderr.
 */
fun awaitServiceExecJob(result: Map<String, Any>, publicKey: String?, secretKey: String): Map<String, Any> {
    if (result.containsKey("stdout")) return result
    val jobId = firstId(result, "job_id") ?: return unwrapJobResult(result)
    pathSeg(jobId)
    val pollDelays = intArrayOf(300, 450, 700, 900, 650, 1600, 2000)
    val terminalStates = setOf("completed", "failed", "timeout", "cancelled")
    var pollCount = 0
    val deadline = System.currentTimeMillis() + 600_000L
    while (true) {
        if (System.currentTimeMillis() >= deadline) {
            throw RuntimeException("Job $jobId did not finish within 600s")
        }
        Thread.sleep(pollDelays[minOf(pollCount, pollDelays.size - 1)].toLong())
        pollCount++
        val job = getJobRateLimited(jobId, publicKey, secretKey)
        if ((job["status"]?.toString() ?: "") in terminalStates) return unwrapJobResult(job)
    }
}

/**
 * Merge a nested "result" object up to top level when "stdout" is absent.
 */
fun unwrapJobResult(job: Map<String, Any>): Map<String, Any> {
    if (job.containsKey("stdout")) return job
    val inner = job["result"] as? Map<*, *> ?: return job
    val merged = LinkedHashMap<String, Any>(job)
    for ((k, v) in inner) {
        if (k is String && v != null) merged[k] = v
    }
    return merged
}

const val DEFAULT_JOB_TIMEOUT_MS = 600_000L

/**
 * Wait for job completion with polling.
 */
fun waitJob(jobId: String, publicKey: String? = null, secretKey: String? = null, timeoutMs: Long = DEFAULT_JOB_TIMEOUT_MS): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) {
        Pair(publicKey, secretKey)
    } else {
        getApiKeys(null)
    }
    val effectiveTimeoutMs = if (timeoutMs > 0) timeoutMs else DEFAULT_JOB_TIMEOUT_MS
    val pollDelays = intArrayOf(300, 450, 700, 900, 650, 1600, 2000)
    val terminalStates = setOf("completed", "failed", "timeout", "cancelled")
    val startTime = System.currentTimeMillis()
    var pollCount = 0

    while (true) {
        val delayIdx = minOf(pollCount, pollDelays.size - 1)
        Thread.sleep(pollDelays[delayIdx].toLong())
        pollCount++

        if (System.currentTimeMillis() - startTime > effectiveTimeoutMs) {
            throw RuntimeException("Timeout waiting for job $jobId")
        }

        val result = getJobRateLimited(jobId, pk, sk)
        val status = result["status"]?.toString() ?: ""
        if (status in terminalStates) {
            return unwrapJobResult(result)
        }
    }
}

/**
 * Cancel a running job.
 */
fun cancelJob(jobId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) {
        Pair(publicKey, secretKey)
    } else {
        getApiKeys(null)
    }
    return apiRequest("/jobs/${pathSeg(jobId)}", "DELETE", null, pk, sk)
}

/**
 * List all jobs.
 */
fun listJobs(publicKey: String? = null, secretKey: String? = null): List<Map<String, Any>> {
    val (pk, sk) = if (publicKey != null && secretKey != null) {
        Pair(publicKey, secretKey)
    } else {
        getApiKeys(null)
    }
    val result = apiRequest("/jobs", "GET", null, pk, sk)
    @Suppress("UNCHECKED_CAST")
    return (result["jobs"] ?: result["items"]) as? List<Map<String, Any>> ?: emptyList()
}

/**
 * Get supported languages.
 */
fun getLanguages(publicKey: String? = null, secretKey: String? = null): List<String> {
    val cached = loadLanguagesCache()
    if (cached != null) return cached

    val (pk, sk) = if (publicKey != null && secretKey != null) {
        Pair(publicKey, secretKey)
    } else {
        getApiKeys(null)
    }
    val result = apiRequest("/languages", "GET", null, pk, sk)
    @Suppress("UNCHECKED_CAST")
    val languages = result["languages"] as? List<String> ?: emptyList()
    saveLanguagesCache(languages)
    return languages
}

// Session functions
fun sessionList(publicKey: String? = null, secretKey: String? = null): List<Map<String, Any>> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val result = apiRequest("/sessions", "GET", null, pk, sk)
    @Suppress("UNCHECKED_CAST")
    return result["sessions"] as? List<Map<String, Any>> ?: emptyList()
}

fun sessionGet(sessionId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/sessions/${pathSeg(sessionId)}", "GET", null, pk, sk)
}

fun sessionCreate(networkMode: String? = null, shell: String? = null, publicKey: String? = null, secretKey: String? = null, os: String? = null, multiplexer: String? = null): Map<String, Any> {
    val targetOs = normalizeOs(os)
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val payload = mutableMapOf<String, Any>("shell" to (shell ?: "bash"))
    if (networkMode != null) payload["network_mode"] = networkMode
    if (targetOs != null) payload["os"] = targetOs
    if (!multiplexer.isNullOrEmpty()) payload["multiplexer"] = multiplexer
    return apiRequest("/sessions", "POST", payload, pk, sk)
}

fun sessionDestroy(sessionId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestDestructive("/sessions/${pathSeg(sessionId)}", "DELETE", null, pk, sk)
}

fun sessionFreeze(sessionId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/sessions/${pathSeg(sessionId)}/freeze", "POST", null, pk, sk)
}

fun sessionUnfreeze(sessionId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/sessions/${pathSeg(sessionId)}/unfreeze", "POST", null, pk, sk)
}

fun sessionBoost(sessionId: String, vcpu: Int = 2, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/sessions/${pathSeg(sessionId)}/boost", "POST", mapOf("vcpu" to vcpu), pk, sk)
}

fun sessionUnboost(sessionId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/sessions/${pathSeg(sessionId)}/unboost", "POST", null, pk, sk)
}

fun sessionExecute(sessionId: String, command: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return awaitServiceExecJob(apiRequest("/sessions/${pathSeg(sessionId)}/execute", "POST", mapOf("language" to "bash", "code" to command), pk, sk), pk, sk)
}

// Service functions
fun serviceList(publicKey: String? = null, secretKey: String? = null): List<Map<String, Any>> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val result = apiRequest("/services", "GET", null, pk, sk)
    @Suppress("UNCHECKED_CAST")
    return result["services"] as? List<Map<String, Any>> ?: emptyList()
}

fun serviceGet(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}", "GET", null, pk, sk)
}

fun serviceCreate(name: String, ports: String? = null, domains: String? = null, bootstrap: String? = null, networkMode: String? = null, publicKey: String? = null, secretKey: String? = null, os: String? = null): String? {
    val targetOs = normalizeOs(os)
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val payload = mutableMapOf<String, Any>("name" to name)
    if (targetOs != null) payload["os"] = targetOs
    if (ports != null) payload["ports"] = parsePorts(ports)
    if (domains != null) {
        val domainList = domains.split(",").map { it.trim() }.filter { it.isNotEmpty() }
        if (domainList.isNotEmpty()) payload["custom_domains"] = domainList
    }
    if (bootstrap != null) payload["bootstrap"] = bootstrap
    if (networkMode != null) payload["network_mode"] = networkMode
    val result = apiRequest("/services", "POST", payload, pk, sk)
    return firstId(result, "service_id", "id")
}

fun serviceDestroy(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestDestructive("/services/${pathSeg(serviceId)}", "DELETE", null, pk, sk)
}

fun serviceFreeze(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}/freeze", "POST", null, pk, sk)
}

fun serviceUnfreeze(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}/unfreeze", "POST", null, pk, sk)
}

fun serviceLock(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}/lock", "POST", null, pk, sk)
}

fun serviceUnlock(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestDestructive("/services/${pathSeg(serviceId)}/unlock", "POST", null, pk, sk)
}

fun serviceSetUnfreezeOnDemand(serviceId: String, enabled: Boolean, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestPatch("/services/${pathSeg(serviceId)}", mapOf("unfreeze_on_demand" to enabled), pk, sk)
}

fun serviceSetShowFreezePage(serviceId: String, enabled: Boolean, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestPatch("/services/${pathSeg(serviceId)}", mapOf("show_freeze_page" to enabled), pk, sk)
}

fun serviceRedeploy(serviceId: String, bootstrap: String? = null, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val payload = if (bootstrap != null) mapOf("bootstrap" to bootstrap) else emptyMap()
    return apiRequest("/services/${pathSeg(serviceId)}/redeploy", "POST", payload, pk, sk)
}

fun serviceLogs(serviceId: String, allLogs: Boolean = false, publicKey: String? = null, secretKey: String? = null): String? {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val path = if (allLogs) "/services/${pathSeg(serviceId)}/logs?all=true" else "/services/${pathSeg(serviceId)}/logs"
    val result = apiRequest(path, "GET", null, pk, sk)
    return (result["log"] ?: result["logs"])?.toString()
}

fun serviceExecute(serviceId: String, command: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return awaitServiceExecJob(apiRequest("/services/${pathSeg(serviceId)}/execute", "POST", mapOf("command" to command), pk, sk), pk, sk)
}

fun serviceEnvGet(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}/env", "GET", null, pk, sk)
}

@JvmName("serviceEnvSetLib")
fun serviceEnvSet(serviceId: String, envContent: String, publicKey: String? = null, secretKey: String? = null): Boolean {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val (success, _) = apiRequestText("/services/${pathSeg(serviceId)}/env", "PUT", envContent, pk, sk)
    return success
}

fun serviceEnvDelete(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}/env", "DELETE", null, pk, sk)
}

@JvmName("serviceEnvExportLib")
fun serviceEnvExport(serviceId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}/env/export", "POST", emptyMap<String, Any>(), pk, sk)
}

fun serviceResize(serviceId: String, vcpu: Int, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestPatch("/services/${pathSeg(serviceId)}", mapOf("vcpu" to vcpu), pk, sk)
}

fun serviceFork(
    serviceId: String,
    name: String? = null,
    ports: Any? = null,
    vcpu: Int? = null,
    networkMode: String? = null,
    start: Boolean? = null,
    publicKey: String? = null,
    secretKey: String? = null
): Map<String, Any> {
    val sid = pathSeg(serviceId)
    val payload = mutableMapOf<String, Any>()
    if (!name.isNullOrEmpty()) {
        payload["name"] = name
    }
    if (ports != null) {
        when (ports) {
            is String -> {
                if (ports.isNotEmpty()) {
                    payload["ports"] = parsePorts(ports)
                }
            }
            is Collection<*> -> {
                val parsed = mutableListOf<Int>()
                for (item in ports) {
                    val p = when (item) {
                        is Int -> item
                        is Long -> if (item in 1..65535) item.toInt() else throw IllegalArgumentException("invalid port '$item' (must be 1-65535)")
                        is String -> {
                            val t = item.trim()
                            if (t.isEmpty() || !t.all { it in '0'..'9' }) {
                                throw IllegalArgumentException("invalid port '$t' (must be 1-65535)")
                            }
                            t.toIntOrNull() ?: throw IllegalArgumentException("invalid port '$t' (must be 1-65535)")
                        }
                        else -> throw IllegalArgumentException("invalid port '$item' (must be 1-65535)")
                    }
                    if (p !in 1..65535) {
                        throw IllegalArgumentException("invalid port '$p' (must be 1-65535)")
                    }
                    parsed.add(p)
                }
                if (parsed.isNotEmpty()) {
                    payload["ports"] = parsed
                }
            }
            else -> throw IllegalArgumentException("ports must be a comma-separated string or list of integers")
        }
    }
    if (vcpu != null) {
        if (vcpu !in 1..8) {
            throw IllegalArgumentException("vcpu must be between 1 and 8")
        }
        payload["vcpu"] = vcpu
    }
    if (!networkMode.isNullOrEmpty()) {
        if (networkMode != "zerotrust" && networkMode != "semitrusted") {
            throw IllegalArgumentException("network_mode must be zerotrust or semitrusted")
        }
        payload["network_mode"] = networkMode
    }
    if (start != null) {
        payload["start"] = start
    }
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/$sid/fork", "POST", payload, pk, sk)
}

fun validateMaxUnattended(maxUnattended: Int?): Int? {
    if (maxUnattended == null) return null
    if (maxUnattended !in 1..100) {
        throw IllegalArgumentException("max_unattended must be an integer between 1 and 100")
    }
    return maxUnattended
}

fun serviceCronGet(
    serviceId: String,
    publicKey: String? = null,
    secretKey: String? = null
): Map<String, Any> {
    val sid = pathSeg(serviceId)
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/$sid/cron", "GET", null, pk, sk)
}

fun serviceCronSet(
    serviceId: String,
    schedule: String,
    command: String,
    maxUnattended: Int? = null,
    publicKey: String? = null,
    secretKey: String? = null
): Map<String, Any> {
    val sid = pathSeg(serviceId)
    if (schedule.isBlank() || command.isBlank()) {
        throw IllegalArgumentException("Schedule and command are required")
    }
    val validatedMax = validateMaxUnattended(maxUnattended)
    val payload = mutableMapOf<String, Any>(
        "entries" to listOf(mapOf("schedule" to schedule, "command" to command))
    )
    if (validatedMax != null) {
        payload["max_unattended"] = validatedMax
    }
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/$sid/cron", "PUT", payload, pk, sk)
}

fun serviceCronSync(
    serviceId: String,
    maxUnattended: Int? = null,
    publicKey: String? = null,
    secretKey: String? = null
): Map<String, Any> {
    val sid = pathSeg(serviceId)
    val validatedMax = validateMaxUnattended(maxUnattended)
    val payload = mutableMapOf<String, Any>("sync_crontab" to true)
    if (validatedMax != null) {
        payload["max_unattended"] = validatedMax
    }
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/$sid/cron", "PUT", payload, pk, sk)
}

fun serviceCronClear(
    serviceId: String,
    publicKey: String? = null,
    secretKey: String? = null
): Map<String, Any> {
    val sid = pathSeg(serviceId)
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/$sid/cron", "DELETE", null, pk, sk)
}

fun updateServiceDomains(serviceId: String, domains: List<String>, action: String = "custom_domains", publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val key = if (action.isEmpty()) "custom_domains" else action
    if (key != "custom_domains" && key != "add" && key != "remove") {
        throw IllegalArgumentException("action must be custom_domains, add, or remove")
    }
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/services/${pathSeg(serviceId)}/domains", "PUT", mapOf(key to domains), pk, sk)
}

// Snapshot functions
fun snapshotList(publicKey: String? = null, secretKey: String? = null): List<Map<String, Any>> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val result = apiRequest("/snapshots", "GET", null, pk, sk)
    @Suppress("UNCHECKED_CAST")
    return result["snapshots"] as? List<Map<String, Any>> ?: emptyList()
}

fun snapshotGet(snapshotId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/snapshots/${pathSeg(snapshotId)}", "GET", null, pk, sk)
}

fun snapshotSession(sessionId: String, name: String? = null, hot: Boolean = false, publicKey: String? = null, secretKey: String? = null): String? {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val path = "/sessions/${pathSeg(sessionId)}/snapshot"
    val payload = mutableMapOf<String, Any>("hot" to hot)
    if (name != null) payload["name"] = name
    val result = apiRequest(path, "POST", payload, pk, sk)
    return (result["id"] ?: result["snapshot_id"])?.toString()
}

fun snapshotService(serviceId: String, name: String? = null, hot: Boolean = false, publicKey: String? = null, secretKey: String? = null): String? {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val path = "/services/${pathSeg(serviceId)}/snapshot"
    val payload = mutableMapOf<String, Any>("hot" to hot)
    if (name != null) payload["name"] = name
    val result = apiRequest(path, "POST", payload, pk, sk)
    return (result["id"] ?: result["snapshot_id"])?.toString()
}

fun snapshotRestore(snapshotId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/snapshots/${pathSeg(snapshotId)}/restore", "POST", emptyMap<String, Any>(), pk, sk)
}

fun snapshotDelete(snapshotId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestDestructive("/snapshots/${pathSeg(snapshotId)}", "DELETE", null, pk, sk)
}

fun snapshotLock(snapshotId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/snapshots/${pathSeg(snapshotId)}/lock", "POST", null, pk, sk)
}

fun snapshotUnlock(snapshotId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestDestructive("/snapshots/${pathSeg(snapshotId)}/unlock", "POST", null, pk, sk)
}

fun snapshotClone(snapshotId: String, cloneType: String, name: String? = null, ports: String? = null, shell: String? = null, publicKey: String? = null, secretKey: String? = null): String? {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val payload = mutableMapOf<String, Any>("type" to cloneType)
    if (name != null) payload["name"] = name
    if (ports != null) payload["ports"] = parsePorts(ports)
    if (shell != null) payload["shell"] = shell
    val result = apiRequest("/snapshots/${pathSeg(snapshotId)}/clone", "POST", payload, pk, sk)
    return (result["session_id"] ?: result["service_id"])?.toString()
}

// Image functions
fun imageList(filter: String? = null, publicKey: String? = null, secretKey: String? = null): List<Map<String, Any>> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val path = if (filter != null) "/images/${pathSeg(filter)}" else "/images"
    val result = apiRequest(path, "GET", null, pk, sk)
    @Suppress("UNCHECKED_CAST")
    return result["images"] as? List<Map<String, Any>> ?: emptyList()
}

fun imageGet(imageId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/images/${pathSeg(imageId)}", "GET", null, pk, sk)
}

fun imagePublish(sourceType: String, sourceId: String, name: String? = null, description: String? = null, publicKey: String? = null, secretKey: String? = null): String? {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val payload = mutableMapOf<String, Any>("source_type" to sourceType, "source_id" to sourceId)
    if (name != null) payload["name"] = name
    if (description != null) payload["description"] = description
    val result = apiRequest("/images", "POST", payload, pk, sk)
    return firstId(result, "job_id", "id", "image_id")
}

fun imageDelete(imageId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestDestructive("/images/${pathSeg(imageId)}", "DELETE", null, pk, sk)
}

fun imageLock(imageId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/images/${pathSeg(imageId)}/lock", "POST", null, pk, sk)
}

fun imageUnlock(imageId: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequestDestructive("/images/${pathSeg(imageId)}/unlock", "POST", null, pk, sk)
}

fun imageSetVisibility(imageId: String, visibility: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/images/${pathSeg(imageId)}/visibility", "POST", mapOf("visibility" to visibility), pk, sk)
}

fun imageGrantAccess(imageId: String, trustedApiKey: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/images/${pathSeg(imageId)}/grant", "POST", mapOf("api_key" to trustedApiKey), pk, sk)
}

fun imageRevokeAccess(imageId: String, trustedApiKey: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/images/${pathSeg(imageId)}/revoke", "POST", mapOf("api_key" to trustedApiKey), pk, sk)
}

fun imageListTrusted(imageId: String, publicKey: String? = null, secretKey: String? = null): List<String> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val result = apiRequest("/images/${pathSeg(imageId)}/trusted", "GET", null, pk, sk)
    @Suppress("UNCHECKED_CAST")
    return (result["trusted_keys"] ?: result["trusted"]) as? List<String> ?: emptyList()
}

fun imageTransfer(imageId: String, toApiKey: String, publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return apiRequest("/images/${pathSeg(imageId)}/transfer", "POST", mapOf("to_api_key" to toApiKey), pk, sk)
}

fun imageSpawn(imageId: String, name: String? = null, ports: String? = null, bootstrap: String? = null, networkMode: String? = null, publicKey: String? = null, secretKey: String? = null): String? {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val payload = mutableMapOf<String, Any>()
    if (name != null) payload["name"] = name
    if (ports != null) payload["ports"] = parsePorts(ports)
    if (bootstrap != null) payload["bootstrap"] = bootstrap
    if (networkMode != null) payload["network_mode"] = networkMode
    val result = apiRequest("/images/${pathSeg(imageId)}/spawn", "POST", payload, pk, sk)
    return result["service_id"]?.toString()
}

fun imageClone(imageId: String, name: String? = null, description: String? = null, publicKey: String? = null, secretKey: String? = null): String? {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val payload = mutableMapOf<String, Any>()
    if (name != null) payload["name"] = name
    if (description != null) payload["description"] = description
    val result = apiRequest("/images/${pathSeg(imageId)}/clone", "POST", payload, pk, sk)
    return firstId(result, "id", "image_id")
}

// PaaS Logs functions: GET {PORTAL_BASE}/logs/{source}[/stream] (partner log access)

/** Portal logs path: /logs/{source}[/stream]. */
fun logsPath(source: String?, stream: Boolean = false): String =
    "/logs/" + (if (source.isNullOrEmpty()) "all" else pathSeg(source)) + (if (stream) "/stream" else "")

/** Query string from key/value pairs, percent-encoded, empty values skipped. */
fun logsQuery(vararg kv: Pair<String, String?>): String {
    val q = kv.filter { !it.second.isNullOrEmpty() }
        .map { "${it.first}=" + java.net.URLEncoder.encode(it.second, "UTF-8").replace("+", "%20") }
    return if (q.isEmpty()) "" else "?" + q.joinToString("&")
}

/** Signed GET to the portal; HMAC covers the path only (server checks conn.request_path). */
fun portalGet(path: String, query: String, publicKey: String?, secretKey: String, readTimeoutMs: Int): HttpURLConnection {
    val timestamp = System.currentTimeMillis() / 1000
    val conn = URL(PORTAL_BASE + path + query).openConnection() as HttpURLConnection
    // Never follow redirects: HMAC headers must not leak to another host
    conn.instanceFollowRedirects = false
    conn.requestMethod = "GET"
    conn.connectTimeout = 30000
    conn.readTimeout = readTimeoutMs
    conn.setRequestProperty("Authorization", "Bearer $publicKey")
    conn.setRequestProperty("X-Timestamp", timestamp.toString())
    conn.setRequestProperty("X-Signature", hmacSha256(secretKey, "$timestamp:GET:${signingPath(path)}:"))
    conn.setRequestProperty("User-Agent", "un-kotlin/2.0")
    return conn
}

/** GET {portal}/logs/{source}; returns (status, body). */
fun logsFetchRaw(source: String, lines: Int, since: String?, grep: String?, level: String?, pk: String?, sk: String): Pair<Int, String> {
    val q = logsQuery("lines" to (if (lines > 0) lines else 100).toString(), "since" to since, "grep" to grep, "level" to level)
    val conn = portalGet(logsPath(source), q, pk, sk, 300000)
    val code = conn.responseCode
    val stream = if (code >= 400) conn.errorStream else conn.inputStream
    return Pair(code, stream?.bufferedReader()?.readText() ?: "")
}

fun logsFetch(source: String = "all", lines: Int = 100, since: String? = null, grep: String? = null, publicKey: String? = null, secretKey: String? = null, level: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    val (code, body) = logsFetchRaw(source, lines, since, grep, level, pk, sk)
    if (code != 200) throw ApiException.fromResponse(code, body)
    return parseJson(body)
}

/** One SSE connection to {portal}/logs/{source}/stream; returns HTTP status (0 on network error). */
fun logsStreamOnce(source: String, grep: String?, level: String?, since: String?, pk: String?, sk: String, cb: (String, String) -> Unit): Int {
    try {
        val conn = portalGet(logsPath(source, true), logsQuery("grep" to grep, "level" to level, "since" to since), pk, sk, 0)
        conn.setRequestProperty("Accept", "text/event-stream")
        val code = conn.responseCode
        if (code != 200) {
            conn.errorStream?.bufferedReader()?.readText()
            return code
        }
        try {
            conn.inputStream.bufferedReader().useLines { seq ->
                for (line in seq) {
                    if (!line.startsWith("data:")) continue
                    val data = line.substring(5).trim()
                    if (data.isEmpty() || data == ":keepalive") continue
                    if (data.startsWith("{")) {
                        val ev = parseJson(data)
                        val l = ev["line"] as? String ?: continue
                        cb(ev["source"] as? String ?: "", l)
                    } else {
                        cb("", data)
                    }
                }
            }
        } catch (e: java.io.IOException) {
            // dropped connection: caller reconnects
        }
        return 200
    } catch (e: java.io.IOException) {
        return 0
    }
}

/** Stream until a 4xx, reconnecting on drops (2 s backoff doubling to 30 s, since= overlap). */
fun logsFollow(source: String, grep: String?, level: String?, pk: String?, sk: String, cb: (String, String) -> Unit): Int {
    var delay = 2L
    var lastRecv = 0L
    var since: String? = null
    while (true) {
        val start = System.currentTimeMillis()
        val code = logsStreamOnce(source, grep, level, since, pk, sk) { s, l -> lastRecv = System.currentTimeMillis() / 1000; cb(s, l) }
        if (System.currentTimeMillis() - start > 30000) delay = 2
        if (code in 400..499) return code
        Thread.sleep(delay * 1000)
        delay = minOf(delay * 2, 30)
        if (lastRecv > 0) since = "${maxOf(System.currentTimeMillis() / 1000 - lastRecv + 5, 10)}s"
    }
}

fun logsStream(source: String = "all", grep: String? = null, publicKey: String? = null, secretKey: String? = null, callback: (String, String) -> Unit): Boolean {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return logsStreamOnce(source, grep, null, null, pk, sk, callback) == 200
}

/**
 * Our log cursor: a non-empty --cursor-file PATH as-is (HOME never consulted),
 * else ~/.unsandbox/paas_log_cursor, or null when no usable home exists (never ".").
 */
fun logCursorFile(cursorFile: String? = null): File? {
    if (!cursorFile.isNullOrEmpty()) return File(cursorFile)
    val home = unsandboxHomeDir()
    if (home == ".") return null
    return File(home, ".unsandbox/paas_log_cursor")
}

fun readLogCursor(cursorFile: String? = null): String? {
    val f = logCursorFile(cursorFile) ?: return null
    // Refuse symlinks (dangling ones too)
    if (java.nio.file.Files.isSymbolicLink(f.absoluteFile.toPath())) return null
    val ts = try { f.readText().trim().toLong() } catch (e: Exception) { return null }
    if (ts <= 0) return null
    return "${maxOf(System.currentTimeMillis() / 1000 - ts, 5)}s"
}

/**
 * Atomic 0600 symlink-refusing write. Only our default ~/.unsandbox is
 * created & tightened to 0700; a custom --cursor-file's parent is untouched.
 */
fun writeLogCursor(cursorFile: String? = null) {
    try {
        val f = logCursorFile(cursorFile) ?: return
        if (cursorFile.isNullOrEmpty()) {
            val d = f.absoluteFile.parentFile
            if (d != null && !d.exists()) {
                d.mkdirs()
                try {
                    java.nio.file.Files.setPosixFilePermissions(d.toPath(),
                        java.nio.file.attribute.PosixFilePermissions.fromString("rwx------"))
                } catch (e: UnsupportedOperationException) {
                    // Non-POSIX filesystem: no permission bits to set
                }
            }
        }
        writePrivateAtomic(f, "${System.currentTimeMillis() / 1000}\n")
    } catch (e: Exception) {
        // best effort
    }
}

const val PAAS_LOGS_HELP = """Usage: un paas logs [options]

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
"""

/** `un paas <command>`: currently `logs`. Returns the exit code. */
fun cmdPaas(argv: Array<String>, preAccount: Int = -1): Int {
    if (argv.size < 2) {
        System.err.print("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.\n")
        return 1
    }
    if (argv[1] != "logs") {
        System.err.println("Error: Unknown paas command '${argv[1]}'")
        System.err.println("Run 'un paas' for available commands.")
        return 1
    }
    var source = "all"
    var since: String? = null
    var grep: String? = null
    var level: String? = null
    var pkArg: String? = null
    var skArg: String? = null
    var cursorFile: String? = null
    var lines = 100
    var account = preAccount
    var follow = false
    var json = false
    var i = 2
    while (i < argv.size) {
        val a = argv[i]
        val more = i + 1 < argv.size
        when {
            a == "-p" && more -> pkArg = argv[++i]
            a == "-k" && more -> skArg = argv[++i]
            a == "--account" -> {
                if (!more) {
                    System.err.println("${RED}Error: --account requires a non-negative integer${RESET}")
                    return 1
                }
                val parsed = parseAccountIndex(argv[++i])
                if (parsed == null) {
                    System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                    return 1
                }
                account = parsed
            }
            a.startsWith("--account=") -> {
                val parsed = parseAccountIndex(a.substring("--account=".length))
                if (parsed == null) {
                    System.err.println("${RED}Error: --account must be a non-negative integer${RESET}")
                    return 1
                }
                account = parsed
            }
            a == "--source" && more -> source = argv[++i]
            a == "--all" -> source = "all"
            a == "--api" -> source = "api"
            a == "--portal" -> source = "portal"
            a == "--pool" && more -> source = "pool/" + argv[++i]
            (a == "--lines" || a == "-n") && more -> lines = (argv[++i].toIntOrNull() ?: 0).coerceIn(1, 10000)
            a == "--since" && more -> since = argv[++i]
            a == "--cursor-file" && more -> cursorFile = argv[++i].ifEmpty { null }
            a.startsWith("--cursor-file=") -> cursorFile = a.substring("--cursor-file=".length).ifEmpty { null }
            a == "--grep" && more -> grep = argv[++i]
            (a == "--level" || a == "-l") && more -> level = argv[++i]
            a == "--follow" || a == "-f" -> follow = true
            a == "--json" -> json = true
            a == "-h" || a == "--help" -> { System.err.print(PAAS_LOGS_HELP); return 0 }
        }
        i++
    }
    // getApiKeys exits with a clean error when no credentials resolve
    val (pk0, sk) = if (pkArg != null && skArg != null) Pair(pkArg, skArg) else getApiKeys(skArg, account)
    val pk = pkArg ?: pk0
    try {
        logsPath(source)
    } catch (e: IllegalArgumentException) {
        System.err.println("Error: ${e.message}")
        return 2
    }
    if (follow) {
        System.err.println("Streaming $source logs... (Ctrl+C to stop)")
        val code = logsFollow(source, grep, level, pk, sk) { s, l ->
            println(if (s.isEmpty()) l else String.format("\u001B[36m%-12s\u001B[0m %s", s, l))
            System.out.flush()
        }
        if (code == 401 || code == 403) System.err.println("Error: HTTP $code (auth failed)")
        else if (code != 0) System.err.println("Error: HTTP $code")
        return 1
    }
    if (since.isNullOrEmpty()) since = readLogCursor(cursorFile) ?: "5m"
    val (code, body) = try {
        logsFetchRaw(source, lines, since, grep, level, pk, sk)
    } catch (e: java.io.IOException) {
        System.err.println("Error: Network error fetching logs: ${e.message}")
        return 1
    }
    if (code != 200) {
        val msg = try { parseJson(body)["error"] as? String } catch (e: Exception) { null }
        System.err.println("Error: HTTP $code" + (if (msg != null) " — $msg" else ""))
        return 1
    }
    writeLogCursor(cursorFile)
    if (json) {
        println(body)
        return 0
    }
    val entries = try { parseJson(body)["lines"] as? List<*> } catch (e: Exception) { null }
    if (entries == null) {
        System.err.println("Error: Invalid response format")
        return 1
    }
    for (e in entries) {
        if (e is Map<*, *>) println(String.format("\u001B[36m%-12s\u001B[0m %s", e["source"].toString(), e["line"].toString()))
        else println(e.toString())
    }
    return 0
}

// Validate keys
fun validateKeys(publicKey: String? = null, secretKey: String? = null): Map<String, Any> {
    val (pk, sk) = if (publicKey != null && secretKey != null) Pair(publicKey, secretKey) else getApiKeys(null)
    return validateKey(pk, sk)
}

fun printHelp() {
    println("""
Usage: kotlin UnKt [options] <source_file>
       kotlin UnKt session [options]
       kotlin UnKt service [options]
       kotlin UnKt snapshot [options]
       kotlin UnKt image [options]
       kotlin UnKt languages [--json]
       kotlin UnKt key [options]

Execute options:
  -e KEY=VALUE      Set environment variable
  -f, --file FILE   Add input file
  -F, --file-path FILE  Add input file with path preserved
  -a                Return artifacts
  -o DIR            Output directory for artifacts
  -n MODE           Network mode (zerotrust/semitrusted)
  -v N              vCPU count (1-8)
  -k KEY            API key
  --os OS           Target OS: linux (default) or freebsd (execute, session, service)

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
  -e KEY=VALUE      Environment variable for vault
  --env-file FILE   Load vault variables from file
  --info ID         Get service details
  --logs ID         Get all logs
  --tail ID         Get recent logs
  --freeze ID       Freeze service
  --unfreeze ID     Unfreeze service
  --lock ID         Lock service
  --unlock ID       Unlock service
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
  --unfreeze-on-demand  Enable auto-unfreeze on HTTP request (with --name)
  --set-unfreeze-on-demand ID true|false  Enable/disable auto-unfreeze on HTTP request
  --auto-unfreeze ID  Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID  Disable auto-unfreeze on HTTP request
  --show-freeze-page ID  Show freeze page when frozen
  --no-show-freeze-page ID  Return JSON error instead of freeze page when frozen
  --execute ID      Execute command in service
  --command CMD     Command to execute (with --execute)
  --dump-bootstrap ID   Dump bootstrap script
  --dump-file FILE      File to save bootstrap (with --dump-bootstrap)

Service env commands:
  env status ID     Show vault status
  env set ID        Set vault (-e KEY=VALUE or --env-file FILE)
  env export ID     Export vault contents
  env delete ID     Delete vault

Key options:
  --buy-credit      Open portal to buy credit
  --rotate          Rotate the key's secret (emailed one-time code)
  --otp CODE        Finish a rotation started without a terminal

Image options:
  --list            List all images
  --owned           List images you own
  --shared          List images shared with you
  --public          List public images
  --info ID         Get image details
  --delete ID       Delete an image
  --lock ID         Lock image to prevent deletion
  --unlock ID       Unlock image
  --publish ID      Publish image from service/snapshot (requires --source-type)
  --source-type TYPE  Source type: service or snapshot
  --description TEXT  Image description (with --publish or --clone)
  --visibility ID MODE  Set visibility: private, unlisted, or public
  --spawn ID        Spawn new service from image
  --clone ID        Clone an image
  --grant ID KEY    Grant API key access to an image
  --revoke ID KEY   Revoke API key access to an image
  --trusted ID      List API keys trusted for an image
  --transfer ID KEY Transfer image ownership to API key
  --name NAME       Name for spawned service or cloned image
  --ports PORTS     Ports for spawned service

Languages options:
  --json            Output as JSON array
    """.trimIndent())
}
