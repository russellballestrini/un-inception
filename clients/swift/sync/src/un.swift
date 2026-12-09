/*
PUBLIC DOMAIN - NO LICENSE, NO WARRANTY

unsandbox.com Swift SDK (Synchronous)

Library Usage:
    import Foundation
    // Note: In a real project, compile this file and import as module

    // Execute code synchronously
    let result = try executeCode(language: "python", code: "print('hello')")

    // Execute asynchronously (returns job_id)
    let jobId = try executeAsync(language: "javascript", code: "console.log('hello')")

    // Wait for job completion
    let result = try waitForJob(jobId)

    // List all jobs
    let jobs = try listJobs()

    // Get supported languages
    let languages = try getLanguages()

    // Detect language from filename
    let lang = detectLanguage("script.py")  // Returns "python"

    // Session operations
    let sessions = try listSessions()
    let session = try createSession(shell: "python3")
    try deleteSession(sessionId)

    // Service operations
    let services = try listServices()
    let service = try createService(name: "myapp", ports: [80])
    try deleteService(serviceId)

    // Snapshot operations
    let snapshotId = try sessionSnapshot(sessionId, name: "my-snapshot")
    let snapshots = try listSnapshots()
    try deleteSnapshot(snapshotId)

    // Key validation
    let validation = try validateKeys()


Authentication Priority (4-tier):
    1. Function arguments (publicKey, secretKey)
    2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
    3. Config file (~/.unsandbox/accounts.csv, line 0 by default)
    4. Local directory (./accounts.csv, line 0 by default)

    Format: public_key,secret_key (one per line)
    Account selection: UNSANDBOX_ACCOUNT=N env var (0-based index)

Request Authentication (HMAC-SHA256):
    Authorization: Bearer <public_key>                  (identifies account)
    X-Timestamp: <unix_seconds>                         (replay prevention)
    X-Signature: HMAC-SHA256(secret_key, msg)           (proves secret + body integrity)

    Message format: "timestamp:METHOD:path:body"
    - timestamp: seconds since epoch
    - METHOD: GET, POST, DELETE, etc. (uppercase)
    - path: e.g., "/execute", "/jobs/123"
    - body: JSON payload (empty string for GET/DELETE)

Languages Cache:
    - Cached in ~/.unsandbox/languages.json
    - TTL: 1 hour
    - Updated on successful API calls
*/

import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif
#if canImport(CommonCrypto)
import CommonCrypto
#endif

// MARK: - Constants

/// API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com, no trailing slash)
let API_BASE: String = {
    var base = ProcessInfo.processInfo.environment["UNSANDBOX_API_URL"] ?? ""
    if base.isEmpty { base = "https://api.unsandbox.com" }
    while base.hasSuffix("/") { base.removeLast() }
    return base
}()
/// Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash)
let PORTAL_BASE: String = {
    var base = ProcessInfo.processInfo.environment["UNSANDBOX_PORTAL_URL"] ?? ""
    if base.isEmpty { base = "https://unsandbox.com" }
    while base.hasSuffix("/") { base.removeLast() }
    return base
}()
let POLL_DELAYS_MS: [Int] = [300, 450, 700, 900, 650, 1600, 2000]
let LANGUAGES_CACHE_TTL: TimeInterval = 3600  // 1 hour
/// Max consecutive 429 responses tolerated by waitForJob before giving up.
let MAX_RATE_LIMIT_RETRIES = 10

// MARK: - Errors

enum UnsandboxError: Error, CustomStringConvertible {
    case credentialsNotFound(String)
    case networkError(String)
    /// HTTP status, raw response body (untouched), and retry hint in seconds
    /// (Retry-After header preferred over body retry_after_s / retry_after).
    case apiError(Int, String, retryAfter: Int? = nil)
    case invalidResponse(String)
    case timeout(String)
    case invalidArgument(String)
    case fileNotFound(String)

    var description: String {
        switch self {
        case .credentialsNotFound(let msg): return "Credentials error: \(msg)"
        case .networkError(let msg): return "Network error: \(msg)"
        case .apiError(let code, let msg, _): return "API error (\(code)): \(extractApiMessage(parseErrorBody(msg)) ?? msg)"
        case .invalidResponse(let msg): return "Invalid response: \(msg)"
        case .timeout(let msg): return "Timeout: \(msg)"
        case .invalidArgument(let msg): return "Invalid argument: \(msg)"
        case .fileNotFound(let msg): return "File not found: \(msg)"
        }
    }
}

// MARK: - HTTP Session

/// Never follow redirects: our HMAC headers (Authorization, X-Signature)
/// must not leak to another host. The 3xx response is handed back as-is.
final class NoRedirectDelegate: NSObject, URLSessionTaskDelegate {
    func urlSession(_ session: URLSession, task: URLSessionTask,
                    willPerformHTTPRedirection response: HTTPURLResponse,
                    newRequest request: URLRequest,
                    completionHandler: @escaping (URLRequest?) -> Void) {
        completionHandler(nil)
    }
}

/// Shared session for every request; redirects disabled (see NoRedirectDelegate).
let UN_SESSION: URLSession = URLSession(configuration: .default, delegate: NoRedirectDelegate(), delegateQueue: nil)

// MARK: - API Error Details (402 / 403 / 429)

/// Parse an error body as a JSON object; nil on anything else.
func parseErrorBody(_ body: String) -> [String: Any]? {
    guard let data = body.data(using: .utf8) else { return nil }
    return (try? JSONSerialization.jsonObject(with: data)) as? [String: Any]
}

private func nonEmptyString(_ v: Any?) -> String? {
    if let s = v as? String, !s.isEmpty { return s }
    return nil
}

/// Our API's message (body "message", else "error"), or nil.
func extractApiMessage(_ json: [String: Any]?) -> String? {
    guard let json = json else { return nil }
    return nonEmptyString(json["message"]) ?? nonEmptyString(json["error"])
}

/// Top-up URL: buy_credit_url, else fund.card_url, else topup_url.
func extractUpgradeUrl(_ json: [String: Any]?) -> String? {
    guard let json = json else { return nil }
    if let url = nonEmptyString(json["buy_credit_url"]) { return url }
    if let fund = json["fund"] as? [String: Any], let url = nonEmptyString(fund["card_url"]) { return url }
    return nonEmptyString(json["topup_url"])
}

/// Retry hint in seconds from body retry_after_s / retry_after, or nil.
func extractRetryAfter(_ json: [String: Any]?) -> Int? {
    guard let json = json else { return nil }
    for key in ["retry_after_s", "retry_after"] {
        if let n = json[key] as? NSNumber { return max(0, Int(n.doubleValue.rounded(.up))) }
        if let s = json[key] as? String, let d = Double(s) { return max(0, Int(d.rounded(.up))) }
    }
    return nil
}

/// Numeric Retry-After header value in seconds, or nil (HTTP-date form is ignored).
func parseRetryAfterHeader(_ response: HTTPURLResponse?) -> Int? {
    guard let header = response?.value(forHTTPHeaderField: "Retry-After") else { return nil }
    guard let d = Double(header.trimmingCharacters(in: .whitespaces)), d.isFinite, d >= 0 else { return nil }
    return Int(d.rounded(.up))
}

/// Build an apiError from an HTTP error response. Our raw body is kept
/// verbatim; our retry hint rides alongside it, preferring the Retry-After
/// header over body retry_after_s / retry_after.
func apiErrorFromResponse(_ status: Int, data: Data?, response: HTTPURLResponse?) -> UnsandboxError {
    var body = data.flatMap { String(data: $0, encoding: .utf8) } ?? ""
    let retryAfter = parseRetryAfterHeader(response) ?? extractRetryAfter(parseErrorBody(body))
    if body.isEmpty { body = "HTTP \(status)" }
    return UnsandboxError.apiError(status, body, retryAfter: retryAfter)
}

extension UnsandboxError {
    /// Our API's message for an apiError (body "message", else "error"), or nil.
    var apiMessage: String? {
        if case .apiError(_, let body, _) = self { return extractApiMessage(parseErrorBody(body)) }
        return nil
    }

    /// Top-up URL (buy_credit_url, fund.card_url, or topup_url), or nil.
    var upgradeUrl: String? {
        if case .apiError(_, let body, _) = self { return extractUpgradeUrl(parseErrorBody(body)) }
        return nil
    }

    /// Retry hint in seconds (Retry-After header, else body retry_after_s / retry_after), or nil.
    var retryAfterSeconds: Int? {
        if case .apiError(_, let body, let retryAfter) = self {
            return retryAfter ?? extractRetryAfter(parseErrorBody(body))
        }
        return nil
    }

    /// True for 402, and for 403 responses that ask for credit/payment.
    var isCreditRequired: Bool {
        guard case .apiError(let code, let body, _) = self else { return false }
        if code == 402 { return true }
        if code != 403 { return false }
        let json = parseErrorBody(body)
        if extractUpgradeUrl(json) != nil { return true }
        for k in ["error", "code"] {
            if let v = json?[k] {
                let s = "\(v)".lowercased()
                if s.contains("credit") || s.contains("payment") || s.contains("insufficient") { return true }
            }
        }
        return false
    }

    /// True for HTTP 429 (rate limited / concurrency limit).
    var isRateLimited: Bool {
        if case .apiError(let code, _, _) = self { return code == 429 }
        return false
    }

    /// CLI hint: "Error: msg" plus top-up and retry lines when known.
    var formatHint: String {
        guard case .apiError(let code, _, _) = self else { return "Error: \(self)" }
        var out = "Error: " + (apiMessage ?? "HTTP \(code)")
        if let url = upgradeUrl { out += "\nTop up credit: \(url)" }
        if code == 429, let secs = retryAfterSeconds { out += "\nRetry after \(secs)s" }
        return out
    }
}

/// Build a validated API URL from API_BASE + path without force-unwrapping.
func buildAPIURL(path: String) throws -> URL {
    let urlString = "\(API_BASE)\(path)"
    guard let url = URL(string: urlString) else {
        throw UnsandboxError.invalidArgument("Invalid URL: \(urlString)")
    }
    return url
}

/// Validate a single URL path segment (resource ID or filter type).
/// Rejects empty values, traversal ("." / ".."), "/", "?", "#", whitespace, and control chars.
func validatePathSegment(_ value: String, name: String = "id") throws -> String {
    guard !value.isEmpty, value != ".", value != ".." else {
        throw UnsandboxError.invalidArgument("Invalid \(name): must match ^[A-Za-z0-9._-]+$")
    }
    for scalar in value.unicodeScalars {
        let v = scalar.value
        let ok = (v >= 0x30 && v <= 0x39)
            || (v >= 0x41 && v <= 0x5A)
            || (v >= 0x61 && v <= 0x7A)
            || v == 0x2E || v == 0x5F || v == 0x2D
        if !ok {
            throw UnsandboxError.invalidArgument("Invalid \(name): must match ^[A-Za-z0-9._-]+$")
        }
    }
    return value
}

/// Parse a comma-separated ports string, enforcing non-empty ASCII-digit tokens in 1..65535.
func parsePorts(_ raw: String) -> [Int] {
    let parts = raw.components(separatedBy: ",")
    var ports: [Int] = []
    for part in parts {
        let token = part.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !token.isEmpty,
              token.unicodeScalars.allSatisfy({ $0.value >= 0x30 && $0.value <= 0x39 }),
              let port = Int(token),
              port >= 1 && port <= 65535 else {
            fputs("Error: invalid port '\(token)' (expected integer in 1..65535)\n", stderr)
            exit(1)
        }
        ports.append(port)
    }
    if ports.isEmpty {
        fputs("Error: invalid ports list '\(raw)' (expected comma-separated integers in 1..65535)\n", stderr)
        exit(1)
    }
    return ports
}

/// Validate a PaaS log source ("all", "api", "portal", or "pool/<node>") and return "/logs/...".
func buildLogsPath(_ source: String, stream: Bool = false) throws -> String {
    let suffix = stream ? "/stream" : ""
    if source.isEmpty {
        return "/logs/all\(suffix)"
    }
    let parts = source.split(separator: "/", omittingEmptySubsequences: false).map(String.init)
    if parts.count == 1 {
        let seg = try validatePathSegment(parts[0], name: "source")
        return "/logs/\(seg)\(suffix)"
    }
    if parts.count == 2 && parts[0] == "pool" {
        let node = try validatePathSegment(parts[1], name: "pool node")
        return "/logs/pool/\(node)\(suffix)"
    }
    throw UnsandboxError.invalidArgument("Invalid log source '\(source)'")
}

// MARK: - Credentials Resolution

/// Get ~/.unsandbox directory path, creating if necessary.
/// nil when HOME is unset or empty: no fallback to "." or /tmp, so our home
/// cache, cursor, challenge and accounts.csv tiers are simply skipped.
func getUnsandboxDir() -> URL? {
    let envHome = ProcessInfo.processInfo.environment["HOME"] ?? ""
    if envHome.isEmpty { return nil }
    let unsandboxDir = URL(fileURLWithPath: envHome).appendingPathComponent(".unsandbox")

    if !FileManager.default.fileExists(atPath: unsandboxDir.path) {
        try? FileManager.default.createDirectory(at: unsandboxDir, withIntermediateDirectories: true, attributes: [.posixPermissions: 0o700])
    }
    try? FileManager.default.setAttributes([.posixPermissions: 0o700], ofItemAtPath: unsandboxDir.path)

    return unsandboxDir
}

/// Load credentials from CSV file (public_key,secret_key per line)
func loadCredentialsFromCSV(_ path: URL, accountIndex: Int = 0) -> (String, String)? {
    // O_NOFOLLOW + regular-file check: a symlinked accounts.csv is refused
    guard let content = readPrivateFile(path.path) else { return nil }

    do {
        let lines = content.components(separatedBy: .newlines)
        var index = 0

        for line in lines {
            let trimmed = line.trimmingCharacters(in: .whitespaces)
            if trimmed.isEmpty || trimmed.hasPrefix("#") { continue }

            if index == accountIndex {
                let parts = trimmed.components(separatedBy: ",")
                if parts.count >= 2 {
                    return (parts[0].trimmingCharacters(in: .whitespaces),
                            parts[1].trimmingCharacters(in: .whitespaces))
                }
            }
            index += 1
        }
    }

    return nil
}

/// Resolve credentials from 4-tier priority system
func resolveCredentials(publicKey: String? = nil, secretKey: String? = nil, accountIndex: Int? = nil) throws -> (String, String) {
    // Tier 1: Function arguments (-p/-k flags)
    if let pk = publicKey, let sk = secretKey, !pk.isEmpty, !sk.isEmpty {
        return (pk, sk)
    }

    // Tier 2: --account N → accounts.csv row N (bypasses env vars)
    if let idx = accountIndex {
        if let unsandboxDir = getUnsandboxDir(),
           let creds = loadCredentialsFromCSV(unsandboxDir.appendingPathComponent("accounts.csv"), accountIndex: idx) {
            return creds
        }
        let localPath = URL(fileURLWithPath: FileManager.default.currentDirectoryPath).appendingPathComponent("accounts.csv")
        if let creds = loadCredentialsFromCSV(localPath, accountIndex: idx) {
            return creds
        }
        throw UnsandboxError.credentialsNotFound("No account at index \(idx) in accounts.csv")
    }

    // Tier 3: Environment variables
    if let envPk = ProcessInfo.processInfo.environment["UNSANDBOX_PUBLIC_KEY"],
       let envSk = ProcessInfo.processInfo.environment["UNSANDBOX_SECRET_KEY"],
       !envPk.isEmpty, !envSk.isEmpty {
        return (envPk, envSk)
    }

    // Tier 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
    let defaultIdx = Int(ProcessInfo.processInfo.environment["UNSANDBOX_ACCOUNT"] ?? "0") ?? 0
    if let unsandboxDir = getUnsandboxDir(),
       let creds = loadCredentialsFromCSV(unsandboxDir.appendingPathComponent("accounts.csv"), accountIndex: defaultIdx) {
        return creds
    }

    // Tier 5: ./accounts.csv row 0
    let localPath = URL(fileURLWithPath: FileManager.default.currentDirectoryPath).appendingPathComponent("accounts.csv")
    if let creds = loadCredentialsFromCSV(localPath, accountIndex: defaultIdx) {
        return creds
    }

    throw UnsandboxError.credentialsNotFound(
        """
        No credentials found. Please provide via:
          1. Function arguments (publicKey, secretKey)
          2. --account N (accounts.csv row N)
          3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
          4. ~/.unsandbox/accounts.csv
          5. ./accounts.csv
        """
    )
}

// MARK: - SHA-256 (in-process, portable)

/// SHA-256 (FIPS 180-4) in pure Swift: used where CommonCrypto is unavailable
/// (Linux) and for the rotation challenge file name. Never shell out for this.
func sha256Digest(_ input: [UInt8]) -> [UInt8] {
    let k: [UInt32] = [
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
        0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
        0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
        0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
        0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
        0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
        0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
        0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
    ]
    var h: [UInt32] = [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19]
    var msg = input
    let bitLen = UInt64(input.count) * 8
    msg.append(0x80)
    while msg.count % 64 != 56 { msg.append(0) }
    for i in (0..<8).reversed() { msg.append(UInt8((bitLen >> (UInt64(i) * 8)) & 0xff)) }

    func rotr(_ x: UInt32, _ n: UInt32) -> UInt32 { return (x >> n) | (x << (32 - n)) }
    var w = [UInt32](repeating: 0, count: 64)
    for chunk in stride(from: 0, to: msg.count, by: 64) {
        for t in 0..<16 {
            let j = chunk + t * 4
            w[t] = UInt32(msg[j]) << 24 | UInt32(msg[j + 1]) << 16 | UInt32(msg[j + 2]) << 8 | UInt32(msg[j + 3])
        }
        for t in 16..<64 {
            let s0 = rotr(w[t - 15], 7) ^ rotr(w[t - 15], 18) ^ (w[t - 15] >> 3)
            let s1 = rotr(w[t - 2], 17) ^ rotr(w[t - 2], 19) ^ (w[t - 2] >> 10)
            w[t] = w[t - 16] &+ s0 &+ w[t - 7] &+ s1
        }
        var a = h[0], b = h[1], c = h[2], d = h[3], e = h[4], f = h[5], g = h[6], hh = h[7]
        for t in 0..<64 {
            let S1 = rotr(e, 6) ^ rotr(e, 11) ^ rotr(e, 25)
            let ch = (e & f) ^ (~e & g)
            let t1 = hh &+ S1 &+ ch &+ k[t] &+ w[t]
            let S0 = rotr(a, 2) ^ rotr(a, 13) ^ rotr(a, 22)
            let maj = (a & b) ^ (a & c) ^ (b & c)
            let t2 = S0 &+ maj
            hh = g; g = f; f = e; e = d &+ t1; d = c; c = b; b = a; a = t1 &+ t2
        }
        h[0] = h[0] &+ a; h[1] = h[1] &+ b; h[2] = h[2] &+ c; h[3] = h[3] &+ d
        h[4] = h[4] &+ e; h[5] = h[5] &+ f; h[6] = h[6] &+ g; h[7] = h[7] &+ hh
    }
    var out: [UInt8] = []
    for v in h { for s in [24, 16, 8, 0] { out.append(UInt8((v >> UInt32(s)) & 0xff)) } }
    return out
}

/// HMAC-SHA256 (RFC 2104) in pure Swift.
func hmacSHA256(key: [UInt8], message: [UInt8]) -> [UInt8] {
    var k = key.count > 64 ? sha256Digest(key) : key
    k += [UInt8](repeating: 0, count: 64 - k.count)
    let ipad = k.map { $0 ^ 0x36 }
    let opad = k.map { $0 ^ 0x5c }
    return sha256Digest(opad + sha256Digest(ipad + message))
}

// MARK: - HMAC-SHA256 Signing

/// Sign a request using HMAC-SHA256
func signRequest(secretKey: String, timestamp: Int, method: String, path: String, body: String?) -> String {
    let bodyStr = body ?? ""
    // The server verifies against the path without its query string
    // (conn.request_path), so sign only the part before '?'.
    let signPath = path.components(separatedBy: "?")[0]
    let message = "\(timestamp):\(method):\(signPath):\(bodyStr)"

    guard let keyData = secretKey.data(using: .utf8),
          let messageData = message.data(using: .utf8) else {
        return ""
    }

    #if canImport(CommonCrypto)
    var hmac = [UInt8](repeating: 0, count: Int(CC_SHA256_DIGEST_LENGTH))
    keyData.withUnsafeBytes { keyPtr in
        messageData.withUnsafeBytes { msgPtr in
            CCHmac(CCHmacAlgorithm(kCCHmacAlgSHA256),
                   keyPtr.baseAddress, keyData.count,
                   msgPtr.baseAddress, messageData.count,
                   &hmac)
        }
    }
    #else
    let hmac = hmacSHA256(key: [UInt8](keyData), message: [UInt8](messageData))
    #endif

    return hmac.map { String(format: "%02x", $0) }.joined()
}

// MARK: - Sudo OTP Challenge Handling

/// Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
func handleSudoChallenge(responseData: [String: Any], publicKey: String, secretKey: String, method: String, path: String, body: String?) throws -> [String: Any] {
    let challengeId = responseData["challenge_id"] as? String

    // Never read an OTP from piped stdin: refuse rather than hang or
    // consume script input as the code.
    if isatty(STDIN_FILENO) == 0 {
        let msg = "sudo OTP required but stdin is not a terminal; re-run interactively"
        fputs("\u{001B}[31mError: \(msg)\u{001B}[0m\n", stderr)
        throw UnsandboxError.invalidArgument(msg)
    }

    fputs("\u{001B}[33mConfirmation required. Check your email for a one-time code.\u{001B}[0m\n", stderr)
    fputs("Enter OTP: ", stderr)

    guard let otp = readLine()?.trimmingCharacters(in: .whitespacesAndNewlines), !otp.isEmpty else {
        fputs("\u{001B}[31mError: Operation cancelled\u{001B}[0m\n", stderr)
        throw UnsandboxError.invalidArgument("Operation cancelled - no OTP provided")
    }

    let url = try buildAPIURL(path: path)
    var request = URLRequest(url: url)
    request.httpMethod = method
    request.timeoutInterval = 120

    let timestamp = Int(Date().timeIntervalSince1970)
    // Sign exactly the body we send (none for GET)
    let sentBody: String? = (method != "GET" && !(body ?? "").isEmpty) ? body : nil
    let signature = signRequest(secretKey: secretKey, timestamp: timestamp, method: method, path: path, body: sentBody)

    request.setValue("Bearer \(publicKey)", forHTTPHeaderField: "Authorization")
    request.setValue("\(timestamp)", forHTTPHeaderField: "X-Timestamp")
    request.setValue(signature, forHTTPHeaderField: "X-Signature")
    request.setValue("application/json", forHTTPHeaderField: "Content-Type")
    request.setValue(otp, forHTTPHeaderField: "X-Sudo-OTP")
    if let challengeId = challengeId {
        request.setValue(challengeId, forHTTPHeaderField: "X-Sudo-Challenge")
    }

    if let sentBody = sentBody {
        request.httpBody = sentBody.data(using: .utf8)
    }

    var result: [String: Any]?
    var requestError: Error?

    let semaphore = DispatchSemaphore(value: 0)

    let task = UN_SESSION.dataTask(with: request) { data, response, error in
        defer { semaphore.signal() }

        if let error = error {
            requestError = UnsandboxError.networkError(error.localizedDescription)
            return
        }

        guard let httpResponse = response as? HTTPURLResponse else {
            requestError = UnsandboxError.invalidResponse("No HTTP response")
            return
        }

        guard let data = data else {
            requestError = UnsandboxError.invalidResponse("No data received")
            return
        }

        if httpResponse.statusCode >= 200 && httpResponse.statusCode < 300 {
            fputs("\u{001B}[32mOperation completed successfully\u{001B}[0m\n", stderr)
            do {
                if let json = try JSONSerialization.jsonObject(with: data) as? [String: Any] {
                    result = json
                } else {
                    result = [:]
                }
            } catch {
                result = [:]
            }
        } else {
            requestError = apiErrorFromResponse(httpResponse.statusCode, data: data, response: httpResponse)
        }
    }

    task.resume()
    semaphore.wait()

    if let error = requestError {
        throw error
    }

    return result ?? [:]
}

/// Make an authenticated HTTP request that may require sudo OTP, returns (statusCode, response)
func makeRequestWithSudo(method: String, path: String, publicKey: String, secretKey: String, data: [String: Any]? = nil) throws -> (Int, [String: Any]) {
    let url = try buildAPIURL(path: path)
    var request = URLRequest(url: url)
    request.httpMethod = method
    request.timeoutInterval = 120

    let timestamp = Int(Date().timeIntervalSince1970)
    var bodyStr: String? = nil

    // Sign exactly the body we send: every method but GET sends its data ({} included)
    if let data = data, method != "GET" {
        let jsonData = try JSONSerialization.data(withJSONObject: data)
        bodyStr = String(data: jsonData, encoding: .utf8)
        request.httpBody = jsonData
    }

    let signature = signRequest(secretKey: secretKey, timestamp: timestamp, method: method, path: path, body: bodyStr)

    request.setValue("Bearer \(publicKey)", forHTTPHeaderField: "Authorization")
    request.setValue("\(timestamp)", forHTTPHeaderField: "X-Timestamp")
    request.setValue(signature, forHTTPHeaderField: "X-Signature")
    request.setValue("application/json", forHTTPHeaderField: "Content-Type")

    var statusCode: Int = 0
    var result: [String: Any]?
    var requestError: Error?

    let semaphore = DispatchSemaphore(value: 0)

    let task = UN_SESSION.dataTask(with: request) { data, response, error in
        defer { semaphore.signal() }

        if let error = error {
            requestError = UnsandboxError.networkError(error.localizedDescription)
            return
        }

        guard let httpResponse = response as? HTTPURLResponse else {
            requestError = UnsandboxError.invalidResponse("No HTTP response")
            return
        }

        statusCode = httpResponse.statusCode

        // Anything but success or a 428 sudo challenge is an error: surface
        // message / top-up URL / Retry-After (3xx too: redirects never followed)
        if statusCode >= 300 && statusCode != 428 {
            requestError = apiErrorFromResponse(statusCode, data: data, response: httpResponse)
            return
        }

        guard let data = data else {
            result = [:]
            return
        }

        do {
            let parsed = try JSONSerialization.jsonObject(with: data)
            if let json = parsed as? [String: Any] {
                result = json
            } else if let arr = parsed as? [[String: Any]] {
                // Bare JSON array (e.g. GET /jobs): wrap so callers can read "items"
                result = ["items": arr]
            } else if let arr = parsed as? [Any] {
                result = ["items": arr]
            } else {
                result = [:]
            }
        } catch {
            result = [:]
        }
    }

    task.resume()
    semaphore.wait()

    if let error = requestError {
        throw error
    }

    return (statusCode, result ?? [:])
}

// MARK: - HTTP Client

/// Make an authenticated HTTP request to the API
func makeRequest(method: String, path: String, publicKey: String, secretKey: String, data: [String: Any]? = nil) throws -> [String: Any] {
    let url = try buildAPIURL(path: path)
    var request = URLRequest(url: url)
    request.httpMethod = method
    request.timeoutInterval = 120

    let timestamp = Int(Date().timeIntervalSince1970)
    var bodyStr: String? = nil

    // Sign exactly the body we send: every method but GET sends its data ({} included)
    if let data = data, method != "GET" {
        let jsonData = try JSONSerialization.data(withJSONObject: data)
        bodyStr = String(data: jsonData, encoding: .utf8)
        request.httpBody = jsonData
    }

    let signature = signRequest(secretKey: secretKey, timestamp: timestamp, method: method, path: path, body: bodyStr)

    request.setValue("Bearer \(publicKey)", forHTTPHeaderField: "Authorization")
    request.setValue("\(timestamp)", forHTTPHeaderField: "X-Timestamp")
    request.setValue(signature, forHTTPHeaderField: "X-Signature")
    request.setValue("application/json", forHTTPHeaderField: "Content-Type")

    var result: [String: Any]?
    var requestError: Error?

    let semaphore = DispatchSemaphore(value: 0)

    let task = UN_SESSION.dataTask(with: request) { data, response, error in
        defer { semaphore.signal() }

        if let error = error {
            requestError = UnsandboxError.networkError(error.localizedDescription)
            return
        }

        guard let httpResponse = response as? HTTPURLResponse else {
            requestError = UnsandboxError.invalidResponse("No HTTP response")
            return
        }

        guard let data = data else {
            requestError = UnsandboxError.invalidResponse("No data received")
            return
        }

        // 3xx included: redirects are never followed (HMAC headers stay on our host)
        if httpResponse.statusCode >= 300 {
            requestError = apiErrorFromResponse(httpResponse.statusCode, data: data, response: httpResponse)
            return
        }

        do {
            let parsed = try JSONSerialization.jsonObject(with: data)
            if let json = parsed as? [String: Any] {
                result = json
            } else if let arr = parsed as? [[String: Any]] {
                // Bare JSON array of objects (e.g. GET /jobs): wrap as "items"
                result = ["items": arr]
            } else if let arr = parsed as? [Any] {
                result = ["items": arr]
            } else {
                requestError = UnsandboxError.invalidResponse("Response is not a JSON object or array")
            }
        } catch {
            requestError = UnsandboxError.invalidResponse("Failed to parse JSON: \(error)")
        }
    }

    task.resume()
    semaphore.wait()

    if let error = requestError {
        throw error
    }

    return result ?? [:]
}

// MARK: - Languages Cache

/// nil when HOME is unset or empty (cache skipped)
func getLanguagesCachePath() -> URL? {
    return getUnsandboxDir()?.appendingPathComponent("languages.json")
}

func loadLanguagesCache() -> [String]? {
    guard let cachePath = getLanguagesCachePath() else { return nil }
    // Symlinks refused: lstat for our age check, O_NOFOLLOW for our read
    guard !isSymlinkPath(cachePath.path) else { return nil }

    do {
        let attrs = try FileManager.default.attributesOfItem(atPath: cachePath.path)
        guard let mtime = attrs[.modificationDate] as? Date else { return nil }

        let age = Date().timeIntervalSince(mtime)
        if age >= LANGUAGES_CACHE_TTL { return nil }

        guard let text = readPrivateFile(cachePath.path) else { return nil }
        let data = Data(text.utf8)
        if let json = try JSONSerialization.jsonObject(with: data) as? [String: Any],
           let languages = json["languages"] as? [String] {
            return languages
        }
    } catch {
        return nil
    }

    return nil
}

func saveLanguagesCache(_ languages: [String]) {
    guard let cachePath = getLanguagesCachePath() else { return }
    let data: [String: Any] = [
        "languages": languages,
        "timestamp": Int(Date().timeIntervalSince1970)
    ]

    // Atomic: O_EXCL|O_NOFOLLOW 0600 temp in our same dir + rename; a
    // symlinked target is refused. Cache failures are non-fatal.
    if let jsonData = try? JSONSerialization.data(withJSONObject: data),
       let text = String(data: jsonData, encoding: .utf8) {
        _ = writePrivateFile(cachePath.path, text)
    }
}

// MARK: - Language Detection

// Mirrors detect_language_from_extension() in clients/c/src/un.c.
// Keys are lowercase; detectLanguage() lowercases the extension (".R" -> "r").
let LANGUAGE_MAP: [String: String] = [
    "py": "python",
    "js": "javascript",
    "mjs": "javascript",
    "cjs": "javascript",
    "ts": "typescript",
    "rb": "ruby",
    "php": "php",
    "pl": "perl",
    "pm": "perl",
    "raku": "raku",
    "rakumod": "raku",
    "p6": "raku",
    "pl6": "raku",
    "sh": "bash",
    "bash": "bash",
    "r": "r",
    "lua": "lua",
    "go": "go",
    "rs": "rust",
    "c": "c",
    "cpp": "cpp",
    "cc": "cpp",
    "cxx": "cpp",
    "java": "java",
    "kt": "kotlin",
    "kts": "kotlin",
    "m": "objc",
    "cs": "csharp",
    "fs": "fsharp",
    "fsx": "fsharp",
    "hs": "haskell",
    "ml": "ocaml",
    "clj": "clojure",
    "scm": "scheme",
    "ss": "scheme",
    "erl": "erlang",
    "ex": "elixir",
    "exs": "elixir",
    "jl": "julia",
    "d": "d",
    "nim": "nim",
    "zig": "zig",
    "v": "v",
    "cr": "crystal",
    "dart": "dart",
    "groovy": "groovy",
    "f": "fortran",
    "f90": "fortran",
    "f95": "fortran",
    "f03": "fortran",
    "f08": "fortran",
    "lisp": "commonlisp",
    "cl": "commonlisp",
    "lsp": "lumbda",
    "cob": "cobol",
    "cbl": "cobol",
    "tcl": "tcl",
    "awk": "awk",
    "pro": "prolog",
    "p": "prolog",
    "4th": "forth",
    "forth": "forth",
    "fth": "forth",
    "ps1": "powershell",
]

/// Detect programming language from filename extension
func detectLanguage(_ filename: String) -> String? {
    guard !filename.isEmpty, filename.contains(".") else { return nil }

    // Compound extensions first (case-insensitive): ".deno.ts" and
    // ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
    let lower = filename.lowercased()
    if lower.hasSuffix(".deno.ts") { return "deno" }
    if lower.hasSuffix(".dotnet.cs") { return "dotnet" }

    let ext = (filename as NSString).pathExtension.lowercased()
    return LANGUAGE_MAP[ext]
}

// MARK: - Target OS

/// Validate a target OS name case-insensitively and return its canonical
/// form, "linux" or "freebsd". Anything else (including "") throws.
func normalizeOS(_ value: String) throws -> String {
    switch value.lowercased() {
    case "linux": return "linux"
    case "freebsd": return "freebsd"
    default:
        if value.isEmpty {
            throw UnsandboxError.invalidArgument("--os requires a value: linux or freebsd")
        }
        throw UnsandboxError.invalidArgument("invalid --os '\(value)' (expected linux or freebsd)")
    }
}

// MARK: - Execution Functions

/// True when a POST /execute body carries a job that is not finished yet:
/// a pending/running/queued status, or no stdout and no terminal status.
private func executeNeedsPoll(_ response: [String: Any]) -> Bool {
    let status = response["status"] as? String
    if let s = status, s == "pending" || s == "running" || s == "queued" {
        return true
    }
    let terminal = status.map { ["completed", "failed", "timeout", "cancelled"].contains($0) } ?? false
    return response["stdout"] == nil && !terminal
}

/// Execute code synchronously (blocks until completion)
func executeCode(language: String, code: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "POST", path: "/execute", publicKey: pk, secretKey: sk, data: [
        "language": language,
        "code": code
    ])

    // If we got a job_id, poll until completion
    if let jobId = response["job_id"] as? String, executeNeedsPoll(response) {
        return try waitForJob(jobId, publicKey: pk, secretKey: sk)
    }

    return response
}

/// Execute code with additional options
func executeCodeWithOptions(
    language: String,
    code: String,
    env: [String: String]? = nil,
    files: [[String: String]]? = nil,
    networkMode: String = "zerotrust",
    vcpu: Int = 1,
    artifacts: Bool = false,
    os: String? = nil,
    publicKey: String? = nil,
    secretKey: String? = nil
) throws -> [String: Any] {
    let targetOS = try os.map(normalizeOS)
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)

    var data: [String: Any] = [
        "language": language,
        "code": code,
        "network_mode": networkMode
    ]

    if let targetOS = targetOS {
        data["os"] = targetOS
    }

    if let env = env, !env.isEmpty {
        data["env"] = env
    }
    if let files = files, !files.isEmpty {
        data["input_files"] = files
    }
    if vcpu > 1 {
        data["vcpu"] = vcpu
    }
    if artifacts {
        data["return_artifact"] = true
    }

    let response = try makeRequest(method: "POST", path: "/execute", publicKey: pk, secretKey: sk, data: data)

    if let jobId = response["job_id"] as? String, executeNeedsPoll(response) {
        return try waitForJob(jobId, publicKey: pk, secretKey: sk)
    }

    return response
}

/// Execute code asynchronously (returns immediately with job_id)
func executeAsync(language: String, code: String, os: String? = nil, publicKey: String? = nil, secretKey: String? = nil) throws -> String {
    let targetOS = try os.map(normalizeOS)
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = [
        "language": language,
        "code": code
    ]
    if let targetOS = targetOS {
        data["os"] = targetOS
    }
    let response = try makeRequest(method: "POST", path: "/execute/async", publicKey: pk, secretKey: sk, data: data)
    return response["job_id"] as? String ?? ""
}

/// Get current status/result of a job (single poll, no waiting)
func getJob(_ jobId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let jid = try validatePathSegment(jobId, name: "jobId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "GET", path: "/jobs/\(jid)", publicKey: pk, secretKey: sk)
}

/// Wait for job completion with exponential backoff polling.
/// Polling is bounded: timeout defaults to 600s (nil also means 600s).
func waitForJob(_ jobId: String, publicKey: String? = nil, secretKey: String? = nil, timeout: TimeInterval? = 600) throws -> [String: Any] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var pollCount = 0
    var rateLimitHits = 0
    let startTime = Date()
    let limit: TimeInterval = (timeout ?? 600) > 0 ? (timeout ?? 600) : 600

    while true {
        // Check timeout
        let elapsed = Date().timeIntervalSince(startTime)
        if elapsed >= limit {
            throw UnsandboxError.timeout("Job \(jobId) did not complete within \(limit) seconds")
        }

        // Sleep before polling
        let delayIdx = min(pollCount, POLL_DELAYS_MS.count - 1)
        Thread.sleep(forTimeInterval: Double(POLL_DELAYS_MS[delayIdx]) / 1000.0)
        pollCount += 1

        let response: [String: Any]
        do {
            response = try getJob(jobId, publicKey: pk, secretKey: sk)
            rateLimitHits = 0
        } catch let err as UnsandboxError where err.isRateLimited {
            // 429 while polling: wait (Retry-After, else 2s doubling capped
            // at 60s) and retry; give up after MAX_RATE_LIMIT_RETRIES.
            rateLimitHits += 1
            if rateLimitHits > MAX_RATE_LIMIT_RETRIES { throw err }
            let secs = err.retryAfterSeconds ?? min(60, 2 << min(rateLimitHits - 1, 5))
            Thread.sleep(forTimeInterval: Double(min(60, max(1, secs))))
            continue
        }
        if let status = response["status"] as? String,
           ["completed", "failed", "timeout", "cancelled"].contains(status) {
            // Some API versions nest stdout/stderr/exit_code/artifacts under
            // "result"; flatten them, keeping status & job_id.
            if response["stdout"] == nil, let nested = response["result"] as? [String: Any] {
                var merged = response
                for (k, v) in nested { merged[k] = v }
                merged["status"] = response["status"]
                merged["job_id"] = response["job_id"] ?? jobId
                return merged
            }
            return response
        }
    }
}

/// Map a remote exit code to a process exit status: failed/timeout/cancelled
/// with code 0 => 1; non-zero codes are clamped to 1..255.
func clampExitCode(_ code: Int, status: String? = nil) -> Int32 {
    if code == 0 {
        if let status = status, ["failed", "timeout", "cancelled"].contains(status) {
            return 1
        }
        return 0
    }
    return (code >= 1 && code <= 255) ? Int32(code) : 1
}

/// Cancel a running job
func cancelJob(_ jobId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let jid = try validatePathSegment(jobId, name: "jobId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "DELETE", path: "/jobs/\(jid)", publicKey: pk, secretKey: sk)
}

/// List all jobs for the authenticated account
func listJobs(publicKey: String? = nil, secretKey: String? = nil) throws -> [[String: Any]] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "GET", path: "/jobs", publicKey: pk, secretKey: sk)
    // GET /jobs may return a bare array; makeRequest wraps it as "items".
    if let jobs = response["jobs"] as? [[String: Any]] { return jobs }
    if let items = response["items"] as? [[String: Any]] { return items }
    if let items = response["items"] as? [Any] { return items.compactMap { $0 as? [String: Any] } }
    return []
}

/// Get list of supported programming languages
func getLanguages(publicKey: String? = nil, secretKey: String? = nil) throws -> [String] {
    // Try cache first
    if let cached = loadLanguagesCache() {
        return cached
    }

    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "GET", path: "/languages", publicKey: pk, secretKey: sk)
    let languages = response["languages"] as? [String] ?? []

    // Cache the result
    saveLanguagesCache(languages)
    return languages
}

// MARK: - Session Functions

/// List all sessions for the authenticated account
func listSessions(publicKey: String? = nil, secretKey: String? = nil) throws -> [[String: Any]] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "GET", path: "/sessions", publicKey: pk, secretKey: sk)
    return response["sessions"] as? [[String: Any]] ?? []
}

/// Get details of a specific session
func getSession(_ sessionId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "GET", path: "/sessions/\(sid)", publicKey: pk, secretKey: sk)
}

/// Create a new interactive session
func createSession(
    language: String? = nil,
    networkMode: String = "zerotrust",
    ttl: Int = 3600,
    shell: String? = nil,
    multiplexer: String? = nil,
    vcpu: Int = 1,
    os: String? = nil,
    audit: Bool = false,
    inputFiles: [[String: String]]? = nil,
    publicKey: String? = nil,
    secretKey: String? = nil
) throws -> [String: Any] {
    let targetOS = try os.map(normalizeOS)
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)

    var data: [String: Any] = [
        "network_mode": networkMode,
        "ttl": ttl
    ]

    if let targetOS = targetOS {
        data["os"] = targetOS
    }

    if let language = language {
        data["language"] = language
    }
    if let shell = shell {
        data["shell"] = shell
    }
    if let multiplexer = multiplexer {
        data["multiplexer"] = multiplexer
    }
    if vcpu > 1 {
        data["vcpu"] = vcpu
    }
    if audit {
        data["audit"] = true
    }
    if let inputFiles = inputFiles, !inputFiles.isEmpty {
        data["input_files"] = inputFiles
    }

    return try makeRequest(method: "POST", path: "/sessions", publicKey: pk, secretKey: sk, data: data)
}

/// Delete/terminate a session
func deleteSession(_ sessionId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "DELETE", path: "/sessions/\(sid)", publicKey: pk, secretKey: sk)
}

/// Freeze a session (pause execution, preserve state)
func freezeSession(_ sessionId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/sessions/\(sid)/freeze", publicKey: pk, secretKey: sk, data: [:])
}

/// Unfreeze a session (resume execution)
func unfreezeSession(_ sessionId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/sessions/\(sid)/unfreeze", publicKey: pk, secretKey: sk, data: [:])
}

/// Boost a session (increase resources)
func boostSession(_ sessionId: String, vcpu: Int? = nil, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = [:]
    if let vcpu = vcpu {
        guard (1...8).contains(vcpu) else {
            throw UnsandboxError.invalidArgument("vcpu must be between 1 and 8 (got \(vcpu))")
        }
        data["vcpu"] = vcpu
    }
    return try makeRequest(method: "POST", path: "/sessions/\(sid)/boost", publicKey: pk, secretKey: sk, data: data)
}

/// Unboost a session (return to normal resources)
func unboostSession(_ sessionId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/sessions/\(sid)/unboost", publicKey: pk, secretKey: sk, data: [:])
}

/// Execute a shell command in a session
func shellSession(_ sessionId: String, command: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "POST", path: "/sessions/\(sid)/execute", publicKey: pk, secretKey: sk, data: ["language": "bash", "code": command])
    // POST /sessions/:id/execute returns 202 {"job_id": ...}; poll until terminal
    // so library callers get our final stdout/stderr/exit_code, not a raw job stub.
    let hasOutput = !(response["stdout"] == nil || response["stdout"] is NSNull) ||
        !(response["output"] == nil || response["output"] is NSNull)
    let status = response["status"] as? String ?? ""
    let isPending = status == "pending" || status == "running" || status == "queued"
    if let jobId = response["job_id"] as? String, !jobId.isEmpty, (!hasOutput || isPending) {
        let validatedJobId = try validatePathSegment(jobId, name: "jobId")
        return try waitForJob(validatedJobId, publicKey: pk, secretKey: sk)
    }
    return response
}

// MARK: - Service Functions

/// List all services for the authenticated account
func listServices(publicKey: String? = nil, secretKey: String? = nil) throws -> [[String: Any]] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "GET", path: "/services", publicKey: pk, secretKey: sk)
    return response["services"] as? [[String: Any]] ?? []
}

/// Create a new persistent service
func createService(
    name: String,
    ports: [Int],
    bootstrap: String? = nil,
    networkMode: String = "semitrusted",
    customDomains: [String]? = nil,
    vcpu: Int = 1,
    serviceType: String? = nil,
    unfreezeOnDemand: Bool = false,
    os: String? = nil,
    inputFiles: [[String: String]]? = nil,
    publicKey: String? = nil,
    secretKey: String? = nil
) throws -> [String: Any] {
    let targetOS = try os.map(normalizeOS)
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)

    var data: [String: Any] = [
        "name": name,
        "ports": ports,
        "network_mode": networkMode
    ]

    if let targetOS = targetOS {
        data["os"] = targetOS
    }

    if let bootstrap = bootstrap {
        if bootstrap.hasPrefix("http://") || bootstrap.hasPrefix("https://") {
            data["bootstrap"] = bootstrap
        } else {
            data["bootstrap_content"] = bootstrap
        }
    }
    if let customDomains = customDomains {
        data["custom_domains"] = customDomains
    }
    if vcpu > 1 {
        data["vcpu"] = vcpu
    }
    if let serviceType = serviceType {
        data["service_type"] = serviceType
    }
    if unfreezeOnDemand {
        data["unfreeze_on_demand"] = unfreezeOnDemand
    }
    if let inputFiles = inputFiles, !inputFiles.isEmpty {
        data["input_files"] = inputFiles
    }

    return try makeRequest(method: "POST", path: "/services", publicKey: pk, secretKey: sk, data: data)
}

/// Get details of a specific service
func getService(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "GET", path: "/services/\(sid)", publicKey: pk, secretKey: sk)
}

/// Update a service (e.g., resize vCPU/memory)
func updateService(_ serviceId: String, vcpu: Int? = nil, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = [:]
    if let vcpu = vcpu {
        data["vcpu"] = vcpu
    }
    return try makeRequest(method: "PATCH", path: "/services/\(sid)", publicKey: pk, secretKey: sk, data: data)
}

/// Delete/destroy a service (handles 428 sudo OTP challenge)
func deleteService(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let path = "/services/\(sid)"
    let (statusCode, response) = try makeRequestWithSudo(method: "DELETE", path: path, publicKey: pk, secretKey: sk)

    if statusCode == 428 {
        return try handleSudoChallenge(responseData: response, publicKey: pk, secretKey: sk, method: "DELETE", path: path, body: nil)
    } else if statusCode >= 300 {
        let errorMsg = response["error"] as? String ?? "Unknown error"
        throw UnsandboxError.apiError(statusCode, errorMsg)
    }

    return response
}

/// Freeze a service (pause execution, preserve state)
func freezeService(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/services/\(sid)/freeze", publicKey: pk, secretKey: sk, data: [:])
}

/// Unfreeze a service (resume execution)
func unfreezeService(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/services/\(sid)/unfreeze", publicKey: pk, secretKey: sk, data: [:])
}

/// Lock a service to prevent accidental deletion
func lockService(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/services/\(sid)/lock", publicKey: pk, secretKey: sk, data: [:])
}

/// Unlock a service to allow deletion (handles 428 sudo OTP challenge)
func unlockService(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let path = "/services/\(sid)/unlock"
    let (statusCode, response) = try makeRequestWithSudo(method: "POST", path: path, publicKey: pk, secretKey: sk, data: [:])

    if statusCode == 428 {
        return try handleSudoChallenge(responseData: response, publicKey: pk, secretKey: sk, method: "POST", path: path, body: "{}")
    } else if statusCode >= 300 {
        let errorMsg = response["error"] as? String ?? "Unknown error"
        throw UnsandboxError.apiError(statusCode, errorMsg)
    }

    return response
}

/// Enable or disable automatic unfreezing on incoming requests
func setUnfreezeOnDemand(_ serviceId: String, enabled: Bool, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "PATCH", path: "/services/\(sid)", publicKey: pk, secretKey: sk, data: ["unfreeze_on_demand": enabled])
}

/// Enable or disable showing the freeze page when a service is frozen
func setShowFreezePage(_ serviceId: String, enabled: Bool, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "PATCH", path: "/services/\(sid)", publicKey: pk, secretKey: sk, data: ["show_freeze_page": enabled])
}

/// Parse a strict comma-separated port list (1..65535), rejecting empty tokens, non-digits, and out-of-range values
func parseStrictPorts(_ raw: String) throws -> [Int] {
    let trimmedAll = raw.trimmingCharacters(in: .whitespacesAndNewlines)
    guard !trimmedAll.isEmpty else {
        throw UnsandboxError.invalidArgument("--ports must be comma-separated port numbers 1-65535 (got '\(raw)')")
    }
    var result: [Int] = []
    for part in raw.split(separator: ",", omittingEmptySubsequences: false) {
        let tok = part.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !tok.isEmpty, tok.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let port = Int(tok), (1...65535).contains(port) else {
            throw UnsandboxError.invalidArgument("--ports must be comma-separated port numbers 1-65535 (got '\(raw)')")
        }
        result.append(port)
    }
    return result
}

/// Build validated JSON body for POST /services/{id}/fork
func buildServiceForkBody(
    name: String? = nil,
    ports: [Int]? = nil,
    vcpu: Int? = nil,
    networkMode: String? = nil,
    start: Bool? = nil
) throws -> [String: Any] {
    if let v = vcpu, !(1...8).contains(v) {
        throw UnsandboxError.invalidArgument("--vcpu must be between 1 and 8")
    }
    if let net = networkMode {
        guard net == "zerotrust" || net == "semitrusted" else {
            throw UnsandboxError.invalidArgument("--network must be zerotrust or semitrusted")
        }
    }
    if let ps = ports {
        for p in ps {
            guard (1...65535).contains(p) else {
                throw UnsandboxError.invalidArgument("invalid port: \(p) (must be 1-65535)")
            }
        }
    }
    var body: [String: Any] = [:]
    if let n = name, !n.isEmpty {
        body["name"] = n
    }
    if let ps = ports, !ps.isEmpty {
        body["ports"] = ps
    }
    if let v = vcpu {
        body["vcpu"] = v
    }
    if let net = networkMode {
        body["network_mode"] = net
    }
    if let s = start {
        body["start"] = s
    }
    return body
}

/// Fork a running service into a new service (POST /services/{id}/fork)
func serviceFork(
    _ serviceId: String,
    name: String? = nil,
    ports: [Int]? = nil,
    vcpu: Int? = nil,
    networkMode: String? = nil,
    start: Bool? = nil,
    publicKey: String? = nil,
    secretKey: String? = nil
) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let body = try buildServiceForkBody(name: name, ports: ports, vcpu: vcpu, networkMode: networkMode, start: start)
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/services/\(sid)/fork", publicKey: pk, secretKey: sk, data: body)
}

/// Update custom domains for a service (PUT /services/{id}/domains)
/// action must be "custom_domains", "add", or "remove"
func updateServiceDomains(_ serviceId: String, action: String, domains: [String], publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    guard action == "custom_domains" || action == "add" || action == "remove" else {
        throw UnsandboxError.invalidArgument("invalid domain action '\(action)' (allowed: custom_domains, add, remove)")
    }
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let cleaned = domains
        .map { $0.trimmingCharacters(in: .whitespacesAndNewlines) }
        .filter { !$0.isEmpty }
    if (action == "add" || action == "remove") && cleaned.isEmpty {
        throw UnsandboxError.invalidArgument("domains must contain at least one domain for \(action)")
    }
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "PUT", path: "/services/\(sid)/domains", publicKey: pk, secretKey: sk, data: [action: cleaned])
}

/// Get bootstrap/runtime logs for a service
func getServiceLogs(_ serviceId: String, allLogs: Bool = false, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var path = "/services/\(sid)/logs"
    if allLogs {
        path += "?all=true"
    }
    return try makeRequest(method: "GET", path: path, publicKey: pk, secretKey: sk)
}

/// Get environment vault status for a service
func getServiceEnv(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "GET", path: "/services/\(sid)/env", publicKey: pk, secretKey: sk)
}

/// Set environment variables for a service
func setServiceEnv(_ serviceId: String, envDict: [String: String], publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    // PUT /services/{id}/env takes JSON {"env": {KEY: value, ...}}
    return try makeRequest(method: "PUT", path: "/services/\(sid)/env", publicKey: pk, secretKey: sk, data: ["env": envDict])
}

/// Delete environment vault from a service
func deleteServiceEnv(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "DELETE", path: "/services/\(sid)/env", publicKey: pk, secretKey: sk)
}

/// Export environment vault secrets for a service
func exportServiceEnv(_ serviceId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/services/\(sid)/env/export", publicKey: pk, secretKey: sk, data: [:])
}

/// Redeploy a service (re-run bootstrap script)
func redeployService(_ serviceId: String, bootstrap: String? = nil, bootstrapContent: String? = nil, inputFiles: [[String: String]]? = nil, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = [:]
    if let bootstrap = bootstrap {
        data["bootstrap"] = bootstrap
    }
    if let bootstrapContent = bootstrapContent {
        data["bootstrap_content"] = bootstrapContent
    }
    if let inputFiles = inputFiles, !inputFiles.isEmpty {
        data["input_files"] = inputFiles
    }
    return try makeRequest(method: "POST", path: "/services/\(sid)/redeploy", publicKey: pk, secretKey: sk, data: data)
}

/// Execute a command in a running service container
func executeInService(_ serviceId: String, command: String, timeout: Int = 30000, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "POST", path: "/services/\(sid)/execute", publicKey: pk, secretKey: sk, data: ["command": command, "timeout": timeout])
    // POST /services/:id/execute returns 202 {"job_id": ...}; poll until terminal
    // so library callers get our final stdout/stderr/exit_code, not a raw job stub.
    if response["stdout"] == nil, let jobId = response["job_id"] as? String {
        return try waitForJob(jobId, publicKey: pk, secretKey: sk)
    }
    return response
}

// MARK: - Snapshot Functions

/// Create a snapshot of a session (POST /sessions/{id}/snapshot).
/// `ephemeral` is sent as the API's `hot` flag (live snapshot without pausing).
func sessionSnapshot(_ sessionId: String, name: String? = nil, ephemeral: Bool = false, publicKey: String? = nil, secretKey: String? = nil) throws -> String {
    let sid = try validatePathSegment(sessionId, name: "sessionId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = ["hot": ephemeral]
    if let name = name {
        data["name"] = name
    }
    let response = try makeRequest(method: "POST", path: "/sessions/\(sid)/snapshot", publicKey: pk, secretKey: sk, data: data)
    return (response["id"] as? String) ?? (response["snapshot_id"] as? String) ?? ""
}

/// Create a snapshot of a service
func serviceSnapshot(_ serviceId: String, name: String? = nil, hot: Bool = false, publicKey: String? = nil, secretKey: String? = nil) throws -> String {
    let sid = try validatePathSegment(serviceId, name: "serviceId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = ["hot": hot]
    if let name = name {
        data["name"] = name
    }
    let response = try makeRequest(method: "POST", path: "/services/\(sid)/snapshot", publicKey: pk, secretKey: sk, data: data)
    return (response["id"] as? String) ?? (response["snapshot_id"] as? String) ?? ""
}

/// List all snapshots
func listSnapshots(publicKey: String? = nil, secretKey: String? = nil) throws -> [[String: Any]] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let response = try makeRequest(method: "GET", path: "/snapshots", publicKey: pk, secretKey: sk)
    return response["snapshots"] as? [[String: Any]] ?? []
}

/// Restore a snapshot
func restoreSnapshot(_ snapshotId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(snapshotId, name: "snapshotId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/snapshots/\(sid)/restore", publicKey: pk, secretKey: sk, data: [:])
}

/// Delete a snapshot (handles 428 sudo OTP challenge)
func deleteSnapshot(_ snapshotId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(snapshotId, name: "snapshotId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let path = "/snapshots/\(sid)"
    let (statusCode, response) = try makeRequestWithSudo(method: "DELETE", path: path, publicKey: pk, secretKey: sk)

    if statusCode == 428 {
        return try handleSudoChallenge(responseData: response, publicKey: pk, secretKey: sk, method: "DELETE", path: path, body: nil)
    } else if statusCode >= 300 {
        let errorMsg = response["error"] as? String ?? "Unknown error"
        throw UnsandboxError.apiError(statusCode, errorMsg)
    }

    return response
}

/// Lock a snapshot to prevent accidental deletion
func lockSnapshot(_ snapshotId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(snapshotId, name: "snapshotId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/snapshots/\(sid)/lock", publicKey: pk, secretKey: sk, data: [:])
}

/// Unlock a snapshot to allow deletion (handles 428 sudo OTP challenge)
func unlockSnapshot(_ snapshotId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let sid = try validatePathSegment(snapshotId, name: "snapshotId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let path = "/snapshots/\(sid)/unlock"
    let (statusCode, response) = try makeRequestWithSudo(method: "POST", path: path, publicKey: pk, secretKey: sk, data: [:])

    if statusCode == 428 {
        return try handleSudoChallenge(responseData: response, publicKey: pk, secretKey: sk, method: "POST", path: path, body: "{}")
    } else if statusCode >= 300 {
        let errorMsg = response["error"] as? String ?? "Unknown error"
        throw UnsandboxError.apiError(statusCode, errorMsg)
    }

    return response
}

/// Clone a snapshot to create a new session or service
func cloneSnapshot(
    _ snapshotId: String,
    cloneType: String = "session",
    name: String? = nil,
    shell: String? = nil,
    ports: [Int]? = nil,
    publicKey: String? = nil,
    secretKey: String? = nil
) throws -> [String: Any] {
    let sid = try validatePathSegment(snapshotId, name: "snapshotId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = ["type": cloneType]
    if let name = name {
        data["name"] = name
    }
    if let shell = shell {
        data["shell"] = shell
    }
    if let ports = ports {
        data["ports"] = ports
    }
    return try makeRequest(method: "POST", path: "/snapshots/\(sid)/clone", publicKey: pk, secretKey: sk, data: data)
}

// MARK: - Image Functions

/// Publish a service or snapshot as a portable LXD image
func imagePublish(
    sourceType: String,
    sourceId: String,
    name: String? = nil,
    description: String? = nil,
    publicKey: String? = nil,
    secretKey: String? = nil
) throws -> [String: Any] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = ["source_type": sourceType, "source_id": sourceId]
    if let name = name {
        data["name"] = name
    }
    if let description = description {
        data["description"] = description
    }
    return try makeRequest(method: "POST", path: "/images", publicKey: pk, secretKey: sk, data: data)
}

/// List images accessible to this API key
func listImages(filterType: String? = nil, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var endpoint = "/images"
    if let filterType = filterType {
        let ft = try validatePathSegment(filterType, name: "filterType")
        endpoint = "/images/\(ft)"
    }
    return try makeRequest(method: "GET", path: endpoint, publicKey: pk, secretKey: sk)
}

/// Get details of a specific image
func getImage(_ imageId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "GET", path: "/images/\(iid)", publicKey: pk, secretKey: sk)
}

/// Delete an image (handles 428 sudo OTP challenge)
func deleteImage(_ imageId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let path = "/images/\(iid)"
    let (statusCode, response) = try makeRequestWithSudo(method: "DELETE", path: path, publicKey: pk, secretKey: sk)

    if statusCode == 428 {
        return try handleSudoChallenge(responseData: response, publicKey: pk, secretKey: sk, method: "DELETE", path: path, body: nil)
    } else if statusCode >= 300 {
        let errorMsg = response["error"] as? String ?? "Unknown error"
        throw UnsandboxError.apiError(statusCode, errorMsg)
    }

    return response
}

/// Lock an image to prevent accidental deletion
func lockImage(_ imageId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/images/\(iid)/lock", publicKey: pk, secretKey: sk, data: [:])
}

/// Unlock an image to allow deletion (handles 428 sudo OTP challenge)
func unlockImage(_ imageId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let path = "/images/\(iid)/unlock"
    let (statusCode, response) = try makeRequestWithSudo(method: "POST", path: path, publicKey: pk, secretKey: sk, data: [:])

    if statusCode == 428 {
        return try handleSudoChallenge(responseData: response, publicKey: pk, secretKey: sk, method: "POST", path: path, body: "{}")
    } else if statusCode >= 300 {
        let errorMsg = response["error"] as? String ?? "Unknown error"
        throw UnsandboxError.apiError(statusCode, errorMsg)
    }

    return response
}

/// Set image visibility
func setImageVisibility(_ imageId: String, visibility: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/images/\(iid)/visibility", publicKey: pk, secretKey: sk, data: ["visibility": visibility])
}

/// Create a new service from an image
func spawnFromImage(
    _ imageId: String,
    name: String? = nil,
    ports: [Int]? = nil,
    bootstrap: String? = nil,
    networkMode: String = "zerotrust",
    publicKey: String? = nil,
    secretKey: String? = nil
) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = ["network_mode": networkMode]
    if let name = name {
        data["name"] = name
    }
    if let ports = ports {
        data["ports"] = ports
    }
    if let bootstrap = bootstrap {
        data["bootstrap"] = bootstrap
    }
    return try makeRequest(method: "POST", path: "/images/\(iid)/spawn", publicKey: pk, secretKey: sk, data: data)
}

/// Clone an image to create a copy owned by you
func cloneImage(_ imageId: String, name: String? = nil, description: String? = nil, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    var data: [String: Any] = [:]
    if let name = name {
        data["name"] = name
    }
    if let description = description {
        data["description"] = description
    }
    return try makeRequest(method: "POST", path: "/images/\(iid)/clone", publicKey: pk, secretKey: sk, data: data)
}

/// Grant access to an image
func grantImageAccess(_ imageId: String, trustedApiKey: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/images/\(iid)/grant", publicKey: pk, secretKey: sk, data: ["api_key": trustedApiKey])
}

/// Revoke access to an image
func revokeImageAccess(_ imageId: String, trustedApiKey: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "POST", path: "/images/\(iid)/revoke", publicKey: pk, secretKey: sk, data: ["api_key": trustedApiKey])
}

/// List trusted keys for an image
func listImageTrusted(_ imageId: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    return try makeRequest(method: "GET", path: "/images/\(iid)/trusted", publicKey: pk, secretKey: sk)
}

/// Transfer image ownership
func transferImage(_ imageId: String, toApiKey: String, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let iid = try validatePathSegment(imageId, name: "imageId")
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let path = "/images/\(iid)/transfer"
    let data: [String: Any] = ["to_api_key": toApiKey]
    let (statusCode, response) = try makeRequestWithSudo(method: "POST", path: path, publicKey: pk, secretKey: sk, data: data)

    if statusCode == 428 {
        let body = String(data: try JSONSerialization.data(withJSONObject: data), encoding: .utf8)
        return try handleSudoChallenge(responseData: response, publicKey: pk, secretKey: sk, method: "POST", path: path, body: body)
    } else if statusCode >= 300 {
        let errorMsg = response["error"] as? String ?? "Unknown error"
        throw UnsandboxError.apiError(statusCode, errorMsg)
    }

    return response
}

// MARK: - PaaS Logs

/// Fetch batch logs from the portal: GET {PORTAL}/logs/{source}
/// (source: all, api, portal, pool/<node>). Signs the path only.
func fetchLogs(source: String = "all", lines: Int = 100, since: String = "1h", grep: String? = nil, level: String? = nil, publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let path = try buildLogsPath(source, stream: false)
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)
    let (status, data, netError) = portalGet(path: path, query: paasLogsQuery(lines: lines, since: since, grep: grep, level: level), publicKey: pk, secretKey: sk)
    if let netError = netError { throw UnsandboxError.networkError(netError) }
    let json = (data.flatMap { try? JSONSerialization.jsonObject(with: $0) }) as? [String: Any]
    if status != 200 {
        let raw = String(data: data ?? Data(), encoding: .utf8) ?? ""
        throw UnsandboxError.apiError(status, raw.isEmpty ? "HTTP \(status)" : raw)
    }
    guard let result = json else { throw UnsandboxError.invalidResponse("Failed to parse JSON") }
    return result
}

/// Percent-encode a query value (RFC 3986 unreserved characters pass through)
func paasQueryEncode(_ v: String) -> String {
    let allowed = CharacterSet(charactersIn: "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~")
    return v.addingPercentEncoding(withAllowedCharacters: allowed) ?? v
}

/// Build "?lines=..&since=..&grep=..&level=.." (empty values omitted)
func paasLogsQuery(lines: Int?, since: String?, grep: String?, level: String?) -> String {
    var parts: [String] = []
    if let lines = lines { parts.append("lines=\(lines)") }
    for (k, v) in [("since", since), ("grep", grep), ("level", level)] {
        if let v = v, !v.isEmpty { parts.append("\(k)=\(paasQueryEncode(v))") }
    }
    return parts.isEmpty ? "" : "?" + parts.joined(separator: "&")
}

/// Signed GET on the portal. Returns (status, body, network error).
func portalGet(path: String, query: String, publicKey: String, secretKey: String) -> (Int, Data?, String?) {
    guard let url = URL(string: "\(PORTAL_BASE)\(path)\(query)") else { return (0, nil, "invalid URL") }
    var request = URLRequest(url: url)
    request.httpMethod = "GET"
    request.timeoutInterval = 60
    let timestamp = Int(Date().timeIntervalSince1970)
    request.setValue("Bearer \(publicKey)", forHTTPHeaderField: "Authorization")
    request.setValue("\(timestamp)", forHTTPHeaderField: "X-Timestamp")
    request.setValue(signRequest(secretKey: secretKey, timestamp: timestamp, method: "GET", path: path, body: nil), forHTTPHeaderField: "X-Signature")
    var status = 0; var body: Data?; var err: String?
    let semaphore = DispatchSemaphore(value: 0)
    UN_SESSION.dataTask(with: request) { data, response, error in
        if let error = error { err = error.localizedDescription }
        status = (response as? HTTPURLResponse)?.statusCode ?? 0
        body = data
        semaphore.signal()
    }.resume()
    semaphore.wait()
    return (status, body, err)
}

// MARK: - Health Check

/// Check API health status
func healthCheck() throws -> [String: Any] {
    let url = try buildAPIURL(path: "/health")
    var request = URLRequest(url: url)
    request.httpMethod = "GET"
    request.timeoutInterval = 10

    var result: [String: Any]?
    var requestError: Error?

    let semaphore = DispatchSemaphore(value: 0)

    let task = UN_SESSION.dataTask(with: request) { data, response, error in
        defer { semaphore.signal() }

        if let error = error {
            requestError = UnsandboxError.networkError(error.localizedDescription)
            return
        }

        guard let httpResponse = response as? HTTPURLResponse else {
            requestError = UnsandboxError.invalidResponse("No HTTP response")
            return
        }

        guard let data = data else {
            requestError = UnsandboxError.invalidResponse("No data received")
            return
        }

        // 3xx included: redirects are never followed (HMAC headers stay on our host)
        if httpResponse.statusCode >= 300 {
            requestError = apiErrorFromResponse(httpResponse.statusCode, data: data, response: httpResponse)
            return
        }

        do {
            if let json = try JSONSerialization.jsonObject(with: data) as? [String: Any] {
                result = json
            }
        } catch {
            requestError = UnsandboxError.invalidResponse("Failed to parse JSON")
        }
    }

    task.resume()
    semaphore.wait()

    if let error = requestError {
        throw error
    }

    return result ?? [:]
}

/// Get SDK version information
func getVersion() -> [String: String] {
    return [
        "version": "4.4.0",
        "api": API_BASE,
        "portal": PORTAL_BASE
    ]
}

// MARK: - Key Validation

/// Validate API keys (POST /keys/validate on our API base)
func validateKeys(publicKey: String? = nil, secretKey: String? = nil) throws -> [String: Any] {
    let (pk, sk) = try resolveCredentials(publicKey: publicKey, secretKey: secretKey)

    let url = try buildAPIURL(path: "/keys/validate")
    var request = URLRequest(url: url)
    request.httpMethod = "POST"
    request.timeoutInterval = 30

    let timestamp = Int(Date().timeIntervalSince1970)
    let signature = signRequest(secretKey: sk, timestamp: timestamp, method: "POST", path: "/keys/validate", body: "")

    request.setValue("Bearer \(pk)", forHTTPHeaderField: "Authorization")
    request.setValue("\(timestamp)", forHTTPHeaderField: "X-Timestamp")
    request.setValue(signature, forHTTPHeaderField: "X-Signature")
    request.setValue("application/json", forHTTPHeaderField: "Content-Type")

    var result: [String: Any]?
    var requestError: Error?

    let semaphore = DispatchSemaphore(value: 0)

    let task = UN_SESSION.dataTask(with: request) { data, response, error in
        defer { semaphore.signal() }

        if let error = error {
            requestError = UnsandboxError.networkError(error.localizedDescription)
            return
        }

        guard let httpResponse = response as? HTTPURLResponse else {
            requestError = UnsandboxError.invalidResponse("No HTTP response")
            return
        }

        guard let data = data else {
            requestError = UnsandboxError.invalidResponse("No data received")
            return
        }

        // 3xx included: redirects are never followed (HMAC headers stay on our host)
        if httpResponse.statusCode >= 300 {
            requestError = apiErrorFromResponse(httpResponse.statusCode, data: data, response: httpResponse)
            return
        }

        do {
            if let json = try JSONSerialization.jsonObject(with: data) as? [String: Any] {
                result = json
            }
        } catch {
            requestError = UnsandboxError.invalidResponse("Failed to parse JSON")
        }
    }

    task.resume()
    semaphore.wait()

    if let error = requestError {
        throw error
    }

    return result ?? [:]
}

// MARK: - CLI Implementation

/// Parse a .env file into a dictionary
func parseEnvFile(_ filePath: String) throws -> [String: String] {
    var envDict: [String: String] = [:]

    let url = URL(fileURLWithPath: filePath)
    guard FileManager.default.fileExists(atPath: url.path) else {
        throw UnsandboxError.fileNotFound(filePath)
    }

    let content = try String(contentsOf: url, encoding: .utf8)
    let lines = content.components(separatedBy: .newlines)

    for line in lines {
        let trimmed = line.trimmingCharacters(in: .whitespaces)
        if trimmed.isEmpty || trimmed.hasPrefix("#") { continue }

        if let eqIndex = trimmed.firstIndex(of: "=") {
            let key = String(trimmed[..<eqIndex]).trimmingCharacters(in: .whitespaces)
            var value = String(trimmed[trimmed.index(after: eqIndex)...]).trimmingCharacters(in: .whitespaces)

            // Handle quoted values
            if (value.hasPrefix("\"") && value.hasSuffix("\"")) ||
               (value.hasPrefix("'") && value.hasSuffix("'")) {
                value = String(value.dropFirst().dropLast())
            }
            envDict[key] = value
        }
    }

    return envDict
}

/// Format list output in table format
func formatListOutput(_ items: [[String: Any]], resourceType: String) -> String {
    if items.isEmpty {
        return "No \(resourceType)s found."
    }

    var headers: [String]
    var rows: [[String]] = []

    switch resourceType {
    case "session":
        headers = ["ID", "STATUS", "SHELL", "CREATED"]
        for item in items {
            let id = (item["id"] as? String ?? item["session_id"] as? String ?? "").prefix(36)
            let status = item["status"] as? String ?? "unknown"
            let shell = item["shell"] as? String ?? "bash"
            let created = (item["created_at"] as? String ?? "").prefix(19)
            rows.append([String(id), status, shell, String(created)])
        }
    case "service":
        headers = ["ID", "NAME", "STATUS", "PORTS", "CREATED"]
        for item in items {
            let id = (item["id"] as? String ?? item["service_id"] as? String ?? "").prefix(36)
            let name = (item["name"] as? String ?? "").prefix(20)
            let status = item["status"] as? String ?? "unknown"
            let ports = (item["ports"] as? [Int] ?? []).map { String($0) }.joined(separator: ",").prefix(15)
            let created = (item["created_at"] as? String ?? "").prefix(19)
            rows.append([String(id), String(name), status, String(ports), String(created)])
        }
    case "snapshot":
        headers = ["ID", "NAME", "TYPE", "SIZE", "CREATED"]
        for item in items {
            let id = (item["id"] as? String ?? item["snapshot_id"] as? String ?? "").prefix(36)
            let name = (item["name"] as? String ?? "").prefix(20)
            let sourceType = item["source_type"] as? String ?? "unknown"
            let size = item["size"] as? String ?? ""
            let created = (item["created_at"] as? String ?? "").prefix(19)
            rows.append([String(id), String(name), sourceType, size, String(created)])
        }
    default:
        headers = ["ID", "STATUS"]
        for item in items {
            rows.append([item["id"] as? String ?? "", item["status"] as? String ?? ""])
        }
    }

    // Calculate column widths
    var widths = headers.map { $0.count }
    for row in rows {
        for (i, cell) in row.enumerated() {
            widths[i] = max(widths[i], cell.count)
        }
    }

    // Build output
    var lines: [String] = []
    let headerLine = zip(headers, widths).map { $0.0.padding(toLength: $0.1, withPad: " ", startingAt: 0) }.joined(separator: "  ")
    lines.append(headerLine)

    for row in rows {
        let line = zip(row, widths).map { $0.0.padding(toLength: $0.1, withPad: " ", startingAt: 0) }.joined(separator: "  ")
        lines.append(line)
    }

    return lines.joined(separator: "\n")
}

/// Print usage help
func printHelp() {
    let help = """
    Unsandbox CLI - Execute code in secure containers

    USAGE:
        un [options] <source_file>        Execute code file
        un session [options]              Interactive session
        un service [options]              Manage services
        un service-env <action> <id>      Manage service environment
        un snapshot [options]             Manage snapshots
        un image [options]                Manage images
        un key                            Check API key
        un languages [--json]             List available languages
        un paas logs [options]            Platform logs (partner keys; un paas logs -h)

    GLOBAL OPTIONS:
        -s, --shell LANG      Language for inline code
        -e, --env KEY=VAL     Set environment variable
        -f, --file FILE       Add input file to /tmp/
        -F, --file-path FILE  Add input file with path preserved
        -a, --artifacts       Return compiled artifacts
        -o, --output DIR      Output directory for artifacts
        -p, --public-key KEY  API public key
        -k, --secret-key KEY  API secret key
        -n, --network MODE    Network: zerotrust or semitrusted
        --os OS               Target OS: linux (default) or freebsd (execute, session, service)
        -v, --vcpu N          vCPU count (1-8)
        -y, --yes             Skip confirmation prompts
        -h, --help            Show help

    SESSION OPTIONS:
        -l, --list            List active sessions
        --attach ID           Reconnect to existing session
        --kill ID             Terminate a session
        --freeze ID           Pause session
        --unfreeze ID         Resume session
        --boost ID            Add resources to session
        --unboost ID          Remove boost from session
        --snapshot ID         Create snapshot of session
        --shell SHELL         Shell/REPL to use (default: bash)
        --tmux                Enable persistence with tmux
        --screen              Enable persistence with screen

    SERVICE OPTIONS:
        -l, --list            List all services
        --info ID             Get service details
        --logs ID             Get all logs
        --tail ID             Get last 9000 lines of logs
        --freeze ID           Pause service
        --unfreeze ID         Resume service
        --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service
        --auto-unfreeze ID        Enable auto-unfreeze on HTTP request
        --no-auto-unfreeze ID     Disable auto-unfreeze
        --show-freeze-page ID     Show freeze page when frozen (default)
        --no-show-freeze-page ID  Return JSON error when frozen
        --fork ID                 Fork a running service into a new service
        --no-start                Create the fork without starting it (with --fork)
        --json                    Output raw JSON (with --fork)
        --destroy ID          Delete service
        --lock ID             Prevent deletion
        --unlock ID           Allow deletion
        --add-domain ID       Add custom domains (requires --domains)
        --remove-domain ID    Remove custom domains (requires --domains)
        --set-domains ID      Replace all custom domains (requires --domains)
        --domains DOMAINS     Comma-separated custom domains
        --resize ID           Resize service (with --vcpu)
        --redeploy ID         Re-run bootstrap
        --execute ID CMD      Run command in service
        --dump-bootstrap ID [FILE]  Dump bootstrap script
        --dump-file FILE      File to save bootstrap (with --dump-bootstrap)
        --snapshot ID         Create snapshot of service
        --name NAME           Service name (creates new)
        --ports PORTS         Comma-separated ports
        --bootstrap CMD       Bootstrap command
        --bootstrap-file FILE Bootstrap from file
        --unfreeze-on-demand  Enable auto-unfreeze on HTTP request (with --name)
        --env-file FILE       Load env from .env file

    SERVICE-ENV ACTIONS:
        status                Show vault status
        set                   Set from --env-file or stdin
        export                Export to stdout
        delete                Delete vault

    SNAPSHOT OPTIONS:
        -l, --list            List all snapshots
        --info ID             Get snapshot details
        --delete ID           Delete snapshot
        --lock ID             Prevent deletion
        --unlock ID           Allow deletion
        --restore ID          Restore snapshot
        --clone ID            Clone snapshot
        --type TYPE           Clone type: session or service
        --name NAME           Name for cloned resource

    IMAGE OPTIONS:
        -l, --list            List all images
        --owned               List only images you own
        --shared              List images shared with you
        --public              List public images
        --info ID             Get image details
        --delete ID           Delete an image
        --lock ID             Prevent deletion
        --unlock ID           Allow deletion
        --publish ID          Publish image from service/snapshot (requires --source-type)
        --source-type TYPE    Source type: service or snapshot (for --publish)
        --visibility ID MODE  Set visibility: private, unlisted, or public
        --spawn ID            Spawn new service from image (requires --name)
        --clone ID            Clone an image
        --name NAME           Name for spawned service or cloned image
        --description TEXT    Description for published or cloned image
        --ports PORTS         Ports for spawned service
        --grant ID            Grant access (with --trusted-key KEY)
        --revoke ID           Revoke access (with --trusted-key KEY)
        --trusted ID          List API keys trusted with image
        --transfer ID         Transfer ownership (with --to-key KEY)

    EXAMPLES:
        un script.py                           Execute Python script
        un -s bash 'echo hello'                Inline bash command
        un session --list                      List active sessions
        un service --list                      List all services
        un snapshot --list                     List all snapshots
        un key                                 Check API key
        un key --buy-credit                    Open portal to buy credit
        un key --rotate                        Rotate key secret (sudo OTP), update accounts.csv
        un key --rotate --otp CODE             Finish a rotation started without a terminal
    """
    print(help)
}

/// CLI argument parser
class CLIArgs {
    var command: String?
    var source: String?
    var shell: String?
    var env: [String] = []
    var files: [String] = []
    var filesPath: [String] = []
    var artifacts: Bool = false
    var output: String?
    var publicKey: String?
    var secretKey: String?
    var networkMode: String = "zerotrust"
    var networkModeExplicit: Bool = false
    var os: String?            // --os value as given (validated in main)
    var vcpu: Int = 1
    var vcpuExplicit: Bool = false
    var yes: Bool = false

    // Session options
    var listFlag: Bool = false
    var attach: String?
    var kill: String?
    var freeze: String?
    var unfreeze: String?
    var boost: String?
    var unboost: String?
    var snapshot: String?
    var snapshotName: String?
    var hot: Bool = false
    var audit: Bool = false
    var tmux: Bool = false
    var screen: Bool = false

    // Service options
    var info: String?
    var logs: String?
    var tail: String?
    var destroy: String?
    var lock: String?
    var unlock: String?
    var addDomain: String?
    var removeDomain: String?
    var setDomains: String?
    var resize: String?
    var redeploy: String?
    var execute: (String, String)?
    var dumpBootstrap: String?
    var dumpFile: String?
    var name: String?
    var ports: String?
    var domains: String?
    var serviceType: String?
    var bootstrap: String?
    var bootstrapFile: String?
    var unfreezeOnDemand: Bool = false
    var setUnfreezeOnDemand: (String, Bool)?
    var setShowFreezePage: (String, Bool)?
    var fork: String?
    var noStart: Bool = false
    var envFile: String?

    // Snapshot options
    var delete: String?
    var restore: String?
    var clone: String?
    var cloneType: String?

    // Image options
    var publish: String?
    var sourceType: String?
    var visibility: String?
    var visibilityMode: String?
    var spawn: String?
    var grant: String?
    var revoke: String?
    var trusted: String?
    var trustedKey: String?
    var transfer: String?
    var toKey: String?
    var imageListFilter: String?   // --owned / --shared / --public -> GET /images/{filter}
    var imageDescription: String?  // --description for --publish / --clone

    // Logs options
    var logsSource: String?
    var logsLines: Int?
    var logsSince: String?
    var logsGrep: String?
    var logsFollow: Bool = false
    var logsCursorFile: String?

    // Service-env
    var serviceEnvAction: String?
    var serviceEnvId: String?

    // Languages options
    var jsonOutput: Bool = false

    // Credential selection
    var accountIndex: Int? = nil

    // Buy credit (--buy-credit) and rotation
    var buyCredit: Bool = false
    var rotate: Bool = false
    var otp: String?

    func parse(_ args: [String]) {
        var i = 0
        let args = Array(args.dropFirst()) // Skip program name

        while i < args.count {
            let arg = args[i]

            switch arg {
            case "-h", "--help":
                printHelp()
                exit(0)
            case "-s", "--shell":
                i += 1
                if i < args.count { shell = args[i] }
            case "-e", "--env":
                i += 1
                if i < args.count { env.append(args[i]) }
            case "-f", "--file":
                i += 1
                guard i < args.count else {
                    fputs("Error: \(arg) requires a file path\n", stderr)
                    exit(1)
                }
                files.append(args[i])
            case _ where arg.hasPrefix("--file="):
                let val = String(arg.dropFirst("--file=".count))
                guard !val.isEmpty else {
                    fputs("Error: --file requires a file path\n", stderr)
                    exit(1)
                }
                files.append(val)
            case "-F", "--file-path":
                i += 1
                guard i < args.count else {
                    fputs("Error: \(arg) requires a file path\n", stderr)
                    exit(1)
                }
                filesPath.append(args[i])
            case _ where arg.hasPrefix("--file-path="):
                let val = String(arg.dropFirst("--file-path=".count))
                guard !val.isEmpty else {
                    fputs("Error: --file-path requires a file path\n", stderr)
                    exit(1)
                }
                filesPath.append(val)
            case "-a", "--artifacts":
                artifacts = true
            case "-o", "--output":
                i += 1
                if i < args.count { output = args[i] }
            case "-p", "--public-key":
                i += 1
                if i < args.count { publicKey = args[i] }
            case "-k", "--secret-key":
                i += 1
                if i < args.count { secretKey = args[i] }
            case "--account":
                i += 1
                guard i < args.count else {
                    fputs("Error: --account requires a non-negative integer\n", stderr)
                    exit(1)
                }
                let raw = args[i]
                guard !raw.isEmpty, raw.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let n = Int(raw), n >= 0 else {
                    fputs("Error: invalid --account '\(raw)' (expected non-negative integer)\n", stderr)
                    exit(1)
                }
                accountIndex = n
            case _ where arg.hasPrefix("--account="):
                let raw = String(arg.dropFirst("--account=".count))
                guard !raw.isEmpty, raw.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let n = Int(raw), n >= 0 else {
                    fputs("Error: invalid --account '\(raw)' (expected non-negative integer)\n", stderr)
                    exit(1)
                }
                accountIndex = n
            case "--buy-credit":
                buyCredit = true
            case "--rotate":
                rotate = true
            case "--otp":
                i += 1
                if i < args.count { otp = args[i] }
            case "-n", "--network":
                i += 1
                if i < args.count {
                    networkMode = args[i]
                    networkModeExplicit = true
                } else {
                    networkMode = ""
                    networkModeExplicit = true
                }
            case _ where arg.hasPrefix("--network="):
                networkMode = String(arg.dropFirst("--network=".count))
                networkModeExplicit = true
            case "--os":
                // A missing value becomes "" so validation rejects it
                i += 1
                os = i < args.count ? args[i] : ""
            case _ where arg.hasPrefix("--os="):
                os = String(arg.dropFirst(5))
            case "-v", "--vcpu":
                i += 1
                guard i < args.count else {
                    fputs("Error: \(arg) requires an integer between 1 and 8\n", stderr)
                    exit(2)
                }
                let rawV = args[i]
                guard !rawV.isEmpty, rawV.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let n = Int(rawV), (1...8).contains(n) else {
                    fputs("Error: invalid \(arg) '\(rawV)' (expected integer 1-8)\n", stderr)
                    exit(2)
                }
                vcpu = n
                vcpuExplicit = true
            case _ where arg.hasPrefix("--vcpu="):
                let rawV = String(arg.dropFirst("--vcpu=".count))
                guard !rawV.isEmpty, rawV.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let n = Int(rawV), (1...8).contains(n) else {
                    fputs("Error: invalid --vcpu '\(rawV)' (expected integer 1-8)\n", stderr)
                    exit(2)
                }
                vcpu = n
                vcpuExplicit = true
            case "-y", "--yes":
                yes = true
            case "--json":
                jsonOutput = true
            case "-l", "--list":
                listFlag = true
            case "--attach":
                i += 1
                if i < args.count { attach = args[i] }
            case "--kill":
                i += 1
                if i < args.count { kill = args[i] }
            case "--freeze":
                i += 1
                if i < args.count { freeze = args[i] }
            case "--unfreeze":
                i += 1
                if i < args.count { unfreeze = args[i] }
            case "--unfreeze-on-demand":
                unfreezeOnDemand = true
            case "--set-unfreeze-on-demand":
                if i + 2 >= args.count {
                    fputs("Error: --set-unfreeze-on-demand requires ID and true|false\n", stderr)
                    exit(2)
                }
                i += 1
                let uodId = args[i]
                i += 1
                let rawUodBool = args[i]
                let lowerUodBool = rawUodBool.lowercased()
                if lowerUodBool == "true" || lowerUodBool == "1" {
                    setUnfreezeOnDemand = (uodId, true)
                } else if lowerUodBool == "false" || lowerUodBool == "0" {
                    setUnfreezeOnDemand = (uodId, false)
                } else {
                    fputs("Error: --set-unfreeze-on-demand requires true|false (or 1|0), got: \(rawUodBool)\n", stderr)
                    exit(2)
                }
            case "--auto-unfreeze":
                i += 1
                if i >= args.count || args[i].isEmpty || args[i].hasPrefix("-") {
                    fputs("Error: --auto-unfreeze requires a service ID\n", stderr)
                    exit(1)
                }
                setUnfreezeOnDemand = (args[i], true)
            case "--no-auto-unfreeze":
                i += 1
                if i >= args.count || args[i].isEmpty || args[i].hasPrefix("-") {
                    fputs("Error: --no-auto-unfreeze requires a service ID\n", stderr)
                    exit(1)
                }
                setUnfreezeOnDemand = (args[i], false)
            case "--show-freeze-page":
                i += 1
                if i >= args.count || args[i].isEmpty || args[i].hasPrefix("-") {
                    fputs("Error: --show-freeze-page requires a service ID\n", stderr)
                    exit(1)
                }
                setShowFreezePage = (args[i], true)
            case "--no-show-freeze-page":
                i += 1
                if i >= args.count || args[i].isEmpty || args[i].hasPrefix("-") {
                    fputs("Error: --no-show-freeze-page requires a service ID\n", stderr)
                    exit(1)
                }
                setShowFreezePage = (args[i], false)
            case "--boost":
                i += 1
                if i < args.count { boost = args[i] }
            case "--unboost":
                i += 1
                if i < args.count { unboost = args[i] }
            case "--snapshot":
                i += 1
                if i < args.count { snapshot = args[i] }
            case "--snapshot-name":
                i += 1
                if i < args.count { snapshotName = args[i] }
            case "--hot":
                hot = true
            case "--audit":
                audit = true
            case "--tmux":
                tmux = true
            case "--screen":
                screen = true
            case "--info":
                i += 1
                if i < args.count { info = args[i] }
            case "--logs":
                i += 1
                if i < args.count { logs = args[i] }
            case "--tail":
                i += 1
                if i < args.count { tail = args[i] }
            case "--destroy":
                i += 1
                if i < args.count { destroy = args[i] }
            case "--lock":
                i += 1
                if i < args.count { lock = args[i] }
            case "--unlock":
                i += 1
                if i < args.count { unlock = args[i] }
            case "--add-domain":
                i += 1
                if i >= args.count || args[i].isEmpty {
                    fputs("Error: --add-domain requires a service ID\n", stderr)
                    exit(1)
                }
                addDomain = args[i]
            case "--remove-domain":
                i += 1
                if i >= args.count || args[i].isEmpty {
                    fputs("Error: --remove-domain requires a service ID\n", stderr)
                    exit(1)
                }
                removeDomain = args[i]
            case "--set-domains":
                i += 1
                if i >= args.count || args[i].isEmpty {
                    fputs("Error: --set-domains requires a service ID\n", stderr)
                    exit(1)
                }
                setDomains = args[i]
            case "--resize":
                i += 1
                if i < args.count { resize = args[i] }
            case "--redeploy":
                i += 1
                if i < args.count { redeploy = args[i] }
            case "--execute":
                i += 1
                if i + 1 < args.count {
                    execute = (args[i], args[i + 1])
                    i += 1
                }
            case "--dump-bootstrap":
                i += 1
                if i >= args.count || args[i].isEmpty {
                    fputs("Error: --dump-bootstrap requires an ID\n", stderr)
                    exit(1)
                }
                dumpBootstrap = args[i]
                if i + 1 < args.count && !args[i + 1].hasPrefix("-") {
                    i += 1
                    if dumpFile == nil {
                        dumpFile = args[i]
                    }
                }
            case "--dump-file":
                i += 1
                if i >= args.count || args[i].isEmpty {
                    fputs("Error: --dump-file requires a file path\n", stderr)
                    exit(1)
                }
                dumpFile = args[i]
            case _ where arg.hasPrefix("--dump-file="):
                let val = String(arg.dropFirst("--dump-file=".count))
                if val.isEmpty {
                    fputs("Error: --dump-file requires a file path\n", stderr)
                    exit(1)
                }
                dumpFile = val
            case "--name":
                i += 1
                if i < args.count { name = args[i] }
            case "--ports":
                i += 1
                if i < args.count {
                    ports = args[i]
                } else {
                    ports = ""
                }
            case _ where arg.hasPrefix("--ports="):
                ports = String(arg.dropFirst("--ports=".count))
            case "--fork":
                i += 1
                if i >= args.count || args[i].isEmpty || args[i].hasPrefix("-") {
                    fputs("Error: --fork requires a service ID\n", stderr)
                    exit(1)
                }
                fork = args[i]
            case _ where arg.hasPrefix("--fork="):
                let val = String(arg.dropFirst("--fork=".count))
                if val.isEmpty {
                    fputs("Error: --fork requires a service ID\n", stderr)
                    exit(1)
                }
                fork = val
            case "--no-start":
                noStart = true
            case "--domains":
                i += 1
                if i >= args.count {
                    fputs("Error: --domains requires a value\n", stderr)
                    exit(1)
                }
                domains = args[i]
            case "--type":
                i += 1
                if i < args.count {
                    if args[i] == "session" || args[i] == "service" {
                        cloneType = args[i]
                    } else {
                        serviceType = args[i]
                    }
                }
            case "--bootstrap":
                i += 1
                if i < args.count { bootstrap = args[i] }
            case "--bootstrap-file":
                i += 1
                if i < args.count { bootstrapFile = args[i] }
            case "--env-file":
                i += 1
                if i < args.count { envFile = args[i] }
            case "--delete":
                i += 1
                if i < args.count { delete = args[i] }
            case "--restore":
                i += 1
                if i >= args.count || args[i].isEmpty || args[i].hasPrefix("-") {
                    fputs("Error: --restore requires a snapshot ID\n", stderr)
                    exit(1)
                }
                restore = args[i]
            case _ where arg.hasPrefix("--restore="):
                let val = String(arg.dropFirst("--restore=".count))
                if val.isEmpty {
                    fputs("Error: --restore requires a snapshot ID\n", stderr)
                    exit(1)
                }
                restore = val
            case "--clone":
                i += 1
                if i < args.count { clone = args[i] }
            case "--publish":
                i += 1
                if i < args.count { publish = args[i] }
            case "--source-type":
                i += 1
                if i < args.count { sourceType = args[i] }
            case "--visibility":
                i += 1
                if i < args.count { visibility = args[i] }
                // Check if next arg is the mode (not a flag)
                if i + 1 < args.count && !args[i + 1].hasPrefix("-") {
                    i += 1
                    visibilityMode = args[i]
                }
            case "--spawn":
                i += 1
                if i < args.count { spawn = args[i] }
            case "--grant":
                i += 1
                if i < args.count { grant = args[i] }
            case "--revoke":
                i += 1
                if i < args.count { revoke = args[i] }
            case "--trusted":
                i += 1
                if i < args.count { trusted = args[i] }
            case "--trusted-key":
                i += 1
                if i < args.count { trustedKey = args[i] }
            case "--transfer":
                i += 1
                if i < args.count { transfer = args[i] }
            case "--to-key":
                i += 1
                if i < args.count { toKey = args[i] }
            case "--owned":
                listFlag = true
                imageListFilter = "owned"
            case "--shared":
                listFlag = true
                imageListFilter = "shared"
            case "--public":
                listFlag = true
                imageListFilter = "public"
            case "--description":
                i += 1
                if i < args.count { imageDescription = args[i] }
            case "--source":
                i += 1
                if i < args.count { logsSource = args[i] }
            case "--lines":
                i += 1
                if i < args.count { logsLines = Int(args[i]) }
            case "--since":
                i += 1
                if i < args.count { logsSince = args[i] }
            case "--grep":
                i += 1
                if i < args.count { logsGrep = args[i] }
            case "--follow":
                logsFollow = true
            case "--cursor-file":
                i += 1
                if i < args.count { logsCursorFile = args[i] }
            case _ where arg.hasPrefix("--cursor-file="):
                logsCursorFile = String(arg.dropFirst("--cursor-file=".count))
            case "session", "service", "snapshot", "image", "key", "languages", "logs", "health", "version":
                command = arg
            case "service-env":
                command = "service-env"
                i += 1
                if i < args.count { serviceEnvAction = args[i] }
                i += 1
                if i < args.count { serviceEnvId = args[i] }
            default:
                if arg.hasPrefix("-") {
                    fputs("Error: Unknown option \(arg)\n", stderr)
                    exit(2)
                } else if command == nil && (arg == "session" || arg == "service" || arg == "snapshot" || arg == "image" || arg == "key" || arg == "service-env" || arg == "languages") {
                    command = arg
                } else if source == nil {
                    source = arg
                }
            }
            i += 1
        }
    }
}

/// Encode local file paths as API `input_files` entries (`[{"filename": ..., "content": ...}]`).
func encodeInputFiles(_ paths: [String], preservePaths: [String] = []) throws -> [[String: String]]? {
    guard !paths.isEmpty || !preservePaths.isEmpty else { return nil }
    var encoded: [[String: String]] = []
    for path in paths {
        let url = URL(fileURLWithPath: path)
        guard FileManager.default.fileExists(atPath: url.path) else {
            throw UnsandboxError.fileNotFound("File not found: \(path)")
        }
        let data = try Data(contentsOf: url)
        encoded.append([
            "filename": url.lastPathComponent,
            "content": data.base64EncodedString()
        ])
    }
    for path in preservePaths {
        let url = URL(fileURLWithPath: path)
        guard FileManager.default.fileExists(atPath: url.path) else {
            throw UnsandboxError.fileNotFound("File not found: \(path)")
        }
        let data = try Data(contentsOf: url)
        encoded.append([
            "filename": path,
            "content": data.base64EncodedString()
        ])
    }
    return encoded
}

/// Handle execute command
func handleExecuteCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    var language: String
    var code: String

    if let shell = args.shell {
        // Inline code mode
        guard let source = args.source else {
            fputs("Error: Code required with -s/--shell\n", stderr)
            exit(2)
        }
        language = shell
        code = source
    } else {
        // File mode
        guard let source = args.source else {
            fputs("Error: Source file required\n", stderr)
            exit(2)
        }

        // Detect language from filename
        guard let detected = detectLanguage(source) else {
            fputs("Error: Cannot detect language from '\(source)'\n", stderr)
            exit(2)
        }
        language = detected

        // Read source file
        let url = URL(fileURLWithPath: source)
        guard FileManager.default.fileExists(atPath: url.path) else {
            fputs("Error: File not found: \(source)\n", stderr)
            exit(1)
        }

        do {
            code = try String(contentsOf: url, encoding: .utf8)
        } catch {
            fputs("Error: Failed to read file: \(error)\n", stderr)
            exit(1)
        }
    }

    // Parse environment variables
    var envDict: [String: String]? = nil
    if !args.env.isEmpty {
        envDict = [:]
        for envVar in args.env {
            if let eqIndex = envVar.firstIndex(of: "=") {
                let key = String(envVar[..<eqIndex])
                let value = String(envVar[envVar.index(after: eqIndex)...])
                envDict?[key] = value
            }
        }
    }

    let inputFiles = try encodeInputFiles(args.files, preservePaths: args.filesPath)

    // Execute code
    let result = try executeCodeWithOptions(
        language: language,
        code: code,
        env: envDict,
        files: inputFiles,
        networkMode: args.networkMode,
        vcpu: args.vcpu,
        artifacts: args.artifacts || args.output != nil,
        os: args.os,
        publicKey: pk,
        secretKey: sk
    )

    // Output result
    let stdout = result["stdout"] as? String ?? ""
    let stderr_out = result["stderr"] as? String ?? ""
    let exitCode = (result["exit_code"] as? Int) ?? Int((result["exit_code"] as? Double) ?? 0)
    let executionTime = result["execution_time_ms"] as? Int ?? 0

    if !stdout.isEmpty {
        print(stdout, terminator: stdout.hasSuffix("\n") ? "" : "\n")
    }

    if !stderr_out.isEmpty {
        fputs(stderr_out, stderr)
        if !stderr_out.hasSuffix("\n") {
            fputs("\n", stderr)
        }
    }

    if args.artifacts || args.output != nil {
        saveArtifacts(result, outputDir: args.output ?? ".")
    }

    print("---")
    print("Exit code: \(exitCode)")
    print("Execution time: \(executionTime)ms")

    exit(clampExitCode(exitCode, status: result["status"] as? String))
}

/// Handle session command
func handleSessionCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    if args.listFlag {
        let sessions = try listSessions(publicKey: pk, secretKey: sk)
        print(formatListOutput(sessions, resourceType: "session"))
    } else if let attachId = args.attach {
        let session = try getSession(attachId, publicKey: pk, secretKey: sk)
        let sessionId = session["id"] as? String ?? session["session_id"] as? String ?? ""
        print("Session ID: \(sessionId)")
        print("Status: \(session["status"] as? String ?? "unknown")")
        print("WebSocket URL: \(API_BASE.replacingOccurrences(of: "https://", with: "wss://").replacingOccurrences(of: "http://", with: "ws://"))/sessions/\(attachId)/shell")
        print("\nUse a WebSocket client to connect interactively.")
    } else if let killId = args.kill {
        _ = try deleteSession(killId, publicKey: pk, secretKey: sk)
        print("Session \(killId) terminated")
    } else if let freezeId = args.freeze {
        _ = try freezeSession(freezeId, publicKey: pk, secretKey: sk)
        print("Session \(freezeId) frozen")
    } else if let unfreezeId = args.unfreeze {
        _ = try unfreezeSession(unfreezeId, publicKey: pk, secretKey: sk)
        print("Session \(unfreezeId) unfrozen")
    } else if let boostId = args.boost {
        _ = try boostSession(boostId, vcpu: args.vcpuExplicit ? args.vcpu : nil, publicKey: pk, secretKey: sk)
        print("Session \(boostId) boosted")
    } else if let unboostId = args.unboost {
        _ = try unboostSession(unboostId, publicKey: pk, secretKey: sk)
        print("Session \(unboostId) unboosted")
    } else if let snapshotId = args.snapshot {
        let snapId = try sessionSnapshot(snapshotId, name: args.snapshotName, ephemeral: args.hot, publicKey: pk, secretKey: sk)
        print("Snapshot created: \(snapId)")
    } else {
        // Create new session
        var multiplexer: String? = nil
        if args.tmux { multiplexer = "tmux" }
        else if args.screen { multiplexer = "screen" }

        let inputFiles = try encodeInputFiles(args.files, preservePaths: args.filesPath)
        let result = try createSession(
            networkMode: args.networkMode,
            shell: args.shell,
            multiplexer: multiplexer,
            vcpu: args.vcpu,
            os: args.os,
            audit: args.audit,
            inputFiles: inputFiles,
            publicKey: pk,
            secretKey: sk
        )

        let sessionId = result["session_id"] as? String ?? result["id"] as? String ?? ""
        print("Session created: \(sessionId)")
        print("WebSocket URL: \(API_BASE.replacingOccurrences(of: "https://", with: "wss://").replacingOccurrences(of: "http://", with: "ws://"))/sessions/\(sessionId)/shell")
    }
}

/// Handle service command
func handleServiceCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    if args.noStart && args.fork == nil {
        fputs("Error: --no-start applies to --fork\n", stderr)
        exit(2)
    }
    if let forkId = args.fork {
        let parsedPorts: [Int]? = try args.ports.map { try parseStrictPorts($0) }
        let result = try serviceFork(
            forkId,
            name: args.name,
            ports: parsedPorts,
            vcpu: args.vcpuExplicit ? args.vcpu : nil,
            networkMode: args.networkModeExplicit ? args.networkMode : nil,
            start: args.noStart ? false : nil,
            publicKey: pk,
            secretKey: sk
        )
        if args.jsonOutput {
            let jsonData = try JSONSerialization.data(withJSONObject: result)
            print(String(data: jsonData, encoding: .utf8) ?? "{}")
            return
        }
        let svc = (result["service"] as? [String: Any]) ?? result
        print("Service forked")
        if let sid = (svc["id"] as? String) ?? (svc["service_id"] as? String), !sid.isEmpty {
            print("Service ID: \(sid)")
        }
        if let fname = svc["name"] as? String, !fname.isEmpty {
            print("Name: \(fname)")
        }
        let from = (svc["forked_from"] as? String) ?? (result["forked_from"] as? String) ?? forkId
        print("Forked from: \(from)")
        if let st = (svc["state"] as? String) ?? (svc["status"] as? String), !st.isEmpty {
            print("State: \(st)")
        }
        if let url = svc["url"] as? String, !url.isEmpty {
            print("URL: \(url)")
        }
        if let ms = svc["fork_ms"] ?? result["fork_ms"], !(ms is NSNull) {
            print("Fork time: \(ms) ms")
        }
        return
    }
    if args.listFlag {
        let services = try listServices(publicKey: pk, secretKey: sk)
        print(formatListOutput(services, resourceType: "service"))
    } else if let infoId = args.info {
        let service = try getService(infoId, publicKey: pk, secretKey: sk)
        let jsonData = try JSONSerialization.data(withJSONObject: service, options: .prettyPrinted)
        print(String(data: jsonData, encoding: .utf8) ?? "{}")
    } else if let logsId = args.logs {
        let result = try getServiceLogs(logsId, allLogs: true, publicKey: pk, secretKey: sk)
        print(result["log"] as? String ?? "")
    } else if let tailId = args.tail {
        let result = try getServiceLogs(tailId, allLogs: false, publicKey: pk, secretKey: sk)
        print(result["log"] as? String ?? "")
    } else if let freezeId = args.freeze {
        _ = try freezeService(freezeId, publicKey: pk, secretKey: sk)
        print("Service \(freezeId) frozen")
    } else if let unfreezeId = args.unfreeze {
        _ = try unfreezeService(unfreezeId, publicKey: pk, secretKey: sk)
        print("Service \(unfreezeId) unfrozen")
    } else if let (uodId, uodEnabled) = args.setUnfreezeOnDemand {
        _ = try setUnfreezeOnDemand(uodId, enabled: uodEnabled, publicKey: pk, secretKey: sk)
        print("Service unfreeze_on_demand set to \(uodEnabled): \(uodId)")
    } else if let (sfpId, sfpEnabled) = args.setShowFreezePage {
        _ = try setShowFreezePage(sfpId, enabled: sfpEnabled, publicKey: pk, secretKey: sk)
        print("Service show_freeze_page set to \(sfpEnabled): \(sfpId)")
    } else if let destroyId = args.destroy {
        _ = try deleteService(destroyId, publicKey: pk, secretKey: sk)
        print("Service \(destroyId) destroyed")
    } else if let lockId = args.lock {
        _ = try lockService(lockId, publicKey: pk, secretKey: sk)
        print("Service \(lockId) locked")
    } else if let unlockId = args.unlock {
        _ = try unlockService(unlockId, publicKey: pk, secretKey: sk)
        print("Service \(unlockId) unlocked")
    } else if args.addDomain != nil || args.removeDomain != nil || args.setDomains != nil {
        let targetId: String
        let action: String
        let flagName: String
        if let id = args.addDomain {
            targetId = id
            action = "add"
            flagName = "--add-domain"
        } else if let id = args.removeDomain {
            targetId = id
            action = "remove"
            flagName = "--remove-domain"
        } else {
            targetId = args.setDomains!
            action = "custom_domains"
            flagName = "--set-domains"
        }
        guard let rawDomains = args.domains else {
            fputs("Error: --domains required with \(flagName)\n", stderr)
            exit(1)
        }
        let domainList = rawDomains
            .split(separator: ",", omittingEmptySubsequences: false)
            .map { String($0).trimmingCharacters(in: .whitespacesAndNewlines) }
            .filter { !$0.isEmpty }
        if (action == "add" || action == "remove") && domainList.isEmpty {
            fputs("Error: --domains must contain at least one domain with \(flagName)\n", stderr)
            exit(1)
        }
        let result = try updateServiceDomains(targetId, action: action, domains: domainList, publicKey: pk, secretKey: sk)
        let jsonData = try JSONSerialization.data(withJSONObject: result, options: .prettyPrinted)
        print(String(data: jsonData, encoding: .utf8) ?? "{}")
    } else if let resizeId = args.resize {
        _ = try updateService(resizeId, vcpu: args.vcpu, publicKey: pk, secretKey: sk)
        print("Service \(resizeId) resized to \(args.vcpu) vCPU(s)")
    } else if let redeployId = args.redeploy {
        var bootstrapContent: String? = nil
        if let bootstrapFile = args.bootstrapFile {
            bootstrapContent = try String(contentsOfFile: bootstrapFile, encoding: .utf8)
        }
        let inputFiles = try encodeInputFiles(args.files, preservePaths: args.filesPath)
        _ = try redeployService(redeployId, bootstrap: args.bootstrap, bootstrapContent: bootstrapContent, inputFiles: inputFiles, publicKey: pk, secretKey: sk)
        print("Service \(redeployId) redeployed")
    } else if let (serviceId, command) = args.execute {
        // executeInService polls our job_id until terminal
        let result = try executeInService(serviceId, command: command, publicKey: pk, secretKey: sk)
        let stdout = result["stdout"] as? String ?? ""
        let stderr_out = result["stderr"] as? String ?? ""
        if !stdout.isEmpty { print(stdout, terminator: "") }
        if !stderr_out.isEmpty { fputs(stderr_out, stderr) }
        if let status = result["status"] as? String,
           ["failed", "timeout", "cancelled"].contains(status) {
            fputs("Error: service execute job \(status)\n", stderr)
            exit(1)
        }
        let rc = (result["exit_code"] as? Int) ?? Int((result["exit_code"] as? Double) ?? 0)
        let svcExit = clampExitCode(rc, status: result["status"] as? String)
        if svcExit != 0 { exit(svcExit) }
    } else if let dumpId = args.dumpBootstrap {
        _ = try validatePathSegment(dumpId, name: "serviceId")
        fputs("Fetching bootstrap script from \(dumpId)...\n", stderr)
        let execResult = try executeInService(dumpId, command: "cat /tmp/bootstrap.sh", publicKey: pk, secretKey: sk)
        let nested = execResult["result"] as? [String: Any]
        let bootstrap = (execResult["stdout"] as? String) ?? (nested?["stdout"] as? String) ?? ""
        let status = (execResult["status"] as? String) ?? (nested?["status"] as? String)
        let exitRaw = execResult["exit_code"] ?? nested?["exit_code"]
        let exitCode: Int
        if let n = exitRaw as? Int {
            exitCode = n
        } else if let d = exitRaw as? Double {
            exitCode = Int(d)
        } else if let s = exitRaw as? String, let n = Int(s.trimmingCharacters(in: .whitespacesAndNewlines)) {
            exitCode = n
        } else {
            exitCode = 0
        }
        let failed = (status == "failed" || status == "timeout" || status == "cancelled")
        if !bootstrap.isEmpty && !failed && exitCode == 0 {
            if let dumpFile = args.dumpFile, !dumpFile.isEmpty {
                if writePrivateFile(dumpFile, bootstrap, mode: 0o700) {
                    print("Bootstrap saved to \(dumpFile)")
                } else {
                    let reason = isSymlinkPath(dumpFile) ? "refusing to follow symlink" : "write failed"
                    fputs("Error: Could not write to \(dumpFile): \(reason)\n", stderr)
                    exit(1)
                }
            } else {
                print(bootstrap, terminator: "")
            }
        } else {
            fputs("Error: Failed to fetch bootstrap (service not running or no bootstrap file)\n", stderr)
            exit(1)
        }
    } else if let snapshotId = args.snapshot {
        let snapId = try serviceSnapshot(snapshotId, name: args.snapshotName, hot: args.hot, publicKey: pk, secretKey: sk)
        print("Snapshot created: \(snapId)")
    } else if let name = args.name {
        // Create new service
        guard let portsStr = args.ports else {
            fputs("Error: --ports required when creating service\n", stderr)
            exit(2)
        }

        let ports = parsePorts(portsStr)

        var bootstrapContent: String? = nil
        if let bootstrapFile = args.bootstrapFile {
            bootstrapContent = try String(contentsOfFile: bootstrapFile, encoding: .utf8)
        } else if let bootstrap = args.bootstrap {
            bootstrapContent = bootstrap
        }

        var customDomains: [String]? = nil
        if let domains = args.domains {
            customDomains = domains.components(separatedBy: ",").map { $0.trimmingCharacters(in: .whitespaces) }
        }

        let inputFiles = try encodeInputFiles(args.files, preservePaths: args.filesPath)
        let result = try createService(
            name: name,
            ports: ports,
            bootstrap: bootstrapContent,
            networkMode: args.networkModeExplicit ? args.networkMode : "semitrusted",
            customDomains: customDomains,
            vcpu: args.vcpu,
            serviceType: args.serviceType,
            unfreezeOnDemand: args.unfreezeOnDemand,
            os: args.os,
            inputFiles: inputFiles,
            publicKey: pk,
            secretKey: sk
        )

        let serviceId = result["service_id"] as? String ?? result["id"] as? String ?? ""
        print("Service created: \(serviceId)")
        print("URL: https://\(name).on.unsandbox.com")
    } else {
        fputs("Error: No action specified for service command\n", stderr)
        exit(2)
    }
}

/// Handle service-env command
func handleServiceEnvCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    guard let action = args.serviceEnvAction, let serviceId = args.serviceEnvId else {
        fputs("Error: service-env requires action and service ID\n", stderr)
        exit(2)
    }

    switch action {
    case "status":
        let result = try getServiceEnv(serviceId, publicKey: pk, secretKey: sk)
        print("Has vault: \(result["has_vault"] as? Bool ?? false)")
        print("Variable count: \(result["count"] as? Int ?? 0)")
        if let updatedAt = result["updated_at"] as? String {
            print("Updated at: \(updatedAt)")
        }
    case "set":
        var envDict: [String: String]
        if let envFile = args.envFile {
            envDict = try parseEnvFile(envFile)
        } else {
            // Read from stdin
            fputs("Enter environment variables (KEY=VALUE), one per line. Ctrl+D to finish:\n", stderr)
            envDict = [:]
            while let line = readLine() {
                let trimmed = line.trimmingCharacters(in: .whitespaces)
                if !trimmed.isEmpty, let eqIndex = trimmed.firstIndex(of: "=") {
                    let key = String(trimmed[..<eqIndex]).trimmingCharacters(in: .whitespaces)
                    let value = String(trimmed[trimmed.index(after: eqIndex)...]).trimmingCharacters(in: .whitespaces)
                    envDict[key] = value
                }
            }
        }
        let result = try setServiceEnv(serviceId, envDict: envDict, publicKey: pk, secretKey: sk)
        print("Environment set: \(result["count"] as? Int ?? envDict.count) variables")
    case "export":
        let result = try exportServiceEnv(serviceId, publicKey: pk, secretKey: sk)
        print(result["env"] as? String ?? "")
    case "delete":
        _ = try deleteServiceEnv(serviceId, publicKey: pk, secretKey: sk)
        print("Environment vault deleted for service \(serviceId)")
    default:
        fputs("Error: Unknown service-env action: \(action)\n", stderr)
        exit(2)
    }
}

/// Handle snapshot command
func handleSnapshotCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    if args.listFlag {
        let snapshots = try listSnapshots(publicKey: pk, secretKey: sk)
        print(formatListOutput(snapshots, resourceType: "snapshot"))
    } else if let infoId = args.info {
        let snapshots = try listSnapshots(publicKey: pk, secretKey: sk)
        if let snapshot = snapshots.first(where: { ($0["id"] as? String) == infoId || ($0["snapshot_id"] as? String) == infoId }) {
            let jsonData = try JSONSerialization.data(withJSONObject: snapshot, options: .prettyPrinted)
            print(String(data: jsonData, encoding: .utf8) ?? "{}")
        } else {
            fputs("Error: Snapshot \(infoId) not found\n", stderr)
            exit(1)
        }
    } else if let deleteId = args.delete {
        _ = try deleteSnapshot(deleteId, publicKey: pk, secretKey: sk)
        print("Snapshot \(deleteId) deleted")
    } else if let lockId = args.lock {
        _ = try lockSnapshot(lockId, publicKey: pk, secretKey: sk)
        print("Snapshot \(lockId) locked")
    } else if let unlockId = args.unlock {
        _ = try unlockSnapshot(unlockId, publicKey: pk, secretKey: sk)
        print("Snapshot \(unlockId) unlocked")
    } else if let restoreId = args.restore {
        let result = try restoreSnapshot(restoreId, publicKey: pk, secretKey: sk)
        let jsonData = try JSONSerialization.data(withJSONObject: result, options: .prettyPrinted)
        print(String(data: jsonData, encoding: .utf8) ?? "{}")
    } else if let cloneId = args.clone {
        let cloneType = args.cloneType ?? "session"
        var ports: [Int]? = nil
        if let portsStr = args.ports {
            ports = parsePorts(portsStr)
        }

        let result = try cloneSnapshot(
            cloneId,
            cloneType: cloneType,
            name: args.name,
            shell: args.shell,
            ports: ports,
            publicKey: pk,
            secretKey: sk
        )

        if cloneType == "session" {
            print("Session created: \(result["session_id"] as? String ?? result["id"] as? String ?? "")")
        } else {
            print("Service created: \(result["service_id"] as? String ?? result["id"] as? String ?? "")")
        }
    } else {
        fputs("Error: No action specified for snapshot command\n", stderr)
        exit(2)
    }
}

/// Handle image command
func handleImageCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    if args.listFlag {
        let response = try listImages(filterType: args.imageListFilter, publicKey: pk, secretKey: sk)
        // Extract images array from response
        let images = response["images"] as? [[String: Any]] ?? []
        print(formatImageListOutput(images))
    } else if let infoId = args.info {
        let image = try getImage(infoId, publicKey: pk, secretKey: sk)
        let jsonData = try JSONSerialization.data(withJSONObject: image, options: .prettyPrinted)
        print(String(data: jsonData, encoding: .utf8) ?? "{}")
    } else if let deleteId = args.delete {
        _ = try deleteImage(deleteId, publicKey: pk, secretKey: sk)
        print("Image \(deleteId) deleted")
    } else if let lockId = args.lock {
        _ = try lockImage(lockId, publicKey: pk, secretKey: sk)
        print("Image \(lockId) locked")
    } else if let unlockId = args.unlock {
        _ = try unlockImage(unlockId, publicKey: pk, secretKey: sk)
        print("Image \(unlockId) unlocked")
    } else if let publishId = args.publish {
        guard let sourceType = args.sourceType else {
            fputs("Error: --source-type required for --publish\n", stderr)
            exit(2)
        }
        let result = try imagePublish(
            sourceType: sourceType,
            sourceId: publishId,
            name: args.name,
            description: args.imageDescription,
            publicKey: pk,
            secretKey: sk
        )
        let imageId = result["job_id"] as? String ?? result["id"] as? String ?? result["image_id"] as? String ?? ""
        print("Image published: \(imageId)")
    } else if let visId = args.visibility, let mode = args.visibilityMode {
        if mode != "private" && mode != "unlisted" && mode != "public" {
            fputs("Error: visibility must be private, unlisted, or public\n", stderr)
            exit(2)
        }
        _ = try setImageVisibility(visId, visibility: mode, publicKey: pk, secretKey: sk)
        print("Image \(visId) visibility set to \(mode)")
    } else if let spawnId = args.spawn {
        guard let name = args.name else {
            fputs("Error: --name required for --spawn\n", stderr)
            exit(2)
        }
        var ports: [Int]? = nil
        if let portsStr = args.ports {
            ports = parsePorts(portsStr)
        }
        let result = try spawnFromImage(
            spawnId,
            name: name,
            ports: ports,
            publicKey: pk,
            secretKey: sk
        )
        let serviceId = result["service_id"] as? String ?? result["id"] as? String ?? ""
        print("Service spawned: \(serviceId)")
    } else if let cloneId = args.clone {
        let result = try cloneImage(cloneId, name: args.name, description: args.imageDescription, publicKey: pk, secretKey: sk)
        let imageId = result["image_id"] as? String ?? result["id"] as? String ?? ""
        print("Image cloned: \(imageId)")
    } else if let grantId = args.grant {
        guard let trustedKey = args.trustedKey else {
            fputs("Error: --trusted-key required for --grant\n", stderr)
            exit(2)
        }
        _ = try grantImageAccess(grantId, trustedApiKey: trustedKey, publicKey: pk, secretKey: sk)
        print("Access granted to \(trustedKey)")
    } else if let revokeId = args.revoke {
        guard let trustedKey = args.trustedKey else {
            fputs("Error: --trusted-key required for --revoke\n", stderr)
            exit(2)
        }
        _ = try revokeImageAccess(revokeId, trustedApiKey: trustedKey, publicKey: pk, secretKey: sk)
        print("Access revoked from \(trustedKey)")
    } else if let trustedId = args.trusted {
        let result = try listImageTrusted(trustedId, publicKey: pk, secretKey: sk)
        let jsonData = try JSONSerialization.data(withJSONObject: result, options: .prettyPrinted)
        print(String(data: jsonData, encoding: .utf8) ?? "{}")
    } else if let transferId = args.transfer {
        guard let toKey = args.toKey else {
            fputs("Error: --to-key required for --transfer\n", stderr)
            exit(2)
        }
        _ = try transferImage(transferId, toApiKey: toKey, publicKey: pk, secretKey: sk)
        print("Image transferred to \(toKey)")
    } else {
        fputs("Error: No action specified for image command\n", stderr)
        exit(2)
    }
}

/// Handle logs command
func handleLogsCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    var o = PaasLogsOptions()
    o.source = args.logsSource ?? "all"
    if let n = args.logsLines { o.lines = min(max(n, 1), 10000) }
    o.since = args.logsSince
    o.grep = args.logsGrep
    o.follow = args.logsFollow
    o.json = args.jsonOutput
    o.cursorFile = args.logsCursorFile
    exit(runPaasLogs(o, pk, sk))
}

// MARK: - un paas logs (portal /logs/{source}, partner log access)

struct PaasLogsOptions {
    var source = "all"
    var lines = 100
    var since: String? = nil
    var grep: String? = nil
    var level: String? = nil
    var follow = false
    var json = false
    var publicKey: String? = nil
    var secretKey: String? = nil
    var account: Int? = nil
    var cursorFile: String? = nil
    var help = false
}

func parsePaasLogsArgs(_ a: [String]) -> PaasLogsOptions {
    var o = PaasLogsOptions()
    var i = 0
    func next() -> String? { if i + 1 < a.count { i += 1; return a[i] }; return nil }
    while i < a.count {
        switch a[i] {
        case "-p": if let v = next() { o.publicKey = v }
        case "-k": if let v = next() { o.secretKey = v }
        case "--account":
            guard let raw = next() else {
                fputs("Error: --account requires a non-negative integer\n", stderr)
                exit(1)
            }
            guard !raw.isEmpty, raw.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let n = Int(raw), n >= 0 else {
                fputs("Error: invalid --account '\(raw)' (expected non-negative integer)\n", stderr)
                exit(1)
            }
            o.account = n
        case "--source": if let v = next() { o.source = v }
        case "--all": o.source = "all"
        case "--api": o.source = "api"
        case "--portal": o.source = "portal"
        case "--pool": if let v = next() { o.source = "pool/\(v)" }
        case "--lines", "-n": if let v = next() { o.lines = min(max(Int(v) ?? 1, 1), 10000) }
        case "--since": if let v = next() { o.since = v }
        case "--grep": if let v = next() { o.grep = v }
        case "--level", "-l": if let v = next() { o.level = v }
        case "--follow", "-f": o.follow = true
        case "--json": o.json = true
        case "--cursor-file": if let v = next() { o.cursorFile = v }
        case "-h", "--help": o.help = true
        default:
            if a[i].hasPrefix("--account=") {
                let raw = String(a[i].dropFirst("--account=".count))
                guard !raw.isEmpty, raw.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let n = Int(raw), n >= 0 else {
                    fputs("Error: invalid --account '\(raw)' (expected non-negative integer)\n", stderr)
                    exit(1)
                }
                o.account = n
            } else if a[i].hasPrefix("--cursor-file=") {
                o.cursorFile = String(a[i].dropFirst("--cursor-file=".count))
            }
        }
        i += 1
    }
    return o
}

func printPaasLogsHelp() {
    fputs("""
    Usage: un paas logs [options]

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

    """, stderr)
}

/// A non-empty --cursor-file wins and never consults HOME; nil/empty falls
/// back to the default ~/.unsandbox/paas_log_cursor.
func paasLogCursorPath(_ cursorFile: String? = nil) -> String? {
    if let c = cursorFile, !c.isEmpty { return c }
    guard let home = ProcessInfo.processInfo.environment["HOME"], !home.isEmpty else { return nil }
    return "\(home)/.unsandbox/paas_log_cursor"
}

/// Seconds since the last successful fetch ("42s", minimum 5s), or nil
func readPaasLogCursor(_ cursorFile: String? = nil) -> String? {
    guard let p = paasLogCursorPath(cursorFile), let txt = readPrivateFile(p),
          let ts = Int(txt.trimmingCharacters(in: .whitespacesAndNewlines)), ts > 0 else { return nil }
    return "\(max(Int(Date().timeIntervalSince1970) - ts, 5))s"
}

func writePaasLogCursor(_ cursorFile: String? = nil) {
    guard let p = paasLogCursorPath(cursorFile) else { return }
    if cursorFile?.isEmpty ?? true {
        // Default path only: create/chmod ~/.unsandbox as 0700. A custom
        // --cursor-file never consults HOME or touches its parent directory.
        guard let home = ProcessInfo.processInfo.environment["HOME"], !home.isEmpty else { return }
        let dir = "\(home)/.unsandbox"
        try? FileManager.default.createDirectory(atPath: dir, withIntermediateDirectories: true, attributes: [.posixPermissions: 0o700])
        _ = chmod(dir, 0o700)
    }
    // Random O_EXCL|O_NOFOLLOW 0600 temp + atomic rename; symlinks refused.
    _ = writePrivateFile(p, "\(Int(Date().timeIntervalSince1970))\n")
}

func paasLogsPrintTagged(_ source: String, _ line: String) {
    print("\u{001B}[36m" + source.padding(toLength: max(12, source.count), withPad: " ", startingAt: 0) + "\u{001B}[0m " + line)
    fflush(stdout)
}

func runPaasLogs(_ o: PaasLogsOptions, _ pk: String, _ sk: String) -> Int32 {
    if o.follow { return streamPaasLogs(o, pk, sk) }
    let path: String
    do {
        path = try buildLogsPath(o.source, stream: false)
    } catch {
        fputs("Error: \(error)\n", stderr)
        return 2
    }
    let since = o.since ?? readPaasLogCursor(o.cursorFile) ?? "5m"
    let (status, data, netError) = portalGet(path: path, query: paasLogsQuery(lines: o.lines, since: since, grep: o.grep, level: o.level), publicKey: pk, secretKey: sk)
    if let netError = netError {
        fputs("Error: Network error fetching logs: \(netError)\n", stderr)
        return 1
    }
    let json = (data.flatMap { try? JSONSerialization.jsonObject(with: $0) }) as? [String: Any]
    if status != 200 {
        var msg = "Error: HTTP \(status)"
        if let e = json?["error"] as? String { msg += " \u{2014} \(e)" }
        fputs(msg + "\n", stderr)
        return 1
    }
    writePaasLogCursor(o.cursorFile)
    if o.json {
        print(String(data: data ?? Data(), encoding: .utf8) ?? "")
        return 0
    }
    guard let result = json, let lines = result["lines"] as? [Any] else {
        fputs("Error: Invalid response format\n", stderr)
        return 1
    }
    for entry in lines {
        if let s = entry as? String {
            print(s)
        } else if let d = entry as? [String: Any], let line = d["line"] as? String {
            if let src = d["source"] as? String { paasLogsPrintTagged(src, line) } else { print(line) }
        }
    }
    fflush(stdout)
    return 0
}

/// Incremental SSE reader: prints each `data: {"source","line"}` event as it arrives
final class PaasSSEDelegate: NSObject, URLSessionDataDelegate {
    var status = 0
    var error: String?
    var lastRecv: Date?
    private var buf = Data()
    let done = DispatchSemaphore(value: 0)

    func urlSession(_ session: URLSession, dataTask: URLSessionDataTask, didReceive response: URLResponse, completionHandler: @escaping (URLSession.ResponseDisposition) -> Void) {
        status = (response as? HTTPURLResponse)?.statusCode ?? 0
        completionHandler(.allow)
    }

    func urlSession(_ session: URLSession, dataTask: URLSessionDataTask, didReceive data: Data) {
        guard status == 200 else { return }
        buf.append(data)
        let sep = Data("\n\n".utf8)
        while let r = buf.range(of: sep) {
            let event = String(data: buf.subdata(in: buf.startIndex..<r.lowerBound), encoding: .utf8) ?? ""
            buf.removeSubrange(buf.startIndex..<r.upperBound)
            for line in event.split(separator: "\n", omittingEmptySubsequences: false) where line.hasPrefix("data: ") {
                let payload = String(line.dropFirst(6))
                if payload == ":keepalive" { continue }
                lastRecv = Date()
                if let d = (try? JSONSerialization.jsonObject(with: Data(payload.utf8))) as? [String: Any] {
                    if let line = d["line"] as? String {
                        if let src = d["source"] as? String { paasLogsPrintTagged(src, line) } else { print(line); fflush(stdout) }
                    }
                } else {
                    print(payload); fflush(stdout)
                }
            }
        }
    }

    /// Never follow redirects: HMAC headers must not leak to another host.
    func urlSession(_ session: URLSession, task: URLSessionTask,
                    willPerformHTTPRedirection response: HTTPURLResponse,
                    newRequest request: URLRequest,
                    completionHandler: @escaping (URLRequest?) -> Void) {
        completionHandler(nil)
    }

    func urlSession(_ session: URLSession, task: URLSessionTask, didCompleteWithError error: Error?) {
        if let error = error { self.error = error.localizedDescription }
        done.signal()
    }
}

func streamPaasLogs(_ o: PaasLogsOptions, _ pk: String, _ sk: String) -> Int32 {
    let path: String
    do {
        path = try buildLogsPath(o.source, stream: true)
    } catch {
        fputs("Error: \(error)\n", stderr)
        return 2
    }
    fputs("Streaming \(o.source) logs... (Ctrl+C to stop)\n", stderr)
    var delay: UInt32 = 2
    var lastRecv: Date? = nil
    var reconnect = false
    while true {
        var since: String? = nil
        if reconnect, let last = lastRecv {
            since = "\(max(Int(Date().timeIntervalSince(last)) + 5, 10))s"
        }
        guard let url = URL(string: "\(PORTAL_BASE)\(path)\(paasLogsQuery(lines: nil, since: since, grep: o.grep, level: o.level))") else { return 1 }
        var request = URLRequest(url: url)
        request.httpMethod = "GET"
        request.timeoutInterval = 120
        request.setValue("text/event-stream", forHTTPHeaderField: "Accept")
        // Fresh HMAC headers each connection (timestamps expire)
        let timestamp = Int(Date().timeIntervalSince1970)
        request.setValue("Bearer \(pk)", forHTTPHeaderField: "Authorization")
        request.setValue("\(timestamp)", forHTTPHeaderField: "X-Timestamp")
        request.setValue(signRequest(secretKey: sk, timestamp: timestamp, method: "GET", path: path, body: nil), forHTTPHeaderField: "X-Signature")
        let delegate = PaasSSEDelegate()
        delegate.lastRecv = lastRecv
        let session = URLSession(configuration: .default, delegate: delegate, delegateQueue: nil)
        let started = Date()
        session.dataTask(with: request).resume()
        delegate.done.wait()
        session.finishTasksAndInvalidate()
        lastRecv = delegate.lastRecv
        if Date().timeIntervalSince(started) > 30 { delay = 2 }
        if delegate.status == 401 || delegate.status == 403 {
            fputs("Error: HTTP \(delegate.status) (auth failed)\n", stderr)
            return 1
        }
        if delegate.status == 200 || delegate.status >= 500 || delegate.status == 0 {
            // Dropped, ended, or transient: silent reconnect with backoff
            sleep(delay)
            delay = min(delay * 2, 30)
            reconnect = true
            continue
        }
        fputs("Error: HTTP \(delegate.status)\n", stderr)
        return 1
    }
}

/// Handle health command
func handleHealthCommand() throws {
    let result = try healthCheck()
    if result["status"] as? String == "healthy" || result["ok"] as? Bool == true {
        print("\u{001B}[32mAPI is healthy\u{001B}[0m")
    } else {
        print("\u{001B}[31mAPI may be unhealthy\u{001B}[0m")
    }
    let jsonData = try JSONSerialization.data(withJSONObject: result, options: .prettyPrinted)
    print(String(data: jsonData, encoding: .utf8) ?? "{}")
}

/// Handle version command
func handleVersionCommand() {
    let info = getVersion()
    print("un.swift version \(info["version"] ?? "unknown")")
    print("API: \(info["api"] ?? "unknown")")
    print("Portal: \(info["portal"] ?? "unknown")")
}

/// Format image list output
func formatImageListOutput(_ images: [[String: Any]]) -> String {
    if images.isEmpty {
        return "No images found."
    }

    var lines: [String] = []
    let headerCols = [
        "ID".padding(toLength: 38, withPad: " ", startingAt: 0),
        "NAME".padding(toLength: 20, withPad: " ", startingAt: 0),
        "VISIBILITY".padding(toLength: 10, withPad: " ", startingAt: 0),
        "SOURCE".padding(toLength: 10, withPad: " ", startingAt: 0),
        "CREATED"
    ]
    lines.append(headerCols.joined(separator: "  "))

    for image in images {
        let id = String((image["image_id"] as? String ?? image["id"] as? String ?? "-").prefix(38))
        let name = String((image["name"] as? String ?? "-").prefix(20))
        let visibility = String((image["visibility"] as? String ?? "private").prefix(10))
        let sourceType = String((image["source_type"] as? String ?? "-").prefix(10))
        let createdAt = String((image["created_at"] as? String ?? "-").prefix(19))
        let rowCols = [
            id.padding(toLength: 38, withPad: " ", startingAt: 0),
            name.padding(toLength: 20, withPad: " ", startingAt: 0),
            visibility.padding(toLength: 10, withPad: " ", startingAt: 0),
            sourceType.padding(toLength: 10, withPad: " ", startingAt: 0),
            createdAt
        ]
        lines.append(rowCols.joined(separator: "  "))
    }

    return lines.joined(separator: "\n")
}

// MARK: - Key Secret Rotation (un key --rotate) - see CLI_SPEC.md

/// The accounts.csv the credentials came from, or nil (flags / env vars).
/// Mirrors resolveCredentials' tiers.
func credentialsCSVPath(_ args: CLIArgs) -> URL? {
    if let pk = args.publicKey, let sk = args.secretKey, !pk.isEmpty, !sk.isEmpty { return nil }
    let env = ProcessInfo.processInfo.environment
    if args.accountIndex == nil,
       let envPk = env["UNSANDBOX_PUBLIC_KEY"], let envSk = env["UNSANDBOX_SECRET_KEY"],
       !envPk.isEmpty, !envSk.isEmpty {
        return nil
    }
    let idx = args.accountIndex ?? (Int(env["UNSANDBOX_ACCOUNT"] ?? "0") ?? 0)
    if let homeCSV = getUnsandboxDir()?.appendingPathComponent("accounts.csv"),
       loadCredentialsFromCSV(homeCSV, accountIndex: idx) != nil { return homeCSV }
    let localCSV = URL(fileURLWithPath: FileManager.default.currentDirectoryPath).appendingPathComponent("accounts.csv")
    if loadCredentialsFromCSV(localCSV, accountIndex: idx) != nil { return localCSV }
    return nil
}

/// Generate 128 bits of random hex for unpredictable temp filenames.
func randomHex128() -> String {
    let a = UInt64.random(in: UInt64.min...UInt64.max)
    let b = UInt64.random(in: UInt64.min...UInt64.max)
    let sa = String(a, radix: 16)
    let sb = String(b, radix: 16)
    let pa = String(repeating: "0", count: max(0, 16 - sa.count)) + sa
    let pb = String(repeating: "0", count: max(0, 16 - sb.count)) + sb
    return pa + pb
}

/// Return true if path is a symbolic link (does not follow the link).
func isSymlinkPath(_ path: String) -> Bool {
    guard let attrs = try? FileManager.default.attributesOfItem(atPath: path),
          let fileType = attrs[.type] as? FileAttributeType else {
        return false
    }
    return fileType == .typeSymbolicLink
}

/// Read a private file (accounts.csv, languages.json, .challenge, log cursor)
/// with O_RDONLY | O_NOFOLLOW and an fstat regular-file check, so a symlink
/// (or FIFO / device) planted at path is refused. nil on any failure.
func readPrivateFile(_ path: String, maxBytes: Int = 1 << 20) -> String? {
    let fd = open(path, O_RDONLY | O_NOFOLLOW)
    if fd < 0 { return nil }
    defer { close(fd) }
    var st = stat()
    if fstat(fd, &st) != 0 || (st.st_mode & S_IFMT) != S_IFREG { return nil }
    var bytes = [UInt8]()
    var buf = [UInt8](repeating: 0, count: 65536)
    while true {
        let n = buf.withUnsafeMutableBytes { read(fd, $0.baseAddress, $0.count) }
        if n < 0 { return nil }
        if n == 0 { break }
        bytes.append(contentsOf: buf[0..<n])
        if bytes.count > maxBytes { return nil }
    }
    return String(decoding: bytes, as: UTF8.self)
}

/// Atomically write data to path with the given mode (default 0600) using a random
/// temp file opened with O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW, refusing symlinks.
func writePrivateFile(_ path: String, _ text: String, mode: mode_t = 0o600) -> Bool {
    return writePrivateBytes(path, Array(text.utf8), mode: mode)
}

/// Byte-level variant of writePrivateFile (same temp-file + O_EXCL | O_NOFOLLOW + rename).
func writePrivateBytes(_ path: String, _ bytes: [UInt8], mode: mode_t = 0o600) -> Bool {
    if isSymlinkPath(path) {
        return false
    }
    let targetURL = URL(fileURLWithPath: path)
    let tmp = targetURL.deletingLastPathComponent()
        .appendingPathComponent(".\(targetURL.lastPathComponent).\(randomHex128()).tmp").path
    let fd = open(tmp, O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW, mode)
    if fd < 0 { return false }
    fchmod(fd, mode)
    var totalWritten = 0
    var writeOK = true
    bytes.withUnsafeBufferPointer { buf in
        guard let base = buf.baseAddress else { return }
        while totalWritten < bytes.count {
            let n = write(fd, base.advanced(by: totalWritten), bytes.count - totalWritten)
            if n <= 0 {
                writeOK = false
                break
            }
            totalWritten += n
        }
    }
    let closed = close(fd)
    if !writeOK || closed != 0 || rename(tmp, path) != 0 {
        unlink(tmp)
        return false
    }
    return true
}

/// Validate an artifact filename returned by the API as a strict basename.
/// Rejects empty, > 255 bytes, ".", "..", any "..", "/", "\\", leading "-",
/// and NUL / control bytes (< 0x20 or 0x7F). Returns nil if safe, else the reason.
func artifactFilenameProblem(_ name: String) -> String? {
    let bytes = Array(name.utf8)
    if bytes.isEmpty { return "empty filename" }
    if bytes.count > 255 { return "filename longer than 255 bytes" }
    if name == "." || name == ".." || name.contains("..") { return "dot path component" }
    if name.contains("/") || name.contains("\\") { return "path separator" }
    if name.hasPrefix("-") { return "leading '-'" }
    for b in bytes where b < 0x20 || b == 0x7F {
        return "control byte"
    }
    return nil
}

/// Save artifacts from an execute response into outputDir (created 0700 if missing).
/// Each artifact is {filename, content_base64} (or {filename, content} base64).
/// Unsafe filenames, symlinked destinations and undecodable content are skipped
/// with a warning on stderr. Files are written 0600 via temp file + rename.
func saveArtifacts(_ result: [String: Any], outputDir: String) {
    guard let artifacts = result["artifacts"] as? [[String: Any]], !artifacts.isEmpty else {
        return
    }
    let dir = outputDir.isEmpty ? "." : outputDir
    let fm = FileManager.default
    if isSymlinkPath(dir) {
        fputs("Error: refusing to write artifacts: output directory '\(dir)' is a symlink\n", stderr)
        return
    }
    var isDir: ObjCBool = false
    if fm.fileExists(atPath: dir, isDirectory: &isDir) {
        if !isDir.boolValue {
            fputs("Error: refusing to write artifacts: '\(dir)' is not a directory\n", stderr)
            return
        }
    } else {
        do {
            try fm.createDirectory(atPath: dir, withIntermediateDirectories: true,
                                   attributes: [.posixPermissions: 0o700])
        } catch {
            fputs("Error: cannot create output directory '\(dir)': \(error)\n", stderr)
            return
        }
    }
    for artifact in artifacts {
        let name = artifact["filename"] as? String ?? ""
        if let problem = artifactFilenameProblem(name) {
            fputs("Warning: skipping artifact with unsafe filename \(name.debugDescription): \(problem)\n", stderr)
            continue
        }
        guard let encoded = (artifact["content_base64"] as? String) ?? (artifact["content"] as? String),
              let data = Data(base64Encoded: encoded, options: .ignoreUnknownCharacters) else {
            fputs("Warning: skipping artifact '\(name)': missing or invalid base64 content\n", stderr)
            continue
        }
        let dest = URL(fileURLWithPath: dir).appendingPathComponent(name).path
        if isSymlinkPath(dest) {
            fputs("Warning: skipping artifact '\(name)': destination is a symlink\n", stderr)
            continue
        }
        if writePrivateBytes(dest, [UInt8](data)) {
            fputs("Saved artifact: \(dest)\n", stderr)
        } else {
            fputs("Warning: failed to write artifact '\(name)' to \(dest)\n", stderr)
        }
    }
}

/// Replace the secret (2nd field) on the line whose 1st field equals publicKey.
/// Every other line, field, comment and the order stay as they are.
/// Temp file (0600) in the same directory, then rename.
func rewriteAccountsCSV(_ path: URL, publicKey: String, newSecret: String) -> Bool {
    guard let content = readPrivateFile(path.path) else { return false }
    var lines = content.components(separatedBy: "\n")
    var changed = false
    for i in lines.indices {
        let trimmed = lines[i].trimmingCharacters(in: .whitespaces)
        if trimmed.isEmpty || trimmed.hasPrefix("#") { continue }
        var fields = lines[i].components(separatedBy: ",")
        if fields.count >= 2 && fields[0].trimmingCharacters(in: .whitespaces) == publicKey {
            fields[1] = newSecret
            lines[i] = fields.joined(separator: ",")
            changed = true
            break
        }
    }
    if !changed { return false }
    return writePrivateFile(path.path, lines.joined(separator: "\n"))
}

/// POST /keys/self/rotate-secret, body {}, fresh signature each call.
func rotateSecretPost(_ pk: String, _ sk: String, otp: String? = nil, challenge: String? = nil) throws -> (Int, [String: Any]) {
    let path = "/keys/self/rotate-secret"
    let body = "{}"
    var request = URLRequest(url: try buildAPIURL(path: path))
    request.httpMethod = "POST"
    request.timeoutInterval = 120
    let timestamp = Int(Date().timeIntervalSince1970)
    request.setValue("Bearer \(pk)", forHTTPHeaderField: "Authorization")
    request.setValue("\(timestamp)", forHTTPHeaderField: "X-Timestamp")
    request.setValue(signRequest(secretKey: sk, timestamp: timestamp, method: "POST", path: path, body: body),
                     forHTTPHeaderField: "X-Signature")
    request.setValue("application/json", forHTTPHeaderField: "Content-Type")
    if let otp = otp {
        request.setValue(otp, forHTTPHeaderField: "X-Sudo-OTP")
        request.setValue(challenge ?? "", forHTTPHeaderField: "X-Sudo-Challenge")
    }
    request.httpBody = body.data(using: .utf8)

    var status = 0
    var json: [String: Any] = [:]
    var requestError: Error?
    let semaphore = DispatchSemaphore(value: 0)
    let task = UN_SESSION.dataTask(with: request) { data, response, error in
        defer { semaphore.signal() }
        if let error = error {
            requestError = UnsandboxError.networkError(error.localizedDescription)
            return
        }
        status = (response as? HTTPURLResponse)?.statusCode ?? 0
        if let data = data, let obj = try? JSONSerialization.jsonObject(with: data) as? [String: Any] {
            json = obj
        }
    }
    task.resume()
    semaphore.wait()
    if let error = requestError { throw error }
    return (status, json)
}

/// un key --rotate [--otp CODE]
func handleKeyRotate(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    guard let dir = getUnsandboxDir() else {
        fputs("Error: HOME is not set; cannot store our rotation challenge\n", stderr)
        exit(2)
    }
    let prefix = sha256Digest(Array(pk.utf8)).prefix(8).map { String(format: "%02x", $0) }.joined()
    let challengeFile = dir.appendingPathComponent("rotate-\(prefix).challenge").path

    var (status, json): (Int, [String: Any])
    if let otpArg = args.otp {
        guard let saved = readPrivateFile(challengeFile) else {
            fputs("Error: no rotation in progress; run: un key --rotate\n", stderr)
            exit(2)
        }
        let challenge = saved.trimmingCharacters(in: .whitespacesAndNewlines)
        (status, json) = try rotateSecretPost(pk, sk, otp: otpArg.trimmingCharacters(in: .whitespacesAndNewlines), challenge: challenge)
        // Keep the challenge on 400/401/403/429/5xx so the user can retry; only
        // drop it on success or when the server says it is gone (404/410).
        if (200..<300).contains(status) || status == 404 || status == 410 {
            unlink(challengeFile)
        }
    } else {
        (status, json) = try rotateSecretPost(pk, sk)
        if status == 428 {
            let challenge = json["challenge_id"] as? String ?? ""
            if isatty(STDIN_FILENO) != 0 {
                fputs("One-time code emailed to the key owner.\n", stderr)
                fputs("Code: ", stderr)
                fflush(stderr)
                let otp = (readLine() ?? "").trimmingCharacters(in: .whitespacesAndNewlines)
                if otp.isEmpty {
                    fputs("Error: cancelled\n", stderr)
                    exit(1)
                }
                (status, json) = try rotateSecretPost(pk, sk, otp: otp, challenge: challenge)
            } else {
                if !writePrivateFile(challengeFile, challenge) {
                    fputs("Error: cannot save challenge to \(challengeFile)\n", stderr)
                    exit(1)
                }
                print("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
                return
            }
        }
    }

    if status != 200 {
        let error = json["error"] as? String
        if status == 403 && error == "email_required" {
            fputs("Error: this key has no email; add one or use POST /keys/recover\n", stderr)
            exit(3)
        }
        if status == 401 {
            fputs("Error: authentication failed\n", stderr)
            exit(3)
        }
        let message = (json["message"] as? String) ?? error ?? "HTTP \(status)"
        fputs("Error: \(message)\n", stderr)
        exit(4)
    }
    guard let newSecret = json["secret"] as? String, !newSecret.isEmpty else {
        fputs("Error: API returned no secret\n", stderr)
        exit(4)
    }

    if let csv = credentialsCSVPath(args), rewriteAccountsCSV(csv, publicKey: pk, newSecret: newSecret) {
        print("Secret rotated. Updated \(csv.path) (public key \(pk)).")
    } else {
        print("New secret (shown once, store it now): \(newSecret)")
        print("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")
    }
}

/// Strict browser-launch check: http(s) scheme, non-empty host, no userinfo,
/// and no whitespace or control characters anywhere in the URL.
func isSafeBrowserURL(_ url: String) -> Bool {
    for scalar in url.unicodeScalars where scalar.value <= 0x20 || scalar.value == 0x7f {
        return false
    }
    let rest: Substring
    if url.hasPrefix("https://") {
        rest = url.dropFirst(8)
    } else if url.hasPrefix("http://") {
        rest = url.dropFirst(7)
    } else {
        return false
    }
    let authority = rest.prefix(while: { $0 != "/" && $0 != "?" && $0 != "#" })
    if authority.contains("@") { return false }
    let host: Substring
    if let colon = authority.lastIndex(of: ":") {
        host = authority[authority.startIndex..<colon]
    } else {
        host = authority
    }
    return !host.isEmpty
}

/// un key --buy-credit: open our portal's buy credit page.
func handleKeyBuyCredit(_ pk: String) {
    let url = "\(PORTAL_BASE)/buy-credit?key=\(paasQueryEncode(pk))"
    guard isSafeBrowserURL(url) else {
        fputs("Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)\n", stderr)
        exit(1)
    }
    print("Opening buy credit page in browser...")
    print("If browser doesn't open, visit: \(url)")
    let proc = Process()
    proc.executableURL = URL(fileURLWithPath: "/usr/bin/env")
    #if os(macOS)
    proc.arguments = ["open", url]
    #else
    proc.arguments = ["xdg-open", url]
    #endif
    proc.standardOutput = FileHandle.nullDevice
    proc.standardError = FileHandle.nullDevice
    try? proc.run()
}

/// Handle key command: display per CLI_SPEC.md "`un key` output".
/// The payload carries no public key: print the one we signed with.
func handleKeyCommand(_ pk: String, _ sk: String) throws {
    var result: [String: Any] = [:]
    var state = "invalid"
    var reason = "unauthorized"
    do {
        result = try validateKeys(publicKey: pk, secretKey: sk)
        if let st = result["status"] as? String {
            state = st
        } else {
            state = (result["valid"] as? Bool ?? false) ? "active" : "invalid"
        }
        reason = "status \(state)"
    } catch UnsandboxError.apiError(let code, let body, let retryAfter) {
        let json = (try? JSONSerialization.jsonObject(with: Data(body.utf8))) as? [String: Any]
        if code == 401 {
            reason = json?["error"] as? String ?? "unauthorized"
            switch reason {
            case ":expired", "expired": state = "expired"
            case ":suspended", "suspended": state = "suspended"
            default: state = "invalid"
            }
        } else {
            let err = UnsandboxError.apiError(code, body, retryAfter: retryAfter)
            if code == 402 || code == 429 || err.isCreditRequired {
                fputs(err.formatHint + "\n", stderr)
            } else {
                let msg = json?["message"] as? String ?? json?["error"] as? String ?? body
                fputs("Error: HTTP \(code) \(msg)\n", stderr)
            }
            exit(4)
        }
    } catch {
        fputs("Error: \(error)\n", stderr)
        exit(1)
    }

    switch state {
    case "active":
        break
    case "expired":
        print("Expired")
        print("Public Key: \(pk)")
        print("To buy credit: Visit \(PORTAL_BASE)/buy-credit?key=\(pk)")
        exit(3)
    case "suspended":
        print("Suspended")
        print("Public Key: \(pk)")
        exit(3)
    default:
        print("Invalid")
        print("Public Key: \(pk)")
        print("Reason: \(reason)")
        exit(3)
    }

    // Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
    // (-1 free, 0 demo, other credit). Tier itself is never printed.
    var billing = "N/A"
    if let b = result["billing"] as? String, !b.isEmpty {
        billing = b
    } else if let t = result["tier"] as? NSNumber {
        let tv = t.int64Value
        billing = tv == -1 ? "free" : (tv == 0 ? "demo" : "credit")
    }
    var concurrency = "N/A"
    if let c = result["concurrency"] as? NSNumber { concurrency = "\(c.int64Value)" }
    let creditUsd: String? = billing == "credit" ? result["credit_balance_usd"] as? String : nil
    let status = result["status"] as? String ?? "N/A"
    var expires = "N/A"
    var remaining = "N/A"
    if let vt = result["valid_through"] as? NSNumber {
        let secs = vt.int64Value / 1000
        let fmt = DateFormatter()
        fmt.locale = Locale(identifier: "en_US_POSIX")
        fmt.timeZone = TimeZone(identifier: "UTC")
        fmt.dateFormat = "yyyy-MM-dd'T'HH:mm:ss'Z'"
        expires = fmt.string(from: Date(timeIntervalSince1970: TimeInterval(secs)))
        let left = secs - Int64(Date().timeIntervalSince1970)
        remaining = left <= 0 ? "expired" : "\(left / 86400)d \(left % 86400 / 3600)h \(left % 3600 / 60)m"
    }
    print("Valid")
    print("Public Key: \(pk)")
    print("Billing: \(billing)")
    print("Concurrency: \(concurrency)")
    if let cu = creditUsd { print("Credit: $\(cu)") }
    print("Status: \(status)")
    print("Expires: \(expires)")
    print("Time Remaining: \(remaining)")
}

/// Handle languages command
func handleLanguagesCommand(_ args: CLIArgs, _ pk: String, _ sk: String) throws {
    let languages = try getLanguages(publicKey: pk, secretKey: sk)

    if args.jsonOutput {
        // Output as JSON array
        if let jsonData = try? JSONSerialization.data(withJSONObject: languages),
           let jsonString = String(data: jsonData, encoding: .utf8) {
            print(jsonString)
        }
    } else {
        // Output one language per line (pipe-friendly)
        for lang in languages {
            print(lang)
        }
    }
}

/// Main CLI entry point
@main
struct UnCLI {
    static func main() {
        let argv = CommandLine.arguments
        var paasIdx = 1
        var preAccount: String? = nil
        while paasIdx < argv.count {
            let tok = argv[paasIdx]
            if tok == "--account" {
                guard paasIdx + 1 < argv.count else {
                    fputs("Error: --account requires a non-negative integer\n", stderr)
                    exit(1)
                }
                let raw = argv[paasIdx + 1]
                guard !raw.isEmpty, raw.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let parsedAcct = Int(raw), parsedAcct >= 0 else {
                    fputs("Error: invalid --account '\(raw)' (expected non-negative integer)\n", stderr)
                    exit(1)
                }
                preAccount = String(parsedAcct)
                paasIdx += 2
            } else if tok.hasPrefix("--account=") {
                let raw = String(tok.dropFirst("--account=".count))
                guard !raw.isEmpty, raw.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }), let parsedAcct = Int(raw), parsedAcct >= 0 else {
                    fputs("Error: invalid --account '\(raw)' (expected non-negative integer)\n", stderr)
                    exit(1)
                }
                preAccount = String(parsedAcct)
                paasIdx += 1
            } else {
                break
            }
        }
        if paasIdx < argv.count && (argv[paasIdx] == "paas" || argv[paasIdx] == "logs") {
            // `un paas logs ...` (and the older top-level `un logs ...` alias)
            let rest = argv[paasIdx] == "paas" ? Array(argv.dropFirst(paasIdx + 1)) : ["logs"] + Array(argv.dropFirst(paasIdx + 1))
            guard rest.first == "logs" else {
                fputs("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n", stderr)
                exit(1)
            }
            var logsArgs = Array(rest.dropFirst())
            if let acct = preAccount {
                logsArgs = ["--account", acct] + logsArgs
            }
            let o = parsePaasLogsArgs(logsArgs)
            if o.help { printPaasLogsHelp(); exit(0) }
            do {
                let (pk, sk) = try resolveCredentials(publicKey: o.publicKey, secretKey: o.secretKey, accountIndex: o.account)
                exit(runPaasLogs(o, pk, sk))
            } catch {
                fputs("Error: API credentials required.\n", stderr)
                exit(1)
            }
        }
        let args = CLIArgs()
        args.parse(argv)

        // Validate --os before credentials or any request
        if let osValue = args.os {
            do {
                args.os = try normalizeOS(osValue)
            } catch UnsandboxError.invalidArgument(let msg) {
                fputs("Error: \(msg)\n", stderr)
                exit(2)
            } catch {
                fputs("Error: \(error)\n", stderr)
                exit(2)
            }
        }

        // Pre-validate service --fork / --no-start before credential resolution
        if args.command == "service" {
            if args.noStart && args.fork == nil {
                fputs("Error: --no-start applies to --fork\n", stderr)
                exit(2)
            }
            if let forkId = args.fork {
                do {
                    _ = try validatePathSegment(forkId, name: "serviceId")
                    let parsedPorts: [Int]? = try args.ports.map { try parseStrictPorts($0) }
                    _ = try buildServiceForkBody(
                        name: args.name,
                        ports: parsedPorts,
                        vcpu: args.vcpuExplicit ? args.vcpu : nil,
                        networkMode: args.networkModeExplicit ? args.networkMode : nil,
                        start: args.noStart ? false : nil
                    )
                } catch {
                    fputs("Error: \(error)\n", stderr)
                    exit(2)
                }
            }
        }

        // Resolve credentials
        let pk: String
        let sk: String
        do {
            (pk, sk) = try resolveCredentials(publicKey: args.publicKey, secretKey: args.secretKey, accountIndex: args.accountIndex)
        } catch {
            fputs("Error: \(error)\n", stderr)
            exit(3)
        }

        do {
            // Handle subcommands
            switch args.command {
            case "session":
                try handleSessionCommand(args, pk, sk)
            case "service":
                try handleServiceCommand(args, pk, sk)
            case "service-env":
                try handleServiceEnvCommand(args, pk, sk)
            case "snapshot":
                try handleSnapshotCommand(args, pk, sk)
            case "image":
                try handleImageCommand(args, pk, sk)
            case "key":
                if args.rotate {
                    try handleKeyRotate(args, pk, sk)
                } else if args.buyCredit {
                    handleKeyBuyCredit(pk)
                } else {
                    try handleKeyCommand(pk, sk)
                }
            case "languages":
                try handleLanguagesCommand(args, pk, sk)
            case "logs":
                try handleLogsCommand(args, pk, sk)
            case "health":
                try handleHealthCommand()
            case "version":
                handleVersionCommand()
            default:
                if args.source != nil || args.shell != nil {
                    try handleExecuteCommand(args, pk, sk)
                } else {
                    printHelp()
                    exit(2)
                }
            }
        } catch let error as UnsandboxError {
            switch error {
            case .credentialsNotFound:
                fputs("Error: \(error)\n", stderr)
                exit(3)
            case .apiError(let code, _, _) where code == 401:
                fputs("Error: Authentication failed\n", stderr)
                exit(3)
            case .apiError(let code, _, _) where code == 402 || code == 429 || error.isCreditRequired:
                // Out of credit / rate limited: our API message, top-up URL, Retry-After
                fputs(error.formatHint + "\n", stderr)
                exit(4)
            case .apiError:
                fputs("Error: API error - \(error)\n", stderr)
                exit(4)
            case .networkError:
                fputs("Error: Network error - \(error)\n", stderr)
                exit(1)
            case .timeout:
                fputs("Error: \(error)\n", stderr)
                exit(5)
            default:
                fputs("Error: \(error)\n", stderr)
                exit(1)
            }
        } catch {
            fputs("Error: \(error)\n", stderr)
            exit(1)
        }
    }
}
