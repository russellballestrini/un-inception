/* PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
 *
 * unsandbox.com Java SDK (Asynchronous)
 *
 * Library Usage:
 *     import UnsandboxAsync;
 *     import java.util.Map;
 *     import java.util.List;
 *     import java.util.concurrent.CompletableFuture;
 *
 *     // Execute code asynchronously
 *     CompletableFuture<Map<String, Object>> future = UnsandboxAsync.executeCode(
 *         "python", "print('hello')", publicKey, secretKey
 *     );
 *     Map<String, Object> result = future.get();
 *
 *     // Execute and get job ID immediately
 *     CompletableFuture<String> jobIdFuture = UnsandboxAsync.executeAsync(
 *         "javascript", "console.log('hello')", publicKey, secretKey
 *     );
 *
 *     // Wait for job completion with exponential backoff
 *     CompletableFuture<Map<String, Object>> resultFuture = UnsandboxAsync.waitForJob(
 *         jobId, publicKey, secretKey, 60000
 *     );
 *
 *     // List all jobs
 *     CompletableFuture<List<Map<String, Object>>> jobsFuture = UnsandboxAsync.listJobs(
 *         publicKey, secretKey
 *     );
 *
 *     // Get supported languages
 *     CompletableFuture<List<String>> languagesFuture = UnsandboxAsync.getLanguages(
 *         publicKey, secretKey
 *     );
 *
 *     // Snapshot operations
 *     CompletableFuture<String> snapshotFuture = UnsandboxAsync.sessionSnapshot(
 *         sessionId, publicKey, secretKey, "my-snapshot", false
 *     );
 *
 * Authentication Priority (4-tier):
 *     1. Method arguments (publicKey, secretKey)
 *     2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
 *     3. Config file (~/.unsandbox/accounts.csv, line 0 by default)
 *     4. Local directory (./accounts.csv, line 0 by default)
 *
 * Request Authentication (HMAC-SHA256):
 *     Authorization: Bearer <public_key>
 *     X-Timestamp: <unix_seconds>
 *     X-Signature: HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
 *
 * Languages Cache:
 *     - Cached in ~/.unsandbox/languages.json
 *     - TTL: 1 hour
 *     - Updated on successful API calls
 */

import javax.crypto.Mac;
import javax.crypto.spec.SecretKeySpec;
import java.io.*;
import java.net.HttpURLConnection;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.InvalidKeyException;
import java.security.NoSuchAlgorithmException;
import java.util.*;
import java.util.concurrent.*;

/**
 * UnsandboxAsync SDK - Asynchronous Java client for the unsandbox.com API.
 *
 * <p>This class provides asynchronous methods using CompletableFuture to execute code
 * in secure sandboxed environments, manage jobs, and work with snapshots.
 *
 * <p>Example usage:
 * <pre>{@code
 * CompletableFuture<Map<String, Object>> result = UnsandboxAsync.executeCode(
 *     "python", "print('hello')", null, null
 * );
 * result.thenAccept(r -> System.out.println(r.get("stdout")));
 * }</pre>
 *
 * @see <a href="https://unsandbox.com">unsandbox.com</a>
 */
public class UnsandboxAsync {

    private static final String API_BASE = resolveApiBase();

    /** API base: UNSANDBOX_API_URL (trailing slashes stripped), default https://api.unsandbox.com. */
    private static String resolveApiBase() {
        String base = System.getenv("UNSANDBOX_API_URL");
        if (base == null || base.isEmpty()) {
            base = "https://api.unsandbox.com";
        }
        while (base.endsWith("/")) {
            base = base.substring(0, base.length() - 1);
        }
        return base;
    }
    /** Portal base (/buy-credit, /api/invoices): UNSANDBOX_PORTAL_URL, default https://unsandbox.com. */
    private static final String PORTAL_BASE = resolvePortalBase();

    private static String resolvePortalBase() {
        String base = System.getenv("UNSANDBOX_PORTAL_URL");
        if (base == null || base.isEmpty()) {
            base = "https://unsandbox.com";
        }
        while (base.endsWith("/")) {
            base = base.substring(0, base.length() - 1);
        }
        return base;
    }
    private static final int[] POLL_DELAYS_MS = {300, 450, 700, 900, 650, 1600, 2000};
    private static final long LANGUAGES_CACHE_TTL_MS = 3600 * 1000; // 1 hour
    private static final int DEFAULT_TIMEOUT_MS = 120000; // 2 minutes

    private static final ExecutorService executor = Executors.newCachedThreadPool(r -> {
        Thread t = new Thread(r);
        t.setDaemon(true);
        t.setName("UnsandboxAsync-" + t.getId());
        return t;
    });

    private static final ScheduledExecutorService scheduler = Executors.newScheduledThreadPool(2, r -> {
        Thread t = new Thread(r);
        t.setDaemon(true);
        t.setName("UnsandboxAsync-Scheduler-" + t.getId());
        return t;
    });

    /**
     * Exception thrown when credentials cannot be found or are invalid.
     */
    public static class CredentialsException extends RuntimeException {
        public CredentialsException(String message) {
            super(message);
        }
    }

    /**
     * Exception thrown when an API request fails.
     *
     * <p>Carries our API's own error message, an upgrade (top up credit) URL when
     * our API supplies one, and a retry hint (seconds) for 429 responses.
     */
    public static class ApiException extends RuntimeException {
        private final int statusCode;
        private final String responseBody;
        private final String apiMessage;
        private final String upgradeUrl;
        private final int retryAfterSeconds;
        private final boolean creditRequired;

        public ApiException(String message, int statusCode, String responseBody) {
            this(message, statusCode, responseBody, null);
        }

        public ApiException(String message, int statusCode, String responseBody, String retryAfterHeader) {
            super(message);
            this.statusCode = statusCode;
            this.responseBody = responseBody;
            Map<String, Object> json = parseErrorBody(responseBody);
            this.apiMessage = extractApiMessage(json);
            this.upgradeUrl = extractUpgradeUrl(json);
            this.retryAfterSeconds = extractRetryAfter(retryAfterHeader, json);
            this.creditRequired = creditRequiredFor(statusCode, json);
        }

        /** Build an exception from an HTTP error response, surfacing our API message. */
        public static ApiException fromResponse(int statusCode, String responseBody, String retryAfterHeader) {
            Map<String, Object> json = parseErrorBody(responseBody);
            String msg = extractApiMessage(json);
            String text = "API request failed with status " + statusCode
                + (msg != null ? ": " + msg : "");
            return new ApiException(text, statusCode, responseBody, retryAfterHeader);
        }

        public int getStatusCode() {
            return statusCode;
        }

        public String getResponseBody() {
            return responseBody;
        }

        /** Our API's message (body "message", else "error"), or null. */
        public String getApiMessage() {
            return apiMessage;
        }

        /** Top-up URL (buy_credit_url, fund.card_url, or topup_url), or null. */
        public String getUpgradeUrl() {
            return upgradeUrl;
        }

        /** Retry hint in seconds (Retry-After header or body retry_after_s), or -1 when unknown. */
        public int getRetryAfterSeconds() {
            return retryAfterSeconds;
        }

        /** True for 402, and for 403 responses that ask for credit/payment. */
        public boolean isCreditRequired() {
            return creditRequired;
        }

        /** True for HTTP 429 (rate limited / concurrency limit). */
        public boolean isRateLimited() {
            return statusCode == 429;
        }

        /** Human-readable CLI hint: "Error: msg" plus top-up and retry lines when known. */
        public String formatHint() {
            return formatErrorHint(statusCode, apiMessage, upgradeUrl, retryAfterSeconds);
        }
    }

    /** Parse an error body as a JSON object; empty map on anything else. */
    @SuppressWarnings("unchecked")
    private static Map<String, Object> parseErrorBody(String body) {
        if (body == null || body.trim().isEmpty() || !body.trim().startsWith("{")) {
            return new HashMap<>();
        }
        try {
            Object v = parseJsonValue(body);
            return v instanceof Map ? (Map<String, Object>) v : new HashMap<>();
        } catch (Exception e) {
            return new HashMap<>();
        }
    }

    private static String nonEmptyString(Object v) {
        if (v instanceof String && !((String) v).isEmpty()) {
            return (String) v;
        }
        return null;
    }

    private static String extractApiMessage(Map<String, Object> json) {
        String msg = nonEmptyString(json.get("message"));
        return msg != null ? msg : nonEmptyString(json.get("error"));
    }

    private static String extractUpgradeUrl(Map<String, Object> json) {
        String url = nonEmptyString(json.get("buy_credit_url"));
        if (url == null && json.get("fund") instanceof Map) {
            url = nonEmptyString(((Map<?, ?>) json.get("fund")).get("card_url"));
        }
        return url != null ? url : nonEmptyString(json.get("topup_url"));
    }

    private static int extractRetryAfter(String header, Map<String, Object> json) {
        if (header != null) {
            try {
                int v = Integer.parseInt(header.trim());
                if (v >= 0) return v;
            } catch (NumberFormatException e) {
                // HTTP-date form: fall through to body hint
            }
        }
        Object v = json.get("retry_after_s");
        if (v == null) v = json.get("retry_after");
        if (v instanceof Number) {
            return Math.max(0, (int) Math.ceil(((Number) v).doubleValue()));
        }
        if (v instanceof String) {
            try {
                return Math.max(0, (int) Math.ceil(Double.parseDouble((String) v)));
            } catch (NumberFormatException e) {
                // ignore
            }
        }
        return -1;
    }

    private static boolean creditRequiredFor(int status, Map<String, Object> json) {
        if (status == 402) return true;
        if (status != 403) return false;
        if (extractUpgradeUrl(json) != null) return true;
        for (String k : new String[] {"error", "code"}) {
            Object v = json.get(k);
            if (v == null) continue;
            String s = v.toString().toLowerCase(Locale.ROOT);
            if (s.contains("credit") || s.contains("payment") || s.contains("insufficient")) return true;
        }
        return false;
    }

    private static String formatErrorHint(int status, String apiMessage, String upgradeUrl, int retryAfter) {
        StringBuilder sb = new StringBuilder("Error: ");
        sb.append(apiMessage != null ? apiMessage : "HTTP " + status);
        if (upgradeUrl != null) sb.append("\nTop up credit: ").append(upgradeUrl);
        if (status == 429 && retryAfter >= 0) sb.append("\nRetry after ").append(retryAfter).append("s");
        return sb.toString();
    }

    /** Read a whole response stream as UTF-8, newlines preserved; "" for null. */
    private static String readBody(InputStream in) throws IOException {
        if (in == null) return "";
        try (InputStream is = in) {
            return new String(is.readAllBytes(), StandardCharsets.UTF_8);
        }
    }

    /** Find an ApiException in a cause chain (CompletionException / ExecutionException wrappers). */
    private static ApiException findApiException(Throwable t) {
        for (int depth = 0; t != null && depth < 8; depth++, t = t.getCause()) {
            if (t instanceof ApiException) return (ApiException) t;
        }
        return null;
    }

    /** Max consecutive 429 responses tolerated by poll loops before giving up. */
    private static final int MAX_RATE_LIMIT_RETRIES = 10;

    /** Sleep before retrying a 429: Retry-After hint, else 2s doubling backoff, capped at 60s. */
    private static long rateLimitDelayMs(ApiException e, int attempt) {
        int hinted = e.getRetryAfterSeconds();
        long secs = hinted >= 0 ? hinted : Math.min(60L, 2L << Math.min(attempt, 5));
        return Math.min(60L, Math.max(1L, secs)) * 1000L;
    }

    // ========================================================================
    // Credential Resolution
    // ========================================================================

    private static String validatePathSegment(String value, String name) {
        if (value == null || value.isEmpty() || ".".equals(value) || "..".equals(value)
                || !value.matches("^[A-Za-z0-9._-]+$")) {
            throw new IllegalArgumentException("Invalid " + name + ": must match ^[A-Za-z0-9._-]+$");
        }
        return value;
    }

    private static void ensureDir0700(Path dir) throws IOException {
        if (dir == null) {
            return;
        }
        try {
            java.util.Set<java.nio.file.attribute.PosixFilePermission> dirPerms =
                java.nio.file.attribute.PosixFilePermissions.fromString("rwx------");
            if (!Files.exists(dir)) {
                Files.createDirectories(dir, java.nio.file.attribute.PosixFilePermissions.asFileAttribute(dirPerms));
            }
            Files.setPosixFilePermissions(dir, dirPerms);
        } catch (UnsupportedOperationException e) {
            if (!Files.exists(dir)) {
                Files.createDirectories(dir);
            }
        }
    }

    private static Path getUnsandboxDir() {
        String home = System.getenv("HOME");
        if (home == null || home.isEmpty()) {
            home = System.getProperty("user.home");
        }
        Path unsandboxDir = Paths.get(home, ".unsandbox");
        try {
            ensureDir0700(unsandboxDir);
        } catch (IOException e) {
            // Ignore - will fail later if needed
        }
        return unsandboxDir;
    }

    private static String[] loadCredentialsFromCsv(Path csvPath, int accountIndex) {
        if (!Files.exists(csvPath)) {
            return null;
        }

        try (BufferedReader reader = Files.newBufferedReader(csvPath)) {
            String line;
            int lineIndex = 0;
            while ((line = reader.readLine()) != null) {
                line = line.trim();
                if (line.isEmpty() || line.startsWith("#")) {
                    continue;
                }
                if (lineIndex == accountIndex) {
                    String[] parts = line.split(",");
                    if (parts.length >= 2) {
                        return new String[]{parts[0].trim(), parts[1].trim()};
                    }
                }
                lineIndex++;
            }
        } catch (IOException e) {
            // Ignore - will try next source
        }
        return null;
    }

    private static String[] resolveCredentials(String publicKey, String secretKey) {
        // Tier 1: Method arguments
        if (publicKey != null && !publicKey.isEmpty() && secretKey != null && !secretKey.isEmpty()) {
            return new String[]{publicKey, secretKey};
        }

        // Tier 2: Environment variables
        String envPk = System.getenv("UNSANDBOX_PUBLIC_KEY");
        String envSk = System.getenv("UNSANDBOX_SECRET_KEY");
        if (envPk != null && !envPk.isEmpty() && envSk != null && !envSk.isEmpty()) {
            return new String[]{envPk, envSk};
        }

        // Determine account index
        int accountIndex = 0;
        String accountEnv = System.getenv("UNSANDBOX_ACCOUNT");
        if (accountEnv != null && !accountEnv.isEmpty()) {
            try {
                accountIndex = Integer.parseInt(accountEnv);
            } catch (NumberFormatException e) {
                // Use default
            }
        }

        // Tier 3: ~/.unsandbox/accounts.csv
        Path unsandboxDir = getUnsandboxDir();
        String[] creds = loadCredentialsFromCsv(unsandboxDir.resolve("accounts.csv"), accountIndex);
        if (creds != null) {
            return creds;
        }

        // Tier 4: ./accounts.csv
        creds = loadCredentialsFromCsv(Paths.get("accounts.csv"), accountIndex);
        if (creds != null) {
            return creds;
        }

        throw new CredentialsException(
            "No credentials found. Please provide via:\n" +
            "  1. Method arguments (publicKey, secretKey)\n" +
            "  2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)\n" +
            "  3. ~/.unsandbox/accounts.csv\n" +
            "  4. ./accounts.csv"
        );
    }

    // ========================================================================
    // HMAC-SHA256 Signing
    // ========================================================================

    private static String signRequest(String secretKey, long timestamp, String method, String path, String body) {
        try {
            String bodyStr = (body != null) ? body : "";
            // Server verifies against the request path without its query string (conn.request_path)
            int q = path.indexOf('?');
            String signPath = (q >= 0) ? path.substring(0, q) : path;
            String message = timestamp + ":" + method + ":" + signPath + ":" + bodyStr;

            Mac mac = Mac.getInstance("HmacSHA256");
            SecretKeySpec secretKeySpec = new SecretKeySpec(
                secretKey.getBytes(StandardCharsets.UTF_8),
                "HmacSHA256"
            );
            mac.init(secretKeySpec);

            byte[] hash = mac.doFinal(message.getBytes(StandardCharsets.UTF_8));

            // Convert to lowercase hex
            StringBuilder hexString = new StringBuilder();
            for (byte b : hash) {
                hexString.append(String.format("%02x", b));
            }
            return hexString.toString();
        } catch (NoSuchAlgorithmException | InvalidKeyException e) {
            throw new RuntimeException("Failed to compute HMAC-SHA256", e);
        }
    }

    // ========================================================================
    // HTTP Request (Blocking - wrapped in CompletableFuture)
    // ========================================================================

    private static Map<String, Object> makeRequestSync(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) throws IOException {
        return parseJson(makeRequestRawSync(method, path, publicKey, secretKey, data));
    }

    /** Make an authenticated request and return the raw (unparsed) response body. */
    private static String makeRequestRawSync(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) throws IOException {
        String url = API_BASE + path;
        long timestamp = System.currentTimeMillis() / 1000;
        // A GET carries no body, so it signs none; every other method signs what it sends
        boolean sendsBody = data != null && !"GET".equals(method);
        String body = sendsBody ? mapToJson(data) : "";

        String signature = signRequest(secretKey, timestamp, method, path, sendsBody ? body : null);

        HttpURLConnection conn = (HttpURLConnection) new URL(url).openConnection();
        // Never follow redirects: HMAC headers must not leak to another host
        conn.setInstanceFollowRedirects(false);
        conn.setRequestMethod(method);
        conn.setConnectTimeout(DEFAULT_TIMEOUT_MS);
        conn.setReadTimeout(DEFAULT_TIMEOUT_MS);

        conn.setRequestProperty("Authorization", "Bearer " + publicKey);
        conn.setRequestProperty("X-Timestamp", String.valueOf(timestamp));
        conn.setRequestProperty("X-Signature", signature);
        conn.setRequestProperty("Content-Type", "application/json");

        int responseCode;
        String responseBody;
        String retryAfter;
        try {
            // Send every signed body (POST, PUT, DELETE): signed bytes == sent bytes
            if (sendsBody) {
                conn.setDoOutput(true);
                try (OutputStream os = conn.getOutputStream()) {
                    os.write(body.getBytes(StandardCharsets.UTF_8));
                }
            }
            responseCode = conn.getResponseCode();
            retryAfter = conn.getHeaderField("Retry-After");
            responseBody = readBody((responseCode >= 200 && responseCode < 300)
                ? conn.getInputStream()
                : conn.getErrorStream());
        } finally {
            conn.disconnect();
        }

        if (responseCode < 200 || responseCode >= 300) {
            throw ApiException.fromResponse(responseCode, responseBody, retryAfter);
        }

        return responseBody;
    }

    private static CompletableFuture<Map<String, Object>> makeRequest(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) {
        return CompletableFuture.supplyAsync(() -> {
            try {
                return makeRequestSync(method, path, publicKey, secretKey, data);
            } catch (IOException e) {
                throw new CompletionException(e);
            }
        }, executor);
    }

    // ========================================================================
    // Simple JSON Serialization/Deserialization
    // ========================================================================

    /**
     * Parse any JSON value (object, array, scalar). Empty input yields an empty map.
     */
    private static Object parseJsonValue(String json) {
        if (json == null || json.trim().isEmpty()) {
            return new HashMap<String, Object>();
        }
        return parseValue(json.trim(), new int[]{0});
    }

    /**
     * Extract a job list from a GET /jobs body. Our API returns a bare JSON
     * array; an object of the form {"jobs": [...]} is also accepted.
     */
    @SuppressWarnings("unchecked")
    private static List<Map<String, Object>> jobsFromResponse(Object parsed) {
        Object jobs = parsed;
        if (parsed instanceof Map) {
            jobs = ((Map<String, Object>) parsed).get("jobs");
        }
        List<Map<String, Object>> result = new ArrayList<>();
        if (jobs instanceof List) {
            for (Object item : (List<?>) jobs) {
                if (item instanceof Map) {
                    result.add((Map<String, Object>) item);
                }
            }
        }
        return result;
    }

    @SuppressWarnings("unchecked")
    private static Map<String, Object> parseJson(String json) {
        if (json == null || json.trim().isEmpty()) {
            return new HashMap<>();
        }

        json = json.trim();
        if (!json.startsWith("{")) {
            throw new RuntimeException("Invalid JSON: expected object");
        }

        return (Map<String, Object>) parseValue(json, new int[]{0});
    }

    private static Object parseValue(String json, int[] pos) {
        skipWhitespace(json, pos);

        char c = json.charAt(pos[0]);
        if (c == '{') {
            return parseObject(json, pos);
        } else if (c == '[') {
            return parseArray(json, pos);
        } else if (c == '"') {
            return parseString(json, pos);
        } else if (c == 't' || c == 'f') {
            return parseBoolean(json, pos);
        } else if (c == 'n') {
            return parseNull(json, pos);
        } else if (c == '-' || Character.isDigit(c)) {
            return parseNumber(json, pos);
        }
        throw new RuntimeException("Unexpected character at position " + pos[0]);
    }

    private static void skipWhitespace(String json, int[] pos) {
        while (pos[0] < json.length() && Character.isWhitespace(json.charAt(pos[0]))) {
            pos[0]++;
        }
    }

    private static Map<String, Object> parseObject(String json, int[] pos) {
        Map<String, Object> result = new LinkedHashMap<>();
        pos[0]++; // skip '{'
        skipWhitespace(json, pos);

        if (json.charAt(pos[0]) == '}') {
            pos[0]++;
            return result;
        }

        while (true) {
            skipWhitespace(json, pos);
            String key = parseString(json, pos);
            skipWhitespace(json, pos);

            if (json.charAt(pos[0]) != ':') {
                throw new RuntimeException("Expected ':' at position " + pos[0]);
            }
            pos[0]++;

            Object value = parseValue(json, pos);
            result.put(key, value);

            skipWhitespace(json, pos);
            char ch = json.charAt(pos[0]);
            if (ch == '}') {
                pos[0]++;
                break;
            } else if (ch == ',') {
                pos[0]++;
            } else {
                throw new RuntimeException("Expected ',' or '}' at position " + pos[0]);
            }
        }
        return result;
    }

    private static List<Object> parseArray(String json, int[] pos) {
        List<Object> result = new ArrayList<>();
        pos[0]++; // skip '['
        skipWhitespace(json, pos);

        if (json.charAt(pos[0]) == ']') {
            pos[0]++;
            return result;
        }

        while (true) {
            result.add(parseValue(json, pos));
            skipWhitespace(json, pos);
            char ch = json.charAt(pos[0]);
            if (ch == ']') {
                pos[0]++;
                break;
            } else if (ch == ',') {
                pos[0]++;
            } else {
                throw new RuntimeException("Expected ',' or ']' at position " + pos[0]);
            }
        }
        return result;
    }

    private static String parseString(String json, int[] pos) {
        pos[0]++; // skip opening quote
        StringBuilder sb = new StringBuilder();
        while (pos[0] < json.length()) {
            char c = json.charAt(pos[0]);
            if (c == '"') {
                pos[0]++;
                return sb.toString();
            } else if (c == '\\') {
                pos[0]++;
                if (pos[0] < json.length()) {
                    char escaped = json.charAt(pos[0]);
                    switch (escaped) {
                        case '"': sb.append('"'); break;
                        case '\\': sb.append('\\'); break;
                        case '/': sb.append('/'); break;
                        case 'b': sb.append('\b'); break;
                        case 'f': sb.append('\f'); break;
                        case 'n': sb.append('\n'); break;
                        case 'r': sb.append('\r'); break;
                        case 't': sb.append('\t'); break;
                        case 'u':
                            String hex = json.substring(pos[0] + 1, pos[0] + 5);
                            sb.append((char) Integer.parseInt(hex, 16));
                            pos[0] += 4;
                            break;
                        default: sb.append(escaped);
                    }
                }
            } else {
                sb.append(c);
            }
            pos[0]++;
        }
        throw new RuntimeException("Unterminated string");
    }

    private static Object parseNumber(String json, int[] pos) {
        int start = pos[0];
        boolean isDouble = false;

        if (json.charAt(pos[0]) == '-') pos[0]++;
        while (pos[0] < json.length() && Character.isDigit(json.charAt(pos[0]))) pos[0]++;

        if (pos[0] < json.length() && json.charAt(pos[0]) == '.') {
            isDouble = true;
            pos[0]++;
            while (pos[0] < json.length() && Character.isDigit(json.charAt(pos[0]))) pos[0]++;
        }

        if (pos[0] < json.length() && (json.charAt(pos[0]) == 'e' || json.charAt(pos[0]) == 'E')) {
            isDouble = true;
            pos[0]++;
            if (pos[0] < json.length() && (json.charAt(pos[0]) == '+' || json.charAt(pos[0]) == '-')) pos[0]++;
            while (pos[0] < json.length() && Character.isDigit(json.charAt(pos[0]))) pos[0]++;
        }

        String numStr = json.substring(start, pos[0]);
        if (isDouble) {
            return Double.parseDouble(numStr);
        } else {
            long value = Long.parseLong(numStr);
            if (value >= Integer.MIN_VALUE && value <= Integer.MAX_VALUE) {
                return (int) value;
            }
            return value;
        }
    }

    private static Boolean parseBoolean(String json, int[] pos) {
        if (json.startsWith("true", pos[0])) {
            pos[0] += 4;
            return true;
        } else if (json.startsWith("false", pos[0])) {
            pos[0] += 5;
            return false;
        }
        throw new RuntimeException("Invalid boolean at position " + pos[0]);
    }

    private static Object parseNull(String json, int[] pos) {
        if (json.startsWith("null", pos[0])) {
            pos[0] += 4;
            return null;
        }
        throw new RuntimeException("Invalid null at position " + pos[0]);
    }

    private static String mapToJson(Map<String, Object> map) {
        StringBuilder sb = new StringBuilder();
        sb.append("{");
        boolean first = true;
        for (Map.Entry<String, Object> entry : map.entrySet()) {
            if (!first) sb.append(",");
            first = false;
            sb.append("\"").append(escapeJsonString(entry.getKey())).append("\":");
            sb.append(valueToJson(entry.getValue()));
        }
        sb.append("}");
        return sb.toString();
    }

    private static String valueToJson(Object value) {
        if (value == null) {
            return "null";
        } else if (value instanceof String) {
            return "\"" + escapeJsonString((String) value) + "\"";
        } else if (value instanceof Number) {
            return value.toString();
        } else if (value instanceof Boolean) {
            return value.toString();
        } else if (value instanceof Map) {
            @SuppressWarnings("unchecked")
            Map<String, Object> map = (Map<String, Object>) value;
            return mapToJson(map);
        } else if (value instanceof List) {
            StringBuilder sb = new StringBuilder();
            sb.append("[");
            boolean first = true;
            for (Object item : (List<?>) value) {
                if (!first) sb.append(",");
                first = false;
                sb.append(valueToJson(item));
            }
            sb.append("]");
            return sb.toString();
        }
        return "\"" + escapeJsonString(value.toString()) + "\"";
    }

    private static String escapeJsonString(String s) {
        StringBuilder sb = new StringBuilder();
        for (char c : s.toCharArray()) {
            switch (c) {
                case '"': sb.append("\\\""); break;
                case '\\': sb.append("\\\\"); break;
                case '\b': sb.append("\\b"); break;
                case '\f': sb.append("\\f"); break;
                case '\n': sb.append("\\n"); break;
                case '\r': sb.append("\\r"); break;
                case '\t': sb.append("\\t"); break;
                default:
                    if (c < 0x20) {
                        sb.append(String.format("\\u%04x", (int) c));
                    } else {
                        sb.append(c);
                    }
            }
        }
        return sb.toString();
    }

    // ========================================================================
    // Languages Cache
    // ========================================================================

    private static Path getLanguagesCachePath() {
        return getUnsandboxDir().resolve("languages.json");
    }

    @SuppressWarnings("unchecked")
    private static List<String> loadLanguagesCache() {
        Path cachePath = getLanguagesCachePath();
        if (!Files.exists(cachePath)) {
            return null;
        }

        try {
            long mtime = Files.getLastModifiedTime(cachePath).toMillis();
            long ageMs = System.currentTimeMillis() - mtime;
            if (ageMs >= LANGUAGES_CACHE_TTL_MS) {
                return null;
            }

            String content = new String(Files.readAllBytes(cachePath), StandardCharsets.UTF_8);
            Map<String, Object> data = parseJson(content);
            Object languages = data.get("languages");
            if (languages instanceof List) {
                List<String> result = new ArrayList<>();
                for (Object item : (List<?>) languages) {
                    if (item instanceof String) {
                        result.add((String) item);
                    }
                }
                return result;
            }
        } catch (IOException e) {
            // Cache failure is non-fatal
        }
        return null;
    }

    private static void saveLanguagesCache(List<String> languages) {
        try {
            Path cachePath = getLanguagesCachePath();
            Map<String, Object> data = new LinkedHashMap<>();
            data.put("languages", languages);
            data.put("timestamp", System.currentTimeMillis() / 1000);
            Files.write(cachePath, mapToJson(data).getBytes(StandardCharsets.UTF_8));
        } catch (IOException e) {
            // Cache failure is non-fatal
        }
    }

    // ========================================================================
    // Language Detection
    // ========================================================================

    // Mirrors clients/c/src/un.c detect_language_from_extension exactly
    private static final Map<String, String> LANGUAGE_MAP = new HashMap<>();
    static {
        LANGUAGE_MAP.put("py", "python");
        LANGUAGE_MAP.put("js", "javascript");
        LANGUAGE_MAP.put("mjs", "javascript");
        LANGUAGE_MAP.put("cjs", "javascript");
        LANGUAGE_MAP.put("ts", "typescript");
        LANGUAGE_MAP.put("rb", "ruby");
        LANGUAGE_MAP.put("php", "php");
        LANGUAGE_MAP.put("pl", "perl");
        LANGUAGE_MAP.put("pm", "perl");
        LANGUAGE_MAP.put("raku", "raku");
        LANGUAGE_MAP.put("rakumod", "raku");
        LANGUAGE_MAP.put("p6", "raku");
        LANGUAGE_MAP.put("pl6", "raku");
        LANGUAGE_MAP.put("sh", "bash");
        LANGUAGE_MAP.put("bash", "bash");
        LANGUAGE_MAP.put("r", "r");
        LANGUAGE_MAP.put("R", "r");
        LANGUAGE_MAP.put("lua", "lua");
        LANGUAGE_MAP.put("go", "go");
        LANGUAGE_MAP.put("rs", "rust");
        LANGUAGE_MAP.put("c", "c");
        LANGUAGE_MAP.put("cpp", "cpp");
        LANGUAGE_MAP.put("cc", "cpp");
        LANGUAGE_MAP.put("cxx", "cpp");
        LANGUAGE_MAP.put("java", "java");
        LANGUAGE_MAP.put("kt", "kotlin");
        LANGUAGE_MAP.put("kts", "kotlin");
        LANGUAGE_MAP.put("m", "objc");
        LANGUAGE_MAP.put("cs", "csharp");
        LANGUAGE_MAP.put("fs", "fsharp");
        LANGUAGE_MAP.put("fsx", "fsharp");
        LANGUAGE_MAP.put("hs", "haskell");
        LANGUAGE_MAP.put("ml", "ocaml");
        LANGUAGE_MAP.put("clj", "clojure");
        LANGUAGE_MAP.put("scm", "scheme");
        LANGUAGE_MAP.put("ss", "scheme");
        LANGUAGE_MAP.put("erl", "erlang");
        LANGUAGE_MAP.put("ex", "elixir");
        LANGUAGE_MAP.put("exs", "elixir");
        LANGUAGE_MAP.put("jl", "julia");
        LANGUAGE_MAP.put("d", "d");
        LANGUAGE_MAP.put("nim", "nim");
        LANGUAGE_MAP.put("zig", "zig");
        LANGUAGE_MAP.put("v", "v");
        LANGUAGE_MAP.put("cr", "crystal");
        LANGUAGE_MAP.put("dart", "dart");
        LANGUAGE_MAP.put("groovy", "groovy");
        LANGUAGE_MAP.put("f", "fortran");
        LANGUAGE_MAP.put("f90", "fortran");
        LANGUAGE_MAP.put("f95", "fortran");
        LANGUAGE_MAP.put("f03", "fortran");
        LANGUAGE_MAP.put("f08", "fortran");
        LANGUAGE_MAP.put("lisp", "commonlisp");
        LANGUAGE_MAP.put("cl", "commonlisp");
        LANGUAGE_MAP.put("lsp", "lumbda");
        LANGUAGE_MAP.put("cob", "cobol");
        LANGUAGE_MAP.put("cbl", "cobol");
        LANGUAGE_MAP.put("tcl", "tcl");
        LANGUAGE_MAP.put("awk", "awk");
        LANGUAGE_MAP.put("pro", "prolog");
        LANGUAGE_MAP.put("p", "prolog");
        LANGUAGE_MAP.put("4th", "forth");
        LANGUAGE_MAP.put("forth", "forth");
        LANGUAGE_MAP.put("fth", "forth");
        LANGUAGE_MAP.put("ps1", "powershell");
    }

    /**
     * Detect programming language from filename extension.
     *
     * @param filename Filename to detect language from (e.g., "script.py")
     * @return Language identifier (e.g., "python") or null if unknown
     */
    public static String detectLanguage(String filename) {
        if (filename == null || !filename.contains(".")) {
            return null;
        }
        String ext = filename.substring(filename.lastIndexOf('.') + 1);
        // A dot in a directory name ("pkg.d/run") is not an extension
        if (ext.indexOf('/') >= 0) {
            return null;
        }
        String lang = LANGUAGE_MAP.get(ext);
        return lang != null ? lang : LANGUAGE_MAP.get(ext.toLowerCase(Locale.ROOT));
    }

    /**
     * Validate a target OS name case-insensitively.
     *
     * @param targetOs "linux" or "freebsd" in any case, or null when not given
     * @return the lowercase name, or null when targetOs is null
     * @throws IllegalArgumentException for any other value, including ""
     */
    public static String normalizeOs(String targetOs) {
        if (targetOs == null) {
            return null;
        }
        String os = targetOs.toLowerCase(Locale.ROOT);
        if (os.equals("linux") || os.equals("freebsd")) {
            return os;
        }
        throw new IllegalArgumentException("invalid os '" + targetOs + "' (expected linux or freebsd)");
    }

    // ========================================================================
    // Public API Methods
    // ========================================================================

    /**
     * Execute code asynchronously (returns CompletableFuture that completes when execution finishes).
     *
     * @param language Programming language (e.g., "python", "javascript", "go")
     * @param code Source code to execute
     * @param publicKey Optional API key (uses credentials resolution if null)
     * @param secretKey Optional API secret (uses credentials resolution if null)
     * @return CompletableFuture containing response map with stdout, stderr, exit code, etc.
     */
    public static CompletableFuture<Map<String, Object>> executeCode(
        String language,
        String code,
        String publicKey,
        String secretKey
    ) {
        return executeCode(language, code, publicKey, secretKey, null);
    }

    /**
     * Execute code on a chosen target OS.
     *
     * @param targetOs Target OS: "linux" or "freebsd" (null = omitted, API default linux)
     * @throws IllegalArgumentException if targetOs is not linux or freebsd (no request is made)
     * @see #executeCode(String, String, String, String)
     */
    public static CompletableFuture<Map<String, Object>> executeCode(
        String language,
        String code,
        String publicKey,
        String secretKey,
        String targetOs
    ) {
        String os = normalizeOs(targetOs);
        String[] creds = resolveCredentials(publicKey, secretKey);
        final String pk = creds[0];
        final String sk = creds[1];

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("language", language);
        data.put("code", code);
        if (os != null) {
            data.put("os", os);
        }

        return makeRequest("POST", "/execute", pk, sk, data)
            .thenCompose(response -> {
                Object jobIdObj = response.get("job_id");
                Object statusObj = response.get("status");
                if (jobIdObj != null && statusObj != null) {
                    String status = statusObj.toString();
                    if ("pending".equals(status) || "running".equals(status)) {
                        return waitForJob(jobIdObj.toString(), pk, sk, 0);
                    }
                }
                return CompletableFuture.completedFuture(response);
            });
    }

    /**
     * Execute code and return job ID immediately (non-blocking).
     *
     * @param language Programming language (e.g., "python", "javascript")
     * @param code Source code to execute
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing Job ID string
     */
    public static CompletableFuture<String> executeAsync(
        String language,
        String code,
        String publicKey,
        String secretKey
    ) {
        return executeAsync(language, code, publicKey, secretKey, null);
    }

    /**
     * Execute code on a chosen target OS and return job ID immediately.
     *
     * @param targetOs Target OS: "linux" or "freebsd" (null = omitted, API default linux)
     * @throws IllegalArgumentException if targetOs is not linux or freebsd (no request is made)
     * @see #executeAsync(String, String, String, String)
     */
    public static CompletableFuture<String> executeAsync(
        String language,
        String code,
        String publicKey,
        String secretKey,
        String targetOs
    ) {
        String os = normalizeOs(targetOs);
        String[] creds = resolveCredentials(publicKey, secretKey);
        final String pk = creds[0];
        final String sk = creds[1];

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("language", language);
        data.put("code", code);
        if (os != null) {
            data.put("os", os);
        }

        return makeRequest("POST", "/execute", pk, sk, data)
            .thenApply(response -> {
                Object jobId = response.get("job_id");
                return jobId != null ? jobId.toString() : null;
            });
    }

    /**
     * Get current status/result of a job (single poll, no waiting).
     *
     * @param jobId Job ID from executeAsync()
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing job response map
     */
    public static CompletableFuture<Map<String, Object>> getJob(
        String jobId,
        String publicKey,
        String secretKey
    ) {
        String jid = validatePathSegment(jobId, "jobId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/jobs/" + jid, creds[0], creds[1], null);
    }

    /**
     * Wait for job completion with exponential backoff polling.
     *
     * <p>Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
     *
     * @param jobId Job ID from executeAsync()
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @param timeoutMs Maximum time to wait (0 for no timeout)
     * @return CompletableFuture containing final job result when status is terminal
     */
    public static CompletableFuture<Map<String, Object>> waitForJob(
        String jobId,
        String publicKey,
        String secretKey,
        long timeoutMs
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        final String pk = creds[0];
        final String sk = creds[1];

        CompletableFuture<Map<String, Object>> result = new CompletableFuture<>();
        long startTime = System.currentTimeMillis();

        pollJob(result, jobId, pk, sk, 0, startTime, timeoutMs, 0, 0L);

        return result;
    }

    private static void pollJob(
        CompletableFuture<Map<String, Object>> result,
        String jobId,
        String publicKey,
        String secretKey,
        int pollCount,
        long startTime,
        long timeoutMs,
        int rateLimited,
        long overrideDelayMs
    ) {
        int delayIdx = Math.min(pollCount, POLL_DELAYS_MS.length - 1);
        long delayMs = overrideDelayMs > 0 ? overrideDelayMs : POLL_DELAYS_MS[delayIdx];

        scheduler.schedule(() -> {
            // Check timeout
            if (timeoutMs > 0 && System.currentTimeMillis() - startTime > timeoutMs) {
                result.completeExceptionally(new RuntimeException("Timeout waiting for job " + jobId));
                return;
            }

            getJob(jobId, publicKey, secretKey)
                .whenComplete((response, error) -> {
                    if (error != null) {
                        // 429: honor Retry-After, bounded; every other error propagates unchanged
                        ApiException api = findApiException(error);
                        if (api != null && api.isRateLimited() && rateLimited < MAX_RATE_LIMIT_RETRIES) {
                            pollJob(result, jobId, publicKey, secretKey, pollCount, startTime, timeoutMs,
                                rateLimited + 1, rateLimitDelayMs(api, rateLimited));
                            return;
                        }
                        result.completeExceptionally(error);
                        return;
                    }

                    Object statusObj = response.get("status");
                    if (statusObj != null) {
                        String status = statusObj.toString();
                        if ("completed".equals(status) || "failed".equals(status) ||
                            "timeout".equals(status) || "cancelled".equals(status)) {
                            result.complete(response);
                            return;
                        }
                    }

                    // Still running, schedule next poll
                    pollJob(result, jobId, publicKey, secretKey, pollCount + 1, startTime, timeoutMs, 0, 0L);
                });
        }, delayMs, TimeUnit.MILLISECONDS);
    }

    /**
     * Cancel a running job.
     *
     * @param jobId Job ID to cancel
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with cancellation confirmation
     */
    public static CompletableFuture<Map<String, Object>> cancelJob(
        String jobId,
        String publicKey,
        String secretKey
    ) {
        String jid = validatePathSegment(jobId, "jobId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("DELETE", "/jobs/" + jid, creds[0], creds[1], null);
    }

    /**
     * List all jobs for the authenticated account.
     *
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing list of job maps
     */
    public static CompletableFuture<List<Map<String, Object>>> listJobs(
        String publicKey,
        String secretKey
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        return CompletableFuture.supplyAsync(() -> {
            try {
                String body = makeRequestRawSync("GET", "/jobs", creds[0], creds[1], null);
                return jobsFromResponse(parseJsonValue(body));
            } catch (IOException e) {
                throw new CompletionException(e);
            }
        }, executor);
    }

    /**
     * Get list of supported programming languages.
     *
     * <p>Results are cached for 1 hour in ~/.unsandbox/languages.json
     *
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing list of language identifiers
     */
    public static CompletableFuture<List<String>> getLanguages(
        String publicKey,
        String secretKey
    ) {
        // Try cache first
        List<String> cached = loadLanguagesCache();
        if (cached != null) {
            return CompletableFuture.completedFuture(cached);
        }

        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/languages", creds[0], creds[1], null)
            .thenApply(response -> {
                Object languages = response.get("languages");
                List<String> result = new ArrayList<>();
                if (languages instanceof List) {
                    for (Object item : (List<?>) languages) {
                        if (item instanceof String) {
                            result.add((String) item);
                        }
                    }
                }
                // Cache the result
                saveLanguagesCache(result);
                return result;
            });
    }

    /**
     * Create a snapshot of a session.
     *
     * @param sessionId Session ID to snapshot
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @param name Optional snapshot name
     * @param ephemeral If true, snapshot is ephemeral (hot snapshot)
     * @return CompletableFuture containing Snapshot ID
     */
    public static CompletableFuture<String> sessionSnapshot(
        String sessionId,
        String publicKey,
        String secretKey,
        String name,
        boolean ephemeral
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("session_id", sessionId);
        data.put("hot", ephemeral);
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }

        return makeRequest("POST", "/snapshots", creds[0], creds[1], data)
            .thenApply(response -> {
                Object snapshotId = response.get("snapshot_id");
                return snapshotId != null ? snapshotId.toString() : null;
            });
    }

    /**
     * Create a snapshot of a service.
     *
     * @param serviceId Service ID to snapshot
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @param name Optional snapshot name
     * @return CompletableFuture containing Snapshot ID
     */
    public static CompletableFuture<String> serviceSnapshot(
        String serviceId,
        String publicKey,
        String secretKey,
        String name
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("service_id", serviceId);
        data.put("hot", false);
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }

        return makeRequest("POST", "/snapshots", creds[0], creds[1], data)
            .thenApply(response -> {
                Object snapshotId = response.get("snapshot_id");
                return snapshotId != null ? snapshotId.toString() : null;
            });
    }

    /**
     * List all snapshots.
     *
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing list of snapshot maps
     */
    @SuppressWarnings("unchecked")
    public static CompletableFuture<List<Map<String, Object>>> listSnapshots(
        String publicKey,
        String secretKey
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/snapshots", creds[0], creds[1], null)
            .thenApply(response -> {
                Object snapshots = response.get("snapshots");
                if (snapshots instanceof List) {
                    List<Map<String, Object>> result = new ArrayList<>();
                    for (Object item : (List<?>) snapshots) {
                        if (item instanceof Map) {
                            result.add((Map<String, Object>) item);
                        }
                    }
                    return result;
                }
                return new ArrayList<>();
            });
    }

    /**
     * Restore a snapshot.
     *
     * @param snapshotId Snapshot ID to restore
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with restored resource info
     */
    public static CompletableFuture<Map<String, Object>> restoreSnapshot(
        String snapshotId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(snapshotId, "snapshotId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/snapshots/" + sid + "/restore", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Delete a snapshot.
     *
     * @param snapshotId Snapshot ID to delete
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with deletion confirmation
     */
    public static CompletableFuture<Map<String, Object>> deleteSnapshot(
        String snapshotId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(snapshotId, "snapshotId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("DELETE", "/snapshots/" + sid, creds[0], creds[1], null);
    }

    // ========================================================================
    // Session API Methods
    // ========================================================================

    /**
     * List all active sessions for the authenticated account.
     *
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing list of session maps
     */
    @SuppressWarnings("unchecked")
    public static CompletableFuture<List<Map<String, Object>>> listSessions(
        String publicKey,
        String secretKey
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/sessions", creds[0], creds[1], null)
            .thenApply(response -> {
                Object sessions = response.get("sessions");
                if (sessions instanceof List) {
                    List<Map<String, Object>> result = new ArrayList<>();
                    for (Object item : (List<?>) sessions) {
                        if (item instanceof Map) {
                            result.add((Map<String, Object>) item);
                        }
                    }
                    return result;
                }
                return new ArrayList<>();
            });
    }

    /**
     * Get details of a specific session.
     *
     * @param sessionId Session ID to retrieve
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing session details map
     */
    public static CompletableFuture<Map<String, Object>> getSession(
        String sessionId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/sessions/" + sid, creds[0], creds[1], null);
    }

    /**
     * Create a new interactive session.
     *
     * @param language Programming language/shell for the session (e.g., "bash", "python3")
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @param opts Optional parameters: network_mode, ttl, shell, multiplexer, vcpu,
     *             os ("linux" or "freebsd"; validated, IllegalArgumentException otherwise)
     * @return CompletableFuture containing response map with session_id, container_name
     */
    public static CompletableFuture<Map<String, Object>> createSession(
        String language,
        String publicKey,
        String secretKey,
        Map<String, Object> opts
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("network_mode", "zerotrust");
        data.put("ttl", 3600);
        if (language != null && !language.isEmpty()) {
            data.put("shell", language);
        }
        if (opts != null) {
            data.putAll(opts);
            if (opts.containsKey("os")) {
                Object os = opts.get("os");
                data.put("os", normalizeOs(os == null ? "" : os.toString()));
            }
        }

        return makeRequest("POST", "/sessions", creds[0], creds[1], data);
    }

    /**
     * Delete (terminate) a session.
     *
     * @param sessionId Session ID to terminate
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with termination confirmation
     */
    public static CompletableFuture<Map<String, Object>> deleteSession(
        String sessionId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("DELETE", "/sessions/" + sid, creds[0], creds[1], null);
    }

    /**
     * Freeze a session (pause execution, reduce resource consumption).
     *
     * @param sessionId Session ID to freeze
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with freeze confirmation
     */
    public static CompletableFuture<Map<String, Object>> freezeSession(
        String sessionId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/sessions/" + sid + "/freeze", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Unfreeze a session (resume execution).
     *
     * @param sessionId Session ID to unfreeze
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with unfreeze confirmation
     */
    public static CompletableFuture<Map<String, Object>> unfreezeSession(
        String sessionId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/sessions/" + sid + "/unfreeze", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Boost a session's resources (increase vCPU and memory).
     *
     * @param sessionId Session ID to boost
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with boost confirmation
     */
    public static CompletableFuture<Map<String, Object>> boostSession(
        String sessionId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("vcpu", 2);
        return makeRequest("POST", "/sessions/" + sid + "/boost", creds[0], creds[1], data);
    }

    /**
     * Remove boost from a session (return to base resources).
     *
     * @param sessionId Session ID to unboost
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with unboost confirmation
     */
    public static CompletableFuture<Map<String, Object>> unboostSession(
        String sessionId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/sessions/" + sid + "/unboost", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Execute a shell command in an existing session.
     *
     * @param sessionId Session ID to execute command in
     * @param command Shell command to execute
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with command output
     */
    public static CompletableFuture<Map<String, Object>> shellSession(
        String sessionId,
        String command,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("command", command);
        return makeRequest("POST", "/sessions/" + sid + "/shell", creds[0], creds[1], data);
    }

    // ========================================================================
    // Service API Methods
    // ========================================================================

    /**
     * List all services for the authenticated account.
     *
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing list of service maps
     */
    @SuppressWarnings("unchecked")
    public static CompletableFuture<List<Map<String, Object>>> listServices(
        String publicKey,
        String secretKey
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/services", creds[0], creds[1], null)
            .thenApply(response -> {
                Object services = response.get("services");
                if (services instanceof List) {
                    List<Map<String, Object>> result = new ArrayList<>();
                    for (Object item : (List<?>) services) {
                        if (item instanceof Map) {
                            result.add((Map<String, Object>) item);
                        }
                    }
                    return result;
                }
                return new ArrayList<>();
            });
    }

    /**
     * Create a new persistent service.
     *
     * @param name Service name
     * @param ports Comma-separated list of ports to expose (e.g., "80,443")
     * @param bootstrap Bootstrap script or URL to run on service creation
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with service_id
     */
    public static CompletableFuture<Map<String, Object>> createService(
        String name,
        String ports,
        String bootstrap,
        String publicKey,
        String secretKey
    ) {
        return createService(name, ports, bootstrap, false, null, publicKey, secretKey);
    }

    /**
     * Create a new service (long-running container) with unfreeze-on-demand option.
     *
     * @param name Service name (used for hostname)
     * @param ports Comma-separated list of ports to expose (e.g., "80,443")
     * @param bootstrap Bootstrap script or URL to run on service creation
     * @param unfreezeOnDemand If true, frozen service will auto-wake on HTTP request
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with service_id
     */
    public static CompletableFuture<Map<String, Object>> createService(
        String name,
        String ports,
        String bootstrap,
        boolean unfreezeOnDemand,
        String publicKey,
        String secretKey
    ) {
        return createService(name, ports, bootstrap, unfreezeOnDemand, null, publicKey, secretKey);
    }

    /**
     * Create a new service on a chosen target OS.
     *
     * @param targetOs Target OS: "linux" or "freebsd" (null = omitted, API default linux)
     * @throws IllegalArgumentException if targetOs is not linux or freebsd (no request is made)
     * @see #createService(String, String, String, boolean, String, String)
     */
    public static CompletableFuture<Map<String, Object>> createService(
        String name,
        String ports,
        String bootstrap,
        boolean unfreezeOnDemand,
        String targetOs,
        String publicKey,
        String secretKey
    ) {
        String os = normalizeOs(targetOs);
        String[] creds = resolveCredentials(publicKey, secretKey);

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("name", name);
        if (ports != null && !ports.isEmpty()) {
            List<Integer> portList = new ArrayList<>();
            for (String p : ports.split(",")) {
                try {
                    portList.add(Integer.parseInt(p.trim()));
                } catch (NumberFormatException e) {
                    // Skip invalid port
                }
            }
            data.put("ports", portList);
        }
        if (bootstrap != null && !bootstrap.isEmpty()) {
            if (bootstrap.startsWith("http://") || bootstrap.startsWith("https://")) {
                data.put("bootstrap_url", bootstrap);
            } else {
                data.put("bootstrap", bootstrap);
            }
        }
        if (unfreezeOnDemand) {
            data.put("unfreeze_on_demand", true);
        }
        if (os != null) {
            data.put("os", os);
        }

        return makeRequest("POST", "/services", creds[0], creds[1], data);
    }

    /**
     * Get details of a specific service.
     *
     * @param serviceId Service ID to retrieve
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing service details map
     */
    public static CompletableFuture<Map<String, Object>> getService(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/services/" + sid, creds[0], creds[1], null);
    }

    /**
     * Update a service's configuration.
     *
     * @param serviceId Service ID to update
     * @param opts Update options (e.g., vcpu for resizing)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with update confirmation
     */
    public static CompletableFuture<Map<String, Object>> updateService(
        String serviceId,
        Map<String, Object> opts,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequestWithMethod("PATCH", "/services/" + sid, creds[0], creds[1], opts);
    }

    /**
     * Delete (destroy) a service.
     *
     * @param serviceId Service ID to destroy
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with deletion confirmation
     */
    public static CompletableFuture<Map<String, Object>> deleteService(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("DELETE", "/services/" + sid, creds[0], creds[1], null);
    }

    /**
     * Freeze a service (pause execution, reduce resource consumption).
     *
     * @param serviceId Service ID to freeze
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with freeze confirmation
     */
    public static CompletableFuture<Map<String, Object>> freezeService(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/freeze", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Unfreeze a service (resume execution).
     *
     * @param serviceId Service ID to unfreeze
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with unfreeze confirmation
     */
    public static CompletableFuture<Map<String, Object>> unfreezeService(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/unfreeze", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Lock a service (prevent modifications and termination).
     *
     * @param serviceId Service ID to lock
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with lock confirmation
     */
    public static CompletableFuture<Map<String, Object>> lockService(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/lock", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Unlock a service (allow modifications and termination).
     *
     * @param serviceId Service ID to unlock
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with unlock confirmation
     */
    public static CompletableFuture<Map<String, Object>> unlockService(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/unlock", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Set unfreeze-on-demand for a service.
     *
     * <p>When enabled, a frozen service will automatically wake up when it receives
     * an HTTP request, without requiring an explicit unfreeze API call.
     *
     * @param serviceId Service ID to configure
     * @param enabled True to enable unfreeze-on-demand, false to disable
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with update confirmation
     */
    public static CompletableFuture<Map<String, Object>> setUnfreezeOnDemand(
        String serviceId,
        boolean enabled,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("unfreeze_on_demand", enabled);
        return makeRequestWithMethod("PATCH", "/services/" + sid, creds[0], creds[1], data);
    }

    /**
     * Set show-freeze-page for a service.
     *
     * <p>When enabled, visitors to a frozen service will see a branded "frozen" page
     * instead of an error. This improves UX for services that use unfreeze-on-demand.
     *
     * @param serviceId Service ID to configure
     * @param enabled True to show freeze page, false to hide it
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with update confirmation
     */
    public static CompletableFuture<Map<String, Object>> setShowFreezePage(
        String serviceId,
        boolean enabled,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("show_freeze_page", enabled);
        return makeRequestWithMethod("PATCH", "/services/" + sid, creds[0], creds[1], data);
    }

    /**
     * Get bootstrap logs for a service.
     *
     * @param serviceId Service ID to get logs for
     * @param all If true, return all logs; if false, return recent logs only
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with logs
     */
    public static CompletableFuture<Map<String, Object>> getServiceLogs(
        String serviceId,
        boolean all,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        String path = "/services/" + sid + "/logs";
        if (all) {
            path += "?all=true";
        }
        return makeRequest("GET", path, creds[0], creds[1], null);
    }

    /**
     * Get environment vault status for a service.
     *
     * @param serviceId Service ID to get env status for
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with has_vault, count, updated_at
     */
    public static CompletableFuture<Map<String, Object>> getServiceEnv(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/services/" + sid + "/env", creds[0], creds[1], null);
    }

    /**
     * Set environment vault for a service.
     *
     * @param serviceId Service ID to set env for
     * @param env Environment variables map (KEY=VALUE pairs)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with set confirmation
     */
    public static CompletableFuture<Map<String, Object>> setServiceEnv(
        String serviceId,
        Map<String, String> env,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("env", env);
        return makeRequest("PUT", "/services/" + sid + "/env", creds[0], creds[1], data);
    }

    /**
     * Delete environment variables from a service's vault.
     *
     * @param serviceId Service ID to delete env from
     * @param keys List of keys to delete (null to delete entire vault)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with deletion confirmation
     */
    public static CompletableFuture<Map<String, Object>> deleteServiceEnv(
        String serviceId,
        List<String> keys,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        String path = "/services/" + sid + "/env";
        if (keys != null && !keys.isEmpty()) {
            StringBuilder encodedKeys = new StringBuilder();
            for (int i = 0; i < keys.size(); i++) {
                if (i > 0) {
                    encodedKeys.append(",");
                }
                try {
                    encodedKeys.append(java.net.URLEncoder.encode(keys.get(i), "UTF-8").replace("+", "%20"));
                } catch (UnsupportedEncodingException e) {
                    throw new RuntimeException(e);
                }
            }
            path += "?keys=" + encodedKeys.toString();
        }
        return makeRequest("DELETE", path, creds[0], creds[1], null);
    }

    /**
     * Export environment vault for a service (returns decrypted values).
     *
     * @param serviceId Service ID to export env from
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with exported environment variables
     */
    public static CompletableFuture<Map<String, Object>> exportServiceEnv(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/env/export", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Redeploy a service (re-run bootstrap script).
     *
     * @param serviceId Service ID to redeploy
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with redeploy confirmation
     */
    public static CompletableFuture<Map<String, Object>> redeployService(
        String serviceId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/redeploy", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Execute a command in a service container.
     *
     * @param serviceId Service ID to execute command in
     * @param command Command to execute
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with stdout, stderr, exit_code
     */
    public static CompletableFuture<Map<String, Object>> executeInService(
        String serviceId,
        String command,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("command", command);
        return makeRequest("POST", "/services/" + sid + "/execute", creds[0], creds[1], data);
    }

    // ========================================================================
    // Service Fork & Cron / Billing helpers (shared request-body builders)
    // ========================================================================

    /** Body for POST /services/{id}/fork carrying only the fields given (null/empty omitted). */
    private static Map<String, Object> serviceForkBody(
        String name, List<Integer> ports, Integer vcpu, String network, Boolean start
    ) {
        Map<String, Object> data = new LinkedHashMap<>();
        if (name != null && !name.isEmpty()) data.put("name", name);
        if (ports != null && !ports.isEmpty()) data.put("ports", new ArrayList<Object>(ports));
        if (vcpu != null && vcpu > 0) data.put("vcpu", vcpu);
        if (network != null && !network.isEmpty()) data.put("network", network);
        if (start != null) data.put("start", start);
        return data;
    }

    /** Body for PUT /services/{id}/cron: one entry (+ max_unattended when non-null). */
    private static Map<String, Object> serviceCronSetBody(String schedule, String command, Integer maxUnattended) {
        if (schedule == null || schedule.isEmpty() || command == null || command.isEmpty()) {
            throw new IllegalArgumentException("Schedule and command are required");
        }
        Map<String, Object> entry = new LinkedHashMap<>();
        entry.put("schedule", schedule);
        entry.put("command", command);
        List<Object> entries = new ArrayList<>();
        entries.add(entry);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("entries", entries);
        if (maxUnattended != null) data.put("max_unattended", maxUnattended);
        return data;
    }

    /** Body for PUT /services/{id}/cron that re-reads /etc/crontabs/root in the service. */
    private static Map<String, Object> serviceCronSyncBody(Integer maxUnattended) {
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("sync_crontab", true);
        if (maxUnattended != null) data.put("max_unattended", maxUnattended);
        return data;
    }

    /** Percent-encode a value (RFC 3986 unreserved characters pass through). */
    private static String pctEncode(String value) {
        StringBuilder sb = new StringBuilder();
        for (byte b : value.getBytes(StandardCharsets.UTF_8)) {
            int c = b & 0xFF;
            if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
                || c == '-' || c == '_' || c == '.' || c == '~') {
                sb.append((char) c);
            } else {
                sb.append(String.format("%%%02X", c));
            }
        }
        return sb.toString();
    }

    /**
     * Buy-credit page URL: {portal}/buy-credit?key={percent-encoded publicKey}, or
     * {portal}/buy-credit when publicKey is null/empty. Portal base is
     * UNSANDBOX_PORTAL_URL (default https://unsandbox.com, trailing slash stripped).
     *
     * @param publicKey Public key to prefill (may be null)
     * @return Buy-credit URL
     */
    public static String buyCreditUrl(String publicKey) {
        if (publicKey == null || publicKey.isEmpty()) {
            return PORTAL_BASE + "/buy-credit";
        }
        return PORTAL_BASE + "/buy-credit?key=" + pctEncode(publicKey);
    }

    /**
     * Validate an invoice request and build its body.
     * Supported methods: CARD, BTC, LTC, XMR, DOGE (default CARD).
     * Minimums: CARD/BTC 20 USD, LTC/XMR/DOGE 10 USD. CARD requires a public key.
     */
    private static Map<String, Object> invoiceBody(double amountUsd, String paymentMethod, String publicKey) {
        String method = paymentMethod == null ? "" : paymentMethod.trim().toUpperCase(Locale.ROOT);
        if (method.isEmpty()) method = "CARD";
        double minimum;
        switch (method) {
            case "CARD":
            case "BTC":
                minimum = 20;
                break;
            case "LTC":
            case "XMR":
            case "DOGE":
                minimum = 10;
                break;
            default:
                throw new IllegalArgumentException(
                    "Unsupported payment method '" + paymentMethod + "' (supported: CARD, BTC, LTC, XMR, DOGE)");
        }
        if (!(amountUsd >= minimum)) {
            throw new IllegalArgumentException(
                "Minimum amount for " + method + " is $" + (int) minimum);
        }
        boolean hasKey = publicKey != null && !publicKey.isEmpty();
        if (method.equals("CARD") && !hasKey) {
            throw new IllegalArgumentException("Public key is required for CARD payments");
        }
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("amount_usd", amountUsd);
        data.put("payment_method", method);
        if (hasKey) data.put("public_key", publicKey);
        return data;
    }

    // ========================================================================
    // Service Fork & Cron API
    // ========================================================================

    /**
     * Fork a running service into a new service (POST /services/{id}/fork).
     *
     * @param serviceId Service ID to fork
     * @param name Name for the fork (null = omit)
     * @param ports Ports for the fork (null/empty = omit)
     * @param vcpu vCPU count 1-8 (null = omit)
     * @param network "zerotrust" or "semitrusted" (null = omit)
     * @param start false to create without starting (null = omit)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map describing the new service
     */
    public static CompletableFuture<Map<String, Object>> serviceFork(
        String serviceId, String name, List<Integer> ports, Integer vcpu,
        String network, Boolean start, String publicKey, String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/fork", creds[0], creds[1],
            serviceForkBody(name, ports, vcpu, network, start));
    }

    /**
     * Get a service's cron state: entries, next run, unattended runs, paused,
     * recent runs (GET /services/{id}/cron).
     */
    public static CompletableFuture<Map<String, Object>> serviceCronGet(
        String serviceId, String publicKey, String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/services/" + sid + "/cron", creds[0], creds[1], null);
    }

    /**
     * Replace a service's cron entries with one schedule + command
     * (PUT /services/{id}/cron).
     *
     * @param maxUnattended Runs allowed with nobody attached (null = omit)
     */
    public static CompletableFuture<Map<String, Object>> serviceCronSet(
        String serviceId, String schedule, String command, Integer maxUnattended,
        String publicKey, String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        Map<String, Object> body = serviceCronSetBody(schedule, command, maxUnattended);
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("PUT", "/services/" + sid + "/cron", creds[0], creds[1], body);
    }

    /**
     * Load cron entries from /etc/crontabs/root in the service
     * (PUT /services/{id}/cron with sync_crontab: true).
     *
     * @param maxUnattended Runs allowed with nobody attached (null = omit)
     */
    public static CompletableFuture<Map<String, Object>> serviceCronSync(
        String serviceId, Integer maxUnattended, String publicKey, String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("PUT", "/services/" + sid + "/cron", creds[0], creds[1],
            serviceCronSyncBody(maxUnattended));
    }

    /** Remove all cron entries from a service (DELETE /services/{id}/cron). */
    public static CompletableFuture<Map<String, Object>> serviceCronClear(
        String serviceId, String publicKey, String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("DELETE", "/services/" + sid + "/cron", creds[0], creds[1], null);
    }

    // ========================================================================
    // Key Self & Billing API
    // ========================================================================

    /**
     * Get the authenticated key's account state (GET /keys/self): paid, billing,
     * balance_usd, concurrency_max, features, free_allowance, buy_credit_url, fund, ...
     */
    public static CompletableFuture<Map<String, Object>> keysSelf(String publicKey, String secretKey) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/keys/self", creds[0], creds[1], null);
    }

    /**
     * Create a credit invoice on our portal (POST {portal}/api/invoices, no HMAC auth).
     *
     * @param amountUsd Amount in USD (CARD/BTC minimum 20, LTC/XMR/DOGE minimum 10)
     * @param paymentMethod CARD (default when null/empty), BTC, LTC, XMR, or DOGE
     * @param publicKey Public key to credit (required for CARD)
     * @return CompletableFuture containing the parsed invoice response
     * @throws IllegalArgumentException on invalid method, amount, or missing key
     */
    public static CompletableFuture<Map<String, Object>> createInvoice(
        double amountUsd, String paymentMethod, String publicKey
    ) {
        String body = mapToJson(invoiceBody(amountUsd, paymentMethod, publicKey));
        return CompletableFuture.supplyAsync(() -> {
            try {
                return createInvoiceSync(body);
            } catch (IOException e) {
                throw new CompletionException(e);
            }
        }, executor);
    }

    /** POST {portal}/api/invoices with a prepared JSON body (no HMAC auth). */
    private static Map<String, Object> createInvoiceSync(String body) throws IOException {
        HttpURLConnection conn = (HttpURLConnection) new URL(PORTAL_BASE + "/api/invoices").openConnection();
        conn.setInstanceFollowRedirects(false);
        conn.setRequestMethod("POST");
        conn.setConnectTimeout(DEFAULT_TIMEOUT_MS);
        conn.setReadTimeout(DEFAULT_TIMEOUT_MS);
        conn.setRequestProperty("Content-Type", "application/json");
        conn.setDoOutput(true);
        int code;
        String responseBody;
        String retryAfter;
        try {
            try (OutputStream os = conn.getOutputStream()) {
                os.write(body.getBytes(StandardCharsets.UTF_8));
            }
            code = conn.getResponseCode();
            retryAfter = conn.getHeaderField("Retry-After");
            responseBody = readBody((code >= 200 && code < 300) ? conn.getInputStream() : conn.getErrorStream());
        } finally {
            conn.disconnect();
        }
        if (code < 200 || code >= 300) {
            throw ApiException.fromResponse(code, responseBody, retryAfter);
        }
        return parseJson(responseBody);
    }

    // ========================================================================
    // Additional Snapshot API Methods
    // ========================================================================

    /**
     * Lock a snapshot (prevent deletion).
     *
     * @param snapshotId Snapshot ID to lock
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with lock confirmation
     */
    public static CompletableFuture<Map<String, Object>> lockSnapshot(
        String snapshotId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(snapshotId, "snapshotId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/snapshots/" + sid + "/lock", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Unlock a snapshot (allow deletion).
     *
     * @param snapshotId Snapshot ID to unlock
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with unlock confirmation
     */
    public static CompletableFuture<Map<String, Object>> unlockSnapshot(
        String snapshotId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(snapshotId, "snapshotId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/snapshots/" + sid + "/unlock", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Clone a snapshot to create a new snapshot with a different name.
     *
     * @param snapshotId Snapshot ID to clone
     * @param name Name for the cloned snapshot
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with new snapshot_id
     */
    public static CompletableFuture<Map<String, Object>> cloneSnapshot(
        String snapshotId,
        String name,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(snapshotId, "snapshotId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }
        return makeRequest("POST", "/snapshots/" + sid + "/clone", creds[0], creds[1], data);
    }

    // ========================================================================
    // Key Validation API
    // ========================================================================

    /**
     * Validate API key credentials.
     *
     * @param publicKey API public key to validate
     * @param secretKey API secret key to validate
     * @return CompletableFuture containing response map with validation result (valid, tier, etc.)
     */
    public static CompletableFuture<Map<String, Object>> validateKeys(
        String publicKey,
        String secretKey
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/keys/validate", creds[0], creds[1], new LinkedHashMap<>());
    }

    // ========================================================================
    // Image Generation API
    // ========================================================================

    /**
     * Generate images from text prompt using AI.
     *
     * @param prompt Text description of the image to generate
     * @param model Model to use (optional, can be null)
     * @param size Image size (e.g., "1024x1024")
     * @param quality "standard" or "hd"
     * @param n Number of images to generate
     * @param publicKey API public key (optional)
     * @param secretKey API secret key (optional)
     * @return CompletableFuture containing Map with "images" (List of base64/URLs) and "created_at"
     */
    public static CompletableFuture<Map<String, Object>> image(
        String prompt,
        String model,
        String size,
        String quality,
        int n,
        String publicKey,
        String secretKey
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);

        String finalSize = (size == null) ? "1024x1024" : size;
        String finalQuality = (quality == null) ? "standard" : quality;
        int finalN = (n <= 0) ? 1 : n;

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("prompt", prompt);
        data.put("size", finalSize);
        data.put("quality", finalQuality);
        data.put("n", finalN);
        if (model != null && !model.isEmpty()) {
            data.put("model", model);
        }

        return makeRequest("POST", "/image", creds[0], creds[1], data);
    }

    // ========================================================================
    // HTTP Request Helpers
    // ========================================================================

    /**
     * Make an HTTP request with a specified method (supports PATCH).
     */
    private static CompletableFuture<Map<String, Object>> makeRequestWithMethod(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) {
        return CompletableFuture.supplyAsync(() -> {
            try {
                return makeRequestSyncWithMethod(method, path, publicKey, secretKey, data);
            } catch (IOException e) {
                throw new CompletionException(e);
            }
        }, executor);
    }

    private static Map<String, Object> makeRequestSyncWithMethod(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) throws IOException {
        String url = API_BASE + path;
        long timestamp = System.currentTimeMillis() / 1000;
        String body = (data != null) ? mapToJson(data) : "";

        String signature = signRequest(secretKey, timestamp, method, path, data != null ? body : null);

        // HttpURLConnection refuses PATCH (ProtocolException); java.net.http.HttpClient
        // sends any method, with exactly the body we signed.
        java.net.http.HttpRequest.BodyPublisher publisher = data != null
            ? java.net.http.HttpRequest.BodyPublishers.ofString(body, StandardCharsets.UTF_8)
            : java.net.http.HttpRequest.BodyPublishers.noBody();
        java.net.http.HttpRequest request = java.net.http.HttpRequest.newBuilder(java.net.URI.create(url))
            .timeout(java.time.Duration.ofMillis(DEFAULT_TIMEOUT_MS))
            .header("Authorization", "Bearer " + publicKey)
            .header("X-Timestamp", String.valueOf(timestamp))
            .header("X-Signature", signature)
            .header("Content-Type", "application/json")
            .method(method, publisher)
            .build();
        java.net.http.HttpResponse<String> response;
        try {
            response = java.net.http.HttpClient.newBuilder()
                .connectTimeout(java.time.Duration.ofMillis(DEFAULT_TIMEOUT_MS))
                .followRedirects(java.net.http.HttpClient.Redirect.NEVER)
                .build()
                .send(request, java.net.http.HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IOException("Request interrupted", e);
        }

        int responseCode = response.statusCode();
        String responseBody = response.body();

        if (responseCode < 200 || responseCode >= 300) {
            throw ApiException.fromResponse(responseCode, responseBody,
                response.headers().firstValue("Retry-After").orElse(null));
        }

        return parseJson(responseBody);
    }

    /**
     * Shutdown the executor services used by this class.
     * Call this when your application is shutting down.
     */
    public static void shutdown() {
        executor.shutdown();
        scheduler.shutdown();
    }

    /**
     * Shutdown the executor services and wait for termination.
     *
     * @param timeoutMs Maximum time to wait for termination
     * @return true if all tasks completed, false if timeout elapsed
     */
    public static boolean shutdownAndWait(long timeoutMs) {
        executor.shutdown();
        scheduler.shutdown();
        try {
            boolean executorDone = executor.awaitTermination(timeoutMs / 2, TimeUnit.MILLISECONDS);
            boolean schedulerDone = scheduler.awaitTermination(timeoutMs / 2, TimeUnit.MILLISECONDS);
            return executorDone && schedulerDone;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return false;
        }
    }

    // ========================================================================
    // CLI Implementation
    // ========================================================================

    /**
     * CLI entry point.
     */
    public static void main(String[] args) {
        try {
            cliMain(args);
        } catch (Exception e) {
            ApiException api = findApiException(e);
            if (api != null) {
                // 402/403 credit and 429 limits: our API message, top-up URL, retry hint
                System.err.println(api.formatHint());
                System.exit(1);
            }
            System.err.println("Error: " + e.getMessage());
            System.exit(1);
        }
    }

    /** Subcommands whose own options follow them on the command line. */
    private static final Set<String> SUBCOMMANDS = new HashSet<>(Arrays.asList(
        "session", "service", "snapshot"));

    /**
     * CLI main implementation.
     */
    public static void cliMain(String[] args) throws Exception {
        if (args.length == 0) {
            printHelp();
            System.exit(0);
        }

        // Parse global options
        String publicKey = null;
        String secretKey = null;
        String language = null;
        String networkMode = "zerotrust";
        String targetOs = null;
        int vcpu = 1;
        List<String> envVars = new ArrayList<>();
        List<String> files = new ArrayList<>();
        List<String> positionalArgs = new ArrayList<>();
        boolean showHelp = false;

        int i = 0;
        while (i < args.length) {
            String arg = args[i];
            if (arg.equals("-h") || arg.equals("--help")) {
                showHelp = true;
                i++;
            } else if (!positionalArgs.isEmpty() && SUBCOMMANDS.contains(positionalArgs.get(0))) {
                // After a subcommand, its options belong to its handler (CLI_SPEC.md)
                positionalArgs.add(arg);
                i++;
            } else if (arg.equals("-s") || arg.equals("--shell")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -s/--shell requires an argument");
                    System.exit(2);
                }
                language = args[++i];
                i++;
            } else if (arg.equals("-p") || arg.equals("--public-key")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -p/--public-key requires an argument");
                    System.exit(2);
                }
                publicKey = args[++i];
                i++;
            } else if (arg.equals("-k") || arg.equals("--secret-key")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -k/--secret-key requires an argument");
                    System.exit(2);
                }
                secretKey = args[++i];
                i++;
            } else if (arg.equals("-n") || arg.equals("--network")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -n/--network requires an argument");
                    System.exit(2);
                }
                networkMode = args[++i];
                i++;
            } else if (arg.equals("--os") || arg.startsWith("--os=")) {
                if (arg.equals("--os")) {
                    if (i + 1 >= args.length) {
                        System.err.println("Error: --os requires a value: linux or freebsd");
                        System.exit(2);
                    }
                    targetOs = args[++i];
                } else {
                    targetOs = arg.substring("--os=".length());
                }
                if (targetOs.isEmpty()) {
                    System.err.println("Error: --os requires a value: linux or freebsd");
                    System.exit(2);
                }
                try {
                    targetOs = normalizeOs(targetOs);
                } catch (IllegalArgumentException e) {
                    System.err.println("Error: invalid --os '" + targetOs + "' (expected linux or freebsd)");
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("-v") || arg.equals("--vcpu")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -v/--vcpu requires an argument");
                    System.exit(2);
                }
                vcpu = Integer.parseInt(args[++i]);
                i++;
            } else if (arg.equals("-e") || arg.equals("--env")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -e/--env requires an argument");
                    System.exit(2);
                }
                envVars.add(args[++i]);
                i++;
            } else if (arg.equals("-f") || arg.equals("--file")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -f/--file requires an argument");
                    System.exit(2);
                }
                files.add(args[++i]);
                i++;
            } else if (arg.startsWith("-")) {
                System.err.println("Error: Unknown option: " + arg);
                System.exit(2);
            } else {
                positionalArgs.add(arg);
                i++;
            }
        }

        if (showHelp || positionalArgs.isEmpty()) {
            printHelp();
            System.exit(0);
        }

        String command = positionalArgs.get(0);

        try {
            // Route to subcommand handlers
            switch (command) {
                case "session":
                    handleSession(positionalArgs, publicKey, secretKey, networkMode, vcpu, language, targetOs);
                    break;
                case "service":
                    handleService(positionalArgs, publicKey, secretKey, networkMode, vcpu, envVars, targetOs);
                    break;
                case "snapshot":
                    handleSnapshot(positionalArgs, publicKey, secretKey);
                    break;
                case "key":
                    handleKey(publicKey, secretKey);
                    break;
                default:
                    // Default: execute code
                    handleExecute(positionalArgs, publicKey, secretKey, language, networkMode, vcpu, envVars, files, targetOs);
                    break;
            }
        } finally {
            shutdown();
        }
    }

    private static void printHelp() {
        System.out.println("UnsandboxAsync - unsandbox.com CLI (Java Asynchronous SDK)");
        System.out.println();
        System.out.println("Usage:");
        System.out.println("  java UnsandboxAsync [options] <source_file>        Execute code file");
        System.out.println("  java UnsandboxAsync [options] -s LANG 'code'       Execute inline code");
        System.out.println("  java UnsandboxAsync session [options]              Interactive session");
        System.out.println("  java UnsandboxAsync service [options]              Manage services");
        System.out.println("  java UnsandboxAsync snapshot [options]             Manage snapshots");
        System.out.println("  java UnsandboxAsync key                            Check API key");
        System.out.println();
        System.out.println("Global Options:");
        System.out.println("  -s, --shell LANG      Language for inline code");
        System.out.println("  -e, --env KEY=VAL     Set environment variable");
        System.out.println("  -f, --file FILE       Add input file to /tmp/");
        System.out.println("  -p, --public-key KEY  API public key");
        System.out.println("  -k, --secret-key KEY  API secret key");
        System.out.println("  -n, --network MODE    Network: zerotrust or semitrusted");
        System.out.println("  --os OS               Target OS: linux (default) or freebsd (execute, session, service)");
        System.out.println("  -v, --vcpu N          vCPU count (1-8)");
        System.out.println("  -h, --help            Show help");
        System.out.println();
        System.out.println("Session Options:");
        System.out.println("  --list, -l            List active sessions");
        System.out.println("  --attach ID           Reconnect to session");
        System.out.println("  --kill ID             Terminate session");
        System.out.println("  --freeze ID           Pause session");
        System.out.println("  --unfreeze ID         Resume session");
        System.out.println("  --boost ID            Add resources");
        System.out.println("  --unboost ID          Remove boost");
        System.out.println("  --snapshot ID         Create snapshot");
        System.out.println("  --tmux                Enable persistence with tmux");
        System.out.println("  --screen              Enable persistence with screen");
        System.out.println("  --shell SHELL         Shell/REPL to use");
        System.out.println();
        System.out.println("Service Options:");
        System.out.println("  --list, -l            List all services");
        System.out.println("  --name NAME           Service name (creates new)");
        System.out.println("  --ports PORTS         Comma-separated ports");
        System.out.println("  --bootstrap CMD       Bootstrap command");
        System.out.println("  --info ID             Get service details");
        System.out.println("  --logs ID             Get all logs");
        System.out.println("  --freeze ID           Pause service");
        System.out.println("  --unfreeze ID         Resume service");
        System.out.println("  --destroy ID          Delete service");
        System.out.println("  --lock ID             Prevent deletion");
        System.out.println("  --unlock ID           Allow deletion");
        System.out.println("  --execute ID CMD      Run command in service");
        System.out.println("  --redeploy ID         Re-run bootstrap");
        System.out.println("  --snapshot ID         Create snapshot");
        System.out.println();
        System.out.println("Service Env Subcommand:");
        System.out.println("  java UnsandboxAsync service env status ID   Show vault status");
        System.out.println("  java UnsandboxAsync service env set ID      Set from stdin");
        System.out.println("  java UnsandboxAsync service env export ID   Export to stdout");
        System.out.println("  java UnsandboxAsync service env delete ID   Delete vault");
        System.out.println();
        System.out.println("Snapshot Options:");
        System.out.println("  --list, -l            List all snapshots");
        System.out.println("  --info ID             Get snapshot details");
        System.out.println("  --delete ID           Delete snapshot");
        System.out.println("  --lock ID             Prevent deletion");
        System.out.println("  --unlock ID           Allow deletion");
        System.out.println("  --clone ID            Clone snapshot");
    }

    private static void handleExecute(
        List<String> args,
        String publicKey,
        String secretKey,
        String language,
        String networkMode,
        int vcpu,
        List<String> envVars,
        List<String> files,
        String targetOs
    ) throws Exception {
        String codeOrFile = args.get(0);
        String code;

        if (language != null) {
            // Inline code mode: -s python 'print(1)'
            code = codeOrFile;
        } else {
            // File mode: script.py
            Path filePath = Paths.get(codeOrFile);
            if (!Files.exists(filePath)) {
                System.err.println("Error: File not found: " + codeOrFile);
                System.exit(1);
            }
            code = new String(Files.readAllBytes(filePath), StandardCharsets.UTF_8);
            language = detectLanguage(codeOrFile);
            if (language == null) {
                System.err.println("Error: Cannot detect language from file extension: " + codeOrFile);
                System.exit(1);
            }
        }

        Map<String, Object> result = executeCode(language, code, publicKey, secretKey, targetOs).get();

        // Print output
        Object stdout = result.get("stdout");
        if (stdout != null && !stdout.toString().isEmpty()) {
            System.out.print(stdout);
        }

        Object stderr = result.get("stderr");
        if (stderr != null && !stderr.toString().isEmpty()) {
            System.err.print(stderr);
        }

        System.out.println("---");
        Object exitCode = result.get("exit_code");
        System.out.println("Exit code: " + (exitCode != null ? exitCode : "0"));

        Object executionTime = result.get("execution_time_ms");
        if (executionTime != null) {
            System.out.println("Execution time: " + executionTime + "ms");
        }

        // Exit with the code's exit code
        if (exitCode != null && exitCode instanceof Number) {
            int code_exit = ((Number) exitCode).intValue();
            if (code_exit != 0) {
                System.exit(code_exit);
            }
        }
    }

    private static void handleSession(
        List<String> args,
        String publicKey,
        String secretKey,
        String networkMode,
        int vcpu,
        String shell,
        String targetOs
    ) throws Exception {
        // Parse session-specific options
        boolean list = false;
        String attachId = null;
        String killId = null;
        String freezeId = null;
        String unfreezeId = null;
        String boostId = null;
        String unboostId = null;
        String snapshotId = null;
        String snapshotName = null;
        boolean hot = false;
        boolean useTmux = false;
        boolean useScreen = false;

        int i = 1; // Skip "session" command
        while (i < args.size()) {
            String arg = args.get(i);
            if (arg.equals("--list") || arg.equals("-l")) {
                list = true;
                i++;
            } else if (arg.equals("--attach")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --attach requires an ID");
                    System.exit(2);
                }
                attachId = args.get(++i);
                i++;
            } else if (arg.equals("--kill")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --kill requires an ID");
                    System.exit(2);
                }
                killId = args.get(++i);
                i++;
            } else if (arg.equals("--freeze")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --freeze requires an ID");
                    System.exit(2);
                }
                freezeId = args.get(++i);
                i++;
            } else if (arg.equals("--unfreeze")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --unfreeze requires an ID");
                    System.exit(2);
                }
                unfreezeId = args.get(++i);
                i++;
            } else if (arg.equals("--boost")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --boost requires an ID");
                    System.exit(2);
                }
                boostId = args.get(++i);
                i++;
            } else if (arg.equals("--unboost")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --unboost requires an ID");
                    System.exit(2);
                }
                unboostId = args.get(++i);
                i++;
            } else if (arg.equals("--snapshot")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --snapshot requires an ID");
                    System.exit(2);
                }
                snapshotId = args.get(++i);
                i++;
            } else if (arg.equals("--snapshot-name")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --snapshot-name requires a name");
                    System.exit(2);
                }
                snapshotName = args.get(++i);
                i++;
            } else if (arg.equals("--hot")) {
                hot = true;
                i++;
            } else if (arg.equals("--tmux")) {
                useTmux = true;
                i++;
            } else if (arg.equals("--screen")) {
                useScreen = true;
                i++;
            } else if (arg.equals("--shell")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --shell requires a value");
                    System.exit(2);
                }
                shell = args.get(++i);
                i++;
            } else {
                i++;
            }
        }

        if (list) {
            List<Map<String, Object>> sessions = listSessions(publicKey, secretKey).get();
            printSessionList(sessions);
        } else if (attachId != null) {
            Map<String, Object> session = getSession(attachId, publicKey, secretKey).get();
            System.out.println("Session: " + attachId);
            printMap(session);
        } else if (killId != null) {
            deleteSession(killId, publicKey, secretKey).get();
            System.out.println("Session terminated: " + killId);
        } else if (freezeId != null) {
            freezeSession(freezeId, publicKey, secretKey).get();
            System.out.println("Session frozen: " + freezeId);
        } else if (unfreezeId != null) {
            unfreezeSession(unfreezeId, publicKey, secretKey).get();
            System.out.println("Session unfrozen: " + unfreezeId);
        } else if (boostId != null) {
            boostSession(boostId, publicKey, secretKey).get();
            System.out.println("Session boosted: " + boostId);
        } else if (unboostId != null) {
            unboostSession(unboostId, publicKey, secretKey).get();
            System.out.println("Session unboosted: " + unboostId);
        } else if (snapshotId != null) {
            String snapId = sessionSnapshot(snapshotId, publicKey, secretKey, snapshotName, hot).get();
            System.out.println("Snapshot created: " + snapId);
        } else {
            // Create new session
            Map<String, Object> opts = new LinkedHashMap<>();
            opts.put("network_mode", networkMode);
            if (vcpu > 1) {
                opts.put("vcpu", vcpu);
            }
            if (useTmux) {
                opts.put("multiplexer", "tmux");
            } else if (useScreen) {
                opts.put("multiplexer", "screen");
            }
            if (targetOs != null) {
                opts.put("os", targetOs);
            }

            Map<String, Object> result = createSession(shell != null ? shell : "bash", publicKey, secretKey, opts).get();
            System.out.println("Session created:");
            printMap(result);
        }
    }

    private static void handleService(
        List<String> args,
        String publicKey,
        String secretKey,
        String networkMode,
        int vcpu,
        List<String> envVars,
        String targetOs
    ) throws Exception {
        // Check for "env" subcommand
        if (args.size() > 1 && args.get(1).equals("env")) {
            handleServiceEnv(args, publicKey, secretKey);
            return;
        }

        // Parse service-specific options
        boolean list = false;
        String name = null;
        String ports = null;
        String bootstrap = null;
        String infoId = null;
        String logsId = null;
        String freezeId = null;
        String unfreezeId = null;
        String destroyId = null;
        String lockId = null;
        String unlockId = null;
        String executeId = null;
        String executeCmd = null;
        String redeployId = null;
        String snapshotId = null;

        int i = 1; // Skip "service" command
        while (i < args.size()) {
            String arg = args.get(i);
            if (arg.equals("--list") || arg.equals("-l")) {
                list = true;
                i++;
            } else if (arg.equals("--name")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --name requires a value");
                    System.exit(2);
                }
                name = args.get(++i);
                i++;
            } else if (arg.equals("--ports")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --ports requires a value");
                    System.exit(2);
                }
                ports = args.get(++i);
                i++;
            } else if (arg.equals("--bootstrap")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --bootstrap requires a value");
                    System.exit(2);
                }
                bootstrap = args.get(++i);
                i++;
            } else if (arg.equals("--info")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --info requires an ID");
                    System.exit(2);
                }
                infoId = args.get(++i);
                i++;
            } else if (arg.equals("--logs")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --logs requires an ID");
                    System.exit(2);
                }
                logsId = args.get(++i);
                i++;
            } else if (arg.equals("--freeze")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --freeze requires an ID");
                    System.exit(2);
                }
                freezeId = args.get(++i);
                i++;
            } else if (arg.equals("--unfreeze")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --unfreeze requires an ID");
                    System.exit(2);
                }
                unfreezeId = args.get(++i);
                i++;
            } else if (arg.equals("--destroy")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --destroy requires an ID");
                    System.exit(2);
                }
                destroyId = args.get(++i);
                i++;
            } else if (arg.equals("--lock")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --lock requires an ID");
                    System.exit(2);
                }
                lockId = args.get(++i);
                i++;
            } else if (arg.equals("--unlock")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --unlock requires an ID");
                    System.exit(2);
                }
                unlockId = args.get(++i);
                i++;
            } else if (arg.equals("--execute")) {
                if (i + 2 >= args.size()) {
                    System.err.println("Error: --execute requires ID and command");
                    System.exit(2);
                }
                executeId = args.get(++i);
                executeCmd = args.get(++i);
                i++;
            } else if (arg.equals("--redeploy")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --redeploy requires an ID");
                    System.exit(2);
                }
                redeployId = args.get(++i);
                i++;
            } else if (arg.equals("--snapshot")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --snapshot requires an ID");
                    System.exit(2);
                }
                snapshotId = args.get(++i);
                i++;
            } else {
                i++;
            }
        }

        if (list) {
            List<Map<String, Object>> services = listServices(publicKey, secretKey).get();
            printServiceList(services);
        } else if (infoId != null) {
            Map<String, Object> service = getService(infoId, publicKey, secretKey).get();
            printMap(service);
        } else if (logsId != null) {
            Map<String, Object> logs = getServiceLogs(logsId, true, publicKey, secretKey).get();
            Object content = logs.get("logs");
            if (content != null) {
                System.out.println(content);
            }
        } else if (freezeId != null) {
            freezeService(freezeId, publicKey, secretKey).get();
            System.out.println("Service frozen: " + freezeId);
        } else if (unfreezeId != null) {
            unfreezeService(unfreezeId, publicKey, secretKey).get();
            System.out.println("Service unfrozen: " + unfreezeId);
        } else if (destroyId != null) {
            deleteService(destroyId, publicKey, secretKey).get();
            System.out.println("Service destroyed: " + destroyId);
        } else if (lockId != null) {
            lockService(lockId, publicKey, secretKey).get();
            System.out.println("Service locked: " + lockId);
        } else if (unlockId != null) {
            unlockService(unlockId, publicKey, secretKey).get();
            System.out.println("Service unlocked: " + unlockId);
        } else if (executeId != null && executeCmd != null) {
            Map<String, Object> result = executeInService(executeId, executeCmd, publicKey, secretKey).get();
            Object stdout = result.get("stdout");
            if (stdout != null) {
                System.out.print(stdout);
            }
            Object stderr = result.get("stderr");
            if (stderr != null && !stderr.toString().isEmpty()) {
                System.err.print(stderr);
            }
        } else if (redeployId != null) {
            redeployService(redeployId, publicKey, secretKey).get();
            System.out.println("Service redeployed: " + redeployId);
        } else if (snapshotId != null) {
            String snapId = serviceSnapshot(snapshotId, publicKey, secretKey, null).get();
            System.out.println("Snapshot created: " + snapId);
        } else if (name != null) {
            // Create new service
            Map<String, Object> result = createService(name, ports, bootstrap, false, targetOs, publicKey, secretKey).get();
            System.out.println("Service created:");
            printMap(result);
        } else {
            System.err.println("Error: No service action specified. Use --list, --name, --info, etc.");
            System.exit(2);
        }
    }

    private static void handleServiceEnv(
        List<String> args,
        String publicKey,
        String secretKey
    ) throws Exception {
        if (args.size() < 4) {
            System.err.println("Error: service env requires action and service ID");
            System.err.println("Usage: java UnsandboxAsync service env <status|set|export|delete> <service_id>");
            System.exit(2);
        }

        String action = args.get(2);
        String serviceId = args.get(3);

        switch (action) {
            case "status":
                Map<String, Object> status = getServiceEnv(serviceId, publicKey, secretKey).get();
                printMap(status);
                break;
            case "set":
                // Read env from stdin
                Map<String, String> env = new LinkedHashMap<>();
                try (BufferedReader reader = new BufferedReader(new InputStreamReader(System.in))) {
                    String line;
                    while ((line = reader.readLine()) != null) {
                        line = line.trim();
                        if (line.isEmpty() || line.startsWith("#")) {
                            continue;
                        }
                        int eqIdx = line.indexOf('=');
                        if (eqIdx > 0) {
                            String key = line.substring(0, eqIdx);
                            String value = line.substring(eqIdx + 1);
                            env.put(key, value);
                        }
                    }
                }
                if (!env.isEmpty()) {
                    setServiceEnv(serviceId, env, publicKey, secretKey).get();
                    System.out.println("Environment set for service: " + serviceId);
                } else {
                    System.err.println("Error: No environment variables provided");
                    System.exit(1);
                }
                break;
            case "export":
                Map<String, Object> exported = exportServiceEnv(serviceId, publicKey, secretKey).get();
                Object envData = exported.get("env");
                if (envData instanceof Map) {
                    @SuppressWarnings("unchecked")
                    Map<String, Object> envMap = (Map<String, Object>) envData;
                    for (Map.Entry<String, Object> entry : envMap.entrySet()) {
                        System.out.println(entry.getKey() + "=" + entry.getValue());
                    }
                }
                break;
            case "delete":
                deleteServiceEnv(serviceId, null, publicKey, secretKey).get();
                System.out.println("Environment deleted for service: " + serviceId);
                break;
            default:
                System.err.println("Error: Unknown env action: " + action);
                System.err.println("Valid actions: status, set, export, delete");
                System.exit(2);
        }
    }

    private static void handleSnapshot(
        List<String> args,
        String publicKey,
        String secretKey
    ) throws Exception {
        // Parse snapshot-specific options
        boolean list = false;
        String infoId = null;
        String deleteId = null;
        String lockId = null;
        String unlockId = null;
        String cloneId = null;
        String cloneName = null;
        String cloneType = null;
        String clonePorts = null;

        int i = 1; // Skip "snapshot" command
        while (i < args.size()) {
            String arg = args.get(i);
            if (arg.equals("--list") || arg.equals("-l")) {
                list = true;
                i++;
            } else if (arg.equals("--info")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --info requires an ID");
                    System.exit(2);
                }
                infoId = args.get(++i);
                i++;
            } else if (arg.equals("--delete")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --delete requires an ID");
                    System.exit(2);
                }
                deleteId = args.get(++i);
                i++;
            } else if (arg.equals("--lock")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --lock requires an ID");
                    System.exit(2);
                }
                lockId = args.get(++i);
                i++;
            } else if (arg.equals("--unlock")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --unlock requires an ID");
                    System.exit(2);
                }
                unlockId = args.get(++i);
                i++;
            } else if (arg.equals("--clone")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --clone requires an ID");
                    System.exit(2);
                }
                cloneId = args.get(++i);
                i++;
            } else if (arg.equals("--name")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --name requires a value");
                    System.exit(2);
                }
                cloneName = args.get(++i);
                i++;
            } else if (arg.equals("--type")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --type requires a value");
                    System.exit(2);
                }
                cloneType = args.get(++i);
                i++;
            } else if (arg.equals("--ports")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --ports requires a value");
                    System.exit(2);
                }
                clonePorts = args.get(++i);
                i++;
            } else {
                i++;
            }
        }

        if (list) {
            List<Map<String, Object>> snapshots = listSnapshots(publicKey, secretKey).get();
            printSnapshotList(snapshots);
        } else if (infoId != null) {
            // Get snapshot info via list and filter
            List<Map<String, Object>> snapshots = listSnapshots(publicKey, secretKey).get();
            for (Map<String, Object> snap : snapshots) {
                Object id = snap.get("id");
                if (id != null && id.toString().equals(infoId)) {
                    printMap(snap);
                    return;
                }
            }
            System.err.println("Error: Snapshot not found: " + infoId);
            System.exit(1);
        } else if (deleteId != null) {
            deleteSnapshot(deleteId, publicKey, secretKey).get();
            System.out.println("Snapshot deleted: " + deleteId);
        } else if (lockId != null) {
            lockSnapshot(lockId, publicKey, secretKey).get();
            System.out.println("Snapshot locked: " + lockId);
        } else if (unlockId != null) {
            unlockSnapshot(unlockId, publicKey, secretKey).get();
            System.out.println("Snapshot unlocked: " + unlockId);
        } else if (cloneId != null) {
            Map<String, Object> result = cloneSnapshot(cloneId, cloneName, publicKey, secretKey).get();
            System.out.println("Snapshot cloned:");
            printMap(result);
        } else {
            System.err.println("Error: No snapshot action specified. Use --list, --info, --delete, etc.");
            System.exit(2);
        }
    }

    private static void handleKey(String publicKey, String secretKey) throws Exception {
        Map<String, Object> result;
        try {
            result = validateKeys(publicKey, secretKey).get();
        } catch (ExecutionException e) {
            ApiException api = findApiException(e);
            if (api == null || !(api.isCreditRequired() || api.isRateLimited())) throw e;
            // 402/403 credit and 429 limits surface our API message, top-up URL, Retry-After hint
            System.err.println(api.formatHint().replaceFirst("^Error: ", "Error: HTTP " + api.getStatusCode() + " "));
            System.exit(4);
            return;
        }
        printMap(result);
    }

    private static void printSessionList(List<Map<String, Object>> sessions) {
        System.out.printf("%-40s %-20s %-10s %-20s%n", "ID", "NAME", "STATUS", "CREATED");
        for (Map<String, Object> session : sessions) {
            String id = getStr(session, "id", "session_id");
            String name = getStr(session, "name", "container_name");
            String status = getStr(session, "status", "state");
            String created = getStr(session, "created_at", "created");
            System.out.printf("%-40s %-20s %-10s %-20s%n", id, name, status, created);
        }
    }

    private static void printServiceList(List<Map<String, Object>> services) {
        System.out.printf("%-40s %-20s %-10s %-20s%n", "ID", "NAME", "STATUS", "CREATED");
        for (Map<String, Object> service : services) {
            String id = getStr(service, "id", "service_id");
            String name = getStr(service, "name", "");
            String status = getStr(service, "state", "status");
            String created = getStr(service, "created_at", "created");
            System.out.printf("%-40s %-20s %-10s %-20s%n", id, name, status, created);
        }
    }

    private static void printSnapshotList(List<Map<String, Object>> snapshots) {
        System.out.printf("%-40s %-20s %-10s %-20s%n", "ID", "NAME", "TYPE", "CREATED");
        for (Map<String, Object> snapshot : snapshots) {
            String id = getStr(snapshot, "id", "snapshot_id");
            String name = getStr(snapshot, "name", "");
            String type = getStr(snapshot, "type", "source_type");
            String created = getStr(snapshot, "created_at", "created");
            System.out.printf("%-40s %-20s %-10s %-20s%n", id, name, type, created);
        }
    }

    private static String getStr(Map<String, Object> map, String key1, String key2) {
        Object val = map.get(key1);
        if (val != null) {
            return val.toString();
        }
        val = map.get(key2);
        if (val != null) {
            return val.toString();
        }
        return "";
    }

    private static void printMap(Map<String, Object> map) {
        for (Map.Entry<String, Object> entry : map.entrySet()) {
            System.out.println(entry.getKey() + ": " + entry.getValue());
        }
    }
}
