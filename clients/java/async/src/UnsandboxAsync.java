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
import java.nio.file.LinkOption;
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
    private static final long DEFAULT_JOB_TIMEOUT_MS = 600_000L; // 10 minutes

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

    /**
     * Thrown when a destructive operation answers HTTP 428 (sudo OTP required)
     * and no interactive TTY is available to collect the one-time code.
     */
    public static class SudoChallengeException extends RuntimeException {
        private final String challengeId;
        private final String responseBody;

        public SudoChallengeException(String challengeId, String responseBody) {
            super("Sudo OTP confirmation required (HTTP 428), but stdin is not an interactive TTY");
            this.challengeId = challengeId;
            this.responseBody = responseBody;
        }

        public String getChallengeId() {
            return challengeId;
        }

        public String getResponseBody() {
            return responseBody;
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

    private static List<Integer> parsePorts(String ports) {
        if (ports == null || ports.trim().isEmpty()) {
            throw new IllegalArgumentException("Invalid ports: must be a comma-separated list of integers in 1..65535");
        }
        List<Integer> portList = new ArrayList<>();
        for (String p : ports.split(",", -1)) {
            String t = p.trim();
            if (!t.matches("\\d+")) {
                throw new IllegalArgumentException("Invalid port: '" + t + "' (must be an integer in 1..65535)");
            }
            int port;
            try {
                port = Integer.parseInt(t);
            } catch (NumberFormatException e) {
                throw new IllegalArgumentException("Invalid port: '" + t + "' (must be an integer in 1..65535)");
            }
            if (port < 1 || port > 65535) {
                throw new IllegalArgumentException("Invalid port: " + port + " (must be in 1..65535)");
            }
            portList.add(port);
        }
        return portList;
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

    /**
     * Read a private file as UTF-8 without following symlinks. Rejects a
     * symlink or non-regular file, then opens with NOFOLLOW_LINKS (O_NOFOLLOW
     * on POSIX) so a symlink swapped in after the check is also refused.
     */
    static String readPrivateNoFollow(Path p) throws IOException {
        if (Files.isSymbolicLink(p)) {
            throw new IOException("Refusing to follow symlink: " + p);
        }
        if (!Files.isRegularFile(p, LinkOption.NOFOLLOW_LINKS)) {
            throw new IOException("Not a regular file: " + p);
        }
        try (InputStream is = Files.newInputStream(p, LinkOption.NOFOLLOW_LINKS)) {
            return new String(is.readAllBytes(), StandardCharsets.UTF_8);
        }
    }

    /**
     * Atomically write sensitive file contents with 0600 permissions using an
     * unpredictable random temp filename opened with CREATE_NEW (O_CREAT|O_EXCL),
     * refusing symlinks.
     */
    private static void writeFileAtomic0600(Path target, byte[] bytes) throws IOException {
        writeFileAtomic0600(target, bytes, true);
    }

    /**
     * Like {@link #writeFileAtomic0600(Path, byte[])}; when ensureParent is false
     * the parent directory is neither created nor chmodded (used for
     * user-specified paths such as {@code --cursor-file}).
     */
    private static void writeFileAtomic0600(Path target, byte[] bytes, boolean ensureParent) throws IOException {
        writeFileAtomic(target, bytes, ensureParent, "rw-------");
    }

    /**
     * Atomically write sensitive file contents with the given POSIX permissions
     * (e.g. {@code "rw-------"} or {@code "rwx------"}) using an unpredictable
     * random temp filename opened with CREATE_NEW (O_CREAT|O_EXCL), refusing symlinks.
     */
    private static void writeFileAtomic(Path target, byte[] bytes, boolean ensureParent, String posixPerms) throws IOException {
        Path absTarget = target.toAbsolutePath();
        if (Files.isSymbolicLink(absTarget)) {
            throw new IOException("Refusing to follow symlink: " + absTarget);
        }
        Path dir = absTarget.getParent();
        if (dir == null) {
            throw new IOException("No parent directory for: " + absTarget);
        }
        if (ensureParent) {
            ensureDir0700(dir);
        }
        byte[] rand = new byte[16];
        new java.security.SecureRandom().nextBytes(rand);
        StringBuilder hex = new StringBuilder(32);
        for (byte b : rand) {
            hex.append(String.format("%02x", b));
        }
        Path tmp = dir.resolve("." + absTarget.getFileName() + "." + hex + ".tmp");
        java.util.Set<java.nio.file.attribute.PosixFilePermission> perms =
            java.nio.file.attribute.PosixFilePermissions.fromString(posixPerms);
        boolean created = false;
        try {
            java.util.Set<? extends java.nio.file.OpenOption> opts = java.util.EnumSet.of(
                java.nio.file.StandardOpenOption.WRITE,
                java.nio.file.StandardOpenOption.CREATE_NEW
            );
            try (java.nio.channels.SeekableByteChannel ch = Files.newByteChannel(
                    tmp, opts, java.nio.file.attribute.PosixFilePermissions.asFileAttribute(perms))) {
                created = true;
                java.nio.ByteBuffer buf = java.nio.ByteBuffer.wrap(bytes);
                while (buf.hasRemaining()) {
                    ch.write(buf);
                }
            } catch (UnsupportedOperationException e) {
                try (java.nio.channels.SeekableByteChannel ch = Files.newByteChannel(tmp, opts)) {
                    created = true;
                    java.nio.ByteBuffer buf = java.nio.ByteBuffer.wrap(bytes);
                    while (buf.hasRemaining()) {
                        ch.write(buf);
                    }
                }
            }
            try {
                Files.setPosixFilePermissions(tmp, perms);
            } catch (UnsupportedOperationException ignored) {
            }
            try {
                Files.move(tmp, absTarget, java.nio.file.StandardCopyOption.REPLACE_EXISTING,
                    java.nio.file.StandardCopyOption.ATOMIC_MOVE);
            } catch (java.nio.file.AtomicMoveNotSupportedException e) {
                Files.move(tmp, absTarget, java.nio.file.StandardCopyOption.REPLACE_EXISTING);
            }
        } catch (IOException e) {
            if (created) {
                try {
                    Files.deleteIfExists(tmp);
                } catch (IOException ignored) {
                }
            }
            throw e;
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

        try (BufferedReader reader = new BufferedReader(new StringReader(readPrivateNoFollow(csvPath)))) {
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
        return resolveCredentials(publicKey, secretKey, -1);
    }

    /** Like {@link #resolveCredentials(String, String)}; accountIndex >= 0 (--account N) picks an accounts.csv row before env vars. */
    private static String[] resolveCredentials(String publicKey, String secretKey, int explicitAccount) {
        // Tier 1: Method arguments
        if (publicKey != null && !publicKey.isEmpty() && secretKey != null && !secretKey.isEmpty()) {
            return new String[]{publicKey, secretKey};
        }

        // Explicit account index (e.g. --account N from CLI)
        if (explicitAccount >= 0) {
            String[] picked = loadCredentialsFromCsv(getUnsandboxDir().resolve("accounts.csv"), explicitAccount);
            if (picked == null) {
                picked = loadCredentialsFromCsv(Paths.get("accounts.csv"), explicitAccount);
            }
            if (picked != null) {
                return picked;
            }
            throw new CredentialsException(
                "No credentials found at account index " + explicitAccount + " in accounts.csv"
            );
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
    // Sudo OTP (HTTP 428) Handling for Destructive Operations
    // ========================================================================

    /**
     * Signed request with optional sudo headers. Returns {statusCode, body, Retry-After}
     * for any status so callers can react to 428. Each call signs with a fresh timestamp.
     */
    private static Object[] makeRequestWithSudoSync(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data,
        String otp,
        String challengeId
    ) throws IOException {
        String url = API_BASE + path;
        long timestamp = System.currentTimeMillis() / 1000;
        // A GET carries no body, so it signs none; every other method signs what it sends
        boolean sendsBody = data != null && !"GET".equals(method);
        String body = sendsBody ? mapToJson(data) : "";

        String signature = signRequest(secretKey, timestamp, method, path, sendsBody ? body : null);

        HttpURLConnection conn = (HttpURLConnection) new URL(url).openConnection();
        int responseCode;
        String responseBody;
        String retryAfter;
        try {
            // Never follow redirects: HMAC and sudo headers must not leak to another host
            conn.setInstanceFollowRedirects(false);
            conn.setRequestMethod(method);
            conn.setConnectTimeout(DEFAULT_TIMEOUT_MS);
            conn.setReadTimeout(DEFAULT_TIMEOUT_MS);
            conn.setRequestProperty("Authorization", "Bearer " + publicKey);
            conn.setRequestProperty("X-Timestamp", String.valueOf(timestamp));
            conn.setRequestProperty("X-Signature", signature);
            conn.setRequestProperty("Content-Type", "application/json");
            if (otp != null) {
                conn.setRequestProperty("X-Sudo-OTP", otp);
                conn.setRequestProperty("X-Sudo-Challenge", challengeId != null ? challengeId : "");
            }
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
        return new Object[]{responseCode, responseBody, retryAfter};
    }

    /**
     * Answer a 428 sudo challenge: prompt for our emailed one-time code on an
     * interactive TTY and retry once with X-Sudo-OTP / X-Sudo-Challenge.
     * Without a TTY, throws SudoChallengeException instead of hanging on stdin.
     */
    private static Object[] handleSudoChallenge(
        String responseBody,
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) throws IOException {
        String challengeId = "";
        Object cid = parseErrorBody(responseBody).get("challenge_id");
        if (cid != null) {
            challengeId = cid.toString();
        }
        if (!stdinIsTerminal()) {
            throw new SudoChallengeException(challengeId, responseBody);
        }
        System.err.println("\033[33mConfirmation required. Check your email for a one-time code.\033[0m");
        System.err.print("Enter OTP: ");
        System.err.flush();
        String line = new BufferedReader(new InputStreamReader(System.in, StandardCharsets.UTF_8)).readLine();
        String otp = line != null ? line.trim() : "";
        if (otp.isEmpty()) {
            throw new IllegalStateException("Operation cancelled - no OTP provided");
        }
        return makeRequestWithSudoSync(method, path, publicKey, secretKey, data, otp, challengeId);
    }

    /** Blocking destructive request: on 428, collect the sudo OTP and retry. */
    private static Map<String, Object> makeDestructiveRequestSync(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) throws IOException {
        Object[] resp = makeRequestWithSudoSync(method, path, publicKey, secretKey, data, null, null);
        if ((Integer) resp[0] == 428) {
            resp = handleSudoChallenge((String) resp[1], method, path, publicKey, secretKey, data);
        }
        int code = (Integer) resp[0];
        String body = (String) resp[1];
        if (code < 200 || code >= 300) {
            throw ApiException.fromResponse(code, body, (String) resp[2]);
        }
        return parseJson(body);
    }

    /**
     * Destructive operation (delete / unlock) with 428 sudo OTP handling.
     * If our API answers 428, prompts for the emailed OTP and retries.
     */
    private static CompletableFuture<Map<String, Object>> makeDestructiveRequest(
        String method,
        String path,
        String publicKey,
        String secretKey,
        Map<String, Object> data
    ) {
        return CompletableFuture.supplyAsync(() -> {
            try {
                return makeDestructiveRequestSync(method, path, publicKey, secretKey, data);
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

            String content = readPrivateNoFollow(cachePath);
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
            writeFileAtomic0600(cachePath, mapToJson(data).getBytes(StandardCharsets.UTF_8));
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
        // Compound extensions first (case-insensitive): ".deno.ts" and
        // ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
        String lower = filename.toLowerCase(Locale.ROOT);
        if (lower.endsWith(".deno.ts")) {
            return "deno";
        }
        if (lower.endsWith(".dotnet.cs")) {
            return "dotnet";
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
        return executeCode(language, code, publicKey, secretKey, targetOs, null);
    }

    /**
     * Execute code with optional extra payload fields (e.g., network_mode, vcpu, env,
     * input_files, return_artifact). Reserved keys (language, code, os) are not overridden.
     */
    public static CompletableFuture<Map<String, Object>> executeCode(
        String language,
        String code,
        String publicKey,
        String secretKey,
        String targetOs,
        Map<String, Object> extra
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
        if (extra != null) {
            for (Map.Entry<String, Object> entry : extra.entrySet()) {
                String k = entry.getKey();
                if (k != null && !k.equals("language") && !k.equals("code") && !k.equals("os")
                    && entry.getValue() != null) {
                    data.put(k, entry.getValue());
                }
            }
        }

        return makeRequest("POST", "/execute", pk, sk, data)
            .thenCompose(response -> {
                Object jobIdObj = response.get("job_id");
                Object statusObj = response.get("status");
                if (jobIdObj != null) {
                    String status = statusObj != null ? statusObj.toString() : "";
                    boolean terminal = "completed".equals(status) || "failed".equals(status)
                        || "timeout".equals(status) || "cancelled".equals(status);
                    if ((!response.containsKey("stdout") && !terminal)
                        || "pending".equals(status) || "running".equals(status) || "queued".equals(status)) {
                        return waitForJob(jobIdObj.toString(), pk, sk, DEFAULT_JOB_TIMEOUT_MS);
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

        return makeRequest("POST", "/execute/async", pk, sk, data)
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
     * @param timeoutMs Maximum time to wait (<= 0 defaults to DEFAULT_JOB_TIMEOUT_MS)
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

        long effectiveTimeoutMs = timeoutMs > 0 ? timeoutMs : DEFAULT_JOB_TIMEOUT_MS;
        CompletableFuture<Map<String, Object>> result = new CompletableFuture<>();
        long startTime = System.currentTimeMillis();

        pollJob(result, jobId, pk, sk, 0, startTime, effectiveTimeoutMs, 0, 0L);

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
        final long effectiveTimeoutMs = timeoutMs > 0 ? timeoutMs : DEFAULT_JOB_TIMEOUT_MS;
        int delayIdx = Math.min(pollCount, POLL_DELAYS_MS.length - 1);
        long delayMs = overrideDelayMs > 0 ? overrideDelayMs : POLL_DELAYS_MS[delayIdx];

        scheduler.schedule(() -> {
            // Check timeout
            if (System.currentTimeMillis() - startTime > effectiveTimeoutMs) {
                result.completeExceptionally(new RuntimeException("Timeout waiting for job " + jobId));
                return;
            }

            getJob(jobId, publicKey, secretKey)
                .whenComplete((response, error) -> {
                    if (error != null) {
                        // 429: honor Retry-After, bounded; every other error propagates unchanged
                        ApiException api = findApiException(error);
                        if (api != null && api.isRateLimited() && rateLimited < MAX_RATE_LIMIT_RETRIES) {
                            pollJob(result, jobId, publicKey, secretKey, pollCount, startTime, effectiveTimeoutMs,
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
                            // Terminal jobs may nest stdout/stderr/exit_code under "result":
                            // flatten into a shallow copy, keeping top-level status/job_id.
                            if (!response.containsKey("stdout") && response.get("result") instanceof Map) {
                                Map<String, Object> flat = new HashMap<>(response);
                                for (Map.Entry<?, ?> e : ((Map<?, ?>) response.get("result")).entrySet()) {
                                    String k = String.valueOf(e.getKey());
                                    if (!"status".equals(k) && !"job_id".equals(k)) {
                                        flat.put(k, e.getValue());
                                    }
                                }
                                result.complete(flat);
                                return;
                            }
                            result.complete(response);
                            return;
                        }
                    }

                    // Still running, schedule next poll
                    pollJob(result, jobId, publicKey, secretKey, pollCount + 1, startTime, effectiveTimeoutMs, 0, 0L);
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
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("hot", ephemeral);
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }

        return makeRequest("POST", "/sessions/" + sid + "/snapshot", creds[0], creds[1], data)
            .thenApply(response -> {
                Object snapshotId = response.get("id");
                if (snapshotId == null) snapshotId = response.get("snapshot_id");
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
        return serviceSnapshot(serviceId, publicKey, secretKey, name, false);
    }

    /**
     * Create a snapshot of a service.
     *
     * @param serviceId Service ID to snapshot
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @param name Optional snapshot name
     * @param hot If true, take a live (hot) snapshot without stopping the service
     * @return CompletableFuture containing Snapshot ID
     */
    public static CompletableFuture<String> serviceSnapshot(
        String serviceId,
        String publicKey,
        String secretKey,
        String name,
        boolean hot
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("hot", hot);
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }

        return makeRequest("POST", "/services/" + sid + "/snapshot", creds[0], creds[1], data)
            .thenApply(response -> {
                Object snapshotId = response.get("id");
                if (snapshotId == null) snapshotId = response.get("snapshot_id");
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
        return makeDestructiveRequest("DELETE", "/snapshots/" + sid, creds[0], creds[1], null);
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
        return boostSession(sessionId, 2, publicKey, secretKey);
    }

    /**
     * Boost a session's resources (increase vCPU and memory).
     *
     * @param sessionId Session ID to boost
     * @param vcpu Target vCPU count (1-8)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with boost confirmation
     */
    public static CompletableFuture<Map<String, Object>> boostSession(
        String sessionId,
        int vcpu,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(sessionId, "sessionId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("vcpu", vcpu);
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
        // POST /sessions/:id/execute requires language + code (legacy "command" is rejected)
        data.put("language", "bash");
        data.put("code", command);
        final String pk = creds[0];
        final String sk = creds[1];
        // POST /sessions/:id/execute answers 202 {"job_id", "status": "pending"};
        // poll our job to a terminal status so callers receive real output.
        return makeRequest("POST", "/sessions/" + sid + "/execute", pk, sk, data)
            .thenCompose(response -> {
                Object jobIdObj = response.get("job_id");
                Object statusObj = response.get("status");
                String status = statusObj instanceof String ? (String) statusObj : "";
                boolean hasOutput = response.get("stdout") != null || response.get("output") != null;
                boolean isPending = "pending".equals(status) || "running".equals(status) || "queued".equals(status);
                if (jobIdObj instanceof String && !((String) jobIdObj).isEmpty() && (!hasOutput || isPending)) {
                    String jobId = validatePathSegment((String) jobIdObj, "jobId");
                    return waitForJob(jobId, pk, sk, DEFAULT_JOB_TIMEOUT_MS);
                }
                return CompletableFuture.completedFuture(response);
            });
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
        return createService(name, ports, bootstrap, unfreezeOnDemand, targetOs, (List<String>) null, publicKey, secretKey);
    }

    public static CompletableFuture<Map<String, Object>> createService(
        String name,
        String ports,
        String bootstrap,
        boolean unfreezeOnDemand,
        String targetOs,
        List<String> customDomains,
        String publicKey,
        String secretKey
    ) {
        return createService(name, ports, bootstrap, unfreezeOnDemand, targetOs, customDomains,
            null, null, publicKey, secretKey);
    }

    /**
     * Create a new service with a service type and/or uploaded bootstrap script.
     *
     * @param serviceType Optional service type (e.g. minecraft, tcp, udp); null = omit
     * @param bootstrapContent Optional bootstrap script body (sent as bootstrap_content); null = omit
     * @see #createService(String, String, String, boolean, String, List, String, String)
     */
    public static CompletableFuture<Map<String, Object>> createService(
        String name,
        String ports,
        String bootstrap,
        boolean unfreezeOnDemand,
        String targetOs,
        List<String> customDomains,
        String serviceType,
        String bootstrapContent,
        String publicKey,
        String secretKey
    ) {
        return createService(name, ports, bootstrap, unfreezeOnDemand, targetOs, customDomains,
            serviceType, bootstrapContent, null, null, null, null, publicKey, secretKey);
    }

    /**
     * Create a new service with optional input files, vCPU count, environment variables, and env file content.
     *
     * @param inputFiles Optional list of maps with "filename" and "content" (base64-encoded); null/empty = omit
     * @param vcpu Optional vCPU count (1-8; null or <= 0 = omit)
     * @param env Optional environment variables map (null/empty = omit)
     * @param envFile Optional .env file content (sent as env_file; null/empty = omit)
     * @see #createService(String, String, String, boolean, String, List, String, String, String, String)
     */
    public static CompletableFuture<Map<String, Object>> createService(
        String name,
        String ports,
        String bootstrap,
        boolean unfreezeOnDemand,
        String targetOs,
        List<String> customDomains,
        String serviceType,
        String bootstrapContent,
        List<Map<String, String>> inputFiles,
        Integer vcpu,
        Map<String, String> env,
        String envFile,
        String publicKey,
        String secretKey
    ) {
        return createService(name, ports, bootstrap, unfreezeOnDemand, targetOs, customDomains,
            serviceType, bootstrapContent, inputFiles, vcpu, env, envFile, null, publicKey, secretKey);
    }

    /**
     * Create a new service with optional input files, vCPU count, environment variables, env file content, and network mode.
     *
     * @param inputFiles Optional list of maps with "filename" and "content" (base64-encoded); null/empty = omit
     * @param vcpu Optional vCPU count (1-8; null or <= 0 = omit)
     * @param env Optional environment variables map (null/empty = omit)
     * @param envFile Optional .env file content (sent as env_file; null/empty = omit)
     * @param networkMode Optional network mode: "zerotrust" or "semitrusted" (null/empty = omit)
     * @see #createService(String, String, String, boolean, String, List, String, String, List, Integer, Map, String, String, String)
     */
    public static CompletableFuture<Map<String, Object>> createService(
        String name,
        String ports,
        String bootstrap,
        boolean unfreezeOnDemand,
        String targetOs,
        List<String> customDomains,
        String serviceType,
        String bootstrapContent,
        List<Map<String, String>> inputFiles,
        Integer vcpu,
        Map<String, String> env,
        String envFile,
        String networkMode,
        String publicKey,
        String secretKey
    ) {
        String os = normalizeOs(targetOs);
        String[] creds = resolveCredentials(publicKey, secretKey);

        Map<String, Object> data = new LinkedHashMap<>();
        data.put("name", name);
        if (ports != null && !ports.isEmpty()) {
            data.put("ports", parsePorts(ports));
        }
        if (bootstrap != null && !bootstrap.isEmpty()) {
            data.put("bootstrap", bootstrap);
        }
        if (bootstrapContent != null) {
            data.put("bootstrap_content", bootstrapContent);
        }
        if (serviceType != null && !serviceType.isEmpty()) {
            data.put("service_type", serviceType);
        }
        if (unfreezeOnDemand) {
            data.put("unfreeze_on_demand", true);
        }
        if (os != null) {
            data.put("os", os);
        }
        if (customDomains != null && !customDomains.isEmpty()) {
            data.put("custom_domains", new ArrayList<Object>(customDomains));
        }
        if (inputFiles != null && !inputFiles.isEmpty()) {
            data.put("input_files", inputFiles);
        }
        if (vcpu != null && vcpu > 0) {
            data.put("vcpu", vcpu);
        }
        if (env != null && !env.isEmpty()) {
            data.put("env", env);
        }
        if (envFile != null && !envFile.isEmpty()) {
            data.put("env_file", envFile);
        }
        if (networkMode != null && !networkMode.isEmpty()) {
            data.put("network_mode", networkMode);
        }

        return makeRequest("POST", "/services", creds[0], creds[1], data);
    }

    /**
     * Update a service's custom domains (PUT /services/{id}/domains).
     *
     * @param action "custom_domains" (replace), "add" (merge), or "remove" (subtract)
     */
    public static CompletableFuture<Map<String, Object>> updateServiceDomains(
        String serviceId,
        List<String> domains,
        String action,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String key = (action == null || action.isEmpty()) ? "custom_domains" : action;
        if (!key.equals("custom_domains") && !key.equals("add") && !key.equals("remove")) {
            throw new IllegalArgumentException("action must be custom_domains, add, or remove");
        }
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put(key, domains != null ? new ArrayList<Object>(domains) : new ArrayList<Object>());
        return makeRequest("PUT", "/services/" + sid + "/domains", creds[0], creds[1], data);
    }

    /**
     * Resize a service (change vCPU allocation).
     */
    public static CompletableFuture<Map<String, Object>> resizeService(
        String serviceId,
        int vcpu,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("vcpu", vcpu);
        return makeRequestWithMethod("PATCH", "/services/" + sid, creds[0], creds[1], data);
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
        return makeDestructiveRequest("DELETE", "/services/" + sid, creds[0], creds[1], null);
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
        return makeDestructiveRequest("POST", "/services/" + sid + "/unlock", creds[0], creds[1], new LinkedHashMap<>());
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
        return redeployService(serviceId, null, null, null, publicKey, secretKey);
    }

    /**
     * Redeploy a service (re-run bootstrap script) with optional input files.
     *
     * @param serviceId Service ID to redeploy
     * @param inputFiles Optional list of maps with "filename" and "content" (base64-encoded)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with redeploy confirmation
     */
    public static CompletableFuture<Map<String, Object>> redeployService(
        String serviceId,
        List<Map<String, String>> inputFiles,
        String publicKey,
        String secretKey
    ) {
        return redeployService(serviceId, null, null, inputFiles, publicKey, secretKey);
    }

    /**
     * Redeploy a service (re-run bootstrap script) with optional bootstrap and input files.
     *
     * @param serviceId Service ID to redeploy
     * @param bootstrap Optional bootstrap command or inline script
     * @param bootstrapContent Optional bootstrap file content (UTF-8)
     * @param inputFiles Optional list of maps with "filename" and "content" (base64-encoded)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with redeploy confirmation
     */
    public static CompletableFuture<Map<String, Object>> redeployService(
        String serviceId,
        String bootstrap,
        String bootstrapContent,
        List<Map<String, String>> inputFiles,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(serviceId, "serviceId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        if (bootstrap != null && !bootstrap.isEmpty()) {
            data.put("bootstrap", bootstrap);
        }
        if (bootstrapContent != null && !bootstrapContent.isEmpty()) {
            data.put("bootstrap_content", bootstrapContent);
        }
        if (inputFiles != null && !inputFiles.isEmpty()) {
            data.put("input_files", inputFiles);
        }
        return makeRequest("POST", "/services/" + sid + "/redeploy", creds[0], creds[1], data);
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
        final String pk = creds[0];
        final String sk = creds[1];
        // POST /services/:id/execute answers 202 {"job_id", "status": "pending"};
        // poll our job to a terminal status so callers receive real output.
        return makeRequest("POST", "/services/" + sid + "/execute", pk, sk, data)
            .thenCompose(response -> {
                Object jobIdObj = response.get("job_id");
                if (jobIdObj instanceof String && !((String) jobIdObj).isEmpty()
                        && response.get("stdout") == null) {
                    String jobId = validatePathSegment((String) jobIdObj, "jobId");
                    return waitForJob(jobId, pk, sk, DEFAULT_JOB_TIMEOUT_MS);
                }
                return CompletableFuture.completedFuture(response);
            });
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
        if (ports != null && !ports.isEmpty()) {
            List<Object> portList = new ArrayList<>();
            for (Integer p : ports) {
                if (p == null || p < 1 || p > 65535) {
                    throw new IllegalArgumentException("ports must contain integers between 1 and 65535");
                }
                portList.add(p);
            }
            data.put("ports", portList);
        }
        if (vcpu != null) {
            if (vcpu < 1 || vcpu > 8) {
                throw new IllegalArgumentException("vcpu must be between 1 and 8");
            }
            data.put("vcpu", vcpu);
        }
        if (network != null && !network.isEmpty()) {
            if (!network.equals("zerotrust") && !network.equals("semitrusted")) {
                throw new IllegalArgumentException("network_mode must be zerotrust or semitrusted");
            }
            data.put("network_mode", network);
        }
        if (start != null) data.put("start", start);
        return data;
    }

    /** Validate max_unattended is null or an integer in 1..100. */
    private static Integer validateMaxUnattended(Integer maxUnattended) {
        if (maxUnattended == null) {
            return null;
        }
        if (maxUnattended < 1 || maxUnattended > 100) {
            throw new IllegalArgumentException("max_unattended must be an integer between 1 and 100");
        }
        return maxUnattended;
    }

    /** Body for PUT /services/{id}/cron: one entry (+ max_unattended when non-null). */
    private static Map<String, Object> serviceCronSetBody(String schedule, String command, Integer maxUnattended) {
        if (schedule == null || schedule.trim().isEmpty() || command == null || command.trim().isEmpty()) {
            throw new IllegalArgumentException("Schedule and command are required");
        }
        Integer validatedMax = validateMaxUnattended(maxUnattended);
        Map<String, Object> entry = new LinkedHashMap<>();
        entry.put("schedule", schedule);
        entry.put("command", command);
        List<Object> entries = new ArrayList<>();
        entries.add(entry);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("entries", entries);
        if (validatedMax != null) {
            data.put("max_unattended", validatedMax);
        }
        return data;
    }

    /** Body for PUT /services/{id}/cron that re-reads /etc/crontabs/root in the service. */
    private static Map<String, Object> serviceCronSyncBody(Integer maxUnattended) {
        Integer validatedMax = validateMaxUnattended(maxUnattended);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("sync_crontab", true);
        if (validatedMax != null) {
            data.put("max_unattended", validatedMax);
        }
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
        Map<String, Object> body = serviceForkBody(name, ports, vcpu, network, start);
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/services/" + sid + "/fork", creds[0], creds[1], body);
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
        Map<String, Object> body = serviceCronSyncBody(maxUnattended);
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("PUT", "/services/" + sid + "/cron", creds[0], creds[1], body);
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
        return makeDestructiveRequest("POST", "/snapshots/" + sid + "/unlock", creds[0], creds[1], new LinkedHashMap<>());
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
    /** Get details of a specific snapshot (GET /snapshots/{id}). */
    public static CompletableFuture<Map<String, Object>> getSnapshot(
        String snapshotId,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(snapshotId, "snapshotId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/snapshots/" + sid, creds[0], creds[1], null);
    }

    public static CompletableFuture<Map<String, Object>> cloneSnapshot(
        String snapshotId,
        String name,
        String publicKey,
        String secretKey
    ) {
        return cloneSnapshot(snapshotId, null, name, null, null, publicKey, secretKey);
    }

    /**
     * Clone a snapshot into a new session or service (POST /snapshots/{id}/clone).
     */
    public static CompletableFuture<Map<String, Object>> cloneSnapshot(
        String snapshotId,
        String type,
        String name,
        String ports,
        String shell,
        String publicKey,
        String secretKey
    ) {
        String sid = validatePathSegment(snapshotId, "snapshotId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        if (type != null && !type.isEmpty()) {
            data.put("type", type);
        }
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }
        if (ports != null && !ports.isEmpty()) {
            data.put("ports", parsePorts(ports));
        }
        if (shell != null && !shell.isEmpty()) {
            data.put("shell", shell);
        }
        return makeRequest("POST", "/snapshots/" + sid + "/clone", creds[0], creds[1], data);
    }

    // ========================================================================
    // Images API Methods (LXD Container Images)
    // ========================================================================

    /**
     * Publish a service or snapshot as a portable LXD image (POST /images).
     *
     * @param sourceType Source type: "service" or "snapshot"
     * @param sourceId ID of the service or snapshot to publish
     * @param name Optional name for the image
     * @param description Optional description for the image
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing response map with image id
     */
    public static CompletableFuture<Map<String, Object>> imagePublish(
        String sourceType,
        String sourceId,
        String name,
        String description,
        String publicKey,
        String secretKey
    ) {
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("source_type", sourceType);
        data.put("source_id", sourceId);
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }
        if (description != null && !description.isEmpty()) {
            data.put("description", description);
        }
        return makeRequest("POST", "/images", creds[0], creds[1], data);
    }

    /**
     * List images accessible to this API key (GET /images or /images/{filterType}).
     *
     * @param filterType Optional filter: "owned", "shared", "public", or null for all
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture containing list of image maps
     */
    @SuppressWarnings("unchecked")
    public static CompletableFuture<List<Map<String, Object>>> listImages(
        String filterType,
        String publicKey,
        String secretKey
    ) {
        String path = "/images";
        if (filterType != null && !filterType.isEmpty()) {
            path = "/images/" + validatePathSegment(filterType, "filterType");
        }
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", path, creds[0], creds[1], null).thenApply(response -> {
            List<Map<String, Object>> result = new ArrayList<>();
            Object images = response.get("images");
            if (images instanceof List) {
                for (Object item : (List<?>) images) {
                    if (item instanceof Map) {
                        result.add((Map<String, Object>) item);
                    }
                }
            }
            return result;
        });
    }

    /** List images owned by this API key (GET /images/owned). */
    public static CompletableFuture<List<Map<String, Object>>> listOwnedImages(
        String publicKey,
        String secretKey
    ) {
        return listImages("owned", publicKey, secretKey);
    }

    /** List images shared with this API key (GET /images/shared). */
    public static CompletableFuture<List<Map<String, Object>>> listSharedImages(
        String publicKey,
        String secretKey
    ) {
        return listImages("shared", publicKey, secretKey);
    }

    /** List public images (GET /images/public). */
    public static CompletableFuture<List<Map<String, Object>>> listPublicImages(
        String publicKey,
        String secretKey
    ) {
        return listImages("public", publicKey, secretKey);
    }

    /** Get details of a specific image (GET /images/{id}). */
    public static CompletableFuture<Map<String, Object>> getImage(
        String imageId,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/images/" + iid, creds[0], creds[1], null);
    }

    /** Delete an image (DELETE /images/{id}); prompts for sudo OTP on HTTP 428. */
    public static CompletableFuture<Map<String, Object>> deleteImage(
        String imageId,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeDestructiveRequest("DELETE", "/images/" + iid, creds[0], creds[1], null);
    }

    /** Lock an image to prevent deletion (POST /images/{id}/lock). */
    public static CompletableFuture<Map<String, Object>> lockImage(
        String imageId,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("POST", "/images/" + iid + "/lock", creds[0], creds[1], new LinkedHashMap<>());
    }

    /** Unlock an image (POST /images/{id}/unlock); prompts for sudo OTP on HTTP 428. */
    public static CompletableFuture<Map<String, Object>> unlockImage(
        String imageId,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeDestructiveRequest("POST", "/images/" + iid + "/unlock", creds[0], creds[1], new LinkedHashMap<>());
    }

    /**
     * Set image visibility (POST /images/{id}/visibility).
     *
     * @param visibility One of "private", "unlisted", "public"
     */
    public static CompletableFuture<Map<String, Object>> setImageVisibility(
        String imageId,
        String visibility,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        if (!"private".equals(visibility) && !"unlisted".equals(visibility) && !"public".equals(visibility)) {
            throw new IllegalArgumentException("Invalid visibility: must be private, unlisted, or public");
        }
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("visibility", visibility);
        return makeRequest("POST", "/images/" + iid + "/visibility", creds[0], creds[1], data);
    }

    /** Grant another API key access to an image (POST /images/{id}/grant). */
    public static CompletableFuture<Map<String, Object>> grantImageAccess(
        String imageId,
        String trustedApiKey,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("api_key", trustedApiKey);
        return makeRequest("POST", "/images/" + iid + "/grant", creds[0], creds[1], data);
    }

    /** Revoke another API key's access to an image (POST /images/{id}/revoke). */
    public static CompletableFuture<Map<String, Object>> revokeImageAccess(
        String imageId,
        String trustedApiKey,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("api_key", trustedApiKey);
        return makeRequest("POST", "/images/" + iid + "/revoke", creds[0], creds[1], data);
    }

    /** List API keys trusted for an image (GET /images/{id}/trusted). */
    public static CompletableFuture<Map<String, Object>> listImageTrusted(
        String imageId,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        return makeRequest("GET", "/images/" + iid + "/trusted", creds[0], creds[1], null);
    }

    /** Transfer image ownership to another API key (POST /images/{id}/transfer). */
    public static CompletableFuture<Map<String, Object>> transferImage(
        String imageId,
        String toApiKey,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("to_api_key", toApiKey);
        return makeDestructiveRequest("POST", "/images/" + iid + "/transfer", creds[0], creds[1], data);
    }

    /**
     * Spawn a new service from an image (POST /images/{id}/spawn).
     *
     * @param imageId Image ID to spawn from
     * @param name Optional service name
     * @param ports Optional comma-separated ports (e.g. "80,443")
     * @param bootstrap Optional bootstrap command
     * @param networkMode "zerotrust" (default when null) or "semitrusted"
     */
    public static CompletableFuture<Map<String, Object>> spawnFromImage(
        String imageId,
        String name,
        String ports,
        String bootstrap,
        String networkMode,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        List<Integer> portList = (ports != null && !ports.isEmpty()) ? parsePorts(ports) : null;
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("network_mode", (networkMode != null && !networkMode.isEmpty()) ? networkMode : "zerotrust");
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }
        if (portList != null) {
            data.put("ports", portList);
        }
        if (bootstrap != null && !bootstrap.isEmpty()) {
            data.put("bootstrap", bootstrap);
        }
        return makeRequest("POST", "/images/" + iid + "/spawn", creds[0], creds[1], data);
    }

    /** Clone an image (POST /images/{id}/clone). */
    public static CompletableFuture<Map<String, Object>> cloneImage(
        String imageId,
        String name,
        String description,
        String publicKey,
        String secretKey
    ) {
        String iid = validatePathSegment(imageId, "imageId");
        String[] creds = resolveCredentials(publicKey, secretKey);
        Map<String, Object> data = new LinkedHashMap<>();
        if (name != null && !name.isEmpty()) {
            data.put("name", name);
        }
        if (description != null && !description.isEmpty()) {
            data.put("description", description);
        }
        return makeRequest("POST", "/images/" + iid + "/clone", creds[0], creds[1], data);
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
        return makeRequest("POST", "/keys/validate", creds[0], creds[1], null);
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
    // PaaS Logs API (portal: GET /logs/{source}[/stream])
    // ========================================================================

    /**
     * Fetch batch logs from the portal: GET {portal}/logs/{source}.
     *
     * @param source Log source: "all", "api", "portal", "pool/cammy", "pool/ai"
     * @param lines Number of lines (1-10000)
     * @param since Time window: "1m", "5m", "1h", "1d" (null for server default)
     * @param grep Optional filter pattern (null for no filter)
     * @param level Optional minimum level (debug, info, notice, warning, err, crit)
     * @param publicKey Optional API key
     * @param secretKey Optional API secret
     * @return CompletableFuture with the parsed response (contains "lines")
     */
    public static CompletableFuture<Map<String, Object>> logsFetch(
        String source,
        int lines,
        String since,
        String grep,
        String level,
        String publicKey,
        String secretKey
    ) {
        return CompletableFuture.supplyAsync(() -> {
            try {
                String[] creds = resolveCredentials(publicKey, secretKey);
                String[] res = logsFetchRaw(creds, source, lines, since, grep, level);
                int code = Integer.parseInt(res[0]);
                if (code != 200) {
                    throw ApiException.fromResponse(code, res[1], res[2]);
                }
                return parseJson(res[1]);
            } catch (IOException e) {
                throw new CompletionException(e);
            }
        }, executor);
    }

    /** Batch logs without a level filter. */
    public static CompletableFuture<Map<String, Object>> logsFetch(
        String source,
        int lines,
        String since,
        String grep,
        String publicKey,
        String secretKey
    ) {
        return logsFetch(source, lines, since, grep, null, publicKey, secretKey);
    }

    /** Portal logs path: /logs/{source}[/stream]. */
    private static String logsPath(String source, boolean stream) {
        if (source == null || source.isEmpty()) {
            return "/logs/all" + (stream ? "/stream" : "");
        }
        String[] parts = source.split("/", -1);
        if (parts.length == 1) {
            return "/logs/" + validatePathSegment(parts[0], "source") + (stream ? "/stream" : "");
        }
        if (parts.length == 2 && "pool".equals(parts[0])) {
            return "/logs/pool/" + validatePathSegment(parts[1], "pool node") + (stream ? "/stream" : "");
        }
        throw new IllegalArgumentException("Invalid log source: " + source);
    }

    /** Query string from key/value pairs, percent-encoded, empty values skipped. */
    private static String logsQuery(String... kv) throws UnsupportedEncodingException {
        StringBuilder q = new StringBuilder();
        for (int i = 0; i + 1 < kv.length; i += 2) {
            if (kv[i + 1] == null || kv[i + 1].isEmpty()) continue;
            q.append(q.length() == 0 ? '?' : '&').append(kv[i]).append('=')
             .append(java.net.URLEncoder.encode(kv[i + 1], "UTF-8").replace("+", "%20"));
        }
        return q.toString();
    }

    /** Signed GET to the portal; HMAC covers the path only (server checks conn.request_path). */
    private static HttpURLConnection portalGet(String[] creds, String path, String query, int readTimeout) throws IOException {
        long timestamp = System.currentTimeMillis() / 1000;
        HttpURLConnection conn = (HttpURLConnection) new URL(PORTAL_BASE + path + query).openConnection();
        // Never follow redirects: HMAC headers must not leak to another host
        conn.setInstanceFollowRedirects(false);
        conn.setRequestMethod("GET");
        conn.setConnectTimeout(30000);
        conn.setReadTimeout(readTimeout);
        conn.setRequestProperty("Authorization", "Bearer " + creds[0]);
        conn.setRequestProperty("X-Timestamp", String.valueOf(timestamp));
        conn.setRequestProperty("X-Signature", signRequest(creds[1], timestamp, "GET", path, null));
        conn.setRequestProperty("User-Agent", "un-java-async/2.0");
        return conn;
    }

    /** Returns {status, body, Retry-After header}. */
    private static String[] logsFetchRaw(String[] creds, String source, int lines, String since, String grep, String level) throws IOException {
        String q = logsQuery("lines", String.valueOf(lines > 0 ? lines : 100), "since", since, "grep", grep, "level", level);
        HttpURLConnection conn = portalGet(creds, logsPath(source, false), q, DEFAULT_TIMEOUT_MS);
        try {
            int code = conn.getResponseCode();
            String body = readBody(code >= 400 ? conn.getErrorStream() : conn.getInputStream());
            return new String[] { String.valueOf(code), body, conn.getHeaderField("Retry-After") };
        } finally {
            conn.disconnect();
        }
    }

    /**
     * Interface for receiving streamed log lines.
     */
    public interface LogCallback {
        /**
         * Called for each log line received.
         *
         * @param source The log source (e.g., "api", "portal"; "" when unknown)
         * @param line The log line content
         */
        void onLogLine(String source, String line);
    }

    /**
     * Stream logs via SSE (one connection, no reconnect). Completes when the
     * server closes the stream: true on a clean 200 stream, false otherwise.
     */
    public static CompletableFuture<Boolean> logsStream(
        String source,
        String grep,
        LogCallback callback,
        String publicKey,
        String secretKey
    ) {
        return CompletableFuture.supplyAsync(() -> {
            String[] creds = resolveCredentials(publicKey, secretKey);
            return logsStreamOnce(creds, source, grep, null, null, callback, null) == 200;
        }, executor);
    }

    /**
     * Stream logs until cancelled, reconnecting on drops (2 s backoff doubling
     * to 30 s, since= overlap). Completes with the HTTP status that ended the
     * stream (a 4xx), or 0 when interrupted.
     */
    public static CompletableFuture<Integer> logsFollowAsync(
        String source,
        String grep,
        String level,
        LogCallback callback,
        String publicKey,
        String secretKey
    ) {
        return CompletableFuture.supplyAsync(() -> {
            String[] creds = resolveCredentials(publicKey, secretKey);
            return logsFollow(creds, source, grep, level, callback, null);
        }, executor);
    }

    /**
     * One SSE connection; returns HTTP status (0 on a network error). On a non-200
     * status, errOut (when non-null, length >= 2) receives {body, Retry-After header}.
     */
    private static int logsStreamOnce(String[] creds, String source, String grep, String level, String since,
                                      LogCallback callback, String[] errOut) {
        HttpURLConnection conn = null;
        try {
            conn = portalGet(creds, logsPath(source, true), logsQuery("grep", grep, "level", level, "since", since), 0);
            conn.setRequestProperty("Accept", "text/event-stream");
            int code = conn.getResponseCode();
            if (code != 200) {
                String errBody = readBody(conn.getErrorStream());
                if (errOut != null && errOut.length >= 2) {
                    errOut[0] = errBody;
                    errOut[1] = conn.getHeaderField("Retry-After");
                }
                return code;
            }
            try (BufferedReader reader = new BufferedReader(
                    new InputStreamReader(conn.getInputStream(), StandardCharsets.UTF_8))) {
                String line;
                while ((line = reader.readLine()) != null) {
                    if (!line.startsWith("data:")) continue;
                    String data = line.substring(5).trim();
                    if (data.isEmpty() || data.equals(":keepalive") || callback == null) continue;
                    String src = "";
                    String text = data;
                    if (data.startsWith("{")) {
                        Map<String, Object> ev;
                        try {
                            ev = parseJson(data);
                        } catch (RuntimeException e) {
                            continue;
                        }
                        if (ev == null || !(ev.get("line") instanceof String)) continue;
                        text = (String) ev.get("line");
                        src = ev.get("source") instanceof String ? (String) ev.get("source") : "";
                    }
                    callback.onLogLine(src, text);
                }
            } catch (IOException e) {
                // dropped connection: caller reconnects
            }
            return 200;
        } catch (IOException e) {
            return 0;
        } finally {
            if (conn != null) conn.disconnect();
        }
    }

    /**
     * Print a logs HTTP error: our API message, plus top-up URL on credit-required
     * 402/403 and retry hint on 429. A bare 401 with no message reads "authentication failed".
     */
    private static void printLogsHttpError(int code, String body, String retryAfter) {
        ApiException ex = new ApiException("HTTP " + code, code, body != null ? body : "", retryAfter);
        if (ex.getApiMessage() != null || ex.isCreditRequired() || code == 429) {
            System.err.println(ex.formatHint().replaceFirst("^Error: ", "Error: HTTP " + code + " — "));
        } else if (code == 401) {
            System.err.println("Error: HTTP 401 (authentication failed)");
        } else {
            System.err.println("Error: HTTP " + code);
        }
    }

    /** Return SDK version string. */
    public static String version() {
        return "4.4.0";
    }

    /** Check API health status asynchronously (GET /health). */
    public static CompletableFuture<Boolean> healthCheck() {
        return CompletableFuture.supplyAsync(() -> {
            try {
                HttpURLConnection conn = (HttpURLConnection) new URL(API_BASE + "/health").openConnection();
                try {
                    conn.setInstanceFollowRedirects(false);
                    conn.setRequestMethod("GET");
                    conn.setConnectTimeout(5000);
                    conn.setReadTimeout(5000);
                    int code = conn.getResponseCode();
                    readBody(code >= 400 ? conn.getErrorStream() : conn.getInputStream());
                    return code == 200;
                } finally {
                    conn.disconnect();
                }
            } catch (Exception e) {
                return false;
            }
        }, executor);
    }

    /** Compute lowercase hex HMAC-SHA256 signature. */
    public static String hmacSign(String secretKey, String message) {
        try {
            Mac mac = Mac.getInstance("HmacSHA256");
            SecretKeySpec secretKeySpec = new SecretKeySpec(
                secretKey.getBytes(StandardCharsets.UTF_8),
                "HmacSHA256"
            );
            mac.init(secretKeySpec);
            byte[] hash = mac.doFinal(message.getBytes(StandardCharsets.UTF_8));
            StringBuilder hexString = new StringBuilder();
            for (byte b : hash) {
                hexString.append(String.format("%02x", b));
            }
            return hexString.toString();
        } catch (Exception e) {
            return null;
        }
    }

    /**
     * Blocking follow loop (runs on the caller's thread).
     */
    public static int logsFollow(String[] creds, String source, String grep, String level, LogCallback callback) {
        return logsFollow(creds, source, grep, level, callback, null);
    }

    /**
     * Blocking follow loop (runs on the caller's thread). On a 4xx exit, errOut
     * (when non-null, length >= 2) receives {body, Retry-After header}.
     */
    public static int logsFollow(String[] creds, String source, String grep, String level, LogCallback callback,
                                 String[] errOut) {
        int delay = 2;
        final long[] lastRecv = {0};
        String since = null;
        LogCallback cb = (src, l) -> {
            lastRecv[0] = System.currentTimeMillis() / 1000;
            if (callback != null) callback.onLogLine(src, l);
        };
        while (true) {
            long start = System.currentTimeMillis() / 1000;
            int code = logsStreamOnce(creds, source, grep, level, since, cb, errOut);
            if (System.currentTimeMillis() / 1000 - start > 30) delay = 2;
            if (code >= 400 && code < 500) return code;
            try {
                Thread.sleep(delay * 1000L);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                return 0;
            }
            delay = Math.min(delay * 2, 30);
            if (lastRecv[0] > 0) {
                long gap = System.currentTimeMillis() / 1000 - lastRecv[0] + 5;
                since = Math.max(gap, 10) + "s";
            }
        }
    }

    /** Default cursor path (~/.unsandbox/paas_log_cursor), or null when HOME is unset or empty. */
    private static Path logCursorPath() {
        String home = System.getenv("HOME");
        if (home == null || home.isEmpty()) return null;
        return Paths.get(home, ".unsandbox", "paas_log_cursor");
    }

    /** Read cursor file (override, else default; symlinks refused) as a since= window, or null. */
    private static String readLogCursor(Path override) {
        try {
            Path p = override != null ? override : logCursorPath();
            if (p == null || Files.isSymbolicLink(p)) return null;
            long ts = Long.parseLong(readPrivateNoFollow(p).trim());
            if (ts <= 0) return null;
            long ago = Math.max(System.currentTimeMillis() / 1000 - ts, 5);
            return ago + "s";
        } catch (Exception e) {
            return null;
        }
    }

    /**
     * Record now in the cursor file (atomic 0600, symlinks refused). ~/.unsandbox
     * is created 0700 only for our default path; the parent of a user-specified
     * --cursor-file is never created or chmodded.
     */
    private static void writeLogCursor(Path override) {
        try {
            Path p = override != null ? override : logCursorPath();
            if (p == null) return;
            writeFileAtomic0600(p, ((System.currentTimeMillis() / 1000) + "\n").getBytes(StandardCharsets.UTF_8),
                override == null);
        } catch (Exception e) {
            // cursor is best effort
        }
    }

    private static void printPaasLogsHelp() {
        System.err.print(
            "Usage: un paas logs [options]\n\n" +
            "Fetch or stream PaaS production logs.\n\n" +
            "Sources:\n" +
            "  --all              All sources (default)\n" +
            "  --api              API server logs\n" +
            "  --portal           Portal server logs\n" +
            "  --pool NODE        Pool node logs (e.g., cammy, ai)\n" +
            "  --source SOURCE    Source string (api, portal, pool/cammy, all)\n\n" +
            "Options:\n" +
            "  --lines N, -n N    Number of lines (default: 100, max: 10000)\n" +
            "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)\n" +
            "  --grep PATTERN     Filter log lines by pattern\n" +
            "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit\n" +
            "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)\n" +
            "  --json             Output raw JSON response\n" +
            "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)\n" +
            "  --account N        Use row N of accounts.csv\n" +
            "  -p KEY             Public key\n" +
            "  -k KEY             Secret key\n" +
            "  -h                 Show this help\n\n" +
            "Requires a partner API key with log access enabled.\n");
    }

    private static int clampLines(String v) {
        int n;
        try { n = Integer.parseInt(v); } catch (NumberFormatException e) { n = 0; }
        return Math.max(1, Math.min(10000, n));
    }

    private static int parseAccountIndex(String raw) {
        if (raw == null || raw.isEmpty()) return -1;
        for (int idx = 0; idx < raw.length(); idx++) {
            char c = raw.charAt(idx);
            if (c < '0' || c > '9') return -1;
        }
        try {
            return Integer.parseInt(raw);
        } catch (NumberFormatException e) {
            return -1;
        }
    }

    /** `un paas <command>`: currently `logs`. Returns the exit code. */
    static int cmdPaas(String[] args) {
        return cmdPaas(args, -1);
    }

    static int cmdPaas(String[] args, int preAccount) {
        if (args.length < 2) {
            System.err.print("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.\n");
            return 1;
        }
        if (!args[1].equals("logs")) {
            System.err.println("Error: Unknown paas command '" + args[1] + "'");
            System.err.println("Run 'un paas' for available commands.");
            return 1;
        }
        String source = "all", since = null, grep = null, level = null, pk = null, sk = null;
        int lines = 100, account = preAccount;
        boolean follow = false, json = false;
        Path cursorFile = null;
        for (int i = 2; i < args.length; i++) {
            String a = args[i];
            boolean more = i + 1 < args.length;
            if (a.equals("-p") && more) pk = args[++i];
            else if (a.equals("-k") && more) sk = args[++i];
            else if (a.equals("--account")) {
                if (!more) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    return 1;
                }
                int parsed = parseAccountIndex(args[++i]);
                if (parsed < 0) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    return 1;
                }
                account = parsed;
            }
            else if (a.startsWith("--account=")) {
                int parsed = parseAccountIndex(a.substring("--account=".length()));
                if (parsed < 0) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    return 1;
                }
                account = parsed;
            }
            else if (a.equals("--source") && more) source = args[++i];
            else if (a.equals("--all")) source = "all";
            else if (a.equals("--api")) source = "api";
            else if (a.equals("--portal")) source = "portal";
            else if (a.equals("--pool") && more) source = "pool/" + args[++i];
            else if ((a.equals("--lines") || a.equals("-n")) && more) lines = clampLines(args[++i]);
            else if (a.equals("--since") && more) since = args[++i];
            else if (a.equals("--grep") && more) grep = args[++i];
            else if ((a.equals("--level") || a.equals("-l")) && more) level = args[++i];
            else if (a.equals("--follow") || a.equals("-f")) follow = true;
            else if (a.equals("--json")) json = true;
            else if (a.equals("--cursor-file") && more) { String v = args[++i]; if (!v.isEmpty()) cursorFile = Paths.get(v).toAbsolutePath(); }
            else if (a.startsWith("--cursor-file=")) { String v = a.substring("--cursor-file=".length()); if (!v.isEmpty()) cursorFile = Paths.get(v).toAbsolutePath(); }
            else if (a.equals("-h") || a.equals("--help")) { printPaasLogsHelp(); return 0; }
        }
        String[] creds;
        try {
            creds = resolveCredentials(pk, sk, account);
        } catch (CredentialsException e) {
            creds = null;
        }
        if (creds == null || creds[0] == null || creds[0].isEmpty()) {
            System.err.print("Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            return 1;
        }
        try {
            logsPath(source, false);
        } catch (IllegalArgumentException e) {
            System.err.println("Error: " + e.getMessage());
            return 1;
        }
        if (follow) {
            System.err.println("Streaming " + source + " logs... (Ctrl+C to stop)");
            String[] errOut = new String[2];
            int code = logsFollow(creds, source, grep, level, (src, l) -> {
                if (src.isEmpty()) System.out.println(l);
                else System.out.println(String.format("\033[36m%-12s\033[0m %s", src, l));
                System.out.flush();
            }, errOut);
            if (code != 0) printLogsHttpError(code, errOut[0], errOut[1]);
            return 1;
        }
        if (since == null || since.isEmpty()) {
            since = readLogCursor(cursorFile);
            if (since == null) since = "5m";
        }
        String[] res;
        try {
            res = logsFetchRaw(creds, source, lines, since, grep, level);
        } catch (IOException e) {
            System.err.println("Error: Network error fetching logs: " + e.getMessage());
            return 1;
        }
        int code = Integer.parseInt(res[0]);
        if (code != 200) {
            printLogsHttpError(code, res[1], res[2]);
            return 1;
        }
        writeLogCursor(cursorFile);
        if (json) {
            System.out.println(res[1]);
            return 0;
        }
        Map<String, Object> body;
        try {
            body = parseJson(res[1]);
        } catch (Exception e) {
            body = null;
        }
        if (body == null || !(body.get("lines") instanceof List)) {
            System.err.println("Error: Invalid response format");
            return 1;
        }
        for (Object e : (List<?>) body.get("lines")) {
            if (e instanceof String) {
                System.out.println((String) e);
            } else if (e instanceof Map) {
                Map<?, ?> m = (Map<?, ?>) e;
                System.out.println(String.format("\033[36m%-12s\033[0m %s", String.valueOf(m.get("source")), String.valueOf(m.get("line"))));
            }
        }
        return 0;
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
        "session", "service", "snapshot", "image", "languages"));

    /**
     * CLI main implementation.
     */
    public static void cliMain(String[] args) throws Exception {
        if (args.length == 0) {
            printHelp();
            System.exit(0);
        }

        int preIdx = 0;
        int preAccount = -1;
        while (preIdx < args.length) {
            String a = args[preIdx];
            if (a.equals("--account")) {
                if (preIdx + 1 >= args.length) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    System.exit(2);
                }
                int parsed = parseAccountIndex(args[preIdx + 1]);
                if (parsed < 0) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    System.exit(2);
                }
                preAccount = parsed;
                preIdx += 2;
            } else if (a.startsWith("--account=")) {
                int parsed = parseAccountIndex(a.substring("--account=".length()));
                if (parsed < 0) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    System.exit(2);
                }
                preAccount = parsed;
                preIdx += 1;
            } else {
                break;
            }
        }

        // paas has its own flags (-n, -l, -f mean lines/level/follow there)
        if (preIdx < args.length && args[preIdx].equals("paas")) {
            int rc = cmdPaas(Arrays.copyOfRange(args, preIdx, args.length), preAccount);
            shutdown();
            System.exit(rc);
        }

        // Parse global options
        String publicKey = null;
        String secretKey = null;
        String language = null;
        String networkMode = "zerotrust";
        boolean networkModeExplicit = false;
        String targetOs = null;
        int vcpu = 1;
        boolean vcpuExplicit = false;
        int accountIndex = -1;
        List<String> envVars = new ArrayList<>();
        List<String> files = new ArrayList<>();
        List<String> filePaths = new ArrayList<>();
        List<String> positionalArgs = new ArrayList<>();
        boolean showHelp = false;
        boolean wantArtifacts = false;
        String artifactDir = ".";
        boolean rotateKey = false;
        boolean buyCreditKey = false;
        String otpCode = null;

        int i = 0;
        while (i < args.length) {
            String arg = args[i];
            if (arg.equals("-h") || arg.equals("--help")) {
                showHelp = true;
                i++;
            } else if (!positionalArgs.isEmpty() && SUBCOMMANDS.contains(positionalArgs.get(0))) {
                // After a subcommand, its options belong to its handler (CLI_SPEC.md);
                // service also takes -f/--file and -F/--file-path, which feed input_files.
                if (positionalArgs.get(0).equals("service") && (arg.equals("-f") || arg.equals("--file"))) {
                    if (i + 1 >= args.length) {
                        System.err.println("Error: -f/--file requires an argument");
                        System.exit(2);
                    }
                    files.add(args[++i]);
                } else if (positionalArgs.get(0).equals("service") && (arg.equals("-F") || arg.equals("--file-path"))) {
                    if (i + 1 >= args.length) {
                        System.err.println("Error: -F/--file-path requires an argument");
                        System.exit(2);
                    }
                    filePaths.add(args[++i]);
                } else {
                    positionalArgs.add(arg);
                }
                i++;
            } else if (arg.equals("--account")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    System.exit(2);
                }
                accountIndex = parseAccountIndex(args[++i]);
                if (accountIndex < 0) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    System.exit(2);
                }
                i++;
            } else if (arg.startsWith("--account=")) {
                accountIndex = parseAccountIndex(arg.substring("--account=".length()));
                if (accountIndex < 0) {
                    System.err.println("Error: --account requires a non-negative integer argument");
                    System.exit(2);
                }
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
                networkModeExplicit = true;
                i++;
            } else if (arg.startsWith("--network=")) {
                networkMode = arg.substring("--network=".length());
                networkModeExplicit = true;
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
                String vcpuRaw = args[++i];
                if (!vcpuRaw.matches("[0-9]+")) {
                    System.err.println("Error: --vcpu must be an integer between 1 and 8");
                    System.exit(2);
                }
                try {
                    vcpu = Integer.parseInt(vcpuRaw);
                } catch (NumberFormatException e) {
                    System.err.println("Error: --vcpu must be an integer between 1 and 8");
                    System.exit(2);
                }
                if (vcpu < 1 || vcpu > 8) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(2);
                }
                vcpuExplicit = true;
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
            } else if (arg.equals("-F") || arg.equals("--file-path")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -F/--file-path requires an argument");
                    System.exit(2);
                }
                filePaths.add(args[++i]);
                i++;
            } else if (arg.equals("-a") || arg.equals("--artifacts")) {
                wantArtifacts = true;
                i++;
            } else if (arg.equals("-o") || arg.equals("--output")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: -o/--output requires a directory");
                    System.exit(2);
                }
                artifactDir = args[++i];
                wantArtifacts = true;
                i++;
            } else if (arg.equals("--otp") && !positionalArgs.isEmpty() && positionalArgs.get(0).equals("key")) {
                if (i + 1 >= args.length) {
                    System.err.println("Error: --otp requires an argument");
                    System.exit(2);
                }
                otpCode = args[++i];
                i++;
            } else if (arg.equals("--rotate") && !positionalArgs.isEmpty() && positionalArgs.get(0).equals("key")) {
                rotateKey = true;
                i++;
            } else if (arg.equals("--buy-credit") && !positionalArgs.isEmpty() && positionalArgs.get(0).equals("key")) {
                buyCreditKey = true;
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

        String cliPublicKey = publicKey;
        String cliSecretKey = secretKey;

        try {
            // Pre-resolve credentials so --account N is honoured by all subcommands.
            // Only resolve if explicit keys were not supplied via -p/-k flags.
            // Defer for "service" so CLI flag validation runs before network/auth.
            boolean isBuyCredit = command.equals("key") && buyCreditKey && !rotateKey;
            if (!command.equals("service")
                    && (publicKey == null || publicKey.isEmpty() || secretKey == null || secretKey.isEmpty())) {
                if (!isBuyCredit) {
                    String[] creds = resolveCredentials(publicKey, secretKey, accountIndex);
                    publicKey = creds[0];
                    secretKey = creds[1];
                } else if (accountIndex >= 0) {
                    try {
                        String[] creds = resolveCredentials(publicKey, secretKey, accountIndex);
                        publicKey = creds[0];
                        secretKey = creds[1];
                    } catch (RuntimeException e) {
                        // Missing credentials are not fatal for --buy-credit
                    }
                }
            }

            // Route to subcommand handlers
            switch (command) {
                case "session":
                    handleSession(positionalArgs, publicKey, secretKey, networkMode, vcpu, language, files, filePaths, targetOs);
                    break;
                case "service":
                    handleService(positionalArgs, publicKey, secretKey, accountIndex, networkMode, networkModeExplicit, vcpu, vcpuExplicit, envVars, files, filePaths, targetOs);
                    break;
                case "snapshot":
                    handleSnapshot(positionalArgs, publicKey, secretKey);
                    break;
                case "image":
                    handleImage(positionalArgs, publicKey, secretKey, networkMode);
                    break;
                case "key":
                    if (rotateKey) {
                        handleKeyRotate(publicKey, secretKey, otpCode, credentialsCsvPath(cliPublicKey, cliSecretKey, accountIndex));
                    } else if (buyCreditKey) {
                        // Before key validation: a portal link needs no API round trip
                        handleKeyBuyCredit(buyCreditPublicKey(publicKey, secretKey));
                    } else {
                        handleKey(publicKey, secretKey);
                    }
                    break;
                case "languages":
                    handleLanguages(positionalArgs, publicKey, secretKey);
                    break;
                default:
                    // Default: execute code
                    handleExecute(positionalArgs, publicKey, secretKey, language, networkMode, vcpu, envVars, files, filePaths, targetOs,
                        wantArtifacts, artifactDir);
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
        System.out.println("  java UnsandboxAsync image [options]                Manage images");
        System.out.println("  java UnsandboxAsync key                            Check API key");
        System.out.println("  java UnsandboxAsync key --rotate [--otp CODE]      Rotate API key secret (emailed OTP)");
        System.out.println("  java UnsandboxAsync key --buy-credit               Open portal to buy credit");
        System.out.println("  java UnsandboxAsync languages [--json]             List supported languages");
        System.out.println("  java UnsandboxAsync paas logs [options]            Fetch or stream PaaS logs (paas logs -h)");
        System.out.println();
        System.out.println("Global Options:");
        System.out.println("  --account N           Account index in accounts.csv");
        System.out.println("  -s, --shell LANG      Language for inline code");
        System.out.println("  -e, --env KEY=VAL     Set environment variable");
        System.out.println("  -f, --file FILE       Add input file to /tmp/");
        System.out.println("  -F, --file-path FILE  Add input file with path preserved");
        System.out.println("  -a, --artifacts       Return artifacts");
        System.out.println("  -o, --output DIR      Output directory for artifacts (implies -a)");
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
        System.out.println("  --domains DOMAINS     Comma-separated custom domains");
        System.out.println("  --bootstrap CMD       Bootstrap command");
        System.out.println("  --bootstrap-file FILE Upload local file as bootstrap script");
        System.out.println("  --type TYPE           Service type (minecraft/mumble/teamspeak/source/tcp/udp)");
        System.out.println("  --unfreeze-on-demand  Enable auto-unfreeze on HTTP request (with --name)");
        System.out.println("  -e, --env KEY=VAL     Set environment variable (repeatable)");
        System.out.println("  --env-file FILE       Load .env file content into service");
        System.out.println("  -v, --vcpu N          vCPU count (1-8)");
        System.out.println("  --info ID             Get service details");
        System.out.println("  --logs ID             Get all logs");
        System.out.println("  --tail ID             Get last 9000 lines of logs");
        System.out.println("  --freeze ID           Pause service");
        System.out.println("  --unfreeze ID         Resume service");
        System.out.println("  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service");
        System.out.println("  --auto-unfreeze ID    Enable auto-unfreeze on HTTP request");
        System.out.println("  --no-auto-unfreeze ID Disable auto-unfreeze on HTTP request");
        System.out.println("  --show-freeze-page ID Show freeze page when frozen");
        System.out.println("  --no-show-freeze-page ID  Return JSON error when frozen");
        System.out.println("  --destroy ID          Delete service");
        System.out.println("  --lock ID             Prevent deletion");
        System.out.println("  --unlock ID           Allow deletion");
        System.out.println("  --execute ID CMD      Run command in service");
        System.out.println("  --dump-bootstrap ID [FILE]  Dump bootstrap script");
        System.out.println("  --dump-file FILE      File to save bootstrap (with --dump-bootstrap)");
        System.out.println("  --redeploy ID         Re-run bootstrap");
        System.out.println("  --resize ID           Resize (with -v/--vcpu N, 1-8)");
        System.out.println("  --fork ID             Fork service into a new service");
        System.out.println("  --no-start            Create fork without starting it (with --fork)");
        System.out.println("  --cron ID             Get service cron configuration and recent runs");
        System.out.println("  --cron-set ID SCHEDULE COMMAND  Set service cron entry");
        System.out.println("  --cron-sync ID        Sync cron entries from /etc/crontabs/root");
        System.out.println("  --cron-clear ID       Clear all cron entries for service");
        System.out.println("  --max-unattended N    Max unattended cron runs 1-100 (with --cron-set/--cron-sync)");
        System.out.println("  --json                Output raw JSON (with --fork/--cron*)");
        System.out.println("  --add-domain ID       Add domains (requires --domains)");
        System.out.println("  --remove-domain ID    Remove domains (requires --domains)");
        System.out.println("  --set-domains ID      Replace all domains (requires --domains)");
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
        System.out.println("  --restore ID          Restore snapshot");
        System.out.println("  --clone ID            Clone snapshot");
        System.out.println();
        System.out.println("Image Options:");
        System.out.println("  --list, -l            List all images");
        System.out.println("  --owned               List images you own");
        System.out.println("  --shared              List images shared with you");
        System.out.println("  --public              List public images");
        System.out.println("  --info ID             Get image details");
        System.out.println("  --publish ID          Publish from service/snapshot (requires --source-type)");
        System.out.println("  --source-type TYPE    Source type: service or snapshot");
        System.out.println("  --description DESC    Description for published or cloned image");
        System.out.println("  --delete ID           Delete an image (sudo OTP)");
        System.out.println("  --lock ID             Lock image to prevent deletion");
        System.out.println("  --unlock ID           Unlock image (sudo OTP)");
        System.out.println("  --visibility ID MODE  Set visibility (private/unlisted/public)");
        System.out.println("  --grant ID KEY        Grant an API key access to an image");
        System.out.println("  --revoke ID KEY       Revoke an API key's access to an image");
        System.out.println("  --trusted ID          List API keys trusted for an image");
        System.out.println("  --transfer ID KEY     Transfer image ownership to another API key");
        System.out.println("  --spawn ID            Spawn service from image");
        System.out.println("  --clone ID            Clone an image");
        System.out.println("  --name NAME           Name for published/cloned image or spawned service");
        System.out.println("  --ports PORTS         Ports for spawned service (comma-separated)");
        System.out.println("  --bootstrap CMD       Bootstrap command for spawned service");
        System.out.println("  --network MODE        Network for spawned service: zerotrust or semitrusted");
        System.out.println();
        System.out.println("Key Options:");
        System.out.println("  --rotate              Rotate this key's secret (one-time code emailed to owner)");
        System.out.println("  --otp CODE            Finish a pending rotation with the emailed code");
        System.out.println("  --buy-credit          Open our portal's buy credit page in a browser");
        System.out.println();
        System.out.println("PaaS Logs Options (java UnsandboxAsync paas logs ...):");
        System.out.println("  --all | --api | --portal | --pool NODE | --source SRC");
        System.out.println("  --lines N, -n N       Number of lines (default 100, max 10000)");
        System.out.println("  --since TIME          Time window (default: since last fetch, else 5m)");
        System.out.println("  --grep PATTERN        Filter lines");
        System.out.println("  --level LVL, -l LVL   Min level: debug, info, notice, warning, err, crit");
        System.out.println("  --follow, -f          Stream via SSE with reconnect");
        System.out.println("  --json                Raw JSON output");
        System.out.println("  --cursor-file PATH    Cursor file (default: ~/.unsandbox/paas_log_cursor)");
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
        List<String> filePaths,
        String targetOs,
        boolean wantArtifacts,
        String artifactDir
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

        Map<String, Object> extra = new LinkedHashMap<>();
        if (networkMode != null && !networkMode.isEmpty()) {
            extra.put("network_mode", networkMode);
        }
        if (vcpu > 1) {
            extra.put("vcpu", vcpu);
        }
        if (envVars != null && !envVars.isEmpty()) {
            Map<String, Object> envMap = new LinkedHashMap<>();
            for (String kv : envVars) {
                int eq = kv.indexOf('=');
                if (eq <= 0) {
                    System.err.println("Error: -e/--env expects KEY=VALUE, got: " + kv);
                    System.exit(2);
                }
                envMap.put(kv.substring(0, eq), kv.substring(eq + 1));
            }
            extra.put("env", envMap);
        }
        if ((files != null && !files.isEmpty()) || (filePaths != null && !filePaths.isEmpty())) {
            List<Map<String, String>> inputFiles;
            try {
                inputFiles = buildInputFiles(files, filePaths);
            } catch (IOException e) {
                System.err.println("Error: cannot read input file: " + e.getMessage());
                System.exit(1);
                return;
            }
            if (inputFiles != null && !inputFiles.isEmpty()) {
                extra.put("input_files", inputFiles);
            }
        }
        if (wantArtifacts) {
            extra.put("return_artifact", Boolean.TRUE);
        }

        Map<String, Object> result = executeCode(language, code, publicKey, secretKey, targetOs, extra).get();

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

        int artifactFailures = 0;
        if (wantArtifacts) {
            artifactFailures = saveArtifacts(result.get("artifacts"), artifactDir);
        }

        // Exit with the code's exit code; a failed/timed-out/cancelled job never exits 0
        int rc = exitCode instanceof Number ? ((Number) exitCode).intValue() : 0;
        if (rc == 0 && isFailedJobStatus(result.get("status"))) {
            rc = 1;
        }
        if (rc != 0) {
            int finalCode = (rc == 0) ? 0 : ((rc >= 1 && rc <= 255) ? rc : 1);
            System.exit(finalCode);
        }
        if (artifactFailures > 0) {
            System.exit(1);
        }
    }

    /** True for terminal job statuses that must never exit 0. */
    private static boolean isFailedJobStatus(Object status) {
        String st = status != null ? status.toString() : "";
        return st.equals("failed") || st.equals("timeout") || st.equals("cancelled");
    }

    private static List<Map<String, String>> buildInputFiles(List<String> files, List<String> filePaths) throws IOException {
        boolean hasFiles = files != null && !files.isEmpty();
        boolean hasFilePaths = filePaths != null && !filePaths.isEmpty();
        if (!hasFiles && !hasFilePaths) {
            return null;
        }
        List<Map<String, String>> inputFiles = new ArrayList<>();
        if (hasFiles) {
            for (String fpath : files) {
                Path p = Paths.get(fpath);
                byte[] content = Files.readAllBytes(p);
                String encoded = Base64.getEncoder().encodeToString(content);
                Map<String, String> entry = new LinkedHashMap<>();
                entry.put("filename", p.getFileName().toString());
                entry.put("content", encoded);
                inputFiles.add(entry);
            }
        }
        if (hasFilePaths) {
            for (String fpath : filePaths) {
                Path p = Paths.get(fpath);
                byte[] content = Files.readAllBytes(p);
                String encoded = Base64.getEncoder().encodeToString(content);
                Map<String, String> entry = new LinkedHashMap<>();
                entry.put("filename", fpath);
                entry.put("content", encoded);
                inputFiles.add(entry);
            }
        }
        return inputFiles;
    }

    private static boolean isSafeArtifactFilename(Object nameObj) {
        if (!(nameObj instanceof String)) {
            return false;
        }
        String name = (String) nameObj;
        if (name.isEmpty() || name.equals(".") || name.equals("..") || name.startsWith("-")) {
            return false;
        }
        if (name.getBytes(StandardCharsets.UTF_8).length > 255) {
            return false;
        }
        for (int k = 0; k < name.length(); k++) {
            char c = name.charAt(k);
            if (c == '/' || c == '\\' || c < 0x20 || c == 0x7F) {
                return false;
            }
        }
        return true;
    }

    private static int saveArtifacts(Object artifactsObj, String outDir) {
        if (!(artifactsObj instanceof List)) {
            return 0;
        }
        List<?> artifacts = (List<?>) artifactsObj;
        if (artifacts.isEmpty()) {
            return 0;
        }
        Path directory = Paths.get(outDir != null && !outDir.isEmpty() ? outDir : ".");
        if (!Files.exists(directory, LinkOption.NOFOLLOW_LINKS)) {
            try {
                Files.createDirectories(directory);
            } catch (IOException e) {
                System.err.println("Error: cannot create artifact directory " + directory + ": " + e.getMessage());
                return artifacts.size();
            }
        } else if (!Files.isDirectory(directory)) {
            System.err.println("Error: artifact output path is not a directory: " + directory);
            return artifacts.size();
        }

        int failures = 0;
        for (Object item : artifacts) {
            if (!(item instanceof Map)) {
                System.err.println("Warning: skipping malformed artifact entry");
                failures++;
                continue;
            }
            Map<?, ?> artifact = (Map<?, ?>) item;
            Object filenameObj = artifact.get("filename");
            if (!isSafeArtifactFilename(filenameObj)) {
                System.err.println("Warning: skipping artifact with unsafe filename " + filenameObj);
                failures++;
                continue;
            }
            String filename = (String) filenameObj;
            Object encodedObj = artifact.get("content_base64");
            if (!(encodedObj instanceof String)) {
                encodedObj = artifact.get("content");
            }
            if (!(encodedObj instanceof String)) {
                System.err.println("Warning: skipping artifact " + filename + " with no content");
                failures++;
                continue;
            }
            byte[] data;
            try {
                data = Base64.getMimeDecoder().decode((String) encodedObj);
            } catch (IllegalArgumentException e) {
                System.err.println("Warning: skipping artifact " + filename + ": invalid base64 (" + e.getMessage() + ")");
                failures++;
                continue;
            }

            Path target = directory.resolve(filename);
            Path tmp = null;
            try {
                if (Files.isSymbolicLink(target)) {
                    throw new IOException("refusing to write through symlink");
                }
                tmp = Files.createTempFile(directory, ".un-artifact.", ".tmp");
                Files.write(tmp, data);
                try {
                    Files.move(tmp, target,
                        java.nio.file.StandardCopyOption.REPLACE_EXISTING,
                        java.nio.file.StandardCopyOption.ATOMIC_MOVE);
                } catch (java.nio.file.AtomicMoveNotSupportedException e) {
                    Files.move(tmp, target, java.nio.file.StandardCopyOption.REPLACE_EXISTING);
                }
                tmp = null;
                target.toFile().setExecutable(true, true);
                System.err.println("Saved: " + target);
            } catch (IOException e) {
                System.err.println("Error: could not write artifact " + target + ": " + e.getMessage());
                failures++;
            } finally {
                if (tmp != null) {
                    try {
                        Files.deleteIfExists(tmp);
                    } catch (IOException ignored) {
                    }
                }
            }
        }
        return failures;
    }

    private static void handleSession(
        List<String> args,
        String publicKey,
        String secretKey,
        String networkMode,
        int vcpu,
        String shell,
        List<String> files,
        List<String> filePaths,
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
        String vcpuArg = null;
        String snapshotId = null;
        String snapshotName = null;
        boolean hot = false;
        boolean useTmux = false;
        boolean useScreen = false;
        boolean audit = false;
        List<String> sessionFiles = new ArrayList<>();
        if (files != null) {
            sessionFiles.addAll(files);
        }
        List<String> sessionFilePaths = new ArrayList<>();
        if (filePaths != null) {
            sessionFilePaths.addAll(filePaths);
        }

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
            } else if (arg.equals("-v") || arg.equals("--vcpu")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -v/--vcpu requires an argument");
                    System.exit(2);
                }
                vcpuArg = args.get(++i);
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
            } else if (arg.equals("-s") || arg.equals("--shell")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -s/--shell requires a value");
                    System.exit(2);
                }
                shell = args.get(++i);
                i++;
            } else if (arg.equals("-n") || arg.equals("--network")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -n/--network requires an argument");
                    System.exit(2);
                }
                networkMode = args.get(++i);
                i++;
            } else if (arg.equals("--audit")) {
                audit = true;
                i++;
            } else if (arg.equals("-f") || arg.equals("--file")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -f/--file requires an argument");
                    System.exit(2);
                }
                sessionFiles.add(args.get(++i));
                i++;
            } else if (arg.equals("-F") || arg.equals("--file-path")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -F/--file-path requires an argument");
                    System.exit(2);
                }
                sessionFilePaths.add(args.get(++i));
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
            int boostVcpu = (vcpu != 1) ? vcpu : 2;
            if (vcpuArg != null) {
                try {
                    boostVcpu = Integer.parseInt(vcpuArg.trim());
                } catch (NumberFormatException e) {
                    boostVcpu = 0;
                }
            }
            if (boostVcpu < 1 || boostVcpu > 8) {
                System.err.println("Error: --vcpu must be between 1 and 8");
                System.exit(1);
            }
            boostSession(boostId, boostVcpu, publicKey, secretKey).get();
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
            int createVcpu = vcpu;
            if (vcpuArg != null) {
                try {
                    createVcpu = Integer.parseInt(vcpuArg.trim());
                } catch (NumberFormatException e) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(1);
                }
                if (createVcpu < 1 || createVcpu > 8) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(1);
                }
            }
            if (createVcpu > 1) {
                opts.put("vcpu", createVcpu);
            }
            if (useTmux) {
                opts.put("multiplexer", "tmux");
            } else if (useScreen) {
                opts.put("multiplexer", "screen");
            }
            if (audit) {
                opts.put("audit", true);
            }
            if (!sessionFiles.isEmpty() || !sessionFilePaths.isEmpty()) {
                List<Map<String, String>> inputFiles;
                try {
                    inputFiles = buildInputFiles(sessionFiles, sessionFilePaths);
                } catch (IOException e) {
                    System.err.println("Error: cannot read input file: " + e.getMessage());
                    System.exit(1);
                    return;
                }
                if (inputFiles != null && !inputFiles.isEmpty()) {
                    opts.put("input_files", inputFiles);
                }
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
        int accountIndex,
        String networkMode,
        boolean networkModeExplicit,
        int vcpu,
        boolean vcpuExplicit,
        List<String> envVars,
        List<String> files,
        List<String> filePaths,
        String targetOs
    ) throws Exception {
        // Check for "env" subcommand
        if (args.size() > 1 && args.get(1).equals("env")) {
            if (publicKey == null || publicKey.isEmpty() || secretKey == null || secretKey.isEmpty()) {
                String[] creds = resolveCredentials(publicKey, secretKey, accountIndex);
                publicKey = creds[0];
                secretKey = creds[1];
            }
            handleServiceEnv(args, publicKey, secretKey);
            return;
        }

        // Parse service-specific options
        boolean list = false;
        String forkId = null;
        boolean noStart = false;
        String cronId = null;
        String cronSetId = null;
        String cronSetSchedule = null;
        String cronSetCommand = null;
        String cronSyncId = null;
        String cronClearId = null;
        String maxUnattendedArg = null;
        boolean jsonOutput = false;
        String networkArg = null;
        String name = null;
        String ports = null;
        String bootstrap = null;
        String bootstrapFile = null;
        String serviceType = null;
        String infoId = null;
        String logsId = null;
        String tailId = null;
        String freezeId = null;
        String unfreezeId = null;
        String setUnfreezeOnDemandId = null;
        Boolean setUnfreezeOnDemandVal = null;
        String autoUnfreezeId = null;
        String noAutoUnfreezeId = null;
        String showFreezePageId = null;
        String noShowFreezePageId = null;
        boolean unfreezeOnDemand = false;
        String destroyId = null;
        String lockId = null;
        String unlockId = null;
        String executeId = null;
        String executeCmd = null;
        String dumpBootstrapId = null;
        String dumpFile = null;
        String redeployId = null;
        String resizeId = null;
        String vcpuArg = null;
        String snapshotId = null;
        String snapshotName = null;
        boolean hot = false;
        String domains = null;
        String setDomainsId = null;
        String addDomainId = null;
        String removeDomainId = null;
        Map<String, String> envMap = new LinkedHashMap<>();
        String envFile = null;

        if (envVars != null) {
            for (String kv : envVars) {
                int eq = kv.indexOf('=');
                if (eq <= 0) {
                    System.err.println("Error: -e/--env expects KEY=VALUE, got: " + kv);
                    System.exit(2);
                }
                envMap.put(kv.substring(0, eq), kv.substring(eq + 1));
            }
        }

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
            } else if (arg.equals("--bootstrap-file")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --bootstrap-file requires a value");
                    System.exit(2);
                }
                bootstrapFile = args.get(++i);
                i++;
            } else if (arg.equals("--type")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --type requires a value");
                    System.exit(2);
                }
                serviceType = args.get(++i);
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
            } else if (arg.equals("--tail")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --tail requires an ID");
                    System.exit(2);
                }
                tailId = args.get(++i);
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
            } else if (arg.equals("--unfreeze-on-demand")) {
                unfreezeOnDemand = true;
                i++;
            } else if (arg.equals("--set-unfreeze-on-demand")) {
                if (i + 2 >= args.size()) {
                    System.err.println("Error: --set-unfreeze-on-demand requires ID and true|false");
                    System.exit(2);
                }
                setUnfreezeOnDemandId = args.get(++i);
                String rawVal = args.get(++i);
                String lowerVal = rawVal.toLowerCase(java.util.Locale.ROOT);
                if (lowerVal.equals("true") || lowerVal.equals("1")) {
                    setUnfreezeOnDemandVal = Boolean.TRUE;
                } else if (lowerVal.equals("false") || lowerVal.equals("0")) {
                    setUnfreezeOnDemandVal = Boolean.FALSE;
                } else {
                    System.err.println("Error: --set-unfreeze-on-demand expects true|false (or 1|0), got: " + rawVal);
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("--auto-unfreeze")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --auto-unfreeze requires a service ID");
                    System.exit(2);
                }
                autoUnfreezeId = args.get(++i);
                i++;
            } else if (arg.equals("--no-auto-unfreeze")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --no-auto-unfreeze requires a service ID");
                    System.exit(2);
                }
                noAutoUnfreezeId = args.get(++i);
                i++;
            } else if (arg.equals("--show-freeze-page")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --show-freeze-page requires a service ID");
                    System.exit(2);
                }
                showFreezePageId = args.get(++i);
                i++;
            } else if (arg.equals("--no-show-freeze-page")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --no-show-freeze-page requires a service ID");
                    System.exit(2);
                }
                noShowFreezePageId = args.get(++i);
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
            } else if (arg.equals("--dump-bootstrap")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty()) {
                    System.err.println("Error: --dump-bootstrap requires an ID");
                    System.exit(2);
                }
                dumpBootstrapId = args.get(++i);
                if (i + 1 < args.size() && !args.get(i + 1).startsWith("-")) {
                    String posFile = args.get(++i);
                    if (dumpFile == null) {
                        dumpFile = posFile;
                    }
                }
                i++;
            } else if (arg.equals("--dump-file")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty()) {
                    System.err.println("Error: --dump-file requires a file path");
                    System.exit(2);
                }
                dumpFile = args.get(++i);
                i++;
            } else if (arg.startsWith("--dump-file=")) {
                dumpFile = arg.substring("--dump-file=".length());
                if (dumpFile.isEmpty()) {
                    System.err.println("Error: --dump-file requires a file path");
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("--redeploy")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --redeploy requires an ID");
                    System.exit(2);
                }
                redeployId = args.get(++i);
                i++;
            } else if (arg.equals("--resize")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --resize requires an ID");
                    System.exit(2);
                }
                resizeId = args.get(++i);
                i++;
            } else if (arg.equals("-v") || arg.equals("--vcpu")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -v/--vcpu requires an argument");
                    System.exit(2);
                }
                vcpuArg = args.get(++i);
                i++;
            } else if (arg.startsWith("--vcpu=")) {
                vcpuArg = arg.substring("--vcpu=".length());
                i++;
            } else if (arg.equals("-e") || arg.equals("--env")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -e/--env requires an argument");
                    System.exit(2);
                }
                String kv = args.get(++i);
                int eq = kv.indexOf('=');
                if (eq <= 0) {
                    System.err.println("Error: -e/--env expects KEY=VALUE, got: " + kv);
                    System.exit(2);
                }
                envMap.put(kv.substring(0, eq), kv.substring(eq + 1));
                i++;
            } else if (arg.startsWith("--env=")) {
                String kv = arg.substring("--env=".length());
                int eq = kv.indexOf('=');
                if (eq <= 0) {
                    System.err.println("Error: -e/--env expects KEY=VALUE, got: " + kv);
                    System.exit(2);
                }
                envMap.put(kv.substring(0, eq), kv.substring(eq + 1));
                i++;
            } else if (arg.equals("--env-file")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --env-file requires a value");
                    System.exit(2);
                }
                envFile = args.get(++i);
                i++;
            } else if (arg.startsWith("--env-file=")) {
                envFile = arg.substring("--env-file=".length());
                if (envFile.isEmpty()) {
                    System.err.println("Error: --env-file requires a value");
                    System.exit(2);
                }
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
            } else if (arg.equals("--domains")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --domains requires a value");
                    System.exit(2);
                }
                domains = args.get(++i);
                i++;
            } else if (arg.equals("--set-domains")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --set-domains requires an ID");
                    System.exit(2);
                }
                setDomainsId = args.get(++i);
                i++;
            } else if (arg.equals("--add-domain")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --add-domain requires an ID");
                    System.exit(2);
                }
                addDomainId = args.get(++i);
                i++;
            } else if (arg.equals("--fork")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty() || args.get(i + 1).startsWith("-")) {
                    System.err.println("Error: --fork requires a service ID");
                    System.exit(2);
                }
                forkId = args.get(++i);
                i++;
            } else if (arg.startsWith("--fork=")) {
                forkId = arg.substring("--fork=".length());
                if (forkId.isEmpty()) {
                    System.err.println("Error: --fork requires a service ID");
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("--no-start")) {
                noStart = true;
                i++;
            } else if (arg.equals("--cron")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty() || args.get(i + 1).startsWith("-")) {
                    System.err.println("Error: --cron requires a service ID");
                    System.exit(2);
                }
                cronId = args.get(++i);
                i++;
            } else if (arg.startsWith("--cron=")) {
                cronId = arg.substring("--cron=".length());
                if (cronId.isEmpty()) {
                    System.err.println("Error: --cron requires a service ID");
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("--cron-set")) {
                if (i + 3 >= args.size() || args.get(i + 1).isEmpty() || args.get(i + 1).startsWith("-")) {
                    System.err.println("Error: --cron-set requires ID, SCHEDULE, and COMMAND");
                    System.exit(2);
                }
                cronSetId = args.get(++i);
                cronSetSchedule = args.get(++i);
                cronSetCommand = args.get(++i);
                i++;
            } else if (arg.equals("--cron-sync")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty() || args.get(i + 1).startsWith("-")) {
                    System.err.println("Error: --cron-sync requires a service ID");
                    System.exit(2);
                }
                cronSyncId = args.get(++i);
                i++;
            } else if (arg.startsWith("--cron-sync=")) {
                cronSyncId = arg.substring("--cron-sync=".length());
                if (cronSyncId.isEmpty()) {
                    System.err.println("Error: --cron-sync requires a service ID");
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("--cron-clear")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty() || args.get(i + 1).startsWith("-")) {
                    System.err.println("Error: --cron-clear requires a service ID");
                    System.exit(2);
                }
                cronClearId = args.get(++i);
                i++;
            } else if (arg.startsWith("--cron-clear=")) {
                cronClearId = arg.substring("--cron-clear=".length());
                if (cronClearId.isEmpty()) {
                    System.err.println("Error: --cron-clear requires a service ID");
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("--max-unattended")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty()) {
                    System.err.println("Error: --max-unattended requires an integer between 1 and 100");
                    System.exit(2);
                }
                maxUnattendedArg = args.get(++i);
                i++;
            } else if (arg.startsWith("--max-unattended=")) {
                maxUnattendedArg = arg.substring("--max-unattended=".length());
                if (maxUnattendedArg.isEmpty()) {
                    System.err.println("Error: --max-unattended requires an integer between 1 and 100");
                    System.exit(2);
                }
                i++;
            } else if (arg.equals("--json")) {
                jsonOutput = true;
                i++;
            } else if (arg.equals("-n") || arg.equals("--network")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: -n/--network requires an argument");
                    System.exit(2);
                }
                networkArg = args.get(++i);
                i++;
            } else if (arg.startsWith("--network=")) {
                networkArg = arg.substring("--network=".length());
                i++;
            } else if (arg.startsWith("--name=")) {
                name = arg.substring("--name=".length());
                i++;
            } else if (arg.startsWith("--ports=")) {
                ports = arg.substring("--ports=".length());
                i++;
            } else if (arg.equals("--remove-domain")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --remove-domain requires an ID");
                    System.exit(2);
                }
                removeDomainId = args.get(++i);
                i++;
            } else {
                i++;
            }
        }

        int forkCronCount = 0;
        if (forkId != null) forkCronCount++;
        if (cronId != null) forkCronCount++;
        if (cronSetId != null) forkCronCount++;
        if (cronSyncId != null) forkCronCount++;
        if (cronClearId != null) forkCronCount++;
        if (forkCronCount > 1) {
            System.err.println("Error: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive");
            System.exit(2);
        }

        Integer maxUnattended = null;
        if (maxUnattendedArg != null) {
            if (cronSetId == null && cronSyncId == null) {
                System.err.println("Error: --max-unattended applies only to --cron-set or --cron-sync");
                System.exit(2);
            }
            String trimmedMax = maxUnattendedArg.trim();
            if (!trimmedMax.matches("[0-9]+")) {
                System.err.println("Error: --max-unattended must be an integer between 1 and 100");
                System.exit(2);
            }
            int parsedMax;
            try {
                parsedMax = Integer.parseInt(trimmedMax);
            } catch (NumberFormatException e) {
                parsedMax = 0;
            }
            if (parsedMax < 1 || parsedMax > 100) {
                System.err.println("Error: --max-unattended must be an integer between 1 and 100");
                System.exit(2);
            }
            maxUnattended = parsedMax;
        }

        if (noStart && forkId == null) {
            System.err.println("Error: --no-start applies to --fork");
            System.exit(2);
        }

        if (cronId != null || cronSetId != null || cronSyncId != null || cronClearId != null) {
            String targetCronId = cronId != null ? cronId
                : (cronSetId != null ? cronSetId : (cronSyncId != null ? cronSyncId : cronClearId));
            try {
                validatePathSegment(targetCronId, "serviceId");
                if (cronSetId != null) {
                    serviceCronSetBody(cronSetSchedule, cronSetCommand, maxUnattended);
                } else if (cronSyncId != null) {
                    serviceCronSyncBody(maxUnattended);
                }
            } catch (IllegalArgumentException e) {
                System.err.println("Error: " + e.getMessage());
                System.exit(2);
            }
            if (publicKey == null || publicKey.isEmpty() || secretKey == null || secretKey.isEmpty()) {
                String[] creds = resolveCredentials(publicKey, secretKey, accountIndex);
                publicKey = creds[0];
                secretKey = creds[1];
            }
            Map<String, Object> result;
            String heading;
            if (cronId != null) {
                result = serviceCronGet(cronId, publicKey, secretKey).get();
                heading = "Service cron:";
            } else if (cronSetId != null) {
                result = serviceCronSet(cronSetId, cronSetSchedule, cronSetCommand, maxUnattended, publicKey, secretKey).get();
                heading = "Service cron updated:";
            } else if (cronSyncId != null) {
                result = serviceCronSync(cronSyncId, maxUnattended, publicKey, secretKey).get();
                heading = "Service cron synced:";
            } else {
                result = serviceCronClear(cronClearId, publicKey, secretKey).get();
                heading = "Service cron cleared:";
            }
            if (jsonOutput) {
                System.out.println(mapToJson(result));
            } else {
                System.out.println(heading);
                printMap(result);
            }
            return;
        }

        if (forkId != null) {
            try {
                validatePathSegment(forkId, "serviceId");
            } catch (IllegalArgumentException e) {
                System.err.println("Error: " + e.getMessage());
                System.exit(2);
            }
            List<Integer> forkPorts = null;
            if (ports != null) {
                try {
                    forkPorts = parsePorts(ports);
                } catch (IllegalArgumentException e) {
                    System.err.println("Error: " + e.getMessage());
                    System.exit(2);
                }
            }
            Integer forkVcpu = null;
            if (vcpuArg != null) {
                String trimmed = vcpuArg.trim();
                if (!trimmed.matches("[0-9]+")) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(2);
                }
                int parsedVcpu;
                try {
                    parsedVcpu = Integer.parseInt(trimmed);
                } catch (NumberFormatException e) {
                    parsedVcpu = 0;
                }
                if (parsedVcpu < 1 || parsedVcpu > 8) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(2);
                }
                forkVcpu = parsedVcpu;
            } else if (vcpuExplicit) {
                if (vcpu < 1 || vcpu > 8) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(2);
                }
                forkVcpu = vcpu;
            }
            String forkNetwork = networkArg != null ? networkArg : (networkModeExplicit ? networkMode : null);
            if (forkNetwork != null) {
                if (!forkNetwork.equals("zerotrust") && !forkNetwork.equals("semitrusted")) {
                    System.err.println("Error: --network must be zerotrust or semitrusted");
                    System.exit(2);
                }
            }
            Boolean forkStart = noStart ? Boolean.FALSE : null;
            if (publicKey == null || publicKey.isEmpty() || secretKey == null || secretKey.isEmpty()) {
                String[] creds = resolveCredentials(publicKey, secretKey, accountIndex);
                publicKey = creds[0];
                secretKey = creds[1];
            }
            Map<String, Object> result = serviceFork(forkId, name, forkPorts, forkVcpu, forkNetwork, forkStart, publicKey, secretKey).get();
            if (jsonOutput) {
                System.out.println(mapToJson(result));
            } else {
                System.out.println("Service forked:");
                printMap(result);
            }
            return;
        }

        if (publicKey == null || publicKey.isEmpty() || secretKey == null || secretKey.isEmpty()) {
            String[] creds = resolveCredentials(publicKey, secretKey, accountIndex);
            publicKey = creds[0];
            secretKey = creds[1];
        }
        if (networkArg != null) {
            networkMode = networkArg;
        }

        if (list) {
            List<Map<String, Object>> services = listServices(publicKey, secretKey).get();
            printServiceList(services);
        } else if (infoId != null) {
            Map<String, Object> service = getService(infoId, publicKey, secretKey).get();
            printMap(service);
        } else if (setDomainsId != null || addDomainId != null || removeDomainId != null) {
            String domainsTargetId = addDomainId != null ? addDomainId
                : (removeDomainId != null ? removeDomainId : setDomainsId);
            String flag = addDomainId != null ? "--add-domain"
                : (removeDomainId != null ? "--remove-domain" : "--set-domains");
            String action = addDomainId != null ? "add"
                : (removeDomainId != null ? "remove" : "custom_domains");
            if (domains == null) {
                System.err.println("Error: --domains required with " + flag);
                System.exit(2);
            }
            List<String> domainList = parseDomainList(domains);
            if (!action.equals("custom_domains") && domainList.isEmpty()) {
                System.err.println("Error: --domains requires at least one domain with " + flag);
                System.exit(2);
            }
            Map<String, Object> result = updateServiceDomains(domainsTargetId, domainList, action, publicKey, secretKey).get();
            System.out.println("Service domains updated:");
            printMap(result);
        } else if (logsId != null) {
            Map<String, Object> logs = getServiceLogs(logsId, true, publicKey, secretKey).get();
            Object content = logs.get("log");
            if (content == null) {
                content = logs.get("logs");
            }
            if (content != null) {
                System.out.println(content);
            }
        } else if (tailId != null) {
            Map<String, Object> logs = getServiceLogs(tailId, false, publicKey, secretKey).get();
            Object content = logs.get("log");
            if (content == null) {
                content = logs.get("logs");
            }
            if (content != null) {
                System.out.println(content);
            }
        } else if (freezeId != null) {
            freezeService(freezeId, publicKey, secretKey).get();
            System.out.println("Service frozen: " + freezeId);
        } else if (unfreezeId != null) {
            unfreezeService(unfreezeId, publicKey, secretKey).get();
            System.out.println("Service unfrozen: " + unfreezeId);
        } else if (setUnfreezeOnDemandId != null && setUnfreezeOnDemandVal != null) {
            try {
                validatePathSegment(setUnfreezeOnDemandId, "serviceId");
            } catch (IllegalArgumentException e) {
                System.err.println("Error: " + e.getMessage());
                System.exit(1);
            }
            setUnfreezeOnDemand(setUnfreezeOnDemandId, setUnfreezeOnDemandVal, publicKey, secretKey).get();
            System.out.println("Service unfreeze_on_demand set to " + setUnfreezeOnDemandVal + ": " + setUnfreezeOnDemandId);
        } else if (autoUnfreezeId != null) {
            try {
                validatePathSegment(autoUnfreezeId, "serviceId");
            } catch (IllegalArgumentException e) {
                System.err.println("Error: " + e.getMessage());
                System.exit(1);
            }
            setUnfreezeOnDemand(autoUnfreezeId, true, publicKey, secretKey).get();
            System.out.println("Service auto-unfreeze enabled: " + autoUnfreezeId);
        } else if (noAutoUnfreezeId != null) {
            try {
                validatePathSegment(noAutoUnfreezeId, "serviceId");
            } catch (IllegalArgumentException e) {
                System.err.println("Error: " + e.getMessage());
                System.exit(1);
            }
            setUnfreezeOnDemand(noAutoUnfreezeId, false, publicKey, secretKey).get();
            System.out.println("Service auto-unfreeze disabled: " + noAutoUnfreezeId);
        } else if (showFreezePageId != null) {
            try {
                validatePathSegment(showFreezePageId, "serviceId");
            } catch (IllegalArgumentException e) {
                System.err.println("Error: " + e.getMessage());
                System.exit(1);
            }
            setShowFreezePage(showFreezePageId, true, publicKey, secretKey).get();
            System.out.println("Service show_freeze_page enabled: " + showFreezePageId);
        } else if (noShowFreezePageId != null) {
            try {
                validatePathSegment(noShowFreezePageId, "serviceId");
            } catch (IllegalArgumentException e) {
                System.err.println("Error: " + e.getMessage());
                System.exit(1);
            }
            setShowFreezePage(noShowFreezePageId, false, publicKey, secretKey).get();
            System.out.println("Service show_freeze_page disabled: " + noShowFreezePageId);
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
            Object exitCode = result.get("exit_code");
            int rc = exitCode instanceof Number ? ((Number) exitCode).intValue() : 0;
            if (rc == 0 && isFailedJobStatus(result.get("status"))) {
                rc = 1;
            }
            if (rc != 0) {
                int finalCode = (rc == 0) ? 0 : ((rc >= 1 && rc <= 255) ? rc : 1);
                System.exit(finalCode);
            }
        } else if (dumpBootstrapId != null) {
            validatePathSegment(dumpBootstrapId, "serviceId");
            System.err.println("Fetching bootstrap script from " + dumpBootstrapId + "...");
            Map<String, Object> execResult = executeInService(dumpBootstrapId, "cat /tmp/bootstrap.sh", publicKey, secretKey).get();
            Object nestedObj = execResult.get("result");
            Map<?, ?> nested = (nestedObj instanceof Map) ? (Map<?, ?>) nestedObj : null;
            Object stdoutObj = execResult.get("stdout");
            if (stdoutObj == null && nested != null) {
                stdoutObj = nested.get("stdout");
            }
            Object statusObj = execResult.get("status");
            if (statusObj == null && nested != null) {
                statusObj = nested.get("status");
            }
            Object exitObj = execResult.get("exit_code");
            if (exitObj == null && nested != null) {
                exitObj = nested.get("exit_code");
            }
            int dumpRc = 0;
            if (exitObj instanceof Number) {
                double raw = ((Number) exitObj).doubleValue();
                dumpRc = (raw == Math.floor(raw) && raw >= Integer.MIN_VALUE && raw <= Integer.MAX_VALUE) ? (int) raw : 1;
            } else if (exitObj != null) {
                try {
                    dumpRc = Integer.parseInt(exitObj.toString().trim());
                } catch (NumberFormatException e) {
                    dumpRc = 1;
                }
            }
            String bootstrapText = stdoutObj != null ? stdoutObj.toString() : "";
            if (!bootstrapText.isEmpty() && dumpRc == 0 && !isFailedJobStatus(statusObj)) {
                if (dumpFile != null && !dumpFile.isEmpty()) {
                    try {
                        writeFileAtomic(Paths.get(dumpFile), bootstrapText.getBytes(StandardCharsets.UTF_8), false, "rwx------");
                        System.out.println("Bootstrap saved to " + dumpFile);
                    } catch (IOException | java.nio.file.InvalidPathException e) {
                        System.err.println("Error: Could not write to " + dumpFile + ": " + e.getMessage());
                        System.exit(1);
                    }
                } else {
                    System.out.print(bootstrapText);
                }
            } else {
                System.err.println("Error: Failed to fetch bootstrap (service not running or no bootstrap file)");
                System.exit(1);
            }
        } else if (resizeId != null) {
            int resizeVcpu = vcpu;
            if (vcpuArg != null) {
                try {
                    resizeVcpu = Integer.parseInt(vcpuArg.trim());
                } catch (NumberFormatException e) {
                    resizeVcpu = 0;
                }
            }
            if (resizeVcpu < 1 || resizeVcpu > 8) {
                System.err.println("Error: --vcpu must be between 1 and 8");
                System.exit(1);
            }
            resizeService(resizeId, resizeVcpu, publicKey, secretKey).join();
            System.out.println("Service resized: " + resizeId + " (" + resizeVcpu + " vCPU)");
        } else if (redeployId != null) {
            List<Map<String, String>> inputFiles = buildInputFiles(files, filePaths);
            String bootstrapContent = null;
            if (bootstrapFile != null) {
                try {
                    bootstrapContent = new String(Files.readAllBytes(Paths.get(bootstrapFile)), StandardCharsets.UTF_8);
                } catch (IOException | java.nio.file.InvalidPathException e) {
                    System.err.println("Error: cannot read bootstrap file " + bootstrapFile + ": " + e.getMessage());
                    System.exit(1);
                }
            }
            redeployService(redeployId, bootstrap, bootstrapContent, inputFiles, publicKey, secretKey).get();
            System.out.println("Service redeployed: " + redeployId);
        } else if (snapshotId != null) {
            String snapId = serviceSnapshot(snapshotId, publicKey, secretKey, snapshotName, hot).get();
            System.out.println("Snapshot created: " + snapId);
        } else if (name != null) {
            // Create new service
            List<Map<String, String>> inputFiles = buildInputFiles(files, filePaths);
            List<String> domainList = parseDomainList(domains);
            String bootstrapContent = null;
            if (bootstrapFile != null) {
                try {
                    bootstrapContent = new String(Files.readAllBytes(Paths.get(bootstrapFile)), StandardCharsets.UTF_8);
                } catch (IOException | java.nio.file.InvalidPathException e) {
                    System.err.println("Error: cannot read bootstrap file " + bootstrapFile + ": " + e.getMessage());
                    System.exit(1);
                }
            }
            String envFileContent = null;
            if (envFile != null) {
                try {
                    envFileContent = new String(Files.readAllBytes(Paths.get(envFile)), StandardCharsets.UTF_8);
                } catch (IOException | java.nio.file.InvalidPathException e) {
                    System.err.println("Error: cannot read env file " + envFile + ": " + e.getMessage());
                    System.exit(1);
                }
            }
            Integer createVcpu = null;
            if (vcpuArg != null) {
                int parsedVcpu = 0;
                try {
                    parsedVcpu = Integer.parseInt(vcpuArg.trim());
                } catch (NumberFormatException e) {
                    parsedVcpu = 0;
                }
                if (parsedVcpu < 1 || parsedVcpu > 8) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(1);
                }
                createVcpu = parsedVcpu;
            } else if (vcpu != 1) {
                if (vcpu < 1 || vcpu > 8) {
                    System.err.println("Error: --vcpu must be between 1 and 8");
                    System.exit(1);
                }
                createVcpu = vcpu;
            }
            Map<String, Object> result = createService(name, ports, bootstrap, unfreezeOnDemand, targetOs,
                domainList.isEmpty() ? null : domainList, serviceType, bootstrapContent,
                inputFiles, createVcpu, envMap.isEmpty() ? null : envMap, envFileContent, networkMode,
                publicKey, secretKey).get();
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
                if (envData == null) {
                    envData = exported.get("content");
                }
                if (envData instanceof String) {
                    String s = (String) envData;
                    if (!s.isEmpty()) {
                        System.out.print(s);
                        if (!s.endsWith("\n")) {
                            System.out.println();
                        }
                    }
                } else if (envData instanceof Map) {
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
        String restoreId = null;
        String cloneId = null;
        String cloneName = null;
        String cloneType = null;
        String clonePorts = null;
        String cloneShell = null;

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
            } else if (arg.equals("--restore")) {
                if (i + 1 >= args.size() || args.get(i + 1).isEmpty() || args.get(i + 1).startsWith("-")) {
                    System.err.println("Error: --restore requires an ID");
                    System.exit(2);
                }
                restoreId = args.get(++i);
                i++;
            } else if (arg.startsWith("--restore=")) {
                String val = arg.substring("--restore=".length());
                if (val.isEmpty()) {
                    System.err.println("Error: --restore requires an ID");
                    System.exit(2);
                }
                restoreId = val;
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
            } else if (arg.equals("--shell")) {
                if (i + 1 >= args.size()) {
                    System.err.println("Error: --shell requires a value");
                    System.exit(2);
                }
                cloneShell = args.get(++i);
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
        } else if (restoreId != null) {
            Map<String, Object> result = restoreSnapshot(restoreId, publicKey, secretKey).get();
            System.out.println("Snapshot restored: " + restoreId);
            printMap(result);
        } else if (cloneId != null) {
            Map<String, Object> result = cloneSnapshot(cloneId, cloneType, cloneName, clonePorts, cloneShell, publicKey, secretKey).get();
            System.out.println("Snapshot cloned:");
            printMap(result);
        } else {
            System.err.println("Error: No snapshot action specified. Use --list, --info, --delete, --restore, etc.");
            System.exit(2);
        }
    }

    /** Value following option {@code args[i]}, or exit 2 with a usage error. */
    private static String imageArg(List<String> args, int i, String what) {
        if (i + 1 >= args.size()) {
            System.err.println("Error: " + args.get(i) + " requires " + what);
            System.exit(2);
        }
        return args.get(i + 1);
    }

    private static void handleImage(
        List<String> args,
        String publicKey,
        String secretKey,
        String globalNetwork
    ) throws Exception {
        boolean list = false;
        String filter = null;
        String infoId = null;
        String deleteId = null;
        String lockId = null;
        String unlockId = null;
        String publishId = null;
        String sourceType = null;
        String description = null;
        String visibilityId = null;
        String visibilityMode = null;
        String grantId = null;
        String revokeId = null;
        String accessKey = null;
        String trustedId = null;
        String transferId = null;
        String spawnId = null;
        String cloneId = null;
        String name = null;
        String ports = null;
        String bootstrap = null;
        String network = null;

        int i = 1; // Skip "image" command
        while (i < args.size()) {
            String arg = args.get(i);
            switch (arg) {
                case "--list":
                case "-l":
                    list = true;
                    i++;
                    break;
                case "--owned":
                    list = true;
                    filter = "owned";
                    i++;
                    break;
                case "--shared":
                    list = true;
                    filter = "shared";
                    i++;
                    break;
                case "--public":
                    list = true;
                    filter = "public";
                    i++;
                    break;
                case "--info":
                    infoId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--delete":
                    deleteId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--lock":
                    lockId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--unlock":
                    unlockId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--publish":
                    publishId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--source-type":
                    sourceType = imageArg(args, i, "a value");
                    i += 2;
                    break;
                case "--description":
                    description = imageArg(args, i, "a value");
                    i += 2;
                    break;
                case "--visibility":
                    visibilityId = imageArg(args, i, "ID and MODE");
                    visibilityMode = imageArg(args, i + 1, "ID and MODE");
                    i += 3;
                    break;
                case "--grant":
                    grantId = imageArg(args, i, "ID and KEY");
                    accessKey = imageArg(args, i + 1, "ID and KEY");
                    i += 3;
                    break;
                case "--revoke":
                    revokeId = imageArg(args, i, "ID and KEY");
                    accessKey = imageArg(args, i + 1, "ID and KEY");
                    i += 3;
                    break;
                case "--trusted":
                    trustedId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--transfer":
                    transferId = imageArg(args, i, "ID and KEY");
                    accessKey = imageArg(args, i + 1, "ID and KEY");
                    i += 3;
                    break;
                case "--spawn":
                    spawnId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--clone":
                    cloneId = imageArg(args, i, "an ID");
                    i += 2;
                    break;
                case "--name":
                    name = imageArg(args, i, "a value");
                    i += 2;
                    break;
                case "--ports":
                    ports = imageArg(args, i, "a value");
                    i += 2;
                    break;
                case "--bootstrap":
                    bootstrap = imageArg(args, i, "a value");
                    i += 2;
                    break;
                case "--network":
                case "-n":
                    network = imageArg(args, i, "a value");
                    i += 2;
                    break;
                default:
                    System.err.println("Error: Unknown image option: " + arg);
                    System.exit(2);
                    return;
            }
        }

        if (list) {
            printImageList(listImages(filter, publicKey, secretKey).get());
        } else if (infoId != null) {
            printMap(getImage(infoId, publicKey, secretKey).get());
        } else if (publishId != null) {
            if (sourceType == null) {
                System.err.println("Error: --publish requires --source-type (service or snapshot)");
                System.exit(2);
            }
            Map<String, Object> result = imagePublish(sourceType, publishId, name, description, publicKey, secretKey).get();
            System.out.println("Image published:");
            printMap(result);
        } else if (deleteId != null) {
            deleteImage(deleteId, publicKey, secretKey).get();
            System.out.println("Image deleted: " + deleteId);
        } else if (lockId != null) {
            lockImage(lockId, publicKey, secretKey).get();
            System.out.println("Image locked: " + lockId);
        } else if (unlockId != null) {
            unlockImage(unlockId, publicKey, secretKey).get();
            System.out.println("Image unlocked: " + unlockId);
        } else if (visibilityId != null) {
            setImageVisibility(visibilityId, visibilityMode, publicKey, secretKey).get();
            System.out.println("Image visibility set to " + visibilityMode + ": " + visibilityId);
        } else if (grantId != null) {
            grantImageAccess(grantId, accessKey, publicKey, secretKey).get();
            System.out.println("Access granted to " + accessKey + " for image " + grantId);
        } else if (revokeId != null) {
            revokeImageAccess(revokeId, accessKey, publicKey, secretKey).get();
            System.out.println("Access revoked from " + accessKey + " for image " + revokeId);
        } else if (trustedId != null) {
            printMap(listImageTrusted(trustedId, publicKey, secretKey).get());
        } else if (transferId != null) {
            transferImage(transferId, accessKey, publicKey, secretKey).get();
            System.out.println("Image " + transferId + " transferred to " + accessKey);
        } else if (spawnId != null) {
            String net = network != null ? network : globalNetwork;
            Map<String, Object> result = spawnFromImage(spawnId, name, ports, bootstrap, net, publicKey, secretKey).get();
            System.out.println("Service spawned:");
            printMap(result);
        } else if (cloneId != null) {
            Map<String, Object> result = cloneImage(cloneId, name, description, publicKey, secretKey).get();
            System.out.println("Image cloned:");
            printMap(result);
        } else {
            System.err.println("Error: No image action specified. Use --list, --info, --publish, --delete, etc.");
            System.exit(2);
        }
    }

    private static void printImageList(List<Map<String, Object>> images) {
        System.out.printf("%-40s %-20s %-10s %-20s%n", "ID", "NAME", "VISIBILITY", "CREATED");
        for (Map<String, Object> image : images) {
            String id = getStr(image, "id", "image_id");
            String name = getStr(image, "name", "");
            String visibility = getStr(image, "visibility", "access");
            String created = getStr(image, "created_at", "created");
            System.out.printf("%-40s %-20s %-10s %-20s%n", id, name, visibility, created);
        }
    }

    private static void handleKey(String publicKey, String secretKey) throws Exception {
        String[] creds = resolveCredentials(publicKey, secretKey);
        publicKey = creds[0];
        secretKey = creds[1];
        Object[] resp;
        try {
            resp = signedPost(publicKey, secretKey, "/keys/validate", "", null, null);
        } catch (IOException e) {
            System.err.println("Error: " + e.getMessage());
            System.exit(1);
            return;
        }
        int code = (Integer) resp[0];
        @SuppressWarnings("unchecked")
        Map<String, Object> data = (Map<String, Object>) resp[1];
        String state;
        String reason;
        if (code == 200) {
            Object st = data.get("status");
            state = st != null ? st.toString() : (Boolean.TRUE.equals(data.get("valid")) ? "active" : "invalid");
            reason = "status " + state;
        } else if (code == 401) {
            Object err = data.get("error");
            reason = err != null ? err.toString() : "unauthorized";
            if (reason.equals(":expired") || reason.equals("expired")) {
                state = "expired";
            } else if (reason.equals(":suspended") || reason.equals("suspended")) {
                state = "suspended";
            } else {
                state = "invalid";
            }
        } else {
            // 402/403 credit and 429 limits surface our API message, top-up URL, retry hint
            System.err.println(formatErrorHint(code, extractApiMessage(data), extractUpgradeUrl(data),
                extractRetryAfter((String) resp[2], data)).replaceFirst("^Error: ", "Error: HTTP " + code + " "));
            System.exit(4);
            return;
        }
        if (state.equals("expired")) {
            System.out.println("Expired");
            System.out.println("Public Key: " + publicKey);
            System.out.println("To buy credit: Visit " + buyCreditUrl(publicKey));
            System.exit(3);
        } else if (state.equals("suspended")) {
            System.out.println("Suspended");
            System.out.println("Public Key: " + publicKey);
            System.exit(3);
        } else if (!state.equals("active")) {
            System.out.println("Invalid");
            System.out.println("Public Key: " + publicKey);
            System.out.println("Reason: " + reason);
            System.exit(3);
        }
        Object status = data.get("status");
        // Billing (ticket #155): "billing", else derived from deprecated "tier".
        String billing = "N/A";
        Object b = data.get("billing");
        Object tier = data.get("tier");
        if (b instanceof String && !((String) b).isEmpty()) {
            billing = (String) b;
        } else if (tier instanceof Number) {
            long t = ((Number) tier).longValue();
            billing = t == -1 ? "free" : t == 0 ? "demo" : "credit";
        }
        Object conc = data.get("concurrency");
        String concurrency = conc instanceof Number ? String.valueOf(((Number) conc).longValue())
            : conc != null ? conc.toString() : "N/A";
        Object creditUsd = data.get("credit_balance_usd");
        String expires = "N/A";
        String remaining = "N/A";
        Object vt = data.get("valid_through");
        if (vt instanceof Number) {
            long secs = ((Number) vt).longValue() / 1000;
            expires = java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss'Z'")
                .withZone(java.time.ZoneOffset.UTC).format(java.time.Instant.ofEpochSecond(secs));
            long left = secs - System.currentTimeMillis() / 1000;
            remaining = left <= 0 ? "expired"
                : (left / 86400) + "d " + (left % 86400 / 3600) + "h " + (left % 3600 / 60) + "m";
        }
        System.out.println("Valid");
        System.out.println("Public Key: " + publicKey);
        System.out.println("Billing: " + billing);
        System.out.println("Concurrency: " + concurrency);
        if (billing.equals("credit") && creditUsd != null) {
            System.out.println("Credit: $" + creditUsd);
        }
        System.out.println("Status: " + (status != null ? status.toString() : "N/A"));
        System.out.println("Expires: " + expires);
        System.out.println("Time Remaining: " + remaining);
    }

    /**
     * Public key for our buy-credit link: -p flag, else resolved credentials, else
     * null (plain /buy-credit page). Missing credentials are not an error here.
     */
    private static String buyCreditPublicKey(String publicKey, String secretKey) {
        if (publicKey != null && !publicKey.isEmpty()) return publicKey;
        try {
            return resolveCredentials(publicKey, secretKey)[0];
        } catch (RuntimeException e) {
            return null;
        }
    }

    /**
     * True only for an absolute http:// or https:// URL with a host and no
     * control or whitespace characters (safe to hand to a browser launcher).
     */
    private static boolean isSafeBrowserUrl(String url) {
        if (url == null || url.isEmpty()) return false;
        for (int j = 0; j < url.length(); j++) {
            char c = url.charAt(j);
            if (Character.isISOControl(c) || Character.isWhitespace(c) || Character.isSpaceChar(c)) return false;
        }
        try {
            java.net.URI uri = new java.net.URI(url);
            String scheme = uri.getScheme();
            if (!uri.isAbsolute() || scheme == null) return false;
            scheme = scheme.toLowerCase(Locale.ROOT);
            if (!scheme.equals("http") && !scheme.equals("https")) return false;
            return uri.getHost() != null && !uri.getHost().isEmpty();
        } catch (java.net.URISyntaxException e) {
            return false;
        }
    }

    /** un key --buy-credit: open our portal's buy credit page (argv launch, never a shell). */
    private static void handleKeyBuyCredit(String publicKey) {
        String url = buyCreditUrl(publicKey);
        if (!isSafeBrowserUrl(url)) {
            System.err.println("Error: refusing to open buy credit URL (must be absolute http(s) with no whitespace or control characters); check UNSANDBOX_PORTAL_URL");
            System.exit(1);
            return;
        }
        System.out.println("Opening buy credit page in browser...");
        System.out.println("If browser doesn't open, visit: " + url);
        String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
        String[] cmd = os.contains("mac") ? new String[] {"open", url}
            : os.contains("win") ? new String[] {"rundll32", "url.dll,FileProtocolHandler", url}
            : new String[] {"xdg-open", url};
        try {
            new ProcessBuilder(cmd).redirectErrorStream(true)
                .redirectOutput(ProcessBuilder.Redirect.DISCARD).start();
        } catch (IOException | SecurityException e) {
            // no browser: the URL above is enough
        }
    }

    /**
     * The accounts.csv the CLI's credentials came from, or null (flags / env vars).
     * Mirrors resolveCredentials' tiers.
     */
    private static Path credentialsCsvPath(String publicKey, String secretKey, int accountIndex) {
        if (publicKey != null && !publicKey.isEmpty() && secretKey != null && !secretKey.isEmpty()) {
            return null;
        }
        int index = accountIndex;
        if (index < 0) {
            String envPk = System.getenv("UNSANDBOX_PUBLIC_KEY");
            String envSk = System.getenv("UNSANDBOX_SECRET_KEY");
            if (envPk != null && !envPk.isEmpty() && envSk != null && !envSk.isEmpty()) {
                return null;
            }
            index = 0;
            String accountEnv = System.getenv("UNSANDBOX_ACCOUNT");
            if (accountEnv != null && !accountEnv.isEmpty()) {
                try {
                    index = Integer.parseInt(accountEnv);
                } catch (NumberFormatException e) {
                    // Use default
                }
            }
        }
        Path[] candidates = {getUnsandboxDir().resolve("accounts.csv"), Paths.get("accounts.csv")};
        for (Path candidate : candidates) {
            if (loadCredentialsFromCsv(candidate, index) != null) {
                return candidate;
            }
        }
        return null;
    }

    /**
     * Replace the secret on the line whose first field is publicKey. Every other
     * line, field, comment and the order stay as they are. Temp file (0600) + rename.
     */
    private static boolean rewriteAccountsCsv(Path path, String publicKey, String newSecret) throws IOException {
        String content = readPrivateNoFollow(path);
        String[] lines = content.split("\n", -1);
        boolean changed = false;
        for (int j = 0; j < lines.length; j++) {
            String stripped = lines[j].trim();
            if (stripped.isEmpty() || stripped.startsWith("#")) {
                continue;
            }
            String[] fields = lines[j].split(",", -1);
            if (fields.length >= 2 && fields[0].trim().equals(publicKey)) {
                fields[1] = newSecret;
                lines[j] = String.join(",", fields);
                changed = true;
                break;
            }
        }
        if (!changed) {
            return false;
        }
        writeFileAtomic0600(path, String.join("\n", lines).getBytes(StandardCharsets.UTF_8));
        return true;
    }

    /** POST /keys/self/rotate-secret with body {}; returns {status, body, Retry-After header}. */
    private static Object[] rotatePost(String publicKey, String secretKey, String otp, String challenge) throws IOException {
        return signedPost(publicKey, secretKey, "/keys/self/rotate-secret", "{}", otp, challenge);
    }

    /** Signed POST; returns {statusCode, parsed JSON map, Retry-After header or null} for any status (non-2xx bodies included). */
    private static Object[] signedPost(String publicKey, String secretKey, String path, String body, String otp, String challenge) throws IOException {
        long timestamp = System.currentTimeMillis() / 1000;
        HttpURLConnection conn = (HttpURLConnection) new URL(API_BASE + path).openConnection();
        int code;
        String text;
        String retryAfter;
        try {
            // Never follow redirects: HMAC headers must not leak to another host
            conn.setInstanceFollowRedirects(false);
            conn.setRequestMethod("POST");
            conn.setConnectTimeout(DEFAULT_TIMEOUT_MS);
            conn.setReadTimeout(DEFAULT_TIMEOUT_MS);
            conn.setRequestProperty("Authorization", "Bearer " + publicKey);
            conn.setRequestProperty("X-Timestamp", String.valueOf(timestamp));
            conn.setRequestProperty("X-Signature", signRequest(secretKey, timestamp, "POST", path, body));
            conn.setRequestProperty("Content-Type", "application/json");
            if (otp != null) {
                conn.setRequestProperty("X-Sudo-OTP", otp);
                conn.setRequestProperty("X-Sudo-Challenge", challenge != null ? challenge : "");
            }
            conn.setDoOutput(true);
            try (OutputStream os = conn.getOutputStream()) {
                os.write(body.getBytes(StandardCharsets.UTF_8));
            }
            code = conn.getResponseCode();
            retryAfter = conn.getHeaderField("Retry-After");
            text = readBody((code >= 200 && code < 300) ? conn.getInputStream() : conn.getErrorStream());
        } finally {
            conn.disconnect();
        }
        Map<String, Object> json;
        try {
            json = parseJson(text);
        } catch (Exception e) {
            json = new HashMap<>();
        }
        if (json == null) {
            json = new HashMap<>();
        }
        return new Object[]{code, json, retryAfter};
    }

    private static boolean stdinIsTerminal() {
        Console console = System.console();
        if (console == null) {
            return false;
        }
        try {
            // Java 22+: a Console may exist even when stdin is redirected.
            return (Boolean) Console.class.getMethod("isTerminal").invoke(console);
        } catch (Exception e) {
            return true;
        }
    }

    /** un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md). */
    @SuppressWarnings("unchecked")
    private static void handleKeyRotate(String publicKey, String secretKey, String otp, Path csvPath) throws Exception {
        Path unsandboxDir = getUnsandboxDir();
        java.security.MessageDigest md = java.security.MessageDigest.getInstance("SHA-256");
        StringBuilder hex = new StringBuilder();
        for (byte b : md.digest(publicKey.getBytes(StandardCharsets.UTF_8))) {
            hex.append(String.format("%02x", b));
        }
        Path challengeFile = unsandboxDir.resolve("rotate-" + hex.substring(0, 16) + ".challenge");

        Object[] resp;
        if (otp != null) {
            String challenge;
            try {
                if (Files.isSymbolicLink(challengeFile)) {
                    throw new IOException("Refusing to follow symlink: " + challengeFile);
                }
                challenge = readPrivateNoFollow(challengeFile).trim();
            } catch (IOException e) {
                System.err.println("Error: no rotation in progress; run: un key --rotate");
                System.exit(2);
                return;
            }
            resp = rotatePost(publicKey, secretKey, otp.trim(), challenge);
            // Keep the challenge on 400/401/403/429/5xx so the user can retry; only
            // drop it on success or when the server says it is gone (404/410).
            int otpStatus = (Integer) resp[0];
            if ((otpStatus >= 200 && otpStatus < 300) || otpStatus == 404 || otpStatus == 410) {
                Files.deleteIfExists(challengeFile);
            }
        } else {
            resp = rotatePost(publicKey, secretKey, null, null);
            if ((Integer) resp[0] == 428) {
                Object cid = ((Map<String, Object>) resp[1]).get("challenge_id");
                String challenge = cid != null ? cid.toString() : "";
                if (stdinIsTerminal()) {
                    System.err.println("One-time code emailed to the key owner.");
                    System.err.print("Code: ");
                    System.err.flush();
                    String line = new BufferedReader(new InputStreamReader(System.in, StandardCharsets.UTF_8)).readLine();
                    String code = line != null ? line.trim() : "";
                    if (code.isEmpty()) {
                        System.err.println("Error: cancelled");
                        System.exit(1);
                    }
                    resp = rotatePost(publicKey, secretKey, code, challenge);
                } else {
                    writeFileAtomic0600(challengeFile, challenge.getBytes(StandardCharsets.UTF_8));
                    System.out.println("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE");
                    return;
                }
            }
        }

        int status = (Integer) resp[0];
        Map<String, Object> data = (Map<String, Object>) resp[1];
        if (status != 200) {
            if (status == 403 && "email_required".equals(data.get("error"))) {
                System.err.println("Error: this key has no email; add one or use POST /keys/recover");
                System.exit(3);
            }
            if (status == 401) {
                System.err.println("Error: authentication failed");
                System.exit(3);
            }
            if (status == 429 || creditRequiredFor(status, data)) {
                // 402/403 credit and 429 limits surface our API message, top-up URL, retry hint
                System.err.println(formatErrorHint(status, extractApiMessage(data), extractUpgradeUrl(data),
                    extractRetryAfter((String) resp[2], data)));
                System.exit(4);
            }
            Object msg = data.get("message");
            if (msg == null) {
                msg = data.get("error");
            }
            System.err.println("Error: " + (msg != null ? msg.toString() : "HTTP " + status));
            System.exit(4);
        }
        Object secret = data.get("secret");
        if (secret == null || secret.toString().isEmpty()) {
            System.err.println("Error: API returned no secret");
            System.exit(4);
        }
        String newSecret = secret.toString();
        if (csvPath != null && rewriteAccountsCsv(csvPath, publicKey, newSecret)) {
            System.out.println("Secret rotated. Updated " + csvPath + " (public key " + publicKey + ").");
        } else {
            System.out.println("New secret (shown once, store it now): " + newSecret);
            System.out.println("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.");
        }
    }

    private static void handleLanguages(List<String> args, String publicKey, String secretKey) throws Exception {
        boolean jsonOutput = false;

        // Parse options
        int i = 1; // Skip "languages" command
        while (i < args.size()) {
            String arg = args.get(i);
            if (arg.equals("--json")) {
                jsonOutput = true;
            }
            i++;
        }

        List<String> languages = getLanguages(publicKey, secretKey).get();

        if (jsonOutput) {
            // Output as JSON array
            StringBuilder sb = new StringBuilder();
            sb.append("[");
            for (int j = 0; j < languages.size(); j++) {
                if (j > 0) sb.append(",");
                sb.append("\"").append(escapeJsonString(languages.get(j))).append("\"");
            }
            sb.append("]");
            System.out.println(sb.toString());
        } else {
            // Output one language per line
            for (String lang : languages) {
                System.out.println(lang);
            }
        }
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

    private static List<String> parseDomainList(String domains) {
        List<String> list = new ArrayList<>();
        if (domains == null || domains.trim().isEmpty()) {
            return list;
        }
        for (String d : domains.split(",")) {
            String trimmed = d.trim();
            if (!trimmed.isEmpty()) {
                list.add(trimmed);
            }
        }
        return list;
    }

    private static String formatDomains(Map<String, Object> service) {
        Object val = service.get("custom_domains");
        if (val == null) {
            val = service.get("domains");
        }
        if (val instanceof List) {
            List<String> parts = new ArrayList<>();
            for (Object item : (List<?>) val) {
                if (item != null) {
                    parts.add(item.toString());
                }
            }
            return String.join(",", parts);
        }
        return val != null ? val.toString() : "";
    }

    private static void printServiceList(List<Map<String, Object>> services) {
        System.out.printf("%-40s %-20s %-10s %-20s %s%n", "ID", "NAME", "STATUS", "CREATED", "DOMAINS");
        for (Map<String, Object> service : services) {
            String id = getStr(service, "id", "service_id");
            String name = getStr(service, "name", "");
            String status = getStr(service, "state", "status");
            String created = getStr(service, "created_at", "created");
            String doms = formatDomains(service);
            System.out.printf("%-40s %-20s %-10s %-20s %s%n", id, name, status, created, doms);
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
