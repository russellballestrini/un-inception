#!/usr/bin/env php
<?php
/**
 * PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
 *
 * unsandbox.com PHP SDK (Synchronous)
 *
 * Library Usage:
 *     require_once 'un.php';
 *     use Unsandbox\Unsandbox;
 *
 *     $client = new Unsandbox();
 *
 *     // Execute code synchronously
 *     $result = $client->executeCode('python', 'print("hello")');
 *
 *     // Execute asynchronously
 *     $jobId = $client->executeAsync('javascript', 'console.log("hello")');
 *
 *     // Wait for job completion with exponential backoff
 *     $result = $client->waitForJob($jobId);
 *
 *     // List all jobs
 *     $jobs = $client->listJobs();
 *
 *     // Get supported languages (cached for 1 hour)
 *     $languages = $client->getLanguages();
 *
 *     // Snapshot operations
 *     $snapshotId = $client->sessionSnapshot($sessionId);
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

namespace Unsandbox;

/**
 * Exception thrown when credentials cannot be found or are invalid.
 */
class CredentialsException extends \Exception {}

/**
 * Exception thrown when an API request fails.
 *
 * Carries HTTP status, API message, upgrade (top-up) URL and retry hint so
 * callers can react to 402/403 credit errors and 429 rate limits.
 */
class ApiException extends \Exception {
    private ?array $response;
    private int $status = 0;
    private ?string $upgradeUrl = null;
    private ?int $retryAfter = null;

    private const STATUS_TEXT = [
        400 => 'Bad Request', 401 => 'Unauthorized', 402 => 'Payment Required',
        403 => 'Forbidden', 404 => 'Not Found', 405 => 'Method Not Allowed',
        408 => 'Request Timeout', 409 => 'Conflict', 413 => 'Payload Too Large',
        422 => 'Unprocessable Entity', 428 => 'Precondition Required',
        429 => 'Too Many Requests', 500 => 'Internal Server Error',
        502 => 'Bad Gateway', 503 => 'Service Unavailable', 504 => 'Gateway Timeout',
    ];

    public function __construct(string $message, int $code = 0, ?array $response = null, ?\Throwable $previous = null, ?string $upgradeUrl = null, ?int $retryAfter = null) {
        parent::__construct($message, $code, $previous);
        $this->response = $response;
        $this->status = $code;
        $this->upgradeUrl = $upgradeUrl ?? ($response !== null ? self::extractUpgradeUrl($response) : null);
        $this->retryAfter = $retryAfter ?? ($response !== null ? self::extractRetryAfter($response) : null);
    }

    /**
     * Build an exception from an HTTP error response (body need not be JSON).
     */
    public static function fromHttp(int $status, string $body, ?int $retryAfterHeader = null): ApiException {
        $decoded = trim($body) === '' ? null : json_decode($body, true);
        $data = is_array($decoded) ? $decoded : null;
        $message = null;
        if ($data !== null) {
            foreach (['message', 'error'] as $k) {
                if (isset($data[$k]) && is_string($data[$k]) && $data[$k] !== '') {
                    $message = $data[$k];
                    break;
                }
            }
        }
        if ($message === null) {
            $message = 'HTTP ' . $status . (isset(self::STATUS_TEXT[$status]) ? ' ' . self::STATUS_TEXT[$status] : '');
        }
        return new ApiException($message, $status, $data, null, null, $retryAfterHeader);
    }

    /** First of buy_credit_url, fund.card_url, topup_url. */
    public static function extractUpgradeUrl(?array $r): ?string {
        if ($r === null) return null;
        if (isset($r['buy_credit_url']) && is_string($r['buy_credit_url']) && $r['buy_credit_url'] !== '') return $r['buy_credit_url'];
        if (isset($r['fund']) && is_array($r['fund']) && isset($r['fund']['card_url']) && is_string($r['fund']['card_url']) && $r['fund']['card_url'] !== '') return $r['fund']['card_url'];
        if (isset($r['topup_url']) && is_string($r['topup_url']) && $r['topup_url'] !== '') return $r['topup_url'];
        return null;
    }

    public static function extractRetryAfter(?array $r): ?int {
        if ($r === null) return null;
        $v = $r['retry_after_s'] ?? $r['retry_after'] ?? null;
        if ($v === null || is_bool($v) || !is_numeric($v)) return null;
        return max(0, (int)ceil((float)$v));
    }

    /** True when a body looks like a credit/payment failure. */
    public static function bodyIsCreditRelated(?array $r): bool {
        if ($r === null) return false;
        if (self::extractUpgradeUrl($r) !== null) return true;
        foreach (['error', 'code', 'message'] as $k) {
            if (isset($r[$k]) && is_string($r[$k])) {
                $v = strtolower($r[$k]);
                if (strpos($v, 'credit') !== false || strpos($v, 'payment') !== false || strpos($v, 'insufficient') !== false) {
                    return true;
                }
            }
        }
        return false;
    }

    public function getResponse(): ?array {
        return $this->response;
    }

    public function getStatus(): int {
        return $this->status;
    }

    public function getUpgradeUrl(): ?string {
        return $this->upgradeUrl;
    }

    public function getRetryAfter(): ?int {
        return $this->retryAfter;
    }

    public function isCreditRequired(): bool {
        return $this->status === 402 || ($this->status === 403 && self::bodyIsCreditRelated($this->response));
    }

    public function isRateLimited(): bool {
        return $this->status === 429;
    }

    /**
     * Hint lines for CLI stderr (upgrade link / retry hint), empty when none apply.
     */
    public function hintLines(): array {
        $lines = [];
        if (($this->isCreditRequired() || $this->isRateLimited()) && $this->upgradeUrl !== null) {
            $lines[] = 'Top up credit: ' . $this->upgradeUrl;
        }
        if ($this->isRateLimited() && $this->retryAfter !== null) {
            $lines[] = 'Retry after ' . $this->retryAfter . 's';
        }
        return $lines;
    }
}

/**
 * Unsandbox PHP SDK - Synchronous Client
 *
 * Provides methods to execute code, manage jobs, and handle snapshots
 * using the unsandbox.com API.
 */
class Unsandbox {
    private const DEFAULT_API_BASE = 'https://api.unsandbox.com';

    /** Target OS values accepted by the API (omitted = API default, linux) */
    public const OS_CHOICES = ['linux', 'freebsd'];
    private const LANGUAGES_CACHE_TTL = 3600; // 1 hour
    private const POLL_DELAYS_MS = [300, 450, 700, 900, 650, 1600, 2000];
    /** Max consecutive HTTP 429 responses tolerated while polling */
    private const MAX_RATE_LIMIT_RETRIES = 10;

    /**
     * Language detection mapping (file extension -> language)
     */
    private const LANGUAGE_MAP = [
        'py' => 'python',
        'js' => 'javascript', 'mjs' => 'javascript', 'cjs' => 'javascript',
        'ts' => 'typescript',
        'rb' => 'ruby',
        'php' => 'php',
        'pl' => 'perl', 'pm' => 'perl',
        'raku' => 'raku', 'rakumod' => 'raku', 'p6' => 'raku', 'pl6' => 'raku',
        'sh' => 'bash', 'bash' => 'bash',
        'r' => 'r', // extensions are lowercased before lookup, so .R matches too
        'lua' => 'lua',
        'go' => 'go',
        'rs' => 'rust',
        'c' => 'c',
        'cpp' => 'cpp', 'cc' => 'cpp', 'cxx' => 'cpp',
        'java' => 'java',
        'kt' => 'kotlin', 'kts' => 'kotlin',
        'm' => 'objc',
        'cs' => 'csharp',
        'fs' => 'fsharp', 'fsx' => 'fsharp',
        'hs' => 'haskell',
        'ml' => 'ocaml',
        'clj' => 'clojure',
        'scm' => 'scheme', 'ss' => 'scheme',
        'erl' => 'erlang',
        'ex' => 'elixir', 'exs' => 'elixir',
        'jl' => 'julia',
        'd' => 'd',
        'nim' => 'nim',
        'zig' => 'zig',
        'v' => 'v',
        'cr' => 'crystal',
        'dart' => 'dart',
        'groovy' => 'groovy',
        'f' => 'fortran', 'f90' => 'fortran', 'f95' => 'fortran', 'f03' => 'fortran', 'f08' => 'fortran',
        'lisp' => 'commonlisp', 'cl' => 'commonlisp',
        'lsp' => 'lumbda',
        'cob' => 'cobol', 'cbl' => 'cobol',
        'tcl' => 'tcl',
        'awk' => 'awk',
        'pro' => 'prolog', 'p' => 'prolog',
        '4th' => 'forth', 'forth' => 'forth', 'fth' => 'forth',
        'ps1' => 'powershell',
    ];

    private ?string $defaultPublicKey = null;
    private ?string $defaultSecretKey = null;
    private int $accountIndex = 0;
    private bool $accountIndexExplicit = false;

    /**
     * API base URL: UNSANDBOX_API_URL (staging / local) or the public API, no trailing slash.
     */
    private static function apiBase(): string {
        $url = getenv('UNSANDBOX_API_URL');
        return rtrim(($url !== false && $url !== '') ? $url : self::DEFAULT_API_BASE, '/');
    }

    /**
     * Create a new Unsandbox client.
     *
     * @param string|null $publicKey Default public key (optional)
     * @param string|null $secretKey Default secret key (optional)
     * @param int $accountIndex Account index for CSV files (default: 0)
     */
    public function __construct(?string $publicKey = null, ?string $secretKey = null, int $accountIndex = 0) {
        $this->defaultPublicKey = $publicKey;
        $this->defaultSecretKey = $secretKey;
        $this->accountIndex = $accountIndex;
    }

    /**
     * Normalize a target OS name: "linux" or "freebsd", case-insensitive.
     *
     * @param string $os Target OS name
     * @return string Lowercase OS name
     * @throws \InvalidArgumentException Value is not linux or freebsd
     */
    public static function normalizeOs(string $os): string {
        $value = strtolower($os);
        if (!in_array($value, self::OS_CHOICES, true)) {
            throw new \InvalidArgumentException("invalid os '{$os}' (expected linux or freebsd)");
        }
        return $value;
    }

    /**
     * Execute code synchronously (awaits until completion).
     *
     * @param string $language Programming language (e.g., "python", "javascript", "go")
     * @param string $code Source code to execute
     * @param string|null $publicKey Optional API key (uses credentials resolution if not provided)
     * @param string|null $secretKey Optional API secret (uses credentials resolution if not provided)
     * @param string|null $os Target OS: "linux" or "freebsd" (null = API default, linux)
     * @return array Response array containing stdout, stderr, exit code, etc.
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function executeCode(string $language, string $code, ?string $publicKey = null, ?string $secretKey = null, ?string $os = null, array $extra = []): array {
        $data = ['language' => $language, 'code' => $code];
        if ($os !== null) {
            $data['os'] = self::normalizeOs($os);
        }
        // Extra request fields (e.g. return_artifact) never override language/code
        $data = $data + $extra;
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $response = $this->makeRequest(
            'POST',
            '/execute',
            $publicKey,
            $secretKey,
            $data
        );

        // If we got a job_id, poll until completion
        $jobId = $response['job_id'] ?? null;
        $status = $response['status'] ?? null;

        $terminal = in_array($status, ['completed', 'failed', 'timeout', 'cancelled'], true);
        if ($jobId && ((!array_key_exists('stdout', $response) && !$terminal)
            || in_array($status, ['pending', 'running', 'queued'], true))) {
            return $this->waitForJob($jobId, $publicKey, $secretKey);
        }

        return $response;
    }

    /**
     * Execute code asynchronously (returns immediately with job_id).
     *
     * @param string $language Programming language (e.g., "python", "javascript")
     * @param string $code Source code to execute
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param string|null $os Target OS: "linux" or "freebsd" (null = API default, linux)
     * @return string Job ID string
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function executeAsync(string $language, string $code, ?string $publicKey = null, ?string $secretKey = null, ?string $os = null): string {
        $data = ['language' => $language, 'code' => $code];
        if ($os !== null) {
            $data['os'] = self::normalizeOs($os);
        }
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $response = $this->makeRequest(
            'POST',
            '/execute/async',
            $publicKey,
            $secretKey,
            $data
        );

        return $response['job_id'] ?? '';
    }

    /**
     * Get current status/result of a job (single poll, no waiting).
     *
     * @param string $jobId Job ID from executeAsync()
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Job response array
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getJob(string $jobId, ?string $publicKey = null, ?string $secretKey = null): array {
        $jid = self::validatePathSegment($jobId, 'jobId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', "/jobs/{$jid}", $publicKey, $secretKey);
    }

    /**
     * Wait for job completion with exponential backoff polling.
     *
     * Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
     * Cumulative: 300, 750, 1450, 2350, 3000, 4600, 6600ms+
     *
     * @param string $jobId Job ID from executeAsync()
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param int $timeout Maximum wait time in seconds (default: 3600)
     * @return array Final job result when status is terminal (completed, failed, timeout, cancelled)
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed or timeout exceeded
     */
    public function waitForJob(string $jobId, ?string $publicKey = null, ?string $secretKey = null, int $timeout = 3600): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $pollCount = 0;
        $rateLimited = 0;
        $startTime = time();

        while (true) {
            // Check timeout
            if ((time() - $startTime) >= $timeout) {
                throw new ApiException("Timeout waiting for job {$jobId}");
            }

            // Sleep before polling
            $delayIdx = min($pollCount, count(self::POLL_DELAYS_MS) - 1);
            usleep(self::POLL_DELAYS_MS[$delayIdx] * 1000);
            $pollCount++;

            try {
                $response = $this->getJob($jobId, $publicKey, $secretKey);
            } catch (ApiException $e) {
                if (!$e->isRateLimited() || ++$rateLimited > self::MAX_RATE_LIMIT_RETRIES) {
                    throw $e;
                }
                // 429: honor Retry-After / retry_after_s, else exponential backoff (cap 60s)
                $wait = $e->getRetryAfter() ?? min(60, 2 ** $rateLimited);
                sleep(max(1, min(60, $wait)));
                continue;
            }
            $rateLimited = 0;
            $status = $response['status'] ?? null;

            if (in_array($status, ['completed', 'failed', 'timeout', 'cancelled'], true)) {
                // Some API versions nest stdout/stderr/exit_code/artifacts under
                // 'result'; flatten them, keeping status & job_id.
                if (!array_key_exists('stdout', $response) && isset($response['result']) && is_array($response['result'])) {
                    $savedStatus = $response['status'] ?? null;
                    $savedJobId = $response['job_id'] ?? $jobId;
                    $response = array_merge($response, $response['result']);
                    $response['status'] = $savedStatus;
                    $response['job_id'] = $savedJobId;
                }
                return $response;
            }

            // Still running, continue polling
        }
    }

    /**
     * Cancel a running job.
     *
     * @param string $jobId Job ID to cancel
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with cancellation confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function cancelJob(string $jobId, ?string $publicKey = null, ?string $secretKey = null): array {
        $jid = self::validatePathSegment($jobId, 'jobId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('DELETE', "/jobs/{$jid}", $publicKey, $secretKey);
    }

    /**
     * List all jobs for the authenticated account.
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of job arrays
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listJobs(?string $publicKey = null, ?string $secretKey = null): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $response = $this->makeRequest('GET', '/jobs', $publicKey, $secretKey);
        return $response === array_values($response) ? $response : ($response['jobs'] ?? []);
    }

    /**
     * Get list of supported programming languages.
     *
     * Results are cached for 1 hour in ~/.unsandbox/languages.json
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of language identifiers (e.g., ["python", "javascript", "go", ...])
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getLanguages(?string $publicKey = null, ?string $secretKey = null): array {
        // Try cache first
        $cached = $this->loadLanguagesCache();
        if ($cached !== null) {
            return $cached;
        }

        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $response = $this->makeRequest('GET', '/languages', $publicKey, $secretKey);
        $languages = $response['languages'] ?? [];

        // Cache the result
        $this->saveLanguagesCache($languages);
        return $languages;
    }

    /**
     * Detect programming language from filename extension.
     *
     * @param string $filename Filename to detect language from (e.g., "script.py")
     * @return string|null Language identifier (e.g., "python") or null if unknown
     */
    public static function detectLanguage(string $filename): ?string {
        if (empty($filename) || strpos($filename, '.') === false) {
            return null;
        }

        // Compound extensions first (case-insensitive): ".deno.ts" and
        // ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
        $lower = strtolower($filename);
        if (substr($lower, -8) === '.deno.ts') {
            return 'deno';
        }
        if (substr($lower, -10) === '.dotnet.cs') {
            return 'dotnet';
        }

        $parts = explode('.', $filename);
        $ext = strtolower((string)end($parts));

        return self::LANGUAGE_MAP[$ext] ?? null;
    }

    /**
     * Create a snapshot of a session.
     *
     * @param string $sessionId Session ID to snapshot
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param string|null $name Optional snapshot name
     * @param bool $ephemeral If true, snapshot is ephemeral (hot snapshot)
     * @return string Snapshot ID
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function sessionSnapshot(
        string $sessionId,
        ?string $publicKey = null,
        ?string $secretKey = null,
        ?string $name = null,
        bool $ephemeral = false
    ): string {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $data = ['hot' => $ephemeral];
        if ($name !== null) {
            $data['name'] = $name;
        }

        $response = $this->makeRequest('POST', "/sessions/{$sid}/snapshot", $publicKey, $secretKey, $data);
        return (string)($response['id'] ?? $response['snapshot_id'] ?? '');
    }

    /**
     * Create a snapshot of a service.
     *
     * @param string $serviceId Service ID to snapshot
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param string|null $name Optional snapshot name
     * @param bool $hot If true, take a hot (live) snapshot without stopping the service
     * @return string Snapshot ID
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function serviceSnapshot(
        string $serviceId,
        ?string $publicKey = null,
        ?string $secretKey = null,
        ?string $name = null,
        bool $hot = false
    ): string {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $data = ['hot' => $hot];
        if ($name !== null) {
            $data['name'] = $name;
        }

        $response = $this->makeRequest('POST', "/services/{$sid}/snapshot", $publicKey, $secretKey, $data);
        return (string)($response['id'] ?? $response['snapshot_id'] ?? '');
    }

    /**
     * List all snapshots.
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of snapshot arrays
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listSnapshots(?string $publicKey = null, ?string $secretKey = null): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $response = $this->makeRequest('GET', '/snapshots', $publicKey, $secretKey);
        return $response['snapshots'] ?? [];
    }

    /**
     * Get details of a specific snapshot.
     *
     * @param string $snapshotId Snapshot ID to get details for
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Snapshot details array containing:
     *   - id: Snapshot ID
     *   - name: Snapshot name
     *   - type: "session" or "service"
     *   - source_id: Original resource ID
     *   - hot: Whether snapshot preserves running state
     *   - locked: Whether snapshot is locked
     *   - created_at: Creation timestamp
     *   - size_bytes: Size in bytes
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getSnapshot(string $snapshotId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($snapshotId, 'snapshotId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', "/snapshots/{$sid}", $publicKey, $secretKey);
    }

    /**
     * Restore a snapshot.
     *
     * @param string $snapshotId Snapshot ID to restore
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with restored resource info
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function restoreSnapshot(string $snapshotId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($snapshotId, 'snapshotId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/snapshots/{$sid}/restore", $publicKey, $secretKey, []);
    }

    /**
     * Delete a snapshot.
     *
     * @param string $snapshotId Snapshot ID to delete
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with deletion confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function deleteSnapshot(string $snapshotId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($snapshotId, 'snapshotId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestWithSudo('DELETE', "/snapshots/{$sid}", $publicKey, $secretKey);
    }

    /**
     * Lock a snapshot to prevent deletion.
     *
     * @param string $snapshotId Snapshot ID to lock
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with lock confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function lockSnapshot(string $snapshotId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($snapshotId, 'snapshotId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/snapshots/{$sid}/lock", $publicKey, $secretKey, []);
    }

    /**
     * Unlock a snapshot to allow deletion.
     *
     * @param string $snapshotId Snapshot ID to unlock
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with unlock confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function unlockSnapshot(string $snapshotId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($snapshotId, 'snapshotId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestWithSudo('POST', "/snapshots/{$sid}/unlock", $publicKey, $secretKey, []);
    }

    /**
     * Clone a snapshot to create a new session or service.
     *
     * @param string $snapshotId Snapshot ID to clone
     * @param string|null $name Optional name for the new resource
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param array $opts Optional parameters: 'type' (session|service), 'shell', 'ports'
     * @return array Response array with cloned resource info
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function cloneSnapshot(
        string $snapshotId,
        ?string $name = null,
        ?string $publicKey = null,
        ?string $secretKey = null,
        array $opts = []
    ): array {
        $sid = self::validatePathSegment($snapshotId, 'snapshotId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $data = [];
        if ($name !== null) {
            $data['name'] = $name;
        }
        if (isset($opts['type'])) {
            $data['type'] = $opts['type'];
        }
        if (isset($opts['shell'])) {
            $data['shell'] = $opts['shell'];
        }
        if (isset($opts['ports'])) {
            $data['ports'] = $opts['ports'];
        }

        return $this->makeRequest('POST', "/snapshots/{$sid}/clone", $publicKey, $secretKey, $data);
    }

    // =========================================================================
    // Images Methods (LXD Container Images)
    // =========================================================================

    /**
     * Publish a new image from a session or service container.
     *
     * @param string $sourceType Source type: "session" or "service"
     * @param string $sourceId Session ID or Service ID to publish from
     * @param string|null $name Optional name for the image
     * @param string|null $description Optional description for the image
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with image_id and image details
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function imagePublish(
        string $sourceType,
        string $sourceId,
        ?string $name = null,
        ?string $description = null,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $data = [
            'source_type' => $sourceType,
            'source_id' => $sourceId,
        ];
        if ($name !== null) {
            $data['name'] = $name;
        }
        if ($description !== null) {
            $data['description'] = $description;
        }

        return $this->makeRequest('POST', '/images', $publicKey, $secretKey, $data);
    }

    /**
     * List all images owned by the authenticated account.
     *
     * @param string|null $filterType Optional filter: "owned", "shared", "public", or null for all
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of image arrays
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listImages(?string $filterType = null, ?string $publicKey = null, ?string $secretKey = null): array {
        $ft = $filterType !== null ? self::validatePathSegment($filterType, 'filterType') : null;
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $path = $ft !== null ? "/images/{$ft}" : '/images';
        $response = $this->makeRequest('GET', $path, $publicKey, $secretKey);
        return $response['images'] ?? [];
    }

    /**
     * List images owned by this API key (GET /images/owned).
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of images
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listOwnedImages(?string $publicKey = null, ?string $secretKey = null): array {
        return $this->listImages('owned', $publicKey, $secretKey);
    }

    /**
     * List images shared with this API key (GET /images/shared).
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of images
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listSharedImages(?string $publicKey = null, ?string $secretKey = null): array {
        return $this->listImages('shared', $publicKey, $secretKey);
    }

    /**
     * List images marked public (GET /images/public).
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of images
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listPublicImages(?string $publicKey = null, ?string $secretKey = null): array {
        return $this->listImages('public', $publicKey, $secretKey);
    }

    /**
     * Get details of a specific image.
     *
     * @param string $imageId Image ID
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Image details
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getImage(string $imageId, ?string $publicKey = null, ?string $secretKey = null): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', "/images/{$iid}", $publicKey, $secretKey);
    }

    /**
     * Delete an image.
     *
     * @param string $imageId Image ID to delete
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with deletion confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function deleteImage(string $imageId, ?string $publicKey = null, ?string $secretKey = null): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestWithSudo('DELETE', "/images/{$iid}", $publicKey, $secretKey);
    }

    /**
     * Lock an image to prevent deletion.
     *
     * @param string $imageId Image ID to lock
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with lock confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function lockImage(string $imageId, ?string $publicKey = null, ?string $secretKey = null): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/images/{$iid}/lock", $publicKey, $secretKey, []);
    }

    /**
     * Unlock an image to allow deletion.
     *
     * @param string $imageId Image ID to unlock
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with unlock confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function unlockImage(string $imageId, ?string $publicKey = null, ?string $secretKey = null): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestWithSudo('POST', "/images/{$iid}/unlock", $publicKey, $secretKey, []);
    }

    /**
     * Set visibility of an image.
     *
     * @param string $imageId Image ID
     * @param string $visibility Visibility level: "private" or "public"
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with visibility update confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function setImageVisibility(
        string $imageId,
        string $visibility,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/images/{$iid}/visibility", $publicKey, $secretKey, [
            'visibility' => $visibility,
        ]);
    }

    /**
     * Grant access to an image for another API key.
     *
     * @param string $imageId Image ID
     * @param string $trustedApiKey The API key to grant access to
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with grant confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function grantImageAccess(
        string $imageId,
        string $trustedApiKey,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/images/{$iid}/grant", $publicKey, $secretKey, [
            'api_key' => $trustedApiKey,
        ]);
    }

    /**
     * Revoke access to an image from another API key.
     *
     * @param string $imageId Image ID
     * @param string $trustedApiKey The API key to revoke access from
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with revoke confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function revokeImageAccess(
        string $imageId,
        string $trustedApiKey,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/images/{$iid}/revoke", $publicKey, $secretKey, [
            'api_key' => $trustedApiKey,
        ]);
    }

    /**
     * List API keys that have been granted access to an image.
     *
     * @param string $imageId Image ID
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of trusted API key information
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listImageTrusted(string $imageId, ?string $publicKey = null, ?string $secretKey = null): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $response = $this->makeRequest('GET', "/images/{$iid}/trusted", $publicKey, $secretKey);
        return $response['trusted_keys'] ?? $response['trusted'] ?? [];
    }

    /**
     * Transfer ownership of an image to another API key.
     *
     * @param string $imageId Image ID to transfer
     * @param string $toApiKey The API key to transfer ownership to
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with transfer confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function transferImage(
        string $imageId,
        string $toApiKey,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestWithSudo('POST', "/images/{$iid}/transfer", $publicKey, $secretKey, [
            'to_api_key' => $toApiKey,
        ]);
    }

    /**
     * Spawn a new service from an image.
     *
     * @param string $imageId Image ID to spawn from
     * @param string|null $name Optional service name
     * @param array|string|null $ports Optional port(s) to expose (array of ints or comma-separated string)
     * @param string|null $bootstrap Optional bootstrap command or URL
     * @param string $networkMode Network mode: "zerotrust" or "semitrusted"
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with spawned service info
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function spawnFromImage(
        string $imageId,
        ?string $name = null,
        $ports = null,
        ?string $bootstrap = null,
        string $networkMode = 'zerotrust',
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $data = [
            'network_mode' => $networkMode,
        ];
        if ($name !== null) {
            $data['name'] = $name;
        }
        if ($ports !== null) {
            // Convert ports to array if string
            if (is_string($ports)) {
                $ports = array_map('intval', explode(',', $ports));
            }
            $data['ports'] = $ports;
        }
        if ($bootstrap !== null) {
            $data['bootstrap'] = $bootstrap;
        }

        return $this->makeRequest('POST', "/images/{$iid}/spawn", $publicKey, $secretKey, $data);
    }

    /**
     * Clone an image to create a new image with a different name/description.
     *
     * @param string $imageId Image ID to clone
     * @param string|null $name Optional name for the cloned image
     * @param string|null $description Optional description for the cloned image
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with cloned image info
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function cloneImage(
        string $imageId,
        ?string $name = null,
        ?string $description = null,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $iid = self::validatePathSegment($imageId, 'imageId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $data = [];
        if ($name !== null) {
            $data['name'] = $name;
        }
        if ($description !== null) {
            $data['description'] = $description;
        }

        return $this->makeRequest('POST', "/images/{$iid}/clone", $publicKey, $secretKey, $data);
    }

    // =========================================================================
    // Session Methods
    // =========================================================================

    /**
     * List all active sessions for the authenticated account.
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of session arrays
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listSessions(?string $publicKey = null, ?string $secretKey = null): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $response = $this->makeRequest('GET', '/sessions', $publicKey, $secretKey);
        return $response['sessions'] ?? [];
    }

    /**
     * Get details of a specific session.
     *
     * @param string $sessionId Session ID
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Session details
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getSession(string $sessionId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', "/sessions/{$sid}", $publicKey, $secretKey);
    }

    /**
     * Create a new interactive session.
     *
     * @param string $language Programming language or shell (e.g., "bash", "python3")
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param array $opts Optional parameters: 'network_mode', 'ttl', 'shell', 'multiplexer', 'vcpu', 'os' (linux or freebsd)
     * @return array Session info including session_id and container_name
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function createSession(
        string $language,
        ?string $publicKey = null,
        ?string $secretKey = null,
        array $opts = []
    ): array {
        $os = isset($opts['os']) ? self::normalizeOs($opts['os']) : null;
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $data = [
            'network_mode' => $opts['network_mode'] ?? 'zerotrust',
            'ttl' => $opts['ttl'] ?? 3600,
        ];
        if (!empty($language)) {
            $data['shell'] = $language;
        }
        if (isset($opts['shell'])) {
            $data['shell'] = $opts['shell'];
        }
        if (isset($opts['multiplexer'])) {
            $data['multiplexer'] = $opts['multiplexer'];
        }
        if (isset($opts['vcpu']) && $opts['vcpu'] > 1) {
            $data['vcpu'] = $opts['vcpu'];
        }
        if (!empty($opts['audit'])) {
            $data['audit'] = true;
        }
        if (isset($opts['input_files'])) {
            $data['input_files'] = $opts['input_files'];
        }
        if ($os !== null) {
            $data['os'] = $os;
        }

        return $this->makeRequest('POST', '/sessions', $publicKey, $secretKey, $data);
    }

    /**
     * Delete (terminate) a session.
     *
     * @param string $sessionId Session ID to delete
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with deletion confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function deleteSession(string $sessionId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('DELETE', "/sessions/{$sid}", $publicKey, $secretKey);
    }

    /**
     * Freeze a session to pause execution and reduce resource usage.
     *
     * @param string $sessionId Session ID to freeze
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with freeze confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function freezeSession(string $sessionId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/sessions/{$sid}/freeze", $publicKey, $secretKey, []);
    }

    /**
     * Unfreeze a session to resume execution.
     *
     * @param string $sessionId Session ID to unfreeze
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with unfreeze confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function unfreezeSession(string $sessionId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/sessions/{$sid}/unfreeze", $publicKey, $secretKey, []);
    }

    /**
     * Boost a session's resources (increase vCPU, memory is derived: vcpu * 2048MB).
     *
     * @param string $sessionId Session ID to boost
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param int $vcpu Number of vCPUs (default: 2)
     * @return array Response array with boost confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function boostSession(
        string $sessionId,
        ?string $publicKey = null,
        ?string $secretKey = null,
        int $vcpu = 2
    ): array {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/sessions/{$sid}/boost", $publicKey, $secretKey, ['vcpu' => $vcpu]);
    }

    /**
     * Remove boost from a session (return to base resources).
     *
     * @param string $sessionId Session ID to unboost
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with unboost confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function unboostSession(string $sessionId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/sessions/{$sid}/unboost", $publicKey, $secretKey, []);
    }

    /**
     * Execute a shell command in an active session.
     *
     * Note: This is for one-shot commands. For interactive sessions, use WebSocket connection.
     *
     * @param string $sessionId Session ID
     * @param string $command Command to execute
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with command output
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function shellSession(
        string $sessionId,
        string $command,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $sid = self::validatePathSegment($sessionId, 'sessionId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $response = $this->makeRequest('POST', "/sessions/{$sid}/execute", $publicKey, $secretKey, ['language' => 'bash', 'code' => $command]);

        // If we got a job_id without inline output (or non-terminal status), poll until completion
        $jobId = $response['job_id'] ?? null;
        $status = $response['status'] ?? null;
        $terminal = in_array($status, ['completed', 'failed', 'timeout', 'cancelled'], true);
        if ($jobId && (
            (!array_key_exists('stdout', $response) && !array_key_exists('output', $response) && !$terminal)
            || in_array($status, ['pending', 'running', 'queued'], true)
        )) {
            self::validatePathSegment((string)$jobId, 'jobId');
            return $this->waitForJob((string)$jobId, $publicKey, $secretKey);
        }

        return $response;
    }

    // =========================================================================
    // Service Methods
    // =========================================================================

    /**
     * List all services for the authenticated account.
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array List of service arrays
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function listServices(?string $publicKey = null, ?string $secretKey = null): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $response = $this->makeRequest('GET', '/services', $publicKey, $secretKey);
        return $response['services'] ?? [];
    }

    /**
     * Create a new persistent service.
     *
     * @param string $name Service name
     * @param array|string $ports Port(s) to expose (array of ints or comma-separated string)
     * @param string $bootstrap Bootstrap command or URL
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param array $opts Optional parameters: 'network_mode', 'vcpu', 'service_type', 'custom_domains', 'bootstrap_content', 'input_files', 'os' (linux or freebsd)
     * @return array Service info including service_id
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function createService(
        string $name,
        $ports,
        string $bootstrap,
        ?string $publicKey = null,
        ?string $secretKey = null,
        array $opts = []
    ): array {
        $os = isset($opts['os']) ? self::normalizeOs($opts['os']) : null;
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        // Convert ports to array if string
        if (is_string($ports)) {
            $ports = array_map('intval', explode(',', $ports));
        }

        $data = [
            'name' => $name,
            'ports' => $ports,
            'bootstrap' => $bootstrap,
        ];

        if (isset($opts['network_mode'])) {
            $data['network_mode'] = $opts['network_mode'];
        }
        if (isset($opts['vcpu']) && $opts['vcpu'] > 1) {
            $data['vcpu'] = $opts['vcpu'];
        }
        if (isset($opts['service_type'])) {
            $data['service_type'] = $opts['service_type'];
        }
        if (isset($opts['custom_domains'])) {
            $data['custom_domains'] = $opts['custom_domains'];
        }
        if (isset($opts['bootstrap_content'])) {
            $data['bootstrap_content'] = $opts['bootstrap_content'];
        }
        if (isset($opts['input_files'])) {
            $data['input_files'] = $opts['input_files'];
        }
        if (isset($opts['unfreeze_on_demand']) && $opts['unfreeze_on_demand']) {
            $data['unfreeze_on_demand'] = true;
        }
        if ($os !== null) {
            $data['os'] = $os;
        }

        return $this->makeRequest('POST', '/services', $publicKey, $secretKey, $data);
    }

    /**
     * Get details of a specific service.
     *
     * @param string $serviceId Service ID
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Service details
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getService(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', "/services/{$sid}", $publicKey, $secretKey);
    }

    /**
     * Update a service (e.g., resize vCPU).
     *
     * @param string $serviceId Service ID
     * @param array $opts Update parameters: 'vcpu', 'name', etc.
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Updated service details
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function updateService(
        string $serviceId,
        array $opts,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('PATCH', "/services/{$sid}", $publicKey, $secretKey, $opts);
    }

    /**
     * Delete (destroy) a service.
     *
     * @param string $serviceId Service ID to delete
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with deletion confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function deleteService(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestWithSudo('DELETE', "/services/{$sid}", $publicKey, $secretKey);
    }

    /**
     * Freeze a service to pause execution and reduce resource usage.
     *
     * @param string $serviceId Service ID to freeze
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with freeze confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function freezeService(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/services/{$sid}/freeze", $publicKey, $secretKey, []);
    }

    /**
     * Unfreeze a service to resume execution.
     *
     * @param string $serviceId Service ID to unfreeze
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with unfreeze confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function unfreezeService(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/services/{$sid}/unfreeze", $publicKey, $secretKey, []);
    }

    /**
     * Lock a service to prevent deletion.
     *
     * @param string $serviceId Service ID to lock
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with lock confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function lockService(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/services/{$sid}/lock", $publicKey, $secretKey, []);
    }

    /**
     * Unlock a service to allow deletion.
     *
     * @param string $serviceId Service ID to unlock
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with unlock confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function unlockService(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestWithSudo('POST', "/services/{$sid}/unlock", $publicKey, $secretKey, []);
    }

    /**
     * Update custom domains for a service.
     *
     * @param string $serviceId Service ID
     * @param array $domains List of domain strings
     * @param string $action "custom_domains" (replace), "add" (merge), or "remove" (subtract)
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with updated domains
     * @throws \InvalidArgumentException Invalid action or service ID
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function updateServiceDomains(
        string $serviceId,
        array $domains,
        string $action = 'custom_domains',
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        if (!in_array($action, ['custom_domains', 'add', 'remove'], true)) {
            throw new \InvalidArgumentException("Invalid domains action '{$action}': must be 'custom_domains', 'add', or 'remove'");
        }
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('PUT', "/services/{$sid}/domains", $publicKey, $secretKey, [$action => array_values($domains)]);
    }

    /**
     * Set unfreeze_on_demand flag for a service.
     *
     * @param string $serviceId Service ID
     * @param bool $enabled Whether to enable unfreeze on demand
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with update confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function setUnfreezeOnDemand(string $serviceId, bool $enabled, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('PATCH', "/services/{$sid}", $publicKey, $secretKey, ['unfreeze_on_demand' => $enabled]);
    }

    /**
     * Set show_freeze_page flag for a service.
     *
     * @param string $serviceId Service ID
     * @param bool $enabled Whether to enable show freeze page
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with update confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function setShowFreezePage(string $serviceId, bool $enabled, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('PATCH', "/services/{$sid}", $publicKey, $secretKey, ['show_freeze_page' => $enabled]);
    }

    /**
     * Get bootstrap logs for a service.
     *
     * @param string $serviceId Service ID
     * @param bool $all If true, get all logs; if false, get last 9000 lines
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with log content
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getServiceLogs(
        string $serviceId,
        bool $all = false,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $path = "/services/{$sid}/logs" . ($all ? '?all=true' : '');
        return $this->makeRequest('GET', $path, $publicKey, $secretKey);
    }

    /**
     * Get environment vault status for a service.
     *
     * @param string $serviceId Service ID
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with vault status (has_vault, count, updated_at)
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function getServiceEnv(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', "/services/{$sid}/env", $publicKey, $secretKey);
    }

    /**
     * Set environment vault for a service.
     *
     * @param string $serviceId Service ID
     * @param string $env Environment content in .env format (KEY=VALUE\nKEY2=VALUE2)
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with update confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function setServiceEnv(
        string $serviceId,
        string $env,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequestRaw('PUT', "/services/{$sid}/env", $publicKey, $secretKey, $env, 'text/plain');
    }

    /**
     * Delete environment vault for a service.
     *
     * @param string $serviceId Service ID
     * @param array|null $keys Individual key deletion is not supported by DELETE /services/:id/env;
     *                         passing a non-null value throws InvalidArgumentException to prevent
     *                         accidental full-vault deletion.
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with deletion confirmation
     * @throws \InvalidArgumentException When $keys is non-null or $serviceId is invalid
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function deleteServiceEnv(
        string $serviceId,
        ?array $keys = null,
        ?string $publicKey = null,
        ?string $secretKey = null
    ): array {
        if ($keys !== null) {
            throw new \InvalidArgumentException(
                'Deleting individual keys is not supported by DELETE /services/:id/env; ' .
                'export with exportServiceEnv, edit locally, and call setServiceEnv'
            );
        }
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('DELETE', "/services/{$sid}/env", $publicKey, $secretKey);
    }

    /**
     * Export environment vault for a service (returns .env format).
     *
     * @param string $serviceId Service ID
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with env content
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function exportServiceEnv(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/services/{$sid}/env/export", $publicKey, $secretKey, []);
    }

    /**
     * Redeploy a service (re-run bootstrap script).
     *
     * @param string $serviceId Service ID
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param array $opts Optional parameters: 'input_files', 'bootstrap', 'bootstrap_content'
     * @return array Response array with redeploy confirmation
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function redeployService(string $serviceId, ?string $publicKey = null, ?string $secretKey = null, array $opts = []): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $data = [];
        if (isset($opts['input_files'])) {
            $data['input_files'] = $opts['input_files'];
        }
        if (isset($opts['bootstrap']) && $opts['bootstrap'] !== '') {
            $data['bootstrap'] = $opts['bootstrap'];
        }
        if (isset($opts['bootstrap_content']) && $opts['bootstrap_content'] !== '') {
            $data['bootstrap_content'] = $opts['bootstrap_content'];
        }
        return $this->makeRequest('POST', "/services/{$sid}/redeploy", $publicKey, $secretKey, $data);
    }

    /**
     * Execute a command in a running service container.
     *
     * @param string $serviceId Service ID
     * @param string $command Command to execute
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param int $timeout Timeout in milliseconds (default: 30000)
     * @return array Response array with command output (stdout, stderr, exit_code)
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function executeInService(
        string $serviceId,
        string $command,
        ?string $publicKey = null,
        ?string $secretKey = null,
        int $timeout = 30000
    ): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);

        $response = $this->makeRequest('POST', "/services/{$sid}/execute", $publicKey, $secretKey, [
            'command' => $command,
            'timeout' => $timeout,
        ]);

        // If we got a job_id, poll until completion
        $jobId = $response['job_id'] ?? null;
        if ($jobId) {
            return $this->waitForJob($jobId, $publicKey, $secretKey);
        }

        return $response;
    }

    /**
     * Resize a service's vCPU allocation.
     *
     * @param string $serviceId Service ID to resize
     * @param int $vcpu Number of vCPUs (1-8 typically)
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with updated service info
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function resizeService(string $serviceId, int $vcpu, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('PATCH', "/services/{$sid}", $publicKey, $secretKey, ['vcpu' => $vcpu]);
    }

    // =========================================================================
    // Service Fork & Cron (parity with un.c / un.h)
    // =========================================================================

    /**
     * Fork a running service into a new service (POST /services/{id}/fork).
     *
     * Only the options given are sent.
     *
     * @param string $serviceId Service ID to fork
     * @param array $opts Options: name (string), ports (int[] or "80,443"), vcpu (int),
     *                    network (string), start (bool; false creates the fork without starting it)
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array New service (id, forked_from, fork_ms, ...)
     * @throws \InvalidArgumentException Invalid service ID or ports list
     */
    public function serviceFork(string $serviceId, array $opts = [], ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        $body = self::buildForkBody($opts);
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', "/services/{$sid}/fork", $publicKey, $secretKey, $body);
    }

    /**
     * Get a service's cron entries (GET /services/{id}/cron).
     *
     * @return array Cron state and entries
     */
    public function serviceCronGet(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', "/services/{$sid}/cron", $publicKey, $secretKey);
    }

    /**
     * Set a service's cron entries (PUT /services/{id}/cron).
     *
     * Body: {"entries": [{"schedule", "command"}]} plus "max_unattended" when given.
     * $schedule may instead be a list of ['schedule' => ..., 'command' => ...] entries
     * ($command is then ignored).
     *
     * @param string $serviceId Service ID
     * @param string|array $schedule Cron schedule (e.g. "*\/5 * * * *") or list of entries
     * @param string|null $command Command to run
     * @param int|null $maxUnattended Optional max_unattended
     * @return array Updated cron state
     * @throws \InvalidArgumentException Missing schedule or command
     */
    public function serviceCronSet(string $serviceId, $schedule, ?string $command = null, $maxUnattended = null, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        $body = self::buildCronSetBody($schedule, $command, $maxUnattended);
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('PUT', "/services/{$sid}/cron", $publicKey, $secretKey, $body);
    }

    /**
     * Load cron entries from /etc/crontabs/root in the service
     * (PUT /services/{id}/cron with {"sync_crontab": true}).
     *
     * @return array Updated cron state
     */
    public function serviceCronSync(string $serviceId, $maxUnattended = null, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        $body = self::withMaxUnattended(['sync_crontab' => true], $maxUnattended);
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('PUT', "/services/{$sid}/cron", $publicKey, $secretKey, $body);
    }

    /**
     * Remove all of a service's cron entries (DELETE /services/{id}/cron).
     *
     * @return array Response
     */
    public function serviceCronClear(string $serviceId, ?string $publicKey = null, ?string $secretKey = null): array {
        $sid = self::validatePathSegment($serviceId, 'serviceId');
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('DELETE', "/services/{$sid}/cron", $publicKey, $secretKey);
    }

    /**
     * Body for POST /services/{id}/fork carrying only the options given.
     */
    public static function buildForkBody(array $opts): array {
        $body = [];
        if (isset($opts['name']) && $opts['name'] !== '') {
            $body['name'] = (string)$opts['name'];
        }
        if (array_key_exists('ports', $opts) && $opts['ports'] !== null && $opts['ports'] !== '' && $opts['ports'] !== []) {
            $body['ports'] = self::parseForkPorts($opts['ports']);
        }
        if (array_key_exists('vcpu', $opts) && $opts['vcpu'] !== null) {
            $vcpu = $opts['vcpu'];
            if (!is_int($vcpu) || $vcpu < 1 || $vcpu > 8) {
                throw new \InvalidArgumentException('vcpu must be an integer between 1 and 8');
            }
            $body['vcpu'] = $vcpu;
        }
        $net = $opts['network_mode'] ?? $opts['network'] ?? null;
        if ($net !== null && $net !== '') {
            if (!is_string($net) || !in_array($net, ['zerotrust', 'semitrusted'], true)) {
                throw new \InvalidArgumentException("network_mode must be 'zerotrust' or 'semitrusted'");
            }
            $body['network_mode'] = $net;
        }
        if (array_key_exists('start', $opts) && $opts['start'] !== null) {
            if (!is_bool($opts['start'])) {
                throw new \InvalidArgumentException('start must be a boolean');
            }
            $body['start'] = $opts['start'];
        }
        return $body;
    }

    /**
     * Ports as a list of ints from an array or a comma-separated string.
     */
    private static function parseForkPorts($ports): array {
        if (is_array($ports)) {
            $items = array_values($ports);
        } elseif (is_string($ports)) {
            $items = explode(',', $ports);
        } else {
            throw new \InvalidArgumentException('Invalid ports list: ' . json_encode($ports));
        }
        if ($items === []) {
            throw new \InvalidArgumentException('Invalid ports list: ' . json_encode($ports));
        }
        $out = [];
        foreach ($items as $p) {
            if (is_int($p)) {
                $n = $p;
            } elseif (is_string($p)) {
                $t = trim($p);
                if ($t === '' || !preg_match('/^\d+$/', $t)) {
                    throw new \InvalidArgumentException('Invalid ports list: ' . json_encode($ports));
                }
                $n = (int)$t;
            } else {
                throw new \InvalidArgumentException('Invalid ports list: ' . json_encode($ports));
            }
            if ($n < 1 || $n > 65535) {
                throw new \InvalidArgumentException('Invalid ports list: ' . json_encode($ports));
            }
            $out[] = $n;
        }
        return $out;
    }

    /**
     * Body for PUT /services/{id}/cron (single entry or list of entries).
     */
    public static function buildCronSetBody($schedule, ?string $command = null, $maxUnattended = null): array {
        $entries = [];
        if (is_array($schedule)) {
            foreach ($schedule as $e) {
                $s = is_array($e) ? ($e['schedule'] ?? '') : '';
                $c = is_array($e) ? ($e['command'] ?? '') : '';
                if ((string)$s === '' || (string)$c === '') {
                    throw new \InvalidArgumentException('Schedule and command are required');
                }
                $entries[] = ['schedule' => (string)$s, 'command' => (string)$c];
            }
        } else {
            if ((string)$schedule === '' || (string)$command === '') {
                throw new \InvalidArgumentException('Schedule and command are required');
            }
            $entries[] = ['schedule' => (string)$schedule, 'command' => (string)$command];
        }
        if ($entries === []) {
            throw new \InvalidArgumentException('Schedule and command are required');
        }
        return self::withMaxUnattended(['entries' => $entries], $maxUnattended);
    }

    /**
     * Add "max_unattended" to a cron body when given (integer 1..100).
     */
    private static function withMaxUnattended(array $body, $maxUnattended): array {
        if ($maxUnattended !== null) {
            if (!is_int($maxUnattended) || $maxUnattended < 1 || $maxUnattended > 100) {
                throw new \InvalidArgumentException('max_unattended must be an integer between 1 and 100');
            }
            $body['max_unattended'] = $maxUnattended;
        }
        return $body;
    }

    // =========================================================================
    // Key Validation
    // =========================================================================

    /**
     * Validate API keys.
     *
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @return array Response array with validation result
     * @throws CredentialsException Missing credentials
     * @throws ApiException API request failed
     */
    public function validateKeys(?string $publicKey = null, ?string $secretKey = null): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('POST', '/keys/validate', $publicKey, $secretKey, null);
    }

    // =========================================================================
    // Key Self, Buy Credit & Invoices (parity with un.c)
    // =========================================================================

    /** Coins POST {portal}/api/invoices accepts, with each one's minimum in USD. */
    public const INVOICE_COIN_MINIMUMS = ['CARD' => 20, 'BTC' => 20, 'LTC' => 10, 'XMR' => 10, 'DOGE' => 10];

    /** Largest whole-USD invoice amount accepted. */
    public const INVOICE_MAX_USD = 1000000;

    /**
     * Get our key's account details (GET /keys/self, HMAC-signed).
     *
     * @return array paid, billing, balance_usd, concurrency_max, features,
     *               free_allowance, buy_credit_url, fund, ...
     */
    public function keysSelf(?string $publicKey = null, ?string $secretKey = null): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        return $this->makeRequest('GET', '/keys/self', $publicKey, $secretKey);
    }

    /**
     * Portal base: explicit arg, else UNSANDBOX_PORTAL_URL, else https://unsandbox.com.
     *
     * @throws \InvalidArgumentException Not http(s):// or contains unsafe characters
     */
    private static function portalBaseUrl(?string $portalBase = null): string {
        $base = (string)$portalBase;
        if ($base === '') {
            $env = getenv('UNSANDBOX_PORTAL_URL');
            $base = ($env !== false && $env !== '') ? $env : 'https://unsandbox.com';
        }
        if (!preg_match('#^https?://#', $base) || preg_match('/[\x00-\x20\x7f\'"<>]/', $base)) {
            throw new \InvalidArgumentException('Invalid portal URL: ' . json_encode($base) . ' (must start with http:// or https://)');
        }
        return rtrim($base, '/');
    }

    /**
     * Build the portal buy-credit URL for a public key (pure helper, no network).
     *
     * @param string|null $publicKey Public key (percent-encoded into ?key=)
     * @param string|null $portalBase Portal URL (default UNSANDBOX_PORTAL_URL or https://unsandbox.com)
     * @return string "{portal}/buy-credit?key=..." or "{portal}/buy-credit" when key is empty
     */
    public static function buyCreditUrl(?string $publicKey = null, ?string $portalBase = null): string {
        $base = self::portalBaseUrl($portalBase);
        if ($publicKey === null || $publicKey === '') {
            return $base . '/buy-credit';
        }
        return $base . '/buy-credit?key=' . rawurlencode($publicKey);
    }

    /**
     * Validate an invoice request and build its body.
     *
     * @throws \InvalidArgumentException Unsupported coin, invalid amount, below minimum, or CARD without key
     */
    public static function buildInvoiceBody($amountUsd, ?string $paymentMethod, ?string $publicKey): array {
        $coin = strtoupper(trim((string)$paymentMethod));
        if ($coin === '') {
            $coin = 'CARD';
        }
        $minUsd = self::INVOICE_COIN_MINIMUMS[$coin] ?? 0;
        if ($minUsd === 0) {
            throw new \InvalidArgumentException('paymentMethod must be one of CARD, LTC, XMR, DOGE, BTC (got ' . json_encode($paymentMethod) . ')');
        }
        $amount = $amountUsd;
        if (is_string($amount) && preg_match('/^\d+$/', trim($amount))) {
            $amount = (int)trim($amount);
        } elseif (is_float($amount) && floor($amount) === $amount) {
            $amount = (int)$amount;
        }
        if (!is_int($amount) || $amount <= 0 || $amount > self::INVOICE_MAX_USD) {
            throw new \InvalidArgumentException('amountUsd must be a positive whole USD amount (got ' . json_encode($amountUsd) . ')');
        }
        if ($amount < $minUsd) {
            throw new \InvalidArgumentException("minimum purchase with {$coin} is \${$minUsd} (got \${$amount})");
        }
        $hasPk = $publicKey !== null && $publicKey !== '';
        if ($coin === 'CARD' && !$hasPk) {
            throw new \InvalidArgumentException('paymentMethod CARD needs a public key to credit');
        }
        $body = ['amount_usd' => $amount, 'payment_method' => $coin];
        if ($hasPk) {
            $body['public_key'] = $publicKey;
        }
        return $body;
    }

    /**
     * Explicit public key, else the resolved one when credentials exist, else null.
     */
    private function invoicePublicKey(?string $publicKey): ?string {
        if ($publicKey !== null && $publicKey !== '') {
            return $publicKey;
        }
        try {
            [$pk] = $this->resolveCredentials(null, null);
            return $pk;
        } catch (\Throwable $e) {
            $env = getenv('UNSANDBOX_PUBLIC_KEY');
            return ($env !== false && $env !== '') ? $env : null;
        }
    }

    /**
     * Create a credit invoice: POST {portal}/api/invoices (portal host, no HMAC;
     * the public key only names whose credit to fund, the secret key is never sent).
     *
     * @param int $amountUsd Whole USD (min $20 CARD/BTC, $10 LTC/XMR/DOGE)
     * @param string $paymentMethod CARD (default), BTC, LTC, XMR or DOGE (case-insensitive)
     * @param string|null $publicKey Key to credit (defaults to resolved key; required for CARD)
     * @param string|null $portalBase Portal URL (default UNSANDBOX_PORTAL_URL or https://unsandbox.com)
     * @return array id/invoice_id, checkout_url or payment_address, status_url, handoff_message, ...
     * @throws \InvalidArgumentException Unsupported coin, invalid amount, below minimum, or CARD without key
     */
    public function createInvoice($amountUsd, string $paymentMethod = 'CARD', ?string $publicKey = null, ?string $portalBase = null): array {
        $base = self::portalBaseUrl($portalBase);
        $body = self::buildInvoiceBody($amountUsd, $paymentMethod, $this->invoicePublicKey($publicKey));
        $ch = curl_init($base . '/api/invoices');
        curl_setopt($ch, CURLOPT_RETURNTRANSFER, true);
        curl_setopt($ch, CURLOPT_POST, true);
        curl_setopt($ch, CURLOPT_POSTFIELDS, json_encode($body));
        curl_setopt($ch, CURLOPT_HTTPHEADER, ['Content-Type: application/json', 'Accept: application/json']);
        curl_setopt($ch, CURLOPT_TIMEOUT, 60);
        [$response, $httpCode, $error, $retryAfter] = self::curlExecCapture($ch);

        if ($response === false) {
            throw new ApiException("cURL error: {$error}");
        }
        if ($httpCode < 200 || $httpCode >= 300) {
            throw ApiException::fromHttp((int)$httpCode, (string)$response, $retryAfter);
        }
        $decoded = json_decode($response, true);
        if (!is_array($decoded)) {
            throw new ApiException("Invalid JSON response: " . json_last_error_msg());
        }
        return $decoded;
    }

    // =========================================================================
    // PaaS Logs Functions
    // =========================================================================

    private static ?string $lastError = null;

    // Platform logs live on the portal (RequireLogAccess, partner keys), not the API host:
    // GET {portalBase}/logs/{api|portal|pool/NODE|all}[/stream]. HMAC signs the path only.

    /**
     * Portal base URL: UNSANDBOX_PORTAL_URL or https://unsandbox.com, no trailing slash.
     */
    public static function portalBase(): string {
        $url = getenv('UNSANDBOX_PORTAL_URL');
        return rtrim(($url !== false && $url !== '') ? $url : 'https://unsandbox.com', '/');
    }

    private static function validatePathSegment(string $value, string $name = 'id'): string {
        if ($value === '' || $value === '.' || $value === '..' || !preg_match('/^[A-Za-z0-9._-]+$/', $value)) {
            throw new \InvalidArgumentException("Invalid {$name}: must match ^[A-Za-z0-9._-]+$");
        }
        return rawurlencode($value);
    }

    /**
     * Check that an artifact filename returned by the API is a safe basename.
     *
     * Rejects empty names, names over 255 bytes, '.', '..', any '..' sequence,
     * path separators ('/' or '\'), a leading '-', and NUL/control bytes.
     */
    public static function isSafeArtifactFilename($name): bool {
        if (!is_string($name) || $name === '' || strlen($name) > 255) {
            return false;
        }
        if ($name === '.' || $name === '..' || strpos($name, '..') !== false) {
            return false;
        }
        if (strpbrk($name, "/\\") !== false || $name[0] === '-') {
            return false;
        }
        if (preg_match('/[\x00-\x1F\x7F]/', $name)) {
            return false;
        }
        return true;
    }

    /**
     * Save execute-response artifacts ({filename, content_base64} or
     * {filename, content}, base64 encoded) into $outputDir.
     *
     * Unsafe filenames are skipped with a warning on stderr. The output
     * directory is created with mode 0700 when missing and refused when it is
     * a symlink. Each file is written to an exclusively created temp file in
     * the same directory and renamed into place; symlink destinations are
     * refused.
     *
     * @return int Number of artifacts saved
     */
    public static function saveArtifacts($artifacts, string $outputDir = '.'): int {
        if (!is_array($artifacts) || $artifacts === []) {
            return 0;
        }
        if ($outputDir === '') {
            $outputDir = '.';
        }
        if (is_link($outputDir)) {
            fwrite(STDERR, "Error: refusing to save artifacts: output directory is a symlink: {$outputDir}\n");
            return 0;
        }
        if (!file_exists($outputDir)) {
            if (!@mkdir($outputDir, 0700, true) && !is_dir($outputDir)) {
                fwrite(STDERR, "Error: cannot create output directory: {$outputDir}\n");
                return 0;
            }
        } elseif (!is_dir($outputDir)) {
            fwrite(STDERR, "Error: output path is not a directory: {$outputDir}\n");
            return 0;
        }

        $saved = 0;
        foreach ($artifacts as $artifact) {
            if (!is_array($artifact)) {
                fwrite(STDERR, "Warning: skipping malformed artifact entry\n");
                continue;
            }
            $name = $artifact['filename'] ?? null;
            if (!self::isSafeArtifactFilename($name)) {
                fwrite(STDERR, "Warning: skipping artifact with unsafe filename: " . json_encode($name) . "\n");
                continue;
            }
            $encoded = null;
            if (isset($artifact['content_base64']) && is_string($artifact['content_base64'])) {
                $encoded = $artifact['content_base64'];
            } elseif (isset($artifact['content']) && is_string($artifact['content'])) {
                $encoded = $artifact['content'];
            }
            $content = $encoded === null ? false : base64_decode($encoded, true);
            if ($content === false) {
                fwrite(STDERR, "Warning: skipping artifact with missing or invalid content: {$name}\n");
                continue;
            }

            $target = $outputDir . DIRECTORY_SEPARATOR . $name;
            clearstatcache(true, $target);
            if (is_link($target)) {
                fwrite(STDERR, "Warning: skipping artifact, destination is a symlink: {$target}\n");
                continue;
            }
            if (file_exists($target) && !is_file($target)) {
                fwrite(STDERR, "Warning: skipping artifact, destination is not a regular file: {$target}\n");
                continue;
            }

            $tmp = null;
            $fh = false;
            for ($attempt = 0; $attempt < 8 && $fh === false; $attempt++) {
                $tmp = $outputDir . DIRECTORY_SEPARATOR . '.un-artifact-' . bin2hex(random_bytes(8)) . '.tmp';
                $fh = @fopen($tmp, 'xb');
            }
            if ($fh === false) {
                fwrite(STDERR, "Warning: cannot create temp file for artifact: {$name}\n");
                continue;
            }
            @chmod($tmp, 0600);
            $written = fwrite($fh, $content);
            $closed = fclose($fh);
            if ($written !== strlen($content) || !$closed) {
                @unlink($tmp);
                fwrite(STDERR, "Warning: failed to write artifact: {$name}\n");
                continue;
            }
            clearstatcache(true, $target);
            if (is_link($target)) {
                @unlink($tmp);
                fwrite(STDERR, "Warning: skipping artifact, destination is a symlink: {$target}\n");
                continue;
            }
            if (!@rename($tmp, $target)) {
                @unlink($tmp);
                fwrite(STDERR, "Warning: failed to save artifact: {$target}\n");
                continue;
            }
            fwrite(STDERR, "Saved artifact: {$target}\n");
            $saved++;
        }
        return $saved;
    }

    private static function logsPath(string $source, bool $stream = false): string {
        if ($source === '') {
            return '/logs/all' . ($stream ? '/stream' : '');
        }
        $parts = explode('/', $source);
        if (count($parts) === 1) {
            $seg = self::validatePathSegment($parts[0], 'source');
            return "/logs/{$seg}" . ($stream ? '/stream' : '');
        }
        if (count($parts) === 2 && $parts[0] === 'pool') {
            $node = self::validatePathSegment($parts[1], 'pool node');
            return "/logs/pool/{$node}" . ($stream ? '/stream' : '');
        }
        throw new \InvalidArgumentException("Invalid log source '{$source}'");
    }

    private static function logsQuery(array $params): string {
        $parts = [];
        foreach ($params as $k => $v) {
            if ($v === null || $v === '') continue;
            $parts[] = $k . '=' . rawurlencode((string)$v);
        }
        return $parts ? '?' . implode('&', $parts) : '';
    }

    /**
     * Signed GET to the portal. With $onData set, streams the body through it.
     * Returns [httpCode, body, curlError, retryAfterSeconds|null].
     */
    private function portalLogsGet(string $path, string $query, string $publicKey, string $secretKey, ?callable $onData = null): array {
        $timestamp = time();
        $signature = $this->signRequest($secretKey, $timestamp, 'GET', $path);
        $headers = [
            'Authorization: Bearer ' . self::stripHeaderCtl($publicKey),
            "X-Timestamp: {$timestamp}",
            "X-Signature: {$signature}",
        ];
        $ch = curl_init(self::portalBase() . $path . $query);
        $body = '';
        $opts = [CURLOPT_USERAGENT => 'un-php/2.0', CURLOPT_CONNECTTIMEOUT => 30, CURLOPT_FOLLOWLOCATION => false];
        if ($onData !== null) {
            $headers[] = 'Accept: text/event-stream';
            $opts[CURLOPT_HTTP_VERSION] = CURL_HTTP_VERSION_1_1;
            $opts[CURLOPT_LOW_SPEED_LIMIT] = 1;
            $opts[CURLOPT_LOW_SPEED_TIME] = 120;
            $opts[CURLOPT_WRITEFUNCTION] = function ($ch, $data) use (&$body, $onData) {
                if (curl_getinfo($ch, CURLINFO_RESPONSE_CODE) === 200) {
                    $onData($data);
                } else {
                    $body .= $data;
                }
                return strlen($data);
            };
        } else {
            $opts[CURLOPT_RETURNTRANSFER] = true;
            $opts[CURLOPT_TIMEOUT] = 120;
        }
        $opts[CURLOPT_HTTPHEADER] = $headers;
        $retryAfter = null;
        $opts[CURLOPT_HEADERFUNCTION] = function ($h, $line) use (&$retryAfter) {
            $p = strpos($line, ':');
            if ($p !== false && strtolower(trim(substr($line, 0, $p))) === 'retry-after') {
                $retryAfter = self::parseRetryAfter(trim(substr($line, $p + 1)));
            }
            return strlen($line);
        };
        curl_setopt_array($ch, $opts);
        $res = curl_exec($ch);
        $code = (int)curl_getinfo($ch, CURLINFO_RESPONSE_CODE);
        $err = $res === false ? curl_error($ch) : null;
        curl_close($ch);
        if ($onData === null && is_string($res)) $body = $res;
        return [$code, $body, $err, $retryAfter];
    }

    /**
     * Build an SSE parser: feed it raw chunks, it calls $emit(?source, line) per data event.
     */
    private static function sseParser(callable $emit): callable {
        $buf = '';
        return function (string $chunk) use (&$buf, $emit) {
            $buf .= $chunk;
            while (($idx = strpos($buf, "\n")) !== false) {
                $line = rtrim(substr($buf, 0, $idx), "\r");
                $buf = substr($buf, $idx + 1);
                if (strpos($line, 'data: ') !== 0) continue;
                $data = substr($line, 6);
                if ($data === ':keepalive') continue;
                $entry = json_decode($data, true);
                if (is_array($entry)) {
                    if (array_key_exists('line', $entry)) $emit($entry['source'] ?? null, (string)$entry['line']);
                } else {
                    $emit(null, $data);
                }
            }
        };
    }

    /**
     * Fetch batch logs from the portal (partner log access).
     *
     * @param string $source Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
     * @param int $lines Number of lines to fetch (1-10000)
     * @param string $since Time window - "1m", "5m", "1h", "1d"
     * @param string|null $grep Optional filter pattern
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param string|null $level Optional minimum level (debug, info, notice, warning, err, crit)
     * @return array {source, lines:[...]} or, for "all", {sources, lines:[{source,line}]}
     * @throws CredentialsException Missing credentials
     * @throws ApiException Request failed
     */
    public function logsFetch(
        string $source = 'all',
        int $lines = 100,
        string $since = '5m',
        ?string $grep = null,
        ?string $publicKey = null,
        ?string $secretKey = null,
        ?string $level = null
    ): array {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $lines = max(1, min(10000, $lines));
        [$code, $body, $err, $retryAfter] = $this->portalLogsGet(self::logsPath($source),
            self::logsQuery(['lines' => $lines, 'since' => $since, 'grep' => $grep, 'level' => $level]),
            $publicKey, $secretKey);
        if ($err !== null) throw new ApiException("Network error: {$err}");
        if ($code !== 200) throw ApiException::fromHttp($code, (string)$body, $retryAfter);
        $decoded = json_decode($body, true);
        if (!is_array($decoded)) throw new ApiException('Invalid JSON response');
        return $decoded;
    }

    /**
     * Stream logs from the portal via Server-Sent Events (one connection).
     *
     * Blocks until interrupted or server closes connection.
     *
     * @param string $source Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
     * @param string|null $grep Optional filter pattern
     * @param callable|null $callback Function called for each log line (signature: callback(source, line))
     * @param string|null $publicKey Optional API key
     * @param string|null $secretKey Optional API secret
     * @param string|null $level Optional minimum level
     * @throws CredentialsException Missing credentials
     * @throws ApiException Request failed
     */
    public function logsStream(
        string $source = 'all',
        ?string $grep = null,
        ?callable $callback = null,
        ?string $publicKey = null,
        ?string $secretKey = null,
        ?string $level = null
    ): void {
        [$publicKey, $secretKey] = $this->resolveCredentials($publicKey, $secretKey);
        $parser = self::sseParser(function ($src, $line) use ($source, $callback) {
            $src = $src ?? $source;
            if ($callback !== null) {
                $callback($src, $line);
            } else {
                printf("%-12s %s\n", $src, $line);
                fflush(STDOUT);
            }
        });
        [$code, $body, $err, $retryAfter] = $this->portalLogsGet(self::logsPath($source, true),
            self::logsQuery(['grep' => $grep, 'level' => $level]), $publicKey, $secretKey, $parser);
        if ($code !== 200) {
            if ($err !== null && $code === 0) throw new ApiException("Network error: {$err}");
            throw ApiException::fromHttp($code, (string)$body, $retryAfter);
        }
    }

    private const PAAS_LOGS_HELP = <<<'HELP'
Usage: un.php paas logs [options]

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
HELP;

    /**
     * Cursor file path, or null when HOME is unset/empty (never fall back to
     * writing under the filesystem root).
     */
    private static function logCursorPath(): ?string {
        $home = getenv('HOME');
        if ($home === false || $home === '') return null;
        return $home . '/.unsandbox/paas_log_cursor';
    }

    /**
     * Read cursor file $path (symlinks refused) as a since= window, or null.
     */
    private static function readLogCursor(?string $path): ?string {
        if ($path === null || $path === '') return null;
        $raw = self::readPrivateNoFollow($path);
        if ($raw === null) return null;
        $ts = (int)trim($raw);
        if ($ts <= 0) return null;
        return max(5, time() - $ts) . 's';
    }

    /**
     * Record now in cursor file $path. ~/.unsandbox is created 0700 only for
     * our default path; the parent of a user-specified --cursor-file is never
     * created or chmodded.
     */
    private static function writeLogCursor(?string $path, bool $isDefault): void {
        if ($path === null || $path === '') return;
        if ($isDefault) {
            $dir = dirname($path);
            if (!is_dir($dir)) @mkdir($dir, 0700, true);
        }
        // Best effort: refuses symlinks, random O_EXCL 0600 temp + rename
        self::writeFileAtomic0600($path, time() . "\n");
    }

    private static function httpErrorText(int $code, string $body, ?int $retryAfter = null): string {
        $e = ApiException::fromHttp($code, $body, $retryAfter);
        $lines = array_merge(["Error: HTTP {$code} \u{2014} " . $e->getMessage()], $e->hintLines());
        return implode("\n", $lines);
    }

    /**
     * `un paas logs` - mirrors the C client's flags, output and exit codes.
     */
    public function cliPaas(array $args): int {
        if (!$args) {
            fwrite(STDERR, "Usage: un.php paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n");
            return 1;
        }
        if ($args[0] !== 'logs') {
            fwrite(STDERR, "Error: Unknown paas command '{$args[0]}'\n");
            return 1;
        }
        $source = 'all'; $lines = 100; $since = null; $grep = null; $level = null;
        $follow = false; $asJson = false; $pk = null; $sk = null; $account = null;
        $cursorFile = null;
        $absCursor = static function (string $p): string {
            if ($p[0] === '/') return $p;
            $cwd = getcwd();
            return $cwd === false ? $p : $cwd . '/' . $p;
        };
        $a = array_slice($args, 1);
        $n = count($a);
        for ($i = 0; $i < $n; $i++) {
            $x = $a[$i];
            $has = $i + 1 < $n;
            if ($x === '-p' && $has) $pk = $a[++$i];
            elseif ($x === '-k' && $has) $sk = $a[++$i];
            elseif ($x === '--account' || strncmp($x, '--account=', 10) === 0) {
                if ($x === '--account') {
                    if (!$has) { fwrite(STDERR, "Error: --account requires a non-negative integer\n"); exit(1); }
                    $raw = $a[++$i];
                } else {
                    $raw = substr($x, 10);
                }
                if (!preg_match('/^\d+$/', $raw)) {
                    fwrite(STDERR, "Error: invalid --account '{$raw}' (expected non-negative integer)\n");
                    exit(1);
                }
                $account = (int)$raw;
            }
            elseif ($x === '--source' && $has) $source = $a[++$i];
            elseif ($x === '--all') $source = 'all';
            elseif ($x === '--api') $source = 'api';
            elseif ($x === '--portal') $source = 'portal';
            elseif ($x === '--pool' && $has) $source = 'pool/' . $a[++$i];
            elseif (($x === '--lines' || $x === '-n') && $has) $lines = max(1, min(10000, (int)$a[++$i]));
            elseif ($x === '--since' && $has) $since = $a[++$i];
            elseif ($x === '--grep' && $has) $grep = $a[++$i];
            elseif (($x === '--level' || $x === '-l') && $has) $level = $a[++$i];
            elseif ($x === '--follow' || $x === '-f') $follow = true;
            elseif ($x === '--json') $asJson = true;
            elseif ($x === '--cursor-file' && $has) { $v = (string)$a[++$i]; if ($v !== '') $cursorFile = $absCursor($v); }
            elseif (strncmp($x, '--cursor-file=', 14) === 0) { $v = substr($x, 14); if ($v !== '') $cursorFile = $absCursor($v); }
            elseif ($x === '-h' || $x === '--help') { fwrite(STDERR, self::PAAS_LOGS_HELP . "\n"); return 0; }
        }
        $cursorDefault = $cursorFile === null;
        $cursorPath = $cursorDefault ? self::logCursorPath() : $cursorFile;
        try {
            [$publicKey, $secretKey] = $this->resolveCredentials($pk, $sk, $account);
        } catch (CredentialsException $e) {
            fwrite(STDERR, "Error: " . $e->getMessage() . "\n");
            return 1;
        }
        try {
            $logsPath = self::logsPath($source, $follow);
        } catch (\InvalidArgumentException $e) {
            fwrite(STDERR, "Error: " . $e->getMessage() . "\n");
            return 1;
        }
        if ($since === null) $since = self::readLogCursor($cursorPath) ?? '5m';
        if ($follow) return $this->paasLogsFollow($source, $grep, $level, $publicKey, $secretKey);

        [$code, $body, $err, $retryAfter] = $this->portalLogsGet($logsPath,
            self::logsQuery(['lines' => $lines, 'since' => $since, 'grep' => $grep, 'level' => $level]),
            $publicKey, $secretKey);
        if ($err !== null) {
            fwrite(STDERR, "Error: Network error fetching logs: {$err}\n");
            return 1;
        }
        if ($code !== 200) {
            fwrite(STDERR, self::httpErrorText($code, $body, $retryAfter) . "\n");
            return 1;
        }
        self::writeLogCursor($cursorPath, $cursorDefault);
        if ($asJson) {
            echo $body, "\n";
            return 0;
        }
        $d = json_decode($body, true);
        if (!is_array($d) || !isset($d['lines']) || !is_array($d['lines'])) {
            fwrite(STDERR, "Error: Invalid response format\n");
            return 1;
        }
        foreach ($d['lines'] as $e) {
            if (is_array($e)) {
                if (isset($e['source'])) printf("%-12s %s\n", $e['source'], $e['line'] ?? '');
                else echo ($e['line'] ?? ''), "\n";
            } else {
                echo $e, "\n";
            }
        }
        return 0;
    }

    private function paasLogsFollow(string $source, ?string $grep, ?string $level, string $publicKey, string $secretKey): int {
        try {
            $path = self::logsPath($source, true);
        } catch (\InvalidArgumentException $e) {
            fwrite(STDERR, "Error: " . $e->getMessage() . "\n");
            return 1;
        }
        fwrite(STDERR, "Streaming {$source} logs... (Ctrl+C to stop)\n");
        $delay = 2; $lastRecv = 0; $reconnect = false;
        $emit = function ($src, $line) use (&$lastRecv) {
            if ($src !== null) printf("%-12s %s\n", $src, $line);
            else echo $line, "\n";
            fflush(STDOUT);
            $lastRecv = time();
        };
        while (true) {
            // Fresh parser per connection: a partial SSE line left in the old
            // buffer by a dropped stream must never prefix our next line.
            $parser = self::sseParser($emit);
            $since = ($reconnect && $lastRecv > 0) ? max(10, time() - $lastRecv + 5) . 's' : null;
            $connected = time();
            // fresh signature each connection (timestamps expire)
            [$code, $body, , $retryAfter] = $this->portalLogsGet($path,
                self::logsQuery(['grep' => $grep, 'level' => $level, 'since' => $since]),
                $publicKey, $secretKey, $parser);
            if ($code === 401 || $code === 403) {
                // credit-required 403 shows API message + upgrade link; otherwise API message
                fwrite(STDERR, self::httpErrorText($code, (string)$body, $retryAfter) . "\n");
                return 1;
            }
            if ($code !== 0 && $code !== 200 && $code < 500) {
                fwrite(STDERR, self::httpErrorText($code, $body, $retryAfter) . "\n");
                return 1;
            }
            if (time() - $connected > 30) $delay = 2;
            sleep($delay);
            $delay = min(30, $delay * 2);
            $reconnect = true;
        }
    }

    // =========================================================================
    // Utility Functions
    // =========================================================================

    public const SDK_VERSION = '4.4.0';

    /**
     * Get the SDK version string.
     *
     * @return string Version string (e.g., "4.4.0")
     */
    public static function version(): string {
        return self::SDK_VERSION;
    }

    /**
     * Check if the API is healthy and responding.
     *
     * @return bool true if API is healthy, false otherwise
     */
    public static function healthCheck(): bool {
        $ch = curl_init(self::apiBase() . '/health');
        curl_setopt_array($ch, [
            CURLOPT_RETURNTRANSFER => true,
            CURLOPT_TIMEOUT => 10,
            CURLOPT_FOLLOWLOCATION => false,
        ]);

        $response = curl_exec($ch);
        $httpCode = curl_getinfo($ch, CURLINFO_HTTP_CODE);
        $error = curl_error($ch);
        curl_close($ch);

        if ($error) {
            self::$lastError = "Health check failed: {$error}";
            return false;
        }

        if ($httpCode !== 200) {
            self::$lastError = "Health check failed: HTTP {$httpCode}";
            return false;
        }

        return true;
    }

    /**
     * Get the last error message.
     *
     * @return string|null Last error message or null
     */
    public static function lastError(): ?string {
        return self::$lastError;
    }

    /**
     * Sign a message using HMAC-SHA256.
     *
     * This is the underlying signing function used for request authentication.
     * Exposed for testing and debugging purposes.
     *
     * @param string $secretKey The secret key for signing
     * @param string $message The message to sign
     * @return string 64-character lowercase hex string
     */
    public static function hmacSign(string $secretKey, string $message): string {
        return hash_hmac('sha256', $message, $secretKey);
    }

    /**
     * Get path to ~/.unsandbox directory, creating if necessary.
     *
     * @return string Path to unsandbox directory
     */
    private function getUnsandboxDir(): string {
        $home = getenv('HOME') ?: (getenv('USERPROFILE') ?: '');
        if (empty($home) && function_exists('posix_getpwuid') && function_exists('posix_getuid')) {
            $pw = posix_getpwuid(posix_getuid());
            $home = is_array($pw) ? ($pw['dir'] ?? '') : '';
        }
        if (empty($home)) {
            throw new CredentialsException('Cannot determine home directory for ~/.unsandbox (HOME is unset)');
        }

        $dir = $home . '/.unsandbox';
        if (!is_dir($dir)) {
            mkdir($dir, 0700, true);
        }
        @chmod($dir, 0700);

        return $dir;
    }

    /**
     * Atomically write sensitive file contents with private permissions using an
     * unpredictable temp filename opened with O_CREAT|O_EXCL (mode 'xb'),
     * refusing symlinks.
     */
    private static function writeFileAtomic0600(string $path, string $content, int $mode = 0600): bool {
        clearstatcache(true, $path);
        if (is_link($path)) {
            return false;
        }
        $dir = dirname($path);
        $base = basename($path);
        try {
            $suffix = bin2hex(random_bytes(16));
        } catch (\Exception $e) {
            return false;
        }
        $tmp = $dir . '/.' . $base . '.' . $suffix . '.tmp';
        $oldUmask = umask(0077);
        $fp = @fopen($tmp, 'xb');
        umask($oldUmask);
        if ($fp === false) {
            return false;
        }
        @chmod($tmp, $mode);
        $len = strlen($content);
        $written = 0;
        while ($written < $len) {
            $n = fwrite($fp, substr($content, $written));
            if ($n === false || $n === 0) {
                fclose($fp);
                @unlink($tmp);
                return false;
            }
            $written += $n;
        }
        fflush($fp);
        fclose($fp);
        clearstatcache(true, $path);
        if (is_link($path) || !@rename($tmp, $path)) {
            @unlink($tmp);
            return false;
        }
        return true;
    }

    /**
     * Read a private file (credentials, cursor, cache, challenge) without
     * following symlinks. Returns null when the path is a symlink, is not a
     * regular file, cannot be read, or was swapped between open and check
     * (fstat dev/ino of our open handle must match lstat of our path).
     */
    private static function readPrivateNoFollow(string $path): ?string {
        clearstatcache(true, $path);
        if (is_link($path) || !is_file($path)) {
            return null;
        }
        $fp = @fopen($path, 'rb');
        if ($fp === false) {
            return null;
        }
        $fst = @fstat($fp);
        $content = @stream_get_contents($fp);
        fclose($fp);
        clearstatcache(true, $path);
        $lst = @lstat($path);
        if ($content === false || $fst === false || $lst === false
            || ($lst['mode'] & 0170000) !== 0100000
            || $fst['dev'] !== $lst['dev'] || $fst['ino'] !== $lst['ino']) {
            return null;
        }
        return $content;
    }

    /**
     * Load credentials from a CSV file.
     *
     * @param string $csvPath Path to CSV file
     * @param int $accountIndex Account index (0-based)
     * @return array|null [publicKey, secretKey] or null if not found
     */
    private function loadCredentialsFromCsv(string $csvPath, int $accountIndex = 0): ?array {
        $content = self::readPrivateNoFollow($csvPath);
        if ($content === null) {
            return null;
        }

        $currentIndex = 0;
        foreach (explode("\n", $content) as $line) {
            $line = trim($line);
            if (empty($line) || $line[0] === '#') {
                continue;
            }

            if ($currentIndex === $accountIndex) {
                $parts = explode(',', $line);
                if (count($parts) >= 2) {
                    $publicKey = trim($parts[0]);
                    $secretKey = trim($parts[1]);
                    return [$publicKey, $secretKey];
                }
            }
            $currentIndex++;
        }

        return null;
    }

    /**
     * Resolve credentials from 4-tier priority system.
     *
     * Priority:
     *     1. Method arguments / constructor defaults
     *     2. $accountIndex >= 0 → load from accounts.csv row N
     *     3. Environment variables (UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY)
     *     4. Default CSV lookup (account 0)
     *
     * @param string|null $publicKey Public key from method argument
     * @param string|null $secretKey Secret key from method argument
     * @param int|null $accountIndex Explicit account index (overrides env and default)
     * @return array [publicKey, secretKey]
     * @throws CredentialsException If no credentials found
     */
    private function resolveCredentials(?string $publicKey, ?string $secretKey, ?int $accountIndex = null): array {
        // Tier 1: Method arguments
        if (!empty($publicKey) && !empty($secretKey)) {
            return [$publicKey, $secretKey];
        }

        // Use default keys if provided to constructor
        if (!empty($this->defaultPublicKey) && !empty($this->defaultSecretKey)) {
            return [$this->defaultPublicKey, $this->defaultSecretKey];
        }

        // Tier 2: Explicit account index (--account N flag or constructor accountIndex != 0)
        // Resolve the effective account index: explicit arg > UNSANDBOX_ACCOUNT env > $this->accountIndex
        $effectiveIndex = null;
        if ($accountIndex !== null && $accountIndex >= 0) {
            $effectiveIndex = $accountIndex;
        } elseif ($this->accountIndexExplicit) {
            // --account flag was used on CLI (may be 0, so can't rely on != 0 check)
            $effectiveIndex = $this->accountIndex;
        } else {
            $envAccount = getenv('UNSANDBOX_ACCOUNT');
            if ($envAccount !== false && $envAccount !== '') {
                $effectiveIndex = (int)$envAccount;
            } elseif ($this->accountIndex !== 0) {
                $effectiveIndex = $this->accountIndex;
            }
        }

        if ($effectiveIndex !== null) {
            if ($effectiveIndex < 0) {
                throw new CredentialsException("Invalid account index: {$effectiveIndex}");
            }
            $unsandboxDir = $this->getUnsandboxDir();
            $creds = $this->loadCredentialsFromCsv($unsandboxDir . '/accounts.csv', $effectiveIndex);
            if ($creds !== null) {
                return $creds;
            }
            $creds = $this->loadCredentialsFromCsv('./accounts.csv', $effectiveIndex);
            if ($creds !== null) {
                return $creds;
            }
            throw new CredentialsException(
                "Account index {$effectiveIndex} not found in {$unsandboxDir}/accounts.csv or ./accounts.csv"
            );
        }

        // Tier 3: Environment variables
        $envPk = getenv('UNSANDBOX_PUBLIC_KEY');
        $envSk = getenv('UNSANDBOX_SECRET_KEY');
        if (!empty($envPk) && !empty($envSk)) {
            return [$envPk, $envSk];
        }

        // Tier 4: Default CSV lookup (account 0)
        $unsandboxDir = $this->getUnsandboxDir();
        $creds = $this->loadCredentialsFromCsv($unsandboxDir . '/accounts.csv', 0);
        if ($creds !== null) {
            return $creds;
        }

        $creds = $this->loadCredentialsFromCsv('./accounts.csv', 0);
        if ($creds !== null) {
            return $creds;
        }

        throw new CredentialsException(
            "No credentials found. Please provide via:\n" .
            "  1. Method arguments (publicKey, secretKey)\n" .
            "  2. --account N flag or UNSANDBOX_ACCOUNT env var (CSV row N)\n" .
            "  3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)\n" .
            "  4. ~/.unsandbox/accounts.csv or ./accounts.csv (row 0)"
        );
    }

    /**
     * Sign a request using HMAC-SHA256.
     *
     * Message format: "timestamp:METHOD:path:body"
     *
     * @param string $secretKey Secret key for signing
     * @param int $timestamp Unix timestamp
     * @param string $method HTTP method
     * @param string $path API endpoint path
     * @param string|null $body Request body (optional)
     * @return string 64-character hex signature
     */
    /**
     * Strip control characters (CR, LF, NUL, etc.) from a header value so
     * user-supplied keys/OTPs cannot inject extra HTTP headers.
     */
    private static function stripHeaderCtl(string $v): string {
        return (string)preg_replace('/[\x00-\x1f\x7f]/', '', $v);
    }

    private function signRequest(string $secretKey, int $timestamp, string $method, string $path, ?string $body = null): string {
        $bodyStr = $body ?? '';
        // The server verifies against the request path without the query string
        // (conn.request_path), so sign only the part before '?'.
        $path = explode('?', $path, 2)[0];
        $message = "{$timestamp}:{$method}:{$path}:{$bodyStr}";
        return hash_hmac('sha256', $message, $secretKey);
    }

    /**
     * Run a prepared cURL handle with redirects disabled (so HMAC headers never
     * leak to another host) and capture any Retry-After header.
     *
     * @return array [response|false, httpCode, curlError, retryAfterSeconds|null]
     */
    private static function curlExecCapture($ch): array {
        $retryAfter = null;
        curl_setopt($ch, CURLOPT_FOLLOWLOCATION, false);
        curl_setopt($ch, CURLOPT_HEADERFUNCTION, function ($h, $line) use (&$retryAfter) {
            $p = strpos($line, ':');
            if ($p !== false && strtolower(trim(substr($line, 0, $p))) === 'retry-after') {
                $retryAfter = self::parseRetryAfter(trim(substr($line, $p + 1)));
            }
            return strlen($line);
        });
        $response = curl_exec($ch);
        $httpCode = (int)curl_getinfo($ch, CURLINFO_HTTP_CODE);
        $error = curl_error($ch);
        curl_close($ch);
        return [$response, $httpCode, $error, $retryAfter];
    }

    /**
     * Parse a Retry-After header value (delta seconds or HTTP-date).
     */
    private static function parseRetryAfter(string $v): ?int {
        if ($v === '') return null;
        if (ctype_digit($v)) return (int)$v;
        $t = strtotime($v);
        return $t === false ? null : max(0, $t - time());
    }

    /**
     * Turn a raw HTTP response into an array. Errors are checked before any
     * JSON decoding so non-JSON error bodies still yield a clean ApiException;
     * 204 / empty bodies yield []. Redirects are never followed, so 3xx is an error too.
     */
    private static function decodeApiResponse(string $response, int $httpCode, ?int $retryAfter = null): array {
        if ($httpCode >= 300) {
            throw ApiException::fromHttp($httpCode, $response, $retryAfter);
        }
        if ($httpCode === 204 || trim($response) === '') {
            return [];
        }
        $decoded = json_decode($response, true);
        if (json_last_error() !== JSON_ERROR_NONE) {
            throw new ApiException("Invalid JSON response (HTTP {$httpCode}): " . json_last_error_msg(), $httpCode);
        }
        if ($decoded === null) {
            return [];
        }
        if (!is_array($decoded)) {
            throw new ApiException("Unexpected JSON response (HTTP {$httpCode}): expected object or array", $httpCode);
        }
        return $decoded;
    }

    /**
     * Make an authenticated HTTP request to the API.
     *
     * @param string $method HTTP method (GET, POST, DELETE)
     * @param string $path API endpoint path
     * @param string $publicKey API public key
     * @param string $secretKey API secret key
     * @param array|null $data Request data (optional)
     * @return array Decoded JSON response
     * @throws ApiException On network errors or non-2xx response
     */
    private function makeRequest(string $method, string $path, string $publicKey, string $secretKey, ?array $data = null): array {
        $url = self::apiBase() . $path;
        $timestamp = time();
        // Sign exactly the body we send: a GET sends none
        // An empty body is the object {} (json_encode([]) gives [])
        $body = ($data !== null && $method !== 'GET') ? ($data === [] ? '{}' : json_encode($data)) : '';

        $signature = $this->signRequest($secretKey, $timestamp, $method, $path, $data !== null ? $body : null);

        $headers = [
            'Authorization: Bearer ' . self::stripHeaderCtl($publicKey),
            'X-Timestamp: ' . $timestamp,
            'X-Signature: ' . $signature,
            'Content-Type: application/json',
        ];

        $ch = curl_init();
        curl_setopt($ch, CURLOPT_URL, $url);
        curl_setopt($ch, CURLOPT_RETURNTRANSFER, true);
        curl_setopt($ch, CURLOPT_HTTPHEADER, $headers);
        curl_setopt($ch, CURLOPT_TIMEOUT, 120);

        switch ($method) {
            case 'POST':
                curl_setopt($ch, CURLOPT_POST, true);
                curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                break;
            case 'PUT':
                curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'PUT');
                curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                break;
            case 'PATCH':
                curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'PATCH');
                curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                break;
            case 'DELETE':
                curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'DELETE');
                if ($body !== '') {
                    curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                }
                break;
            case 'GET':
            default:
                // GET is the default
                break;
        }

        [$response, $httpCode, $error, $retryAfter] = self::curlExecCapture($ch);

        if ($response === false) {
            throw new ApiException("cURL error: {$error}");
        }

        return self::decodeApiResponse((string)$response, (int)$httpCode, $retryAfter);
    }

    /**
     * Make an authenticated HTTP request with sudo OTP challenge handling.
     *
     * If the server returns 428 (Precondition Required), prompts for OTP
     * and retries the request with X-Sudo-OTP and X-Sudo-Challenge headers.
     *
     * Used for destructive operations: service destroy/unlock, snapshot delete/unlock,
     * image delete/unlock.
     *
     * @param string $method HTTP method (GET, POST, DELETE, etc.)
     * @param string $path API endpoint path
     * @param string $publicKey API public key
     * @param string $secretKey API secret key
     * @param array|null $data Request data (optional)
     * @return array Decoded JSON response
     * @throws ApiException On network errors or non-2xx response
     */
    private function makeRequestWithSudo(string $method, string $path, string $publicKey, string $secretKey, ?array $data = null): array {
        $url = self::apiBase() . $path;
        $timestamp = time();
        // Sign exactly the body we send: a GET sends none
        // An empty body is the object {} (json_encode([]) gives [])
        $body = ($data !== null && $method !== 'GET') ? ($data === [] ? '{}' : json_encode($data)) : '';

        $signature = $this->signRequest($secretKey, $timestamp, $method, $path, $data !== null ? $body : null);

        $headers = [
            'Authorization: Bearer ' . self::stripHeaderCtl($publicKey),
            'X-Timestamp: ' . $timestamp,
            'X-Signature: ' . $signature,
            'Content-Type: application/json',
        ];

        $ch = curl_init();
        curl_setopt($ch, CURLOPT_URL, $url);
        curl_setopt($ch, CURLOPT_RETURNTRANSFER, true);
        curl_setopt($ch, CURLOPT_HTTPHEADER, $headers);
        curl_setopt($ch, CURLOPT_TIMEOUT, 120);

        switch ($method) {
            case 'POST':
                curl_setopt($ch, CURLOPT_POST, true);
                curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                break;
            case 'PUT':
                curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'PUT');
                curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                break;
            case 'PATCH':
                curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'PATCH');
                curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                break;
            case 'DELETE':
                curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'DELETE');
                if ($body !== '') {
                    curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                }
                break;
            case 'GET':
            default:
                break;
        }

        [$response, $httpCode, $error, $retryAfter] = self::curlExecCapture($ch);

        if ($response === false) {
            throw new ApiException("cURL error: {$error}");
        }

        // Handle 428 sudo OTP challenge
        if ($httpCode === 428) {
            $challengeId = '';
            $challengeData = json_decode($response, true);
            if ($challengeData !== null && isset($challengeData['challenge_id'])) {
                $challengeId = $challengeData['challenge_id'];
            }

            fwrite(STDERR, "\033[33mConfirmation required. Check your email for a one-time code.\033[0m\n");
            fwrite(STDERR, "Enter OTP: ");

            $otp = '';
            if (stream_isatty(STDIN)) {
                $otp = trim(fgets(STDIN));
            } else {
                throw new ApiException("Cannot read OTP in non-interactive mode");
            }

            if (empty($otp)) {
                throw new ApiException("Operation cancelled");
            }

            // Retry with sudo headers
            $retryTimestamp = time();
            $retrySignature = $this->signRequest($secretKey, $retryTimestamp, $method, $path, $data !== null ? $body : null);

            $retryHeaders = [
                'Authorization: Bearer ' . self::stripHeaderCtl($publicKey),
                'X-Timestamp: ' . $retryTimestamp,
                'X-Signature: ' . $retrySignature,
                'Content-Type: application/json',
                'X-Sudo-OTP: ' . self::stripHeaderCtl((string)$otp),
                'X-Sudo-Challenge: ' . self::stripHeaderCtl((string)$challengeId),
            ];

            $ch = curl_init();
            curl_setopt($ch, CURLOPT_URL, $url);
            curl_setopt($ch, CURLOPT_RETURNTRANSFER, true);
            curl_setopt($ch, CURLOPT_HTTPHEADER, $retryHeaders);
            curl_setopt($ch, CURLOPT_TIMEOUT, 120);

            switch ($method) {
                case 'POST':
                    curl_setopt($ch, CURLOPT_POST, true);
                    curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                    break;
                case 'PUT':
                    curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'PUT');
                    curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                    break;
                case 'PATCH':
                    curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'PATCH');
                    curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                    break;
                case 'DELETE':
                    curl_setopt($ch, CURLOPT_CUSTOMREQUEST, 'DELETE');
                    if ($body !== '') {
                        curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
                    }
                    break;
                case 'GET':
                default:
                    break;
            }

            [$response, $httpCode, $error, $retryAfter] = self::curlExecCapture($ch);

            if ($response === false) {
                throw new ApiException("cURL error: {$error}");
            }
        }

        return self::decodeApiResponse((string)$response, (int)$httpCode, $retryAfter);
    }

    /**
     * Make an authenticated HTTP request with raw body content (non-JSON).
     *
     * @param string $method HTTP method (PUT, POST, etc.)
     * @param string $path API endpoint path
     * @param string $publicKey API public key
     * @param string $secretKey API secret key
     * @param string $body Raw request body
     * @param string $contentType Content type header (e.g., 'text/plain')
     * @return array Decoded JSON response
     * @throws ApiException On network errors or non-2xx response
     */
    private function makeRequestRaw(string $method, string $path, string $publicKey, string $secretKey, string $body, string $contentType = 'text/plain'): array {
        $url = self::apiBase() . $path;
        $timestamp = time();

        $signature = $this->signRequest($secretKey, $timestamp, $method, $path, $body);

        $headers = [
            'Authorization: Bearer ' . self::stripHeaderCtl($publicKey),
            'X-Timestamp: ' . $timestamp,
            'X-Signature: ' . $signature,
            'Content-Type: ' . self::stripHeaderCtl($contentType),
        ];

        $ch = curl_init();
        curl_setopt($ch, CURLOPT_URL, $url);
        curl_setopt($ch, CURLOPT_RETURNTRANSFER, true);
        curl_setopt($ch, CURLOPT_HTTPHEADER, $headers);
        curl_setopt($ch, CURLOPT_TIMEOUT, 120);
        curl_setopt($ch, CURLOPT_CUSTOMREQUEST, $method);
        curl_setopt($ch, CURLOPT_POSTFIELDS, $body);

        [$response, $httpCode, $error, $retryAfter] = self::curlExecCapture($ch);

        if ($response === false) {
            throw new ApiException("cURL error: {$error}");
        }

        return self::decodeApiResponse((string)$response, (int)$httpCode, $retryAfter);
    }

    /**
     * Get path to languages cache file.
     *
     * @return string Path to cache file
     */
    private function getLanguagesCachePath(): string {
        return $this->getUnsandboxDir() . '/languages.json';
    }

    /**
     * Load languages from cache if valid (< 1 hour old).
     *
     * @return array|null List of languages or null if cache invalid
     */
    private function loadLanguagesCache(): ?array {
        $cachePath = $this->getLanguagesCachePath();
        if (!file_exists($cachePath)) {
            return null;
        }

        $mtime = filemtime($cachePath);
        $ageSeconds = time() - $mtime;
        if ($ageSeconds >= self::LANGUAGES_CACHE_TTL) {
            return null;
        }

        $content = self::readPrivateNoFollow($cachePath);
        if ($content === null) {
            return null;
        }

        $data = json_decode($content, true);
        if ($data === null) {
            return null;
        }

        return $data['languages'] ?? null;
    }

    /**
     * Save languages to cache.
     *
     * @param array $languages List of languages
     */
    private function saveLanguagesCache(array $languages): void {
        $cachePath = $this->getLanguagesCachePath();
        $data = [
            'languages' => $languages,
            'timestamp' => time(),
        ];
        $json = json_encode($data);
        if ($json === false) {
            return;
        }
        // Best effort: refuses symlinks, random O_EXCL 0600 temp + rename
        self::writeFileAtomic0600($cachePath, $json);
    }

    // =========================================================================
    // CLI Methods
    // =========================================================================

    /**
     * Main CLI entry point.
     *
     * @param array $argv Command line arguments
     */
    public function cliMain(array $argv): void {
        $script = array_shift($argv);

        $paasIdx = 0;
        $preAccount = null;
        $argc = count($argv);
        while ($paasIdx < $argc) {
            $tok = $argv[$paasIdx];
            if ($tok === '--account') {
                if ($paasIdx + 1 >= $argc) {
                    fwrite(STDERR, "Error: --account requires a non-negative integer\n");
                    exit(1);
                }
                $raw = (string)$argv[$paasIdx + 1];
                if (!preg_match('/^\d+$/', $raw)) {
                    fwrite(STDERR, "Error: invalid --account '{$raw}' (expected non-negative integer)\n");
                    exit(1);
                }
                $preAccount = $raw;
                $paasIdx += 2;
            } elseif (strncmp($tok, '--account=', 10) === 0) {
                $raw = substr($tok, 10);
                if (!preg_match('/^\d+$/', $raw)) {
                    fwrite(STDERR, "Error: invalid --account '{$raw}' (expected non-negative integer)\n");
                    exit(1);
                }
                $preAccount = $raw;
                $paasIdx += 1;
            } else {
                break;
            }
        }

        if (($argv[$paasIdx] ?? null) === 'paas') {
            $paasRest = array_slice($argv, $paasIdx + 1);
            if ($preAccount !== null && ($paasRest[0] ?? null) === 'logs') {
                $paasRest = array_merge([$paasRest[0], '--account', $preAccount], array_slice($paasRest, 1));
            }
            exit($this->cliPaas($paasRest));
        }

        if (empty($argv)) {
            $this->cliShowHelp();
            exit(0);
        }

        // Parse global options and determine command
        $globalOpts = $this->cliParseGlobalOptions($argv);
        $args = $globalOpts['args'];
        $opts = $globalOpts['opts'];

        // Handle help flag
        if ($opts['help']) {
            $this->cliShowHelp();
            exit(0);
        }

        // Set credentials from options
        if (!empty($opts['public_key'])) {
            $this->defaultPublicKey = $opts['public_key'];
        }
        if (!empty($opts['secret_key'])) {
            $this->defaultSecretKey = $opts['secret_key'];
        }
        if ($opts['account'] !== null) {
            $this->accountIndex = $opts['account'];
            $this->accountIndexExplicit = true;
        }

        // Determine the command
        if (empty($args)) {
            $this->cliShowHelp();
            exit(0);
        }

        $command = $args[0];

        try {
            switch ($command) {
                case 'session':
                    $this->cliHandleSession(array_slice($args, 1), $opts);
                    break;
                case 'service':
                    $this->cliHandleService(array_slice($args, 1), $opts);
                    break;
                case 'snapshot':
                    $this->cliHandleSnapshot(array_slice($args, 1), $opts);
                    break;
                case 'image':
                    $this->cliHandleImage(array_slice($args, 1), $opts);
                    break;
                case 'key':
                    if ($opts['rotate']) {
                        $this->cliHandleKeyRotate($opts);
                    } elseif ($opts['buy_credit']) {
                        $this->cliHandleKeyBuyCredit();
                    } else {
                        $this->cliHandleKey($opts);
                    }
                    break;
                case 'languages':
                    $this->cliHandleLanguages(array_slice($args, 1), $opts);
                    break;
                case '-h':
                case '--help':
                case 'help':
                    $this->cliShowHelp();
                    break;
                default:
                    // Default: execute code file or inline code
                    $this->cliHandleExecute($args, $opts);
                    break;
            }
        } catch (CredentialsException $e) {
            $this->cliError("Authentication error: " . $e->getMessage());
            exit(3);
        } catch (ApiException $e) {
            $this->cliError("API error: " . $e->getMessage());
            foreach ($e->hintLines() as $line) {
                fwrite(STDERR, $line . "\n");
            }
            exit(4);
        } catch (\Exception $e) {
            $this->cliError("Error: " . $e->getMessage());
            exit(1);
        }
    }

    /**
     * Parse global CLI options.
     *
     * @param array $argv Arguments to parse
     * @return array ['opts' => [...], 'args' => [...]]
     */
    private function cliParseGlobalOptions(array $argv): array {
        $opts = [
            'shell' => null,
            'env' => [],
            'files' => [],
            'files_path' => [],
            'artifacts' => false,
            'output' => null,
            'public_key' => null,
            'secret_key' => null,
            'network' => 'zerotrust',
            'network_explicit' => false,
            'os' => null,
            'vcpu' => 1,
            'vcpu_explicit' => false,
            'yes' => false,
            'help' => false,
            'account' => null,
            'rotate' => false,
            'buy_credit' => false,
            'otp' => null,
        ];
        $args = [];

        $i = 0;
        while ($i < count($argv)) {
            $arg = $argv[$i];
            $subcommand = $args[0] ?? null;

            if (($arg === '-s' || $arg === '--shell') && !in_array($subcommand, ['session', 'snapshot'], true)) {
                $i++;
                $opts['shell'] = $argv[$i] ?? null;
            } elseif ($arg === '-e' || $arg === '--env') {
                $i++;
                if (isset($argv[$i])) {
                    $opts['env'][] = $argv[$i];
                }
            } elseif ($arg === '-f' || $arg === '--file') {
                $i++;
                if (isset($argv[$i])) {
                    $opts['files'][] = $argv[$i];
                }
            } elseif ($arg === '-F' || $arg === '--file-path') {
                $i++;
                if (isset($argv[$i])) {
                    $opts['files_path'][] = $argv[$i];
                }
            } elseif ($arg === '-a' || $arg === '--artifacts') {
                $opts['artifacts'] = true;
            } elseif ($arg === '-o' || $arg === '--output') {
                $i++;
                $opts['output'] = $argv[$i] ?? null;
            } elseif ($arg === '-p' || $arg === '--public-key') {
                $i++;
                $opts['public_key'] = $argv[$i] ?? null;
            } elseif ($arg === '-k' || $arg === '--secret-key') {
                $i++;
                $opts['secret_key'] = $argv[$i] ?? null;
            } elseif ($arg === '-n' || $arg === '--network' || strpos($arg, '--network=') === 0) {
                if ($arg === '-n' || $arg === '--network') {
                    $i++;
                    if (!isset($argv[$i])) {
                        $this->cliError("{$arg} requires an argument");
                        exit(2);
                    }
                    $opts['network'] = $argv[$i];
                } else {
                    $opts['network'] = substr($arg, strlen('--network='));
                }
                $opts['network_explicit'] = true;
            } elseif ($arg === '--os' || strpos($arg, '--os=') === 0) {
                if ($arg === '--os') {
                    $i++;
                    if (!isset($argv[$i])) {
                        $this->cliError("--os requires a value: linux or freebsd");
                        exit(2);
                    }
                    $value = $argv[$i];
                } else {
                    $value = substr($arg, strlen('--os='));
                }
                try {
                    $opts['os'] = self::normalizeOs($value);
                } catch (\InvalidArgumentException $e) {
                    $this->cliError("invalid --os '{$value}' (expected linux or freebsd)");
                    exit(2);
                }
            } elseif ($arg === '-v' || $arg === '--vcpu' || strpos($arg, '--vcpu=') === 0) {
                if ($arg === '-v' || $arg === '--vcpu') {
                    $i++;
                    if (!isset($argv[$i])) {
                        $this->cliError("{$arg} requires an integer between 1 and 8");
                        exit(2);
                    }
                    $vcpuRaw = $argv[$i];
                } else {
                    $vcpuRaw = substr($arg, strlen('--vcpu='));
                }
                if (!preg_match('/^\d+$/', $vcpuRaw) || (int)$vcpuRaw < 1 || (int)$vcpuRaw > 8) {
                    $this->cliError("invalid {$arg} '{$vcpuRaw}' (expected integer 1-8)");
                    exit(2);
                }
                $opts['vcpu'] = (int)$vcpuRaw;
                $opts['vcpu_explicit'] = true;
            } elseif ($arg === '-y' || $arg === '--yes') {
                $opts['yes'] = true;
            } elseif ($arg === '-h' || $arg === '--help') {
                $opts['help'] = true;
            } elseif ($arg === '--account' || strpos($arg, '--account=') === 0) {
                if ($arg === '--account') {
                    $i++;
                    if (!isset($argv[$i])) {
                        $this->cliError('--account requires a non-negative integer');
                        exit(1);
                    }
                    $raw = $argv[$i];
                } else {
                    $raw = substr($arg, strlen('--account='));
                }
                if (!preg_match('/^\d+$/', $raw)) {
                    $this->cliError("invalid --account '{$raw}' (expected non-negative integer)");
                    exit(1);
                }
                $opts['account'] = (int)$raw;
            } elseif ($arg === '--rotate') {
                $opts['rotate'] = true;
            } elseif ($arg === '--buy-credit') {
                $opts['buy_credit'] = true;
            } elseif ($arg === '--otp') {
                $i++;
                $opts['otp'] = $argv[$i] ?? null;
            } else {
                // Forward positional arguments and subcommand-specific flags intact
                $args[] = $arg;
            }

            $i++;
        }

        return ['opts' => $opts, 'args' => $args];
    }

    /**
     * Handle execute command (default command).
     *
     * @param array $args Positional arguments
     * @param array $opts Options
     */
    /**
     * Map an execution result to a process exit code: failed/timeout/cancelled
     * with exit_code 0 => 1; non-zero codes are clamped to 1..255.
     */
    private static function clampExitCode(array $result): int {
        $code = $result['exit_code'] ?? 0;
        $code = is_numeric($code) ? (int)$code : 1;
        if ($code === 0 && in_array($result['status'] ?? null, ['failed', 'timeout', 'cancelled'], true)) {
            return 1;
        }
        if ($code === 0) {
            return 0;
        }
        return ($code >= 1 && $code <= 255) ? $code : 1;
    }

    private function cliHandleExecute(array $args, array $opts): void {
        $code = null;
        $language = null;

        // If shell option is set, treat first arg as code
        if (!empty($opts['shell'])) {
            $language = $opts['shell'];
            $code = $args[0] ?? '';
        } else {
            // First arg is a file
            $file = $args[0] ?? '';
            if (empty($file)) {
                $this->cliError("No source file specified");
                exit(2);
            }

            if (!file_exists($file)) {
                $this->cliError("File not found: {$file}");
                exit(2);
            }

            $code = file_get_contents($file);
            if ($code === false) {
                $this->cliError("Cannot read file: {$file}");
                exit(2);
            }

            $language = self::detectLanguage($file);
            if ($language === null) {
                $this->cliError("Cannot detect language from file extension: {$file}");
                exit(2);
            }
        }

        // Build request options
        $requestOpts = [
            'network_mode' => $opts['network'],
        ];
        if ($opts['vcpu'] > 1) {
            $requestOpts['vcpu'] = $opts['vcpu'];
        }

        // Handle environment variables
        $envVars = [];
        foreach ($opts['env'] as $envPair) {
            $pos = strpos($envPair, '=');
            if ($pos !== false) {
                $key = substr($envPair, 0, $pos);
                $val = substr($envPair, $pos + 1);
                $envVars[$key] = $val;
            }
        }

        // Handle input files
        $inputFiles = [];
        foreach ($opts['files'] as $filepath) {
            if (file_exists($filepath)) {
                $content = file_get_contents($filepath);
                $inputFiles[] = [
                    'filename' => basename($filepath),
                    'content' => base64_encode($content),
                ];
            }
        }
        foreach ($opts['files_path'] as $filepath) {
            if (file_exists($filepath)) {
                $content = file_get_contents($filepath);
                $inputFiles[] = [
                    'filename' => $filepath,
                    'content' => base64_encode($content),
                    'preserve_path' => true,
                ];
            }
        }

        // -o DIR implies -a: ask the API to return artifacts
        $wantArtifacts = !empty($opts['artifacts']) || $opts['output'] !== null;
        $extra = $wantArtifacts ? ['return_artifact' => true] : [];
        // Merge CLI execute flags into the /execute payload
        $extra = $extra + $requestOpts;
        if (!empty($envVars)) {
            $extra['env'] = $envVars;
        }
        if (!empty($inputFiles)) {
            $extra['input_files'] = $inputFiles;
        }
        $result = $this->executeCode($language, $code, null, null, $opts['os'], $extra);

        // Output result
        if (isset($result['stdout'])) {
            echo $result['stdout'];
        }
        if (isset($result['stderr']) && !empty($result['stderr'])) {
            fwrite(STDERR, $result['stderr']);
        }
        echo "---\n";
        echo "Exit code: " . ($result['exit_code'] ?? 0) . "\n";
        if (isset($result['execution_time'])) {
            echo "Execution time: " . $result['execution_time'] . "ms\n";
        }

        if ($wantArtifacts) {
            $artifacts = $result['artifacts'] ?? [];
            if (is_array($artifacts) && $artifacts !== []) {
                self::saveArtifacts($artifacts, $opts['output'] ?? '.');
            } else {
                fwrite(STDERR, "No artifacts returned\n");
            }
        }

        exit(self::clampExitCode($result));
    }

    /**
     * Handle session subcommand.
     *
     * @param array $args Positional arguments
     * @param array $opts Options
     */
    private function cliHandleSession(array $args, array $opts): void {
        // Parse session-specific options
        $sessionOpts = $this->cliParseSessionOptions($args);

        if ($sessionOpts['list']) {
            $sessions = $this->listSessions();
            $this->cliPrintList($sessions, 'session');
            return;
        }

        if ($sessionOpts['attach']) {
            $session = $this->getSession($sessionOpts['attach']);
            $this->cliPrintSessionInfo($session);
            echo "\nNote: Interactive attachment requires WebSocket support\n";
            return;
        }

        if ($sessionOpts['kill']) {
            $result = $this->deleteSession($sessionOpts['kill']);
            echo "Session terminated: " . $sessionOpts['kill'] . "\n";
            return;
        }

        if ($sessionOpts['freeze']) {
            $result = $this->freezeSession($sessionOpts['freeze']);
            echo "Session frozen: " . $sessionOpts['freeze'] . "\n";
            return;
        }

        if ($sessionOpts['unfreeze']) {
            $result = $this->unfreezeSession($sessionOpts['unfreeze']);
            echo "Session unfrozen: " . $sessionOpts['unfreeze'] . "\n";
            return;
        }

        if ($sessionOpts['boost']) {
            $result = $this->boostSession($sessionOpts['boost'], null, null, $opts['vcpu'] ?: 2);
            echo "Session boosted: " . $sessionOpts['boost'] . "\n";
            return;
        }

        if ($sessionOpts['unboost']) {
            $result = $this->unboostSession($sessionOpts['unboost']);
            echo "Session unboost: " . $sessionOpts['unboost'] . "\n";
            return;
        }

        if ($sessionOpts['snapshot']) {
            $snapshotId = $this->sessionSnapshot(
                $sessionOpts['snapshot'],
                null,
                null,
                $sessionOpts['snapshot_name'],
                $sessionOpts['hot']
            );
            echo "Snapshot created: {$snapshotId}\n";
            return;
        }

        // Create new session
        $createOpts = [
            'network_mode' => $opts['network'],
        ];
        if (!empty($sessionOpts['shell'])) {
            $createOpts['shell'] = $sessionOpts['shell'];
        }
        if ($sessionOpts['tmux']) {
            $createOpts['multiplexer'] = 'tmux';
        } elseif ($sessionOpts['screen']) {
            $createOpts['multiplexer'] = 'screen';
        }
        if ($opts['vcpu'] > 1) {
            $createOpts['vcpu'] = $opts['vcpu'];
        }
        if ($opts['os'] !== null) {
            $createOpts['os'] = $opts['os'];
        }
        if (!empty($sessionOpts['audit'])) {
            $createOpts['audit'] = true;
        }
        $inputFiles = $this->cliServiceInputFiles($opts);
        if (!empty($inputFiles)) {
            $createOpts['input_files'] = $inputFiles;
        }

        $session = $this->createSession($sessionOpts['shell'] ?? 'bash', null, null, $createOpts);
        $this->cliPrintSessionInfo($session);
    }

    /**
     * Parse session-specific options.
     *
     * @param array $args Arguments to parse
     * @return array Parsed options
     */
    private function cliParseSessionOptions(array $args): array {
        $opts = [
            'list' => false,
            'attach' => null,
            'kill' => null,
            'freeze' => null,
            'unfreeze' => null,
            'boost' => null,
            'unboost' => null,
            'snapshot' => null,
            'snapshot_name' => null,
            'hot' => false,
            'tmux' => false,
            'screen' => false,
            'shell' => null,
            'audit' => false,
        ];

        $i = 0;
        while ($i < count($args)) {
            $arg = $args[$i];

            if ($arg === '--list' || $arg === '-l') {
                $opts['list'] = true;
            } elseif ($arg === '--attach') {
                $i++;
                $opts['attach'] = $args[$i] ?? null;
            } elseif ($arg === '--kill') {
                $i++;
                $opts['kill'] = $args[$i] ?? null;
            } elseif ($arg === '--freeze') {
                $i++;
                $opts['freeze'] = $args[$i] ?? null;
            } elseif ($arg === '--unfreeze') {
                $i++;
                $opts['unfreeze'] = $args[$i] ?? null;
            } elseif ($arg === '--boost') {
                $i++;
                $opts['boost'] = $args[$i] ?? null;
            } elseif ($arg === '--unboost') {
                $i++;
                $opts['unboost'] = $args[$i] ?? null;
            } elseif ($arg === '--snapshot') {
                $i++;
                $opts['snapshot'] = $args[$i] ?? null;
            } elseif ($arg === '--snapshot-name') {
                $i++;
                $opts['snapshot_name'] = $args[$i] ?? null;
            } elseif ($arg === '--hot') {
                $opts['hot'] = true;
            } elseif ($arg === '--tmux') {
                $opts['tmux'] = true;
            } elseif ($arg === '--screen') {
                $opts['screen'] = true;
            } elseif ($arg === '--shell') {
                $i++;
                $opts['shell'] = $args[$i] ?? null;
            } elseif ($arg === '--audit') {
                $opts['audit'] = true;
            } elseif (strpos($arg, '-') === 0) {
                $this->cliError("Unknown session option: {$arg}");
                exit(2);
            }

            $i++;
        }

        return $opts;
    }

    /**
     * Handle service subcommand.
     *
     * @param array $args Positional arguments
     * @param array $opts Global options
     */
    private function cliHandleService(array $args, array $opts): void {
        // Check for env subcommand
        if (!empty($args) && $args[0] === 'env') {
            $this->cliHandleServiceEnv(array_slice($args, 1), $opts);
            return;
        }

        // Parse service-specific options
        $serviceOpts = $this->cliParseServiceOptions($args);

        $forkCronCount = ($serviceOpts['fork'] !== null ? 1 : 0)
            + ($serviceOpts['cron'] !== null ? 1 : 0)
            + ($serviceOpts['cron_set'] !== null ? 1 : 0)
            + ($serviceOpts['cron_sync'] !== null ? 1 : 0)
            + ($serviceOpts['cron_clear'] !== null ? 1 : 0);
        if ($forkCronCount > 1) {
            $this->cliError('use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear');
            exit(2);
        }
        if ($serviceOpts['max_unattended'] !== null && $serviceOpts['cron_set'] === null && $serviceOpts['cron_sync'] === null) {
            $this->cliError('--max-unattended applies to --cron-set or --cron-sync');
            exit(2);
        }
        if ($serviceOpts['no_start'] && $serviceOpts['fork'] === null) {
            $this->cliError('--no-start applies to --fork');
            exit(2);
        }

        if ($serviceOpts['fork'] !== null) {
            $forkOpts = [];
            if ($serviceOpts['name'] !== null && $serviceOpts['name'] !== '') {
                $forkOpts['name'] = $serviceOpts['name'];
            }
            if ($serviceOpts['ports'] !== null) {
                if ($serviceOpts['ports'] === '') {
                    $this->cliError('--ports must be comma-separated port numbers 1-65535');
                    exit(2);
                }
                $forkOpts['ports'] = $serviceOpts['ports'];
            }
            if (!empty($opts['vcpu_explicit'])) {
                $forkOpts['vcpu'] = $opts['vcpu'];
            }
            if (!empty($opts['network_explicit'])) {
                if (!in_array($opts['network'], ['zerotrust', 'semitrusted'], true)) {
                    $this->cliError('--network must be zerotrust or semitrusted');
                    exit(2);
                }
                $forkOpts['network_mode'] = $opts['network'];
            }
            if ($serviceOpts['no_start']) {
                $forkOpts['start'] = false;
            }
            try {
                self::validatePathSegment($serviceOpts['fork'], 'serviceId');
                self::buildForkBody($forkOpts);
            } catch (\InvalidArgumentException $e) {
                $this->cliError($e->getMessage());
                exit(2);
            }
            $result = $this->serviceFork($serviceOpts['fork'], $forkOpts);
            if ($serviceOpts['json']) {
                echo json_encode($result, JSON_UNESCAPED_SLASHES) . "\n";
            } else {
                $this->cliPrintServiceInfo($result);
            }
            return;
        }

        if ($serviceOpts['cron'] !== null) {
            try {
                self::validatePathSegment($serviceOpts['cron'], 'serviceId');
            } catch (\InvalidArgumentException $e) {
                $this->cliError($e->getMessage());
                exit(2);
            }
            $result = $this->serviceCronGet($serviceOpts['cron']);
            if ($serviceOpts['json']) {
                echo json_encode($result, JSON_UNESCAPED_SLASHES) . "\n";
            } else {
                $this->cliPrintCronState($result, $serviceOpts['cron']);
            }
            return;
        }

        if ($serviceOpts['cron_set'] !== null) {
            if ($serviceOpts['cron_schedule'] === null || $serviceOpts['cron_schedule'] === ''
                || $serviceOpts['cron_command'] === null || $serviceOpts['cron_command'] === '') {
                $this->cliError('--cron-set needs a non-empty schedule and command');
                exit(2);
            }
            try {
                self::validatePathSegment($serviceOpts['cron_set'], 'serviceId');
                self::buildCronSetBody($serviceOpts['cron_schedule'], $serviceOpts['cron_command'], $serviceOpts['max_unattended']);
            } catch (\InvalidArgumentException $e) {
                $this->cliError($e->getMessage());
                exit(2);
            }
            $result = $this->serviceCronSet($serviceOpts['cron_set'], $serviceOpts['cron_schedule'], $serviceOpts['cron_command'], $serviceOpts['max_unattended']);
            if ($serviceOpts['json']) {
                echo json_encode($result, JSON_UNESCAPED_SLASHES) . "\n";
            } else {
                echo "Cron updated\n";
                $this->cliPrintCronState($result, $serviceOpts['cron_set']);
            }
            return;
        }

        if ($serviceOpts['cron_sync'] !== null) {
            try {
                self::validatePathSegment($serviceOpts['cron_sync'], 'serviceId');
                self::withMaxUnattended(['sync_crontab' => true], $serviceOpts['max_unattended']);
            } catch (\InvalidArgumentException $e) {
                $this->cliError($e->getMessage());
                exit(2);
            }
            $result = $this->serviceCronSync($serviceOpts['cron_sync'], $serviceOpts['max_unattended']);
            if ($serviceOpts['json']) {
                echo json_encode($result, JSON_UNESCAPED_SLASHES) . "\n";
            } else {
                echo "Cron updated\n";
                $this->cliPrintCronState($result, $serviceOpts['cron_sync']);
            }
            return;
        }

        if ($serviceOpts['cron_clear'] !== null) {
            try {
                self::validatePathSegment($serviceOpts['cron_clear'], 'serviceId');
            } catch (\InvalidArgumentException $e) {
                $this->cliError($e->getMessage());
                exit(2);
            }
            $result = $this->serviceCronClear($serviceOpts['cron_clear']);
            if ($serviceOpts['json']) {
                echo json_encode($result, JSON_UNESCAPED_SLASHES) . "\n";
            } else {
                echo "Cron cleared for " . $serviceOpts['cron_clear'] . "\n";
            }
            return;
        }

        if ($serviceOpts['list']) {
            $services = $this->listServices();
            $this->cliPrintList($services, 'service');
            return;
        }

        if ($serviceOpts['info']) {
            $service = $this->getService($serviceOpts['info']);
            $this->cliPrintServiceInfo($service);
            return;
        }

        if ($serviceOpts['logs']) {
            $logs = $this->getServiceLogs($serviceOpts['logs'], true);
            echo $logs['log'] ?? $logs['logs'] ?? '';
            return;
        }

        if ($serviceOpts['tail']) {
            $logs = $this->getServiceLogs($serviceOpts['tail'], false);
            echo $logs['log'] ?? $logs['logs'] ?? '';
            return;
        }

        if ($serviceOpts['freeze']) {
            $result = $this->freezeService($serviceOpts['freeze']);
            echo "Service frozen: " . $serviceOpts['freeze'] . "\n";
            return;
        }

        if ($serviceOpts['unfreeze']) {
            $result = $this->unfreezeService($serviceOpts['unfreeze']);
            echo "Service unfrozen: " . $serviceOpts['unfreeze'] . "\n";
            return;
        }

        if ($serviceOpts['destroy']) {
            if (!$opts['yes']) {
                fwrite(STDERR, "Warning: This will permanently destroy the service. Use -y to confirm.\n");
                exit(2);
            }
            $result = $this->deleteService($serviceOpts['destroy']);
            echo "Service destroyed: " . $serviceOpts['destroy'] . "\n";
            return;
        }

        if ($serviceOpts['lock']) {
            $result = $this->lockService($serviceOpts['lock']);
            echo "Service locked: " . $serviceOpts['lock'] . "\n";
            return;
        }

        if ($serviceOpts['unlock']) {
            $result = $this->unlockService($serviceOpts['unlock']);
            echo "Service unlocked: " . $serviceOpts['unlock'] . "\n";
            return;
        }

        if ($serviceOpts['add_domain'] !== null) {
            if ($serviceOpts['domains'] === null) {
                $this->cliError('--domains required with --add-domain');
                exit(1);
            }
            $domains = array_values(array_filter(array_map('trim', explode(',', $serviceOpts['domains'])), fn($d) => $d !== ''));
            if (empty($domains)) {
                $this->cliError('--domains must specify at least one domain with --add-domain');
                exit(1);
            }
            $result = $this->updateServiceDomains($serviceOpts['add_domain'], $domains, 'add');
            echo "Domains added to " . $serviceOpts['add_domain'] . "\n";
            echo "Domains: " . implode(', ', $result['custom_domains'] ?? []) . "\n";
            return;
        }

        if ($serviceOpts['remove_domain'] !== null) {
            if ($serviceOpts['domains'] === null) {
                $this->cliError('--domains required with --remove-domain');
                exit(1);
            }
            $domains = array_values(array_filter(array_map('trim', explode(',', $serviceOpts['domains'])), fn($d) => $d !== ''));
            if (empty($domains)) {
                $this->cliError('--domains must specify at least one domain with --remove-domain');
                exit(1);
            }
            $result = $this->updateServiceDomains($serviceOpts['remove_domain'], $domains, 'remove');
            echo "Domains removed from " . $serviceOpts['remove_domain'] . "\n";
            echo "Domains: " . implode(', ', $result['custom_domains'] ?? []) . "\n";
            return;
        }

        if ($serviceOpts['set_domains'] !== null) {
            if ($serviceOpts['domains'] === null) {
                $this->cliError('--domains required with --set-domains');
                exit(1);
            }
            $domains = array_values(array_filter(array_map('trim', explode(',', $serviceOpts['domains'])), fn($d) => $d !== ''));
            $result = $this->updateServiceDomains($serviceOpts['set_domains'], $domains, 'custom_domains');
            echo "Domains set for " . $serviceOpts['set_domains'] . "\n";
            echo "Domains: " . implode(', ', $result['custom_domains'] ?? []) . "\n";
            return;
        }

        if ($serviceOpts['execute']) {
            $result = $this->executeInService($serviceOpts['execute'], $serviceOpts['execute_cmd']);
            if (isset($result['stdout'])) {
                echo $result['stdout'];
            }
            if (isset($result['stderr']) && !empty($result['stderr'])) {
                fwrite(STDERR, $result['stderr']);
            }
            exit(self::clampExitCode($result));
        }

        if ($serviceOpts['dump_bootstrap'] !== null) {
            $serviceId = $serviceOpts['dump_bootstrap'];
            if ($serviceId === '') {
                $this->cliError('--dump-bootstrap requires a service ID');
                exit(1);
            }
            self::validatePathSegment($serviceId, 'serviceId');
            $dumpFile = $serviceOpts['dump_file'];
            fwrite(STDERR, "Fetching bootstrap script from {$serviceId}...\n");
            $execResult = $this->executeInService($serviceId, 'cat /tmp/bootstrap.sh');
            $nested = (isset($execResult['result']) && is_array($execResult['result'])) ? $execResult['result'] : [];
            $bootstrap = $execResult['stdout'] ?? ($nested['stdout'] ?? null);
            $status = $execResult['status'] ?? ($nested['status'] ?? null);
            $rawRc = $execResult['exit_code'] ?? ($nested['exit_code'] ?? 0);
            $rc = ($rawRc === null || $rawRc === '') ? 0 : (is_numeric($rawRc) ? (int)$rawRc : 1);
            $failed = in_array($status, ['failed', 'timeout', 'cancelled'], true) || $rc !== 0;
            if (is_string($bootstrap) && $bootstrap !== '' && !$failed) {
                if ($dumpFile !== null && $dumpFile !== '') {
                    if (!self::writeFileAtomic0600($dumpFile, $bootstrap, 0700)) {
                        $reason = is_link($dumpFile) ? 'refusing to follow symlink' : 'write failed';
                        fwrite(STDERR, "Error: Could not write to {$dumpFile}: {$reason}\n");
                        exit(1);
                    }
                    echo "Bootstrap saved to {$dumpFile}\n";
                } else {
                    echo $bootstrap;
                }
                return;
            }
            fwrite(STDERR, "Error: Failed to fetch bootstrap (service not running or no bootstrap file)\n");
            exit(1);
        }

        if ($serviceOpts['redeploy']) {
            $redeployOpts = [];
            $inputFiles = [];
            foreach ($opts['files'] as $filepath) {
                if (file_exists($filepath)) {
                    $content = file_get_contents($filepath);
                    $inputFiles[] = [
                        'filename' => basename($filepath),
                        'content' => base64_encode($content),
                    ];
                }
            }
            foreach ($opts['files_path'] as $filepath) {
                if (file_exists($filepath)) {
                    $content = file_get_contents($filepath);
                    $inputFiles[] = [
                        'filename' => $filepath,
                        'content' => base64_encode($content),
                        'preserve_path' => true,
                    ];
                }
            }
            if (!empty($inputFiles)) {
                $redeployOpts['input_files'] = $inputFiles;
            }
            if ($serviceOpts['bootstrap'] !== null && $serviceOpts['bootstrap'] !== '') {
                $redeployOpts['bootstrap'] = $serviceOpts['bootstrap'];
            }
            if ($serviceOpts['bootstrap_file'] !== null && $serviceOpts['bootstrap_file'] !== '') {
                if (!file_exists($serviceOpts['bootstrap_file'])) {
                    $this->cliError("Bootstrap file not found: " . $serviceOpts['bootstrap_file']);
                    exit(1);
                }
                $content = @file_get_contents($serviceOpts['bootstrap_file']);
                if ($content === false) {
                    $this->cliError("Failed to read bootstrap file: " . $serviceOpts['bootstrap_file']);
                    exit(1);
                }
                $redeployOpts['bootstrap_content'] = $content;
            }
            $result = $this->redeployService($serviceOpts['redeploy'], null, null, $redeployOpts);
            echo "Service redeploying: " . $serviceOpts['redeploy'] . "\n";
            return;
        }

        if ($serviceOpts['snapshot']) {
            $snapshotId = $this->serviceSnapshot($serviceOpts['snapshot'], null, null, $serviceOpts['snapshot_name'], $serviceOpts['hot']);
            echo "Snapshot created: {$snapshotId}\n";
            return;
        }

        if ($serviceOpts['resize']) {
            $result = $this->updateService($serviceOpts['resize'], ['vcpu' => $opts['vcpu']]);
            echo "Service resized: " . $serviceOpts['resize'] . "\n";
            return;
        }

        if ($serviceOpts['set_unfreeze_on_demand']) {
            $rawEnabled = $serviceOpts['set_unfreeze_on_demand_enabled'];
            if (!is_string($rawEnabled) || $rawEnabled === '') {
                $this->cliError('--set-unfreeze-on-demand requires service ID and true|false');
                exit(1);
            }
            $lowerEnabled = strtolower($rawEnabled);
            if ($lowerEnabled === 'true' || $lowerEnabled === '1') {
                $enabled = true;
            } elseif ($lowerEnabled === 'false' || $lowerEnabled === '0') {
                $enabled = false;
            } else {
                $this->cliError("--set-unfreeze-on-demand requires true/false or 1/0, got: {$rawEnabled}");
                exit(1);
            }
            $result = $this->setUnfreezeOnDemand($serviceOpts['set_unfreeze_on_demand'], $enabled);
            $status = $enabled ? 'enabled' : 'disabled';
            echo "Unfreeze-on-demand {$status} for service: " . $serviceOpts['set_unfreeze_on_demand'] . "\n";
            return;
        }

        if ($serviceOpts['auto_unfreeze'] !== null) {
            $this->setUnfreezeOnDemand($serviceOpts['auto_unfreeze'], true);
            echo "Auto-unfreeze enabled for service: " . $serviceOpts['auto_unfreeze'] . "\n";
            return;
        }

        if ($serviceOpts['no_auto_unfreeze'] !== null) {
            $this->setUnfreezeOnDemand($serviceOpts['no_auto_unfreeze'], false);
            echo "Auto-unfreeze disabled for service: " . $serviceOpts['no_auto_unfreeze'] . "\n";
            return;
        }

        if ($serviceOpts['show_freeze_page'] !== null) {
            $this->setShowFreezePage($serviceOpts['show_freeze_page'], true);
            echo "Show freeze page enabled for service: " . $serviceOpts['show_freeze_page'] . "\n";
            return;
        }

        if ($serviceOpts['no_show_freeze_page'] !== null) {
            $this->setShowFreezePage($serviceOpts['no_show_freeze_page'], false);
            echo "Show freeze page disabled for service: " . $serviceOpts['no_show_freeze_page'] . "\n";
            return;
        }

        // Create new service
        if (!empty($serviceOpts['name'])) {
            $createOpts = [];
            if (!empty($opts['network'])) {
                $createOpts['network_mode'] = $opts['network'];
            }
            if ($opts['vcpu'] > 1) {
                $createOpts['vcpu'] = $opts['vcpu'];
            }
            if (!empty($serviceOpts['type'])) {
                $createOpts['service_type'] = $serviceOpts['type'];
            }
            if (!empty($serviceOpts['domains'])) {
                $parsedDomains = array_values(array_filter(array_map('trim', explode(',', $serviceOpts['domains'])), fn($d) => $d !== ''));
                if (!empty($parsedDomains)) {
                    $createOpts['custom_domains'] = $parsedDomains;
                }
            }
            if ($serviceOpts['unfreeze_on_demand']) {
                $createOpts['unfreeze_on_demand'] = true;
            }
            if ($opts['os'] !== null) {
                $createOpts['os'] = $opts['os'];
            }

            // Handle input files
            $inputFiles = $this->cliServiceInputFiles($opts);
            if (!empty($inputFiles)) {
                $createOpts['input_files'] = $inputFiles;
            }

            // Handle bootstrap from file
            $bootstrap = $serviceOpts['bootstrap'] ?? '';
            if (!empty($serviceOpts['bootstrap_file'])) {
                if (file_exists($serviceOpts['bootstrap_file'])) {
                    $bootstrap = file_get_contents($serviceOpts['bootstrap_file']);
                } else {
                    $this->cliError("Bootstrap file not found: " . $serviceOpts['bootstrap_file']);
                    exit(2);
                }
            }

            // Handle env file and -e/--env flags (applied after creation)
            $envParts = [];
            if (!empty($serviceOpts['env_file'])) {
                if (!file_exists($serviceOpts['env_file'])) {
                    $this->cliError("Env file not found: " . $serviceOpts['env_file']);
                    exit(2);
                }
                $fileEnv = @file_get_contents($serviceOpts['env_file']);
                if ($fileEnv === false) {
                    $this->cliError("Failed to read env file: " . $serviceOpts['env_file']);
                    exit(1);
                }
                $fileEnv = rtrim($fileEnv, "\r\n");
                if ($fileEnv !== '') {
                    $envParts[] = $fileEnv;
                }
            }
            if (!empty($opts['env'])) {
                foreach ($opts['env'] as $envPair) {
                    $envParts[] = $envPair;
                }
            }

            $service = $this->createService(
                $serviceOpts['name'],
                $serviceOpts['ports'] ?? '80',
                $bootstrap,
                null,
                null,
                $createOpts
            );
            $serviceId = $service['service_id'] ?? $service['id'] ?? '';
            if (!empty($envParts) && $serviceId !== '') {
                $this->setServiceEnv($serviceId, implode("\n", $envParts));
            }
            $this->cliPrintServiceInfo($service);
            return;
        }

        $this->cliError("No action specified for service command. Use --list, --info, --name, etc.");
        exit(2);
    }

    /**
     * Build input_files entries from -f FILE and -F FILE (preserve path) CLI flags.
     *
     * @param array $opts Parsed global CLI options
     * @return array List of ['filename' => ..., 'content' => base64, 'preserve_path'?]
     */
    private function cliServiceInputFiles(array $opts): array {
        $inputFiles = [];
        foreach ($opts['files'] ?? [] as $filepath) {
            if (file_exists($filepath)) {
                $content = file_get_contents($filepath);
                $inputFiles[] = [
                    'filename' => basename($filepath),
                    'content' => base64_encode((string)$content),
                ];
            }
        }
        foreach ($opts['files_path'] ?? [] as $filepath) {
            if (file_exists($filepath)) {
                $content = file_get_contents($filepath);
                $inputFiles[] = [
                    'filename' => $filepath,
                    'content' => base64_encode((string)$content),
                    'preserve_path' => true,
                ];
            }
        }
        return $inputFiles;
    }

    /**
     * Parse service-specific options.
     *
     * @param array $args Arguments to parse
     * @return array Parsed options
     */
    private function cliParseServiceOptions(array $args): array {
        $opts = [
            'list' => false,
            'fork' => null,
            'no_start' => false,
            'cron' => null,
            'cron_set' => null,
            'cron_schedule' => null,
            'cron_command' => null,
            'cron_sync' => null,
            'cron_clear' => null,
            'max_unattended' => null,
            'json' => false,
            'name' => null,
            'ports' => null,
            'domains' => null,
            'type' => null,
            'bootstrap' => null,
            'bootstrap_file' => null,
            'env_file' => null,
            'info' => null,
            'logs' => null,
            'tail' => null,
            'freeze' => null,
            'unfreeze' => null,
            'destroy' => null,
            'lock' => null,
            'unlock' => null,
            'add_domain' => null,
            'remove_domain' => null,
            'set_domains' => null,
            'resize' => null,
            'redeploy' => null,
            'execute' => null,
            'execute_cmd' => null,
            'dump_bootstrap' => null,
            'dump_file' => null,
            'dump_file_explicit' => false,
            'snapshot' => null,
            'snapshot_name' => null,
            'hot' => false,
            'unfreeze_on_demand' => false,
            'set_unfreeze_on_demand' => null,
            'set_unfreeze_on_demand_enabled' => null,
            'auto_unfreeze' => null,
            'no_auto_unfreeze' => null,
            'show_freeze_page' => null,
            'no_show_freeze_page' => null,
        ];

        $i = 0;
        while ($i < count($args)) {
            $arg = $args[$i];

            if ($arg === '--list' || $arg === '-l') {
                $opts['list'] = true;
            } elseif ($arg === '--name') {
                $i++;
                $opts['name'] = $args[$i] ?? null;
            } elseif (strpos($arg, '--name=') === 0) {
                $opts['name'] = substr($arg, strlen('--name='));
            } elseif ($arg === '--ports') {
                $i++;
                $opts['ports'] = $args[$i] ?? null;
            } elseif (strpos($arg, '--ports=') === 0) {
                $opts['ports'] = substr($arg, strlen('--ports='));
            } elseif ($arg === '--fork') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--fork requires a service ID');
                    exit(2);
                }
                $i++;
                $opts['fork'] = $args[$i];
            } elseif (strpos($arg, '--fork=') === 0) {
                $val = substr($arg, strlen('--fork='));
                if ($val === '') {
                    $this->cliError('--fork requires a service ID');
                    exit(2);
                }
                $opts['fork'] = $val;
            } elseif ($arg === '--no-start') {
                $opts['no_start'] = true;
            } elseif ($arg === '--cron') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--cron requires a service ID');
                    exit(2);
                }
                $i++;
                $opts['cron'] = $args[$i];
            } elseif (strpos($arg, '--cron=') === 0) {
                $val = substr($arg, strlen('--cron='));
                if ($val === '') {
                    $this->cliError('--cron requires a service ID');
                    exit(2);
                }
                $opts['cron'] = $val;
            } elseif ($arg === '--cron-set') {
                if ($i + 3 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--cron-set requires ID, SCHEDULE, and COMMAND');
                    exit(2);
                }
                $opts['cron_set'] = $args[++$i];
                $opts['cron_schedule'] = $args[++$i];
                $opts['cron_command'] = $args[++$i];
            } elseif (strpos($arg, '--cron-set=') === 0) {
                $val = substr($arg, strlen('--cron-set='));
                if ($val === '' || $i + 2 >= count($args)) {
                    $this->cliError('--cron-set requires ID, SCHEDULE, and COMMAND');
                    exit(2);
                }
                $opts['cron_set'] = $val;
                $opts['cron_schedule'] = $args[++$i];
                $opts['cron_command'] = $args[++$i];
            } elseif ($arg === '--cron-sync') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--cron-sync requires a service ID');
                    exit(2);
                }
                $i++;
                $opts['cron_sync'] = $args[$i];
            } elseif (strpos($arg, '--cron-sync=') === 0) {
                $val = substr($arg, strlen('--cron-sync='));
                if ($val === '') {
                    $this->cliError('--cron-sync requires a service ID');
                    exit(2);
                }
                $opts['cron_sync'] = $val;
            } elseif ($arg === '--cron-clear') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--cron-clear requires a service ID');
                    exit(2);
                }
                $i++;
                $opts['cron_clear'] = $args[$i];
            } elseif (strpos($arg, '--cron-clear=') === 0) {
                $val = substr($arg, strlen('--cron-clear='));
                if ($val === '') {
                    $this->cliError('--cron-clear requires a service ID');
                    exit(2);
                }
                $opts['cron_clear'] = $val;
            } elseif ($arg === '--max-unattended' || strpos($arg, '--max-unattended=') === 0) {
                if ($arg === '--max-unattended') {
                    if ($i + 1 >= count($args)) {
                        $this->cliError('--max-unattended requires an integer between 1 and 100');
                        exit(2);
                    }
                    $val = $args[++$i];
                } else {
                    $val = substr($arg, strlen('--max-unattended='));
                }
                if (!preg_match('/^\d+$/', $val) || (int)$val < 1 || (int)$val > 100) {
                    $this->cliError("--max-unattended must be an integer between 1 and 100 (got '{$val}')");
                    exit(2);
                }
                $opts['max_unattended'] = (int)$val;
            } elseif ($arg === '--json') {
                $opts['json'] = true;
            } elseif ($arg === '--domains') {
                if ($i + 1 >= count($args)) {
                    $this->cliError('--domains requires a value');
                    exit(1);
                }
                $i++;
                $opts['domains'] = $args[$i];
            } elseif ($arg === '--type') {
                $i++;
                $opts['type'] = $args[$i] ?? null;
            } elseif ($arg === '--bootstrap') {
                $i++;
                $opts['bootstrap'] = $args[$i] ?? null;
            } elseif ($arg === '--bootstrap-file') {
                $i++;
                $opts['bootstrap_file'] = $args[$i] ?? null;
            } elseif ($arg === '--env-file') {
                $i++;
                $opts['env_file'] = $args[$i] ?? null;
            } elseif ($arg === '--info') {
                $i++;
                $opts['info'] = $args[$i] ?? null;
            } elseif ($arg === '--logs') {
                $i++;
                $opts['logs'] = $args[$i] ?? null;
            } elseif ($arg === '--tail') {
                $i++;
                $opts['tail'] = $args[$i] ?? null;
            } elseif ($arg === '--freeze') {
                $i++;
                $opts['freeze'] = $args[$i] ?? null;
            } elseif ($arg === '--unfreeze') {
                $i++;
                $opts['unfreeze'] = $args[$i] ?? null;
            } elseif ($arg === '--destroy') {
                $i++;
                $opts['destroy'] = $args[$i] ?? null;
            } elseif ($arg === '--lock') {
                $i++;
                $opts['lock'] = $args[$i] ?? null;
            } elseif ($arg === '--unlock') {
                $i++;
                $opts['unlock'] = $args[$i] ?? null;
            } elseif ($arg === '--add-domain') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--add-domain requires a service ID');
                    exit(1);
                }
                $i++;
                $opts['add_domain'] = $args[$i];
            } elseif ($arg === '--remove-domain') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--remove-domain requires a service ID');
                    exit(1);
                }
                $i++;
                $opts['remove_domain'] = $args[$i];
            } elseif ($arg === '--set-domains') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--set-domains requires a service ID');
                    exit(1);
                }
                $i++;
                $opts['set_domains'] = $args[$i];
            } elseif ($arg === '--resize') {
                $i++;
                $opts['resize'] = $args[$i] ?? null;
            } elseif ($arg === '--redeploy') {
                $i++;
                $opts['redeploy'] = $args[$i] ?? null;
            } elseif ($arg === '--execute') {
                $i++;
                $opts['execute'] = $args[$i] ?? null;
                // Next argument is the command
                $i++;
                $opts['execute_cmd'] = $args[$i] ?? '';
            } elseif ($arg === '--dump-bootstrap') {
                $i++;
                if ($i >= count($args) || $args[$i] === '' || $args[$i][0] === '-') {
                    $this->cliError('--dump-bootstrap requires a service ID');
                    exit(1);
                }
                $opts['dump_bootstrap'] = $args[$i];
                if (isset($args[$i + 1]) && $args[$i + 1] !== '' && $args[$i + 1][0] !== '-') {
                    $i++;
                    if (!$opts['dump_file_explicit']) {
                        $opts['dump_file'] = $args[$i];
                    }
                }
            } elseif ($arg === '--dump-file') {
                $i++;
                if ($i >= count($args) || $args[$i] === '') {
                    $this->cliError('--dump-file requires a file path');
                    exit(1);
                }
                $opts['dump_file'] = $args[$i];
                $opts['dump_file_explicit'] = true;
            } elseif ($arg === '--snapshot') {
                $i++;
                $opts['snapshot'] = $args[$i] ?? null;
            } elseif ($arg === '--snapshot-name') {
                $i++;
                $opts['snapshot_name'] = $args[$i] ?? null;
            } elseif ($arg === '--hot') {
                $opts['hot'] = true;
            } elseif ($arg === '--unfreeze-on-demand') {
                $opts['unfreeze_on_demand'] = true;
            } elseif ($arg === '--set-unfreeze-on-demand') {
                if ($i + 2 >= count($args) || $args[$i + 1] === '' || $args[$i + 2] === '') {
                    $this->cliError('--set-unfreeze-on-demand requires service ID and true|false');
                    exit(1);
                }
                $i++;
                $opts['set_unfreeze_on_demand'] = $args[$i];
                $i++;
                $opts['set_unfreeze_on_demand_enabled'] = $args[$i];
            } elseif ($arg === '--auto-unfreeze') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--auto-unfreeze requires a service ID');
                    exit(1);
                }
                $i++;
                $opts['auto_unfreeze'] = $args[$i];
            } elseif ($arg === '--no-auto-unfreeze') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--no-auto-unfreeze requires a service ID');
                    exit(1);
                }
                $i++;
                $opts['no_auto_unfreeze'] = $args[$i];
            } elseif ($arg === '--show-freeze-page') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--show-freeze-page requires a service ID');
                    exit(1);
                }
                $i++;
                $opts['show_freeze_page'] = $args[$i];
            } elseif ($arg === '--no-show-freeze-page') {
                if ($i + 1 >= count($args) || $args[$i + 1] === '' || $args[$i + 1][0] === '-') {
                    $this->cliError('--no-show-freeze-page requires a service ID');
                    exit(1);
                }
                $i++;
                $opts['no_show_freeze_page'] = $args[$i];
            }

            $i++;
        }

        return $opts;
    }

    /**
     * Handle service env subcommand.
     *
     * @param array $args Positional arguments
     * @param array $opts Global options
     */
    private function cliHandleServiceEnv(array $args, array $opts): void {
        if (empty($args)) {
            $this->cliError("Usage: service env <status|set|export|delete> <service_id>");
            exit(2);
        }

        $action = $args[0];
        $serviceId = $args[1] ?? null;

        if (empty($serviceId)) {
            $this->cliError("Service ID required");
            exit(2);
        }

        switch ($action) {
            case 'status':
                $result = $this->getServiceEnv($serviceId);
                echo "Has vault: " . ($result['has_vault'] ? 'yes' : 'no') . "\n";
                if (isset($result['count'])) {
                    echo "Variables: " . $result['count'] . "\n";
                }
                if (isset($result['updated_at'])) {
                    echo "Updated: " . $result['updated_at'] . "\n";
                }
                break;

            case 'set':
                // Read from stdin or --env-file
                $envContent = '';
                if (stream_isatty(STDIN)) {
                    $this->cliError("Provide env content via stdin or --env-file");
                    exit(2);
                } else {
                    $envContent = file_get_contents('php://stdin');
                }
                $result = $this->setServiceEnv($serviceId, $envContent);
                echo "Environment vault updated\n";
                break;

            case 'export':
                $result = $this->exportServiceEnv($serviceId);
                echo $result['env'] ?? '';
                break;

            case 'delete':
                if (!$opts['yes']) {
                    fwrite(STDERR, "Warning: This will delete the environment vault. Use -y to confirm.\n");
                    exit(2);
                }
                $result = $this->deleteServiceEnv($serviceId);
                echo "Environment vault deleted\n";
                break;

            default:
                $this->cliError("Unknown env action: {$action}");
                exit(2);
        }
    }

    /**
     * Handle snapshot subcommand.
     *
     * @param array $args Positional arguments
     * @param array $opts Global options
     */
    private function cliHandleSnapshot(array $args, array $opts): void {
        $snapshotOpts = $this->cliParseSnapshotOptions($args);

        if ($snapshotOpts['list']) {
            $snapshots = $this->listSnapshots();
            $this->cliPrintList($snapshots, 'snapshot');
            return;
        }

        if ($snapshotOpts['info']) {
            // Get snapshot info via restore endpoint without actually restoring
            $snapshots = $this->listSnapshots();
            foreach ($snapshots as $snapshot) {
                if (($snapshot['snapshot_id'] ?? $snapshot['id'] ?? '') === $snapshotOpts['info']) {
                    $this->cliPrintSnapshotInfo($snapshot);
                    return;
                }
            }
            $this->cliError("Snapshot not found: " . $snapshotOpts['info']);
            exit(4);
        }

        if ($snapshotOpts['restore']) {
            $result = $this->restoreSnapshot($snapshotOpts['restore']);
            echo "Snapshot restored: " . $snapshotOpts['restore'] . "\n";
            if (!empty($result)) {
                echo json_encode($result, JSON_PRETTY_PRINT) . "\n";
            }
            return;
        }

        if ($snapshotOpts['delete']) {
            if (!$opts['yes']) {
                fwrite(STDERR, "Warning: This will permanently delete the snapshot. Use -y to confirm.\n");
                exit(2);
            }
            $result = $this->deleteSnapshot($snapshotOpts['delete']);
            echo "Snapshot deleted: " . $snapshotOpts['delete'] . "\n";
            return;
        }

        if ($snapshotOpts['lock']) {
            $result = $this->lockSnapshot($snapshotOpts['lock']);
            echo "Snapshot locked: " . $snapshotOpts['lock'] . "\n";
            return;
        }

        if ($snapshotOpts['unlock']) {
            $result = $this->unlockSnapshot($snapshotOpts['unlock']);
            echo "Snapshot unlocked: " . $snapshotOpts['unlock'] . "\n";
            return;
        }

        if ($snapshotOpts['clone']) {
            $cloneOpts = [];
            if (!empty($snapshotOpts['type'])) {
                $cloneOpts['type'] = $snapshotOpts['type'];
            }
            if (!empty($snapshotOpts['shell'])) {
                $cloneOpts['shell'] = $snapshotOpts['shell'];
            }
            if (!empty($snapshotOpts['ports'])) {
                $cloneOpts['ports'] = explode(',', $snapshotOpts['ports']);
            }

            $result = $this->cloneSnapshot($snapshotOpts['clone'], $snapshotOpts['name'], null, null, $cloneOpts);
            echo "Snapshot cloned:\n";
            echo json_encode($result, JSON_PRETTY_PRINT) . "\n";
            return;
        }

        $this->cliError("No action specified for snapshot command. Use --list, --info, --restore, --delete, --clone, etc.");
        exit(2);
    }

    /**
     * Parse snapshot-specific options.
     *
     * @param array $args Arguments to parse
     * @return array Parsed options
     */
    private function cliParseSnapshotOptions(array $args): array {
        $opts = [
            'list' => false,
            'info' => null,
            'restore' => null,
            'delete' => null,
            'lock' => null,
            'unlock' => null,
            'clone' => null,
            'type' => null,
            'name' => null,
            'shell' => null,
            'ports' => null,
        ];

        $i = 0;
        while ($i < count($args)) {
            $arg = $args[$i];

            if ($arg === '--list' || $arg === '-l') {
                $opts['list'] = true;
            } elseif ($arg === '--info') {
                $i++;
                $opts['info'] = $args[$i] ?? null;
            } elseif ($arg === '--restore') {
                $i++;
                if ($i >= count($args) || $args[$i] === '' || $args[$i][0] === '-') {
                    $this->cliError('--restore requires a snapshot ID');
                    exit(1);
                }
                $opts['restore'] = $args[$i];
            } elseif ($arg === '--delete') {
                $i++;
                $opts['delete'] = $args[$i] ?? null;
            } elseif ($arg === '--lock') {
                $i++;
                $opts['lock'] = $args[$i] ?? null;
            } elseif ($arg === '--unlock') {
                $i++;
                $opts['unlock'] = $args[$i] ?? null;
            } elseif ($arg === '--clone') {
                $i++;
                $opts['clone'] = $args[$i] ?? null;
            } elseif ($arg === '--type') {
                $i++;
                $opts['type'] = $args[$i] ?? null;
            } elseif ($arg === '--name') {
                $i++;
                $opts['name'] = $args[$i] ?? null;
            } elseif ($arg === '--shell') {
                $i++;
                $opts['shell'] = $args[$i] ?? null;
            } elseif ($arg === '--ports') {
                $i++;
                $opts['ports'] = $args[$i] ?? null;
            }

            $i++;
        }

        return $opts;
    }

    /**
     * Handle image subcommand.
     *
     * @param array $args Command arguments
     * @param array $opts Global options
     */
    private function cliHandleImage(array $args, array $opts): void {
        $imageOpts = $this->cliParseImageOptions($args);

        $otherAction = $imageOpts['info'] || $imageOpts['delete'] || $imageOpts['lock'] || $imageOpts['unlock']
            || $imageOpts['publish'] || $imageOpts['visibility'] || $imageOpts['spawn'] || $imageOpts['clone']
            || $imageOpts['grant'] || $imageOpts['revoke'] || $imageOpts['trusted'] || $imageOpts['transfer'];
        if ($imageOpts['list'] || ($imageOpts['filter'] !== null && !$otherAction)) {
            $images = $this->listImages($imageOpts['filter']);
            $this->cliPrintImageList($images);
            return;
        }

        if ($imageOpts['info']) {
            $image = $this->getImage($imageOpts['info']);
            $this->cliPrintImageInfo($image);
            return;
        }

        if ($imageOpts['delete']) {
            if (!$opts['yes']) {
                fwrite(STDERR, "Warning: This will permanently delete the image. Use -y to confirm.\n");
                exit(2);
            }
            $result = $this->deleteImage($imageOpts['delete']);
            echo "Image deleted: " . $imageOpts['delete'] . "\n";
            return;
        }

        if ($imageOpts['lock']) {
            $result = $this->lockImage($imageOpts['lock']);
            echo "Image locked: " . $imageOpts['lock'] . "\n";
            return;
        }

        if ($imageOpts['unlock']) {
            $result = $this->unlockImage($imageOpts['unlock']);
            echo "Image unlocked: " . $imageOpts['unlock'] . "\n";
            return;
        }

        if ($imageOpts['publish']) {
            if (empty($imageOpts['sourceType'])) {
                $this->cliError("--source-type required for --publish");
                exit(2);
            }
            $result = $this->imagePublish($imageOpts['sourceType'], $imageOpts['publish'], $imageOpts['name'], $imageOpts['description']);
            $imageId = $result['job_id'] ?? $result['id'] ?? $result['image_id'] ?? '';
            echo "Image published: {$imageId}\n";
            return;
        }

        if ($imageOpts['visibility'] && $imageOpts['visibilityMode']) {
            if (!in_array($imageOpts['visibilityMode'], ['private', 'unlisted', 'public'])) {
                $this->cliError("visibility must be private, unlisted, or public");
                exit(2);
            }
            $result = $this->setImageVisibility($imageOpts['visibility'], $imageOpts['visibilityMode']);
            echo "Image {$imageOpts['visibility']} visibility set to {$imageOpts['visibilityMode']}\n";
            return;
        }

        if ($imageOpts['spawn']) {
            if (empty($imageOpts['name'])) {
                $this->cliError("--name required for --spawn");
                exit(2);
            }
            $ports = null;
            if (!empty($imageOpts['ports'])) {
                $ports = array_map('intval', explode(',', $imageOpts['ports']));
            }
            $result = $this->spawnFromImage($imageOpts['spawn'], $imageOpts['name'], $ports);
            $serviceId = $result['service_id'] ?? $result['id'] ?? '';
            echo "Service spawned: {$serviceId}\n";
            return;
        }

        if ($imageOpts['clone']) {
            $result = $this->cloneImage($imageOpts['clone'], $imageOpts['name'], $imageOpts['description']);
            $imageId = $result['image_id'] ?? $result['id'] ?? '';
            echo "Image cloned: {$imageId}\n";
            return;
        }

        if ($imageOpts['grant']) {
            if (empty($imageOpts['trustedKey'])) {
                $this->cliError("--grant ID KEY: trusted API key required");
                exit(2);
            }
            $this->grantImageAccess($imageOpts['grant'], $imageOpts['trustedKey']);
            echo "Image {$imageOpts['grant']} access granted to {$imageOpts['trustedKey']}\n";
            return;
        }

        if ($imageOpts['revoke']) {
            if (empty($imageOpts['trustedKey'])) {
                $this->cliError("--revoke ID KEY: trusted API key required");
                exit(2);
            }
            $this->revokeImageAccess($imageOpts['revoke'], $imageOpts['trustedKey']);
            echo "Image {$imageOpts['revoke']} access revoked from {$imageOpts['trustedKey']}\n";
            return;
        }

        if ($imageOpts['trusted']) {
            $keys = $this->listImageTrusted($imageOpts['trusted']);
            if (empty($keys)) {
                echo "No trusted API keys.\n";
            }
            foreach ($keys as $k) {
                if (is_array($k)) {
                    echo ($k['api_key'] ?? $k['trusted_api_key'] ?? json_encode($k)) . "\n";
                } else {
                    echo $k . "\n";
                }
            }
            return;
        }

        if ($imageOpts['transfer']) {
            if (empty($imageOpts['trustedKey'])) {
                $this->cliError("--transfer ID KEY: destination API key required");
                exit(2);
            }
            $this->transferImage($imageOpts['transfer'], $imageOpts['trustedKey']);
            echo "Image {$imageOpts['transfer']} transferred to {$imageOpts['trustedKey']}\n";
            return;
        }

        $this->cliError("No action specified for image command. Use --list [--owned|--shared|--public], --info, --delete, --publish, --visibility, --grant, --revoke, --trusted, --transfer, --spawn, or --clone.");
        exit(2);
    }

    /**
     * Parse image-specific options.
     *
     * @param array $args Arguments to parse
     * @return array Parsed options
     */
    private function cliParseImageOptions(array $args): array {
        $opts = [
            'list' => false,
            'info' => null,
            'delete' => null,
            'lock' => null,
            'unlock' => null,
            'publish' => null,
            'sourceType' => null,
            'visibility' => null,
            'visibilityMode' => null,
            'spawn' => null,
            'clone' => null,
            'name' => null,
            'ports' => null,
            'filter' => null,
            'description' => null,
            'grant' => null,
            'revoke' => null,
            'trusted' => null,
            'transfer' => null,
            'trustedKey' => null,
        ];

        $i = 0;
        while ($i < count($args)) {
            $arg = $args[$i];

            if ($arg === '--list' || $arg === '-l') {
                $opts['list'] = true;
            } elseif ($arg === '--info') {
                $i++;
                $opts['info'] = $args[$i] ?? null;
            } elseif ($arg === '--delete') {
                $i++;
                $opts['delete'] = $args[$i] ?? null;
            } elseif ($arg === '--lock') {
                $i++;
                $opts['lock'] = $args[$i] ?? null;
            } elseif ($arg === '--unlock') {
                $i++;
                $opts['unlock'] = $args[$i] ?? null;
            } elseif ($arg === '--publish') {
                $i++;
                $opts['publish'] = $args[$i] ?? null;
            } elseif ($arg === '--source-type') {
                $i++;
                $opts['sourceType'] = $args[$i] ?? null;
            } elseif ($arg === '--visibility') {
                $i++;
                $opts['visibility'] = $args[$i] ?? null;
                // Check if next arg is the mode (not a flag)
                if (isset($args[$i + 1]) && strpos($args[$i + 1], '-') !== 0) {
                    $i++;
                    $opts['visibilityMode'] = $args[$i];
                }
            } elseif ($arg === '--spawn') {
                $i++;
                $opts['spawn'] = $args[$i] ?? null;
            } elseif ($arg === '--clone') {
                $i++;
                $opts['clone'] = $args[$i] ?? null;
            } elseif ($arg === '--name') {
                $i++;
                $opts['name'] = $args[$i] ?? null;
            } elseif ($arg === '--ports') {
                $i++;
                $opts['ports'] = $args[$i] ?? null;
            } elseif ($arg === '--owned' || $arg === '--shared' || $arg === '--public') {
                $opts['filter'] = substr($arg, 2);
            } elseif ($arg === '--description') {
                $i++;
                $opts['description'] = $args[$i] ?? null;
            } elseif ($arg === '--grant' || $arg === '--revoke' || $arg === '--transfer') {
                $i++;
                $opts[substr($arg, 2)] = $args[$i] ?? null;
                // Next arg is the API key (not a flag)
                if (isset($args[$i + 1]) && strpos($args[$i + 1], '-') !== 0) {
                    $i++;
                    $opts['trustedKey'] = $args[$i];
                }
            } elseif ($arg === '--trusted') {
                $i++;
                $opts['trusted'] = $args[$i] ?? null;
            }

            $i++;
        }

        return $opts;
    }

    /**
     * Print images list in tabular format.
     *
     * @param array $images Images to print
     */
    private function cliPrintImageList(array $images): void {
        if (empty($images)) {
            echo "No images found.\n";
            return;
        }

        printf("%-38s  %-20s  %-10s  %-10s  %s\n", 'ID', 'NAME', 'VISIBILITY', 'SOURCE', 'CREATED');

        foreach ($images as $image) {
            printf(
                "%-38s  %-20s  %-10s  %-10s  %s\n",
                substr($image['image_id'] ?? $image['id'] ?? '-', 0, 38),
                substr($image['name'] ?? '-', 0, 20),
                substr($image['visibility'] ?? 'private', 0, 10),
                substr($image['source_type'] ?? '-', 0, 10),
                $image['created_at'] ?? '-'
            );
        }
    }

    /**
     * Print image info.
     *
     * @param array $image Image data
     */
    private function cliPrintImageInfo(array $image): void {
        echo "ID: " . ($image['image_id'] ?? $image['id'] ?? '-') . "\n";
        if (!empty($image['name'])) {
            echo "Name: " . $image['name'] . "\n";
        }
        if (!empty($image['visibility'])) {
            echo "Visibility: " . $image['visibility'] . "\n";
        }
        if (!empty($image['source_type'])) {
            echo "Source Type: " . $image['source_type'] . "\n";
        }
        if (!empty($image['source_id'])) {
            echo "Source ID: " . $image['source_id'] . "\n";
        }
        if (!empty($image['size'])) {
            echo "Size: " . $image['size'] . "\n";
        }
        if (isset($image['locked'])) {
            echo "Locked: " . ($image['locked'] ? 'yes' : 'no') . "\n";
        }
        if (!empty($image['created_at'])) {
            echo "Created: " . $image['created_at'] . "\n";
        }
    }

    /**
     * Billing from a /keys/validate payload: "billing" when set, else derived from
     * the deprecated "tier" (-1 free, 0 demo, other credit), else "N/A".
     */
    private static function keyBilling(array $result): string {
        if (isset($result['billing']) && is_string($result['billing']) && $result['billing'] !== '') {
            return $result['billing'];
        }
        if (isset($result['tier']) && is_numeric($result['tier'])) {
            $tier = (int)$result['tier'];
            return $tier === -1 ? 'free' : ($tier === 0 ? 'demo' : 'credit');
        }
        return 'N/A';
    }

    /**
     * True only for an absolute http:// or https:// URL with a host and no
     * control or whitespace characters (safe to hand to a browser launcher).
     */
    private static function isSafeBrowserUrl(string $url): bool {
        if ($url === '' || preg_match('/[\s\x00-\x1f\x7f]/', $url) === 1) {
            return false;
        }
        $parts = parse_url($url);
        if (!is_array($parts) || !isset($parts['scheme'], $parts['host'])) {
            return false;
        }
        $scheme = strtolower($parts['scheme']);
        return ($scheme === 'http' || $scheme === 'https') && $parts['host'] !== '';
    }

    /**
     * Handle key --buy-credit: open our portal's buy credit page.
     */
    private function cliHandleKeyBuyCredit(): void {
        [$pk, $sk] = $this->resolveCredentials(null, null);
        $url = self::buyCreditUrl($pk, self::portalBase());
        // Only hand an absolute http(s) URL with a host and no whitespace /
        // control chars to our opener, and never through a shell: proc_open
        // with an argv array execs directly on both Unix and Windows.
        if (!self::isSafeBrowserUrl($url)) {
            fwrite(STDERR, "Error: refusing to open unsafe buy credit URL (must be http(s) with a host, no whitespace or control characters)\n");
            exit(1);
        }
        echo "Opening buy credit page in browser...\n";
        echo "If browser doesn't open, visit: {$url}\n";
        if (PHP_OS_FAMILY === 'Darwin') {
            $openArgv = ['open', $url];
        } elseif (PHP_OS_FAMILY === 'Windows') {
            $openArgv = ['rundll32', 'url.dll,FileProtocolHandler', $url];
        } else {
            $openArgv = ['xdg-open', $url];
        }
        $null = PHP_OS_FAMILY === 'Windows' ? 'NUL' : '/dev/null';
        $proc = @proc_open($openArgv, [0 => ['file', $null, 'r'], 1 => ['file', $null, 'w'], 2 => ['file', $null, 'w']], $pipes);
        if (is_resource($proc)) {
            proc_close($proc);
        }
        exit(0);
    }

    /**
     * Handle key subcommand.
     *
     * @param array $opts Global options
     */
    private function cliHandleKey(array $opts): void {
        // `un key` output per CLI_SPEC.md: no public key in the payload, so print
        // the one we signed with; expiry comes from valid_through (ms).
        [$pk, $sk] = $this->resolveCredentials(null, null);
        $code = 200;
        try {
            $result = $this->makeRequest('POST', '/keys/validate', $pk, $sk, null);
        } catch (ApiException $e) {
            if ($e->getCode() === 0) {
                fwrite(STDERR, "Error: " . $e->getMessage() . "\n");
                exit(1);
            }
            $code = $e->getCode();
            $result = $e->getResponse() ?? [];
            $keyErr = $e;
        }
        if (!is_array($result)) {
            $result = [];
        }

        if ($code === 200) {
            $state = $result['status'] ?? (!empty($result['valid']) ? 'active' : 'invalid');
            $reason = "status {$state}";
        } elseif ($code === 401) {
            $reason = (string)($result['error'] ?? 'unauthorized');
            $map = [':expired' => 'expired', 'expired' => 'expired', ':suspended' => 'suspended', 'suspended' => 'suspended'];
            $state = $map[$reason] ?? 'invalid';
        } else {
            fwrite(STDERR, "Error: HTTP {$code} " . ($result['message'] ?? $result['error'] ?? '') . "\n");
            if (isset($keyErr)) {
                foreach ($keyErr->hintLines() as $line) {
                    fwrite(STDERR, $line . "\n");
                }
            }
            exit(4);
        }

        if ($state !== 'active') {
            if ($state === 'expired') {
                echo "Expired\n";
                echo "Public Key: {$pk}\n";
                echo "To buy credit: Visit " . self::buyCreditUrl($pk, self::portalBase()) . "\n";
            } elseif ($state === 'suspended') {
                echo "Suspended\n";
                echo "Public Key: {$pk}\n";
            } else {
                echo "Invalid\n";
                echo "Public Key: {$pk}\n";
                echo "Reason: {$reason}\n";
            }
            exit(3);
        }

        $expires = 'N/A';
        $remaining = 'N/A';
        if (isset($result['valid_through']) && is_numeric($result['valid_through'])) {
            $secs = intdiv((int)$result['valid_through'], 1000);
            $expires = gmdate('Y-m-d\\TH:i:s\\Z', $secs);
            $left = $secs - time();
            $remaining = $left <= 0 ? 'expired'
                : intdiv($left, 86400) . 'd ' . intdiv($left % 86400, 3600) . 'h ' . intdiv($left % 3600, 60) . 'm';
        }
        echo "Valid\n";
        echo "Public Key: {$pk}\n";
        $billing = self::keyBilling($result);
        echo "Billing: {$billing}\n";
        echo "Concurrency: " . (isset($result['concurrency']) ? $result['concurrency'] : 'N/A') . "\n";
        if ($billing === 'credit' && isset($result['credit_balance_usd'])) {
            echo "Credit: \$" . $result['credit_balance_usd'] . "\n";
        }
        echo "Status: " . ($result['status'] ?? 'N/A') . "\n";
        echo "Expires: {$expires}\n";
        echo "Time Remaining: {$remaining}\n";
    }

    /**
     * The accounts.csv the CLI's credentials came from, or null (flags / env vars).
     * Mirrors resolveCredentials' tiers.
     */
    private function credentialsCsvPath(): ?string {
        if (!empty($this->defaultPublicKey) && !empty($this->defaultSecretKey)) {
            return null;
        }
        $effectiveIndex = null;
        if ($this->accountIndexExplicit) {
            $effectiveIndex = $this->accountIndex;
        } else {
            $envAccount = getenv('UNSANDBOX_ACCOUNT');
            if ($envAccount !== false && $envAccount !== '') {
                $effectiveIndex = (int)$envAccount;
            } elseif ($this->accountIndex !== 0) {
                $effectiveIndex = $this->accountIndex;
            }
        }
        $paths = [$this->getUnsandboxDir() . '/accounts.csv', './accounts.csv'];
        if ($effectiveIndex !== null) {
            foreach ($paths as $path) {
                if ($this->loadCredentialsFromCsv($path, $effectiveIndex) !== null) {
                    return $path;
                }
            }
            return null;
        }
        if (!empty(getenv('UNSANDBOX_PUBLIC_KEY')) && !empty(getenv('UNSANDBOX_SECRET_KEY'))) {
            return null;
        }
        foreach ($paths as $path) {
            if ($this->loadCredentialsFromCsv($path, 0) !== null) {
                return $path;
            }
        }
        return null;
    }

    /**
     * Replace the secret on the line whose first field is $publicKey. Every other
     * line, field, comment and the order stay as they are. Temp file (0600) + rename.
     */
    private function rewriteAccountsCsv(string $path, string $publicKey, string $newSecret): bool {
        $content = self::readPrivateNoFollow($path);
        if ($content === null) {
            return false;
        }
        $lines = explode("\n", $content);
        $changed = false;
        foreach ($lines as $i => $line) {
            $trimmed = trim($line);
            if ($trimmed === '' || $trimmed[0] === '#') {
                continue;
            }
            $fields = explode(',', $line);
            if (count($fields) >= 2 && trim($fields[0]) === $publicKey) {
                $fields[1] = $newSecret;
                $lines[$i] = implode(',', $fields);
                $changed = true;
                break;
            }
        }
        if (!$changed) {
            return false;
        }
        return self::writeFileAtomic0600($path, implode("\n", $lines));
    }

    /**
     * POST /keys/self/rotate-secret with body {}, optionally with sudo headers.
     *
     * @return array [httpCode, decodedBody, rawBody, retryAfterSeconds|null]
     */
    private function rotatePost(string $publicKey, string $secretKey, ?string $otp = null, ?string $challenge = null): array {
        $path = '/keys/self/rotate-secret';
        $body = '{}';
        $timestamp = time();
        $headers = [
            'Authorization: Bearer ' . self::stripHeaderCtl($publicKey),
            'X-Timestamp: ' . $timestamp,
            'X-Signature: ' . $this->signRequest($secretKey, $timestamp, 'POST', $path, $body),
            'Content-Type: application/json',
        ];
        if ($otp !== null) {
            $headers[] = 'X-Sudo-OTP: ' . self::stripHeaderCtl($otp);
            $headers[] = 'X-Sudo-Challenge: ' . self::stripHeaderCtl($challenge ?? '');
        }
        $ch = curl_init();
        curl_setopt($ch, CURLOPT_URL, self::apiBase() . $path);
        curl_setopt($ch, CURLOPT_RETURNTRANSFER, true);
        curl_setopt($ch, CURLOPT_HTTPHEADER, $headers);
        curl_setopt($ch, CURLOPT_TIMEOUT, 120);
        curl_setopt($ch, CURLOPT_POST, true);
        curl_setopt($ch, CURLOPT_POSTFIELDS, $body);
        [$response, $httpCode, $error, $retryAfter] = self::curlExecCapture($ch);
        if ($response === false) {
            throw new ApiException("cURL error: {$error}");
        }
        $decoded = json_decode($response, true);
        return [$httpCode, is_array($decoded) ? $decoded : [], (string)$response, $retryAfter];
    }

    /**
     * Handle key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
     *
     * @param array $opts Global options
     */
    private function cliHandleKeyRotate(array $opts): void {
        [$pk, $sk] = $this->resolveCredentials(null, null);
        $dir = $this->getUnsandboxDir();
        $challengeFile = $dir . '/rotate-' . substr(hash('sha256', $pk), 0, 16) . '.challenge';

        if ($opts['otp'] !== null) {
            $challenge = self::readPrivateNoFollow($challengeFile);
            if ($challenge === null) {
                fwrite(STDERR, "Error: no rotation in progress; run: un key --rotate\n");
                exit(2);
            }
            [$status, $data, $rawBody, $retryAfter] = $this->rotatePost($pk, $sk, trim($opts['otp']), trim($challenge));
            // Keep the challenge on 400/401/403/429/5xx/transport failure so the
            // user can retry; only drop it on success or when it is gone (404/410).
            if (($status >= 200 && $status < 300) || $status === 404 || $status === 410) {
                @unlink($challengeFile);
            }
        } else {
            [$status, $data, $rawBody, $retryAfter] = $this->rotatePost($pk, $sk);
            if ($status === 428) {
                $challenge = (string)($data['challenge_id'] ?? '');
                if (stream_isatty(STDIN)) {
                    fwrite(STDERR, "One-time code emailed to the key owner.\n");
                    fwrite(STDERR, "Code: ");
                    $otp = trim((string)fgets(STDIN));
                    if ($otp === '') {
                        fwrite(STDERR, "Error: cancelled\n");
                        exit(1);
                    }
                    [$status, $data, $rawBody, $retryAfter] = $this->rotatePost($pk, $sk, $otp, $challenge);
                } else {
                    if (!is_dir($dir)) {
                        mkdir($dir, 0700, true);
                    }
                    @chmod($dir, 0700);
                    if (!self::writeFileAtomic0600($challengeFile, $challenge)) {
                        fwrite(STDERR, "Error: failed to write rotation challenge file\n");
                        exit(1);
                    }
                    echo "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n";
                    return;
                }
            }
        }

        if ($status !== 200) {
            if ($status === 403 && ($data['error'] ?? null) === 'email_required') {
                fwrite(STDERR, "Error: this key has no email; add one or use POST /keys/recover\n");
                exit(3);
            }
            if ($status === 401) {
                fwrite(STDERR, "Error: authentication failed\n");
                exit(3);
            }
            $message = $data['message'] ?? $data['error'] ?? "HTTP {$status}";
            fwrite(STDERR, "Error: {$message}\n");
            $rotateErr = ApiException::fromHttp($status, $rawBody, $retryAfter);
            if ($rotateErr->isCreditRequired() || $rotateErr->isRateLimited()) {
                foreach ($rotateErr->hintLines() as $line) {
                    fwrite(STDERR, $line . "\n");
                }
            }
            exit(4);
        }

        $newSecret = $data['secret'] ?? '';
        if ($newSecret === '') {
            fwrite(STDERR, "Error: API returned no secret\n");
            exit(4);
        }

        $csvPath = $this->credentialsCsvPath();
        if ($csvPath !== null && $this->rewriteAccountsCsv($csvPath, $pk, $newSecret)) {
            echo "Secret rotated. Updated {$csvPath} (public key {$pk}).\n";
        } else {
            echo "New secret (shown once, store it now): {$newSecret}\n";
            echo "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n";
        }
    }

    /**
     * Handle languages command.
     *
     * @param array $args Command arguments
     * @param array $opts Global options
     */
    private function cliHandleLanguages(array $args, array $opts): void {
        // Check for --json flag
        $jsonOutput = in_array('--json', $args);

        $languages = $this->getLanguages();

        if ($jsonOutput) {
            // Output as JSON array
            echo json_encode($languages) . "\n";
        } else {
            // Output one language per line (pipe-friendly)
            foreach ($languages as $lang) {
                echo $lang . "\n";
            }
        }
    }

    /**
     * Print list of resources in tabular format.
     *
     * @param array $items Items to print
     * @param string $type Resource type (session, service, snapshot)
     */
    private function cliPrintList(array $items, string $type): void {
        if (empty($items)) {
            echo "No {$type}s found.\n";
            return;
        }

        // Print header
        printf("%-40s  %-20s  %-12s  %s\n", 'ID', 'NAME', 'STATUS', 'CREATED');
        echo str_repeat('-', 90) . "\n";

        foreach ($items as $item) {
            $id = $item["{$type}_id"] ?? $item['id'] ?? 'N/A';
            $name = $item['name'] ?? 'N/A';
            $status = $item['status'] ?? 'N/A';
            $created = $item['created_at'] ?? $item['created'] ?? 'N/A';

            printf("%-40s  %-20s  %-12s  %s\n", $id, $name, $status, $created);
        }
    }

    /**
     * Print session information.
     *
     * @param array $session Session data
     */
    private function cliPrintSessionInfo(array $session): void {
        echo "Session ID: " . ($session['session_id'] ?? $session['id'] ?? 'N/A') . "\n";
        if (isset($session['container_name'])) {
            echo "Container: " . $session['container_name'] . "\n";
        }
        if (isset($session['status'])) {
            echo "Status: " . $session['status'] . "\n";
        }
        if (isset($session['shell'])) {
            echo "Shell: " . $session['shell'] . "\n";
        }
        if (isset($session['network_mode'])) {
            echo "Network: " . $session['network_mode'] . "\n";
        }
        if (isset($session['websocket_url'])) {
            echo "WebSocket URL: " . $session['websocket_url'] . "\n";
        }
    }

    /**
     * Print service information.
     *
     * @param array $service Service data
     */
    private function cliPrintServiceInfo(array $service): void {
        echo "Service ID: " . ($service['service_id'] ?? $service['id'] ?? 'N/A') . "\n";
        if (isset($service['name'])) {
            echo "Name: " . $service['name'] . "\n";
        }
        if (isset($service['status'])) {
            echo "Status: " . $service['status'] . "\n";
        }
        if (isset($service['ports'])) {
            echo "Ports: " . (is_array($service['ports']) ? implode(', ', $service['ports']) : $service['ports']) . "\n";
        }
        if (isset($service['url'])) {
            echo "URL: " . $service['url'] . "\n";
        }
        if (isset($service['network_mode'])) {
            echo "Network: " . $service['network_mode'] . "\n";
        }
    }

    /**
     * Print service cron state.
     *
     * @param array $result Cron API response
     * @param string $serviceId Service ID
     */
    private function cliPrintCronState(array $result, string $serviceId): void {
        $c = (isset($result['cron']) && is_array($result['cron'])) ? $result['cron'] : $result;
        echo "Cron for {$serviceId}\n";
        if (array_key_exists('paused', $c)) {
            $paused = !empty($c['paused']);
            $why = $c['pause_reason'] ?? $c['paused_reason'] ?? '';
            if ($paused && is_string($why) && $why !== '') {
                echo "  Paused: yes ({$why})\n";
            } else {
                echo "  Paused: " . ($paused ? 'yes' : 'no') . "\n";
            }
        }
        if (array_key_exists('unattended_runs', $c) || array_key_exists('max_unattended', $c)) {
            $runs = $c['unattended_runs'] ?? 0;
            $max = $c['max_unattended'] ?? 'N/A';
            echo "  Unattended runs: {$runs}/{$max}\n";
        }
        $next = $c['next_run_at'] ?? $c['next_run'] ?? 'N/A';
        echo "  Next run: " . ($next !== null && $next !== '' ? $next : 'N/A') . "\n";
        $entries = $c['entries'] ?? [];
        if (is_array($entries) && count($entries) > 0) {
            echo "  Entries:\n";
            foreach ($entries as $e) {
                if (!is_array($e)) continue;
                $sched = $e['schedule'] ?? '?';
                $cmd = $e['command'] ?? '';
                $enext = $e['next_run_at'] ?? null;
                printf("    %-16s %s%s\n", $sched, $cmd, ($enext ? "   (next {$enext})" : ''));
            }
        } else {
            echo "  Entries: none\n";
        }
    }

    /**
     * Print snapshot information.
     *
     * @param array $snapshot Snapshot data
     */
    private function cliPrintSnapshotInfo(array $snapshot): void {
        echo "Snapshot ID: " . ($snapshot['snapshot_id'] ?? $snapshot['id'] ?? 'N/A') . "\n";
        if (isset($snapshot['name'])) {
            echo "Name: " . $snapshot['name'] . "\n";
        }
        if (isset($snapshot['type'])) {
            echo "Type: " . $snapshot['type'] . "\n";
        }
        if (isset($snapshot['status'])) {
            echo "Status: " . $snapshot['status'] . "\n";
        }
        if (isset($snapshot['size'])) {
            echo "Size: " . $snapshot['size'] . "\n";
        }
        if (isset($snapshot['locked'])) {
            echo "Locked: " . ($snapshot['locked'] ? 'yes' : 'no') . "\n";
        }
        if (isset($snapshot['created_at'])) {
            echo "Created: " . $snapshot['created_at'] . "\n";
        }
    }

    /**
     * Print error message to stderr.
     *
     * @param string $message Error message
     */
    private function cliError(string $message): void {
        fwrite(STDERR, "Error: {$message}\n");
    }

    /**
     * Show CLI help.
     */
    private function cliShowHelp(): void {
        $help = <<<HELP
Unsandbox PHP CLI

USAGE:
    php un.php [options] <source_file>
    php un.php -s <language> '<code>'
    php un.php session [options]
    php un.php service [options]
    php un.php snapshot [options]
    php un.php image [options]
    php un.php key
    php un.php key --buy-credit            Buy credit in browser
    php un.php key --rotate [--otp CODE]   Rotate key secret (sudo OTP)
    php un.php paas logs [options]         Platform logs (partner keys; -h for options)
    php un.php languages [--json]

GLOBAL OPTIONS:
    -s, --shell LANG        Language for inline code execution
    -e, --env KEY=VAL       Set environment variable (can be repeated)
    -f, --file FILE         Add input file to /tmp/ (can be repeated)
    -F, --file-path FILE    Add input file preserving path (can be repeated)
    -a, --artifacts         Return compiled artifacts
    -o, --output DIR        Output directory for artifacts
    -p, --public-key KEY    API public key
    -k, --secret-key KEY    API secret key
    -n, --network MODE      Network mode: zerotrust (default) or semitrusted
    --os OS                 Target OS: linux (default) or freebsd (execute, session, service)
    -v, --vcpu N            vCPU count (1-8)
    -y, --yes               Skip confirmation prompts
    -h, --help              Show this help

COMMANDS:
    <file>                  Execute code file (default command)
    session                 Manage interactive sessions
    service                 Manage persistent services
    snapshot                Manage snapshots
    image                   Manage images
    key                     Validate API key
    languages [--json]      List available languages

SESSION OPTIONS:
    --list, -l              List active sessions
    --attach ID             Reconnect to session
    --kill ID               Terminate session
    --freeze ID             Pause session
    --unfreeze ID           Resume session
    --boost ID              Boost session resources
    --unboost ID            Remove session boost
    --snapshot ID           Create session snapshot
    --snapshot-name NAME    Name for snapshot
    --hot                   Hot snapshot (no freeze)
    --tmux                  Use tmux for persistence
    --screen                Use screen for persistence
    --shell SHELL           Shell/REPL to use

SERVICE OPTIONS:
    --list, -l              List all services
    --name NAME             Create service with name
    --ports PORTS           Ports to expose (comma-separated)
    --domains DOMAINS       Custom domains (comma-separated)
    --type TYPE             Service type (minecraft, tcp, udp)
    --bootstrap CMD         Bootstrap command
    --bootstrap-file FILE   Bootstrap from file
    --env-file FILE         Load environment from file
    --info ID               Get service details
    --logs ID               Get all service logs
    --tail ID               Get last 9000 lines of logs
    --freeze ID             Pause service
    --unfreeze ID           Resume service
    --destroy ID            Delete service (requires -y)
    --lock ID               Prevent service deletion
    --unlock ID             Allow service deletion
    --add-domain ID         Add custom domains (requires --domains)
    --remove-domain ID      Remove custom domains (requires --domains)
    --set-domains ID        Replace all custom domains (requires --domains)
    --auto-unfreeze ID      Enable auto-unfreeze on HTTP request
    --no-auto-unfreeze ID   Disable auto-unfreeze
    --show-freeze-page ID   Show freeze page when frozen (default)
    --no-show-freeze-page ID
                            Return JSON error when frozen
    --resize ID             Resize service (with --vcpu)
    --fork ID               Fork service into a new service
    --no-start              Create fork without starting it (with --fork)
    --cron ID               Show cron schedule and entries
    --cron-set ID "SCHEDULE" "COMMAND"
                            Replace cron entries with one schedule + command
    --cron-sync ID          Sync cron entries from /etc/crontabs/root
    --cron-clear ID         Remove all cron entries
    --max-unattended N      Max unattended runs 1-100 (--cron-set/--cron-sync)
    --json                  Output raw JSON (with --fork/--cron*)
    --redeploy ID           Re-run bootstrap (supports -f/-F for input files)
    --execute ID 'cmd'      Execute command in service
    --dump-bootstrap ID [FILE]
                            Dump bootstrap script from service
    --dump-file FILE        Output file for --dump-bootstrap
    --snapshot ID           Create service snapshot

SERVICE ENV SUBCOMMAND:
    service env status ID   Show vault status
    service env set ID      Set vault (stdin or --env-file)
    service env export ID   Export vault to stdout
    service env delete ID   Delete vault (requires -y)

SNAPSHOT OPTIONS:
    --list, -l              List all snapshots
    --info ID               Get snapshot details
    --restore ID            Restore snapshot
    --delete ID             Delete snapshot (requires -y)
    --lock ID               Prevent snapshot deletion
    --unlock ID             Allow snapshot deletion
    --clone ID              Clone snapshot
    --type TYPE             Clone type: session or service
    --name NAME             Name for cloned resource
    --shell SHELL           Shell for cloned session
    --ports PORTS           Ports for cloned service

IMAGE OPTIONS:
    --list, -l              List all accessible images
    --owned                 List images owned by this key
    --shared                List images shared with this key
    --public                List public images
    --info ID               Get image details
    --publish ID --source-type TYPE [--name N] [--description D]
                            Publish image from service or snapshot
    --delete ID             Delete image (requires -y)
    --lock ID               Prevent image deletion
    --unlock ID             Allow image deletion
    --visibility ID MODE    Set visibility (private, unlisted, public)
    --grant ID KEY          Grant image access to another API key
    --revoke ID KEY         Revoke image access from an API key
    --trusted ID            List API keys with access to the image
    --transfer ID KEY       Transfer image ownership to another API key
    --spawn ID --name N [--ports P]
                            Spawn service from image
    --clone ID [--name N] [--description D]
                            Clone image

EXAMPLES:
    php un.php script.py
    php un.php -s bash 'echo hello'
    php un.php -n semitrusted crawler.py
    php un.php session --shell python3 --tmux
    php un.php session --list
    php un.php service --name myapp --ports 80 --bootstrap 'python -m http.server 80'
    php un.php service --execute <id> 'ls -la'
    php un.php snapshot --list
    php un.php image --owned
    php un.php image --grant <id> unsb-pk-xxxx-xxxx-xxxx-xxxx
    php un.php key

HELP;
        echo $help;
    }
}

// CLI entry point
if (php_sapi_name() === 'cli' && basename(__FILE__) === basename($argv[0])) {
    $client = new Unsandbox();
    $client->cliMain($argv);
}
