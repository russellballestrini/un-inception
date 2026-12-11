// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// unsandbox.com Rust SDK (Synchronous)
//
// Library Usage:
//     use un::{Credentials, execute_code, resolve_credentials};
//
//     // Resolve credentials (4-tier priority)
//     let creds = resolve_credentials(None, None, None)?;
//
//     // Execute code synchronously
//     let result = execute_code("python", r#"print("hello")"#, &creds)?;
//     println!("Output: {}", result.output);
//
//     // Execute asynchronously
//     let job_id = execute_async("javascript", r#"console.log("hello")"#, &creds)?;
//
//     // Wait for job completion
//     let result = wait_for_job(&job_id, &creds, None)?;
//
//     // List all jobs
//     let jobs = list_jobs(&creds)?;
//
//     // Get supported languages (cached 1 hour)
//     let languages = get_languages(&creds)?;
//
//     // Detect language from filename
//     let lang = detect_language("script.py");  // Some("python")
//
//     // Snapshot operations
//     let snapshot = session_snapshot(&session_id, &creds, Some("my_snapshot"), false)?;
//     let snapshots = list_snapshots(&creds)?;
//     let result = restore_snapshot(&snapshot_id, &creds)?;
//     delete_snapshot(&snapshot_id, &creds)?;
//
// Authentication Priority (4-tier):
//     1. Function arguments (public_key, secret_key)
//     2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
//     3. Config file (~/.unsandbox/accounts.csv, line 0 by default)
//     4. Local directory (./accounts.csv, line 0 by default)
//
//     Format: public_key,secret_key (one per line)
//     Account selection: UNSANDBOX_ACCOUNT=N env var (0-based index)
//
// Request Authentication (HMAC-SHA256):
//     Authorization: Bearer <public_key>                  (identifies account)
//     X-Timestamp: <unix_seconds>                         (replay prevention)
//     X-Signature: HMAC-SHA256(secret_key, msg)           (proves secret + body integrity)
//
//     Message format: "timestamp:METHOD:path:body"
//     - timestamp: seconds since epoch
//     - METHOD: GET, POST, DELETE, etc. (uppercase)
//     - path: e.g., "/execute", "/jobs/123"
//     - body: JSON payload (empty string for GET/DELETE)
//
// Languages Cache:
//     - Cached in ~/.unsandbox/languages.json
//     - TTL: 1 hour
//     - Updated on successful API calls

use base64::Engine;
use hmac::{Hmac, Mac};
use reqwest::blocking::Client;
use serde::{Deserialize, Serialize};
use sha2::Sha256;
use std::collections::HashMap;
use std::env;
use std::fs;
use std::io::{self, BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::thread;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

/// API base URL: UNSANDBOX_API_URL, default https://api.unsandbox.com, trailing slash stripped
fn api_base() -> String {
    env::var("UNSANDBOX_API_URL")
        .ok()
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| "https://api.unsandbox.com".to_string())
        .trim_end_matches('/')
        .to_string()
}

/// Portal base URL: UNSANDBOX_PORTAL_URL, default https://unsandbox.com, trailing slash stripped.
/// Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
fn portal_base() -> String {
    env::var("UNSANDBOX_PORTAL_URL")
        .ok()
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| "https://unsandbox.com".to_string())
        .trim_end_matches('/')
        .to_string()
}

/// Languages cache TTL in seconds (1 hour)
const LANGUAGES_CACHE_TTL: u64 = 3600;

/// Polling delays in milliseconds for exponential backoff
const POLL_DELAYS_MS: &[u64] = &[300, 450, 700, 900, 650, 1600, 2000];

/// Default timeout for wait_for_job in seconds
const DEFAULT_TIMEOUT_SECS: u64 = 300;

type HmacSha256 = Hmac<Sha256>;

// =============================================================================
// Error Types
// =============================================================================

/// Error type for unsandbox SDK operations
#[derive(Debug, thiserror::Error)]
pub enum UnsandboxError {
    /// No credentials found in any of the 4 tiers
    #[error("No credentials found. Please provide via:\n  1. Function arguments (public_key, secret_key)\n  2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)\n  3. ~/.unsandbox/accounts.csv\n  4. ./accounts.csv")]
    NoCredentials,

    /// HTTP request failed
    #[error("HTTP request failed: {0}")]
    HttpError(#[from] reqwest::Error),

    /// API returned an error response.
    ///
    /// `message` is our API's human-readable `message` (fallback `error`, then
    /// raw body / HTTP status text). `body` keeps our raw response body.
    /// `upgrade_url` is set when our API offers a credit top-up link
    /// (`buy_credit_url`, `fund.card_url`, `topup_url`); `retry_after` holds
    /// seconds from a `Retry-After` header or `retry_after_s` body field.
    #[error("{}", format_api_error(.status, .message, .upgrade_url, .retry_after))]
    ApiError {
        status: u16,
        message: String,
        body: String,
        upgrade_url: Option<String>,
        retry_after: Option<u64>,
    },

    /// JSON serialization/deserialization failed
    #[error("JSON error: {0}")]
    JsonError(#[from] serde_json::Error),

    /// I/O error (file operations)
    #[error("I/O error: {0}")]
    IoError(#[from] std::io::Error),

    /// Job timed out while waiting
    #[error("Job timed out after {0} seconds")]
    Timeout(u64),

    /// Missing expected field in response
    #[error("Missing field in response: {0}")]
    MissingField(String),

    /// Invalid target OS (expected "linux" or "freebsd")
    #[error("invalid os '{0}' (expected linux or freebsd)")]
    InvalidOs(String),

    /// Invalid resource identifier or path segment
    #[error("Invalid {label}: {value:?}")]
    InvalidInput { label: &'static str, value: String },
}

/// Result type for unsandbox SDK operations
pub type Result<T> = std::result::Result<T, UnsandboxError>;

impl UnsandboxError {
    /// HTTP status for API errors, None otherwise.
    pub fn status(&self) -> Option<u16> {
        match self {
            UnsandboxError::ApiError { status, .. } => Some(*status),
            _ => None,
        }
    }

    /// Credit top-up URL offered by our API (402 / credit-related 403 / 429).
    pub fn upgrade_url(&self) -> Option<&str> {
        match self {
            UnsandboxError::ApiError { upgrade_url, .. } => upgrade_url.as_deref(),
            _ => None,
        }
    }

    /// Seconds our API asked us to wait before retrying (mainly 429).
    pub fn retry_after(&self) -> Option<u64> {
        match self {
            UnsandboxError::ApiError { retry_after, .. } => *retry_after,
            _ => None,
        }
    }

    /// True for 402, or a 403 that signals missing credit / payment.
    pub fn is_payment_required(&self) -> bool {
        match self {
            UnsandboxError::ApiError { status: 402, .. } => true,
            UnsandboxError::ApiError { status: 403, body, upgrade_url, .. } => {
                upgrade_url.is_some() || body_mentions_credit(body)
            }
            _ => false,
        }
    }
}

/// Render an API error with optional top-up / retry hint lines.
fn format_api_error(status: &u16, message: &str, upgrade_url: &Option<String>, retry_after: &Option<u64>) -> String {
    let (status, retry_after) = (*status, *retry_after);
    let mut out = format!("API error (HTTP {}): {}", status, message);
    if let Some(url) = upgrade_url {
        out.push_str(&format!("\nTop up credit: {}", url));
    }
    if status == 429 {
        if let Some(secs) = retry_after {
            out.push_str(&format!("\nRetry after {}s", secs));
        }
    }
    out
}

/// Does an error body's `error` / `code` / `message` mention credit or payment?
fn body_mentions_credit(body: &str) -> bool {
    let Ok(v) = serde_json::from_str::<serde_json::Value>(body) else { return false };
    ["error", "code", "message"].iter().any(|k| {
        v.get(*k).and_then(|x| x.as_str()).map_or(false, |t| {
            let t = t.to_lowercase();
            t.contains("credit") || t.contains("payment") || t.contains("insufficient")
        })
    })
}

/// Parse a `Retry-After` header given in seconds.
fn retry_after_header(headers: &reqwest::header::HeaderMap) -> Option<u64> {
    headers
        .get(reqwest::header::RETRY_AFTER)?
        .to_str()
        .ok()?
        .trim()
        .parse::<u64>()
        .ok()
}

/// Build an ApiError from status, raw body, and optional Retry-After header.
fn api_error(status: u16, body: String, retry_after_hdr: Option<u64>) -> UnsandboxError {
    let json = serde_json::from_str::<serde_json::Value>(&body).ok();
    let field = |v: &serde_json::Value, k: &str| -> Option<String> {
        v.get(k).and_then(|x| x.as_str()).filter(|x| !x.is_empty()).map(String::from)
    };
    let message = json
        .as_ref()
        .and_then(|v| field(v, "message").or_else(|| field(v, "error")))
        .unwrap_or_else(|| {
            let t = body.trim();
            if t.is_empty() || json.is_some() {
                reqwest::StatusCode::from_u16(status)
                    .ok()
                    .and_then(|c| c.canonical_reason())
                    .unwrap_or("request failed")
                    .to_string()
            } else {
                t.to_string()
            }
        });
    let upgrade_url = json.as_ref().and_then(|v| {
        field(v, "buy_credit_url")
            .or_else(|| v.get("fund").and_then(|f| field(f, "card_url")))
            .or_else(|| field(v, "topup_url"))
    });
    let retry_after = retry_after_hdr.or_else(|| {
        json.as_ref().and_then(|v| {
            let r = v.get("retry_after_s").or_else(|| v.get("retry_after"))?;
            r.as_u64()
                .or_else(|| r.as_f64().filter(|f| *f >= 0.0).map(|f| f.ceil() as u64))
                .or_else(|| r.as_str().and_then(|t| t.trim().parse().ok()))
        })
    });
    UnsandboxError::ApiError { status, message, body, upgrade_url, retry_after }
}

/// Max consecutive 429 responses tolerated by polling loops before giving up.
const MAX_RATE_LIMIT_RETRIES: u32 = 10;

/// Seconds to wait after a 429: Retry-After / retry_after_s, else
/// exponential backoff from 2s; always capped at 60s.
fn rate_limit_delay(err: &UnsandboxError, attempt: u32) -> u64 {
    let backoff = 2u64.saturating_mul(1u64 << attempt.min(5));
    err.retry_after().unwrap_or(backoff).clamp(1, 60)
}

// =============================================================================
// Credentials
// =============================================================================

/// API credentials for authentication
#[derive(Clone, Serialize, Deserialize)]
pub struct Credentials {
    /// Public key (unsb-pk-xxxx-xxxx-xxxx-xxxx) - used as Bearer token
    pub public_key: String,
    /// Secret key (unsb-sk-xxxxx-xxxxx-xxxxx-xxxxx) - used for HMAC signing, never transmitted
    pub secret_key: String,
}

impl std::fmt::Debug for Credentials {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Credentials")
            .field("public_key", &self.public_key)
            .field("secret_key", &"[REDACTED]")
            .finish()
    }
}

impl Credentials {
    /// Create new credentials from public and secret keys
    pub fn new(public_key: impl Into<String>, secret_key: impl Into<String>) -> Self {
        Self {
            public_key: public_key.into(),
            secret_key: secret_key.into(),
        }
    }
}

// =============================================================================
// Response Types
// =============================================================================

/// Result of code execution
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExecuteResult {
    /// Job ID
    pub job_id: String,
    /// Execution status: "completed", "failed", "timeout", "cancelled"
    pub status: String,
    /// Combined stdout/stderr output
    #[serde(default)]
    pub output: String,
    /// Exit code (0 = success)
    #[serde(default)]
    pub exit_code: i32,
    /// Execution time in milliseconds
    #[serde(default)]
    pub execution_time_ms: u64,
}

/// Job status from /jobs/{id} endpoint
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct JobStatus {
    /// Job ID
    pub job_id: String,
    /// Current status: "pending", "running", "completed", "failed", "timeout", "cancelled"
    pub status: String,
    /// Language used
    #[serde(default)]
    pub language: String,
    /// Combined output (available when completed)
    #[serde(default)]
    pub output: String,
    /// Standard output (available when completed)
    #[serde(default, deserialize_with = "null_default")]
    pub stdout: String,
    /// Standard error (available when completed)
    #[serde(default, deserialize_with = "null_default")]
    pub stderr: String,
    /// Exit code (available when completed)
    #[serde(default)]
    pub exit_code: i32,
    /// Execution time in milliseconds
    #[serde(default, alias = "total_time_ms")]
    pub execution_time_ms: u64,
    /// Created timestamp
    #[serde(default)]
    pub created_at: String,
    /// Run payload some endpoints nest under `result` instead of top-level
    #[serde(default, deserialize_with = "lenient_job_result")]
    pub result: Option<JobResultPayload>,
}

/// Nested `result` object of a job response (`output`, `stdout`, `stderr`,
/// `exit_code`, `execution_time_ms` / `total_time_ms`). Every field tolerates
/// being missing or `null`.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct JobResultPayload {
    /// Combined output
    #[serde(default, deserialize_with = "null_default")]
    pub output: String,
    /// Standard output
    #[serde(default, deserialize_with = "null_default")]
    pub stdout: String,
    /// Standard error
    #[serde(default, deserialize_with = "null_default")]
    pub stderr: String,
    /// Exit code
    #[serde(default, deserialize_with = "null_default")]
    pub exit_code: i32,
    /// Execution time in milliseconds
    #[serde(default, alias = "total_time_ms", deserialize_with = "null_default")]
    pub execution_time_ms: u64,
}

/// Deserialize a job's nested `result`: an object becomes
/// `Some(JobResultPayload)`; `null`, a missing field, any other JSON type, or
/// an object whose fields have unexpected types becomes `None` instead of
/// failing the whole job response.
fn lenient_job_result<'de, D>(
    deserializer: D,
) -> std::result::Result<Option<JobResultPayload>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let value = Option::<serde_json::Value>::deserialize(deserializer)?;
    Ok(match value {
        Some(v @ serde_json::Value::Object(_)) => serde_json::from_value(v).ok(),
        _ => None,
    })
}

impl JobStatus {
    /// Coalesce top-level fields with our nested `result` payload into an
    /// [`ExecuteResult`] (same output rules as a direct `/execute` answer).
    fn into_execute_result(self) -> ExecuteResult {
        let inner = self.result.unwrap_or_default();
        let pick = |top: String, nested: String| if top.is_empty() { nested } else { top };
        let stdout = pick(self.stdout, inner.stdout);
        let stderr = pick(self.stderr, inner.stderr);
        let output = if !self.output.is_empty() {
            self.output
        } else if !inner.output.is_empty() {
            inner.output
        } else {
            format!("{}{}", stdout, stderr)
        };
        let exit_code = if self.exit_code != 0 { self.exit_code } else { inner.exit_code };
        let execution_time_ms = if self.execution_time_ms != 0 {
            self.execution_time_ms
        } else {
            inner.execution_time_ms
        };
        ExecuteResult {
            job_id: self.job_id,
            status: self.status,
            output,
            exit_code,
            execution_time_ms,
        }
    }
}

/// Job summary from /jobs list endpoint
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Job {
    /// Job ID
    pub job_id: String,
    /// Current status
    pub status: String,
    /// Language used
    #[serde(default)]
    pub language: String,
    /// Created timestamp
    #[serde(default)]
    pub created_at: String,
}

/// Deserialize a field that our API may send as `null` into its default value.
fn null_default<'de, D, T>(deserializer: D) -> std::result::Result<T, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Default + Deserialize<'de>,
{
    Ok(Option::<T>::deserialize(deserializer)?.unwrap_or_default())
}

/// Deserialize a timestamp our API may send as a string, an integer (UNIX
/// seconds), or `null` into a `String` (`null` / missing -> empty string).
fn string_or_int<'de, D>(deserializer: D) -> std::result::Result<String, D::Error>
where
    D: serde::Deserializer<'de>,
{
    match Option::<serde_json::Value>::deserialize(deserializer)? {
        None | Some(serde_json::Value::Null) => Ok(String::new()),
        Some(serde_json::Value::String(s)) => Ok(s),
        Some(serde_json::Value::Number(n)) => Ok(n.to_string()),
        Some(other) => Err(serde::de::Error::custom(format!(
            "expected string or integer timestamp, got {}",
            other
        ))),
    }
}

/// Deserialize an optional timestamp our API may send as a string, an integer
/// (UNIX seconds), or `null` into an `Option<String>`.
#[allow(dead_code)]
fn string_or_int_opt<'de, D>(deserializer: D) -> std::result::Result<Option<String>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let s = string_or_int(deserializer)?;
    Ok(if s.is_empty() { None } else { Some(s) })
}

/// Unwrap an optional `{"<key>": {...}}` response envelope, trying each key in
/// order; falls back to the response itself when no key holds an object.
fn unwrap_envelope(mut v: serde_json::Value, keys: &[&str]) -> serde_json::Value {
    for key in keys {
        if matches!(v.get(*key), Some(inner) if inner.is_object()) {
            return v[*key].take();
        }
    }
    v
}

/// Parse a snapshot response. `POST /snapshots/:id/lock|unlock` return only
/// `{"success", "locked"}`, so the ID falls back to the requested `snapshot_id`.
fn parse_snapshot_response(v: serde_json::Value, snapshot_id: &str) -> Result<Snapshot> {
    let mut snapshot: Snapshot = serde_json::from_value(unwrap_envelope(v, &["snapshot"]))?;
    if snapshot.snapshot_id.is_empty() {
        snapshot.snapshot_id = snapshot_id.to_string();
    }
    Ok(snapshot)
}

/// Parse a session response. freeze/unfreeze/boost/unboost wrap the session
/// as `{"success": true, "session": {...}}` (or `"service"` for service-backed
/// sessions); the ID falls back to the requested `session_id`.
fn parse_session_response(v: serde_json::Value, session_id: &str) -> Result<Session> {
    let mut session: Session =
        serde_json::from_value(unwrap_envelope(v, &["session", "service"]))?;
    if session.session_id.is_empty() {
        session.session_id = session_id.to_string();
    }
    Ok(session)
}

/// Parse a service response. lock/unlock return only `{"success", "locked"}`
/// and some routes wrap as `{"service": {...}}`; the ID falls back to the
/// requested `service_id`.
fn parse_service_response(v: serde_json::Value, service_id: &str) -> Result<Service> {
    let mut service: Service = serde_json::from_value(unwrap_envelope(v, &["service"]))?;
    if service.service_id.is_empty() {
        service.service_id = service_id.to_string();
    }
    Ok(service)
}

/// Parse an image response. lock/unlock/visibility/grant/revoke/transfer return
/// `{"success": true, "message": "...", "image": {...}}`; `image_id` falls back
/// to `id` when only that is populated.
fn parse_image_response(v: serde_json::Value) -> Result<LxdImage> {
    let mut image: LxdImage = serde_json::from_value(unwrap_envelope(v, &["image"]))?;
    if image.image_id.is_empty() && !image.id.is_empty() {
        image.image_id = image.id.clone();
    }
    Ok(image)
}

/// Snapshot information
///
/// Every field defaults (and tolerates `null`): `GET /snapshots/:id` uses `id`,
/// `POST /snapshots/:id/clone` returns the new `service_id` / `session_id`, and
/// `POST /snapshots/:id/lock|unlock` returns only `{"success", "locked"}`.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Snapshot {
    /// Snapshot ID (or, for clone responses, the new service/session ID)
    #[serde(
        default,
        alias = "id",
        alias = "service_id",
        alias = "session_id",
        deserialize_with = "null_default"
    )]
    pub snapshot_id: String,
    /// Snapshot name
    #[serde(default, deserialize_with = "null_default")]
    pub name: String,
    /// Source type: "session" or "service"
    #[serde(default, deserialize_with = "null_default")]
    pub source_type: String,
    /// Source ID (session_id or service_id)
    #[serde(default, deserialize_with = "null_default")]
    pub source_id: String,
    /// Whether this is a hot (ephemeral) snapshot
    #[serde(default, deserialize_with = "null_default")]
    pub hot: bool,
    /// Whether the snapshot is locked (cannot be deleted)
    #[serde(default, deserialize_with = "null_default")]
    pub locked: bool,
    /// Created timestamp (API may send UNIX seconds or a string)
    #[serde(default, deserialize_with = "string_or_int")]
    pub created_at: String,
    /// Size in bytes
    #[serde(default, deserialize_with = "null_default")]
    pub size_bytes: u64,
}

/// Result of restoring a snapshot
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RestoreResult {
    /// New session or service ID
    #[serde(default, alias = "service_id", alias = "session_id", deserialize_with = "null_default")]
    pub id: String,
    /// Type: "session" or "service"
    #[serde(default, rename = "type", deserialize_with = "null_default")]
    pub restore_type: String,
    /// Status message
    #[serde(default, deserialize_with = "null_default")]
    pub message: String,
}

/// Session information
///
/// Our API sends `id` (not `session_id`) and UNIX-second integer timestamps;
/// every field defaults and tolerates `null`.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Session {
    /// Session ID
    #[serde(default, alias = "id", deserialize_with = "null_default")]
    pub session_id: String,
    /// Container name (e.g., "unsb-vm-abc123")
    #[serde(default, deserialize_with = "null_default")]
    pub container_name: String,
    /// Session status: "running", "frozen", "stopped"
    #[serde(default, alias = "state", deserialize_with = "null_default")]
    pub status: String,
    /// Network mode: "zerotrust" or "semitrusted"
    #[serde(default, deserialize_with = "null_default")]
    pub network_mode: String,
    /// Shell type (e.g., "bash", "python3")
    #[serde(default, deserialize_with = "null_default")]
    pub shell: String,
    /// Number of vCPUs
    #[serde(default, deserialize_with = "null_default")]
    pub vcpu: u32,
    /// Memory in MB
    #[serde(default, deserialize_with = "null_default")]
    pub memory_mb: u32,
    /// Whether the session is boosted
    #[serde(default, deserialize_with = "null_default")]
    pub boosted: bool,
    /// Created timestamp (API sends UNIX seconds; kept as a string)
    #[serde(default, deserialize_with = "string_or_int")]
    pub created_at: String,
    /// Last activity timestamp (API sends UNIX seconds; kept as a string)
    #[serde(default, deserialize_with = "string_or_int")]
    pub last_activity: String,
}

/// Service information
///
/// Our API sends `id` (not `service_id`), `state` (not `status`) and UNIX-second
/// integer timestamps; every field defaults and tolerates `null`.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Service {
    /// Service ID
    #[serde(default, alias = "id", deserialize_with = "null_default")]
    pub service_id: String,
    /// Service name
    #[serde(default, deserialize_with = "null_default")]
    pub name: String,
    /// Container name
    #[serde(default, deserialize_with = "null_default")]
    pub container_name: String,
    /// Service status: "running", "frozen", "stopped", "locked"
    #[serde(default, alias = "state", deserialize_with = "null_default")]
    pub status: String,
    /// Exposed ports
    #[serde(default, deserialize_with = "null_default")]
    pub ports: Vec<u16>,
    /// Custom domains
    #[serde(default, alias = "custom_domains", deserialize_with = "null_default")]
    pub domains: Vec<String>,
    /// Network mode
    #[serde(default, deserialize_with = "null_default")]
    pub network_mode: String,
    /// Number of vCPUs
    #[serde(default, deserialize_with = "null_default")]
    pub vcpu: u32,
    /// Memory in MB
    #[serde(default, deserialize_with = "null_default")]
    pub memory_mb: u32,
    /// Whether the service is locked (cannot be modified)
    #[serde(default, deserialize_with = "null_default")]
    pub locked: bool,
    /// Whether the service automatically unfreezes on incoming HTTP requests
    #[serde(default, deserialize_with = "null_default")]
    pub unfreeze_on_demand: bool,
    /// Public URL for the service
    #[serde(default, deserialize_with = "null_default")]
    pub url: String,
    /// Created timestamp (API sends UNIX seconds; kept as a string)
    #[serde(default, deserialize_with = "string_or_int")]
    pub created_at: String,
    /// Last activity timestamp (API sends UNIX seconds; kept as a string)
    #[serde(default, deserialize_with = "string_or_int")]
    pub last_activity: String,
}

/// Result of shell command execution in a session
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ShellResult {
    /// Command output (stdout + stderr)
    #[serde(default, alias = "stdout")]
    pub output: String,
    /// Exit code
    #[serde(default)]
    pub exit_code: i32,
}

/// Result of validating API keys
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct KeysValid {
    /// Whether the keys are valid
    pub valid: bool,
    /// Account ID associated with the keys
    #[serde(default)]
    pub account_id: String,
    /// Account email (if available)
    #[serde(default)]
    pub email: String,
    /// Account plan/tier
    #[serde(default)]
    pub plan: String,
    /// Error message if invalid
    #[serde(default)]
    pub error: String,
    /// Key status ("active" when valid)
    #[serde(default)]
    pub status: Option<String>,
    /// Key tier (deprecated, ticket #155: read `billing`)
    #[serde(default)]
    pub tier: Option<i64>,
    /// Billing: "free", "credit" (prepaid credit) or "demo"
    #[serde(default)]
    pub billing: Option<String>,
    /// Slots this key may run at once (slot = 1 vCPU + 2 GiB)
    #[serde(default)]
    pub concurrency: Option<i64>,
    /// Credit balance in USD, 2 decimals (credit keys, when the API sends it)
    #[serde(default)]
    pub credit_balance_usd: Option<String>,
    /// Expiry, milliseconds since the Unix epoch
    #[serde(default)]
    pub valid_through: Option<i64>,
}

/// Options for creating a session
#[derive(Debug, Clone, Default)]
pub struct SessionCreateOptions {
    /// Network mode: "zerotrust" (default) or "semitrusted"
    pub network_mode: Option<String>,
    /// Shell to use (e.g., "bash", "python3")
    pub shell: Option<String>,
    /// Number of vCPUs (default: 1)
    pub vcpu: Option<u32>,
    /// Whether to use tmux multiplexer
    pub tmux: Option<bool>,
    /// Whether to use screen multiplexer
    pub screen: Option<bool>,
    /// Whether to enable audit logging
    pub audit: Option<bool>,
    /// Input files to upload (filename + base64-encoded content)
    pub input_files: Option<Vec<InputFile>>,
    /// Target OS: "linux" (API default) or "freebsd"
    pub os: Option<String>,
}

/// Options for creating a service
#[derive(Debug, Clone, Default)]
pub struct ServiceCreateOptions {
    /// Network mode: "zerotrust" (default) or "semitrusted"
    pub network_mode: Option<String>,
    /// Number of vCPUs (default: 1)
    pub vcpu: Option<u32>,
    /// Custom domains for the service
    pub domains: Option<Vec<String>>,
    /// Bootstrap script content
    pub bootstrap: Option<String>,
    /// Bootstrap script URL
    pub bootstrap_url: Option<String>,
    /// Whether to enable automatic unfreezing on incoming HTTP requests
    pub unfreeze_on_demand: Option<bool>,
    /// Input files to upload (filename + base64-encoded content)
    pub input_files: Option<Vec<InputFile>>,
    /// Service type (e.g., "minecraft", "mumble", "teamspeak", "source", "tcp", "udp")
    pub service_type: Option<String>,
    /// Target OS: "linux" (API default) or "freebsd"
    pub os: Option<String>,
}

/// A file to upload with a service create or redeploy request
#[derive(Debug, Clone, Serialize)]
pub struct InputFile {
    /// Filename (basename only)
    pub filename: String,
    /// Base64-encoded file content
    pub content: String,
}

/// Options for updating a service
#[derive(Debug, Clone, Default)]
pub struct ServiceUpdateOptions {
    /// New service name
    pub name: Option<String>,
    /// New ports
    pub ports: Option<Vec<u16>>,
    /// New domains
    pub domains: Option<Vec<String>>,
    /// New vCPU count
    pub vcpu: Option<u32>,
}

/// LXD container image information
///
/// Our `/images` API is not uniform about which key carries an image's ID:
/// list/get responses use `image_id`, clone responses may use `id`, and
/// `POST /images` (publish) returns an async `job_id`. Every field defaults
/// (and tolerates `null`) so all image endpoints deserialize cleanly; use
/// [`LxdImage::effective_id`] to read whichever ID our API populated.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct LxdImage {
    /// Image ID (`unsb-image-...`)
    #[serde(default, deserialize_with = "null_default")]
    pub image_id: String,
    /// Alternate ID field some responses use (e.g. clone returns `id`)
    #[serde(default, deserialize_with = "null_default")]
    pub id: String,
    /// Async job ID returned by `POST /images` (publish)
    #[serde(default, deserialize_with = "null_default")]
    pub job_id: String,
    /// Image name
    #[serde(default, deserialize_with = "null_default")]
    pub name: String,
    /// Image description
    #[serde(default, deserialize_with = "null_default")]
    pub description: String,
    /// Source type: "service" or "snapshot"
    #[serde(default, deserialize_with = "null_default")]
    pub source_type: String,
    /// Source ID (session_id or service_id)
    #[serde(default, deserialize_with = "null_default")]
    pub source_id: String,
    /// Image visibility: "private", "unlisted", or "public"
    #[serde(default, deserialize_with = "null_default")]
    pub visibility: String,
    /// Whether the image is locked (cannot be modified/deleted)
    #[serde(default, deserialize_with = "null_default")]
    pub locked: bool,
    /// Owner API key
    #[serde(default, deserialize_with = "null_default")]
    pub owner_key: String,
    /// List of API keys with access to this image
    #[serde(default, deserialize_with = "null_default")]
    pub trusted_keys: Vec<String>,
    /// Created timestamp
    #[serde(default, deserialize_with = "string_or_int")]
    pub created_at: String,
    /// Size in bytes
    #[serde(default, deserialize_with = "null_default")]
    pub size_bytes: u64,
}

impl LxdImage {
    /// Image ID from whichever field our API populated
    /// (`image_id`, then `id`, then publish's `job_id`).
    pub fn effective_id(&self) -> &str {
        if !self.image_id.is_empty() {
            &self.image_id
        } else if !self.id.is_empty() {
            &self.id
        } else {
            &self.job_id
        }
    }
}

/// Result of spawning a service from an image
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SpawnFromImageResult {
    /// Service ID of the spawned service
    pub service_id: String,
    /// Service name
    #[serde(default)]
    pub name: String,
    /// Service URL
    #[serde(default)]
    pub url: String,
    /// Service status
    #[serde(default)]
    pub status: String,
}

// =============================================================================
// Internal Response Types
// =============================================================================

#[derive(Debug, Deserialize)]
struct ExecuteResponse {
    #[serde(default)]
    job_id: String,
    #[serde(default)]
    status: String,
    #[serde(default)]
    output: String,
    #[serde(default)]
    stdout: String,
    #[serde(default)]
    stderr: String,
    #[serde(default)]
    exit_code: i32,
    #[serde(default, alias = "total_time_ms")]
    execution_time_ms: u64,
    #[serde(default, deserialize_with = "lenient_job_result")]
    result: Option<JobResultPayload>,
}

/// GET /jobs body: our API returns a bare JSON array; a `{"jobs": [...]}`
/// object is also accepted.
#[derive(Debug, Deserialize)]
#[serde(untagged)]
enum JobsListResponse {
    Bare(Vec<Job>),
    Wrapped {
        #[serde(default)]
        jobs: Vec<Job>,
    },
}

impl JobsListResponse {
    fn into_jobs(self) -> Vec<Job> {
        match self {
            JobsListResponse::Bare(jobs) | JobsListResponse::Wrapped { jobs } => jobs,
        }
    }
}

#[derive(Debug, Deserialize)]
struct LanguagesResponse {
    languages: Vec<String>,
}

#[derive(Debug, Deserialize)]
struct SnapshotsListResponse {
    snapshots: Vec<Snapshot>,
}

#[derive(Debug, Deserialize)]
struct SnapshotCreateResponse {
    #[serde(alias = "id")]
    snapshot_id: String,
    #[serde(default, deserialize_with = "null_default")]
    name: String,
    #[serde(default, deserialize_with = "null_default")]
    source_type: String,
    #[serde(default, deserialize_with = "null_default")]
    source_id: String,
    #[serde(default, deserialize_with = "null_default")]
    hot: bool,
    #[serde(default, deserialize_with = "null_default")]
    created_at: String,
    #[serde(default, deserialize_with = "null_default")]
    size_bytes: u64,
}

#[derive(Debug, Serialize, Deserialize)]
struct LanguagesCache {
    languages: Vec<String>,
    timestamp: u64,
}

#[derive(Debug, Deserialize)]
struct SessionsListResponse {
    sessions: Vec<Session>,
}

#[derive(Debug, Deserialize)]
struct ServicesListResponse {
    services: Vec<Service>,
}

#[derive(Debug, Deserialize)]
struct EnvExportResponse {
    #[serde(default, alias = "content")]
    env: String,
}

#[derive(Debug, Deserialize)]
struct ImagesListResponse {
    #[serde(default, deserialize_with = "null_default")]
    images: Vec<LxdImage>,
}

#[derive(Debug, Deserialize)]
struct TrustedKeysResponse {
    trusted_keys: Vec<String>,
}

// =============================================================================
// Language Detection
// =============================================================================

/// Language extension mapping
fn get_language_map() -> HashMap<&'static str, &'static str> {
    // Mirrors detect_language_from_extension in clients/c/src/un.c (case-sensitive).
    [
        ("py", "python"),
        ("js", "javascript"), ("mjs", "javascript"), ("cjs", "javascript"),
        ("ts", "typescript"),
        ("rb", "ruby"),
        ("php", "php"),
        ("pl", "perl"), ("pm", "perl"),
        ("raku", "raku"), ("rakumod", "raku"), ("p6", "raku"), ("pl6", "raku"),
        ("sh", "bash"), ("bash", "bash"),
        ("r", "r"), ("R", "r"),
        ("lua", "lua"),
        ("go", "go"),
        ("rs", "rust"),
        ("c", "c"),
        ("cpp", "cpp"), ("cc", "cpp"), ("cxx", "cpp"),
        ("java", "java"),
        ("kt", "kotlin"), ("kts", "kotlin"),
        ("m", "objc"),
        ("cs", "csharp"),
        ("fs", "fsharp"), ("fsx", "fsharp"),
        ("hs", "haskell"),
        ("ml", "ocaml"),
        ("clj", "clojure"),
        ("scm", "scheme"), ("ss", "scheme"),
        ("erl", "erlang"),
        ("ex", "elixir"), ("exs", "elixir"),
        ("jl", "julia"),
        ("d", "d"),
        ("nim", "nim"),
        ("zig", "zig"),
        ("v", "v"),
        ("cr", "crystal"),
        ("dart", "dart"),
        ("groovy", "groovy"),
        ("f", "fortran"), ("f90", "fortran"), ("f95", "fortran"),
        ("f03", "fortran"), ("f08", "fortran"),
        ("lisp", "commonlisp"), ("cl", "commonlisp"),
        ("lsp", "lumbda"),
        ("cob", "cobol"), ("cbl", "cobol"),
        ("tcl", "tcl"),
        ("awk", "awk"),
        ("pro", "prolog"), ("p", "prolog"),
        ("4th", "forth"), ("forth", "forth"), ("fth", "forth"),
        ("ps1", "powershell"),
    ]
    .into_iter()
    .collect()
}

/// Detect programming language from filename extension.
///
/// # Arguments
/// * `filename` - Filename to detect language from (e.g., "script.py")
///
/// # Returns
/// Language identifier (e.g., "python") or None if unknown
///
/// # Examples
/// ```
/// use un::detect_language;
///
/// assert_eq!(detect_language("hello.py"), Some("python"));
/// assert_eq!(detect_language("script.js"), Some("javascript"));
/// assert_eq!(detect_language("main.go"), Some("go"));
/// assert_eq!(detect_language("unknown"), None);
/// ```
pub fn detect_language(filename: &str) -> Option<&'static str> {
    // Compound extensions first (case-insensitive): `.deno.ts` and
    // `.dotnet.cs` select a runtime that plain `.ts`/`.cs` would not.
    let lower = filename.to_ascii_lowercase();
    if lower.ends_with(".deno.ts") {
        return Some("deno");
    }
    if lower.ends_with(".dotnet.cs") {
        return Some("dotnet");
    }
    let ext = filename.rsplit('.').next()?;
    if ext == filename || ext.contains('/') {
        return None; // No extension (a dot in a directory name is not one)
    }
    get_language_map().get(ext).copied()
}

// =============================================================================
// Credentials Resolution
// =============================================================================

/// Get the ~/.unsandbox directory path
fn get_unsandbox_dir() -> Option<PathBuf> {
    dirs::home_dir().map(|h| h.join(".unsandbox"))
}

// O_NOFOLLOW without a libc dependency (values from each platform's fcntl.h).
#[cfg(all(
    any(target_os = "linux", target_os = "android"),
    any(target_arch = "aarch64", target_arch = "arm", target_arch = "powerpc", target_arch = "powerpc64")
))]
const O_NOFOLLOW_FLAG: i32 = 0o100000;
#[cfg(all(
    any(target_os = "linux", target_os = "android"),
    not(any(target_arch = "aarch64", target_arch = "arm", target_arch = "powerpc", target_arch = "powerpc64"))
))]
const O_NOFOLLOW_FLAG: i32 = 0o400000;
#[cfg(any(
    target_os = "macos",
    target_os = "ios",
    target_os = "freebsd",
    target_os = "openbsd",
    target_os = "netbsd",
    target_os = "dragonfly"
))]
const O_NOFOLLOW_FLAG: i32 = 0x100;
#[cfg(all(
    unix,
    not(any(
        target_os = "linux",
        target_os = "android",
        target_os = "macos",
        target_os = "ios",
        target_os = "freebsd",
        target_os = "openbsd",
        target_os = "netbsd",
        target_os = "dragonfly"
    ))
))]
const O_NOFOLLOW_FLAG: i32 = 0;

/// Read a private file (credentials, caches, cursors, challenges), refusing
/// symlinks: lstat first, open with O_NOFOLLOW (unix), then verify our opened
/// file is our lstat'ed file. Returns an `InvalidInput` error when our path is
/// a symlink or not a regular file; missing files surface as `NotFound`.
fn read_private_nofollow(path: &Path) -> io::Result<String> {
    let meta = fs::symlink_metadata(path)?;
    if meta.file_type().is_symlink() || !meta.is_file() {
        return Err(io::Error::new(io::ErrorKind::InvalidInput, "not a regular file (symlink?)"));
    }
    let mut o = fs::OpenOptions::new();
    o.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        o.custom_flags(O_NOFOLLOW_FLAG);
    }
    let mut f = o.open(path)?;
    #[cfg(unix)]
    {
        // Ensure our opened file is our lstat'ed file (no swap in between).
        use std::os::unix::fs::MetadataExt;
        let opened = f.metadata()?;
        if opened.dev() != meta.dev() || opened.ino() != meta.ino() {
            return Err(io::Error::new(io::ErrorKind::InvalidInput, "file changed while opening"));
        }
    }
    let mut s = String::new();
    io::Read::read_to_string(&mut f, &mut s)?;
    Ok(s)
}

/// Create a directory recursively with mode 0700 (unix) and verify permissions.
fn ensure_private_dir(dir: &std::path::Path) -> io::Result<()> {
    let mut builder = fs::DirBuilder::new();
    builder.recursive(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::{DirBuilderExt, PermissionsExt};
        builder.mode(0o700);
        builder.create(dir)?;
        fs::set_permissions(dir, fs::Permissions::from_mode(0o700))?;
    }
    #[cfg(not(unix))]
    {
        builder.create(dir)?;
    }
    Ok(())
}

/// Validate a single URL path segment and return its percent-encoded form.
fn validate_path_segment(value: &str, label: &'static str) -> Result<String> {
    if value.is_empty() || value == "." || value == ".." {
        return Err(UnsandboxError::InvalidInput {
            label,
            value: value.to_string(),
        });
    }
    for ch in value.chars() {
        let code = ch as u32;
        if matches!(ch, '/' | '\\' | '?' | '#') || ch.is_whitespace() || code < 0x20 || code == 0x7F {
            return Err(UnsandboxError::InvalidInput {
                label,
                value: value.to_string(),
            });
        }
    }
    Ok(pct_encode(value))
}

/// Ensure ~/.unsandbox directory exists with mode 0700 (unix)
fn ensure_unsandbox_dir() -> Option<PathBuf> {
    let dir = get_unsandbox_dir()?;
    ensure_private_dir(&dir).ok()?;
    Some(dir)
}

/// Load credentials from a CSV file (public_key,secret_key per line)
fn load_credentials_from_csv(path: &PathBuf, account_index: usize) -> Option<Credentials> {
    let content = read_private_nofollow(path).ok()?;
    let mut current_index = 0;

    for line in content.lines() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }

        if current_index == account_index {
            let parts: Vec<&str> = line.split(',').collect();
            if parts.len() >= 2 {
                let pk = parts[0].trim();
                let sk = parts[1].trim();
                if pk.starts_with("unsb-pk-") && sk.starts_with("unsb-sk-") {
                    return Some(Credentials::new(pk, sk));
                }
            }
        }
        current_index += 1;
    }

    None
}

/// Resolve credentials using 4-tier priority system.
///
/// # Priority
/// 1. Function arguments (if both provided)
/// 2. account_index Some(n) → load from accounts.csv row n (before env vars)
/// 3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
/// 4. ~/.unsandbox/accounts.csv (default row via UNSANDBOX_ACCOUNT or 0)
/// 5. ./accounts.csv (default row via UNSANDBOX_ACCOUNT or 0)
///
/// # Arguments
/// * `public_key` - Optional public key from function argument
/// * `secret_key` - Optional secret key from function argument
/// * `account_index` - Optional explicit account row (0-based) to select from CSV
///
/// # Returns
/// Credentials if found, UnsandboxError::NoCredentials otherwise
///
/// # Examples
/// ```ignore
/// // Use environment variables or config file
/// let creds = resolve_credentials(None, None, None)?;
///
/// // Use explicit credentials
/// let creds = resolve_credentials(
///     Some("unsb-pk-xxxx"),
///     Some("unsb-sk-xxxx"),
///     None,
/// )?;
///
/// // Select account row 1 from CSV (overrides env vars)
/// let creds = resolve_credentials(None, None, Some(1))?;
/// ```
pub fn resolve_credentials(
    public_key: Option<&str>,
    secret_key: Option<&str>,
    account_index: Option<usize>,
) -> Result<Credentials> {
    // Tier 1: Function arguments
    if let (Some(pk), Some(sk)) = (public_key, secret_key) {
        if !pk.is_empty() && !sk.is_empty() {
            return Ok(Credentials::new(pk, sk));
        }
    }

    // Tier 2: Explicit account index -> load from CSV before consulting env vars (fail closed)
    if let Some(idx) = account_index {
        if let Some(dir) = get_unsandbox_dir() {
            let csv_path = dir.join("accounts.csv");
            if let Some(creds) = load_credentials_from_csv(&csv_path, idx) {
                return Ok(creds);
            }
        }
        let local_csv = PathBuf::from("accounts.csv");
        if let Some(creds) = load_credentials_from_csv(&local_csv, idx) {
            return Ok(creds);
        }
        return Err(UnsandboxError::NoCredentials);
    }

    // Tier 3: Environment variables
    let env_pk = env::var("UNSANDBOX_PUBLIC_KEY").ok();
    let env_sk = env::var("UNSANDBOX_SECRET_KEY").ok();
    if let (Some(pk), Some(sk)) = (env_pk, env_sk) {
        if !pk.is_empty() && !sk.is_empty() {
            return Ok(Credentials::new(pk, sk));
        }
    }

    // Determine default account index from env
    let default_index: usize = env::var("UNSANDBOX_ACCOUNT")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(0);

    // Tier 4: ~/.unsandbox/accounts.csv
    if let Some(dir) = get_unsandbox_dir() {
        let csv_path = dir.join("accounts.csv");
        if let Some(creds) = load_credentials_from_csv(&csv_path, default_index) {
            return Ok(creds);
        }
    }

    // Tier 5: ./accounts.csv
    let local_csv = PathBuf::from("accounts.csv");
    if let Some(creds) = load_credentials_from_csv(&local_csv, default_index) {
        return Ok(creds);
    }

    Err(UnsandboxError::NoCredentials)
}

// =============================================================================
// HMAC Signing
// =============================================================================

/// Sign a request using HMAC-SHA256.
///
/// Message format: "timestamp:METHOD:path:body"
fn sign_request(secret_key: &str, timestamp: u64, method: &str, path: &str, body: &str) -> String {
    // The server verifies against the path without its query string
    // (conn.request_path), so sign only the part before '?'.
    let path = path.split('?').next().unwrap_or(path);
    let message = format!("{}:{}:{}:{}", timestamp, method, path, body);
    let mut mac = HmacSha256::new_from_slice(secret_key.as_bytes())
        .expect("HMAC can take key of any size");
    mac.update(message.as_bytes());
    hex::encode(mac.finalize().into_bytes())
}

/// Get current Unix timestamp in seconds
fn get_timestamp() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("Time went backwards")
        .as_secs()
}

// =============================================================================
// HTTP Client
// =============================================================================

/// Make an authenticated HTTP request to the API
fn make_request<T: for<'de> Deserialize<'de>>(
    method: &str,
    path: &str,
    creds: &Credentials,
    body: Option<&impl Serialize>,
) -> Result<T> {
    let client = Client::builder().redirect(reqwest::redirect::Policy::none())
        .timeout(Duration::from_secs(120))
        .build()?;

    let url = format!("{}{}", api_base(), path);
    let timestamp = get_timestamp();

    let body_str = match body {
        Some(b) => serde_json::to_string(b)?,
        None => String::new(),
    };

    let signature = sign_request(&creds.secret_key, timestamp, method, path, &body_str);

    let mut request = match method {
        "GET" => client.get(&url),
        "POST" => client.post(&url),
        "PATCH" => client.patch(&url),
        "PUT" => client.put(&url),
        "DELETE" => client.delete(&url),
        _ => client.get(&url),
    };

    request = request
        .header("Authorization", format!("Bearer {}", creds.public_key))
        .header("X-Timestamp", timestamp.to_string())
        .header("X-Signature", signature)
        .header("Content-Type", "application/json")
        .header("User-Agent", "un-rust-sync/2.0");

    if !body_str.is_empty() {
        request = request.body(body_str);
    }

    let response = request.send()?;
    let status = response.status().as_u16();
    let retry_hdr = retry_after_header(response.headers());
    let response_text = response.text()?;

    if status < 200 || status >= 300 {
        return Err(api_error(status, response_text, retry_hdr));
    }

    let result: T = serde_json::from_str(&response_text)?;
    Ok(result)
}

/// Make an authenticated HTTP request that may require sudo OTP confirmation
fn make_destructive_request<T: for<'de> Deserialize<'de>>(
    method: &str,
    path: &str,
    creds: &Credentials,
    body: Option<&impl Serialize>,
) -> Result<T> {
    let client = Client::builder().redirect(reqwest::redirect::Policy::none())
        .timeout(Duration::from_secs(120))
        .build()?;

    let url = format!("{}{}", api_base(), path);
    let timestamp = get_timestamp();

    let body_str = match body {
        Some(b) => serde_json::to_string(b)?,
        None => String::new(),
    };

    let signature = sign_request(&creds.secret_key, timestamp, method, path, &body_str);

    let mut request = match method {
        "GET" => client.get(&url),
        "POST" => client.post(&url),
        "PATCH" => client.patch(&url),
        "PUT" => client.put(&url),
        "DELETE" => client.delete(&url),
        _ => client.get(&url),
    };

    request = request
        .header("Authorization", format!("Bearer {}", creds.public_key))
        .header("X-Timestamp", timestamp.to_string())
        .header("X-Signature", signature)
        .header("Content-Type", "application/json")
        .header("User-Agent", "un-rust-sync/2.0");

    if !body_str.is_empty() {
        request = request.body(body_str.clone());
    }

    let response = request.send()?;
    let status = response.status().as_u16();
    let retry_hdr = retry_after_header(response.headers());
    let response_text = response.text()?;

    // Handle 428 sudo challenge
    if status == 428 {
        return handle_sudo_challenge(method, path, creds, body, &response_text);
    }

    if status < 200 || status >= 300 {
        return Err(api_error(status, response_text, retry_hdr));
    }

    let result: T = serde_json::from_str(&response_text)?;
    Ok(result)
}

/// Handle 428 sudo OTP challenge - prompts user for OTP and retries request
fn handle_sudo_challenge<T: for<'de> Deserialize<'de>>(
    method: &str,
    path: &str,
    creds: &Credentials,
    body: Option<&impl Serialize>,
    response_text: &str,
) -> Result<T> {
    // Extract challenge_id from response
    #[derive(Deserialize)]
    struct ChallengeResponse {
        challenge_id: Option<String>,
    }

    let challenge: ChallengeResponse = serde_json::from_str(response_text)
        .unwrap_or(ChallengeResponse { challenge_id: None });

    let challenge_id = challenge.challenge_id.unwrap_or_default();

    // Never read an OTP from piped stdin: refuse rather than hang or
    // consume script input as the code.
    {
        use std::io::IsTerminal;
        if !io::stdin().is_terminal() {
            let msg = "sudo OTP required but stdin is not a terminal; re-run interactively";
            eprintln!("Error: {}", msg);
            return Err(api_error(428, msg.to_string(), None));
        }
    }

    // Prompt user for OTP
    eprintln!("\x1b[33mConfirmation required. Check your email for a one-time code.\x1b[0m");
    eprint!("Enter OTP: ");
    io::stderr().flush().ok();

    let mut otp = String::new();
    io::stdin().read_line(&mut otp).map_err(|e| UnsandboxError::IoError(e))?;
    let otp = otp.trim();

    if otp.is_empty() {
        return Err(api_error(428, "Operation cancelled".to_string(), None));
    }

    // Retry the request with sudo headers
    let client = Client::builder().redirect(reqwest::redirect::Policy::none())
        .timeout(Duration::from_secs(120))
        .build()?;

    let url = format!("{}{}", api_base(), path);
    let timestamp = get_timestamp();

    let body_str = match body {
        Some(b) => serde_json::to_string(b)?,
        None => String::new(),
    };

    let signature = sign_request(&creds.secret_key, timestamp, method, path, &body_str);

    let mut request = match method {
        "GET" => client.get(&url),
        "POST" => client.post(&url),
        "PATCH" => client.patch(&url),
        "PUT" => client.put(&url),
        "DELETE" => client.delete(&url),
        _ => client.get(&url),
    };

    request = request
        .header("Authorization", format!("Bearer {}", creds.public_key))
        .header("X-Timestamp", timestamp.to_string())
        .header("X-Signature", signature)
        .header("Content-Type", "application/json")
        .header("User-Agent", "un-rust-sync/2.0")
        .header("X-Sudo-OTP", otp)
        .header("X-Sudo-Challenge", &challenge_id);

    if !body_str.is_empty() {
        request = request.body(body_str);
    }

    let response = request.send()?;
    let status = response.status().as_u16();
    let retry_hdr = retry_after_header(response.headers());
    let response_text = response.text()?;

    if status < 200 || status >= 300 {
        return Err(api_error(status, response_text, retry_hdr));
    }

    eprintln!("\x1b[32mOperation completed successfully\x1b[0m");
    let result: T = serde_json::from_str(&response_text)?;
    Ok(result)
}

// =============================================================================
// Languages Cache
// =============================================================================

/// Get path to languages cache file
fn get_languages_cache_path() -> Option<PathBuf> {
    get_unsandbox_dir().map(|d| d.join("languages.json"))
}

/// Load languages from cache if valid (< 1 hour old)
fn load_languages_cache() -> Option<Vec<String>> {
    let cache_path = get_languages_cache_path()?;
    let content = read_private_nofollow(&cache_path).ok()?;
    let cache: LanguagesCache = serde_json::from_str(&content).ok()?;

    let now = get_timestamp();
    // checked_sub: a future (clock-skewed) cache timestamp counts as stale
    if now.checked_sub(cache.timestamp).map_or(false, |age| age < LANGUAGES_CACHE_TTL) {
        Some(cache.languages)
    } else {
        None
    }
}

/// Save languages to cache
fn save_languages_cache(languages: &[String]) {
    if let Some(cache_path) = get_languages_cache_path() {
        let _ = ensure_unsandbox_dir();
        let cache = LanguagesCache {
            languages: languages.to_vec(),
            timestamp: get_timestamp(),
        };
        if let Ok(content) = serde_json::to_string_pretty(&cache) {
            let _ = write_private_atomic(&cache_path, content.as_bytes());
        }
    }
}

// =============================================================================
// Public API Functions
// =============================================================================

/// Execute code synchronously (blocks until completion).
///
/// # Arguments
/// * `language` - Programming language (e.g., "python", "javascript")
/// * `code` - Source code to execute
/// * `creds` - API credentials
///
/// # Returns
/// ExecuteResult with output and exit code
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let result = execute_code("python", r#"print("Hello, World!")"#, &creds)?;
/// println!("Output: {}", result.output);
/// println!("Exit code: {}", result.exit_code);
/// ```
pub fn execute_code(language: &str, code: &str, creds: &Credentials) -> Result<ExecuteResult> {
    execute_code_with_os(language, code, None, creds)
}

/// Normalize a target OS name: "linux" or "freebsd", case-insensitive.
///
/// Returns the lowercase name, or `UnsandboxError::InvalidOs` for any other
/// value (including the empty string).
pub fn normalize_os(os: &str) -> Result<String> {
    let value = os.to_lowercase();
    match value.as_str() {
        "linux" | "freebsd" => Ok(value),
        _ => Err(UnsandboxError::InvalidOs(os.to_string())),
    }
}

/// Add `"os"` to a request body when a target OS is given; leave the body
/// unchanged otherwise.
fn with_os(body: &mut serde_json::Value, os: Option<&str>) -> Result<()> {
    if let Some(os) = os {
        body["os"] = serde_json::json!(normalize_os(os)?);
    }
    Ok(())
}

/// Execute code synchronously on a chosen target OS.
///
/// Same as [`execute_code`], plus `os`: `Some("linux")` or `Some("freebsd")`
/// (case-insensitive). `None` omits the field (API default, linux).
pub fn execute_code_with_os(
    language: &str,
    code: &str,
    os: Option<&str>,
    creds: &Credentials,
) -> Result<ExecuteResult> {
    execute_code_with_extras(language, code, os, &serde_json::Map::new(), creds)
}

/// Merge extra top-level fields (`env`, `input_files`, `network_mode`,
/// `vcpu`) into a `/execute` request body.
fn with_extras(body: &mut serde_json::Value, extras: &serde_json::Map<String, serde_json::Value>) {
    if let Some(obj) = body.as_object_mut() {
        for (key, value) in extras {
            obj.insert(key.clone(), value.clone());
        }
    }
}

/// [`execute_code_with_os`] plus extra request fields (CLI `-e`, `-f`, `-F`,
/// `-n`, `-v`).
fn execute_code_with_extras(
    language: &str,
    code: &str,
    os: Option<&str>,
    extras: &serde_json::Map<String, serde_json::Value>,
    creds: &Credentials,
) -> Result<ExecuteResult> {
    let mut body = serde_json::json!({
        "language": language,
        "code": code
    });
    with_os(&mut body, os)?;
    with_extras(&mut body, extras);

    let response: ExecuteResponse = make_request("POST", "/execute", creds, Some(&body))?;

    // If job is still pending/running, poll until completion
    if !response.job_id.is_empty()
        && (response.status == "pending"
            || response.status == "running"
            || response.status == "queued"
            || (response.stdout.is_empty() && response.status.is_empty()))
    {
        return wait_for_job(&response.job_id, creds, None);
    }

    Ok(execute_response_into_result(response))
}

/// Convert a raw `/execute` response into an [`ExecuteResult`].
fn execute_response_into_result(response: ExecuteResponse) -> ExecuteResult {
    let inner = response.result.unwrap_or_default();
    let pick = |top: String, nested: String| if top.is_empty() { nested } else { top };
    let stdout = pick(response.stdout, inner.stdout);
    let stderr = pick(response.stderr, inner.stderr);
    let output = if !response.output.is_empty() {
        response.output
    } else if !inner.output.is_empty() {
        inner.output
    } else if !stderr.is_empty() {
        format!("{}{}", stdout, stderr)
    } else {
        stdout
    };
    let exit_code = if response.exit_code != 0 {
        response.exit_code
    } else {
        inner.exit_code
    };
    let execution_time_ms = if response.execution_time_ms != 0 {
        response.execution_time_ms
    } else {
        inner.execution_time_ms
    };
    let status = if !response.status.is_empty() {
        response.status
    } else if exit_code == 0 {
        "completed".to_string()
    } else {
        "failed".to_string()
    };

    ExecuteResult {
        job_id: response.job_id,
        status,
        output,
        exit_code,
        execution_time_ms,
    }
}

/// CLI execute with `"return_artifact": true`: returns our parsed result plus
/// our raw response JSON (which carries `artifacts`). A job still running is
/// polled to completion, then re-fetched raw so its artifacts are included.
fn execute_code_with_artifacts(
    language: &str,
    code: &str,
    os: Option<&str>,
    extras: &serde_json::Map<String, serde_json::Value>,
    creds: &Credentials,
) -> Result<(ExecuteResult, serde_json::Value)> {
    let mut body = serde_json::json!({
        "language": language,
        "code": code,
        "return_artifact": true
    });
    with_os(&mut body, os)?;
    with_extras(&mut body, extras);

    let raw: serde_json::Value = make_request("POST", "/execute", creds, Some(&body))?;
    let response: ExecuteResponse = serde_json::from_value(raw.clone())?;

    if !response.job_id.is_empty()
        && (response.status == "pending"
            || response.status == "running"
            || response.status == "queued"
            || (response.stdout.is_empty() && response.status.is_empty()))
    {
        let result = wait_for_job(&response.job_id, creds, None)?;
        let path = format!("/jobs/{}", validate_path_segment(&response.job_id, "job_id")?);
        let job_raw: serde_json::Value = make_request("GET", &path, creds, None::<&()>)?;
        return Ok((result, job_raw));
    }

    Ok((execute_response_into_result(response), raw))
}

// =============================================================================
// Artifact saving (CLI -a / --artifacts, -o / --output)
// =============================================================================

/// Strict basename check for artifact filenames returned by our API: non-empty,
/// at most 255 bytes, no `/`, `\`, `..`, no `.`/`..` names, no leading `-`, and
/// no control bytes (< 0x20 or 0x7F).
fn is_safe_artifact_filename(name: &str) -> bool {
    if name.is_empty() || name.len() > 255 || name == "." || name.starts_with('-') || name.contains("..") {
        return false;
    }
    !name.bytes().any(|b| b == b'/' || b == b'\\' || b < 0x20 || b == 0x7F)
}

/// Decode standard or URL-safe base64 (padding and whitespace tolerated).
fn decode_artifact_base64(input: &str) -> Option<Vec<u8>> {
    let mut out = Vec::with_capacity(input.len() / 4 * 3 + 3);
    let mut buf: u32 = 0;
    let mut bits: u32 = 0;
    let mut padding = 0u32;
    for c in input.bytes() {
        let v: u8 = match c {
            b'A'..=b'Z' => c - b'A',
            b'a'..=b'z' => c - b'a' + 26,
            b'0'..=b'9' => c - b'0' + 52,
            b'+' | b'-' => 62,
            b'/' | b'_' => 63,
            b'=' => {
                padding += 1;
                continue;
            }
            b'\r' | b'\n' | b' ' | b'\t' => continue,
            _ => return None,
        };
        if padding > 0 {
            return None;
        }
        buf = (buf << 6) | u32::from(v);
        bits += 6;
        if bits >= 8 {
            bits -= 8;
            out.push((buf >> bits) as u8);
            buf &= (1u32 << bits) - 1;
        }
    }
    if padding > 2 {
        return None;
    }
    Some(out)
}

/// Make sure our artifact output directory exists (created 0700 when
/// missing) and is a real directory, not a symlink.
fn prepare_artifact_dir(dir: &std::path::Path) -> std::io::Result<()> {
    match std::fs::symlink_metadata(dir) {
        Ok(meta) => {
            if meta.file_type().is_symlink() {
                return Err(std::io::Error::new(std::io::ErrorKind::InvalidInput, "output directory is a symlink"));
            }
            if !meta.is_dir() {
                return Err(std::io::Error::new(std::io::ErrorKind::InvalidInput, "output path is not a directory"));
            }
            Ok(())
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => ensure_private_dir(dir),
        Err(e) => Err(e),
    }
}

/// Write one artifact inside `dir` without following symlinks: refuse a
/// symlinked/non-regular destination, write a fresh temp file (O_EXCL +
/// O_NOFOLLOW), then atomically rename it into place.
fn write_artifact_file(dir: &std::path::Path, name: &str, data: &[u8]) -> std::io::Result<std::path::PathBuf> {
    use std::io::Write as _;
    let dest = dir.join(name);
    match std::fs::symlink_metadata(&dest) {
        Ok(meta) => {
            if meta.file_type().is_symlink() || !meta.is_file() {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::InvalidInput,
                    "destination is a symlink or not a regular file",
                ));
            }
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(e),
    }
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.subsec_nanos())
        .unwrap_or(0);
    let tmp = dir.join(format!(".un-artifact.{}.{}.tmp", std::process::id(), nanos));
    let mut o = std::fs::OpenOptions::new();
    o.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        o.mode(0o644);
        o.custom_flags(O_NOFOLLOW_FLAG);
    }
    let written = o.open(&tmp).and_then(|mut f| {
        f.write_all(data)?;
        f.sync_all()
    });
    if let Err(e) = written {
        let _ = std::fs::remove_file(&tmp);
        return Err(e);
    }
    if let Err(e) = std::fs::rename(&tmp, &dest) {
        let _ = std::fs::remove_file(&tmp);
        return Err(e);
    }
    Ok(dest)
}

/// Save every entry of a response's `artifacts` array (`{filename,
/// content_base64}` or `{filename, content}`) into `out_dir` (default `.`).
/// Unsafe or undecodable entries are skipped with a stderr warning.
/// Returns false when any artifact could not be saved.
fn save_artifacts(response: &serde_json::Value, out_dir: Option<&str>) -> bool {
    let artifacts = match response
        .get("artifacts")
        .and_then(|a| a.as_array())
        .or_else(|| response.get("result").and_then(|r| r.get("artifacts")).and_then(|a| a.as_array()))
    {
        Some(a) if !a.is_empty() => a,
        _ => return true,
    };
    let dir = std::path::Path::new(out_dir.filter(|d| !d.is_empty()).unwrap_or("."));
    if let Err(e) = prepare_artifact_dir(dir) {
        eprintln!("Error: Cannot use artifact directory '{}': {}", dir.display(), e);
        return false;
    }
    let mut all_ok = true;
    for artifact in artifacts {
        let name = artifact.get("filename").and_then(|v| v.as_str()).unwrap_or("");
        if !is_safe_artifact_filename(name) {
            eprintln!("Warning: Skipping artifact with unsafe filename {:?}", name);
            all_ok = false;
            continue;
        }
        let encoded = match artifact
            .get("content_base64")
            .or_else(|| artifact.get("content"))
            .and_then(|v| v.as_str())
        {
            Some(s) => s,
            None => {
                eprintln!("Warning: Skipping artifact '{}': no content", name);
                all_ok = false;
                continue;
            }
        };
        let data = match decode_artifact_base64(encoded) {
            Some(d) => d,
            None => {
                eprintln!("Warning: Skipping artifact '{}': invalid base64 content", name);
                all_ok = false;
                continue;
            }
        };
        match write_artifact_file(dir, name, &data) {
            Ok(path) => eprintln!("Saved artifact: {}", path.display()),
            Err(e) => {
                eprintln!("Warning: Skipping artifact '{}': {}", name, e);
                all_ok = false;
            }
        }
    }
    all_ok
}

/// Execute code asynchronously (returns immediately with job_id).
///
/// # Arguments
/// * `language` - Programming language
/// * `code` - Source code to execute
/// * `creds` - API credentials
///
/// # Returns
/// Job ID string for polling
///
/// # Examples
/// ```ignore
/// let job_id = execute_async("python", "import time; time.sleep(5); print('done')", &creds)?;
/// // Do other work...
/// let result = wait_for_job(&job_id, &creds, None)?;
/// ```
pub fn execute_async(language: &str, code: &str, creds: &Credentials) -> Result<String> {
    execute_async_with_os(language, code, None, creds)
}

/// Execute code asynchronously on a chosen target OS.
///
/// Same as [`execute_async`], plus `os`: `Some("linux")` or `Some("freebsd")`
/// (case-insensitive). `None` omits the field (API default, linux).
pub fn execute_async_with_os(
    language: &str,
    code: &str,
    os: Option<&str>,
    creds: &Credentials,
) -> Result<String> {
    let mut body = serde_json::json!({
        "language": language,
        "code": code
    });
    with_os(&mut body, os)?;

    let response: ExecuteResponse = make_request("POST", "/execute/async", creds, Some(&body))?;
    Ok(response.job_id)
}

/// Get current status/result of a job (single poll, no waiting).
///
/// # Arguments
/// * `job_id` - Job ID from execute_async
/// * `creds` - API credentials
///
/// # Returns
/// JobStatus with current state
pub fn get_job(job_id: &str, creds: &Credentials) -> Result<JobStatus> {
    let id = validate_path_segment(job_id, "job_id")?;
    let path = format!("/jobs/{}", id);
    make_request("GET", &path, creds, None::<&()>)
}

/// Wait for job completion with exponential backoff polling.
///
/// Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
///
/// # Arguments
/// * `job_id` - Job ID from execute_async
/// * `creds` - API credentials
/// * `timeout` - Optional timeout in seconds (default: 300)
///
/// # Returns
/// ExecuteResult when job completes
///
/// # Errors
/// Returns UnsandboxError::Timeout if job doesn't complete within timeout
pub fn wait_for_job(
    job_id: &str,
    creds: &Credentials,
    timeout: Option<u64>,
) -> Result<ExecuteResult> {
    let timeout_secs = timeout.unwrap_or(DEFAULT_TIMEOUT_SECS);
    let start = std::time::Instant::now();
    let mut poll_count = 0;
    let mut rate_limited: u32 = 0;

    loop {
        // Check timeout
        if start.elapsed().as_secs() >= timeout_secs {
            return Err(UnsandboxError::Timeout(timeout_secs));
        }

        // Sleep before polling
        let delay_idx = poll_count.min(POLL_DELAYS_MS.len() - 1);
        thread::sleep(Duration::from_millis(POLL_DELAYS_MS[delay_idx]));
        poll_count += 1;

        let status = match get_job(job_id, creds) {
            Ok(s) => {
                rate_limited = 0;
                s
            }
            Err(e) if e.status() == Some(429) => {
                // Rate limited: honour Retry-After, bounded consecutive retries
                rate_limited += 1;
                if rate_limited > MAX_RATE_LIMIT_RETRIES {
                    return Err(e);
                }
                thread::sleep(Duration::from_secs(rate_limit_delay(&e, rate_limited - 1)));
                continue;
            }
            Err(e) => return Err(e),
        };

        match status.status.as_str() {
            "completed" | "failed" | "timeout" | "cancelled" => {
                return Ok(status.into_execute_result());
            }
            _ => continue, // Still running, continue polling
        }
    }
}

/// Cancel a running job.
///
/// # Arguments
/// * `job_id` - Job ID to cancel
/// * `creds` - API credentials
pub fn cancel_job(job_id: &str, creds: &Credentials) -> Result<()> {
    let path = format!("/jobs/{}", validate_path_segment(job_id, "job_id")?);
    let _: serde_json::Value = make_request("DELETE", &path, creds, None::<&()>)?;
    Ok(())
}

/// List all jobs for the authenticated account.
///
/// # Arguments
/// * `creds` - API credentials
///
/// # Returns
/// Vector of Job summaries
pub fn list_jobs(creds: &Credentials) -> Result<Vec<Job>> {
    let response: JobsListResponse = make_request("GET", "/jobs", creds, None::<&()>)?;
    Ok(response.into_jobs())
}

/// Get list of supported programming languages.
///
/// Results are cached for 1 hour in ~/.unsandbox/languages.json
///
/// # Arguments
/// * `creds` - API credentials
///
/// # Returns
/// Vector of language identifiers
pub fn get_languages(creds: &Credentials) -> Result<Vec<String>> {
    // Try cache first
    if let Some(cached) = load_languages_cache() {
        return Ok(cached);
    }

    let response: LanguagesResponse = make_request("GET", "/languages", creds, None::<&()>)?;

    // Cache the result
    save_languages_cache(&response.languages);

    Ok(response.languages)
}

/// Create a snapshot of a session.
///
/// # Arguments
/// * `session_id` - Session ID to snapshot
/// * `creds` - API credentials
/// * `name` - Optional snapshot name
/// * `ephemeral` - If true, create a hot (ephemeral) snapshot
///
/// # Returns
/// Snapshot information
pub fn session_snapshot(
    session_id: &str,
    creds: &Credentials,
    name: Option<&str>,
    ephemeral: bool,
) -> Result<Snapshot> {
    let sid = validate_path_segment(session_id, "session_id")?;
    let path = format!("/sessions/{}/snapshot", sid);
    let mut body = serde_json::json!({
        "hot": ephemeral
    });

    if let Some(n) = name {
        body["name"] = serde_json::json!(n);
    }

    let response: SnapshotCreateResponse = make_request("POST", &path, creds, Some(&body))?;

    Ok(Snapshot {
        snapshot_id: response.snapshot_id,
        name: response.name,
        source_type: response.source_type,
        source_id: response.source_id,
        hot: response.hot,
        created_at: response.created_at,
        size_bytes: response.size_bytes,
        ..Default::default()
    })
}

/// Create a snapshot of a service.
///
/// # Arguments
/// * `service_id` - Service ID to snapshot
/// * `creds` - API credentials
/// * `name` - Optional snapshot name
/// * `hot` - If true, create a hot (live) snapshot
///
/// # Returns
/// Snapshot information
pub fn service_snapshot(
    service_id: &str,
    creds: &Credentials,
    name: Option<&str>,
    hot: bool,
) -> Result<Snapshot> {
    let sid = validate_path_segment(service_id, "service_id")?;
    let path = format!("/services/{}/snapshot", sid);
    let mut body = serde_json::json!({
        "hot": hot
    });

    if let Some(n) = name {
        body["name"] = serde_json::json!(n);
    }

    let response: SnapshotCreateResponse = make_request("POST", &path, creds, Some(&body))?;

    Ok(Snapshot {
        snapshot_id: response.snapshot_id,
        name: response.name,
        source_type: response.source_type,
        source_id: response.source_id,
        hot: response.hot,
        created_at: response.created_at,
        size_bytes: response.size_bytes,
        ..Default::default()
    })
}

/// List all snapshots for the authenticated account.
///
/// # Arguments
/// * `creds` - API credentials
///
/// # Returns
/// Vector of Snapshot information
pub fn list_snapshots(creds: &Credentials) -> Result<Vec<Snapshot>> {
    let response: SnapshotsListResponse = make_request("GET", "/snapshots", creds, None::<&()>)?;
    Ok(response.snapshots)
}

/// Get details of a specific snapshot.
///
/// # Arguments
/// * `snapshot_id` - Snapshot ID to retrieve
/// * `creds` - API credentials
///
/// # Returns
/// Snapshot information
pub fn get_snapshot(snapshot_id: &str, creds: &Credentials) -> Result<Snapshot> {
    let path = format!("/snapshots/{}", validate_path_segment(snapshot_id, "snapshot_id")?);
    make_request("GET", &path, creds, None::<&()>)
}

/// Restore a snapshot to create a new session or service.
///
/// # Arguments
/// * `snapshot_id` - Snapshot ID to restore
/// * `creds` - API credentials
///
/// # Returns
/// RestoreResult with new session/service ID
pub fn restore_snapshot(snapshot_id: &str, creds: &Credentials) -> Result<RestoreResult> {
    let path = format!("/snapshots/{}/restore", validate_path_segment(snapshot_id, "snapshot_id")?);
    let body = serde_json::json!({});
    make_request("POST", &path, creds, Some(&body))
}

/// Delete a snapshot.
///
/// This operation may require sudo OTP confirmation (428 response handling).
///
/// # Arguments
/// * `snapshot_id` - Snapshot ID to delete
/// * `creds` - API credentials
pub fn delete_snapshot(snapshot_id: &str, creds: &Credentials) -> Result<()> {
    let path = format!("/snapshots/{}", validate_path_segment(snapshot_id, "snapshot_id")?);
    let _: serde_json::Value = make_destructive_request("DELETE", &path, creds, None::<&()>)?;
    Ok(())
}

/// Lock a snapshot to prevent deletion.
///
/// # Arguments
/// * `snapshot_id` - Snapshot ID to lock
/// * `creds` - API credentials
///
/// # Returns
/// Updated Snapshot information
pub fn lock_snapshot(snapshot_id: &str, creds: &Credentials) -> Result<Snapshot> {
    let path = format!("/snapshots/{}/lock", validate_path_segment(snapshot_id, "snapshot_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_snapshot_response(v, snapshot_id)
}

/// Unlock a snapshot to allow deletion.
///
/// This operation may require sudo OTP confirmation (428 response handling).
///
/// # Arguments
/// * `snapshot_id` - Snapshot ID to unlock
/// * `creds` - API credentials
///
/// # Returns
/// Updated Snapshot information
pub fn unlock_snapshot(snapshot_id: &str, creds: &Credentials) -> Result<Snapshot> {
    let path = format!("/snapshots/{}/unlock", validate_path_segment(snapshot_id, "snapshot_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_destructive_request("POST", &path, creds, Some(&body))?;
    parse_snapshot_response(v, snapshot_id)
}

/// Clone a snapshot to create a new snapshot with a different name.
///
/// # Arguments
/// * `snapshot_id` - Snapshot ID to clone
/// * `name` - Name for the new snapshot
/// * `creds` - API credentials
///
/// # Returns
/// New Snapshot information
pub fn clone_snapshot(snapshot_id: &str, name: &str, creds: &Credentials) -> Result<Snapshot> {
    let path = format!("/snapshots/{}/clone", validate_path_segment(snapshot_id, "snapshot_id")?);
    let mut body = serde_json::json!({});
    if !name.is_empty() {
        body["name"] = serde_json::json!(name);
    }
    make_request("POST", &path, creds, Some(&body))
}

/// Options for cloning a snapshot.
#[derive(Debug, Clone, Default)]
pub struct SnapshotCloneOptions {
    /// Target resource type: "session" or "service"
    pub clone_type: Option<String>,
    /// Name for the cloned resource
    pub name: Option<String>,
    /// Shell for session clones
    pub shell: Option<String>,
    /// Exposed ports for service clones
    pub ports: Option<Vec<u16>>,
}

/// Clone a snapshot with optional type, name, shell, and ports.
pub fn clone_snapshot_with_options(
    snapshot_id: &str,
    opts: Option<SnapshotCloneOptions>,
    creds: &Credentials,
) -> Result<Snapshot> {
    let path = format!("/snapshots/{}/clone", validate_path_segment(snapshot_id, "snapshot_id")?);
    let mut body = serde_json::json!({});
    if let Some(opts) = opts {
        if let Some(clone_type) = opts.clone_type {
            if !clone_type.is_empty() {
                body["type"] = serde_json::json!(clone_type);
            }
        }
        if let Some(name) = opts.name {
            if !name.is_empty() {
                body["name"] = serde_json::json!(name);
            }
        }
        if let Some(shell) = opts.shell {
            if !shell.is_empty() {
                body["shell"] = serde_json::json!(shell);
            }
        }
        if let Some(ports) = opts.ports {
            if !ports.is_empty() {
                body["ports"] = serde_json::json!(ports);
            }
        }
    }
    make_request("POST", &path, creds, Some(&body))
}

// =============================================================================
// Images API Functions (LXD Container Images)
// =============================================================================

/// Publish an LXD container image from a service or snapshot.
///
/// Creates a reusable container image from an existing service or snapshot.
/// The image can later be used to spawn new services.
///
/// # Arguments
/// * `source_type` - Source type: "service" or "snapshot"
/// * `source_id` - ID of the service or snapshot to publish from
/// * `name` - Name for the new image
/// * `description` - Optional description for the image
/// * `creds` - API credentials
///
/// # Returns
/// LxdImage information for the published image
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let image = image_publish("service", "svc-abc123", "my-app-image", Some("Production app v1.0"), &creds)?;
/// println!("Published image: {}", image.effective_id());
/// ```
pub fn image_publish(
    source_type: &str,
    source_id: &str,
    name: &str,
    description: Option<&str>,
    creds: &Credentials,
) -> Result<LxdImage> {
    let mut body = serde_json::json!({
        "source_type": source_type,
        "source_id": source_id
    });
    if !name.is_empty() {
        body["name"] = serde_json::json!(name);
    }
    if let Some(desc) = description {
        body["description"] = serde_json::json!(desc);
    }
    make_request("POST", "/images", creds, Some(&body))
}

/// List LXD container images.
///
/// Returns images based on the filter type:
/// - None or "owned": Images owned by the authenticated user
/// - "shared": Images shared with the authenticated user
/// - "public": Publicly available images
/// - "all": All images accessible to the authenticated user
///
/// # Arguments
/// * `filter_type` - Optional filter: "owned", "shared", "public", or "all"
/// * `creds` - API credentials
///
/// # Returns
/// Vector of LxdImage information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
///
/// // List owned images (default)
/// let my_images = list_images(None, &creds)?;
///
/// // List shared images
/// let shared = list_images(Some("shared"), &creds)?;
///
/// // List all accessible images
/// let all = list_images(Some("all"), &creds)?;
/// ```
pub fn list_images(filter_type: Option<&str>, creds: &Credentials) -> Result<Vec<LxdImage>> {
    let path = match filter_type {
        Some(ft) => format!("/images/{}", validate_path_segment(ft, "filter_type")?),
        None => "/images".to_string(),
    };
    let response: ImagesListResponse = make_request("GET", &path, creds, None::<&()>)?;
    Ok(response.images)
}

/// Get details of a specific LXD container image.
///
/// # Arguments
/// * `image_id` - Image ID to retrieve
/// * `creds` - API credentials
///
/// # Returns
/// LxdImage information
pub fn get_image(image_id: &str, creds: &Credentials) -> Result<LxdImage> {
    let path = format!("/images/{}", validate_path_segment(image_id, "image_id")?);
    let v: serde_json::Value = make_request("GET", &path, creds, None::<&()>)?;
    parse_image_response(v)
}

/// Delete an LXD container image.
///
/// The image must be unlocked to be deleted.
/// This operation may require sudo OTP confirmation (428 response handling).
///
/// # Arguments
/// * `image_id` - Image ID to delete
/// * `creds` - API credentials
pub fn delete_image(image_id: &str, creds: &Credentials) -> Result<()> {
    let path = format!("/images/{}", validate_path_segment(image_id, "image_id")?);
    let _: serde_json::Value = make_destructive_request("DELETE", &path, creds, None::<&()>)?;
    Ok(())
}

/// Lock an LXD container image to prevent modification or deletion.
///
/// # Arguments
/// * `image_id` - Image ID to lock
/// * `creds` - API credentials
///
/// # Returns
/// Updated LxdImage information
pub fn lock_image(image_id: &str, creds: &Credentials) -> Result<LxdImage> {
    let path = format!("/images/{}/lock", validate_path_segment(image_id, "image_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_image_response(v)
}

/// Unlock an LXD container image to allow modification or deletion.
///
/// This operation may require sudo OTP confirmation (428 response handling).
///
/// # Arguments
/// * `image_id` - Image ID to unlock
/// * `creds` - API credentials
///
/// # Returns
/// Updated LxdImage information
pub fn unlock_image(image_id: &str, creds: &Credentials) -> Result<LxdImage> {
    let path = format!("/images/{}/unlock", validate_path_segment(image_id, "image_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_destructive_request("POST", &path, creds, Some(&body))?;
    parse_image_response(v)
}

/// Set the visibility of an LXD container image.
///
/// # Arguments
/// * `image_id` - Image ID to update
/// * `visibility` - New visibility: "private", "unlisted", or "public"
/// * `creds` - API credentials
///
/// # Returns
/// Updated LxdImage information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
///
/// // Make image public
/// set_image_visibility("img-abc123", "public", &creds)?;
///
/// // Make image private
/// set_image_visibility("img-abc123", "private", &creds)?;
/// ```
pub fn set_image_visibility(
    image_id: &str,
    visibility: &str,
    creds: &Credentials,
) -> Result<LxdImage> {
    let path = format!("/images/{}/visibility", validate_path_segment(image_id, "image_id")?);
    let body = serde_json::json!({
        "visibility": visibility
    });
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_image_response(v)
}

/// Grant access to an LXD container image for another API key.
///
/// The image visibility must be "unlisted" for this to take effect.
///
/// # Arguments
/// * `image_id` - Image ID to grant access to
/// * `trusted_api_key` - API key (public key) to grant access
/// * `creds` - API credentials
///
/// # Returns
/// Updated LxdImage information
pub fn grant_image_access(
    image_id: &str,
    trusted_api_key: &str,
    creds: &Credentials,
) -> Result<LxdImage> {
    let path = format!("/images/{}/grant", validate_path_segment(image_id, "image_id")?);
    let body = serde_json::json!({
        "api_key": trusted_api_key
    });
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_image_response(v)
}

/// Revoke access to an LXD container image from another API key.
///
/// # Arguments
/// * `image_id` - Image ID to revoke access from
/// * `trusted_api_key` - API key (public key) to revoke access
/// * `creds` - API credentials
///
/// # Returns
/// Updated LxdImage information
pub fn revoke_image_access(
    image_id: &str,
    trusted_api_key: &str,
    creds: &Credentials,
) -> Result<LxdImage> {
    let path = format!("/images/{}/revoke", validate_path_segment(image_id, "image_id")?);
    let body = serde_json::json!({
        "api_key": trusted_api_key
    });
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_image_response(v)
}

/// List API keys that have access to an LXD container image.
///
/// # Arguments
/// * `image_id` - Image ID to list trusted keys for
/// * `creds` - API credentials
///
/// # Returns
/// Vector of trusted API keys (public keys)
pub fn list_image_trusted(image_id: &str, creds: &Credentials) -> Result<Vec<String>> {
    let path = format!("/images/{}/trusted", validate_path_segment(image_id, "image_id")?);
    let response: TrustedKeysResponse = make_request("GET", &path, creds, None::<&()>)?;
    Ok(response.trusted_keys)
}

/// Transfer ownership of an LXD container image to another API key.
///
/// After transfer, the original owner loses ownership but may retain
/// access if they are in the trusted keys list.
///
/// # Arguments
/// * `image_id` - Image ID to transfer
/// * `to_api_key` - API key (public key) of the new owner
/// * `creds` - API credentials
///
/// # Returns
/// Updated LxdImage information
pub fn transfer_image(image_id: &str, to_api_key: &str, creds: &Credentials) -> Result<LxdImage> {
    let path = format!("/images/{}/transfer", validate_path_segment(image_id, "image_id")?);
    let body = serde_json::json!({
        "to_api_key": to_api_key
    });
    let v: serde_json::Value = make_destructive_request("POST", &path, creds, Some(&body))?;
    parse_image_response(v)
}

/// Spawn a new service from an LXD container image.
///
/// Creates a new running service based on the specified image.
///
/// # Arguments
/// * `image_id` - Image ID to spawn from
/// * `name` - Name for the new service
/// * `ports` - Optional list of ports to expose
/// * `bootstrap` - Optional bootstrap script to run after spawn
/// * `network_mode` - Optional network mode: "zerotrust" or "semitrusted"
/// * `creds` - API credentials
///
/// # Returns
/// SpawnFromImageResult with the new service information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
///
/// // Spawn with default options
/// let result = spawn_from_image("img-abc123", "my-service", None, None, None, &creds)?;
/// println!("Service URL: {}", result.url);
///
/// // Spawn with custom ports and bootstrap
/// let result = spawn_from_image(
///     "img-abc123",
///     "web-server",
///     Some(&[80, 443]),
///     Some("systemctl start nginx"),
///     Some("semitrusted"),
///     &creds
/// )?;
/// ```
pub fn spawn_from_image(
    image_id: &str,
    name: &str,
    ports: Option<&[u16]>,
    bootstrap: Option<&str>,
    network_mode: Option<&str>,
    creds: &Credentials,
) -> Result<SpawnFromImageResult> {
    let path = format!("/images/{}/spawn", validate_path_segment(image_id, "image_id")?);
    let mut body = serde_json::json!({});
    if !name.is_empty() {
        body["name"] = serde_json::json!(name);
    }
    if let Some(p) = ports {
        body["ports"] = serde_json::json!(p);
    }
    if let Some(b) = bootstrap {
        body["bootstrap"] = serde_json::json!(b);
    }
    if let Some(nm) = network_mode {
        body["network_mode"] = serde_json::json!(nm);
    }
    make_request("POST", &path, creds, Some(&body))
}

/// Clone an LXD container image to create a new image with a different name.
///
/// # Arguments
/// * `image_id` - Image ID to clone
/// * `name` - Name for the new image
/// * `description` - Optional description for the new image
/// * `creds` - API credentials
///
/// # Returns
/// New LxdImage information
pub fn clone_image(
    image_id: &str,
    name: &str,
    description: Option<&str>,
    creds: &Credentials,
) -> Result<LxdImage> {
    let path = format!("/images/{}/clone", validate_path_segment(image_id, "image_id")?);
    let mut body = serde_json::json!({});
    if !name.is_empty() {
        body["name"] = serde_json::json!(name);
    }
    if let Some(desc) = description {
        body["description"] = serde_json::json!(desc);
    }
    make_request("POST", &path, creds, Some(&body))
}

// =============================================================================
// Session API Functions
// =============================================================================

/// List all sessions for the authenticated account.
///
/// # Arguments
/// * `creds` - API credentials
///
/// # Returns
/// Vector of Session information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let sessions = list_sessions(&creds)?;
/// for session in sessions {
///     println!("{}: {} ({})", session.session_id, session.container_name, session.status);
/// }
/// ```
pub fn list_sessions(creds: &Credentials) -> Result<Vec<Session>> {
    let response: SessionsListResponse = make_request("GET", "/sessions", creds, None::<&()>)?;
    Ok(response.sessions)
}

/// Get details of a specific session.
///
/// # Arguments
/// * `session_id` - Session ID to retrieve
/// * `creds` - API credentials
///
/// # Returns
/// Session information
pub fn get_session(session_id: &str, creds: &Credentials) -> Result<Session> {
    let path = format!("/sessions/{}", validate_path_segment(session_id, "session_id")?);
    let v: serde_json::Value = make_request("GET", &path, creds, None::<&()>)?;
    parse_session_response(v, session_id)
}

/// Create a new interactive session.
///
/// # Arguments
/// * `language` - Programming language/shell (e.g., "bash", "python")
/// * `creds` - API credentials
/// * `opts` - Optional session creation options
///
/// # Returns
/// Created Session information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
///
/// // Create a basic bash session
/// let session = create_session("bash", &creds, None)?;
///
/// // Create a session with options
/// let opts = SessionCreateOptions {
///     network_mode: Some("semitrusted".to_string()),
///     tmux: Some(true),
///     ..Default::default()
/// };
/// let session = create_session("bash", &creds, Some(opts))?;
/// ```
pub fn create_session(
    language: &str,
    creds: &Credentials,
    opts: Option<SessionCreateOptions>,
) -> Result<Session> {
    let mut body = serde_json::json!({
        "language": language
    });

    if let Some(opts) = opts {
        if let Some(network_mode) = opts.network_mode {
            body["network_mode"] = serde_json::json!(network_mode);
        }
        if let Some(shell) = opts.shell {
            body["shell"] = serde_json::json!(shell);
        }
        if let Some(vcpu) = opts.vcpu {
            body["vcpu"] = serde_json::json!(vcpu);
        }
        if opts.tmux == Some(true) {
            body["multiplexer"] = serde_json::json!("tmux");
        } else if opts.screen == Some(true) {
            body["multiplexer"] = serde_json::json!("screen");
        }
        if let Some(audit) = opts.audit {
            body["audit"] = serde_json::json!(audit);
        }
        if let Some(input_files) = opts.input_files {
            if !input_files.is_empty() {
                body["input_files"] = serde_json::json!(input_files);
            }
        }
        with_os(&mut body, opts.os.as_deref())?;
    }

    make_request("POST", "/sessions", creds, Some(&body))
}

/// Delete (terminate) a session.
///
/// # Arguments
/// * `session_id` - Session ID to delete
/// * `creds` - API credentials
pub fn delete_session(session_id: &str, creds: &Credentials) -> Result<()> {
    let path = format!("/sessions/{}", validate_path_segment(session_id, "session_id")?);
    let _: serde_json::Value = make_request("DELETE", &path, creds, None::<&()>)?;
    Ok(())
}

/// Freeze a session to save resources while preserving state.
///
/// Frozen sessions can be unfrozen later to resume work.
///
/// # Arguments
/// * `session_id` - Session ID to freeze
/// * `creds` - API credentials
///
/// # Returns
/// Updated Session information
pub fn freeze_session(session_id: &str, creds: &Credentials) -> Result<Session> {
    let path = format!("/sessions/{}/freeze", validate_path_segment(session_id, "session_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_session_response(v, session_id)
}

/// Unfreeze a frozen session to resume work.
///
/// # Arguments
/// * `session_id` - Session ID to unfreeze
/// * `creds` - API credentials
///
/// # Returns
/// Updated Session information
pub fn unfreeze_session(session_id: &str, creds: &Credentials) -> Result<Session> {
    let path = format!("/sessions/{}/unfreeze", validate_path_segment(session_id, "session_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_session_response(v, session_id)
}

/// Boost a session's resources with an optional target vCPU count (1-8).
///
/// Memory is derived from vCPU: vcpu * 2048MB.
///
/// # Arguments
/// * `session_id` - Session ID to boost
/// * `vcpu` - Optional target vCPU count (1-8); omits `vcpu` from body when `None`
/// * `creds` - API credentials
///
/// # Returns
/// Updated Session information
pub fn boost_session_with_vcpu(
    session_id: &str,
    vcpu: Option<u32>,
    creds: &Credentials,
) -> Result<Session> {
    let path = format!("/sessions/{}/boost", validate_path_segment(session_id, "session_id")?);
    let body = match vcpu {
        Some(n) => {
            if !(1..=8).contains(&n) {
                return Err(UnsandboxError::InvalidInput {
                    label: "vcpu",
                    value: format!("{} (must be between 1 and 8)", n),
                });
            }
            serde_json::json!({ "vcpu": n })
        }
        None => serde_json::json!({}),
    };
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_session_response(v, session_id)
}

/// Boost a session's resources (increase vCPU and memory).
///
/// Memory is derived from vCPU: vcpu * 2048MB.
///
/// # Arguments
/// * `session_id` - Session ID to boost
/// * `creds` - API credentials
///
/// # Returns
/// Updated Session information
pub fn boost_session(session_id: &str, creds: &Credentials) -> Result<Session> {
    boost_session_with_vcpu(session_id, None, creds)
}

/// Remove boost from a session (return to base resources).
///
/// # Arguments
/// * `session_id` - Session ID to unboost
/// * `creds` - API credentials
///
/// # Returns
/// Updated Session information
pub fn unboost_session(session_id: &str, creds: &Credentials) -> Result<Session> {
    let path = format!("/sessions/{}/unboost", validate_path_segment(session_id, "session_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_session_response(v, session_id)
}

/// Execute a shell command in a session.
///
/// # Arguments
/// * `session_id` - Session ID to execute command in
/// * `command` - Command to execute
/// * `creds` - API credentials
///
/// # Returns
/// ShellResult with output and exit code
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let result = shell_session("session-123", "ls -la", &creds)?;
/// println!("Output: {}", result.output);
/// println!("Exit code: {}", result.exit_code);
/// ```
pub fn shell_session(session_id: &str, command: &str, creds: &Credentials) -> Result<ShellResult> {
    let sid = validate_path_segment(session_id, "session_id")?;
    let path = format!("/sessions/{}/execute", sid);
    let body = serde_json::json!({
        "language": "bash",
        "code": command
    });
    // POST /sessions/:id/execute answers 202 {"job_id", "status": "pending"};
    // poll our job to a terminal status so callers receive real output.
    let raw: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    let has_output = ["stdout", "output"]
        .iter()
        .any(|k| raw.get(*k).map_or(false, |v| !v.is_null()));
    let status = raw.get("status").and_then(|v| v.as_str()).unwrap_or("");
    let is_pending = matches!(status, "pending" | "running" | "queued");
    let job_id = raw
        .get("job_id")
        .and_then(|v| v.as_str())
        .unwrap_or("")
        .to_string();
    if !job_id.is_empty() && (!has_output || is_pending) {
        validate_path_segment(&job_id, "job_id")?;
        let exec = wait_for_job(&job_id, creds, None)?;
        return Ok(ShellResult {
            output: exec.output,
            exit_code: exec.exit_code,
        });
    }
    Ok(serde_json::from_value(raw)?)
}

// =============================================================================
// Service API Functions
// =============================================================================

/// List all services for the authenticated account.
///
/// # Arguments
/// * `creds` - API credentials
///
/// # Returns
/// Vector of Service information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let services = list_services(&creds)?;
/// for service in services {
///     println!("{}: {} ({}) - {}", service.service_id, service.name, service.status, service.url);
/// }
/// ```
pub fn list_services(creds: &Credentials) -> Result<Vec<Service>> {
    let response: ServicesListResponse = make_request("GET", "/services", creds, None::<&()>)?;
    Ok(response.services)
}

/// Create a new persistent service.
///
/// # Arguments
/// * `name` - Service name (used in URL: name.on.unsandbox.com)
/// * `ports` - Ports to expose
/// * `bootstrap` - Bootstrap script content to run on startup
/// * `creds` - API credentials
/// * `opts` - Optional service creation options
///
/// # Returns
/// Created Service information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
///
/// // Create a simple web service
/// let service = create_service(
///     "myapp",
///     &[8080],
///     "python3 -m http.server 8080",
///     &creds,
///     None
/// )?;
/// println!("Service URL: {}", service.url);
///
/// // Create with options
/// let opts = ServiceCreateOptions {
///     network_mode: Some("semitrusted".to_string()),
///     vcpu: Some(2),
///     domains: Some(vec!["example.com".to_string()]),
///     ..Default::default()
/// };
/// let service = create_service("myapp", &[80, 443], bootstrap, &creds, Some(opts))?;
/// ```
pub fn create_service(
    name: &str,
    ports: &[u16],
    bootstrap: &str,
    creds: &Credentials,
    opts: Option<ServiceCreateOptions>,
) -> Result<Service> {
    let mut body = serde_json::json!({
        "name": name,
        "ports": ports,
        "bootstrap": bootstrap
    });

    if let Some(opts) = opts {
        if let Some(network_mode) = opts.network_mode {
            body["network_mode"] = serde_json::json!(network_mode);
        }
        if let Some(vcpu) = opts.vcpu {
            body["vcpu"] = serde_json::json!(vcpu);
        }
        if let Some(domains) = opts.domains {
            body["custom_domains"] = serde_json::json!(domains);
        }
        if bootstrap.is_empty() {
            if let Some(opt_bootstrap) = opts.bootstrap {
                if !opt_bootstrap.is_empty() {
                    body["bootstrap"] = serde_json::json!(opt_bootstrap);
                }
            }
        }
        if let Some(bootstrap_url) = opts.bootstrap_url {
            if !bootstrap_url.is_empty() {
                body["bootstrap"] = serde_json::json!(bootstrap_url);
            }
        }
        if let Some(unfreeze_on_demand) = opts.unfreeze_on_demand {
            body["unfreeze_on_demand"] = serde_json::json!(unfreeze_on_demand);
        }
        if let Some(input_files) = opts.input_files {
            if !input_files.is_empty() {
                body["input_files"] = serde_json::json!(input_files);
            }
        }
        if let Some(service_type) = opts.service_type {
            if !service_type.is_empty() {
                body["service_type"] = serde_json::json!(service_type);
            }
        }
        with_os(&mut body, opts.os.as_deref())?;
    }

    make_request("POST", "/services", creds, Some(&body))
}

/// Get details of a specific service.
///
/// # Arguments
/// * `service_id` - Service ID to retrieve
/// * `creds` - API credentials
///
/// # Returns
/// Service information
pub fn get_service(service_id: &str, creds: &Credentials) -> Result<Service> {
    let path = format!("/services/{}", validate_path_segment(service_id, "service_id")?);
    let v: serde_json::Value = make_request("GET", &path, creds, None::<&()>)?;
    parse_service_response(v, service_id)
}

/// Update a service's configuration.
///
/// # Arguments
/// * `service_id` - Service ID to update
/// * `creds` - API credentials
/// * `opts` - Update options (name, ports, domains, vcpu)
///
/// # Returns
/// Updated Service information
pub fn update_service(
    service_id: &str,
    creds: &Credentials,
    opts: ServiceUpdateOptions,
) -> Result<Service> {
    let path = format!("/services/{}", validate_path_segment(service_id, "service_id")?);
    let mut body = serde_json::Map::new();

    if let Some(name) = opts.name {
        body.insert("name".to_string(), serde_json::json!(name));
    }
    if let Some(ports) = opts.ports {
        body.insert("ports".to_string(), serde_json::json!(ports));
    }
    if let Some(domains) = opts.domains {
        body.insert("custom_domains".to_string(), serde_json::json!(domains));
    }
    if let Some(vcpu) = opts.vcpu {
        body.insert("vcpu".to_string(), serde_json::json!(vcpu));
    }

    make_request("PATCH", &path, creds, Some(&serde_json::Value::Object(body)))
}

/// Delete (destroy) a service.
///
/// This operation may require sudo OTP confirmation (428 response handling).
///
/// # Arguments
/// * `service_id` - Service ID to delete
/// * `creds` - API credentials
pub fn delete_service(service_id: &str, creds: &Credentials) -> Result<()> {
    let path = format!("/services/{}", validate_path_segment(service_id, "service_id")?);
    let _: serde_json::Value = make_destructive_request("DELETE", &path, creds, None::<&()>)?;
    Ok(())
}

/// Freeze a service to save resources while preserving state.
///
/// # Arguments
/// * `service_id` - Service ID to freeze
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
pub fn freeze_service(service_id: &str, creds: &Credentials) -> Result<Service> {
    let path = format!("/services/{}/freeze", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Unfreeze a frozen service to resume operation.
///
/// # Arguments
/// * `service_id` - Service ID to unfreeze
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
pub fn unfreeze_service(service_id: &str, creds: &Credentials) -> Result<Service> {
    let path = format!("/services/{}/unfreeze", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Lock a service to prevent modifications.
///
/// # Arguments
/// * `service_id` - Service ID to lock
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
pub fn lock_service(service_id: &str, creds: &Credentials) -> Result<Service> {
    let path = format!("/services/{}/lock", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Unlock a service to allow modifications.
///
/// This operation may require sudo OTP confirmation (428 response handling).
///
/// # Arguments
/// * `service_id` - Service ID to unlock
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
pub fn unlock_service(service_id: &str, creds: &Credentials) -> Result<Service> {
    let path = format!("/services/{}/unlock", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({});
    let v: serde_json::Value = make_destructive_request("POST", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Set the unfreeze_on_demand flag for a service.
///
/// When enabled, the service will automatically unfreeze when it receives
/// an incoming HTTP request while frozen.
///
/// # Arguments
/// * `service_id` - Service ID to update
/// * `enabled` - Whether to enable automatic unfreezing on demand
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
pub fn set_unfreeze_on_demand(service_id: &str, enabled: bool, creds: &Credentials) -> Result<Service> {
    let path = format!("/services/{}", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({
        "unfreeze_on_demand": enabled
    });
    let v: serde_json::Value = make_request("PATCH", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Set show_freeze_page flag for a service (`PATCH /services/{id}`).
///
/// # Arguments
/// * `service_id` - Service ID to update
/// * `enabled` - Whether to show the freeze page when the service is frozen
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
pub fn set_show_freeze_page(service_id: &str, enabled: bool, creds: &Credentials) -> Result<Service> {
    let path = format!("/services/{}", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({
        "show_freeze_page": enabled
    });
    let v: serde_json::Value = make_request("PATCH", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Update custom domains for a service (`PUT /services/{id}/domains`).
///
/// # Arguments
/// * `service_id` - Service ID to update
/// * `action` - One of `"custom_domains"`, `"add"`, or `"remove"`
/// * `domains` - Domain names (trimmed, empty entries dropped)
/// * `creds` - API credentials
pub fn update_service_domains(
    service_id: &str,
    action: &str,
    domains: &[String],
    creds: &Credentials,
) -> Result<serde_json::Value> {
    let sid = validate_path_segment(service_id, "service_id")?;
    let cleaned: Vec<String> = domains
        .iter()
        .map(|d| d.trim().to_string())
        .filter(|d| !d.is_empty())
        .collect();
    if matches!(action, "add" | "remove") && cleaned.is_empty() {
        return Err(UnsandboxError::InvalidInput {
            label: "domains",
            value: String::new(),
        });
    }
    let body = match action {
        "custom_domains" => serde_json::json!({ "custom_domains": cleaned }),
        "add" => serde_json::json!({ "add": cleaned }),
        "remove" => serde_json::json!({ "remove": cleaned }),
        _ => {
            return Err(UnsandboxError::InvalidInput {
                label: "action",
                value: action.to_string(),
            });
        }
    };
    let path = format!("/services/{}/domains", sid);
    make_request("PUT", &path, creds, Some(&body))
}

/// Get bootstrap logs for a service.
///
/// # Arguments
/// * `service_id` - Service ID to get logs for
/// * `all` - If true, get all logs; if false, get last 9000 lines
/// * `creds` - API credentials
///
/// # Returns
/// Log content as string
pub fn get_service_logs(service_id: &str, all: bool, creds: &Credentials) -> Result<String> {
    let sid = validate_path_segment(service_id, "service_id")?;
    let path = if all {
        format!("/services/{}/logs?all=true", sid)
    } else {
        format!("/services/{}/logs", sid)
    };

    #[derive(Deserialize)]
    struct LogsResponse {
        #[serde(default)]
        log: String,
        #[serde(default)]
        logs: String,
    }

    let response: LogsResponse = make_request("GET", &path, creds, None::<&()>)?;
    if !response.log.is_empty() {
        Ok(response.log)
    } else {
        Ok(response.logs)
    }
}

/// Get environment vault status (or environment map if returned) for a service.
///
/// # Arguments
/// * `service_id` - Service ID to get env for
/// * `creds` - API credentials
///
/// # Returns
/// HashMap of vault status fields or environment variable key-value pairs
pub fn get_service_env(service_id: &str, creds: &Credentials) -> Result<HashMap<String, String>> {
    let sid = validate_path_segment(service_id, "service_id")?;
    let path = format!("/services/{}/env", sid);
    let response: serde_json::Value = make_request("GET", &path, creds, None::<&()>)?;
    let mut out = HashMap::new();
    let map = response
        .get("env")
        .and_then(|v| v.as_object())
        .or_else(|| response.as_object());
    if let Some(obj) = map {
        for (k, v) in obj {
            let s = v
                .as_str()
                .map(|s| s.to_string())
                .unwrap_or_else(|| v.to_string());
            out.insert(k.clone(), s);
        }
    }
    Ok(out)
}

/// Set environment variables for a service.
///
/// # Arguments
/// * `service_id` - Service ID to set env for
/// * `env` - HashMap of environment variable key-value pairs
/// * `creds` - API credentials
pub fn set_service_env(
    service_id: &str,
    env: &HashMap<String, String>,
    creds: &Credentials,
) -> Result<()> {
    let path = format!("/services/{}/env", validate_path_segment(service_id, "service_id")?);

    // Convert to .env format
    let content: String = env
        .iter()
        .map(|(k, v)| format!("{}={}", k, v))
        .collect::<Vec<_>>()
        .join("\n");

    // Use PUT with text/plain content type
    let client = reqwest::blocking::Client::builder().redirect(reqwest::redirect::Policy::none())
        .timeout(Duration::from_secs(120))
        .build()?;

    let url = format!("{}{}", api_base(), path);
    let timestamp = get_timestamp();
    let signature = sign_request(&creds.secret_key, timestamp, "PUT", &path, &content);

    let response = client
        .put(&url)
        .header("Authorization", format!("Bearer {}", creds.public_key))
        .header("X-Timestamp", timestamp.to_string())
        .header("X-Signature", signature)
        .header("Content-Type", "text/plain")
        .header("User-Agent", "un-rust-sync/2.0")
        .body(content)
        .send()?;

    let status = response.status().as_u16();
    if status < 200 || status >= 300 {
        let retry_hdr = retry_after_header(response.headers());
        let response_text = response.text()?;
        return Err(api_error(status, response_text, retry_hdr));
    }

    Ok(())
}

/// Delete environment variables for a service.
///
/// # Arguments
/// * `service_id` - Service ID to delete env for
/// * `keys` - List of environment variable keys to delete
/// * `creds` - API credentials
pub fn delete_service_env(
    service_id: &str,
    keys: &[&str],
    creds: &Credentials,
) -> Result<()> {
    let path = format!("/services/{}/env", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({
        "keys": keys
    });
    let _: serde_json::Value = make_request("DELETE", &path, creds, Some(&body))?;
    Ok(())
}

/// Export environment variables for a service in .env format.
///
/// # Arguments
/// * `service_id` - Service ID to export env for
/// * `creds` - API credentials
///
/// # Returns
/// Environment variables in .env format string
pub fn export_service_env(service_id: &str, creds: &Credentials) -> Result<String> {
    let sid = validate_path_segment(service_id, "service_id")?;
    let path = format!("/services/{}/env/export", sid);
    let body = serde_json::json!({});
    let response: EnvExportResponse = make_request("POST", &path, creds, Some(&body))?;
    Ok(response.env)
}

/// Redeploy a service with optional bootstrap command/URL, bootstrap content, and input files.
///
/// # Arguments
/// * `service_id` - Service ID to redeploy
/// * `bootstrap` - Optional bootstrap command or URL
/// * `bootstrap_content` - Optional bootstrap script content
/// * `input_files` - Optional files to upload (filename + base64-encoded content)
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
pub fn redeploy_service_with_options(
    service_id: &str,
    bootstrap: Option<&str>,
    bootstrap_content: Option<&str>,
    input_files: Option<&[InputFile]>,
    creds: &Credentials,
) -> Result<Service> {
    let path = format!("/services/{}/redeploy", validate_path_segment(service_id, "service_id")?);
    let mut body = serde_json::json!({});
    if let Some(b) = bootstrap {
        if !b.is_empty() {
            body["bootstrap"] = serde_json::json!(b);
        }
    }
    if let Some(bc) = bootstrap_content {
        if !bc.is_empty() {
            body["bootstrap_content"] = serde_json::json!(bc);
        }
    }
    if let Some(files) = input_files {
        if !files.is_empty() {
            body["input_files"] = serde_json::json!(files);
        }
    }
    let v: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Redeploy a service with a new bootstrap script.
///
/// # Arguments
/// * `service_id` - Service ID to redeploy
/// * `creds` - API credentials
/// * `input_files` - Optional files to upload (filename + base64-encoded content)
///
/// # Returns
/// Updated Service information
pub fn redeploy_service(
    service_id: &str,
    creds: &Credentials,
    input_files: Option<Vec<InputFile>>,
) -> Result<Service> {
    redeploy_service_with_options(service_id, None, None, input_files.as_deref(), creds)
}

/// Resize a service by changing its vCPU count.
///
/// # Arguments
/// * `service_id` - Service ID to resize
/// * `vcpu` - New vCPU count (1-8)
/// * `creds` - API credentials
///
/// # Returns
/// Updated Service information
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let service = resize_service("service-123", 4, &creds)?;
/// println!("Service now has {} vCPUs", service.vcpu);
/// ```
pub fn resize_service(service_id: &str, vcpu: u32, creds: &Credentials) -> Result<Service> {
    let sid = validate_path_segment(service_id, "service_id")?;
    let path = format!("/services/{}", sid);
    let body = serde_json::json!({
        "vcpu": vcpu
    });
    let v: serde_json::Value = make_request("PATCH", &path, creds, Some(&body))?;
    parse_service_response(v, service_id)
}

/// Execute a command in a service container.
///
/// # Arguments
/// * `service_id` - Service ID to execute command in
/// * `command` - Command to execute
/// * `creds` - API credentials
///
/// # Returns
/// ExecuteResult with output and exit code
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let result = execute_in_service("service-123", "ls -la /app", &creds)?;
/// println!("Output: {}", result.output);
/// ```
pub fn execute_in_service(
    service_id: &str,
    command: &str,
    creds: &Credentials,
) -> Result<ExecuteResult> {
    let path = format!("/services/{}/execute", validate_path_segment(service_id, "service_id")?);
    let body = serde_json::json!({
        "command": command,
        "timeout": 30000
    });
    // POST /services/:id/execute answers 202 {"job_id", "status": "pending"};
    // poll our job to a terminal status so callers receive real output.
    let raw: serde_json::Value = make_request("POST", &path, creds, Some(&body))?;
    let has_output = ["stdout", "output"]
        .iter()
        .any(|k| raw.get(*k).map_or(false, |v| !v.is_null()));
    let job_id = raw
        .get("job_id")
        .and_then(|v| v.as_str())
        .unwrap_or("")
        .to_string();
    if !job_id.is_empty() && !has_output {
        validate_path_segment(&job_id, "job_id")?;
        return wait_for_job(&job_id, creds, None);
    }
    let response: ExecuteResponse = serde_json::from_value(raw)?;
    Ok(execute_response_into_result(response))
}

// =============================================================================
// Service Fork & Cron API Functions
// =============================================================================

/// Optional fields for [`service_fork`]. `None`/empty fields are omitted.
#[derive(Debug, Clone, Default)]
pub struct ServiceForkOptions {
    /// Name for the fork
    pub name: Option<String>,
    /// Ports for the fork
    pub ports: Option<Vec<u16>>,
    /// vCPU count (1-8)
    pub vcpu: Option<u32>,
    /// Network mode: "zerotrust" or "semitrusted"
    pub network: Option<String>,
    /// Start the fork (false = create without starting)
    pub start: Option<bool>,
}

/// Body for POST /services/{id}/fork carrying only the fields given.
fn service_fork_body(opts: &ServiceForkOptions) -> serde_json::Value {
    let mut body = serde_json::Map::new();
    if let Some(name) = opts.name.as_deref().filter(|s| !s.is_empty()) {
        body.insert("name".into(), serde_json::json!(name));
    }
    if let Some(ports) = opts.ports.as_ref().filter(|p| !p.is_empty()) {
        body.insert("ports".into(), serde_json::json!(ports));
    }
    if let Some(vcpu) = opts.vcpu.filter(|v| *v > 0) {
        body.insert("vcpu".into(), serde_json::json!(vcpu));
    }
    if let Some(network) = opts.network.as_deref().filter(|s| !s.is_empty()) {
        body.insert("network_mode".into(), serde_json::json!(network));
    }
    if let Some(start) = opts.start {
        body.insert("start".into(), serde_json::json!(start));
    }
    serde_json::Value::Object(body)
}

/// Body for PUT /services/{id}/cron: one entry (+ max_unattended when given).
fn service_cron_set_body(schedule: &str, command: &str, max_unattended: Option<u32>) -> serde_json::Value {
    let mut body = serde_json::json!({
        "entries": [{"schedule": schedule, "command": command}]
    });
    if let Some(n) = max_unattended {
        body["max_unattended"] = serde_json::json!(n);
    }
    body
}

/// Body for PUT /services/{id}/cron that re-reads /etc/crontabs/root in the service.
fn service_cron_sync_body(max_unattended: Option<u32>) -> serde_json::Value {
    let mut body = serde_json::json!({"sync_crontab": true});
    if let Some(n) = max_unattended {
        body["max_unattended"] = serde_json::json!(n);
    }
    body
}

// =============================================================================
// Billing Helpers (buy credit, invoices)
// =============================================================================

/// Supported invoice payment methods and their minimum amount in USD.
const INVOICE_MINIMUMS: &[(&str, f64)] = &[
    ("CARD", 20.0),
    ("BTC", 20.0),
    ("LTC", 10.0),
    ("XMR", 10.0),
    ("DOGE", 10.0),
];

/// Buy-credit page URL: `{portal}/buy-credit?key={percent-encoded public_key}`,
/// or `{portal}/buy-credit` when `public_key` is empty. Portal base is
/// UNSANDBOX_PORTAL_URL (default https://unsandbox.com, trailing slash stripped).
pub fn buy_credit_url(public_key: &str) -> String {
    if public_key.is_empty() {
        format!("{}/buy-credit", portal_base())
    } else {
        format!("{}/buy-credit?key={}", portal_base(), pct_encode(public_key))
    }
}

/// Validate an invoice request; returns the uppercased payment method.
fn validate_invoice(amount_usd: f64, payment_method: &str, public_key: Option<&str>) -> Result<String> {
    let method = payment_method.trim().to_uppercase();
    let method = if method.is_empty() { "CARD".to_string() } else { method };
    let minimum = INVOICE_MINIMUMS
        .iter()
        .find(|(m, _)| *m == method)
        .map(|(_, min)| *min)
        .ok_or_else(|| UnsandboxError::InvalidInput {
            label: "payment_method (supported: CARD, BTC, LTC, XMR, DOGE)",
            value: payment_method.to_string(),
        })?;
    if !(amount_usd >= minimum) {
        return Err(UnsandboxError::InvalidInput {
            label: "amount_usd (minimum: CARD/BTC 20, LTC/XMR/DOGE 10)",
            value: format!("{} {}", amount_usd, method),
        });
    }
    if method == "CARD" && public_key.map_or(true, |k| k.is_empty()) {
        return Err(UnsandboxError::InvalidInput {
            label: "public_key (required for CARD payments)",
            value: String::new(),
        });
    }
    Ok(method)
}

/// Body for POST {portal}/api/invoices.
fn invoice_body(amount_usd: f64, method: &str, public_key: Option<&str>) -> serde_json::Value {
    let mut body = serde_json::json!({
        "amount_usd": amount_usd,
        "payment_method": method,
    });
    if let Some(pk) = public_key.filter(|k| !k.is_empty()) {
        body["public_key"] = serde_json::json!(pk);
    }
    body
}

/// Validate optional fields for [`service_fork`].
fn validate_service_fork_options(opts: &ServiceForkOptions) -> Result<()> {
    if let Some(vcpu) = opts.vcpu {
        if !(1..=8).contains(&vcpu) {
            return Err(UnsandboxError::InvalidInput {
                label: "vcpu (must be 1-8)",
                value: vcpu.to_string(),
            });
        }
    }
    if let Some(ref network) = opts.network {
        if !network.is_empty() && network != "zerotrust" && network != "semitrusted" {
            return Err(UnsandboxError::InvalidInput {
                label: "network_mode (must be zerotrust or semitrusted)",
                value: network.clone(),
            });
        }
    }
    if let Some(ref ports) = opts.ports {
        for &p in ports {
            if p == 0 {
                return Err(UnsandboxError::InvalidInput {
                    label: "ports (must be 1-65535)",
                    value: p.to_string(),
                });
            }
        }
    }
    Ok(())
}

/// Fork a running service into a new service (POST /services/{id}/fork).
///
/// # Examples
/// ```ignore
/// let opts = ServiceForkOptions { name: Some("myapp-copy".into()), ..Default::default() };
/// let fork = service_fork("svc-123", &opts, &creds)?;
/// ```
pub fn service_fork(service_id: &str, opts: &ServiceForkOptions, creds: &Credentials) -> Result<serde_json::Value> {
    let path = format!("/services/{}/fork", validate_path_segment(service_id, "service_id")?);
    validate_service_fork_options(opts)?;
    make_request("POST", &path, creds, Some(&service_fork_body(opts)))
}

/// Get a service's cron state: entries, next run, unattended runs, paused,
/// recent runs (GET /services/{id}/cron).
pub fn service_cron_get(service_id: &str, creds: &Credentials) -> Result<serde_json::Value> {
    let path = format!("/services/{}/cron", validate_path_segment(service_id, "service_id")?);
    make_request("GET", &path, creds, None::<&()>)
}

/// Validate optional `max_unattended` value (must be in `1..=100` when present).
fn validate_max_unattended(max_unattended: Option<u32>) -> Result<()> {
    if let Some(n) = max_unattended {
        if !(1..=100).contains(&n) {
            return Err(UnsandboxError::InvalidInput {
                label: "max_unattended",
                value: n.to_string(),
            });
        }
    }
    Ok(())
}

/// Replace a service's cron entries with one schedule + command
/// (PUT /services/{id}/cron).
pub fn service_cron_set(
    service_id: &str,
    schedule: &str,
    command: &str,
    max_unattended: Option<u32>,
    creds: &Credentials,
) -> Result<serde_json::Value> {
    let path = format!("/services/{}/cron", validate_path_segment(service_id, "service_id")?);
    if schedule.is_empty() {
        return Err(UnsandboxError::InvalidInput { label: "schedule", value: String::new() });
    }
    if command.is_empty() {
        return Err(UnsandboxError::InvalidInput { label: "command", value: String::new() });
    }
    validate_max_unattended(max_unattended)?;
    make_request("PUT", &path, creds, Some(&service_cron_set_body(schedule, command, max_unattended)))
}

/// Load cron entries from /etc/crontabs/root in the service
/// (PUT /services/{id}/cron with `sync_crontab: true`).
pub fn service_cron_sync(
    service_id: &str,
    max_unattended: Option<u32>,
    creds: &Credentials,
) -> Result<serde_json::Value> {
    let path = format!("/services/{}/cron", validate_path_segment(service_id, "service_id")?);
    validate_max_unattended(max_unattended)?;
    make_request("PUT", &path, creds, Some(&service_cron_sync_body(max_unattended)))
}

/// Remove all cron entries from a service (DELETE /services/{id}/cron).
pub fn service_cron_clear(service_id: &str, creds: &Credentials) -> Result<serde_json::Value> {
    let path = format!("/services/{}/cron", validate_path_segment(service_id, "service_id")?);
    make_request("DELETE", &path, creds, None::<&()>)
}

/// Get the authenticated key's account state (GET /keys/self): paid, billing,
/// balance_usd, concurrency_max, features, free_allowance, buy_credit_url, fund, ...
pub fn keys_self(creds: &Credentials) -> Result<serde_json::Value> {
    make_request("GET", "/keys/self", creds, None::<&()>)
}

/// Create a credit invoice on our portal (POST {portal}/api/invoices, no HMAC auth).
///
/// `payment_method` defaults to CARD when empty; supported: CARD, BTC, LTC, XMR,
/// DOGE. Minimums: CARD/BTC 20 USD, LTC/XMR/DOGE 10 USD. CARD requires `public_key`.
pub fn create_invoice(amount_usd: f64, payment_method: &str, public_key: Option<&str>) -> Result<serde_json::Value> {
    let method = validate_invoice(amount_usd, payment_method, public_key)?;
    let body = invoice_body(amount_usd, &method, public_key);
    let client = Client::builder().redirect(reqwest::redirect::Policy::none()).timeout(Duration::from_secs(120)).build()?;
    let response = client
        .post(format!("{}/api/invoices", portal_base()))
        .header("Content-Type", "application/json")
        .header("User-Agent", "un-rust-sync/2.0")
        .body(serde_json::to_string(&body)?)
        .send()?;
    let status = response.status().as_u16();
    let retry_hdr = retry_after_header(response.headers());
    let text = response.text()?;
    if !(200..300).contains(&status) {
        return Err(api_error(status, text, retry_hdr));
    }
    Ok(serde_json::from_str(&text)?)
}

// =============================================================================
// Key Validation API Functions
// =============================================================================

/// Validate API keys.
///
/// # Arguments
/// * `creds` - API credentials to validate
///
/// # Returns
/// KeysValid with validation result and account info
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let result = validate_keys(&creds)?;
/// if result.valid {
///     println!("Keys valid for account: {}", result.account_id);
/// } else {
///     println!("Invalid keys: {}", result.error);
/// }
/// ```
pub fn validate_keys(creds: &Credentials) -> Result<KeysValid> {
    // Note: This endpoint is on the portal, not the API
    let client = reqwest::blocking::Client::builder().redirect(reqwest::redirect::Policy::none())
        .timeout(Duration::from_secs(30))
        .build()?;

    let url = format!("{}/keys/validate", api_base());
    let path = "/keys/validate";
    let timestamp = get_timestamp();
    let body_str = "";
    let signature = sign_request(&creds.secret_key, timestamp, "POST", path, body_str);

    let response = client
        .post(url)
        .header("Authorization", format!("Bearer {}", creds.public_key))
        .header("X-Timestamp", timestamp.to_string())
        .header("X-Signature", signature)
        .header("Content-Type", "application/json")
        .header("User-Agent", "un-rust-sync/2.0")
        .body("")
        .send()?;

    let status = response.status().as_u16();
    let retry_hdr = retry_after_header(response.headers());
    let response_text = response.text()?;

    if status < 200 || status >= 300 {
        return Err(api_error(status, response_text, retry_hdr));
    }

    let result: KeysValid = serde_json::from_str(&response_text)?;
    Ok(result)
}

// =============================================================================
// PaaS Logs API Functions
// =============================================================================

/// Options for fetching logs.
#[derive(Debug, Default)]
pub struct LogsFetchOptions {
    /// Number of lines to fetch (1-10000)
    pub lines: Option<u32>,
    /// Time window ("1m", "5m", "1h", "1d")
    pub since: Option<String>,
    /// Optional filter pattern
    pub grep: Option<String>,
    /// Optional minimum level (debug, info, notice, warning, err, crit, alert, emerg)
    pub level: Option<String>,
}

/// Response from logs fetch.
#[derive(Debug, Clone, Deserialize)]
pub struct LogsEntry {
    /// Log source
    #[serde(default)]
    pub source: String,
    /// Log line content
    #[serde(default)]
    pub line: String,
    /// Timestamp
    #[serde(default)]
    pub timestamp: String,
}

/// Percent-encode a query value (RFC 3986 unreserved characters pass through).
fn pct_encode(v: &str) -> String {
    let mut out = String::new();
    for b in v.bytes() {
        if b.is_ascii_alphanumeric() || b"-_.~".contains(&b) {
            out.push(b as char);
        } else {
            out.push_str(&format!("%{:02X}", b));
        }
    }
    out
}

/// Portal path for a log source: "/logs/{source}" (+ "/stream").
fn logs_path(source: &str, stream: bool) -> Result<String> {
    let raw = if source.is_empty() { "all" } else { source };
    let normalized = match raw {
        "all" | "api" | "portal" => raw.to_string(),
        _ if raw.starts_with("pool/") => {
            let node = validate_path_segment(&raw[5..], "pool node")?;
            format!("pool/{}", node)
        }
        _ => {
            return Err(UnsandboxError::InvalidInput {
                label: "log source",
                value: source.to_string(),
            });
        }
    };
    if stream {
        Ok(format!("/logs/{}/stream", normalized))
    } else {
        Ok(format!("/logs/{}", normalized))
    }
}

/// Append "key=value" (percent-encoded) for every non-empty value.
fn logs_query(url: &mut String, params: &[(&str, Option<&str>)]) {
    for (k, v) in params {
        if let Some(v) = v {
            if v.is_empty() { continue; }
            url.push(if url.contains('?') { '&' } else { '?' });
            url.push_str(k);
            url.push('=');
            url.push_str(&pct_encode(v));
        }
    }
}

/// Signed GET to the portal. HMAC covers the path only (server verifies
/// conn.request_path, no query string).
///
/// Our blocking client applies `timeout` per operation (send, then each body
/// read), so a 120s timeout bounds batch requests and also acts as an idle
/// read timeout in streaming mode: a half-open SSE connection errors out and
/// our caller reconnects instead of hanging forever. Streaming mode also sends
/// `Accept: text/event-stream` and pins HTTP/1.1.
fn portal_get(path: &str, url: &str, creds: &Credentials, stream: bool) -> Result<reqwest::blocking::Response> {
    let mut builder = Client::builder()
        .redirect(reqwest::redirect::Policy::none())
        .connect_timeout(Duration::from_secs(30))
        .timeout(Some(Duration::from_secs(120)));
    if stream {
        builder = builder.http1_only();
    }
    let client = builder.build()?;
    let timestamp = get_timestamp();
    let signature = sign_request(&creds.secret_key, timestamp, "GET", path, "");
    let mut req = client
        .get(url)
        .header("Authorization", format!("Bearer {}", creds.public_key))
        .header("X-Timestamp", timestamp.to_string())
        .header("X-Signature", signature)
        .header("User-Agent", "un-rust-sync/2.0");
    if stream {
        req = req.header("Accept", "text/event-stream");
    }
    Ok(req.send()?)
}

/// Fetch raw JSON from {PORTAL}/logs/{source}.
/// Returns (status, body text, Retry-After seconds).
fn logs_fetch_raw(source: &str, lines: u32, since: Option<&str>, grep: Option<&str>, level: Option<&str>, creds: &Credentials) -> Result<(u16, String, Option<u64>)> {
    let path = logs_path(source, false)?;
    let mut url = format!("{}{}?lines={}", portal_base(), path, lines);
    logs_query(&mut url, &[("since", since), ("grep", grep), ("level", level)]);
    let resp = portal_get(&path, &url, creds, false)?;
    let status = resp.status().as_u16();
    let retry_hdr = retry_after_header(resp.headers());
    Ok((status, resp.text()?, retry_hdr))
}

/// Turn a portal logs response into entries: single source {"source","lines":["..."]}
/// or all {"sources":[...],"lines":[{"source","line"}]}.
fn parse_logs_response(body: &str) -> Result<Vec<LogsEntry>> {
    let v: serde_json::Value = serde_json::from_str(body)?;
    let src = v.get("source").and_then(|s| s.as_str()).unwrap_or("").to_string();
    let mut out = vec![];
    if let Some(arr) = v.get("lines").and_then(|l| l.as_array()) {
        for item in arr {
            if let Some(line) = item.as_str() {
                out.push(LogsEntry { source: src.clone(), line: line.to_string(), timestamp: String::new() });
            } else if item.is_object() {
                out.push(LogsEntry {
                    source: item.get("source").and_then(|s| s.as_str()).unwrap_or("").to_string(),
                    line: item.get("line").and_then(|s| s.as_str()).unwrap_or("").to_string(),
                    timestamp: String::new(),
                });
            }
        }
    }
    Ok(out)
}

/// Fetch batch logs from the portal: GET {UNSANDBOX_PORTAL_URL}/logs/{source}.
///
/// Requires a partner API key with log access enabled.
///
/// # Arguments
/// * `source` - Log source ("all", "api", "portal", "pool/cammy", "pool/ai")
/// * `opts` - Fetch options (can be None for defaults)
/// * `creds` - API credentials
///
/// # Examples
/// ```ignore
/// let creds = resolve_credentials(None, None, None)?;
/// let opts = LogsFetchOptions { lines: Some(100), since: Some("1h".to_string()), ..Default::default() };
/// for entry in logs_fetch("all", Some(opts), &creds)? {
///     println!("[{}] {}", entry.source, entry.line);
/// }
/// ```
pub fn logs_fetch(source: &str, opts: Option<LogsFetchOptions>, creds: &Credentials) -> Result<Vec<LogsEntry>> {
    let opts = opts.unwrap_or_default();
    let lines = opts.lines.unwrap_or(100).clamp(1, 10000);
    let (status, body, retry_hdr) = logs_fetch_raw(source, lines, opts.since.as_deref(), opts.grep.as_deref(), opts.level.as_deref(), creds)?;
    if !(200..300).contains(&status) {
        return Err(api_error(status, body, retry_hdr));
    }
    parse_logs_response(&body)
}

/// Callback function for streaming logs.
pub type LogCallback = fn(source: &str, line: &str);

/// Stream logs via Server-Sent Events from {UNSANDBOX_PORTAL_URL}/logs/{source}/stream.
///
/// Blocks until the stream closes (one connection; the CLI reconnects).
/// Each `data: {"source","line"}` event calls `callback(source, line)`.
///
/// # Examples
/// ```ignore
/// fn handle_log(source: &str, line: &str) { println!("[{}] {}", source, line); }
/// logs_stream("all", "", handle_log, &creds)?;
/// ```
pub fn logs_stream(source: &str, grep: &str, callback: LogCallback, creds: &Credentials) -> Result<()> {
    let path = logs_path(source, true)?;
    let mut url = format!("{}{}", portal_base(), path);
    logs_query(&mut url, &[("grep", Some(grep))]);
    let resp = portal_get(&path, &url, creds, true)?;
    let status = resp.status().as_u16();
    if !(200..300).contains(&status) {
        let retry_hdr = retry_after_header(resp.headers());
        return Err(api_error(status, resp.text()?, retry_hdr));
    }
    read_sse(resp, source, &mut |s, l| callback(s, l));
    Ok(())
}

/// Read SSE events until EOF or a read error; returns true on clean EOF.
fn read_sse<R: io::Read>(resp: R, default_source: &str, on_line: &mut dyn FnMut(&str, &str)) -> bool {
    let reader = BufReader::new(resp);
    for line in reader.lines() {
        let line = match line { Ok(l) => l, Err(_) => return false };
        let Some(data) = line.strip_prefix("data:") else { continue };
        let data = data.trim_start();
        if data.is_empty() || data == ":keepalive" { continue; }
        match serde_json::from_str::<serde_json::Value>(data) {
            Ok(v) if v.is_object() => {
                if let Some(l) = v.get("line").and_then(|x| x.as_str()) {
                    let src = v.get("source").and_then(|x| x.as_str()).unwrap_or(default_source);
                    on_line(src, l);
                }
            }
            _ => on_line(default_source, data),
        }
    }
    true
}

// -----------------------------------------------------------------------------
// `un paas logs` (CLI_SPEC.md "PaaS Logs Command")
// -----------------------------------------------------------------------------

fn paas_cursor_path() -> Option<PathBuf> {
    env::var("HOME").ok().filter(|h| !h.is_empty()).map(|h| PathBuf::from(h).join(".unsandbox").join("paas_log_cursor"))
}

/// Cursor path: `--cursor-file PATH` when given, else ~/.unsandbox/paas_log_cursor
/// (None when HOME is unset/empty and no --cursor-file was given).
fn resolve_paas_cursor_path(cursor_file: Option<&str>) -> Option<PathBuf> {
    match cursor_file {
        Some(c) if !c.is_empty() => {
            let p = PathBuf::from(c);
            if p.is_absolute() { Some(p) } else { env::current_dir().ok().map(|d| d.join(p)).or_else(|| Some(PathBuf::from(c))) }
        }
        _ => paas_cursor_path(),
    }
}

/// Seconds since the last successful fetch as "Ns" (minimum 5s), or None.
/// Refuses to read a symlinked cursor file.
fn read_paas_cursor(cursor_file: Option<&str>) -> Option<String> {
    let ts: i64 = read_private_nofollow(&resolve_paas_cursor_path(cursor_file)?).ok()?.trim().parse().ok()?;
    if ts <= 0 { return None; }
    let ago = (get_timestamp() as i64 - ts).max(5);
    Some(format!("{}s", ago))
}

/// Record "now" as the cursor: atomic 0600 write, refuses symlinks. Creates
/// ~/.unsandbox (0700) only for our default path; the parent directory of a
/// user-specified --cursor-file is never created or chmodded.
fn write_paas_cursor(cursor_file: Option<&str>) {
    let custom = cursor_file.map_or(false, |c| !c.is_empty());
    if let Some(p) = resolve_paas_cursor_path(cursor_file) {
        if !custom {
            if let Some(dir) = p.parent() {
                if ensure_private_dir(dir).is_err() {
                    return;
                }
            }
        }
        let _ = write_private_atomic(&p, format!("{}\n", get_timestamp()).as_bytes());
    }
}

fn paas_usage() {
    eprintln!("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.");
}

fn paas_logs_help() {
    eprintln!("Usage: un paas logs [options]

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

Examples:
  un paas logs                             # last 100 lines from all sources
  un paas logs --api --lines 500           # last 500 API log lines
  un paas logs --portal --grep error       # portal logs matching 'error'
  un paas logs --pool cammy --since 1h     # cammy pool logs from last hour
  un paas logs -l warning                  # warnings and above from all sources
  un paas logs --follow                    # follow all logs in real-time
  un paas logs --follow -l warning         # follow warnings+ in real-time

Requires a partner API key with log access enabled.");
}

/// `un paas ...` entry point; `args` starts after "paas".
fn cmd_paas(args: &[String]) -> i32 {
    let Some(sub) = args.first() else { paas_usage(); return 1; };
    if sub != "logs" {
        eprintln!("Error: Unknown paas command '{}'\nRun 'un paas' for available commands.", sub);
        return 1;
    }
    cmd_paas_logs(&args[1..])
}

fn cmd_paas_logs(args: &[String]) -> i32 {
    let mut source = String::from("all");
    let mut lines: u32 = 100;
    let mut since: Option<String> = None;
    let mut grep: Option<String> = None;
    let mut level: Option<String> = None;
    let (mut follow, mut json, mut help) = (false, false, false);
    let (mut pk, mut sk, mut account): (Option<String>, Option<String>, Option<usize>) = (None, None, None);
    let mut cursor_file: Option<String> = None;
    let mut i = 0;
    let next = |i: &mut usize| -> Option<String> { if *i + 1 < args.len() { *i += 1; Some(args[*i].clone()) } else { None } };
    while i < args.len() {
        match args[i].as_str() {
            "-p" => { if let Some(v) = next(&mut i) { pk = Some(v); } }
            "-k" => { if let Some(v) = next(&mut i) { sk = Some(v); } }
            "--account" => {
                match next(&mut i) {
                    Some(v) => match v.parse::<usize>() {
                        Ok(n) => account = Some(n),
                        Err(_) => {
                            eprintln!(
                                "Error: invalid --account '{}' (expected non-negative integer)",
                                v
                            );
                            return 1;
                        }
                    },
                    None => {
                        eprintln!("Error: --account requires a non-negative integer");
                        return 1;
                    }
                }
            }
            "--source" => { if let Some(v) = next(&mut i) { source = v; } }
            "--all" => source = "all".into(),
            "--api" => source = "api".into(),
            "--portal" => source = "portal".into(),
            "--pool" => { if let Some(v) = next(&mut i) { source = format!("pool/{}", v); } }
            "--lines" | "-n" => { if let Some(v) = next(&mut i) { lines = v.parse::<i64>().unwrap_or(0).clamp(1, 10000) as u32; } }
            "--since" => { if let Some(v) = next(&mut i) { since = Some(v); } }
            "--grep" => { if let Some(v) = next(&mut i) { grep = Some(v); } }
            "--level" | "-l" => { if let Some(v) = next(&mut i) { level = Some(v); } }
            "--follow" | "-f" => follow = true,
            "--json" => json = true,
            "--cursor-file" => { if let Some(v) = next(&mut i) { if !v.is_empty() { cursor_file = Some(v); } } }
            "-h" | "--help" => help = true,
            other => {
                if let Some(v) = other.strip_prefix("--account=") {
                    match v.parse::<usize>() {
                        Ok(n) => account = Some(n),
                        Err(_) => {
                            eprintln!(
                                "Error: invalid --account '{}' (expected non-negative integer)",
                                v
                            );
                            return 1;
                        }
                    }
                } else if let Some(v) = other.strip_prefix("--cursor-file=") {
                    if !v.is_empty() { cursor_file = Some(v.to_string()); }
                }
            }
        }
        i += 1;
    }
    if help { paas_logs_help(); return 0; }

    let creds = match resolve_credentials(pk.as_deref(), sk.as_deref(), account) {
        Ok(c) if !c.public_key.is_empty() => c,
        _ => {
            eprintln!("Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key");
            return 1;
        }
    };

    if follow {
        return stream_paas_logs(&creds, &source, grep.as_deref(), level.as_deref());
    }
    if let Err(e) = logs_path(&source, false) {
        eprintln!("Error: {}", e);
        return 1;
    }
    let since = since.or_else(|| read_paas_cursor(cursor_file.as_deref())).unwrap_or_else(|| "5m".to_string());
    let (status, body, retry_hdr) = match logs_fetch_raw(&source, lines, Some(&since), grep.as_deref(), level.as_deref(), &creds) {
        Ok(r) => r,
        Err(e) => { eprintln!("Error: Network error fetching logs: {}", e); return 1; }
    };
    if status != 200 {
        eprintln!("Error: {}", api_error(status, body, retry_hdr));
        return 1;
    }
    write_paas_cursor(cursor_file.as_deref());
    if json { println!("{}", body); return 0; }
    let is_all = body.contains("\"sources\"");
    match parse_logs_response(&body) {
        Ok(entries) => {
            for e in entries {
                if is_all && !e.source.is_empty() {
                    println!("\x1b[36m{:<12}\x1b[0m {}", e.source, e.line);
                } else {
                    println!("{}", e.line);
                }
            }
            0
        }
        Err(_) => { eprintln!("Error: Invalid response format"); 1 }
    }
}

/// Follow {PORTAL}/logs/{source}/stream; reconnects (2s doubling to 30s) with
/// since= covering the gap, fresh signature per connection. 401/403 is fatal.
fn stream_paas_logs(creds: &Credentials, source: &str, grep: Option<&str>, level: Option<&str>) -> i32 {
    let path = match logs_path(source, true) {
        Ok(p) => p,
        Err(e) => {
            eprintln!("Error: {}", e);
            return 1;
        }
    };
    let mut base_url = format!("{}{}", portal_base(), path);
    logs_query(&mut base_url, &[("grep", grep), ("level", level)]);
    eprintln!("Streaming {} logs... (Ctrl+C to stop)", source);
    let mut delay: u64 = 2;
    let mut last_recv: u64 = 0;
    let mut reconnect = false;
    let mut rate_limited: u32 = 0;
    loop {
        let mut url = base_url.clone();
        if reconnect && last_recv > 0 {
            let gap = (get_timestamp().saturating_sub(last_recv) + 5).max(10);
            url.push(if url.contains('?') { '&' } else { '?' });
            url.push_str(&format!("since={}s", gap));
        }
        let connected_at = get_timestamp();
        let resp = match portal_get(&path, &url, creds, true) {
            Ok(r) => r,
            Err(e) => {
                if reconnect {
                    thread::sleep(Duration::from_secs(delay));
                    delay = (delay * 2).min(30);
                    continue;
                }
                eprintln!("Error: Stream error: {}", e);
                return 1;
            }
        };
        let status = resp.status().as_u16();
        if status == 429 {
            let hdr = retry_after_header(resp.headers());
            let err = api_error(status, resp.text().unwrap_or_default(), hdr);
            rate_limited += 1;
            if rate_limited > MAX_RATE_LIMIT_RETRIES {
                eprintln!("Error: {}", err);
                return 1;
            }
            thread::sleep(Duration::from_secs(rate_limit_delay(&err, rate_limited - 1)));
            reconnect = true;
            continue;
        }
        rate_limited = 0;
        if status == 200 {
            read_sse(resp, source, &mut |s, l| {
                println!("\x1b[36m{:<12}\x1b[0m {}", s, l);
                let _ = io::stdout().flush();
                last_recv = get_timestamp();
            });
        } else if status < 500 {
            // 401/403 and other client errors are fatal; surface our API's
            // message (and top-up link when credit is required).
            let hdr = retry_after_header(resp.headers());
            eprintln!("Error: {}", api_error(status, resp.text().unwrap_or_default(), hdr));
            return 1;
        }
        if get_timestamp().saturating_sub(connected_at) > 30 { delay = 2; }
        thread::sleep(Duration::from_secs(delay));
        delay = (delay * 2).min(30);
        reconnect = true;
    }
}

// =============================================================================
// Utility Functions
// =============================================================================

/// SDK version string
pub const SDK_VERSION: &str = "4.4.0";

/// Compute HMAC-SHA256 signature for a message.
///
/// # Arguments
/// * `secret_key` - Secret key for signing
/// * `message` - Message to sign
///
/// # Returns
/// Lowercase hex-encoded signature string
///
/// # Examples
/// ```ignore
/// let sig = hmac_sign("my-secret", "hello");
/// println!("Signature: {}", sig);
/// ```
pub fn hmac_sign(secret_key: &str, message: &str) -> String {
    let mut mac = HmacSha256::new_from_slice(secret_key.as_bytes())
        .expect("HMAC can take key of any size");
    mac.update(message.as_bytes());
    let result = mac.finalize();
    hex::encode(result.into_bytes())
}

/// Check if the API is reachable and responding.
///
/// # Returns
/// true if healthy, false otherwise
///
/// # Examples
/// ```ignore
/// if health_check() {
///     println!("API is healthy");
/// } else {
///     println!("API is unreachable");
/// }
/// ```
pub fn health_check() -> bool {
    let client = match reqwest::blocking::Client::builder().redirect(reqwest::redirect::Policy::none())
        .timeout(Duration::from_secs(10))
        .build()
    {
        Ok(c) => c,
        Err(_) => return false,
    };

    match client.get(format!("{}/health", api_base())).send() {
        Ok(resp) => resp.status().as_u16() == 200,
        Err(_) => false,
    }
}

/// Get the SDK version string.
///
/// # Returns
/// Version string (e.g., "4.4.0")
pub fn version() -> &'static str {
    SDK_VERSION
}

/// Thread-local storage for the last error message.
thread_local! {
    static LAST_ERROR: std::cell::RefCell<String> = const { std::cell::RefCell::new(String::new()) };
}

/// Set the last error message (internal use).
pub fn set_last_error(msg: &str) {
    LAST_ERROR.with(|e| {
        *e.borrow_mut() = msg.to_string();
    });
}

/// Get the last error message from the SDK.
///
/// # Returns
/// Last error message, or empty string if none
///
/// # Examples
/// ```ignore
/// if let Err(_) = some_operation() {
///     println!("Error: {}", last_error());
/// }
/// ```
pub fn last_error() -> String {
    LAST_ERROR.with(|e| e.borrow().clone())
}

// =============================================================================
// CLI Exit Codes
// =============================================================================

/// Exit code for success
pub const EXIT_SUCCESS: i32 = 0;
/// Exit code for general error
pub const EXIT_ERROR: i32 = 1;
/// Exit code for invalid arguments
pub const EXIT_INVALID_ARGS: i32 = 2;
/// Exit code for authentication error
pub const EXIT_AUTH_ERROR: i32 = 3;
/// Exit code for API error
pub const EXIT_API_ERROR: i32 = 4;
/// Exit code for timeout
pub const EXIT_TIMEOUT: i32 = 5;

// =============================================================================
// CLI Implementation
// =============================================================================

/// CLI options parsed from command line arguments
#[derive(Debug, Default)]
struct CliOptions {
    // Global options
    shell: Option<String>,         // -s, --shell
    env_vars: Vec<(String, String)>, // -e, --env
    files: Vec<String>,            // -f, --file
    file_paths: Vec<String>,       // -F, --file-path
    artifacts: bool,               // -a, --artifacts
    output_dir: Option<String>,    // -o, --output
    public_key: Option<String>,    // -p, --public-key
    secret_key: Option<String>,    // -k, --secret-key
    account_index: Option<usize>,  // --account N
    account_error: Option<String>, // --account error to report
    network: Option<String>,       // -n, --network
    vcpu: Option<u32>,             // -v, --vcpu
    yes: bool,                     // -y, --yes
    help: bool,                    // -h, --help

    // Command and positional args
    command: Option<String>,
    subcommand: Option<String>,
    positional: Vec<String>,

    // Session options
    session_list: bool,
    session_attach: Option<String>,
    session_kill: Option<String>,
    session_freeze: Option<String>,
    session_unfreeze: Option<String>,
    session_boost: Option<String>,
    session_unboost: Option<String>,
    session_snapshot: Option<String>,
    session_tmux: bool,
    session_screen: bool,
    snapshot_name: Option<String>,
    snapshot_hot: bool,
    audit: bool,

    // Service options
    service_list: bool,
    service_name: Option<String>,
    service_ports: Option<String>,
    service_domains: Option<String>,
    service_type: Option<String>,
    service_bootstrap: Option<String>,
    service_bootstrap_file: Option<String>,
    service_env_file: Option<String>,
    service_info: Option<String>,
    service_logs: Option<String>,
    service_tail: Option<String>,
    service_freeze: Option<String>,
    service_unfreeze: Option<String>,
    service_set_unfreeze_on_demand: Option<(String, bool)>,
    service_set_show_freeze_page: Option<(String, bool)>,
    service_unfreeze_on_demand: bool,
    service_destroy: Option<String>,
    service_lock: Option<String>,
    service_unlock: Option<String>,
    service_add_domain: Option<String>,
    service_remove_domain: Option<String>,
    service_set_domains: Option<String>,
    service_resize: Option<String>,
    service_redeploy: Option<String>,
    service_execute: Option<String>,
    service_execute_cmd: Option<String>,
    service_dump_bootstrap: Option<String>,
    service_dump_file: Option<String>,
    service_parse_error: Option<String>,
    service_snapshot: Option<String>,
    service_fork: Option<String>,
    service_no_start: bool,
    service_cron: Option<String>,
    service_cron_set: Option<(String, String, String)>,
    service_cron_sync: Option<String>,
    service_cron_clear: Option<String>,
    service_max_unattended: Option<u32>,
    service_json: bool,

    // Snapshot options
    snapshot_list: bool,
    snapshot_info: Option<String>,
    snapshot_delete: Option<String>,
    snapshot_lock: Option<String>,
    snapshot_unlock: Option<String>,
    snapshot_restore: Option<String>,
    snapshot_parse_error: Option<String>,
    snapshot_clone: Option<String>,
    clone_type: Option<String>,
    clone_name: Option<String>,
    clone_shell: Option<String>,
    clone_ports: Option<String>,

    // Image options
    image_list: bool,
    image_info: Option<String>,
    image_delete: Option<String>,
    image_lock: Option<String>,
    image_unlock: Option<String>,
    image_publish: Option<String>,
    image_source_type: Option<String>,
    image_visibility_id: Option<String>,
    image_visibility_mode: Option<String>,
    image_spawn: Option<String>,
    image_clone: Option<String>,
    image_name: Option<String>,
    image_ports: Option<String>,
    image_filter: Option<String>,          // --owned / --shared / --public
    image_description: Option<String>,     // --description D
    image_grant: Option<(String, Option<String>)>,      // --grant ID KEY
    image_revoke: Option<(String, Option<String>)>,     // --revoke ID KEY
    image_trusted: Option<String>,         // --trusted ID
    image_transfer: Option<(String, Option<String>)>,   // --transfer ID KEY

    // Languages options
    languages_json: bool,

    // Target OS (--os): normalized value, or the error to report
    os: Option<String>,
    os_error: Option<String>,
    pub vcpu_error: Option<String>,

    // Key options
    key_rotate: bool,       // key --rotate
    key_buy_credit: bool,        // key --buy-credit
    key_otp: Option<String>, // key --otp CODE
}

fn print_help() {
    println!("un - unsandbox.com CLI (Rust sync)

USAGE:
    un [OPTIONS] <source_file>           Execute code file
    un [OPTIONS] -s LANG 'code'          Execute inline code
    un session [OPTIONS]                 Interactive session
    un service [OPTIONS]                 Manage services
    un snapshot [OPTIONS]                Manage snapshots
    un image [OPTIONS]                   Manage images
    un key                               Check API key
    un key --buy-credit                  Buy credit in browser
    un key --rotate [--otp CODE]         Rotate API secret (sudo OTP)
    un languages [--json]                List supported languages

GLOBAL OPTIONS:
    -s, --shell LANG       Language for inline code execution
    -e, --env KEY=VAL      Set environment variable (can repeat)
    -f, --file FILE        Add input file to /tmp/
    -F, --file-path FILE   Add input file with path preserved
    -a, --artifacts        Return compiled artifacts
    -o, --output DIR       Output directory for artifacts
    -p, --public-key KEY   API public key
    -k, --secret-key KEY   API secret key
    --account N            Select account row N from accounts.csv (overrides env vars)
    -n, --network MODE     Network mode: zerotrust or semitrusted
    --os OS                Target OS: linux (default) or freebsd (execute, session, service)
    -v, --vcpu N           vCPU count (1-8)
    -y, --yes              Skip confirmation prompts
    -h, --help             Show this help

SESSION COMMANDS:
    un session                     Start interactive bash session
    un session --shell python3     Start Python REPL
    un session --tmux              Persistent session with tmux
    un session --screen            Persistent session with screen
    un session --list              List active sessions
    un session --attach ID         Reconnect to session
    un session --kill ID           Terminate session
    un session --freeze ID         Pause session
    un session --unfreeze ID       Resume session
    un session --boost ID          Add resources
    un session --unboost ID        Remove boost
    un session --snapshot ID       Create snapshot

SERVICE COMMANDS:
    un service --list                          List all services
    un service --name NAME --ports P [-f FILE] [--unfreeze-on-demand]  Create service
    un service --info ID                       Get service details
    un service --logs ID                       Get all logs
    un service --tail ID                       Get last 9000 lines
    un service --freeze ID                     Pause service
    un service --unfreeze ID                   Resume service
    un service --set-unfreeze-on-demand ID true|false  Set auto-unfreeze on HTTP request
    un service --auto-unfreeze ID              Enable auto-unfreeze on HTTP request
    un service --no-auto-unfreeze ID           Disable auto-unfreeze
    un service --show-freeze-page ID           Show freeze page when frozen (default)
    un service --no-show-freeze-page ID        Return JSON error when frozen
    un service --destroy ID                    Delete service
    un service --lock ID                       Prevent deletion
    un service --unlock ID                     Allow deletion
    un service --add-domain ID --domains D     Add custom domains
    un service --remove-domain ID --domains D  Remove custom domains
    un service --set-domains ID --domains D    Replace all custom domains
    un service --execute ID 'cmd'              Run command
    un service --dump-bootstrap ID [FILE]      Dump bootstrap script (--dump-file FILE)
    un service --redeploy ID [-f FILE]          Re-run bootstrap
    un service --snapshot ID                   Create snapshot
    un service --fork ID [--name N] [--ports P] [-v N] [-n MODE] [--no-start] [--json]  Fork service
    un service --cron ID [--json]              Show cron entries and run state
    un service --cron-set ID "SCHED" "CMD" [--max-unattended N] [--json]  Set cron entry
    un service --cron-sync ID [--max-unattended N] [--json]               Sync /etc/crontabs/root
    un service --cron-clear ID [--json]        Remove all cron entries
    un service env status ID                   Show vault status
    un service env set ID                      Set env vars
    un service env export ID                   Export env vars
    un service env delete ID                   Delete vault

SNAPSHOT COMMANDS:
    un snapshot --list             List all snapshots
    un snapshot --info ID          Get snapshot details
    un snapshot --delete ID        Delete snapshot
    un snapshot --lock ID          Prevent deletion
    un snapshot --unlock ID        Allow deletion
    un snapshot --restore ID       Restore snapshot
    un snapshot --clone ID         Clone snapshot

IMAGE COMMANDS:
    un image --list                        List all images
    un image --owned                       List images you own
    un image --shared                      List images shared with you
    un image --public                      List public images
    un image --info ID                     Get image details
    un image --delete ID                   Delete an image
    un image --lock ID                     Lock image to prevent deletion
    un image --unlock ID                   Unlock image
    un image --publish ID --source-type T [--name N] [--description D]
                                           Publish from service/snapshot
    un image --visibility ID MODE          Set visibility (private/unlisted/public)
    un image --grant ID KEY                Grant access to API key
    un image --revoke ID KEY               Revoke access from API key
    un image --trusted ID                  List trusted API keys
    un image --transfer ID KEY             Transfer ownership
    un image --spawn ID --name NAME        Spawn service from image
    un image --clone ID --name NAME [--description D]
                                           Clone an image

LANGUAGES COMMAND:
    un languages                   List supported languages (one per line)
    un languages --json            List as JSON array

EXAMPLES:
    un script.py                   Execute Python script
    un -s bash 'echo hello'        Run inline bash command
    un -n semitrusted crawler.py   Execute with network access
    un session --tmux              Start persistent session
    un service --name web --ports 80 --bootstrap 'python -m http.server 80'
");
}

fn set_os(opts: &mut CliOptions, value: &str) {
    match normalize_os(value) {
        Ok(os) => opts.os = Some(os),
        Err(_) => {
            opts.os_error = Some(format!("invalid --os '{}' (expected linux or freebsd)", value));
        }
    }
}

fn parse_args(args: &[String]) -> CliOptions {
    let mut opts = CliOptions::default();
    let mut i = 1; // Skip program name

    while i < args.len() {
        let arg = &args[i];

        match arg.as_str() {
            "-h" | "--help" => {
                opts.help = true;
                i += 1;
            }
            "-s" | "--shell" => {
                if i + 1 < args.len() {
                    opts.shell = Some(args[i + 1].clone());
                    opts.clone_shell = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "-e" | "--env" => {
                if i + 1 < args.len() {
                    let kv = &args[i + 1];
                    if let Some(pos) = kv.find('=') {
                        let key = kv[..pos].to_string();
                        let val = kv[pos + 1..].to_string();
                        opts.env_vars.push((key, val));
                    }
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "-f" | "--file" => {
                if i + 1 < args.len() {
                    opts.files.push(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "-F" | "--file-path" => {
                if i + 1 < args.len() {
                    opts.file_paths.push(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "-a" | "--artifacts" => {
                opts.artifacts = true;
                i += 1;
            }
            "-o" | "--output" => {
                if i + 1 < args.len() {
                    opts.output_dir = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "-p" | "--public-key" => {
                if i + 1 < args.len() {
                    opts.public_key = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "-k" | "--secret-key" => {
                if i + 1 < args.len() {
                    opts.secret_key = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--rotate" => {
                opts.key_rotate = true;
                i += 1;
            }
            "--buy-credit" => {
                opts.key_buy_credit = true;
                i += 1;
            }
            "--otp" => {
                if i + 1 < args.len() {
                    opts.key_otp = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--account" => {
                if i + 1 < args.len() {
                    let raw = &args[i + 1];
                    match raw.parse::<usize>() {
                        Ok(n) => {
                            opts.account_index = Some(n);
                            opts.account_error = None;
                        }
                        Err(_) => {
                            opts.account_error = Some(format!(
                                "invalid --account '{}' (expected non-negative integer)",
                                raw
                            ));
                        }
                    }
                    i += 2;
                } else {
                    opts.account_error =
                        Some("--account requires a non-negative integer".to_string());
                    i += 1;
                }
            }
            s if s.starts_with("--account=") => {
                let raw = &s["--account=".len()..];
                match raw.parse::<usize>() {
                    Ok(n) => {
                        opts.account_index = Some(n);
                        opts.account_error = None;
                    }
                    Err(_) => {
                        opts.account_error = Some(format!(
                            "invalid --account '{}' (expected non-negative integer)",
                            raw
                        ));
                    }
                }
                i += 1;
            }
            "-n" | "--network" => {
                if i + 1 < args.len() {
                    opts.network = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.network = Some(String::new());
                    i += 1;
                }
            }
            s if s.starts_with("--network=") => {
                opts.network = Some(s["--network=".len()..].to_string());
                i += 1;
            }
            "--os" => {
                if i + 1 < args.len() {
                    set_os(&mut opts, &args[i + 1]);
                    i += 2;
                } else {
                    opts.os_error = Some("--os requires a value: linux or freebsd".to_string());
                    i += 1;
                }
            }
            s if s.starts_with("--os=") => {
                set_os(&mut opts, &s["--os=".len()..]);
                i += 1;
            }
            "-v" | "--vcpu" => {
                if i + 1 < args.len() {
                    let raw = &args[i + 1];
                    match raw.parse::<u32>() {
                        Ok(n) if (1..=8).contains(&n) => {
                            opts.vcpu = Some(n);
                            opts.vcpu_error = None;
                        }
                        _ => {
                            opts.vcpu_error = Some(format!(
                                "invalid {} '{}' (expected integer 1-8)",
                                arg, raw
                            ));
                        }
                    }
                    i += 2;
                } else {
                    opts.vcpu_error = Some(format!("{} requires an integer between 1 and 8", arg));
                    i += 1;
                }
            }
            s if s.starts_with("--vcpu=") => {
                let raw = &s["--vcpu=".len()..];
                match raw.parse::<u32>() {
                    Ok(n) if (1..=8).contains(&n) => {
                        opts.vcpu = Some(n);
                        opts.vcpu_error = None;
                    }
                    _ => {
                        opts.vcpu_error = Some(format!(
                            "invalid --vcpu '{}' (expected integer 1-8)",
                            raw
                        ));
                    }
                }
                i += 1;
            }
            "-y" | "--yes" => {
                opts.yes = true;
                i += 1;
            }
            "-l" | "--list" => {
                // Used by session, service, snapshot, image
                opts.session_list = true;
                opts.service_list = true;
                opts.snapshot_list = true;
                opts.image_list = true;
                i += 1;
            }
            "--attach" => {
                if i + 1 < args.len() {
                    opts.session_attach = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--kill" => {
                if i + 1 < args.len() {
                    opts.session_kill = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--freeze" => {
                if i + 1 < args.len() {
                    // Context-dependent: session or service
                    opts.session_freeze = Some(args[i + 1].clone());
                    opts.service_freeze = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--unfreeze" => {
                if i + 1 < args.len() {
                    opts.session_unfreeze = Some(args[i + 1].clone());
                    opts.service_unfreeze = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--unfreeze-on-demand" => {
                opts.service_unfreeze_on_demand = true;
                i += 1;
            }
            "--set-unfreeze-on-demand" => {
                if i + 2 < args.len() && !args[i + 1].is_empty() {
                    let id = args[i + 1].clone();
                    match args[i + 2].to_ascii_lowercase().as_str() {
                        "true" | "1" => {
                            opts.service_set_unfreeze_on_demand = Some((id, true));
                        }
                        "false" | "0" => {
                            opts.service_set_unfreeze_on_demand = Some((id, false));
                        }
                        _ => {
                            opts.service_parse_error = Some(format!(
                                "--set-unfreeze-on-demand requires true or false, got '{}'",
                                args[i + 2]
                            ));
                        }
                    }
                    i += 3;
                } else {
                    opts.service_parse_error = Some(
                        "--set-unfreeze-on-demand requires ID and true|false".to_string(),
                    );
                    i += 1;
                }
            }
            "--auto-unfreeze" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_set_unfreeze_on_demand = Some((args[i + 1].clone(), true));
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--auto-unfreeze requires a service ID".to_string());
                    i += 1;
                }
            }
            "--no-auto-unfreeze" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_set_unfreeze_on_demand = Some((args[i + 1].clone(), false));
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--no-auto-unfreeze requires a service ID".to_string());
                    i += 1;
                }
            }
            "--show-freeze-page" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_set_show_freeze_page = Some((args[i + 1].clone(), true));
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--show-freeze-page requires a service ID".to_string());
                    i += 1;
                }
            }
            "--no-show-freeze-page" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_set_show_freeze_page = Some((args[i + 1].clone(), false));
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--no-show-freeze-page requires a service ID".to_string());
                    i += 1;
                }
            }
            "--boost" => {
                if i + 1 < args.len() {
                    opts.session_boost = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--unboost" => {
                if i + 1 < args.len() {
                    opts.session_unboost = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--tmux" => {
                opts.session_tmux = true;
                i += 1;
            }
            "--screen" => {
                opts.session_screen = true;
                i += 1;
            }
            "--snapshot" => {
                if i + 1 < args.len() {
                    opts.session_snapshot = Some(args[i + 1].clone());
                    opts.service_snapshot = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--snapshot-name" => {
                if i + 1 < args.len() {
                    opts.snapshot_name = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--hot" => {
                opts.snapshot_hot = true;
                i += 1;
            }
            "--audit" => {
                opts.audit = true;
                i += 1;
            }
            "--name" => {
                if i + 1 < args.len() {
                    opts.service_name = Some(args[i + 1].clone());
                    opts.clone_name = Some(args[i + 1].clone());
                    opts.image_name = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--ports" => {
                if i + 1 < args.len() {
                    opts.service_ports = Some(args[i + 1].clone());
                    opts.clone_ports = Some(args[i + 1].clone());
                    opts.image_ports = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_ports = Some(String::new());
                    i += 1;
                }
            }
            s if s.starts_with("--ports=") => {
                let val = s["--ports=".len()..].to_string();
                opts.service_ports = Some(val.clone());
                opts.clone_ports = Some(val.clone());
                opts.image_ports = Some(val);
                i += 1;
            }
            "--domains" => {
                if i + 1 < args.len() {
                    opts.service_domains = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error = Some("--domains requires a value".to_string());
                    i += 1;
                }
            }
            "--add-domain" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() {
                    opts.service_add_domain = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error = Some("--add-domain requires a service ID".to_string());
                    i += 1;
                }
            }
            "--remove-domain" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() {
                    opts.service_remove_domain = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error = Some("--remove-domain requires a service ID".to_string());
                    i += 1;
                }
            }
            "--set-domains" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() {
                    opts.service_set_domains = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error = Some("--set-domains requires a service ID".to_string());
                    i += 1;
                }
            }
            "--type" => {
                if i + 1 < args.len() {
                    opts.service_type = Some(args[i + 1].clone());
                    opts.clone_type = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--bootstrap" => {
                if i + 1 < args.len() {
                    opts.service_bootstrap = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--bootstrap-file" => {
                if i + 1 < args.len() {
                    opts.service_bootstrap_file = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--env-file" => {
                if i + 1 < args.len() {
                    opts.service_env_file = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--info" => {
                if i + 1 < args.len() {
                    opts.service_info = Some(args[i + 1].clone());
                    opts.snapshot_info = Some(args[i + 1].clone());
                    opts.image_info = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--logs" => {
                if i + 1 < args.len() {
                    opts.service_logs = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--tail" => {
                if i + 1 < args.len() {
                    opts.service_tail = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--destroy" => {
                if i + 1 < args.len() {
                    opts.service_destroy = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--lock" => {
                if i + 1 < args.len() {
                    opts.service_lock = Some(args[i + 1].clone());
                    opts.snapshot_lock = Some(args[i + 1].clone());
                    opts.image_lock = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--unlock" => {
                if i + 1 < args.len() {
                    opts.service_unlock = Some(args[i + 1].clone());
                    opts.snapshot_unlock = Some(args[i + 1].clone());
                    opts.image_unlock = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--resize" => {
                if i + 1 < args.len() {
                    opts.service_resize = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--redeploy" => {
                if i + 1 < args.len() {
                    opts.service_redeploy = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--execute" => {
                if i + 1 < args.len() {
                    opts.service_execute = Some(args[i + 1].clone());
                    if i + 2 < args.len() && !args[i + 2].starts_with('-') {
                        opts.service_execute_cmd = Some(args[i + 2].clone());
                        i += 3;
                    } else {
                        i += 2;
                    }
                } else {
                    i += 1;
                }
            }
            "--dump-bootstrap" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_dump_bootstrap = Some(args[i + 1].clone());
                    if i + 2 < args.len()
                        && !args[i + 2].is_empty()
                        && !args[i + 2].starts_with('-')
                    {
                        if opts.service_dump_file.is_none() {
                            opts.service_dump_file = Some(args[i + 2].clone());
                        }
                        i += 3;
                    } else {
                        i += 2;
                    }
                } else {
                    opts.service_parse_error =
                        Some("--dump-bootstrap requires a service ID".to_string());
                    i += 1;
                }
            }
            "--dump-file" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() {
                    opts.service_dump_file = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--dump-file requires a file path".to_string());
                    i += 1;
                }
            }
            "--fork" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_fork = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--fork requires a service ID".to_string());
                    i += 1;
                }
            }
            s if s.starts_with("--fork=") => {
                let val = &s["--fork=".len()..];
                if val.is_empty() {
                    opts.service_parse_error =
                        Some("--fork requires a service ID".to_string());
                } else {
                    opts.service_fork = Some(val.to_string());
                }
                i += 1;
            }
            "--no-start" => {
                opts.service_no_start = true;
                i += 1;
            }
            "--cron" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_cron = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--cron requires a service ID".to_string());
                    i += 1;
                }
            }
            s if s.starts_with("--cron=") => {
                let val = &s["--cron=".len()..];
                if val.is_empty() {
                    opts.service_parse_error =
                        Some("--cron requires a service ID".to_string());
                } else {
                    opts.service_cron = Some(val.to_string());
                }
                i += 1;
            }
            "--cron-set" => {
                if i + 3 < args.len() {
                    opts.service_cron_set = Some((
                        args[i + 1].clone(),
                        args[i + 2].clone(),
                        args[i + 3].clone(),
                    ));
                    i += 4;
                } else {
                    opts.service_parse_error = Some(
                        "usage: un service --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N]"
                            .to_string(),
                    );
                    i += 1;
                }
            }
            "--cron-sync" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_cron_sync = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--cron-sync requires a service ID".to_string());
                    i += 1;
                }
            }
            s if s.starts_with("--cron-sync=") => {
                let val = &s["--cron-sync=".len()..];
                if val.is_empty() {
                    opts.service_parse_error =
                        Some("--cron-sync requires a service ID".to_string());
                } else {
                    opts.service_cron_sync = Some(val.to_string());
                }
                i += 1;
            }
            "--cron-clear" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.service_cron_clear = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.service_parse_error =
                        Some("--cron-clear requires a service ID".to_string());
                    i += 1;
                }
            }
            s if s.starts_with("--cron-clear=") => {
                let val = &s["--cron-clear=".len()..];
                if val.is_empty() {
                    opts.service_parse_error =
                        Some("--cron-clear requires a service ID".to_string());
                } else {
                    opts.service_cron_clear = Some(val.to_string());
                }
                i += 1;
            }
            "--max-unattended" => {
                if i + 1 < args.len() {
                    match args[i + 1].parse::<u32>() {
                        Ok(n) if (1..=100).contains(&n) => {
                            opts.service_max_unattended = Some(n);
                        }
                        _ => {
                            opts.service_parse_error = Some(format!(
                                "--max-unattended must be an integer between 1 and 100 (got '{}')",
                                args[i + 1]
                            ));
                        }
                    }
                    i += 2;
                } else {
                    opts.service_parse_error = Some(
                        "--max-unattended must be an integer between 1 and 100 (got '')"
                            .to_string(),
                    );
                    i += 1;
                }
            }
            s if s.starts_with("--max-unattended=") => {
                let val = &s["--max-unattended=".len()..];
                match val.parse::<u32>() {
                    Ok(n) if (1..=100).contains(&n) => {
                        opts.service_max_unattended = Some(n);
                    }
                    _ => {
                        opts.service_parse_error = Some(format!(
                            "--max-unattended must be an integer between 1 and 100 (got '{}')",
                            val
                        ));
                    }
                }
                i += 1;
            }
            "--delete" => {
                if i + 1 < args.len() {
                    opts.snapshot_delete = Some(args[i + 1].clone());
                    opts.image_delete = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--restore" => {
                if i + 1 < args.len() && !args[i + 1].is_empty() && !args[i + 1].starts_with('-') {
                    opts.snapshot_restore = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    opts.snapshot_parse_error =
                        Some("--restore requires a snapshot ID".to_string());
                    i += 1;
                }
            }
            s if s.starts_with("--restore=") => {
                let val = &s["--restore=".len()..];
                if val.is_empty() {
                    opts.snapshot_parse_error =
                        Some("--restore requires a snapshot ID".to_string());
                } else {
                    opts.snapshot_restore = Some(val.to_string());
                }
                i += 1;
            }
            "--clone" => {
                if i + 1 < args.len() {
                    opts.snapshot_clone = Some(args[i + 1].clone());
                    opts.image_clone = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--json" => {
                opts.languages_json = true;
                opts.service_json = true;
                i += 1;
            }
            "--publish" => {
                if i + 1 < args.len() {
                    opts.image_publish = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--source-type" => {
                if i + 1 < args.len() {
                    opts.image_source_type = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--visibility" => {
                if i + 2 < args.len() {
                    opts.image_visibility_id = Some(args[i + 1].clone());
                    opts.image_visibility_mode = Some(args[i + 2].clone());
                    i += 3;
                } else if i + 1 < args.len() {
                    opts.image_visibility_id = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--spawn" => {
                if i + 1 < args.len() {
                    opts.image_spawn = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--owned" | "--shared" | "--public" => {
                opts.image_filter = Some(arg[2..].to_string());
                i += 1;
            }
            "--description" => {
                if i + 1 < args.len() {
                    opts.image_description = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--trusted" => {
                if i + 1 < args.len() {
                    opts.image_trusted = Some(args[i + 1].clone());
                    i += 2;
                } else {
                    i += 1;
                }
            }
            "--grant" | "--revoke" | "--transfer" => {
                // Two-value flags: ID then KEY.
                if i + 1 < args.len() {
                    let id = args[i + 1].clone();
                    let second = if i + 2 < args.len() && !args[i + 2].starts_with('-') {
                        Some(args[i + 2].clone())
                    } else {
                        None
                    };
                    let step = if second.is_some() { 3 } else { 2 };
                    let pair = Some((id, second));
                    match arg.as_str() {
                        "--grant" => opts.image_grant = pair,
                        "--revoke" => opts.image_revoke = pair,
                        _ => opts.image_transfer = pair,
                    }
                    i += step;
                } else {
                    i += 1;
                }
            }
            _ => {
                // Positional argument or subcommand
                if opts.command.is_none() && !arg.starts_with('-') {
                    match arg.as_str() {
                        "session" | "service" | "snapshot" | "image" | "key" | "env" | "languages" => {
                            if opts.command.is_some() {
                                opts.subcommand = Some(arg.clone());
                            } else {
                                opts.command = Some(arg.clone());
                            }
                        }
                        _ => {
                            opts.positional.push(arg.clone());
                        }
                    }
                } else if !arg.starts_with('-') {
                    opts.positional.push(arg.clone());
                }
                i += 1;
            }
        }
    }

    opts
}

fn get_credentials(opts: &CliOptions) -> Result<Credentials> {
    resolve_credentials(
        opts.public_key.as_deref(),
        opts.secret_key.as_deref(),
        opts.account_index,
    )
}

fn format_session_list(sessions: &[Session]) {
    if sessions.is_empty() {
        println!("No active sessions.");
        return;
    }
    println!("{:<40} {:<20} {:<10} {}", "ID", "NAME", "STATUS", "CREATED");
    for s in sessions {
        println!(
            "{:<40} {:<20} {:<10} {}",
            s.session_id, s.container_name, s.status, s.created_at
        );
    }
}

fn format_service_list(services: &[Service]) {
    if services.is_empty() {
        println!("No active services.");
        return;
    }
    println!("{:<40} {:<20} {:<10} {}", "ID", "NAME", "STATUS", "URL");
    for s in services {
        println!(
            "{:<40} {:<20} {:<10} {}",
            s.service_id, s.name, s.status, s.url
        );
    }
}

fn format_snapshot_list(snapshots: &[Snapshot]) {
    if snapshots.is_empty() {
        println!("No snapshots.");
        return;
    }
    println!("{:<40} {:<20} {:<10} {}", "ID", "NAME", "TYPE", "CREATED");
    for s in snapshots {
        println!(
            "{:<40} {:<20} {:<10} {}",
            s.snapshot_id, s.name, s.source_type, s.created_at
        );
    }
}

/// Build our extra `/execute` fields from CLI flags: `env` (`-e KEY=VAL`),
/// `input_files` (`-f` by basename, `-F` keeping its relative path; content
/// base64), `network_mode` (`-n`) and `vcpu` (`-v`).
fn build_execute_extras(opts: &CliOptions) -> std::result::Result<serde_json::Map<String, serde_json::Value>, String> {
    let mut extras = serde_json::Map::new();
    if !opts.env_vars.is_empty() {
        let env: serde_json::Map<String, serde_json::Value> = opts
            .env_vars
            .iter()
            .map(|(k, v)| (k.clone(), serde_json::Value::String(v.clone())))
            .collect();
        extras.insert("env".to_string(), serde_json::Value::Object(env));
    }
    let mut input_files: Vec<serde_json::Value> = Vec::new();
    for fpath in &opts.files {
        let path = std::path::Path::new(fpath);
        let data = std::fs::read(path).map_err(|e| format!("Cannot read file '{}': {}", fpath, e))?;
        let filename = path
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_else(|| fpath.clone());
        input_files.push(serde_json::json!({
            "filename": filename,
            "content": base64::engine::general_purpose::STANDARD.encode(&data)
        }));
    }
    for fpath in &opts.file_paths {
        let data = std::fs::read(fpath).map_err(|e| format!("Cannot read file '{}': {}", fpath, e))?;
        let mut filename = fpath.as_str();
        while let Some(rest) = filename.strip_prefix("./") {
            filename = rest;
        }
        input_files.push(serde_json::json!({
            "filename": filename,
            "content": base64::engine::general_purpose::STANDARD.encode(&data)
        }));
    }
    if !input_files.is_empty() {
        extras.insert("input_files".to_string(), serde_json::Value::Array(input_files));
    }
    if let Some(network) = opts.network.as_deref().filter(|s| !s.is_empty()) {
        extras.insert("network_mode".to_string(), serde_json::json!(network));
    }
    if let Some(vcpu) = opts.vcpu.filter(|v| *v > 0) {
        extras.insert("vcpu".to_string(), serde_json::json!(vcpu));
    }
    Ok(extras)
}

fn cmd_execute(opts: &CliOptions) -> i32 {
    let creds = match get_credentials(opts) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_AUTH_ERROR;
        }
    };

    // Determine language and code
    let (language, code) = if let Some(ref shell) = opts.shell {
        // Inline code: -s LANG 'code'
        let code = opts.positional.first().cloned().unwrap_or_default();
        (shell.clone(), code)
    } else if let Some(ref file) = opts.positional.first() {
        // File execution
        let lang = match detect_language(file) {
            Some(l) => l.to_string(),
            None => {
                eprintln!("Error: Cannot detect language from file: {}", file);
                return EXIT_INVALID_ARGS;
            }
        };
        let code = match fs::read_to_string(file) {
            Ok(c) => c,
            Err(e) => {
                eprintln!("Error: Cannot read file '{}': {}", file, e);
                return EXIT_ERROR;
            }
        };
        (lang, code)
    } else {
        eprintln!("Error: No source file or inline code provided");
        print_help();
        return EXIT_INVALID_ARGS;
    };

    // Execute the code
    // -e / -f / -F / -n / -v ride along on our /execute request
    let extras = match build_execute_extras(opts) {
        Ok(x) => x,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_ERROR;
        }
    };
    // -a / --artifacts, or -o DIR (implies artifacts): ask for artifacts and save them
    let want_artifacts = opts.artifacts || opts.output_dir.is_some();
    let outcome = if want_artifacts {
        execute_code_with_artifacts(&language, &code, opts.os.as_deref(), &extras, &creds)
            .map(|(result, raw)| (result, Some(raw)))
    } else {
        execute_code_with_extras(&language, &code, opts.os.as_deref(), &extras, &creds)
            .map(|result| (result, None))
    };
    match outcome {
        Ok((result, raw)) => {
            print!("{}", result.output);
            println!("---");
            println!("Exit code: {}", result.exit_code);
            println!("Execution time: {}ms", result.execution_time_ms);
            let artifacts_ok = match raw {
                Some(ref value) => save_artifacts(value, opts.output_dir.as_deref()),
                None => true,
            };
            if result.exit_code != 0 || !artifacts_ok {
                EXIT_ERROR
            } else {
                EXIT_SUCCESS
            }
        }
        Err(e) => {
            eprintln!("Error: {}", e);
            match e {
                UnsandboxError::Timeout(_) => EXIT_TIMEOUT,
                UnsandboxError::ApiError { .. } => EXIT_API_ERROR,
                UnsandboxError::NoCredentials => EXIT_AUTH_ERROR,
                _ => EXIT_ERROR,
            }
        }
    }
}

fn cmd_session(opts: &CliOptions) -> i32 {
    let creds = match get_credentials(opts) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_AUTH_ERROR;
        }
    };

    // Handle session subcommands
    if opts.session_list {
        match list_sessions(&creds) {
            Ok(sessions) => {
                format_session_list(&sessions);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.session_attach {
        match get_session(id, &creds) {
            Ok(session) => {
                println!("Session: {}", session.session_id);
                println!("Container: {}", session.container_name);
                println!("Status: {}", session.status);
                println!("Shell: {}", session.shell);
                println!("\nNote: Interactive attach requires terminal support not available in this SDK.");
                println!("Use 'un session --attach {}' with the C CLI for full functionality.", id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.session_kill {
        match delete_session(id, &creds) {
            Ok(()) => {
                println!("Session {} terminated.", id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.session_freeze {
        match freeze_session(id, &creds) {
            Ok(session) => {
                println!("Session {} frozen.", session.session_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.session_unfreeze {
        match unfreeze_session(id, &creds) {
            Ok(session) => {
                println!("Session {} unfrozen.", session.session_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.session_boost {
        match boost_session_with_vcpu(id, opts.vcpu, &creds) {
            Ok(session) => {
                println!("Session {} boosted.", session.session_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.session_unboost {
        match unboost_session(id, &creds) {
            Ok(session) => {
                println!("Session {} unboosted.", session.session_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.session_snapshot {
        match session_snapshot(id, &creds, opts.snapshot_name.as_deref(), opts.snapshot_hot) {
            Ok(snapshot) => {
                println!("Snapshot created: {}", snapshot.snapshot_id);
                if !snapshot.name.is_empty() {
                    println!("Name: {}", snapshot.name);
                }
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Create new session
    let shell = opts.shell.clone().unwrap_or_else(|| "bash".to_string());
    let session_opts = SessionCreateOptions {
        network_mode: opts.network.clone(),
        shell: Some(shell.clone()),
        vcpu: opts.vcpu,
        tmux: if opts.session_tmux { Some(true) } else { None },
        screen: if opts.session_screen { Some(true) } else { None },
        audit: if opts.audit { Some(true) } else { None },
        input_files: build_input_files(&opts.files),
        os: opts.os.clone(),
    };

    match create_session(&shell, &creds, Some(session_opts)) {
        Ok(session) => {
            println!("Session created: {}", session.session_id);
            println!("Container: {}", session.container_name);
            println!("Status: {}", session.status);
            println!("\nNote: Interactive session requires terminal support not available in this SDK.");
            println!("Use the C CLI for interactive sessions.");
            EXIT_SUCCESS
        }
        Err(e) => {
            eprintln!("Error: {}", e);
            EXIT_API_ERROR
        }
    }
}

/// Build input_files from -f file paths: read each file, base64 encode, return as InputFile vec.
fn build_input_files(files: &[String]) -> Option<Vec<InputFile>> {
    if files.is_empty() {
        return None;
    }
    let engine = base64::engine::general_purpose::STANDARD;
    let mut input_files = Vec::new();
    for fpath in files {
        let path = std::path::Path::new(fpath);
        match fs::read(path) {
            Ok(data) => {
                let filename = path.file_name()
                    .map(|n| n.to_string_lossy().to_string())
                    .unwrap_or_else(|| fpath.clone());
                input_files.push(InputFile {
                    filename,
                    content: engine.encode(&data),
                });
            }
            Err(e) => {
                eprintln!("Warning: Cannot read file '{}': {}", fpath, e);
            }
        }
    }
    if input_files.is_empty() { None } else { Some(input_files) }
}

fn parse_strict_ports(raw: &str) -> std::result::Result<Vec<u16>, String> {
    if raw.trim().is_empty() {
        return Err(format!(
            "--ports must be comma-separated port numbers 1-65535 (got '{}')",
            raw
        ));
    }
    let mut ports = Vec::new();
    for part in raw.split(',') {
        let trimmed = part.trim();
        if trimmed.is_empty() || !trimmed.bytes().all(|b| b.is_ascii_digit()) {
            return Err(format!(
                "--ports must be comma-separated port numbers 1-65535 (got '{}')",
                raw
            ));
        }
        match trimmed.parse::<u16>() {
            Ok(p) if p >= 1 => ports.push(p),
            _ => {
                return Err(format!(
                    "--ports must be comma-separated port numbers 1-65535 (got '{}')",
                    raw
                ));
            }
        }
    }
    Ok(ports)
}

fn build_service_fork_cli_options(
    fork_id: &str,
    opts: &CliOptions,
) -> std::result::Result<ServiceForkOptions, String> {
    if let Err(e) = validate_path_segment(fork_id, "service_id") {
        return Err(e.to_string());
    }
    if let Some(ref net) = opts.network {
        if net != "zerotrust" && net != "semitrusted" {
            return Err("--network must be zerotrust or semitrusted".to_string());
        }
    }
    let ports = match opts.service_ports {
        Some(ref raw) => Some(parse_strict_ports(raw)?),
        None => None,
    };
    let fork_opts = ServiceForkOptions {
        name: opts.service_name.clone().filter(|s| !s.is_empty()),
        ports,
        vcpu: opts.vcpu,
        network: opts.network.clone(),
        start: if opts.service_no_start { Some(false) } else { None },
    };
    validate_service_fork_options(&fork_opts).map_err(|e| e.to_string())?;
    Ok(fork_opts)
}

fn print_service_fork_result(resp: &serde_json::Value, source_id: &str, json_out: bool) {
    if json_out {
        println!(
            "{}",
            serde_json::to_string(resp).unwrap_or_else(|_| "{}".to_string())
        );
        return;
    }
    let svc = resp
        .get("service")
        .filter(|v| v.is_object())
        .unwrap_or(resp);
    println!("Service forked");
    if let Some(sid) = svc
        .get("id")
        .or_else(|| svc.get("service_id"))
        .and_then(|v| v.as_str())
        .filter(|s| !s.is_empty())
    {
        println!("Service ID: {}", sid);
    }
    if let Some(name) = svc
        .get("name")
        .and_then(|v| v.as_str())
        .filter(|s| !s.is_empty())
    {
        println!("Name: {}", name);
    }
    let forked_from = svc
        .get("forked_from")
        .or_else(|| resp.get("forked_from"))
        .and_then(|v| v.as_str())
        .filter(|s| !s.is_empty())
        .unwrap_or(source_id);
    println!("Forked from: {}", forked_from);
    if let Some(state) = svc
        .get("state")
        .or_else(|| svc.get("status"))
        .and_then(|v| v.as_str())
        .filter(|s| !s.is_empty())
    {
        println!("State: {}", state);
    }
    if let Some(url) = svc
        .get("url")
        .and_then(|v| v.as_str())
        .filter(|s| !s.is_empty())
    {
        println!("URL: {}", url);
    }
    if let Some(ms) = svc
        .get("fork_ms")
        .or_else(|| resp.get("fork_ms"))
        .filter(|v| !v.is_null())
    {
        println!("Fork time: {} ms", ms);
    }
}

fn print_service_cron_state(
    resp: &serde_json::Value,
    service_id: &str,
    json_out: bool,
    updated: bool,
) {
    if json_out {
        println!("{}", serde_json::to_string(resp).unwrap_or_else(|_| "{}".to_string()));
        return;
    }
    if updated {
        println!("Cron updated");
    }
    let has_nested = resp.get("cron").and_then(|v| v.as_object()).is_some();
    let c = resp
        .get("cron")
        .filter(|v| v.is_object())
        .unwrap_or(resp);
    if updated && !has_nested && c.get("entries").is_none() {
        return;
    }
    println!("Cron for {}", service_id);
    if let Some(paused) = c.get("paused").and_then(|v| v.as_bool()) {
        if paused {
            let why = c
                .get("pause_reason")
                .or_else(|| c.get("paused_reason"))
                .and_then(|v| v.as_str())
                .filter(|s| !s.is_empty());
            if let Some(w) = why {
                println!("  Paused: yes ({})", w);
            } else {
                println!("  Paused: yes");
            }
        } else {
            println!("  Paused: no");
        }
    }
    let runs = c.get("unattended_runs").filter(|v| !v.is_null());
    let max_u = c.get("max_unattended").filter(|v| !v.is_null());
    if runs.is_some() || max_u.is_some() {
        let r_str = runs.map(|v| v.to_string()).unwrap_or_else(|| "0".to_string());
        let m_str = max_u.map(|v| v.to_string()).unwrap_or_else(|| "N/A".to_string());
        println!("  Unattended runs: {}/{}", r_str, m_str);
    }
    let next_run = c
        .get("next_run_at")
        .or_else(|| c.get("next_run"))
        .and_then(|v| v.as_str())
        .filter(|s| !s.is_empty())
        .unwrap_or("N/A");
    println!("  Next run: {}", next_run);
    if let Some(entries) = c.get("entries").and_then(|v| v.as_array()).filter(|a| !a.is_empty()) {
        println!("  Entries:");
        for e in entries {
            let sched = e.get("schedule").and_then(|v| v.as_str()).unwrap_or("?");
            let cmd = e.get("command").and_then(|v| v.as_str()).unwrap_or("");
            if let Some(enext) = e.get("next_run_at").and_then(|v| v.as_str()).filter(|s| !s.is_empty()) {
                println!("    {:<16} {}   (next {})", sched, cmd, enext);
            } else {
                println!("    {:<16} {}", sched, cmd);
            }
        }
    } else {
        println!("  Entries: none");
    }
    let recent = c
        .get("recent_runs")
        .and_then(|v| v.as_array())
        .or_else(|| c.get("runs").and_then(|v| v.as_array()));
    if let Some(runs_arr) = recent.filter(|a| !a.is_empty()) {
        println!("  Recent runs:");
        for e in runs_arr {
            let at = e
                .get("started_at")
                .or_else(|| e.get("ran_at"))
                .or_else(|| e.get("at"))
                .and_then(|v| v.as_str())
                .unwrap_or("?");
            let mut line = format!("    {}", at);
            if let Some(st) = e.get("status").and_then(|v| v.as_str()).filter(|s| !s.is_empty()) {
                line.push_str(&format!("  {}", st));
            }
            if let Some(ex) = e.get("exit_code").filter(|v| !v.is_null()) {
                line.push_str(&format!("  exit {}", ex));
            }
            if let Some(dur) = e
                .get("duration_ms")
                .or_else(|| e.get("ms"))
                .filter(|v| !v.is_null())
            {
                line.push_str(&format!("  {}ms", dur));
            }
            if let Some(cmd) = e.get("command").and_then(|v| v.as_str()).filter(|s| !s.is_empty()) {
                line.push_str(&format!("  {}", cmd));
            }
            println!("{}", line);
        }
    }
}

fn print_service_cron_clear(resp: &serde_json::Value, service_id: &str, json_out: bool) {
    if json_out {
        println!("{}", serde_json::to_string(resp).unwrap_or_else(|_| "{}".to_string()));
        return;
    }
    println!("Cron cleared for {}", service_id);
}

fn cmd_service(opts: &CliOptions) -> i32 {
    let fork_cron_actions = usize::from(opts.service_fork.is_some())
        + usize::from(opts.service_cron.is_some())
        + usize::from(opts.service_cron_set.is_some())
        + usize::from(opts.service_cron_sync.is_some())
        + usize::from(opts.service_cron_clear.is_some());
    if fork_cron_actions > 1 {
        eprintln!("Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear");
        return EXIT_INVALID_ARGS;
    }
    if opts.service_max_unattended.is_some()
        && opts.service_cron_set.is_none()
        && opts.service_cron_sync.is_none()
    {
        eprintln!("Error: --max-unattended applies to --cron-set or --cron-sync");
        return EXIT_INVALID_ARGS;
    }
    if opts.service_no_start && opts.service_fork.is_none() {
        eprintln!("Error: --no-start applies to --fork");
        return EXIT_INVALID_ARGS;
    }
    let validated_fork = if let Some(ref id) = opts.service_fork {
        match build_service_fork_cli_options(id, opts) {
            Ok(fork_opts) => Some((id.as_str(), fork_opts)),
            Err(msg) => {
                eprintln!("Error: {}", msg);
                return EXIT_INVALID_ARGS;
            }
        }
    } else {
        None
    };
    if let Some(ref id) = opts.service_cron {
        if let Err(e) = validate_path_segment(id, "service_id") {
            eprintln!("Error: {}", e);
            return EXIT_INVALID_ARGS;
        }
    }
    if let Some((ref id, ref sched, ref cmd)) = opts.service_cron_set {
        if let Err(e) = validate_path_segment(id, "service_id") {
            eprintln!("Error: {}", e);
            return EXIT_INVALID_ARGS;
        }
        if sched.is_empty() || cmd.is_empty() {
            eprintln!("Error: --cron-set needs a non-empty schedule and command");
            return EXIT_INVALID_ARGS;
        }
        if let Err(e) = validate_max_unattended(opts.service_max_unattended) {
            eprintln!("Error: {}", e);
            return EXIT_INVALID_ARGS;
        }
    }
    if let Some(ref id) = opts.service_cron_sync {
        if let Err(e) = validate_path_segment(id, "service_id") {
            eprintln!("Error: {}", e);
            return EXIT_INVALID_ARGS;
        }
        if let Err(e) = validate_max_unattended(opts.service_max_unattended) {
            eprintln!("Error: {}", e);
            return EXIT_INVALID_ARGS;
        }
    }
    if let Some(ref id) = opts.service_cron_clear {
        if let Err(e) = validate_path_segment(id, "service_id") {
            eprintln!("Error: {}", e);
            return EXIT_INVALID_ARGS;
        }
    }

    let creds = match get_credentials(opts) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_AUTH_ERROR;
        }
    };

    if let Some((id, fork_opts)) = validated_fork {
        match service_fork(id, &fork_opts, &creds) {
            Ok(resp) => {
                print_service_fork_result(&resp, id, opts.service_json);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }
    if let Some(ref id) = opts.service_cron {
        match service_cron_get(id, &creds) {
            Ok(resp) => {
                print_service_cron_state(&resp, id, opts.service_json, false);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }
    if let Some((ref id, ref sched, ref cmd)) = opts.service_cron_set {
        match service_cron_set(id, sched, cmd, opts.service_max_unattended, &creds) {
            Ok(resp) => {
                print_service_cron_state(&resp, id, opts.service_json, true);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }
    if let Some(ref id) = opts.service_cron_sync {
        match service_cron_sync(id, opts.service_max_unattended, &creds) {
            Ok(resp) => {
                print_service_cron_state(&resp, id, opts.service_json, true);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }
    if let Some(ref id) = opts.service_cron_clear {
        match service_cron_clear(id, &creds) {
            Ok(resp) => {
                print_service_cron_clear(&resp, id, opts.service_json);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle service env subcommand
    if opts.command.as_deref() == Some("service") {
        if let Some(ref subcmd) = opts.subcommand {
            if subcmd == "env" {
                return cmd_service_env(opts, &creds);
            }
        }
        // Check if first positional is "env"
        if opts.positional.first().map(|s| s.as_str()) == Some("env") {
            return cmd_service_env(opts, &creds);
        }
    }

    // Handle service subcommands
    if opts.service_list {
        match list_services(&creds) {
            Ok(services) => {
                format_service_list(&services);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_info {
        match get_service(id, &creds) {
            Ok(service) => {
                println!("Service ID: {}", service.service_id);
                println!("Name: {}", service.name);
                println!("Status: {}", service.status);
                println!("URL: {}", service.url);
                println!("Ports: {:?}", service.ports);
                println!("Domains: {:?}", service.domains);
                println!("vCPU: {}", service.vcpu);
                println!("Memory: {} MB", service.memory_mb);
                println!("Locked: {}", service.locked);
                println!("Created: {}", service.created_at);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_logs {
        match get_service_logs(id, true, &creds) {
            Ok(logs) => {
                print!("{}", logs);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_tail {
        match get_service_logs(id, false, &creds) {
            Ok(logs) => {
                print!("{}", logs);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_freeze {
        match freeze_service(id, &creds) {
            Ok(service) => {
                println!("Service {} frozen.", service.service_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_unfreeze {
        match unfreeze_service(id, &creds) {
            Ok(service) => {
                println!("Service {} unfrozen.", service.service_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some((ref id, enabled)) = opts.service_set_unfreeze_on_demand {
        match set_unfreeze_on_demand(id, enabled, &creds) {
            Ok(service) => {
                println!(
                    "Service {} unfreeze_on_demand set to {}.",
                    service.service_id, enabled
                );
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some((ref id, enabled)) = opts.service_set_show_freeze_page {
        match set_show_freeze_page(id, enabled, &creds) {
            Ok(service) => {
                println!(
                    "Service {} show_freeze_page set to {}.",
                    service.service_id, enabled
                );
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_destroy {
        match delete_service(id, &creds) {
            Ok(()) => {
                println!("Service {} destroyed.", id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_lock {
        match lock_service(id, &creds) {
            Ok(service) => {
                println!("Service {} locked.", service.service_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_unlock {
        match unlock_service(id, &creds) {
            Ok(service) => {
                println!("Service {} unlocked.", service.service_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some((target_id, action, flag_name)) = opts
        .service_add_domain
        .as_deref()
        .map(|id| (id, "add", "--add-domain"))
        .or_else(|| {
            opts.service_remove_domain
                .as_deref()
                .map(|id| (id, "remove", "--remove-domain"))
        })
        .or_else(|| {
            opts.service_set_domains
                .as_deref()
                .map(|id| (id, "custom_domains", "--set-domains"))
        })
    {
        let raw_domains = match opts.service_domains.as_deref() {
            Some(d) => d,
            None => {
                eprintln!("Error: --domains required with {}", flag_name);
                return EXIT_INVALID_ARGS;
            }
        };
        let domain_list: Vec<String> = raw_domains
            .split(',')
            .map(|d| d.trim().to_string())
            .filter(|d| !d.is_empty())
            .collect();
        if matches!(action, "add" | "remove") && domain_list.is_empty() {
            eprintln!("Error: --domains must contain at least one domain with {}", flag_name);
            return EXIT_INVALID_ARGS;
        }
        match update_service_domains(target_id, action, &domain_list, &creds) {
            Ok(val) => {
                println!("{}", serde_json::to_string_pretty(&val).unwrap_or_else(|_| val.to_string()));
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_resize {
        let vcpu = match opts.vcpu {
            Some(v) if (1..=8).contains(&v) => v,
            Some(v) => {
                eprintln!("Error: --vcpu must be between 1 and 8 (got {})", v);
                return EXIT_INVALID_ARGS;
            }
            None => {
                eprintln!("Error: --resize requires --vcpu (1-8)");
                return EXIT_INVALID_ARGS;
            }
        };
        match resize_service(id, vcpu, &creds) {
            Ok(service) => {
                let actual_vcpu = if service.vcpu > 0 { service.vcpu } else { vcpu };
                println!("Service {} resized to {} vCPU.", service.service_id, actual_vcpu);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_redeploy {
        let bootstrap_content = if let Some(ref file) = opts.service_bootstrap_file {
            match fs::read_to_string(file) {
                Ok(content) => Some(content),
                Err(e) => {
                    eprintln!("Error: Cannot read bootstrap file '{}': {}", file, e);
                    return EXIT_ERROR;
                }
            }
        } else {
            None
        };
        // Build input_files from -f args
        let service_input_files = build_input_files(&opts.files);
        match redeploy_service_with_options(
            id,
            opts.service_bootstrap.as_deref(),
            bootstrap_content.as_deref(),
            service_input_files.as_deref(),
            &creds,
        ) {
            Ok(service) => {
                println!("Service {} redeployed.", service.service_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_execute {
        let cmd = opts.service_execute_cmd.clone().unwrap_or_default();
        if cmd.is_empty() {
            eprintln!("Error: --execute requires a command");
            return EXIT_INVALID_ARGS;
        }
        match execute_in_service(id, &cmd, &creds) {
            Ok(result) => {
                print!("{}", result.output);
                // Propagate our remote exit code, clamped to 1..255 so e.g.
                // 256 cannot wrap to 0 at process exit.
                return match result.exit_code {
                    0 => EXIT_SUCCESS,
                    code if (1..=255).contains(&code) => code,
                    _ => EXIT_ERROR,
                };
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_dump_bootstrap {
        if let Err(e) = validate_path_segment(id, "service_id") {
            eprintln!("Error: {}", e);
            return EXIT_INVALID_ARGS;
        }
        eprintln!("Fetching bootstrap script from {}...", id);
        match execute_in_service(id, "cat /tmp/bootstrap.sh", &creds) {
            Ok(exec_result) => {
                let job_failed = matches!(
                    exec_result.status.as_str(),
                    "failed" | "timeout" | "cancelled" | "error"
                );
                if !job_failed && exec_result.exit_code == 0 && !exec_result.output.is_empty() {
                    if let Some(ref dump_file) = opts.service_dump_file {
                        let target = PathBuf::from(dump_file);
                        if let Err(e) =
                            write_private_atomic_mode(&target, exec_result.output.as_bytes(), 0o700)
                        {
                            eprintln!("Error: Could not write to {}: {}", dump_file, e);
                            return EXIT_ERROR;
                        }
                        println!("Bootstrap saved to {}", dump_file);
                    } else {
                        print!("{}", exec_result.output);
                    }
                    return EXIT_SUCCESS;
                }
                eprintln!(
                    "Error: Failed to fetch bootstrap (service not running or no bootstrap file)"
                );
                return EXIT_ERROR;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.service_snapshot {
        match service_snapshot(id, &creds, opts.snapshot_name.as_deref(), opts.snapshot_hot) {
            Ok(snapshot) => {
                println!("Snapshot created: {}", snapshot.snapshot_id);
                if !snapshot.name.is_empty() {
                    println!("Name: {}", snapshot.name);
                }
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Create new service
    if let Some(ref name) = opts.service_name {
        let ports_str = opts.service_ports.clone().unwrap_or_default();
        let ports: Vec<u16> = ports_str
            .split(',')
            .filter_map(|s| s.trim().parse().ok())
            .collect();

        if ports.is_empty() {
            eprintln!("Error: --ports is required for service creation");
            return EXIT_INVALID_ARGS;
        }

        let bootstrap = if let Some(ref cmd) = opts.service_bootstrap {
            cmd.clone()
        } else if let Some(ref file) = opts.service_bootstrap_file {
            match fs::read_to_string(file) {
                Ok(content) => content,
                Err(e) => {
                    eprintln!("Error: Cannot read bootstrap file '{}': {}", file, e);
                    return EXIT_ERROR;
                }
            }
        } else {
            String::new()
        };

        // Build input_files from -f args
        let service_input_files = build_input_files(&opts.files);

        // Build env map from --env-file and -e/--env (applied after creation)
        let mut service_env: HashMap<String, String> = HashMap::new();
        if let Some(ref file) = opts.service_env_file {
            let content = match fs::read_to_string(file) {
                Ok(c) => c,
                Err(e) => {
                    eprintln!("Error: Cannot read env file '{}': {}", file, e);
                    return EXIT_ERROR;
                }
            };
            for line in content.lines() {
                let line = line.trim();
                if line.is_empty() || line.starts_with('#') {
                    continue;
                }
                if let Some(pos) = line.find('=') {
                    let key = line[..pos].trim().to_string();
                    let val = line[pos + 1..].trim().to_string();
                    if !key.is_empty() {
                        service_env.insert(key, val);
                    }
                }
            }
        }
        for (k, v) in &opts.env_vars {
            service_env.insert(k.clone(), v.clone());
        }

        let service_opts = ServiceCreateOptions {
            network_mode: opts.network.clone(),
            vcpu: opts.vcpu,
            domains: opts.service_domains.as_ref().map(|d| {
                d.split(',').map(|s| s.trim().to_string()).collect()
            }),
            service_type: opts.service_type.clone(),
            unfreeze_on_demand: if opts.service_unfreeze_on_demand {
                Some(true)
            } else {
                None
            },
            input_files: service_input_files,
            os: opts.os.clone(),
            ..Default::default()
        };

        match create_service(name, &ports, &bootstrap, &creds, Some(service_opts)) {
            Ok(service) => {
                if !service_env.is_empty() && !service.service_id.is_empty() {
                    if let Err(e) = set_service_env(&service.service_id, &service_env, &creds) {
                        eprintln!("Error: Service {} created, but failed to set env: {}", service.service_id, e);
                        return EXIT_API_ERROR;
                    }
                }
                println!("Service created: {}", service.service_id);
                println!("Name: {}", service.name);
                println!("URL: {}", service.url);
                println!("Status: {}", service.status);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // No action specified, show list
    match list_services(&creds) {
        Ok(services) => {
            format_service_list(&services);
            EXIT_SUCCESS
        }
        Err(e) => {
            eprintln!("Error: {}", e);
            EXIT_API_ERROR
        }
    }
}

fn cmd_service_env(opts: &CliOptions, creds: &Credentials) -> i32 {
    // Parse: un service env <action> <service_id>
    // positional[0] = "env", positional[1] = action, positional[2] = service_id
    let action = opts.positional.get(1).map(|s| s.as_str()).unwrap_or("");
    let service_id = opts.positional.get(2).cloned().unwrap_or_default();

    if service_id.is_empty() && action != "status" {
        eprintln!("Error: Service ID required");
        return EXIT_INVALID_ARGS;
    }

    match action {
        "status" => {
            if service_id.is_empty() {
                eprintln!("Error: Service ID required");
                return EXIT_INVALID_ARGS;
            }
            match get_service_env(&service_id, creds) {
                Ok(env) => {
                    if env.is_empty() {
                        println!("No environment variables set.");
                    } else {
                        println!("Environment variables ({} total):", env.len());
                        for (k, _) in &env {
                            println!("  {}", k);
                        }
                    }
                    EXIT_SUCCESS
                }
                Err(e) => {
                    eprintln!("Error: {}", e);
                    EXIT_API_ERROR
                }
            }
        }
        "set" => {
            // Read from --env-file or stdin
            let content = if let Some(ref file) = opts.service_env_file {
                match fs::read_to_string(file) {
                    Ok(c) => c,
                    Err(e) => {
                        eprintln!("Error: Cannot read env file '{}': {}", file, e);
                        return EXIT_ERROR;
                    }
                }
            } else {
                eprintln!("Error: --env-file required for 'set' command");
                return EXIT_INVALID_ARGS;
            };

            let mut env = HashMap::new();
            for line in content.lines() {
                let line = line.trim();
                if line.is_empty() || line.starts_with('#') {
                    continue;
                }
                if let Some(pos) = line.find('=') {
                    let key = line[..pos].to_string();
                    let val = line[pos + 1..].to_string();
                    env.insert(key, val);
                }
            }

            match set_service_env(&service_id, &env, creds) {
                Ok(()) => {
                    println!("Environment variables set ({} variables).", env.len());
                    EXIT_SUCCESS
                }
                Err(e) => {
                    eprintln!("Error: {}", e);
                    EXIT_API_ERROR
                }
            }
        }
        "export" => {
            match export_service_env(&service_id, creds) {
                Ok(content) => {
                    print!("{}", content);
                    EXIT_SUCCESS
                }
                Err(e) => {
                    eprintln!("Error: {}", e);
                    EXIT_API_ERROR
                }
            }
        }
        "delete" => {
            // Delete all env vars
            match get_service_env(&service_id, creds) {
                Ok(env) => {
                    let keys: Vec<&str> = env.keys().map(|s| s.as_str()).collect();
                    if keys.is_empty() {
                        println!("No environment variables to delete.");
                        return EXIT_SUCCESS;
                    }
                    match delete_service_env(&service_id, &keys, creds) {
                        Ok(()) => {
                            println!("Environment vault deleted.");
                            EXIT_SUCCESS
                        }
                        Err(e) => {
                            eprintln!("Error: {}", e);
                            EXIT_API_ERROR
                        }
                    }
                }
                Err(e) => {
                    eprintln!("Error: {}", e);
                    EXIT_API_ERROR
                }
            }
        }
        _ => {
            eprintln!("Error: Unknown env command '{}'. Use: status, set, export, delete", action);
            EXIT_INVALID_ARGS
        }
    }
}

fn cmd_snapshot(opts: &CliOptions) -> i32 {
    if let Some(ref err) = opts.snapshot_parse_error {
        eprintln!("Error: {}", err);
        return EXIT_ERROR;
    }

    let creds = match get_credentials(opts) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_AUTH_ERROR;
        }
    };

    if opts.snapshot_list {
        match list_snapshots(&creds) {
            Ok(snapshots) => {
                format_snapshot_list(&snapshots);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.snapshot_info {
        // Get snapshot details - reuse list and filter
        match list_snapshots(&creds) {
            Ok(snapshots) => {
                if let Some(snapshot) = snapshots.iter().find(|s| s.snapshot_id == *id) {
                    println!("Snapshot ID: {}", snapshot.snapshot_id);
                    println!("Name: {}", snapshot.name);
                    println!("Source Type: {}", snapshot.source_type);
                    println!("Source ID: {}", snapshot.source_id);
                    println!("Hot: {}", snapshot.hot);
                    println!("Size: {} bytes", snapshot.size_bytes);
                    println!("Created: {}", snapshot.created_at);
                    return EXIT_SUCCESS;
                } else {
                    eprintln!("Error: Snapshot not found: {}", id);
                    return EXIT_API_ERROR;
                }
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.snapshot_delete {
        match delete_snapshot(id, &creds) {
            Ok(()) => {
                println!("Snapshot {} deleted.", id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.snapshot_lock {
        match lock_snapshot(id, &creds) {
            Ok(snapshot) => {
                println!("Snapshot {} locked.", snapshot.snapshot_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.snapshot_unlock {
        match unlock_snapshot(id, &creds) {
            Ok(snapshot) => {
                println!("Snapshot {} unlocked.", snapshot.snapshot_id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.snapshot_restore {
        match restore_snapshot(id, &creds) {
            Ok(res) => {
                println!("Snapshot {} restored.", id);
                if !res.id.is_empty() {
                    println!("Restored ID: {}", res.id);
                }
                if !res.restore_type.is_empty() {
                    println!("Type: {}", res.restore_type);
                }
                if !res.message.is_empty() {
                    println!("{}", res.message);
                }
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    if let Some(ref id) = opts.snapshot_clone {
        let ports = if let Some(ref ports_str) = opts.clone_ports {
            let mut parsed = Vec::new();
            for part in ports_str.split(',') {
                let trimmed = part.trim();
                if trimmed.is_empty() {
                    eprintln!("Error: Invalid port in --ports: '{}'", ports_str);
                    return EXIT_INVALID_ARGS;
                }
                match trimmed.parse::<u16>() {
                    Ok(p) if p > 0 => parsed.push(p),
                    _ => {
                        eprintln!("Error: Invalid port '{}' (must be 1-65535)", trimmed);
                        return EXIT_INVALID_ARGS;
                    }
                }
            }
            if parsed.is_empty() {
                eprintln!("Error: --ports requires at least one port (1-65535)");
                return EXIT_INVALID_ARGS;
            }
            Some(parsed)
        } else {
            None
        };

        let clone_opts = SnapshotCloneOptions {
            clone_type: opts.clone_type.clone(),
            name: opts.clone_name.clone().filter(|n| !n.is_empty()),
            shell: opts.clone_shell.clone().or_else(|| opts.shell.clone()),
            ports,
        };

        match clone_snapshot_with_options(id, Some(clone_opts), &creds) {
            Ok(snapshot) => {
                println!("Snapshot cloned: {}", snapshot.snapshot_id);
                println!("Name: {}", snapshot.name);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Default: list snapshots
    match list_snapshots(&creds) {
        Ok(snapshots) => {
            format_snapshot_list(&snapshots);
            EXIT_SUCCESS
        }
        Err(e) => {
            eprintln!("Error: {}", e);
            EXIT_API_ERROR
        }
    }
}

fn format_image_list(images: &[LxdImage]) {
    if images.is_empty() {
        println!("No images.");
        return;
    }
    println!("{:<40} {:<20} {:<10} {}", "ID", "NAME", "VISIBILITY", "CREATED");
    for img in images {
        println!(
            "{:<40} {:<20} {:<10} {}",
            img.effective_id(), img.name, img.visibility, img.created_at
        );
    }
}

fn cmd_image(opts: &CliOptions) -> i32 {
    let creds = match get_credentials(opts) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_AUTH_ERROR;
        }
    };

    // Handle --list / --owned / --shared / --public
    if opts.image_list || opts.service_list || opts.image_filter.is_some() {
        match list_images(opts.image_filter.as_deref(), &creds) {
            Ok(images) => {
                format_image_list(&images);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --info
    if let Some(ref id) = opts.image_info {
        match get_image(id, &creds) {
            Ok(img) => {
                println!("Image ID: {}", img.effective_id());
                println!("Name: {}", img.name);
                println!("Description: {}", img.description);
                println!("Source Type: {}", img.source_type);
                println!("Source ID: {}", img.source_id);
                println!("Visibility: {}", img.visibility);
                println!("Locked: {}", img.locked);
                println!("Size: {} bytes", img.size_bytes);
                println!("Created: {}", img.created_at);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --delete
    if let Some(ref id) = opts.image_delete {
        match delete_image(id, &creds) {
            Ok(()) => {
                println!("Image {} deleted.", id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --lock
    if let Some(ref id) = opts.image_lock {
        match lock_image(id, &creds) {
            Ok(_) => {
                println!("Image {} locked.", id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --unlock
    if let Some(ref id) = opts.image_unlock {
        match unlock_image(id, &creds) {
            Ok(_) => {
                println!("Image {} unlocked.", id);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --publish
    if let Some(ref source_id) = opts.image_publish {
        let source_type = match &opts.image_source_type {
            Some(t) => t.as_str(),
            None => {
                eprintln!("Error: --publish requires --source-type (service or snapshot)");
                return EXIT_INVALID_ARGS;
            }
        };
        let name = opts.image_name.clone().unwrap_or_else(|| "".to_string());
        match image_publish(
            source_type,
            source_id,
            &name,
            opts.image_description.as_deref(),
            &creds,
        ) {
            Ok(img) => {
                println!("Image published: {}", img.effective_id());
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --visibility
    if let Some(ref id) = opts.image_visibility_id {
        let mode = match &opts.image_visibility_mode {
            Some(m) => m.as_str(),
            None => {
                eprintln!("Error: --visibility requires a mode (private, unlisted, or public)");
                return EXIT_INVALID_ARGS;
            }
        };
        match set_image_visibility(id, mode, &creds) {
            Ok(_) => {
                println!("Image {} visibility set to {}.", id, mode);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --grant
    if let Some((ref id, ref key)) = opts.image_grant {
        let key = match key.as_deref() {
            Some(k) => k,
            None => {
                eprintln!("Error: --grant requires ID and KEY");
                return EXIT_INVALID_ARGS;
            }
        };
        match grant_image_access(id, key, &creds) {
            Ok(_) => {
                println!("Access to image {} granted to {}.", id, key);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --revoke
    if let Some((ref id, ref key)) = opts.image_revoke {
        let key = match key.as_deref() {
            Some(k) => k,
            None => {
                eprintln!("Error: --revoke requires ID and KEY");
                return EXIT_INVALID_ARGS;
            }
        };
        match revoke_image_access(id, key, &creds) {
            Ok(_) => {
                println!("Access to image {} revoked from {}.", id, key);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --trusted
    if let Some(ref id) = opts.image_trusted {
        match list_image_trusted(id, &creds) {
            Ok(keys) => {
                if keys.is_empty() {
                    println!("No trusted keys.");
                } else {
                    for k in keys {
                        println!("{}", k);
                    }
                }
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --transfer
    if let Some((ref id, ref key)) = opts.image_transfer {
        let key = match key.as_deref() {
            Some(k) => k,
            None => {
                eprintln!("Error: --transfer requires ID and KEY");
                return EXIT_INVALID_ARGS;
            }
        };
        match transfer_image(id, key, &creds) {
            Ok(_) => {
                println!("Image {} transferred to {}.", id, key);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --spawn
    if let Some(ref id) = opts.image_spawn {
        let name = opts.image_name.clone().unwrap_or_else(|| "spawned-service".to_string());
        let ports_str = opts.image_ports.clone().unwrap_or_else(|| "".to_string());
        let ports: Vec<u16> = ports_str
            .split(',')
            .filter_map(|p| p.trim().parse().ok())
            .collect();
        let ports_opt = if ports.is_empty() { None } else { Some(ports.as_slice()) };
        match spawn_from_image(id, &name, ports_opt, None, None, &creds) {
            Ok(result) => {
                println!("Service spawned: {}", result.service_id);
                println!("Name: {}", result.name);
                println!("URL: {}", result.url);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Handle --clone
    if let Some(ref id) = opts.image_clone {
        let name = opts.image_name.clone().unwrap_or_else(|| format!("{}-clone", id));
        match clone_image(id, &name, opts.image_description.as_deref(), &creds) {
            Ok(img) => {
                println!("Image cloned: {}", img.effective_id());
                println!("Name: {}", img.name);
                return EXIT_SUCCESS;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                return EXIT_API_ERROR;
            }
        }
    }

    // Default: list images
    match list_images(None, &creds) {
        Ok(images) => {
            format_image_list(&images);
            EXIT_SUCCESS
        }
        Err(e) => {
            eprintln!("Error: {}", e);
            EXIT_API_ERROR
        }
    }
}

/// True when `url` is an absolute http:// or https:// URL with a non-empty
/// host and no control or whitespace characters (safe to hand to a browser
/// opener as a single argv element).
fn is_safe_browser_url(url: &str) -> bool {
    if url.chars().any(|c| c.is_control() || c.is_whitespace()) {
        return false;
    }
    let lower = url.to_ascii_lowercase();
    let rest = if let Some(r) = lower.strip_prefix("https://") {
        r
    } else if let Some(r) = lower.strip_prefix("http://") {
        r
    } else {
        return false;
    };
    let host = rest.split(|c| c == '/' || c == '?' || c == '#').next().unwrap_or("");
    !host.is_empty() && !host.starts_with('-')
}

/// un key --buy-credit: open our portal's buy credit page in a browser.
/// Launches the opener directly via argv (never a shell); launch failure is
/// not fatal since we also print our URL.
fn cmd_key_buy_credit(creds: &Credentials) -> i32 {
    let url = buy_credit_url(&creds.public_key);
    if !is_safe_browser_url(&url) {
        eprintln!("Error: refusing to open unsafe buy credit URL (must be http:// or https://, no whitespace or control characters)");
        return EXIT_ERROR;
    }
    println!("Opening buy credit page in browser...");
    println!("If browser doesn't open, visit: {}", url);
    let mut cmd = if cfg!(target_os = "macos") {
        std::process::Command::new("open")
    } else if cfg!(target_os = "windows") {
        let mut c = std::process::Command::new("rundll32");
        c.arg("url.dll,FileProtocolHandler");
        c
    } else {
        std::process::Command::new("xdg-open")
    };
    let _ = cmd
        .arg(&url)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .spawn();
    EXIT_SUCCESS
}

fn cmd_key(opts: &CliOptions) -> i32 {
    let creds = match get_credentials(opts) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_AUTH_ERROR;
        }
    };

    if opts.key_rotate {
        return cmd_key_rotate(opts, &creds);
    }

    if opts.key_buy_credit {
        return cmd_key_buy_credit(&creds);
    }

    // Response handling per CLI_SPEC.md "`un key` output". The payload carries
    // no public key: print the one we signed with.
    let pk = &creds.public_key;
    let (state, reason, result) = match validate_keys(&creds) {
        Ok(r) => {
            let st = r.status.clone().unwrap_or_else(|| if r.valid { "active".into() } else { "invalid".into() });
            let reason = format!("status {}", st);
            (st, reason, Some(r))
        }
        Err(UnsandboxError::ApiError { status: 401, body, .. }) => {
            let err = serde_json::from_str::<serde_json::Value>(&body)
                .ok()
                .and_then(|v| v.get("error").and_then(|e| e.as_str()).map(|e| e.to_string()))
                .unwrap_or_else(|| "unauthorized".to_string());
            let st = match err.as_str() {
                ":expired" | "expired" => "expired",
                ":suspended" | "suspended" => "suspended",
                _ => "invalid",
            };
            (st.to_string(), err, None)
        }
        Err(e @ UnsandboxError::ApiError { .. }) => {
            eprintln!("Error: {}", e);
            return EXIT_API_ERROR;
        }
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_ERROR;
        }
    };

    match state.as_str() {
        "active" => {}
        "expired" => {
            println!("Expired");
            println!("Public Key: {}", pk);
            println!("To buy credit: Visit {}", buy_credit_url(pk));
            return EXIT_AUTH_ERROR;
        }
        "suspended" => {
            println!("Suspended");
            println!("Public Key: {}", pk);
            return EXIT_AUTH_ERROR;
        }
        _ => {
            println!("Invalid");
            println!("Public Key: {}", pk);
            println!("Reason: {}", reason);
            return EXIT_AUTH_ERROR;
        }
    }

    let result = result.expect("200 result");
    // Billing (ticket #155): "billing" wins; else derive from deprecated tier.
    let billing = match result.billing.as_deref() {
        Some(b) if !b.is_empty() => b.to_string(),
        _ => match result.tier {
            Some(-1) => "free".to_string(),
            Some(0) => "demo".to_string(),
            Some(_) => "credit".to_string(),
            None => "N/A".to_string(),
        },
    };
    let concurrency = result.concurrency.map(|c| c.to_string()).unwrap_or_else(|| "N/A".into());
    let status = result.status.clone().unwrap_or_else(|| "N/A".into());
    let (expires, remaining) = match result.valid_through {
        Some(ms) => {
            let secs = ms.div_euclid(1000);
            let left = secs - get_timestamp() as i64;
            let remaining = if left <= 0 {
                "expired".to_string()
            } else {
                format!("{}d {}h {}m", left / 86400, left % 86400 / 3600, left % 3600 / 60)
            };
            (iso8601_utc(secs), remaining)
        }
        None => ("N/A".to_string(), "N/A".to_string()),
    };
    println!("Valid");
    println!("Public Key: {}", pk);
    println!("Billing: {}", billing);
    println!("Concurrency: {}", concurrency);
    if billing == "credit" {
        if let Some(usd) = &result.credit_balance_usd {
            println!("Credit: ${}", usd);
        }
    }
    println!("Status: {}", status);
    println!("Expires: {}", expires);
    println!("Time Remaining: {}", remaining);
    EXIT_SUCCESS
}

/// Unix seconds -> "YYYY-MM-DDTHH:MM:SSZ" (UTC), civil-from-days.
fn iso8601_utc(secs: i64) -> String {
    let days = secs.div_euclid(86400);
    let sod = secs.rem_euclid(86400);
    let z = days + 719468;
    let era = z.div_euclid(146097);
    let doe = z - era * 146097;
    let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = doy - (153 * mp + 2) / 5 + 1;
    let m = if mp < 10 { mp + 3 } else { mp - 9 };
    let y = yoe + era * 400 + if m <= 2 { 1 } else { 0 };
    format!("{:04}-{:02}-{:02}T{:02}:{:02}:{:02}Z", y, m, d, sod / 3600, sod % 3600 / 60, sod % 60)
}

/// The accounts.csv the CLI's credentials came from, or None (flags / env vars).
/// Mirrors resolve_credentials' tiers.
fn credentials_csv_path(opts: &CliOptions) -> Option<PathBuf> {
    if opts.public_key.as_deref().map_or(false, |v| !v.is_empty())
        && opts.secret_key.as_deref().map_or(false, |v| !v.is_empty())
    {
        return None;
    }
    let index = match opts.account_index {
        Some(idx) => idx,
        None => {
            let env_pk = env::var("UNSANDBOX_PUBLIC_KEY").unwrap_or_default();
            let env_sk = env::var("UNSANDBOX_SECRET_KEY").unwrap_or_default();
            if !env_pk.is_empty() && !env_sk.is_empty() {
                return None;
            }
            env::var("UNSANDBOX_ACCOUNT")
                .ok()
                .and_then(|s| s.parse().ok())
                .unwrap_or(0)
        }
    };
    let mut candidates = Vec::new();
    if let Some(dir) = get_unsandbox_dir() {
        candidates.push(dir.join("accounts.csv"));
    }
    candidates.push(PathBuf::from("accounts.csv"));
    candidates
        .into_iter()
        .find(|p| load_credentials_from_csv(p, index).is_some())
}

/// Replace the secret on the line whose first field is public_key. Every other
/// line, field, comment and the order stay as they are. Temp file (0600) + rename.
fn rewrite_accounts_csv(path: &PathBuf, public_key: &str, new_secret: &str) -> bool {
    let content = match read_private_nofollow(path) {
        Ok(c) => c,
        Err(_) => return false,
    };
    let mut lines: Vec<String> = content.split('\n').map(|l| l.to_string()).collect();
    let mut changed = false;
    for line in lines.iter_mut() {
        let stripped = line.trim();
        if stripped.is_empty() || stripped.starts_with('#') {
            continue;
        }
        let mut fields: Vec<String> = line.split(',').map(|f| f.to_string()).collect();
        if fields.len() >= 2 && fields[0].trim() == public_key {
            fields[1] = new_secret.to_string();
            *line = fields.join(",");
            changed = true;
            break;
        }
    }
    if !changed {
        return false;
    }
    write_private_atomic(path, lines.join("\n").as_bytes()).is_ok()
}

/// Generate a 16-hex-character random suffix for exclusive temporary filenames.
fn random_hex_suffix() -> String {
    let mut buf = [0u8; 8];
    if let Ok(mut f) = fs::File::open("/dev/urandom") {
        if io::Read::read_exact(&mut f, &mut buf).is_ok() {
            return hex::encode(buf);
        }
    }
    use sha2::Digest;
    use std::sync::atomic::{AtomicU64, Ordering};
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    let mut hasher = Sha256::new();
    hasher.update(std::process::id().to_le_bytes());
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    hasher.update(nanos.to_le_bytes());
    hasher.update(COUNTER.fetch_add(1, Ordering::Relaxed).to_le_bytes());
    hex::encode(&hasher.finalize()[..8])
}

/// Exclusively create a new file with mode 0600 (O_EXCL on unix).
fn open_private_exclusive(path: &PathBuf) -> io::Result<fs::File> {
    let mut o = fs::OpenOptions::new();
    o.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        o.mode(0o600);
    }
    o.open(path)
}

/// Atomically write content to target via an exclusive 0600 random temp file
/// in our same directory + rename. Refuses a symlink (or non-file) at target.
fn write_private_atomic(target: &Path, content: &[u8]) -> io::Result<()> {
    write_private_atomic_mode(target, content, 0o600)
}

/// Atomically write content to target via an exclusive random temp file
/// in our same directory + rename with the requested Unix mode (e.g. 0o600 or 0o700).
/// Refuses a symlink (or non-file) at target.
fn write_private_atomic_mode(target: &Path, content: &[u8], mode: u32) -> io::Result<()> {
    match fs::symlink_metadata(target) {
        Ok(meta) if meta.file_type().is_symlink() || !meta.is_file() => {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "refusing to replace a symlink or non-regular file",
            ));
        }
        Ok(_) => {}
        Err(e) if e.kind() == io::ErrorKind::NotFound => {}
        Err(e) => return Err(e),
    }
    let name = target
        .file_name()
        .map(|n| n.to_string_lossy().to_string())
        .unwrap_or_else(|| "tmp".to_string());
    let tmp = target.with_file_name(format!(".{}.{}.tmp", name, random_hex_suffix()));
    let res = (|| -> io::Result<()> {
        let mut f = open_private_exclusive(&tmp)?;
        f.write_all(content)?;
        f.sync_all()?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            fs::set_permissions(&tmp, fs::Permissions::from_mode(mode))?;
        }
        #[cfg(not(unix))]
        let _ = mode;
        fs::rename(&tmp, target)
    })();
    if res.is_err() {
        let _ = fs::remove_file(&tmp);
    }
    res
}

/// POST /keys/self/rotate-secret with body {} (fresh signature each call).
/// Returns (status, parsed JSON body, Retry-After header seconds, raw body).
fn post_rotate_secret(
    creds: &Credentials,
    otp: Option<&str>,
    challenge: &str,
) -> Result<(u16, serde_json::Value, Option<u64>, String)> {
    let path = "/keys/self/rotate-secret";
    let body = "{}";
    let client = Client::builder().redirect(reqwest::redirect::Policy::none()).timeout(Duration::from_secs(120)).build()?;
    let timestamp = get_timestamp();
    let signature = sign_request(&creds.secret_key, timestamp, "POST", path, body);
    let mut req = client
        .post(format!("{}{}", api_base(), path))
        .header("Authorization", format!("Bearer {}", creds.public_key))
        .header("X-Timestamp", timestamp.to_string())
        .header("X-Signature", signature)
        .header("Content-Type", "application/json")
        .body(body);
    if let Some(code) = otp {
        req = req
            .header("X-Sudo-OTP", code)
            .header("X-Sudo-Challenge", challenge);
    }
    let resp = req.send()?;
    let status = resp.status().as_u16();
    let retry_hdr = retry_after_header(resp.headers());
    let text = resp.text().unwrap_or_default();
    let data = serde_json::from_str(&text).unwrap_or(serde_json::Value::Null);
    Ok((status, data, retry_hdr, text))
}

/// un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
fn cmd_key_rotate(opts: &CliOptions, creds: &Credentials) -> i32 {
    use sha2::Digest;
    use std::io::IsTerminal;

    let unsandbox_dir = match get_unsandbox_dir() {
        Some(d) => d,
        None => {
            eprintln!("Error: cannot determine home directory");
            return EXIT_ERROR;
        }
    };
    let pk_hash = hex::encode(Sha256::digest(creds.public_key.as_bytes()));
    let challenge_file = unsandbox_dir.join(format!("rotate-{}.challenge", &pk_hash[..16]));
    let field = |data: &serde_json::Value, key: &str| -> String {
        data.get(key).and_then(|v| v.as_str()).unwrap_or("").to_string()
    };

    let result = if let Some(otp) = opts.key_otp.as_deref() {
        let challenge = match read_private_nofollow(&challenge_file) {
            Ok(c) => c.trim().to_string(),
            Err(e) if e.kind() == io::ErrorKind::InvalidInput => {
                eprintln!("Error: refusing to read challenge file {}: {}", challenge_file.display(), e);
                return EXIT_INVALID_ARGS;
            }
            Err(_) => {
                eprintln!("Error: no rotation in progress; run: un key --rotate");
                return EXIT_INVALID_ARGS;
            }
        };
        let r = post_rotate_secret(creds, Some(otp.trim()), &challenge);
        // Keep the challenge on 400/401/403/429/5xx/transport failure so the
        // user can retry; only drop it on success or when it is gone (404/410).
        if matches!(r, Ok((200..=299 | 404 | 410, ..))) {
            let _ = fs::remove_file(&challenge_file);
        }
        r
    } else {
        match post_rotate_secret(creds, None, "") {
            Ok((428, data, _, _)) => {
                let challenge = field(&data, "challenge_id");
                if io::stdin().is_terminal() {
                    eprintln!("One-time code emailed to the key owner.");
                    eprint!("Code: ");
                    let _ = io::stderr().flush();
                    let mut line = String::new();
                    let _ = io::stdin().read_line(&mut line);
                    let otp = line.trim();
                    if otp.is_empty() {
                        eprintln!("Error: cancelled");
                        return EXIT_ERROR;
                    }
                    post_rotate_secret(creds, Some(otp), &challenge)
                } else {
                    let saved = (|| -> io::Result<()> {
                        ensure_private_dir(&unsandbox_dir)?;
                        write_private_atomic(&challenge_file, challenge.as_bytes())
                    })();
                    if let Err(e) = saved {
                        eprintln!("Error: {}", e);
                        return EXIT_ERROR;
                    }
                    println!("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE");
                    return EXIT_SUCCESS;
                }
            }
            other => other,
        }
    };

    let (status, data, retry_hdr, raw_body) = match result {
        Ok(r) => r,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_API_ERROR;
        }
    };
    if status != 200 {
        // 402 / 429 / credit-403: show top-up URL and Retry-After hint.
        let err = api_error(status, raw_body, retry_hdr);
        if status == 429 || err.is_payment_required() {
            eprintln!("Error: {}", err);
            return EXIT_API_ERROR;
        }
        if status == 403 && field(&data, "error") == "email_required" {
            eprintln!("Error: this key has no email; add one or use POST /keys/recover");
            return EXIT_AUTH_ERROR;
        }
        if status == 401 {
            eprintln!("Error: authentication failed");
            return EXIT_AUTH_ERROR;
        }
        let mut msg = field(&data, "message");
        if msg.is_empty() {
            msg = field(&data, "error");
        }
        if msg.is_empty() {
            msg = format!("HTTP {}", status);
        }
        eprintln!("Error: {}", msg);
        return EXIT_API_ERROR;
    }
    let new_secret = field(&data, "secret");
    if new_secret.is_empty() {
        eprintln!("Error: API returned no secret");
        return EXIT_API_ERROR;
    }

    match credentials_csv_path(opts) {
        Some(csv) if rewrite_accounts_csv(&csv, &creds.public_key, &new_secret) => {
            println!(
                "Secret rotated. Updated {} (public key {}).",
                csv.display(),
                creds.public_key
            );
        }
        _ => {
            println!("New secret (shown once, store it now): {}", new_secret);
            println!("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.");
        }
    }
    EXIT_SUCCESS
}

fn cmd_languages(opts: &CliOptions) -> i32 {
    let creds = match get_credentials(opts) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Error: {}", e);
            return EXIT_AUTH_ERROR;
        }
    };

    match get_languages(&creds) {
        Ok(languages) => {
            if opts.languages_json {
                // Output as JSON array
                let json = serde_json::to_string(&languages).unwrap_or_else(|_| "[]".to_string());
                println!("{}", json);
            } else {
                // Output one language per line
                for lang in &languages {
                    println!("{}", lang);
                }
            }
            EXIT_SUCCESS
        }
        Err(e) => {
            eprintln!("Error: {}", e);
            EXIT_API_ERROR
        }
    }
}

/// CLI entry point. Call this from main() to run the CLI.
///
/// # Examples
/// ```ignore
/// fn main() {
///     std::process::exit(un::cli_main());
/// }
/// ```
pub fn cli_main() -> i32 {
    let args: Vec<String> = env::args().collect();
    let mut paas_idx: usize = 1;
    let mut pre_account: Option<String> = None;
    while paas_idx < args.len() {
        if args[paas_idx] == "--account" {
            let Some(raw) = args.get(paas_idx + 1) else {
                eprintln!("Error: --account requires a non-negative integer");
                return EXIT_INVALID_ARGS;
            };
            if raw.is_empty() || !raw.bytes().all(|b| b.is_ascii_digit()) || raw.parse::<usize>().is_err() {
                eprintln!(
                    "Error: invalid --account '{}' (expected non-negative integer)",
                    raw
                );
                return EXIT_INVALID_ARGS;
            }
            pre_account = Some(raw.clone());
            paas_idx += 2;
        } else if let Some(raw) = args[paas_idx].strip_prefix("--account=") {
            if raw.is_empty() || !raw.bytes().all(|b| b.is_ascii_digit()) || raw.parse::<usize>().is_err() {
                eprintln!(
                    "Error: invalid --account '{}' (expected non-negative integer)",
                    raw
                );
                return EXIT_INVALID_ARGS;
            }
            pre_account = Some(raw.to_string());
            paas_idx += 1;
        } else {
            break;
        }
    }
    if args.get(paas_idx).map(|a| a.as_str()) == Some("paas") {
        let paas_rest = &args[paas_idx + 1..];
        if let Some(acct) = pre_account {
            if paas_rest.first().map(|a| a.as_str()) == Some("logs") {
                let mut forwarded = Vec::with_capacity(paas_rest.len() + 2);
                forwarded.push(paas_rest[0].clone());
                forwarded.push("--account".to_string());
                forwarded.push(acct);
                forwarded.extend_from_slice(&paas_rest[1..]);
                return cmd_paas(&forwarded);
            }
        }
        return cmd_paas(paas_rest);
    }
    let opts = parse_args(&args);

    if opts.help {
        print_help();
        return EXIT_SUCCESS;
    }

    if let Some(ref err) = opts.os_error {
        eprintln!("Error: {}", err);
        return EXIT_INVALID_ARGS;
    }

    if let Some(ref err) = opts.vcpu_error {
        eprintln!("Error: {}", err);
        return EXIT_INVALID_ARGS;
    }

    if let Some(ref err) = opts.account_error {
        eprintln!("Error: {}", err);
        return EXIT_INVALID_ARGS;
    }

    if let Some(ref err) = opts.service_parse_error {
        eprintln!("Error: {}", err);
        return EXIT_INVALID_ARGS;
    }

    if let Some(ref err) = opts.snapshot_parse_error {
        eprintln!("Error: {}", err);
        return EXIT_ERROR;
    }

    // Dispatch based on command
    match opts.command.as_deref() {
        Some("session") => cmd_session(&opts),
        Some("service") => cmd_service(&opts),
        Some("snapshot") => cmd_snapshot(&opts),
        Some("image") => cmd_image(&opts),
        Some("key") => cmd_key(&opts),
        Some("languages") => cmd_languages(&opts),
        None => {
            // Default: execute code
            if opts.positional.is_empty() && opts.shell.is_none() {
                print_help();
                EXIT_SUCCESS
            } else {
                cmd_execute(&opts)
            }
        }
        Some(cmd) => {
            // Treat unknown command as file to execute
            let cmd = cmd.to_string();
            let mut new_opts = opts;
            new_opts.positional.insert(0, cmd);
            new_opts.command = None;
            cmd_execute(&new_opts)
        }
    }
}

// =============================================================================
// Tests
// =============================================================================

#[cfg(test)]
mod tests {
    use super::*;

    // ---- Wave 33: serde response contracts ----

    #[test]
    fn test_snapshot_lock_unlock_response_fills_id() {
        let v = serde_json::json!({"success": true, "message": "Snapshot locked", "locked": true});
        let s = parse_snapshot_response(v, "snap-abc").unwrap();
        assert_eq!(s.snapshot_id, "snap-abc");
        assert!(s.locked);

        let v = serde_json::json!({"success": true, "locked": false});
        let s = parse_snapshot_response(v, "snap-abc").unwrap();
        assert_eq!(s.snapshot_id, "snap-abc");
        assert!(!s.locked);
    }

    #[test]
    fn test_snapshot_clone_response_ids() {
        let v = serde_json::json!({"service_id": "svc-new", "container_name": "c1", "source_snapshot": "snap-1"});
        let s: Snapshot = serde_json::from_value(v).unwrap();
        assert_eq!(s.snapshot_id, "svc-new");

        let v = serde_json::json!({"session_id": "sess-new", "container_name": "c2", "source_snapshot": "snap-1"});
        let s: Snapshot = serde_json::from_value(v).unwrap();
        assert_eq!(s.snapshot_id, "sess-new");
    }

    #[test]
    fn test_snapshot_get_shape() {
        let v = serde_json::json!({
            "id": "snap-1", "name": null, "source_type": "session", "source_id": "sess-1",
            "size_bytes": 1024, "created_at": 1700000000, "locked": true, "status": "ready"
        });
        let s = parse_snapshot_response(v, "ignored").unwrap();
        assert_eq!(s.snapshot_id, "snap-1");
        assert_eq!(s.name, "");
        assert_eq!(s.created_at, "1700000000");
        assert_eq!(s.size_bytes, 1024);
        assert!(s.locked);
    }

    #[test]
    fn test_session_list_shape() {
        let body = r#"{"sessions": [{
            "id": "sess-1", "container_name": "unsb-vm-1", "network_mode": "zerotrust",
            "status": "running", "created_at": 1700000000, "last_activity": 1700000100,
            "shell": null, "vcpu": null, "ttl": 3600
        }]}"#;
        let r: SessionsListResponse = serde_json::from_str(body).unwrap();
        assert_eq!(r.sessions.len(), 1);
        let s = &r.sessions[0];
        assert_eq!(s.session_id, "sess-1");
        assert_eq!(s.status, "running");
        assert_eq!(s.created_at, "1700000000");
        assert_eq!(s.last_activity, "1700000100");
        assert_eq!(s.shell, "");
        assert_eq!(s.vcpu, 0);
    }

    #[test]
    fn test_session_wrapped_responses() {
        let v = serde_json::json!({
            "success": true, "message": "Session frozen",
            "session": {"id": "sess-1", "status": "frozen", "created_at": 1700000000}
        });
        let s = parse_session_response(v, "fallback").unwrap();
        assert_eq!(s.session_id, "sess-1");
        assert_eq!(s.status, "frozen");
        assert_eq!(s.created_at, "1700000000");

        // service-backed session freeze wraps under "service" with "state"
        let v = serde_json::json!({"success": true, "service": {"id": "svc-1", "state": "frozen"}});
        let s = parse_session_response(v, "fallback").unwrap();
        assert_eq!(s.session_id, "svc-1");
        assert_eq!(s.status, "frozen");

        // bare success body -> ID from argument
        let v = serde_json::json!({"success": true});
        let s = parse_session_response(v, "sess-arg").unwrap();
        assert_eq!(s.session_id, "sess-arg");

        // session_id key (create response) still works
        let v = serde_json::json!({"session_id": "sess-2", "container_name": "c"});
        let s = parse_session_response(v, "fallback").unwrap();
        assert_eq!(s.session_id, "sess-2");
    }

    #[test]
    fn test_service_shapes() {
        let body = r#"{"services": [{
            "id": "svc-1", "name": "web", "state": "running", "ports": [80, 443],
            "domains": null, "network_mode": "semitrusted",
            "created_at": 1700000000, "last_activity": null, "unfreeze_on_demand": true
        }]}"#;
        let r: ServicesListResponse = serde_json::from_str(body).unwrap();
        let s = &r.services[0];
        assert_eq!(s.service_id, "svc-1");
        assert_eq!(s.status, "running");
        assert_eq!(s.ports, vec![80, 443]);
        assert!(s.domains.is_empty());
        assert_eq!(s.created_at, "1700000000");
        assert_eq!(s.last_activity, "");
        assert!(s.unfreeze_on_demand);

        // create response uses service_id
        let v = serde_json::json!({"service_id": "svc-2", "name": "api", "state": "starting"});
        let s = parse_service_response(v, "fallback").unwrap();
        assert_eq!(s.service_id, "svc-2");
        assert_eq!(s.status, "starting");
    }

    #[test]
    fn test_service_lock_unlock_response_fills_id() {
        let v = serde_json::json!({"success": true, "message": "Service locked", "locked": true});
        let s = parse_service_response(v, "svc-arg").unwrap();
        assert_eq!(s.service_id, "svc-arg");
        assert!(s.locked);

        let v = serde_json::json!({"success": true, "service": {"id": "svc-9", "state": "frozen"}});
        let s = parse_service_response(v, "svc-arg").unwrap();
        assert_eq!(s.service_id, "svc-9");
        assert_eq!(s.status, "frozen");
    }

    #[test]
    fn test_image_wrapped_and_flat_responses() {
        let v = serde_json::json!({
            "success": true, "message": "Image locked",
            "image": {"id": "unsb-image-1", "name": "img", "locked": true, "visibility": "public", "created_at": 1700000000}
        });
        let img = parse_image_response(v).unwrap();
        assert_eq!(img.image_id, "unsb-image-1");
        assert_eq!(img.name, "img");
        assert!(img.locked);
        assert_eq!(img.visibility, "public");
        assert_eq!(img.effective_id(), "unsb-image-1");

        let v = serde_json::json!({"image_id": "unsb-image-2", "name": "flat", "visibility": null});
        let img = parse_image_response(v).unwrap();
        assert_eq!(img.image_id, "unsb-image-2");
        assert_eq!(img.visibility, "");
    }

    #[test]
    fn test_string_or_int_timestamps() {
        let v = serde_json::json!({"id": "s", "created_at": "2026-01-01T00:00:00Z", "last_activity": 42});
        let s: Session = serde_json::from_value(v).unwrap();
        assert_eq!(s.created_at, "2026-01-01T00:00:00Z");
        assert_eq!(s.last_activity, "42");

        let v = serde_json::json!({"id": "s", "created_at": true});
        assert!(serde_json::from_value::<Session>(v).is_err());

        #[derive(Deserialize)]
        struct Opt {
            #[serde(default, deserialize_with = "string_or_int_opt")]
            t: Option<String>,
        }
        let o: Opt = serde_json::from_value(serde_json::json!({"t": 7})).unwrap();
        assert_eq!(o.t.as_deref(), Some("7"));
        let o: Opt = serde_json::from_value(serde_json::json!({"t": null})).unwrap();
        assert_eq!(o.t, None);
        let o: Opt = serde_json::from_value(serde_json::json!({})).unwrap();
        assert_eq!(o.t, None);
    }

    #[test]
    fn test_utility_exports() {
        assert_eq!(
            hmac_sign("key", "The quick brown fox jumps over the lazy dog"),
            "f7bc83f430538424b13298e6aa6fb143ef4d59a14946175997479dbc2d1a3cd8"
        );
        assert!(!version().is_empty());
    }

    #[test]
    fn test_is_safe_browser_url() {
        assert!(is_safe_browser_url("https://unsandbox.com/buy-credit?key=unsb-pk-x"));
        assert!(is_safe_browser_url("http://localhost:8080/buy-credit"));
        assert!(!is_safe_browser_url("javascript:alert(1)"));
        assert!(!is_safe_browser_url("file:///etc/passwd"));
        assert!(!is_safe_browser_url("https://"));
        assert!(!is_safe_browser_url("https://-evil/buy-credit"));
        assert!(!is_safe_browser_url("https://x.com/a b"));
        assert!(!is_safe_browser_url("https://x.com/a\nb"));
        assert!(!is_safe_browser_url("https://x.com/\u{7f}"));
    }

    #[test]
    fn test_detect_language() {
        assert_eq!(detect_language("hello.py"), Some("python"));
        assert_eq!(detect_language("script.js"), Some("javascript"));
        assert_eq!(detect_language("main.go"), Some("go"));
        assert_eq!(detect_language("test.rs"), Some("rust"));
        assert_eq!(detect_language("app.ts"), Some("typescript"));
        assert_eq!(detect_language("Makefile"), None);
        assert_eq!(detect_language("unknown"), None);
        assert_eq!(detect_language("file.unknown_ext"), None);
    }

    #[test]
    fn test_detect_language_matches_c_table() {
        assert_eq!(detect_language("a.mjs"), Some("javascript"));
        assert_eq!(detect_language("a.cjs"), Some("javascript"));
        assert_eq!(detect_language("a.pm"), Some("perl"));
        assert_eq!(detect_language("a.rakumod"), Some("raku"));
        assert_eq!(detect_language("a.p6"), Some("raku"));
        assert_eq!(detect_language("a.pl6"), Some("raku"));
        assert_eq!(detect_language("a.bash"), Some("bash"));
        assert_eq!(detect_language("a.R"), Some("r"));
        assert_eq!(detect_language("a.kts"), Some("kotlin"));
        assert_eq!(detect_language("a.fsx"), Some("fsharp"));
        assert_eq!(detect_language("a.f"), Some("fortran"));
        assert_eq!(detect_language("a.f03"), Some("fortran"));
        assert_eq!(detect_language("a.f08"), Some("fortran"));
        assert_eq!(detect_language("a.cl"), Some("commonlisp"));
        assert_eq!(detect_language("a.lsp"), Some("lumbda"));
        assert_eq!(detect_language("a.cbl"), Some("cobol"));
        assert_eq!(detect_language("a.awk"), Some("awk"));
        assert_eq!(detect_language("a.ps1"), Some("powershell"));
        assert_eq!(detect_language("pkg.d/run"), None);
        // Compound extensions win over plain .ts/.cs, case-insensitively
        assert_eq!(detect_language("app.deno.ts"), Some("deno"));
        assert_eq!(detect_language("APP.Deno.TS"), Some("deno"));
        assert_eq!(detect_language("prog.dotnet.cs"), Some("dotnet"));
        assert_eq!(detect_language("Prog.DOTNET.cs"), Some("dotnet"));
    }

    #[test]
    fn test_api_error_parses_upgrade_hint() {
        let body = r#"{"error":"insufficient_credit","message":"Out of credit","fund":{"card_url":"https://x/fund"}}"#;
        let e = api_error(402, body.to_string(), None);
        assert_eq!(e.status(), Some(402));
        assert_eq!(e.upgrade_url(), Some("https://x/fund"));
        assert!(e.is_payment_required());
        let text = e.to_string();
        assert!(text.contains("Out of credit"));
        assert!(text.contains("Top up credit: https://x/fund"));

        let e = api_error(403, r#"{"error":"insufficient credit"}"#.to_string(), None);
        assert!(e.is_payment_required());
        let e = api_error(403, r#"{"error":"forbidden"}"#.to_string(), None);
        assert!(!e.is_payment_required());

        let e = api_error(429, r#"{"error":"rate_limited","retry_after_s":7}"#.to_string(), None);
        assert_eq!(e.retry_after(), Some(7));
        assert!(e.to_string().contains("Retry after 7s"));
        let e = api_error(429, String::new(), Some(3));
        assert_eq!(e.retry_after(), Some(3));
        assert_eq!(rate_limit_delay(&e, 0), 3);
        let e = api_error(429, r#"{"retry_after_s":999}"#.to_string(), None);
        assert_eq!(rate_limit_delay(&e, 0), 60);
    }

    #[test]
    fn test_sign_request() {
        let signature = sign_request(
            "test-secret",
            1234567890,
            "POST",
            "/execute",
            r#"{"language":"python","code":"print(42)"}"#,
        );
        // Signature should be 64 hex characters
        assert_eq!(signature.len(), 64);
        assert!(signature.chars().all(|c| c.is_ascii_hexdigit()));
    }

    #[test]
    fn test_credentials_new() {
        let creds = Credentials::new("unsb-pk-test", "unsb-sk-test");
        assert_eq!(creds.public_key, "unsb-pk-test");
        assert_eq!(creds.secret_key, "unsb-sk-test");
    }

    #[test]
    fn test_get_timestamp() {
        let ts = get_timestamp();
        // Should be a reasonable Unix timestamp (after 2024)
        assert!(ts > 1700000000);
    }

    #[test]
    fn test_parse_args_help() {
        let args = vec!["un".to_string(), "--help".to_string()];
        let opts = parse_args(&args);
        assert!(opts.help);
    }

    #[test]
    fn test_parse_args_execute() {
        let args = vec!["un".to_string(), "script.py".to_string()];
        let opts = parse_args(&args);
        assert_eq!(opts.positional, vec!["script.py"]);
    }

    #[test]
    fn test_parse_args_inline() {
        let args = vec![
            "un".to_string(),
            "-s".to_string(),
            "python".to_string(),
            "print(1)".to_string(),
        ];
        let opts = parse_args(&args);
        assert_eq!(opts.shell, Some("python".to_string()));
        assert_eq!(opts.positional, vec!["print(1)"]);
    }

    #[test]
    fn test_parse_args_session() {
        let args = vec!["un".to_string(), "session".to_string(), "--list".to_string()];
        let opts = parse_args(&args);
        assert_eq!(opts.command, Some("session".to_string()));
        assert!(opts.session_list);
    }

    #[test]
    fn test_parse_args_service() {
        let args = vec![
            "un".to_string(),
            "service".to_string(),
            "--name".to_string(),
            "myapp".to_string(),
            "--ports".to_string(),
            "80".to_string(),
        ];
        let opts = parse_args(&args);
        assert_eq!(opts.command, Some("service".to_string()));
        assert_eq!(opts.service_name, Some("myapp".to_string()));
        assert_eq!(opts.service_ports, Some("80".to_string()));
    }
}
