/*
 * un - unsandbox.com CLI
 *
 * Authentication priority (highest to lowest, per POSIX convention):
 *   1. CLI flags: -p (public key) + -k (secret key)
 *   2. Environment variables: UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY
 *   3. Config file: ~/.unsandbox/accounts.csv (format: public_key,secret_key per line)
 *      - Use --account N to select account by index (0-based, default: 0)
 *      - Or set UNSANDBOX_ACCOUNT=N environment variable
 *
 * Request authentication:
 *   Authorization: Bearer <public_key>                        <- identifies account
 *   X-Timestamp: <unix_seconds>                               <- replay prevention
 *   X-Signature: HMAC-SHA256(secret_key, ts:method:path:body) <- proves secret + body integrity
 *
 * The secret key is NEVER transmitted. Server decrypts stored secret to verify HMAC.
 * Timestamp must be within ±5 minutes of server time (prevents replay attacks).
 * Body is included in signature to prevent tampering (empty string for GET/DELETE).
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <stdint.h>
#include <stdarg.h>
#include <time.h>
#include <limits.h>
#include <curl/curl.h>
#include <sys/stat.h>
#include <unistd.h>
#include <termios.h>
#include <sys/ioctl.h>
#include <signal.h>
#include <poll.h>
#include <libwebsockets.h>
#include <pwd.h>
#include <fcntl.h>
#include <strings.h>
#include <errno.h>
#ifndef _WIN32
#include <sys/wait.h>
#endif

#ifdef UNSANDBOX_LIBRARY
#include "un.h"
#endif

// Longest env base URL we accept. Keeps base + "/images/<200-char id>/visibility"
// well inside the 1024-byte url buffers, so a URL can never truncate away from
// the path we sign.
#define UN_MAX_BASE_URL_LEN 512

// Validate an UNSANDBOX_API_URL / UNSANDBOX_PORTAL_URL override: must be
// "http://" or "https://" followed by a non-empty host, at most
// UN_MAX_BASE_URL_LEN bytes, with no whitespace, control, non-ASCII, '\\',
// '?' or '#' bytes (we append signed paths to it). Returns 1 if valid.
int un_is_valid_base_url(const char *s) {
    if (!s) return 0;
    size_t len = strlen(s);
    if (len == 0 || len > UN_MAX_BASE_URL_LEN) return 0;
    const char *host;
    if (strncmp(s, "https://", 8) == 0) host = s + 8;
    else if (strncmp(s, "http://", 7) == 0) host = s + 7;
    else return 0;
    if (*host == '\0' || *host == '/' || *host == ':' || *host == '@') return 0;
    for (const unsigned char *p = (const unsigned char *)s; *p; p++) {
        if (*p <= 0x20 || *p >= 0x7f || *p == '\\' || *p == '?' || *p == '#') return 0;
    }
    return 1;
}

// Resolve a base URL from env var `name`: a valid override (trailing slashes
// stripped) or `def`. An invalid non-empty override is ignored with a warning,
// so a typo or "file://..." can never redirect signed requests elsewhere.
static char *resolve_base_url(const char *name, const char *def) {
    const char *env = getenv(name);
    const char *use = def;
    if (env && *env) {
        if (un_is_valid_base_url(env)) {
            use = env;
        } else {
            fprintf(stderr, "Warning: ignoring invalid %s (must be http:// or https:// with a host); using %s\n",
                    name, def);
        }
    }
    char *base = strdup(use);
    if (!base) return NULL;
    size_t n = strlen(base);
    while (n > 0 && base[n - 1] == '/') base[--n] = '\0';
    if (n == 0 || !un_is_valid_base_url(base)) {  // e.g. "http:///" stripped to "http:"
        free(base);
        base = strdup(def);
    }
    return base;
}

// API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com, no trailing slash)
static const char* api_base(void) {
    static char *base = NULL;
    if (!base) {
        base = resolve_base_url("UNSANDBOX_API_URL", "https://api.unsandbox.com");
        if (!base) return "https://api.unsandbox.com";
    }
    return base;
}

// Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash).
// Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
static const char* portal_base(void) {
    static char *base = NULL;
    if (!base) {
        base = resolve_base_url("UNSANDBOX_PORTAL_URL", "https://unsandbox.com");
        if (!base) return "https://unsandbox.com";
    }
    return base;
}

// Append "&key=<percent-encoded value>" (or '?' when first) to url at *off.
void append_query_param(char *url, size_t cap, int *off, const char *key, const char *val) {
    if (!val || !val[0] || !cap || *off < 0 || (size_t)*off >= cap) return;
    int n = snprintf(url + *off, cap - (size_t)*off, "%c%s=", strchr(url, '?') ? '&' : '?', key);
    if (n < 0) return;
    if ((size_t)*off + (size_t)n >= cap) {
        *off = (int)(cap - 1);
        url[*off] = '\0';
        return;
    }
    *off += n;
    for (const unsigned char *c = (const unsigned char *)val; *c && (size_t)*off + 4 < cap; c++) {
        if (isalnum(*c) || *c == '-' || *c == '_' || *c == '.' || *c == '~') {
            url[(*off)++] = (char)*c;
        } else {
            int m = snprintf(url + *off, cap - (size_t)*off, "%%%02X", *c);
            if (m < 0 || (size_t)*off + (size_t)m >= cap) {
                *off = (int)(cap - 1);
                break;
            }
            *off += m;
        }
    }
    if ((size_t)*off >= cap) *off = (int)(cap - 1);
    url[*off] = '\0';
}

// ============================================================================
// Curl safety defaults
// ============================================================================
// Every handle gets a bounded connect timeout, an overall transfer timeout,
// and redirects disabled. Following a redirect would replay our HMAC
// Authorization / X-Signature headers to whatever host the Location names.
// Call sites that legitimately run long (SSE log streams, sync /execute with
// a TTL, service execute with timeout_ms) override CURLOPT_TIMEOUT afterwards.
#define UN_CURL_CONNECT_TIMEOUT_S 15L
#define UN_CURL_API_TIMEOUT_S     300L   // standard API calls
#define UN_CURL_LONG_TIMEOUT_S    900L   // create/snapshot/restore/clone/redeploy/uploads

// Returns CURLE_OK when every option applied, else the first failing code.
// timeout_s == 0 means "no overall timeout" (streaming); negative is clamped to 0.
CURLcode apply_curl_defaults(CURL *curl, long timeout_s) {
    if (!curl) return CURLE_BAD_FUNCTION_ARGUMENT;
    if (timeout_s < 0) timeout_s = 0;
    CURLcode rc;
    if ((rc = curl_easy_setopt(curl, CURLOPT_CONNECTTIMEOUT, UN_CURL_CONNECT_TIMEOUT_S)) != CURLE_OK) return rc;
    if ((rc = curl_easy_setopt(curl, CURLOPT_TIMEOUT, timeout_s)) != CURLE_OK) return rc;
    if ((rc = curl_easy_setopt(curl, CURLOPT_FOLLOWLOCATION, 0L)) != CURLE_OK) return rc;
    if ((rc = curl_easy_setopt(curl, CURLOPT_MAXREDIRS, 0L)) != CURLE_OK) return rc;
    // HTTP(S) only: never let a URL reach file://, ftp://, gopher://, etc.
#if LIBCURL_VERSION_NUM >= 0x075500
    if ((rc = curl_easy_setopt(curl, CURLOPT_PROTOCOLS_STR, "http,https")) != CURLE_OK) return rc;
#else
    if ((rc = curl_easy_setopt(curl, CURLOPT_PROTOCOLS,
                               (long)(CURLPROTO_HTTP | CURLPROTO_HTTPS))) != CURLE_OK) return rc;
#endif
    return CURLE_OK;
}

// curl_easy_init() + apply_curl_defaults(). Returns NULL on init failure.
CURL *un_curl_init(long timeout_s) {
    CURL *curl = curl_easy_init();
    if (curl) apply_curl_defaults(curl, timeout_s);
    return curl;
}

// Parse a "Retry-After: <seconds>" header line (case-insensitive name).
// Returns 1 and stores seconds (clamped to 86400) in *out on success; 0 if the
// line is not a Retry-After header or carries a non-numeric (HTTP-date) value.
int parse_retry_after_header(const char *line, size_t len, long *out) {
    if (!line || !out || len < 12) return 0;
    if (strncasecmp(line, "Retry-After:", 12) != 0) return 0;
    size_t i = 12;
    while (i < len && (line[i] == ' ' || line[i] == '\t')) i++;
    if (i >= len || !isdigit((unsigned char)line[i])) return 0;
    long val = 0;
    while (i < len && isdigit((unsigned char)line[i])) {
        if (val <= 86400) val = val * 10 + (line[i] - '0');
        i++;
    }
    if (val > 86400) val = 86400;
    *out = val;
    return 1;
}

// CURLOPT_HEADERFUNCTION that records Retry-After into a long (-1 = absent).
static size_t retry_after_header_callback(char *buffer, size_t size, size_t nitems, void *userdata) {
    size_t total = size * nitems;
    long *ra = (long *)userdata;
    long v;
    if (ra && parse_retry_after_header(buffer, total, &v)) *ra = v;
    return total;
}

static const char* api_execute_url(void) {
    static char *url = NULL;
    if (!url) {
        const char *b = api_base();
        url = malloc(strlen(b) + sizeof("/execute"));
        if (!url) return "https://api.unsandbox.com/execute";
        sprintf(url, "%s/execute", b);
    }
    return url;
}

// WebSocket endpoint derived from the API base URL: host, port, TLS on/off
__attribute__((unused))
static const char* api_ws_host(int *port, int *use_ssl) {
    static char host[256];
    const char *b = api_base();
    int ssl = 1;
    if (strncmp(b, "https://", 8) == 0) b += 8;
    else if (strncmp(b, "http://", 7) == 0) { b += 7; ssl = 0; }
    size_t n = strcspn(b, ":/");
    if (n >= sizeof(host)) n = sizeof(host) - 1;
    memcpy(host, b, n);
    host[n] = '\0';
    int p = ssl ? 443 : 80;
    if (b[n] == ':') p = atoi(b + n + 1);
    if (port) *port = p;
    if (use_ssl) *use_ssl = ssl;
    return host;
}

#define API_URL api_execute_url()

// Target OS from the global --os flag: NULL (field omitted, API default linux),
// "linux" or "freebsd". Sent as "os" in POST /execute, /sessions and /services only,
// so API versions that predate the field see byte-identical bodies when it is absent.
static const char *g_target_os = NULL;
#define API_BASE api_base()
#define PORTAL_BASE portal_base()

// Build the signed request path from fmt/args and the full URL as API_BASE + path,
// checking every snprintf so neither can silently truncate (which would sign one
// path while requesting another). On overflow both buffers are emptied, so
// libcurl refuses the empty URL and the caller takes its normal error path.
// Returns 0 on success, -1 on overflow/encoding error.
__attribute__((format(printf, 5, 6)))
static int un_api_url_path(char *url, size_t url_cap, char *path, size_t path_cap,
                           const char *fmt, ...) {
    if (!url || !url_cap || !path || !path_cap) return -1;
    va_list ap;
    va_start(ap, fmt);
    int n = vsnprintf(path, path_cap, fmt, ap);
    va_end(ap);
    if (n >= 0 && (size_t)n < path_cap) {
        int m = snprintf(url, url_cap, "%s%s", API_BASE, path);
        if (m >= 0 && (size_t)m < url_cap) return 0;
    }
    url[0] = '\0';
    path[0] = '\0';
    fprintf(stderr, "Error: request URL too long\n");
    return -1;
}
#define MAX_FILE_SIZE (100 * 1024 * 1024) // 100MB max single file
#define MAX_INPUT_FILES 1000
#define MAX_TOTAL_INPUT_SIZE (4096L * 1024 * 1024) // 4GB total across all input files
#define LARGE_UPLOAD_WARN_SIZE (1024L * 1024 * 1024) // Warn if total > 1GB
#define MAX_ENV_VARS 256  // LXC limit is typically higher
#define MAX_ENV_CONTENT_SIZE (64 * 1024)  // 64KB max env vault size
#define LANGUAGES_CACHE_TTL 3600  // 1 hour cache for languages list

// ============================================================================
// SHA-256 Implementation (for HMAC-SHA256)
// ============================================================================

static const uint32_t sha256_k[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
};

#define SHA256_ROTR(x, n) (((x) >> (n)) | ((x) << (32 - (n))))
#define SHA256_CH(x, y, z) (((x) & (y)) ^ (~(x) & (z)))
#define SHA256_MAJ(x, y, z) (((x) & (y)) ^ ((x) & (z)) ^ ((y) & (z)))
#define SHA256_EP0(x) (SHA256_ROTR(x, 2) ^ SHA256_ROTR(x, 13) ^ SHA256_ROTR(x, 22))
#define SHA256_EP1(x) (SHA256_ROTR(x, 6) ^ SHA256_ROTR(x, 11) ^ SHA256_ROTR(x, 25))
#define SHA256_SIG0(x) (SHA256_ROTR(x, 7) ^ SHA256_ROTR(x, 18) ^ ((x) >> 3))
#define SHA256_SIG1(x) (SHA256_ROTR(x, 17) ^ SHA256_ROTR(x, 19) ^ ((x) >> 10))

typedef struct {
    uint32_t state[8];
    uint64_t count;
    unsigned char buffer[64];
} UN_SHA256_CTX;

static void sha256_init(UN_SHA256_CTX *ctx) {
    ctx->state[0] = 0x6a09e667;
    ctx->state[1] = 0xbb67ae85;
    ctx->state[2] = 0x3c6ef372;
    ctx->state[3] = 0xa54ff53a;
    ctx->state[4] = 0x510e527f;
    ctx->state[5] = 0x9b05688c;
    ctx->state[6] = 0x1f83d9ab;
    ctx->state[7] = 0x5be0cd19;
    ctx->count = 0;
}

static void sha256_transform(UN_SHA256_CTX *ctx, const unsigned char *data) {
    uint32_t a, b, c, d, e, f, g, h, t1, t2, w[64];
    int i;

    for (i = 0; i < 16; i++) {
        w[i] = ((uint32_t)data[i * 4] << 24) | ((uint32_t)data[i * 4 + 1] << 16) |
               ((uint32_t)data[i * 4 + 2] << 8) | ((uint32_t)data[i * 4 + 3]);
    }
    for (i = 16; i < 64; i++) {
        w[i] = SHA256_SIG1(w[i - 2]) + w[i - 7] + SHA256_SIG0(w[i - 15]) + w[i - 16];
    }

    a = ctx->state[0]; b = ctx->state[1]; c = ctx->state[2]; d = ctx->state[3];
    e = ctx->state[4]; f = ctx->state[5]; g = ctx->state[6]; h = ctx->state[7];

    for (i = 0; i < 64; i++) {
        t1 = h + SHA256_EP1(e) + SHA256_CH(e, f, g) + sha256_k[i] + w[i];
        t2 = SHA256_EP0(a) + SHA256_MAJ(a, b, c);
        h = g; g = f; f = e; e = d + t1;
        d = c; c = b; b = a; a = t1 + t2;
    }

    ctx->state[0] += a; ctx->state[1] += b; ctx->state[2] += c; ctx->state[3] += d;
    ctx->state[4] += e; ctx->state[5] += f; ctx->state[6] += g; ctx->state[7] += h;
}

static void sha256_update(UN_SHA256_CTX *ctx, const unsigned char *data, size_t len) {
    size_t i, index, part_len;
    index = (size_t)(ctx->count & 0x3F);
    ctx->count += len;
    part_len = 64 - index;
    if (len >= part_len) {
        memcpy(&ctx->buffer[index], data, part_len);
        sha256_transform(ctx, ctx->buffer);
        for (i = part_len; i + 63 < len; i += 64)
            sha256_transform(ctx, &data[i]);
        index = 0;
    } else {
        i = 0;
    }
    memcpy(&ctx->buffer[index], &data[i], len - i);
}

static void sha256_final(UN_SHA256_CTX *ctx, unsigned char hash[32]) {
    unsigned char pad[64];
    unsigned char count_bits[8];
    size_t index, pad_len;
    uint64_t bits = ctx->count * 8;
    int i;

    for (i = 0; i < 8; i++) {
        count_bits[i] = (unsigned char)(bits >> (56 - i * 8));
    }

    index = (size_t)(ctx->count & 0x3F);
    pad_len = (index < 56) ? (56 - index) : (120 - index);
    memset(pad, 0, pad_len);
    pad[0] = 0x80;
    sha256_update(ctx, pad, pad_len);
    sha256_update(ctx, count_bits, 8);

    for (i = 0; i < 8; i++) {
        hash[i * 4] = (unsigned char)(ctx->state[i] >> 24);
        hash[i * 4 + 1] = (unsigned char)(ctx->state[i] >> 16);
        hash[i * 4 + 2] = (unsigned char)(ctx->state[i] >> 8);
        hash[i * 4 + 3] = (unsigned char)(ctx->state[i]);
    }
}

// Compute raw SHA-256 hash (32 bytes)
static void sha256_raw(const unsigned char *data, size_t len, unsigned char hash[32]) {
    UN_SHA256_CTX ctx;
    sha256_init(&ctx);
    sha256_update(&ctx, data, len);
    sha256_final(&ctx, hash);
}

// ============================================================================
// HMAC-SHA256 Implementation
// ============================================================================

#define HMAC_SHA256_BLOCK_SIZE 64
#define HMAC_SHA256_HASH_SIZE 32

// Compute HMAC-SHA256 and return as lowercase hex string (64 chars + null)
static char* hmac_sha256_hex(const char *key, size_t key_len, const char *data, size_t data_len) {
    unsigned char k_ipad[HMAC_SHA256_BLOCK_SIZE];
    unsigned char k_opad[HMAC_SHA256_BLOCK_SIZE];
    unsigned char tk[HMAC_SHA256_HASH_SIZE];
    unsigned char inner_hash[HMAC_SHA256_HASH_SIZE];
    unsigned char final_hash[HMAC_SHA256_HASH_SIZE];
    size_t i;

    // If key is longer than block size, hash it first
    if (key_len > HMAC_SHA256_BLOCK_SIZE) {
        sha256_raw((const unsigned char *)key, key_len, tk);
        key = (const char *)tk;
        key_len = HMAC_SHA256_HASH_SIZE;
    }

    // XOR key with ipad and opad values
    memset(k_ipad, 0x36, HMAC_SHA256_BLOCK_SIZE);
    memset(k_opad, 0x5c, HMAC_SHA256_BLOCK_SIZE);
    for (i = 0; i < key_len; i++) {
        k_ipad[i] ^= (unsigned char)key[i];
        k_opad[i] ^= (unsigned char)key[i];
    }

    // Inner hash: SHA256(k_ipad || data)
    UN_SHA256_CTX ctx;
    sha256_init(&ctx);
    sha256_update(&ctx, k_ipad, HMAC_SHA256_BLOCK_SIZE);
    sha256_update(&ctx, (const unsigned char *)data, data_len);
    sha256_final(&ctx, inner_hash);

    // Outer hash: SHA256(k_opad || inner_hash)
    sha256_init(&ctx);
    sha256_update(&ctx, k_opad, HMAC_SHA256_BLOCK_SIZE);
    sha256_update(&ctx, inner_hash, HMAC_SHA256_HASH_SIZE);
    sha256_final(&ctx, final_hash);

    // Convert to hex
    char *hex = malloc(65);
    if (!hex) return NULL;
    for (i = 0; i < HMAC_SHA256_HASH_SIZE; i++) {
        sprintf(hex + i * 2, "%02x", final_hash[i]);
    }
    hex[64] = '\0';
    return hex;
}

// Sign a request: HMAC-SHA256(secret_key, timestamp:method:path:body)
// Returns signature as hex string (caller must free)
// body can be NULL for bodyless requests (GET, DELETE)
static char* sign_request(const char *secret_key, long timestamp, const char *method, const char *path, const char *body) {
    // Build message: "timestamp:method:path:body"
    // Body is included raw to prevent tampering (empty string if NULL)
    char ts_str[32];
    snprintf(ts_str, sizeof(ts_str), "%ld", timestamp);

    const char *body_str = body ? body : "";
    size_t msg_len = strlen(ts_str) + 1 + strlen(method) + 1 + strlen(path) + 1 + strlen(body_str);
    char *message = malloc(msg_len + 1);
    if (!message) return NULL;

    snprintf(message, msg_len + 1, "%s:%s:%s:%s", ts_str, method, path, body_str);

    char *signature = hmac_sha256_hex(secret_key, strlen(secret_key), message, strlen(message));
    free(message);
    return signature;
}

// ============================================================================
// Account Credentials Management (~/.unsandbox/accounts.csv)
// ============================================================================

typedef struct {
    char *public_key;   // unsb-pk-xxxx-xxxx-xxxx-xxxx - used as bearer token to identify account
    char *secret_key;   // unsb-sk-xxxxx-xxxxx-xxxxx-xxxxx - used only for HMAC signing, never transmitted
} UnsandboxCredentials;

// Home directory for ~/.unsandbox: $HOME when set and non-empty, else the
// passwd entry's non-empty pw_dir, else NULL. An empty HOME must never turn
// into "/.unsandbox/..." at the filesystem root.
const char *un_home_dir(void) {
    const char *home = getenv("HOME");
    if (home && home[0]) return home;
    struct passwd *pw = getpwuid(getuid());
    if (pw && pw->pw_dir && pw->pw_dir[0]) return pw->pw_dir;
    return NULL;
}

// Get path to ~/.unsandbox/accounts.csv
static char* get_accounts_csv_path(void) {
    const char *home = un_home_dir();
    if (!home) return NULL;

    char *path = malloc(strlen(home) + 32);
    if (!path) return NULL;
    sprintf(path, "%s/.unsandbox/accounts.csv", home);
    return path;
}

// Ensure ~/.unsandbox directory exists
__attribute__((unused))
static void ensure_unsandbox_dir(void) {
    const char *home = un_home_dir();
    if (!home) return;

    char dir[512];
    snprintf(dir, sizeof(dir), "%s/.unsandbox", home);
    mkdir(dir, 0700);
}

// Parse a non-negative integer account index strictly (rejects empty, negative,
// whitespace, non-numeric, trailing garbage, or overflow).
// Returns 0 on success (storing into *out_index), -1 on invalid input.
int parse_account_index(const char *str, int *out_index) {
    if (!str || str[0] == '\0') return -1;
    // Must consist solely of ASCII digits (rejects leading spaces, '+', '-', etc.)
    for (const unsigned char *p = (const unsigned char *)str; *p; p++) {
        if (!isdigit(*p)) return -1;
    }
    errno = 0;
    char *endptr = NULL;
    long val = strtol(str, &endptr, 10);
    if (errno == ERANGE || endptr == str || *endptr != '\0' || val < 0 || val > INT_MAX) {
        return -1;
    }
    if (out_index) *out_index = (int)val;
    return 0;
}

// Parse a decimal integer strictly into [min, max]: the whole string must be
// digits (optional leading '-'), so "80abc", "", " 8" and overflow all fail
// instead of silently becoming 0 or 80 the way atoi() would.
// Returns 0 on success (storing into *out), -1 on invalid input.
int un_parse_int_range(const char *str, long min, long max, int *out) {
    if (!str || str[0] == '\0') return -1;
    const unsigned char *p = (const unsigned char *)str;
    if (*p == '-') p++;
    if (!*p) return -1;
    for (; *p; p++) {
        if (!isdigit(*p)) return -1;
    }
    errno = 0;
    char *endptr = NULL;
    long val = strtol(str, &endptr, 10);
    if (errno == ERANGE || endptr == str || *endptr != '\0') return -1;
    if (val < min || val > max || val < INT_MIN || val > INT_MAX) return -1;
    if (out) *out = (int)val;
    return 0;
}

// fopen(path, "r") that refuses to follow a symlink at path (O_NOFOLLOW).
// Returns NULL with errno set (ELOOP for a symlink) on failure.
static FILE* fopen_read_nofollow(const char *path) {
    if (!path) { errno = EINVAL; return NULL; }
    // O_NONBLOCK so a FIFO planted at path cannot hang the open; cleared
    // again below (it has no effect on regular files).
    int fd = open(path, O_RDONLY | O_NOFOLLOW | O_CLOEXEC | O_NONBLOCK);
    if (fd < 0) return NULL;
    int fl = fcntl(fd, F_GETFL);
    if (fl >= 0) (void)fcntl(fd, F_SETFL, fl & ~O_NONBLOCK);
    FILE *f = fdopen(fd, "r");
    if (!f) { int e = errno; close(fd); errno = e; return NULL; }
    return f;
}

// Load account from ~/.unsandbox/accounts.csv by index (0-based)
// Format: public_key,secret_key (one per line)
// index -1 means use first valid account
static UnsandboxCredentials* load_credentials_from_csv(int account_index) {
    char *path = get_accounts_csv_path();
    if (!path) return NULL;

    FILE *f = fopen_read_nofollow(path);  // refuse a symlinked accounts.csv
    free(path);
    if (!f) return NULL;

    char line[1024];
    UnsandboxCredentials *creds = NULL;
    int current_index = 0;

    while (fgets(line, sizeof(line), f)) {
        // Strip trailing LF/CR (supports both Unix LF and Windows CRLF)
        size_t len = strlen(line);
        while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r')) {
            line[--len] = '\0';
        }

        // Skip empty lines and comments
        if (line[0] == '\0' || line[0] == '#') continue;

        // Parse CSV: public_key,secret_key[,comment]
        char *comma = strchr(line, ',');
        if (!comma) continue;

        *comma = '\0';
        char *pk = line;
        char *sk = comma + 1;

        // Strip optional 3rd field (comment) after second comma
        char *comma2 = strchr(sk, ',');
        if (comma2) *comma2 = '\0';

        // Validate key prefixes
        if (strncmp(pk, "unsb-pk-", 8) != 0) continue;
        if (strncmp(sk, "unsb-sk-", 8) != 0) continue;

        // Check if this is the account we want
        if (account_index >= 0 && current_index != account_index) {
            current_index++;
            continue;
        }

        creds = malloc(sizeof(UnsandboxCredentials));
        if (!creds) break;

        creds->public_key = strdup(pk);
        creds->secret_key = strdup(sk);

        if (!creds->public_key || !creds->secret_key) {
            free(creds->public_key);
            free(creds->secret_key);
            free(creds);
            creds = NULL;
        }
        break;
    }

    fclose(f);
    return creds;
}

// Count total accounts in CSV
__attribute__((unused))
static int count_accounts_in_csv(void) {
    char *path = get_accounts_csv_path();
    if (!path) return 0;

    FILE *f = fopen_read_nofollow(path);  // refuse a symlinked accounts.csv
    free(path);
    if (!f) return 0;

    char line[1024];
    int count = 0;

    while (fgets(line, sizeof(line), f)) {
        size_t len = strlen(line);
        while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r')) {
            line[--len] = '\0';
        }
        if (line[0] == '\0' || line[0] == '#') continue;
        char *comma = strchr(line, ',');
        if (!comma) continue;
        *comma = '\0';
        if (strncmp(line, "unsb-pk-", 8) == 0 && strncmp(comma + 1, "unsb-sk-", 8) == 0) {
            count++;
        }
    }

    fclose(f);
    return count;
}

// Get credentials using POSIX priority: CLI flags > --account > env vars > CSV file
// cli_pk/cli_sk: from -p/-k flags (can be NULL)
// account_index: from --account flag (-1 means use env var or default to 0)
static UnsandboxCredentials* get_credentials(const char *cli_pk, const char *cli_sk, int account_index) {
    // Priority 1: CLI flags (-p and -k) - highest priority per POSIX convention
    int has_cli_pk = (cli_pk && cli_pk[0] != '\0');
    int has_cli_sk = (cli_sk && cli_sk[0] != '\0');
    if (has_cli_pk != has_cli_sk) {
        fprintf(stderr, "Error: Both -p (public key) and -k (secret key) must be provided together\n");
        return NULL;
    }
    if (has_cli_pk && has_cli_sk) {
        UnsandboxCredentials *creds = malloc(sizeof(UnsandboxCredentials));
        if (!creds) return NULL;

        creds->public_key = strdup(cli_pk);
        creds->secret_key = strdup(cli_sk);

        if (!creds->public_key || !creds->secret_key) {
            free(creds->public_key);
            free(creds->secret_key);
            free(creds);
            return NULL;
        }
        return creds;
    }

    // Priority 2: --account N flag → explicit CSV lookup
    // When the user explicitly selects an account, go straight to accounts.csv.
    // Env vars are intentionally bypassed — an explicit flag must win over ambient env.
    if (account_index >= 0) {
        return load_credentials_from_csv(account_index);
    }

    // Priority 3: Environment variables (keys)
    const char *env_pk = getenv("UNSANDBOX_PUBLIC_KEY");
    const char *env_sk = getenv("UNSANDBOX_SECRET_KEY");
    int has_env_pk = (env_pk && env_pk[0] != '\0');
    int has_env_sk = (env_sk && env_sk[0] != '\0');
    if (has_env_pk != has_env_sk) {
        fprintf(stderr, "Error: Both UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY must be set together\n");
        return NULL;
    }

    if (has_env_pk && has_env_sk) {
        UnsandboxCredentials *creds = malloc(sizeof(UnsandboxCredentials));
        if (!creds) return NULL;

        creds->public_key = strdup(env_pk);
        creds->secret_key = strdup(env_sk);

        if (!creds->public_key || !creds->secret_key) {
            free(creds->public_key);
            free(creds->secret_key);
            free(creds);
            return NULL;
        }
        return creds;
    }

    // Priority 4: Config file (~/.unsandbox/accounts.csv)
    // Use UNSANDBOX_ACCOUNT env var, or default to account 0
    int csv_index = 0;
    const char *env_account = getenv("UNSANDBOX_ACCOUNT");
    if (env_account && env_account[0] != '\0') {
        if (parse_account_index(env_account, &csv_index) != 0) {
            fprintf(stderr, "Error: Invalid UNSANDBOX_ACCOUNT '%s' (expected non-negative integer)\n", env_account);
            return NULL;
        }
    }
    return load_credentials_from_csv(csv_index);
}

// Overwrite a secret before freeing it; the volatile pointer keeps the
// compiler from eliding the stores as dead.
static void wipe_string(char *p) {
    if (!p) return;
    volatile char *v = p;
    while (*v) *v++ = '\0';
}

static void free_credentials(UnsandboxCredentials *creds) {
    if (!creds) return;
    free(creds->public_key);
    wipe_string(creds->secret_key);
    free(creds->secret_key);
    free(creds);
}

// ============================================================================
// End Credentials Management
// ============================================================================

// ============================================================================
// HMAC Auth Headers Helper
// ============================================================================

// Values spliced into an HTTP header line (Authorization bearer key,
// X-Sudo-OTP, X-Sudo-Challenge): reject CR, LF and every other control byte
// (< 0x20, 0x7F) so a credential, typed OTP or server-supplied challenge_id
// can never inject extra headers.
static int http_header_value_ok(const char *v) {
    if (!v) return 0;
    for (const unsigned char *p = (const unsigned char *)v; *p; p++) {
        if (*p < 0x20 || *p == 0x7F) return 0;
    }
    return 1;
}

// Add HMAC authentication headers to a curl_slist
// Returns a new slist with auth headers appended (caller must free with curl_slist_free_all)
// method: "GET", "POST", etc.
// path: e.g., "/execute", "/services", "/sessions"
//
// Adds these headers:
//   Authorization: Bearer <public_key>                                 (identifies account)
//   X-Timestamp: <unix_timestamp>                                      (replay prevention)
//   X-Signature: <HMAC-SHA256(secret_key, timestamp:method:path:body)> (proves secret + body integrity)
// body can be NULL for bodyless requests (GET, DELETE)
//
// On a public key holding control bytes (CR/LF header injection) or too long
// for the Authorization line, or when signing fails, frees the incoming list
// and returns NULL. Callers must then not send the request at all (see
// un_signed_perform): it would go out unauthenticated.
static struct curl_slist* add_hmac_auth_headers(struct curl_slist *headers,
                                                  const UnsandboxCredentials *creds,
                                                  const char *method,
                                                  const char *path,
                                                  const char *body) {
    if (!creds || !creds->public_key || !creds->secret_key) return headers;

    if (!http_header_value_ok(creds->public_key)) {
        fprintf(stderr, "Error: public key contains control characters; refusing to send it in a header\n");
        curl_slist_free_all(headers);
        return NULL;
    }

    long timestamp = (long)time(NULL);
    // The server verifies against the request path without the query string
    // (conn.request_path), so sign only the part before '?'. Signing the query
    // made every request with one fail as "Invalid HMAC signature" (e.g.
    // `un service --logs`, which asks for ?all=true).
    char sign_path[1024];
    snprintf(sign_path, sizeof(sign_path), "%s", path);
    char *q = strchr(sign_path, '?');
    if (q) *q = '\0';
    char *signature = sign_request(creds->secret_key, timestamp, method, sign_path, body);
    if (!signature) {
        fprintf(stderr, "Error: failed to sign request\n");
        curl_slist_free_all(headers);
        return NULL;
    }

    char auth_header[512];
    char ts_header[64];
    char sig_header[128];

    // Public key identifies the account (server looks up by key)
    int n = snprintf(auth_header, sizeof(auth_header), "Authorization: Bearer %s", creds->public_key);
    if (n < 0 || (size_t)n >= sizeof(auth_header)) {
        fprintf(stderr, "Error: public key too long for Authorization header\n");
        free(signature);
        curl_slist_free_all(headers);
        return NULL;
    }
    // Timestamp prevents replay attacks (server checks ±5 minutes)
    snprintf(ts_header, sizeof(ts_header), "X-Timestamp: %ld", timestamp);
    // Signature proves possession of secret key and body integrity
    snprintf(sig_header, sizeof(sig_header), "X-Signature: %s", signature);

    headers = curl_slist_append(headers, auth_header);
    headers = curl_slist_append(headers, ts_header);
    headers = curl_slist_append(headers, sig_header);

    free(signature);
    return headers;
}

// True when full credentials were supplied, so the request must be signed,
// but add_hmac_auth_headers() failed and handed back NULL.
static int hmac_headers_failed(const struct curl_slist *headers,
                               const UnsandboxCredentials *creds) {
    return creds && creds->public_key && creds->secret_key && !headers;
}

// curl_easy_perform for a request whose headers came from
// add_hmac_auth_headers(). When signing failed nothing is sent: it returns
// CURLE_LOGIN_DENIED instead, so the caller's existing transport-error path
// frees curl, headers and buffers and returns that function's usual error
// value rather than issuing the request unauthenticated. Append any other
// headers BEFORE signing: a later curl_slist_append would turn the NULL back
// into a non-NULL list and hide the failure (the sudo paths that must append
// afterwards check hmac_headers_failed() explicitly).
static CURLcode un_signed_perform(CURL *curl, const struct curl_slist *headers,
                                  const UnsandboxCredentials *creds) {
    if (hmac_headers_failed(headers, creds)) return CURLE_LOGIN_DENIED;
    return curl_easy_perform(curl);
}

// ============================================================================
// End HMAC Auth Headers Helper
// ============================================================================

// Polling delays (milliseconds) - matches opencompletion.com cadence
// Cumulative: 300ms, 750ms, 1450ms, 2350ms, 3000ms, 4600ms, 6600ms+
static const int POLL_DELAYS[] = {300, 450, 700, 900, 650, 1600, 2000};
#define POLL_DELAYS_COUNT 7
#define POLL_MAX_CONSECUTIVE_ERRORS 30
#define POLL_ERROR_BACKOFF_MS 2000

// Response buffer structure
struct ResponseBuffer {
    char *data;
    size_t size;
};

// Initialize a ResponseBuffer with a NUL-terminated 1-byte allocation so
// empty HTTP responses (0-byte body) never leave response.data uninitialized.
static int response_buffer_init(struct ResponseBuffer *rb) {
    if (!rb) return 0;
    rb->data = calloc(1, 1);
    rb->size = 0;
    return rb->data != NULL;
}

// Input file structure
struct InputFile {
    char *filename;
    char *content_base64;
};

// Environment variable structure
struct EnvVar {
    char *key;
    char *value;
};

// Upper bound on a single buffered HTTP response body
#define UN_MAX_RESPONSE_BYTES (256UL * 1024UL * 1024UL)

// Write callback for libcurl
static size_t write_callback(void *contents, size_t size, size_t nmemb, void *userp) {
    if (nmemb != 0 && size > SIZE_MAX / nmemb) return 0;
    size_t realsize = size * nmemb;
    struct ResponseBuffer *mem = (struct ResponseBuffer *)userp;

    // Overflow guard + hard cap on total response size
    if (realsize > SIZE_MAX - mem->size - 1 ||
        mem->size + realsize > UN_MAX_RESPONSE_BYTES) {
        fprintf(stderr, "Error: response exceeds %lu bytes\n", (unsigned long)UN_MAX_RESPONSE_BYTES);
        return 0;
    }

    char *ptr = realloc(mem->data, mem->size + realsize + 1);
    if (!ptr) {
        fprintf(stderr, "Error: out of memory\n");
        return 0;
    }

    mem->data = ptr;
    memcpy(&(mem->data[mem->size]), contents, realsize);
    mem->size += realsize;
    mem->data[mem->size] = 0;

    return realsize;
}

// Base64 encoding table
static const char base64_table[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

// Base64 encode
char* base64_encode(const unsigned char *data, size_t input_length, size_t *output_length) {
    if (!output_length) return NULL;
    // 4 * ((input_length + 2) / 3) + 1 must not wrap size_t
    if (input_length > (SIZE_MAX - 1) / 4 * 3 - 2) return NULL;
    *output_length = 4 * ((input_length + 2) / 3);
    char *encoded = malloc(*output_length + 1);
    if (!encoded) return NULL;

    size_t i, j;
    for (i = 0, j = 0; i < input_length;) {
        uint32_t octet_a = i < input_length ? data[i++] : 0;
        uint32_t octet_b = i < input_length ? data[i++] : 0;
        uint32_t octet_c = i < input_length ? data[i++] : 0;
        uint32_t triple = (octet_a << 16) + (octet_b << 8) + octet_c;

        encoded[j++] = base64_table[(triple >> 18) & 0x3F];
        encoded[j++] = base64_table[(triple >> 12) & 0x3F];
        encoded[j++] = base64_table[(triple >> 6) & 0x3F];
        encoded[j++] = base64_table[triple & 0x3F];
    }

    // Add padding
    int mod = input_length % 3;
    if (mod > 0) {
        encoded[*output_length - 1] = '=';
        if (mod == 1) encoded[*output_length - 2] = '=';
    }

    encoded[*output_length] = '\0';
    return encoded;
}

// Base64 decode
unsigned char* base64_decode(const char *data, size_t input_length, size_t *output_length) {
    if (!output_length) return NULL;
    *output_length = 0;

    if (input_length == 0) {
        return calloc(1, 1);
    }
    if (!data || input_length < 4 || (input_length % 4) != 0) {
        return NULL;
    }

    size_t out_len = (input_length / 4) * 3;
    if (data[input_length - 1] == '=') out_len--;
    if (data[input_length - 2] == '=') out_len--;

    unsigned char *decoded = malloc(out_len + 1);
    if (!decoded) return NULL;

    int decoding_table[256];
    for (int i = 0; i < 256; i++) decoding_table[i] = -1;
    for (int i = 0; i < 64; i++) decoding_table[(unsigned char)base64_table[i]] = i;

    size_t i = 0, j = 0;
    while (i < input_length) {
        unsigned char c0 = (unsigned char)data[i++];
        unsigned char c1 = (unsigned char)data[i++];
        unsigned char c2 = (unsigned char)data[i++];
        unsigned char c3 = (unsigned char)data[i++];

        int is_last = (i == input_length);
        int v0 = decoding_table[c0];
        int v1 = decoding_table[c1];
        int v2 = (c2 == '=' && is_last && c3 == '=') ? 0 : decoding_table[c2];
        int v3 = (c3 == '=' && is_last) ? 0 : decoding_table[c3];

        if (v0 < 0 || v1 < 0 || v2 < 0 || v3 < 0) {
            free(decoded);
            return NULL;
        }

        uint32_t triple = ((uint32_t)v0 << 18) | ((uint32_t)v1 << 12) |
                          ((uint32_t)v2 << 6) | (uint32_t)v3;

        if (j < out_len) decoded[j++] = (unsigned char)((triple >> 16) & 0xFF);
        if (j < out_len) decoded[j++] = (unsigned char)((triple >> 8) & 0xFF);
        if (j < out_len) decoded[j++] = (unsigned char)(triple & 0xFF);
    }

    decoded[out_len] = '\0';
    *output_length = out_len;
    return decoded;
}

// Map an interpreter basename (e.g. "python3", "perl6", "Rscript") to an API
// language. Exact names are checked first so the most specific interpreter
// wins ("perl6" -> raku before "perl"); then trailing version suffixes are
// stripped ("python3.12" -> python, "tclsh8.6" -> tcl, "lua5.4" -> lua).
static const char* shebang_interpreter_language(const char *name, size_t len) {
    static const struct { const char *interp; const char *lang; } map[] = {
        {"perl6", "raku"}, {"raku", "raku"}, {"rakudo", "raku"},
        {"perl", "perl"},
        {"python", "python"}, {"python2", "python"}, {"python3", "python"},
        {"pypy", "python"}, {"pypy3", "python"},
        {"node", "javascript"}, {"nodejs", "javascript"},
        {"tsx", "typescript"}, {"ts-node", "typescript"},
        {"deno", "deno"},
        {"lumbda", "lumbda"}, {"lumbda-py", "lumbda"}, {"lumbda-asm", "lumbda"},
        {"pwsh", "powershell"}, {"powershell", "powershell"},
        {"Rscript", "r"},
        {"escript", "erlang"},
        {"elixir", "elixir"},
        {"ruby", "ruby"},
        {"php", "php"},
        {"lua", "lua"}, {"luajit", "lua"},
        {"bash", "bash"}, {"sh", "bash"},
        {"tclsh", "tcl"}, {"wish", "tcl"},
        {"guile", "scheme"}, {"scheme", "scheme"},
        {"sbcl", "commonlisp"}, {"clisp", "commonlisp"},
        {"clojure", "clojure"}, {"bb", "clojure"},
        {"crystal", "crystal"},
        {"groovy", "groovy"},
        {"awk", "awk"}, {"gawk", "awk"}, {"mawk", "awk"}, {"nawk", "awk"},
        {"julia", "julia"},
        {"dart", "dart"},
        {"kotlin", "kotlin"},
        {"swipl", "prolog"},
        {"gforth", "forth"},
        {"ocaml", "ocaml"},
        {"runhaskell", "haskell"}, {"runghc", "haskell"},
        {NULL, NULL}
    };

    for (int pass = 0; pass < 2; pass++) {
        if (pass == 1) {
            // Strip version suffix: digits, dots, dashes ("gforth-0.7" -> "gforth")
            size_t stripped = len;
            while (stripped > 0 && (isdigit((unsigned char)name[stripped - 1]) ||
                                    name[stripped - 1] == '.' || name[stripped - 1] == '-'))
                stripped--;
            if (stripped == len || stripped == 0) break;
            len = stripped;
        }
        for (int i = 0; map[i].interp; i++) {
            if (strlen(map[i].interp) == len && strncmp(map[i].interp, name, len) == 0)
                return map[i].lang;
        }
    }
    return NULL;
}

// Detect language from shebang line. Only line 1 is inspected, and only when
// it starts with "#!". Handles direct paths ("#!/usr/bin/python3") and env
// style ("#!/usr/bin/env python3", "#!/usr/bin/env -S deno run").
const char* detect_language_from_shebang(const char *code) {
    if (!code || code[0] != '#' || code[1] != '!') return NULL;

    const char *p = code + 2;
    const char *eol = p;
    while (*eol && *eol != '\n' && *eol != '\r') eol++;

    int via_env = 0;
    for (;;) {
        // Next whitespace-delimited token on line 1
        while (p < eol && (*p == ' ' || *p == '\t')) p++;
        if (p >= eol) return NULL;
        const char *tok = p;
        while (p < eol && *p != ' ' && *p != '\t') p++;
        size_t tok_len = (size_t)(p - tok);

        if (via_env) {
            if (tok[0] == '-') {
                // "-S" may be glued to its command: "-Sdeno"
                if (tok_len > 2 && tok[1] == 'S') { tok += 2; tok_len -= 2; }
                else continue;
            } else if (memchr(tok, '=', tok_len)) {
                continue;  // env VAR=value assignment
            }
        }

        // Basename of the interpreter path
        const char *base = tok;
        for (const char *c = tok; c < tok + tok_len; c++) {
            if (*c == '/') base = c + 1;
        }
        size_t base_len = (size_t)(tok + tok_len - base);
        if (base_len == 0) return NULL;

        if (!via_env && base_len == 3 && strncmp(base, "env", 3) == 0) {
            via_env = 1;
            continue;
        }
        return shebang_interpreter_language(base, base_len);
    }
}

// Detect language from file extension
// Compound suffixes (".deno.ts", ".dotnet.cs") are checked before the
// single extension, and all matching is case-insensitive (".PY", ".F90").
const char* detect_language_from_extension(const char *filename) {
    if (!filename) return NULL;
    const char *ext = strrchr(filename, '.');
    if (!ext) return NULL;
    ext++;
    // A dot in a directory name ("pkg.d/run") is not an extension
    if (strchr(ext, '/')) return NULL;

    const char *slash = strrchr(filename, '/');
    const char *basename = slash ? slash + 1 : filename;
    size_t blen = strlen(basename);
    static const struct { const char *suffix; const char *lang; } compound[] = {
        {".deno.ts", "deno"},
        {".dotnet.cs", "dotnet"},
        {NULL, NULL}
    };
    for (int i = 0; compound[i].suffix; i++) {
        size_t slen = strlen(compound[i].suffix);
        // Need a stem before the suffix: "x.deno.ts", not ".deno.ts" alone
        if (blen > slen && strcasecmp(basename + blen - slen, compound[i].suffix) == 0)
            return compound[i].lang;
    }

    static const struct { const char *ext; const char *lang; } map[] = {
        {"py", "python"},
        {"js", "javascript"}, {"mjs", "javascript"}, {"cjs", "javascript"},
        {"ts", "typescript"},
        {"rb", "ruby"},
        {"php", "php"},
        {"pl", "perl"}, {"pm", "perl"},
        {"raku", "raku"}, {"rakumod", "raku"}, {"p6", "raku"}, {"pl6", "raku"},
        {"sh", "bash"}, {"bash", "bash"},
        {"r", "r"},
        {"lua", "lua"},
        {"go", "go"},
        {"rs", "rust"},
        {"c", "c"},
        {"cpp", "cpp"}, {"cc", "cpp"}, {"cxx", "cpp"},
        {"java", "java"},
        {"kt", "kotlin"}, {"kts", "kotlin"},
        {"m", "objc"},
        {"cs", "csharp"},
        {"fs", "fsharp"}, {"fsx", "fsharp"},
        {"hs", "haskell"},
        {"ml", "ocaml"},
        {"clj", "clojure"},
        {"scm", "scheme"}, {"ss", "scheme"},
        {"erl", "erlang"},
        {"ex", "elixir"}, {"exs", "elixir"},
        {"jl", "julia"},
        {"d", "d"},
        {"nim", "nim"},
        {"zig", "zig"},
        {"v", "v"},
        {"cr", "crystal"},
        {"dart", "dart"},
        {"groovy", "groovy"},
        {"f", "fortran"}, {"f90", "fortran"}, {"f95", "fortran"},
        {"f03", "fortran"}, {"f08", "fortran"},
        {"lisp", "commonlisp"}, {"cl", "commonlisp"},
        {"lsp", "lumbda"},
        {"cob", "cobol"}, {"cbl", "cobol"},
        {"tcl", "tcl"},
        {"awk", "awk"},
        {"pro", "prolog"}, {"p", "prolog"},
        {"4th", "forth"}, {"forth", "forth"}, {"fth", "forth"},
        {"ps1", "powershell"},
        {NULL, NULL}
    };
    for (int i = 0; map[i].ext; i++) {
        if (strcasecmp(ext, map[i].ext) == 0) return map[i].lang;
    }

    return NULL;
}

// Stream-read from FILE* into a dynamically growing buffer capped at max_size.
// Works safely on both seekable files and non-seekable streams (FIFOs, /dev/stdin, <(...)).
static char* read_stream_capped(FILE *f, size_t max_size, size_t *out_size, const char *label) {
    if (!f) return NULL;

    size_t cap = 4096;
    if (fseek(f, 0, SEEK_END) == 0) {
        long fsize = ftell(f);
        if (fsize >= 0 && fseek(f, 0, SEEK_SET) == 0) {
            if ((size_t)fsize > max_size) {
                fprintf(stderr, "Error: %s too large (max %zu bytes)\n", label, max_size);
                return NULL;
            }
            if ((size_t)fsize + 1 > cap) {
                cap = (size_t)fsize + 1;
            }
        } else {
            clearerr(f);
        }
    } else {
        clearerr(f);
    }

    char *content = malloc(cap);
    if (!content) {
        fprintf(stderr, "Error: out of memory\n");
        return NULL;
    }

    size_t total = 0;
    unsigned char chunk[8192];
    for (;;) {
        size_t n = fread(chunk, 1, sizeof(chunk), f);
        if (n > 0) {
            if (n > max_size - total) {
                fprintf(stderr, "Error: %s too large (max %zu bytes)\n", label, max_size);
                free(content);
                return NULL;
            }
            if (total + n + 1 > cap) {
                size_t new_cap = cap;
                while (new_cap < total + n + 1) {
                    if (new_cap > max_size / 2) {
                        new_cap = max_size + 1;
                        break;
                    }
                    new_cap *= 2;
                }
                char *tmp = realloc(content, new_cap);
                if (!tmp) {
                    fprintf(stderr, "Error: out of memory\n");
                    free(content);
                    return NULL;
                }
                content = tmp;
                cap = new_cap;
            }
            memcpy(content + total, chunk, n);
            total += n;
        }
        if (n < sizeof(chunk)) {
            if (ferror(f)) {
                fprintf(stderr, "Error: failed reading %s\n", label);
                free(content);
                return NULL;
            }
            break;
        }
    }

    content[total] = '\0';
    if (out_size) *out_size = total;
    return content;
}

// Read file contents
char* read_file(const char *filename, size_t *size) {
    if (!filename) return NULL;
    FILE *f = fopen(filename, "rb");
    if (!f) {
        fprintf(stderr, "Error: cannot open file '%s'\n", filename);
        return NULL;
    }

    size_t read_size = 0;
    char *content = read_stream_capped(f, MAX_FILE_SIZE, &read_size, "file");
    fclose(f);
    if (!content) return NULL;

    if (size) *size = read_size;
    return content;
}

// Escape JSON string
char* escape_json_string(const char *str) {
    if (!str) return NULL;
    size_t len = strlen(str);
    if (len > (SIZE_MAX - 1) / 6) return NULL;
    char *escaped = malloc(len * 6 + 1); // Worst case: \uXXXX for each char
    if (!escaped) return NULL;

    char *out = escaped;
    for (size_t i = 0; i < len; i++) {
        switch (str[i]) {
            case '"':  *out++ = '\\'; *out++ = '"'; break;
            case '\\': *out++ = '\\'; *out++ = '\\'; break;
            case '\b': *out++ = '\\'; *out++ = 'b'; break;
            case '\f': *out++ = '\\'; *out++ = 'f'; break;
            case '\n': *out++ = '\\'; *out++ = 'n'; break;
            case '\r': *out++ = '\\'; *out++ = 'r'; break;
            case '\t': *out++ = '\\'; *out++ = 't'; break;
            default:
                if ((unsigned char)str[i] < 32) {
                    sprintf(out, "\\u%04x", (unsigned char)str[i]);
                    out += 6;
                } else {
                    *out++ = str[i];
                }
                break;
        }
    }
    *out = 0;
    return escaped;
}

// Dynamic growable JSON builder (eliminates fixed stack/heap payload overflows and JSON injection)
typedef struct {
    char *buf;
    size_t len;
    size_t cap;
    int error;
} JsonBuilder;

static void jb_init(JsonBuilder *jb) {
    jb->cap = 256;
    jb->len = 0;
    jb->error = 0;
    jb->buf = malloc(jb->cap);
    if (!jb->buf) {
        jb->cap = 0;
        jb->error = 1;
    } else {
        jb->buf[0] = '\0';
    }
}

static int jb_reserve(JsonBuilder *jb, size_t extra) {
    if (jb->error) return 0;
    if (extra > SIZE_MAX - jb->len - 1) {
        jb->error = 1;
        return 0;
    }
    size_t needed = jb->len + extra + 1;
    if (needed <= jb->cap) return 1;
    size_t new_cap = jb->cap ? jb->cap : 256;
    while (new_cap < needed) {
        if (new_cap > SIZE_MAX / 2) {
            new_cap = needed;
            break;
        }
        new_cap *= 2;
    }
    char *p = realloc(jb->buf, new_cap);
    if (!p) {
        jb->error = 1;
        return 0;
    }
    jb->buf = p;
    jb->cap = new_cap;
    return 1;
}

static void jb_append_raw(JsonBuilder *jb, const char *s) {
    if (jb->error || !s) return;
    size_t n = strlen(s);
    if (!jb_reserve(jb, n)) return;
    memcpy(jb->buf + jb->len, s, n);
    jb->len += n;
    jb->buf[jb->len] = '\0';
}

static void jb_append_char(JsonBuilder *jb, char c) {
    if (jb->error) return;
    if (!jb_reserve(jb, 1)) return;
    jb->buf[jb->len++] = c;
    jb->buf[jb->len] = '\0';
}

static void jb_append_escaped_str(JsonBuilder *jb, const char *s) {
    if (jb->error) return;
    if (!s) s = "";
    char *esc = escape_json_string(s);
    if (!esc) {
        jb->error = 1;
        return;
    }
    jb_append_char(jb, '"');
    jb_append_raw(jb, esc);
    jb_append_char(jb, '"');
    free(esc);
}

static void jb_append_fmt(JsonBuilder *jb, const char *fmt, ...) {
    if (jb->error) return;
    va_list ap, ap2;
    va_start(ap, fmt);
    va_copy(ap2, ap);
    int n = vsnprintf(NULL, 0, fmt, ap);
    va_end(ap);
    if (n < 0) {
        va_end(ap2);
        jb->error = 1;
        return;
    }
    if (!jb_reserve(jb, (size_t)n)) {
        va_end(ap2);
        return;
    }
    vsnprintf(jb->buf + jb->len, jb->cap - jb->len, fmt, ap2);
    va_end(ap2);
    jb->len += (size_t)n;
}

static void jb_append_kv_str(JsonBuilder *jb, int *first, const char *key, const char *val) {
    if (jb->error) return;
    if (!*first) jb_append_char(jb, ',');
    *first = 0;
    jb_append_escaped_str(jb, key);
    jb_append_char(jb, ':');
    jb_append_escaped_str(jb, val);
}

static void jb_append_kv_int(JsonBuilder *jb, int *first, const char *key, int val) {
    if (jb->error) return;
    if (!*first) jb_append_char(jb, ',');
    *first = 0;
    jb_append_escaped_str(jb, key);
    jb_append_fmt(jb, ":%d", val);
}

__attribute__((unused))
static void jb_append_kv_bool(JsonBuilder *jb, int *first, const char *key, int val) {
    if (jb->error) return;
    if (!*first) jb_append_char(jb, ',');
    *first = 0;
    jb_append_escaped_str(jb, key);
    jb_append_raw(jb, val ? ":true" : ":false");
}

static void jb_append_ports_array(JsonBuilder *jb, int *first, const char *key, const char *ports) {
    if (jb->error || !ports || !ports[0]) return;
    char *ports_copy = strdup(ports);
    if (!ports_copy) {
        jb->error = 1;
        return;
    }
    if (!*first) jb_append_char(jb, ',');
    *first = 0;
    jb_append_escaped_str(jb, key);
    jb_append_raw(jb, ":[");
    char *saveptr = NULL;
    char *tok = strtok_r(ports_copy, ",", &saveptr);
    int pfirst = 1;
    while (tok) {
        while (*tok == ' ' || *tok == '\t') tok++;
        size_t tl = strlen(tok);
        while (tl > 0 && (tok[tl - 1] == ' ' || tok[tl - 1] == '\t')) tok[--tl] = '\0';
        int port = 0;
        if (un_parse_int_range(tok, 1, 65535, &port) != 0) {
            fprintf(stderr, "Error: invalid port '%s' (expected integer 1-65535)\n", tok);
            jb->error = 1;
            break;
        }
        if (!pfirst) jb_append_char(jb, ',');
        jb_append_fmt(jb, "%d", port);
        pfirst = 0;
        tok = strtok_r(NULL, ",", &saveptr);
    }
    free(ports_copy);
    jb_append_char(jb, ']');
}

__attribute__((unused))
static void jb_append_input_files(JsonBuilder *jb, int *first, struct InputFile *input_files, int input_file_count) {
    if (jb->error || input_file_count <= 0) return;
    if (!*first) jb_append_char(jb, ',');
    *first = 0;
    jb_append_raw(jb, "\"input_files\":[");
    for (int i = 0; i < input_file_count; i++) {
        if (i > 0) jb_append_char(jb, ',');
        jb_append_raw(jb, "{\"filename\":");
        jb_append_escaped_str(jb, input_files[i].filename);
        jb_append_raw(jb, ",\"content\":");
        jb_append_escaped_str(jb, input_files[i].content_base64);
        jb_append_char(jb, '}');
    }
    jb_append_char(jb, ']');
}

static char* jb_finish(JsonBuilder *jb) {
    if (jb->error) {
        free(jb->buf);
        jb->buf = NULL;
        jb->len = 0;
        jb->cap = 0;
        return NULL;
    }
    char *res = jb->buf;
    jb->buf = NULL;
    jb->len = 0;
    jb->cap = 0;
    return res;
}

// Strict basename validation for artifact filenames:
// Rejects empty, '.', '..', leading '-', path separators ('/', '\\'), control chars, and overly long names.
int is_safe_artifact_filename(const char *name) {
    if (!name || name[0] == '\0') return 0;
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0) return 0;
    if (name[0] == '-') return 0;
    size_t len = 0;
    for (const unsigned char *p = (const unsigned char *)name; *p; p++, len++) {
        if (*p == '/' || *p == '\\' || *p < 0x20 || *p == 0x7F) return 0;
        if (len >= 255) return 0;
    }
    return 1;
}

// Write an artifact file safely inside artifact_dir (or "." if NULL) without following symlinks.
static int write_artifact_file_safe(const char *artifact_dir, const char *fname,
                                    const unsigned char *data, size_t len, int make_executable) {
    if (!is_safe_artifact_filename(fname)) {
        fprintf(stderr, "Error: Refusing unsafe artifact filename '%s'\n", fname ? fname : "(null)");
        return -1;
    }

    const char *dir = (artifact_dir && artifact_dir[0] != '\0') ? artifact_dir : ".";
    int dirfd = open(dir, O_RDONLY | O_DIRECTORY);
    if (dirfd < 0) {
        fprintf(stderr, "Error: Cannot open artifact directory '%s': %s\n", dir, strerror(errno));
        return -1;
    }

    int fd = openat(dirfd, fname, O_WRONLY | O_CREAT | O_TRUNC | O_NOFOLLOW, 0644);
    close(dirfd);
    if (fd < 0) {
        fprintf(stderr, "Error: Cannot create artifact file '%s': %s\n", fname, strerror(errno));
        return -1;
    }

    size_t written = 0;
    while (written < len) {
        ssize_t n = write(fd, data + written, len - written);
        if (n < 0) {
            if (errno == EINTR) continue;
            fprintf(stderr, "Error: Failed writing artifact '%s': %s\n", fname, strerror(errno));
            close(fd);
            return -1;
        }
        written += (size_t)n;
    }

    if (make_executable) {
        // Add execute bits only where the umask-filtered create mode already
        // granted read (0644 -> 0755 under umask 022, 0600 -> 0700 under
        // umask 077): a fixed 0755 would widen a private file to the world.
        struct stat st;
        if (fstat(fd, &st) != 0 ||
            fchmod(fd, (st.st_mode & 0777) | ((st.st_mode & 0444) >> 2)) != 0) {
            fprintf(stderr, "Error: Failed setting permissions on artifact '%s': %s\n", fname, strerror(errno));
            close(fd);
            return -1;
        }
    }

    close(fd);
    return 0;
}

// True only for an absolute http:// or https:// URL with a non-empty host
// (not starting with '-') and no control, whitespace or DEL bytes: safe to
// hand to a browser opener as a single argv element.
static int is_safe_browser_url(const char *url) {
    if (!url || !*url) return 0;
    const char *rest;
    if (strncasecmp(url, "https://", 8) == 0) rest = url + 8;
    else if (strncasecmp(url, "http://", 7) == 0) rest = url + 7;
    else return 0;
    if (*rest == '\0' || *rest == '/' || *rest == '?' || *rest == '#' || *rest == '-') return 0;
    for (const unsigned char *p = (const unsigned char *)url; *p; p++) {
        if (*p <= 0x20 || *p == 0x7F) return 0;
    }
    return 1;
}

// Validate portal base URL scheme and build percent-encoded buy-credit URL.
// Returns heap-allocated URL string (caller must free), or NULL on invalid input.
char* build_key_buy_credit_url(const char *portal_url, const char *public_key) {
    if (!portal_url || !public_key || !public_key[0]) return NULL;
    if (!is_safe_browser_url(portal_url)) return NULL;
    for (const unsigned char *p = (const unsigned char *)portal_url; *p; p++) {
        if (*p <= 0x20 || *p == 0x7F || *p == '\'' || *p == '"' || *p == '<' || *p == '>') {
            return NULL;
        }
    }

    size_t base_len = strlen(portal_url);
    while (base_len > 0 && portal_url[base_len - 1] == '/') base_len--;
    size_t pk_len = strlen(public_key);
    if (pk_len > (SIZE_MAX - base_len - 32) / 3) return NULL;

    size_t cap = base_len + sizeof("/buy-credit?key=") + pk_len * 3 + 1;
    char *url = malloc(cap);
    if (!url) return NULL;

    memcpy(url, portal_url, base_len);
    size_t pos = base_len;
    const char *suffix = "/buy-credit?key=";
    size_t suffix_len = strlen(suffix);
    memcpy(url + pos, suffix, suffix_len);
    pos += suffix_len;

    for (size_t i = 0; i < pk_len; i++) {
        unsigned char c = (unsigned char)public_key[i];
        if (isalnum(c) || c == '-' || c == '_' || c == '.' || c == '~') {
            url[pos++] = (char)c;
        } else {
            pos += (size_t)snprintf(url + pos, cap - pos, "%%%02X", c);
        }
    }
    url[pos] = '\0';
    return url;
}

#ifndef _WIN32
// Launch a browser binary directly via fork() + execvp() with no shell interpretation.
__attribute__((unused))
static int exec_browser_cmd(const char *prog, const char *url) {
    pid_t pid = fork();
    if (pid < 0) return -1;
    if (pid == 0) {
        int devnull = open("/dev/null", O_RDWR);
        if (devnull >= 0) {
            dup2(devnull, STDOUT_FILENO);
            dup2(devnull, STDERR_FILENO);
            if (devnull > 2) close(devnull);
        }
        char *argv_exec[3];
        argv_exec[0] = (char *)prog;
        argv_exec[1] = (char *)url;
        argv_exec[2] = NULL;
        execvp(prog, argv_exec);
        _exit(127);
    }
    int status = 0;
    while (waitpid(pid, &status, 0) < 0) {
        if (errno != EINTR) return -1;
    }
    return (WIFEXITED(status) && WEXITSTATUS(status) == 0) ? 0 : -1;
}
#endif

__attribute__((unused))
static void launch_browser_url(const char *url) {
    // argv-only launch (fork + execvp, never system() / a shell / cmd start)
    if (!is_safe_browser_url(url)) return;
#ifdef __APPLE__
    (void)exec_browser_cmd("open", url);
#elif defined(__linux__)
    if (exec_browser_cmd("xdg-open", url) != 0) {
        (void)exec_browser_cmd("sensible-browser", url);
    }
#elif defined(_WIN32)
    (void)url;
#else
    (void)exec_browser_cmd("xdg-open", url);
#endif
}

// Advance past a JSON string starting at p (first char after opening '"').
// Properly handles consecutive backslashes (e.g., "foo\\" ends at the closing '"').
// Returns pointer to the closing '"', or pointer to '\0' if unterminated.
static const char* scan_json_string_end(const char *p) {
    while (*p) {
        if (*p == '\\' && p[1]) {
            p += 2;
            continue;
        }
        if (*p == '"') {
            return p;
        }
        p++;
    }
    return p;
}

static int hex_digit_val(char c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'a' && c <= 'f') return 10 + (c - 'a');
    if (c >= 'A' && c <= 'F') return 10 + (c - 'A');
    return -1;
}

// Parse 4 hex digits into *out_val; returns 1 on success, 0 on failure.
static int parse_hex4(const char *p, unsigned int *out_val) {
    int h0 = hex_digit_val(p[0]);
    int h1 = hex_digit_val(p[1]);
    int h2 = hex_digit_val(p[2]);
    int h3 = hex_digit_val(p[3]);
    if (h0 < 0 || h1 < 0 || h2 < 0 || h3 < 0) return 0;
    *out_val = ((unsigned int)h0 << 12) | ((unsigned int)h1 << 8) |
               ((unsigned int)h2 << 4) | (unsigned int)h3;
    return 1;
}

// Encode a Unicode codepoint as UTF-8 into out, returning updated out pointer.
static char* append_utf8(char *out, unsigned int cp) {
    if (cp < 0x80) {
        *out++ = (char)cp;
    } else if (cp < 0x800) {
        *out++ = (char)(0xC0 | (cp >> 6));
        *out++ = (char)(0x80 | (cp & 0x3F));
    } else if (cp < 0x10000) {
        *out++ = (char)(0xE0 | (cp >> 12));
        *out++ = (char)(0x80 | ((cp >> 6) & 0x3F));
        *out++ = (char)(0x80 | (cp & 0x3F));
    } else if (cp <= 0x10FFFF) {
        *out++ = (char)(0xF0 | (cp >> 18));
        *out++ = (char)(0x80 | ((cp >> 12) & 0x3F));
        *out++ = (char)(0x80 | ((cp >> 6) & 0x3F));
        *out++ = (char)(0x80 | (cp & 0x3F));
    }
    return out;
}

// Portable case-insensitive substring search.
static const char* ci_strstr(const char *haystack, const char *needle) {
    if (!haystack || !needle) return NULL;
    if (!*needle) return haystack;
    size_t nlen = strlen(needle);
    for (const char *h = haystack; *h; h++) {
        if (strncasecmp(h, needle, nlen) == 0) return h;
    }
    return NULL;
}

// Unescape the JSON string body [start, end) (no surrounding quotes) into a
// fresh heap string: \n \t \r \b \f \/ \\ \" and \uXXXX (incl. surrogate
// pairs) become their characters. Caller frees; NULL on OOM.
static char* json_unescape_range(const char *start, const char *end) {
    if (!start || !end || end < start) return NULL;
    size_t len = (size_t)(end - start);
    char *result = malloc(len + 1);
    if (!result) return NULL;

    // Unescape while copying (UTF-8 output is always <= escaped input length)
    char *out = result;
    for (const char *p = start; p < end; p++) {
        if (*p == '\\' && p + 1 < end) {
            p++;
            switch (*p) {
                case 'n': *out++ = '\n'; break;
                case 't': *out++ = '\t'; break;
                case 'r': *out++ = '\r'; break;
                case 'b': *out++ = '\b'; break;
                case 'f': *out++ = '\f'; break;
                case '/': *out++ = '/'; break;
                case '\\': *out++ = '\\'; break;
                case '"': *out++ = '"'; break;
                case 'u':
                    if (p + 4 < end) {
                        unsigned int cp = 0;
                        if (parse_hex4(p + 1, &cp)) {
                            p += 4;
                            // Handle UTF-16 surrogate pair (\uD800..\uDBFF + \uDC00..\uDFFF)
                            if (cp >= 0xD800 && cp <= 0xDBFF &&
                                p + 6 < end && p[1] == '\\' && p[2] == 'u') {
                                unsigned int low = 0;
                                if (parse_hex4(p + 3, &low) && low >= 0xDC00 && low <= 0xDFFF) {
                                    cp = 0x10000 + (((cp - 0xD800) << 10) | (low - 0xDC00));
                                    p += 6;
                                }
                            }
                            out = append_utf8(out, cp);
                            break;
                        }
                    }
                    *out++ = 'u';
                    break;
                default: *out++ = *p; break;
            }
        } else {
            *out++ = *p;
        }
    }
    *out = 0;
    return result;
}

// Extract JSON string value (simple parser)
char* extract_json_string(const char *json, const char *key) {
    if (!json || !key) return NULL;
    // Matches "key":"value" with optional whitespace around the colon
    char search[256];
    snprintf(search, sizeof(search), "\"%s\"", key);
    const char *start = NULL;
    for (const char *p = strstr(json, search); p; p = strstr(p + 1, search)) {
        const char *q = p + strlen(search);
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        if (*q != ':') continue;
        q++;
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        if (*q != '"') continue;
        start = q + 1;
        break;
    }
    if (!start) return NULL;

    const char *end = scan_json_string_end(start);
    return json_unescape_range(start, end);
}

// Extract JSON number token as a string (supports integers and decimals, e.g. "12.50").
// Returns heap-allocated string (caller frees) or NULL if not found / not numeric.
static char* extract_json_number_str(const char *json, const char *key) {
    if (!json || !key) return NULL;
    char search[256];
    snprintf(search, sizeof(search), "\"%s\"", key);
    for (const char *p = strstr(json, search); p; p = strstr(p + 1, search)) {
        const char *q = p + strlen(search);
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        if (*q != ':') continue;
        q++;
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        if (*q != '-' && (*q < '0' || *q > '9')) return NULL;
        const char *start = q;
        if (*q == '-') q++;
        while ((*q >= '0' && *q <= '9') || *q == '.' || *q == 'e' || *q == 'E' || *q == '+' || *q == '-') {
            q++;
        }
        size_t n = (size_t)(q - start);
        char *res = malloc(n + 1);
        if (!res) return NULL;
        memcpy(res, start, n);
        res[n] = '\0';
        return res;
    }
    return NULL;
}

// Pointer to the first char of the value of "key" (whitespace allowed on
// both sides of the colon), or NULL when the key is absent.
static const char* json_key_value_ptr(const char *json, const char *key) {
    if (!json || !key) return NULL;
    char search[256];
    snprintf(search, sizeof(search), "\"%s\"", key);
    for (const char *p = strstr(json, search); p; p = strstr(p + 1, search)) {
        const char *q = p + strlen(search);
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        if (*q != ':') continue;
        q++;
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        return q;
    }
    return NULL;
}

// A JSON boolean (true/false; also 1/0): 1, 0, or -1 when absent or null.
static int extract_json_bool(const char *json, const char *key) {
    if (!json || !key) return -1;
    const char *start = json_key_value_ptr(json, key);
    if (!start) return -1;
    if (strncmp(start, "true", 4) == 0) return 1;
    if (strncmp(start, "false", 5) == 0) return 0;
    if (strncmp(start, "null", 4) == 0) return -1;
    return atoll(start) != 0;
}

// Extract JSON number value (returns -1 if not found or null)
long long extract_json_number(const char *json, const char *key) {
    if (!json || !key) return -1;
    const char *start = json_key_value_ptr(json, key);
    if (!start) return -1;

    // Check for null
    if (strncmp(start, "null", 4) == 0) return -1;

    return atoll(start);
}

// True when "key" holds a JSON number; stores it in *out. Unlike
// extract_json_number, -1 (a free key's tier) stays distinguishable from absent.
static int json_number_field(const char *json, const char *key, long long *out) {
    if (!json || !key) return 0;
    char search[256];
    snprintf(search, sizeof(search), "\"%s\"", key);
    for (const char *p = strstr(json, search); p; p = strstr(p + 1, search)) {
        const char *q = p + strlen(search);
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        if (*q != ':') continue;
        q++;
        while (*q == ' ' || *q == '\t' || *q == '\n' || *q == '\r') q++;
        if (*q != '-' && (*q < '0' || *q > '9')) return 0;
        *out = atoll(q);
        return 1;
    }
    return 0;
}

// Body fallback for the Retry-After header: the API sends "retry_after_s"
// (seconds) on retryable service/session errors; older bodies used
// "retry_after". Prefer the documented key, then the legacy one.
static int json_retry_after_field(const char *json, long long *out) {
    if (json_number_field(json, "retry_after_s", out)) return 1;
    return json_number_field(json, "retry_after", out);
}

static char* json_top_raw(const char *json, const char *key);
static char* json_top_text(const char *json, const char *key);

// 402 out_of_credit, 403 credit_required, 429 free_cap_reached /
// concurrency_limit_reached: when the body names a place to buy credit
// (buy_credit_url, else fund.card_url), say how on one stderr line.
static void print_upgrade_hint(const char *body) {
    if (!body || !*body) return;
    char *url = json_top_text(body, "buy_credit_url");
    if (!url || !*url) {
        free(url);
        url = NULL;
        char *fund = json_top_raw(body, "fund");
        if (fund) url = json_top_text(fund, "card_url");
        free(fund);
    }
    if (url && *url)
        fprintf(stderr, "Hint: add credit with 'un key --buy 20 --coin CARD' or open %s\n", url);
    free(url);
}

// Format and print structured HTTP error responses (especially 402, 409, 429, 503).
// retry_after_hdr: seconds from the Retry-After response header, or -1 if absent.
// The header wins over a body "retry_after_s" / "retry_after" field when both are present.
void print_http_error_ex(long http_code, const char *body, long retry_after_hdr) {
    const char *b = body ? body : "";
    char *error = extract_json_string(b, "error");
    char *message = extract_json_string(b, "message");

    if (http_code == 402) {
        if (error && strcmp(error, "deep_freeze") == 0) {
            fprintf(stderr, "Error: Account in deep freeze (HTTP 402)\n");
        } else if (error && strcmp(error, "out_of_credit") == 0) {
            fprintf(stderr, "Error: Out of credit (HTTP 402)\n");
        } else {
            fprintf(stderr, "Error: Payment required (HTTP 402)\n");
        }
        if (message && message[0]) {
            fprintf(stderr, "  %s\n", message);
        } else if (error && error[0]) {
            fprintf(stderr, "  %s\n", error);
        }
        char *bal = extract_json_string(b, "credit_balance_usd");
        if (!bal) bal = extract_json_string(b, "balance");
        if (!bal) bal = extract_json_number_str(b, "balance");
        if (bal) {
            if (bal[0]) fprintf(stderr, "  Balance: %s%s\n", bal[0] == '$' ? "" : "$", bal);
            free(bal);
        }
        char *buy_url = extract_json_string(b, "buy_credit_url");
        if (!buy_url) buy_url = extract_json_string(b, "topup_url");
        if (buy_url) {
            if (buy_url[0]) fprintf(stderr, "  Buy credit: %s\n", buy_url);
            free(buy_url);
        }
    } else if (http_code == 409) {
        if (message && message[0]) {
            if (error && error[0] && strcmp(error, message) != 0) {
                fprintf(stderr, "Error (%s): %s\n", error, message);
            } else {
                fprintf(stderr, "Error: %s\n", message);
            }
        } else if (error && error[0]) {
            if (strcmp(error, "service_busy") == 0) {
                fprintf(stderr, "Error: Service is busy with another operation. Try again shortly.\n");
            } else if (strcmp(error, "invalid_transition") == 0) {
                fprintf(stderr, "Error: Invalid state transition for this resource.\n");
            } else if (strcmp(error, "locked") == 0) {
                fprintf(stderr, "Error: Resource is locked. Unlock it first.\n");
            } else if (strcmp(error, "name_taken") == 0) {
                fprintf(stderr, "Error: Service name is already taken.\n");
            } else if (strcmp(error, "domain_taken") == 0) {
                fprintf(stderr, "Error: Custom domain is already in use.\n");
            } else {
                fprintf(stderr, "Error: Conflict (%s)\n", error);
            }
        } else {
            fprintf(stderr, "Error: HTTP 409 Conflict\n");
            if (b[0]) fprintf(stderr, "%s\n", b);
        }
    } else if (http_code == 429) {
        if (message && message[0]) {
            fprintf(stderr, "Error: Rate limit exceeded (HTTP 429): %s\n", message);
        } else if (error && error[0]) {
            fprintf(stderr, "Error: Rate limit exceeded (HTTP 429): %s\n", error);
        } else {
            fprintf(stderr, "Error: Too many requests (HTTP 429). Please wait and try again.\n");
        }
        long long retry_after = 0;
        if (retry_after_hdr >= 0) {
            fprintf(stderr, "  Retry after %ld seconds.\n", retry_after_hdr);
        } else if (json_retry_after_field(b, &retry_after) && retry_after > 0) {
            fprintf(stderr, "  Retry after %lld seconds.\n", retry_after);
        }
    } else if (http_code == 503) {
        if (message && message[0]) {
            fprintf(stderr, "Error: Service unavailable (HTTP 503): %s\n", message);
        } else if (error && error[0]) {
            fprintf(stderr, "Error: Service unavailable (HTTP 503): %s\n", error);
        } else {
            fprintf(stderr, "Error: Service temporarily unavailable (HTTP 503). Please try again shortly.\n");
        }
        long long retry_after_503 = 0;
        if (retry_after_hdr >= 0) {
            fprintf(stderr, "  Retry after %ld seconds.\n", retry_after_hdr);
        } else if (json_retry_after_field(b, &retry_after_503) && retry_after_503 > 0) {
            fprintf(stderr, "  Retry after %lld seconds.\n", retry_after_503);
        }
    } else {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (message && message[0]) {
            fprintf(stderr, "%s\n", message);
        } else if (error && error[0]) {
            fprintf(stderr, "%s\n", error);
        } else if (b[0]) {
            fprintf(stderr, "%s\n", b);
        }
    }

    if (http_code == 402 || http_code == 403 || http_code == 429) print_upgrade_hint(b);

    free(error);
    free(message);
}

static void print_http_error(long http_code, const char *body) {
    print_http_error_ex(http_code, body, -1);
}

// True when a JSON string field names a credit-required error.
static int is_credit_error_code(const char *s) {
    return s && (strcmp(s, "credit_required") == 0 ||
                 strcmp(s, "out_of_credit") == 0 ||
                 strcmp(s, "payment_required") == 0 ||
                 strcmp(s, "insufficient_credit") == 0);
}

// True when the body carries a non-empty string for key (searched anywhere,
// so "card_url" also matches the nested "fund": {"card_url": ...}).
static int json_has_nonempty_string(const char *body, const char *key) {
    char *v = extract_json_string(body, key);
    int hit = v && v[0] != '\0';
    free(v);
    return hit;
}

// 402, 429, or a 403 whose body says credit is required (error/code is one
// of credit_required/out_of_credit/payment_required/insufficient_credit, or
// a buy URL is present: buy_credit_url, fund.card_url, topup_url): statuses
// that print_http_error_ex() explains with Retry-After and a buy-credit hint.
// Matches Python/Go/Rust/JS.
static int is_credit_or_rate_status(long http_code, const char *body) {
    if (http_code == 402 || http_code == 429) return 1;
    if (http_code != 403 || !body) return 0;
    char *error = extract_json_string(body, "error");
    char *code = extract_json_string(body, "code");
    int hit = is_credit_error_code(error) || is_credit_error_code(code);
    free(error);
    free(code);
    if (hit) return 1;
    return json_has_nonempty_string(body, "buy_credit_url") ||
           json_has_nonempty_string(body, "card_url") ||
           json_has_nonempty_string(body, "topup_url");
}

// ============================================================================
// JSON Array Helpers (for Library API)
// ============================================================================

// Count objects in a JSON array (for malloc sizing)
// Returns number of top-level objects in array, or 0 if not found/empty
__attribute__((unused))
static int count_json_array_objects(const char *json, const char *array_key) {
    char search[256];
    snprintf(search, sizeof(search), "\"%s\":[", array_key);
    const char *start = strstr(json, search);
    if (!start) return 0;

    start += strlen(search);
    int count = 0, depth = 0;
    for (const char *p = start; *p && !(*p == ']' && depth == 0); p++) {
        if (*p == '{') {
            if (depth == 0) count++;
            depth++;
        } else if (*p == '}') {
            depth--;
        } else if (*p == '"') {
            // Skip string contents (may contain { } characters)
            p = scan_json_string_end(p + 1);
            if (!*p) break;
        }
    }
    return count;
}

// Skip past current JSON object, return pointer to position after closing }
// If pos doesn't point to '{', returns pos unchanged
__attribute__((unused))
static const char* skip_json_object(const char *pos) {
    if (!pos || *pos != '{') return pos;
    int depth = 1;
    pos++;
    while (*pos && depth > 0) {
        if (*pos == '{') {
            depth++;
        } else if (*pos == '}') {
            depth--;
        } else if (*pos == '"') {
            // Skip string contents
            pos = scan_json_string_end(pos + 1);
            if (!*pos) break;
        }
        pos++;
    }
    return pos;
}

// ============================================================================
// Top-Level JSON Field Helpers
// ============================================================================

static const char* json_skip_ws(const char *p) {
    while (p && (*p == ' ' || *p == '\t' || *p == '\n' || *p == '\r')) p++;
    return p;
}

// Pointer just past the JSON value starting at p (string, object, array or
// scalar token). Strings inside objects/arrays are skipped so their braces
// never count.
static const char* json_skip_value(const char *p) {
    if (!p || !*p) return p;
    if (*p == '"') {
        p = scan_json_string_end(p + 1);
        return *p ? p + 1 : p;
    }
    if (*p == '{' || *p == '[') {
        int depth = 0;
        while (*p) {
            if (*p == '"') {
                p = scan_json_string_end(p + 1);
                if (!*p) return p;
            } else if (*p == '{' || *p == '[') {
                depth++;
            } else if (*p == '}' || *p == ']') {
                if (--depth == 0) return p + 1;
            }
            p++;
        }
        return p;
    }
    while (*p && *p != ',' && *p != '}' && *p != ']' &&
           *p != ' ' && *p != '\t' && *p != '\n' && *p != '\r') p++;
    return p;
}

// Raw value of a key in the top-level JSON object only (depth 1), so a key
// nested in an array or sub-object never shadows it. Returns a pointer to the
// value's first char and stores its token length in *len; NULL when absent.
static const char* json_top_value(const char *json, const char *key, size_t *len) {
    const char *p = json_skip_ws(json);
    if (!p || *p != '{' || !key) return NULL;
    size_t klen = strlen(key);
    p = json_skip_ws(p + 1);
    while (*p == '"') {
        const char *ks = p + 1;
        const char *ke = scan_json_string_end(ks);
        if (!*ke) return NULL;
        p = json_skip_ws(ke + 1);
        if (*p != ':') return NULL;
        const char *v = json_skip_ws(p + 1);
        const char *ve = json_skip_value(v);
        if ((size_t)(ke - ks) == klen && strncmp(ks, key, klen) == 0) {
            if (len) *len = (size_t)(ve - v);
            return v;
        }
        p = json_skip_ws(ve);
        if (*p != ',') return NULL;
        p = json_skip_ws(p + 1);
    }
    return NULL;
}

// Top-level field as display text (caller frees): strings unescaped, numbers
// and booleans as their literal token. NULL when absent, null, or an
// object/array.
static char* json_top_text(const char *json, const char *key) {
    size_t n = 0;
    const char *v = json_top_value(json, key, &n);
    if (!v || n == 0 || *v == '{' || *v == '[') return NULL;
    if (n == 4 && strncmp(v, "null", 4) == 0) return NULL;
    if (*v == '"') {
        // Reuse extract_json_string's unescaping on a one-field object.
        char *tmp = malloc(n + 8);
        if (!tmp) return NULL;
        snprintf(tmp, n + 8, "{\"v\":%.*s}", (int)n, v);
        char *s = extract_json_string(tmp, "v");
        free(tmp);
        return s;
    }
    char *s = malloc(n + 1);
    if (!s) return NULL;
    memcpy(s, v, n);
    s[n] = '\0';
    return s;
}

// Top-level object/array field copied out as its own JSON text (caller frees).
static char* json_top_raw(const char *json, const char *key) {
    size_t n = 0;
    const char *v = json_top_value(json, key, &n);
    if (!v || n == 0) return NULL;
    char *s = malloc(n + 1);
    if (!s) return NULL;
    memcpy(s, v, n);
    s[n] = '\0';
    return s;
}

// Top-level JSON number as a double; 1 when present and numeric.
__attribute__((unused))
static int json_top_double(const char *json, const char *key, double *out) {
    size_t n = 0;
    const char *v = json_top_value(json, key, &n);
    if (!v || n == 0 || n >= 64) return 0;
    if (*v != '-' && !isdigit((unsigned char)*v)) return 0;
    char buf[64];
    memcpy(buf, v, n);
    buf[n] = '\0';
    char *end = NULL;
    errno = 0;
    double d = strtod(buf, &end);
    if (end == buf || *end != '\0' || errno == ERANGE) return 0;
    *out = d;
    return 1;
}

// Top-level JSON boolean: 1 / 0, or -1 when absent, null, or not a boolean.
__attribute__((unused))
static int json_top_bool(const char *json, const char *key) {
    size_t n = 0;
    const char *v = json_top_value(json, key, &n);
    if (!v) return -1;
    if (n == 4 && strncmp(v, "true", 4) == 0) return 1;
    if (n == 5 && strncmp(v, "false", 5) == 0) return 0;
    return -1;
}

// Iterate the elements of a JSON array. *cursor starts at the '['; each call
// returns the next element (copied, caller frees) or NULL when done.
static char* json_array_next(const char **cursor) {
    const char *p = json_skip_ws(*cursor);
    if (!p || !*p) return NULL;
    if (*p == '[' || *p == ',') p = json_skip_ws(p + 1);
    if (!*p || *p == ']') { *cursor = p; return NULL; }
    const char *e = json_skip_value(p);
    size_t n = (size_t)(e - p);
    *cursor = json_skip_ws(e);
    if (n == 0) return NULL;
    char *s = malloc(n + 1);
    if (!s) return NULL;
    memcpy(s, p, n);
    s[n] = '\0';
    return s;
}

// Top-level field rendered as comma-joined text (caller frees): a JSON array
// of strings/numbers (["a.example.com","b.example.com"], [8080, 8443]) becomes
// "a.example.com,b.example.com" / "8080,8443"; a plain string or number is
// returned as-is. NULL when absent, null, empty, or on OOM.
char* un_json_csv_field(const char *json, const char *key) {
    size_t n = 0;
    const char *v = json_top_value(json, key, &n);
    if (!v || n == 0) return NULL;
    if (*v != '[') return json_top_text(json, key);

    char *raw = malloc(n + 1);
    if (!raw) return NULL;
    memcpy(raw, v, n);
    raw[n] = '\0';

    size_t cap = n + 1, len = 0;
    char *out = malloc(cap);
    if (!out) { free(raw); return NULL; }
    out[0] = '\0';

    const char *cursor = raw;
    char *elem;
    while ((elem = json_array_next(&cursor)) != NULL) {
        size_t elen = strlen(elem);
        char *wrapped = malloc(elen + 8);
        char *text = NULL;
        if (wrapped) {
            snprintf(wrapped, elen + 8, "{\"v\":%s}", elem);
            text = json_top_text(wrapped, "v");
            free(wrapped);
        }
        free(elem);
        if (!wrapped) { free(out); free(raw); return NULL; }
        if (!text || !text[0]) { free(text); continue; }
        size_t tlen = strlen(text);
        if (len + tlen + 2 > cap) {
            size_t ncap = (len + tlen + 2) * 2;
            char *tmp = realloc(out, ncap);
            if (!tmp) { free(text); free(out); free(raw); return NULL; }
            out = tmp;
            cap = ncap;
        }
        if (len > 0) out[len++] = ',';
        memcpy(out + len, text, tlen);
        len += tlen;
        out[len] = '\0';
        free(text);
    }
    free(raw);
    if (len == 0) { free(out); return NULL; }
    return out;
}

// Service domains: the API sends "custom_domains" (array); older bodies used
// "domains". Comma-joined, caller frees.
__attribute__((unused))
static char* un_service_domains_field(const char *json) {
    char *d = un_json_csv_field(json, "custom_domains");
    return d ? d : un_json_csv_field(json, "domains");
}

// GET /jobs returns a bare top-level JSON array ([{"job_id":...}, ...]);
// older servers wrapped it as {"jobs": [...]}. Returns a pointer to the
// list's opening '[' inside json, or NULL when the body has neither shape.
const char* find_jobs_array(const char *json) {
    const char *p = json_skip_ws(json);
    if (!p) return NULL;
    if (*p == '[') return p;
    size_t n = 0;
    const char *v = json_top_value(p, "jobs", &n);
    return (v && n > 0 && *v == '[') ? v : NULL;
}

// Number of objects in the job list of a GET /jobs body (either shape);
// -1 when no job list is present.
int count_jobs_in_response(const char *json) {
    const char *cursor = find_jobs_array(json);
    if (!cursor) return -1;
    int count = 0;
    char *elem;
    while ((elem = json_array_next(&cursor)) != NULL) {
        if (elem[0] == '{') count++;
        free(elem);
    }
    return count;
}

// Pointer to the opening '[' of the list stored under key in a GET list body
// (e.g. {"services": [ ... ]}, any whitespace around the colon). Prefers the
// top-level field so a nested key of the same name never shadows it; NULL
// when the body carries no such array.
__attribute__((unused))
static const char* json_list_array(const char *json, const char *key) {
    if (!json || !key) return NULL;
    size_t n = 0;
    const char *v = json_top_value(json, key, &n);
    if (!v) v = json_key_value_ptr(json, key);
    return (v && *v == '[') ? v : NULL;
}

// Number of object elements in the JSON array starting at arr ('[').
__attribute__((unused))
static int json_array_count_objects(const char *arr) {
    if (!arr) return 0;
    const char *cursor = arr;
    int count = 0;
    char *elem;
    while ((elem = json_array_next(&cursor)) != NULL) {
        if (elem[0] == '{') count++;
        free(elem);
    }
    return count;
}

// Days since 1970-01-01 for a proleptic Gregorian date (Howard Hinnant's
// days_from_civil), so ISO timestamps convert without timegm().
static int64_t days_from_civil(int64_t y, int64_t m, int64_t d) {
    y -= m <= 2;
    int64_t era = (y >= 0 ? y : y - 399) / 400;
    int64_t yoe = y - era * 400;
    int64_t doy = (153 * (m + (m > 2 ? -3 : 9)) + 2) / 5 + d - 1;
    int64_t doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    return era * 146097 + doe - 719468;
}

// Timestamp field as Unix seconds: accepts a JSON number or an ISO-8601
// string ("2026-12-06T12:34:56Z", optional fraction and +HH:MM offset).
// Returns 0 when absent, null, or unparseable.
int64_t json_time_field(const char *json, const char *key) {
    long long num = 0;
    if (json_number_field(json, key, &num)) return (int64_t)num;
    char *s = extract_json_string(json, key);
    if (!s) return 0;
    int Y, M, D, h = 0, mi = 0, sec = 0, used = 0;
    int64_t out = 0;
    if (sscanf(s, "%4d-%2d-%2d%n", &Y, &M, &D, &used) == 3 &&
        M >= 1 && M <= 12 && D >= 1 && D <= 31) {
        const char *t = s + used;
        if (*t == 'T' || *t == ' ') {
            int u2 = 0;
            if (sscanf(t + 1, "%2d:%2d:%2d%n", &h, &mi, &sec, &u2) == 3) t += 1 + u2;
        }
        while (*t == '.' || isdigit((unsigned char)*t)) t++;
        int64_t off = 0;
        if (*t == '+' || *t == '-') {
            int oh = 0, om = 0;
            if (sscanf(t + 1, "%2d:%2d", &oh, &om) >= 1)
                off = (*t == '+' ? 1 : -1) * (int64_t)(oh * 3600 + om * 60);
        }
        out = days_from_civil(Y, M, D) * 86400 + h * 3600 + mi * 60 + sec - off;
    }
    free(s);
    return out;
}

// Print a GET /jobs body for `un jobs`: raw JSON with json_output, else a
// table (or "No jobs found" for an empty list). Returns 0 on success, 1 when
// the body holds no job list (reported on stderr, never as "No jobs found").
int print_jobs_list(const char *body, int json_output) {
    const char *arr = body ? find_jobs_array(body) : NULL;
    if (json_output) {
        const char *b = body ? body : "";
        size_t n = strlen(b);
        fputs(b, stdout);
        if (n == 0 || b[n - 1] != '\n') putchar('\n');
        return arr ? 0 : 1;
    }
    if (!arr) {
        fprintf(stderr, "Error: Unexpected /jobs response: %s\n", body ? body : "(empty)");
        return 1;
    }
    if (count_jobs_in_response(body) <= 0) {
        printf("No jobs found\n");
        return 0;
    }
    printf("%-38s %-12s %-14s %s\n", "JOB ID", "STATUS", "LANGUAGE", "CREATED");
    printf("%-38s %-12s %-14s %s\n", "------", "------", "--------", "-------");
    const char *cursor = arr;
    char *elem;
    while ((elem = json_array_next(&cursor)) != NULL) {
        if (elem[0] == '{') {
            char *jid = extract_json_string(elem, "job_id");
            if (!jid) jid = extract_json_string(elem, "id");
            char *jstatus = extract_json_string(elem, "status");
            char *jlang = extract_json_string(elem, "language");
            char *created = extract_json_string(elem, "created_at");
            if (created) {
                printf("%-38s %-12s %-14s %s\n", jid ? jid : "?",
                       jstatus ? jstatus : "?", jlang ? jlang : "?", created);
            } else {
                printf("%-38s %-12s %-14s %lld\n", jid ? jid : "?",
                       jstatus ? jstatus : "?", jlang ? jlang : "?",
                       (long long)json_time_field(elem, "created_at"));
            }
            free(jid);
            free(jstatus);
            free(jlang);
            free(created);
        }
        free(elem);
    }
    return 0;
}

// A path segment (resource id or name) safe to splice into both the request
// URL and the signed path. Allow-list of ASCII [A-Za-z0-9._-] only (so no '/',
// '\\', '?', '#', '%', whitespace, control or non-ASCII bytes), and never "."
// or ".." (dot-segments a URL normaliser would collapse). What we sign is
// exactly what the server routes. Returns 1 if safe, 0 otherwise (incl. NULL).
int is_safe_path_segment(const char *s) {
    if (!s || !*s || strlen(s) > 200) return 0;
    if (strcmp(s, ".") == 0 || strcmp(s, "..") == 0) return 0;
    for (const unsigned char *p = (const unsigned char *)s; *p; p++) {
        int ok = (*p >= 'A' && *p <= 'Z') || (*p >= 'a' && *p <= 'z') ||
                 (*p >= '0' && *p <= '9') || *p == '-' || *p == '_' || *p == '.';
        if (!ok) return 0;
    }
    return 1;
}

// HMAC-signed request to the API base. body NULL = no body (GET/DELETE);
// any body is JSON and always goes with Content-Type: application/json.
// Returns the HTTP status (0 on transport failure, error printed); *out gets
// the response body (caller frees).
static long api_signed_json(const UnsandboxCredentials *creds, const char *method,
                            const char *path, const char *body, char **out) {
    *out = NULL;
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 0;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 0;
    }

    size_t ulen = strlen(API_BASE) + strlen(path) + 1;
    char *url = malloc(ulen);
    if (!url) {
        free(response.data);
        curl_easy_cleanup(curl);
        return 0;
    }
    snprintf(url, ulen, "%s%s", API_BASE, path);

    struct curl_slist *headers = NULL;
    if (body) headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, method, path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    if (strcmp(method, "GET") != 0) curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, method);
    if (body) curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 120L);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(url);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 0;
    }
    *out = response.data;
    return http_code;
}

// ============================================================================
// Thread-Local Error Storage (for Library API)
// ============================================================================

static __thread char unsandbox_error_buffer[512] = {0};

__attribute__((unused, format(printf, 1, 2)))
static void set_last_error(const char *fmt, ...) {
    va_list args;
    va_start(args, fmt);
    vsnprintf(unsandbox_error_buffer, sizeof(unsandbox_error_buffer), fmt, args);
    va_end(args);
}

// Format bytes to human readable (e.g., 1234567 -> "1.2M")
void format_bytes(long long bytes, char *buf, size_t bufsize) {
    if (bytes < 0) {
        snprintf(buf, bufsize, "-");
    } else if (bytes < 1024) {
        snprintf(buf, bufsize, "%lldB", bytes);
    } else if (bytes < 1024 * 1024) {
        snprintf(buf, bufsize, "%.1fK", bytes / 1024.0);
    } else if (bytes < 1024LL * 1024 * 1024) {
        snprintf(buf, bufsize, "%.1fM", bytes / (1024.0 * 1024));
    } else {
        snprintf(buf, bufsize, "%.1fG", bytes / (1024.0 * 1024 * 1024));
    }
}

static const char* json_find_array(const char *json, const char *key);

// Walk the response's "artifacts" array one object at a time, never past the
// array's closing ']'. *cursor and *arr_end must start NULL. Each artifact
// {...} is bounded with json_skip_value() and copied out, so a field missing
// from one object can never be read from a later object or from a sibling key
// after the array (e.g. "artifacts": [], "metadata": {"filename": ...}).
// Returns the copied object (caller frees), or NULL when done / absent.
static char* artifact_next_object(const char *json, const char **cursor, const char **arr_end) {
    if (!*cursor) {
        const char *arr = json ? json_find_array(json, "artifacts") : NULL;
        if (!arr) return NULL;
        *arr_end = json_skip_value(arr - 1);  // one past the matching ']'
        *cursor = arr;
    }
    const char *p = *cursor;
    const char *end = *arr_end;
    while (p && p < end) {
        p = json_skip_ws(p);
        if (p >= end || !*p || *p == ']') break;
        if (*p == ',') { p++; continue; }
        const char *e = json_skip_value(p);
        if (e <= p || e > end) break;
        if (*p == '{') {
            size_t n = (size_t)(e - p);
            char *obj = malloc(n + 1);
            if (!obj) break;
            memcpy(obj, p, n);
            obj[n] = '\0';
            *cursor = e;
            return obj;
        }
        p = e;  // skip non-object elements
    }
    *cursor = end;
    return NULL;
}

// Get basename without extension
char* get_basename_no_ext(const char *path) {
    const char *base = strrchr(path, '/');
    base = base ? base + 1 : path;

    char *result = strdup(base);
    char *dot = strrchr(result, '.');
    if (dot) *dot = '\0';
    return result;
}

// Parse and handle response. Returns the exit status for un itself: the
// program's exit_code (a program killed by signal N reports 128+N, as a
// shell does), 1 when the API answered an error, else 0. un used to exit 0
// whatever the program did, so scripts and CI could not see failures.
int parse_and_print_response(const char *json_response, int save_artifacts, const char *artifact_dir, const char *source_file) {
    int rc = 0;
    // GET /jobs/:id nests the program's output under "result"; fall back to
    // it when the top level carries no stdout/stderr/exit_code.
    const char *src = json_response;
    char *nested = NULL;
    {
        size_t tn = 0;
        if (!json_top_value(json_response, "stdout", &tn) &&
            !json_top_value(json_response, "stderr", &tn) &&
            !json_top_value(json_response, "exit_code", &tn)) {
            nested = json_top_raw(json_response, "result");
            if (nested && nested[0] == '{') src = nested;
        }
    }

    long long code = 0;
    if (json_number_field(src, "exit_code", &code) && code != 0) {
        rc = (code > 0 && code < 256) ? (int)code : 1;
    }
    if (rc == 0) {
        char *st = json_top_text(json_response, "status");
        if (!st && src != json_response) st = json_top_text(src, "status");
        if (st && (strcmp(st, "failed") == 0 || strcmp(st, "timeout") == 0 ||
                   strcmp(st, "cancelled") == 0)) {
            rc = 1;
        }
        free(st);
    }

    // Print stdout in blue
    char *out = extract_json_string(src, "stdout");
    if (out && strlen(out) > 0) {
        printf("\033[34m%s\033[0m", out);
    }
    free(out);

    // Print stderr in red
    char *err = extract_json_string(src, "stderr");
    if (err && strlen(err) > 0) {
        fprintf(stderr, "\033[31m%s\033[0m", err);
        free(err);
    }

    // Print API error in bold red
    char *error = extract_json_string(json_response, "error");
    if (error && strlen(error) > 0) {
        fprintf(stderr, "\033[1;31mError: %s\033[0m\n", error);
        if (rc == 0) rc = 1;
    }
    if (error) free(error);

    // Handle artifacts - API returns "artifacts":[{"filename":"...", "content_base64":"..."}]
    if (save_artifacts) {
        const char *pos = NULL, *arr_end = NULL;
        {
            char *obj;
            // Process each artifact object, bounded to the artifacts array
            while ((obj = artifact_next_object(json_response, &pos, &arr_end)) != NULL) {
                char *artifact_data = json_top_text(obj, "content_base64");
                char *artifact_filename = json_top_text(obj, "filename");
                free(obj);

                if (artifact_data) {
                    size_t decoded_len;
                    unsigned char *decoded = base64_decode(artifact_data, strlen(artifact_data), &decoded_len);

                    if (decoded) {
                        const char *fname = artifact_filename ? artifact_filename : "a.out";

                        // For executables, use source filename instead of API filename
                        char *source_basename = NULL;
                        int is_elf = decoded_len >= 4 && decoded[0] == 0x7F &&
                                     decoded[1] == 'E' && decoded[2] == 'L' && decoded[3] == 'F';
                        int is_pe = decoded_len >= 2 && decoded[0] == 'M' && decoded[1] == 'Z';
                        int is_macho = decoded_len >= 4 &&
                                       ((decoded[0] == 0xCF && decoded[1] == 0xFA) ||
                                        (decoded[0] == 0xFE && decoded[1] == 0xED));

                        // Stdin source ("-") has no basename: keep the API filename
                        if ((is_elf || is_pe || is_macho) && source_file &&
                            strcmp(source_file, "-") != 0) {
                            source_basename = get_basename_no_ext(source_file);
                            fname = source_basename;
                        }

                        if (!is_safe_artifact_filename(fname)) {
                            fprintf(stderr, "Error: Refusing unsafe artifact filename '%s'\n",
                                    fname ? fname : "(null)");
                            if (rc == 0) rc = 1;
                            if (source_basename) free(source_basename);
                            free(decoded);
                            free(artifact_data);
                            if (artifact_filename) free(artifact_filename);
                            continue;
                        }

                        // Check magic bytes to determine if executable
                        int is_executable = 0;
                        int is_data = 0;
                        if (decoded_len >= 4) {
                            // Executable formats
                            if (decoded[0] == 0x7F && decoded[1] == 'E' &&
                                decoded[2] == 'L' && decoded[3] == 'F') {
                                is_executable = 1;  // ELF
                            } else if (decoded[0] == 'M' && decoded[1] == 'Z') {
                                is_executable = 1;  // PE/Windows
                            } else if ((decoded[0] == 0xCF && decoded[1] == 0xFA) ||
                                       (decoded[0] == 0xFE && decoded[1] == 0xED)) {
                                is_executable = 1;  // Mach-O
                            } else if (decoded[0] == '#' && decoded[1] == '!') {
                                is_executable = 1;  // Shebang script
                            }
                            // Data formats - don't make executable
                            else if (decoded[0] == 0x89 && decoded[1] == 'P' &&
                                     decoded[2] == 'N' && decoded[3] == 'G') {
                                is_data = 1;  // PNG
                            } else if (decoded[0] == 0xFF && decoded[1] == 0xD8) {
                                is_data = 1;  // JPEG
                            } else if (decoded[0] == 'G' && decoded[1] == 'I' &&
                                       decoded[2] == 'F' && decoded[3] == '8') {
                                is_data = 1;  // GIF
                            } else if (decoded[0] == '%' && decoded[1] == 'P' &&
                                       decoded[2] == 'D' && decoded[3] == 'F') {
                                is_data = 1;  // PDF
                            } else if (decoded[0] == 'P' && decoded[1] == 'K' &&
                                       decoded[2] == 0x03 && decoded[3] == 0x04) {
                                is_data = 1;  // ZIP
                            } else if (decoded[0] == 0x1F && decoded[1] == 0x8B) {
                                is_data = 1;  // GZIP
                            } else if (decoded[0] == '{' || decoded[0] == '[') {
                                is_data = 1;  // JSON
                            } else if (decoded[0] == '<') {
                                is_data = 1;  // XML/HTML
                            }
                        }

                        // Fall back to extension if magic bytes inconclusive
                        if (!is_executable && !is_data) {
                            const char *ext = strrchr(fname, '.');
                            if (ext) {
                                is_data = (
                                    // Images
                                    strcmp(ext, ".png") == 0 || strcmp(ext, ".jpg") == 0 ||
                                    strcmp(ext, ".jpeg") == 0 || strcmp(ext, ".gif") == 0 ||
                                    strcmp(ext, ".svg") == 0 || strcmp(ext, ".webp") == 0 ||
                                    strcmp(ext, ".bmp") == 0 || strcmp(ext, ".ico") == 0 ||
                                    strcmp(ext, ".tiff") == 0 || strcmp(ext, ".tif") == 0 ||
                                    strcmp(ext, ".psd") == 0 || strcmp(ext, ".ai") == 0 ||
                                    strcmp(ext, ".eps") == 0 || strcmp(ext, ".raw") == 0 ||
                                    // Documents
                                    strcmp(ext, ".pdf") == 0 || strcmp(ext, ".doc") == 0 ||
                                    strcmp(ext, ".docx") == 0 || strcmp(ext, ".xls") == 0 ||
                                    strcmp(ext, ".xlsx") == 0 || strcmp(ext, ".ppt") == 0 ||
                                    strcmp(ext, ".pptx") == 0 || strcmp(ext, ".odt") == 0 ||
                                    strcmp(ext, ".ods") == 0 || strcmp(ext, ".odp") == 0 ||
                                    strcmp(ext, ".rtf") == 0 || strcmp(ext, ".tex") == 0 ||
                                    // Text/Config
                                    strcmp(ext, ".txt") == 0 || strcmp(ext, ".md") == 0 ||
                                    strcmp(ext, ".rst") == 0 || strcmp(ext, ".log") == 0 ||
                                    strcmp(ext, ".json") == 0 || strcmp(ext, ".xml") == 0 ||
                                    strcmp(ext, ".yaml") == 0 || strcmp(ext, ".yml") == 0 ||
                                    strcmp(ext, ".toml") == 0 || strcmp(ext, ".ini") == 0 ||
                                    strcmp(ext, ".conf") == 0 || strcmp(ext, ".cfg") == 0 ||
                                    strcmp(ext, ".config") == 0 || strcmp(ext, ".env") == 0 ||
                                    strcmp(ext, ".properties") == 0 || strcmp(ext, ".plist") == 0 ||
                                    // Data
                                    strcmp(ext, ".csv") == 0 || strcmp(ext, ".tsv") == 0 ||
                                    strcmp(ext, ".sql") == 0 || strcmp(ext, ".db") == 0 ||
                                    strcmp(ext, ".sqlite") == 0 || strcmp(ext, ".parquet") == 0 ||
                                    strcmp(ext, ".avro") == 0 || strcmp(ext, ".npy") == 0 ||
                                    strcmp(ext, ".npz") == 0 || strcmp(ext, ".pkl") == 0 ||
                                    strcmp(ext, ".pickle") == 0 || strcmp(ext, ".h5") == 0 ||
                                    strcmp(ext, ".hdf5") == 0 ||
                                    // Web
                                    strcmp(ext, ".html") == 0 || strcmp(ext, ".htm") == 0 ||
                                    strcmp(ext, ".css") == 0 || strcmp(ext, ".scss") == 0 ||
                                    strcmp(ext, ".sass") == 0 || strcmp(ext, ".less") == 0 ||
                                    strcmp(ext, ".woff") == 0 || strcmp(ext, ".woff2") == 0 ||
                                    strcmp(ext, ".ttf") == 0 || strcmp(ext, ".otf") == 0 ||
                                    strcmp(ext, ".eot") == 0 ||
                                    // Archives
                                    strcmp(ext, ".zip") == 0 || strcmp(ext, ".tar") == 0 ||
                                    strcmp(ext, ".gz") == 0 || strcmp(ext, ".tgz") == 0 ||
                                    strcmp(ext, ".bz2") == 0 || strcmp(ext, ".xz") == 0 ||
                                    strcmp(ext, ".7z") == 0 || strcmp(ext, ".rar") == 0 ||
                                    strcmp(ext, ".zst") == 0 ||
                                    // Audio
                                    strcmp(ext, ".mp3") == 0 || strcmp(ext, ".wav") == 0 ||
                                    strcmp(ext, ".flac") == 0 || strcmp(ext, ".aac") == 0 ||
                                    strcmp(ext, ".ogg") == 0 || strcmp(ext, ".m4a") == 0 ||
                                    strcmp(ext, ".wma") == 0 || strcmp(ext, ".aiff") == 0 ||
                                    // Video
                                    strcmp(ext, ".mp4") == 0 || strcmp(ext, ".mkv") == 0 ||
                                    strcmp(ext, ".avi") == 0 || strcmp(ext, ".mov") == 0 ||
                                    strcmp(ext, ".wmv") == 0 || strcmp(ext, ".flv") == 0 ||
                                    strcmp(ext, ".webm") == 0 || strcmp(ext, ".m4v") == 0 ||
                                    // 3D/CAD
                                    strcmp(ext, ".obj") == 0 || strcmp(ext, ".stl") == 0 ||
                                    strcmp(ext, ".fbx") == 0 || strcmp(ext, ".gltf") == 0 ||
                                    strcmp(ext, ".glb") == 0 ||
                                    // Misc
                                    strcmp(ext, ".lock") == 0 || strcmp(ext, ".sum") == 0 ||
                                    strcmp(ext, ".map") == 0 || strcmp(ext, ".wasm") == 0
                                );
                            }
                        }

                        if (write_artifact_file_safe(artifact_dir, fname, decoded, decoded_len,
                                                     (is_executable || !is_data)) == 0) {
                            char output_path[512];
                            if (artifact_dir) {
                                snprintf(output_path, sizeof(output_path), "%s/%s", artifact_dir, fname);
                            } else {
                                snprintf(output_path, sizeof(output_path), "%s", fname);
                            }
                            fprintf(stderr, "\033[32mArtifact saved: %s (%zu bytes)\033[0m\n", output_path, decoded_len);
                        } else {
                            if (rc == 0) rc = 1;
                        }
                        if (source_basename) free(source_basename);
                        free(decoded);
                    }
                    free(artifact_data);
                }
                if (artifact_filename) free(artifact_filename);
            }
        }
    }
    free(nested);
    return rc;
}

// Get basename from path
const char* get_basename(const char *path) {
    const char *base = strrchr(path, '/');
    return base ? base + 1 : path;
}

struct PollHeaderInfo {
    long retry_after_sec;
    int has_retry_after;
};

static size_t poll_header_callback(char *buffer, size_t size, size_t nitems, void *userdata) {
    size_t total = size * nitems;
    struct PollHeaderInfo *info = (struct PollHeaderInfo *)userdata;
    if (!info || !buffer || total < 12) return total;

    if (strncasecmp(buffer, "Retry-After:", 12) == 0) {
        size_t i = 12;
        while (i < total && (buffer[i] == ' ' || buffer[i] == '\t')) i++;
        if (i < total && isdigit((unsigned char)buffer[i])) {
            long val = 0;
            while (i < total && isdigit((unsigned char)buffer[i])) {
                if (val < 60) {
                    val = val * 10 + (buffer[i] - '0');
                }
                i++;
            }
            if (val > 60) val = 60;
            info->retry_after_sec = val;
            info->has_retry_after = 1;
        }
    }
    return total;
}

// Poll job status with exponential backoff and transient error resilience
// Returns the final response JSON (caller must free), or NULL on error
static char* poll_job_status(const UnsandboxCredentials *creds, const char *job_id) {
    if (!is_safe_path_segment(job_id)) {
        fprintf(stderr, "Error: invalid job id (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return NULL;

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/jobs/%s", job_id) != 0) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    int poll_count = 0;
    int consecutive_errors = 0;
    int saw_server_errors = 0;
    long custom_backoff_ms = -1;
    char *final_response = NULL;
    struct timespec poll_start;
    clock_gettime(CLOCK_MONOTONIC, &poll_start);
    const time_t poll_deadline_sec = 600;
    const int poll_max_count = 300;

    while (1) {
        // Bounded wait: a stuck job must not hang un forever
        struct timespec poll_now;
        clock_gettime(CLOCK_MONOTONIC, &poll_now);
        if (poll_now.tv_sec - poll_start.tv_sec >= poll_deadline_sec || poll_count >= poll_max_count) {
            fprintf(stderr, "Error: timed out waiting for job %s after %ld seconds (%d polls)\n",
                    job_id, (long)(poll_now.tv_sec - poll_start.tv_sec), poll_count);
            fprintf(stderr, "Job ID: %s — check later with: un jobs --get %s\n", job_id, job_id);
            break;
        }
        // Sleep before polling — honor Retry-After when provided, else backoff schedule
        if (custom_backoff_ms >= 0) {
            usleep((useconds_t)custom_backoff_ms * 1000);
            custom_backoff_ms = -1;
        } else if (consecutive_errors > 0) {
            usleep(POLL_ERROR_BACKOFF_MS * 1000);
        } else {
            int delay_idx = poll_count < POLL_DELAYS_COUNT ? poll_count : POLL_DELAYS_COUNT - 1;
            usleep(POLL_DELAYS[delay_idx] * 1000);
        }
        poll_count++;

        struct ResponseBuffer response = {0};
        if (!response_buffer_init(&response)) {
            fprintf(stderr, "Error: out of memory\n");
            break;
        }

        struct PollHeaderInfo hdr_info = {0, 0};

        // Regenerate auth headers each poll to keep timestamp fresh
        struct curl_slist *headers = NULL;
        headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);
        if (hmac_headers_failed(headers, creds)) {
            // Deterministic: retrying cannot help, and the poll must not go out unsigned.
            free(response.data);
            break;
        }

        curl_easy_setopt(curl, CURLOPT_URL, url);
        curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
        curl_easy_setopt(curl, CURLOPT_HTTPGET, 1L);
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
        curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
        curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, poll_header_callback);
        curl_easy_setopt(curl, CURLOPT_HEADERDATA, &hdr_info);

        CURLcode res = un_signed_perform(curl, headers, creds);
        curl_slist_free_all(headers);

        if (res != CURLE_OK) {
            consecutive_errors++;
            if (consecutive_errors >= POLL_MAX_CONSECUTIVE_ERRORS) {
                fprintf(stderr, "Error: Lost connection to API after %d retries\n", consecutive_errors);
                fprintf(stderr, "Job ID: %s — check later with: un jobs --get %s\n", job_id, job_id);
                free(response.data);
                break;
            }
            fprintf(stderr, "Connection error, retrying... (%d/%d)\n", consecutive_errors, POLL_MAX_CONSECUTIVE_ERRORS);
            free(response.data);
            continue;
        }

        long http_code = 0;
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

        if (http_code == 404) {
            consecutive_errors++;
            if (saw_server_errors) {
                // API restarted (502/503 then 404) — job state lost
                fprintf(stderr, "Error: API restarted — job result lost (in-memory job state cleared)\n");
                fprintf(stderr, "The command may have completed on the container.\n");
                fprintf(stderr, "Job ID: %s\n", job_id);
                free(response.data);
                break;
            }
            if (consecutive_errors > 5) {
                fprintf(stderr, "Error: job %s not found\n", job_id);
                free(response.data);
                break;
            }
            // Job might not be registered yet (brief race window)
            free(response.data);
            continue;
        }

        if (http_code == 429) {
            consecutive_errors++;
            if (consecutive_errors >= POLL_MAX_CONSECUTIVE_ERRORS) {
                print_http_error_ex(http_code, response.data,
                                    hdr_info.has_retry_after ? hdr_info.retry_after_sec : -1);
                fprintf(stderr, "Job ID: %s — check later with: un jobs --get %s\n", job_id, job_id);
                free(response.data);
                break;
            }
            long delay_ms = 0;
            long long json_ra = 0;
            if (hdr_info.has_retry_after) {
                delay_ms = hdr_info.retry_after_sec > 0 ? hdr_info.retry_after_sec * 1000L : 50L;
            } else if (json_retry_after_field(response.data, &json_ra) && json_ra >= 0) {
                long clamped = json_ra > 60 ? 60 : (long)json_ra;
                delay_ms = clamped > 0 ? clamped * 1000L : 50L;
            } else {
                int shift = consecutive_errors - 1;
                if (shift > 3) shift = 3;
                delay_ms = (long)POLL_ERROR_BACKOFF_MS * (1L << shift);
                if (delay_ms > 30000L) delay_ms = 30000L;
            }
            custom_backoff_ms = delay_ms;
            char *msg = extract_json_string(response.data, "message");
            if (!msg) msg = extract_json_string(response.data, "error");
            fprintf(stderr, "Rate limited (HTTP 429)%s%s, retrying... (%d/%d)\n",
                    msg ? ": " : "", msg ? msg : "", consecutive_errors, POLL_MAX_CONSECUTIVE_ERRORS);
            free(msg);
            free(response.data);
            continue;
        }

        if (http_code >= 500) {
            consecutive_errors++;
            saw_server_errors = 1;
            if (consecutive_errors >= POLL_MAX_CONSECUTIVE_ERRORS) {
                print_http_error_ex(http_code, response.data,
                                    hdr_info.has_retry_after ? hdr_info.retry_after_sec : -1);
                fprintf(stderr, "Job ID: %s — check later with: un jobs --get %s\n", job_id, job_id);
                free(response.data);
                break;
            }
            long long json_ra5 = 0;
            if (hdr_info.has_retry_after) {
                custom_backoff_ms = hdr_info.retry_after_sec > 0 ? hdr_info.retry_after_sec * 1000L : 50L;
            } else if (json_retry_after_field(response.data, &json_ra5) && json_ra5 >= 0) {
                long clamped = json_ra5 > 60 ? 60 : (long)json_ra5;
                custom_backoff_ms = clamped > 0 ? clamped * 1000L : 50L;
            }
            char *msg = extract_json_string(response.data, "message");
            fprintf(stderr, "Server error %ld%s%s, retrying... (%d/%d)\n",
                    http_code, msg ? ": " : "", msg ? msg : "", consecutive_errors, POLL_MAX_CONSECUTIVE_ERRORS);
            free(msg);
            free(response.data);
            continue;
        }

        if (http_code != 200) {
            // 4xx (non-404, non-429) — not transient, bail immediately with structured error
            print_http_error_ex(http_code, response.data,
                                    hdr_info.has_retry_after ? hdr_info.retry_after_sec : -1);
            free(response.data);
            break;
        }

        // Success — reset error counter
        consecutive_errors = 0;

        // Check status field
        char *status = extract_json_string(response.data, "status");
        if (!status) {
            // No status field - might be final result format
            final_response = response.data;
            break;
        }

        int is_terminal = (strcmp(status, "completed") == 0 ||
                          strcmp(status, "failed") == 0 ||
                          strcmp(status, "timeout") == 0 ||
                          strcmp(status, "cancelled") == 0);
        free(status);

        if (is_terminal) {
            final_response = response.data;
            break;
        }

        // Still running - continue polling
        free(response.data);
    }

    curl_easy_cleanup(curl);
    return final_response;
}

// ============================================================================
// Interactive Shell Support
// ============================================================================

static struct termios orig_termios;
static volatile sig_atomic_t shell_running = 0;
static volatile sig_atomic_t shell_resized = 0;
static struct lws *shell_wsi = NULL;

// Terminal size
static void get_terminal_size(int *cols, int *rows) {
    struct winsize ws;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &ws) == 0) {
        *cols = ws.ws_col;
        *rows = ws.ws_row;
    } else {
        *cols = 80;
        *rows = 24;
    }
}

// Raw terminal mode
static void enable_raw_mode(void) {
    tcgetattr(STDIN_FILENO, &orig_termios);
    struct termios raw = orig_termios;
    raw.c_lflag &= ~(ECHO | ICANON | ISIG | IEXTEN);
    raw.c_iflag &= ~(IXON | ICRNL | BRKINT | INPCK | ISTRIP);
    raw.c_oflag &= ~(OPOST);
    raw.c_cflag |= (CS8);
    raw.c_cc[VMIN] = 0;
    raw.c_cc[VTIME] = 1;
    tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw);
}

static void disable_raw_mode(void) {
    tcsetattr(STDIN_FILENO, TCSAFLUSH, &orig_termios);
}

// Signal handler for terminal resize
static void handle_sigwinch(int sig) {
    (void)sig;
    shell_resized = 1;
}

// Signal handler for interrupt
static void handle_sigint(int sig) {
    (void)sig;
    shell_running = 0;
}

#define SHELL_WS_TX_CHUNK 256
#define SHELL_WS_MAX_QUEUE (1024 * 1024)

// WebSocket shell state
struct shell_state {
    char *session_id;
    int connected;
    unsigned char *send_buf;
    size_t send_len;
    size_t send_cap;
    int need_resize;
    int detached;  // 1 if session was detached (can reconnect), 0 if ended
    int need_initial_enter;  // 1 to send Enter after connect (tmux repaint fix)
};

// Append stdin bytes to the pending TX buffer (preserves unsent data, bounds-checked)
__attribute__((unused))
static int shell_state_enqueue_stdin(struct shell_state *state, const void *data, size_t n) {
    if (!state || !data || n == 0) return -1;
    if (n > SHELL_WS_MAX_QUEUE || state->send_len > SHELL_WS_MAX_QUEUE - n) {
        return -1;
    }
    size_t needed = state->send_len + n;
    if (needed > state->send_cap) {
        size_t new_cap = state->send_cap ? state->send_cap : 512;
        while (new_cap < needed) {
            if (new_cap > SHELL_WS_MAX_QUEUE / 2) {
                new_cap = SHELL_WS_MAX_QUEUE;
                break;
            }
            new_cap *= 2;
        }
        unsigned char *tmp = realloc(state->send_buf, new_cap);
        if (!tmp) return -1;
        state->send_buf = tmp;
        state->send_cap = new_cap;
    }
    memcpy(state->send_buf + state->send_len, data, n);
    state->send_len += n;
    return 0;
}

static void shell_state_clear_send_buf(struct shell_state *state) {
    if (!state) return;
    free(state->send_buf);
    state->send_buf = NULL;
    state->send_len = 0;
    state->send_cap = 0;
}

// WebSocket callback for shell
static int shell_ws_callback(struct lws *wsi, enum lws_callback_reasons reason,
                              void *user, void *in, size_t len) {
    struct shell_state *state = (struct shell_state *)user;
    if (!state) return 0;

    switch (reason) {
    case LWS_CALLBACK_CLIENT_ESTABLISHED:
        state->connected = 1;
        state->need_resize = 1;  // Send initial resize
        lws_callback_on_writable(wsi);
        break;

    case LWS_CALLBACK_CLIENT_RECEIVE:
        if (in && len > 0) {
            // Check if it's a binary frame (raw stdout) or text frame (JSON control)
            if (lws_frame_is_binary(wsi)) {
                // Binary frame = raw shell output, write directly
                if (write(STDOUT_FILENO, in, len) < 0) { /* ignore */ }
            } else {
                // Text frame = JSON control message (exit, error, detached, etc.)
                // LWS receive buffers are not guaranteed NUL-terminated; copy into a
                // NUL-terminated buffer before calling string search functions.
                char stack_buf[4096];
                char *json = stack_buf;
                int heap_alloc = 0;
                if (len >= sizeof(stack_buf)) {
                    json = malloc(len + 1);
                    if (!json) break;
                    heap_alloc = 1;
                }
                memcpy(json, in, len);
                json[len] = '\0';

                if (strstr(json, "\"type\":\"exit\"")) {
                    shell_running = 0;
                    state->detached = 0;  // Session ended
                } else if (strstr(json, "\"type\":\"detached\"")) {
                    shell_running = 0;
                    state->detached = 1;  // Detached, can reconnect
                }

                if (heap_alloc) free(json);
            }
        }
        break;

    case LWS_CALLBACK_CLIENT_WRITEABLE:
        if (!state->connected) break;

        // Send resize if needed
        if (state->need_resize) {
            int cols, rows;
            get_terminal_size(&cols, &rows);
            char msg[128];
            int mlen = snprintf(msg, sizeof(msg),
                "{\"type\":\"resize\",\"cols\":%d,\"rows\":%d}", cols, rows);
            if (mlen > 0) {
                if ((size_t)mlen >= sizeof(msg)) mlen = (int)sizeof(msg) - 1;
                unsigned char buf[LWS_PRE + 128];
                memcpy(&buf[LWS_PRE], msg, (size_t)mlen);
                lws_write(wsi, &buf[LWS_PRE], (size_t)mlen, LWS_WRITE_TEXT);
            }
            state->need_resize = 0;
            lws_callback_on_writable(wsi);
            break;
        }

        // Send initial Enter to force tmux repaint (fixes blank screen on connect)
        if (state->need_initial_enter) {
            unsigned char buf[LWS_PRE + 1];
            buf[LWS_PRE] = '\n';
            lws_write(wsi, &buf[LWS_PRE], 1, LWS_WRITE_BINARY);
            state->need_initial_enter = 0;
            if (state->send_len > 0) lws_callback_on_writable(wsi);
            break;
        }

        // Send stdin data as binary frame (fast path, clamped to TX chunk size)
        if (state->send_buf && state->send_len > 0) {
            size_t chunk = state->send_len > SHELL_WS_TX_CHUNK ? SHELL_WS_TX_CHUNK : state->send_len;
            unsigned char buf[LWS_PRE + SHELL_WS_TX_CHUNK];
            memcpy(&buf[LWS_PRE], state->send_buf, chunk);
            lws_write(wsi, &buf[LWS_PRE], chunk, LWS_WRITE_BINARY);

            if (chunk < state->send_len) {
                memmove(state->send_buf, state->send_buf + chunk, state->send_len - chunk);
                state->send_len -= chunk;
                lws_callback_on_writable(wsi);
            } else {
                state->send_len = 0;
            }
        }
        break;

    case LWS_CALLBACK_CLIENT_CONNECTION_ERROR:
        if (in && len > 0) {
            fprintf(stderr, "\r\nConnection error: %.*s\r\n", (int)len, (const char *)in);
        } else {
            fprintf(stderr, "\r\nConnection error: unknown\r\n");
        }
        shell_state_clear_send_buf(state);
        shell_running = 0;
        break;

    case LWS_CALLBACK_CLIENT_CLOSED:
        shell_state_clear_send_buf(state);
        shell_running = 0;
        break;

    default:
        break;
    }
    return 0;
}

static const struct lws_protocols shell_protocols[] = {
    {"unsandbox-shell", shell_ws_callback, 0, 4096, 0, NULL, 0},
    {NULL, NULL, 0, 0, 0, NULL, 0}
};

// Session info returned from create_session
struct SessionInfo {
    char *session_id;
    char *container_name;
};

// Find session ID by container name (for reconnect by container name)
static char* find_session_by_container(const UnsandboxCredentials *creds, const char *container_name) {
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/sessions", API_BASE);

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/sessions", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK || !response.data) {
        free(response.data);
        return NULL;
    }

    // Search for matching container name in sessions array
    const char *sessions_start = strstr(response.data, "\"sessions\":[");
    if (sessions_start) {
        const char *pos = sessions_start + 12;

        while ((pos = strchr(pos, '{')) != NULL) {
            char *container = extract_json_string(pos, "container_name");
            char *session_id = extract_json_string(pos, "id");

            if (container && strcmp(container, container_name) == 0) {
                free(container);
                free(response.data);
                return session_id;  // Found it!
            }

            if (container) free(container);
            if (session_id) free(session_id);

            pos++;
            const char *next_obj = strchr(pos, '{');
            const char *end_arr = strchr(pos, ']');
            if (!next_obj || (end_arr && end_arr < next_obj)) break;
            pos = next_obj;
        }
    }

    free(response.data);
    return NULL;
}

// Forward declaration for sudo challenge handler (defined after destroy_service)
static int handle_sudo_challenge(const char *response_data,
                                  const UnsandboxCredentials *creds,
                                  const char *method, const char *url,
                                  const char *path, const char *body);

// Kill a session by ID or container name
static int kill_session(const UnsandboxCredentials *creds, const char *session_id_or_container) {
    char *session_id = NULL;

    // Check if it looks like a container name or session ID
    // Container names: unsb-vm-*, exec-*, sandbox-* (legacy)
    if (strncmp(session_id_or_container, "unsb-vm-", 8) == 0 ||
        strncmp(session_id_or_container, "exec-", 5) == 0 ||
        strncmp(session_id_or_container, "sandbox-", 8) == 0) {
        // It's a container name - look up the session ID
        fprintf(stderr, "Looking up session for %s...", session_id_or_container);
        fflush(stderr);
        session_id = find_session_by_container(creds, session_id_or_container);
        if (!session_id) {
            fprintf(stderr, " not found\nError: No active session for container '%s'\n", session_id_or_container);
            return 1;
        }
        fprintf(stderr, " found\n");
    } else {
        session_id = strdup(session_id_or_container);
    }
    if (!is_safe_path_segment(session_id)) {
        fprintf(stderr, "Error: invalid session id (allowed: A-Z a-z 0-9 . _ -)\n");
        free(session_id);
        return 1;
    }

    fprintf(stderr, "Terminating session %s...", session_id);
    fflush(stderr);

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        free(session_id);
        return 1;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        free(session_id);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s", session_id) != 0) {
        curl_easy_cleanup(curl);
        free(session_id);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "DELETE", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, " failed\nError: %s\n", curl_easy_strerror(res));
        free(response.data);
        free(session_id);
        return 1;
    }

    if (http_code >= 200 && http_code < 300) {
        fprintf(stderr, " done\n");
        fprintf(stderr, "\033[32mSession terminated successfully\033[0m\n");
    } else if (http_code == 404) {
        fprintf(stderr, " not found\nError: Session not found or already terminated\n");
        free(response.data);
        free(session_id);
        return 1;
    } else if (http_code == 428) {
        fprintf(stderr, "\n");
        int result = handle_sudo_challenge(response.data, creds, "DELETE", url, path, NULL);
        free(response.data);
        free(session_id);
        return result;
    } else {
        fprintf(stderr, " failed\nError: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        free(session_id);
        return 1;
    }

    free(response.data);
    free(session_id);
    return 0;
}

// Freeze a session
static int freeze_session(const UnsandboxCredentials *creds, const char *session_id) {
    if (!is_safe_path_segment(session_id)) {
        fprintf(stderr, "Error: invalid session id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s/freeze", session_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Session not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 400) {
        // Parse error message from response
        fprintf(stderr, "Error: %s\n", response.data);
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    fprintf(stderr, "\033[32mSession frozen successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Unfreeze a session
static int unfreeze_session(const UnsandboxCredentials *creds, const char *session_id) {
    if (!is_safe_path_segment(session_id)) {
        fprintf(stderr, "Error: invalid session id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s/unfreeze", session_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Session not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mSession woken successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Boost a session's resources (increase vCPU, memory is derived: vcpu * 2048MB)
static int boost_session(const UnsandboxCredentials *creds, const char *session_id, int vcpu) {
    if (!is_safe_path_segment(session_id)) {
        fprintf(stderr, "Error: invalid session id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s/boost", session_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    char post_data[256];
    snprintf(post_data, sizeof(post_data), "{\"vcpu\":%d}", vcpu);

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, post_data);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, post_data);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Session not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    int memory_mb = vcpu * 2048;
    printf("\033[32mSession boosted to %d vCPU, %d MB RAM\033[0m\n", vcpu, memory_mb);
    free(response.data);
    return 0;
}

// Remove boost from a session (return to base resources)
static int unboost_session(const UnsandboxCredentials *creds, const char *session_id) {
    if (!is_safe_path_segment(session_id)) {
        fprintf(stderr, "Error: invalid session id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s/unboost", session_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Session not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mSession unboosted, returning to base resources\033[0m\n");
    free(response.data);
    return 0;
}

// List active sessions
__attribute__((unused))
static int list_sessions(const UnsandboxCredentials *creds) {
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/sessions", API_BASE);

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/sessions", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code != 200) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Parse and display sessions
    // Format: {"sessions":[...], "count": N}
    if (!response.data || !strstr(response.data, "\"sessions\"")) {
        fprintf(stderr, "Error: Invalid response\n");
        free(response.data);
        return 1;
    }

    // Extract count
    const char *count_str = strstr(response.data, "\"count\":");
    int count = 0;
    if (count_str) {
        count = atoi(count_str + 8);
    }

    if (count == 0) {
        printf("No active sessions\n");
        free(response.data);
        return 0;
    }

    printf("Active sessions: %d\n\n", count);
    printf("%-40s %-20s %-10s %-8s %-10s\n", "SESSION ID", "CONTAINER", "SHELL", "TTL", "STATUS");
    printf("%-40s %-20s %-10s %-8s %-10s\n", "----------------------------------------",
           "--------------------", "----------", "--------", "----------");

    // Parse sessions array - simple parser for [{...}, {...}]
    const char *sessions_start = strstr(response.data, "\"sessions\":[");
    if (sessions_start) {
        const char *pos = sessions_start + 12;

        while ((pos = strchr(pos, '{')) != NULL) {
            char *session_id = extract_json_string(pos, "id");
            char *container = extract_json_string(pos, "container_name");
            char *shell = extract_json_string(pos, "shell");
            char *status = extract_json_string(pos, "status");

            // Extract remaining_ttl (numeric)
            int remaining_ttl = 0;
            const char *ttl_str = strstr(pos, "\"remaining_ttl\":");
            if (ttl_str) {
                remaining_ttl = atoi(ttl_str + 16);
            }

            // Format TTL as human-readable
            char ttl_fmt[16];
            if (remaining_ttl >= 3600) {
                snprintf(ttl_fmt, sizeof(ttl_fmt), "%dh%dm", remaining_ttl / 3600, (remaining_ttl % 3600) / 60);
            } else if (remaining_ttl >= 60) {
                snprintf(ttl_fmt, sizeof(ttl_fmt), "%dm%ds", remaining_ttl / 60, remaining_ttl % 60);
            } else {
                snprintf(ttl_fmt, sizeof(ttl_fmt), "%ds", remaining_ttl);
            }

            printf("%-40s %-20s %-10s %-8s %-10s\n",
                   session_id ? session_id : "-",
                   container ? container : "-",
                   shell ? shell : "bash",
                   ttl_fmt,
                   status ? status : "-");

            if (session_id) free(session_id);
            if (container) free(container);
            if (shell) free(shell);
            if (status) free(status);

            // Move to next object
            pos++;
            const char *next_obj = strchr(pos, '{');
            const char *end_arr = strchr(pos, ']');
            if (!next_obj || (end_arr && end_arr < next_obj)) break;
            pos = next_obj;
        }
    }

    free(response.data);
    return 0;
}

// Get path to languages cache file (~/.unsandbox/languages.json)
static char* get_languages_cache_path(void) {
    const char *home = un_home_dir();
    if (!home) return NULL;

    char *path = malloc(strlen(home) + 32);
    if (!path) return NULL;
    sprintf(path, "%s/.unsandbox/languages.json", home);
    return path;
}

// Load languages from cache if valid (< 1 hour old)
// Returns JSON string with languages array, or NULL if cache invalid/missing
static char* load_languages_cache(void) {
    char *cache_path = get_languages_cache_path();
    if (!cache_path) return NULL;

    // Open first (refusing a symlink), then fstat the opened fd: type, age and
    // size all come from the file we actually read, with no stat/open race.
    FILE *f = fopen_read_nofollow(cache_path);
    free(cache_path);
    if (!f) return NULL;

    struct stat st;
    if (fstat(fileno(f), &st) != 0 || !S_ISREG(st.st_mode)) {
        fclose(f);
        return NULL;
    }

    // Check if cache is fresh (< 1 hour old)
    time_t now = time(NULL);
    if (now - st.st_mtime >= LANGUAGES_CACHE_TTL) {
        fclose(f);
        return NULL;
    }

    if (st.st_size <= 0 || st.st_size > 1024 * 1024) {  // Sanity check: max 1MB
        fclose(f);
        return NULL;
    }
    long size = (long)st.st_size;

    char *data = malloc(size + 1);
    if (!data) {
        fclose(f);
        return NULL;
    }

    size_t read = fread(data, 1, size, f);
    fclose(f);
    data[read] = '\0';

    // Verify it contains languages array
    if (!strstr(data, "\"languages\"")) {
        free(data);
        return NULL;
    }

    return data;
}

// Write all len bytes of buf to fd, retrying EINTR and short writes.
// Returns 1 on success, 0 on error (errno set).
static int write_all_fd(int fd, const void *buf, size_t len) {
    const char *p = (const char *)buf;
    size_t done = 0;
    while (done < len) {
        ssize_t w = write(fd, p + done, len - done);
        if (w < 0) {
            if (errno == EINTR) continue;
            return 0;
        }
        if (w == 0) { errno = EIO; return 0; }
        done += (size_t)w;
    }
    return 1;
}

// Write data to path atomically with permissions `mode`, never following a
// symlink at path (lstat catches dangling symlinks too): a private temp file
// is created next to path with mkstemp, fchmod'ed, fully written, fsynced and
// rename()d over path. The temp file is unlinked on any error. Returns 0 on
// success, -1 with errno set on failure (ELOOP when path is a symlink).
static int write_file_atomic_safe(const char *path, const char *data, size_t len, mode_t mode) {
    if (!path || (!data && len)) { errno = EINVAL; return -1; }
    struct stat st;
    if (lstat(path, &st) == 0) {
        if (S_ISLNK(st.st_mode)) { errno = ELOOP; return -1; }
        if (!S_ISREG(st.st_mode)) { errno = S_ISDIR(st.st_mode) ? EISDIR : EINVAL; return -1; }
    } else if (errno != ENOENT) {
        return -1;
    }

    size_t plen = strlen(path);
    char *tmp = malloc(plen + 8);
    if (!tmp) { errno = ENOMEM; return -1; }
    memcpy(tmp, path, plen);
    memcpy(tmp + plen, ".XXXXXX", 8);

    mode_t old_umask = umask(077);
    int fd = mkstemp(tmp);
    umask(old_umask);
    if (fd < 0) { int e = errno; free(tmp); errno = e; return -1; }

    int ok = (fchmod(fd, mode) == 0);
    if (ok) ok = write_all_fd(fd, data, len);
    if (ok && fsync(fd) != 0) ok = 0;
    int saved_errno = ok ? 0 : errno;
    if (close(fd) != 0 && ok) { ok = 0; saved_errno = errno; }
    if (ok && rename(tmp, path) != 0) { ok = 0; saved_errno = errno; }
    if (!ok) unlink(tmp);
    free(tmp);
    if (!ok) { errno = saved_errno ? saved_errno : EIO; return -1; }
    return 0;
}

// Save languages to cache
static void save_languages_cache(const char *json_response) {
    if (!json_response) return;

    // Extract just the languages array if present, wrap in standard format
    const char *arr_start = NULL;
    const char *langs_key = json_key_value_ptr(json_response, "languages");
    if (langs_key && *langs_key == '[') {
        arr_start = langs_key;
    } else {
        // Try to find raw array
        arr_start = strchr(json_response, '[');
    }
    if (!arr_start) return;
    const char *arr_end = json_skip_value(arr_start);
    if (!arr_end || arr_end <= arr_start || arr_end[-1] != ']') return;

    size_t arr_len = (size_t)(arr_end - arr_start);
    size_t cap = arr_len + 64;
    char *content = malloc(cap);
    if (!content) return;
    int n = snprintf(content, cap, "{\"languages\":%.*s,\"timestamp\":%ld}",
                     (int)arr_len, arr_start, (long)time(NULL));
    if (n < 0 || (size_t)n >= cap) { free(content); return; }

    char *cache_path = get_languages_cache_path();
    if (!cache_path) { free(content); return; }

    // Ensure ~/.unsandbox directory exists
    char *dir = strdup(cache_path);
    if (dir) {
        char *last_slash = strrchr(dir, '/');
        if (last_slash) {
            *last_slash = '\0';
            mkdir(dir, 0700);
        }
        free(dir);
    }

    (void)write_file_atomic_safe(cache_path, content, (size_t)n, 0600);
    free(cache_path);
    free(content);
}

// List supported languages (CLI helper)
__attribute__((unused))
static int list_languages_cli(const UnsandboxCredentials *creds, int json_output) {
    // Try cache first
    char *cached = load_languages_cache();
    if (cached) {
        const char *langs_start = strstr(cached, "\"languages\":[");
        if (!langs_start) langs_start = strchr(cached, '[');

        if (langs_start) {
            const char *arr_start = strchr(langs_start, '[');
            if (arr_start) {
                if (json_output) {
                    const char *arr_end = strchr(arr_start, ']');
                    if (arr_end) {
                        printf("%.*s\n", (int)(arr_end - arr_start + 1), arr_start);
                    }
                } else {
                    const char *p = arr_start + 1;
                    while (*p && *p != ']') {
                        if (*p == '"') {
                            p++;
                            const char *end = strchr(p, '"');
                            if (end) {
                                printf("%.*s\n", (int)(end - p), p);
                                p = end + 1;
                            }
                        } else {
                            p++;
                        }
                    }
                }
                free(cached);
                return 0;
            }
        }
        free(cached);
    }

    // Cache miss or invalid - fetch from API
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/languages", API_BASE);

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/languages", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK || http_code != 200) {
        fprintf(stderr, "Error: Failed to fetch languages (HTTP %ld)\n", http_code);
        free(response.data);
        return 1;
    }

    // Find the languages array in JSON: "languages":["lang1","lang2",...] or just ["lang1",...]
    const char *langs_start = strstr(response.data, "\"languages\":[");
    if (!langs_start) {
        langs_start = strchr(response.data, '[');
    }

    if (!langs_start) {
        fprintf(stderr, "Error: Invalid response format\n");
        free(response.data);
        return 1;
    }

    const char *arr_start = strchr(langs_start, '[');
    if (!arr_start) {
        fprintf(stderr, "Error: Invalid response format\n");
        free(response.data);
        return 1;
    }

    if (json_output) {
        // Output as JSON array - find matching ]
        const char *arr_end = strchr(arr_start, ']');
        if (arr_end) {
            int len = arr_end - arr_start + 1;
            printf("%.*s\n", len, arr_start);
        }
    } else {
        // Output one language per line
        const char *p = arr_start + 1;
        while (*p && *p != ']') {
            if (*p == '"') {
                p++;
                const char *end = strchr(p, '"');
                if (end) {
                    printf("%.*s\n", (int)(end - p), p);
                    p = end + 1;
                }
            } else {
                p++;
            }
        }
    }

    // Save to cache for future use
    save_languages_cache(response.data);

    free(response.data);
    return 0;
}

// Create a session via HTTP API
// multiplexer: NULL for no multiplexer (default), "screen", or "tmux"
// input_files: array of files to include (written to /tmp/ in container)
// input_file_count: number of input files
static struct SessionInfo create_session(const UnsandboxCredentials *creds, const char *network_mode, int audit, const char *shell, const char *multiplexer, int vcpu, struct InputFile *input_files, int input_file_count) {
    struct SessionInfo info = {NULL, NULL};
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return info;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return info;
    }

    char url[1024];
    if (audit) {
        snprintf(url, sizeof(url), "%s/sessions?audit=1", API_BASE);
    } else {
        snprintf(url, sizeof(url), "%s/sessions", API_BASE);
    }

    // Build payload with optional shell and multiplexer using growable JsonBuilder
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "network_mode", network_mode ? network_mode : "zerotrust");
    jb_append_kv_int(&jb, &first, "ttl", 3600);
    if (shell && strlen(shell) > 0) {
        jb_append_kv_str(&jb, &first, "shell", shell);
    }
    if (multiplexer && strlen(multiplexer) > 0) {
        jb_append_kv_str(&jb, &first, "multiplexer", multiplexer);
    }
    if (vcpu > 1) {
        jb_append_kv_int(&jb, &first, "vcpu", vcpu);
    }
    if (g_target_os) {
        jb_append_kv_str(&jb, &first, "os", g_target_os);
    }
    jb_append_input_files(&jb, &first, input_files, input_file_count);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        curl_easy_cleanup(curl);
        free(response.data);
        return info;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/sessions", payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    long session_retry_after = -1;
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, &session_retry_after);

    CURLcode res = un_signed_perform(curl, headers, creds);

    // Get HTTP status code before cleanup
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, " curl error: %s\n", curl_easy_strerror(res));
        free(payload);
        free(response.data);
        return info;
    }

    // Extract session_id and container_name from response
    info.session_id = extract_json_string(response.data, "session_id");
    info.container_name = extract_json_string(response.data, "container_name");
    if (!info.session_id && response.data) {
        // Parse error response for user-friendly message
        char *error = extract_json_string(response.data, "error");
        char *message = extract_json_string(response.data, "message");

        if (http_code == 429 && error) {
            if (strcmp(error, "concurrency_limit_reached") == 0) {
                // Parse active/limit for helpful context
                const char *active_str = strstr(response.data, "\"active_executions\":");
                const char *limit_str = strstr(response.data, "\"concurrency_limit\":");
                int active = active_str ? atoi(active_str + 20) : 0;
                int limit = limit_str ? atoi(limit_str + 20) : 1;

                fprintf(stderr, "\n\n");
                fprintf(stderr, "  \033[1;33mSession limit reached\033[0m\n\n");
                fprintf(stderr, "  You have %d of %d concurrent session%s in use.\n",
                        active, limit, limit == 1 ? "" : "s");
                fprintf(stderr, "\n");
                fprintf(stderr, "  To continue, either:\n");
                fprintf(stderr, "    1. Wait for a running session to finish\n");
                fprintf(stderr, "    2. Run '\033[36mun session --list\033[0m' to see active sessions\n");
                fprintf(stderr, "    3. Run '\033[36mun session --attach <id>\033[0m' to reconnect\n");
                fprintf(stderr, "\n");
            } else if (strcmp(error, "rate_limit_exceeded") == 0) {
                fprintf(stderr, "\n\n");
                fprintf(stderr, "  \033[1;33mRate limit exceeded\033[0m\n\n");
                if (message) {
                    fprintf(stderr, "  %s\n", message);
                } else {
                    fprintf(stderr, "  Too many requests. Please wait a moment and try again.\n");
                }
                fprintf(stderr, "\n");
            } else {
                fprintf(stderr, "\n  \033[1;31mError:\033[0m %s\n", message ? message : error);
            }
            long long body_ra = 0;
            if (session_retry_after >= 0) {
                fprintf(stderr, "  Retry after %ld seconds.\n", session_retry_after);
            } else if (json_retry_after_field(response.data, &body_ra) && body_ra > 0) {
                fprintf(stderr, "  Retry after %lld seconds.\n", body_ra);
            }
            print_upgrade_hint(response.data);
        } else if (http_code == 401) {
            fprintf(stderr, "\n\n");
            fprintf(stderr, "  \033[1;31mAuthentication failed\033[0m\n\n");
            // Check if it's a timestamp issue
            if (message && (strstr(message, "timestamp") || strstr(message, "Timestamp"))) {
                fprintf(stderr, "  Request timestamp expired (must be within 5 minutes of server time).\n\n");
                fprintf(stderr, "  \033[1;33mYour computer's clock may have drifted.\033[0m\n");
                fprintf(stderr, "  Check your system time and sync with NTP if needed:\n");
                fprintf(stderr, "    Linux:   sudo ntpdate -s time.nist.gov\n");
                fprintf(stderr, "    macOS:   sudo sntp -sS time.apple.com\n");
                fprintf(stderr, "    Windows: w32tm /resync\n");
            } else {
                fprintf(stderr, "  Your API key is invalid or expired.\n");
                fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY to valid keys.\n");
            }
            fprintf(stderr, "\n");
        } else if (http_code == 402 || http_code == 403 || http_code == 409 ||
                   http_code == 429 || http_code == 503) {
            // print_http_error_ex adds Retry-After and the buy-credit hint
            // for 402/403/429.
            fprintf(stderr, "\n");
            print_http_error_ex(http_code, response.data, session_retry_after);
        } else if (error || message) {
            fprintf(stderr, "\n  \033[1;31mError:\033[0m %s\n", message ? message : error);
        } else {
            fprintf(stderr, " HTTP %ld: %s\n", http_code, response.data);
        }

        if (error) free(error);
        if (message) free(message);
    }
    free(payload);
    free(response.data);
    return info;
}

// Terminate a session and optionally save artifacts
// save_artifacts: 1 to save, 0 to discard
// artifact_dir: directory to save artifacts (NULL for current dir)
// container_name: used to postfix artifact filenames (e.g., bash_history-sandbox-abc123)
static void terminate_session(const UnsandboxCredentials *creds, const char *session_id, int save_artifacts, const char *artifact_dir, int audit_history, const char *container_name) {
    if (!is_safe_path_segment(session_id)) {
        fprintf(stderr, "Error: invalid session id (allowed: A-Z a-z 0-9 . _ -)\n");
        return;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s", session_id) != 0) {
        free(response.data);
        curl_easy_cleanup(curl);
        return;
    }
    if (audit_history) {
        // Request audit - server will copy bash history to /tmp/artifacts before termination
        int n = snprintf(url, sizeof(url), "%s%s?audit=1", API_BASE, path);
        if (n < 0 || (size_t)n >= sizeof(url)) {
            fprintf(stderr, "Error: request URL too long\n");
            free(response.data);
            curl_easy_cleanup(curl);
            return;
        }
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "DELETE", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res == CURLE_OK && response.data && save_artifacts) {
        // Parse artifacts from response with container name for postfixing filenames
        const char *pos = NULL, *arr_end = NULL;
        {
            char *obj;
            // Process each artifact object, bounded to the artifacts array
            while ((obj = artifact_next_object(response.data, &pos, &arr_end)) != NULL) {
                char *artifact_data = json_top_text(obj, "content_base64");
                char *artifact_filename = json_top_text(obj, "filename");
                free(obj);

                if (artifact_data) {
                    size_t decoded_len;
                    unsigned char *decoded = base64_decode(artifact_data, strlen(artifact_data), &decoded_len);

                    if (decoded) {
                        const char *fname = artifact_filename ? artifact_filename : "artifact";

                        if (!is_safe_artifact_filename(fname)) {
                            fprintf(stderr, "Error: Refusing unsafe artifact filename '%s'\n",
                                    fname ? fname : "(null)");
                            free(decoded);
                        } else {
                            // Postfix filename with container name if available
                            // e.g., bash_history -> bash_history-sandbox-abc123
                            char postfixed_name[256];
                            if (container_name && is_safe_artifact_filename(container_name)) {
                                const char *ext = strrchr(fname, '.');
                                int n_pf;
                                if (ext) {
                                    size_t base_len = (size_t)(ext - fname);
                                    n_pf = snprintf(postfixed_name, sizeof(postfixed_name), "%.*s-%s%s",
                                                    (int)base_len, fname, container_name, ext);
                                } else {
                                    n_pf = snprintf(postfixed_name, sizeof(postfixed_name), "%s-%s", fname, container_name);
                                }
                                if (n_pf > 0 && (size_t)n_pf < sizeof(postfixed_name) &&
                                    is_safe_artifact_filename(postfixed_name)) {
                                    fname = postfixed_name;
                                }
                            }

                            if (write_artifact_file_safe(artifact_dir, fname, decoded, decoded_len, 0) == 0) {
                                char output_path[512];
                                if (artifact_dir) {
                                    snprintf(output_path, sizeof(output_path), "%s/%s", artifact_dir, fname);
                                } else {
                                    snprintf(output_path, sizeof(output_path), "%s", fname);
                                }
                                fprintf(stderr, "\033[32mArtifact saved: %s (%zu bytes)\033[0m\n", output_path, decoded_len);
                            }
                            free(decoded);
                        }
                    }
                    free(artifact_data);
                }
                if (artifact_filename) free(artifact_filename);
            }
        }
    }

    free(response.data);
}

// Reconnect to existing session (shared WebSocket setup with shell_command)
__attribute__((unused))
static int reconnect_session(const UnsandboxCredentials *creds, const char *session_id_or_container, int save_artifacts, const char *artifact_dir, int audit_history);

// Main shell command
// multiplexer: NULL for no multiplexer (default), "screen", or "tmux"
// input_files: array of files to include in session (written to /tmp/ in container)
// input_file_count: number of input files
// Signed shell WebSocket path. The API requires the service owner's HMAC for
// service shells (2026-10-21); the handshake carries it as query parameters,
// signed over "GET" + /sessions/<id>/shell with an empty body (as the console does).
// The public key is percent-encoded. If the signed path does not fit in out,
// out is left empty so the caller aborts instead of sending a truncated
// signature. Callers pass a UN_SHELL_WS_PATH_MAX buffer.
#define UN_SHELL_WS_PATH_MAX 1024
void shell_ws_path(char *out, size_t out_len, const UnsandboxCredentials *creds, const char *session_id) {
    if (out && out_len) out[0] = '\0';
    if (!out || !out_len || !is_safe_path_segment(session_id)) return;
    char base[256];
    int bl = snprintf(base, sizeof(base), "/sessions/%s/shell", session_id);
    if (bl < 0 || (size_t)bl >= sizeof(base) || (size_t)bl >= out_len) return;
    if (!creds || !creds->public_key || !creds->secret_key) {
        snprintf(out, out_len, "%s", base);
        return;
    }
    long timestamp = (long)time(NULL);
    char *signature = sign_request(creds->secret_key, timestamp, "GET", base, NULL);
    if (!signature) {
        snprintf(out, out_len, "%s", base);
        return;
    }

    // Exact length of the finished path, so truncation is detected up front
    // (append_query_param clamps silently).
    char ts[32];
    snprintf(ts, sizeof(ts), "%ld", timestamp);
    size_t need = (size_t)bl;
    const char *vals[3] = {creds->public_key, ts, signature};
    const char *keys[3] = {"auth", "timestamp", "signature"};
    for (int i = 0; i < 3; i++) {
        need += 2 + strlen(keys[i]);  // '?'/'&' + key + '='
        for (const unsigned char *c = (const unsigned char *)vals[i]; *c; c++)
            need += (isalnum(*c) || *c == '-' || *c == '_' || *c == '.' || *c == '~') ? 1 : 3;
    }
    // append_query_param keeps 4 bytes of headroom per encoded char.
    if (need + 4 >= out_len) {
        free(signature);
        out[0] = '\0';
        return;
    }

    int off = snprintf(out, out_len, "%s", base);
    for (int i = 0; i < 3; i++) append_query_param(out, out_len, &off, keys[i], vals[i]);
    free(signature);
    if (off < 0 || (size_t)off != need) out[0] = '\0';
}

__attribute__((unused))
static int shell_command(const UnsandboxCredentials *creds, const char *network_mode, int save_artifacts, const char *artifact_dir, int audit_history, const char *shell, const char *multiplexer, int vcpu, struct InputFile *input_files, int input_file_count) {
    // Disable stdout buffering for real-time output
    setvbuf(stdout, NULL, _IONBF, 0);

    // Create session (pass audit flag to enable script recording on server)
    fprintf(stderr, "Connecting to unsandbox...");
    fflush(stderr);
    struct SessionInfo session = create_session(creds, network_mode, audit_history, shell, multiplexer, vcpu, input_files, input_file_count);
    if (!session.session_id) {
        // Detailed error already printed by create_session
        return 1;
    }
    char *session_id = session.session_id;
    char *container_name = session.container_name;
    fprintf(stderr, " done\n");

    // Set up signal handlers
    signal(SIGWINCH, handle_sigwinch);
    signal(SIGINT, handle_sigint);

    // Enable raw terminal mode
    enable_raw_mode();
    atexit(disable_raw_mode);

    // Disable libwebsockets logging (too noisy)
    lws_set_log_level(0, NULL);

    // Create WebSocket context
    struct lws_context_creation_info info;
    memset(&info, 0, sizeof(info));
    info.port = CONTEXT_PORT_NO_LISTEN;
    info.protocols = shell_protocols;
    info.options = LWS_SERVER_OPTION_DO_SSL_GLOBAL_INIT;

    struct lws_context *context = lws_create_context(&info);
    if (!context) {
        fprintf(stderr, "\r\nError: Failed to create WebSocket context\r\n");
        free(session_id);
        free(container_name);
        return 1;
    }

    // Connect to WebSocket
    struct lws_client_connect_info ccinfo;
    memset(&ccinfo, 0, sizeof(ccinfo));
    ccinfo.context = context;
    int ws_port = 443, ws_ssl = 1;
    ccinfo.address = api_ws_host(&ws_port, &ws_ssl);
    ccinfo.port = ws_port;

    char path[UN_SHELL_WS_PATH_MAX];
    shell_ws_path(path, sizeof(path), creds, session_id);
    ccinfo.path = path;

    ccinfo.host = ccinfo.address;
    ccinfo.origin = ccinfo.address;
    ccinfo.protocol = shell_protocols[0].name;
    // LCCSCF_IP_LOW_LATENCY sets TCP_NODELAY to disable Nagle's algorithm
    ccinfo.ssl_connection = (ws_ssl ? LCCSCF_USE_SSL : 0) | LCCSCF_IP_LOW_LATENCY;

    // Caller-owned shell_state prevents heap UAF when lws_service() frees wsi on close
    struct shell_state state;
    memset(&state, 0, sizeof(state));
    state.session_id = session_id;
    // Send initial Enter to force tmux/screen repaint (fixes blank screen on connect)
    if (multiplexer && strlen(multiplexer) > 0) {
        state.need_initial_enter = 1;
    }
    ccinfo.userdata = &state;

    // Empty path = shell_ws_path() refused an unsafe session id: never connect.
    shell_wsi = path[0] ? lws_client_connect_via_info(&ccinfo) : NULL;
    if (!shell_wsi) {
        fprintf(stderr, "\r\nError: Failed to connect to WebSocket\r\n");
        lws_context_destroy(context);
        free(session_id);
        free(container_name);
        return 1;
    }

    shell_running = 1;
    shell_resized = 0;

    // Main event loop - poll ONLY on stdin, service websocket separately
    while (shell_running) {
        if (shell_resized) {
            shell_resized = 0;
            if (state.connected && shell_wsi) {
                state.need_resize = 1;
                lws_callback_on_writable(shell_wsi);
                lws_cancel_service(context);
            }
        }

        // Poll stdin with very short timeout (1ms)
        struct pollfd pfd;
        pfd.fd = STDIN_FILENO;
        pfd.events = POLLIN;

        if (poll(&pfd, 1, 1) > 0 && (pfd.revents & POLLIN)) {
            char buf[256];
            ssize_t n = read(STDIN_FILENO, buf, sizeof(buf));
            if (n > 0 && state.connected) {
                if (shell_state_enqueue_stdin(&state, buf, (size_t)n) == 0) {
                    lws_callback_on_writable(shell_wsi);
                    // Wake up lws_service if it's sleeping
                    lws_cancel_service(context);
                }
            }
        }

        // Service websocket - use NEGATIVE timeout for true non-blocking (lws 3.2+)
        lws_service(context, -1);
    }

    // Cleanup
    disable_raw_mode();
    int was_detached = state.detached;
    shell_state_clear_send_buf(&state);
    lws_context_destroy(context);

    if (was_detached) {
        fprintf(stderr, "\r\n\033[32mSession detached.\033[0m Reconnect with: un session --attach %s\r\n",
                container_name ? container_name : session_id);
        // Don't terminate - session is still running in multiplexer
    } else {
        fprintf(stderr, "\r\nSession ended.\r\n");
        // Terminate session and collect artifacts (postfix with container name)
        terminate_session(creds, session_id, save_artifacts, artifact_dir, audit_history, container_name);
    }

    // Hint for replaying audit logs (only when session ended, not detached)
    if (audit_history && !was_detached) {
        fprintf(stderr, "\033[33mTip: Replay session with: zcat session.log*.gz | less -R\033[0m\n");
    }
    free(session_id);
    if (container_name) free(container_name);

    return 0;
}

// Reconnect to an existing session by ID or container name
__attribute__((unused))
static int reconnect_session(const UnsandboxCredentials *creds, const char *session_id_or_container, int save_artifacts, const char *artifact_dir, int audit_history) {
    // Disable stdout buffering for real-time output
    setvbuf(stdout, NULL, _IONBF, 0);

    char *session_id = NULL;
    char *container_name = NULL;

    // Check if it looks like a container name or session ID
    // Container names: unsb-vm-*, exec-*, sandbox-* (legacy)
    if (strncmp(session_id_or_container, "unsb-vm-", 8) == 0 ||
        strncmp(session_id_or_container, "exec-", 5) == 0 ||
        strncmp(session_id_or_container, "sandbox-", 8) == 0) {
        // It's a container name - look up the session ID
        fprintf(stderr, "Looking up session for %s...", session_id_or_container);
        fflush(stderr);
        session_id = find_session_by_container(creds, session_id_or_container);
        if (!session_id) {
            fprintf(stderr, " not found\nError: No active session for container '%s'\n", session_id_or_container);
            return 1;
        }
        container_name = strdup(session_id_or_container);
        fprintf(stderr, " found\n");
    } else {
        // Assume it's a session ID
        session_id = strdup(session_id_or_container);
    }

    fprintf(stderr, "Reconnecting to session %s...", session_id);
    fflush(stderr);

    // Set up signal handlers
    signal(SIGWINCH, handle_sigwinch);
    signal(SIGINT, handle_sigint);

    // Enable raw terminal mode
    enable_raw_mode();
    atexit(disable_raw_mode);

    // Disable libwebsockets logging
    lws_set_log_level(0, NULL);

    // Create WebSocket context
    struct lws_context_creation_info info;
    memset(&info, 0, sizeof(info));
    info.port = CONTEXT_PORT_NO_LISTEN;
    info.protocols = shell_protocols;
    info.options = LWS_SERVER_OPTION_DO_SSL_GLOBAL_INIT;

    struct lws_context *context = lws_create_context(&info);
    if (!context) {
        fprintf(stderr, " failed\nError: Failed to create WebSocket context\n");
        free(session_id);
        if (container_name) free(container_name);
        return 1;
    }

    // Connect to WebSocket
    struct lws_client_connect_info ccinfo;
    memset(&ccinfo, 0, sizeof(ccinfo));
    ccinfo.context = context;
    int ws_port = 443, ws_ssl = 1;
    ccinfo.address = api_ws_host(&ws_port, &ws_ssl);
    ccinfo.port = ws_port;

    char path[UN_SHELL_WS_PATH_MAX];
    shell_ws_path(path, sizeof(path), creds, session_id);
    ccinfo.path = path;

    ccinfo.host = ccinfo.address;
    ccinfo.origin = ccinfo.address;
    ccinfo.protocol = shell_protocols[0].name;
    ccinfo.ssl_connection = (ws_ssl ? LCCSCF_USE_SSL : 0) | LCCSCF_IP_LOW_LATENCY;

    // Caller-owned shell_state prevents heap UAF when lws_service() frees wsi on close
    struct shell_state state;
    memset(&state, 0, sizeof(state));
    state.session_id = session_id;
    // Always send initial Enter on reconnect (fixes tmux/screen blank screen)
    state.need_initial_enter = 1;
    ccinfo.userdata = &state;

    // Empty path = shell_ws_path() refused an unsafe session id: never connect.
    shell_wsi = path[0] ? lws_client_connect_via_info(&ccinfo) : NULL;
    if (!shell_wsi) {
        fprintf(stderr, " failed\nError: Failed to connect (session may have expired)\n");
        lws_context_destroy(context);
        free(session_id);
        if (container_name) free(container_name);
        return 1;
    }

    fprintf(stderr, " done\n");

    shell_running = 1;
    shell_resized = 0;

    // Main event loop
    while (shell_running) {
        if (shell_resized) {
            shell_resized = 0;
            if (state.connected && shell_wsi) {
                state.need_resize = 1;
                lws_callback_on_writable(shell_wsi);
                lws_cancel_service(context);
            }
        }

        struct pollfd pfd;
        pfd.fd = STDIN_FILENO;
        pfd.events = POLLIN;

        if (poll(&pfd, 1, 1) > 0 && (pfd.revents & POLLIN)) {
            char buf[256];
            ssize_t n = read(STDIN_FILENO, buf, sizeof(buf));
            if (n > 0 && state.connected) {
                if (shell_state_enqueue_stdin(&state, buf, (size_t)n) == 0) {
                    lws_callback_on_writable(shell_wsi);
                    lws_cancel_service(context);
                }
            }
        }

        lws_service(context, -1);
    }

    // Cleanup
    disable_raw_mode();
    shell_state_clear_send_buf(&state);
    lws_context_destroy(context);

    fprintf(stderr, "\r\nSession ended.\r\n");

    // Note: We don't terminate the session on reconnect disconnect
    // The session stays alive for future reconnects
    // Only collect artifacts if explicitly requested
    if (save_artifacts || audit_history) {
        terminate_session(creds, session_id, save_artifacts, artifact_dir, audit_history, container_name);
        if (audit_history) {
            fprintf(stderr, "\033[33mTip: Replay session with: zcat session.log*.gz | less -R\033[0m\n");
        }
    } else {
        fprintf(stderr, "\033[33mSession still active. Reconnect with: un session --attach %s\033[0m\n",
                container_name ? container_name : session_id);
    }

    free(session_id);
    if (container_name) free(container_name);

    return 0;
}

// ============================================================================
// End Interactive Shell Support
// ============================================================================

// ============================================================================
// Service Management Support
// ============================================================================

// Get bootstrap logs for a service
// mode: 0 = tail (last 9000 lines), 1 = all logs
static char* get_service_logs(const UnsandboxCredentials *creds, const char *service_id, int all_logs) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    char path[256];
    int url_rc;
    if (all_logs) {
        url_rc = un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/logs?all=true", service_id);
    } else {
        url_rc = un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/logs", service_id);
    }
    if (url_rc != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    // Extract log from response
    char *log = extract_json_string(response.data, "log");
    free(response.data);
    return log;
}

// ============================================================================
// PaaS Logs (fetch and stream production logs from portal)
// ============================================================================

// Log cursor: ~/.unsandbox/paas_log_cursor stores last fetch time as a Unix
// timestamp. Used to fetch only new logs since last call (ops semaphore).
// `paas logs --cursor-file PATH` overrides the location (both batch and
// --follow mode); g_paas_cursor_file holds that override for the CLI.
static const char *g_paas_cursor_file = NULL;

// Parse `--cursor-file PATH` / `--cursor-file=PATH` at argv[*i]. Returns 0 when
// argv[*i] is not this flag, 1 with *out set (and *i advanced past a separate
// PATH), or -1 after printing an error when the path is missing or empty.
int un_parse_cursor_file_arg(int argc, char **argv, int *i, const char **out) {
    const char *a = argv[*i];
    const char *val;
    if (strcmp(a, "--cursor-file") == 0) {
        if (*i + 1 >= argc) {
            fprintf(stderr, "Error: --cursor-file requires a PATH argument\n");
            return -1;
        }
        val = argv[++*i];
    } else if (strncmp(a, "--cursor-file=", 14) == 0) {
        val = a + 14;
    } else {
        return 0;
    }
    if (!val[0]) {
        fprintf(stderr, "Error: --cursor-file requires a non-empty path\n");
        return -1;
    }
    *out = val;
    return 1;
}

static const char *get_log_cursor_path(void) {
    static char path[512];
    const char *home = un_home_dir();
    if (!home) return NULL;
    int n = snprintf(path, sizeof(path), "%s/.unsandbox/paas_log_cursor", home);
    if (n < 0 || (size_t)n >= sizeof(path)) return NULL;
    return path;
}

// Read the cursor at custom_path (or the default ~/.unsandbox path when
// custom_path is NULL/empty). Returns a seconds-ago string like "42s" in a
// static buffer, or NULL if there is no usable cursor. A symlink at the
// cursor path is refused (O_NOFOLLOW).
char *un_read_log_cursor(const char *custom_path) {
    const char *path = (custom_path && *custom_path) ? custom_path : get_log_cursor_path();
    if (!path) return NULL;

    FILE *f = fopen_read_nofollow(path);  // refuse a symlinked cursor file
    if (!f) return NULL;

    char buf[64];
    if (!fgets(buf, sizeof(buf), f)) { fclose(f); return NULL; }
    fclose(f);

    long ts = atol(buf);
    if (ts <= 0) return NULL;

    long ago = (long)time(NULL) - ts;
    if (ago < 5) ago = 5;  // minimum 5s to avoid empty results

    static char since_str[32];
    snprintf(since_str, sizeof(since_str), "%lds", ago);
    return since_str;
}

// Store the current Unix timestamp at custom_path (or the default path when
// custom_path is NULL/empty). Atomic, symlink-safe, private 0600 write via
// write_file_atomic_safe(). ~/.unsandbox is created (0700) only for the
// default path; a custom cursor file's parent directory is left untouched.
// Returns 0 on success, -1 with errno set on failure (ELOOP for a symlink).
int un_write_log_cursor(const char *custom_path) {
    const char *path;
    if (custom_path && *custom_path) {
        path = custom_path;
    } else {
        path = get_log_cursor_path();
        if (!path) { errno = ENOENT; return -1; }
        char dir[512];
        int dn = snprintf(dir, sizeof(dir), "%s", path);
        if (dn < 0 || (size_t)dn >= sizeof(dir)) { errno = ENAMETOOLONG; return -1; }
        char *slash = strrchr(dir, '/');
        if (slash) {
            *slash = '\0';
            mkdir(dir, 0700);  // ignore error if exists
        }
    }

    char content[32];
    int clen = snprintf(content, sizeof(content), "%ld\n", (long)time(NULL));
    if (clen <= 0 || (size_t)clen >= sizeof(content)) { errno = EINVAL; return -1; }
    return write_file_atomic_safe(path, content, (size_t)clen, 0600);
}

__attribute__((unused))
static char *read_log_cursor(void) {
    return un_read_log_cursor(g_paas_cursor_file);
}

static void write_log_cursor(void) {
    if (un_write_log_cursor(g_paas_cursor_file) != 0 && g_paas_cursor_file) {
        fprintf(stderr, "Warning: could not write cursor file %s: %s\n",
                g_paas_cursor_file, strerror(errno));
    }
}

// Volatile flag for SIGINT handling during SSE streaming (forward declaration)
static volatile sig_atomic_t stream_interrupted = 0;
// Track last received log time for reconnect deduplication
static volatile time_t stream_last_recv_time = 0;

// Longest SSE line we buffer; longer lines are discarded rather than wedging
// the stream.
#define SSE_LINE_MAX 65536

// Per-connection SSE line buffer. Zero-initialize for every new connection so
// a reconnect never inherits a partial frame from the previous one.
struct SseLineBuf {
    char buf[SSE_LINE_MAX + 1];
    size_t len;
    int discarding;   // inside an oversized line: drop bytes until next '\n'
};

// Called once per "data:" line; payload is NUL-terminated at the line end and
// plen is its true length (it may contain embedded NUL bytes).
typedef void (*sse_data_fn)(const char *payload, size_t plen, void *ud);

// Handle one complete line (without its '\n'): strip a trailing '\r', and
// dispatch "data:" lines (one optional space after the colon) to fn.
static void sse_dispatch_line(char *line, size_t len, sse_data_fn fn, void *ud) {
    if (len > 0 && line[len - 1] == '\r') len--;
    line[len] = '\0';
    if (len < 5 || memcmp(line, "data:", 5) != 0) return;  // event:, id:, comments, blank
    const char *payload = line + 5;
    if (payload < line + len && *payload == ' ') payload++;
    size_t plen = len - (size_t)(payload - line);
    fn(payload, plen, ud);
}

// Feed raw bytes from the wire; complete lines are dispatched, a trailing
// partial line is kept for the next call.
static void sse_feed(struct SseLineBuf *sb, const char *data, size_t n, sse_data_fn fn, void *ud) {
    while (n > 0) {
        const char *nl = memchr(data, '\n', n);
        size_t seg = nl ? (size_t)(nl - data) : n;
        if (sb->discarding) {
            // Rest of an oversized line: drop it
        } else if (sb->len + seg > SSE_LINE_MAX) {
            fprintf(stderr, "Warning: discarding oversized SSE line (> %d bytes)\n", SSE_LINE_MAX);
            sb->len = 0;
            sb->discarding = 1;
        } else {
            memcpy(sb->buf + sb->len, data, seg);
            sb->len += seg;
        }
        if (!nl) break;
        if (!sb->discarding) sse_dispatch_line(sb->buf, sb->len, fn, ud);
        sb->len = 0;
        sb->discarding = 0;
        data = nl + 1;
        n -= seg + 1;
    }
}

// CLI: print one SSE data payload to stdout.
static void sse_print_payload(const char *payload, size_t plen, void *ud) {
    (void)ud;
    if (plen == 10 && memcmp(payload, ":keepalive", 10) == 0) return;
    // Try to extract source + line from JSON
    // Format: {"source":"api","line":"..."}
    char *source = extract_json_string(payload, "source");
    char *logline = extract_json_string(payload, "line");
    if (source && logline) {
        printf("\033[36m%-12s\033[0m %s\n", source, logline);
    } else if (logline) {
        printf("%s\n", logline);
    } else {
        // Plain text payload (length-aware: may contain NUL bytes)
        fwrite(payload, 1, plen, stdout);
        fputc('\n', stdout);
    }
    fflush(stdout);
    stream_last_recv_time = time(NULL);
    free(source);
    free(logline);
}

// libcurl progress callback: abort the transfer at once when Ctrl+C/SIGTERM
// arrives instead of waiting (up to the low-speed timeout) inside poll().
static int stream_xferinfo_callback(void *clientp, curl_off_t dltotal, curl_off_t dlnow,
                                    curl_off_t ultotal, curl_off_t ulnow) {
    (void)clientp; (void)dltotal; (void)dlnow; (void)ultotal; (void)ulnow;
    return stream_interrupted ? 1 : 0;
}

// JSON array value of the top-level "key" (whitespace tolerated around ':'):
// returns a pointer just past the '[', or NULL when absent / not an array.
// Falls back to the first "key": [ anywhere for non-object documents.
static const char* json_find_array(const char *json, const char *key) {
    size_t vlen = 0;
    const char *v = json_top_value(json, key, &vlen);
    if (!v) v = json_key_value_ptr(json, key);
    if (!v || *v != '[') return NULL;
    return v + 1;
}

// Unescaped string elements of the JSON array at top-level "key" (whitespace
// tolerated, escaped quotes handled; non-string elements skipped). Returns a
// heap array of *count heap strings, or NULL with *count = 0 when the key is
// absent, the array has no strings, or on OOM / malformed input.
char** un_json_string_array(const char *json, const char *key, size_t *count) {
    if (count) *count = 0;
    if (!json || !key || !count) return NULL;
    const char *arr = json_find_array(json, key);
    if (!arr) return NULL;

    size_t n = 0;
    const char *p = json_skip_ws(arr);
    while (*p && *p != ']') {
        if (*p == '"') {
            const char *end = scan_json_string_end(p + 1);
            if (*end != '"') return NULL;
            n++;
            p = end + 1;
        } else {
            const char *next = json_skip_value(p);
            if (next <= p) return NULL;
            p = next;
        }
        p = json_skip_ws(p);
        if (*p == ',') p = json_skip_ws(p + 1);
    }
    if (*p != ']' || n == 0) return NULL;

    char **out = calloc(n, sizeof(char *));
    if (!out) return NULL;
    size_t i = 0;
    p = json_skip_ws(arr);
    while (*p && *p != ']' && i < n) {
        if (*p == '"') {
            const char *end = scan_json_string_end(p + 1);
            out[i] = json_unescape_range(p + 1, end);
            if (!out[i]) {
                for (size_t j = 0; j < i; j++) free(out[j]);
                free(out);
                return NULL;
            }
            i++;
            p = end + 1;
        } else {
            p = json_skip_value(p);
        }
        p = json_skip_ws(p);
        if (*p == ',') p = json_skip_ws(p + 1);
    }
    *count = i;
    return out;
}

// A log source is one of "all", "api", "portal" or "pool/<seg>" where <seg>
// is non-empty, not "." or "..", and only [A-Za-z0-9._-]. Anything else could
// steer the /logs/<source> request path elsewhere. Returns 1 when valid.
static int validate_log_source(const char *s) {
    if (!s) return 0;
    if (strcmp(s, "all") == 0 || strcmp(s, "api") == 0 || strcmp(s, "portal") == 0) return 1;
    if (strncmp(s, "pool/", 5) != 0) return 0;
    const char *seg = s + 5;
    if (!*seg || strcmp(seg, ".") == 0 || strcmp(seg, "..") == 0) return 0;
    if (strlen(seg) > 100) return 0;
    for (const char *c = seg; *c; c++) {
        if (!((*c >= 'A' && *c <= 'Z') || (*c >= 'a' && *c <= 'z') ||
              (*c >= '0' && *c <= '9') || *c == '.' || *c == '_' || *c == '-'))
            return 0;
    }
    return 1;
}

// Fetch PaaS logs (batch) — returns 0 on success
__attribute__((unused))
static int fetch_paas_logs(const UnsandboxCredentials *creds,
                           const char *source, int lines,
                           const char *since, const char *grep,
                           int json_output, const char *level) {
    if (!validate_log_source(source)) {
        fprintf(stderr, "Error: invalid log source '%s' (expected all, api, portal or pool/<name>)\n",
                source ? source : "");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    // Build path: /logs/{source}
    char path[256];
    if (strcmp(source, "all") == 0)
        snprintf(path, sizeof(path), "/logs/all");
    else
        snprintf(path, sizeof(path), "/logs/%s", source);

    // Build full URL with query params
    char url[1024];
    int off = snprintf(url, sizeof(url), "%s%s?lines=%d", PORTAL_BASE, path, lines);
    append_query_param(url, sizeof(url), &off, "since", since);
    append_query_param(url, sizeof(url), &off, "grep", grep);
    append_query_param(url, sizeof(url), &off, "level", level);

    // HMAC signs path only (no query string) — matches server conn.request_path
    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
    long logs_retry_after = -1;
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, &logs_retry_after);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: Network error fetching logs: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (is_credit_or_rate_status(http_code, response.data)) {
        print_http_error_ex(http_code, response.data, logs_retry_after);
        free(response.data);
        return 1;
    }

    if (http_code != 200) {
        char *error = extract_json_string(response.data, "error");
        fprintf(stderr, "Error: HTTP %ld", http_code);
        if (error) { fprintf(stderr, " — %s", error); free(error); }
        fprintf(stderr, "\n");
        free(response.data);
        return 1;
    }

    // Update cursor on success
    write_log_cursor();

    if (json_output) {
        // Raw JSON output
        printf("%s\n", response.data);
        free(response.data);
        return 0;
    }

    // "lines" is either an array of {"source":..,"line":..} objects (all /
    // merged sources) or an array of plain strings (single source). Decide by
    // the first element, not by searching the body for "sources".
    const char *p = json_find_array(response.data, "lines");
    if (!p) {
        fprintf(stderr, "Error: Invalid response format\n");
        free(response.data);
        return 1;
    }
    p = json_skip_ws(p);

    while (*p && *p != ']') {
        if (*p == '{') {
            // String-aware brace matching: '}' inside a log line never ends the object
            const char *obj_start = p;
            const char *obj_end = json_skip_value(obj_start);  // one past the closing '}'
            if (obj_end <= obj_start || obj_end[-1] != '}') break;

            size_t obj_len = (size_t)(obj_end - obj_start);
            char *obj = malloc(obj_len + 1);
            if (!obj) {
                fprintf(stderr, "Error: out of memory\n");
                free(response.data);
                return 1;
            }
            memcpy(obj, obj_start, obj_len);
            obj[obj_len] = 0;

            char *src = extract_json_string(obj, "source");
            char *line = extract_json_string(obj, "line");

            if (src && line) {
                printf("\033[36m%-12s\033[0m %s\n", src, line);
            } else if (line) {
                printf("%s\n", line);
            }

            free(src);
            free(line);
            free(obj);
            p = obj_end;
        } else if (*p == '"') {
            const char *str_start = p + 1;
            const char *end = scan_json_string_end(str_start);
            char *line = json_unescape_range(str_start, end);
            if (!line) {
                fprintf(stderr, "Error: out of memory\n");
                free(response.data);
                return 1;
            }
            printf("%s\n", line);
            free(line);
            p = *end ? end + 1 : end;
        } else {
            // Separator or unexpected scalar: skip it
            const char *next = (*p == ',') ? p + 1 : json_skip_value(p);
            if (next == p) next = p + 1;
            p = next;
        }
        p = json_skip_ws(p);
    }

    free(response.data);
    return 0;
}

static void stream_sigint_handler(int sig) {
    (void)sig;
    stream_interrupted = 1;
}

// Per-connection state for the SSE stream: once the status is known to be
// non-200, the body is kept (capped) for the error message instead of being
// parsed as events.
struct PaasStreamCtx {
    CURL *curl;
    char err[8192];
    size_t err_len;
    struct SseLineBuf sse;   // fresh per connection (no cross-reconnect frames)
};

static size_t paas_stream_write_callback(void *contents, size_t size, size_t nmemb, void *userp) {
    struct PaasStreamCtx *ctx = (struct PaasStreamCtx *)userp;
    if (nmemb != 0 && size > SIZE_MAX / nmemb) return 0;
    size_t realsize = size * nmemb;
    long code = 0;
    if (ctx && ctx->curl) curl_easy_getinfo(ctx->curl, CURLINFO_RESPONSE_CODE, &code);
    if (code != 0 && code != 200) {
        size_t space = sizeof(ctx->err) - ctx->err_len - 1;
        size_t copy = realsize < space ? realsize : space;
        memcpy(ctx->err + ctx->err_len, contents, copy);
        ctx->err_len += copy;
        ctx->err[ctx->err_len] = 0;
        return realsize;
    }
    if (ctx) sse_feed(&ctx->sse, (const char *)contents, realsize, sse_print_payload, NULL);
    if (stream_interrupted) return 0;
    return realsize;
}

// Stream PaaS logs (SSE) — blocks until Ctrl+C, auto-reconnects on drop
__attribute__((unused))
static int stream_paas_logs(const UnsandboxCredentials *creds,
                            const char *source, const char *grep,
                            const char *level) {
    if (!validate_log_source(source)) {
        fprintf(stderr, "Error: invalid log source '%s' (expected all, api, portal or pool/<name>)\n",
                source ? source : "");
        return 1;
    }
    // Build path: /logs/{source}/stream
    char path[256];
    if (strcmp(source, "all") == 0)
        snprintf(path, sizeof(path), "/logs/all/stream");
    else
        snprintf(path, sizeof(path), "/logs/%s/stream", source);

    // Build URL with optional query params
    char url[1024];
    int off = snprintf(url, sizeof(url), "%s%s", PORTAL_BASE, path);
    append_query_param(url, sizeof(url), &off, "grep", grep);
    append_query_param(url, sizeof(url), &off, "level", level);

    // Install SIGINT + SIGTERM handlers for clean shutdown
    stream_interrupted = 0;
    struct sigaction sa, old_sa, old_term_sa;
    memset(&sa, 0, sizeof(sa));
    sigemptyset(&sa.sa_mask);
    sa.sa_handler = stream_sigint_handler;
    sigaction(SIGINT, &sa, &old_sa);
    sigaction(SIGTERM, &sa, &old_term_sa);
#define STREAM_RESTORE_SIGNALS() do { \
        sigaction(SIGINT, &old_sa, NULL); \
        sigaction(SIGTERM, &old_term_sa, NULL); \
    } while (0)

    fprintf(stderr, "Streaming %s logs... (Ctrl+C to stop)\n", source);

    int reconnect_delay = 2;  // Start at 2s, cap at 30s
    int is_reconnect = 0;
    stream_last_recv_time = 0;

    while (!stream_interrupted) {
        CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
        if (!curl) { STREAM_RESTORE_SIGNALS(); return 1; }

        // Fresh HMAC headers each connection (timestamps expire)
        struct curl_slist *headers = NULL;
        headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

        // On reconnect, add since= to pick up where we left off
        char reconnect_url[2048];
        if (is_reconnect && stream_last_recv_time > 0) {
            int gap = (int)(time(NULL) - stream_last_recv_time) + 5;  // +5s overlap buffer
            if (gap < 10) gap = 10;
            snprintf(reconnect_url, sizeof(reconnect_url), "%s%csince=%ds",
                     url, strchr(url, '?') ? '&' : '?', gap);
        } else {
            snprintf(reconnect_url, sizeof(reconnect_url), "%s", url);
        }

        curl_easy_setopt(curl, CURLOPT_URL, reconnect_url);
        curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
        // Heap-allocated and zeroed per connection: the SSE line buffer is
        // 64KB and must never carry a partial frame across reconnects.
        struct PaasStreamCtx *sctx = calloc(1, sizeof(*sctx));
        if (!sctx) {
            curl_slist_free_all(headers);
            curl_easy_cleanup(curl);
            fprintf(stderr, "Error: out of memory\n");
            STREAM_RESTORE_SIGNALS();
            return 1;
        }
        sctx->curl = curl;
        long stream_retry_after = -1;
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, paas_stream_write_callback);
        curl_easy_setopt(curl, CURLOPT_WRITEDATA, sctx);
        curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
        curl_easy_setopt(curl, CURLOPT_HEADERDATA, &stream_retry_after);
        curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
        // Force HTTP/1.1 — SSE streaming breaks with HTTP/2 framing
        curl_easy_setopt(curl, CURLOPT_HTTP_VERSION, CURL_HTTP_VERSION_1_1);
        // No timeout — stream until interrupted
        curl_easy_setopt(curl, CURLOPT_TIMEOUT, 0L);
        // Low-speed limit to detect dead connections (10 bytes in 120s accounts for keepalives)
        curl_easy_setopt(curl, CURLOPT_LOW_SPEED_LIMIT, 1L);
        curl_easy_setopt(curl, CURLOPT_LOW_SPEED_TIME, 120L);
        // Abort immediately on Ctrl+C / SIGTERM rather than blocking in poll()
        curl_easy_setopt(curl, CURLOPT_NOPROGRESS, 0L);
        curl_easy_setopt(curl, CURLOPT_XFERINFOFUNCTION, stream_xferinfo_callback);
        curl_easy_setopt(curl, CURLOPT_XFERINFODATA, NULL);

        time_t connect_time = time(NULL);
        CURLcode res = un_signed_perform(curl, headers, creds);

        long http_code = 0;
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

        curl_slist_free_all(headers);
        curl_easy_cleanup(curl);
        sctx->curl = NULL;

        // Reset backoff if we were connected for >30s (healthy connection)
        if (time(NULL) - connect_time > 30) reconnect_delay = 2;

        if (stream_interrupted) {
            free(sctx);
            break;
        }

        // Credit / rate limit — explain with Retry-After + buy-credit hint
        if (is_credit_or_rate_status(http_code, sctx->err)) {
            print_http_error_ex(http_code, sctx->err, stream_retry_after);
            free(sctx);
            STREAM_RESTORE_SIGNALS();
            return 1;
        }

        // Fatal errors — don't reconnect
        if (http_code == 401 || http_code == 403) {
            fprintf(stderr, "Error: HTTP %ld (auth failed)\n", http_code);
            free(sctx);
            STREAM_RESTORE_SIGNALS();
            return 1;
        }

        // Any other client error (400, 404, 422, ...) is fatal too: report it
        // and exit non-zero instead of silently "stopping" with status 0.
        if (http_code >= 400 && http_code < 500) {
            print_http_error_ex(http_code, sctx->err, stream_retry_after);
            free(sctx);
            STREAM_RESTORE_SIGNALS();
            return 1;
        }

        // Recoverable: partial file, connection reset, low-speed timeout
        if (res == CURLE_PARTIAL_FILE || res == CURLE_RECV_ERROR ||
            res == CURLE_OPERATION_TIMEDOUT || res == CURLE_GOT_NOTHING ||
            (res == CURLE_OK && http_code == 200)) {
            free(sctx);
            // Silent reconnect — don't pollute output
            sleep(reconnect_delay);
            if (reconnect_delay < 30) reconnect_delay = reconnect_delay * 2;
            if (reconnect_delay > 30) reconnect_delay = 30;
            is_reconnect = 1;
            continue;
        }

        // Transient HTTP errors (502, 503, 504) — silent reconnect
        if (http_code >= 500) {
            free(sctx);
            sleep(reconnect_delay);
            if (reconnect_delay < 30) reconnect_delay = reconnect_delay * 2;
            if (reconnect_delay > 30) reconnect_delay = 30;
            is_reconnect = 1;
            continue;
        }

        // Anything else (unexpected status, non-recoverable curl error) is a
        // real failure — never report it as a clean stop.
        if (res != CURLE_OK) {
            fprintf(stderr, "Error: Stream error: %s\n", curl_easy_strerror(res));
        } else {
            fprintf(stderr, "Error: Stream ended with unexpected HTTP %ld\n", http_code);
        }
        free(sctx);
        STREAM_RESTORE_SIGNALS();
        return 1;
    }

    STREAM_RESTORE_SIGNALS();
#undef STREAM_RESTORE_SIGNALS
    write_log_cursor();
    fprintf(stderr, "\nStream stopped.\n");
    return 0;
}

// Create a service via HTTP API
// bootstrap_content: if provided, sent as bootstrap_content (file contents)
// bootstrap: if bootstrap_content is NULL and this starts with http, sent as bootstrap URL
// service_type: optional type for SRV-enabled services (minecraft, mumble, teamspeak, etc.)
// input_files: array of files to include (written to /tmp/ in container)
// input_file_count: number of input files
// golden_image: optional LXD image alias to use instead of default (for testing)
static char* create_service(const UnsandboxCredentials *creds, const char *name, const char *ports, const char *domains, const char *bootstrap, const char *bootstrap_content, const char *network_mode, int vcpu, const char *service_type, struct InputFile *input_files, int input_file_count, const char *golden_image, int unfreeze_on_demand) {
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/services", API_BASE);

    // Build payload using growable JsonBuilder
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;

    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }

    if (ports && strlen(ports) > 0) {
        jb_append_ports_array(&jb, &first, "ports", ports);
    }

    // Add custom_domains as JSON array of strings
    if (domains && strlen(domains) > 0) {
        char *domains_copy = strdup(domains);
        if (!domains_copy) {
            jb.error = 1;
        } else {
            if (!first) jb_append_char(&jb, ',');
            first = 0;
            jb_append_raw(&jb, "\"custom_domains\":[");
            char *dsave = NULL;
            char *domain_token = strtok_r(domains_copy, ",", &dsave);
            int dfirst = 1;
            while (domain_token) {
                if (!dfirst) jb_append_char(&jb, ',');
                while (*domain_token == ' ') domain_token++;
                size_t dlen = strlen(domain_token);
                while (dlen > 0 && domain_token[dlen - 1] == ' ') domain_token[--dlen] = '\0';
                jb_append_escaped_str(&jb, domain_token);
                dfirst = 0;
                domain_token = strtok_r(NULL, ",", &dsave);
            }
            free(domains_copy);
            jb_append_char(&jb, ']');
        }
    }

    // Prefer bootstrap_content (file contents), fall back to bootstrap (URL/command)
    if (bootstrap_content && strlen(bootstrap_content) > 0) {
        jb_append_kv_str(&jb, &first, "bootstrap_content", bootstrap_content);
    } else if (bootstrap && strlen(bootstrap) > 0) {
        jb_append_kv_str(&jb, &first, "bootstrap", bootstrap);
    }

    if (network_mode && strlen(network_mode) > 0) {
        jb_append_kv_str(&jb, &first, "network_mode", network_mode);
    }

    if (vcpu > 1) {
        jb_append_kv_int(&jb, &first, "vcpu", vcpu);
    }

    if (g_target_os) {
        jb_append_kv_str(&jb, &first, "os", g_target_os);
    }

    // Service type for SRV-enabled services (minecraft, mumble, etc.)
    if (service_type && strlen(service_type) > 0) {
        jb_append_kv_str(&jb, &first, "service_type", service_type);
    }

    // Golden image override (for testing with different base images)
    if (golden_image && strlen(golden_image) > 0) {
        jb_append_kv_str(&jb, &first, "golden_image", golden_image);
    }

    // Add input files
    jb_append_input_files(&jb, &first, input_files, input_file_count);

    // Unfreeze on demand (auto-wake on HTTP request)
    if (unfreeze_on_demand) {
        jb_append_kv_bool(&jb, &first, "unfreeze_on_demand", 1);
    }

    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/services", payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    free(payload);  // Done with payload after curl_easy_perform

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    // Extract service ID from response (try both "service_id" and "id" for compatibility)
    char *service_id = extract_json_string(response.data, "service_id");
    if (!service_id) {
        service_id = extract_json_string(response.data, "id");
    }
    free(response.data);
    return service_id;
}

// List all services
__attribute__((unused))
static int list_services(const UnsandboxCredentials *creds) {
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/services", API_BASE);

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/services", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code != 200) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Parse and display services
    if (!response.data || !strstr(response.data, "\"services\"")) {
        fprintf(stderr, "Error: Invalid response\n");
        free(response.data);
        return 1;
    }

    // Extract count
    const char *count_str = strstr(response.data, "\"count\":");
    int count = 0;
    if (count_str) {
        count = atoi(count_str + 8);
    }

    if (count == 0) {
        printf("No services found\n");
        free(response.data);
        return 0;
    }

    printf("Services: %d\n\n", count);
    printf("%-40s %-20s %-10s %-8s %-15s\n", "SERVICE ID", "NAME", "STATUS", "DISK", "PORTS");
    printf("%-40s %-20s %-10s %-8s %-15s\n", "----------------------------------------",
           "--------------------", "----------", "--------", "---------------");

    // Parse services array
    const char *services_start = strstr(response.data, "\"services\":[");
    if (services_start) {
        const char *pos = services_start + 12;

        while ((pos = strchr(pos, '{')) != NULL) {
            char *service_id = extract_json_string(pos, "id");
            char *name = extract_json_string(pos, "name");
            char *status = extract_json_string(pos, "state");

            // Extract disk_used (bytes as number)
            long long disk_used = extract_json_number(pos, "disk_used");
            char disk_str[16];
            format_bytes(disk_used, disk_str, sizeof(disk_str));

            // Extract ports array
            char ports_str[128] = "-";
            const char *ports_start = strstr(pos, "\"ports\":[");
            if (ports_start) {
                const char *ports_end = strchr(ports_start + 9, ']');
                if (ports_end) {
                    size_t len = ports_end - (ports_start + 9);
                    if (len < sizeof(ports_str) - 1) {
                        strncpy(ports_str, ports_start + 9, len);
                        ports_str[len] = '\0';
                    }
                }
            }

            printf("%-40s %-20s %-10s %-8s %-15s\n",
                   service_id ? service_id : "-",
                   name ? name : "-",
                   status ? status : "-",
                   disk_str,
                   ports_str);

            if (service_id) free(service_id);
            if (name) free(name);
            if (status) free(status);

            // Move to next object by skipping past current object's closing }
            // Need to properly match braces to handle nested objects like port_mappings
            int brace_depth = 1;
            pos++;  // move past opening {
            while (*pos && brace_depth > 0) {
                if (*pos == '{') brace_depth++;
                else if (*pos == '}') brace_depth--;
                else if (*pos == '"') {
                    // Skip strings (may contain { or })
                    pos = scan_json_string_end(pos + 1);
                    if (!*pos) break;
                }
                pos++;
            }
            // pos now points just past the closing } of current object
            const char *next_obj = strchr(pos, '{');
            const char *end_arr = strchr(pos, ']');
            if (!next_obj || (end_arr && end_arr < next_obj)) break;
            pos = next_obj;
        }
    }

    free(response.data);
    return 0;
}

// Get service info
__attribute__((unused))
static int get_service_info(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code != 200) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Extract and display service details
    char *id = extract_json_string(response.data, "id");
    char *name = extract_json_string(response.data, "name");
    // The API names it "state" (as the list view reads it); "status" kept
    // for older responses.
    char *status = extract_json_string(response.data, "state");
    if (!status) status = extract_json_string(response.data, "status");
    char *network_mode = extract_json_string(response.data, "network_mode");
    // JSON booleans: atoll("true") is 0, so these always printed "no".
    int locked = extract_json_bool(response.data, "locked") == 1;
    int unfreeze_on_demand = extract_json_bool(response.data, "unfreeze_on_demand") == 1;

    printf("Service Information:\n");
    printf("  ID:              %s\n", id ? id : "-");
    printf("  Name:            %s\n", name ? name : "-");
    printf("  Status:          %s\n", status ? status : "-");
    printf("  Network Mode:    %s\n", network_mode ? network_mode : "-");
    printf("  Locked:          %s\n", locked ? "yes" : "no");
    printf("  Auto-Unfreeze:   %s\n", unfreeze_on_demand ? "yes" : "no");

    // Extract ports array
    const char *ports_start = strstr(response.data, "\"ports\":[");
    if (ports_start) {
        printf("  Ports:           ");
        const char *pos = ports_start + 9;
        const char *ports_end = strchr(pos, ']');
        if (ports_end) {
            char ports_buf[256];
            size_t len = ports_end - pos;
            if (len < sizeof(ports_buf)) {
                strncpy(ports_buf, pos, len);
                ports_buf[len] = '\0';
                printf("%s\n", ports_buf);
            }
        }
    }

    if (id) free(id);
    if (name) free(name);
    if (status) free(status);
    if (network_mode) free(network_mode);
    free(response.data);
    return 0;
}

// Freeze a service
static int freeze_service(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/freeze", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mService frozen successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Unfreeze a service
// Adopt a service whose record is gone (unsandbox ticket #131): a record the
// ghost reaper set aside, or one rebuilt from the container's own record.
__attribute__((unused))
static int adopt_service(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/adopt", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        char *err = extract_json_string(response.data, "error");
        fprintf(stderr, "Error: HTTP %ld: %s\n", http_code, err ? err : response.data);
        free(err);
        free(response.data);
        return 1;
    }

    printf("\033[32mService adopted\033[0m (unreachable until the next reconcile pass reads its container)\n");
    free(response.data);
    return 0;
}

static int unfreeze_service(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/unfreeze", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mService unfrozen successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
static int handle_sudo_challenge(const char *response_data,
                                  const UnsandboxCredentials *creds,
                                  const char *method, const char *url,
                                  const char *path, const char *body) {
    // Extract challenge_id from response
    char *challenge_id = extract_json_string(response_data, "challenge_id");

    fprintf(stderr, "\033[33mConfirmation required. Check your email for a one-time code.\033[0m\n");

    if (challenge_id && !http_header_value_ok(challenge_id)) {
        fprintf(stderr, "Error: Server returned an invalid challenge_id (control characters)\n");
        free(challenge_id);
        return 1;
    }

    // Never block on (or read an OTP from) a pipe / file / closed stdin.
    if (!isatty(STDIN_FILENO)) {
        fprintf(stderr, "Error: OTP required but stdin is not a terminal; re-run interactively\n");
        if (challenge_id) free(challenge_id);
        return 1;
    }

    fprintf(stderr, "Enter OTP: ");

    char otp[32];
    if (!fgets(otp, sizeof(otp), stdin)) {
        fprintf(stderr, "Error: Failed to read OTP\n");
        if (challenge_id) free(challenge_id);
        return 1;
    }
    // Strip newline
    size_t otp_len = strlen(otp);
    if (otp_len > 0 && otp[otp_len - 1] == '\n') otp[otp_len - 1] = '\0';
    otp_len = strlen(otp);
    if (otp_len > 0 && otp[otp_len - 1] == '\r') otp[otp_len - 1] = '\0';

    if (strlen(otp) == 0) {
        fprintf(stderr, "Error: Operation cancelled\n");
        if (challenge_id) free(challenge_id);
        return 1;
    }
    if (!http_header_value_ok(otp)) {
        fprintf(stderr, "Error: OTP contains invalid control characters\n");
        if (challenge_id) free(challenge_id);
        return 1;
    }

    // Retry the request with sudo headers
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        if (challenge_id) free(challenge_id);
        return 1;
    }

    struct ResponseBuffer retry_response = {0};
    if (!response_buffer_init(&retry_response)) {
        curl_easy_cleanup(curl);
        free(challenge_id);
        return 1;
    }

    // Build the sudo header lines first: a truncated OTP or challenge id
    // would be rejected anyway, so fail before signing or sending anything.
    char otp_header[64];
    int hn = snprintf(otp_header, sizeof(otp_header), "X-Sudo-OTP: %s", otp);
    if (hn < 0 || (size_t)hn >= sizeof(otp_header)) {
        fprintf(stderr, "Error: OTP too long\n");
        curl_easy_cleanup(curl);
        free(retry_response.data);
        free(challenge_id);
        return 1;
    }
    char challenge_header[256];
    if (challenge_id) {
        hn = snprintf(challenge_header, sizeof(challenge_header), "X-Sudo-Challenge: %s", challenge_id);
        if (hn < 0 || (size_t)hn >= sizeof(challenge_header)) {
            fprintf(stderr, "Error: Server returned an oversized challenge_id\n");
            curl_easy_cleanup(curl);
            free(retry_response.data);
            free(challenge_id);
            return 1;
        }
    }

    struct curl_slist *headers = NULL;
    if (body) {
        headers = curl_slist_append(headers, "Content-Type: application/json");
    }
    headers = add_hmac_auth_headers(headers, creds, method, path, body);
    if (hmac_headers_failed(headers, creds)) {
        // Never retry a sudo operation unsigned.
        curl_easy_cleanup(curl);
        free(retry_response.data);
        free(challenge_id);
        return 1;
    }

    // Add sudo headers
    headers = curl_slist_append(headers, otp_header);
    if (challenge_id) {
        headers = curl_slist_append(headers, challenge_header);
        free(challenge_id);
        challenge_id = NULL;
    }

    curl_easy_setopt(curl, CURLOPT_URL, url);
    if (strcmp(method, "DELETE") == 0) {
        curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    } else if (strcmp(method, "POST") == 0) {
        curl_easy_setopt(curl, CURLOPT_POST, 1L);
        curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body ? body : "");
    } else if (strcmp(method, "PATCH") == 0 || strcmp(method, "PUT") == 0) {
        // Same verb as the challenged request; without this the retry fell
        // through to a bodyless GET and never performed the update.
        curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, method);
        curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body ? body : "");
    }
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &retry_response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(retry_response.data);
        return 1;
    }

    if (http_code >= 200 && http_code < 300) {
        printf("\033[32mOperation completed successfully\033[0m\n");
        free(retry_response.data);
        return 0;
    }

    fprintf(stderr, "Error: HTTP %ld\n", http_code);
    if (retry_response.data) {
        char *error = extract_json_string(retry_response.data, "error");
        if (error) {
            fprintf(stderr, "%s\n", error);
            free(error);
        } else {
            fprintf(stderr, "%s\n", retry_response.data);
        }
    }
    free(retry_response.data);
    return 1;
}

// Destroy a service
static int destroy_service(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "DELETE", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "DELETE", url, path, NULL);
        free(response.data);
        return result;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mService destroyed successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Lock a service to prevent deletion
static int lock_service(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/lock", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    const char *body = "{}";
    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mService locked successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Unlock a service to allow deletion
static int unlock_service(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/unlock", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    const char *body = "{}";
    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, body);
        free(response.data);
        return result;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mService unlocked successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Update custom domains for a service
// action: "custom_domains" (full replace), "add", or "remove"
// domains: comma-separated domain list
__attribute__((unused))
static int update_service_domains(const UnsandboxCredentials *creds, const char *service_id, const char *action, const char *domains) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!action || (strcmp(action, "custom_domains") != 0 &&
                    strcmp(action, "add") != 0 &&
                    strcmp(action, "remove") != 0)) {
        fprintf(stderr, "Error: invalid domain action (allowed: custom_domains, add, remove)\n");
        return 1;
    }

    // Build JSON payload: {"action": ["domain1", "domain2"]}
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    jb_append_escaped_str(&jb, action);
    jb_append_raw(&jb, ":[");

    int domain_count = 0;
    char *domains_copy = strdup(domains ? domains : "");
    if (!domains_copy) {
        jb.error = 1;
    } else {
        char *tsave = NULL;
        char *token = strtok_r(domains_copy, ",", &tsave);
        while (token) {
            while (*token == ' ' || *token == '\t' || *token == '\r' || *token == '\n') token++;
            size_t tlen = strlen(token);
            while (tlen > 0 && (token[tlen - 1] == ' ' || token[tlen - 1] == '\t' ||
                                token[tlen - 1] == '\r' || token[tlen - 1] == '\n')) {
                token[--tlen] = '\0';
            }
            if (tlen > 0) {
                if (domain_count > 0) jb_append_char(&jb, ',');
                jb_append_escaped_str(&jb, token);
                domain_count++;
            }
            token = strtok_r(NULL, ",", &tsave);
        }
        free(domains_copy);
    }
    jb_append_raw(&jb, "]}");

    if (domain_count == 0 && strcmp(action, "custom_domains") != 0) {
        free(jb_finish(&jb));
        fprintf(stderr, "Error: --domains must contain at least one domain for %s\n", action);
        return 1;
    }

    char *payload = jb_finish(&jb);
    if (!payload) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        free(payload);
        return 1;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        free(payload);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/domains", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        free(payload);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "PUT", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "PUT");
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(payload);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 403) {
        fprintf(stderr, "Error: Not authorized to modify this service\n");
        print_upgrade_hint(response.data);  // custom domains may be plan-gated
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mCustom domains updated successfully\033[0m\n");
    // Print resulting domains from response
    if (response.data) {
        // Quick parse for custom_domains array
        char *cd = strstr(response.data, "\"custom_domains\"");
        if (cd) {
            char *start = strchr(cd, '[');
            char *end = start ? strchr(start, ']') : NULL;
            if (start && end) {
                char tmp = *(end + 1);
                *(end + 1) = '\0';
                printf("Domains: %s\n", start);
                *(end + 1) = tmp;
            }
        }
    }
    free(response.data);
    return 0;
}

// Set unfreeze_on_demand for a service
static int set_unfreeze_on_demand(const UnsandboxCredentials *creds, const char *service_id, int enabled) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    char body[128];
    snprintf(body, sizeof(body), "{\"unfreeze_on_demand\":%s}", enabled ? "true" : "false");

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "PATCH", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "PATCH");
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mAuto-unfreeze %s\033[0m\n", enabled ? "enabled" : "disabled");
    free(response.data);
    return 0;
}

// Set show_freeze_page for a service (controls whether frozen services show payment page or JSON error)
__attribute__((unused))
static int set_show_freeze_page(const UnsandboxCredentials *creds, const char *service_id, int enabled) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    char body[128];
    snprintf(body, sizeof(body), "{\"show_freeze_page\":%s}", enabled ? "true" : "false");

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "PATCH", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "PATCH");
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mFreeze page %s\033[0m\n", enabled ? "enabled" : "disabled");
    free(response.data);
    return 0;
}

// Resize a service (change vCPU/memory live)
static int resize_service(const UnsandboxCredentials *creds, const char *service_id, int vcpu) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    char body[64];
    snprintf(body, sizeof(body), "{\"vcpu\":%d}", vcpu);

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "PATCH", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "PATCH");
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 400) {
        fprintf(stderr, "Error: Invalid vcpu value (must be 1-8)\n");
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    // Parse response to show details
    printf("\033[32mService resized to %d vCPU, %dGB RAM\033[0m\n", vcpu, vcpu * 2);
    if (response.data) {
        printf("Details: %s\n", response.data);
    }
    free(response.data);
    return 0;
}

// ============================================================================
// Live Service Fork & Frozen-Service Cron
// ============================================================================

// Comma-separated port list: digits and commas only, each port 1-65535.
static int valid_ports_list(const char *ports) {
    if (!ports || !*ports) return 0;
    const char *p = ports;
    while (*p) {
        long v = 0;
        int digits = 0;
        while (*p >= '0' && *p <= '9') {
            v = v * 10 + (*p - '0');
            if (v > 65535) return 0;
            p++;
            digits++;
        }
        if (digits == 0 || v < 1) return 0;
        if (*p == ',') {
            p++;
            if (!*p) return 0;
        } else if (*p) {
            return 0;
        }
    }
    return 1;
}

// Body for POST /services/{id}/fork carrying only the fields given.
// vcpu 0 = omit; start -1 = omit, 0 = "start": false, 1 = "start": true.
static char* build_fork_body(const char *name, const char *ports, int vcpu,
                             const char *network, int start) {
    JsonBuilder jb;
    jb_init(&jb);
    int first = 1;
    jb_append_char(&jb, '{');
    if (name && *name) jb_append_kv_str(&jb, &first, "name", name);
    if (ports && *ports) jb_append_ports_array(&jb, &first, "ports", ports);
    if (vcpu > 0) jb_append_kv_int(&jb, &first, "vcpu", vcpu);
    if (network && *network) jb_append_kv_str(&jb, &first, "network_mode", network);
    if (start >= 0) jb_append_kv_bool(&jb, &first, "start", start);
    jb_append_char(&jb, '}');
    return jb_finish(&jb);
}

// Body for PUT /services/{id}/cron: one entry, schedule and command
// JSON-escaped. max_unattended < 0 = omit.
static char* build_cron_set_body(const char *schedule, const char *command, int max_unattended) {
    JsonBuilder jb;
    jb_init(&jb);
    int first = 1;
    jb_append_raw(&jb, "{\"entries\":[{");
    jb_append_kv_str(&jb, &first, "schedule", schedule);
    jb_append_kv_str(&jb, &first, "command", command);
    jb_append_raw(&jb, "}]");
    if (max_unattended >= 1) jb_append_fmt(&jb, ",\"max_unattended\":%d", max_unattended);
    jb_append_char(&jb, '}');
    return jb_finish(&jb);
}

// Body for PUT /services/{id}/cron that re-reads /etc/crontabs/root in the service.
static char* build_cron_sync_body(int max_unattended) {
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_raw(&jb, "{\"sync_crontab\":true");
    if (max_unattended >= 1) jb_append_fmt(&jb, ",\"max_unattended\":%d", max_unattended);
    jb_append_char(&jb, '}');
    return jb_finish(&jb);
}

// Shared failure output for fork/cron calls. Returns the exit code.
static int service_call_failed(long http_code, const char *body, const char *service_id) {
    if (http_code == 0) return 1;
    if (http_code == 404) {
        char *msg = body ? extract_json_string(body, "message") : NULL;
        if (!msg && body) msg = extract_json_string(body, "error");
        fprintf(stderr, "Error: Service not found: %s\n", service_id);
        if (msg && *msg) fprintf(stderr, "  %s\n", msg);
        free(msg);
        return 1;
    }
    print_http_error(http_code, body);
    return 1;
}

static void print_field_line(const char *json, const char *label, const char *key, const char *alt_key) {
    char *v = json_top_text(json, key);
    if (!v && alt_key) v = json_top_text(json, alt_key);
    if (v && *v) printf("%s%s\n", label, v);
    free(v);
}

// POST /services/{id}/fork. Prints the new service, or raw JSON with json_output.
__attribute__((unused))
static int fork_service(const UnsandboxCredentials *creds, const char *service_id,
                        const char *name, const char *ports, int vcpu,
                        const char *network, int start, int json_output) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: Invalid service id '%s'\n", service_id ? service_id : "");
        return 2;
    }
    char *body = build_fork_body(name, ports, vcpu, network, start);
    if (!body) {
        fprintf(stderr, "Error: Out of memory\n");
        return 1;
    }
    char path[256];
    int pn = snprintf(path, sizeof(path), "/services/%s/fork", service_id);
    if (pn < 0 || (size_t)pn >= sizeof(path)) {
        fprintf(stderr, "Error: request URL too long\n");
        free(body);
        return 1;
    }

    if (!json_output) fprintf(stderr, "Forking service %s...\n", service_id);
    char *resp = NULL;
    long code = api_signed_json(creds, "POST", path, body, &resp);
    free(body);

    if (code < 200 || code >= 300) {
        int rc = service_call_failed(code, resp, service_id);
        free(resp);
        return rc;
    }

    const char *r = resp ? resp : "";
    if (json_output) {
        printf("%s\n", r);
        free(resp);
        return 0;
    }

    // Accept the service at top level or wrapped in {"service": {...}}.
    char *svc = json_top_raw(r, "service");
    const char *s = (svc && svc[0] == '{') ? svc : r;

    printf("\033[32mService forked\033[0m\n");
    print_field_line(s, "Service ID: ", "id", "service_id");
    print_field_line(s, "Name: ", "name", NULL);
    char *from = json_top_text(s, "forked_from");
    if (!from) from = json_top_text(r, "forked_from");
    printf("Forked from: %s\n", from ? from : service_id);
    free(from);
    print_field_line(s, "State: ", "state", "status");
    print_field_line(s, "URL: ", "url", NULL);
    char *ms = json_top_text(s, "fork_ms");
    if (!ms) ms = json_top_text(r, "fork_ms");
    if (ms) printf("Fork time: %s ms\n", ms);
    free(ms);

    free(svc);
    free(resp);
    return 0;
}

// Human-readable cron state (GET answer, or the PUT echo).
static void print_cron_state(const char *json, const char *service_id) {
    char *inner = json_top_raw(json, "cron");
    const char *c = (inner && inner[0] == '{') ? inner : json;

    printf("Cron for %s\n", service_id);

    char *paused = json_top_text(c, "paused");
    if (paused) {
        printf("  Paused: %s", strcmp(paused, "true") == 0 ? "yes" : "no");
        char *why = json_top_text(c, "pause_reason");
        if (!why) why = json_top_text(c, "paused_reason");
        if (why && *why && strcmp(paused, "true") == 0) printf(" (%s)", why);
        free(why);
        printf("\n");
    }
    free(paused);

    char *runs = json_top_text(c, "unattended_runs");
    char *max = json_top_text(c, "max_unattended");
    if (runs || max)
        printf("  Unattended runs: %s/%s\n", runs ? runs : "0", max ? max : "N/A");
    free(runs);
    free(max);

    char *next = json_top_text(c, "next_run_at");
    if (!next) next = json_top_text(c, "next_run");
    printf("  Next run: %s\n", next ? next : "N/A");
    free(next);

    char *entries = json_top_raw(c, "entries");
    int n = 0;
    if (entries && entries[0] == '[') {
        const char *cur = entries;
        char *e;
        while ((e = json_array_next(&cur)) != NULL) {
            if (n == 0) printf("  Entries:\n");
            char *sched = json_top_text(e, "schedule");
            char *cmd = json_top_text(e, "command");
            char *enext = json_top_text(e, "next_run_at");
            printf("    %-16s %s", sched ? sched : "?", cmd ? cmd : "");
            if (enext) printf("   (next %s)", enext);
            printf("\n");
            free(sched);
            free(cmd);
            free(enext);
            free(e);
            n++;
        }
    }
    if (n == 0) printf("  Entries: none\n");
    free(entries);

    char *recent = json_top_raw(c, "recent_runs");
    if (!recent) recent = json_top_raw(c, "runs");
    if (recent && recent[0] == '[') {
        const char *cur = recent;
        char *e;
        int shown = 0;
        while ((e = json_array_next(&cur)) != NULL) {
            if (shown == 0) printf("  Recent runs:\n");
            char *at = json_top_text(e, "started_at");
            if (!at) at = json_top_text(e, "ran_at");
            if (!at) at = json_top_text(e, "at");
            char *ex = json_top_text(e, "exit_code");
            char *st = json_top_text(e, "status");
            char *dur = json_top_text(e, "duration_ms");
            if (!dur) dur = json_top_text(e, "ms");
            char *cmd = json_top_text(e, "command");
            printf("    %s", at ? at : "?");
            if (st) printf("  %s", st);
            if (ex) printf("  exit %s", ex);
            if (dur) printf("  %sms", dur);
            if (cmd) printf("  %s", cmd);
            printf("\n");
            free(at); free(ex); free(st); free(dur); free(cmd);
            free(e);
            shown++;
        }
    }
    free(recent);
    free(inner);
}

// GET /services/{id}/cron
__attribute__((unused))
static int cron_show(const UnsandboxCredentials *creds, const char *service_id, int json_output) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: Invalid service id '%s'\n", service_id ? service_id : "");
        return 2;
    }
    char path[256];
    int pn = snprintf(path, sizeof(path), "/services/%s/cron", service_id);
    if (pn < 0 || (size_t)pn >= sizeof(path)) {
        fprintf(stderr, "Error: request URL too long\n");
        return 1;
    }
    char *resp = NULL;
    long code = api_signed_json(creds, "GET", path, NULL, &resp);
    if (code != 200) {
        int rc = service_call_failed(code, resp, service_id);
        free(resp);
        return rc;
    }
    if (json_output) printf("%s\n", resp ? resp : "");
    else print_cron_state(resp ? resp : "", service_id);
    free(resp);
    return 0;
}

// PUT /services/{id}/cron with a prepared body (--cron-set / --cron-sync).
__attribute__((unused))
static int cron_put(const UnsandboxCredentials *creds, const char *service_id,
                    const char *body, int json_output) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: Invalid service id '%s'\n", service_id ? service_id : "");
        return 2;
    }
    if (!body) {
        fprintf(stderr, "Error: Out of memory\n");
        return 1;
    }
    char path[256];
    int pn = snprintf(path, sizeof(path), "/services/%s/cron", service_id);
    if (pn < 0 || (size_t)pn >= sizeof(path)) {
        fprintf(stderr, "Error: request URL too long\n");
        return 1;
    }
    char *resp = NULL;
    long code = api_signed_json(creds, "PUT", path, body, &resp);
    if (code < 200 || code >= 300) {
        int rc = service_call_failed(code, resp, service_id);
        free(resp);
        return rc;
    }
    if (json_output) {
        printf("%s\n", resp ? resp : "");
    } else {
        printf("\033[32mCron updated\033[0m\n");
        if (resp && json_top_value(resp, "entries", NULL)) print_cron_state(resp, service_id);
        else if (resp && json_top_value(resp, "cron", NULL)) print_cron_state(resp, service_id);
    }
    free(resp);
    return 0;
}

// DELETE /services/{id}/cron
__attribute__((unused))
static int cron_clear(const UnsandboxCredentials *creds, const char *service_id, int json_output) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: Invalid service id '%s'\n", service_id ? service_id : "");
        return 2;
    }
    char path[256];
    int pn = snprintf(path, sizeof(path), "/services/%s/cron", service_id);
    if (pn < 0 || (size_t)pn >= sizeof(path)) {
        fprintf(stderr, "Error: request URL too long\n");
        return 1;
    }
    char *resp = NULL;
    long code = api_signed_json(creds, "DELETE", path, NULL, &resp);
    if (code < 200 || code >= 300) {
        int rc = service_call_failed(code, resp, service_id);
        free(resp);
        return rc;
    }
    if (json_output) printf("%s\n", resp && *resp ? resp : "{}");
    else printf("\033[32mCron cleared for %s\033[0m\n", service_id);
    free(resp);
    return 0;
}

// ============================================================================
// Environment Secrets Vault Functions
// ============================================================================

// Get environment vault status for a service
// Returns: 0 on success, 1 on error
__attribute__((unused))
static int service_env_status(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/env", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code != 200) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Parse response: {"has_vault": true, "updated_at": 123456, "count": 3}
    // Check for has_vault field
    const char *has_vault_str = strstr(response.data, "\"has_vault\":");
    int has_vault = 0;
    if (has_vault_str) {
        has_vault_str += 12;  // Skip "has_vault":
        while (*has_vault_str == ' ') has_vault_str++;
        has_vault = (strncmp(has_vault_str, "true", 4) == 0);
    }

    if (!has_vault) {
        printf("Vault exists: no\n");
        printf("Variable count: 0\n");
    } else {
        printf("Vault exists: yes\n");

        // Extract count
        long long count = extract_json_number(response.data, "count");
        if (count >= 0) {
            printf("Variable count: %lld\n", count);
        }

        // Extract updated_at
        long long updated_at = json_time_field(response.data, "updated_at");
        if (updated_at > 0) {
            time_t ts = (time_t)updated_at;
            struct tm *tm_info = localtime(&ts);
            char time_buf[64];
            strftime(time_buf, sizeof(time_buf), "%Y-%m-%d %H:%M:%S", tm_info);
            printf("Last updated: %s\n", time_buf);
        }
    }

    free(response.data);
    return 0;
}

// Set environment vault for a service (PUT /services/:id/env)
// env_content: .env format string (KEY=VALUE\nKEY2=VALUE2\n...)
// Returns: 0 on success, 1 on error
static int service_env_set(const UnsandboxCredentials *creds, const char *service_id, const char *env_content) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!env_content || strlen(env_content) == 0) {
        fprintf(stderr, "Error: No environment content provided\n");
        return 1;
    }

    if (strlen(env_content) > MAX_ENV_CONTENT_SIZE) {
        fprintf(stderr, "Error: Environment content too large (max %d bytes)\n", MAX_ENV_CONTENT_SIZE);
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/env", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: text/plain");
    headers = add_hmac_auth_headers(headers, creds, "PUT", path, env_content);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "PUT");
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, env_content);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Extract count from response
    long long count = extract_json_number(response.data, "count");
    if (count >= 0) {
        printf("\033[32mEnvironment vault updated: %lld variable%s\033[0m\n",
               count, count == 1 ? "" : "s");
    } else {
        printf("\033[32mEnvironment vault updated\033[0m\n");
    }

    // Print note about taking effect
    char *message = extract_json_string(response.data, "message");
    if (message) {
        printf("%s\n", message);
        free(message);
    }

    free(response.data);
    return 0;
}

// Export environment vault for a service (POST /services/:id/env/export)
// HMAC auth proves ownership - returns .env format string
// Returns: 0 on success, 1 on error
__attribute__((unused))
static int service_env_export(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    // HMAC auth proves ownership - no additional confirmation needed
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/env/export", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDSIZE, 0L);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found or no vault exists\n");
        free(response.data);
        return 1;
    }

    if (http_code == 401 || http_code == 403) {
        fprintf(stderr, "Error: Not authorized\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Extract env content from response
    char *env_content = extract_json_string(response.data, "env");
    if (env_content) {
        printf("%s", env_content);
        // Ensure trailing newline
        if (strlen(env_content) > 0 && env_content[strlen(env_content) - 1] != '\n') {
            printf("\n");
        }
        free(env_content);
    }

    free(response.data);
    return 0;
}

// Delete environment vault for a service (DELETE /services/:id/env)
// Returns: 0 on success, 1 on error
static int service_env_delete(const UnsandboxCredentials *creds, const char *service_id) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/env", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "DELETE", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found or no vault exists\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mEnvironment vault deleted\033[0m\n");

    // Print note about taking effect
    char *message = extract_json_string(response.data, "message");
    if (message) {
        printf("%s\n", message);
        free(message);
    }

    free(response.data);
    return 0;
}

// Read .env file contents (supports seekable files and non-seekable streams/FIFOs)
// Returns: allocated string with file contents, or NULL on error
__attribute__((unused))
static char* read_env_file(const char *filename) {
    if (!filename) return NULL;
    FILE *f = fopen(filename, "r");
    if (!f) {
        fprintf(stderr, "Error: Cannot open env file '%s'\n", filename);
        return NULL;
    }

    char *content = read_stream_capped(f, MAX_ENV_CONTENT_SIZE, NULL, "Env file");
    fclose(f);
    return content;
}

// Read env content from stdin until EOF
// Returns: allocated string with content, or NULL on error
__attribute__((unused))
static char* read_env_stdin(void) {
    return read_stream_capped(stdin, MAX_ENV_CONTENT_SIZE, NULL, "Input");
}

// ============================================================================
// End Environment Secrets Vault Functions
// ============================================================================

// Redeploy a service (re-run bootstrap script)
// Bootstrap scripts should be idempotent for proper upgrade behavior
static int redeploy_service(const UnsandboxCredentials *creds, const char *service_id, const char *bootstrap, struct InputFile *input_files, int input_file_count) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/redeploy", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    // Check if bootstrap is a file or URL
    char *bootstrap_content = NULL;
    const char *bootstrap_url = NULL;

    if (bootstrap && strlen(bootstrap) > 0) {
        if (strncmp(bootstrap, "http://", 7) == 0 ||
            strncmp(bootstrap, "https://", 8) == 0) {
            bootstrap_url = bootstrap;
        } else {
            // Try to read as file
            struct stat st;
            if (stat(bootstrap, &st) == 0 && S_ISREG(st.st_mode)) {
                size_t fsize;
                bootstrap_content = read_file(bootstrap, &fsize);
                if (!bootstrap_content) {
                    fprintf(stderr, "Error reading bootstrap file: %s\n", bootstrap);
                    curl_easy_cleanup(curl);
                    free(response.data);
                    return 1;
                }
                printf("Read bootstrap script (%zu bytes) from %s\n", fsize, bootstrap);
            } else {
                // Treat as inline command
                bootstrap_url = bootstrap;
            }
        }
    }

    // Build JSON payload using growable JsonBuilder
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;

    if (bootstrap_content) {
        jb_append_kv_str(&jb, &first, "bootstrap_content", bootstrap_content);
        free(bootstrap_content);
        bootstrap_content = NULL;
    } else if (bootstrap_url) {
        jb_append_kv_str(&jb, &first, "bootstrap", bootstrap_url);
    }

    jb_append_input_files(&jb, &first, input_files, input_file_count);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        if (bootstrap_content) free(bootstrap_content);
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    printf("Redeploying service '%s'...\n", service_id);
    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(payload);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 400) {
        fprintf(stderr, "Error: No bootstrap script provided. Use --bootstrap option.\n");
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mRedeploy initiated successfully\033[0m\n");
    printf("Note: Bootstrap scripts should be idempotent for proper upgrade behavior.\n");
    printf("Use 'un service --logs %s' to check progress.\n", service_id);
    free(response.data);
    return 0;
}

// Execute a command in a running service container
// Uses async job polling for long-running commands
// Optional input_files: files to upload before executing (written to /tmp/input/)
__attribute__((unused))
static int execute_service(const UnsandboxCredentials *creds, const char *service_id, const char *command, int timeout_ms, struct InputFile *input_files, int input_file_count) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/execute", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    // Build JSON payload using growable JsonBuilder
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "command", command);
    jb_append_kv_int(&jb, &first, "timeout", timeout_ms);
    jb_append_input_files(&jb, &first, input_files, input_file_count);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(payload);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code != 200 && http_code != 202) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    // Extract job_id from response
    char *job_id = extract_json_string(response.data, "job_id");

    if (!job_id) {
        // Synchronous result (200, or 202 with inline stdout): print directly
        if (strstr(response.data, "\"stdout\"") || http_code == 200) {
            int sync_ret = parse_and_print_response(response.data, 0, NULL, NULL);
            free(response.data);
            return sync_ret;
        }
        free(response.data);
        fprintf(stderr, "Error: No job_id in response\n");
        return 1;
    }
    free(response.data);

    fprintf(stderr, "job %s\n", job_id);

    // Poll for job completion using shared resilient poller
    char *final_response = poll_job_status(creds, job_id);

    if (!final_response) {
        free(job_id);
        return 1;
    }

    // Check terminal status
    char *status = extract_json_string(final_response, "status");
    int ret = 0;

    if (status && (strcmp(status, "failed") == 0 || strcmp(status, "cancelled") == 0)) {
        char *error = extract_json_string(final_response, "error");
        fprintf(stderr, "Error: Job %s: %s\n", status, error ? error : "unknown");
        if (error) free(error);
        ret = 1;
    } else {
        ret = parse_and_print_response(final_response, 0, NULL, NULL);
    }

    if (status) free(status);
    free(final_response);
    free(job_id);
    return ret;
}

// Execute a command in a service and capture output (returns malloc'd string or NULL)
__attribute__((unused))
static char* execute_service_capture(const UnsandboxCredentials *creds, const char *service_id, const char *command, int timeout_ms) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char path[256];
    char url[1024];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/execute", service_id) != 0) {
        free(response.data);
        curl_easy_cleanup(curl);
        return NULL;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "command", command);
    jb_append_kv_int(&jb, &first, "timeout", timeout_ms);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK || (http_code != 200 && http_code != 202)) {
        if (res != CURLE_OK) {
            fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        } else {
            print_http_error(http_code, response.data);
        }
        free(response.data);
        return NULL;
    }

    char *job_id = extract_json_string(response.data, "job_id");

    if (!job_id) {
        // Synchronous result (200, or 202 with inline stdout): no polling needed
        char *inline_out = extract_json_string(response.data, "stdout");
        free(response.data);
        return inline_out;
    }
    free(response.data);
    if (!is_safe_path_segment(job_id)) {
        fprintf(stderr, "Error: server returned an invalid job id\n");
        free(job_id);
        return NULL;
    }

    char job_path[256];
    char job_url[1024];
    if (un_api_url_path(job_url, sizeof(job_url), job_path, sizeof(job_path), "/jobs/%s", job_id) != 0) {
        free(job_id);
        return NULL;
    }

    int poll_count = 0;
    int max_polls = (timeout_ms / 1000) + 10;

    while (poll_count < max_polls) {
        usleep(500000);
        poll_count++;

        curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
        if (!curl) {
            free(job_id);
            return NULL;
        }

        struct ResponseBuffer job_response = {0};
        if (!response_buffer_init(&job_response)) {
            curl_easy_cleanup(curl);
            free(job_id);
            return NULL;
        }

        // Regenerate auth headers each poll to keep timestamp fresh
        headers = NULL;
        headers = add_hmac_auth_headers(headers, creds, "GET", job_path, NULL);
        if (hmac_headers_failed(headers, creds)) {
            // Deterministic: stop polling instead of sending unsigned requests.
            curl_easy_cleanup(curl);
            free(job_response.data);
            free(job_id);
            return NULL;
        }

        curl_easy_setopt(curl, CURLOPT_URL, job_url);
        curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
        curl_easy_setopt(curl, CURLOPT_WRITEDATA, &job_response);

        res = un_signed_perform(curl, headers, creds);
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

        curl_slist_free_all(headers);
        curl_easy_cleanup(curl);

        if (res != CURLE_OK || http_code != 200) {
            free(job_response.data);
            continue;
        }

        char *status = extract_json_string(job_response.data, "status");
        if (status && strcmp(status, "completed") == 0) {
            // Extract stdout from result
            char *output = extract_json_string(job_response.data, "stdout");
            free(status);
            free(job_response.data);
            free(job_id);
            return output;  // Caller must free
        }

        if (status && (strcmp(status, "failed") == 0 || strcmp(status, "cancelled") == 0 || strcmp(status, "timeout") == 0)) {
            free(status);
            free(job_response.data);
            free(job_id);
            return NULL;
        }

        if (status) free(status);
        free(job_response.data);
    }

    free(job_id);
    return NULL;
}

// ============================================================================
// Snapshot Management Support
// ============================================================================

// List all snapshots
__attribute__((unused))
static int list_snapshots(const UnsandboxCredentials *creds) {
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/snapshots", API_BASE);

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/snapshots", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 403) {
        fprintf(stderr, "Error: Snapshots not available for free tier\n");
        print_upgrade_hint(response.data);
        free(response.data);
        return 1;
    }

    if (http_code != 200) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Parse and display snapshots
    if (!response.data || !strstr(response.data, "\"snapshots\"")) {
        fprintf(stderr, "Error: Invalid response\n");
        free(response.data);
        return 1;
    }

    // Extract count
    const char *count_str = strstr(response.data, "\"count\":");
    int count = 0;
    if (count_str) {
        count = atoi(count_str + 8);
    }

    if (count == 0) {
        printf("No snapshots found\n");
        free(response.data);
        return 0;
    }

    printf("Snapshots: %d\n\n", count);
    printf("%-40s %-20s %-12s %-30s %-8s\n", "SNAPSHOT ID", "NAME", "SOURCE TYPE", "SOURCE ID", "SIZE");
    printf("%-40s %-20s %-12s %-30s %-8s\n", "----------------------------------------",
           "--------------------", "------------", "------------------------------", "--------");

    // Parse snapshots array
    const char *snapshots_start = strstr(response.data, "\"snapshots\":[");
    if (snapshots_start) {
        const char *pos = snapshots_start + 13;

        while ((pos = strchr(pos, '{')) != NULL) {
            char *snapshot_id = extract_json_string(pos, "id");
            char *name = extract_json_string(pos, "name");
            char *source_type = extract_json_string(pos, "source_type");
            char *source_id = extract_json_string(pos, "source_id");
            long long size_bytes = extract_json_number(pos, "size_bytes");

            char size_str[16];
            format_bytes(size_bytes, size_str, sizeof(size_str));

            printf("%-40s %-20s %-12s %-30s %-8s\n",
                   snapshot_id ? snapshot_id : "-",
                   name ? name : "-",
                   source_type ? source_type : "-",
                   source_id ? source_id : "-",
                   size_str);

            if (snapshot_id) free(snapshot_id);
            if (name) free(name);
            if (source_type) free(source_type);
            if (source_id) free(source_id);

            // Move to next object
            int brace_depth = 1;
            pos++;
            while (*pos && brace_depth > 0) {
                if (*pos == '{') brace_depth++;
                else if (*pos == '}') brace_depth--;
                else if (*pos == '"') {
                    pos = scan_json_string_end(pos + 1);
                    if (!*pos) break;
                }
                pos++;
            }
            const char *next_obj = strchr(pos, '{');
            const char *end_arr = strchr(pos, ']');
            if (!next_obj || (end_arr && end_arr < next_obj)) break;
            pos = next_obj;
        }
    }

    free(response.data);
    return 0;
}

// Get snapshot info
__attribute__((unused))
static int get_snapshot_info(const UnsandboxCredentials *creds, const char *snapshot_id) {
    if (!is_safe_path_segment(snapshot_id)) {
        fprintf(stderr, "Error: invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s", snapshot_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Snapshot not found\n");
        free(response.data);
        return 1;
    }

    if (http_code != 200) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    // Parse and display snapshot info
    char *id = extract_json_string(response.data, "id");
    char *name = extract_json_string(response.data, "name");
    char *source_type = extract_json_string(response.data, "source_type");
    char *source_id = extract_json_string(response.data, "source_id");
    char *container_name = extract_json_string(response.data, "container_name");
    char *status = extract_json_string(response.data, "status");
    long long size_bytes = extract_json_number(response.data, "size_bytes");
    long long created_at = json_time_field(response.data, "created_at");

    char size_str[16];
    format_bytes(size_bytes, size_str, sizeof(size_str));

    printf("\033[1mSnapshot Details\033[0m\n\n");
    printf("%-20s %s\n", "Snapshot ID:", id ? id : "-");
    printf("%-20s %s\n", "Name:", name ? name : "-");
    printf("%-20s %s\n", "Source Type:", source_type ? source_type : "-");
    printf("%-20s %s\n", "Source ID:", source_id ? source_id : "-");
    printf("%-20s %s\n", "Container:", container_name ? container_name : "-");
    printf("%-20s %s\n", "Size:", size_str);
    printf("%-20s %s\n", "Status:", status ? status : "-");

    if (created_at > 0) {
        time_t t = (time_t)created_at;
        struct tm *tm_info = localtime(&t);
        char time_buf[64];
        strftime(time_buf, sizeof(time_buf), "%Y-%m-%d %H:%M:%S", tm_info);
        printf("%-20s %s\n", "Created:", time_buf);
    }

    if (id) free(id);
    if (name) free(name);
    if (source_type) free(source_type);
    if (source_id) free(source_id);
    if (container_name) free(container_name);
    if (status) free(status);

    free(response.data);
    return 0;
}

// Delete a snapshot
static int delete_snapshot(const UnsandboxCredentials *creds, const char *snapshot_id) {
    if (!is_safe_path_segment(snapshot_id)) {
        fprintf(stderr, "Error: invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s", snapshot_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "DELETE", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Snapshot not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "DELETE", url, path, NULL);
        free(response.data);
        return result;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mSnapshot deleted successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Lock a snapshot to prevent deletion
static int lock_snapshot(const UnsandboxCredentials *creds, const char *snapshot_id) {
    if (!is_safe_path_segment(snapshot_id)) {
        fprintf(stderr, "Error: invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s/lock", snapshot_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    const char *body = "{}";
    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Snapshot not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mSnapshot locked successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Unlock a snapshot to allow deletion
static int unlock_snapshot(const UnsandboxCredentials *creds, const char *snapshot_id) {
    if (!is_safe_path_segment(snapshot_id)) {
        fprintf(stderr, "Error: invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s/unlock", snapshot_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    const char *body = "{}";
    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, "Error: Snapshot not found\n");
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, body);
        free(response.data);
        return result;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, "Error: HTTP %ld\n", http_code);
        if (response.data) fprintf(stderr, "%s\n", response.data);
        free(response.data);
        return 1;
    }

    printf("\033[32mSnapshot unlocked successfully\033[0m\n");
    free(response.data);
    return 0;
}

// Create snapshot of a session
__attribute__((unused))
static int create_session_snapshot(const UnsandboxCredentials *creds, const char *session_id, const char *name, int hot) {
    if (!is_safe_path_segment(session_id)) {
        fprintf(stderr, "Error: invalid session id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s/snapshot", session_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    jb_append_kv_bool(&jb, &first, "hot", hot ? 1 : 0);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    fprintf(stderr, "Creating snapshot of session %s...", session_id);
    fflush(stderr);

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 403) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: Snapshots not available for free tier\n");
        print_upgrade_hint(response.data);
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: Session not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, " failed\n");
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    fprintf(stderr, " done\n");

    char *snapshot_id = extract_json_string(response.data, "id");
    if (snapshot_id) {
        printf("\033[32mSnapshot created successfully\033[0m\n");
        printf("Snapshot ID: %s\n", snapshot_id);
        free(snapshot_id);
    }

    free(response.data);
    return 0;
}

// Create snapshot of a service
__attribute__((unused))
static int create_service_snapshot(const UnsandboxCredentials *creds, const char *service_id, const char *name, int hot) {
    if (!is_safe_path_segment(service_id)) {
        fprintf(stderr, "Error: invalid service id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/snapshot", service_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    jb_append_kv_bool(&jb, &first, "hot", hot ? 1 : 0);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    fprintf(stderr, "Creating snapshot of service %s...", service_id);
    fflush(stderr);

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 403) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: Snapshots not available for free tier\n");
        print_upgrade_hint(response.data);
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: Service not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, " failed\n");
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    fprintf(stderr, " done\n");

    char *snapshot_id = extract_json_string(response.data, "id");
    if (snapshot_id) {
        printf("\033[32mSnapshot created successfully\033[0m\n");
        printf("Snapshot ID: %s\n", snapshot_id);
        free(snapshot_id);
    }

    free(response.data);
    return 0;
}

// Restore session from snapshot
static int restore_from_snapshot(const UnsandboxCredentials *creds, const char *snapshot_id, const char *type) {
    if (!is_safe_path_segment(snapshot_id)) {
        fprintf(stderr, "Error: invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s/restore", snapshot_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "");
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    fprintf(stderr, "Restoring %s from snapshot %s...", type ? type : "snapshot", snapshot_id);
    fflush(stderr);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: Snapshot not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, " failed\n");
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    fprintf(stderr, " done\n");
    printf("\033[32m%s restored from snapshot\033[0m\n", type ? type : "Snapshot");

    free(response.data);
    return 0;
}

// Clone from snapshot to create new session or service
__attribute__((unused))
static int clone_snapshot(const UnsandboxCredentials *creds, const char *snapshot_id, const char *clone_type,
                         const char *name, const char *shell, const char *ports) {
    if (!is_safe_path_segment(snapshot_id)) {
        fprintf(stderr, "Error: invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s/clone", snapshot_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    // Build payload using growable JsonBuilder
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "type", clone_type);
    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    if (shell && strlen(shell) > 0) {
        jb_append_kv_str(&jb, &first, "shell", shell);
    }
    if (ports && strlen(ports) > 0) {
        jb_append_ports_array(&jb, &first, "ports", ports);
    }
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    fprintf(stderr, "Cloning snapshot %s to create new %s...", snapshot_id, clone_type);
    fflush(stderr);

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 403) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: Snapshots not available for free tier\n");
        print_upgrade_hint(response.data);
        free(response.data);
        return 1;
    }

    if (http_code == 404) {
        fprintf(stderr, " failed\n");
        fprintf(stderr, "Error: Snapshot not found\n");
        free(response.data);
        return 1;
    }

    if (http_code < 200 || http_code >= 300) {
        fprintf(stderr, " failed\n");
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    fprintf(stderr, " done\n");

    if (strcmp(clone_type, "session") == 0) {
        char *session_id = extract_json_string(response.data, "session_id");
        if (session_id) {
            printf("\033[32mSession created from snapshot\033[0m\n");
            printf("Session ID: %s\n", session_id);
            free(session_id);
        }
    } else {
        char *service_id = extract_json_string(response.data, "service_id");
        if (service_id) {
            printf("\033[32mService created from snapshot\033[0m\n");
            printf("Service ID: %s\n", service_id);
            free(service_id);
        }
    }

    free(response.data);
    return 0;
}

// ============================================================================
// End Snapshot Management Support
// ============================================================================

// ============================================================================
// End Service Management Support
// ============================================================================

// ============================================================================
// LXD Container Images API
// ============================================================================

// Publish an image from a service or snapshot
static char* image_publish(const UnsandboxCredentials *creds, const char *source_type,
                           const char *source_id, const char *name, const char *description) {
    if (!creds || !creds->public_key || !creds->secret_key || !source_type || !source_id) {
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/images", API_BASE);

    // Build JSON body dynamically (escapes all fields, prevents stack overflow and JSON injection)
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "source_type", source_type);
    jb_append_kv_str(&jb, &first, "source_id", source_id);
    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    if (description && strlen(description) > 0) {
        jb_append_kv_str(&jb, &first, "description", description);
    }
    jb_append_char(&jb, '}');

    char *body = jb_finish(&jb);
    if (!body) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/images", body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(body);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    return response.data;
}

// List images (filter_type can be NULL, "owned", "shared", or "public")
__attribute__((unused))
static char* list_images(const UnsandboxCredentials *creds, const char *filter_type) {
    if (!creds || !creds->public_key || !creds->secret_key) {
        return NULL;
    }
    if (filter_type && filter_type[0] && !is_safe_path_segment(filter_type)) {
        fprintf(stderr, "Error: invalid image filter (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    char path[512];
    int url_rc;
    if (filter_type && strlen(filter_type) > 0) {
        url_rc = un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s", filter_type);
    } else {
        url_rc = un_api_url_path(url, sizeof(url), path, sizeof(path), "/images");
    }
    if (url_rc != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    return response.data;
}

// Get image details
__attribute__((unused))
static char* get_image(const UnsandboxCredentials *creds, const char *image_id) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id) {
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    return response.data;
}

// Delete an image
static int delete_image(const UnsandboxCredentials *creds, const char *image_id) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "DELETE", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "DELETE", url, path, NULL);
        free(response.data);
        return result;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    free(response.data);
    return 0;
}

// Lock an image
static int lock_image(const UnsandboxCredentials *creds, const char *image_id) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/lock", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, "{}");
        free(response.data);
        return result;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    free(response.data);
    return 0;
}

// Unlock an image
static int unlock_image(const UnsandboxCredentials *creds, const char *image_id) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/unlock", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, "{}");
        free(response.data);
        return result;
    }

    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    free(response.data);
    return 0;
}

// Set image visibility (private, unlisted, public)
static int set_image_visibility(const UnsandboxCredentials *creds, const char *image_id, const char *visibility) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id || !visibility) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/visibility", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "visibility", visibility);
    jb_append_char(&jb, '}');
    char *body = jb_finish(&jb);
    if (!body) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(body);
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, body);
        free(body);
        free(response.data);
        return result;
    }

    free(body);
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    free(response.data);
    return 0;
}

// Grant image access to another API key
__attribute__((unused))
static int grant_image_access(const UnsandboxCredentials *creds, const char *image_id, const char *trusted_api_key) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id || !trusted_api_key) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/grant", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "api_key", trusted_api_key);
    jb_append_char(&jb, '}');
    char *body = jb_finish(&jb);
    if (!body) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(body);
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, body);
        free(body);
        free(response.data);
        return result;
    }

    free(body);
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    free(response.data);
    return 0;
}

// Revoke image access from another API key
__attribute__((unused))
static int revoke_image_access(const UnsandboxCredentials *creds, const char *image_id, const char *trusted_api_key) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id || !trusted_api_key) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/revoke", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "api_key", trusted_api_key);
    jb_append_char(&jb, '}');
    char *body = jb_finish(&jb);
    if (!body) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(body);
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, body);
        free(body);
        free(response.data);
        return result;
    }

    free(body);
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    free(response.data);
    return 0;
}

// List API keys with access to an image
__attribute__((unused))
static char* list_image_trusted(const UnsandboxCredentials *creds, const char *image_id) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id) {
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/trusted", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    return response.data;
}

// Transfer image ownership to another API key
__attribute__((unused))
static int transfer_image(const UnsandboxCredentials *creds, const char *image_id, const char *to_api_key) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return 1;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id || !to_api_key) {
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/transfer", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "to_api_key", to_api_key);
    jb_append_char(&jb, '}');
    char *body = jb_finish(&jb);
    if (!body) {
        curl_easy_cleanup(curl);
        free(response.data);
        return 1;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(body);
        free(response.data);
        return 1;
    }

    if (http_code == 428) {
        int result = handle_sudo_challenge(response.data, creds, "POST", url, path, body);
        free(body);
        free(response.data);
        return result;
    }

    free(body);
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return 1;
    }

    free(response.data);
    return 0;
}

// Spawn a new service from an image
static char* spawn_from_image(const UnsandboxCredentials *creds, const char *image_id,
                              const char *name, const char *ports, const char *bootstrap,
                              const char *network_mode) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id) {
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/spawn", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    // Build JSON body dynamically (escapes all fields, prevents stack overflow and JSON injection)
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;

    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    if (ports && strlen(ports) > 0) {
        jb_append_kv_str(&jb, &first, "ports", ports);
    }
    if (bootstrap && strlen(bootstrap) > 0) {
        jb_append_kv_str(&jb, &first, "bootstrap", bootstrap);
    }
    if (network_mode && strlen(network_mode) > 0) {
        jb_append_kv_str(&jb, &first, "network_mode", network_mode);
    }
    jb_append_char(&jb, '}');

    char *body = jb_finish(&jb);
    if (!body) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(body);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    return response.data;
}

// Clone an image to create a copy owned by the current user
static char* clone_image(const UnsandboxCredentials *creds, const char *image_id,
                         const char *name, const char *description) {
    if (!is_safe_path_segment(image_id)) {
        fprintf(stderr, "Error: invalid image id (allowed: A-Z a-z 0-9 . _ -)\n");
        return NULL;
    }
    if (!creds || !creds->public_key || !creds->secret_key || !image_id) {
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) return NULL;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s/clone", image_id) != 0) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    // Build JSON body dynamically (escapes all fields, prevents stack overflow and JSON injection)
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;

    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    if (description && strlen(description) > 0) {
        jb_append_kv_str(&jb, &first, "description", description);
    }
    jb_append_char(&jb, '}');

    char *body = jb_finish(&jb);
    if (!body) {
        curl_easy_cleanup(curl);
        free(response.data);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, body);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(body);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }
    if (http_code < 200 || http_code >= 300) {
        print_http_error(http_code, response.data);
        free(response.data);
        return NULL;
    }

    return response.data;
}

// ============================================================================
// End LXD Container Images API
// ============================================================================

// ============================================================================
// Key Secret Rotation (un key --rotate) - see CLI_SPEC.md
// ============================================================================

// Path of the accounts.csv the credentials came from, or NULL (flags / env vars).
// Mirrors get_credentials' tiers. Caller frees.
static char* credentials_csv_path(const char *cli_pk, const char *cli_sk, int account_index) {
    if (cli_pk && cli_sk && *cli_pk && *cli_sk) return NULL;
    if (account_index < 0) {
        const char *env_pk = getenv("UNSANDBOX_PUBLIC_KEY");
        const char *env_sk = getenv("UNSANDBOX_SECRET_KEY");
        if (env_pk && env_sk && *env_pk && *env_sk) return NULL;
    }
    return get_accounts_csv_path();
}

// Replace the secret (2nd field) on the line whose 1st field equals public_key.
// Every other line, field, comment and the order stay as they are.
// Temp file (0600) in the same directory, then rename. Returns 1 on success.
static int rewrite_accounts_csv(const char *path, const char *public_key, const char *new_secret) {
    FILE *f = fopen_read_nofollow(path);  // refuse a symlinked accounts.csv
    if (!f) return 0;
    char *out = NULL;
    size_t out_len = 0;
    FILE *mem = open_memstream(&out, &out_len);
    if (!mem) { fclose(f); return 0; }

    char *line = NULL;
    size_t cap = 0;
    ssize_t n;
    int changed = 0;
    size_t pk_len = strlen(public_key);
    while ((n = getline(&line, &cap, f)) != -1) {
        const char *p = line;
        while (*p == ' ' || *p == '\t') p++;
        if (!changed && *p != '#' && *p != '\n' && *p != '\r' && *p != '\0') {
            char *c1 = strchr(line, ',');
            if (c1) {
                const char *fe = c1;
                while (fe > p && (fe[-1] == ' ' || fe[-1] == '\t')) fe--;
                if ((size_t)(fe - p) == pk_len && strncmp(p, public_key, pk_len) == 0) {
                    char *rest = c1 + 1 + strcspn(c1 + 1, ",\r\n");
                    fwrite(line, 1, (size_t)(c1 + 1 - line), mem);
                    fputs(new_secret, mem);
                    fputs(rest, mem);
                    changed = 1;
                    continue;
                }
            }
        }
        fwrite(line, 1, (size_t)n, mem);
    }
    // getline buffers held secrets: wipe before free
    if (line) { memset(line, 0, cap); free(line); }
    fclose(f);
    if (fclose(mem) != 0) {
        if (out) { memset(out, 0, out_len); free(out); }
        return 0;
    }
    if (!changed) {
        if (out) { memset(out, 0, out_len); free(out); }
        return 0;
    }

    char *tmp = malloc(strlen(path) + 16);
    if (!tmp) { memset(out, 0, out_len); free(out); return 0; }
    sprintf(tmp, "%s.XXXXXX", path);
    int ok = 0;
    mode_t old_umask = umask(077);
    int fd = mkstemp(tmp);
    umask(old_umask);
    if (fd >= 0) {
        ok = (fchmod(fd, 0600) == 0);
        if (ok) ok = write_all_fd(fd, out, out_len);
        if (ok) ok = (fsync(fd) == 0);
        if (close(fd) != 0) ok = 0;
        if (ok && rename(tmp, path) != 0) ok = 0;
        if (!ok) unlink(tmp);
        // No path-based chmod after rename: fchmod(fd) already set 0600 on
        // the inode we renamed, and chmod(path) would follow a swapped-in symlink.
    }
    free(tmp);
    memset(out, 0, out_len);
    free(out);
    return ok;
}

// Wipe then free a buffer that held a secret.
static void secure_free(char *s) {
    if (!s) return;
    volatile char *v = s;
    while (*v) *v++ = '\0';
    free(s);
}

// A key token we are willing to write as a CSV field: expected prefix, then
// only [A-Za-z0-9-] (no comma, quote, whitespace or newline can sneak in).
static int valid_key_token(const char *s, const char *prefix) {
    if (!s || strncmp(s, prefix, strlen(prefix)) != 0 || strlen(s) > 200) return 0;
    for (const unsigned char *p = (const unsigned char *)s; *p; p++) {
        if (!(isalnum(*p) || *p == '-')) return 0;
    }
    return 1;
}

// Make "public_key,secret_key" row 0 of accounts.csv so it is the active
// account at once. Lines with the same public key are dropped; every other
// line (comments included) keeps its order below. The directory is created
// 0700, the file written to a 0600 temp file, fsynced, then renamed over.
// Returns 1 on success.
static int accounts_csv_prepend(const char *path, const char *public_key, const char *secret_key) {
    char *dir = strdup(path);
    if (!dir) return 0;
    char *slash = strrchr(dir, '/');
    if (!slash) { free(dir); return 0; }
    *slash = '\0';

    mode_t old_umask = umask(077);
    int ok = 0;
    char *out = NULL;
    size_t out_len = 0;
    char *tmp = NULL;
    FILE *mem = NULL;
    FILE *f = NULL;
    struct stat st;

    if (mkdir(dir, 0700) != 0 && errno != EEXIST) {
        fprintf(stderr, "Error: cannot create %s: %s\n", dir, strerror(errno));
        goto done;
    }
    if (lstat(dir, &st) != 0 || !S_ISDIR(st.st_mode)) {
        fprintf(stderr, "Error: %s is not a directory\n", dir);
        goto done;
    }
    chmod(dir, 0700);

    mem = open_memstream(&out, &out_len);
    if (!mem) goto done;
    fprintf(mem, "%s,%s\n", public_key, secret_key);

    f = fopen_read_nofollow(path);  // refuse a symlinked accounts.csv
    if (!f && errno != ENOENT) {
        fprintf(stderr, "Error: cannot read %s: %s\n", path, strerror(errno));
        goto done;
    }
    if (f) {
        char *line = NULL;
        size_t cap = 0;
        ssize_t n;
        size_t pk_len = strlen(public_key);
        while ((n = getline(&line, &cap, f)) != -1) {
            const char *p = line;
            while (*p == ' ' || *p == '\t') p++;
            const char *fe = p + strcspn(p, ",\r\n");
            while (fe > p && (fe[-1] == ' ' || fe[-1] == '\t')) fe--;
            if (*p != '#' && (size_t)(fe - p) == pk_len && strncmp(p, public_key, pk_len) == 0)
                continue;  // stale copy of this key
            fwrite(line, 1, (size_t)n, mem);
            if (line[n - 1] != '\n') fputc('\n', mem);
        }
        // getline buffers held secrets: wipe before free
        if (line) { memset(line, 0, cap); free(line); }
        fclose(f);
        f = NULL;
    }
    if (fclose(mem) != 0) { mem = NULL; goto done; }
    mem = NULL;

    tmp = malloc(strlen(path) + 16);
    if (!tmp) goto done;
    sprintf(tmp, "%s.XXXXXX", path);
    int fd = mkstemp(tmp);
    if (fd < 0) {
        fprintf(stderr, "Error: cannot create temp file in %s: %s\n", dir, strerror(errno));
        free(tmp);
        tmp = NULL;
        goto done;
    }
    ok = (fchmod(fd, 0600) == 0);
    if (ok) ok = write_all_fd(fd, out, out_len);
    if (ok) ok = (fsync(fd) == 0);
    if (close(fd) != 0) ok = 0;
    if (ok && rename(tmp, path) != 0) {
        fprintf(stderr, "Error: cannot replace %s: %s\n", path, strerror(errno));
        ok = 0;
    }
    if (!ok) unlink(tmp);
    // Mode is already 0600 via fchmod(fd) before rename(); no path-based chmod.

done:
    if (f) fclose(f);
    if (mem) fclose(mem);
    if (out) { memset(out, 0, out_len); free(out); }
    free(tmp);
    free(dir);
    umask(old_umask);
    return ok;
}

// un key --free [--email ADDR]: mint a free key (POST <portal>/api/keys/free,
// no auth) and make it row 0 of ~/.unsandbox/accounts.csv. The secret goes
// only to that file, never to stdout.
__attribute__((unused))
static int key_free_bootstrap(const char *email) {
    JsonBuilder jb;
    jb_init(&jb);
    int first = 1;
    jb_append_char(&jb, '{');
    if (email && *email) jb_append_kv_str(&jb, &first, "email", email);
    jb_append_char(&jb, '}');
    char *body = jb_finish(&jb);
    if (!body) {
        fprintf(stderr, "Error: Out of memory\n");
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) { free(body); return 1; }
    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        free(body);
        return 1;
    }

    char url[600];
    snprintf(url, sizeof(url), "%s/api/keys/free", PORTAL_BASE);

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = curl_slist_append(headers, "Accept: application/json");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 60L);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    long mint_retry_after = -1;
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, &mint_retry_after);

    CURLcode res = curl_easy_perform(curl);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(body);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }
    const char *r = response.data ? response.data : "";

    if (is_credit_or_rate_status(http_code, r)) {
        print_http_error_ex(http_code, r, mint_retry_after);
        free(response.data);
        return 1;
    }
    if (http_code == 400) {
        char *msg = extract_json_string(r, "message");
        char *err = extract_json_string(r, "error");
        char *buy = extract_json_string(r, "buy_credit_url");
        fprintf(stderr, "Error: %s\n", msg && *msg ? msg : err && *err ? err : "free key refused");
        if (buy && *buy) fprintf(stderr, "Buy credit: %s\n", buy);
        free(msg);
        free(err);
        free(buy);
        free(response.data);
        return 1;
    }
    if (http_code < 200 || http_code >= 300) {
        print_http_error_ex(http_code, r, mint_retry_after);
        free(response.data);
        return 4;
    }

    char *pk = extract_json_string(r, "public_key");
    char *sk = extract_json_string(r, "secret_key");
    char *rk = extract_json_string(r, "recovery_key");
    // The response body carries the secret: wipe it now that it is parsed.
    secure_free(response.data);

    int rc = 0;
    if (!valid_key_token(pk, "unsb-pk-") || !valid_key_token(sk, "unsb-sk-")) {
        fprintf(stderr, "Error: API returned no usable key pair\n");
        if (rk && *rk) fprintf(stderr, "Recovery Key: %s\n", rk);
        rc = 4;
        goto out;
    }

    char *csv = get_accounts_csv_path();
    int saved = csv && accounts_csv_prepend(csv, pk, sk);

    printf("\033[32mFree key created\033[0m\n");
    printf("Public Key: %s\n", pk);
    if (rk && *rk) {
        printf("Recovery Key: %s\n", rk);
        printf("  \033[33mSave this recovery key now: it is shown once and rotates a lost secret.\033[0m\n");
    }
    if (saved) {
        printf("Saved as row 0 of %s (secret stored there, not shown).\n", csv);
        const char *env_pk = getenv("UNSANDBOX_PUBLIC_KEY");
        const char *env_acct = getenv("UNSANDBOX_ACCOUNT");
        if (env_pk && *env_pk)
            printf("Note: UNSANDBOX_PUBLIC_KEY is set and takes priority over accounts.csv; unset it to use this key.\n");
        else if (env_acct && *env_acct && strcmp(env_acct, "0") != 0)
            printf("Note: UNSANDBOX_ACCOUNT=%s selects another row; unset it to use this key.\n", env_acct);
        printf("Next: un -s python 'print(42)'\n");
    } else {
        fprintf(stderr, "Error: could not write %s; the secret was not saved.\n", csv ? csv : "~/.unsandbox/accounts.csv");
        fprintf(stderr, "  Use the recovery key above to rotate a new secret (POST %s/keys/recover).\n", API_BASE);
        rc = 1;
    }
    free(csv);

out:
    free(pk);
    secure_free(sk);
    free(rk);
    return rc;
}

// Unauthenticated JSON request to an absolute portal URL. body NULL = GET.
// Returns the HTTP status (0 on transport failure, error printed); *out gets
// the response body (caller frees).
// retry_after (nullable): set to the Retry-After header seconds, or -1 if absent.
static long portal_json_request(const char *url, const char *body, char **out, long *retry_after) {
    *out = NULL;
    if (retry_after) *retry_after = -1;
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 0;
    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 0;
    }
    struct curl_slist *headers = NULL;
    if (body) headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = curl_slist_append(headers, "Accept: application/json");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    if (body) {
        curl_easy_setopt(curl, CURLOPT_POST, 1L);
        curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
    }
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 60L);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    long portal_retry_after = -1;
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, &portal_retry_after);

    CURLcode res = curl_easy_perform(curl);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 0;
    }
    if (retry_after) *retry_after = portal_retry_after;
    *out = response.data;
    return http_code;
}

// Coins POST /api/invoices accepts, with each one's minimum in USD.
static const struct { const char *coin; int min_usd; } key_buy_coins[] = {
    {"CARD", 20}, {"BTC", 20}, {"LTC", 10}, {"XMR", 10}, {"DOGE", 10}, {NULL, 0}
};

// Uppercase coin into out (cap bytes); its minimum in USD, or 0 when unknown.
static int key_buy_coin_min(const char *coin, char *out, size_t cap) {
    if (!coin || !*coin || strlen(coin) >= cap) return 0;
    size_t i = 0;
    for (; coin[i]; i++) out[i] = (char)toupper((unsigned char)coin[i]);
    out[i] = '\0';
    for (int k = 0; key_buy_coins[k].coin; k++)
        if (strcmp(out, key_buy_coins[k].coin) == 0) return key_buy_coins[k].min_usd;
    return 0;
}

// Positive whole USD amount (digits only, at most 1,000,000); 0 when invalid.
static int key_buy_parse_amount(const char *s) {
    if (!s || !*s) return 0;
    long v = 0;
    for (const char *p = s; *p; p++) {
        if (*p < '0' || *p > '9') return 0;
        v = v * 10 + (*p - '0');
        if (v > 1000000) return 0;
    }
    return (int)v;
}

// Invoice field as display text: top level first, else anywhere in the body.
static char* invoice_field(const char *json, const char *key) {
    char *v = json_top_text(json, key);
    if (!v) v = extract_json_string(json, key);
    return v;
}

static char* invoice_status_url(const char *status_url);

static void print_invoice_line(const char *json, const char *label, const char *key, const char *alt) {
    char *v = invoice_field(json, key);
    if (!v && alt) v = invoice_field(json, alt);
    if (v && *v && strcmp(key, "status_url") == 0) {
        char *abs = invoice_status_url(v);
        if (abs) { free(v); v = abs; }
    }
    if (v && *v) printf("%s: %s\n", label, v);
    free(v);
}

// Parse the origin (scheme, lowercased host, effective port) of an absolute
// http(s) URL. Rejects userinfo ('@'), empty hosts, bad ports and overlong
// hosts. Returns 1 on success, 0 otherwise.
static int un_url_origin(const char *url, int *is_https, char *host, size_t host_cap, long *port) {
    if (!url || !host || host_cap < 2) return 0;
    const char *a;
    int https;
    if (strncasecmp(url, "https://", 8) == 0) { https = 1; a = url + 8; }
    else if (strncasecmp(url, "http://", 7) == 0) { https = 0; a = url + 7; }
    else return 0;
    size_t alen = strcspn(a, "/?#\\");
    if (alen == 0) return 0;
    if (memchr(a, '@', alen)) return 0;
    const char *aend = a + alen;
    const char *hend;
    const char *pstart = NULL;
    if (*a == '[') {
        const char *rb = memchr(a, ']', alen);
        if (!rb) return 0;
        hend = rb + 1;
        if (hend < aend) {
            if (*hend != ':') return 0;
            pstart = hend + 1;
        }
    } else {
        const char *colon = memchr(a, ':', alen);
        hend = colon ? colon : aend;
        if (colon) pstart = colon + 1;
    }
    size_t hlen = (size_t)(hend - a);
    if (hlen == 0 || hlen >= host_cap) return 0;
    for (size_t i = 0; i < hlen; i++) host[i] = (char)tolower((unsigned char)a[i]);
    host[hlen] = '\0';
    long pv = https ? 443 : 80;
    if (pstart && pstart < aend) {
        pv = 0;
        for (const char *q = pstart; q < aend; q++) {
            if (*q < '0' || *q > '9') return 0;
            pv = pv * 10 + (*q - '0');
            if (pv > 65535) return 0;
        }
        if (pv == 0) return 0;
    }
    if (is_https) *is_https = https;
    if (port) *port = pv;
    return 1;
}

// Absolute status URL relative to portal: portal-relative paths ("/x") get
// portal prepended; protocol-relative ("//host") and backslash tricks are
// rejected; absolute http(s) URLs must share portal's exact scheme+host+port
// origin so a server-supplied status_url cannot steer signed polling to
// another host. Caller frees; NULL when rejected.
char* un_invoice_status_url_for(const char *portal, const char *status_url) {
    if (!portal || !status_url || !*status_url) return NULL;
    for (const unsigned char *p = (const unsigned char *)status_url; *p; p++)
        if (*p <= 0x20 || *p == 0x7F || *p == '\\') return NULL;
    if (status_url[0] == '/') {
        if (status_url[1] == '/') return NULL;
        size_t n = strlen(portal) + strlen(status_url) + 1;
        char *u = malloc(n);
        if (u) snprintf(u, n, "%s%s", portal, status_url);
        return u;
    }
    char shost[256], phost[256];
    int shttps = 0, phttps = 0;
    long sport = 0, pport = 0;
    if (!un_url_origin(status_url, &shttps, shost, sizeof(shost), &sport)) return NULL;
    if (!un_url_origin(portal, &phttps, phost, sizeof(phost), &pport)) return NULL;
    if (shttps != phttps || sport != pport || strcmp(shost, phost) != 0) return NULL;
    return strdup(status_url);
}

static char* invoice_status_url(const char *status_url) {
    return un_invoice_status_url_for(PORTAL_BASE, status_url);
}

// Poll GET status_url every interval seconds (up to 30 min), printing each
// status change. 0 on completed, 1 on expired/failed/timeout.
static int key_buy_poll(const char *status_url, int interval, int json_output) {
    char *url = invoice_status_url(status_url);
    if (!url) {
        fprintf(stderr, "Error: invoice has no usable status_url to poll\n");
        return 1;
    }
    if (interval < 1) interval = 15;
    if (interval > 300) interval = 300;
    time_t deadline = time(NULL) + 30 * 60;
    char last[64] = "";
    int rc = 1;
    int timed_out = 1;
    FILE *tty = json_output ? stderr : stdout;

    fprintf(tty, "Polling %s every %ds (up to 30 min)...\n", url, interval);
    fflush(tty);
    for (;;) {
        char *resp = NULL;
        long poll_retry_after = -1;
        long code = portal_json_request(url, NULL, &resp, &poll_retry_after);
        if (code >= 200 && code < 300 && resp) {
            char *status = invoice_field(resp, "status");
            if (status && strcmp(status, last) != 0) {
                fprintf(tty, "%s%s\n", last[0] ? "  -> " : "Status: ", status);
                fflush(tty);
                snprintf(last, sizeof(last), "%s", status);
            }
            int done = 0;
            if (status && strcmp(status, "completed") == 0) { rc = 0; done = 1; }
            else if (status && (strcmp(status, "expired") == 0 || strcmp(status, "failed") == 0)) done = 1;
            if (done) {
                timed_out = 0;
                if (json_output) printf("%s\n", resp);
                else if (rc == 0) printf("\033[32mPayment completed\033[0m: credit added. Check with: un key\n");
                else fprintf(stderr, "Error: invoice %s\n", status);
                free(status);
                free(resp);
                break;
            }
            free(status);
        } else if (code == 404 || code == 410) {
            print_http_error_ex(code, resp, poll_retry_after);
            free(resp);
            timed_out = 0;
            break;
        } else if (code != 0) {
            // 429 / 5xx and friends: transient, keep polling until the deadline.
            fprintf(stderr, "Status check returned HTTP %ld, retrying...\n", code);
        }
        free(resp);
        if (time(NULL) + interval > deadline) break;
        sleep((unsigned)interval);
    }
    if (timed_out) fprintf(stderr, "Error: invoice not completed after 30 minutes; check %s\n", url);
    free(url);
    return rc;
}

// un key --buy <amount_usd> [--coin CARD|LTC|XMR|DOGE|BTC] [--poll] [--json]:
// POST <portal>/api/invoices (no auth: the public key only names whose credit
// to fund). Never touches the secret key.
__attribute__((unused))
static int key_buy_credit(const char *amount_arg, const char *coin_arg, const char *public_key,
                          int poll, int json_output) {
    char coin[8];
    int min_usd = key_buy_coin_min(coin_arg ? coin_arg : "CARD", coin, sizeof(coin));
    if (!min_usd) {
        fprintf(stderr, "Error: --coin must be one of CARD, LTC, XMR, DOGE, BTC (got '%s')\n",
                coin_arg ? coin_arg : "");
        return 1;
    }
    int amount = key_buy_parse_amount(amount_arg);
    if (amount <= 0) {
        fprintf(stderr, "Error: --buy needs a positive whole USD amount (got '%s')\n",
                amount_arg ? amount_arg : "");
        return 1;
    }
    if (amount < min_usd) {
        fprintf(stderr, "Error: minimum purchase with %s is $%d (got $%d)\n", coin, min_usd, amount);
        return 1;
    }
    int has_pk = public_key && *public_key;
    if (strcmp(coin, "CARD") == 0 && !has_pk) {
        fprintf(stderr, "Error: --coin CARD needs a public key to credit.\n");
        fprintf(stderr, "  Run 'un key --free' first to mint a key, then 'un key --buy 20 --coin CARD'\n");
        return 1;
    }

    JsonBuilder jb;
    jb_init(&jb);
    int first = 1;
    jb_append_char(&jb, '{');
    jb_append_kv_int(&jb, &first, "amount_usd", amount);
    jb_append_kv_str(&jb, &first, "payment_method", coin);
    if (has_pk) jb_append_kv_str(&jb, &first, "public_key", public_key);
    jb_append_char(&jb, '}');
    char *body = jb_finish(&jb);
    if (!body) {
        fprintf(stderr, "Error: Out of memory\n");
        return 1;
    }

    char url[600];
    snprintf(url, sizeof(url), "%s/api/invoices", PORTAL_BASE);
    char *resp = NULL;
    long buy_retry_after = -1;
    long code = portal_json_request(url, body, &resp, &buy_retry_after);
    free(body);
    if (code == 0) return 1;
    const char *r = resp ? resp : "";

    if (code < 200 || code >= 300) {
        if (json_output && *r) printf("%s\n", r);
        print_http_error_ex(code, r, buy_retry_after);
        free(resp);
        return 1;
    }

    if (json_output && !poll) {
        printf("%s\n", r);
        free(resp);
        return 0;
    }
    if (!json_output) {
        print_invoice_line(r, "Invoice", "invoice_id", "id");
        if (strcmp(coin, "CARD") == 0) {
            print_invoice_line(r, "Checkout URL", "checkout_url", NULL);
            print_invoice_line(r, "Handoff", "handoff_message", NULL);
            print_invoice_line(r, "Status URL", "status_url", NULL);
        } else {
            char *amt = invoice_field(r, "amount_crypto");
            if (amt && *amt) printf("Send: %s %s\n", amt, coin);
            free(amt);
            print_invoice_line(r, "Address", "payment_address", NULL);
            print_invoice_line(r, "URI", "payment_uri", NULL);
            print_invoice_line(r, "Status URL", "status_url", NULL);
            print_invoice_line(r, "Page", "payment_page_url", NULL);
        }
    } else {
        // --json --poll: our invoice now, final status JSON when polling ends.
        printf("%s\n", r);
    }
    fflush(stdout);

    int rc = 0;
    if (poll) {
        long long iv = 15;
        if (!json_number_field(r, "poll_interval_seconds", &iv) || iv <= 0) iv = 15;
        char *status_url = invoice_field(r, "status_url");
        rc = key_buy_poll(status_url, (int)(iv > 300 ? 300 : iv), json_output);
        free(status_url);
    }
    free(resp);
    return rc;
}

// POST /keys/self/rotate-secret with body {} (fresh signature each call).
// Returns HTTP status (0 on transport failure); *body receives the response (caller frees).
static long rotate_secret_post(const UnsandboxCredentials *creds, const char *otp,
                               const char *challenge, char **body, long *retry_after) {
    const char *path = "/keys/self/rotate-secret";
    *body = NULL;
    if (retry_after) *retry_after = -1;
    // OTP / challenge land in X-Sudo-* header lines: refuse CR/LF/control bytes.
    if (otp && (!http_header_value_ok(otp) || (challenge && !http_header_value_ok(challenge)))) {
        fprintf(stderr, "Error: OTP or challenge id contains invalid control characters\n");
        return 0;
    }
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 0;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 0;
    }

    char url[600];
    snprintf(url, sizeof(url), "%s%s", API_BASE, path);

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "{}");
    if (hmac_headers_failed(headers, creds)) {
        // Never send the rotation unsigned.
        curl_easy_cleanup(curl);
        free(response.data);
        return 0;
    }
    char otp_header[256], ch_header[512];
    if (otp) {
        int on = snprintf(otp_header, sizeof(otp_header), "X-Sudo-OTP: %s", otp);
        int cn = snprintf(ch_header, sizeof(ch_header), "X-Sudo-Challenge: %s", challenge ? challenge : "");
        if (on < 0 || (size_t)on >= sizeof(otp_header) ||
            cn < 0 || (size_t)cn >= sizeof(ch_header)) {
            fprintf(stderr, "Error: OTP or challenge id too long\n");
            curl_slist_free_all(headers);
            curl_easy_cleanup(curl);
            free(response.data);
            return 0;
        }
        headers = curl_slist_append(headers, otp_header);
        headers = curl_slist_append(headers, ch_header);
    }

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "{}");
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 120L);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    long rotate_retry_after = -1;
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, &rotate_retry_after);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 0;
    }
    if (retry_after) *retry_after = rotate_retry_after;
    *body = response.data;
    return http_code;
}

// Map a non-200 rotation answer to the spec's message and exit code.
static int rotate_secret_fail(long http_code, const char *body, long retry_after) {
    if (http_code == 0) return 4;
    char *error = body ? extract_json_string(body, "error") : NULL;
    char *message = body ? extract_json_string(body, "message") : NULL;
    int ret;
    if (http_code == 403 && error && strcmp(error, "email_required") == 0) {
        fprintf(stderr, "Error: this key has no email; add one or use POST /keys/recover\n");
        ret = 3;
    } else if (http_code == 401) {
        fprintf(stderr, "Error: authentication failed\n");
        ret = 3;
    } else if (is_credit_or_rate_status(http_code, body)) {
        print_http_error_ex(http_code, body, retry_after);
        ret = 4;
    } else {
        if (message && *message) fprintf(stderr, "Error: %s\n", message);
        else if (error && *error) fprintf(stderr, "Error: %s\n", error);
        else fprintf(stderr, "Error: HTTP %ld\n", http_code);
        ret = 4;
    }
    free(error);
    free(message);
    return ret;
}

// Strip leading and trailing whitespace in place.
static void trim_ws_inplace(char *s) {
    if (!s) return;
    char *start = s;
    while (*start == ' ' || *start == '\t' || *start == '\r' || *start == '\n') start++;
    size_t len = strlen(start);
    while (len > 0 && (start[len - 1] == ' ' || start[len - 1] == '\t' ||
                       start[len - 1] == '\r' || start[len - 1] == '\n')) len--;
    if (start != s) memmove(s, start, len);
    s[len] = '\0';
}

// un key --rotate [--otp CODE]
__attribute__((unused))
static int rotate_api_key_secret(const UnsandboxCredentials *creds, const char *otp_arg,
                                 const char *cli_pk, const char *cli_sk, int account_index) {
    const char *home = un_home_dir();
    if (!home) home = ".";

    unsigned char digest[32];
    sha256_raw((const unsigned char *)creds->public_key, strlen(creds->public_key), digest);
    char dir[1024], challenge_file[1200];
    snprintf(dir, sizeof(dir), "%s/.unsandbox", home);
    int off = snprintf(challenge_file, sizeof(challenge_file), "%s/rotate-", dir);
    for (int i = 0; i < 8; i++) off += snprintf(challenge_file + off, sizeof(challenge_file) - off, "%02x", digest[i]);
    snprintf(challenge_file + off, sizeof(challenge_file) - off, ".challenge");

    char *body = NULL;
    long code;
    long rotate_ra = -1;
    char otp_buf[256];

    if (otp_arg) {
        char challenge[512] = {0};
        FILE *cf = fopen_read_nofollow(challenge_file);  // refuse a symlinked challenge
        if (!cf && errno == ELOOP) {
            fprintf(stderr, "Error: refusing to follow symlink at %s\n", challenge_file);
            return 1;
        }
        if (!cf || !fgets(challenge, sizeof(challenge), cf)) {
            if (cf) fclose(cf);
            fprintf(stderr, "Error: no rotation in progress; run: un key --rotate\n");
            return 2;
        }
        fclose(cf);
        trim_ws_inplace(challenge);
        snprintf(otp_buf, sizeof(otp_buf), "%s", otp_arg);
        trim_ws_inplace(otp_buf);
        code = rotate_secret_post(creds, otp_buf, challenge, &body, &rotate_ra);
        // Keep the challenge on 0 (transport), 400/401/403/429/5xx so the user
        // can retry; only drop it on success or when it is gone (404/410).
        if ((code >= 200 && code < 300) || code == 404 || code == 410) unlink(challenge_file);
    } else {
        code = rotate_secret_post(creds, NULL, NULL, &body, &rotate_ra);
        if (code == 428) {
            char *challenge = body ? extract_json_string(body, "challenge_id") : NULL;
            free(body);
            body = NULL;
            if (!challenge) challenge = strdup("");
            if (isatty(STDIN_FILENO)) {
                fprintf(stderr, "One-time code emailed to the key owner.\n");
                fprintf(stderr, "Code: ");
                fflush(stderr);
                if (!fgets(otp_buf, sizeof(otp_buf), stdin)) otp_buf[0] = '\0';
                trim_ws_inplace(otp_buf);
                if (!otp_buf[0]) {
                    fprintf(stderr, "Error: cancelled\n");
                    free(challenge);
                    return 1;
                }
                code = rotate_secret_post(creds, otp_buf, challenge, &body, &rotate_ra);
                free(challenge);
            } else {
                mkdir(dir, 0700);
                // Atomic, symlink-safe 0600 write (refuses a symlink, even a dangling one)
                int ok = (write_file_atomic_safe(challenge_file, challenge, strlen(challenge), 0600) == 0);
                if (!ok && errno == ELOOP) {
                    fprintf(stderr, "Error: refusing to follow symlink at %s\n", challenge_file);
                    free(challenge);
                    return 1;
                }
                free(challenge);
                if (!ok) {
                    fprintf(stderr, "Error: cannot save challenge to %s\n", challenge_file);
                    return 1;
                }
                printf("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n");
                return 0;
            }
        }
    }

    if (code != 200) {
        int ret = rotate_secret_fail(code, body, rotate_ra);
        secure_free(body);
        return ret;
    }
    char *new_secret = body ? extract_json_string(body, "secret") : NULL;
    secure_free(body);  // held the new secret
    if (!new_secret || !*new_secret) {
        fprintf(stderr, "Error: API returned no secret\n");
        secure_free(new_secret);
        return 4;
    }

    char *csv_path = credentials_csv_path(cli_pk, cli_sk, account_index);
    if (csv_path && rewrite_accounts_csv(csv_path, creds->public_key, new_secret)) {
        printf("Secret rotated. Updated %s (public key %s).\n", csv_path, creds->public_key);
    } else {
        printf("New secret (shown once, store it now): %s\n", new_secret);
        printf("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n");
    }
    free(csv_path);
    secure_free(new_secret);
    return 0;
}

// ============================================================================
// Key Validation Support
// ============================================================================

// "Free allowance: <used>/<limit> min today, <jobs>[/<limit>] jobs today"
// from a free_allowance object; empty when it carries nothing we know.
static void format_free_allowance(const char *fa, char *buf, size_t cap) {
    static const char *min_used_keys[] = {"minutes_used", "minutes_used_today", NULL};
    static const char *min_limit_keys[] = {"minutes_limit", "daily_minutes", "daily_limit",
                                           "minutes_per_day", "compute_minutes_per_day", NULL};
    static const char *jobs_keys[] = {"jobs_today", "jobs_used", NULL};
    static const char *jobs_limit_keys[] = {"jobs_per_day", "jobs_limit", "daily_jobs", NULL};
    char *v[4] = {NULL, NULL, NULL, NULL};
    const char **sets[4] = {min_used_keys, min_limit_keys, jobs_keys, jobs_limit_keys};
    for (int i = 0; i < 4; i++)
        for (const char **k = sets[i]; *k && !v[i]; k++) v[i] = json_top_text(fa, *k);

    char sec_used_buf[32] = "", sec_limit_buf[32] = "";
    if (!v[0]) {
        char *su = json_top_text(fa, "slot_seconds_used_today");
        if (su) {
            long secs = strtol(su, NULL, 10);
            snprintf(sec_used_buf, sizeof(sec_used_buf), "%ld", secs / 60);
            free(su);
        }
    }
    if (!v[1]) {
        char *sl = json_top_text(fa, "slot_seconds_per_day");
        if (sl) {
            long secs = strtol(sl, NULL, 10);
            snprintf(sec_limit_buf, sizeof(sec_limit_buf), "%ld", secs / 60);
            free(sl);
        }
    }
    const char *used_m = v[0] ? v[0] : (sec_used_buf[0] ? sec_used_buf : NULL);
    const char *limit_m = v[1] ? v[1] : (sec_limit_buf[0] ? sec_limit_buf : NULL);

    buf[0] = '\0';
    size_t off = 0;
    if (used_m || limit_m)
        off += (size_t)snprintf(buf + off, cap - off, "%s/%s min today",
                                used_m ? used_m : "0", limit_m ? limit_m : "N/A");
    if (v[2] && off < cap)
        snprintf(buf + off, cap - off, "%s%s%s%s jobs today", off ? ", " : "",
                 v[2], v[3] ? "/" : "", v[3] ? v[3] : "");
    for (int i = 0; i < 4; i++) free(v[i]);
}

// "execute, sessions, services, ..." from a features object: every key whose
// value is true (or a non-zero number), in order; "execute only" when that is
// all; "none" when nothing is enabled.
static void format_features(const char *features, char *buf, size_t cap) {
    buf[0] = '\0';
    size_t off = 0;
    int count = 0, only_execute = 1;
    const char *p = json_skip_ws(features);
    if (!p || *p != '{') return;
    p = json_skip_ws(p + 1);
    while (*p == '"') {
        const char *ks = p + 1;
        const char *ke = scan_json_string_end(ks);
        if (!*ke) break;
        p = json_skip_ws(ke + 1);
        if (*p != ':') break;
        const char *v = json_skip_ws(p + 1);
        const char *ve = json_skip_value(v);
        int on = strncmp(v, "true", 4) == 0 ||
                 ((*v >= '1' && *v <= '9') || (*v == '-' && v[1] >= '1' && v[1] <= '9'));
        if (on && off + 2 < cap) {
            int klen = (int)(ke - ks);
            off += (size_t)snprintf(buf + off, cap - off, "%s%.*s", count ? ", " : "", klen, ks);
            if (off >= cap) off = cap - 1;
            if (klen != 7 || strncmp(ks, "execute", 7) != 0) only_execute = 0;
            count++;
        }
        p = json_skip_ws(ve);
        if (*p != ',') break;
        p = json_skip_ws(p + 1);
    }
    if (count == 0) snprintf(buf, cap, "none");
    else if (count == 1 && only_execute) snprintf(buf, cap, "execute only");
}

// GET /keys/self (HMAC-signed). Body on 200, NULL on any failure: callers
// then keep what POST /keys/validate already gave them.
static char* fetch_key_self(const UnsandboxCredentials *creds) {
    char *resp = NULL;
    long code = api_signed_json(creds, "GET", "/keys/self", NULL, &resp);
    if (code != 200 || !resp || json_skip_ws(resp)[0] != '{') {
        free(resp);
        return NULL;
    }
    return resp;
}

static int validate_api_key(const UnsandboxCredentials *creds) {
    if (!creds || !creds->public_key || !creds->secret_key) {
        fprintf(stderr, "Error: Both public and secret keys required for validation\n");
        return 1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return 1;

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        return 1;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/keys/validate", API_BASE);

    // Use HMAC authentication with empty body
    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/keys/validate", "");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    long validate_retry_after = -1;
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, &validate_retry_after);

    CURLcode res = un_signed_perform(curl, headers, creds);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: %s\n", curl_easy_strerror(res));
        free(response.data);
        return 1;
    }

    // Response handling per CLI_SPEC.md "`un key` output". The payload carries no
    // public key: we print the one we signed with.
    const char *pk = creds->public_key;
    const char *body = response.data ? response.data : "";
    char *state = NULL;   // malloc'd
    char *reason = NULL;  // malloc'd

    if (http_code >= 200 && http_code < 300) {
        state = extract_json_string(body, "status");
        if (!state) {
            // No status: fall back on "valid": true
            int valid = 0;
            const char *v = strstr(body, "\"valid\"");
            if (v) {
                v += 7;
                while (*v == ' ' || *v == '\t' || *v == '\n' || *v == '\r') v++;
                if (*v == ':') {
                    v++;
                    while (*v == ' ' || *v == '\t' || *v == '\n' || *v == '\r') v++;
                    valid = (strncmp(v, "true", 4) == 0);
                }
            }
            state = strdup(valid ? "active" : "invalid");
        }
        size_t rl = strlen(state) + 8;
        reason = malloc(rl);
        if (reason) snprintf(reason, rl, "status %s", state);
    } else if (http_code == 401) {
        reason = extract_json_string(body, "error");
        char *msg = extract_json_string(body, "message");
        if (!reason && msg) {
            reason = msg;
            msg = NULL;
        }
        if (!reason) reason = strdup("unauthorized");
        if ((reason && ci_strstr(reason, "expired") != NULL) ||
            (msg && ci_strstr(msg, "expired") != NULL))
            state = strdup("expired");
        else if ((reason && ci_strstr(reason, "suspended") != NULL) ||
                 (msg && ci_strstr(msg, "suspended") != NULL))
            state = strdup("suspended");
        else
            state = strdup("invalid");
        free(msg);
    } else {
        print_http_error_ex(http_code, body, validate_retry_after);
        free(response.data);
        return 4;
    }

    if (!state || strcmp(state, "active") != 0) {
        int rc = 3;
        if (state && strcmp(state, "expired") == 0) {
            printf("\033[31mExpired\033[0m\n");
            printf("Public Key: %s\n", pk);
            char *buy_url = build_key_buy_credit_url(PORTAL_BASE, pk);
            if (buy_url) {
                printf("\033[33mTo buy credit:\033[0m Visit %s\n", buy_url);
                free(buy_url);
            } else {
                printf("\033[33mTo buy credit:\033[0m Visit %s/buy-credit?key=%s\n", PORTAL_BASE, pk);
            }
        } else if (state && strcmp(state, "suspended") == 0) {
            printf("\033[31mSuspended\033[0m\n");
            printf("Public Key: %s\n", pk);
        } else {
            printf("\033[31mInvalid\033[0m\n");
            printf("Public Key: %s\n", pk);
            printf("Reason: %s\n", reason ? reason : "unknown");
        }
        free(state);
        free(reason);
        free(response.data);
        return rc;
    }
    free(reason);

    // Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
    // (-1 free, 0 demo, other credit). Tier itself is never printed.
    char billing[32] = "N/A";
    char *b = extract_json_string(body, "billing");
    long long t;
    if (b && *b) snprintf(billing, sizeof(billing), "%s", b);
    else if (json_number_field(body, "tier", &t))
        snprintf(billing, sizeof(billing), "%s", t == -1 ? "free" : t == 0 ? "demo" : "credit");
    free(b);

    char concurrency[32] = "N/A";
    long long c;
    if (json_number_field(body, "concurrency", &c)) snprintf(concurrency, sizeof(concurrency), "%lld", c);

    char *credit_usd = NULL;
    if (strcmp(billing, "credit") == 0) {
        credit_usd = extract_json_string(body, "credit_balance_usd");
        if (!credit_usd) credit_usd = extract_json_string(body, "balance");
        if (!credit_usd) credit_usd = extract_json_number_str(body, "balance");
    }

    // Free keys: today's allowance. Credit keys whose validate answer lacked a
    // balance: the balance. Plus concurrency_max, features, paid and
    // credit_balance_micros. /keys/validate answers first; GET /keys/self
    // fills the rest, and if that call fails we print what we have.
    char allowance[128] = "";
    int is_free = strcmp(billing, "free") == 0;
    int need_balance = strcmp(billing, "credit") == 0 && !credit_usd;
    if (is_free) {
        char *fa = json_top_raw(body, "free_allowance");
        if (fa) format_free_allowance(fa, allowance, sizeof(allowance));
        free(fa);
    }
    long long conc_max = 0, micros = 0;
    int has_conc_max = json_number_field(body, "concurrency_max", &conc_max);
    int has_micros = json_number_field(body, "credit_balance_micros", &micros);
    int paid = extract_json_bool(body, "paid");
    char features[256] = "";
    char *feat = json_top_raw(body, "features");
    if (feat && *feat == '{') format_features(feat, features, sizeof(features));
    free(feat);

    char *self = fetch_key_self(creds);
    if (self) {
        if (need_balance) credit_usd = json_top_text(self, "credit_balance_usd");
        if (is_free && !allowance[0]) {
            char *fa = json_top_raw(self, "free_allowance");
            if (fa) format_free_allowance(fa, allowance, sizeof(allowance));
            free(fa);
        }
        if (!has_conc_max) has_conc_max = json_number_field(self, "concurrency_max", &conc_max);
        if (!has_micros) has_micros = json_number_field(self, "credit_balance_micros", &micros);
        if (paid < 0) paid = extract_json_bool(self, "paid");
        if (!features[0]) {
            feat = json_top_raw(self, "features");
            if (feat && *feat == '{') format_features(feat, features, sizeof(features));
            free(feat);
        }
        free(self);
    }
    int show_upgrade = paid == 0 || is_free;
    int low_balance = !show_upgrade && has_micros && micros < 2000000;

    char expires[32] = "N/A", remaining[64] = "N/A";
    long long vt = extract_json_number(body, "valid_through");
    if (vt >= 0) {
        time_t secs = (time_t)(vt / 1000);
        struct tm tmv;
        if (gmtime_r(&secs, &tmv))
            strftime(expires, sizeof(expires), "%Y-%m-%dT%H:%M:%SZ", &tmv);
        long long left = (long long)secs - (long long)time(NULL);
        if (left <= 0)
            snprintf(remaining, sizeof(remaining), "expired");
        else
            snprintf(remaining, sizeof(remaining), "%lldd %lldh %lldm",
                     left / 86400, left % 86400 / 3600, left % 3600 / 60);
    }

    printf("\033[32mValid\033[0m\n");
    printf("Public Key: %s\n", pk);
    printf("Billing: %s\n", billing);
    printf("Concurrency: %s\n", concurrency);
    if (has_conc_max) printf("Concurrency max: %lld\n", conc_max);
    if (credit_usd) printf("Credit: $%s\n", credit_usd);
    if (allowance[0]) printf("Free allowance: %s\n", allowance);
    if (features[0]) printf("Features: %s\n", features);
    printf("Status: %s\n", state);
    printf("Expires: %s\n", expires);
    printf("Time Remaining: %s\n", remaining);
    if (show_upgrade) {
        char *buy_url = build_key_buy_credit_url(PORTAL_BASE, pk);
        if (buy_url) printf("Upgrade: un key --buy 20 --coin CARD  (or %s)\n", buy_url);
        else printf("Upgrade: un key --buy 20 --coin CARD  (or %s/buy-credit)\n", PORTAL_BASE);
        free(buy_url);
    } else if (low_balance) {
        printf("Low balance: un key --buy 20 --coin CARD\n");
    }

    free(credit_usd);
    free(state);
    free(response.data);
    return 0;
}

// ============================================================================
// End Key Validation Support
// ============================================================================

void print_usage(const char *prog) {
    fprintf(stderr, "Usage: %s [options] <source_file>\n", prog);
    fprintf(stderr, "       %s session [options]\n", prog);
    fprintf(stderr, "       %s service [options]\n", prog);
    fprintf(stderr, "       %s snapshot [options]\n", prog);
    fprintf(stderr, "       %s image [options]\n", prog);
    fprintf(stderr, "       %s languages [--json]\n", prog);
    fprintf(stderr, "       %s jobs [options]\n", prog);
    fprintf(stderr, "       %s paas <command> [options]\n", prog);
    fprintf(stderr, "       %s key [--free [--email ADDR] | --buy-credit | --rotate]\n", prog);
    fprintf(stderr, "       %s key --buy AMOUNT_USD [--coin CARD|LTC|XMR|DOGE|BTC] [--poll] [--json]\n\n", prog);
    fprintf(stderr, "Commands:\n");
    fprintf(stderr, "  (default)        Execute source file in sandbox\n");
    fprintf(stderr, "  session          Open interactive shell/REPL session\n");
    fprintf(stderr, "  service          Manage persistent services\n");
    fprintf(stderr, "  snapshot         Manage container snapshots\n");
    fprintf(stderr, "  image            Manage images (publish, spawn, clone)\n");
    fprintf(stderr, "  languages        List available languages (--json for JSON output)\n");
    fprintf(stderr, "  jobs             List, inspect, or cancel async jobs\n");
    fprintf(stderr, "  paas             PaaS platform management (logs, etc.)\n");
    fprintf(stderr, "  key              Check API key validity, billing and balance (--free mints a key)\n");
    fprintf(stderr, "\nOptions:\n");
    fprintf(stderr, "  -s, --shell LANG Specify language (default: bash if arg is not a file)\n");
    fprintf(stderr, "  -e KEY=VALUE     Set environment variable (can use multiple times)\n");
    fprintf(stderr, "  -f FILE          Add input file to /tmp/ (can use multiple times)\n");
    fprintf(stderr, "  -F FILE          Add input file with path preserved (can use multiple times)\n");
    fprintf(stderr, "  -a               Return and save artifacts (compiled binaries)\n");
    fprintf(stderr, "  -o DIR           Output directory for artifacts (default: current dir)\n");
    fprintf(stderr, "  -p KEY           Public key (or set UNSANDBOX_PUBLIC_KEY env var)\n");
    fprintf(stderr, "  -k KEY           Secret key (or set UNSANDBOX_SECRET_KEY env var)\n");
    fprintf(stderr, "  -n MODE          Network mode: zerotrust (default) or semitrusted\n");
    fprintf(stderr, "  --os OS          Target OS: linux (default) or freebsd (execute, session, service)\n");
    fprintf(stderr, "  -v N, --vcpu N   vCPU count 1-8, each vCPU gets 2GB RAM. Default: 1\n");
    fprintf(stderr, "  -y               Skip confirmation for large uploads (>1GB)\n");
    fprintf(stderr, "  -h               Show this help\n");
    fprintf(stderr, "  -V, --version    Show version and exit\n");
    fprintf(stderr, "\nSession options:\n");
    fprintf(stderr, "  -s, --shell SHELL  Shell/REPL to use (default: bash)\n");
    fprintf(stderr, "  -l, --list         List active sessions\n");
    fprintf(stderr, "  --attach ID        Reconnect to existing session (ID or container name)\n");
    fprintf(stderr, "  --kill ID          Terminate a session (ID or container name)\n");
    fprintf(stderr, "  --audit            Record session for auditing\n");
    fprintf(stderr, "  --tmux             Enable session persistence with tmux (allows reconnect)\n");
    fprintf(stderr, "  --screen           Enable session persistence with screen (allows reconnect)\n");
    fprintf(stderr, "  --snapshot ID      Create snapshot of session (paid tiers only)\n");
    fprintf(stderr, "  --restore SNAPSHOT Restore session from snapshot\n");
    fprintf(stderr, "  --snapshot-name N  Name for the snapshot\n");
    fprintf(stderr, "  --hot              Take snapshot without freezing (live snapshot)\n");
    fprintf(stderr, "\nService options:\n");
    fprintf(stderr, "  --name NAME        Service name (creates new service)\n");
    fprintf(stderr, "  --ports PORTS      Comma-separated ports (e.g., 80,443)\n");
    fprintf(stderr, "  --domains DOMAINS  Comma-separated custom domains (e.g., example.com,www.example.com)\n");
    fprintf(stderr, "  --type TYPE        Service type for SRV records (minecraft, mumble, teamspeak, source, tcp, udp)\n");
    fprintf(stderr, "  --golden-image IMG Use custom LXD image alias (for testing, e.g., jammy-golden-22.04)\n");
    fprintf(stderr, "  --bootstrap CMD    Bootstrap command or URI to run on startup\n");
    fprintf(stderr, "  --bootstrap-file FILE  Upload local file as bootstrap script content\n");
    fprintf(stderr, "  --unfreeze-on-demand   Enable auto-unfreeze when HTTP request arrives\n");
    fprintf(stderr, "  -e, --env KEY=VAL  Set environment variable (can repeat, stored encrypted)\n");
    fprintf(stderr, "  --env-file FILE    Load env vars from .env file (stored encrypted)\n");
    fprintf(stderr, "  -f FILE            Upload file to /tmp/ (can use multiple times)\n");
    fprintf(stderr, "  -F FILE            Upload file with path preserved (can use multiple times)\n");
    fprintf(stderr, "  -l, --list         List all services\n");
    fprintf(stderr, "  --info ID          Get service details\n");
    fprintf(stderr, "  --tail ID          Get last 9000 lines of bootstrap logs\n");
    fprintf(stderr, "  --logs ID          Get all bootstrap logs\n");
    fprintf(stderr, "  --download-logs ID FILE  Download all logs to file\n");
    fprintf(stderr, "  --freeze ID        Freeze a service\n");
    fprintf(stderr, "  --unfreeze ID      Unfreeze a service\n");
    fprintf(stderr, "  --adopt ID         Take back a service whose record was lost (container still there)\n");
    fprintf(stderr, "  --destroy ID       Destroy a service\n");
    fprintf(stderr, "  --lock ID          Lock a service to prevent deletion\n");
    fprintf(stderr, "  --unlock ID        Unlock a service to allow deletion\n");
    fprintf(stderr, "  --add-domain ID    Add custom domains to a service (requires --domains)\n");
    fprintf(stderr, "  --remove-domain ID Remove custom domains from a service (requires --domains)\n");
    fprintf(stderr, "  --set-domains ID   Replace all custom domains on a service (requires --domains)\n");
    fprintf(stderr, "  --set-unfreeze-on-demand ID true|false  Set auto-unfreeze on HTTP request\n");
    fprintf(stderr, "  --auto-unfreeze ID     Enable auto-unfreeze on HTTP request\n");
    fprintf(stderr, "  --no-auto-unfreeze ID  Disable auto-unfreeze on HTTP request\n");
    fprintf(stderr, "  --show-freeze-page ID  Enable freeze page (show payment page when frozen)\n");
    fprintf(stderr, "  --no-show-freeze-page ID  Disable freeze page (return JSON error when frozen)\n");
    fprintf(stderr, "  --resize ID        Resize service vCPU/memory (requires --vcpu)\n");
    fprintf(stderr, "  --redeploy ID      Re-run bootstrap script (optional: --bootstrap or --bootstrap-file)\n");
    fprintf(stderr, "  --execute ID CMD   Run a command in a running service (use -f to upload files first)\n");
    fprintf(stderr, "  -t, --timeout SEC  Timeout for --execute in seconds (default: 30, 0=unlimited)\n");
    fprintf(stderr, "  --dump-bootstrap ID [FILE]  Dump bootstrap script (for migrations)\n");
    fprintf(stderr, "  --dump-file FILE   Save dumped bootstrap script to FILE (with --dump-bootstrap)\n");
    fprintf(stderr, "  --snapshot ID      Create snapshot of service (paid tiers only)\n");
    fprintf(stderr, "  --restore SNAPSHOT Restore service from snapshot\n");
    fprintf(stderr, "  --snapshot-name N  Name for the snapshot\n");
    fprintf(stderr, "  --hot              Take snapshot without freezing (live snapshot)\n");
    fprintf(stderr, "  --json             Raw JSON output (for --fork and --cron*)\n");
    fprintf(stderr, "\nService fork (live copy of a running service):\n");
    fprintf(stderr, "  --fork ID          Fork service ID into a new service\n");
    fprintf(stderr, "    --name NAME        Name for the fork\n");
    fprintf(stderr, "    --ports PORTS      Comma-separated ports for the fork\n");
    fprintf(stderr, "    -v, --vcpu N       vCPU count for the fork (1-8)\n");
    fprintf(stderr, "    -n, --network MODE zerotrust or semitrusted\n");
    fprintf(stderr, "    --no-start         Create the fork without starting it\n");
    fprintf(stderr, "\nService cron (runs scheduled commands, even while frozen):\n");
    fprintf(stderr, "  --cron ID                          Show entries, next run, unattended runs, paused, recent runs\n");
    fprintf(stderr, "  --cron-set ID \"SCHEDULE\" \"COMMAND\"  Replace entries with one schedule + command\n");
    fprintf(stderr, "  --cron-sync ID                     Load entries from /etc/crontabs/root in the service\n");
    fprintf(stderr, "  --cron-clear ID                    Remove all cron entries\n");
    fprintf(stderr, "  --max-unattended N                 Runs allowed with nobody attached (--cron-set/--cron-sync)\n");
    fprintf(stderr, "\nService environment vault:\n");
    fprintf(stderr, "  env status ID      Show vault status (exists, count, updated)\n");
    fprintf(stderr, "  env set ID         Set vault from --env-file FILE or stdin\n");
    fprintf(stderr, "  env export ID      Export vault contents to stdout\n");
    fprintf(stderr, "  env delete ID      Delete vault\n");
    fprintf(stderr, "\nSnapshot options:\n");
    fprintf(stderr, "  -l, --list         List all snapshots\n");
    fprintf(stderr, "  --info ID          Get snapshot details\n");
    fprintf(stderr, "  --delete ID        Delete a snapshot\n");
    fprintf(stderr, "  --restore ID       Restore snapshot to its original session/service\n");
    fprintf(stderr, "  --lock ID          Lock a snapshot to prevent deletion\n");
    fprintf(stderr, "  --unlock ID        Unlock a snapshot to allow deletion\n");
    fprintf(stderr, "  --clone ID         Clone snapshot to new session/service\n");
    fprintf(stderr, "  --type TYPE        Clone type: session or service (for --clone)\n");
    fprintf(stderr, "  --name NAME        Name for cloned service (for --clone)\n");
    fprintf(stderr, "  --shell SHELL      Shell for cloned session (for --clone)\n");
    fprintf(stderr, "  --ports PORTS      Ports for cloned service (for --clone)\n");
    fprintf(stderr, "\nImage options:\n");
    fprintf(stderr, "  -l, --list         List all images\n");
    fprintf(stderr, "  --owned            List only images you own\n");
    fprintf(stderr, "  --shared           List images shared with you\n");
    fprintf(stderr, "  --public           List public images\n");
    fprintf(stderr, "  --info ID          Get image details\n");
    fprintf(stderr, "  --delete ID        Delete an image\n");
    fprintf(stderr, "  --lock ID          Lock an image to prevent deletion\n");
    fprintf(stderr, "  --unlock ID        Unlock an image to allow deletion\n");
    fprintf(stderr, "  --publish ID       Publish image from service/snapshot (requires --source-type)\n");
    fprintf(stderr, "  --source-type TYPE Source type: service or snapshot (for --publish)\n");
    fprintf(stderr, "  --visibility ID V  Set visibility: private, unlisted, or public\n");
    fprintf(stderr, "  --spawn ID         Spawn new service from image\n");
    fprintf(stderr, "  --clone ID         Clone an image\n");
    fprintf(stderr, "  --name NAME        Name for spawned service or cloned image\n");
    fprintf(stderr, "  --description TEXT Description for published or cloned image\n");
    fprintf(stderr, "  --ports PORTS      Ports for spawned service\n");
    fprintf(stderr, "  --grant ID KEY     Grant API key KEY access to image ID\n");
    fprintf(stderr, "  --revoke ID KEY    Revoke API key KEY access to image ID\n");
    fprintf(stderr, "  --trusted ID       List API keys trusted with image ID\n");
    fprintf(stderr, "  --transfer ID KEY  Transfer ownership of image ID to API key KEY\n");
    fprintf(stderr, "\nKey options:\n");
    fprintf(stderr, "  (none)             Validate key: Billing, Concurrency, Credit balance or Free allowance, expiry\n");
    fprintf(stderr, "  --free             Get a free key; saved as row 0 of ~/.unsandbox/accounts.csv (no key needed)\n");
    fprintf(stderr, "  --email ADDR       Optional email for --free (for recovery; no mail is sent)\n");
    fprintf(stderr, "  --buy-credit       Open %s/buy-credit?key=<public_key>\n", PORTAL_BASE);
    fprintf(stderr, "  --buy AMOUNT       Buy credit: POST %s/api/invoices (whole USD;\n", PORTAL_BASE);
    fprintf(stderr, "                     min $20 CARD/BTC, $10 LTC/XMR/DOGE)\n");
    fprintf(stderr, "  --topup AMOUNT     Same as --buy\n");
    fprintf(stderr, "  --coin COIN        Payment method for --buy: CARD (default), LTC, XMR, DOGE, BTC\n");
    fprintf(stderr, "  --poll             With --buy: wait until our invoice completes (every 15s, up to 30 min)\n");
    fprintf(stderr, "  --json             With --buy: print raw JSON\n");
    fprintf(stderr, "  --rotate [--otp CODE]  Rotate this key's secret, update accounts.csv\n");
    fprintf(stderr, "\nAvailable shells/REPLs:\n");
    fprintf(stderr, "  Shells: bash, dash, sh, zsh, fish, ksh, tcsh, csh, elvish, xonsh, ash\n");
    fprintf(stderr, "  REPLs:  python3, bpython, ipython, node, ruby, irb, lua, php, perl\n");
    fprintf(stderr, "          guile, ghci, erl, iex, sbcl, clisp, r, julia, clojure\n");
    fprintf(stderr, "\nSession behavior:\n");
    fprintf(stderr, "  Default:    Session terminates immediately on disconnect (clean exit)\n");
    fprintf(stderr, "  --tmux:     Session persists on disconnect, reconnect with --attach\n");
    fprintf(stderr, "  --screen:   Session persists on disconnect, reconnect with --attach\n");
    fprintf(stderr, "\nExamples:\n");
    fprintf(stderr, "  %s script.py                       # execute Python script\n", prog);
    fprintf(stderr, "  %s -s bash 'echo hello'            # execute inline command\n", prog);
    fprintf(stderr, "  %s -e DEBUG=1 script.py            # with environment variable\n", prog);
    fprintf(stderr, "  %s -f data.csv process.py          # with input file\n", prog);
    fprintf(stderr, "  %s -a -o ./bin main.c              # save compiled artifacts\n", prog);
    fprintf(stderr, "  %s session                         # interactive bash (terminates on disconnect)\n", prog);
    fprintf(stderr, "  %s session --tmux                  # bash with tmux (can reconnect)\n", prog);
    fprintf(stderr, "  %s session --screen                # bash with screen (can reconnect)\n", prog);
    fprintf(stderr, "  %s session --list                  # list active sessions\n", prog);
    fprintf(stderr, "  %s session --kill sandbox-abc      # terminate a session\n", prog);
    fprintf(stderr, "  %s session --freeze sandbox-abc    # freeze session (requires --tmux/--screen)\n", prog);
    fprintf(stderr, "  %s session --unfreeze sandbox-abc  # unfreeze a frozen session\n", prog);
    fprintf(stderr, "  %s session --boost sandbox-abc     # boost to 2 vCPU, 4GB RAM\n", prog);
    fprintf(stderr, "  %s session --boost sandbox-abc --boost-vcpu 4  # 4 vCPU, 8GB RAM\n", prog);
    fprintf(stderr, "  %s session --unboost sandbox-abc   # return to base resources\n", prog);
    fprintf(stderr, "  %s session --attach sandbox-abc    # reconnect by container name\n", prog);
    fprintf(stderr, "  %s session --shell python3         # Python REPL\n", prog);
    fprintf(stderr, "  %s session --shell node --tmux     # Node.js REPL with reconnect\n", prog);
    fprintf(stderr, "  %s session -n semitrusted          # session with network access\n", prog);
    fprintf(stderr, "  %s session --audit -o ./logs       # record session for auditing\n", prog);
    fprintf(stderr, "  %s session -f data.csv             # session with input file in /tmp/\n", prog);
    fprintf(stderr, "  %s service --name web --ports 80,443 --bootstrap \"python3 -m http.server 80\"\n", prog);
    fprintf(stderr, "  %s service --name app --ports 8000 --bootstrap-file ./setup.sh\n", prog);
    fprintf(stderr, "  %s service --name app -f app.tar.gz --bootstrap-file ./setup.sh  # deploy tarball\n", prog);
    fprintf(stderr, "  %s service --name blog --ports 8000 --domains blog.example.com,www.example.com\n", prog);
    fprintf(stderr, "  %s service --list                  # list all services\n", prog);
    fprintf(stderr, "  %s service --info abc123           # get service details\n", prog);
    fprintf(stderr, "  %s service --logs abc123           # get bootstrap logs\n", prog);
    fprintf(stderr, "  %s service --freeze abc123         # freeze a service\n", prog);
    fprintf(stderr, "  %s service --unfreeze abc123       # unfreeze a service\n", prog);
    fprintf(stderr, "  %s service --resize abc123 --vcpu 4  # scale to 4 vCPU, 8GB RAM\n", prog);
    fprintf(stderr, "  %s service --destroy abc123        # destroy a service\n", prog);
    fprintf(stderr, "  %s service --redeploy abc123 --bootstrap-file ./script.sh\n", prog);
    fprintf(stderr, "  %s service --redeploy abc123       # uses stored encrypted bootstrap\n", prog);
    fprintf(stderr, "  %s service --fork myapp --name myapp-staging  # live fork of a running service\n", prog);
    fprintf(stderr, "  %s service --fork myapp --vcpu 2 -n semitrusted --no-start\n", prog);
    fprintf(stderr, "  %s service --cron myapp            # show cron schedule + recent runs\n", prog);
    fprintf(stderr, "  %s service --cron-set myapp \"*/15 * * * *\" \"/app/backup.sh\" --max-unattended 96\n", prog);
    fprintf(stderr, "  %s service --cron-sync myapp       # import /etc/crontabs/root\n", prog);
    fprintf(stderr, "  %s service --cron-clear myapp      # remove all cron entries\n", prog);
    fprintf(stderr, "  %s service --execute maldoror 'journalctl -u myapp -n 50'\n", prog);
    fprintf(stderr, "  %s service -f data.txt --execute myapp 'cat /tmp/input/data.txt'  # upload then run\n", prog);
    fprintf(stderr, "  %s service --dump-bootstrap maldoror  # print bootstrap to stdout\n", prog);
    fprintf(stderr, "  %s service --dump-bootstrap maldoror backup.sh  # save to file\n", prog);
    fprintf(stderr, "  %s service --name app -e API_KEY=secret -e DEBUG=1  # with env vars\n", prog);
    fprintf(stderr, "  %s service --name app --env-file .env  # with env file\n", prog);
    fprintf(stderr, "  %s service env status myapp        # check vault status\n", prog);
    fprintf(stderr, "  %s service env set myapp -e KEY=val -e SECRET=xxx  # set from flags\n", prog);
    fprintf(stderr, "  %s service env set myapp --env-file .env  # set vault from file\n", prog);
    fprintf(stderr, "  %s service env set myapp < .env    # set vault from stdin\n", prog);
    fprintf(stderr, "  %s service env export myapp        # export vault contents\n", prog);
    fprintf(stderr, "  %s service env delete myapp        # delete vault\n", prog);
    fprintf(stderr, "  %s service --snapshot abc123       # create snapshot of service\n", prog);
    fprintf(stderr, "  %s service --restore unsb-snapshot-xxxx  # restore service\n", prog);
    fprintf(stderr, "  %s session --snapshot abc123       # create snapshot of session\n", prog);
    fprintf(stderr, "  %s session --restore unsb-snapshot-xxxx  # restore session\n", prog);
    fprintf(stderr, "  %s snapshot --list                 # list all snapshots\n", prog);
    fprintf(stderr, "  %s snapshot --info unsb-snapshot-xxxx  # get snapshot details\n", prog);
    fprintf(stderr, "  %s snapshot --delete unsb-snapshot-xxxx  # delete a snapshot\n", prog);
    fprintf(stderr, "  %s snapshot --clone unsb-snapshot-xxxx --type service --name myapp\n", prog);
    fprintf(stderr, "  %s jobs                                  # list all jobs\n", prog);
    fprintf(stderr, "  %s jobs --get JOB_ID                    # get job status and result\n", prog);
    fprintf(stderr, "  %s jobs --cancel JOB_ID                 # cancel a running job\n", prog);
    fprintf(stderr, "  %s paas logs                             # last 100 lines from all sources\n", prog);
    fprintf(stderr, "  %s paas logs --api -n 500               # last 500 API log lines\n", prog);
    fprintf(stderr, "  %s paas logs --portal --grep error       # portal logs matching 'error'\n", prog);
    fprintf(stderr, "  %s paas logs --pool cammy --since 1h     # cammy pool logs from last hour\n", prog);
    fprintf(stderr, "  %s paas logs -l warning                  # warnings and above\n", prog);
    fprintf(stderr, "  %s paas logs --follow                    # follow all logs in real-time\n", prog);
    fprintf(stderr, "  %s paas logs --follow -l warning         # follow warnings+ in real-time\n", prog);
    fprintf(stderr, "  %s paas logs --cursor-file ./ops.cursor  # custom since-cursor file\n", prog);
    fprintf(stderr, "  %s key                             # check API key validity\n", prog);
    fprintf(stderr, "  %s key --free                      # get a free key, ready to run at once\n", prog);
    fprintf(stderr, "  %s key --free --email me@example.com  # free key tied to an email\n", prog);
    fprintf(stderr, "  %s key --buy-credit                # open portal to buy credit\n", prog);
    fprintf(stderr, "  %s key --buy 20                    # $20 card checkout link for this key\n", prog);
    fprintf(stderr, "  %s key --buy 10 --coin LTC --poll  # pay $10 in LTC, wait for confirmation\n", prog);
    fprintf(stderr, "  %s key --rotate                    # rotate secret (sudo OTP), update accounts.csv\n", prog);
    fprintf(stderr, "  %s key --rotate --otp CODE         # finish a rotation started without a terminal\n", prog);
    fprintf(stderr, "\nAuthentication:\n");
    fprintf(stderr, "  Credentials are loaded in order of priority:\n");
    fprintf(stderr, "  1. -p and -k flags (public and secret key)\n");
    fprintf(stderr, "  2. UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars\n");
    fprintf(stderr, "  3. ~/.unsandbox/accounts.csv (format: public_key,secret_key per line)\n");
    fprintf(stderr, "     Use --account N to select account by index (0-based, default: 0)\n");
    fprintf(stderr, "     Or set UNSANDBOX_ACCOUNT=N env var\n");
}

/* ============================================================================
 * LIBRARY API IMPLEMENTATION
 * These functions implement the un.h public API for library use.
 * ============================================================================ */

const char *unsandbox_version(void) {
    return "4.4.0";
}

const char *unsandbox_detect_language(const char *filename) {
    if (!filename) return NULL;
    return detect_language_from_extension(filename);
}

const char *unsandbox_detect_language_from_shebang(const char *code) {
    return detect_language_from_shebang(code);
}

char *unsandbox_hmac_sign(const char *secret_key, const char *message) {
    if (!secret_key || !message) return NULL;
    return hmac_sha256_hex(secret_key, strlen(secret_key), message, strlen(message));
}

int unsandbox_health_check(void) {
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) return -1;

    char health_url[600];
    snprintf(health_url, sizeof(health_url), "%s/health", API_BASE);
    curl_easy_setopt(curl, CURLOPT_URL, health_url);
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 5L);
    curl_easy_setopt(curl, CURLOPT_NOBODY, 1L);

    CURLcode res = curl_easy_perform(curl);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_easy_cleanup(curl);

    if (res != CURLE_OK) return -1;
    return (http_code == 200) ? 1 : 0;
}

#ifdef UNSANDBOX_LIBRARY
/* ============================================================================
 * Library API - Only compiled when UNSANDBOX_LIBRARY is defined
 * ============================================================================ */

/* Memory management */
void unsandbox_free_result(unsandbox_result_t *result) {
    if (!result) return;
    free(result->stdout_str);
    free(result->stderr_str);
    free(result->language);
    free(result->error_message);
    free(result);
}

void unsandbox_free_job(unsandbox_job_t *job) {
    if (!job) return;
    free(job->id);
    free(job->language);
    free(job->status);
    free(job->error_message);
    free(job);
}

void unsandbox_free_job_list(unsandbox_job_list_t *jobs) {
    if (!jobs) return;
    for (size_t i = 0; i < jobs->count; i++) {
        free(jobs->jobs[i].id);
        free(jobs->jobs[i].language);
        free(jobs->jobs[i].status);
        free(jobs->jobs[i].error_message);
    }
    free(jobs->jobs);
    free(jobs);
}

void unsandbox_free_languages(unsandbox_languages_t *langs) {
    if (!langs) return;
    for (size_t i = 0; i < langs->count; i++) {
        free(langs->languages[i]);
    }
    free(langs->languages);
    free(langs);
}

void unsandbox_free_session(unsandbox_session_t *session) {
    if (!session) return;
    free(session->id);
    free(session->container_name);
    free(session->status);
    free(session->network_mode);
    free(session);
}

void unsandbox_free_session_list(unsandbox_session_list_t *sessions) {
    if (!sessions) return;
    for (size_t i = 0; i < sessions->count; i++) {
        free(sessions->sessions[i].id);
        free(sessions->sessions[i].container_name);
        free(sessions->sessions[i].status);
        free(sessions->sessions[i].network_mode);
    }
    free(sessions->sessions);
    free(sessions);
}

void unsandbox_free_service(unsandbox_service_t *service) {
    if (!service) return;
    free(service->id);
    free(service->name);
    free(service->status);
    free(service->container_name);
    free(service->network_mode);
    free(service->ports);
    free(service->domains);
    free(service);
}

void unsandbox_free_service_list(unsandbox_service_list_t *services) {
    if (!services) return;
    for (size_t i = 0; i < services->count; i++) {
        free(services->services[i].id);
        free(services->services[i].name);
        free(services->services[i].status);
        free(services->services[i].container_name);
        free(services->services[i].network_mode);
        free(services->services[i].ports);
        free(services->services[i].domains);
    }
    free(services->services);
    free(services);
}

void unsandbox_free_snapshot(unsandbox_snapshot_t *snapshot) {
    if (!snapshot) return;
    free(snapshot->id);
    free(snapshot->name);
    free(snapshot->type);
    free(snapshot->source_id);
    free(snapshot);
}

void unsandbox_free_snapshot_list(unsandbox_snapshot_list_t *snapshots) {
    if (!snapshots) return;
    for (size_t i = 0; i < snapshots->count; i++) {
        free(snapshots->snapshots[i].id);
        free(snapshots->snapshots[i].name);
        free(snapshots->snapshots[i].type);
        free(snapshots->snapshots[i].source_id);
    }
    free(snapshots->snapshots);
    free(snapshots);
}

void unsandbox_free_key_info(unsandbox_key_info_t *info) {
    if (!info) return;
    free(info->tier);
    free(info->error_message);
    free(info);
}

/* ============================================================================
 * Session Functions Implementation
 * ============================================================================ */

int unsandbox_session_destroy(const char *session_id,
                              const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = kill_session(creds, session_id);
    free_credentials(creds);
    return result;
}

int unsandbox_session_freeze(const char *session_id,
                             const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = freeze_session(creds, session_id);
    free_credentials(creds);
    return result;
}

int unsandbox_session_unfreeze(const char *session_id,
                               const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = unfreeze_session(creds, session_id);
    free_credentials(creds);
    return result;
}

int unsandbox_session_boost(const char *session_id, int vcpu,
                            const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = boost_session(creds, session_id, vcpu);
    free_credentials(creds);
    return result;
}

int unsandbox_session_unboost(const char *session_id,
                              const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = unboost_session(creds, session_id);
    free_credentials(creds);
    return result;
}

/* ============================================================================
 * Service Functions Implementation
 * ============================================================================ */

int unsandbox_service_destroy(const char *service_id,
                              const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = destroy_service(creds, service_id);
    free_credentials(creds);
    return result;
}

int unsandbox_service_freeze(const char *service_id,
                             const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = freeze_service(creds, service_id);
    free_credentials(creds);
    return result;
}

int unsandbox_service_unfreeze(const char *service_id,
                               const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = unfreeze_service(creds, service_id);
    free_credentials(creds);
    return result;
}

int unsandbox_service_lock(const char *service_id,
                           const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = lock_service(creds, service_id);
    free_credentials(creds);
    return result;
}

int unsandbox_service_unlock(const char *service_id,
                             const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = unlock_service(creds, service_id);
    free_credentials(creds);
    return result;
}

int unsandbox_service_set_unfreeze_on_demand(const char *service_id, int enabled,
                                             const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = set_unfreeze_on_demand(creds, service_id, enabled);
    free_credentials(creds);
    return result;
}

int unsandbox_service_redeploy(const char *service_id, const char *bootstrap,
                               const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = redeploy_service(creds, service_id, bootstrap, NULL, 0);
    free_credentials(creds);
    return result;
}

char *unsandbox_service_logs(const char *service_id, int all_logs,
                             const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return NULL;
    char *result = get_service_logs(creds, service_id, all_logs);
    free_credentials(creds);
    return result;
}

int unsandbox_service_env_set(const char *service_id, const char *env_content,
                              const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = service_env_set(creds, service_id, env_content);
    free_credentials(creds);
    return result;
}

int unsandbox_service_env_delete(const char *service_id,
                                 const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = service_env_delete(creds, service_id);
    free_credentials(creds);
    return result;
}

int unsandbox_service_resize(const char *service_id, int vcpu,
                             const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = resize_service(creds, service_id, vcpu);
    free_credentials(creds);
    return result;
}

// Signed JSON call for the library API: raw body on 2xx, else NULL with
// unsandbox_last_error() set.
static char *lib_signed_json(const char *public_key, const char *secret_key,
                             const char *method, const char *service_id,
                             const char *suffix, const char *body) {
    if (!is_safe_path_segment(service_id)) {
        set_last_error("Invalid service id");
        return NULL;
    }
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }
    char path[256];
    int pn = snprintf(path, sizeof(path), "/services/%s%s", service_id, suffix ? suffix : "");
    if (pn < 0 || (size_t)pn >= sizeof(path)) {
        set_last_error("Request path too long");
        free_credentials(creds);
        return NULL;
    }
    char *resp = NULL;
    long code = api_signed_json(creds, method, path, body, &resp);
    free_credentials(creds);
    if (code < 200 || code >= 300) {
        char *msg = resp ? extract_json_string(resp, "message") : NULL;
        if (!msg && resp) msg = extract_json_string(resp, "error");
        set_last_error("%s %s failed: HTTP %ld%s%s", method, path, code,
                       msg ? ": " : "", msg ? msg : "");
        free(msg);
        free(resp);
        return NULL;
    }
    if (!resp) resp = strdup("{}");
    return resp;
}

char *unsandbox_service_fork(const char *service_id,
                             const char *name, const char *ports, int vcpu,
                             const char *network, int start,
                             const char *public_key, const char *secret_key) {
    if (ports && *ports && !valid_ports_list(ports)) {
        set_last_error("Invalid ports list");
        return NULL;
    }
    if (vcpu < 0 || vcpu > 8) {
        set_last_error("vcpu must be 0 (inherit) or 1-8");
        return NULL;
    }
    if (network && *network &&
        strcmp(network, "zerotrust") != 0 && strcmp(network, "semitrusted") != 0) {
        set_last_error("network must be zerotrust or semitrusted");
        return NULL;
    }
    char *body = build_fork_body(name, ports, vcpu, network, start);
    if (!body) {
        set_last_error("Out of memory");
        return NULL;
    }
    char *resp = lib_signed_json(public_key, secret_key, "POST", service_id, "/fork", body);
    free(body);
    return resp;
}

char *unsandbox_service_cron_get(const char *service_id,
                                 const char *public_key, const char *secret_key) {
    return lib_signed_json(public_key, secret_key, "GET", service_id, "/cron", NULL);
}

char *unsandbox_service_cron_set(const char *service_id, const char *schedule,
                                 const char *command, int max_unattended,
                                 const char *public_key, const char *secret_key) {
    if (!schedule || !*schedule || !command || !*command) {
        set_last_error("Schedule and command are required");
        return NULL;
    }
    if (max_unattended >= 0 && (max_unattended < 1 || max_unattended > 100)) {
        set_last_error("max_unattended must be between 1 and 100");
        return NULL;
    }
    char *body = build_cron_set_body(schedule, command, max_unattended);
    if (!body) {
        set_last_error("Out of memory");
        return NULL;
    }
    char *resp = lib_signed_json(public_key, secret_key, "PUT", service_id, "/cron", body);
    free(body);
    return resp;
}

char *unsandbox_service_cron_sync(const char *service_id, int max_unattended,
                                  const char *public_key, const char *secret_key) {
    if (max_unattended >= 0 && (max_unattended < 1 || max_unattended > 100)) {
        set_last_error("max_unattended must be between 1 and 100");
        return NULL;
    }
    char *body = build_cron_sync_body(max_unattended);
    if (!body) {
        set_last_error("Out of memory");
        return NULL;
    }
    char *resp = lib_signed_json(public_key, secret_key, "PUT", service_id, "/cron", body);
    free(body);
    return resp;
}

int unsandbox_service_cron_clear(const char *service_id,
                                 const char *public_key, const char *secret_key) {
    char *resp = lib_signed_json(public_key, secret_key, "DELETE", service_id, "/cron", NULL);
    if (!resp) return -1;
    free(resp);
    return 0;
}

/* ============================================================================
 * Snapshot Functions Implementation
 * ============================================================================ */

int unsandbox_snapshot_delete(const char *snapshot_id,
                              const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = delete_snapshot(creds, snapshot_id);
    free_credentials(creds);
    return result;
}

int unsandbox_snapshot_lock(const char *snapshot_id,
                            const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = lock_snapshot(creds, snapshot_id);
    free_credentials(creds);
    return result;
}

int unsandbox_snapshot_unlock(const char *snapshot_id,
                              const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = unlock_snapshot(creds, snapshot_id);
    free_credentials(creds);
    return result;
}

int unsandbox_snapshot_restore(const char *snapshot_id,
                               const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return -1;
    int result = restore_from_snapshot(creds, snapshot_id, NULL);
    free_credentials(creds);
    return result;
}

/* ============================================================================
 * Key Validation Implementation
 * ============================================================================ */

unsandbox_key_info_t *unsandbox_validate_keys(const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) return NULL;

    unsandbox_key_info_t *info = calloc(1, sizeof(unsandbox_key_info_t));
    if (!info) {
        free_credentials(creds);
        return NULL;
    }

    // Silent POST /keys/validate: library callers get the fields, never CLI text.
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        free_credentials(creds);
        set_last_error("Failed to initialize curl");
        info->error_message = strdup("Failed to initialize curl");
        return info;
    }
    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        free_credentials(creds);
        set_last_error("Out of memory");
        unsandbox_free_key_info(info);
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/keys/validate", API_BASE);
    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/keys/validate", "");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, "");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    const char *body = response.data ? response.data : "";
    if (res != CURLE_OK) {
        set_last_error("Key validation failed: %s", curl_easy_strerror(res));
        info->error_message = strdup(curl_easy_strerror(res));
        free(response.data);
        return info;
    }

    if (http_code >= 200 && http_code < 300) {
        int valid = json_top_bool(body, "valid");
        char *status = json_top_text(body, "status");
        if (status)
            info->valid = strcmp(status, "active") == 0;
        else
            info->valid = valid == 1;
        if (!info->valid) {
            char *why = json_top_text(body, "error");
            if (!why) why = json_top_text(body, "message");
            if (!why && status) {
                size_t l = strlen(status) + 8;
                why = malloc(l);
                if (why) snprintf(why, l, "status %s", status);
            }
            info->error_message = why ? why : strdup("invalid");
        }
        free(status);
    } else {
        info->valid = 0;
        char *why = json_top_text(body, "error");
        if (!why) why = json_top_text(body, "message");
        if (!why) {
            char tmp[64];
            snprintf(tmp, sizeof(tmp), "HTTP %ld", http_code);
            why = strdup(tmp);
        }
        info->error_message = why;
        set_last_error("Key validation failed: HTTP %ld", http_code);
    }

    // "billing" (free/credit/demo) supersedes the deprecated numeric "tier".
    info->tier = json_top_text(body, "billing");
    if (!info->tier) info->tier = json_top_text(body, "tier");

    static const char *const rate_keys[] = {"rate_limit_per_minute", "rate_per_minute", "rate_limit", NULL};
    static const char *const burst_keys[] = {"rate_limit_burst", "burst", NULL};
    static const char *const conc_keys[] = {"concurrency_limit", "concurrency", "concurrency_max", NULL};
    const char *const *groups[] = {rate_keys, burst_keys, conc_keys};
    int *dest[] = {&info->rate_limit_per_minute, &info->rate_limit_burst, &info->concurrency_limit};
    for (int g = 0; g < 3; g++) {
        for (int k = 0; groups[g][k]; k++) {
            double d = 0.0;
            if (json_top_double(body, groups[g][k], &d)) {
                *dest[g] = (d > INT_MAX || d < INT_MIN) ? 0 : (int)d;
                break;
            }
        }
    }

    free(response.data);
    return info;
}

/* ============================================================================
 * PaaS Logs Library Implementation
 * ============================================================================ */

char *unsandbox_logs_fetch(
    const char *source,
    int lines,
    const char *since,
    const char *grep,
    const char *public_key, const char *secret_key) {

    if (source && !validate_log_source(source)) {
        set_last_error("Invalid log source (expected all, api, portal or pool/<name>)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) { set_last_error("No credentials"); return NULL; }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) { free_credentials(creds); set_last_error("curl init failed"); return NULL; }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) { curl_easy_cleanup(curl); free_credentials(creds); set_last_error("Out of memory"); return NULL; }

    char path[256];
    if (!source || strcmp(source, "all") == 0)
        snprintf(path, sizeof(path), "/logs/all");
    else
        snprintf(path, sizeof(path), "/logs/%s", source);

    char url[1024];
    int off = snprintf(url, sizeof(url), "%s%s?lines=%d", PORTAL_BASE, path, lines > 0 ? lines : 100);
    append_query_param(url, sizeof(url), &off, "since", since);
    append_query_param(url, sizeof(url), &off, "grep", grep);

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        char errbuf[256];
        snprintf(errbuf, sizeof(errbuf), "HTTP %ld: %s", http_code,
                 res != CURLE_OK ? curl_easy_strerror(res) : "request failed");
        set_last_error("%s", errbuf);
        free(response.data);
        return NULL;
    }

    return response.data; // caller frees
}

// Streaming callback context for library API (zeroed per connection)
struct StreamCallbackCtx {
    unsandbox_log_callback_t callback;
    void *userdata;
    CURL *curl;
    char err[1024];          // capped error body when the status is not 200
    size_t err_len;
    struct SseLineBuf sse;
};

static void sse_lib_payload(const char *payload, size_t plen, void *ud) {
    struct StreamCallbackCtx *ctx = (struct StreamCallbackCtx *)ud;
    if (!ctx || !ctx->callback) return;
    if (plen == 10 && memcmp(payload, ":keepalive", 10) == 0) return;
    char *source = extract_json_string(payload, "source");
    char *logline = extract_json_string(payload, "line");
    ctx->callback(source, logline ? logline : payload, ctx->userdata);
    free(source);
    free(logline);
}

static size_t stream_lib_sse_callback(void *contents, size_t size, size_t nmemb, void *userp) {
    if (nmemb != 0 && size > SIZE_MAX / nmemb) return 0;
    size_t realsize = size * nmemb;
    struct StreamCallbackCtx *ctx = (struct StreamCallbackCtx *)userp;

    long code = 0;
    if (ctx->curl) curl_easy_getinfo(ctx->curl, CURLINFO_RESPONSE_CODE, &code);
    if (code != 0 && code != 200) {
        // Error body: keep it for the error message, never parse as events
        size_t space = sizeof(ctx->err) - ctx->err_len - 1;
        size_t copy = realsize < space ? realsize : space;
        memcpy(ctx->err + ctx->err_len, contents, copy);
        ctx->err_len += copy;
        ctx->err[ctx->err_len] = 0;
        return realsize;
    }

    sse_feed(&ctx->sse, (const char *)contents, realsize, sse_lib_payload, ctx);

    // No global stream_interrupted here: that flag belongs to the CLI's
    // SIGINT handler. The library neither reads nor resets it, so a library
    // stream never clobbers or inherits CLI signal state.
    return realsize;
}

int unsandbox_logs_stream(
    const char *source,
    const char *grep,
    unsandbox_log_callback_t callback,
    void *userdata,
    const char *public_key, const char *secret_key) {

    if (source && !validate_log_source(source)) {
        set_last_error("Invalid log source (expected all, api, portal or pool/<name>)");
        return 1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) { set_last_error("No credentials"); return 1; }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) { free_credentials(creds); set_last_error("curl init failed"); return 1; }

    char path[256];
    if (!source || strcmp(source, "all") == 0)
        snprintf(path, sizeof(path), "/logs/all/stream");
    else
        snprintf(path, sizeof(path), "/logs/%s/stream", source);

    char url[1024];
    int off = snprintf(url, sizeof(url), "%s%s", PORTAL_BASE, path);
    append_query_param(url, sizeof(url), &off, "grep", grep);

    // Heap-allocated (64KB line buffer) and zeroed: no state shared between
    // calls or threads.
    struct StreamCallbackCtx *ctx = calloc(1, sizeof(*ctx));
    if (!ctx) {
        curl_easy_cleanup(curl);
        free_credentials(creds);
        set_last_error("Out of memory");
        return 1;
    }
    ctx->callback = callback;
    ctx->userdata = userdata;
    ctx->curl = curl;

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, stream_lib_sse_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, ctx);
    // Force HTTP/1.1 — SSE streaming breaks with HTTP/2 framing
    curl_easy_setopt(curl, CURLOPT_HTTP_VERSION, CURL_HTTP_VERSION_1_1);
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 0L);
    curl_easy_setopt(curl, CURLOPT_LOW_SPEED_LIMIT, 1L);
    curl_easy_setopt(curl, CURLOPT_LOW_SPEED_TIME, 120L);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (http_code != 200) {
        char errbuf[512];
        char *detail = ctx->err_len ? extract_json_string(ctx->err, "error") : NULL;
        if (res != CURLE_OK && http_code == 0) {
            snprintf(errbuf, sizeof(errbuf), "Stream failed: %s", curl_easy_strerror(res));
        } else {
            snprintf(errbuf, sizeof(errbuf), "HTTP %ld%s%s", http_code,
                     detail ? ": " : "", detail ? detail : "");
        }
        free(detail);
        free(ctx);
        set_last_error("%s", errbuf);
        return 1;
    }
    free(ctx);

    if (res != CURLE_OK && res != CURLE_WRITE_ERROR && res != CURLE_ABORTED_BY_CALLBACK) {
        set_last_error("%s", curl_easy_strerror(res));
        return 1;
    }

    return 0;
}

/* ============================================================================
 * Stub Implementations (TODO: Full implementation)
 * These functions are declared in un.h but need HTTP/JSON handling
 * ============================================================================ */

/* Execution - full library implementations */

// Parse an execute / job response into a result struct. Only top-level keys
// are read, so text such as "exit_code": 99 inside "stdout" can never shadow
// the real fields. An explicit "success" boolean wins; otherwise success means
// exit_code == 0 with no "error". A success body that omits "exit_code" means
// exit 0 (but a failed/error/timeout/cancelled job "status" means -1). Timing: "execution_time_ms" (milliseconds) or "execution_time"
// (seconds, may be fractional).
unsandbox_result_t *parse_execute_response(const char *json) {
    if (!json) return NULL;

    unsandbox_result_t *result = calloc(1, sizeof(unsandbox_result_t));
    if (!result) {
        set_last_error("Out of memory");
        return NULL;
    }

    // GET /jobs/:id nests the program's output under "result"; read it there
    // when the top level carries no stdout/stderr/exit_code.
    const char *src = json;
    char *nested = NULL;
    {
        size_t tn = 0;
        if (!json_top_value(json, "stdout", &tn) &&
            !json_top_value(json, "stderr", &tn) &&
            !json_top_value(json, "exit_code", &tn)) {
            nested = json_top_raw(json, "result");
            if (nested && nested[0] == '{') src = nested;
        }
    }

    result->stdout_str = json_top_text(src, "stdout");
    result->stderr_str = json_top_text(src, "stderr");
    result->error_message = json_top_text(json, "error");
    if (!result->error_message && src != json) result->error_message = json_top_text(src, "error");
    result->language = json_top_text(json, "language");
    if (!result->language && src != json) result->language = json_top_text(src, "language");

    int success_flag = json_top_bool(json, "success");
    // A job body with a failed terminal status but no exit_code is a failure.
    char *status = json_top_text(json, "status");
    int failed_status = status && (strcmp(status, "failed") == 0 || strcmp(status, "error") == 0 ||
                                   strcmp(status, "timeout") == 0 || strcmp(status, "cancelled") == 0);
    free(status);
    double code = 0.0;
    if (json_top_double(src, "exit_code", &code)) {
        result->exit_code = (code > INT_MAX || code < INT_MIN) ? -1 : (int)code;
    } else if (success_flag == 0 || result->error_message || failed_status) {
        result->exit_code = -1;
    } else {
        result->exit_code = 0;
    }

    double t = 0.0;
    if (json_top_double(src, "execution_time_ms", &t) && t >= 0) {
        result->execution_time = t / 1000.0;
    } else if (json_top_double(src, "execution_time", &t) && t >= 0) {
        result->execution_time = t;
    } else if (json_top_double(json, "execution_time_ms", &t) && t >= 0) {
        result->execution_time = t / 1000.0;
    } else if (json_top_double(json, "execution_time", &t) && t >= 0) {
        result->execution_time = t;
    } else {
        result->execution_time = 0.0;
    }
    free(nested);

    /* Non-zero exit_code or top-level error always means execution failed,
       even when the API envelope carries "success": true (HTTP/request ok).
       A failed/timeout/cancelled job status is never success. */
    result->success = (result->exit_code == 0 && !result->error_message && success_flag != 0 &&
                       !failed_status);

    return result;
}

unsandbox_result_t *unsandbox_execute(
    const char *language, const char *code,
    const char *public_key, const char *secret_key) {

    if (!language || !code) {
        set_last_error("Language and code are required");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    // Build JSON payload using growable JsonBuilder (escapes language and code)
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "language", language);
    jb_append_kv_str(&jb, &first, "code", code);
    jb_append_char(&jb, '}');

    char *json_payload = jb_finish(&jb);
    if (!json_payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    // Initialize curl
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free(json_payload);
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free(json_payload);
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/execute", json_payload);

    curl_easy_setopt(curl, CURLOPT_URL, API_URL);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, json_payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 120L);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(json_payload);

    if (res != CURLE_OK) {
        set_last_error("Request failed: %s", curl_easy_strerror(res));
        free(response.data);
        free_credentials(creds);
        return NULL;
    }

    if (http_code < 200 || http_code >= 300) {
        set_last_error("HTTP %ld: %s", http_code, response.data ? response.data : "Unknown error");
        free(response.data);
        free_credentials(creds);
        return NULL;
    }

    // Check if we need to poll for job completion (202 Accepted, a
    // non-terminal status, or a stdout-less body carrying a job_id)
    char *job_id = extract_json_string(response.data, "job_id");
    char *status = extract_json_string(response.data, "status");

    unsandbox_result_t *result = NULL;
    size_t stdout_len = 0;
    int has_stdout = json_top_value(response.data, "stdout", &stdout_len) != NULL;
    int status_terminal = status && (strcmp(status, "completed") == 0 || strcmp(status, "failed") == 0 ||
                                     strcmp(status, "timeout") == 0 || strcmp(status, "cancelled") == 0);
    if (job_id && (http_code == 202 ||
                   (status && (strcmp(status, "pending") == 0 || strcmp(status, "running") == 0 ||
                               strcmp(status, "queued") == 0)) ||
                   (!has_stdout && !status_terminal))) {
        // Need to poll
        char *final_response = poll_job_status(creds, job_id);
        if (!final_response) set_last_error("Job %s did not complete (poll failed or timed out)", job_id);
        result = parse_execute_response(final_response);
        free(final_response);
    } else {
        result = parse_execute_response(response.data);
    }

    free(job_id);
    free(status);
    free(response.data);
    free_credentials(creds);
    return result;
}

char *unsandbox_execute_async(
    const char *language, const char *code,
    const char *public_key, const char *secret_key) {

    if (!language || !code) {
        set_last_error("Language and code are required");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "language", language);
    jb_append_kv_str(&jb, &first, "code", code);
    jb_append_char(&jb, '}');

    char *json_payload = jb_finish(&jb);
    if (!json_payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free(json_payload);
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free(json_payload);
        free_credentials(creds);
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/execute/async", API_BASE);

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/execute/async", json_payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, json_payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 30L);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(json_payload);
    free_credentials(creds);

    if (res != CURLE_OK) {
        set_last_error("Request failed: %s", curl_easy_strerror(res));
        free(response.data);
        return NULL;
    }

    if (http_code != 200 && http_code != 202) {
        set_last_error("HTTP %ld: %s", http_code, response.data ? response.data : "Unknown error");
        free(response.data);
        return NULL;
    }

    char *job_id = extract_json_string(response.data, "job_id");
    free(response.data);

    if (!job_id) {
        set_last_error("No job_id in response");
    }
    return job_id;
}

unsandbox_result_t *unsandbox_wait_job(
    const char *job_id,
    const char *public_key, const char *secret_key) {

    if (!job_id) {
        set_last_error("Job ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(job_id)) {
        set_last_error("Invalid job id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char *final_response = poll_job_status(creds, job_id);
    free_credentials(creds);

    if (!final_response) {
        set_last_error("Failed to poll job status");
        return NULL;
    }

    unsandbox_result_t *result = parse_execute_response(final_response);
    free(final_response);
    return result;
}

unsandbox_job_t *unsandbox_get_job(
    const char *job_id,
    const char *public_key, const char *secret_key) {

    if (!job_id) {
        set_last_error("Job ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(job_id)) {
        set_last_error("Invalid job id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/jobs/%s", job_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to get job: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    unsandbox_job_t *job = calloc(1, sizeof(unsandbox_job_t));
    if (!job) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    job->id = extract_json_string(response.data, "job_id");
    if (!job->id) job->id = strdup(job_id);
    job->language = extract_json_string(response.data, "language");
    job->status = extract_json_string(response.data, "status");
    job->created_at = json_time_field(response.data, "created_at");
    job->completed_at = json_time_field(response.data, "completed_at");
    job->error_message = extract_json_string(response.data, "error");

    free(response.data);
    return job;
}

int unsandbox_cancel_job(
    const char *job_id,
    const char *public_key, const char *secret_key) {

    if (!job_id) {
        set_last_error("Job ID is required");
        return -1;
    }
    if (!is_safe_path_segment(job_id)) {
        set_last_error("Invalid job id (allowed: A-Z a-z 0-9 . _ -)");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/jobs/%s", job_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return -1;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return -1;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free_credentials(creds);
        return -1;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "DELETE", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK) {
        set_last_error("Request failed: %s", curl_easy_strerror(res));
        free(response.data);
        return -1;
    }

    if (http_code != 200 && http_code != 204) {
        set_last_error("Failed to cancel job: HTTP %ld: %s", http_code,
                       response.data ? response.data : "");
        free(response.data);
        return -1;
    }

    free(response.data);
    return 0;
}

// Parse a GET /jobs body into a job list. Accepts the bare array the API
// returns ([...]) and the legacy {"jobs": [...]} wrapper. An empty array
// yields count 0; a body with no job list is an error (NULL + last_error),
// never a silent empty list.
unsandbox_job_list_t *parse_job_list_json(const char *json) {
    const char *arr = json ? find_jobs_array(json) : NULL;
    if (!arr) {
        set_last_error("Unexpected /jobs response: no job list");
        return NULL;
    }
    unsandbox_job_list_t *list = calloc(1, sizeof(unsandbox_job_list_t));
    if (!list) {
        set_last_error("Out of memory");
        return NULL;
    }
    int count = count_jobs_in_response(json);
    if (count <= 0) return list;

    list->jobs = calloc((size_t)count, sizeof(unsandbox_job_t));
    if (!list->jobs) {
        set_last_error("Out of memory");
        free(list);
        return NULL;
    }

    const char *cursor = arr;
    char *elem;
    while (list->count < (size_t)count && (elem = json_array_next(&cursor)) != NULL) {
        if (elem[0] == '{') {
            // Fields come from this element only, never a later job's.
            unsandbox_job_t *j = &list->jobs[list->count++];
            j->id = extract_json_string(elem, "job_id");
            if (!j->id) j->id = extract_json_string(elem, "id");
            j->language = extract_json_string(elem, "language");
            j->status = extract_json_string(elem, "status");
            j->created_at = json_time_field(elem, "created_at");
            j->completed_at = json_time_field(elem, "completed_at");
            j->error_message = extract_json_string(elem, "error");
        }
        free(elem);
    }
    return list;
}

unsandbox_job_list_t *unsandbox_list_jobs(
    const char *public_key, const char *secret_key) {

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/jobs", API_BASE);

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/jobs", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to list jobs: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    unsandbox_job_list_t *list = parse_job_list_json(response.data);
    free(response.data);
    return list;
}

unsandbox_languages_t *unsandbox_get_languages(
    const char *public_key, const char *secret_key) {

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/languages", API_BASE);

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/languages", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to get languages: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    // Count languages - look for "languages":["lang1","lang2",...]
    const char *langs_start = strstr(response.data, "\"languages\":[");
    if (!langs_start) {
        // Try alternative format: just an array
        langs_start = strchr(response.data, '[');
    }

    int count = 0;
    if (langs_start) {
        const char *p = strchr(langs_start, '[');
        if (p) {
            p++;
            while (*p && *p != ']') {
                if (*p == '"') {
                    count++;
                    p++;
                    while (*p && *p != '"') p++;
                }
                if (*p) p++;
            }
        }
    }

    unsandbox_languages_t *langs = calloc(1, sizeof(unsandbox_languages_t));
    if (!langs) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    if (count > 0) {
        langs->languages = calloc(count, sizeof(char *));
        if (!langs->languages) {
            set_last_error("Out of memory");
            free(langs);
            free(response.data);
            return NULL;
        }
        langs->count = count;

        // Parse again to extract strings
        const char *p = strchr(langs_start, '[');
        if (p) {
            p++;
            size_t i = 0;
            while (*p && *p != ']' && i < langs->count) {
                if (*p == '"') {
                    p++;
                    const char *end = strchr(p, '"');
                    if (end) {
                        size_t len = end - p;
                        langs->languages[i] = malloc(len + 1);
                        if (langs->languages[i]) {
                            memcpy(langs->languages[i], p, len);
                            langs->languages[i][len] = '\0';
                            i++;
                        }
                        p = end;
                    }
                }
                if (*p) p++;
            }
        }
    }

    free(response.data);
    return langs;
}

/* Session - full library implementations */

unsandbox_session_list_t *unsandbox_session_list(
    const char *public_key, const char *secret_key) {

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/sessions", API_BASE);

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/sessions", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to list sessions: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    const char *arr = json_list_array(response.data, "sessions");
    int count = json_array_count_objects(arr);
    unsandbox_session_list_t *list = calloc(1, sizeof(unsandbox_session_list_t));
    if (!list) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    if (count > 0) {
        list->sessions = calloc((size_t)count, sizeof(unsandbox_session_t));
        if (!list->sessions) {
            set_last_error("Out of memory");
            free(list);
            free(response.data);
            return NULL;
        }

        // Each element is copied out on its own, so every field comes from
        // this item only and never bleeds in from a later one.
        const char *cursor = arr;
        char *elem;
        while (list->count < (size_t)count && (elem = json_array_next(&cursor)) != NULL) {
            if (elem[0] == '{') {
                unsandbox_session_t *ss = &list->sessions[list->count++];
                ss->id = extract_json_string(elem, "id");
                ss->container_name = extract_json_string(elem, "container_name");
                ss->status = extract_json_string(elem, "status");
                ss->network_mode = extract_json_string(elem, "network_mode");
                ss->vcpu = (int)extract_json_number(elem, "vcpu");
                ss->created_at = json_time_field(elem, "created_at");
                ss->last_activity = json_time_field(elem, "last_activity");
            }
            free(elem);
        }
    }

    free(response.data);
    return list;
}

unsandbox_session_t *unsandbox_session_get(
    const char *session_id,
    const char *public_key, const char *secret_key) {

    if (!session_id) {
        set_last_error("Session ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(session_id)) {
        set_last_error("Invalid session id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s", session_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to get session: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    unsandbox_session_t *session = calloc(1, sizeof(unsandbox_session_t));
    if (!session) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    session->id = extract_json_string(response.data, "session_id");
    if (!session->id) session->id = extract_json_string(response.data, "id");
    session->container_name = extract_json_string(response.data, "container_name");
    session->status = extract_json_string(response.data, "status");
    session->network_mode = extract_json_string(response.data, "network_mode");
    session->vcpu = (int)extract_json_number(response.data, "vcpu");
    session->created_at = json_time_field(response.data, "created_at");
    session->last_activity = json_time_field(response.data, "last_activity");

    free(response.data);
    return session;
}

unsandbox_session_t *unsandbox_session_create(
    const char *network_mode, const char *shell,
    const char *public_key, const char *secret_key) {

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    // Build payload using growable JsonBuilder
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    if (network_mode && strlen(network_mode) > 0) {
        jb_append_kv_str(&jb, &first, "network_mode", network_mode);
    }
    if (shell && strlen(shell) > 0) {
        jb_append_kv_str(&jb, &first, "shell", shell);
    }
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/sessions", API_BASE);

    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/sessions", payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code < 200 || http_code >= 300) {
        set_last_error("Failed to create session: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    unsandbox_session_t *session = calloc(1, sizeof(unsandbox_session_t));
    if (!session) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    session->id = extract_json_string(response.data, "session_id");
    if (!session->id) session->id = extract_json_string(response.data, "id");
    session->container_name = extract_json_string(response.data, "container_name");
    session->status = extract_json_string(response.data, "status");
    session->network_mode = extract_json_string(response.data, "network_mode");
    session->vcpu = (int)extract_json_number(response.data, "vcpu");
    session->created_at = json_time_field(response.data, "created_at");
    session->last_activity = json_time_field(response.data, "last_activity");

    free(response.data);
    return session;
}

unsandbox_result_t *unsandbox_session_execute(
    const char *session_id, const char *command,
    const char *public_key, const char *secret_key) {

    if (!session_id || !command) {
        set_last_error("Session ID and command are required");
        return NULL;
    }
    if (!is_safe_path_segment(session_id)) {
        set_last_error("Invalid session id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    /* POST /sessions/:id/execute requires {"language","code"}; the API
     * rejects the legacy {"command"} body with HTTP 400. */
    jb_append_kv_str(&jb, &first, "language", "bash");
    jb_append_kv_str(&jb, &first, "code", command);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s/execute", session_id) != 0) {
        set_last_error("Request URL too long");
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 120L);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(payload);

    if (res != CURLE_OK || (http_code != 200 && http_code != 202)) {
        set_last_error("Failed to execute in session: HTTP %ld", http_code);
        free(response.data);
        free_credentials(creds);
        return NULL;
    }

    unsandbox_result_t *result = NULL;
    char *job_id = extract_json_string(response.data, "job_id");
    char *status = extract_json_string(response.data, "status");
    if (job_id && (http_code == 202 || (status && (strcmp(status, "pending") == 0 || strcmp(status, "running") == 0 || strcmp(status, "queued") == 0)))) {
        char *final_response = poll_job_status(creds, job_id);
        if (final_response) {
            result = parse_execute_response(final_response);
            free(final_response);
        } else {
            set_last_error("Failed to poll session execution job");
        }
    } else {
        result = parse_execute_response(response.data);
    }

    free(job_id);
    free(status);
    free(response.data);
    free_credentials(creds);
    return result;
}

/* Service - full library implementations */

unsandbox_service_list_t *unsandbox_service_list(
    const char *public_key, const char *secret_key) {

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/services", API_BASE);

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/services", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to list services: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    const char *arr = json_list_array(response.data, "services");
    int count = json_array_count_objects(arr);
    unsandbox_service_list_t *list = calloc(1, sizeof(unsandbox_service_list_t));
    if (!list) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    if (count > 0) {
        list->services = calloc((size_t)count, sizeof(unsandbox_service_t));
        if (!list->services) {
            set_last_error("Out of memory");
            free(list);
            free(response.data);
            return NULL;
        }

        // Each element is copied out on its own, so every field comes from
        // this item only and never bleeds in from a later one.
        const char *cursor = arr;
        char *elem;
        while (list->count < (size_t)count && (elem = json_array_next(&cursor)) != NULL) {
            if (elem[0] == '{') {
                unsandbox_service_t *sv = &list->services[list->count++];
                sv->id = extract_json_string(elem, "id");
                sv->name = extract_json_string(elem, "name");
                sv->status = extract_json_string(elem, "status");
                sv->container_name = extract_json_string(elem, "container_name");
                sv->network_mode = extract_json_string(elem, "network_mode");
                sv->ports = un_json_csv_field(elem, "ports");
                sv->domains = un_service_domains_field(elem);
                sv->vcpu = (int)extract_json_number(elem, "vcpu");
                sv->locked = extract_json_bool(elem, "locked") == 1;
                sv->unfreeze_on_demand = extract_json_bool(elem, "unfreeze_on_demand") == 1;
                sv->created_at = json_time_field(elem, "created_at");
                sv->last_activity = json_time_field(elem, "last_activity");
            }
            free(elem);
        }
    }

    free(response.data);
    return list;
}

unsandbox_service_t *unsandbox_service_get(
    const char *service_id,
    const char *public_key, const char *secret_key) {

    if (!service_id) {
        set_last_error("Service ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(service_id)) {
        set_last_error("Invalid service id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s", service_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to get service: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    unsandbox_service_t *service = calloc(1, sizeof(unsandbox_service_t));
    if (!service) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    service->id = extract_json_string(response.data, "id");
    service->name = extract_json_string(response.data, "name");
    service->status = extract_json_string(response.data, "status");
    service->container_name = extract_json_string(response.data, "container_name");
    service->network_mode = extract_json_string(response.data, "network_mode");
    service->ports = un_json_csv_field(response.data, "ports");
    service->domains = un_service_domains_field(response.data);
    service->vcpu = (int)extract_json_number(response.data, "vcpu");
    service->locked = extract_json_bool(response.data, "locked") == 1;
    service->unfreeze_on_demand = extract_json_bool(response.data, "unfreeze_on_demand") == 1;
    service->created_at = json_time_field(response.data, "created_at");
    service->last_activity = json_time_field(response.data, "last_activity");

    free(response.data);
    return service;
}

char *unsandbox_service_create(
    const char *name, const char *ports, const char *domains,
    const char *bootstrap, const char *network_mode,
    const char *public_key, const char *secret_key) {
    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }
    char *result = create_service(creds, name, ports, domains, bootstrap, NULL, network_mode, 0, NULL, NULL, 0, NULL, 0);
    free_credentials(creds);
    return result;
}

unsandbox_result_t *unsandbox_service_execute(
    const char *service_id, const char *command, int timeout_ms,
    const char *public_key, const char *secret_key) {

    if (!service_id || !command) {
        set_last_error("Service ID and command are required");
        return NULL;
    }
    if (!is_safe_path_segment(service_id)) {
        set_last_error("Invalid service id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "command", command);
    if (timeout_ms > 0) {
        jb_append_kv_int(&jb, &first, "timeout", timeout_ms);
    }
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/execute", service_id) != 0) {
        set_last_error("Request URL too long");
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, (timeout_ms > 0) ? (timeout_ms / 1000 + 30) : 120L);

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free(payload);

    if (res != CURLE_OK || (http_code != 200 && http_code != 202)) {
        set_last_error("Failed to execute in service: HTTP %ld", http_code);
        free(response.data);
        free_credentials(creds);
        return NULL;
    }

    unsandbox_result_t *result = NULL;
    char *job_id = extract_json_string(response.data, "job_id");
    char *status = extract_json_string(response.data, "status");
    if (job_id && (http_code == 202 || (status && (strcmp(status, "pending") == 0 || strcmp(status, "running") == 0 || strcmp(status, "queued") == 0)))) {
        char *final_response = poll_job_status(creds, job_id);
        if (final_response) {
            result = parse_execute_response(final_response);
            free(final_response);
        } else {
            set_last_error("Failed to poll service execution job");
        }
    } else {
        result = parse_execute_response(response.data);
    }

    free(job_id);
    free(status);
    free(response.data);
    free_credentials(creds);
    return result;
}

char *unsandbox_service_env_get(
    const char *service_id,
    const char *public_key, const char *secret_key) {

    if (!service_id) {
        set_last_error("Service ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(service_id)) {
        set_last_error("Invalid service id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/env", service_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to get env: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    // Return the raw JSON response (caller can parse as needed)
    return response.data;
}

char *unsandbox_service_env_export(
    const char *service_id,
    const char *public_key, const char *secret_key) {

    if (!service_id) {
        set_last_error("Service ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(service_id)) {
        set_last_error("Invalid service id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/env/export", service_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, "");

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDSIZE, 0L);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code < 200 || http_code >= 300) {
        set_last_error("Failed to export env: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    char *env_content = extract_json_string(response.data, "env");
    if (env_content) {
        free(response.data);
        return env_content;
    }
    return response.data;
}

/* Snapshot - full library implementations */

unsandbox_snapshot_list_t *unsandbox_snapshot_list(
    const char *public_key, const char *secret_key) {

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    snprintf(url, sizeof(url), "%s/snapshots", API_BASE);

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", "/snapshots", NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to list snapshots: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    const char *arr = json_list_array(response.data, "snapshots");
    int count = json_array_count_objects(arr);
    unsandbox_snapshot_list_t *list = calloc(1, sizeof(unsandbox_snapshot_list_t));
    if (!list) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    if (count > 0) {
        list->snapshots = calloc((size_t)count, sizeof(unsandbox_snapshot_t));
        if (!list->snapshots) {
            set_last_error("Out of memory");
            free(list);
            free(response.data);
            return NULL;
        }

        // Each element is copied out on its own, so every field comes from
        // this item only and never bleeds in from a later one.
        const char *cursor = arr;
        char *elem;
        while (list->count < (size_t)count && (elem = json_array_next(&cursor)) != NULL) {
            if (elem[0] == '{') {
                unsandbox_snapshot_t *sn = &list->snapshots[list->count++];
                sn->id = extract_json_string(elem, "id");
                sn->name = extract_json_string(elem, "name");
                sn->type = extract_json_string(elem, "type");
                sn->source_id = extract_json_string(elem, "source_id");
                sn->hot = extract_json_bool(elem, "hot") == 1;
                sn->locked = extract_json_bool(elem, "locked") == 1;
                sn->created_at = json_time_field(elem, "created_at");
                sn->size_bytes = extract_json_number(elem, "size_bytes");
            }
            free(elem);
        }
    }

    free(response.data);
    return list;
}

unsandbox_snapshot_t *unsandbox_snapshot_get(
    const char *snapshot_id,
    const char *public_key, const char *secret_key) {

    if (!snapshot_id) {
        set_last_error("Snapshot ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(snapshot_id)) {
        set_last_error("Invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s", snapshot_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to get snapshot: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    unsandbox_snapshot_t *snapshot = calloc(1, sizeof(unsandbox_snapshot_t));
    if (!snapshot) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    snapshot->id = extract_json_string(response.data, "id");
    snapshot->name = extract_json_string(response.data, "name");
    snapshot->type = extract_json_string(response.data, "type");
    snapshot->source_id = extract_json_string(response.data, "source_id");
    snapshot->hot = extract_json_bool(response.data, "hot") == 1;
    snapshot->locked = extract_json_bool(response.data, "locked") == 1;
    snapshot->created_at = json_time_field(response.data, "created_at");
    snapshot->size_bytes = extract_json_number(response.data, "size_bytes");

    free(response.data);
    return snapshot;
}

char *unsandbox_snapshot_session(
    const char *session_id, const char *name, int hot,
    const char *public_key, const char *secret_key) {

    if (!session_id) {
        set_last_error("Session ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(session_id)) {
        set_last_error("Invalid session id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    jb_append_kv_bool(&jb, &first, "hot", hot ? 1 : 0);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/sessions/%s/snapshot", session_id) != 0) {
        set_last_error("Request URL too long");
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code < 200 || http_code >= 300) {
        set_last_error("Failed to create snapshot: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    char *snapshot_id = extract_json_string(response.data, "id");
    if (!snapshot_id) snapshot_id = extract_json_string(response.data, "snapshot_id");
    free(response.data);
    return snapshot_id;
}

char *unsandbox_snapshot_service(
    const char *service_id, const char *name, int hot,
    const char *public_key, const char *secret_key) {

    if (!service_id) {
        set_last_error("Service ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(service_id)) {
        set_last_error("Invalid service id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    jb_append_kv_bool(&jb, &first, "hot", hot ? 1 : 0);
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/services/%s/snapshot", service_id) != 0) {
        set_last_error("Request URL too long");
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code < 200 || http_code >= 300) {
        set_last_error("Failed to create snapshot: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    char *snapshot_id = extract_json_string(response.data, "id");
    if (!snapshot_id) snapshot_id = extract_json_string(response.data, "snapshot_id");
    free(response.data);
    return snapshot_id;
}

char *unsandbox_snapshot_clone(
    const char *snapshot_id,
    const char *clone_type,
    const char *name,
    const char *ports,
    const char *shell,
    const char *public_key, const char *secret_key) {

    if (!snapshot_id || !clone_type || !clone_type[0]) {
        set_last_error("Snapshot ID and clone type are required");
        return NULL;
    }
    if (!is_safe_path_segment(snapshot_id)) {
        set_last_error("Invalid snapshot id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "type", clone_type);
    if (name && strlen(name) > 0) {
        jb_append_kv_str(&jb, &first, "name", name);
    }
    if (shell && strlen(shell) > 0) {
        jb_append_kv_str(&jb, &first, "shell", shell);
    }
    if (ports && strlen(ports) > 0) {
        jb_append_ports_array(&jb, &first, "ports", ports);
    }
    jb_append_char(&jb, '}');

    char *payload = jb_finish(&jb);
    if (!payload) {
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    char url[1024];
    char path[256];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/snapshots/%s/clone", snapshot_id) != 0) {
        set_last_error("Request URL too long");
        free(payload);
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_LONG_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free_credentials(creds);
        free(payload);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", path, payload);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    free(payload);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code < 200 || http_code >= 300) {
        set_last_error("Failed to clone snapshot: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    char *cloned_id = NULL;
    if (strcmp(clone_type, "session") == 0) {
        cloned_id = extract_json_string(response.data, "session_id");
    } else {
        cloned_id = extract_json_string(response.data, "service_id");
    }
    if (!cloned_id) cloned_id = extract_json_string(response.data, "id");
    free(response.data);
    return cloned_id;
}

/* ============================================================================
 * Image API - Library Implementations
 * ============================================================================ */

unsandbox_image_list_t *unsandbox_image_list(
    const char *filter,
    const char *public_key, const char *secret_key) {
    if (filter && filter[0] && !is_safe_path_segment(filter)) {
        set_last_error("Invalid image filter (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    int url_rc;
    if (filter && strlen(filter) > 0) {
        url_rc = un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s", filter);
    } else {
        url_rc = un_api_url_path(url, sizeof(url), path, sizeof(path), "/images");
    }
    if (url_rc != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        set_last_error("Out of memory");
        curl_easy_cleanup(curl);
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to list images: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    const char *arr = json_list_array(response.data, "images");
    int count = json_array_count_objects(arr);
    unsandbox_image_list_t *list = calloc(1, sizeof(unsandbox_image_list_t));
    if (!list) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    if (count > 0) {
        list->images = calloc((size_t)count, sizeof(unsandbox_image_t));
        if (!list->images) {
            set_last_error("Out of memory");
            free(list);
            free(response.data);
            return NULL;
        }

        // Each element is copied out on its own, so every field comes from
        // this item only and never bleeds in from a later one.
        const char *cursor = arr;
        char *elem;
        while (list->count < (size_t)count && (elem = json_array_next(&cursor)) != NULL) {
            if (elem[0] == '{') {
                unsandbox_image_t *im = &list->images[list->count++];
                im->id = extract_json_string(elem, "id");
                im->name = extract_json_string(elem, "name");
                im->description = extract_json_string(elem, "description");
                im->visibility = extract_json_string(elem, "visibility");
                im->source_type = extract_json_string(elem, "source_type");
                im->source_id = extract_json_string(elem, "source_id");
                im->owner_api_key = extract_json_string(elem, "owner_api_key");
                im->locked = extract_json_bool(elem, "locked") == 1;
                im->created_at = json_time_field(elem, "created_at");
                im->size_bytes = extract_json_number(elem, "size_bytes");
            }
            free(elem);
        }
    }

    free(response.data);
    return list;
}

unsandbox_image_t *unsandbox_image_get(
    const char *image_id,
    const char *public_key, const char *secret_key) {

    if (!image_id) {
        set_last_error("Image ID is required");
        return NULL;
    }
    if (!is_safe_path_segment(image_id)) {
        set_last_error("Invalid image id (allowed: A-Z a-z 0-9 . _ -)");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char url[1024];
    char path[512];
    if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/images/%s", image_id) != 0) {
        set_last_error("Request URL too long");
        free_credentials(creds);
        return NULL;
    }

    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        set_last_error("Failed to initialize curl");
        free_credentials(creds);
        return NULL;
    }

    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        curl_easy_cleanup(curl);
        set_last_error("Out of memory");
        free_credentials(creds);
        return NULL;
    }

    struct curl_slist *headers = NULL;
    headers = add_hmac_auth_headers(headers, creds, "GET", path, NULL);

    curl_easy_setopt(curl, CURLOPT_URL, url);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

    CURLcode res = un_signed_perform(curl, headers, creds);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);
    free_credentials(creds);

    if (res != CURLE_OK || http_code != 200) {
        set_last_error("Failed to get image: HTTP %ld", http_code);
        free(response.data);
        return NULL;
    }

    unsandbox_image_t *image = calloc(1, sizeof(unsandbox_image_t));
    if (!image) {
        set_last_error("Out of memory");
        free(response.data);
        return NULL;
    }

    image->id = extract_json_string(response.data, "id");
    image->name = extract_json_string(response.data, "name");
    image->description = extract_json_string(response.data, "description");
    image->visibility = extract_json_string(response.data, "visibility");
    image->source_type = extract_json_string(response.data, "source_type");
    image->source_id = extract_json_string(response.data, "source_id");
    image->owner_api_key = extract_json_string(response.data, "owner_api_key");
    image->locked = extract_json_bool(response.data, "locked") == 1;
    image->created_at = json_time_field(response.data, "created_at");
    image->size_bytes = extract_json_number(response.data, "size_bytes");

    free(response.data);
    return image;
}

// ID from a publish response: "id" / "image_id" on a synchronous 200/201,
// or "job_id" when the API answers 202 Accepted and publishes asynchronously
// ({"job_id":"job-...","status":"pending"}). NULL when none is present.
static char *image_publish_result_id(const char *json) {
    char *id = extract_json_string(json, "id");
    if (!id) id = extract_json_string(json, "image_id");
    if (!id) id = extract_json_string(json, "job_id");
    return id;
}

char *unsandbox_image_publish(
    const char *source_type, const char *source_id,
    const char *name, const char *description,
    const char *public_key, const char *secret_key) {

    if (!source_type || !source_id) {
        set_last_error("Source type and ID are required");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    // Use internal function
    char *result = image_publish(creds, source_type, source_id, name, description);
    free_credentials(creds);

    if (!result) {
        set_last_error("Failed to publish image");
        return NULL;
    }

    char *image_id = image_publish_result_id(result);
    free(result);
    if (!image_id) set_last_error("Publish response carried no image or job id");
    return image_id;
}

int unsandbox_image_delete(
    const char *image_id,
    const char *public_key, const char *secret_key) {

    if (!image_id) {
        set_last_error("Image ID is required");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    int result = delete_image(creds, image_id);
    free_credentials(creds);
    return result;
}

int unsandbox_image_lock(
    const char *image_id,
    const char *public_key, const char *secret_key) {

    if (!image_id) {
        set_last_error("Image ID is required");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    int result = lock_image(creds, image_id);
    free_credentials(creds);
    return result;
}

int unsandbox_image_unlock(
    const char *image_id,
    const char *public_key, const char *secret_key) {

    if (!image_id) {
        set_last_error("Image ID is required");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    int result = unlock_image(creds, image_id);
    free_credentials(creds);
    return result;
}

int unsandbox_image_set_visibility(
    const char *image_id, const char *visibility,
    const char *public_key, const char *secret_key) {

    if (!image_id || !visibility) {
        set_last_error("Image ID and visibility are required");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    int result = set_image_visibility(creds, image_id, visibility);
    free_credentials(creds);
    return result;
}

int unsandbox_image_grant_access(
    const char *image_id, const char *trusted_api_key,
    const char *public_key, const char *secret_key) {

    if (!image_id || !trusted_api_key) {
        set_last_error("Image ID and trusted API key are required");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    int result = grant_image_access(creds, image_id, trusted_api_key);
    free_credentials(creds);
    return result;
}

int unsandbox_image_revoke_access(
    const char *image_id, const char *trusted_api_key,
    const char *public_key, const char *secret_key) {

    if (!image_id || !trusted_api_key) {
        set_last_error("Image ID and trusted API key are required");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    int result = revoke_image_access(creds, image_id, trusted_api_key);
    free_credentials(creds);
    return result;
}

char **unsandbox_image_list_trusted(
    const char *image_id, size_t *count,
    const char *public_key, const char *secret_key) {

    if (!image_id || !count) {
        set_last_error("Image ID and count pointer are required");
        return NULL;
    }

    *count = 0;

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char *result = list_image_trusted(creds, image_id);
    free_credentials(creds);

    if (!result) {
        set_last_error("Failed to list trusted keys");
        return NULL;
    }

    size_t key_count = 0;
    char **keys = un_json_string_array(result, "trusted_keys", &key_count);
    *count = key_count;
    free(result);
    return keys;
}

int unsandbox_image_transfer(
    const char *image_id, const char *to_api_key,
    const char *public_key, const char *secret_key) {

    if (!image_id || !to_api_key) {
        set_last_error("Image ID and destination API key are required");
        return -1;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return -1;
    }

    int result = transfer_image(creds, image_id, to_api_key);
    free_credentials(creds);
    return result;
}

char *unsandbox_image_spawn(
    const char *image_id, const char *name, const char *ports,
    const char *bootstrap, const char *network_mode,
    const char *public_key, const char *secret_key) {

    if (!image_id) {
        set_last_error("Image ID is required");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char *result = spawn_from_image(creds, image_id, name, ports, bootstrap, network_mode);
    free_credentials(creds);

    if (!result) {
        set_last_error("Failed to spawn from image");
        return NULL;
    }

    /* POST /images/:id/spawn answers {"service_id", ...}; "id" is legacy */
    char *service_id = extract_json_string(result, "service_id");
    if (!service_id) {
        service_id = extract_json_string(result, "id");
    }
    free(result);
    if (!service_id) {
        set_last_error("Spawn response missing service_id");
    }
    return service_id;
}

char *unsandbox_image_clone(
    const char *image_id, const char *name, const char *description,
    const char *public_key, const char *secret_key) {

    if (!image_id) {
        set_last_error("Image ID is required");
        return NULL;
    }

    UnsandboxCredentials *creds = get_credentials(public_key, secret_key, -1);
    if (!creds) {
        set_last_error("No credentials available");
        return NULL;
    }

    char *result = clone_image(creds, image_id, name, description);
    free_credentials(creds);

    if (!result) {
        set_last_error("Failed to clone image");
        return NULL;
    }

    char *cloned_id = extract_json_string(result, "id");
    free(result);
    return cloned_id;
}

/* ============================================================================
 * Memory Management for Images
 * ============================================================================ */

void unsandbox_free_image(unsandbox_image_t *image) {
    if (!image) return;
    free(image->id);
    free(image->name);
    free(image->description);
    free(image->visibility);
    free(image->source_type);
    free(image->source_id);
    free(image->owner_api_key);
    free(image);
}

void unsandbox_free_image_list(unsandbox_image_list_t *images) {
    if (!images) return;
    for (size_t i = 0; i < images->count; i++) {
        free(images->images[i].id);
        free(images->images[i].name);
        free(images->images[i].description);
        free(images->images[i].visibility);
        free(images->images[i].source_type);
        free(images->images[i].source_id);
        free(images->images[i].owner_api_key);
    }
    free(images->images);
    free(images);
}

void unsandbox_free_trusted_keys(char **keys, size_t count) {
    if (!keys) return;
    for (size_t i = 0; i < count; i++) {
        free(keys[i]);
    }
    free(keys);
}

/* Utility */
const char *unsandbox_last_error(void) {
    return unsandbox_error_buffer[0] ? unsandbox_error_buffer : NULL;
}
#endif /* UNSANDBOX_LIBRARY - end of library API */

#ifndef UNSANDBOX_LIBRARY
// Remove the global --os OS / --os=OS flag from argv (any position, any subcommand)
// and validate it before any request is made. Returns 0 on success, 1 on error.
static int extract_os_flag(int *argc, char *argv[]) {
    int out = 1;
    for (int i = 1; i < *argc; i++) {
        const char *val;
        if (strcmp(argv[i], "--os") == 0) {
            if (i + 1 >= *argc) {
                fprintf(stderr, "Error: --os requires a value: linux or freebsd\n");
                return 1;
            }
            val = argv[++i];
        } else if (strncmp(argv[i], "--os=", 5) == 0) {
            val = argv[i] + 5;
        } else {
            argv[out++] = argv[i];
            continue;
        }
        if (strcasecmp(val, "linux") == 0) {
            g_target_os = "linux";
        } else if (strcasecmp(val, "freebsd") == 0) {
            g_target_os = "freebsd";
        } else {
            fprintf(stderr, "Error: invalid --os '%s' (expected linux or freebsd)\n", val);
            return 1;
        }
    }
    *argc = out;
    argv[out] = NULL;
    return 0;
}

// Remove the global --account N / --account=N flag from argv (any position, any subcommand)
// and validate it before subcommand dispatch. Returns 0 on success, 1 on error.
static int extract_account_flag(int *argc, char *argv[], int *out_index) {
    int out = 1;
    for (int i = 1; i < *argc; i++) {
        const char *val;
        if (strcmp(argv[i], "--account") == 0) {
            if (i + 1 >= *argc) {
                fprintf(stderr, "Error: --account requires a non-negative integer index (got '')\n");
                return 1;
            }
            val = argv[++i];
        } else if (strncmp(argv[i], "--account=", 10) == 0) {
            val = argv[i] + 10;
        } else {
            argv[out++] = argv[i];
            continue;
        }
        if (parse_account_index(val, out_index) != 0) {
            fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n", val);
            return 1;
        }
    }
    *argc = out;
    argv[out] = NULL;
    return 0;
}

// Free the strings held by an InputFile / EnvVar array and reset the count.
static void cli_free_input_files(struct InputFile *files, int *count) {
    for (int k = 0; k < *count; k++) {
        free(files[k].filename);
        free(files[k].content_base64);
        files[k].filename = NULL;
        files[k].content_base64 = NULL;
    }
    *count = 0;
}

static void cli_free_env_vars(struct EnvVar *vars, int *count) {
    for (int k = 0; k < *count; k++) {
        free(vars[k].key);
        free(vars[k].value);
        vars[k].key = NULL;
        vars[k].value = NULL;
    }
    *count = 0;
}

int main(int argc, char *argv[]) {
    // Disable stdout buffering for real-time output
    setvbuf(stdout, NULL, _IONBF, 0);

    int cli_account_index = -1;          // --account flag (-1 = use env or default)
    if (extract_os_flag(&argc, argv) != 0) return 1;
    if (extract_account_flag(&argc, argv, &cli_account_index) != 0) return 1;

    // un --version / un -V: print the SDK version and exit (no credentials needed)
    if (argc >= 2 && (strcmp(argv[1], "--version") == 0 || strcmp(argv[1], "-V") == 0)) {
        printf("un %s\n", unsandbox_version());
        return 0;
    }

    const char *filename = NULL;
    const char *cli_public_key = NULL;   // -p flag
    const char *cli_secret_key = NULL;   // -k flag
    const char *artifact_dir = NULL;
    const char *network_mode = NULL;
    const char *shell = NULL;  // -s/--shell for language
    int vcpu = 0;  // 0 = default (1), valid values: 1, 2, 4, 8
    int ttl = 0;   // 0 = default (60s), valid values: 1-900
    int save_artifacts = 0;
    int skip_confirm = 0;  // -y flag to skip large upload confirmation

    struct InputFile input_files[MAX_INPUT_FILES];
    int input_file_count = 0;
    long total_input_size = 0;  // Track total input file size

    struct EnvVar env_vars[MAX_ENV_VARS];
    int env_var_count = 0;

    // Check for key command first
    if (argc >= 2 && strcmp(argv[1], "key") == 0) {
        int do_buy_credit = 0;
        int do_rotate = 0;
        int do_free = 0;
        const char *free_email = NULL;
        const char *rotate_otp = NULL;
        const char *buy_amount = NULL;
        const char *buy_coin = NULL;
        int buy_poll = 0;
        int buy_json = 0;

        // Parse options
        for (int i = 2; i < argc; i++) {
            if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
                i++;
                cli_public_key = argv[i];
            } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
                i++;
                cli_secret_key = argv[i];
            } else if (strcmp(argv[i], "--account") == 0) {
                if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                    fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    return 1;
                }
                i++;
            } else if (strcmp(argv[i], "--buy-credit") == 0) {
                do_buy_credit = 1;
            } else if (strcmp(argv[i], "--buy") == 0 || strcmp(argv[i], "--topup") == 0) {
                if (i + 1 >= argc || !argv[i + 1][0]) {
                    fprintf(stderr, "Error: %s requires an amount in USD (e.g. %s 20)\n", argv[i], argv[i]);
                    return 1;
                }
                i++;
                buy_amount = argv[i];
            } else if (strcmp(argv[i], "--coin") == 0) {
                if (i + 1 >= argc || !argv[i + 1][0]) {
                    fprintf(stderr, "Error: --coin requires CARD, LTC, XMR, DOGE or BTC\n");
                    return 1;
                }
                i++;
                buy_coin = argv[i];
            } else if (strcmp(argv[i], "--poll") == 0) {
                buy_poll = 1;
            } else if (strcmp(argv[i], "--json") == 0) {
                buy_json = 1;
            } else if (strcmp(argv[i], "--rotate") == 0) {
                do_rotate = 1;
            } else if (strcmp(argv[i], "--otp") == 0 && i + 1 < argc) {
                i++;
                rotate_otp = argv[i];
            } else if (strcmp(argv[i], "--free") == 0) {
                do_free = 1;
            } else if (strcmp(argv[i], "--email") == 0) {
                if (i + 1 >= argc || !argv[i + 1][0]) {
                    fprintf(stderr, "Error: --email requires an address\n");
                    return 1;
                }
                i++;
                free_email = argv[i];
            } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
                print_usage(argv[0]);
                return 0;
            } else {
                fprintf(stderr, "Error: Unknown option for key: %s\n", argv[i]);
                return 1;
            }
        }

        if (free_email && !do_free) {
            fprintf(stderr, "Error: --email only applies to --free\n");
            return 1;
        }
        if (!buy_amount && (buy_coin || buy_poll || buy_json)) {
            fprintf(stderr, "Error: --coin, --poll and --json only apply to --buy/--topup\n");
            return 1;
        }
        if (buy_amount && (do_free || do_buy_credit || do_rotate)) {
            fprintf(stderr, "Error: --buy cannot be combined with --free, --buy-credit or --rotate\n");
            return 1;
        }

        // --buy AMOUNT [--coin COIN] [--poll] [--json]: invoice via the portal.
        // Only the public key is used (CARD needs one; crypto may go without).
        if (buy_amount) {
            UnsandboxCredentials *bc = get_credentials(cli_public_key, cli_secret_key, cli_account_index);
            const char *pk = (bc && bc->public_key && bc->public_key[0]) ? bc->public_key : NULL;
            curl_global_init(CURL_GLOBAL_DEFAULT);
            int ret = key_buy_credit(buy_amount, buy_coin, pk, buy_poll, buy_json);
            curl_global_cleanup();
            free_credentials(bc);
            return ret;
        }

        // --free [--email ADDR]: mint a free key; needs no existing credentials
        if (do_free) {
            if (do_buy_credit || do_rotate) {
                fprintf(stderr, "Error: --free cannot be combined with --buy-credit or --rotate\n");
                return 1;
            }
            curl_global_init(CURL_GLOBAL_DEFAULT);
            int ret = key_free_bootstrap(free_email);
            curl_global_cleanup();
            return ret;
        }

        // Get credentials (priority: flags > env > file with --account)
        UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);

        if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
            fprintf(stderr, "Error: API credentials required.\n");
            fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
            fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
            fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            free_credentials(creds);
            return 1;
        }

        // Handle --buy-credit: validate portal URL, percent-encode public key, launch without shell
        if (do_buy_credit) {
            if (creds->public_key) {
                char *buy_credit_url = build_key_buy_credit_url(PORTAL_BASE, creds->public_key);
                if (!buy_credit_url) {
                    fprintf(stderr, "Error: Invalid portal URL or public key for --buy-credit\n");
                    free_credentials(creds);
                    return 1;
                }
                printf("Opening buy credit page in browser...\n");
                printf("If browser doesn't open, visit: %s\n", buy_credit_url);
                launch_browser_url(buy_credit_url);
                free(buy_credit_url);
                free_credentials(creds);
                return 0;
            }
        }

        // --rotate [--otp CODE]: rotate this key's secret (sudo OTP)
        if (do_rotate) {
            curl_global_init(CURL_GLOBAL_DEFAULT);
            int ret = rotate_api_key_secret(creds, rotate_otp, cli_public_key, cli_secret_key, cli_account_index);
            curl_global_cleanup();
            free_credentials(creds);
            return ret;
        }

        // Default: validate key using HMAC authentication
        curl_global_init(CURL_GLOBAL_DEFAULT);
        int ret = validate_api_key(creds);
        curl_global_cleanup();
        free_credentials(creds);
        return ret;
    }

    // Check for languages command
    if (argc >= 2 && strcmp(argv[1], "languages") == 0) {
        int json_output = 0;

        // Parse options
        for (int i = 2; i < argc; i++) {
            if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
                i++;
                cli_public_key = argv[i];
            } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
                i++;
                cli_secret_key = argv[i];
            } else if (strcmp(argv[i], "--account") == 0) {
                if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                    fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    return 1;
                }
                i++;
            } else if (strcmp(argv[i], "--json") == 0) {
                json_output = 1;
            } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
                fprintf(stderr, "Usage: %s languages [options]\n\n", argv[0]);
                fprintf(stderr, "List all available languages for code execution.\n\n");
                fprintf(stderr, "Options:\n");
                fprintf(stderr, "  --json    Output as JSON array (for scripts)\n");
                fprintf(stderr, "  -p KEY    Public key\n");
                fprintf(stderr, "  -k KEY    Secret key\n");
                fprintf(stderr, "  -h        Show this help\n");
                return 0;
            }
        }

        // Get credentials
        UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);

        if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
            fprintf(stderr, "Error: API credentials required.\n");
            fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
            fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
            fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            free_credentials(creds);
            return 1;
        }

        curl_global_init(CURL_GLOBAL_DEFAULT);
        int ret = list_languages_cli(creds, json_output);
        curl_global_cleanup();
        free_credentials(creds);
        return ret;
    }

    // Check for snapshot command
    if (argc >= 2 && strcmp(argv[1], "snapshot") == 0) {
        const char *snapshot_id = NULL;
        const char *clone_type = NULL;
        const char *clone_name = NULL;
        const char *clone_shell = NULL;
        const char *clone_ports = NULL;
        int do_list = 0;
        int do_info = 0;
        int do_delete = 0;
        int do_restore = 0;
        int do_lock = 0;
        int do_unlock = 0;
        int do_clone = 0;
        int show_help = 0;

        // Parse snapshot-specific args
        for (int i = 2; i < argc; i++) {
            if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
                i++;
                cli_public_key = argv[i];
            } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
                i++;
                cli_secret_key = argv[i];
            } else if (strcmp(argv[i], "--account") == 0) {
                if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                    fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    return 1;
                }
                i++;
            } else if (strcmp(argv[i], "-l") == 0 || strcmp(argv[i], "--list") == 0) {
                do_list = 1;
            } else if (strcmp(argv[i], "--info") == 0 && i + 1 < argc) {
                do_info = 1;
                i++;
                snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--delete") == 0 && i + 1 < argc) {
                do_delete = 1;
                i++;
                snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--restore") == 0) {
                if (i + 1 >= argc || argv[i + 1][0] == '\0' || argv[i + 1][0] == '-') {
                    fprintf(stderr, "Error: --restore requires a snapshot ID\n");
                    return 1;
                }
                do_restore = 1;
                i++;
                snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--lock") == 0 && i + 1 < argc) {
                do_lock = 1;
                i++;
                snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--unlock") == 0 && i + 1 < argc) {
                do_unlock = 1;
                i++;
                snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--clone") == 0 && i + 1 < argc) {
                do_clone = 1;
                i++;
                snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--type") == 0 && i + 1 < argc) {
                i++;
                clone_type = argv[i];
            } else if (strcmp(argv[i], "--name") == 0 && i + 1 < argc) {
                i++;
                clone_name = argv[i];
            } else if (strcmp(argv[i], "--shell") == 0 && i + 1 < argc) {
                i++;
                clone_shell = argv[i];
            } else if (strcmp(argv[i], "--ports") == 0 && i + 1 < argc) {
                i++;
                clone_ports = argv[i];
            } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
                show_help = 1;
            } else if (argv[i][0] == '-') {
                fprintf(stderr, "Unknown option: %s\n", argv[i]);
                print_usage(argv[0]);
                return 1;
            }
        }

        if (show_help) {
            print_usage(argv[0]);
            return 0;
        }

        // Get credentials
        UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);
        if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
            fprintf(stderr, "Error: API credentials required.\n");
            fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
            fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
            fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            free_credentials(creds);
            return 1;
        }

        curl_global_init(CURL_GLOBAL_DEFAULT);
        int ret = 0;

        if (do_list) {
            ret = list_snapshots(creds);
        } else if (do_info) {
            ret = get_snapshot_info(creds, snapshot_id);
        } else if (do_delete) {
            ret = delete_snapshot(creds, snapshot_id);
        } else if (do_restore) {
            ret = restore_from_snapshot(creds, snapshot_id, "Snapshot");
        } else if (do_lock) {
            ret = lock_snapshot(creds, snapshot_id);
        } else if (do_unlock) {
            ret = unlock_snapshot(creds, snapshot_id);
        } else if (do_clone) {
            if (!clone_type) {
                fprintf(stderr, "Error: --type required for --clone (session or service)\n");
                curl_global_cleanup();
                free_credentials(creds);
                return 1;
            }
            if (strcmp(clone_type, "session") != 0 && strcmp(clone_type, "service") != 0) {
                fprintf(stderr, "Error: --type must be 'session' or 'service'\n");
                curl_global_cleanup();
                free_credentials(creds);
                return 1;
            }
            ret = clone_snapshot(creds, snapshot_id, clone_type, clone_name, clone_shell, clone_ports);
        } else {
            fprintf(stderr, "Error: No snapshot action specified. Use --list, --info, --delete, --restore, --lock, --unlock, or --clone\n");
            print_usage(argv[0]);
            curl_global_cleanup();
            free_credentials(creds);
            return 1;
        }

        curl_global_cleanup();
        free_credentials(creds);
        return ret;
    }

    // Check for image command
    if (argc >= 2 && strcmp(argv[1], "image") == 0) {
        const char *image_id = NULL;
        const char *visibility = NULL;
        const char *spawn_name = NULL;
        const char *spawn_ports = NULL;
        const char *source_type = NULL;
        const char *list_filter = NULL;
        const char *target_key = NULL;
        const char *description = NULL;
        int do_list = 0;
        int do_grant = 0;
        int do_revoke = 0;
        int do_trusted = 0;
        int do_transfer = 0;
        int do_info = 0;
        int do_delete = 0;
        int do_lock = 0;
        int do_unlock = 0;
        int do_publish = 0;
        int do_visibility = 0;
        int do_spawn = 0;
        int do_clone = 0;
        int show_help = 0;

        // Parse image-specific args
        for (int i = 2; i < argc; i++) {
            if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
                i++;
                cli_public_key = argv[i];
            } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
                i++;
                cli_secret_key = argv[i];
            } else if (strcmp(argv[i], "--account") == 0) {
                if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                    fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    return 1;
                }
                i++;
            } else if (strcmp(argv[i], "-l") == 0 || strcmp(argv[i], "--list") == 0) {
                do_list = 1;
            } else if (strcmp(argv[i], "--owned") == 0) {
                do_list = 1;
                list_filter = "owned";
            } else if (strcmp(argv[i], "--shared") == 0) {
                do_list = 1;
                list_filter = "shared";
            } else if (strcmp(argv[i], "--public") == 0) {
                do_list = 1;
                list_filter = "public";
            } else if (strcmp(argv[i], "--grant") == 0 && i + 2 < argc) {
                do_grant = 1;
                image_id = argv[++i];
                target_key = argv[++i];
            } else if (strcmp(argv[i], "--revoke") == 0 && i + 2 < argc) {
                do_revoke = 1;
                image_id = argv[++i];
                target_key = argv[++i];
            } else if (strcmp(argv[i], "--transfer") == 0 && i + 2 < argc) {
                do_transfer = 1;
                image_id = argv[++i];
                target_key = argv[++i];
            } else if (strcmp(argv[i], "--trusted") == 0 && i + 1 < argc) {
                do_trusted = 1;
                image_id = argv[++i];
            } else if (strcmp(argv[i], "--description") == 0 && i + 1 < argc) {
                description = argv[++i];
            } else if (strcmp(argv[i], "--info") == 0 && i + 1 < argc) {
                do_info = 1;
                i++;
                image_id = argv[i];
            } else if (strcmp(argv[i], "--delete") == 0 && i + 1 < argc) {
                do_delete = 1;
                i++;
                image_id = argv[i];
            } else if (strcmp(argv[i], "--lock") == 0 && i + 1 < argc) {
                do_lock = 1;
                i++;
                image_id = argv[i];
            } else if (strcmp(argv[i], "--unlock") == 0 && i + 1 < argc) {
                do_unlock = 1;
                i++;
                image_id = argv[i];
            } else if (strcmp(argv[i], "--publish") == 0 && i + 1 < argc) {
                do_publish = 1;
                i++;
                image_id = argv[i];  // This is actually the source ID (service/snapshot)
            } else if (strcmp(argv[i], "--visibility") == 0 && i + 2 < argc) {
                do_visibility = 1;
                i++;
                image_id = argv[i];
                i++;
                visibility = argv[i];
            } else if (strcmp(argv[i], "--spawn") == 0 && i + 1 < argc) {
                do_spawn = 1;
                i++;
                image_id = argv[i];
            } else if (strcmp(argv[i], "--clone") == 0 && i + 1 < argc) {
                do_clone = 1;
                i++;
                image_id = argv[i];
            } else if (strcmp(argv[i], "--name") == 0 && i + 1 < argc) {
                i++;
                spawn_name = argv[i];
            } else if (strcmp(argv[i], "--ports") == 0 && i + 1 < argc) {
                i++;
                spawn_ports = argv[i];
            } else if (strcmp(argv[i], "--source-type") == 0 && i + 1 < argc) {
                i++;
                source_type = argv[i];
            } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
                show_help = 1;
            } else if (argv[i][0] == '-') {
                fprintf(stderr, "Unknown option: %s\n", argv[i]);
                print_usage(argv[0]);
                return 1;
            }
        }

        if (show_help) {
            print_usage(argv[0]);
            return 0;
        }

        // Get credentials
        UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);
        if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
            fprintf(stderr, "Error: API credentials required.\n");
            fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
            fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
            fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            free_credentials(creds);
            return 1;
        }

        curl_global_init(CURL_GLOBAL_DEFAULT);
        int ret = 0;

        if (do_grant) {
            ret = grant_image_access(creds, image_id, target_key);
            if (ret == 0) printf("Access granted to %s on image %s\n", target_key, image_id);
        } else if (do_revoke) {
            ret = revoke_image_access(creds, image_id, target_key);
            if (ret == 0) printf("Access revoked from %s on image %s\n", target_key, image_id);
        } else if (do_transfer) {
            ret = transfer_image(creds, image_id, target_key);
            if (ret == 0) printf("Image %s transferred to %s\n", image_id, target_key);
        } else if (do_trusted) {
            char *response = list_image_trusted(creds, image_id);
            if (response) {
                printf("%s\n", response);
                free(response);
            } else {
                fprintf(stderr, "Error: Failed to list trusted keys for image\n");
                ret = 1;
            }
        } else if (do_list) {
            char *response = list_images(creds, list_filter);
            if (response) {
                // Parse and display image list from JSON response. Each image is
                // bounded to its own {...} (string-aware), so an absent/null field
                // never steals a value from the next image and ']' or '}' inside a
                // string never ends the list early.
                const char *arr = json_find_array(response, "images");
                int count = 0;
                if (arr) {
                    const char *q = json_skip_ws(arr);
                    while (*q && *q != ']') {
                        if (*q == '{') {
                            const char *e = json_skip_value(q);
                            if (e <= q || e[-1] != '}') break;
                            count++;
                            q = e;
                        } else {
                            const char *e = (*q == ',') ? q + 1 : json_skip_value(q);
                            q = (e == q) ? q + 1 : e;
                        }
                        q = json_skip_ws(q);
                    }
                }

                if (count == 0) {
                    printf("No images found.\n");
                } else {
                    printf("%-40s %-20s %-10s %-8s %-10s\n", "ID", "NAME", "VISIBILITY", "LOCKED", "SOURCE");
                    printf("%-40s %-20s %-10s %-8s %-10s\n", "----------------------------------------",
                           "--------------------", "----------", "--------", "----------");

                    const char *pos = json_skip_ws(arr);
                    while (*pos && *pos != ']') {
                        if (*pos != '{') {
                            const char *e = (*pos == ',') ? pos + 1 : json_skip_value(pos);
                            pos = json_skip_ws((e == pos) ? pos + 1 : e);
                            continue;
                        }
                        const char *obj_end = json_skip_value(pos);
                        if (obj_end <= pos || obj_end[-1] != '}') break;

                        size_t obj_len = (size_t)(obj_end - pos);
                        char *obj = malloc(obj_len + 1);
                        if (!obj) {
                            fprintf(stderr, "Error: out of memory\n");
                            ret = 1;
                            break;
                        }
                        memcpy(obj, pos, obj_len);
                        obj[obj_len] = '\0';

                        // Top-level fields of this image only
                        size_t vlen = 0;
                        const char *v;
                        char *fields[4] = {NULL, NULL, NULL, NULL};
                        static const char *field_keys[4] = {"id", "name", "visibility", "source_type"};
                        for (int f = 0; f < 4; f++) {
                            v = json_top_value(obj, field_keys[f], &vlen);
                            if (v && *v == '"' && vlen >= 2)
                                fields[f] = json_unescape_range(v + 1, v + vlen - 1);
                        }
                        v = json_top_value(obj, "locked", &vlen);
                        int locked = (v && vlen == 4 && strncmp(v, "true", 4) == 0);

                        printf("%-40s %-20s %-10s %-8s %-10s\n",
                               fields[0] ? fields[0] : "",
                               fields[1] ? fields[1] : "",
                               fields[2] ? fields[2] : "",
                               locked ? "yes" : "no",
                               fields[3] ? fields[3] : "");

                        for (int f = 0; f < 4; f++) free(fields[f]);
                        free(obj);
                        pos = json_skip_ws(obj_end);
                    }
                }
                free(response);
            } else {
                fprintf(stderr, "Error: Failed to list images\n");
                ret = 1;
            }
        } else if (do_info) {
            char *response = get_image(creds, image_id);
            if (response) {
                printf("%s\n", response);
                free(response);
            } else {
                fprintf(stderr, "Error: Failed to get image info\n");
                ret = 1;
            }
        } else if (do_delete) {
            ret = delete_image(creds, image_id);
            if (ret == 0) {
                printf("Image deleted: %s\n", image_id);
            }
        } else if (do_lock) {
            ret = lock_image(creds, image_id);
            if (ret == 0) {
                printf("Image locked: %s\n", image_id);
            }
        } else if (do_unlock) {
            ret = unlock_image(creds, image_id);
            if (ret == 0) {
                printf("Image unlocked: %s\n", image_id);
            }
        } else if (do_visibility) {
            if (!visibility || (strcmp(visibility, "private") != 0 &&
                               strcmp(visibility, "unlisted") != 0 &&
                               strcmp(visibility, "public") != 0)) {
                fprintf(stderr, "Error: visibility must be 'private', 'unlisted', or 'public'\n");
                ret = 1;
            } else {
                ret = set_image_visibility(creds, image_id, visibility);
                if (ret == 0) {
                    printf("Image visibility set to %s: %s\n", visibility, image_id);
                }
            }
        } else if (do_spawn) {
            char *result = spawn_from_image(creds, image_id, spawn_name, spawn_ports, NULL, NULL);
            if (result) {
                printf("%s\n", result);
                free(result);
            } else {
                fprintf(stderr, "Error: Failed to spawn from image\n");
                ret = 1;
            }
        } else if (do_publish) {
            if (!source_type) {
                fprintf(stderr, "Error: --source-type required for --publish (service or snapshot)\n");
                ret = 1;
            } else {
                char *result = image_publish(creds, source_type, image_id, spawn_name, description);
                if (result) {
                    printf("Image published: %s\n", result);
                    free(result);
                } else {
                    fprintf(stderr, "Error: Failed to publish image\n");
                    ret = 1;
                }
            }
        } else if (do_clone) {
            char *result = clone_image(creds, image_id, spawn_name, description);
            if (result) {
                printf("Image cloned: %s\n", result);
                free(result);
            } else {
                fprintf(stderr, "Error: Failed to clone image\n");
                ret = 1;
            }
        } else {
            fprintf(stderr, "Error: No image action specified. Use --list, --owned, --shared, --public, --info, --delete, --lock, --unlock, --visibility, --spawn, --publish, --clone, --grant, --revoke, --trusted, or --transfer\n");
            print_usage(argv[0]);
            ret = 1;
        }

        curl_global_cleanup();
        free_credentials(creds);
        return ret;
    }

    // Check for service command first
    if (argc >= 2 && strcmp(argv[1], "service") == 0) {
        const char *service_name = NULL;
        const char *service_ports = NULL;
        const char *service_domains = NULL;
        const char *service_type = NULL;
        const char *golden_image = NULL;
        const char *service_bootstrap = NULL;
        const char *bootstrap_file = NULL;
        const char *service_id = NULL;
        struct InputFile service_input_files[MAX_INPUT_FILES];
        int service_input_file_count = 0;
        int show_help = 0;
        int do_list = 0;
        int do_info = 0;
        int do_tail = 0;
        int do_logs = 0;
        int do_download_logs = 0;
        const char *download_logs_file = NULL;
        int do_freeze = 0;
        int do_unfreeze = 0;
        int do_adopt = 0;
        int do_destroy = 0;
        int do_lock = 0;
        int do_unlock = 0;
        int do_auto_unfreeze = 0;
        int do_no_auto_unfreeze = 0;
        int do_set_unfreeze_on_demand = 0;
        int set_unfreeze_on_demand_val = 0;
        int do_show_freeze_page = 0;
        int do_no_show_freeze_page = 0;
        int do_resize = 0;
        int do_redeploy = 0;
        int do_execute = 0;
        const char *execute_command = NULL;
        int execute_timeout = 30000;  // Default 30 seconds
        int do_dump_bootstrap = 0;
        const char *dump_bootstrap_file = NULL;
        int do_snapshot = 0;
        int do_restore = 0;
        const char *restore_snapshot_id = NULL;
        const char *snapshot_name = NULL;
        int hot_snapshot = 0;
        int do_add_domain = 0;
        int do_remove_domain = 0;
        int do_set_domains = 0;
        int create_unfreeze_on_demand = 0;  // For --unfreeze-on-demand flag on create
        int do_fork = 0;
        int fork_start = -1;               // --no-start sends "start": false
        int do_cron = 0;
        int do_cron_set = 0;
        int do_cron_sync = 0;
        int do_cron_clear = 0;
        const char *cron_schedule = NULL;
        const char *cron_command = NULL;
        int max_unattended = -1;           // -1 = omit
        int service_json = 0;              // --json: raw JSON for --fork / --cron*

        // Environment variables for service create
        char *service_env_content = NULL;  // Accumulated env vars (KEY=VALUE\n...)
        size_t service_env_size = 0;
        size_t service_env_capacity = 0;
        const char *service_env_file = NULL;  // --env-file path

        // Env subcommand: un service env status|set|export|delete <name>
        const char *env_subcommand = NULL;
        const char *env_target_id = NULL;

        // Parse service-specific args (flags like session)
        for (int i = 2; i < argc; i++) {
            // Check for "env" subcommand: un service env <action> <id>
            if (strcmp(argv[i], "env") == 0 && i + 2 < argc) {
                env_subcommand = argv[i + 1];  // status, set, export, delete
                env_target_id = argv[i + 2];   // service name/id
                i += 2;
                // Continue parsing for --env-file in case of "set"
                continue;
            }
            if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
                i++;
                cli_public_key = argv[i];
            } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
                i++;
                cli_secret_key = argv[i];
            } else if (strcmp(argv[i], "--account") == 0) {
                if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                    fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    return 1;
                }
                i++;
            } else if ((strcmp(argv[i], "-n") == 0 || strcmp(argv[i], "--network") == 0) && i + 1 < argc) {
                i++;
                network_mode = argv[i];
            } else if (strcmp(argv[i], "--fork") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --fork requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_fork = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--no-start") == 0) {
                fork_start = 0;
            } else if (strcmp(argv[i], "--json") == 0) {
                service_json = 1;
            } else if (strcmp(argv[i], "--cron") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --cron requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_cron = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--cron-set") == 0) {
                if (i + 3 >= argc) {
                    fprintf(stderr, "Error: usage: %s service --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N]\n", argv[0]);
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_cron_set = 1;
                service_id = argv[++i];
                cron_schedule = argv[++i];
                cron_command = argv[++i];
            } else if (strcmp(argv[i], "--cron-sync") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --cron-sync requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_cron_sync = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--cron-clear") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --cron-clear requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_cron_clear = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--max-unattended") == 0) {
                if (i + 1 >= argc || un_parse_int_range(argv[i + 1], 1, 100, &max_unattended) != 0) {
                    fprintf(stderr, "Error: --max-unattended must be an integer between 1 and 100 (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                i++;
            } else if (strcmp(argv[i], "--name") == 0 && i + 1 < argc) {
                i++;
                service_name = argv[i];
            } else if (strcmp(argv[i], "--ports") == 0 && i + 1 < argc) {
                i++;
                service_ports = argv[i];
            } else if (strcmp(argv[i], "--domains") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --domains requires a value\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                i++;
                service_domains = argv[i];
            } else if (strcmp(argv[i], "--type") == 0 && i + 1 < argc) {
                i++;
                service_type = argv[i];
            } else if (strcmp(argv[i], "--golden-image") == 0 && i + 1 < argc) {
                i++;
                golden_image = argv[i];
            } else if (strcmp(argv[i], "--bootstrap") == 0 && i + 1 < argc) {
                i++;
                service_bootstrap = argv[i];
            } else if (strcmp(argv[i], "--bootstrap-file") == 0 && i + 1 < argc) {
                i++;
                bootstrap_file = argv[i];
            } else if (strcmp(argv[i], "-f") == 0 || strcmp(argv[i], "--file") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: %s requires a file path\n", argv[i]);
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    return 1;
                }
                i++;
                if (service_input_file_count >= MAX_INPUT_FILES) {
                    fprintf(stderr, "Error: too many input files (max %d)\n", MAX_INPUT_FILES);
                    return 1;
                }
                // Read file and base64 encode
                size_t fsize;
                char *content = read_file(argv[i], &fsize);
                if (!content) {
                    fprintf(stderr, "Error: cannot read file '%s'\n", argv[i]);
                    return 1;
                }
                size_t b64_len;
                char *b64 = base64_encode((unsigned char *)content, fsize, &b64_len);
                free(content);
                if (!b64) {
                    fprintf(stderr, "Error: failed to encode file '%s'\n", argv[i]);
                    return 1;
                }
                char *fname = strdup(get_basename(argv[i]));
                if (!fname) {
                    fprintf(stderr, "Error: out of memory\n");
                    free(b64);
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    return 1;
                }
                service_input_files[service_input_file_count].filename = fname;
                service_input_files[service_input_file_count].content_base64 = b64;
                service_input_file_count++;
            } else if (strcmp(argv[i], "-F") == 0 || strcmp(argv[i], "--file-path") == 0) {
                // -F/--file-path preserves relative path (for directory structures)
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: %s requires a file path\n", argv[i]);
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    return 1;
                }
                i++;
                if (service_input_file_count >= MAX_INPUT_FILES) {
                    fprintf(stderr, "Error: too many input files (max %d)\n", MAX_INPUT_FILES);
                    return 1;
                }
                size_t fsize;
                char *content = read_file(argv[i], &fsize);
                if (!content) {
                    fprintf(stderr, "Error: cannot read file '%s'\n", argv[i]);
                    return 1;
                }
                size_t b64_len;
                char *b64 = base64_encode((unsigned char *)content, fsize, &b64_len);
                free(content);
                if (!b64) {
                    fprintf(stderr, "Error: failed to encode file '%s'\n", argv[i]);
                    return 1;
                }
                // Use full path instead of basename
                char *fname = strdup(argv[i]);
                if (!fname) {
                    fprintf(stderr, "Error: out of memory\n");
                    free(b64);
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    return 1;
                }
                service_input_files[service_input_file_count].filename = fname;
                service_input_files[service_input_file_count].content_base64 = b64;
                service_input_file_count++;
            } else if (strcmp(argv[i], "-l") == 0 || strcmp(argv[i], "--list") == 0) {
                do_list = 1;
            } else if (strcmp(argv[i], "--info") == 0 && i + 1 < argc) {
                do_info = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--tail") == 0 && i + 1 < argc) {
                do_tail = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--logs") == 0 && i + 1 < argc) {
                do_logs = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--download-logs") == 0 && i + 2 < argc) {
                do_download_logs = 1;
                i++;
                service_id = argv[i];
                i++;
                download_logs_file = argv[i];
            } else if (strcmp(argv[i], "--freeze") == 0 && i + 1 < argc) {
                do_freeze = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--unfreeze") == 0 && i + 1 < argc) {
                do_unfreeze = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--adopt") == 0 && i + 1 < argc) {
                do_adopt = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--destroy") == 0 && i + 1 < argc) {
                do_destroy = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--lock") == 0 && i + 1 < argc) {
                do_lock = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--unlock") == 0 && i + 1 < argc) {
                do_unlock = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--add-domain") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --add-domain requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_add_domain = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--remove-domain") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --remove-domain requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_remove_domain = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--set-domains") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --set-domains requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_set_domains = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--auto-unfreeze") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --auto-unfreeze requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_auto_unfreeze = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--no-auto-unfreeze") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --no-auto-unfreeze requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_no_auto_unfreeze = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--set-unfreeze-on-demand") == 0) {
                if (i + 2 >= argc) {
                    fprintf(stderr, "Error: --set-unfreeze-on-demand requires ID and true|false\n");
                    free(service_env_content);
                    return 1;
                }
                do_set_unfreeze_on_demand = 1;
                service_id = argv[++i];
                const char *val = argv[++i];
                if (strcasecmp(val, "true") == 0 || strcmp(val, "1") == 0) {
                    set_unfreeze_on_demand_val = 1;
                } else if (strcasecmp(val, "false") == 0 || strcmp(val, "0") == 0) {
                    set_unfreeze_on_demand_val = 0;
                } else {
                    fprintf(stderr, "Error: --set-unfreeze-on-demand requires true or false, got '%s'\n", val);
                    free(service_env_content);
                    return 1;
                }
            } else if (strcmp(argv[i], "--show-freeze-page") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --show-freeze-page requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_show_freeze_page = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--no-show-freeze-page") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: --no-show-freeze-page requires a service ID\n");
                    cli_free_input_files(service_input_files, &service_input_file_count);
                    free(service_env_content);
                    return 1;
                }
                do_no_show_freeze_page = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--resize") == 0 && i + 1 < argc) {
                do_resize = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--redeploy") == 0 && i + 1 < argc) {
                do_redeploy = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--execute") == 0 && i + 1 < argc) {
                do_execute = 1;
                i++;
                service_id = argv[i];
                // Command follows the ID unless options come first
                // (--execute ID -f file 'cmd'); then the first later
                // positional is the command (ticket #79)
                if (i + 1 < argc && argv[i + 1][0] != '-') {
                    i++;
                    execute_command = argv[i];
                }
            } else if ((strcmp(argv[i], "-t") == 0 || strcmp(argv[i], "--timeout") == 0) && i + 1 < argc) {
                i++;
                // Parse seconds with strtol and clamp BEFORE converting to ms so
                // the multiplication can never overflow int (0 = unlimited).
                char *tend = NULL;
                errno = 0;
                long tsec = strtol(argv[i], &tend, 10);
                if (tend == argv[i] || *tend != '\0') {
                    fprintf(stderr, "Error: --timeout requires an integer number of seconds (got '%s')\n", argv[i]);
                    return 1;
                }
                if (tsec < 0) tsec = 0;
                if (errno == ERANGE || tsec > INT_MAX / 1000) tsec = INT_MAX / 1000;
                execute_timeout = (int)tsec * 1000;  // Convert seconds to ms
            } else if (strcmp(argv[i], "--dump-bootstrap") == 0 && i + 1 < argc) {
                do_dump_bootstrap = 1;
                i++;
                service_id = argv[i];
                // Optional file argument
                if (i + 1 < argc && argv[i + 1][0] != '-') {
                    i++;
                    dump_bootstrap_file = argv[i];
                }
            } else if (strcmp(argv[i], "--dump-file") == 0) {
                if (i + 1 >= argc || argv[i + 1][0] == '\0' || argv[i + 1][0] == '-') {
                    fprintf(stderr, "Error: --dump-file requires a file path\n");
                    return 1;
                }
                i++;
                dump_bootstrap_file = argv[i];
            } else if ((strcmp(argv[i], "-v") == 0 || strcmp(argv[i], "--vcpu") == 0) && i + 1 < argc) {
                i++;
                if (un_parse_int_range(argv[i], 1, 8, &vcpu) != 0) {
                    fprintf(stderr, "Error: -v/--vcpu must be 1-8\n");
                    return 1;
                }
            } else if (strcmp(argv[i], "--snapshot") == 0 && i + 1 < argc) {
                do_snapshot = 1;
                i++;
                service_id = argv[i];
            } else if (strcmp(argv[i], "--restore") == 0 && i + 1 < argc) {
                do_restore = 1;
                i++;
                restore_snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--snapshot-name") == 0 && i + 1 < argc) {
                i++;
                snapshot_name = argv[i];
            } else if (strcmp(argv[i], "--hot") == 0) {
                hot_snapshot = 1;
            } else if (strcmp(argv[i], "--unfreeze-on-demand") == 0) {
                create_unfreeze_on_demand = 1;
            } else if ((strcmp(argv[i], "-e") == 0 || strcmp(argv[i], "--env") == 0) && i + 1 < argc) {
                // -e KEY=VALUE or --env KEY=VALUE - accumulate env vars
                i++;
                const char *env_pair = argv[i];
                // Validate format: must contain '='
                if (!strchr(env_pair, '=')) {
                    fprintf(stderr, "Error: Invalid environment variable format '%s'. Use KEY=VALUE\n", env_pair);
                    return 1;
                }
                // Add to accumulated env content
                size_t pair_len = strlen(env_pair);
                size_t needed = service_env_size + pair_len + 2;  // +1 for newline, +1 for null
                if (needed > service_env_capacity) {
                    service_env_capacity = needed > 4096 ? needed * 2 : 4096;
                    char *new_content = realloc(service_env_content, service_env_capacity);
                    if (!new_content) {
                        fprintf(stderr, "Error: Out of memory\n");
                        free(service_env_content);
                        return 1;
                    }
                    service_env_content = new_content;
                }
                memcpy(service_env_content + service_env_size, env_pair, pair_len);
                service_env_size += pair_len;
                service_env_content[service_env_size++] = '\n';
                service_env_content[service_env_size] = '\0';
            } else if (strcmp(argv[i], "--env-file") == 0 && i + 1 < argc) {
                i++;
                service_env_file = argv[i];
            } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
                show_help = 1;
            } else if (do_execute && !execute_command && argv[i][0] != '-') {
                execute_command = argv[i];
            }
        }

        if (do_execute && !execute_command) {
            fprintf(stderr, "Error: --execute requires a command: %s service --execute ID 'cmd'\n", argv[0]);
            return 1;
        }

        // Show help if requested or no action specified
        if (show_help) {
            print_usage(argv[0]);
            return 0;
        }

        // Fork / cron: check arguments before touching credentials or the network
        int fork_cron_actions = do_fork + do_cron + do_cron_set + do_cron_sync + do_cron_clear;
        if (fork_cron_actions > 1) {
            fprintf(stderr, "Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear\n");
            cli_free_input_files(service_input_files, &service_input_file_count);
            free(service_env_content);
            return 1;
        }
        if (max_unattended >= 0 && !do_cron_set && !do_cron_sync) {
            fprintf(stderr, "Error: --max-unattended applies to --cron-set or --cron-sync\n");
            cli_free_input_files(service_input_files, &service_input_file_count);
            free(service_env_content);
            return 1;
        }
        if (fork_start == 0 && !do_fork) {
            fprintf(stderr, "Error: --no-start applies to --fork\n");
            cli_free_input_files(service_input_files, &service_input_file_count);
            free(service_env_content);
            return 1;
        }
        if (do_fork) {
            if (network_mode && strcmp(network_mode, "zerotrust") != 0 && strcmp(network_mode, "semitrusted") != 0) {
                fprintf(stderr, "Error: --network must be zerotrust or semitrusted\n");
                cli_free_input_files(service_input_files, &service_input_file_count);
                free(service_env_content);
                return 1;
            }
            if (service_ports && !valid_ports_list(service_ports)) {
                fprintf(stderr, "Error: --ports must be comma-separated port numbers 1-65535 (got '%s')\n", service_ports);
                cli_free_input_files(service_input_files, &service_input_file_count);
                free(service_env_content);
                return 1;
            }
        }
        if (do_cron_set && (!cron_schedule[0] || !cron_command[0])) {
            fprintf(stderr, "Error: --cron-set needs a non-empty schedule and command\n");
            cli_free_input_files(service_input_files, &service_input_file_count);
            free(service_env_content);
            return 1;
        }
        if (fork_cron_actions && !is_safe_path_segment(service_id)) {
            fprintf(stderr, "Error: Invalid service id '%s'\n", service_id ? service_id : "");
            cli_free_input_files(service_input_files, &service_input_file_count);
            free(service_env_content);
            return 2;
        }

        // Get credentials (priority: env > flags > file)
        UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);
        if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
            fprintf(stderr, "Error: API credentials required.\n");
            fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
            fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
            fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            free_credentials(creds);
            return 1;
        }

        curl_global_init(CURL_GLOBAL_DEFAULT);
        int ret = 0;

        // Handle env subcommand first
        if (env_subcommand) {
            if (strcmp(env_subcommand, "status") == 0) {
                ret = service_env_status(creds, env_target_id);
            } else if (strcmp(env_subcommand, "set") == 0) {
                // Read env content from --env-file, -e flags, or stdin
                char *env_content = NULL;
                if (service_env_file) {
                    env_content = read_env_file(service_env_file);
                } else if (service_env_content && service_env_size > 0) {
                    env_content = service_env_content;
                    service_env_content = NULL;  // Transfer ownership
                } else {
                    // Check if stdin is a TTY
                    if (isatty(STDIN_FILENO)) {
                        fprintf(stderr, "Reading environment variables from stdin (Ctrl+D to finish):\n");
                    }
                    env_content = read_env_stdin();
                }
                if (env_content) {
                    ret = service_env_set(creds, env_target_id, env_content);
                    free(env_content);
                } else {
                    ret = 1;
                }
            } else if (strcmp(env_subcommand, "export") == 0) {
                ret = service_env_export(creds, env_target_id);
            } else if (strcmp(env_subcommand, "delete") == 0) {
                ret = service_env_delete(creds, env_target_id);
            } else {
                fprintf(stderr, "Error: Unknown env subcommand '%s'. Use: status, set, export, delete\n", env_subcommand);
                ret = 1;
            }
            free(service_env_content);
            curl_global_cleanup();
            free_credentials(creds);
            return ret;
        }

        if (fork_cron_actions) {
            if (do_fork) {
                ret = fork_service(creds, service_id, service_name, service_ports, vcpu,
                                   network_mode, fork_start, service_json);
            } else if (do_cron) {
                ret = cron_show(creds, service_id, service_json);
            } else if (do_cron_set) {
                char *body = build_cron_set_body(cron_schedule, cron_command, max_unattended);
                ret = cron_put(creds, service_id, body, service_json);
                free(body);
            } else if (do_cron_sync) {
                char *body = build_cron_sync_body(max_unattended);
                ret = cron_put(creds, service_id, body, service_json);
                free(body);
            } else {
                ret = cron_clear(creds, service_id, service_json);
            }
            for (int i = 0; i < service_input_file_count; i++) {
                free(service_input_files[i].filename);
                free(service_input_files[i].content_base64);
            }
            free(service_env_content);
            curl_global_cleanup();
            free_credentials(creds);
            return ret;
        }

        if (do_list) {
            ret = list_services(creds);
        } else if (do_info) {
            ret = get_service_info(creds, service_id);
        } else if (do_tail) {
            // --tail: last 9000 lines (default)
            char *log = get_service_logs(creds, service_id, 0);
            if (log) {
                printf("%s", log);
                free(log);
                ret = 0;
            } else {
                fprintf(stderr, "Error: Failed to fetch logs (service not found or no logs available)\n");
                ret = 1;
            }
        } else if (do_logs) {
            // --logs: all logs
            char *log = get_service_logs(creds, service_id, 1);
            if (log) {
                printf("%s", log);
                free(log);
                ret = 0;
            } else {
                fprintf(stderr, "Error: Failed to fetch logs (service not found or no logs available)\n");
                ret = 1;
            }
        } else if (do_download_logs) {
            // --download-logs: all logs to file
            char *log = get_service_logs(creds, service_id, 1);
            if (log) {
                // Atomic 0600 write; refuses to follow a symlink at the target
                if (write_file_atomic_safe(download_logs_file, log, strlen(log), 0600) == 0) {
                    printf("Logs saved to %s\n", download_logs_file);
                    ret = 0;
                } else {
                    fprintf(stderr, "Error: Could not write %s: %s\n", download_logs_file, strerror(errno));
                    ret = 1;
                }
                free(log);
            } else {
                fprintf(stderr, "Error: Failed to fetch logs (service not found or no logs available)\n");
                ret = 1;
            }
        } else if (do_freeze) {
            ret = freeze_service(creds, service_id);
        } else if (do_unfreeze) {
            ret = unfreeze_service(creds, service_id);
        } else if (do_adopt) {
            ret = adopt_service(creds, service_id);
        } else if (do_destroy) {
            ret = destroy_service(creds, service_id);
        } else if (do_lock) {
            ret = lock_service(creds, service_id);
        } else if (do_unlock) {
            ret = unlock_service(creds, service_id);
        } else if (do_add_domain) {
            if (!service_domains) {
                fprintf(stderr, "Error: --domains required with --add-domain\n");
                cli_free_input_files(service_input_files, &service_input_file_count);
                free(service_env_content);
                curl_global_cleanup();
                free_credentials(creds);
                return 2;
            }
            ret = update_service_domains(creds, service_id, "add", service_domains);
        } else if (do_remove_domain) {
            if (!service_domains) {
                fprintf(stderr, "Error: --domains required with --remove-domain\n");
                cli_free_input_files(service_input_files, &service_input_file_count);
                free(service_env_content);
                curl_global_cleanup();
                free_credentials(creds);
                return 2;
            }
            ret = update_service_domains(creds, service_id, "remove", service_domains);
        } else if (do_set_domains) {
            if (!service_domains) {
                fprintf(stderr, "Error: --domains required with --set-domains\n");
                cli_free_input_files(service_input_files, &service_input_file_count);
                free(service_env_content);
                curl_global_cleanup();
                free_credentials(creds);
                return 2;
            }
            ret = update_service_domains(creds, service_id, "custom_domains", service_domains);
        } else if (do_set_unfreeze_on_demand) {
            ret = set_unfreeze_on_demand(creds, service_id, set_unfreeze_on_demand_val);
        } else if (do_auto_unfreeze) {
            ret = set_unfreeze_on_demand(creds, service_id, 1);
        } else if (do_no_auto_unfreeze) {
            ret = set_unfreeze_on_demand(creds, service_id, 0);
        } else if (do_show_freeze_page) {
            ret = set_show_freeze_page(creds, service_id, 1);
        } else if (do_no_show_freeze_page) {
            ret = set_show_freeze_page(creds, service_id, 0);
        } else if (do_resize) {
            if (vcpu < 1 || vcpu > 8) {
                fprintf(stderr, "Error: --vcpu must be 1-8 for resize\n");
                curl_global_cleanup();
                free_credentials(creds);
                return 1;
            }
            ret = resize_service(creds, service_id, vcpu);
        } else if (do_redeploy) {
            // Bootstrap is optional for redeploy:
            // - If provided via --bootstrap or --bootstrap-file, use it
            // - If omitted, API will use the stored encrypted bootstrap
            const char *bootstrap_to_use = bootstrap_file ? bootstrap_file : service_bootstrap;
            ret = redeploy_service(creds, service_id, bootstrap_to_use, service_input_files, service_input_file_count);
            // Free input file memory
            for (int i = 0; i < service_input_file_count; i++) {
                free(service_input_files[i].filename);
                free(service_input_files[i].content_base64);
            }
        } else if (do_execute) {
            // Pass input files if provided (written to /tmp/input/ before command runs)
            ret = execute_service(creds, service_id, execute_command, execute_timeout, service_input_files, service_input_file_count);
            // Free input file memory
            for (int i = 0; i < service_input_file_count; i++) {
                free(service_input_files[i].filename);
                free(service_input_files[i].content_base64);
            }
        } else if (do_dump_bootstrap) {
            // Dump bootstrap script from /tmp/bootstrap.sh inside the service
            // This is useful for migrations - the bootstrap is stored at the same path on all instances
            fprintf(stderr, "Fetching bootstrap script from %s...\n", service_id);

            // Use execute to cat the bootstrap file
            char *bootstrap = execute_service_capture(creds, service_id, "cat /tmp/bootstrap.sh", 30000);
            if (bootstrap) {
                if (dump_bootstrap_file) {
                    // Atomic write, owner-only executable (0700) from the start:
                    // bootstraps often carry secrets, so never world-readable.
                    if (write_file_atomic_safe(dump_bootstrap_file, bootstrap, strlen(bootstrap), 0700) == 0) {
                        printf("Bootstrap saved to %s\n", dump_bootstrap_file);
                        ret = 0;
                    } else {
                        fprintf(stderr, "Error: Could not write %s: %s\n", dump_bootstrap_file, strerror(errno));
                        ret = 1;
                    }
                } else {
                    // Print to stdout
                    printf("%s", bootstrap);
                    ret = 0;
                }
                free(bootstrap);
            } else {
                fprintf(stderr, "Error: Failed to fetch bootstrap (service not running or no bootstrap file)\n");
                ret = 1;
            }
        } else if (do_snapshot) {
            ret = create_service_snapshot(creds, service_id, snapshot_name, hot_snapshot);
        } else if (do_restore) {
            ret = restore_from_snapshot(creds, restore_snapshot_id, "Service");
        } else if (service_name) {
            // Create service (default action when --name is provided)
            char *bootstrap_content = NULL;

            // If --bootstrap-file provided, read its contents
            if (bootstrap_file && strlen(bootstrap_file) > 0) {
                struct stat st;
                if (stat(bootstrap_file, &st) != 0 || !S_ISREG(st.st_mode)) {
                    fprintf(stderr, "Error: Bootstrap file not found: '%s'\n", bootstrap_file);
                    curl_global_cleanup();
                    free_credentials(creds);
                    return 1;
                }
                size_t fsize;
                bootstrap_content = read_file(bootstrap_file, &fsize);
                if (!bootstrap_content) {
                    fprintf(stderr, "Error: Failed to read bootstrap file '%s'\n", bootstrap_file);
                    curl_global_cleanup();
                    free_credentials(creds);
                    return 1;
                }
                fprintf(stderr, "Read bootstrap script (%zu bytes) from %s\n", fsize, bootstrap_file);
            }

            fprintf(stderr, "Creating service '%s'...", service_name);
            if (service_input_file_count > 0) {
                fprintf(stderr, " (%d files)...", service_input_file_count);
            }
            fflush(stderr);
            char *created_id = create_service(creds, service_name, service_ports, service_domains, service_bootstrap, bootstrap_content, network_mode, vcpu, service_type, service_input_files, service_input_file_count, golden_image, create_unfreeze_on_demand);
            if (bootstrap_content) free(bootstrap_content);
            // Free input file memory
            for (int i = 0; i < service_input_file_count; i++) {
                free(service_input_files[i].filename);
                free(service_input_files[i].content_base64);
            }

            if (created_id) {
                fprintf(stderr, " done\n");
                printf("\033[32mService created successfully\033[0m\n");
                printf("Service ID: %s\n", created_id);

                // Set environment vault if env vars were provided
                char *env_content_to_set = NULL;
                if (service_env_file) {
                    env_content_to_set = read_env_file(service_env_file);
                } else if (service_env_content && service_env_size > 0) {
                    env_content_to_set = service_env_content;
                    service_env_content = NULL;  // Transfer ownership
                }
                if (env_content_to_set) {
                    fprintf(stderr, "Setting environment vault...\n");
                    int env_ret = service_env_set(creds, created_id, env_content_to_set);
                    free(env_content_to_set);
                    if (env_ret != 0) {
                        fprintf(stderr, "\033[33mWarning: Failed to set environment vault\033[0m\n");
                    }
                }

                // Wait a moment then check bootstrap logs
                if ((service_bootstrap && strlen(service_bootstrap) > 0) ||
                    (bootstrap_file && strlen(bootstrap_file) > 0)) {
                    fprintf(stderr, "Checking bootstrap status...\n");
                    sleep(2);  // Give bootstrap time to start
                    char *log = get_service_logs(creds, created_id, 0);
                    if (log && strlen(log) > 0) {
                        printf("\n--- Bootstrap Log ---\n%s\n--- End Log ---\n", log);
                        free(log);
                    }
                }

                free(created_id);
                ret = 0;
            } else {
                fprintf(stderr, " failed\n");
                // Try to get logs if we can find the service by name
                // The service might exist even if create returned error
                fprintf(stderr, "Attempting to fetch bootstrap logs...\n");
                char *log = get_service_logs(creds, service_name, 0);
                if (log && strlen(log) > 0) {
                    fprintf(stderr, "\n\033[31m--- Bootstrap Log ---\033[0m\n%s\n\033[31m--- End Log ---\033[0m\n", log);
                    free(log);
                }
                ret = 1;
            }
            // Clean up env content if not transferred
            free(service_env_content);
        } else {
            // No action specified, show help
            free(service_env_content);
            fprintf(stderr, "Error: No service action specified. Use --list, --info, --name, etc.\n");
            print_usage(argv[0]);
            curl_global_cleanup();
            free_credentials(creds);
            return 1;
        }

        curl_global_cleanup();
        free_credentials(creds);
        return ret;
    }

    // Check for jobs command (async job management)
    if (argc >= 2 && strcmp(argv[1], "jobs") == 0) {
        const char *get_id = NULL;
        const char *cancel_id = NULL;
        int json_output = 0;

        // Parse options
        for (int i = 2; i < argc; i++) {
            if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
                i++;
                cli_public_key = argv[i];
            } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
                i++;
                cli_secret_key = argv[i];
            } else if (strcmp(argv[i], "--account") == 0) {
                if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                    fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    return 1;
                }
                i++;
            } else if (strcmp(argv[i], "--get") == 0 && i + 1 < argc) {
                i++;
                get_id = argv[i];
            } else if (strcmp(argv[i], "--cancel") == 0 && i + 1 < argc) {
                i++;
                cancel_id = argv[i];
            } else if (strcmp(argv[i], "-l") == 0 || strcmp(argv[i], "--list") == 0) {
                // --list is default, no-op
            } else if (strcmp(argv[i], "--json") == 0) {
                json_output = 1;
            } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
                fprintf(stderr, "Usage: %s jobs [options]\n\n", argv[0]);
                fprintf(stderr, "Commands:\n");
                fprintf(stderr, "  (default)          List all jobs\n");
                fprintf(stderr, "  -l, --list         List all jobs\n");
                fprintf(stderr, "  --get ID           Get job status and result\n");
                fprintf(stderr, "  --cancel ID        Cancel a running job\n");
                fprintf(stderr, "  --json             Print the raw JSON response (list)\n");
                return 0;
            }
        }

        UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);
        if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
            fprintf(stderr, "Error: API credentials required.\n");
            fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
            fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
            fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            free_credentials(creds);
            return 1;
        }

        if ((cancel_id && !is_safe_path_segment(cancel_id)) ||
            (get_id && !is_safe_path_segment(get_id))) {
            fprintf(stderr, "Error: invalid job id (allowed: A-Z a-z 0-9 . _ -)\n");
            free_credentials(creds);
            return 1;
        }

        curl_global_init(CURL_GLOBAL_DEFAULT);
        int ret = 0;

        if (cancel_id) {
            // un jobs --cancel ID — DELETE /jobs/:id
            char path[256], url[1024];
            if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/jobs/%s", cancel_id) != 0) {
                ret = 1;
                goto jobs_cleanup;
            }

            CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
            if (!curl) { ret = 1; goto jobs_cleanup; }

            struct ResponseBuffer resp = {0};
            if (!response_buffer_init(&resp)) {
                curl_easy_cleanup(curl);
                ret = 1;
                goto jobs_cleanup;
            }

            struct curl_slist *hdrs = NULL;
            hdrs = add_hmac_auth_headers(hdrs, creds, "DELETE", path, NULL);

            curl_easy_setopt(curl, CURLOPT_URL, url);
            curl_easy_setopt(curl, CURLOPT_HTTPHEADER, hdrs);
            curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, "DELETE");
            curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
            curl_easy_setopt(curl, CURLOPT_WRITEDATA, &resp);
            curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");

            CURLcode cres = un_signed_perform(curl, hdrs, creds);
            long hcode = 0;
            curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &hcode);
            curl_slist_free_all(hdrs);
            curl_easy_cleanup(curl);

            if (cres == CURLE_OK && (hcode == 200 || hcode == 204)) {
                printf("Job %s cancelled\n", cancel_id);
            } else {
                if (cres != CURLE_OK) {
                    fprintf(stderr, "Error: Failed to cancel job %s: %s\n", cancel_id, curl_easy_strerror(cres));
                } else {
                    print_http_error(hcode, resp.data);
                }
                ret = 1;
            }
            free(resp.data);
        } else if (get_id) {
            // un jobs --get ID — GET /jobs/:id
            char path[256], url[1024];
            if (un_api_url_path(url, sizeof(url), path, sizeof(path), "/jobs/%s", get_id) != 0) {
                ret = 1;
                goto jobs_cleanup;
            }

            CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
            if (!curl) { ret = 1; goto jobs_cleanup; }

            struct ResponseBuffer resp = {0};
            if (!response_buffer_init(&resp)) {
                curl_easy_cleanup(curl);
                ret = 1;
                goto jobs_cleanup;
            }

            struct curl_slist *hdrs = NULL;
            hdrs = add_hmac_auth_headers(hdrs, creds, "GET", path, NULL);

            curl_easy_setopt(curl, CURLOPT_URL, url);
            curl_easy_setopt(curl, CURLOPT_HTTPHEADER, hdrs);
            curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
            curl_easy_setopt(curl, CURLOPT_WRITEDATA, &resp);
            curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
            long jobs_retry_after = -1;
            curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
            curl_easy_setopt(curl, CURLOPT_HEADERDATA, &jobs_retry_after);

            CURLcode cres = un_signed_perform(curl, hdrs, creds);
            long hcode = 0;
            curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &hcode);
            curl_slist_free_all(hdrs);
            curl_easy_cleanup(curl);

            if (cres != CURLE_OK || hcode != 200) {
                if (cres != CURLE_OK) {
                    fprintf(stderr, "Error: Failed to get job %s: %s\n", get_id, curl_easy_strerror(cres));
                } else {
                    fprintf(stderr, "Error: Failed to get job %s\n", get_id);
                    print_http_error_ex(hcode, resp.data, jobs_retry_after);
                }
                free(resp.data);
                ret = 1;
            } else {
                char *jid = extract_json_string(resp.data, "job_id");
                char *jstatus = extract_json_string(resp.data, "status");
                char *jlang = extract_json_string(resp.data, "language");
                char *jerror = extract_json_string(resp.data, "error");
                int64_t created = json_time_field(resp.data, "created_at");
                int64_t completed = json_time_field(resp.data, "completed_at");

                printf("%-12s %s\n", "Job ID:", jid ? jid : get_id);
                printf("%-12s %s\n", "Status:", jstatus ? jstatus : "unknown");
                if (jlang) printf("%-12s %s\n", "Language:", jlang);
                if (created > 0) printf("%-12s %ld\n", "Created:", (long)created);
                if (completed > 0) printf("%-12s %ld\n", "Completed:", (long)completed);
                if (jerror) printf("%-12s %s\n", "Error:", jerror);

                // If completed, also show stdout/stderr
                if (jstatus && strcmp(jstatus, "completed") == 0) {
                    char *jstdout = extract_json_string(resp.data, "stdout");
                    char *jstderr = extract_json_string(resp.data, "stderr");
                    if (jstdout && strlen(jstdout) > 0) {
                        printf("\n--- stdout ---\n%s", jstdout);
                        if (jstdout[strlen(jstdout)-1] != '\n') printf("\n");
                    }
                    if (jstderr && strlen(jstderr) > 0) {
                        fprintf(stderr, "\n--- stderr ---\n%s", jstderr);
                        if (jstderr[strlen(jstderr)-1] != '\n') fprintf(stderr, "\n");
                    }
                    free(jstdout);
                    free(jstderr);
                }

                free(jid);
                free(jstatus);
                free(jlang);
                free(jerror);
                free(resp.data);
            }
        } else {
            // un jobs --list (default) — GET /jobs
            char url[1024];
            snprintf(url, sizeof(url), "%s/jobs", API_BASE);

            CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
            if (!curl) { ret = 1; goto jobs_cleanup; }

            struct ResponseBuffer resp = {0};
            if (!response_buffer_init(&resp)) {
                curl_easy_cleanup(curl);
                ret = 1;
                goto jobs_cleanup;
            }

            struct curl_slist *hdrs = NULL;
            hdrs = add_hmac_auth_headers(hdrs, creds, "GET", "/jobs", NULL);

            curl_easy_setopt(curl, CURLOPT_URL, url);
            curl_easy_setopt(curl, CURLOPT_HTTPHEADER, hdrs);
            curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
            curl_easy_setopt(curl, CURLOPT_WRITEDATA, &resp);
            curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
            long jobs_retry_after = -1;
            curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
            curl_easy_setopt(curl, CURLOPT_HEADERDATA, &jobs_retry_after);

            CURLcode cres = un_signed_perform(curl, hdrs, creds);
            long hcode = 0;
            curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &hcode);
            curl_slist_free_all(hdrs);
            curl_easy_cleanup(curl);

            if (cres != CURLE_OK || hcode != 200) {
                if (cres != CURLE_OK) {
                    fprintf(stderr, "Error: Failed to list jobs: %s\n", curl_easy_strerror(cres));
                } else {
                    fprintf(stderr, "Error: Failed to list jobs\n");
                    print_http_error_ex(hcode, resp.data, jobs_retry_after);
                }
                free(resp.data);
                ret = 1;
            } else {
                if (print_jobs_list(resp.data, json_output) != 0) ret = 1;
                free(resp.data);
            }
        }

jobs_cleanup:
        curl_global_cleanup();
        free_credentials(creds);
        return ret;
    }

    // Check for paas command (PaaS platform management)
    if (argc >= 2 && strcmp(argv[1], "paas") == 0) {
        // paas requires a sub-subcommand
        if (argc < 3) {
            fprintf(stderr, "Usage: %s paas <command> [options]\n\n", argv[0]);
            fprintf(stderr, "Commands:\n");
            fprintf(stderr, "  logs    Fetch or stream production logs\n");
            fprintf(stderr, "\nRun '%s paas <command> -h' for help on a specific command.\n", argv[0]);
            return 1;
        }

        // paas logs
        if (strcmp(argv[2], "logs") == 0) {
            const char *source = "all";
            int lines = 100;
            const char *since = NULL;
            int since_explicit = 0;  // whether user passed --since
            const char *grep_filter = NULL;
            const char *level = NULL;
            int do_stream = 0;
            int json_output = 0;
            int show_help = 0;

            // Parse options (start at argv[3]). Value options fail loudly when
            // the value is missing, and unknown options are rejected.
#define PAAS_NEED_VALUE(opt) do { \
                if (i + 1 >= argc) { \
                    fprintf(stderr, "Error: %s requires a value\n", (opt)); \
                    return 1; \
                } \
            } while (0)
            for (int i = 3; i < argc; i++) {
                const char *opt = argv[i];
                if (strcmp(opt, "-p") == 0) {
                    PAAS_NEED_VALUE(opt);
                    cli_public_key = argv[++i];
                } else if (strcmp(opt, "-k") == 0) {
                    PAAS_NEED_VALUE(opt);
                    cli_secret_key = argv[++i];
                } else if (strcmp(opt, "--account") == 0) {
                    if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                        fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                                (i + 1 < argc) ? argv[i + 1] : "");
                        return 1;
                    }
                    i++;
                } else if (strcmp(opt, "--source") == 0) {
                    PAAS_NEED_VALUE(opt);
                    source = argv[++i];
                } else if (strcmp(opt, "--all") == 0) {
                    source = "all";
                } else if (strcmp(opt, "--api") == 0) {
                    source = "api";
                } else if (strcmp(opt, "--portal") == 0) {
                    source = "portal";
                } else if (strcmp(opt, "--pool") == 0) {
                    PAAS_NEED_VALUE(opt);
                    i++;
                    if (argv[i][0] == '\0') {
                        fprintf(stderr, "Error: --pool requires a non-empty node name\n");
                        return 1;
                    }
                    static char pool_source[128];
                    int pn = snprintf(pool_source, sizeof(pool_source), "pool/%s", argv[i]);
                    if (pn < 0 || (size_t)pn >= sizeof(pool_source)) {
                        fprintf(stderr, "Error: --pool name too long\n");
                        return 1;
                    }
                    source = pool_source;
                } else if (strcmp(opt, "--lines") == 0 || strcmp(opt, "-n") == 0) {
                    PAAS_NEED_VALUE(opt);
                    i++;
                    if (un_parse_int_range(argv[i], INT_MIN, INT_MAX, &lines) != 0) {
                        fprintf(stderr, "Error: %s requires an integer (got '%s')\n", opt, argv[i]);
                        return 1;
                    }
                    if (lines < 1) lines = 1;
                    if (lines > 10000) lines = 10000;
                } else if (strcmp(opt, "--since") == 0) {
                    PAAS_NEED_VALUE(opt);
                    since = argv[++i];
                    since_explicit = 1;
                } else if (strcmp(opt, "--grep") == 0) {
                    PAAS_NEED_VALUE(opt);
                    grep_filter = argv[++i];
                } else if (strcmp(opt, "--level") == 0 || strcmp(opt, "-l") == 0) {
                    PAAS_NEED_VALUE(opt);
                    level = argv[++i];
                } else if (strcmp(opt, "--follow") == 0 || strcmp(opt, "-f") == 0) {
                    do_stream = 1;
                } else if (strcmp(opt, "--json") == 0) {
                    json_output = 1;
                } else if (strcmp(opt, "--cursor-file") == 0 ||
                           strncmp(opt, "--cursor-file=", 14) == 0) {
                    if (un_parse_cursor_file_arg(argc, argv, &i, &g_paas_cursor_file) < 0) return 1;
                } else if (strcmp(opt, "-h") == 0 || strcmp(opt, "--help") == 0) {
                    show_help = 1;
                } else {
                    fprintf(stderr, "Error: unknown option '%s' for paas logs (see '%s paas logs -h')\n",
                            opt, argv[0]);
                    return 1;
                }
            }
#undef PAAS_NEED_VALUE

            if (show_help) {
                fprintf(stderr, "Usage: %s paas logs [options]\n\n", argv[0]);
                fprintf(stderr, "Fetch or stream PaaS production logs.\n\n");
                fprintf(stderr, "Sources:\n");
                fprintf(stderr, "  --all              All sources (default)\n");
                fprintf(stderr, "  --api              API server logs\n");
                fprintf(stderr, "  --portal           Portal server logs\n");
                fprintf(stderr, "  --pool NODE        Pool node logs (e.g., cammy, ai)\n");
                fprintf(stderr, "  --source SOURCE    Source string (api, portal, pool/cammy, all)\n");
                fprintf(stderr, "\nOptions:\n");
                fprintf(stderr, "  --lines N, -n N    Number of lines (default: 100, max: 10000)\n");
                fprintf(stderr, "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)\n");
                fprintf(stderr, "  --grep PATTERN     Filter log lines by pattern\n");
                fprintf(stderr, "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit\n");
                fprintf(stderr, "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)\n");
                fprintf(stderr, "  --json             Output raw JSON response\n");
                fprintf(stderr, "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor);\n");
                fprintf(stderr, "                     read for --since when omitted, written (0600) on success\n");
                fprintf(stderr, "                     (also accepted as --cursor-file=PATH)\n");
                fprintf(stderr, "  -p KEY             Public key\n");
                fprintf(stderr, "  -k KEY             Secret key\n");
                fprintf(stderr, "  -h                 Show this help\n");
                fprintf(stderr, "\nExamples:\n");
                fprintf(stderr, "  %s paas logs                             # last 100 lines from all sources\n", argv[0]);
                fprintf(stderr, "  %s paas logs --api --lines 500           # last 500 API log lines\n", argv[0]);
                fprintf(stderr, "  %s paas logs --portal --grep error       # portal logs matching 'error'\n", argv[0]);
                fprintf(stderr, "  %s paas logs --pool cammy --since 1h     # cammy pool logs from last hour\n", argv[0]);
                fprintf(stderr, "  %s paas logs -l warning                  # warnings and above from all sources\n", argv[0]);
                fprintf(stderr, "  %s paas logs --follow                    # follow all logs in real-time\n", argv[0]);
                fprintf(stderr, "  %s paas logs --follow -l warning         # follow warnings+ in real-time\n", argv[0]);
                fprintf(stderr, "  %s paas logs --cursor-file ./ops.cursor  # per-job cursor instead of ~/.unsandbox\n", argv[0]);
                fprintf(stderr, "\nRequires a partner API key with log access enabled.\n");
                return 0;
            }

            if (!validate_log_source(source)) {
                fprintf(stderr, "Error: invalid log source '%s' (expected all, api, portal or pool/<name>;\n"
                                "       pool names may only contain letters, digits, '.', '_' and '-')\n",
                        source);
                return 1;
            }

            // Get credentials
            UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);

            if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
                fprintf(stderr, "Error: API credentials required.\n");
                fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
                fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
                fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
                free_credentials(creds);
                return 1;
            }

            // Resolve since: explicit --since > cursor > default 5m
            if (!since_explicit) {
                char *cursor = read_log_cursor();
                if (cursor) {
                    since = cursor;
                } else {
                    since = "5m";
                }
            }

            curl_global_init(CURL_GLOBAL_DEFAULT);
            int ret;
            if (do_stream) {
                ret = stream_paas_logs(creds, source, grep_filter, level);
            } else {
                ret = fetch_paas_logs(creds, source, lines, since, grep_filter, json_output, level);
            }
            curl_global_cleanup();
            free_credentials(creds);
            return ret;
        }

        // Unknown paas subcommand
        fprintf(stderr, "Error: Unknown paas command '%s'\n", argv[2]);
        fprintf(stderr, "Run '%s paas' for available commands.\n", argv[0]);
        return 1;
    }

    // Check for session command
    if (argc >= 2 && strcmp(argv[1], "session") == 0) {
        // Every exit from session mode frees the -f/-F input files.
#define SESSION_RETURN(code) do { \
            cli_free_input_files(session_input_files, &session_input_file_count); \
            return (code); \
        } while (0)
        int audit_history = 0;
        int list_only = 0;
        const char *shell = NULL;
        const char *attach_to = NULL;
        const char *kill_target = NULL;
        const char *freeze_target = NULL;
        const char *unfreeze_target = NULL;
        const char *boost_target = NULL;
        int boost_vcpu = 0;
        const char *unboost_target = NULL;
        const char *multiplexer = NULL;  // NULL = no multiplexer, "tmux", or "screen"
        struct InputFile session_input_files[MAX_INPUT_FILES];
        int session_input_file_count = 0;
        const char *snapshot_target = NULL;
        const char *restore_snapshot_id = NULL;
        const char *snapshot_name = NULL;
        int hot_snapshot = 0;
        // Parse shell-specific args
        for (int i = 2; i < argc; i++) {
            if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
                i++;
                cli_public_key = argv[i];
            } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
                i++;
                cli_secret_key = argv[i];
            } else if (strcmp(argv[i], "--account") == 0) {
                if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                    fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                            (i + 1 < argc) ? argv[i + 1] : "");
                    SESSION_RETURN(1);
                }
                i++;
            } else if (strcmp(argv[i], "-n") == 0 && i + 1 < argc) {
                i++;
                network_mode = argv[i];
            } else if ((strcmp(argv[i], "-s") == 0 || strcmp(argv[i], "--shell") == 0) && i + 1 < argc) {
                i++;
                shell = argv[i];
            } else if (strcmp(argv[i], "-a") == 0 || strcmp(argv[i], "--artifacts") == 0) {
                save_artifacts = 1;
            } else if (strcmp(argv[i], "--audit") == 0) {
                audit_history = 1;
                save_artifacts = 1;  // --audit implies -a
            } else if ((strcmp(argv[i], "-o") == 0 || strcmp(argv[i], "--output") == 0) && i + 1 < argc) {
                i++;
                artifact_dir = argv[i];
                save_artifacts = 1;  // -o implies -a
            } else if (strcmp(argv[i], "-l") == 0 || strcmp(argv[i], "--list") == 0) {
                list_only = 1;
            } else if (strcmp(argv[i], "--attach") == 0 && i + 1 < argc) {
                i++;
                attach_to = argv[i];
            } else if (strcmp(argv[i], "--kill") == 0 && i + 1 < argc) {
                i++;
                kill_target = argv[i];
            } else if (strcmp(argv[i], "--freeze") == 0 && i + 1 < argc) {
                i++;
                freeze_target = argv[i];
            } else if (strcmp(argv[i], "--unfreeze") == 0 && i + 1 < argc) {
                i++;
                unfreeze_target = argv[i];
            } else if (strcmp(argv[i], "--boost") == 0 && i + 1 < argc) {
                i++;
                boost_target = argv[i];
            } else if (strcmp(argv[i], "--boost-vcpu") == 0 && i + 1 < argc) {
                i++;
                if (un_parse_int_range(argv[i], 1, 8, &boost_vcpu) != 0) {
                    fprintf(stderr, "Error: --boost-vcpu must be an integer 1-8\n");
                    SESSION_RETURN(1);
                }
            } else if (strcmp(argv[i], "--unboost") == 0 && i + 1 < argc) {
                i++;
                unboost_target = argv[i];
            } else if (strcmp(argv[i], "--tmux") == 0) {
                multiplexer = "tmux";
            } else if (strcmp(argv[i], "--screen") == 0) {
                multiplexer = "screen";
            } else if (strcmp(argv[i], "-f") == 0 || strcmp(argv[i], "--file") == 0) {
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: %s requires a file path\n", argv[i]);
                    SESSION_RETURN(1);
                }
                i++;
                if (session_input_file_count >= MAX_INPUT_FILES) {
                    fprintf(stderr, "Error: too many input files (max %d)\n", MAX_INPUT_FILES);
                    SESSION_RETURN(1);
                }
                size_t fsize;
                char *content = read_file(argv[i], &fsize);
                if (!content) {
                    fprintf(stderr, "Error: cannot read file '%s'\n", argv[i]);
                    SESSION_RETURN(1);
                }
                size_t b64_len;
                char *b64 = base64_encode((unsigned char *)content, fsize, &b64_len);
                free(content);
                if (!b64) {
                    fprintf(stderr, "Error: failed to encode file '%s'\n", argv[i]);
                    SESSION_RETURN(1);
                }
                char *fname = strdup(get_basename(argv[i]));
                if (!fname) {
                    fprintf(stderr, "Error: out of memory\n");
                    free(b64);
                    SESSION_RETURN(1);
                }
                session_input_files[session_input_file_count].filename = fname;
                session_input_files[session_input_file_count].content_base64 = b64;
                session_input_file_count++;
            } else if (strcmp(argv[i], "-F") == 0 || strcmp(argv[i], "--file-path") == 0) {
                // -F/--file-path preserves relative path (for directory structures)
                if (i + 1 >= argc) {
                    fprintf(stderr, "Error: %s requires a file path\n", argv[i]);
                    SESSION_RETURN(1);
                }
                i++;
                if (session_input_file_count >= MAX_INPUT_FILES) {
                    fprintf(stderr, "Error: too many input files (max %d)\n", MAX_INPUT_FILES);
                    SESSION_RETURN(1);
                }
                size_t fsize;
                char *content = read_file(argv[i], &fsize);
                if (!content) {
                    fprintf(stderr, "Error: cannot read file '%s'\n", argv[i]);
                    SESSION_RETURN(1);
                }
                size_t b64_len;
                char *b64 = base64_encode((unsigned char *)content, fsize, &b64_len);
                free(content);
                if (!b64) {
                    fprintf(stderr, "Error: failed to encode file '%s'\n", argv[i]);
                    SESSION_RETURN(1);
                }
                // Use full path instead of basename
                char *fname = strdup(argv[i]);
                if (!fname) {
                    fprintf(stderr, "Error: out of memory\n");
                    free(b64);
                    SESSION_RETURN(1);
                }
                session_input_files[session_input_file_count].filename = fname;
                session_input_files[session_input_file_count].content_base64 = b64;
                session_input_file_count++;
            } else if ((strcmp(argv[i], "-v") == 0 || strcmp(argv[i], "--vcpu") == 0) && i + 1 < argc) {
                i++;
                if (un_parse_int_range(argv[i], 1, 8, &vcpu) != 0) {
                    fprintf(stderr, "Error: -v/--vcpu must be 1-8\n");
                    SESSION_RETURN(1);
                }
            } else if (strcmp(argv[i], "--snapshot") == 0 && i + 1 < argc) {
                i++;
                snapshot_target = argv[i];
            } else if (strcmp(argv[i], "--restore") == 0 && i + 1 < argc) {
                i++;
                restore_snapshot_id = argv[i];
            } else if (strcmp(argv[i], "--snapshot-name") == 0 && i + 1 < argc) {
                i++;
                snapshot_name = argv[i];
            } else if (strcmp(argv[i], "--hot") == 0) {
                hot_snapshot = 1;
            } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
                print_usage(argv[0]);
                SESSION_RETURN(0);
            } else if (argv[i][0] == '-') {
                fprintf(stderr, "Unknown option: %s\n", argv[i]);
                print_usage(argv[0]);
                SESSION_RETURN(1);
            }
        }

        // Get credentials (priority: env > flags > file)
        UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);
        if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
            fprintf(stderr, "Error: API credentials required.\n");
            fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
            fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
            fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
            free_credentials(creds);
            SESSION_RETURN(1);
        }

        curl_global_init(CURL_GLOBAL_DEFAULT);
        int ret;
        if (list_only) {
            ret = list_sessions(creds);
        } else if (kill_target) {
            ret = kill_session(creds, kill_target);
        } else if (freeze_target) {
            ret = freeze_session(creds, freeze_target);
        } else if (unfreeze_target) {
            ret = unfreeze_session(creds, unfreeze_target);
        } else if (boost_target) {
            if (boost_vcpu == 0) boost_vcpu = 2;  // Default boost: 2 vCPU
            ret = boost_session(creds, boost_target, boost_vcpu);
        } else if (unboost_target) {
            ret = unboost_session(creds, unboost_target);
        } else if (snapshot_target) {
            ret = create_session_snapshot(creds, snapshot_target, snapshot_name, hot_snapshot);
        } else if (restore_snapshot_id) {
            ret = restore_from_snapshot(creds, restore_snapshot_id, "Session");
        } else if (attach_to) {
            ret = reconnect_session(creds, attach_to, save_artifacts, artifact_dir, audit_history);
        } else {
            ret = shell_command(creds, network_mode, save_artifacts, artifact_dir, audit_history, shell, multiplexer, vcpu, session_input_files, session_input_file_count);
        }
        curl_global_cleanup();
        free_credentials(creds);
        SESSION_RETURN(ret);
#undef SESSION_RETURN
    }

    // Parse arguments for execute command (default)
    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
            print_usage(argv[0]);
            return 0;
        } else if (strcmp(argv[i], "--version") == 0 || strcmp(argv[i], "-V") == 0) {
            printf("un %s\n", unsandbox_version());
            return 0;
        } else if (strcmp(argv[i], "-n") == 0 && i + 1 < argc) {
            i++;
            network_mode = argv[i];
        } else if ((strcmp(argv[i], "-e") == 0 || strcmp(argv[i], "--env") == 0) && i + 1 < argc) {
            i++;
            char *eq = strchr(argv[i], '=');
            if (!eq) {
                fprintf(stderr, "Error: -e requires KEY=VALUE format\n");
                return 1;
            }
            if (env_var_count >= MAX_ENV_VARS) {
                fprintf(stderr, "Error: too many env vars (max %d)\n", MAX_ENV_VARS);
                return 1;
            }
            char *ekey = strndup(argv[i], (size_t)(eq - argv[i]));
            char *evalue = strdup(eq + 1);
            if (!ekey || !evalue) {
                fprintf(stderr, "Error: out of memory\n");
                free(ekey);
                free(evalue);
                cli_free_env_vars(env_vars, &env_var_count);
                cli_free_input_files(input_files, &input_file_count);
                return 1;
            }
            env_vars[env_var_count].key = ekey;
            env_vars[env_var_count].value = evalue;
            env_var_count++;
        } else if (strcmp(argv[i], "-f") == 0 || strcmp(argv[i], "--file") == 0) {
            if (i + 1 >= argc) {
                fprintf(stderr, "Error: %s requires a file path\n", argv[i]);
                cli_free_input_files(input_files, &input_file_count);
                cli_free_env_vars(env_vars, &env_var_count);
                return 1;
            }
            i++;
            if (input_file_count >= MAX_INPUT_FILES) {
                fprintf(stderr, "Error: too many input files (max %d)\n", MAX_INPUT_FILES);
                return 1;
            }
            size_t fsize;
            char *content = read_file(argv[i], &fsize);
            if (!content) return 1;

            // Check total size limit
            total_input_size += fsize;
            if (total_input_size > MAX_TOTAL_INPUT_SIZE) {
                fprintf(stderr, "Error: total input file size exceeds limit (max 4GB)\n");
                free(content);
                return 1;
            }

            size_t b64_len;
            char *b64 = base64_encode((unsigned char*)content, fsize, &b64_len);
            free(content);
            if (!b64) {
                fprintf(stderr, "Error: failed to encode file\n");
                return 1;
            }

            char *fname = strdup(get_basename(argv[i]));
            if (!fname) {
                fprintf(stderr, "Error: out of memory\n");
                free(b64);
                cli_free_input_files(input_files, &input_file_count);
                cli_free_env_vars(env_vars, &env_var_count);
                return 1;
            }
            input_files[input_file_count].filename = fname;
            input_files[input_file_count].content_base64 = b64;
            input_file_count++;
        } else if (strcmp(argv[i], "-F") == 0 || strcmp(argv[i], "--file-path") == 0) {
            // -F/--file-path preserves relative path (for directory structures)
            if (i + 1 >= argc) {
                fprintf(stderr, "Error: %s requires a file path\n", argv[i]);
                cli_free_input_files(input_files, &input_file_count);
                cli_free_env_vars(env_vars, &env_var_count);
                return 1;
            }
            i++;
            if (input_file_count >= MAX_INPUT_FILES) {
                fprintf(stderr, "Error: too many input files (max %d)\n", MAX_INPUT_FILES);
                return 1;
            }
            size_t fsize;
            char *content = read_file(argv[i], &fsize);
            if (!content) return 1;

            // Check total size limit
            total_input_size += fsize;
            if (total_input_size > MAX_TOTAL_INPUT_SIZE) {
                fprintf(stderr, "Error: total input file size exceeds limit (max 4GB)\n");
                free(content);
                return 1;
            }

            size_t b64_len;
            char *b64 = base64_encode((unsigned char*)content, fsize, &b64_len);
            free(content);
            if (!b64) {
                fprintf(stderr, "Error: failed to encode file\n");
                return 1;
            }

            // Use full path instead of basename
            char *fname = strdup(argv[i]);
            if (!fname) {
                fprintf(stderr, "Error: out of memory\n");
                free(b64);
                cli_free_input_files(input_files, &input_file_count);
                cli_free_env_vars(env_vars, &env_var_count);
                return 1;
            }
            input_files[input_file_count].filename = fname;
            input_files[input_file_count].content_base64 = b64;
            input_file_count++;
        } else if (strcmp(argv[i], "-a") == 0 || strcmp(argv[i], "--artifacts") == 0) {
            save_artifacts = 1;
        } else if (strcmp(argv[i], "-y") == 0 || strcmp(argv[i], "--yes") == 0) {
            skip_confirm = 1;
        } else if ((strcmp(argv[i], "-o") == 0 || strcmp(argv[i], "--output") == 0) && i + 1 < argc) {
            i++;
            artifact_dir = argv[i];
            save_artifacts = 1;  // -o implies -a (matches `un session`)
        } else if (strcmp(argv[i], "-p") == 0 && i + 1 < argc) {
            i++;
            cli_public_key = argv[i];
        } else if (strcmp(argv[i], "-k") == 0 && i + 1 < argc) {
            i++;
            cli_secret_key = argv[i];
        } else if (strcmp(argv[i], "--account") == 0) {
            if (i + 1 >= argc || parse_account_index(argv[i + 1], &cli_account_index) != 0) {
                fprintf(stderr, "Error: --account requires a non-negative integer index (got '%s')\n",
                        (i + 1 < argc) ? argv[i + 1] : "");
                return 1;
            }
            i++;
        } else if ((strcmp(argv[i], "-v") == 0 || strcmp(argv[i], "--vcpu") == 0) && i + 1 < argc) {
            i++;
            if (un_parse_int_range(argv[i], 1, 8, &vcpu) != 0) {
                fprintf(stderr, "Error: -v/--vcpu must be 1-8\n");
                return 1;
            }
        } else if ((strcmp(argv[i], "-t") == 0 || strcmp(argv[i], "--ttl") == 0) && i + 1 < argc) {
            i++;
            if (un_parse_int_range(argv[i], 1, 900, &ttl) != 0) {
                fprintf(stderr, "Error: -t/--ttl must be 1-900 seconds\n");
                return 1;
            }
        } else if ((strcmp(argv[i], "-s") == 0 || strcmp(argv[i], "--shell") == 0) && i + 1 < argc) {
            i++;
            shell = argv[i];
        } else if (argv[i][0] != '-' || strcmp(argv[i], "-") == 0) {
            filename = argv[i];
        } else {
            fprintf(stderr, "Unknown option: %s\n", argv[i]);
            print_usage(argv[0]);
            return 1;
        }
    }

    if (!filename) {
        print_usage(argv[0]);
        return 1;
    }

    // Warn about large uploads and confirm
    if (total_input_size > LARGE_UPLOAD_WARN_SIZE && !skip_confirm) {
        fprintf(stderr, "Warning: uploading %.1f GB of input files. This may take a while (base64 encoded).\n",
                (double)total_input_size / (1024.0 * 1024.0 * 1024.0));
        fprintf(stderr, "Continue? [y/N] ");
        int c = getchar();
        if (c != 'y' && c != 'Y') {
            fprintf(stderr, "Aborted. Use -y to skip this confirmation.\n");
            return 1;
        }
        // Consume rest of line
        while (c != '\n' && c != EOF) c = getchar();
    }

    // Get credentials (priority: env > flags > file)
    UnsandboxCredentials *creds = get_credentials(cli_public_key, cli_secret_key, cli_account_index);
    if (!creds || !creds->public_key || strlen(creds->public_key) == 0) {
        fprintf(stderr, "Error: API credentials required.\n");
        fprintf(stderr, "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n");
        fprintf(stderr, "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n");
        fprintf(stderr, "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n");
        free_credentials(creds);
        return 1;
    }

    // Get code: '-' reads from stdin; otherwise if -s is given OR file doesn't exist, treat as inline code
    size_t code_size = 0;
    char *code = NULL;
    int inline_mode = 0;
    if (strcmp(filename, "-") == 0) {
        code = read_stream_capped(stdin, MAX_FILE_SIZE, &code_size, "stdin");
        if (!code) return 1;
    } else {
        if (shell) {
            // Explicit -s flag: treat as inline code
            inline_mode = 1;
        } else if (access(filename, F_OK) != 0) {
            // File doesn't exist: assume bash inline code
            shell = "bash";
            inline_mode = 1;
        }

        if (inline_mode) {
            // Inline code mode: argument is the code itself
            code = strdup(filename);
            if (!code) {
                fprintf(stderr, "Error: out of memory\n");
                free_credentials(creds);
                cli_free_input_files(input_files, &input_file_count);
                cli_free_env_vars(env_vars, &env_var_count);
                return 1;
            }
            code_size = strlen(code);
        } else {
            // File mode: read code from file
            code = read_file(filename, &code_size);
            if (!code) return 1;
        }
    }

    // Detect language (use -s/--shell if provided, otherwise auto-detect)
    const char *language = shell;
    if (!language) {
        language = detect_language_from_extension(filename);
    }
    if (!language) {
        language = detect_language_from_shebang(code);
    }
    if (!language) {
        fprintf(stderr, "Error: cannot detect language from file extension or shebang\n");
        fprintf(stderr, "  Use -s/--shell to specify the language (e.g., -s bash, -s python)\n");
        free(code);
        return 1;
    }

    // Build JSON payload using growable JsonBuilder (escapes all strings safely)
    JsonBuilder jb;
    jb_init(&jb);
    jb_append_char(&jb, '{');
    int first = 1;
    jb_append_kv_str(&jb, &first, "language", language);
    jb_append_kv_str(&jb, &first, "code", code);
    free(code);

    // Add input files
    jb_append_input_files(&jb, &first, input_files, input_file_count);
    for (int i = 0; i < input_file_count; i++) {
        free(input_files[i].filename);
        free(input_files[i].content_base64);
    }

    // Add env vars
    if (env_var_count > 0) {
        if (!first) jb_append_char(&jb, ',');
        first = 0;
        jb_append_raw(&jb, "\"env\":{");
        for (int i = 0; i < env_var_count; i++) {
            if (i > 0) jb_append_char(&jb, ',');
            jb_append_escaped_str(&jb, env_vars[i].key);
            jb_append_char(&jb, ':');
            jb_append_escaped_str(&jb, env_vars[i].value);
            free(env_vars[i].key);
            free(env_vars[i].value);
        }
        jb_append_char(&jb, '}');
    }

    // Add artifact flag
    if (save_artifacts) {
        jb_append_kv_bool(&jb, &first, "return_artifact", 1);
    }

    // Add vcpu if specified (> 1)
    if (vcpu > 1) {
        jb_append_kv_int(&jb, &first, "vcpu", vcpu);
    }

    // Add network_mode if specified
    if (network_mode && strlen(network_mode) > 0) {
        jb_append_kv_str(&jb, &first, "network_mode", network_mode);
    }

    // Add TTL if specified
    if (ttl > 0) {
        jb_append_kv_int(&jb, &first, "ttl", ttl);
    }

    // Add target OS only when --os was given
    if (g_target_os) {
        jb_append_kv_str(&jb, &first, "os", g_target_os);
    }

    jb_append_char(&jb, '}');

    char *json_payload = jb_finish(&jb);
    if (!json_payload) {
        fprintf(stderr, "Error: out of memory\n");
        free_credentials(creds);
        return 1;
    }

    // Initialize libcurl
    curl_global_init(CURL_GLOBAL_DEFAULT);
    CURL *curl = un_curl_init(UN_CURL_API_TIMEOUT_S);
    if (!curl) {
        fprintf(stderr, "Error: failed to initialize curl\n");
        free(json_payload);
        curl_global_cleanup();
        free_credentials(creds);
        return 1;
    }

    // Set up response buffer
    struct ResponseBuffer response = {0};
    if (!response_buffer_init(&response)) {
        fprintf(stderr, "Error: out of memory\n");
        curl_easy_cleanup(curl);
        free(json_payload);
        curl_global_cleanup();
        free_credentials(creds);
        return 1;
    }

    // Set up request headers with HMAC authentication
    struct curl_slist *headers = NULL;
    headers = curl_slist_append(headers, "Content-Type: application/json");
    headers = add_hmac_auth_headers(headers, creds, "POST", "/execute", json_payload);

    // Configure curl
    curl_easy_setopt(curl, CURLOPT_URL, API_URL);
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, json_payload);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, (void *)&response);
    curl_easy_setopt(curl, CURLOPT_USERAGENT, "un-cli/2.0");
    long exec_retry_after = -1;
    curl_easy_setopt(curl, CURLOPT_HEADERFUNCTION, retry_after_header_callback);
    curl_easy_setopt(curl, CURLOPT_HEADERDATA, &exec_retry_after);

    // Set timeout based on TTL (or default to 120 seconds)
    long curl_timeout = (ttl > 0) ? (ttl + 30) : 120;  // Add 30s buffer
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, curl_timeout);

    // Perform request
    CURLcode res = un_signed_perform(curl, headers, creds);

    if (res != CURLE_OK) {
        fprintf(stderr, "Error: request failed: %s\n", curl_easy_strerror(res));
        curl_easy_cleanup(curl);
        curl_slist_free_all(headers);
        free(json_payload);
        free(response.data);
        curl_global_cleanup();
        free_credentials(creds);
        return 1;
    }

    // Check HTTP status code
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    if (http_code < 200 || http_code >= 300) {
        print_http_error_ex(http_code, response.data, exec_retry_after);
        curl_easy_cleanup(curl);
        curl_slist_free_all(headers);
        free(json_payload);
        free(response.data);
        curl_global_cleanup();
        free_credentials(creds);
        return 1;
    }

    // Check if response contains job_id (async execution)
    char *job_id = NULL;
    char *status = NULL;
    char *final_data = response.data;

    if (response.data) {
        job_id = extract_json_string(response.data, "job_id");
        status = extract_json_string(response.data, "status");
    }

    // If we got a job_id and the job isn't finished yet, we need to poll:
    // 202 Accepted, a non-terminal status, or a body with no stdout.
    if (job_id) {
        size_t stdout_len = 0;
        int has_stdout = response.data && json_top_value(response.data, "stdout", &stdout_len) != NULL;
        int status_terminal = status && (strcmp(status, "completed") == 0 ||
                                         strcmp(status, "failed") == 0 ||
                                         strcmp(status, "timeout") == 0 ||
                                         strcmp(status, "cancelled") == 0);
        int need_poll = (http_code == 202 ||
                         (status && (strcmp(status, "pending") == 0 ||
                                     strcmp(status, "running") == 0 ||
                                     strcmp(status, "queued") == 0)) ||
                         (!has_stdout && !status_terminal));

        if (need_poll) {
            fprintf(stderr, "job %s\n", job_id);
            // Free initial response, poll for final result
            free(response.data);
            response.data = NULL;
            final_data = poll_job_status(creds, job_id);
        }
    }

    // Parse and print final response; its exit status is un's.
    // If polling failed (final_data == NULL), exit non-zero!
    int rc = 1;
    if (final_data) {
        rc = parse_and_print_response(final_data, save_artifacts, artifact_dir, filename);
        if (final_data != response.data) {
            free(final_data);
        }
    }

    // Cleanup
    if (job_id) free(job_id);
    if (status) free(status);
    curl_easy_cleanup(curl);
    curl_slist_free_all(headers);
    free(json_payload);
    if (response.data) {
        free(response.data);
    }
    curl_global_cleanup();
    free_credentials(creds);

    return rc;
}
#endif /* UNSANDBOX_LIBRARY */
