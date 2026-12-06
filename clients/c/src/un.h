/*
 * PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
 *
 * unsandbox.com C SDK (Synchronous)
 *
 * Full API with execution, sessions, services, and snapshots.
 *
 * Library Usage:
 *     #include "un.h"
 *
 *     // Execute code synchronously
 *     unsandbox_result_t *result = unsandbox_execute("python", "print(42)", NULL, NULL);
 *     if (result && result->success) {
 *         printf("Output: %s\n", result->stdout_str);
 *         unsandbox_free_result(result);
 *     }
 *
 *     // Sessions
 *     unsandbox_session_t *session = unsandbox_session_create(NULL, NULL, NULL);
 *     unsandbox_session_list_t *sessions = unsandbox_session_list(NULL, NULL);
 *     unsandbox_session_destroy(session->id, NULL, NULL);
 *
 *     // Services
 *     char *svc_id = unsandbox_service_create("myapp", "8080", NULL, NULL, NULL, NULL);
 *     unsandbox_service_list_t *svcs = unsandbox_service_list(NULL, NULL);
 *     unsandbox_service_destroy(svc_id, NULL, NULL);
 *
 *     // Snapshots
 *     char *snap_id = unsandbox_snapshot_session(session_id, "backup", 0, NULL, NULL);
 *     unsandbox_snapshot_restore(snap_id, NULL, NULL);
 *
 * Authentication Priority (4-tier):
 *     1. Function arguments (public_key, secret_key)
 *     2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
 *     3. Config file (~/.unsandbox/accounts.csv, line 0 by default)
 *     4. Local directory (./accounts.csv, line 0 by default)
 */

#ifndef UNSANDBOX_H
#define UNSANDBOX_H

#include <stdint.h>
#include <stddef.h>
#include <time.h>

#ifdef __cplusplus
extern "C" {
#endif

/* ============================================================================
 * Data Structures
 * ============================================================================ */

/* Execution result */
typedef struct {
    char *stdout_str;
    char *stderr_str;
    int exit_code;
    char *language;
    double execution_time;
    int success;
    char *error_message;
} unsandbox_result_t;

/* Job info */
typedef struct {
    char *id;
    char *language;
    char *status;
    int64_t created_at;
    int64_t completed_at;
    char *error_message;
} unsandbox_job_t;

typedef struct {
    unsandbox_job_t *jobs;
    size_t count;
} unsandbox_job_list_t;

/* Languages */
typedef struct {
    char **languages;
    size_t count;
} unsandbox_languages_t;

/* Session info */
typedef struct {
    char *id;
    char *container_name;
    char *status;           /* running, frozen, terminated */
    char *network_mode;
    int vcpu;
    int64_t created_at;
    int64_t last_activity;
} unsandbox_session_t;

typedef struct {
    unsandbox_session_t *sessions;
    size_t count;
} unsandbox_session_list_t;

/* Service info */
typedef struct {
    char *id;
    char *name;
    char *status;           /* running, frozen, sleeping */
    char *container_name;
    char *network_mode;
    char *ports;
    char *domains;
    int vcpu;
    int locked;
    int unfreeze_on_demand; /* if true, frozen services auto-unfreeze on HTTP request */
    int64_t created_at;
    int64_t last_activity;
} unsandbox_service_t;

typedef struct {
    unsandbox_service_t *services;
    size_t count;
} unsandbox_service_list_t;

/* Snapshot info */
typedef struct {
    char *id;
    char *name;
    char *type;             /* session, service */
    char *source_id;
    int hot;
    int locked;
    int64_t created_at;
    int64_t size_bytes;
} unsandbox_snapshot_t;

typedef struct {
    unsandbox_snapshot_t *snapshots;
    size_t count;
} unsandbox_snapshot_list_t;

/* Image info */
typedef struct {
    char *id;
    char *name;
    char *description;
    char *visibility;       /* private, unlisted, public */
    char *source_type;      /* service, snapshot */
    char *source_id;
    char *owner_api_key;
    int locked;
    int64_t created_at;
    int64_t size_bytes;
} unsandbox_image_t;

typedef struct {
    unsandbox_image_t *images;
    size_t count;
} unsandbox_image_list_t;

/* API key validation result */
typedef struct {
    int valid;
    char *tier;
    int rate_limit_per_minute;
    int rate_limit_burst;
    int concurrency_limit;
    char *error_message;
} unsandbox_key_info_t;

/* ============================================================================
 * Execution Functions (8)
 * ============================================================================ */

unsandbox_result_t *unsandbox_execute(
    const char *language, const char *code,
    const char *public_key, const char *secret_key);

char *unsandbox_execute_async(
    const char *language, const char *code,
    const char *public_key, const char *secret_key);

unsandbox_result_t *unsandbox_wait_job(
    const char *job_id,
    const char *public_key, const char *secret_key);

unsandbox_job_t *unsandbox_get_job(
    const char *job_id,
    const char *public_key, const char *secret_key);

int unsandbox_cancel_job(
    const char *job_id,
    const char *public_key, const char *secret_key);

unsandbox_job_list_t *unsandbox_list_jobs(
    const char *public_key, const char *secret_key);

unsandbox_languages_t *unsandbox_get_languages(
    const char *public_key, const char *secret_key);

const char *unsandbox_detect_language(const char *filename);

/* Language from a "#!" shebang on line 1 only (direct path or env style).
 * Returns NULL if line 1 is not a shebang or the interpreter is unknown. */
const char *unsandbox_detect_language_from_shebang(const char *code);

/* ============================================================================
 * Session Functions (9)
 * ============================================================================ */

unsandbox_session_list_t *unsandbox_session_list(
    const char *public_key, const char *secret_key);

unsandbox_session_t *unsandbox_session_get(
    const char *session_id,
    const char *public_key, const char *secret_key);

unsandbox_session_t *unsandbox_session_create(
    const char *network_mode,   /* NULL for default (zerotrust) */
    const char *shell,          /* NULL for default (bash) */
    const char *public_key, const char *secret_key);

int unsandbox_session_destroy(
    const char *session_id,
    const char *public_key, const char *secret_key);

int unsandbox_session_freeze(
    const char *session_id,
    const char *public_key, const char *secret_key);

int unsandbox_session_unfreeze(
    const char *session_id,
    const char *public_key, const char *secret_key);

int unsandbox_session_boost(
    const char *session_id, int vcpu,
    const char *public_key, const char *secret_key);

int unsandbox_session_unboost(
    const char *session_id,
    const char *public_key, const char *secret_key);

unsandbox_result_t *unsandbox_session_execute(
    const char *session_id, const char *command,
    const char *public_key, const char *secret_key);

/* ============================================================================
 * Service Functions (17)
 * ============================================================================ */

unsandbox_service_list_t *unsandbox_service_list(
    const char *public_key, const char *secret_key);

unsandbox_service_t *unsandbox_service_get(
    const char *service_id,
    const char *public_key, const char *secret_key);

char *unsandbox_service_create(
    const char *name,
    const char *ports,          /* e.g., "8080", "80,443" */
    const char *domains,        /* e.g., "app.example.com" */
    const char *bootstrap,      /* bootstrap script content */
    const char *network_mode,   /* NULL for default */
    const char *public_key, const char *secret_key);

int unsandbox_service_destroy(
    const char *service_id,
    const char *public_key, const char *secret_key);

int unsandbox_service_freeze(
    const char *service_id,
    const char *public_key, const char *secret_key);

int unsandbox_service_unfreeze(
    const char *service_id,
    const char *public_key, const char *secret_key);

int unsandbox_service_lock(
    const char *service_id,
    const char *public_key, const char *secret_key);

int unsandbox_service_unlock(
    const char *service_id,
    const char *public_key, const char *secret_key);

int unsandbox_service_set_unfreeze_on_demand(
    const char *service_id, int enabled,
    const char *public_key, const char *secret_key);

int unsandbox_service_redeploy(
    const char *service_id,
    const char *bootstrap,      /* new bootstrap script, NULL to keep existing */
    const char *public_key, const char *secret_key);

char *unsandbox_service_logs(
    const char *service_id, int all_logs,
    const char *public_key, const char *secret_key);

unsandbox_result_t *unsandbox_service_execute(
    const char *service_id, const char *command, int timeout_ms,
    const char *public_key, const char *secret_key);

/* Service environment management */
char *unsandbox_service_env_get(
    const char *service_id,
    const char *public_key, const char *secret_key);

int unsandbox_service_env_set(
    const char *service_id, const char *env_content,
    const char *public_key, const char *secret_key);

int unsandbox_service_env_delete(
    const char *service_id,
    const char *public_key, const char *secret_key);

char *unsandbox_service_env_export(
    const char *service_id,
    const char *public_key, const char *secret_key);

int unsandbox_service_resize(
    const char *service_id, int vcpu,
    const char *public_key, const char *secret_key);

/* Live fork: POST /services/{id}/fork. Optional fields: name/ports/network
 * NULL to omit, vcpu 0 to omit, start -1 to omit (0 = create without starting).
 * Returns the raw JSON response (caller frees) or NULL (see unsandbox_last_error). */
char *unsandbox_service_fork(
    const char *service_id,
    const char *name, const char *ports, int vcpu,
    const char *network,        /* "zerotrust" or "semitrusted" */
    int start,
    const char *public_key, const char *secret_key);

/* Frozen-service cron. Return raw JSON (caller frees) or NULL on error.
 * max_unattended -1 = omit. */
char *unsandbox_service_cron_get(
    const char *service_id,
    const char *public_key, const char *secret_key);

char *unsandbox_service_cron_set(
    const char *service_id, const char *schedule, const char *command,
    int max_unattended,
    const char *public_key, const char *secret_key);

char *unsandbox_service_cron_sync(   /* re-read /etc/crontabs/root in the service */
    const char *service_id, int max_unattended,
    const char *public_key, const char *secret_key);

int unsandbox_service_cron_clear(    /* 0 on success, -1 on error */
    const char *service_id,
    const char *public_key, const char *secret_key);

/* ============================================================================
 * Snapshot Functions (8)
 * ============================================================================ */

unsandbox_snapshot_list_t *unsandbox_snapshot_list(
    const char *public_key, const char *secret_key);

unsandbox_snapshot_t *unsandbox_snapshot_get(
    const char *snapshot_id,
    const char *public_key, const char *secret_key);

char *unsandbox_snapshot_session(
    const char *session_id, const char *name, int hot,
    const char *public_key, const char *secret_key);

char *unsandbox_snapshot_service(
    const char *service_id, const char *name, int hot,
    const char *public_key, const char *secret_key);

int unsandbox_snapshot_restore(
    const char *snapshot_id,
    const char *public_key, const char *secret_key);

int unsandbox_snapshot_delete(
    const char *snapshot_id,
    const char *public_key, const char *secret_key);

int unsandbox_snapshot_lock(
    const char *snapshot_id,
    const char *public_key, const char *secret_key);

int unsandbox_snapshot_unlock(
    const char *snapshot_id,
    const char *public_key, const char *secret_key);

char *unsandbox_snapshot_clone(
    const char *snapshot_id,
    const char *clone_type,     /* "session" or "service" */
    const char *name,           /* name for cloned service, NULL for session */
    const char *ports,          /* ports for cloned service, NULL for session */
    const char *shell,          /* shell for cloned session, NULL for service */
    const char *public_key, const char *secret_key);

/* ============================================================================
 * Image Functions (15)
 * ============================================================================ */

unsandbox_image_list_t *unsandbox_image_list(
    const char *filter,         /* NULL, "owned", "shared", "public" */
    const char *public_key, const char *secret_key);

unsandbox_image_t *unsandbox_image_get(
    const char *image_id,
    const char *public_key, const char *secret_key);

char *unsandbox_image_publish(
    const char *source_type,    /* "service" or "snapshot" */
    const char *source_id,
    const char *name,           /* optional */
    const char *description,    /* optional */
    const char *public_key, const char *secret_key);

int unsandbox_image_delete(
    const char *image_id,
    const char *public_key, const char *secret_key);

int unsandbox_image_lock(
    const char *image_id,
    const char *public_key, const char *secret_key);

int unsandbox_image_unlock(
    const char *image_id,
    const char *public_key, const char *secret_key);

int unsandbox_image_set_visibility(
    const char *image_id,
    const char *visibility,     /* "private", "unlisted", "public" */
    const char *public_key, const char *secret_key);

int unsandbox_image_grant_access(
    const char *image_id,
    const char *trusted_api_key,
    const char *public_key, const char *secret_key);

int unsandbox_image_revoke_access(
    const char *image_id,
    const char *trusted_api_key,
    const char *public_key, const char *secret_key);

char **unsandbox_image_list_trusted(
    const char *image_id,
    size_t *count,              /* output: number of trusted keys */
    const char *public_key, const char *secret_key);

int unsandbox_image_transfer(
    const char *image_id,
    const char *to_api_key,
    const char *public_key, const char *secret_key);

char *unsandbox_image_spawn(
    const char *image_id,
    const char *name,           /* optional service name */
    const char *ports,          /* optional ports */
    const char *bootstrap,      /* optional bootstrap command */
    const char *network_mode,   /* optional network mode */
    const char *public_key, const char *secret_key);

char *unsandbox_image_clone(
    const char *image_id,
    const char *name,           /* optional clone name */
    const char *description,    /* optional description */
    const char *public_key, const char *secret_key);

/* ============================================================================
 * PaaS Logs (2)
 * ============================================================================ */

/* Fetch batch logs from portal. Returns JSON string (caller must free).
 * source: "all", "api", "portal", "pool/cammy", "pool/ai"
 * lines: number of lines (1-10000)
 * since: time window ("1m", "5m", "1h", "1d")
 * grep: optional filter pattern (NULL for no filter) */
char *unsandbox_logs_fetch(
    const char *source,
    int lines,
    const char *since,
    const char *grep,
    const char *public_key, const char *secret_key);

/* Stream logs via SSE. Blocks until interrupted or server closes.
 * Calls callback for each log line received.
 * Returns 0 on clean shutdown, 1 on error. */
typedef void (*unsandbox_log_callback_t)(const char *source, const char *line, void *userdata);

int unsandbox_logs_stream(
    const char *source,
    const char *grep,
    unsandbox_log_callback_t callback,
    void *userdata,
    const char *public_key, const char *secret_key);

/* ============================================================================
 * Key Validation (1)
 * ============================================================================ */

unsandbox_key_info_t *unsandbox_validate_keys(
    const char *public_key, const char *secret_key);

/* ============================================================================
 * Memory Management
 * ============================================================================ */

void unsandbox_free_result(unsandbox_result_t *result);
void unsandbox_free_job(unsandbox_job_t *job);
void unsandbox_free_job_list(unsandbox_job_list_t *jobs);
void unsandbox_free_languages(unsandbox_languages_t *langs);
void unsandbox_free_session(unsandbox_session_t *session);
void unsandbox_free_session_list(unsandbox_session_list_t *sessions);
void unsandbox_free_service(unsandbox_service_t *service);
void unsandbox_free_service_list(unsandbox_service_list_t *services);
void unsandbox_free_snapshot(unsandbox_snapshot_t *snapshot);
void unsandbox_free_snapshot_list(unsandbox_snapshot_list_t *snapshots);
void unsandbox_free_image(unsandbox_image_t *image);
void unsandbox_free_image_list(unsandbox_image_list_t *images);
void unsandbox_free_trusted_keys(char **keys, size_t count);
void unsandbox_free_key_info(unsandbox_key_info_t *info);

/* ============================================================================
 * Utility Functions
 * ============================================================================ */

char *unsandbox_hmac_sign(const char *secret_key, const char *message);
const char *unsandbox_last_error(void);
int unsandbox_health_check(void);
const char *unsandbox_version(void);

#ifdef __cplusplus
}
#endif

#endif /* UNSANDBOX_H */
