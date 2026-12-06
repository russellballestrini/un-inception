/*
 * error_handling.c - Error handling patterns against our real API
 *
 * Exercises real failure modes through our unsandbox C library and checks
 * each one is reported correctly:
 *   1. Runtime error in executed code  -> result->success == 0, exit_code != 0
 *   2. Invalid credentials             -> NULL result, last_error mentions HTTP 401/403
 *   3. Transient errors (429/5xx)      -> bounded retry with exponential backoff
 *   4. Async job lifecycle             -> execute_async + wait_job, freed correctly
 *
 * Exits 1 if any scenario does not behave as expected. Never prints keys.
 *
 * Compile (from clients/c):
 *   gcc -DUNSANDBOX_LIBRARY -Isrc -o examples/error_handling examples/error_handling.c src/un.c \
 *       -lcurl -lwebsockets -lssl -lcrypto
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "un.h"

#define MAX_RETRIES 10

/* Transient = rate limited or server-side hiccup; worth retrying. */
static int is_transient(const char *err) {
    if (!err) return 0;
    static const char *codes[] = {"HTTP 429", "HTTP 500", "HTTP 502", "HTTP 503", "HTTP 504",
                                  "Request failed", NULL};
    for (int i = 0; codes[i]; i++) {
        if (strstr(err, codes[i])) return 1;
    }
    return 0;
}

/* Execute with bounded exponential backoff (2s, 4s, ... capped at 60s). */
static unsandbox_result_t *execute_with_retry(const char *language, const char *code,
                                              const char *pk, const char *sk) {
    unsigned delay = 2;
    for (int attempt = 1; attempt <= MAX_RETRIES; attempt++) {
        unsandbox_result_t *r = unsandbox_execute(language, code, pk, sk);
        if (r) return r;
        const char *err = unsandbox_last_error();
        if (!is_transient(err) || attempt == MAX_RETRIES) {
            return NULL;
        }
        fprintf(stderr, "  transient error (attempt %d/%d): %s; retrying in %us\n",
                attempt, MAX_RETRIES, err, delay);
        sleep(delay);
        delay = delay * 2 > 60 ? 60 : delay * 2;
    }
    return NULL;
}

static int scenario_runtime_error(void) {
    printf("1. Runtime error in executed code\n");
    unsandbox_result_t *r = execute_with_retry("python", "import sys\nsys.exit(3)\n", NULL, NULL);
    if (!r) {
        const char *err = unsandbox_last_error();
        fprintf(stderr, "   FAIL: request failed: %s\n", err ? err : "unknown error");
        return 0;
    }
    int ok = !r->success && r->exit_code == 3;
    if (ok) {
        printf("   PASS: success=0 exit_code=%d\n", r->exit_code);
    } else {
        fprintf(stderr, "   FAIL: expected exit_code=3, got success=%d exit_code=%d\n",
                r->success, r->exit_code);
    }
    unsandbox_free_result(r);
    return ok;
}

static int scenario_invalid_credentials(void) {
    printf("2. Invalid credentials\n");
    unsandbox_result_t *r = execute_with_retry(
        "python", "print(1)",
        "unsb-pk-0000-0000-0000-0000", "unsb-sk-00000-00000-00000-00000");
    if (r) {
        fprintf(stderr, "   FAIL: bogus credentials were accepted\n");
        unsandbox_free_result(r);
        return 0;
    }
    const char *err = unsandbox_last_error();
    int ok = err && (strstr(err, "HTTP 401") || strstr(err, "HTTP 403"));
    if (ok) {
        printf("   PASS: rejected (%.60s)\n", err);
    } else {
        fprintf(stderr, "   FAIL: unexpected error: %s\n", err ? err : "(none)");
    }
    return ok;
}

static int scenario_async_job(void) {
    printf("3. Async job lifecycle\n");
    char *job_id = unsandbox_execute_async("python", "print(6*7)", NULL, NULL);
    if (!job_id) {
        const char *err = unsandbox_last_error();
        fprintf(stderr, "   FAIL: execute_async: %s\n", err ? err : "unknown error");
        return 0;
    }
    unsandbox_result_t *r = unsandbox_wait_job(job_id, NULL, NULL);
    if (!r) {
        const char *err = unsandbox_last_error();
        fprintf(stderr, "   FAIL: wait_job %s: %s\n", job_id, err ? err : "unknown error");
        free(job_id);
        return 0;
    }
    int ok = r->success && r->stdout_str && strncmp(r->stdout_str, "42", 2) == 0;
    if (ok) {
        printf("   PASS: job %s -> 42\n", job_id);
    } else {
        fprintf(stderr, "   FAIL: job %s stdout=%s error=%s\n", job_id,
                r->stdout_str ? r->stdout_str : "(null)",
                r->error_message ? r->error_message : "(null)");
    }
    unsandbox_free_result(r);
    free(job_id);
    return ok;
}

int main(void) {
    int failures = 0;
    if (!scenario_runtime_error()) failures++;
    if (!scenario_invalid_credentials()) failures++;
    if (!scenario_async_job()) failures++;

    if (failures) {
        fprintf(stderr, "%d scenario(s) failed\n", failures);
        return 1;
    }
    printf("All error handling scenarios behaved as expected\n");
    return 0;
}
