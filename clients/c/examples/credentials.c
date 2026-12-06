/*
 * credentials.c - Credential resolution example
 *
 * Our library resolves credentials in this order when NULL keys are passed:
 *   1. Explicit arguments (public_key, secret_key)
 *   2. Environment: UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY
 *   3. ~/.unsandbox/accounts.csv  (public_key,secret_key per line; UNSANDBOX_ACCOUNT=N picks row)
 *   4. ./accounts.csv
 *
 * This example reports which source is in effect (without printing any key
 * material) and runs a real execution with those keys. Exits 1 on any failure.
 *
 * Compile (from clients/c):
 *   gcc -DUNSANDBOX_LIBRARY -Isrc -o examples/credentials examples/credentials.c src/un.c \
 *       -lcurl -lwebsockets -lssl -lcrypto
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "un.h"

static int file_readable(const char *path) {
    return path && access(path, R_OK) == 0;
}

static const char *describe_source(void) {
    const char *pk = getenv("UNSANDBOX_PUBLIC_KEY");
    const char *sk = getenv("UNSANDBOX_SECRET_KEY");
    if (pk && *pk && sk && *sk) {
        return "environment (UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY)";
    }
    const char *home = getenv("HOME");
    if (home) {
        char path[4096];
        snprintf(path, sizeof(path), "%s/.unsandbox/accounts.csv", home);
        if (file_readable(path)) return "~/.unsandbox/accounts.csv";
    }
    if (file_readable("accounts.csv")) return "./accounts.csv";
    return NULL;
}

int main(void) {
    const char *source = describe_source();
    if (!source) {
        fprintf(stderr, "Error: no credentials found.\n"
                        "Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY, or create "
                        "~/.unsandbox/accounts.csv\n");
        return 1;
    }
    printf("Credential source: %s\n", source);

    /* Note: unsandbox_validate_keys() is deliberately not used here because it
     * prints key details to stdout; a real execution proves our keys work. */
    unsandbox_result_t *r = unsandbox_execute("bash", "echo credentials-ok", NULL, NULL);
    if (!r) {
        const char *err = unsandbox_last_error();
        fprintf(stderr, "Error: execute failed: %s\n", err ? err : "unknown error");
        return 1;
    }
    int ok = r->success && r->stdout_str && strstr(r->stdout_str, "credentials-ok");
    if (ok) {
        printf("Execution with resolved credentials: OK\n");
    } else {
        fprintf(stderr, "Error: unexpected result exit_code=%d stdout=%s\n", r->exit_code,
                r->stdout_str ? r->stdout_str : "(null)");
    }
    unsandbox_free_result(r);
    return ok ? 0 : 1;
}
