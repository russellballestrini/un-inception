/*
 * hello_world.c - Simple execute example
 *
 * Executes a Python one-liner through our unsandbox C library and prints
 * its stdout. Exits non-zero on any failure.
 *
 * Compile (from clients/c):
 *   gcc -DUNSANDBOX_LIBRARY -Isrc -o examples/hello_world examples/hello_world.c src/un.c \
 *       -lcurl -lwebsockets -lssl -lcrypto
 *
 * Run:
 *   export UNSANDBOX_PUBLIC_KEY=unsb-pk-xxxxx   # or rely on ~/.unsandbox/accounts.csv
 *   export UNSANDBOX_SECRET_KEY=unsb-sk-xxxxx
 *   ./examples/hello_world
 *
 * Expected output:
 *   Hello from unsandbox!
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "un.h"

int main(void) {
    const char *language = "python";
    const char *code = "print('Hello from unsandbox!')";

    /* NULL keys: library resolves credentials (env > ~/.unsandbox/accounts.csv > ./accounts.csv).
     * Never print keys. */
    unsandbox_result_t *result = unsandbox_execute(language, code, NULL, NULL);
    if (!result) {
        const char *err = unsandbox_last_error();
        fprintf(stderr, "Error: execute failed: %s\n", err ? err : "unknown error");
        return 1;
    }

    if (result->stdout_str) {
        fputs(result->stdout_str, stdout);
    }
    if (result->stderr_str && result->stderr_str[0]) {
        fputs(result->stderr_str, stderr);
    }

    int ok = result->success;
    if (!ok) {
        fprintf(stderr, "Error: exit_code=%d%s%s\n", result->exit_code,
                result->error_message ? " error=" : "",
                result->error_message ? result->error_message : "");
    } else if (!result->stdout_str || !strstr(result->stdout_str, "Hello from unsandbox!")) {
        fprintf(stderr, "Error: expected output not found\n");
        ok = 0;
    }

    unsandbox_free_result(result);
    return ok ? 0 : 1;
}
