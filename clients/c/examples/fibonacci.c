/*
 * fibonacci.c - Computation example
 *
 * Runs our same fibonacci algorithm in several languages through our
 * unsandbox C library, measures wall time, and verifies each answer.
 * One job is submitted asynchronously (unsandbox_execute_async +
 * unsandbox_wait_job) to demonstrate job polling.
 *
 * Compile (from clients/c):
 *   gcc -DUNSANDBOX_LIBRARY -Isrc -o examples/fibonacci examples/fibonacci.c src/un.c \
 *       -lcurl -lwebsockets -lssl -lcrypto
 *
 * Run:
 *   ./examples/fibonacci
 *
 * Expected output:
 *   python      fib(10) = 55     OK (...ms)
 *   javascript  fib(10) = 55     OK (...ms)
 *   ...
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "un.h"

static long elapsed_ms(struct timespec start, struct timespec end) {
    return (long)((end.tv_sec - start.tv_sec) * 1000 +
                  (end.tv_nsec - start.tv_nsec) / 1000000);
}

typedef struct {
    const char *language;
    const char *code;
} fib_program_t;

static const fib_program_t PROGRAMS[] = {
    {"python",
     "def fib(n):\n    return n if n < 2 else fib(n-1) + fib(n-2)\nprint(fib(10))\n"},
    {"javascript",
     "function fib(n){return n<2?n:fib(n-1)+fib(n-2)}\nconsole.log(fib(10));\n"},
    {"ruby",
     "def fib(n)\n  n < 2 ? n : fib(n-1) + fib(n-2)\nend\nputs fib(10)\n"},
    {"bash",
     "a=0; b=1; for i in $(seq 1 10); do t=$((a+b)); a=$b; b=$t; done; echo $a\n"},
};

static int check_result(const char *language, unsandbox_result_t *result, long ms) {
    if (!result) {
        const char *err = unsandbox_last_error();
        fprintf(stderr, "%-11s FAIL: %s\n", language, err ? err : "unknown error");
        return 0;
    }
    int ok = result->success && result->stdout_str &&
             strncmp(result->stdout_str, "55", 2) == 0;
    if (ok) {
        printf("%-11s fib(10) = 55     OK (%ldms)\n", language, ms);
    } else {
        fprintf(stderr, "%-11s FAIL: exit_code=%d stdout=%s stderr=%s%s%s\n",
                language, result->exit_code,
                result->stdout_str ? result->stdout_str : "(null)",
                result->stderr_str ? result->stderr_str : "(null)",
                result->error_message ? " error=" : "",
                result->error_message ? result->error_message : "");
    }
    unsandbox_free_result(result);
    return ok;
}

int main(void) {
    int failures = 0;
    size_t n = sizeof(PROGRAMS) / sizeof(PROGRAMS[0]);

    for (size_t i = 0; i < n; i++) {
        struct timespec start, end;
        clock_gettime(CLOCK_MONOTONIC, &start);
        unsandbox_result_t *result =
            unsandbox_execute(PROGRAMS[i].language, PROGRAMS[i].code, NULL, NULL);
        clock_gettime(CLOCK_MONOTONIC, &end);
        if (!check_result(PROGRAMS[i].language, result, elapsed_ms(start, end))) {
            failures++;
        }
    }

    /* Async: submit, then poll until done */
    struct timespec start, end;
    clock_gettime(CLOCK_MONOTONIC, &start);
    char *job_id = unsandbox_execute_async(PROGRAMS[0].language, PROGRAMS[0].code, NULL, NULL);
    if (!job_id) {
        const char *err = unsandbox_last_error();
        fprintf(stderr, "async       FAIL: %s\n", err ? err : "unknown error");
        failures++;
    } else {
        unsandbox_result_t *result = unsandbox_wait_job(job_id, NULL, NULL);
        clock_gettime(CLOCK_MONOTONIC, &end);
        free(job_id);
        if (!check_result("async", result, elapsed_ms(start, end))) {
            failures++;
        }
    }

    if (failures) {
        fprintf(stderr, "%d failure(s)\n", failures);
        return 1;
    }
    return 0;
}
