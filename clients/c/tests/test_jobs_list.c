/*
 * GET /jobs list parsing tests for un.c (offline, no credentials)
 *
 * The API returns a bare JSON array ([{"job_id":...}, ...]); older servers
 * wrapped it as {"jobs": [...]}. Both shapes must parse identically, an
 * empty array must give 0 jobs, and a body with no job list must be an
 * error rather than a silent empty list.
 *
 * Build & run:
 *   make -C clients/c test-jobs
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <unistd.h>
#include <fcntl.h>

#include "un.h"

/* Non-static helpers defined in un.c */
extern const char *find_jobs_array(const char *json);
extern int count_jobs_in_response(const char *json);
extern int64_t json_time_field(const char *json, const char *key);
extern unsandbox_job_list_t *parse_job_list_json(const char *json);
extern int print_jobs_list(const char *body, int json_output);

static int tests_passed = 0;
static int tests_failed = 0;

#define PASS(msg) do { printf("  \033[32m✓\033[0m %s\n", msg); tests_passed++; } while (0)
#define FAIL(msg) do { printf("  \033[31m✗\033[0m %s\n", msg); tests_failed++; } while (0)
#define CHECK(cond, msg) do { if (cond) PASS(msg); else FAIL(msg); } while (0)

static int streq(const char *a, const char *b) {
    return a && b && strcmp(a, b) == 0;
}

/* Two jobs as the API sends them (ISO created_at, extra keys, a brace and a
 * bracket inside a string so naive brace counting would miscount). */
#define JOB_A "{\"job_id\": \"job-aaa\", \"status\": \"completed\", \"language\": \"python\", " \
              "\"network_mode\": \"zerotrust\", \"created_at\": \"2026-12-06T12:00:00Z\"}"
#define JOB_B "{\"job_id\":\"job-bbb\",\"status\":\"running\",\"language\":\"bash\"," \
              "\"network_mode\":\"semitrusted\",\"error\":\"x{]\\\"y\",\"created_at\":1796558400}"

static const char *BARE = "[" JOB_A ", " JOB_B "]";
static const char *BARE_WS = " \n\t[ \n" JOB_A " ,\n " JOB_B " \n]\n";
static const char *WRAPPED = "{\"jobs\": [" JOB_A "," JOB_B "], \"count\": 2}";
static const char *WRAPPED_TIGHT = "{\"jobs\":[" JOB_A "," JOB_B "]}";

static void check_two_jobs(const char *label, const char *json) {
    char msg[256];
    unsandbox_job_list_t *l = parse_job_list_json(json);
    snprintf(msg, sizeof(msg), "%s: parses to 2 jobs", label);
    CHECK(l && l->count == 2, msg);
    if (!l || l->count != 2) { unsandbox_free_job_list(l); return; }

    snprintf(msg, sizeof(msg), "%s: job 0 id/status/language", label);
    CHECK(streq(l->jobs[0].id, "job-aaa") && streq(l->jobs[0].status, "completed") &&
          streq(l->jobs[0].language, "python"), msg);
    snprintf(msg, sizeof(msg), "%s: job 1 id/status/language", label);
    CHECK(streq(l->jobs[1].id, "job-bbb") && streq(l->jobs[1].status, "running") &&
          streq(l->jobs[1].language, "bash"), msg);
    snprintf(msg, sizeof(msg), "%s: ISO created_at -> unix seconds", label);
    CHECK(l->jobs[0].created_at == 1796558400, msg);
    snprintf(msg, sizeof(msg), "%s: numeric created_at kept", label);
    CHECK(l->jobs[1].created_at == 1796558400, msg);
    snprintf(msg, sizeof(msg), "%s: job 0 has no error (no bleed from job 1)", label);
    CHECK(l->jobs[0].error_message == NULL, msg);
    snprintf(msg, sizeof(msg), "%s: job 1 error string with braces intact", label);
    CHECK(streq(l->jobs[1].error_message, "x{]\"y"), msg);
    unsandbox_free_job_list(l);
}

static void test_shapes(void) {
    printf("\nTesting parse_job_list_json() shapes...\n");
    check_two_jobs("bare array", BARE);
    check_two_jobs("bare array + whitespace", BARE_WS);
    check_two_jobs("wrapped {\"jobs\": [...]}", WRAPPED);
    check_two_jobs("wrapped {\"jobs\":[...]}", WRAPPED_TIGHT);

    CHECK(count_jobs_in_response(BARE) == 2, "count_jobs_in_response(bare) == 2");
    CHECK(count_jobs_in_response(WRAPPED) == 2, "count_jobs_in_response(wrapped) == 2");
}

static void test_empty_and_invalid(void) {
    printf("\nTesting empty and invalid bodies...\n");
    const char *empties[] = { "[]", "  [ ]\n", "{\"jobs\":[]}", "{\"jobs\": [ ]}" };
    for (size_t i = 0; i < sizeof(empties) / sizeof(empties[0]); i++) {
        char msg[128];
        unsandbox_job_list_t *l = parse_job_list_json(empties[i]);
        snprintf(msg, sizeof(msg), "'%s' -> non-NULL list with 0 jobs",
                 i == 1 ? "  [ ]\\n" : empties[i]);
        CHECK(l && l->count == 0 && l->jobs == NULL, msg);
        unsandbox_free_job_list(l);
        CHECK(count_jobs_in_response(empties[i]) == 0, "count_jobs_in_response(empty) == 0");
    }

    const char *invalid[] = { "", "{}", "{\"error\":\"nope\"}", "{\"data\":{\"jobs\":[" JOB_A "]}}",
                              "{\"jobs\":\"none\"}", "null" };
    for (size_t i = 0; i < sizeof(invalid) / sizeof(invalid[0]); i++) {
        char msg[160];
        unsandbox_job_list_t *l = parse_job_list_json(invalid[i]);
        snprintf(msg, sizeof(msg), "no job list in '%s' -> NULL (error, not empty list)", invalid[i]);
        CHECK(l == NULL, msg);
        unsandbox_free_job_list(l);
        CHECK(count_jobs_in_response(invalid[i]) == -1, "count_jobs_in_response(invalid) == -1");
    }
    CHECK(parse_job_list_json(NULL) == NULL, "NULL body -> NULL");

    /* A "jobs" key nested in a bare array's element is not the wrapper. */
    const char *arr = find_jobs_array("[{\"jobs\":[1]}]");
    CHECK(arr && arr[0] == '[' && arr[1] == '{', "bare array wins over nested \"jobs\" key");
}

static void test_time_field(void) {
    printf("\nTesting json_time_field()...\n");
    CHECK(json_time_field("{\"t\":\"1970-01-01T00:00:00Z\"}", "t") == 0, "epoch ISO -> 0");
    CHECK(json_time_field("{\"t\":\"2026-12-06T12:00:00.123456Z\"}", "t") == 1796558400,
          "fractional seconds ignored");
    CHECK(json_time_field("{\"t\":\"2026-12-06T14:00:00+02:00\"}", "t") == 1796558400,
          "+02:00 offset applied");
    CHECK(json_time_field("{\"t\":\"2000-02-29T00:00:00Z\"}", "t") == 951782400, "leap day");
    CHECK(json_time_field("{\"t\": 42}", "t") == 42, "numeric value");
    CHECK(json_time_field("{\"t\":null}", "t") == 0, "null -> 0");
    CHECK(json_time_field("{}", "t") == 0, "absent -> 0");
    CHECK(json_time_field("{\"t\":\"garbage\"}", "t") == 0, "unparseable -> 0");
}

/* Run print_jobs_list with stdout+stderr captured to a buffer. */
static int capture_print(const char *body, int json_output, char *buf, size_t bufsz) {
    char path[] = "/tmp/un_jobs_test_XXXXXX";
    int fd = mkstemp(path);
    if (fd < 0) return -99;
    fflush(stdout); fflush(stderr);
    int so = dup(1), se = dup(2);
    dup2(fd, 1); dup2(fd, 2);
    int rc = print_jobs_list(body, json_output);
    fflush(stdout); fflush(stderr);
    dup2(so, 1); dup2(se, 2);
    close(so); close(se);
    lseek(fd, 0, SEEK_SET);
    ssize_t n = read(fd, buf, bufsz - 1);
    buf[n > 0 ? n : 0] = '\0';
    close(fd);
    unlink(path);
    return rc;
}

static void test_print(void) {
    printf("\nTesting print_jobs_list() (un jobs output)...\n");
    char bare[4096], wrapped[4096], out[4096];
    int rc;

    rc = capture_print(BARE, 0, bare, sizeof(bare));
    CHECK(rc == 0 && strstr(bare, "JOB ID") && strstr(bare, "job-aaa") && strstr(bare, "job-bbb") &&
          !strstr(bare, "No jobs found"), "bare array prints a table with both jobs");
    CHECK(strstr(bare, "2026-12-06T12:00:00Z") != NULL, "ISO created_at printed as-is");
    CHECK(strstr(bare, "1796558400") != NULL, "numeric created_at printed");

    rc = capture_print(WRAPPED, 0, wrapped, sizeof(wrapped));
    CHECK(rc == 0 && strcmp(bare, wrapped) == 0, "wrapped body prints identical table");

    rc = capture_print("[]", 0, out, sizeof(out));
    CHECK(rc == 0 && strcmp(out, "No jobs found\n") == 0, "[] prints 'No jobs found'");

    rc = capture_print("{\"error\":\"boom\"}", 0, out, sizeof(out));
    CHECK(rc == 1 && strstr(out, "Unexpected /jobs response") && !strstr(out, "No jobs found"),
          "body without job list -> error + rc 1, not 'No jobs found'");

    rc = capture_print(BARE, 1, out, sizeof(out));
    CHECK(rc == 0 && strncmp(out, BARE, strlen(BARE)) == 0 && strcmp(out + strlen(BARE), "\n") == 0,
          "--json prints raw bare array + one newline, no table");

    rc = capture_print("[]\n", 1, out, sizeof(out));
    CHECK(rc == 0 && strcmp(out, "[]\n") == 0, "--json on [] prints '[]' (no doubled newline)");

    rc = capture_print(WRAPPED, 1, out, sizeof(out));
    CHECK(rc == 0 && strncmp(out, WRAPPED, strlen(WRAPPED)) == 0, "--json passes wrapped body through");
}

int main(void) {
    printf("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n");
    printf("GET /jobs LIST PARSING (offline)\n");
    printf("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n");

    test_shapes();
    test_empty_and_invalid();
    test_time_field();
    test_print();

    printf("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n");
    printf("Passed: \033[32m%d\033[0m  Failed: \033[31m%d\033[0m\n", tests_passed, tests_failed);
    printf("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n");
    return tests_failed == 0 ? 0 : 1;
}
