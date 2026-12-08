/*
 * Security, Memory-Safety, and API Contract Tests for un.c
 *
 * Covers verified audit fixes (#049 - #057) offline using direct unit tests,
 * FIFOs, temp directories, and a local loopback mock HTTP server.
 *
 * Build & run:
 *   make -C clients/c test-audit
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <time.h>
#include <unistd.h>
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <sys/socket.h>
#include <netinet/in.h>
#include <arpa/inet.h>

#include <curl/curl.h>

#include "un.h"

/* Non-static helpers defined in un.c */
extern unsigned char *base64_decode(const char *data, size_t input_length, size_t *output_length);
extern char *base64_encode(const unsigned char *data, size_t input_length, size_t *output_length);
extern char *read_file(const char *filename, size_t *size);
extern int is_safe_artifact_filename(const char *name);
extern int parse_and_print_response(const char *json_response, int save_artifacts,
                                    const char *artifact_dir, const char *source_file);
extern char *build_key_buy_credit_url(const char *portal_url, const char *public_key);
extern int parse_account_index(const char *str, int *out_index);
extern char *extract_json_string(const char *json, const char *key);
extern char *escape_json_string(const char *str);
extern CURLcode apply_curl_defaults(CURL *curl, long timeout_s);
extern CURL *un_curl_init(long timeout_s);
extern int parse_retry_after_header(const char *line, size_t len, long *out);
extern void print_http_error_ex(long http_code, const char *body, long retry_after_hdr);
extern char *un_read_log_cursor(const char *custom_path);
extern int un_write_log_cursor(const char *custom_path);
extern int un_parse_cursor_file_arg(int argc, char **argv, int *i, const char **out);
extern char *un_invoice_status_url_for(const char *portal, const char *status_url);
extern char **un_json_string_array(const char *json, const char *key, size_t *count);
extern char *un_json_csv_field(const char *json, const char *key);
extern int64_t json_time_field(const char *json, const char *key);
extern unsandbox_result_t *parse_execute_response(const char *json);
extern const char *detect_language_from_extension(const char *filename);
extern int un_parse_int_range(const char *str, long min, long max, int *out);

/* Layout-compatible with un.c's UnsandboxCredentials (two heap strings). */
typedef struct {
    char *public_key;
    char *secret_key;
} test_creds_t;
extern void shell_ws_path(char *out, size_t out_len, const test_creds_t *creds, const char *session_id);

static int tests_passed = 0;
static int tests_failed = 0;

#define PASS(msg) do { printf("  \033[32m✓\033[0m %s\n", msg); tests_passed++; } while (0)
#define FAIL(msg) do { printf("  \033[31m✗\033[0m %s\n", msg); tests_failed++; } while (0)
#define CHECK(cond, msg) do { if (cond) PASS(msg); else FAIL(msg); } while (0)

/* ============================================================================
 * #049: Key extend URL validation & percent-encoding (no shell injection)
 * ============================================================================ */

static void test_key_buy_credit_url(void) {
    printf("\nTesting #049: build_key_buy_credit_url()...\n");

    char *u1 = build_key_buy_credit_url("https://unsandbox.com/", "unsb-pk-1234");
    CHECK(u1 != NULL && strcmp(u1, "https://unsandbox.com/buy-credit?key=unsb-pk-1234") == 0,
          "valid https URL strips trailing slash and builds buy-credit URL");
    free(u1);

    char *u2 = build_key_buy_credit_url("http://127.0.0.1:8080", "pk';id;#");
    CHECK(u2 != NULL && strchr(u2, '\'') == NULL && strchr(u2, ';') == NULL &&
          strstr(u2, "pk%27%3Bid%3B%23") != NULL,
          "shell metacharacters in public_key are percent-encoded");
    free(u2);

    CHECK(build_key_buy_credit_url("javascript:alert(1)", "pk") == NULL,
          "rejects javascript: scheme");
    CHECK(build_key_buy_credit_url("file:///etc/passwd", "pk") == NULL,
          "rejects file: scheme");
    CHECK(build_key_buy_credit_url("https://unsandbox.com'$(id)'", "pk") == NULL,
          "rejects portal URL with single quotes");
    CHECK(build_key_buy_credit_url("https://unsandbox.com/a b", "pk") == NULL,
          "rejects portal URL with whitespace");
    CHECK(build_key_buy_credit_url("https://unsandbox.com", "") == NULL,
          "rejects empty public_key");
    CHECK(build_key_buy_credit_url("https://", "pk") == NULL,
          "rejects portal URL with no host");
    CHECK(build_key_buy_credit_url("https:///buy", "pk") == NULL,
          "rejects portal URL with empty host before path");
    CHECK(build_key_buy_credit_url("https://-evil", "pk") == NULL,
          "rejects portal host starting with '-' (option injection)");
    CHECK(build_key_buy_credit_url("https://unsandbox.com/a\tb", "pk") == NULL,
          "rejects portal URL with control characters");
}

/* ============================================================================
 * #050: Artifact basename sanitization & symlink protection (O_NOFOLLOW)
 * ============================================================================ */

static void test_artifact_sanitization(void) {
    printf("\nTesting #050: artifact filename sanitization and safe writes...\n");

    CHECK(is_safe_artifact_filename("a.out") == 1, "accepts normal filename a.out");
    CHECK(is_safe_artifact_filename("chart_01.png") == 1, "accepts chart_01.png");
    CHECK(is_safe_artifact_filename(NULL) == 0, "rejects NULL filename");
    CHECK(is_safe_artifact_filename("") == 0, "rejects empty filename");
    CHECK(is_safe_artifact_filename(".") == 0, "rejects '.'");
    CHECK(is_safe_artifact_filename("..") == 0, "rejects '..'");
    CHECK(is_safe_artifact_filename("-rf") == 0, "rejects leading '-'");
    CHECK(is_safe_artifact_filename("../../.bashrc") == 0, "rejects path traversal ../../.bashrc");
    CHECK(is_safe_artifact_filename("/etc/passwd") == 0, "rejects absolute path /etc/passwd");
    CHECK(is_safe_artifact_filename("sub/file.txt") == 0, "rejects slash in filename");
    CHECK(is_safe_artifact_filename("sub\\file.txt") == 0, "rejects backslash in filename");
    CHECK(is_safe_artifact_filename("bad\nname.txt") == 0, "rejects control char in filename");

    char tmpdir_tmpl[] = "/tmp/un_audit_art_XXXXXX";
    char *tmpdir = mkdtemp(tmpdir_tmpl);
    CHECK(tmpdir != NULL, "created temp directory for artifact tests");
    if (!tmpdir) return;

    char sub_dir[256];
    snprintf(sub_dir, sizeof(sub_dir), "%s/out", tmpdir);
    CHECK(mkdir(sub_dir, 0700) == 0, "created artifact output subdirectory");

    /* 1. Safe artifact should be saved cleanly with 0644 for .txt data */
    const char *good_json =
        "{\"exit_code\":0,\"artifacts\":[{\"filename\":\"hello.txt\",\"content_base64\":\"SGVsbG8=\"}]}";
    int rc = parse_and_print_response(good_json, 1, sub_dir, NULL);
    char good_path[512];
    snprintf(good_path, sizeof(good_path), "%s/hello.txt", sub_dir);
    struct stat st;
    CHECK(rc == 0 && stat(good_path, &st) == 0 && st.st_size == 5 && (st.st_mode & 0111) == 0,
          "safe data artifact saved with expected size and non-exec permissions");

    /* 2. Path traversal artifact must be refused and must NOT write outside sub_dir */
    const char *trav_json =
        "{\"exit_code\":0,\"artifacts\":[{\"filename\":\"../escaped.txt\",\"content_base64\":\"SGVsbG8=\"}]}";
    rc = parse_and_print_response(trav_json, 1, sub_dir, NULL);
    char escaped_path[512];
    snprintf(escaped_path, sizeof(escaped_path), "%s/escaped.txt", tmpdir);
    CHECK(rc != 0 && access(escaped_path, F_OK) != 0,
          "path traversal artifact ../escaped.txt is rejected and not written");

    /* 3. Leading-dash artifact must be refused */
    const char *dash_json =
        "{\"exit_code\":0,\"artifacts\":[{\"filename\":\"-evil\",\"content_base64\":\"SGVsbG8=\"}]}";
    rc = parse_and_print_response(dash_json, 1, sub_dir, NULL);
    char dash_path[512];
    snprintf(dash_path, sizeof(dash_path), "%s/-evil", sub_dir);
    CHECK(rc != 0 && access(dash_path, F_OK) != 0,
          "leading-dash artifact -evil is rejected and not written");

    /* 4. Symlink target must NOT be overwritten (O_NOFOLLOW) */
    char victim_path[512], link_path[512];
    snprintf(victim_path, sizeof(victim_path), "%s/victim.txt", tmpdir);
    snprintf(link_path, sizeof(link_path), "%s/sym.txt", sub_dir);
    FILE *vf = fopen(victim_path, "wb");
    if (vf) {
        fwrite("KEEP", 1, 4, vf);
        fclose(vf);
    }
    if (symlink(victim_path, link_path) == 0) {
        const char *sym_json =
            "{\"exit_code\":0,\"artifacts\":[{\"filename\":\"sym.txt\",\"content_base64\":\"UFdORUQ=\"}]}";
        rc = parse_and_print_response(sym_json, 1, sub_dir, NULL);
        size_t vlen = 0;
        char *vdata = read_file(victim_path, &vlen);
        CHECK(rc != 0 && vdata != NULL && vlen == 4 && memcmp(vdata, "KEEP", 4) == 0,
              "symlink inside artifact_dir is refused via O_NOFOLLOW without modifying target");
        free(vdata);
        unlink(link_path);
    }

    unlink(good_path);
    unlink(victim_path);
    rmdir(sub_dir);
    rmdir(tmpdir);
}

/* ============================================================================
 * #053: read_file() on non-seekable inputs (FIFO where ftell() == -1)
 * ============================================================================ */

static void test_read_file_non_seekable(void) {
    printf("\nTesting #053: read_file() on non-seekable FIFO...\n");

    char tmpdir_tmpl[] = "/tmp/un_audit_fifo_XXXXXX";
    char *tmpdir = mkdtemp(tmpdir_tmpl);
    CHECK(tmpdir != NULL, "created temp directory for FIFO test");
    if (!tmpdir) return;

    char fifo_path[512];
    snprintf(fifo_path, sizeof(fifo_path), "%s/input.pipe", tmpdir);
    if (mkfifo(fifo_path, 0600) != 0) {
        FAIL("mkfifo failed");
        rmdir(tmpdir);
        return;
    }

    /* Stream 20000 bytes (larger than initial 4096-byte buffer and 8192-byte chunk) */
    const size_t expected_len = 20000;
    pid_t pid = fork();
    if (pid == 0) {
        int fd = open(fifo_path, O_WRONLY);
        if (fd >= 0) {
            char chunk[1000];
            memset(chunk, 'A', sizeof(chunk));
            for (int i = 0; i < 20; i++) {
                size_t off = 0;
                while (off < sizeof(chunk)) {
                    ssize_t w = write(fd, chunk + off, sizeof(chunk) - off);
                    if (w <= 0) break;
                    off += (size_t)w;
                }
            }
            close(fd);
        }
        _exit(0);
    }

    size_t got_len = 0;
    char *data = read_file(fifo_path, &got_len);
    int status = 0;
    waitpid(pid, &status, 0);

    int all_a = (data != NULL && got_len == expected_len);
    if (all_a) {
        for (size_t i = 0; i < got_len; i++) {
            if (data[i] != 'A') { all_a = 0; break; }
        }
    }
    CHECK(all_a && data[got_len] == '\0',
          "read_file() reads 20000 bytes cleanly from non-seekable FIFO without overflow");
    free(data);

    unlink(fifo_path);
    rmdir(tmpdir);
}

/* ============================================================================
 * #054: base64_decode() empty input, < 4, invalid bytes, and padding checks
 * ============================================================================ */

static void test_base64_decode_safety(void) {
    printf("\nTesting #054: base64_decode() edge cases...\n");

    size_t out_len = 999;
    unsigned char *empty = base64_decode("", 0, &out_len);
    CHECK(empty != NULL && out_len == 0 && empty[0] == '\0',
          "base64_decode(\"\", 0) returns empty NUL-terminated buffer with out_len == 0");
    free(empty);

    out_len = 999;
    unsigned char *empty_null = base64_decode(NULL, 0, &out_len);
    CHECK(empty_null != NULL && out_len == 0,
          "base64_decode(NULL, 0) returns empty buffer safely");
    free(empty_null);

    CHECK(base64_decode("A", 1, &out_len) == NULL && out_len == 0, "rejects length 1");
    CHECK(base64_decode("AB", 2, &out_len) == NULL && out_len == 0, "rejects length 2");
    CHECK(base64_decode("ABC", 3, &out_len) == NULL && out_len == 0, "rejects length 3");
    CHECK(base64_decode("====", 4, &out_len) == NULL, "rejects all-padding ====");
    CHECK(base64_decode("AA=A", 4, &out_len) == NULL, "rejects malformed padding AA=A");
    CHECK(base64_decode("AA==AAAA", 8, &out_len) == NULL, "rejects mid-stream padding");
    CHECK(base64_decode("AB!D", 4, &out_len) == NULL, "rejects non-base64 character '!'");

    unsigned char *hello = base64_decode("SGVsbG8=", 8, &out_len);
    CHECK(hello != NULL && out_len == 5 && memcmp(hello, "Hello", 5) == 0,
          "decodes valid base64 SGVsbG8= -> Hello");
    free(hello);

    const unsigned char raw[5] = {0x00, 0x7F, 0x80, 0xFE, 0xFF};
    size_t enc_len = 0;
    char *enc = base64_encode(raw, sizeof(raw), &enc_len);
    unsigned char *dec = enc ? base64_decode(enc, enc_len, &out_len) : NULL;
    CHECK(dec != NULL && out_len == sizeof(raw) && memcmp(dec, raw, sizeof(raw)) == 0,
          "binary round-trip base64_encode -> base64_decode succeeds");
    free(enc);
    free(dec);
}

/* ============================================================================
 * #051, #052, #056, #057: Offline loopback HTTP mock server tests
 * ============================================================================ */

static int read_full_http_request(int fd, char **out_buf, size_t *out_len) {
    size_t cap = 4096;
    size_t len = 0;
    char *buf = malloc(cap);
    if (!buf) return -1;

    size_t header_end = 0;
    size_t content_length = 0;
    int headers_done = 0;

    for (;;) {
        if (len + 1 >= cap) {
            cap *= 2;
            if (cap > 2 * 1024 * 1024) {
                free(buf);
                return -1;
            }
            char *tmp = realloc(buf, cap);
            if (!tmp) {
                free(buf);
                return -1;
            }
            buf = tmp;
        }
        ssize_t n = read(fd, buf + len, cap - len - 1);
        if (n <= 0) break;
        len += (size_t)n;
        buf[len] = '\0';

        if (!headers_done) {
            char *sep = strstr(buf, "\r\n\r\n");
            if (sep) {
                headers_done = 1;
                header_end = (size_t)(sep - buf) + 4;
                /* Case-insensitive search for Content-Length */
                const char *p = buf;
                while (p < sep) {
                    if (strncasecmp(p, "Content-Length:", 15) == 0) {
                        content_length = (size_t)strtoull(p + 15, NULL, 10);
                        break;
                    }
                    const char *nl = strstr(p, "\r\n");
                    if (!nl || nl >= sep) break;
                    p = nl + 2;
                }
            }
        }
        if (headers_done && len >= header_end + content_length) {
            break;
        }
    }

    *out_buf = buf;
    *out_len = len;
    return 0;
}

static void send_http_reply_hdr(int fd, int status, const char *reason,
                                const char *extra_hdr, const char *body) {
    size_t body_len = body ? strlen(body) : 0;
    char hdr[512];
    int hlen = snprintf(hdr, sizeof(hdr),
                        "HTTP/1.1 %d %s\r\n"
                        "Content-Type: application/json\r\n"
                        "%s"
                        "Content-Length: %zu\r\n"
                        "Connection: close\r\n\r\n",
                        status, reason, extra_hdr ? extra_hdr : "", body_len);
    if (hlen > 0) {
        if (write(fd, hdr, (size_t)hlen) < 0) { /* ignore */ }
    }
    if (body_len > 0) {
        if (write(fd, body, body_len) < 0) { /* ignore */ }
    }
}

static void send_http_reply(int fd, int status, const char *reason, const char *body) {
    send_http_reply_hdr(fd, status, reason, NULL, body);
}

static int extract_http_header(const char *req, const char *name, char *out, size_t out_cap) {
    const char *sep = strstr(req, "\r\n\r\n");
    if (!sep) return 0;
    size_t nlen = strlen(name);
    const char *p = req;
    while (p < sep) {
        const char *nl = strstr(p, "\r\n");
        if (!nl || nl > sep) nl = sep;
        if ((size_t)(nl - p) > nlen + 1 && strncasecmp(p, name, nlen) == 0 && p[nlen] == ':') {
            const char *v = p + nlen + 1;
            while (v < nl && (*v == ' ' || *v == '\t')) v++;
            size_t vlen = (size_t)(nl - v);
            if (vlen >= out_cap) vlen = out_cap - 1;
            memcpy(out, v, vlen);
            out[vlen] = '\0';
            return 1;
        }
        p = nl + 2;
    }
    return 0;
}

static void run_mock_server(int listen_fd) {
    int poll_429_count = 0;
    for (;;) {
        int cfd = accept(listen_fd, NULL, NULL);
        if (cfd < 0) {
            if (errno == EINTR) continue;
            break;
        }

        char *req = NULL;
        size_t req_len = 0;
        if (read_full_http_request(cfd, &req, &req_len) != 0 || !req) {
            close(cfd);
            continue;
        }

        /* Parse request line: METHOD PATH HTTP/1.1 */
        char method[16] = {0};
        char path[256] = {0};
        sscanf(req, "%15s %255s", method, path);
        const char *body = strstr(req, "\r\n\r\n");
        body = body ? body + 4 : "";

        /* Route mock responses */
        if (strcmp(method, "POST") == 0 && strcmp(path, "/images") == 0) {
            /* #051: verify large payload + escaped injection did NOT inject raw "evil":true */
            if (strstr(body, "\"src-async-202\"") != NULL) {
                /* W26: asynchronous publish answers 202 with only a job_id */
                send_http_reply(cfd, 202, "Accepted", "{\"job_id\":\"job-publish-1\",\"status\":\"pending\"}");
            } else if (strstr(body, "\"src-image-id\"") != NULL) {
                send_http_reply(cfd, 201, "Created", "{\"image_id\":\"img-alt-key\"}");
            } else if (strstr(body, "\"evil\":true") != NULL) {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"unquoted injection detected\"}");
            } else if (strlen(body) > 8000 && strstr(body, "\\\"evil\\\":true") != NULL) {
                send_http_reply(cfd, 201, "Created", "{\"id\":\"img-large-ok\"}");
            } else {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"unexpected publish body\"}");
            }
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-1/spawn") == 0) {
            if (strstr(body, "\"injected\":1") != NULL) {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"injection detected\"}");
            } else if (strlen(body) > 8000) {
                send_http_reply(cfd, 201, "Created", "{\"id\":\"svc-spawned-ok\"}");
            } else {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"body too small\"}");
            }
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-1/clone") == 0) {
            if (strlen(body) > 8000) {
                send_http_reply(cfd, 201, "Created", "{\"id\":\"img-cloned-ok\"}");
            } else {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"body too small\"}");
            }
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/sessions") == 0) {
            if (strstr(body, "\"vcpu\":99") != NULL) {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"json injection\"}");
            } else {
                send_http_reply(cfd, 201, "Created", "{\"session_id\":\"sess-safe-1\",\"status\":\"running\"}");
            }
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/services") == 0) {
            /* #052: verify control-char 6x expansion (\\u0001) did not overflow or corrupt */
            if (strstr(body, "\\u0001") != NULL && strlen(body) > 10000) {
                send_http_reply(cfd, 201, "Created", "{\"id\":\"svc-big-ok\"}");
            } else {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"unexpected service body\"}");
            }
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/images/img-empty-502") == 0) {
            /* #056: 0-byte HTTP error response */
            send_http_reply(cfd, 502, "Bad Gateway", "");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-deny/lock") == 0) {
            send_http_reply(cfd, 403, "Forbidden", "{\"error\":\"forbidden\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-ok/lock") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"locked\":true}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-deny/visibility") == 0) {
            send_http_reply(cfd, 403, "Forbidden", "{\"error\":\"forbidden\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-ok/visibility") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"visibility\":\"public\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-deny/grant") == 0) {
            send_http_reply(cfd, 500, "Internal Server Error", "");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-ok/grant") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"granted\":true}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-deny/revoke") == 0) {
            send_http_reply(cfd, 403, "Forbidden", "{\"error\":\"forbidden\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-ok/revoke") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"revoked\":true}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-deny/transfer") == 0) {
            send_http_reply(cfd, 401, "Unauthorized", "");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/images/img-ok/transfer") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"transferred\":true}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/sessions/sess-1/execute") == 0) {
            /* W28: router requires {"language","code"} and rejects legacy {"command"} */
            if (strstr(body, "\"language\":\"bash\"") == NULL ||
                strstr(body, "\"code\":") == NULL ||
                strstr(body, "\"command\":") != NULL) {
                send_http_reply(cfd, 400, "Bad Request",
                                "{\"error\":\"language and code are required\"}");
            } else if (strstr(body, "\"code\":\"echo \\\"q\\\"\\n\"") != NULL) {
                /* Escaped quotes/newline survived JSON encoding intact */
                send_http_reply(cfd, 200, "OK", "{\"stdout\":\"escaped-ok\\n\",\"stderr\":\"\",\"exit_code\":0}");
            } else {
                send_http_reply(cfd, 200, "OK", "{\"stdout\":\"sess-out\\n\",\"stderr\":\"\",\"exit_code\":0}");
            }
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/services/svc-1/fork") == 0) {
            /* W28: fork must send "network_mode", never the legacy "network" key */
            if (strstr(body, "\"network\":") != NULL) {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"unknown key network\"}");
            } else if (strstr(body, "\"network_mode\":\"semitrusted\"") != NULL) {
                send_http_reply(cfd, 201, "Created", "{\"service_id\":\"svc-forked\"}");
            } else {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"network_mode missing\"}");
            }
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/sessions") == 0) {
            /* W27/W28: item 0 omits optional fields; item 1 carries them all */
            send_http_reply(cfd, 200, "OK",
                            "{\"sessions\":[{\"id\":\"sess-bare\"},"
                            "{\"id\":\"sess-full\",\"container_name\":\"c-full\",\"status\":\"running\","
                            "\"network_mode\":\"semitrusted\",\"vcpu\":4,"
                            "\"created_at\":\"2026-12-06T12:34:56Z\",\"last_activity\":\"2025-01-02T03:04:05Z\"}]}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/services/svc-1/execute") == 0) {
            send_http_reply(cfd, 202, "Accepted", "{\"job_id\":\"job-svc-1\",\"status\":\"pending\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/services/svc-busy/execute") == 0) {
            send_http_reply(cfd, 409, "Conflict",
                            "{\"error\":\"service_busy\",\"message\":\"Service is currently deploying\"}");
        } else if (strcmp(method, "GET") == 0 && strncmp(path, "/services/svc-err/logs", 22) == 0) {
            send_http_reply(cfd, 500, "Internal Server Error",
                            "{\"error\":\"log_store_down\",\"message\":\"Log backend unavailable\"}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/jobs/job-svc-1") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"job_id\":\"job-svc-1\",\"status\":\"completed\",\"stdout\":\"svc-out\\n\",\"stderr\":\"\",\"exit_code\":0}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/jobs/job-poll-403") == 0) {
            send_http_reply(cfd, 403, "Forbidden", "{\"error\":\"forbidden\",\"message\":\"Job access denied\"}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/jobs/job-poll-429") == 0) {
            poll_429_count++;
            if (poll_429_count == 1) {
                send_http_reply_hdr(cfd, 429, "Too Many Requests", "Retry-After: 0\r\n",
                                    "{\"error\":\"rate_limit_exceeded\",\"message\":\"Slow down\"}");
            } else {
                send_http_reply(cfd, 200, "OK",
                                "{\"job_id\":\"job-poll-429\",\"status\":\"completed\",\"stdout\":\"after-429\\n\",\"stderr\":\"\",\"exit_code\":0}");
            }
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/redirect-probe") == 0) {
            send_http_reply_hdr(cfd, 302, "Found", "Location: /redirect-target\r\n",
                                "{\"error\":\"moved\"}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/redirect-target") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"leaked\":true}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/jobs/job-get-429") == 0) {
            send_http_reply_hdr(cfd, 429, "Too Many Requests", "Retry-After: 7\r\n",
                                "{\"error\":\"rate_limit_exceeded\",\"message\":\"Slow down jobs\",\"retry_after\":99}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/jobs") == 0) {
            send_http_reply(cfd, 403, "Forbidden",
                            "{\"error\":\"credit_required\",\"message\":\"Jobs listing requires credit\",\"buy_credit_url\":\"https://unsandbox.com/buy-credit?key=jobs\"}");
        } else if (strcmp(method, "DELETE") == 0 && strcmp(path, "/jobs/job-cancel-1") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"status\":\"cancelled\",\"raw_json_leak_marker\":true}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/execute/async") == 0) {
            send_http_reply(cfd, 202, "Accepted", "{\"job_id\":\"job-async-1\",\"status\":\"pending\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/execute") == 0) {
            if (strstr(body, "TRIGGER_402") != NULL) {
                send_http_reply(cfd, 402, "Payment Required",
                                "{\"error\":\"out_of_credit\",\"message\":\"Insufficient credit balance\",\"balance\":\"0.00\",\"buy_credit_url\":\"https://unsandbox.com/buy-credit?key=test\"}");
            } else if (strstr(body, "TRIGGER_EXEC_429") != NULL) {
                send_http_reply_hdr(cfd, 429, "Too Many Requests", "Retry-After: 11\r\n",
                                    "{\"error\":\"free_cap_reached\",\"message\":\"Free cap reached\",\"retry_after\":99,\"buy_credit_url\":\"https://unsandbox.com/buy-credit?key=exec\"}");
            } else if (strstr(body, "TRIGGER_503") != NULL) {
                send_http_reply(cfd, 503, "Service Unavailable",
                                "{\"error\":\"pool_overloaded\",\"message\":\"All runners busy\"}");
            } else if (strstr(body, "TRIGGER_POLL_403") != NULL) {
                send_http_reply(cfd, 200, "OK", "{\"job_id\":\"job-poll-403\",\"status\":\"pending\"}");
            } else if (strstr(body, "TRIGGER_POLL_429") != NULL) {
                send_http_reply(cfd, 200, "OK", "{\"job_id\":\"job-poll-429\",\"status\":\"pending\"}");
            } else {
                send_http_reply(cfd, 200, "OK", "{\"stdout\":\"ok\\n\",\"stderr\":\"\",\"exit_code\":0}");
            }
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/keys/validate") == 0) {
            char auth[256] = {0}, ts[64] = {0}, sig[128] = {0};
            extract_http_header(req, "Authorization", auth, sizeof(auth));
            extract_http_header(req, "X-Timestamp", ts, sizeof(ts));
            extract_http_header(req, "X-Signature", sig, sizeof(sig));
            if (strstr(auth, "unsb-pk-crlf-0000") != NULL) {
                /* Verify HMAC was computed using sk WITHOUT trailing \r */
                char msg[256];
                snprintf(msg, sizeof(msg), "%s:POST:/keys/validate:", ts);
                char *expected = unsandbox_hmac_sign("unsb-sk-crlf-secret0", msg);
                int match = (expected && strcmp(expected, sig) == 0);
                free(expected);
                if (match) {
                    send_http_reply(cfd, 200, "OK",
                                    "{\"valid\":true,\"status\":\"active\",\"billing\":\"credit\",\"balance\":\"9.99\",\"concurrency\":2}");
                } else {
                    send_http_reply(cfd, 401, "Unauthorized", "{\"error\":\"Invalid HMAC signature (CR leak?)\"}");
                }
            } else if (strstr(auth, "unsb-pk-crlf-1111") != NULL) {
                char msg[256];
                snprintf(msg, sizeof(msg), "%s:POST:/keys/validate:", ts);
                char *expected = unsandbox_hmac_sign("unsb-sk-crlf-secret1", msg);
                int match = (expected && strcmp(expected, sig) == 0);
                free(expected);
                if (match) {
                    send_http_reply(cfd, 200, "OK",
                                    "{\"valid\":true,\"status\":\"active\",\"billing\":\"free\",\"concurrency\":1}");
                } else {
                    send_http_reply(cfd, 401, "Unauthorized", "{\"error\":\"Invalid HMAC signature (account 1)\"}");
                }
            } else if (strstr(auth, "unsb-pk-info-0001") != NULL) {
                send_http_reply(cfd, 200, "OK",
                                "{\"valid\":true,\"status\":\"active\",\"billing\":\"credit\","
                                "\"rate_per_minute\":120,\"burst\":20,\"concurrency\":4}");
            } else if (strstr(auth, "unsb-pk-expired") != NULL) {
                send_http_reply(cfd, 401, "Unauthorized", "{\"error\":\"API key has expired\"}");
            } else if (strstr(auth, "unsb-pk-suspended") != NULL) {
                send_http_reply(cfd, 401, "Unauthorized", "{\"error\":\"API key is suspended\"}");
            } else {
                send_http_reply(cfd, 200, "OK", "{\"valid\":true,\"status\":\"active\",\"billing\":\"free\"}");
            }
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/services/svc-1/env/export") == 0) {
            send_http_reply(cfd, 200, "OK", "{\"env\":\"FOO=bar\\n\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/sessions/sess-1/snapshot") == 0) {
            send_http_reply(cfd, 201, "Created", "{\"id\":\"snap-sess-1\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/services/svc-1/snapshot") == 0) {
            send_http_reply(cfd, 201, "Created", "{\"id\":\"snap-svc-1\"}");
        } else if (strcmp(method, "POST") == 0 && strcmp(path, "/snapshots/snap-1/clone") == 0) {
            if (strstr(body, "\"type\":\"service\"") != NULL && strstr(body, "\"ports\":[8080,8443]") != NULL) {
                send_http_reply(cfd, 201, "Created", "{\"service_id\":\"svc-from-snap\"}");
            } else {
                send_http_reply(cfd, 400, "Bad Request", "{\"error\":\"bad clone payload\"}");
            }
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/services/svc-bool-true") == 0) {
            /* W26: JSON booleans (true) — atoll("true") used to read these as 0 */
            send_http_reply(cfd, 200, "OK",
                            "{\"id\":\"svc-bool-true\",\"status\":\"running\",\"vcpu\":2,"
                            "\"locked\": true,\"unfreeze_on_demand\":true}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/services/svc-bool-false") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"id\":\"svc-bool-false\",\"status\":\"frozen\",\"vcpu\":1,"
                            "\"locked\":false,\"unfreeze_on_demand\":null}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/services/svc-arrays") == 0) {
            /* W30: live API shape — ports/custom_domains are arrays, times are ISO-8601 */
            send_http_reply(cfd, 200, "OK",
                            "{\"id\":\"svc-arrays\",\"status\":\"running\","
                            "\"note\":\"\\\"ports\\\":\\\"spoof\\\"\","
                            "\"ports\":[8080,8443],"
                            "\"custom_domains\":[\"a.example.com\",\"b.example.com\"],"
                            "\"created_at\":\"2026-12-06T12:34:56.789+02:00\","
                            "\"last_activity\":\"2025-01-02T03:04:05Z\"}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/services/svc-unsigned") == 0) {
            /* Reached only if a request went out despite failed HMAC signing */
            send_http_reply(cfd, 200, "OK", "{\"id\":\"svc-unsigned\",\"status\":\"running\"}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/services") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"services\":[{\"id\":\"svc-bare\"},"
                            "{\"id\":\"svc-a\",\"name\":\"alpha\",\"network_mode\":\"semitrusted\","
                            "\"locked\":true,\"unfreeze_on_demand\":true,"
                            "\"ports\": [8080, 8443],\"custom_domains\":[\"a.example.com\"],"
                            "\"created_at\":\"2026-12-06T12:34:56Z\",\"last_activity\":1735787045},"
                            "{\"id\":\"svc-b\",\"locked\":false,\"unfreeze_on_demand\":false,"
                            "\"ports\":\"9000\",\"domains\":[\"old.example.com\",\"b.example.com\"]}]}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/snapshots/snap-bool") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"id\":\"snap-bool\",\"hot\":true,\"locked\":true,\"size_bytes\":4096,"
                            "\"created_at\":\"2026-12-06T12:34:56Z\"}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/snapshots") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"snapshots\":[{\"id\":\"snap-bare\"},"
                            "{\"id\":\"snap-a\",\"name\":\"snap-name\",\"type\":\"session\","
                            "\"hot\":true,\"locked\":true},"
                            "{\"id\":\"snap-b\",\"hot\":false,\"locked\":false}]}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/images/img-bool") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"id\":\"img-bool\",\"name\":\"b\",\"visibility\":\"private\",\"locked\":true}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/images/owned") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"images\":[{\"id\":\"img-owned-1\",\"name\":\"n1\",\"visibility\":\"private\"}]}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/images/public") == 0) {
            send_http_reply(cfd, 200, "OK",
                            "{\"images\":[{\"id\":\"img-bare\"},"
                            "{\"id\":\"img-full\",\"name\":\"full\",\"description\":\"desc\","
                            "\"visibility\":\"public\",\"locked\":true,"
                            "\"created_at\":\"2025-01-02T03:04:05Z\"}]}");
        } else if (strcmp(method, "GET") == 0 && strcmp(path, "/images") == 0) {
            send_http_reply(cfd, 503, "Service Unavailable",
                            "{\"error\":\"image_store_busy\",\"message\":\"Image registry maintenance\"}");
        } else {
            send_http_reply(cfd, 404, "Not Found", "{\"error\":\"mock route mismatch\"}");
        }

        free(req);
        close(cfd);
    }
}

static size_t discard_write_cb(void *ptr, size_t size, size_t nmemb, void *userdata) {
    (void)ptr;
    (void)userdata;
    return size * nmemb;
}

/* Helper to run the CLI binary capturing stdout and stderr separately */
static int run_cli_capture(const char *const argv[], const char *home_dir,
                           const char *api_url, const char *pk, const char *sk,
                           const char *env_account,
                           char *out_buf, size_t out_cap,
                           char *err_buf, size_t err_cap) {
    int out_pipe[2], err_pipe[2];
    if (pipe(out_pipe) != 0) return -1;
    if (pipe(err_pipe) != 0) { close(out_pipe[0]); close(out_pipe[1]); return -1; }

    pid_t pid = fork();
    if (pid < 0) {
        close(out_pipe[0]); close(out_pipe[1]);
        close(err_pipe[0]); close(err_pipe[1]);
        return -1;
    }
    if (pid == 0) {
        close(out_pipe[0]);
        close(err_pipe[0]);
        dup2(out_pipe[1], STDOUT_FILENO);
        dup2(err_pipe[1], STDERR_FILENO);
        close(out_pipe[1]);
        close(err_pipe[1]);

        if (home_dir) setenv("HOME", home_dir, 1);
        if (api_url) {
            setenv("UNSANDBOX_API_URL", api_url, 1);
            setenv("UNSANDBOX_PORTAL_URL", api_url, 1);
        }
        if (pk) setenv("UNSANDBOX_PUBLIC_KEY", pk, 1); else unsetenv("UNSANDBOX_PUBLIC_KEY");
        if (sk) setenv("UNSANDBOX_SECRET_KEY", sk, 1); else unsetenv("UNSANDBOX_SECRET_KEY");
        if (env_account) setenv("UNSANDBOX_ACCOUNT", env_account, 1); else unsetenv("UNSANDBOX_ACCOUNT");

        execv(argv[0], (char *const *)argv);
        _exit(127);
    }

    close(out_pipe[1]);
    close(err_pipe[1]);

    size_t olen = 0, elen = 0;
    if (out_buf && out_cap > 0) out_buf[0] = '\0';
    if (err_buf && err_cap > 0) err_buf[0] = '\0';

    char tmp[1024];
    ssize_t n;
    while ((n = read(out_pipe[0], tmp, sizeof(tmp))) > 0) {
        if (out_buf && olen + 1 < out_cap) {
            size_t copy = (size_t)n;
            if (olen + copy >= out_cap) copy = out_cap - 1 - olen;
            memcpy(out_buf + olen, tmp, copy);
            olen += copy;
            out_buf[olen] = '\0';
        }
    }
    while ((n = read(err_pipe[0], tmp, sizeof(tmp))) > 0) {
        if (err_buf && elen + 1 < err_cap) {
            size_t copy = (size_t)n;
            if (elen + copy >= err_cap) copy = err_cap - 1 - elen;
            memcpy(err_buf + elen, tmp, copy);
            elen += copy;
            err_buf[elen] = '\0';
        }
    }
    close(out_pipe[0]);
    close(err_pipe[0]);

    int status = 0;
    waitpid(pid, &status, 0);
    return WIFEXITED(status) ? WEXITSTATUS(status) : 128;
}

static void test_http_and_library_contracts(void) {
    printf("\nTesting #051, #052, #056, #057: payload safety, 0-byte responses, and library contracts...\n");

    int lfd = socket(AF_INET, SOCK_STREAM, 0);
    CHECK(lfd >= 0, "created loopback socket for mock API server");
    if (lfd < 0) return;

    int opt = 1;
    setsockopt(lfd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt));

    struct sockaddr_in addr;
    memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    addr.sin_port = 0;

    if (bind(lfd, (struct sockaddr *)&addr, sizeof(addr)) != 0 || listen(lfd, 16) != 0) {
        FAIL("bind/listen on loopback failed");
        close(lfd);
        return;
    }

    socklen_t alen = sizeof(addr);
    getsockname(lfd, (struct sockaddr *)&addr, &alen);
    int port = ntohs(addr.sin_port);

    pid_t srv_pid = fork();
    if (srv_pid == 0) {
        run_mock_server(lfd);
        _exit(0);
    }
    close(lfd);

    char api_url[64];
    snprintf(api_url, sizeof(api_url), "http://127.0.0.1:%d", port);
    setenv("UNSANDBOX_API_URL", api_url, 1);

    const char *pk = "unsb-pk-test-0000-0000-0000";
    const char *sk = "unsb-sk-test0-00000-00000-00000";

    /* Build >8KB string for overflow tests (#051) */
    char *big = malloc(9001);
    memset(big, 'x', 9000);
    big[9000] = '\0';

    /* #051: image_publish with >8KB description and JSON injection in source_type */
    char *pub_id = unsandbox_image_publish("service\",\"evil\":true,\"x\":\"", "src-1", "myimg", big, pk, sk);
    CHECK(pub_id != NULL && strcmp(pub_id, "img-large-ok") == 0,
          "#051 unsandbox_image_publish handles >8KB fields and escapes source_type safely");
    free(pub_id);

    /* #051: image_spawn with >8KB bootstrap and JSON injection in ports/network_mode */
    char *spawn_id = unsandbox_image_spawn("img-1", "svc", "80\",\"injected\":1,\"z\":\"",
                                           big, "zerotrust\",\"injected\":1,\"y\":\"", pk, sk);
    CHECK(spawn_id != NULL && strcmp(spawn_id, "svc-spawned-ok") == 0,
          "#051 unsandbox_image_spawn handles >8KB bootstrap and escapes ports/network_mode");
    free(spawn_id);

    /* #051: image_clone with >8KB description */
    char *clone_img_id = unsandbox_image_clone("img-1", "cloned", big, pk, sk);
    CHECK(clone_img_id != NULL && strcmp(clone_img_id, "img-cloned-ok") == 0,
          "#051 unsandbox_image_clone handles >8KB description without stack overflow");
    free(clone_img_id);

    free(big);

    /* #052: session_create escapes network_mode and shell (blocks vcpu injection) */
    unsandbox_session_t *sess = unsandbox_session_create(
        "zerotrust\",\"vcpu\":99,\"x\":\"", "bash\",\"vcpu\":99,\"y\":\"", pk, sk);
    CHECK(sess != NULL && sess->id != NULL && strcmp(sess->id, "sess-safe-1") == 0,
          "#052 unsandbox_session_create escapes network_mode and shell");
    unsandbox_free_session(sess);

    /* #052: service_create handles 6x control-character expansion without heap overflow */
    char *ctrl_boot = malloc(2501);
    memset(ctrl_boot, 0x01, 2500);
    ctrl_boot[2500] = '\0';
    char *svc_big = unsandbox_service_create("svc-ctrl", "8080", "a.example.com",
                                             ctrl_boot, "zerotrust", pk, sk);
    CHECK(svc_big != NULL && strcmp(svc_big, "svc-big-ok") == 0,
          "#052 unsandbox_service_create safely handles 6x control-char expansion (>15KB escaped)");
    free(svc_big);
    free(ctrl_boot);

    /* #056: 0-byte HTTP 502 response must not OOB read or crash */
    unsandbox_image_t *empty_img = unsandbox_image_get("img-empty-502", pk, sk);
    CHECK(empty_img == NULL,
          "#056 0-byte HTTP 502 response handled cleanly with NUL-terminated ResponseBuffer");

    /* #057: image security controls require 2xx HTTP status */
    CHECK(unsandbox_image_lock("img-deny", pk, sk) != 0,
          "#057 unsandbox_image_lock returns error on HTTP 403");
    CHECK(unsandbox_image_lock("img-ok", pk, sk) == 0,
          "#057 unsandbox_image_lock returns 0 on HTTP 200");

    CHECK(unsandbox_image_set_visibility("img-deny", "public", pk, sk) != 0,
          "#057 unsandbox_image_set_visibility returns error on HTTP 403");
    CHECK(unsandbox_image_set_visibility("img-ok", "public", pk, sk) == 0,
          "#057 unsandbox_image_set_visibility returns 0 on HTTP 200");

    CHECK(unsandbox_image_grant_access("img-deny", "unsb-pk-other", pk, sk) != 0,
          "#057 unsandbox_image_grant_access returns error on HTTP 500 (empty body)");
    CHECK(unsandbox_image_grant_access("img-ok", "unsb-pk-other", pk, sk) == 0,
          "#057 unsandbox_image_grant_access returns 0 on HTTP 200");

    CHECK(unsandbox_image_revoke_access("img-deny", "unsb-pk-other", pk, sk) != 0,
          "#057 unsandbox_image_revoke_access returns error on HTTP 403");
    CHECK(unsandbox_image_revoke_access("img-ok", "unsb-pk-other", pk, sk) == 0,
          "#057 unsandbox_image_revoke_access returns 0 on HTTP 200");

    CHECK(unsandbox_image_transfer("img-deny", "unsb-pk-other", pk, sk) != 0,
          "#057 unsandbox_image_transfer returns error on HTTP 401 (empty body)");
    CHECK(unsandbox_image_transfer("img-ok", "unsb-pk-other", pk, sk) == 0,
          "#057 unsandbox_image_transfer returns 0 on HTTP 200");

    /* #057: fixed library API contracts */
    unsandbox_result_t *sess_res = unsandbox_session_execute("sess-1", "echo hi", pk, sk);
    CHECK(sess_res != NULL && sess_res->success && sess_res->stdout_str &&
          strcmp(sess_res->stdout_str, "sess-out\n") == 0,
          "#057/W28 unsandbox_session_execute POSTs {\"language\":\"bash\",\"code\":...} to /sessions/:id/execute");
    unsandbox_free_result(sess_res);

    unsandbox_result_t *sess_esc = unsandbox_session_execute("sess-1", "echo \"q\"\n", pk, sk);
    CHECK(sess_esc != NULL && sess_esc->success && sess_esc->stdout_str &&
          strcmp(sess_esc->stdout_str, "escaped-ok\n") == 0,
          "W28 unsandbox_session_execute JSON-escapes quotes and newlines in code");
    unsandbox_free_result(sess_esc);

    unsandbox_result_t *svc_res = unsandbox_service_execute("svc-1", "echo hi", 5000, pk, sk);
    CHECK(svc_res != NULL && svc_res->success && svc_res->stdout_str &&
          strcmp(svc_res->stdout_str, "svc-out\n") == 0,
          "#057 unsandbox_service_execute handles HTTP 202 + polls /jobs/:id");
    unsandbox_free_result(svc_res);

    char *exported_env = unsandbox_service_env_export("svc-1", pk, sk);
    CHECK(exported_env != NULL && strcmp(exported_env, "FOO=bar\n") == 0,
          "#057 unsandbox_service_env_export calls POST /services/:id/env/export");
    free(exported_env);

    char *snap_sess = unsandbox_snapshot_session("sess-1", "backup", 1, pk, sk);
    CHECK(snap_sess != NULL && strcmp(snap_sess, "snap-sess-1") == 0,
          "#057 unsandbox_snapshot_session calls POST /sessions/:id/snapshot");
    free(snap_sess);

    char *snap_svc = unsandbox_snapshot_service("svc-1", "backup", 0, pk, sk);
    CHECK(snap_svc != NULL && strcmp(snap_svc, "snap-svc-1") == 0,
          "#057 unsandbox_snapshot_service calls POST /services/:id/snapshot");
    free(snap_svc);

    char *cloned_svc = unsandbox_snapshot_clone("snap-1", "service", "cloned", "8080,8443", NULL, pk, sk);
    CHECK(cloned_svc != NULL && strcmp(cloned_svc, "svc-from-snap") == 0,
          "#057 unsandbox_snapshot_clone symbol exists and calls POST /snapshots/:id/clone");
    free(cloned_svc);

    unsandbox_image_list_t *owned = unsandbox_image_list("owned", pk, sk);
    CHECK(owned != NULL && owned->count == 1 && owned->images[0].id &&
          strcmp(owned->images[0].id, "img-owned-1") == 0,
          "#057 unsandbox_image_list(\"owned\") calls GET /images/owned");
    unsandbox_free_image_list(owned);

    /* Library route fixes: unsandbox_execute_async -> POST /execute/async */
    char *async_jid = unsandbox_execute_async("python", "print(1)", pk, sk);
    CHECK(async_jid != NULL && strcmp(async_jid, "job-async-1") == 0,
          "unsandbox_execute_async calls POST /execute/async");
    free(async_jid);

    /* Library unsandbox_cancel_job captures body (no stdout leak) */
    CHECK(unsandbox_cancel_job("job-cancel-1", pk, sk) == 0,
          "unsandbox_cancel_job returns 0 on HTTP 200");

    /* W26: lock / hot / unfreeze_on_demand are JSON booleans, not numbers */
    unsandbox_service_t *svc_t = unsandbox_service_get("svc-bool-true", pk, sk);
    CHECK(svc_t != NULL && svc_t->locked == 1 && svc_t->unfreeze_on_demand == 1 && svc_t->vcpu == 2,
          "W26 unsandbox_service_get parses \"locked\":true / \"unfreeze_on_demand\":true as 1");
    unsandbox_free_service(svc_t);

    unsandbox_service_t *svc_f = unsandbox_service_get("svc-bool-false", pk, sk);
    CHECK(svc_f != NULL && svc_f->locked == 0 && svc_f->unfreeze_on_demand == 0,
          "W26 unsandbox_service_get parses false / null booleans as 0");
    unsandbox_free_service(svc_f);

    unsandbox_service_list_t *svc_list = unsandbox_service_list(pk, sk);
    CHECK(svc_list != NULL && svc_list->count == 3 &&
          svc_list->services[1].locked == 1 && svc_list->services[1].unfreeze_on_demand == 1 &&
          svc_list->services[2].locked == 0 && svc_list->services[2].unfreeze_on_demand == 0,
          "W26 unsandbox_service_list parses per-service JSON booleans");
    CHECK(svc_list != NULL && svc_list->count == 3 &&
          svc_list->services[0].id && strcmp(svc_list->services[0].id, "svc-bare") == 0 &&
          svc_list->services[0].name == NULL && svc_list->services[0].network_mode == NULL &&
          svc_list->services[0].locked == 0 && svc_list->services[0].unfreeze_on_demand == 0 &&
          svc_list->services[1].name && strcmp(svc_list->services[1].name, "alpha") == 0,
          "W27 unsandbox_service_list: item 0 missing name/locked/unfreeze_on_demand does not bleed from item 1");
    CHECK(svc_list != NULL && svc_list->count == 3 &&
          svc_list->services[1].ports && strcmp(svc_list->services[1].ports, "8080,8443") == 0 &&
          svc_list->services[1].domains && strcmp(svc_list->services[1].domains, "a.example.com") == 0,
          "W30 unsandbox_service_list joins \"ports\": [8080, 8443] and \"custom_domains\" arrays");
    CHECK(svc_list != NULL && svc_list->count == 3 &&
          svc_list->services[2].ports && strcmp(svc_list->services[2].ports, "9000") == 0 &&
          svc_list->services[2].domains &&
          strcmp(svc_list->services[2].domains, "old.example.com,b.example.com") == 0 &&
          svc_list->services[0].ports == NULL && svc_list->services[0].domains == NULL,
          "W30 unsandbox_service_list: string ports, legacy \"domains\" fallback, absent -> NULL");
    CHECK(svc_list != NULL && svc_list->count == 3 &&
          svc_list->services[1].created_at == 1796560496LL &&
          svc_list->services[1].last_activity == 1735787045LL &&
          svc_list->services[0].created_at == 0,
          "W30 unsandbox_service_list parses ISO-8601 created_at and epoch last_activity");
    unsandbox_free_service_list(svc_list);

    unsandbox_service_t *svc_arr = unsandbox_service_get("svc-arrays", pk, sk);
    CHECK(svc_arr != NULL && svc_arr->ports && strcmp(svc_arr->ports, "8080,8443") == 0,
          "W30 unsandbox_service_get joins \"ports\": [8080,8443] (spoofed key inside a string ignored)");
    CHECK(svc_arr != NULL && svc_arr->domains &&
          strcmp(svc_arr->domains, "a.example.com,b.example.com") == 0,
          "W30 unsandbox_service_get prefers \"custom_domains\" array");
    CHECK(svc_arr != NULL && svc_arr->created_at == 1796553296LL &&
          svc_arr->last_activity == 1735787045LL,
          "W30 unsandbox_service_get parses ISO-8601 timestamps (fraction + offset)");
    unsandbox_free_service(svc_arr);

    /* W30: validate_keys populates the struct silently from POST /keys/validate */
    {
        fflush(stdout);
        FILE *cap = tmpfile();
        int saved_out = dup(STDOUT_FILENO);
        if (cap) dup2(fileno(cap), STDOUT_FILENO);
        unsandbox_key_info_t *ki = unsandbox_validate_keys("unsb-pk-info-0001", sk);
        unsandbox_key_info_t *kx = unsandbox_validate_keys("unsb-pk-expired-0002", sk);
        fflush(stdout);
        dup2(saved_out, STDOUT_FILENO);
        close(saved_out);
        long printed = 0;
        if (cap) {
            fseek(cap, 0, SEEK_END);
            printed = ftell(cap);
            fclose(cap);
        }
        CHECK(ki != NULL && ki->valid == 1 && ki->tier && strcmp(ki->tier, "credit") == 0 &&
              ki->rate_limit_per_minute == 120 && ki->rate_limit_burst == 20 &&
              ki->concurrency_limit == 4 && ki->error_message == NULL,
              "W30 unsandbox_validate_keys fills valid/tier/rate limits/concurrency from JSON");
        CHECK(kx != NULL && kx->valid == 0 && kx->error_message &&
              strstr(kx->error_message, "expired") != NULL,
              "W30 unsandbox_validate_keys reports 401 reason in error_message");
        CHECK(printed == 0, "W30 unsandbox_validate_keys prints nothing to stdout");
        unsandbox_free_key_info(ki);
        unsandbox_free_key_info(kx);
    }

    unsandbox_session_list_t *sess_list = unsandbox_session_list(pk, sk);
    CHECK(sess_list != NULL && sess_list->count == 2 &&
          sess_list->sessions[0].id && strcmp(sess_list->sessions[0].id, "sess-bare") == 0 &&
          sess_list->sessions[0].container_name == NULL && sess_list->sessions[0].status == NULL &&
          sess_list->sessions[0].network_mode == NULL && sess_list->sessions[0].vcpu == 0 &&
          sess_list->sessions[1].network_mode &&
          strcmp(sess_list->sessions[1].network_mode, "semitrusted") == 0 &&
          sess_list->sessions[1].vcpu == 4,
          "W27 unsandbox_session_list: item 0 missing optional fields does not bleed from item 1");
    CHECK(sess_list != NULL && sess_list->count == 2 &&
          sess_list->sessions[1].created_at == 1796560496LL &&
          sess_list->sessions[1].last_activity == 1735787045LL &&
          sess_list->sessions[0].created_at == 0,
          "W30 unsandbox_session_list parses ISO-8601 created_at / last_activity");
    unsandbox_free_session_list(sess_list);

    unsandbox_snapshot_t *snap_b = unsandbox_snapshot_get("snap-bool", pk, sk);
    CHECK(snap_b != NULL && snap_b->hot == 1 && snap_b->locked == 1 && snap_b->size_bytes == 4096,
          "W26 unsandbox_snapshot_get parses \"hot\":true / \"locked\":true as 1");
    CHECK(snap_b != NULL && snap_b->created_at == 1796560496LL,
          "W30 unsandbox_snapshot_get parses ISO-8601 created_at");
    unsandbox_free_snapshot(snap_b);

    unsandbox_snapshot_list_t *snap_list = unsandbox_snapshot_list(pk, sk);
    CHECK(snap_list != NULL && snap_list->count == 3 &&
          snap_list->snapshots[1].hot == 1 && snap_list->snapshots[1].locked == 1 &&
          snap_list->snapshots[2].hot == 0 && snap_list->snapshots[2].locked == 0,
          "W26 unsandbox_snapshot_list parses per-snapshot JSON booleans");
    CHECK(snap_list != NULL && snap_list->count == 3 &&
          snap_list->snapshots[0].id && strcmp(snap_list->snapshots[0].id, "snap-bare") == 0 &&
          snap_list->snapshots[0].name == NULL && snap_list->snapshots[0].type == NULL &&
          snap_list->snapshots[0].hot == 0 && snap_list->snapshots[0].locked == 0 &&
          snap_list->snapshots[1].name && strcmp(snap_list->snapshots[1].name, "snap-name") == 0,
          "W27 unsandbox_snapshot_list: item 0 missing name/hot/locked does not bleed from item 1");
    unsandbox_free_snapshot_list(snap_list);

    unsandbox_image_list_t *img_list = unsandbox_image_list("public", pk, sk);
    CHECK(img_list != NULL && img_list->count == 2 &&
          img_list->images[0].id && strcmp(img_list->images[0].id, "img-bare") == 0 &&
          img_list->images[0].name == NULL && img_list->images[0].description == NULL &&
          img_list->images[0].visibility == NULL && img_list->images[0].locked == 0 &&
          img_list->images[1].name && strcmp(img_list->images[1].name, "full") == 0 &&
          img_list->images[1].locked == 1,
          "W27 unsandbox_image_list: item 0 missing name/locked does not bleed from item 1");
    CHECK(img_list != NULL && img_list->count == 2 &&
          img_list->images[1].created_at == 1735787045LL && img_list->images[0].created_at == 0,
          "W30 unsandbox_image_list parses ISO-8601 created_at");
    unsandbox_free_image_list(img_list);

    /* W28: service fork sends "network_mode" (the API ignores/rejects "network") */
    char *fork_resp = unsandbox_service_fork("svc-1", "forked", "8080", 2, "semitrusted", 0, pk, sk);
    CHECK(fork_resp != NULL && strstr(fork_resp, "svc-forked") != NULL,
          "W28 unsandbox_service_fork sends \"network_mode\" and not \"network\"");
    free(fork_resp);

    unsandbox_image_t *img_b = unsandbox_image_get("img-bool", pk, sk);
    CHECK(img_b != NULL && img_b->locked == 1,
          "W26 unsandbox_image_get parses \"locked\":true as 1");
    unsandbox_free_image(img_b);

    /* W26: async publish (202 {"job_id":...}) must return the job id, not NULL */
    char *pub_async = unsandbox_image_publish("service", "src-async-202", "img", NULL, pk, sk);
    CHECK(pub_async != NULL && strcmp(pub_async, "job-publish-1") == 0,
          "W26 unsandbox_image_publish returns job_id from a 202 Accepted response");
    free(pub_async);

    char *pub_alt = unsandbox_image_publish("service", "src-image-id", "img", NULL, pk, sk);
    CHECK(pub_alt != NULL && strcmp(pub_alt, "img-alt-key") == 0,
          "W26 unsandbox_image_publish falls back to \"image_id\"");
    free(pub_alt);

    /* W26: a failed HMAC signing (control byte in the public key) must not
     * send the request unauthenticated — the mock would answer 200. */
    unsandbox_service_t *unsigned_svc = unsandbox_service_get("svc-unsigned", "unsb-pk-bad\x01key", sk);
    CHECK(unsigned_svc == NULL,
          "W26 signing failure aborts the request instead of sending it unsigned");
    unsandbox_free_service(unsigned_svc);

    /* CLI tests against the local mock server */
    const char *cli_bin = (access("./un", X_OK) == 0) ? "./un" : "../un";
    if (access(cli_bin, X_OK) == 0) {
        char home_tmpl[] = "/tmp/un_audit_home_XXXXXX";
        char *home_dir = mkdtemp(home_tmpl);
        CHECK(home_dir != NULL, "created temp HOME for CRLF CSV and CLI tests");
        if (home_dir) {
            char unsb_dir[256], csv_path[512];
            snprintf(unsb_dir, sizeof(unsb_dir), "%s/.unsandbox", home_dir);
            mkdir(unsb_dir, 0700);
            snprintf(csv_path, sizeof(csv_path), "%s/accounts.csv", unsb_dir);
            FILE *cf = fopen(csv_path, "wb");
            if (cf) {
                /* CRLF line endings + blank CRLF line + comment CRLF line + 3rd comment column */
                const char *crlf_csv =
                    "\r\n"
                    "# Windows CRLF accounts file\r\n"
                    "unsb-pk-crlf-0000,unsb-sk-crlf-secret0\r\n"
                    "unsb-pk-crlf-1111,unsb-sk-crlf-secret1,work account\r\n";
                fwrite(crlf_csv, 1, strlen(crlf_csv), cf);
                fclose(cf);
            }

            char out[4096], err[4096];

            /* 1. CRLF accounts.csv account 0 -> valid HMAC (no trailing \r in sk) + balance printed */
            const char *cmd_crlf0[] = { cli_bin, "key", NULL };
            int rc = run_cli_capture(cmd_crlf0, home_dir, api_url, NULL, NULL, NULL,
                                     out, sizeof(out), err, sizeof(err));
            CHECK(rc == 0 && strstr(out, "Valid") != NULL && strstr(out, "Billing: credit") != NULL &&
                  strstr(out, "Credit: $9.99") != NULL,
                  "CRLF accounts.csv strips \\r cleanly for HMAC auth and prints balance");

            /* 2. CRLF accounts.csv --account 1 */
            const char *cmd_crlf1[] = { cli_bin, "key", "--account", "1", NULL };
            rc = run_cli_capture(cmd_crlf1, home_dir, api_url, NULL, NULL, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc == 0 && strstr(out, "Valid") != NULL && strstr(out, "unsb-pk-crlf-1111") != NULL,
                  "CRLF accounts.csv --account 1 strips \\r and comment column cleanly");

            /* 3. Partial -p without -k MUST fail loudly instead of falling through to account 0 */
            const char *cmd_part_cli[] = { cli_bin, "key", "-p", "unsb-pk-only-one", NULL };
            rc = run_cli_capture(cmd_part_cli, home_dir, api_url, NULL, NULL, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "must be provided together") != NULL &&
                  strstr(out, "unsb-pk-crlf-0000") == NULL,
                  "partial -p without -k fails loudly instead of falling through to account 0");

            /* 4. Partial UNSANDBOX_PUBLIC_KEY without UNSANDBOX_SECRET_KEY MUST fail loudly */
            rc = run_cli_capture(cmd_crlf0, home_dir, api_url, "unsb-pk-only-env", NULL, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "must be set together") != NULL &&
                  strstr(out, "unsb-pk-crlf-0000") == NULL,
                  "partial UNSANDBOX_PUBLIC_KEY without secret fails loudly instead of falling through");

            /* 5. Invalid non-numeric --account and negative --account rejected */
            const char *cmd_bad_acct[] = { cli_bin, "key", "--account", "abc", NULL };
            rc = run_cli_capture(cmd_bad_acct, home_dir, api_url, NULL, NULL, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "--account") != NULL,
                  "non-numeric --account abc is rejected instead of atoi() -> 0");

            const char *cmd_neg_acct[] = { cli_bin, "key", "--account", "-1", NULL };
            rc = run_cli_capture(cmd_neg_acct, home_dir, api_url, NULL, NULL, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "--account") != NULL,
                  "negative --account -1 is rejected");

            /* 6. Invalid UNSANDBOX_ACCOUNT=abc rejected */
            rc = run_cli_capture(cmd_crlf0, home_dir, api_url, NULL, NULL, "abc",
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "UNSANDBOX_ACCOUNT") != NULL,
                  "invalid UNSANDBOX_ACCOUNT=abc is rejected instead of atoi() -> 0");

            /* 7. un jobs --cancel does NOT dump raw JSON to stdout */
            const char *cmd_cancel[] = { cli_bin, "jobs", "--cancel", "job-cancel-1", NULL };
            rc = run_cli_capture(cmd_cancel, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc == 0 && strstr(out, "Job job-cancel-1 cancelled") != NULL &&
                  strstr(out, "raw_json_leak_marker") == NULL,
                  "un jobs --cancel suppresses raw JSON from stdout via CURLOPT_WRITEFUNCTION");

            /* 8. HTTP 402 out_of_credit prints message, balance, buy_credit_url and exits non-zero */
            const char *cmd_402[] = { cli_bin, "-s", "bash", "TRIGGER_402", NULL };
            rc = run_cli_capture(cmd_402, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Insufficient credit balance") != NULL &&
                  strstr(err, "$0.00") != NULL &&
                  strstr(err, "https://unsandbox.com/buy-credit?key=test") != NULL,
                  "HTTP 402 prints message, balance, and buy_credit_url and exits non-zero");

            /* 9. HTTP 409 service_busy prints API message (not hardcoded unfreeze error) */
            const char *cmd_409[] = { cli_bin, "service", "--execute", "svc-busy", "echo hi", NULL };
            rc = run_cli_capture(cmd_409, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Service is currently deploying") != NULL &&
                  strstr(err, "Unfreeze it first") == NULL,
                  "HTTP 409 prints API message/error instead of hardcoded unfreeze text");

            /* 10. HTTP 503 prints structured error and exits non-zero */
            const char *cmd_503[] = { cli_bin, "-s", "bash", "TRIGGER_503", NULL };
            rc = run_cli_capture(cmd_503, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "503") != NULL && strstr(err, "All runners busy") != NULL,
                  "HTTP 503 prints structured error message and exits non-zero");

            /* 11. poll_job_status() returning NULL in default execute exits non-zero */
            const char *cmd_poll_fail[] = { cli_bin, "-s", "bash", "TRIGGER_POLL_403", NULL };
            rc = run_cli_capture(cmd_poll_fail, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Job access denied") != NULL,
                  "default execute exits non-zero when poll_job_status() returns NULL");

            /* 12. poll_job_status() retries on HTTP 429 honoring Retry-After */
            const char *cmd_poll_429[] = { cli_bin, "-s", "bash", "TRIGGER_POLL_429", NULL };
            rc = run_cli_capture(cmd_poll_429, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc == 0 && strstr(out, "after-429") != NULL && strstr(err, "429") != NULL,
                  "poll_job_status() backs off on HTTP 429 (Retry-After) and completes");

            /* 13. get_service_logs checks HTTP status code and reports error */
            const char *cmd_logs_err[] = { cli_bin, "service", "--logs", "svc-err", NULL };
            rc = run_cli_capture(cmd_logs_err, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Log backend unavailable") != NULL,
                  "un service --logs checks HTTP status code and exits non-zero with error");

            /* 14. un image --list reports non-2xx HTTP error and exits non-zero */
            const char *cmd_img_err[] = { cli_bin, "image", "--list", NULL };
            rc = run_cli_capture(cmd_img_err, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Image registry maintenance") != NULL,
                  "un image --list reports HTTP 503 error message and exits non-zero");

            /* 16. POST /execute 429 honors Retry-After header over body retry_after + hint */
            const char *cmd_exec_429[] = { cli_bin, "-s", "bash", "TRIGGER_EXEC_429", NULL };
            rc = run_cli_capture(cmd_exec_429, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Free cap reached") != NULL &&
                  strstr(err, "Retry after 11 seconds") != NULL &&
                  strstr(err, "Retry after 99") == NULL &&
                  strstr(err, "buy-credit?key=exec") != NULL,
                  "POST /execute 429 prints Retry-After header (not body value) and upgrade hint");

            /* 17. un jobs --get uses print_http_error (message + Retry-After) */
            const char *cmd_jobs_get[] = { cli_bin, "jobs", "--get", "job-get-429", NULL };
            rc = run_cli_capture(cmd_jobs_get, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Slow down jobs") != NULL &&
                  strstr(err, "Retry after 7 seconds") != NULL,
                  "un jobs --get 429 prints API message and Retry-After via print_http_error");

            /* 18. un jobs --list uses print_http_error (403 credit gating + hint) */
            const char *cmd_jobs_list[] = { cli_bin, "jobs", "--list", NULL };
            rc = run_cli_capture(cmd_jobs_list, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "Jobs listing requires credit") != NULL &&
                  strstr(err, "Hint: add credit") != NULL &&
                  strstr(err, "buy-credit?key=jobs") != NULL,
                  "un jobs --list 403 prints API message and upgrade hint");

            /* W30: strict integer parsing and paas logs option validation */
            const char *cmd_vcpu_bad[] = { cli_bin, "-v", "2abc", "-s", "bash", "echo hi", NULL };
            rc = run_cli_capture(cmd_vcpu_bad, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "--vcpu") != NULL,
                  "W30 un -v 2abc is rejected instead of atoi() -> 2");

            const char *cmd_ttl_bad[] = { cli_bin, "-t", "60s", "-s", "bash", "echo hi", NULL };
            rc = run_cli_capture(cmd_ttl_bad, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "--ttl") != NULL,
                  "W30 un -t 60s is rejected instead of atoi() -> 60");

            const char *cmd_boost_bad[] = { cli_bin, "session", "--boost", "sess-1", "--boost-vcpu", "4x", NULL };
            rc = run_cli_capture(cmd_boost_bad, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "--boost-vcpu") != NULL,
                  "W30 un session --boost-vcpu 4x is rejected");

            const char *cmd_paas_unknown[] = { cli_bin, "paas", "logs", "--bogus", NULL };
            rc = run_cli_capture(cmd_paas_unknown, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "unknown option '--bogus'") != NULL,
                  "W30 un paas logs rejects unknown options");

            const char *paas_value_opts[] = { "--lines", "--pool", "--since", "--grep", "--level" };
            for (size_t k = 0; k < sizeof(paas_value_opts) / sizeof(paas_value_opts[0]); k++) {
                const char *cmd_paas_missing[] = { cli_bin, "paas", "logs", paas_value_opts[k], NULL };
                rc = run_cli_capture(cmd_paas_missing, home_dir, api_url, pk, sk, NULL,
                                     out, sizeof(out), err, sizeof(err));
                char label[128];
                snprintf(label, sizeof(label), "W30 un paas logs %s without a value fails loudly",
                         paas_value_opts[k]);
                CHECK(rc != 0 && strstr(err, "requires a value") != NULL, label);
            }

            const char *cmd_paas_lines_bad[] = { cli_bin, "paas", "logs", "--lines", "80abc", NULL };
            rc = run_cli_capture(cmd_paas_lines_bad, home_dir, api_url, pk, sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(err, "requires an integer") != NULL,
                  "W30 un paas logs --lines 80abc is rejected");

            /* 15. un key detects "API key has expired" and "API key is suspended" */
            const char *cmd_key_exp[] = { cli_bin, "key", NULL };
            rc = run_cli_capture(cmd_key_exp, home_dir, api_url, "unsb-pk-expired-0001", sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(out, "Expired") != NULL && strstr(out, "/buy-credit?key=") != NULL,
                  "un key detects 'API key has expired' and prints /buy-credit?key= link");

            rc = run_cli_capture(cmd_key_exp, home_dir, api_url, "unsb-pk-suspended-0001", sk, NULL,
                                 out, sizeof(out), err, sizeof(err));
            CHECK(rc != 0 && strstr(out, "Suspended") != NULL,
                  "un key detects 'API key is suspended'");

            unlink(csv_path);
            rmdir(unsb_dir);
            rmdir(home_dir);
        }
    } else {
        FAIL("CLI binary ./un not found for CLI contract tests");
    }

    /* Curl defaults: redirects are NOT followed (HMAC headers never replayed) */
    {
        char probe_url[128];
        snprintf(probe_url, sizeof(probe_url), "%s/redirect-probe", api_url);
        CURL *c = un_curl_init(30L);
        CHECK(c != NULL, "un_curl_init() returns a usable handle");
        if (c) {
            struct curl_slist *h = curl_slist_append(NULL, "Authorization: Bearer unsb-pk-redirect-probe");
            curl_easy_setopt(c, CURLOPT_URL, probe_url);
            curl_easy_setopt(c, CURLOPT_HTTPHEADER, h);
            curl_easy_setopt(c, CURLOPT_WRITEFUNCTION, discard_write_cb);
            CURLcode r = curl_easy_perform(c);
            long code = 0, redirects = -1;
            curl_easy_getinfo(c, CURLINFO_RESPONSE_CODE, &code);
            curl_easy_getinfo(c, CURLINFO_REDIRECT_COUNT, &redirects);
            CHECK(r == CURLE_OK && code == 302 && redirects == 0,
                  "un_curl_init() handle does not follow 302 redirects (no HMAC header leak)");
            curl_slist_free_all(h);
            curl_easy_cleanup(c);
        }
    }

    kill(srv_pid, SIGTERM);
    waitpid(srv_pid, NULL, 0);
}

/* ============================================================================
 * Curl defaults, Retry-After parsing, and 402/403/429 error UX
 * ============================================================================ */

/* Run print_http_error_ex with stderr redirected into buf. */
static void capture_http_error(long code, const char *body, long ra, char *buf, size_t cap) {
    buf[0] = '\0';
    fflush(stderr);
    FILE *tmp = tmpfile();
    if (!tmp) return;
    int saved = dup(STDERR_FILENO);
    dup2(fileno(tmp), STDERR_FILENO);
    print_http_error_ex(code, body, ra);
    fflush(stderr);
    dup2(saved, STDERR_FILENO);
    close(saved);
    rewind(tmp);
    size_t n = fread(buf, 1, cap - 1, tmp);
    buf[n] = '\0';
    fclose(tmp);
}

static void test_curl_defaults_and_error_ux(void) {
    printf("\nTesting curl defaults, Retry-After parsing, and 402/403/429 error UX...\n");

    CHECK(apply_curl_defaults(NULL, 300L) == CURLE_BAD_FUNCTION_ARGUMENT,
          "apply_curl_defaults(NULL) rejects a NULL handle");
    CURL *c = curl_easy_init();
    CHECK(c != NULL && apply_curl_defaults(c, 300L) == CURLE_OK,
          "apply_curl_defaults() sets connect/overall timeout + no-redirect cleanly");
    CHECK(c != NULL && apply_curl_defaults(c, 0L) == CURLE_OK,
          "apply_curl_defaults() accepts timeout 0 (streaming, no overall cap)");
    CHECK(c != NULL && apply_curl_defaults(c, -5L) == CURLE_OK,
          "apply_curl_defaults() clamps negative timeout instead of failing");
    if (c) curl_easy_cleanup(c);

    long v = -1;
    const char *h1 = "Retry-After: 42\r\n";
    CHECK(parse_retry_after_header(h1, strlen(h1), &v) == 1 && v == 42,
          "parse_retry_after_header parses 'Retry-After: 42'");
    const char *h2 = "retry-after:\t5\r\n";
    v = -1;
    CHECK(parse_retry_after_header(h2, strlen(h2), &v) == 1 && v == 5,
          "parse_retry_after_header is case-insensitive and skips tabs");
    const char *h3 = "Retry-After: 999999999999999999999\r\n";
    v = -1;
    CHECK(parse_retry_after_header(h3, strlen(h3), &v) == 1 && v == 86400,
          "parse_retry_after_header clamps huge values to 86400 without overflow");
    const char *h4 = "Retry-After: Wed, 21 Oct 2026 07:28:00 GMT\r\n";
    v = -1;
    CHECK(parse_retry_after_header(h4, strlen(h4), &v) == 0 && v == -1,
          "parse_retry_after_header rejects HTTP-date form (leaves out untouched)");
    const char *h5 = "Content-Type: application/json\r\n";
    CHECK(parse_retry_after_header(h5, strlen(h5), &v) == 0,
          "parse_retry_after_header ignores unrelated headers");
    /* Length bound: only the first 13 bytes are visible -> "Retry-After: " with no digits */
    const char *h6 = "Retry-After: 7";
    CHECK(parse_retry_after_header(h6, 13, &v) == 0,
          "parse_retry_after_header never reads past len");
    CHECK(parse_retry_after_header(NULL, 20, &v) == 0, "parse_retry_after_header(NULL) is safe");

    char err[2048];
    capture_http_error(429, "{\"error\":\"concurrency_limit_reached\",\"retry_after\":99}", 7,
                       err, sizeof(err));
    CHECK(strstr(err, "Retry after 7 seconds") != NULL && strstr(err, "99") == NULL,
          "429: Retry-After header wins over body retry_after");
    capture_http_error(429, "{\"error\":\"rate_limit_exceeded\",\"retry_after\":12}", -1,
                       err, sizeof(err));
    CHECK(strstr(err, "Retry after 12 seconds") != NULL,
          "429: falls back to body retry_after when header absent");
    capture_http_error(503, "{\"error\":\"pool_overloaded\"}", 30, err, sizeof(err));
    CHECK(strstr(err, "HTTP 503") != NULL && strstr(err, "Retry after 30 seconds") != NULL,
          "503: prints Retry-After header when present");
    capture_http_error(403, "{\"error\":\"credit_required\",\"buy_credit_url\":\"https://unsandbox.com/buy-credit?key=k\"}",
                       -1, err, sizeof(err));
    CHECK(strstr(err, "Hint: add credit") != NULL && strstr(err, "buy-credit?key=k") != NULL,
          "403 credit_required prints upgrade hint with buy_credit_url");
    capture_http_error(403, "{\"error\":\"forbidden\"}", -1, err, sizeof(err));
    CHECK(strstr(err, "Hint:") == NULL,
          "403 without a purchase URL prints no upgrade hint");
    capture_http_error(429, "{\"error\":\"free_cap_reached\",\"fund\":{\"card_url\":\"https://unsandbox.com/fund\"}}",
                       -1, err, sizeof(err));
    CHECK(strstr(err, "Hint: add credit") != NULL && strstr(err, "https://unsandbox.com/fund") != NULL,
          "429 free_cap_reached falls back to fund.card_url for the hint");
}

static void test_json_parser_and_escaping(void) {
    printf("\nTesting JSON string parser (backslashes, \\uXXXX) and escape_json_string()...\n");

    /* Trailing escaped backslash: "foo\\" must end at closing quote, NOT bleed into "b" */
    const char *j1 = "{\"a\":\"foo\\\\\",\"b\":\"bar\"}";
    char *a1 = extract_json_string(j1, "a");
    char *b1 = extract_json_string(j1, "b");
    CHECK(a1 != NULL && strcmp(a1, "foo\\") == 0 && b1 != NULL && strcmp(b1, "bar") == 0,
          "extract_json_string handles trailing escaped backslash (\"foo\\\\\")");
    free(a1);
    free(b1);

    /* Four backslashes before closing quote */
    const char *j2 = "{\"a\":\"foo\\\\\\\\\",\"b\":\"ok\"}";
    char *a2 = extract_json_string(j2, "a");
    CHECK(a2 != NULL && strcmp(a2, "foo\\\\") == 0,
          "extract_json_string handles even run of 4 backslashes (\"foo\\\\\\\\\")");
    free(a2);

    /* Escaped quote preceded by escaped backslash: "say \"hi\\\"" */
    const char *j3 = "{\"a\":\"say \\\"hi\\\\\\\"\",\"b\":\"ok\"}";
    char *a3 = extract_json_string(j3, "a");
    CHECK(a3 != NULL && strcmp(a3, "say \"hi\\\"") == 0,
          "extract_json_string handles mixed escaped backslashes and escaped quotes");
    free(a3);

    /* Empty string */
    char *empty = extract_json_string("{\"a\":\"\",\"b\":\"x\"}", "a");
    CHECK(empty != NULL && strcmp(empty, "") == 0,
          "extract_json_string handles empty string \"\"");
    free(empty);

    /* \uXXXX decoding: ASCII, 2-byte UTF-8, 3-byte UTF-8, and UTF-16 surrogate pair */
    const char *ju = "{\"u\":\"\\u003cscript\\u003e\\u0026\\u00e9\\u2603\\uD83D\\uDE00\"}";
    char *u = extract_json_string(ju, "u");
    const char *expected_u = "<script>&\xC3\xA9\xE2\x98\x83\xF0\x9F\x98\x80";
    CHECK(u != NULL && strcmp(u, expected_u) == 0,
          "extract_json_string decodes \\uXXXX (ASCII, 2-byte, 3-byte, surrogate pair UTF-8)");
    free(u);

    /* escape_json_string 6x control-char expansion sizing and round-trip */
    char raw_ctrl[64];
    for (int i = 0; i < 31; i++) raw_ctrl[i] = (char)(i + 1);
    raw_ctrl[31] = '"';
    raw_ctrl[32] = '\\';
    raw_ctrl[33] = '\0';
    char *esc = escape_json_string(raw_ctrl);
    CHECK(esc != NULL && strstr(esc, "\\u0001") != NULL && strstr(esc, "\\\"") != NULL &&
          strstr(esc, "\\\\") != NULL,
          "escape_json_string safely escapes control chars (6x) + quotes + backslashes");
    if (esc) {
        char wrapped[512];
        snprintf(wrapped, sizeof(wrapped), "{\"k\":\"%s\"}", esc);
        char *roundtrip = extract_json_string(wrapped, "k");
        CHECK(roundtrip != NULL && strcmp(roundtrip, raw_ctrl) == 0,
              "escape_json_string -> extract_json_string round-trips all control chars & backslashes");
        free(roundtrip);
        free(esc);
    }
}

static void test_account_index_parsing(void) {
    printf("\nTesting parse_account_index()...\n");

    int idx = -1;
    CHECK(parse_account_index("0", &idx) == 0 && idx == 0, "accepts '0'");
    CHECK(parse_account_index("1", &idx) == 0 && idx == 1, "accepts '1'");
    CHECK(parse_account_index("42", &idx) == 0 && idx == 42, "accepts '42'");
    CHECK(parse_account_index(NULL, &idx) != 0, "rejects NULL");
    CHECK(parse_account_index("", &idx) != 0, "rejects empty string");
    CHECK(parse_account_index("-1", &idx) != 0, "rejects negative '-1'");
    CHECK(parse_account_index("+1", &idx) != 0, "rejects '+1'");
    CHECK(parse_account_index("abc", &idx) != 0, "rejects non-numeric 'abc'");
    CHECK(parse_account_index("1abc", &idx) != 0, "rejects trailing garbage '1abc'");
    CHECK(parse_account_index(" 1", &idx) != 0, "rejects leading space ' 1'");
    CHECK(parse_account_index("99999999999999999999999", &idx) != 0, "rejects overflow");
}

extern void append_query_param(char *url, size_t cap, int *off, const char *key, const char *val);

static void test_append_query_param_bounds(void) {
    printf("\nTesting append_query_param() bounds clamping...\n");

    struct {
        char buf[12];
        unsigned char canary[8];
    } guard;

    memset(guard.canary, 0xA5, sizeof(guard.canary));
    strcpy(guard.buf, "http://x");
    int off = (int)strlen(guard.buf);

    /* Key alone overflows cap=12 -> must clamp cleanly without touching canary */
    append_query_param(guard.buf, sizeof(guard.buf), &off, "very_long_key_name", "value");
    CHECK(off >= 0 && (size_t)off < sizeof(guard.buf), "off stays strictly < cap on key truncation");
    CHECK(guard.buf[sizeof(guard.buf) - 1] == '\0', "buffer remains NUL-terminated on truncation");
    int canary_ok = 1;
    for (size_t i = 0; i < sizeof(guard.canary); i++) {
        if (guard.canary[i] != 0xA5) canary_ok = 0;
    }
    CHECK(canary_ok, "canary bytes immediately past cap remain untouched (no OOB write)");
}

/* ============================================================================
 * W17: path-segment validation, empty HOME, base URL scheme validation
 * ============================================================================ */

extern int is_safe_path_segment(const char *s);
extern const char *un_home_dir(void);
extern int un_is_valid_base_url(const char *s);

static void test_safe_path_segment(void) {
    printf("\nTesting is_safe_path_segment()...\n");
    CHECK(is_safe_path_segment("unsb-service-abc123"), "accepts service id");
    CHECK(is_safe_path_segment("job_0f3a.v2"), "accepts [A-Za-z0-9._-]");
    CHECK(is_safe_path_segment("public"), "accepts image filter 'public'");
    CHECK(!is_safe_path_segment(NULL), "rejects NULL");
    CHECK(!is_safe_path_segment(""), "rejects empty");
    CHECK(!is_safe_path_segment("."), "rejects '.'");
    CHECK(!is_safe_path_segment(".."), "rejects '..'");
    CHECK(!is_safe_path_segment("a/b"), "rejects '/'");
    CHECK(!is_safe_path_segment("../admin"), "rejects traversal '../admin'");
    CHECK(!is_safe_path_segment("a\\b"), "rejects backslash");
    CHECK(!is_safe_path_segment("a?x=1"), "rejects '?'");
    CHECK(!is_safe_path_segment("a#frag"), "rejects '#'");
    CHECK(!is_safe_path_segment("a%2fb"), "rejects '%'");
    CHECK(!is_safe_path_segment("a b"), "rejects space");
    CHECK(!is_safe_path_segment("a\tb"), "rejects tab");
    CHECK(!is_safe_path_segment("a\nb"), "rejects newline");
    CHECK(!is_safe_path_segment("a\x7f"), "rejects DEL (0x7f)");
    CHECK(!is_safe_path_segment("a\x01"), "rejects control byte");
    CHECK(!is_safe_path_segment("caf\xc3\xa9"), "rejects non-ASCII bytes");
    char longid[260];
    memset(longid, 'a', sizeof(longid) - 1);
    longid[sizeof(longid) - 1] = '\0';
    CHECK(!is_safe_path_segment(longid), "rejects over-long (>200) id");

    /* Library API must refuse an unsafe id before any network or credential use */
    unsandbox_job_t *job = unsandbox_get_job("../keys", "unsb-pk-x", "unsb-sk-x");
    const char *err = unsandbox_last_error();
    CHECK(job == NULL && err && strstr(err, "Invalid job id") != NULL,
          "unsandbox_get_job('../keys') refused with 'Invalid job id'");
    if (job) unsandbox_free_job(job);
    unsandbox_image_t *img = unsandbox_image_get("x/../../admin", "unsb-pk-x", "unsb-sk-x");
    err = unsandbox_last_error();
    CHECK(img == NULL && err && strstr(err, "Invalid image id") != NULL,
          "unsandbox_image_get('x/../../admin') refused with 'Invalid image id'");
    if (img) unsandbox_free_image(img);
}

static void test_empty_home(void) {
    printf("\nTesting un_home_dir() with HOME=\"\"...\n");
    const char *saved = getenv("HOME");
    char *saved_copy = saved ? strdup(saved) : NULL;

    setenv("HOME", "", 1);
    const char *h = un_home_dir();
    CHECK(h == NULL || h[0] != '\0', "empty HOME never yields an empty home (no \"/.unsandbox\")");

    unsetenv("HOME");
    h = un_home_dir();
    CHECK(h == NULL || h[0] != '\0', "unset HOME falls back to non-empty pw_dir or NULL");

    setenv("HOME", "/tmp/un-home-test", 1);
    h = un_home_dir();
    CHECK(h && strcmp(h, "/tmp/un-home-test") == 0, "non-empty HOME is used as-is");

    if (saved_copy) { setenv("HOME", saved_copy, 1); free(saved_copy); }
    else unsetenv("HOME");
}

static void test_base_url_validation(void) {
    printf("\nTesting un_is_valid_base_url()...\n");
    CHECK(un_is_valid_base_url("https://api.unsandbox.com"), "accepts https URL");
    CHECK(un_is_valid_base_url("http://127.0.0.1:8080"), "accepts http loopback test URL with port");
    CHECK(un_is_valid_base_url("https://api.unsandbox.com/"), "accepts trailing slash");
    CHECK(un_is_valid_base_url("http://localhost:3000/v1"), "accepts base path");
    CHECK(!un_is_valid_base_url(NULL), "rejects NULL");
    CHECK(!un_is_valid_base_url(""), "rejects empty");
    CHECK(!un_is_valid_base_url("file:///etc/passwd"), "rejects file://");
    CHECK(!un_is_valid_base_url("ftp://example.com"), "rejects ftp://");
    CHECK(!un_is_valid_base_url("gopher://example.com"), "rejects gopher://");
    CHECK(!un_is_valid_base_url("api.unsandbox.com"), "rejects scheme-less host");
    CHECK(!un_is_valid_base_url("https://"), "rejects empty host");
    CHECK(!un_is_valid_base_url("http:///path"), "rejects empty host before path");
    CHECK(!un_is_valid_base_url("https://:443"), "rejects empty host before port");
    CHECK(!un_is_valid_base_url("https://api.unsandbox.com\r\nX-Evil: 1"), "rejects CR/LF");
    CHECK(!un_is_valid_base_url("https://api unsandbox.com"), "rejects whitespace");
    CHECK(!un_is_valid_base_url("https://api.unsandbox.com?x=1"), "rejects query string");
    CHECK(!un_is_valid_base_url("https://api.unsandbox.com#f"), "rejects fragment");
    char longurl[600];
    memcpy(longurl, "https://", 8);
    memset(longurl + 8, 'a', sizeof(longurl) - 9);
    longurl[sizeof(longurl) - 1] = '\0';
    CHECK(!un_is_valid_base_url(longurl), "rejects over-long base URL");

    /* libcurl handles are restricted to http/https */
    CURL *c = un_curl_init(5);
    if (c) {
        curl_easy_setopt(c, CURLOPT_URL, "file:///etc/hostname");
        CURLcode rc = curl_easy_perform(c);
        CHECK(rc == CURLE_UNSUPPORTED_PROTOCOL, "file:// URL refused by curl defaults (CURLE_UNSUPPORTED_PROTOCOL)");
        curl_easy_cleanup(c);
    } else {
        FAIL("un_curl_init() returned NULL");
    }
}

static void test_paas_log_cursor_file(void) {
    printf("\nTesting paas logs --cursor-file (un_read/write_log_cursor)...\n");
    char dir[] = "/tmp/un-cursor-test.XXXXXX";
    if (!mkdtemp(dir)) { FAIL("mkdtemp failed"); return; }
    chmod(dir, 0755);  /* custom parent dir mode must be left untouched */

    char path[256], target[256], link[256], missing[256];
    snprintf(path, sizeof(path), "%s/ops.cursor", dir);
    snprintf(target, sizeof(target), "%s/victim", dir);
    snprintf(link, sizeof(link), "%s/link.cursor", dir);
    snprintf(missing, sizeof(missing), "%s/nope/ops.cursor", dir);

    CHECK(un_read_log_cursor(path) == NULL, "missing custom cursor reads as NULL");

    time_t before = time(NULL);
    CHECK(un_write_log_cursor(path) == 0, "write to custom cursor path succeeds");
    struct stat st;
    CHECK(lstat(path, &st) == 0 && S_ISREG(st.st_mode) && (st.st_mode & 0777) == 0600,
          "custom cursor file is a regular 0600 file");
    FILE *f = fopen(path, "r");
    long ts = 0;
    if (f) { if (fscanf(f, "%ld", &ts) != 1) ts = 0; fclose(f); }
    CHECK(ts >= (long)before && ts <= (long)time(NULL) + 1, "custom cursor holds current Unix timestamp");

    char *since = un_read_log_cursor(path);
    CHECK(since && strlen(since) >= 2 && since[strlen(since) - 1] == 's' && atol(since) >= 5,
          "custom cursor read back as seconds-ago string (>= 5s)");

    CHECK(stat(dir, &st) == 0 && (st.st_mode & 0777) == 0755,
          "custom cursor parent directory mode left untouched (0755)");

    CHECK(un_write_log_cursor(missing) != 0 && access(missing, F_OK) != 0,
          "custom cursor never creates a missing parent directory");

    /* Symlink refusal: neither read nor write may follow a link */
    f = fopen(target, "w");
    if (f) { fputs("1\n", f); fclose(f); }
    if (symlink(target, link) != 0) { FAIL("symlink() failed"); }
    else {
        CHECK(un_read_log_cursor(link) == NULL, "symlinked cursor file refused on read");
        errno = 0;
        int rc = un_write_log_cursor(link);
        CHECK(rc != 0 && errno == ELOOP, "symlinked cursor file refused on write (ELOOP)");
        char buf[16] = {0};
        f = fopen(target, "r");
        if (f) { if (!fgets(buf, sizeof(buf), f)) buf[0] = '\0'; fclose(f); }
        CHECK(strcmp(buf, "1\n") == 0, "symlink target content unchanged");
        CHECK(lstat(link, &st) == 0 && S_ISLNK(st.st_mode), "symlink itself not replaced");
    }

    unlink(link);
    unlink(target);
    unlink(path);
    rmdir(dir);
}

/* ============================================================================
 * W21-U3: bounded artifact array parsing, stdin -a, umask-safe exec perms
 * ============================================================================ */

static int read_exact(const char *path, const char *want) {
    size_t n = 0;
    char *d = read_file(path, &n);
    int ok = d && n == strlen(want) && memcmp(d, want, n) == 0;
    free(d);
    return ok;
}

static void test_artifact_array_bounds(void) {
    printf("\nTesting W21-U3: bounded artifact JSON parsing & umask-safe perms...\n");

    char tmpl[] = "/tmp/un_audit_bounds_XXXXXX";
    char *dir = mkdtemp(tmpl);
    CHECK(dir != NULL, "created temp directory for artifact bound tests");
    if (!dir) return;
    char path[512], path2[512];
    int rc;
    struct stat st;

    /* 1. Empty array must not walk into a later object's "filename" */
    const char *empty_json =
        "{\"exit_code\":0,\"artifacts\":[],\"metadata\":{\"filename\":\"stolen.txt\","
        "\"content_base64\":\"QUFBQQ==\"}}";
    rc = parse_and_print_response(empty_json, 1, dir, NULL);
    snprintf(path, sizeof(path), "%s/stolen.txt", dir);
    CHECK(rc == 0 && access(path, F_OK) != 0,
          "\"artifacts\":[] never reads a later metadata object");

    const char *empty_ws_json =
        "{\"exit_code\":0, \"artifacts\": [ ], \"metadata\": {\"filename\": \"stolen.txt\", "
        "\"content_base64\": \"QUFBQQ==\"}}";
    rc = parse_and_print_response(empty_ws_json, 1, dir, NULL);
    CHECK(rc == 0 && access(path, F_OK) != 0,
          "\"artifacts\": [ ] (whitespace) never reads a later metadata object");

    /* 2. Whitespace after ':' and inside the array is accepted */
    const char *ws_json =
        "{\"exit_code\":0, \"artifacts\" : [ {\"filename\": \"ws.txt\", "
        "\"content_base64\": \"SGVsbG8=\"} ] }";
    rc = parse_and_print_response(ws_json, 1, dir, NULL);
    snprintf(path, sizeof(path), "%s/ws.txt", dir);
    CHECK(rc == 0 && read_exact(path, "Hello"), "\"artifacts\": [ ... ] with whitespace is saved");
    unlink(path);

    /* 3. An artifact missing "filename" must not steal the next object's name */
    const char *iso_json =
        "{\"exit_code\":0,\"artifacts\":[{\"content_base64\":\"QUFBQQ==\"},"
        "{\"filename\":\"second.txt\",\"content_base64\":\"QkJCQg==\"}]}";
    rc = parse_and_print_response(iso_json, 1, dir, NULL);
    snprintf(path, sizeof(path), "%s/a.out", dir);
    snprintf(path2, sizeof(path2), "%s/second.txt", dir);
    CHECK(rc == 0 && read_exact(path, "AAAA"),
          "artifact missing filename falls back to a.out with its own content");
    CHECK(read_exact(path2, "BBBB"), "next artifact keeps its own filename and content");
    unlink(path);
    unlink(path2);

    /* 4. Nested "filename" inside an artifact never shadows the missing top-level one */
    const char *nested_json =
        "{\"exit_code\":0,\"artifacts\":[{\"meta\":{\"filename\":\"nested.txt\"},"
        "\"content_base64\":\"QUFBQQ==\"}]}";
    rc = parse_and_print_response(nested_json, 1, dir, NULL);
    snprintf(path, sizeof(path), "%s/nested.txt", dir);
    snprintf(path2, sizeof(path2), "%s/a.out", dir);
    CHECK(rc == 0 && access(path, F_OK) != 0 && read_exact(path2, "AAAA"),
          "nested filename inside an artifact object is not used");
    unlink(path2);

    /* 5. Stdin source "-" with an ELF artifact keeps the API filename */
    const char *elf_json =
        "{\"exit_code\":0,\"artifacts\":[{\"filename\":\"prog\",\"content_base64\":\"f0VMRgIB\"}]}";
    mode_t old_mask = umask(0022);
    rc = parse_and_print_response(elf_json, 1, dir, "-");
    snprintf(path, sizeof(path), "%s/prog", dir);
    CHECK(rc == 0 && stat(path, &st) == 0 && st.st_size == 6,
          "source_file \"-\" (stdin) saves ELF artifact under API filename");
    CHECK(stat(path, &st) == 0 && (st.st_mode & 0777) == 0755,
          "executable artifact is 0755 under umask 0022");
    unlink(path);

    /* 6. umask 0077: executable artifact must be 0700, never widened to 0755 */
    umask(0077);
    rc = parse_and_print_response(elf_json, 1, dir, "-");
    umask(old_mask);
    CHECK(rc == 0 && stat(path, &st) == 0 && (st.st_mode & 0777) == 0700,
          "executable artifact is 0700 (not 0755) under umask 0077");
    unlink(path);

    rmdir(dir);
}

static void test_cursor_file_arg(void) {
    printf("\nTesting W21-U3: paas logs --cursor-file argument parsing...\n");
    const char *out;
    int i, r;

    char *a1[] = {"un", "--cursor-file=/tmp/ops.cursor"};
    i = 1; out = NULL;
    r = un_parse_cursor_file_arg(2, a1, &i, &out);
    CHECK(r == 1 && i == 1 && out && strcmp(out, "/tmp/ops.cursor") == 0,
          "--cursor-file=PATH sets the path without consuming the next arg");

    char *a2[] = {"un", "--cursor-file", "./ops.cursor"};
    i = 1; out = NULL;
    r = un_parse_cursor_file_arg(3, a2, &i, &out);
    CHECK(r == 1 && i == 2 && out && strcmp(out, "./ops.cursor") == 0,
          "--cursor-file PATH consumes the next arg");

    char *a3[] = {"un", "--cursor-file"};
    i = 1; out = NULL;
    r = un_parse_cursor_file_arg(2, a3, &i, &out);
    CHECK(r == -1 && out == NULL, "--cursor-file with no argument is an error");

    char *a4[] = {"un", "--cursor-file="};
    i = 1; out = NULL;
    r = un_parse_cursor_file_arg(2, a4, &i, &out);
    CHECK(r == -1 && out == NULL, "--cursor-file= (empty) is an error");

    char *a5[] = {"un", "--cursor-file", ""};
    i = 1; out = NULL;
    r = un_parse_cursor_file_arg(3, a5, &i, &out);
    CHECK(r == -1 && out == NULL, "--cursor-file \"\" (empty) is an error");

    char *a6[] = {"un", "--cursor-filex"};
    i = 1; out = NULL;
    r = un_parse_cursor_file_arg(2, a6, &i, &out);
    CHECK(r == 0 && i == 1 && out == NULL, "unrelated flag is not matched");
}

/* invoice status_url must stay on portal's origin (no SSRF / token leak). */
static int status_url_is(const char *portal, const char *in, const char *want) {
    char *u = un_invoice_status_url_for(portal, in);
    int ok = want ? (u != NULL && strcmp(u, want) == 0) : (u == NULL);
    free(u);
    return ok;
}

static void test_invoice_status_url_origin(void) {
    printf("\nTest: invoice status_url origin pinning\n");
    const char *portal = "https://unsandbox.com";
    CHECK(status_url_is(portal, "/invoices/abc/status", "https://unsandbox.com/invoices/abc/status"),
          "portal-relative path gets portal prefix");
    CHECK(status_url_is(portal, "https://unsandbox.com/i/1", "https://unsandbox.com/i/1"),
          "same-origin absolute URL accepted");
    CHECK(status_url_is(portal, "https://UNSANDBOX.com:443/i/1", "https://UNSANDBOX.com:443/i/1"),
          "host case + explicit default port treated as same origin");
    CHECK(status_url_is(portal, "//evil.com/x", NULL), "rejects protocol-relative //evil.com");
    CHECK(status_url_is(portal, "/\\evil.com/x", NULL), "rejects backslash path trick");
    CHECK(status_url_is(portal, "https://evil.com/i/1", NULL), "rejects cross-host absolute URL");
    CHECK(status_url_is(portal, "http://unsandbox.com/i/1", NULL), "rejects scheme downgrade");
    CHECK(status_url_is(portal, "https://unsandbox.com:8443/i/1", NULL), "rejects different port");
    CHECK(status_url_is(portal, "https://unsandbox.com@evil.com/i", NULL), "rejects userinfo host smuggling");
    CHECK(status_url_is(portal, "https://unsandbox.com.evil.com/i", NULL), "rejects suffix-host lookalike");
    CHECK(status_url_is(portal, "javascript:alert(1)", NULL), "rejects non-http scheme");
    CHECK(status_url_is(portal, "/a b", NULL), "rejects control/space bytes");
    CHECK(status_url_is("http://localhost:8080", "http://localhost:8080/s", "http://localhost:8080/s"),
          "custom portal origin with port accepted");
    CHECK(status_url_is("http://localhost:8080", "http://localhost/s", NULL),
          "custom portal: default port differs from :8080");
}

/* trusted_keys-style string arrays: whitespace + escaped quotes. */
static void test_json_string_array(void) {
    printf("\nTest: JSON string array parsing (image trusted_keys)\n");
    size_t n = 99;
    char **v = un_json_string_array("{\"trusted_keys\" : [ \"a\" , \"b\\\"c\" ,\"d\\\\\" ]}",
                                    "trusted_keys", &n);
    CHECK(v != NULL && n == 3 && strcmp(v[0], "a") == 0 && strcmp(v[1], "b\"c") == 0 &&
          strcmp(v[2], "d\\") == 0,
          "whitespace around ':' / '[' and escaped quotes/backslashes parsed");
    for (size_t i = 0; v && i < n; i++) free(v[i]);
    free(v);

    n = 99;
    v = un_json_string_array("{\"trusted_keys\":[]}", "trusted_keys", &n);
    CHECK(v == NULL && n == 0, "empty array yields NULL / count 0");

    n = 99;
    v = un_json_string_array("{\"other\":[\"x\"]}", "trusted_keys", &n);
    CHECK(v == NULL && n == 0, "missing key yields NULL / count 0");

    n = 99;
    v = un_json_string_array("{\"trusted_keys\":[\"unterminated]}", "trusted_keys", &n);
    CHECK(v == NULL && n == 0, "unterminated string rejected");

    n = 99;
    v = un_json_string_array("{\"note\":\"\\\"trusted_keys\\\":[\\\"spoof\\\"]\",\"trusted_keys\":[\"real\"]}",
                             "trusted_keys", &n);
    CHECK(v != NULL && n == 1 && strcmp(v[0], "real") == 0,
          "key text inside another string value does not shadow top-level array");
    for (size_t i = 0; v && i < n; i++) free(v[i]);
    free(v);
}

/* ============================================================================
 * W30: execute response parsing, array/ISO fields, shell WS path, extensions
 * ============================================================================ */

static void test_parse_execute_response(void) {
    printf("\nTesting W30: parse_execute_response() top-level parsing...\n");

    /* Nested fake keys inside stdout must not shadow the real fields */
    const char *j1 = "{\"stdout\":\"{\\\"exit_code\\\": 99, \\\"error\\\": \\\"fake\\\"}\\n\","
                     "\"stderr\":\"\",\"exit_code\":0,\"execution_time\":1.25,\"language\":\"python\"}";
    unsandbox_result_t *r1 = parse_execute_response(j1);
    CHECK(r1 != NULL && r1->exit_code == 0 && r1->error_message == NULL && r1->success == 1,
          "\"exit_code\": 99 / \"error\" inside stdout do not shadow top-level fields");
    CHECK(r1 != NULL && r1->stdout_str && strstr(r1->stdout_str, "\"exit_code\": 99") != NULL,
          "stdout keeps the user text verbatim");
    CHECK(r1 != NULL && r1->execution_time > 1.24 && r1->execution_time < 1.26,
          "fractional execution_time parsed with strtod (1.25 s)");
    CHECK(r1 != NULL && r1->language && strcmp(r1->language, "python") == 0, "language parsed");
    unsandbox_free_result(r1);

    /* Fake exit_code only inside stdout, real one omitted on a success body */
    const char *j2 = "{\"stdout\":\"\\\"exit_code\\\":99\",\"stderr\":\"\"}";
    unsandbox_result_t *r2 = parse_execute_response(j2);
    CHECK(r2 != NULL && r2->exit_code == 0 && r2->success == 1,
          "omitted exit_code on a success body defaults to 0 (nested 99 ignored)");
    unsandbox_free_result(r2);

    /* Explicit success boolean wins */
    unsandbox_result_t *r3 = parse_execute_response("{\"success\":false,\"stdout\":\"\",\"exit_code\":0}");
    CHECK(r3 != NULL && r3->success == 0, "explicit \"success\": false is respected");
    unsandbox_free_result(r3);

    unsandbox_result_t *r4 = parse_execute_response("{\"exit_code\":3,\"stderr\":\"boom\"}");
    CHECK(r4 != NULL && r4->exit_code == 3 && r4->success == 0, "non-zero exit_code -> not success");
    unsandbox_free_result(r4);

    unsandbox_result_t *r4b = parse_execute_response("{\"success\":true,\"exit_code\":3,\"stderr\":\"boom\"}");
    CHECK(r4b != NULL && r4b->exit_code == 3 && r4b->success == 0,
          "non-zero exit_code beats envelope \"success\": true");
    unsandbox_free_result(r4b);

    unsandbox_result_t *r5 = parse_execute_response("{\"error\":\"timeout\"}");
    CHECK(r5 != NULL && r5->success == 0 && r5->exit_code == -1 && r5->error_message &&
          strcmp(r5->error_message, "timeout") == 0,
          "top-level error with no exit_code -> failure, exit_code -1");
    unsandbox_free_result(r5);

    unsandbox_result_t *r7 = parse_execute_response("{\"job_id\":\"j\",\"status\":\"timeout\",\"stdout\":\"\"}");
    CHECK(r7 != NULL && r7->success == 0 && r7->exit_code == -1,
          "job status timeout with no exit_code -> failure");
    unsandbox_free_result(r7);

    unsandbox_result_t *r6 = parse_execute_response("{\"exit_code\":0,\"execution_time_ms\":250}");
    CHECK(r6 != NULL && r6->execution_time > 0.24 && r6->execution_time < 0.26,
          "execution_time_ms converted to seconds");
    unsandbox_free_result(r6);
}

static void test_json_csv_and_time_fields(void) {
    printf("\nTesting W30: un_json_csv_field() and json_time_field()...\n");

    char *p1 = un_json_csv_field("{\"ports\": [8080, 8443]}", "ports");
    CHECK(p1 && strcmp(p1, "8080,8443") == 0, "numeric array joined as 8080,8443");
    free(p1);
    char *p2 = un_json_csv_field("{\"custom_domains\":[\"a.example.com\"]}", "custom_domains");
    CHECK(p2 && strcmp(p2, "a.example.com") == 0, "string array joined");
    free(p2);
    char *p3 = un_json_csv_field("{\"ports\":\"80,443\"}", "ports");
    CHECK(p3 && strcmp(p3, "80,443") == 0, "plain string passes through");
    free(p3);
    CHECK(un_json_csv_field("{\"ports\":[]}", "ports") == NULL, "empty array -> NULL");
    CHECK(un_json_csv_field("{\"ports\":null}", "ports") == NULL, "null -> NULL");
    CHECK(un_json_csv_field("{\"x\":{\"ports\":[1]}}", "ports") == NULL,
          "nested key does not shadow a missing top-level key");

    CHECK(json_time_field("{\"created_at\":\"2026-12-06T12:34:56Z\"}", "created_at") == 1796560496LL,
          "ISO-8601 Z timestamp");
    CHECK(json_time_field("{\"created_at\":\"2026-12-06T12:34:56.789+02:00\"}", "created_at") == 1796553296LL,
          "ISO-8601 with fraction and +02:00 offset");
    CHECK(json_time_field("{\"created_at\":1735787045}", "created_at") == 1735787045LL, "epoch number");
    CHECK(json_time_field("{\"other\":1}", "created_at") == 0, "absent -> 0");
}

static void test_shell_ws_path(void) {
    printf("\nTesting W30: shell_ws_path() encoding and truncation...\n");

    char pk[] = "unsb-pk-a+b/c=d&e";
    char sk[] = "unsb-sk-ws-secret";
    test_creds_t creds = { pk, sk };

    char out[1024];
    shell_ws_path(out, sizeof(out), &creds, "sess-1");
    const char *want_prefix = "/sessions/sess-1/shell?auth=unsb-pk-a%2Bb%2Fc%3Dd%26e&timestamp=";
    CHECK(strncmp(out, want_prefix, strlen(want_prefix)) == 0,
          "public key is percent-encoded in the auth query parameter");
    const char *sig = strstr(out, "&signature=");
    CHECK(sig != NULL && strlen(sig + 11) == 64, "full 64-char HMAC signature present");
    const char *tsp = strstr(out, "&timestamp=");
    if (tsp && sig) {
        char msg[128];
        snprintf(msg, sizeof(msg), "%.*s:GET:/sessions/sess-1/shell:",
                 (int)(sig - (tsp + 11)), tsp + 11);
        char *expected = unsandbox_hmac_sign(sk, msg);
        CHECK(expected && strcmp(expected, sig + 11) == 0, "signature matches HMAC over GET + shell path");
        free(expected);
    }

    char small[100];
    memset(small, 'Z', sizeof(small));
    shell_ws_path(small, sizeof(small), &creds, "sess-1");
    CHECK(small[0] == '\0', "buffer too small -> empty path (no truncated signature)");

    char big_pk[700];
    memset(big_pk, '&', sizeof(big_pk) - 1);
    big_pk[sizeof(big_pk) - 1] = '\0';
    test_creds_t big = { big_pk, sk };
    shell_ws_path(out, sizeof(out), &big, "sess-1");
    CHECK(out[0] == '\0', "encoded key overflowing 1024 bytes -> empty path");

    shell_ws_path(out, sizeof(out), &creds, "../evil");
    CHECK(out[0] == '\0', "unsafe session id -> empty path");

    shell_ws_path(out, sizeof(out), NULL, "sess-1");
    CHECK(strcmp(out, "/sessions/sess-1/shell") == 0, "no credentials -> bare path");
}

static void test_extension_detection(void) {
    printf("\nTesting W30: detect_language_from_extension() compound + case-insensitive...\n");
    struct { const char *f; const char *lang; } cases[] = {
        {"app.deno.ts", "deno"},
        {"src/APP.DENO.TS", "deno"},
        {"Prog.dotnet.cs", "dotnet"},
        {"x.Dotnet.CS", "dotnet"},
        {"plain.ts", "typescript"},
        {"plain.cs", "csharp"},
        {".deno.ts", "typescript"},
        {"MAIN.PY", "python"},
        {"solver.F90", "fortran"},
        {"core.LSP", "lumbda"},
        {"stats.R", "r"},
        {"stats.r", "r"},
        {"Build.Groovy", "groovy"},
        {"run.PS1", "powershell"},
    };
    for (size_t i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
        const char *got = detect_language_from_extension(cases[i].f);
        char label[128];
        snprintf(label, sizeof(label), "%s -> %s", cases[i].f, cases[i].lang);
        CHECK(got && strcmp(got, cases[i].lang) == 0, label);
    }
    CHECK(detect_language_from_extension("pkg.deno.ts/run") == NULL, "dot in directory is not an extension");
    CHECK(detect_language_from_extension("README") == NULL, "no extension -> NULL");
    const char *lib = unsandbox_detect_language("tool.DENO.ts");
    CHECK(lib && strcmp(lib, "deno") == 0, "unsandbox_detect_language uses the same detection");
}

static void test_parse_int_range(void) {
    printf("\nTesting W30: un_parse_int_range() strict integer parsing...\n");
    int v = -7;
    CHECK(un_parse_int_range("80", 1, 65535, &v) == 0 && v == 80, "accepts 80");
    CHECK(un_parse_int_range("-5", -10, 10, &v) == 0 && v == -5, "accepts -5 in range");
    CHECK(un_parse_int_range("80abc", 1, 65535, &v) != 0, "rejects 80abc");
    CHECK(un_parse_int_range("abc", 1, 65535, &v) != 0, "rejects abc");
    CHECK(un_parse_int_range("", 1, 65535, &v) != 0, "rejects empty");
    CHECK(un_parse_int_range(" 8", 1, 8, &v) != 0, "rejects leading space");
    CHECK(un_parse_int_range("-", -10, 10, &v) != 0, "rejects lone '-'");
    CHECK(un_parse_int_range("9", 1, 8, &v) != 0, "rejects out of range");
    CHECK(un_parse_int_range("99999999999999999999", 1, 8, &v) != 0, "rejects overflow");
    CHECK(un_parse_int_range(NULL, 1, 8, &v) != 0, "rejects NULL");
}

int main(void) {
    printf("=====================================\n");
    printf("UN C SDK - Audit Fixes Test Suite\n");
    printf("=====================================\n");

    test_key_buy_credit_url();
    test_artifact_sanitization();
    test_read_file_non_seekable();
    test_base64_decode_safety();
    test_json_parser_and_escaping();
    test_account_index_parsing();
    test_append_query_param_bounds();
    test_safe_path_segment();
    test_empty_home();
    test_base_url_validation();
    test_paas_log_cursor_file();
    test_artifact_array_bounds();
    test_cursor_file_arg();
    test_curl_defaults_and_error_ux();
    test_http_and_library_contracts();
    test_invoice_status_url_origin();
    test_json_string_array();
    test_parse_execute_response();
    test_json_csv_and_time_fields();
    test_shell_ws_path();
    test_extension_detection();
    test_parse_int_range();

    printf("\n=====================================\n");
    printf("Passed: \033[32m%d\033[0m  Failed: \033[31m%d\033[0m\n", tests_passed, tests_failed);
    printf("=====================================\n");

    return tests_failed > 0 ? 1 : 0;
}
