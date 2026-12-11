#!/usr/bin/env guile
;; PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
;;
;; This is free public domain software for the public good of a permacomputer hosted
;; at permacomputer.com - an always-on computer by the people, for the people. One
;; which is durable, easy to repair, and distributed like tap water for machine
;; learning intelligence.
;;
;; The permacomputer is community-owned infrastructure optimized around four values:
;;
;;   TRUTH    - First principles, math & science, open source code freely distributed
;;   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
;;   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
;;   LOVE     - Be yourself without hurting others, cooperation through natural law
;;
;; This software contributes to that vision by enabling code execution across 42+
;; programming languages through a unified interface, accessible to all. Code is
;; seeds to sprout on any abandoned technology.
;;
;; Learn more: https://www.permacomputer.com
;;
;; Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
;; software, either in source code form or as a compiled binary, for any purpose,
;; commercial or non-commercial, and by any means.
;;
;; NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
;;
;; That said, our permacomputer's digital membrane stratum continuously runs unit,
;; integration, and functional tests on all of it's own software - with our
;; permacomputer monitoring itself, repairing itself, with minimal human in the
;; loop guidance. Our agents do their best.
;;
;; Copyright 2025 TimeHexOn & foxhop & russell@unturf
;; https://www.timehexon.com
;; https://www.foxhop.net
;; https://www.unturf.com/software


#!/usr/bin/env guile
!#

;;; Scheme UN CLI - Unsandbox CLI Client
;;;
;;; Full-featured CLI matching un.py capabilities
;;; Uses curl for HTTP (no external dependencies)

(use-modules (ice-9 popen)
             (ice-9 rdelim)
             (ice-9 regex)
             (ice-9 format)
             (ice-9 binary-ports)
             (rnrs bytevectors))

(define blue "\x1b[34m")
(define red "\x1b[31m")
(define green "\x1b[32m")
(define yellow "\x1b[33m")
(define reset "\x1b[0m")

(define api-base
  ;; UNSANDBOX_API_URL points every request at staging or a local endpoint
  (let ((url (or (getenv "UNSANDBOX_API_URL") "https://api.unsandbox.com")))
    (string-trim-right url #\/)))

(define portal-base
  ;; UNSANDBOX_PORTAL_URL: portal for /logs/{source} and /buy-credit?key= (buy credit)
  (let ((url (getenv "UNSANDBOX_PORTAL_URL")))
    (string-trim-right (if (and url (> (string-length url) 0)) url "https://unsandbox.com") #\/)))

(define languages-cache-ttl 3600) ;; 1 hour in seconds

(define ext-map
  '((".py" . "python") (".js" . "javascript") (".mjs" . "javascript")
    (".cjs" . "javascript") (".ts" . "typescript") (".rb" . "ruby")
    (".php" . "php") (".pl" . "perl") (".pm" . "perl")
    (".raku" . "raku") (".rakumod" . "raku") (".p6" . "raku")
    (".pl6" . "raku") (".sh" . "bash") (".bash" . "bash")
    (".r" . "r") (".R" . "r") (".lua" . "lua")
    (".go" . "go") (".rs" . "rust") (".c" . "c")
    (".cpp" . "cpp") (".cc" . "cpp") (".cxx" . "cpp")
    (".java" . "java") (".kt" . "kotlin") (".kts" . "kotlin")
    (".m" . "objc") (".cs" . "csharp") (".fs" . "fsharp")
    (".fsx" . "fsharp") (".hs" . "haskell") (".ml" . "ocaml")
    (".clj" . "clojure") (".scm" . "scheme") (".ss" . "scheme")
    (".erl" . "erlang") (".ex" . "elixir") (".exs" . "elixir")
    (".jl" . "julia") (".d" . "d") (".nim" . "nim")
    (".zig" . "zig") (".v" . "v") (".cr" . "crystal")
    (".dart" . "dart") (".groovy" . "groovy") (".f" . "fortran")
    (".f90" . "fortran") (".f95" . "fortran") (".f03" . "fortran")
    (".f08" . "fortran") (".lisp" . "commonlisp") (".cl" . "commonlisp")
    (".lsp" . "lumbda") (".cob" . "cobol") (".cbl" . "cobol")
    (".tcl" . "tcl") (".awk" . "awk") (".pro" . "prolog")
    (".p" . "prolog") (".4th" . "forth") (".forth" . "forth")
    (".fth" . "forth") (".ps1" . "powershell")))

(define (get-extension filename)
  (let ((dot-pos (string-rindex filename #\.)))
    (if dot-pos (substring filename dot-pos) "")))

;; Compound suffixes pick a runtime that a single extension cannot: .deno.ts
;; runs on deno (not typescript), .dotnet.cs on dotnet (not csharp).
(define compound-ext-map
  '((".deno.ts" . "deno") (".dotnet.cs" . "dotnet")))

(define (detect-language filename)
  "Language for FILENAME: compound suffixes first, then our single-extension map."
  (let loop ((pairs compound-ext-map))
    (cond
      ((null? pairs) (assoc-ref ext-map (get-extension filename)))
      ((string-suffix? (car (car pairs)) filename) (cdr (car pairs)))
      (else (loop (cdr pairs))))))

(define (escape-json s)
  (string-append
    (string-concatenate
      (map (lambda (c)
             (cond
               ((char=? c #\\) "\\\\")
               ((char=? c #\") "\\\"")
               ((char=? c #\newline) "\\n")
               ((char=? c #\return) "\\r")
               ((char=? c #\tab) "\\t")
               ((char=? c (integer->char 8)) "\\b")
               ((char=? c (integer->char 12)) "\\f")
               ((< (char->integer c) 32)
                (let ((n (char->integer c)))
                  (string-append "\\u00" (if (< n 16) "0" "") (number->string n 16))))
               (else (string c))))
           (string->list s)))))

(define (read-file filename)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((lines '()))
        (let ((line (read-line port)))
          (if (eof-object? line)
              (string-join (reverse lines) "\n")
              (loop (cons line lines))))))))

(define (base64-encode-file filename)
  "Base64 encode a file using shell command"
  ;; Plain base64 wraps its output (GNU at 76 cols); strip every CR/LF so a
  ;; non-GNU base64 never yields a broken multi-line content string.
  (let* ((cmd (format #f "base64 -- ~a | tr -d '\\r\\n'" (sh-quote filename)))
         (port (open-input-pipe cmd))
         (result (let loop ((chars '()))
                   (let ((char (read-char port)))
                     (if (eof-object? char)
                         (list->string (reverse chars))
                         (loop (cons char chars)))))))
    (close-pipe port)
    (string-trim-both result)))

(define (build-input-files-json files)
  "Build input_files JSON array from list of filenames or (filepath . preserve-path) pairs"
  (if (null? files)
      ""
      (let ((entries (map (lambda (entry)
                            (let* ((f (if (pair? entry) (car entry) entry))
                                   (preserve-path (if (pair? entry) (cdr entry) #f))
                                   (fname (if preserve-path f (basename f)))
                                   (content (base64-encode-file f)))
                              (format #f "{\"filename\":\"~a\",\"content\":\"~a\"}"
                                      (escape-json fname) content)))
                          files)))
        (format #f ",\"input_files\":[~a]" (string-join entries ",")))))

(define (write-temp-file data)
  "Write DATA to a private 0600 temp file (mkstemp!) and return its path."
  (make-private-temp-path "req" data))

(define (call-with-body-file data proc)
  "Write DATA to a 0600 mkstemp file, call (PROC path), and always delete the
   file afterwards (dynamic-wind: also on throw / exit). Bodies go to curl via
   --data-binary @path, never on argv, with newlines preserved."
  (let ((tmp #f))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (set! tmp (write-temp-file data))
        (proc tmp))
      (lambda ()
        (when tmp
          (catch #t (lambda () (delete-file tmp)) (lambda args #f))
          (set! tmp #f))))))

(define (strip-header-ctl value)
  "VALUE (or \"\" when #f) with every control char (code < 32 or = 127) dropped,
   so a header value can never inject CR/LF into extra headers."
  (list->string
   (filter (lambda (c) (let ((n (char->integer c))) (and (>= n 32) (not (= n 127)))))
           (string->list (or value "")))))

(define (curl-config-quote value)
  "VALUE as a double-quoted curl config string: control chars dropped, backslash and quote escaped."
  (string-append
   "\""
   (apply string-append
          (map (lambda (c)
                 (cond ((let ((n (char->integer c))) (or (< n 32) (= n 127))) "")
                       ((memv c (list #\\ #\")) (string #\\ c))
                       (else (string c))))
               (string->list value)))
   "\""))

(define (call-with-curl-config headers proc)
  "Write HEADERS (\"Name: value\" strings) as curl config `header = \"...\"` lines
   to a 0600 mkstemp file, call (PROC path), and always delete the file afterwards
   (dynamic-wind). Auth / sudo headers reach curl via -K path, never argv."
  (call-with-body-file
   (apply string-append
          (map (lambda (h) (string-append "header = " (curl-config-quote h) "\n")) headers))
   proc))

(define (home-dir)
  "HOME when set and non-empty, else \".\" (an empty HOME must not turn into /.unsandbox)."
  (let ((h (getenv "HOME")))
    (if (and h (> (string-length h) 0)) h ".")))

(define (regular-file-no-symlink? path)
  "#t when PATH itself (lstat, never following a link) is a regular file."
  (false-if-exception (eq? (stat:type (lstat path)) 'regular)))

(define (ensure-private-dir dir)
  "Create DIR 0700 if missing; refuse a symlinked DIR; force mode 0700."
  (when (false-if-exception (eq? (stat:type (lstat dir)) 'symlink))
    (error "Refusing to follow symlink:" dir))
  (unless (file-exists? dir) (mkdir dir #o700))
  (chmod dir #o700))

;; HTTP 402 (payment / credit required) and 429 (rate limited) are thrown as
;; (throw 'unsandbox-api-error status message url retry-after) so library
;; callers can catch them; our CLI prints them cleanly and exits non-zero.
(define (sh-quote str)
  (string-append "'" (regexp-substitute/global #f "'" str 'pre "'\\''" 'post) "'"))

(define* (make-private-temp-path kind #:optional data)
  "Create a 0600 file with an unguessable name (mkstemp, never a planted symlink),
   writing DATA through our mkstemp port when given."
  (let* ((d (getenv "TMPDIR"))
         (dir (if (and d (> (string-length d) 0)) (string-trim-right d #\/) "/tmp"))
         (port (mkstemp! (string-copy (string-append dir "/un_scm_" kind "_XXXXXX"))))
         (path (port-filename port)))
    (when data (display data port))
    (close-port port)
    path))

(define (parse-curl-headers text)
  "From a curl -D dump return (status . retry-after-string) of the final response."
  (let loop ((lines (string-split text #\newline)) (status 0) (retry #f))
    (if (null? lines)
        (cons status retry)
        (let ((line (string-trim-both (car lines))))
          (cond
            ((string-prefix-ci? "HTTP/" line)
             (let* ((parts (string-tokenize line))
                    (code (and (> (length parts) 1) (string->number (cadr parts)))))
               (loop (cdr lines) (if (integer? code) code 0) #f)))
            ((string-prefix-ci? "retry-after:" line)
             (loop (cdr lines) status (string-trim-both (substring line 12))))
            (else (loop (cdr lines) status retry)))))))

(define credit-required-errors
  '("credit_required" "out_of_credit" "payment_required" "insufficient_credit"))

(define (payment-rate? status body)
  "HTTP 402, 429, or a 403 whose body says credit is required (an error in
   credit-required-errors, or a buy_credit_url / fund.card_url / topup_url)."
  (cond
    ((memv status '(402 429)) #t)
    ((not (eqv? status 403)) #f)
    (else
     (let* ((json (catch #t (lambda () (json-parse (or body ""))) (lambda args #f)))
            (nonempty? (lambda (v) (and (string? v) (> (string-length v) 0)))))
       (and json
            (or (and (member (json-get json "error") credit-required-errors) #t)
                (nonempty? (json-get json "buy_credit_url"))
                (nonempty? (json-get (json-get json "fund") "card_url"))
                (nonempty? (json-get json "topup_url"))))))))

(define (check-api-http-error status retry-header body)
  "Throw 'unsandbox-api-error on HTTP 402 / credit-403 / 429 instead of treating
   the body as success."
  (when (payment-rate? status body)
    (let* ((json (json-parse (or body "")))
           (nonempty (lambda (v) (and (string? v) (> (string-length v) 0) v)))
           (msg (or (nonempty (json-get json "message"))
                    (nonempty (json-get json "error"))
                    (format #f "HTTP ~a" status)))
           (url (or (nonempty (json-get json "buy_credit_url"))
                    (nonempty (json-get (json-get json "fund") "card_url"))
                    (nonempty (json-get json "topup_url"))))
           (ra-s (let ((a (json-get json "retry_after_s")))
                   (if (real? a) a (json-get json "retry_after"))))
           (retry (and (= status 429)
                       (or (and retry-header
                                (> (string-length retry-header) 0)
                                (string-every char-numeric? retry-header)
                                (string->number retry-header))
                           (and (real? ra-s) (inexact->exact (ceiling ra-s)))))))
      (throw 'unsandbox-api-error status msg url retry))))

(define (print-api-error status msg url retry)
  "CLI rendering of an unsandbox-api-error on stderr."
  (format (current-error-port) "Error: ~a\n" msg)
  (when url (format (current-error-port) "Top up credit: ~a\n" url))
  (when retry (format (current-error-port) "Retry after ~as\n" retry)))

(define (clock-drift-body? body)
  "True when an HTTP error BODY reports an expired / invalid request timestamp."
  (and (string? body)
       (string-contains body "timestamp")
       (or (string-contains body "401")
           (string-contains body "expired")
           (string-contains body "invalid"))
       #t))

(define (check-api-http-status status body)
  "Throw 'unsandbox-api-error on any non-2xx HTTP status, including status 0
   (network failure / no response). A clock-drift 401 keeps its NTP hint."
  (unless (and (integer? status) (>= status 200) (< status 300))
    (when (and (eqv? status 401) (clock-drift-body? body))
      (format (current-error-port) "~aError: Request timestamp expired (must be within 5 minutes of server time)~a\n" red reset)
      (format (current-error-port) "~aYour computer's clock may have drifted.~a\n" yellow reset)
      (format (current-error-port) "~aCheck your system time and sync with NTP if needed:~a\n" yellow reset)
      (format (current-error-port) "~a  Linux:   sudo ntpdate -s time.nist.gov~a\n" yellow reset)
      (format (current-error-port) "~a  macOS:   sudo sntp -sS time.apple.com~a\n" yellow reset)
      (format (current-error-port) "~a  Windows: w32tm /resync~a\n" yellow reset)
      (exit 1))
    (let* ((json (catch #t (lambda () (json-parse (or body ""))) (lambda args #f)))
           (nonempty (lambda (v) (and (string? v) (> (string-length v) 0) v)))
           (trimmed (string-trim-both (or body "")))
           (detail (or (and json (nonempty (json-get json "message")))
                       (and json (nonempty (json-get json "error")))
                       (and (> (string-length trimmed) 0)
                            (substring trimmed 0 (min 500 (string-length trimmed))))))
           (code (if (integer? status) status 0))
           (msg (cond
                  ((= code 0) "HTTP 0: no response from server (network error or timeout)")
                  (detail (format #f "HTTP ~a: ~a" code detail))
                  (else (format #f "HTTP ~a" code)))))
      (throw 'unsandbox-api-error code msg #f #f))))

(define (run-curl-cmd cmd . cleanup)
  "Run a curl shell command (never following redirects) and return its stdout.
   Response headers land in a private temp file so 402/429 can be detected;
   CLEANUP files are removed before an unsandbox-api-error is thrown.
   Any other non-2xx status (including 0 for a network failure) also throws,
   unless CMD writes out %{http_code} itself: those status-inspecting callers
   (428 sudo helpers) parse and act on our status code directly."
  (let* ((hdr-file (make-private-temp-path "hdr"))
         (port (open-input-pipe (string-append cmd " --connect-timeout 30 --max-time 120 -D " (sh-quote hdr-file))))
         (output (let loop ((lines '()))
                   (let ((line (read-line port)))
                     (if (eof-object? line)
                         (string-join (reverse lines) "\n")
                         (loop (cons line lines)))))))
    (close-pipe port)
    (let ((hdr (parse-curl-headers (catch #t (lambda () (read-file hdr-file)) (lambda args "")))))
      (catch #t (lambda () (delete-file hdr-file)) (lambda args #f))
      (let* ((status (car hdr))
             (check-status? (not (string-contains cmd "%{http_code}")))
             (failing? (or (payment-rate? status output)
                           (and check-status?
                                (not (and (integer? status) (>= status 200) (< status 300)))))))
        (when failing?
          (for-each (lambda (f) (catch #t (lambda () (delete-file f)) (lambda args #f))) cleanup))
        (check-api-http-error status (cdr hdr) output)
        (when check-status?
          (check-api-http-status status output)))
      output)))

(define (run-curl-secure cmd headers . cleanup)
  "run-curl-cmd with secret HEADERS handed to curl through a 0600 -K config file."
  (call-with-curl-config headers
    (lambda (cfg)
      (apply run-curl-cmd (string-append cmd " -K " (sh-quote cfg)) cleanup))))

(define (take-resp-retry-after hdr-file)
  "Read a curl -D dump, delete it, and return its final Retry-After value (or #f)."
  (let ((hdr (parse-curl-headers (catch #t (lambda () (read-file hdr-file)) (lambda args "")))))
    (catch #t (lambda () (delete-file hdr-file)) (lambda args #f))
    (cdr hdr)))

(define (curl-post api-key endpoint json-data)
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "POST" endpoint json-data))
         (output (call-with-body-file json-data
                   (lambda (tmp-file)
                     (run-curl-secure (string-append "curl -s -X POST " (sh-quote (string-append api-base endpoint))
                                                  " -H 'Content-Type: application/json' "
                                                  " --data-binary @" (sh-quote tmp-file))
                                   auth-headers tmp-file)))))
    ;; Check for clock drift errors
    (when (and (string-contains output "timestamp")
               (or (string-contains output "401")
                   (string-contains output "expired")
                   (string-contains output "invalid")))
      (format (current-error-port) "~aError: Request timestamp expired (must be within 5 minutes of server time)~a\n" red reset)
      (format (current-error-port) "~aYour computer's clock may have drifted.~a\n" yellow reset)
      (format (current-error-port) "~aCheck your system time and sync with NTP if needed:~a\n" yellow reset)
      (format (current-error-port) "~a  Linux:   sudo ntpdate -s time.nist.gov~a\n" yellow reset)
      (format (current-error-port) "~a  macOS:   sudo sntp -sS time.apple.com~a\n" yellow reset)
      (format (current-error-port) "~a  Windows: w32tm /resync~a\n" yellow reset)
      (exit 1))
    output))

(define (curl-get api-key endpoint)
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "GET" endpoint ""))
         (cmd (string-append "curl -s " (sh-quote (string-append api-base endpoint))))
         (output (run-curl-secure cmd auth-headers)))
    ;; Check for clock drift errors
    (when (and (string-contains output "timestamp")
               (or (string-contains output "401")
                   (string-contains output "expired")
                   (string-contains output "invalid")))
      (format (current-error-port) "~aError: Request timestamp expired (must be within 5 minutes of server time)~a\n" red reset)
      (format (current-error-port) "~aYour computer's clock may have drifted.~a\n" yellow reset)
      (format (current-error-port) "~aCheck your system time and sync with NTP if needed:~a\n" yellow reset)
      (format (current-error-port) "~a  Linux:   sudo ntpdate -s time.nist.gov~a\n" yellow reset)
      (format (current-error-port) "~a  macOS:   sudo sntp -sS time.apple.com~a\n" yellow reset)
      (format (current-error-port) "~a  Windows: w32tm /resync~a\n" yellow reset)
      (exit 1))
    output))

(define (curl-delete api-key endpoint)
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "DELETE" endpoint ""))
         (cmd (string-append "curl -s -X DELETE " (sh-quote (string-append api-base endpoint))))
         (output (run-curl-secure cmd auth-headers)))
    ;; Check for clock drift errors
    (when (and (string-contains output "timestamp")
               (or (string-contains output "401")
                   (string-contains output "expired")
                   (string-contains output "invalid")))
      (format (current-error-port) "~aError: Request timestamp expired (must be within 5 minutes of server time)~a\n" red reset)
      (format (current-error-port) "~aYour computer's clock may have drifted.~a\n" yellow reset)
      (format (current-error-port) "~aCheck your system time and sync with NTP if needed:~a\n" yellow reset)
      (format (current-error-port) "~a  Linux:   sudo ntpdate -s time.nist.gov~a\n" yellow reset)
      (format (current-error-port) "~a  macOS:   sudo sntp -sS time.apple.com~a\n" yellow reset)
      (format (current-error-port) "~a  Windows: w32tm /resync~a\n" yellow reset)
      (exit 1))
    output))

(define (parse-http-response-with-code response)
  "Parse response to extract body and HTTP status code from curl -w output"
  (let* ((lines (string-split response #\newline))
         (last-line (if (null? lines) "" (car (last-pair lines))))
         (code (string->number (string-trim-both last-line))))
    (if code
        (cons (string-join (reverse (cdr (reverse lines))) "\n") code)
        (cons response 0))))

(define (validate-ports ports)
  "Validate a ports CSV such as 80,443: every entry must be decimal digits in
1..65535. Returns our normalized CSV, or prints an error and exits 1."
  (let* ((parts (map string-trim-both (string-split ports #\,)))
         (digit? (lambda (c) (and (char>=? c #\0) (char<=? c #\9))))
         (ok? (lambda (p)
                (and (> (string-length p) 0)
                     (<= (string-length p) 5)
                     (string-every digit? p)
                     (let ((n (string->number p)))
                       (and (>= n 1) (<= n 65535)))))))
    (let loop ((rest parts))
      (cond
       ((null? rest)
        (string-join (map (lambda (p) (number->string (string->number p))) parts) ","))
       ((ok? (car rest)) (loop (cdr rest)))
       (else
        (format (current-error-port)
                "~aError: Invalid ports: ~a (expected comma-separated ports 1-65535)~a\n"
                red ports reset)
        (exit 1))))))

(define (validate-resource-id id)
  "Validate a resource ID (session, service, snapshot, image, job) before it is
interpolated into a URL path: non-empty, at most 256 chars, no '..', and only
[A-Za-z0-9._-]. Returns our ID, or prints an error and exits 1."
  (let* ((s (if (string? id) id (if id (format #f "~a" id) "")))
         (ok-char? (lambda (c)
                     (or (and (char>=? c #\a) (char<=? c #\z))
                         (and (char>=? c #\A) (char<=? c #\Z))
                         (and (char>=? c #\0) (char<=? c #\9))
                         (char=? c #\.) (char=? c #\_) (char=? c #\-)))))
    (if (and (> (string-length s) 0)
             (<= (string-length s) 256)
             (not (string-contains s ".."))
             (string-every ok-char? s))
        s
        (begin
          (format (current-error-port)
                  "~aError: Invalid resource ID: ~s (expected 1-256 chars of [A-Za-z0-9._-], no '..')~a\n"
                  red s reset)
          (exit 1)))))

(define (handle-sudo-challenge response-data public-key secret-key method endpoint body)
  "Handle 428 sudo OTP challenge - prompts user for OTP and retries"
  (let ((challenge-id (json-extract-string response-data "challenge_id")))
    ;; Never read an OTP from piped stdin: refuse rather than hang or
    ;; consume script input as our code.
    (unless (isatty? (current-input-port))
      (format (current-error-port)
              "~aError: sudo OTP required but stdin is not a terminal; re-run interactively~a\n"
              red reset)
      (exit 1))
    (format (current-error-port) "~aConfirmation required. Check your email for a one-time code.~a\n" yellow reset)
    (display "Enter OTP: " (current-error-port))
    (force-output (current-error-port))
    (let ((otp (string-trim-both (read-line))))
      (when (string=? otp "")
        (display "Error: Operation cancelled\n" (current-error-port))
        (exit 1))
      ;; Retry the request with sudo headers
      (let* ((auth-headers (build-auth-headers public-key secret-key method endpoint (or body "")))
             ;; auth + sudo headers go through a 0600 curl -K config file, never argv
             (secret-headers (append auth-headers
                                     (list (format #f "X-Sudo-OTP: ~a" (strip-header-ctl otp))
                                           (format #f "X-Sudo-Challenge: ~a" (strip-header-ctl challenge-id)))))
             (method-flag (cond
                           ((equal? method "DELETE") "-X DELETE")
                           ((equal? method "POST") "-X POST")
                           (else (format #f "-X ~a" method))))
             (content-header (if body "-H 'Content-Type: application/json'" ""))
             (run (lambda (body-part . cleanup)
                    (apply run-curl-secure
                           (string-append "curl -s -w '\\n%{http_code}' " method-flag
                                          " " (sh-quote (string-append api-base endpoint))
                                          " " content-header
                                          " " body-part)
                           secret-headers
                           cleanup)))
             (output (if body
                         (call-with-body-file body
                           (lambda (tmp-file)
                             (run (string-append "--data-binary @" (sh-quote tmp-file)) tmp-file)))
                         (run ""))))
        (let* ((parsed (parse-http-response-with-code output))
               (resp-body (car parsed))
               (http-code (cdr parsed)))
          (if (and (>= http-code 200) (< http-code 300))
              (cons #t resp-body)
              (begin
                (format (current-error-port) "~aError: HTTP ~a~a\n" red http-code reset)
                (format (current-error-port) "~a\n" resp-body)
                (cons #f resp-body))))))))

(define (curl-delete-with-sudo api-key endpoint)
  "DELETE request that handles 428 sudo OTP challenge"
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "DELETE" endpoint ""))
         (cmd (string-append "curl -s -w '\\n%{http_code}' -X DELETE " (sh-quote (string-append api-base endpoint))))
         (output (run-curl-secure cmd auth-headers)))
    (let* ((parsed (parse-http-response-with-code output))
           (body (car parsed))
           (http-code (cdr parsed)))
      ;; Check for clock drift
      (when (and (string-contains body "timestamp")
                 (or (string-contains body "401")
                     (string-contains body "expired")
                     (string-contains body "invalid")))
        (format (current-error-port) "~aError: Request timestamp expired~a\n" red reset)
        (exit 1))
      (if (= http-code 428)
          (handle-sudo-challenge body public-key secret-key "DELETE" endpoint #f)
          (cons (and (>= http-code 200) (< http-code 300)) body)))))

(define (curl-post-with-sudo api-key endpoint json-data)
  "POST request that handles 428 sudo OTP challenge"
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "POST" endpoint json-data))
         (output (call-with-body-file json-data
                   (lambda (tmp-file)
                     (run-curl-secure (string-append "curl -s -w '\\n%{http_code}' -X POST " (sh-quote (string-append api-base endpoint))
                                                  " -H 'Content-Type: application/json' "
                                                  " --data-binary @" (sh-quote tmp-file))
                                   auth-headers tmp-file)))))
    (let* ((parsed (parse-http-response-with-code output))
           (body (car parsed))
           (http-code (cdr parsed)))
      ;; Check for clock drift
      (when (and (string-contains body "timestamp")
                 (or (string-contains body "401")
                     (string-contains body "expired")
                     (string-contains body "invalid")))
        (format (current-error-port) "~aError: Request timestamp expired~a\n" red reset)
        (exit 1))
      (if (= http-code 428)
          (handle-sudo-challenge body public-key secret-key "POST" endpoint json-data)
          (cons (and (>= http-code 200) (< http-code 300)) body)))))

(define (curl-patch api-key endpoint json-data)
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "PATCH" endpoint json-data))
         (output (call-with-body-file json-data
                   (lambda (tmp-file)
                     (run-curl-secure (string-append "curl -s -X PATCH " (sh-quote (string-append api-base endpoint))
                                                  " -H 'Content-Type: application/json' "
                                                  " --data-binary @" (sh-quote tmp-file))
                                   auth-headers tmp-file)))))
    ;; Check for clock drift errors
    (when (and (string-contains output "timestamp")
               (or (string-contains output "401")
                   (string-contains output "expired")
                   (string-contains output "invalid")))
      (format (current-error-port) "~aError: Request timestamp expired (must be within 5 minutes of server time)~a\n" red reset)
      (format (current-error-port) "~aYour computer's clock may have drifted.~a\n" yellow reset)
      (format (current-error-port) "~aCheck your system time and sync with NTP if needed:~a\n" yellow reset)
      (format (current-error-port) "~a  Linux:   sudo ntpdate -s time.nist.gov~a\n" yellow reset)
      (format (current-error-port) "~a  macOS:   sudo sntp -sS time.apple.com~a\n" yellow reset)
      (format (current-error-port) "~a  Windows: w32tm /resync~a\n" yellow reset)
      (exit 1))
    output))

(define (curl-put api-key endpoint json-data)
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "PUT" endpoint json-data))
         (output (call-with-body-file json-data
                   (lambda (tmp-file)
                     (run-curl-secure (string-append "curl -s -X PUT " (sh-quote (string-append api-base endpoint))
                                                  " -H 'Content-Type: application/json' "
                                                  " --data-binary @" (sh-quote tmp-file))
                                   auth-headers tmp-file)))))
    ;; Check for clock drift errors
    (when (and (string-contains output "timestamp")
               (or (string-contains output "401")
                   (string-contains output "expired")
                   (string-contains output "invalid")))
      (format (current-error-port) "~aError: Request timestamp expired (must be within 5 minutes of server time)~a\n" red reset)
      (format (current-error-port) "~aYour computer's clock may have drifted.~a\n" yellow reset)
      (format (current-error-port) "~aCheck your system time and sync with NTP if needed:~a\n" yellow reset)
      (format (current-error-port) "~a  Linux:   sudo ntpdate -s time.nist.gov~a\n" yellow reset)
      (format (current-error-port) "~a  macOS:   sudo sntp -sS time.apple.com~a\n" yellow reset)
      (format (current-error-port) "~a  Windows: w32tm /resync~a\n" yellow reset)
      (exit 1))
    output))

(define (service-fork service-id . opts)
  "Fork an existing service (POST /services/:id/fork).
Optional alist in first opt arg: ((name . ...) (ports . ...) (vcpu . ...) (network . ...) (start . #f))."
  (let* ((valid-id (validate-resource-id service-id))
         (alist (if (and (pair? opts) (list? (car opts))) (car opts) '()))
         (name-pair (assoc 'name alist))
         (ports-pair (assoc 'ports alist))
         (vcpu-pair (assoc 'vcpu alist))
         (net-pair (or (assoc 'network_mode alist) (assoc 'network alist)))
         (start-pair (assoc 'start alist))
         (parts '()))
    (when (and name-pair (string? (cdr name-pair)) (> (string-length (cdr name-pair)) 0))
      (set! parts (cons (format #f "\"name\":\"~a\"" (escape-json (cdr name-pair))) parts)))
    (when (and ports-pair (cdr ports-pair))
      (set! parts (cons (format #f "\"ports\":[~a]" (validate-ports (format #f "~a" (cdr ports-pair)))) parts)))
    (when (and vcpu-pair (cdr vcpu-pair))
      (let ((v (if (integer? (cdr vcpu-pair)) (cdr vcpu-pair) (parse-vcpu-arg (format #f "~a" (cdr vcpu-pair))))))
        (when (or (not (integer? v)) (< v 1) (> v 8))
          (format (current-error-port) "~aError: invalid --vcpu '~a' (expected integer 1-8)~a\n" red (cdr vcpu-pair) reset)
          (exit 1))
        (set! parts (cons (format #f "\"vcpu\":~a" v) parts))))
    (when (and net-pair (string? (cdr net-pair)) (> (string-length (cdr net-pair)) 0))
      (let ((nm (cdr net-pair)))
        (unless (or (equal? nm "zerotrust") (equal? nm "semitrusted"))
          (format (current-error-port) "~aError: invalid --network '~a' (expected zerotrust or semitrusted)~a\n" red nm reset)
          (exit 1))
        (set! parts (cons (format #f "\"network_mode\":\"~a\"" nm) parts))))
    (when start-pair
      (set! parts (cons (format #f "\"start\":~a" (if (cdr start-pair) "true" "false")) parts)))
    (let* ((json (string-append "{" (string-join (reverse parts) ",") "}"))
           (api-key (get-api-key)))
      (curl-post api-key (format #f "/services/~a/fork" valid-id) json))))

(define (validate-max-unattended raw)
  (let* ((s (string-trim-both (if (string? raw) raw (format #f "~a" raw))))
         (parsed (and (> (string-length s) 0)
                      (string-every (lambda (c) (and (char>=? c #\0) (char<=? c #\9))) s)
                      (string->number s))))
    (if (and (exact-integer? parsed) (>= parsed 1) (<= parsed 100))
        parsed
        (begin
          (format (current-error-port) "~aError: --max-unattended requires an integer 1-100, got: ~a~a\n" red raw reset)
          (exit 1)))))

(define (service-cron-get service-id)
  "Get service cron configuration (GET /services/:id/cron)."
  (let* ((valid-id (validate-resource-id service-id))
         (api-key (get-api-key)))
    (curl-get api-key (format #f "/services/~a/cron" valid-id))))

(define (service-cron-set service-id schedule command . rest)
  "Set service cron entry (PUT /services/:id/cron)."
  (let* ((valid-id (validate-resource-id service-id))
         (max-unattended (and (pair? rest) (car rest))))
    (when (or (not (string? schedule)) (string-null? (string-trim-both schedule)))
      (format (current-error-port) "~aError: --cron-set schedule must not be empty~a\n" red reset)
      (exit 1))
    (when (or (not (string? command)) (string-null? (string-trim-both command)))
      (format (current-error-port) "~aError: --cron-set command must not be empty~a\n" red reset)
      (exit 1))
    (let* ((max-part (if max-unattended
                         (format #f ",\"max_unattended\":~a" (validate-max-unattended max-unattended))
                         ""))
           (json (format #f "{\"entries\":[{\"schedule\":\"~a\",\"command\":\"~a\"}]~a}"
                         (escape-json schedule) (escape-json command) max-part))
           (api-key (get-api-key)))
      (curl-put api-key (format #f "/services/~a/cron" valid-id) json))))

(define (service-cron-sync service-id . rest)
  "Sync service crontab (PUT /services/:id/cron)."
  (let* ((valid-id (validate-resource-id service-id))
         (max-unattended (and (pair? rest) (car rest)))
         (max-part (if max-unattended
                       (format #f ",\"max_unattended\":~a" (validate-max-unattended max-unattended))
                       ""))
         (json (format #f "{\"sync_crontab\":true~a}" max-part))
         (api-key (get-api-key)))
    (curl-put api-key (format #f "/services/~a/cron" valid-id) json)))

(define (service-cron-clear service-id)
  "Clear service cron configuration (DELETE /services/:id/cron)."
  (let* ((valid-id (validate-resource-id service-id))
         (api-key (get-api-key)))
    (curl-delete api-key (format #f "/services/~a/cron" valid-id))))

(define (service-domains-update id mode domains-raw)
  (let* ((valid-id (validate-resource-id id))
         (domains (filter (lambda (d) (not (string-null? d)))
                          (map string-trim-both (string-split domains-raw #\,))))
         (wire-key (cond
                     ((equal? mode "add") "add")
                     ((equal? mode "remove") "remove")
                     (else "custom_domains"))))
    (when (and (or (equal? mode "add") (equal? mode "remove")) (null? domains))
      (format (current-error-port) "~aError: --domains must contain at least one domain~a\n" red reset)
      (exit 1))
    (let* ((api-key (get-api-key))
           (json (string-append "{\"" wire-key "\":["
                                (string-join (map (lambda (d) (format #f "\"~a\"" (escape-json d))) domains) ",")
                                "]}"))
           (response (curl-put api-key (format #f "/services/~a/domains" valid-id) json)))
      (display response)
      (newline))))

(define (curl-put-text api-key endpoint content)
  "PUT request with text/plain content type (for vault)"
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (auth-headers (build-auth-headers public-key secret-key "PUT" endpoint content))
         (output (call-with-body-file content
                   (lambda (tmp-file)
                     (run-curl-secure (string-append "curl -s -X PUT " (sh-quote (string-append api-base endpoint))
                                                  " -H 'Content-Type: text/plain' "
                                                  " --data-binary @" (sh-quote tmp-file))
                                   auth-headers tmp-file)))))
    output))

(define (build-env-content env-vars env-file)
  "Build env content from -e args and --env-file"
  (let* ((var-lines env-vars)
         (file-lines (if (and env-file (file-exists? env-file))
                         (let ((content (read-file env-file)))
                           (filter (lambda (line)
                                     (let ((trimmed (string-trim-both line)))
                                       (and (> (string-length trimmed) 0)
                                            (not (char=? (string-ref trimmed 0) #\#)))))
                                   (string-split content #\newline)))
                         '())))
    (string-join (append var-lines file-lines) "\n")))

;; Service vault functions
(define (service-env-status api-key service-id)
  (display (curl-get api-key (format #f "/services/~a/env" (validate-resource-id service-id))))
  (newline))

(define (service-env-set api-key service-id content)
  (display (curl-put-text api-key (format #f "/services/~a/env" (validate-resource-id service-id)) content))
  (newline))

(define (service-env-export api-key service-id)
  (let* ((response (curl-post api-key (format #f "/services/~a/env/export" (validate-resource-id service-id)) "{}"))
         (content (or (json-extract-string response "env")
                      (json-extract-string response "content"))))
    (when content (display content))))

(define (service-env-delete api-key service-id)
  (curl-delete api-key (format #f "/services/~a/env" (validate-resource-id service-id)))
  (format #t "~aVault deleted for: ~a~a\n" green service-id reset))

(define *account-index* #f)

(define (load-accounts-csv path index)
  "Load row INDEX from a CSV file of public_key,secret_key pairs.
   Skips blank lines and lines starting with #. Returns (list pk sk) or #f."
  (if (not (access? path R_OK))
      #f
      (catch #t
        (lambda ()
          (let ((port (open-input-file path))
                (rows '()))
            (let loop ()
              (let ((line (read-line port)))
                (when (not (eof-object? line))
                  (let ((trimmed (string-trim-both line)))
                    (when (and (> (string-length trimmed) 0)
                               (not (char=? (string-ref trimmed 0) #\#)))
                      ;; fields: public_key,secret_key[,label...]
                      (let ((fields (string-split trimmed #\,)))
                        (when (>= (length fields) 2)
                          (set! rows (append rows
                                             (list (list
                                                    (string-trim-both (car fields))
                                                    (string-trim-both (cadr fields))))))))))
                  (loop))))
            (close-input-port port)
            (if (and (exact-integer? index) (>= index 0) (< index (length rows)))
                (list-ref rows index)
                #f)))
        (lambda (key . args) #f))))

(define (parse-nonneg-account s)
  "Parse S as an exact non-negative base-10 integer, or #f if invalid."
  (and (string? s)
       (let ((t (string-trim-both s)))
         (and (string-match "^[0-9]+$" t)
              (let ((n (string->number t 10)))
                (and (exact-integer? n) (>= n 0) n))))))

(define (get-api-keys)
  (let ((public-key (getenv "UNSANDBOX_PUBLIC_KEY"))
        (secret-key (getenv "UNSANDBOX_SECRET_KEY"))
        (api-key (getenv "UNSANDBOX_API_KEY"))
        (home (home-dir)))
    (cond
      ;; --account N: load row N from accounts.csv, bypasses env vars
      ((not (eq? *account-index* #f))
       (let ((result (or (load-accounts-csv
                           (string-append home "/.unsandbox/accounts.csv")
                           *account-index*)
                         (load-accounts-csv "./accounts.csv" *account-index*))))
         (or result
             (begin
               (format (current-error-port) "Error: account ~a not found in accounts.csv\n" *account-index*)
               (exit 1)))))
      ;; env vars
      ((and public-key secret-key) (list public-key secret-key))
      (api-key (list api-key #f))
      ;; accounts.csv fallback (row 0 or UNSANDBOX_ACCOUNT env var)
      (else
       (let* ((acc-env (getenv "UNSANDBOX_ACCOUNT"))
              (row-idx (or (parse-nonneg-account acc-env) 0))
              (result (or (load-accounts-csv
                            (string-append home "/.unsandbox/accounts.csv")
                            row-idx)
                          (load-accounts-csv "./accounts.csv" row-idx))))
         (or result
             (begin
               (display "Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set (or UNSANDBOX_API_KEY for backwards compat)\n" (current-error-port))
               (exit 1))))))))

(define (get-api-key)
  (car (get-api-keys)))

;; SHA-256 in pure Scheme (FIPS 180-4). Signing stays in-process, so no
;; subprocess ever sees the secret on its command line.
(define sha256-k
  #(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
    #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
    #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
    #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
    #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
    #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
    #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
    #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2))

(define (sha256-bytes msg)
  "SHA-256 of bytevector MSG; returns the 32-byte raw digest as a bytevector."
  (define (u32 x) (logand x #xFFFFFFFF))
  (define (rotr x n) (u32 (logior (ash x (- n)) (ash x (- 32 n)))))
  (let* ((len (bytevector-length msg))
         (r (modulo (+ len 9) 64))
         (total (+ len 9 (if (= r 0) 0 (- 64 r))))
         (buf (make-bytevector total 0))
         (h (vector #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                    #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
         (w (make-vector 64 0)))
    (bytevector-copy! msg 0 buf 0 len)
    (bytevector-u8-set! buf len #x80)
    (bytevector-u64-set! buf (- total 8) (* len 8) (endianness big))
    (do ((off 0 (+ off 64))) ((>= off total))
      (do ((t 0 (+ t 1))) ((= t 16))
        (vector-set! w t (bytevector-u32-ref buf (+ off (* 4 t)) (endianness big))))
      (do ((t 16 (+ t 1))) ((= t 64))
        (let* ((x (vector-ref w (- t 15)))
               (y (vector-ref w (- t 2)))
               (s0 (logxor (rotr x 7) (rotr x 18) (ash x -3)))
               (s1 (logxor (rotr y 17) (rotr y 19) (ash y -10))))
          (vector-set! w t (u32 (+ (vector-ref w (- t 16)) s0 (vector-ref w (- t 7)) s1)))))
      (let loop ((t 0)
                 (a (vector-ref h 0)) (b (vector-ref h 1)) (c (vector-ref h 2)) (d (vector-ref h 3))
                 (e (vector-ref h 4)) (f (vector-ref h 5)) (g (vector-ref h 6)) (hh (vector-ref h 7)))
        (if (< t 64)
            (let* ((s1 (logxor (rotr e 6) (rotr e 11) (rotr e 25)))
                   (ch (logxor (logand e f) (logand (u32 (lognot e)) g)))
                   (t1 (u32 (+ hh s1 ch (vector-ref sha256-k t) (vector-ref w t))))
                   (s0 (logxor (rotr a 2) (rotr a 13) (rotr a 22)))
                   (maj (logxor (logand a b) (logand a c) (logand b c)))
                   (t2 (u32 (+ s0 maj))))
              (loop (+ t 1) (u32 (+ t1 t2)) a b c (u32 (+ d t1)) e f g))
            (for-each (lambda (i v) (vector-set! h i (u32 (+ (vector-ref h i) v))))
                      '(0 1 2 3 4 5 6 7) (list a b c d e f g hh)))))
    (let ((out (make-bytevector 32 0)))
      (do ((i 0 (+ i 1))) ((= i 8) out)
        (bytevector-u32-set! out (* 4 i) (vector-ref h i) (endianness big))))))

(define (sha256-bv-append a b)
  (let ((out (make-bytevector (+ (bytevector-length a) (bytevector-length b)))))
    (bytevector-copy! a 0 out 0 (bytevector-length a))
    (bytevector-copy! b 0 out (bytevector-length a) (bytevector-length b))
    out))

(define (hmac-sha256 secret message)
  "Compute HMAC-SHA256 (RFC 2104) in-process; returns lowercase hex."
  (let* ((k0 (string->utf8 secret))
         (k1 (if (> (bytevector-length k0) 64) (sha256-bytes k0) k0))
         (key (make-bytevector 64 0))
         (pad-key (lambda (pad)
                    (let ((out (make-bytevector 64 0)))
                      (do ((i 0 (+ i 1))) ((= i 64) out)
                        (bytevector-u8-set! out i (logxor pad (bytevector-u8-ref key i))))))))
    (bytevector-copy! k1 0 key 0 (bytevector-length k1))
    (let* ((inner (sha256-bytes (sha256-bv-append (pad-key #x36) (string->utf8 message))))
           (mac (sha256-bytes (sha256-bv-append (pad-key #x5c) inner))))
      (apply string-append
             (map (lambda (b) (string-pad (number->string b 16) 2 #\0))
                  (bytevector->u8-list mac))))))

(define (make-signature secret-key timestamp method path body)
  ;; The server verifies against the path without its query string
  ;; (conn.request_path), so sign only the part before '?'.
  (let ((message (format #f "~a:~a:~a:~a" timestamp method
                         (car (string-split path #\?)) body)))
    (hmac-sha256 secret-key message)))

(define (build-auth-headers public-key secret-key method path body)
  (if secret-key
      (let* ((timestamp (number->string (quotient (current-time) 1)))
             (signature (make-signature secret-key timestamp method path body)))
        ;; raw "Name: value" lines: callers pass them via a curl -K config file, never argv
        (list (format #f "Authorization: Bearer ~a" (strip-header-ctl public-key))
              (format #f "X-Timestamp: ~a" timestamp)
              (format #f "X-Signature: ~a" signature)))
      (list (format #f "Authorization: Bearer ~a" (strip-header-ctl public-key)))))

(define (json-extract-string json key)
  "Extract string (or numeric) value for key from JSON in-process (no shell, escape-aware)."
  (if (not (string? json))
      #f
      (let* ((parsed (json-parse json))
             (val (json-get parsed key)))
        (cond
          ((string? val) val)
          ((number? val) (number->string val))
          (else #f)))))

(define (json-has-field json field)
  "Check if JSON contains a field"
  (string-contains json (format #f "\"~a\"" field)))

(define (safe-browser-url? url)
  "True only for http(s)://HOST... with a non-empty host not starting with '-'
   and no whitespace or control characters anywhere."
  (and (string? url)
       (not (string-any (lambda (c) (let ((n (char->integer c))) (or (<= n 32) (= n 127)))) url))
       (let ((rest (cond ((string-prefix-ci? "https://" url) (substring url 8))
                         ((string-prefix-ci? "http://" url) (substring url 7))
                         (else #f))))
         (and rest
              (> (string-length rest) 0)
              (not (memv (string-ref rest 0) (string->list "-/?#@:")))))))

(define (open-browser url)
  "Open URL in browser using xdg-open (argv via system*, no shell; http(s) only)"
  (if (safe-browser-url? url)
      (system* "xdg-open" url)
      (begin
        (display "Error: Refusing to open unsafe URL\n" (current-error-port))
        #f)))

(define (json-extract-array json key)
  "Extract array values for key from JSON (simple parser)"
  ;; This extracts items from a JSON array like "languages":["python","javascript",...]
  (let* ((pattern (format #f "\"~a\":\\s*\\[([^\\]]*)\\]" key))
         (cmd (format #f "printf '%s\\n' ~a | grep -oP '\"~a\":\\s*\\[[^]]*\\]' | sed 's/\"~a\":\\s*\\[//' | sed 's/\\]//' | tr ',' '\\n' | sed 's/\"//g' | sed 's/^ *//' | sed 's/ *$//'" (sh-quote json) key key))
         (port (open-input-pipe cmd))
         (result (let loop ((lines '()))
                   (let ((line (read-line port)))
                     (if (eof-object? line)
                         (reverse lines)
                         (loop (cons (string-trim-both line) lines)))))))
    (close-pipe port)
    (filter (lambda (s) (> (string-length s) 0)) result)))

(define (get-languages-cache-path)
  "Get the path to the languages cache file"
  (let ((home (home-dir)))
    (string-append home "/.unsandbox/languages.json")))

(define (load-languages-cache)
  "Load languages from cache if valid"
  (let ((cache-path (get-languages-cache-path)))
    (if (regular-file-no-symlink? cache-path)
        (catch #t
          (lambda ()
            (let* ((content (read-file cache-path))
                   (timestamp-str (json-extract-string content "timestamp")))
              (if timestamp-str
                  (let* ((cache-time (string->number timestamp-str))
                         (now (current-time)))
                    (if (< (- now cache-time) languages-cache-ttl)
                        content
                        #f))
                  #f)))
          (lambda args #f))
        #f)))

(define (save-languages-cache languages-json)
  "Save languages to cache"
  (let* ((cache-path (get-languages-cache-path))
         (cache-dir (dirname cache-path)))
    ;; Private 0700 dir (no symlinks), then an atomic 0600 write that refuses
    ;; a symlinked cache file. A cache we cannot write is simply skipped.
    (catch #t
      (lambda ()
        (ensure-private-dir cache-dir)
        (let* ((timestamp (current-time))
               (cache-content (format #f "{\"languages\":~a,\"timestamp\":~a}" languages-json timestamp)))
          (write-private-file cache-path cache-content)))
      (lambda args #f))))

(define (languages-cmd json-output)
  (let* ((api-key (get-api-key))
         ;; Try cache first
         (cached (load-languages-cache))
         (response (if cached
                       cached
                       (let ((resp (curl-get api-key "/languages")))
                         ;; Extract and cache the languages array
                         (let ((langs (json-extract-array resp "languages")))
                           (when (not (null? langs))
                             (let ((languages-json (string-append "[" (string-join (map (lambda (l) (format #f "\"~a\"" (escape-json l))) langs) ",") "]")))
                               (save-languages-cache languages-json))))
                         resp)))
         (langs (json-extract-array response "languages")))
    (if json-output
        ;; JSON array output
        (format #t "[~a]\n" (string-join (map (lambda (l) (format #f "\"~a\"" l)) langs) ","))
        ;; One language per line (default)
        (for-each (lambda (lang)
                    (display lang)
                    (newline))
                  langs))))

(define (key-json-string json key)
  (let* ((parsed (and (string? json) (json-parse json)))
         (val (json-get parsed key)))
    (and (string? val) val)))

(define (key-json-int json key)
  (let ((m (string-match (string-append "\"" key "\"[ \t\r\n]*:[ \t\r\n]*(-?[0-9]+)") json)))
    (and m (string->number (match:substring m 1)))))

(define (key-validate-post public-key secret-key)
  "POST /keys/validate, empty body, signed. Headers via a 0600 file. Returns (body . http-code)."
  (let* ((path "/keys/validate")
         (timestamp (number->string (current-time)))
         (hdr-file (make-private-temp-path "key"))
         (headers (string-append
                   "Authorization: Bearer " (strip-header-ctl public-key) "\n"
                   "Content-Type: application/json\n"
                   (if secret-key
                       (string-append "X-Timestamp: " timestamp "\n"
                                      "X-Signature: " (make-signature secret-key timestamp "POST" path "") "\n")
                       ""))))
    (write-private-file hdr-file headers)
    (let* ((resp-hdr-file (make-private-temp-path "hdr"))
           (port (open-pipe* OPEN_READ "curl" "-s" "--connect-timeout" "30" "--max-time" "120" "-D" resp-hdr-file "-w" "\n%{http_code}" "-X" "POST"
                             (string-append api-base path)
                             "-H" (string-append "@" hdr-file)))
           (output (read-file-port port)))
      (close-pipe port)
      (delete-file hdr-file)
      (let ((retry (take-resp-retry-after resp-hdr-file))
            (result (parse-http-response-with-code output)))
        (check-api-http-error (cdr result) retry (car result))
        result))))

(define (validate-key-cmd buy-credit)
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys)))
    (if buy-credit
        ;; --buy-credit: open our portal's buy credit page
        (let ((url (format #f "~a/buy-credit?key=~a" portal-base (url-encode public-key))))
          (format #t "Opening buy credit page in browser...\n")
          (format #t "If browser doesn't open, visit: ~a\n" url)
          (force-output)
          (open-browser url))
        (let* ((result (key-validate-post public-key secret-key))
               (response (car result))
               (code (cdr result))
               (state #f)
               (reason #f))
          (cond
           ((= code 200)
            (set! state (or (key-json-string response "status")
                            (if (string-match "\"valid\"[ \t]*:[ \t]*true" response) "active" "invalid")))
            (set! reason (string-append "status " state)))
           ((= code 401)
            (let ((err (or (key-json-string response "error") "unauthorized")))
              (set! reason err)
              (set! state (cond ((member err '(":expired" "expired")) "expired")
                                ((member err '(":suspended" "suspended")) "suspended")
                                (else "invalid")))))
           ((= code 0)
            (format (current-error-port) "~aError: request to ~a/keys/validate failed~a\n" red api-base reset)
            (exit 1))
           (else
            (format (current-error-port) "~aError: HTTP ~a ~a~a\n" red code
                    (or (key-json-string response "error") (key-json-string response "message") "") reset)
            (exit 4)))
          (cond
           ((string=? state "active")
            (let* ((tier (key-json-int response "tier"))
                   ;; Billing (ticket #155): "billing" wins; else derive from deprecated
                   ;; "tier" (-1 free, 0 demo, other credit). Tier itself is never printed.
                   (billing-raw (key-json-string response "billing"))
                   (billing (cond ((and billing-raw (> (string-length billing-raw) 0)) billing-raw)
                                  ((not tier) "N/A")
                                  ((= tier -1) "free")
                                  ((= tier 0) "demo")
                                  (else "credit")))
                   (concurrency (key-json-int response "concurrency"))
                   (credit (and (string=? billing "credit")
                                (key-json-string response "credit_balance_usd")))
                   (status (key-json-string response "status"))
                   (vt (key-json-int response "valid_through"))
                   (secs (and vt (quotient vt 1000)))
                   (left (and secs (- secs (current-time))))
                   (expires (if secs (strftime "%Y-%m-%dT%H:%M:%SZ" (gmtime secs)) "N/A"))
                   (remaining (cond ((not left) "N/A")
                                    ((<= left 0) "expired")
                                    (else (format #f "~ad ~ah ~am" (quotient left 86400)
                                                  (quotient (remainder left 86400) 3600)
                                                  (quotient (remainder left 3600) 60))))))
              (format #t "~aValid~a\n" green reset)
              (format #t "Public Key: ~a\n" public-key)
              (format #t "Billing: ~a\n" billing)
              (format #t "Concurrency: ~a\n" (or concurrency "N/A"))
              (when credit (format #t "Credit: $~a\n" credit))
              (format #t "Status: ~a\n" (or status "N/A"))
              (format #t "Expires: ~a\n" expires)
              (format #t "Time Remaining: ~a\n" remaining)))
           ((string=? state "expired")
            (format #t "~aExpired~a\n" red reset)
            (format #t "Public Key: ~a\n" public-key)
            (format #t "~aTo buy credit: Visit ~a/buy-credit?key=~a~a\n" yellow portal-base (url-encode public-key) reset)
            (exit 3))
           ((string=? state "suspended")
            (format #t "~aSuspended~a\n" red reset)
            (format #t "Public Key: ~a\n" public-key)
            (exit 3))
           (else
            (format #t "~aInvalid~a\n" red reset)
            (format #t "Public Key: ~a\n" public-key)
            (format #t "Reason: ~a\n" reason)
            (exit 3)))))))

(define (execute-cmd file . rest)
  (let* ((api-key (get-api-key))
         (ext (get-extension file))
         (language (detect-language file)))
    (when (not language)
      (format (current-error-port) "Error: Unknown extension: ~a\n" ext)
      (exit 1))
    (apply execute-code api-key language (read-file file) rest)))

;; ---------------------------------------------------------------------------
;; Execute artifacts (-a/--artifacts, -o/--output DIR; -o implies -a)
;; ---------------------------------------------------------------------------

(define (base64-decode-string s)
  "Decode standard or URL-safe base64 S (whitespace ignored, up to two trailing
   '=' pads) into a bytevector, or #f when S is not valid base64."
  (define (b64-val c)
    (cond ((char<=? #\A c #\Z) (- (char->integer c) 65))
          ((char<=? #\a c #\z) (+ 26 (- (char->integer c) 97)))
          ((char<=? #\0 c #\9) (+ 52 (- (char->integer c) 48)))
          ((memv c '(#\+ #\-)) 62)
          ((memv c '(#\/ #\_)) 63)
          (else #f)))
  (let* ((chars (filter (lambda (c) (not (char-whitespace? c))) (string->list s)))
         (rev (reverse chars))
         (rev (if (and (pair? rev) (char=? (car rev) #\=)) (cdr rev) rev))
         (rev (if (and (pair? rev) (char=? (car rev) #\=)) (cdr rev) rev))
         (body (reverse rev)))
    (if (= (modulo (length body) 4) 1)
        #f
        (let loop ((cs body) (acc 0) (nbits 0) (out '()))
          (if (null? cs)
              (u8-list->bytevector (reverse out))
              (let ((v (b64-val (car cs))))
                (if (not v)
                    #f
                    (let ((acc (logior (ash acc 6) v))
                          (nbits (+ nbits 6)))
                      (if (>= nbits 8)
                          (loop (cdr cs)
                                (logand acc (- (ash 1 (- nbits 8)) 1))
                                (- nbits 8)
                                (cons (ash acc (- 8 nbits)) out))
                          (loop (cdr cs) acc nbits out))))))))))

(define (safe-artifact-filename? name)
  "Strict basename check for a server-supplied artifact filename: non-empty,
   at most 255 UTF-8 bytes, not . or .., no leading -, no / or \\, and no
   control bytes (< 0x20) or DEL."
  (and (string? name)
       (> (string-length name) 0)
       (not (member name '("." "..")))
       (not (char=? (string-ref name 0) #\-))
       (let ((raw (bytevector->u8-list (string->utf8 name))))
         (and (<= (length raw) 255)
              (let check ((bs raw))
                (or (null? bs)
                    (and (>= (car bs) #x20)
                         (not (memv (car bs) '(#x2F #x5C #x7F)))
                         (check (cdr bs)))))))))

(define (exn-message key args)
  "Readable text for a caught Guile exception KEY / ARGS (system-error, error, ...)."
  (catch #t
    (lambda ()
      (if (and (pair? args) (pair? (cdr args)) (string? (cadr args)))
          (apply format #f (cadr args)
                 (if (and (pair? (cddr args)) (list? (caddr args))) (caddr args) '()))
          (format #f "~a" key)))
    (lambda ignored (format #f "~a" key))))

(define (ensure-artifact-dir dir)
  "Create DIR (and parents) 0700 when missing. Returns #t when DIR is a
   directory afterwards, else prints an error and returns #f."
  (catch #t
    (lambda ()
      (let mk ((d dir))
        (unless (or (string=? d "") (file-exists? d))
          (let ((parent (dirname d)))
            (unless (string=? parent d) (mk parent)))
          (mkdir d #o700)))
      (if (eq? (stat:type (stat dir)) 'directory)
          #t
          (begin
            (format (current-error-port) "~aError: artifact output path is not a directory: ~a~a\n" red dir reset)
            #f)))
    (lambda (key . args)
      (format (current-error-port) "~aError: cannot create artifact directory ~a: ~a~a\n" red dir
              (exn-message key args)
              reset)
      #f)))

(define (write-artifact-file dir filename data)
  "Atomically write bytevector DATA to DIR/FILENAME: refuse a symlink at our
   target (lstat), write a mkstemp! temp file in DIR, fsync, chmod 0700, then
   rename-file into place. Returns #t on success, #f (after an error) on failure."
  (let ((target (string-append dir "/" filename))
        (tmp #f))
    (catch #t
      (lambda ()
        (when (false-if-exception (eq? (stat:type (lstat target)) 'symlink))
          (error "refusing to write through symlink"))
        (let* ((port (mkstemp! (string-copy (string-append dir "/.un-artifact.XXXXXX")))))
          (set! tmp (port-filename port))
          (put-bytevector port data)
          (force-output port)
          (fsync port)
          (close-port port))
        (chmod tmp #o700)
        (rename-file tmp target)
        (set! tmp #f)
        (format (current-error-port) "Saved: ~a\n" target)
        #t)
      (lambda (key . args)
        (when tmp
          (catch #t (lambda () (delete-file tmp)) (lambda ignored #f)))
        (format (current-error-port) "~aError: could not write artifact ~a: ~a~a\n" red target
                (exn-message key args)
                reset)
        #f))))

(define (save-artifacts artifacts out-dir)
  "Write execute-response ARTIFACTS into OUT-DIR (or \".\"). Unsafe names,
   missing or invalid content, and write errors are reported loudly; returns
   our count of artifacts not saved."
  (let ((items (cond ((vector? artifacts) (vector->list artifacts))
                     ((list? artifacts) artifacts)
                     (else '())))
        (dir (if (and (string? out-dir) (> (string-length out-dir) 0))
                 (if (and (> (string-length out-dir) 1) (string-suffix? "/" out-dir))
                     (string-trim-right out-dir #\/)
                     out-dir)
                 ".")))
    (cond
      ((null? items) 0)
      ((not (ensure-artifact-dir dir)) (length items))
      (else
       (let loop ((items items) (failures 0))
         (if (null? items)
             failures
             (let* ((artifact (car items))
                    (filename (json-get artifact "filename"))
                    (encoded (let ((b (json-get artifact "content_base64")))
                               (if (string? b) b (json-get artifact "content")))))
               (cond
                 ((not (safe-artifact-filename? filename))
                  (format (current-error-port) "~aWarning: skipping artifact with unsafe filename ~s~a\n"
                          yellow filename reset)
                  (loop (cdr items) (+ failures 1)))
                 ((not (string? encoded))
                  (format (current-error-port) "~aWarning: skipping artifact ~s with no content~a\n"
                          yellow filename reset)
                  (loop (cdr items) (+ failures 1)))
                 (else
                  (let ((data (base64-decode-string encoded)))
                    (cond
                      ((not data)
                       (format (current-error-port) "~aWarning: skipping artifact ~s: invalid base64~a\n"
                               yellow filename reset)
                       (loop (cdr items) (+ failures 1)))
                      ((write-artifact-file dir filename data)
                       (loop (cdr items) failures))
                      (else
                       (loop (cdr items) (+ failures 1))))))))))))))

;; Shared by file and inline (un.scm -s LANG 'CODE', CLI_SPEC.md -s/--shell).
;; WANT-ARTIFACTS sends "return_artifact":true; OUT-DIR is where artifacts land.
;; HTTP 202 with a job_id is polled via GET /jobs/:id until terminal.
(define* (execute-code api-key language code #:optional want-artifacts out-dir input-files)
  (let* ((want (or want-artifacts (and out-dir #t)))
         (files-json (build-input-files-json (or input-files '())))
         (json (format #f "{\"language\":\"~a\",\"code\":\"~a\"~a~a~a~a}"
                       (escape-json language) (escape-json code)
                       files-json
                       (if want ",\"return_artifact\":true" "")
                       (os-json)
                       (network-json)))
         (response (curl-post api-key "/execute" json))
         (parsed (json-parse response))
         (job-id (json-get parsed "job_id"))
         (status (json-get parsed "status"))
         (result (if (and (string? job-id)
                          (not (and (string? status) (member status job-terminal-statuses))))
                     (wait-for-job api-key job-id)
                     parsed)))
    (unless (and (pair? result) (eq? (car result) 'obj))
      (format (current-error-port) "~aError: unexpected execute response: ~a~a\n" red response reset)
      (exit 1))
    (let* ((stdout (job-result-field result "stdout"))
           (stderr (job-result-field result "stderr"))
           (raw-code (job-result-field result "exit_code"))
           (code (cond ((integer? raw-code) (inexact->exact raw-code))
                       ((string? raw-code) (string->number raw-code))
                       (else #f)))
           (final-status (json-get result "status")))
      (when (and (string? stdout) (> (string-length stdout) 0))
        (display stdout)
        (unless (string-suffix? "\n" stdout) (newline)))
      (when (and (string? stderr) (> (string-length stderr) 0))
        (display stderr (current-error-port))
        (unless (string-suffix? "\n" stderr) (newline (current-error-port))))
      (force-output (current-output-port))
      (force-output (current-error-port))
      (let ((failures (if want (save-artifacts (job-result-field result "artifacts") out-dir) 0)))
        (force-output (current-error-port))
        (cond
          ((and (integer? code) (not (= code 0)))
           (exit (if (and (> code 0) (< code 256)) (inexact->exact code) 1)))
          ((and (string? final-status) (member final-status '("failed" "timeout" "cancelled")))
           (let ((err (json-get result "error")))
             (if (string? err)
                 (format (current-error-port) "~aError: job ~a: ~a~a\n" red final-status err reset)
                 (format (current-error-port) "~aError: job ~a~a\n" red final-status reset)))
           (exit 1))
          ((> failures 0)
           (format (current-error-port) "~aError: ~a artifact(s) not saved~a\n" red failures reset)
           (exit 1)))))))

(define (execute-main args)
  "Execute entry: strip -a/--artifacts, -o/--output DIR (-o implies -a),
   -f/--file FILE, and -F/--file-path FILE, then run -s LANG 'CODE' inline or a source file."
  (let loop ((in args) (out '()) (want #f) (out-dir #f) (input-files '()))
    (cond
      ((null? in)
       (let ((rest (reverse out))
             (files (reverse input-files)))
         (cond
           ((and (pair? rest) (member (car rest) '("-s" "--shell")) (> (length rest) 2))
            (execute-code (get-api-key) (cadr rest) (caddr rest) want out-dir files))
           ((pair? rest)
            (execute-cmd (car rest) want out-dir files))
           (else
            (display "Error: Source file required\n" (current-error-port))
            (exit 2)))))
      ;; -s LANG CODE: take both values verbatim so CODE is never parsed as a flag
      ((and (member (car in) '("-s" "--shell")) (pair? (cdr in)) (pair? (cddr in)))
       (loop (cdddr in) (cons (caddr in) (cons (cadr in) (cons (car in) out))) want out-dir input-files))
      ((member (car in) '("-a" "--artifacts"))
       (loop (cdr in) out #t out-dir input-files))
      ((member (car in) '("-o" "--output"))
       (when (or (null? (cdr in)) (= (string-length (cadr in)) 0))
         (format (current-error-port) "Error: ~a requires a directory\n" (car in))
         (exit 2))
       (loop (cddr in) out #t (cadr in) input-files))
      ((string-prefix? "--output=" (car in))
       (let ((d (substring (car in) 9)))
         (when (= (string-length d) 0)
           (display "Error: --output requires a directory\n" (current-error-port))
           (exit 2))
         (loop (cdr in) out #t d input-files)))
      ((member (car in) '("-f" "--file"))
       (when (or (null? (cdr in)) (= (string-length (cadr in)) 0))
         (format (current-error-port) "Error: ~a requires a value\n" (car in))
         (exit 2))
       (let ((f (cadr in)))
         (unless (file-exists? f)
           (format (current-error-port) "Error: File not found: ~a\n" f)
           (exit 1))
         (loop (cddr in) out want out-dir (cons (cons f #f) input-files))))
      ((member (car in) '("-F" "--file-path"))
       (when (or (null? (cdr in)) (= (string-length (cadr in)) 0))
         (format (current-error-port) "Error: ~a requires a value\n" (car in))
         (exit 2))
       (let ((f (cadr in)))
         (unless (file-exists? f)
           (format (current-error-port) "Error: File not found: ~a\n" f)
           (exit 1))
         (loop (cddr in) out want out-dir (cons (cons f #t) input-files))))
      (else (loop (cdr in) (cons (car in) out) want out-dir input-files)))))

(define (parse-vcpu-arg raw)
  "Validate a --vcpu value (integer 1..8) and return it as an exact integer, or exit 1."
  (let ((parsed (and (string? raw)
                     (> (string-length raw) 0)
                     (string-every (lambda (c) (and (char>=? c #\0) (char<=? c #\9))) raw)
                     (string->number raw))))
    (if (and (exact-integer? parsed) (>= parsed 1) (<= parsed 8))
        parsed
        (begin
          (format (current-error-port) "~aError: --vcpu must be between 1 and 8~a\n" red reset)
          (exit 1)))))

(define (session-cmd action id shell input-files . rest)
  (define vcpu (and (pair? rest) (car rest)))
  (define multiplexer (and (pair? rest) (pair? (cdr rest)) (cadr rest)))
  (let ((api-key (get-api-key)))
    (cond
      ((equal? action "list")
       (display (curl-get api-key "/sessions"))
       (newline))
      ((equal? action "kill")
       (curl-delete api-key (format #f "/sessions/~a" (validate-resource-id id)))
       (format #t "~aSession terminated: ~a~a\n" green id reset))
      ((equal? action "freeze")
       (curl-post api-key (format #f "/sessions/~a/freeze" (validate-resource-id id)) "{}")
       (format #t "~aSession frozen: ~a~a\n" green id reset))
      ((equal? action "unfreeze")
       (curl-post api-key (format #f "/sessions/~a/unfreeze" (validate-resource-id id)) "{}")
       (format #t "~aSession unfreezing: ~a~a\n" green id reset))
      (else
        (let* ((sh (or shell "bash"))
               (vcpu-json (if vcpu (format #f ",\"vcpu\":~a" vcpu) ""))
               (multiplexer-json (if (and (string? multiplexer) (> (string-length multiplexer) 0))
                                     (format #f ",\"multiplexer\":\"~a\"" (escape-json multiplexer))
                                     ""))
               (input-files-json (build-input-files-json input-files))
               (json (format #f "{\"shell\":\"~a\"~a~a~a~a~a}" (escape-json sh) input-files-json (os-json) (network-json) vcpu-json multiplexer-json))
               (response (curl-post api-key "/sessions" json))
               (session-id (or (json-extract-string response "session_id")
                               (json-extract-string response "id"))))
          (format #t "~aSession created (WebSocket required)~a\n" yellow reset)
          (when session-id
            (format #t "Session ID: ~a\n" session-id))
          (display response)
          (newline))))))

(define (service-cmd action id name ports bootstrap bootstrap-file type input-files env-vars env-file vcpu . rest)
  (define unfreeze-on-demand (and (pair? rest) (car rest)))
  (let ((api-key (get-api-key)))
    (cond
      ((equal? action "list")
       (display (curl-get api-key "/services"))
       (newline))
      ((equal? action "info")
       (display (curl-get api-key (format #f "/services/~a" (validate-resource-id id))))
       (newline))
      ((equal? action "logs")
       (display (curl-get api-key (format #f "/services/~a/logs?all=true" (validate-resource-id id))))
       (newline))
      ((equal? action "tail")
       (display (curl-get api-key (format #f "/services/~a/logs" (validate-resource-id id))))
       (newline))
      ((equal? action "sleep")
       (curl-post api-key (format #f "/services/~a/freeze" (validate-resource-id id)) "{}")
       (format #t "~aService frozen: ~a~a\n" green id reset))
      ((equal? action "wake")
       (curl-post api-key (format #f "/services/~a/unfreeze" (validate-resource-id id)) "{}")
       (format #t "~aService unfreezing: ~a~a\n" green id reset))
      ((equal? action "destroy")
       (let ((result (curl-delete-with-sudo api-key (format #f "/services/~a" (validate-resource-id id)))))
         (if (car result)
             (format #t "~aService destroyed: ~a~a\n" green id reset)
             (begin
               (format (current-error-port) "~aError destroying service~a\n" red reset)
               (exit 1)))))
      ((equal? action "redeploy")
       (when id
         (let ((parts '()))
           (when bootstrap
             (set! parts (cons (format #f "\"bootstrap\":\"~a\"" (escape-json bootstrap)) parts)))
           (when bootstrap-file
             (unless (file-exists? bootstrap-file)
               (format (current-error-port) "~aError: Bootstrap file not found: ~a~a\n" red bootstrap-file reset)
               (exit 1))
             (set! parts (cons (format #f "\"bootstrap_content\":\"~a\"" (escape-json (read-file bootstrap-file))) parts)))
           (let ((input-files-json (build-input-files-json input-files)))
             (when (> (string-length input-files-json) 1)
               (set! parts (cons (substring input-files-json 1) parts))))
           (let ((json (format #f "{~a}" (string-join (reverse parts) ","))))
             (curl-post api-key (format #f "/services/~a/redeploy" (validate-resource-id id)) json)
             (format #t "~aService redeploying: ~a~a\n" green id reset)))))
      ((equal? action "resize")
       (if (and vcpu (>= vcpu 1) (<= vcpu 8))
           (let* ((json (format #f "{\"vcpu\":~a}" vcpu))
                  (ram (* vcpu 2)))
             (curl-patch api-key (format #f "/services/~a" (validate-resource-id id)) json)
             (format #t "~aService resized to ~a vCPU, ~a GB RAM~a\n" green vcpu ram reset))
           (begin
             (format (current-error-port) "~aError: --resize requires --vcpu N (1-8)~a\n" red reset)
             (exit 1))))
      ((equal? action "set-unfreeze-on-demand")
       (if (and id (> (string-length id) 0) bootstrap (> (string-length bootstrap) 0))  ;; reusing bootstrap as the enabled value
           (let* ((enabled (cond
                             ((or (string-ci=? bootstrap "true") (string-ci=? bootstrap "1")) #t)
                             ((or (string-ci=? bootstrap "false") (string-ci=? bootstrap "0")) #f)
                             (else
                               (format (current-error-port) "~aError: --set-unfreeze-on-demand requires true or false, got: ~a~a\n" red bootstrap reset)
                               (exit 1))))
                  (enabled-str (if enabled "true" "false"))
                  (msg (if enabled "enabled" "disabled"))
                  (json (format #f "{\"unfreeze_on_demand\":~a}" enabled-str)))
             (curl-patch api-key (format #f "/services/~a" (validate-resource-id id)) json)
             (format #t "~aUnfreeze-on-demand ~a for service: ~a~a\n" green msg id reset))
           (begin
             (format (current-error-port) "~aError: --set-unfreeze-on-demand requires <service_id> <true|false>~a\n" red reset)
             (exit 1))))
      ((equal? action "set-show-freeze-page")
       (let* ((enabled (equal? bootstrap "true"))
              (enabled-str (if enabled "true" "false"))
              (json (format #f "{\"show_freeze_page\":~a}" enabled-str)))
         (curl-patch api-key (format #f "/services/~a" (validate-resource-id id)) json)
         (format #t "~aService show_freeze_page set to ~a: ~a~a\n" green enabled-str id reset)))
      ((equal? action "env-status")
       (service-env-status api-key id))
      ((equal? action "env-set")
       (let ((content (build-env-content env-vars env-file)))
         (if (> (string-length content) 0)
             (service-env-set api-key id content)
             (begin
               (format (current-error-port) "~aError: No environment variables to set~a\n" red reset)
               (exit 1)))))
      ((equal? action "env-export")
       (service-env-export api-key id))
      ((equal? action "env-delete")
       (service-env-delete api-key id))
      ((equal? action "execute")
       (when (and id bootstrap)
         (let* ((json (format #f "{\"command\":\"~a\"}" (escape-json bootstrap)))
                (response (curl-post api-key (format #f "/services/~a/execute" (validate-resource-id id)) json))
                (parsed (json-parse response))
                (job-id (json-get parsed "job_id")))
           (cond
             ;; HTTP 202: only a job_id came back, so poll our job to completion
             ((and (string? job-id) (not (json-get parsed "stdout")))
              (print-exec-result (wait-for-job api-key job-id)))
             ((or (json-get parsed "stdout") (json-get parsed "stderr") (json-get parsed "exit_code"))
              (print-exec-result parsed))
             (else
              (format (current-error-port) "~aError: unexpected service execute response: ~a~a\n" red response reset)
              (exit 1))))))
      ((equal? action "dump-bootstrap")
       (when id
         (format (current-error-port) "Fetching bootstrap script from ~a...\n" id)
         (let* ((json "{\"command\":\"cat /tmp/bootstrap.sh\"}")
                (response (curl-post api-key (format #f "/services/~a/execute" (validate-resource-id id)) json))
                (parsed (json-parse response))
                (job-id (json-get parsed "job_id"))
                (stdout-val
                 (if (and (string? job-id) (not (json-get parsed "stdout")))
                     ;; HTTP 202: only a job_id came back, so poll our job to completion
                     (let* ((job (wait-for-job api-key job-id))
                            (status (json-get job "status")))
                       (unless (equal? status "completed")
                         (format (current-error-port) "~aError: bootstrap fetch job ~a ended with status ~a~a\n"
                                 red job-id status reset)
                         (exit 1))
                       (job-result-field job "stdout"))
                     (json-extract-string response "stdout"))))
           (if (and (string? stdout-val) (> (string-length stdout-val) 0))
               (if type
                   (begin
                     (catch #t
                       (lambda () (write-private-file type stdout-val #o700))
                       (lambda (key . args)
                         (format (current-error-port) "~aError: cannot write ~a: ~a~a\n" red type key reset)
                         (exit 1)))
                     (format #t "Bootstrap saved to ~a\n" type))
                   (display stdout-val))
               (begin
                 (format (current-error-port) "~aError: Failed to fetch bootstrap (service not running or no bootstrap file)~a\n" red reset)
                 (exit 1))))))
      ((and (equal? action "create") name)
       (let* ((ports-json (if ports (format #f ",\"ports\":[~a]" (validate-ports ports)) ""))
              (bootstrap-json (if bootstrap (format #f ",\"bootstrap\":\"~a\"" (escape-json bootstrap)) ""))
              (bootstrap-content-json (if bootstrap-file
                                          (format #f ",\"bootstrap_content\":\"~a\"" (escape-json (read-file bootstrap-file)))
                                          ""))
              (type-json (if type (format #f ",\"service_type\":\"~a\"" (escape-json type)) ""))
              (vcpu-json (if vcpu (format #f ",\"vcpu\":~a" vcpu) ""))
              (unfreeze-on-demand-json (if unfreeze-on-demand ",\"unfreeze_on_demand\":true" ""))
              (input-files-json (build-input-files-json input-files))
              (json (format #f "{\"name\":\"~a\"~a~a~a~a~a~a~a~a~a~a}" (escape-json name) ports-json bootstrap-json bootstrap-content-json type-json vcpu-json unfreeze-on-demand-json (domains-json) input-files-json (os-json) (network-json)))
              (response (curl-post api-key "/services" json))
              (service-id (or (json-extract-string response "service_id")
                              (json-extract-string response "id"))))
         (format #t "~aService created~a\n" green reset)
         (when service-id
           (format #t "Service ID: ~a\n" service-id))
         (display response)
         (newline)
         ;; Auto-set vault if env vars were provided
         (let ((env-content (build-env-content env-vars env-file)))
           (when (and service-id (> (string-length env-content) 0))
             (format #t "~aSetting vault for service...~a\n" yellow reset)
             (service-env-set api-key service-id env-content)))))
      (else
        (display "Error: --name required to create service, or use env subcommand\n" (current-error-port))
        (exit 1)))))

;; Image access management functions
(define (image-grant-access id trusted-key)
  (let* ((api-key (get-api-key))
         (json (format #f "{\"api_key\":\"~a\"}" (escape-json trusted-key))))
    (curl-post api-key (format #f "/images/~a/grant" (validate-resource-id id)) json)
    (format #t "~aImage ~a access granted to ~a~a\n" green id trusted-key reset)))

(define (image-revoke-access id trusted-key)
  (let* ((api-key (get-api-key))
         (json (format #f "{\"api_key\":\"~a\"}" (escape-json trusted-key))))
    (curl-post api-key (format #f "/images/~a/revoke" (validate-resource-id id)) json)
    (format #t "~aImage ~a access revoked from ~a~a\n" green id trusted-key reset)))

(define (image-list-trusted id)
  (let* ((api-key (get-api-key))
         (response (curl-get api-key (format #f "/images/~a/trusted" (validate-resource-id id))))
         (raw (if (string-contains response "\"trusted_keys\"")
                  (json-extract-array response "trusted_keys")
                  (json-extract-array response "trusted")))
         ;; Elements may be strings or objects; for objects keep only api_key.
         (keys (filter (lambda (s) (> (string-length s) 0))
                       (map (lambda (item)
                              (let ((s (string-trim-both (list->string (filter (lambda (c) (not (memv c '(#\{ #\})))) (string->list item))))))
                                (cond
                                  ((string-prefix? "api_key:" s)
                                   (string-trim-both (substring s 8)))
                                  ((string-index s #\:) "")
                                  (else s))))
                            raw))))
    (if (null? keys)
        (display "No trusted API keys.\n")
        (for-each (lambda (k) (display k) (newline)) keys))))

(define (image-transfer id to-key)
  (let* ((api-key (get-api-key))
         (json (format #f "{\"to_api_key\":\"~a\"}" (escape-json to-key)))
         (result (curl-post-with-sudo api-key (format #f "/images/~a/transfer" (validate-resource-id id)) json)))
    (if (car result)
        (format #t "~aImage ~a transferred to ~a~a\n" green id to-key reset)
        (begin
          (format (current-error-port) "~aError transferring image~a\n" red reset)
          (exit 1)))))

(define (image-list-path filter-type)
  "Return our GET path for listing images: /images, or /images/{owned,shared,public}.
Any other filter is rejected with an error."
  (cond
    ((not filter-type) "/images")
    ((member filter-type '("owned" "shared" "public"))
     (string-append "/images/" filter-type))
    (else
     (format (current-error-port) "~aError: Invalid image filter: ~s (expected owned, shared, or public)~a\n" red filter-type reset)
     (exit 1))))

;; Snapshot functions
(define (snapshot-list)
  (let ((api-key (get-api-key)))
    (display (curl-get api-key "/snapshots"))
    (newline)))

(define (snapshot-info id)
  (let ((api-key (get-api-key)))
    (display (curl-get api-key (format #f "/snapshots/~a" (validate-resource-id id))))
    (newline)))

(define (snapshot-session session-id name hot)
  (let* ((api-key (get-api-key))
         (sid (validate-resource-id session-id))
         (parts (append (if name (list (format #f "\"name\":\"~a\"" (escape-json name))) (list))
                        (if hot (list "\"hot\":true") (list))))
         (json (string-append "{" (string-join parts ",") "}"))
         (resp (curl-post api-key (format #f "/sessions/~a/snapshot" sid) json)))
    (format #t "~aSnapshot created~a\n" green reset)
    (display resp)
    (newline)))

(define (snapshot-service-create service-id name hot)
  (let* ((api-key (get-api-key))
         (sid (validate-resource-id service-id))
         (parts (append (if name (list (format #f "\"name\":\"~a\"" (escape-json name))) (list))
                        (if hot (list "\"hot\":true") (list))))
         (json (string-append "{" (string-join parts ",") "}"))
         (resp (curl-post api-key (format #f "/services/~a/snapshot" sid) json)))
    (format #t "~aSnapshot created~a\n" green reset)
    (display resp)
    (newline)))

(define (snapshot-restore id)
  (let ((api-key (get-api-key)))
    (curl-post api-key (format #f "/snapshots/~a/restore" (validate-resource-id id)) "{}")
    (format #t "~aSnapshot restored: ~a~a\n" green id reset)))

(define (snapshot-delete id)
  (let* ((api-key (get-api-key))
         (result (curl-delete-with-sudo api-key (format #f "/snapshots/~a" (validate-resource-id id)))))
    (if (car result)
        (format #t "~aSnapshot deleted: ~a~a\n" green id reset)
        (begin
          (format (current-error-port) "~aError deleting snapshot~a\n" red reset)
          (exit 1)))))

(define (snapshot-lock id)
  (let ((api-key (get-api-key)))
    (curl-post api-key (format #f "/snapshots/~a/lock" (validate-resource-id id)) "{}")
    (format #t "~aSnapshot locked: ~a~a\n" green id reset)))

(define (snapshot-unlock id)
  (let* ((api-key (get-api-key))
         (result (curl-post-with-sudo api-key (format #f "/snapshots/~a/unlock" (validate-resource-id id)) "{}")))
    (if (car result)
        (format #t "~aSnapshot unlocked: ~a~a\n" green id reset)
        (begin
          (format (current-error-port) "~aError unlocking snapshot~a\n" red reset)
          (exit 1)))))

(define (snapshot-clone id clone-type name ports shell)
  (let* ((api-key (get-api-key))
         (type-json (format #f "\"type\":\"~a\"" (escape-json (or clone-type "session"))))
         (name-json (if name (format #f ",\"name\":\"~a\"" (escape-json name)) ""))
         (ports-json (if ports (format #f ",\"ports\":[~a]" (validate-ports ports)) ""))
         (shell-json (if shell (format #f ",\"shell\":\"~a\"" (escape-json shell)) ""))
         (json (format #f "{~a~a~a~a}" type-json name-json ports-json shell-json))
         (response (curl-post api-key (format #f "/snapshots/~a/clone" (validate-resource-id id)) json)))
    (format #t "~aSnapshot cloned~a\n" green reset)
    (display response)
    (newline)))

(define* (snapshot-cmd action id name ports shell hot #:optional clone-type)
  (cond
    ((equal? action "list") (snapshot-list))
    ((equal? action "info") (snapshot-info id))
    ((equal? action "session") (snapshot-session id name hot))
    ((equal? action "service") (snapshot-service-create id name hot))
    ((equal? action "restore") (snapshot-restore id))
    ((equal? action "delete") (snapshot-delete id))
    ((equal? action "lock") (snapshot-lock id))
    ((equal? action "unlock") (snapshot-unlock id))
    ((equal? action "clone") (snapshot-clone id (or clone-type "session") name ports shell))
    (else
      (display "Error: Unknown snapshot action\n" (current-error-port))
      (exit 1))))

;; Session additional functions
(define (session-info id)
  (let ((api-key (get-api-key)))
    (display (curl-get api-key (format #f "/sessions/~a" (validate-resource-id id))))
    (newline)))

(define (session-boost id vcpu)
  (unless (and (exact-integer? vcpu) (positive? vcpu))
    (format (current-error-port) "~aError: invalid vcpu '~a' (expected a positive integer)~a\n" red vcpu reset)
    (exit 1))
  (let* ((api-key (get-api-key))
         (json (format #f "{\"vcpu\":~a}" vcpu)))
    (curl-post api-key (format #f "/sessions/~a/boost" (validate-resource-id id)) json)
    (format #t "~aSession boosted to ~a vCPU~a\n" green vcpu reset)))

(define (session-unboost id)
  (let ((api-key (get-api-key)))
    (curl-post api-key (format #f "/sessions/~a/unboost" (validate-resource-id id)) "{}")
    (format #t "~aSession unboosted to 1 vCPU~a\n" green reset)))

(define (session-execute id command)
  (let* ((api-key (get-api-key))
         (json (format #f "{\"language\":\"bash\",\"code\":\"~a\"}" (escape-json command)))
         (response (curl-post api-key (format #f "/sessions/~a/execute" (validate-resource-id id)) json))
         (parsed (json-parse response))
         (job-id (json-get parsed "job_id"))
         (status (json-get parsed "status")))
    (cond
      ;; HTTP 202: only a job_id came back, so poll our job to completion
      ((and (string? job-id)
            (> (string-length job-id) 0)
            (not (and (string? status) (member status job-terminal-statuses)))
            (or (not (json-get parsed "stdout"))
                (and (string? status) (member status '("pending" "running" "queued")))))
       (print-exec-result (wait-for-job api-key job-id)))
      ((or (json-get parsed "stdout") (json-get parsed "stderr") (json-get parsed "exit_code")
           (json-get parsed "status") (json-get parsed "result"))
       (print-exec-result parsed))
      (else
       (format (current-error-port) "~aError: unexpected session execute response: ~a~a\n" red response reset)
       (exit 1)))))

;; Service additional functions
(define (service-lock id)
  (let ((api-key (get-api-key)))
    (curl-post api-key (format #f "/services/~a/lock" (validate-resource-id id)) "{}")
    (format #t "~aService locked: ~a~a\n" green id reset)))

(define (service-unlock id)
  (let* ((api-key (get-api-key))
         (result (curl-post-with-sudo api-key (format #f "/services/~a/unlock" (validate-resource-id id)) "{}")))
    (if (car result)
        (format #t "~aService unlocked: ~a~a\n" green id reset)
        (begin
          (format (current-error-port) "~aError unlocking service~a\n" red reset)
          (exit 1)))))

(define (service-redeploy id bootstrap)
  (let* ((api-key (get-api-key))
         (json (if bootstrap
                   (format #f "{\"bootstrap\":\"~a\"}" (escape-json bootstrap))
                   "{}")))
    (curl-post api-key (format #f "/services/~a/redeploy" (validate-resource-id id)) json)
    (format #t "~aService redeploying: ~a~a\n" green id reset)))

;; PaaS logs: GET {portal}/logs/{source}[/stream], HMAC over the path only.
;; Partner keys with log access; anything else answers 401/403.
(define (url-encode str)
  (apply string-append
         (map (lambda (b)
                (let ((c (integer->char b)))
                  (if (and (< b 128) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_ #\. #\~))))
                      (string c)
                      (string-upcase (format #f "%~2,'0x" b)))))
              (bytevector->u8-list (string->utf8 str)))))

(define (logs-query base params)
  ;; params: list of (key . value); empty/#f values are skipped
  (let loop ((ps params) (url base) (sep "?"))
    (cond ((null? ps) url)
          ((and (cdar ps) (> (string-length (cdar ps)) 0))
           (loop (cdr ps) (string-append url sep (caar ps) "=" (url-encode (cdar ps))) "&"))
          (else (loop (cdr ps) url sep)))))

;; Minimal JSON reader: objects -> (obj (key . val) ...), arrays -> vector,
;; strings, numbers, #t/#f/'null.
(define (json-parse str)
  (define pos 0)
  (define len (string-length str))
  (define (peek) (if (< pos len) (string-ref str pos) #\nul))
  (define (skip-ws) (let loop () (when (and (< pos len) (char-whitespace? (peek))) (set! pos (+ pos 1)) (loop))))
  (define (parse-string)
    (set! pos (+ pos 1))
    (let loop ((acc '()))
      (let ((c (peek)))
        (set! pos (+ pos 1))
        (cond ((>= (- pos 1) len) (list->string (reverse acc)))
              ((char=? c #\") (list->string (reverse acc)))
              ((char=? c #\\)
               (let ((e (peek)))
                 (set! pos (+ pos 1))
                 (case e
                   ((#\n) (loop (cons #\newline acc)))
                   ((#\t) (loop (cons #\tab acc)))
                   ((#\r) (loop (cons #\return acc)))
                   ((#\b) (loop (cons #\backspace acc)))
                   ((#\f) (loop (cons #\page acc)))
                   ((#\u) (let ((n (string->number (substring str pos (min len (+ pos 4))) 16)))
                            (set! pos (+ pos 4))
                            (loop (cons (integer->char (or n 63)) acc))))
                   (else (loop (cons e acc))))))
              (else (loop (cons c acc)))))))
  (define (parse-value)
    (skip-ws)
    (let ((c (peek)))
      (cond
        ((char=? c #\{)
         (set! pos (+ pos 1))
         (let loop ((acc '()))
           (skip-ws)
           (cond ((char=? (peek) #\}) (set! pos (+ pos 1)) (cons 'obj (reverse acc)))
                 ((char=? (peek) #\,) (set! pos (+ pos 1)) (loop acc))
                 ((char=? (peek) #\")
                  (let ((k (parse-string)))
                    (skip-ws) (set! pos (+ pos 1)) ; colon
                    (loop (cons (cons k (parse-value)) acc))))
                 (else (set! pos len) (cons 'obj (reverse acc))))))
        ((char=? c #\[)
         (set! pos (+ pos 1))
         (let loop ((acc '()))
           (skip-ws)
           (cond ((char=? (peek) #\]) (set! pos (+ pos 1)) (list->vector (reverse acc)))
                 ((char=? (peek) #\,) (set! pos (+ pos 1)) (loop acc))
                 ((>= pos len) (list->vector (reverse acc)))
                 (else (loop (cons (parse-value) acc))))))
        ((char=? c #\") (parse-string))
        (else
         (let loop ((end pos))
           (if (and (< end len) (not (memv (string-ref str end) '(#\, #\} #\] #\space #\newline #\return #\tab))))
               (loop (+ end 1))
               (let ((tok (substring str pos end)))
                 (set! pos end)
                 (cond ((string=? tok "true") #t) ((string=? tok "false") #f)
                       ((string=? tok "null") 'null) (else (or (string->number tok) tok))))))))))
  (catch #t (lambda () (parse-value)) (lambda args #f)))

(define (json-get obj key)
  (and (pair? obj) (eq? (car obj) 'obj)
       (let ((p (assoc key (cdr obj)))) (and p (cdr p)))))

;; Service execute: our API may answer HTTP 202 with only a job_id instead of
;; output. We poll GET /jobs/:id until our job reaches a terminal status.
(define job-terminal-statuses '("completed" "failed" "timeout" "cancelled"))
(define job-poll-max-seconds 600)
(define job-poll-max-bad-responses 10)

(define (job-result-field obj key)
  "KEY from OBJ, falling back to a nested \"result\" object."
  (or (json-get obj key)
      (json-get (json-get obj "result") key)))

(define* (execute-async language code #:key api-key want-artifacts network vcpu)
  "Submit CODE asynchronously via POST /execute/async and return the parsed response."
  (let* ((key (or api-key (get-api-key)))
         (net-json (if network
                       (format #f ",\"network_mode\":\"~a\"" (escape-json network))
                       (network-json)))
         (vcpu-json (if vcpu (format #f ",\"vcpu\":~a" (parse-vcpu-arg (format #f "~a" vcpu))) ""))
         (artifacts-json (if want-artifacts ",\"return_artifact\":true" ""))
         (json (format #f "{\"language\":\"~a\",\"code\":\"~a\"~a~a~a~a}"
                       (escape-json language) (escape-json code)
                       artifacts-json (os-json) net-json vcpu-json))
         (response (curl-post key "/execute/async" json)))
    (or (json-parse response) response)))

(define* (get-job job-id #:optional api-key)
  "Fetch async job status/result via GET /jobs/JOB-ID."
  (let* ((key (or api-key (get-api-key)))
         (path (format #f "/jobs/~a" (validate-resource-id job-id)))
         (response (curl-get key path)))
    (or (json-parse response) response)))

(define* (cancel-job job-id #:optional api-key)
  "Cancel an async job via DELETE /jobs/JOB-ID."
  (let* ((key (or api-key (get-api-key)))
         (path (format #f "/jobs/~a" (validate-resource-id job-id)))
         (response (curl-delete key path)))
    (or (json-parse response) response)))

(define (wait-for-job api-key job-id)
  "Poll GET /jobs/JOB-ID, sleeping 1s growing to 5s, until a terminal status;
   returns our parsed job object. Exits 1 loudly once our wait cap or our
   consecutive bad-response limit is exceeded -- never fakes success."
  (let ((path (format #f "/jobs/~a" (validate-resource-id job-id))))
    (let loop ((delay 1) (waited 0) (bad 0) (last-status "unknown"))
      (let* ((pause delay)
             (outcome
              ;; outcome: (job . pause) where job is #f on a bad response
              (catch 'unsandbox-api-error
                (lambda ()
                  (let* ((response (curl-get api-key path))
                         (parsed (json-parse response))
                         (status (json-get parsed "status")))
                    (if (string? status)
                        (cons parsed pause)
                        (begin
                          (format (current-error-port) "~aWarning: unexpected job response (~a/~a): ~a~a\n"
                                  yellow (+ bad 1) job-poll-max-bad-responses response reset)
                          (cons #f pause)))))
                (lambda (key status msg url retry)
                  ;; 429 / 0 / 5xx gateway errors are transient: back off and retry;
                  ;; anything else is fatal
                  (if (memv status '(0 429 500 502 503 504))
                      (cons #f (if (and (real? retry) (> retry pause))
                                   (min 60 (inexact->exact (ceiling retry)))
                                   pause))
                      (throw key status msg url retry)))))
             (job (car outcome))
             (pause (cdr outcome))
             (status (and job (json-get job "status")))
             (bad (if job 0 (+ bad 1)))
             (last-status (or status last-status)))
        (cond
          ((and status (member status job-terminal-statuses))
           job)
          ((>= bad job-poll-max-bad-responses)
           (format (current-error-port) "~aError: polling job ~a failed after ~a consecutive bad responses~a\n"
                   red job-id bad reset)
           (exit 1))
          ((>= waited job-poll-max-seconds)
           (format (current-error-port) "~aError: job ~a did not finish within ~a seconds (last status: ~a)~a\n"
                   red job-id job-poll-max-seconds last-status reset)
           (exit 1))
          (else
           (sleep pause)
           (loop (min 5 (+ delay 1)) (+ waited pause) bad last-status)))))))

(define (print-exec-result obj)
  "Print stdout (blue) and stderr from an execute or job result, then exit
   non-zero when our command failed: its exit_code if non-zero, else 1 for a
   failed/timeout/cancelled job status."
  (let* ((stdout (job-result-field obj "stdout"))
         (stderr (job-result-field obj "stderr"))
         (raw-code (job-result-field obj "exit_code"))
         (code (cond ((integer? raw-code) (inexact->exact raw-code))
                     ((string? raw-code) (string->number raw-code))
                     (else #f)))
         (status (json-get obj "status")))
    (when (and (string? stdout) (> (string-length stdout) 0))
      (display (format #f "~a~a~a" blue stdout reset)))
    (when (and (string? stderr) (> (string-length stderr) 0))
      (display (format #f "~a~a~a" red stderr reset) (current-error-port)))
    (force-output (current-output-port))
    (force-output (current-error-port))
    (cond
      ((and (integer? code) (not (= code 0)))
       (exit (if (and (> code 0) (< code 256)) (inexact->exact code) 1)))
      ((and (string? status) (member status '("failed" "timeout" "cancelled")))
       (let ((err (json-get obj "error")))
         (if (string? err)
             (format (current-error-port) "~aError: job ~a: ~a~a\n" red status err reset)
             (format (current-error-port) "~aError: job ~a~a\n" red status reset)))
       (exit 1)))))

(define (custom-cursor-file rest)
  ;; Our optional --cursor-file argument when it is a non-empty string, else #f
  (let ((cf (and (pair? rest) (car rest))))
    (and (string? cf) (> (string-length cf) 0) cf)))

(define (log-cursor-path . rest)
  ;; A non-empty --cursor-file PATH as-is (HOME never consulted), else
  ;; ~/.unsandbox/paas_log_cursor, or #f when HOME is unset/empty
  ;; (never "/.unsandbox/paas_log_cursor" nor "./.unsandbox/...").
  (or (custom-cursor-file rest)
      (let ((h (getenv "HOME")))
        (and h (> (string-length h) 0)
             (string-append h "/.unsandbox/paas_log_cursor")))))

(define (read-log-cursor . rest)
  ;; seconds since our last successful fetch as "Ns" (min 5), or #f
  (catch #t
    (lambda ()
      (let* ((path (apply log-cursor-path rest))
             (line (and path (regular-file-no-symlink? path)
                        (call-with-input-file path read-line)))
             (ts (and (string? line) (string->number (string-trim-both line)))))
        (and ts (> ts 0) (format #f "~as" (max 5 (- (current-time) ts))))))
    (lambda args #f)))

(define (write-log-cursor . rest)
  ;; Atomic 0600 symlink-refusing write. Only our default ~/.unsandbox is
  ;; created & tightened to 0700; a custom --cursor-file's parent is untouched.
  (catch #t
    (lambda ()
      (let ((custom (custom-cursor-file rest))
            (path (apply log-cursor-path rest)))
        (when path
          (unless custom
            (ensure-private-dir (dirname path)))
          (write-private-file path (format #f "~a\n" (current-time))))))
    (lambda args #f)))

(define (logs-curl-args cfg url stream?)
  ;; argv for curl (no shell); auth headers live in the 0600 -K config file CFG
  (append (list "curl" "-s" "-A" "un-cli/2.0" "--connect-timeout" "30")
          (if stream? (list "-N" "--http1.1" "-H" "Accept: text/event-stream") (list "--max-time" "120"))
          (list "-w" "\n__UN_HTTP__%{http_code}\n")
          (list "-K" cfg)
          (list url)))

(define (logs-print-line source line)
  (if (and (string? source) (> (string-length source) 0))
      (format #t "~12a ~a\n" source line)
      (format #t "~a\n" line))
  (force-output (current-output-port)))

(define (logs-error-text body)
  (let* ((j (json-parse body)) (e (json-get j "error")))
    (if (string? e) (string-append " — " e) "")))

(define (paas-logs-fetch public-key secret-key source lines since grep-pattern level json-output . rest)
  "Batch fetch; prints lines (or raw JSON). Returns 0 or 1."
  (let* ((path (string-append "/logs/" source))
         (url (logs-query (string-append portal-base path)
                          (list (cons "lines" (number->string lines)) (cons "since" since)
                                (cons "grep" grep-pattern) (cons "level" level))))
         (resp-hdr-file (make-private-temp-path "hdr"))
         (out+st (call-with-curl-config
                  (build-auth-headers public-key secret-key "GET" path "")
                  (lambda (cfg)
                    (let* ((port (apply open-pipe* OPEN_READ
                                        (append (logs-curl-args cfg url #f)
                                                (list "-D" resp-hdr-file))))
                           (out (read-file-port port)))
                      (cons out (close-pipe port))))))
         (out (car out+st))
         (st (cdr out+st))
         (retry (take-resp-retry-after resp-hdr-file))
         (mark (string-contains out "\n__UN_HTTP__"))
         (body (if mark (substring out 0 mark) out))
         (code (if mark (or (string->number (string-trim-both (substring out (+ mark 12)))) 0) 0)))
    (check-api-http-error code retry body)
    (cond
      ((= code 0)
       (format (current-error-port) "Error: Network error fetching logs (curl exit ~a)\n" (status:exit-val st)) 1)
      ((not (= code 200))
       (format (current-error-port) "Error: HTTP ~a~a\n" code (logs-error-text body)) 1)
      (else
       (apply write-log-cursor rest)
       (if json-output
           (begin (display body) (newline) 0)
           (let* ((j (json-parse body)) (ls (json-get j "lines")))
             (if (not (vector? ls))
                 (begin (display "Error: Invalid response format\n" (current-error-port)) 1)
                 (let ((all? (json-get j "sources")))
                   (for-each (lambda (e)
                               (cond ((string? e) (logs-print-line #f e))
                                     ((json-get e "line")
                                      => (lambda (l) (logs-print-line (and all? (json-get e "source")) l)))))
                             (vector->list ls))
                   0))))))))

(define (paas-logs-stream public-key secret-key source grep-pattern level)
  "Follow via SSE; reconnects with backoff, re-signing each time. Returns exit code."
  (let ((path (string-append "/logs/" source "/stream")))
    (format (current-error-port) "Streaming ~a logs... (Ctrl+C to stop)\n" source)
    (let loop ((delay 2) (last-recv 0) (reconnect? #f))
      (let* ((since (and reconnect? (> last-recv 0)
                         (format #f "~as" (max 10 (+ (- (current-time) last-recv) 5)))))
             (url (logs-query (string-append portal-base path)
                              (list (cons "grep" grep-pattern) (cons "level" level) (cons "since" since))))
             (started (current-time))
             (resp-hdr-file (make-private-temp-path "hdr"))
             (code 0)
             (seen-data? #f)
             (err-lines '()))
        ;; auth headers ride in a 0600 -K config file (deleted on exit / throw), never argv
        (call-with-curl-config
         (build-auth-headers public-key secret-key "GET" path "")
         (lambda (cfg)
           (let ((port (apply open-pipe* OPEN_READ
                              (append (logs-curl-args cfg url #t)
                                      (list "-D" resp-hdr-file)))))
             (let read-loop ()
               (let ((line (read-line port)))
                 (unless (eof-object? line)
                   (cond
                     ((string-prefix? "__UN_HTTP__" line)
                      (set! code (or (string->number (string-trim-both (substring line 11))) 0)))
                     ;; an error response (402 / 429) is a plain JSON body, no SSE data
                     ((and (not seen-data?) (< (length err-lines) 200)
                           (not (string-prefix? "data: " line)))
                      (set! err-lines (cons line err-lines)))
                     ((string-prefix? "data: " line)
                      (set! seen-data? #t)
                      (let* ((payload (substring line 6)) (j (json-parse payload)) (l (json-get j "line")))
                        (cond ((string=? payload ":keepalive") #f)
                              ((string? l) (logs-print-line (json-get j "source") l) (set! last-recv (current-time)))
                              ((json-get j "event") #f)
                              (else (logs-print-line #f payload) (set! last-recv (current-time)))))))
                   (read-loop))))
             (close-pipe port))))
        (check-api-http-error code (take-resp-retry-after resp-hdr-file)
                              (string-join (reverse err-lines) "\n"))
        (cond
          ((memv code '(401 403))
           (format (current-error-port) "Error: HTTP ~a (auth failed)\n" code) 1)
          ((or (= code 0) (= code 200) (>= code 500))
           (let ((delay (if (> (- (current-time) started) 30) 2 delay)))
             (sleep delay)
             (loop (min 30 (* delay 2)) last-recv #t)))
          (else (format (current-error-port) "Error: HTTP ~a\n" code) 1))))))

(define (paas-logs-help)
  (for-each (lambda (l) (display l (current-error-port)) (newline (current-error-port)))
            '("Usage: un.scm paas logs [options]" ""
              "Fetch or stream PaaS production logs." ""
              "Sources:"
              "  --all              All sources (default)"
              "  --api              API server logs"
              "  --portal           Portal server logs"
              "  --pool NODE        Pool node logs (e.g., cammy, ai)"
              "  --source SOURCE    Source string (api, portal, pool/cammy, all)" ""
              "Options:"
              "  --lines N, -n N    Number of lines (default: 100, max: 10000)"
              "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)"
              "  --grep PATTERN     Filter log lines by pattern"
              "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit"
              "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)"
              "  --json             Output raw JSON response"
              "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)"
              "  -p KEY             Public key"
              "  -k KEY             Secret key"
              "  -h                 Show this help" ""
              "Requires a partner API key with log access enabled.")))

(define (paas-cmd args)
  (set-port-encoding! (current-output-port) "UTF-8")
  (set-port-encoding! (current-error-port) "UTF-8")
  (cond
    ((null? args)
     (display "Usage: un.scm paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n" (current-error-port))
     (exit 1))
    ((not (equal? (car args) "logs"))
     (format (current-error-port) "Error: Unknown paas command '~a'\n" (car args))
     (exit 1))
    (else
     (let ((source "all") (lines 100) (since #f) (grep-pattern #f) (level #f)
           (follow #f) (json-output #f) (pk #f) (sk #f) (cursor-file #f))
       (let loop ((a (cdr args)))
         (unless (null? a)
           (let ((opt (car a)) (val (and (pair? (cdr a)) (cadr a))))
             (cond
               ((member opt '("-h" "--help")) (paas-logs-help) (exit 0))
               ((equal? opt "--all") (set! source "all") (loop (cdr a)))
               ((equal? opt "--api") (set! source "api") (loop (cdr a)))
               ((equal? opt "--portal") (set! source "portal") (loop (cdr a)))
               ((member opt '("--follow" "-f")) (set! follow #t) (loop (cdr a)))
               ((equal? opt "--json") (set! json-output #t) (loop (cdr a)))
               ((string-prefix? "--cursor-file=" opt)
                (let ((v (substring opt (string-length "--cursor-file="))))
                  (set! cursor-file (and (> (string-length v) 0) v)))
                (loop (cdr a)))
               ((not val) (loop (cdr a)))
               ((equal? opt "--pool") (set! source (string-append "pool/" val)) (loop (cddr a)))
               ((equal? opt "--source") (set! source val) (loop (cddr a)))
               ((member opt '("--lines" "-n"))
                (set! lines (max 1 (min 10000 (let ((n (string->number val))) (if (integer? n) n 1)))))
                (loop (cddr a)))
               ((equal? opt "--since") (set! since val) (loop (cddr a)))
               ((equal? opt "--cursor-file")
                (set! cursor-file (and (> (string-length val) 0) val))
                (loop (cddr a)))
               ((equal? opt "--grep") (set! grep-pattern val) (loop (cddr a)))
               ((member opt '("--level" "-l")) (set! level val) (loop (cddr a)))
               ((equal? opt "-p") (set! pk val) (loop (cddr a)))
               ((equal? opt "-k") (set! sk val) (loop (cddr a)))
               (else (loop (cdr a)))))))
       (let* ((keys (if (and pk sk) (list pk sk) (get-api-keys)))
              (public-key (car keys)) (secret-key (cadr keys)))
         (exit (if follow
                   (paas-logs-stream public-key secret-key source grep-pattern level)
                   (paas-logs-fetch public-key secret-key source lines
                                    (or since (read-log-cursor cursor-file) "5m")
                                    grep-pattern level json-output cursor-file))))))))

;; Library form kept for callers: prints the raw JSON response.
(define* (logs-fetch source lines since grep-pattern #:optional level)
  (let ((keys (get-api-keys)))
    (paas-logs-fetch (car keys) (cadr keys) (or source "all") (or lines 100)
                     (or since "5m") grep-pattern level #t)))

;; Utility functions
(define (health-check)
  (let* ((cmd (string-append "curl -s --max-time 120 " (sh-quote (string-append api-base "/health"))))
         (port (open-input-pipe cmd))
         (result (let loop ((chars '()))
                   (let ((char (read-char port)))
                     (if (eof-object? char)
                         (list->string (reverse chars))
                         (loop (cons char chars)))))))
    (close-pipe port)
    (display result)
    (newline)
    (string-contains result "ok")))

(define (sdk-version)
  "4.4.0")

(define (image-cmd action id source-type visibility-mode name ports . rest)
  ;; Optional trailing args: description (publish/clone), list filter (owned/shared/public)
  (define description (and (pair? rest) (car rest)))
  (define list-filter (and (pair? rest) (pair? (cdr rest)) (cadr rest)))
  (let ((api-key (get-api-key)))
    (cond
      ((equal? action "list")
       (let* ((response (curl-get api-key (image-list-path list-filter)))
              (images (json-extract-array response "images")))
         (if (null? images)
             (display "No images found\n")
             (begin
               (format #t "~a~a ~a ~a ~a~a\n" blue "ID" "Name" "Visibility" "Created" reset)
               (display response)
               (newline)))))
      ((equal? action "info")
       (display (curl-get api-key (format #f "/images/~a" (validate-resource-id id))))
       (newline))
      ((equal? action "delete")
       (let ((result (curl-delete-with-sudo api-key (format #f "/images/~a" (validate-resource-id id)))))
         (if (car result)
             (format #t "~aImage deleted successfully~a\n" green reset)
             (begin
               (format (current-error-port) "~aError deleting image~a\n" red reset)
               (exit 1)))))
      ((equal? action "lock")
       (curl-post api-key (format #f "/images/~a/lock" (validate-resource-id id)) "{}")
       (format #t "~aImage locked successfully~a\n" green reset))
      ((equal? action "unlock")
       (let ((result (curl-post-with-sudo api-key (format #f "/images/~a/unlock" (validate-resource-id id)) "{}")))
         (if (car result)
             (format #t "~aImage unlocked successfully~a\n" green reset)
             (begin
               (format (current-error-port) "~aError unlocking image~a\n" red reset)
               (exit 1)))))
      ((equal? action "publish")
       (if (not source-type)
           (begin
             (format (current-error-port) "~aError: --source-type required for --publish (service or snapshot)~a\n" red reset)
             (exit 1))
           (let* ((name-json (if name (format #f ",\"name\":\"~a\"" (escape-json name)) ""))
                  (desc-json (if description (format #f ",\"description\":\"~a\"" (escape-json description)) ""))
                  (json (format #f "{\"source_type\":\"~a\",\"source_id\":\"~a\"~a~a}" (escape-json source-type) (escape-json id) name-json desc-json))
                  (response (curl-post api-key "/images" json))
                  (job-id (or (json-extract-string response "job_id")
                              (json-extract-string response "id"))))
             (format #t "~aImage published successfully~a\n" green reset)
             (format #t "Job ID: ~a\n" (or job-id "N/A")))))
      ((equal? action "visibility")
       (if (not visibility-mode)
           (begin
             (format (current-error-port) "~aError: visibility mode required (private, unlisted, or public)~a\n" red reset)
             (exit 1))
           (let ((json (format #f "{\"visibility\":\"~a\"}" (escape-json visibility-mode))))
             (curl-post api-key (format #f "/images/~a/visibility" (validate-resource-id id)) json)
             (format #t "~aImage visibility set to ~a~a\n" green visibility-mode reset))))
      ((equal? action "spawn")
       (let* ((name-json (if name (format #f "\"name\":\"~a\"" (escape-json name)) ""))
              (ports-json (if ports (format #f "~a\"ports\":[~a]" (if name "," "") (validate-ports ports)) ""))
              (json (format #f "{~a~a}" name-json ports-json))
              (response (curl-post api-key (format #f "/images/~a/spawn" (validate-resource-id id)) json))
              (service-id (or (json-extract-string response "service_id")
                              (json-extract-string response "id"))))
         (format #t "~aService spawned from image~a\n" green reset)
         (format #t "Service ID: ~a\n" (or service-id "N/A"))))
      ((equal? action "clone")
       (let* ((name-json (if name (format #f "\"name\":\"~a\"" (escape-json name)) ""))
              (desc-json (if description (format #f "~a\"description\":\"~a\"" (if name "," "") (escape-json description)) ""))
              (json (format #f "{~a~a}" name-json desc-json))
              (response (curl-post api-key (format #f "/images/~a/clone" (validate-resource-id id)) json))
              (image-id (json-extract-string response "id")))
         (format #t "~aImage cloned successfully~a\n" green reset)
         (format #t "Image ID: ~a\n" (or image-id "N/A"))))
      (else
        (display "Error: Specify --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY\n" (current-error-port))
        (exit 1)))))

(define (parse-input-files args)
  "Parse -f/--file and -F/--file-path flags from args and return list of (filepath . preserve-path) pairs"
  (let loop ((args args) (files '()))
    (if (null? args)
        (reverse files)
        (let ((opt (car args)))
          (cond
            ((or (equal? opt "-f") (equal? opt "--file"))
             (when (null? (cdr args))
               (format (current-error-port) "~aError: ~a requires a value~a\n" red opt reset)
               (exit 1))
             (let ((file (cadr args)))
               (if (file-exists? file)
                   (loop (cddr args) (cons (cons file #f) files))
                   (begin
                     (format (current-error-port) "Error: File not found: ~a\n" file)
                     (exit 1)))))
            ((or (equal? opt "-F") (equal? opt "--file-path"))
             (when (null? (cdr args))
               (format (current-error-port) "~aError: ~a requires a value~a\n" red opt reset)
               (exit 1))
             (let ((file (cadr args)))
               (if (file-exists? file)
                   (loop (cddr args) (cons (cons file #t) files))
                   (begin
                     (format (current-error-port) "Error: File not found: ~a\n" file)
                     (exit 1)))))
            (else
             (loop (cdr args) files)))))))

;; ============================================================================
;; un key --rotate [--otp CODE]: rotate this key's secret (sudo OTP).
;; See CLI_SPEC.md "un key --rotate". curl runs without a shell; headers travel
;; in a 0600 temp file so the OTP never appears on a command line.
;; ============================================================================

(define (json-string-field json key)
  "Extract a string field from JSON without a subprocess (keeps secrets off argv)."
  (let* ((parsed (and (string? json) (json-parse json)))
         (val (json-get parsed key)))
    (and (string? val) val)))

(define (sha256-hex-prefix text n)
  "First N hex chars of sha256(TEXT). Only ever called with a public key."
  (let* ((port (open-pipe* OPEN_READ "sh" "-c" "printf '%s' \"$1\" | sha256sum" "sh" text))
         (line (read-line port)))
    (close-pipe port)
    (substring line 0 n)))

(define (credentials-csv-path)
  "accounts.csv our credentials came from, or #f (env vars). Mirrors get-api-keys tiers."
  (let ((home (home-dir)))
    (define (first-csv idx)
      (let ((home-csv (string-append home "/.unsandbox/accounts.csv")))
        (cond
          ((load-accounts-csv home-csv idx) home-csv)
          ((load-accounts-csv "./accounts.csv" idx) "./accounts.csv")
          (else #f))))
    (cond
      ((not (eq? *account-index* #f)) (first-csv *account-index*))
      ((and (getenv "UNSANDBOX_PUBLIC_KEY") (getenv "UNSANDBOX_SECRET_KEY")) #f)
      ((getenv "UNSANDBOX_API_KEY") #f)
      (else
       (let* ((acc-env (getenv "UNSANDBOX_ACCOUNT"))
              (row-idx (or (parse-nonneg-account acc-env) 0)))
         (first-csv row-idx))))))

(define* (write-private-file path content #:optional (mode #o600))
  "Atomic private write: refuse symlinks (dangling ones too), create a random
   O_CREAT|O_EXCL 0600 temp in PATH's directory (mkstemp!) BEFORE writing
   CONTENT, flush/close, then rename over PATH. Our temp is removed on error.
   Optional MODE (e.g. #o700 for an executable bootstrap) is set on our temp
   before our rename."
  (when (false-if-exception (eq? (stat:type (lstat path)) 'symlink))
    (error "Refusing to follow symlink:" path))
  (let* ((port (mkstemp! (string-copy (string-append (dirname path) "/." (basename path) ".XXXXXX"))))
         (tmp (port-filename port)))
    (catch #t
      (lambda ()
        (chmod tmp #o600)
        (display content port)
        (force-output port)
        (close-port port)
        (chmod tmp mode)
        (rename-file tmp path))
      (lambda (key . args)
        (false-if-exception (close-port port))
        (false-if-exception (delete-file tmp))
        (apply throw key args)))))

(define (rewrite-accounts-csv path public-key new-secret)
  "Replace the secret on the line whose first field is PUBLIC-KEY; keep every other
   line, field, comment and the order. Refuses symlinks; random O_EXCL 0600 temp
   in the same dir + rename (write-private-file)."
  (let* ((lines (string-split (read-file-raw path) #\newline))
         (changed #f)
         (new-lines
          (map (lambda (line)
                 (let ((trimmed (string-trim-both line)))
                   (if (or changed
                           (= (string-length trimmed) 0)
                           (char=? (string-ref trimmed 0) #\#))
                       line
                       (let ((fields (string-split line #\,)))
                         (if (and (>= (length fields) 2)
                                  (string=? (string-trim-both (car fields)) public-key))
                             (begin
                               (set! changed #t)
                               (string-join (cons (car fields) (cons new-secret (cddr fields))) ","))
                             line)))))
               lines)))
    (and changed
         (begin
           (write-private-file path (string-join new-lines "\n"))
           #t))))

(define (read-file-raw path)
  "Whole file as one string, byte-for-byte line structure preserved."
  (call-with-input-file path
    (lambda (port)
      (let loop ((chars '()))
        (let ((c (read-char port)))
          (if (eof-object? c)
              (list->string (reverse chars))
              (loop (cons c chars))))))))

(define (rotate-post public-key secret-key otp challenge)
  "POST /keys/self/rotate-secret with body {}. Returns (body http-code retry-after);
   402 / credit-403 / 429 are reported by key-rotate-cmd so our OTP challenge
   file is handled first."
  (let* ((path "/keys/self/rotate-secret")
         (body "{}")
         (timestamp (number->string (current-time)))
         (signature (make-signature secret-key timestamp "POST" path body))
         (hdr-file (make-private-temp-path "hdr"))
         (headers (string-append
                   "Authorization: Bearer " (strip-header-ctl public-key) "\n"
                   "X-Timestamp: " timestamp "\n"
                   "X-Signature: " signature "\n"
                   "Content-Type: application/json\n"
                   (if otp
                       (string-append "X-Sudo-OTP: " (strip-header-ctl otp) "\n"
                                      "X-Sudo-Challenge: " (strip-header-ctl challenge) "\n")
                       ""))))
    (write-private-file hdr-file headers)
    (let* ((resp-hdr-file (make-private-temp-path "hdr"))
           (output (call-with-body-file body
                     (lambda (body-file)
                       (let* ((port (open-pipe* OPEN_READ "curl" "-s" "--connect-timeout" "30" "--max-time" "120" "-D" resp-hdr-file "-w" "\n%{http_code}" "-X" "POST"
                                                (string-append api-base path)
                                                "-H" (string-append "@" hdr-file)
                                                "--data-binary" (string-append "@" body-file)))
                              (out (read-file-port port)))
                         (close-pipe port)
                         out)))))
      (delete-file hdr-file)
      (let ((retry (take-resp-retry-after resp-hdr-file))
            (result (parse-http-response-with-code output)))
        (list (car result) (cdr result) retry)))))

(define (read-file-port port)
  (let loop ((chars '()))
    (let ((c (read-char port)))
      (if (eof-object? c)
          (list->string (reverse chars))
          (loop (cons c chars))))))

(define (key-rotate-cmd otp-arg)
  (let* ((keys (get-api-keys))
         (public-key (car keys))
         (secret-key (cadr keys))
         (unsandbox-dir (string-append (home-dir) "/.unsandbox"))
         (challenge-file (string-append unsandbox-dir "/rotate-"
                                        (sha256-hex-prefix public-key 16) ".challenge")))
    (define (fail body code retry)
      (catch 'unsandbox-api-error
        (lambda () (check-api-http-error code retry body))
        (lambda (key status msg url retry-after)
          (print-api-error status msg url retry-after)
          (exit 4)))
      (let ((err (json-string-field body "error"))
            (msg (json-string-field body "message")))
        (cond
          ((and (= code 403) (equal? err "email_required"))
           (display "Error: this key has no email; add one or use POST /keys/recover\n" (current-error-port))
           (exit 3))
          ((= code 401)
           (display "Error: authentication failed\n" (current-error-port))
           (exit 3))
          (else
           (format (current-error-port) "Error: ~a\n" (or msg err (format #f "HTTP ~a" code)))
           (exit 4)))))
    (unless secret-key
      (display "Error: key rotation requires UNSANDBOX_SECRET_KEY (HMAC auth)\n" (current-error-port))
      (exit 3))
    (let ((resp
           (if otp-arg
               (let ((challenge (and (regular-file-no-symlink? challenge-file)
                                     (string-trim-both (read-file-raw challenge-file)))))
                 (unless (and challenge (> (string-length challenge) 0))
                   (display "Error: no rotation in progress; run: un key --rotate\n" (current-error-port))
                   (exit 2))
                 (let* ((r (rotate-post public-key secret-key (string-trim-both otp-arg) challenge))
                        (status (cadr r)))
                   ;; Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx
                   ;; so a mistyped code or a rate limit can be retried.
                   (when (and (or (and (>= status 200) (< status 300)) (= status 404) (= status 410))
                              (file-exists? challenge-file))
                     (delete-file challenge-file))
                   r))
               (let ((r (rotate-post public-key secret-key #f #f)))
                 (if (= (cadr r) 428)
                     (let ((challenge (or (json-string-field (car r) "challenge_id") "")))
                       (if (isatty? (current-input-port))
                           (begin
                             (display "One-time code emailed to the key owner.\n" (current-error-port))
                             (display "Code: " (current-error-port))
                             (force-output (current-error-port))
                             (let* ((line (read-line))
                                    (otp (if (eof-object? line) "" (string-trim-both line))))
                               (when (string=? otp "")
                                 (display "Error: cancelled\n" (current-error-port))
                                 (exit 1))
                               (rotate-post public-key secret-key otp challenge)))
                           (begin
                             (ensure-private-dir unsandbox-dir)
                             (write-private-file challenge-file challenge)
                             (display "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n")
                             (exit 0))))
                     r)))))
      (unless (= (cadr resp) 200)
        (fail (car resp) (cadr resp) (caddr resp)))
      (let ((new-secret (json-string-field (car resp) "secret"))
            (csv-path (credentials-csv-path)))
        (unless new-secret
          (display "Error: API returned no secret\n" (current-error-port))
          (exit 4))
        (if (and csv-path (rewrite-accounts-csv csv-path public-key new-secret))
            (format #t "Secret rotated. Updated ~a (public key ~a).\n" csv-path public-key)
            (begin
              (format #t "New secret (shown once, store it now): ~a\n" new-secret)
              (display "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n")))))))

(define (main args)
  (if (null? args)
      (begin
        (display "Usage: un.scm [options] <source_file>\n")
        (display "       un.scm session [options]\n")
        (display "       un.scm service [options]\n")
        (display "       un.scm image [options]\n")
        (display "       un.scm key [--buy-credit]   (buy credit)\n")
        (display "       un.scm key --rotate [--otp CODE]\n")
        (display "       un.scm languages [--json]\n")
        (display "       un.scm paas logs [options]\n")
        (display "       un.scm [options] -s LANG 'CODE'\n")
        (display "\nExecute options:\n")
        (display "  -a, --artifacts     Return compiled artifacts\n")
        (display "  -o, --output DIR    Output directory for artifacts (implies -a)\n")
        (display "\nGlobal options:\n")
        (display "  --os OS             Target OS: linux (default) or freebsd (execute, session, service)\n")
        (display "  -n, --network MODE  Network mode: zerotrust or semitrusted (execute, session, service)\n")
        (display "\nSession options:\n")
        (display "  --list              List active sessions\n")
        (display "  --kill ID           Terminate a session\n")
        (display "  --boost ID [-v N]   Boost session vCPU (optional -v/--vcpu N, default 2, 1-8)\n")
        (display "  --unboost ID        Reset session to default resources\n")
        (display "\nService options:\n")
        (display "  --list              List active services\n")
        (display "  --info ID           Get service details\n")
        (display "  --logs ID           Get all service logs\n")
        (display "  --tail ID           Get last 9000 lines of service logs\n")
        (display "  --add-domain ID     Add custom domains (requires --domains)\n")
        (display "  --remove-domain ID  Remove custom domains (requires --domains)\n")
        (display "  --set-domains ID    Replace all custom domains (requires --domains)\n")
        (display "  --domains DOMAINS   Comma-separated custom domains\n")
        (display "  --show-freeze-page ID     Show freeze page when service is frozen\n")
        (display "  --no-show-freeze-page ID  Hide freeze page when service is frozen\n")
        (display "  --fork ID                 Fork service (optional: --name, --ports, -v/--vcpu, -n/--network, --no-start, --json)\n")
        (display "  --no-start                Create forked service without starting it (with --fork)\n")
        (display "  --cron ID                 Show service cron schedule (optional: --json)\n")
        (display "  --cron-set ID SCHED CMD   Set service cron entry (optional: --max-unattended N, --json)\n")
        (display "  --cron-sync ID            Sync crontab from service (optional: --max-unattended N, --json)\n")
        (display "  --cron-clear ID           Clear service cron schedule (optional: --json)\n")
        (display "  --max-unattended N        Max consecutive unattended cron wakes 1-100 (with --cron-set or --cron-sync)\n")
        (display "  --json                    Output raw JSON response\n")
        (display "  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request\n")
        (display "  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request\n")
        (display "  --dump-bootstrap ID [FILE]  Dump service bootstrap script\n")
        (display "  --dump-file FILE    Save dumped bootstrap script to FILE (with --dump-bootstrap)\n")
        (display "\nLanguages options:\n")
        (display "  --json              Output as JSON array\n")
        (display "\nImage options:\n")
        (display "  --list              List all images\n")
        (display "  --owned             List images we own\n")
        (display "  --shared            List images shared with us\n")
        (display "  --public            List public images\n")
        (display "  --info ID           Get image details\n")
        (display "  --delete ID         Delete an image\n")
        (display "  --lock ID           Lock image to prevent deletion\n")
        (display "  --unlock ID         Unlock image\n")
        (display "  --publish ID        Publish image from service/snapshot\n")
        (display "  --source-type TYPE  Source type: service or snapshot\n")
        (display "  --visibility ID MODE  Set visibility: private, unlisted, public\n")
        (display "  --spawn ID          Spawn new service from image\n")
        (display "  --clone ID          Clone an image\n")
        (display "  --grant ID KEY      Grant API key access to image\n")
        (display "  --revoke ID KEY     Revoke API key access to image\n")
        (display "  --trusted ID        List API keys trusted for image\n")
        (display "  --transfer ID KEY   Transfer image ownership to API key\n")
        (display "  --description TEXT  Description for published or cloned image\n")
        (display "  --name NAME         Name for spawned service or cloned image\n")
        (display "  --ports PORTS       Ports for spawned service\n")
        (exit 1))
      (cond
        ((equal? (car args) "paas")
         (paas-cmd (cdr args)))
        ((equal? (car args) "languages")
         (let ((json-output (and (> (length args) 1) (equal? (cadr args) "--json"))))
           (languages-cmd json-output)))
        ((equal? (car args) "key")
         (let ((buy-credit (member "--buy-credit" (cdr args)))
               (rotate (member "--rotate" (cdr args)))
               (otp (let ((m (member "--otp" (cdr args))))
                      (and m (pair? (cdr m)) (cadr m)))))
           (if (or rotate otp)
               (key-rotate-cmd otp)
               (validate-key-cmd (and buy-credit #t)))))
        ((equal? (car args) "snapshot")
         (cond
           ((and (> (length args) 1) (equal? (cadr args) "--list"))
            (snapshot-cmd "list" #f #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--info"))
            (snapshot-cmd "info" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--session"))
            ;; --session ID [--name NAME] [--hot]: --hot -> "hot": true
            (let* ((rest-args (cdddr args))
                   (name-tail (member "--name" rest-args))
                   (snap-name (and name-tail (pair? (cdr name-tail)) (cadr name-tail)))
                   (hot (and (member "--hot" rest-args) #t)))
              (snapshot-cmd "session" (caddr args) snap-name #f #f hot)))
           ((and (> (length args) 2) (equal? (cadr args) "--service"))
            ;; --service ID [--name NAME] [--hot]: --hot -> "hot": true
            (let* ((rest-args (cdddr args))
                   (name-tail (member "--name" rest-args))
                   (snap-name (and name-tail (pair? (cdr name-tail)) (cadr name-tail)))
                   (hot (and (member "--hot" rest-args) #t)))
              (snapshot-cmd "service" (caddr args) snap-name #f #f hot)))
           ((and (> (length args) 2) (equal? (cadr args) "--restore"))
            (snapshot-cmd "restore" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--delete"))
            (snapshot-cmd "delete" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--lock"))
            (snapshot-cmd "lock" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--unlock"))
            (snapshot-cmd "unlock" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--clone"))
            (let* ((rest-args (cdddr args))
                   (type-tail (or (member "--type" rest-args) (member "--clone-type" rest-args)))
                   (clone-type (or (and type-tail (pair? (cdr type-tail)) (cadr type-tail)) "session"))
                   (name-tail (member "--name" rest-args))
                   (clone-name (and name-tail (pair? (cdr name-tail)) (cadr name-tail)))
                   (ports-tail (member "--ports" rest-args))
                   (clone-ports (and ports-tail (pair? (cdr ports-tail)) (cadr ports-tail)))
                   (shell-tail (or (member "--shell" rest-args) (member "-s" rest-args)))
                   (clone-shell (and shell-tail (pair? (cdr shell-tail)) (cadr shell-tail))))
              (snapshot-cmd "clone" (caddr args) clone-name clone-ports clone-shell #f clone-type)))
           (else
             (snapshot-cmd "list" #f #f #f #f #f))))
        ((equal? (car args) "image")
         (cond
           ((and (> (length args) 1) (equal? (cadr args) "--list"))
            (image-cmd "list" #f #f #f #f #f #f #f))
           ((and (> (length args) 1) (member (cadr args) '("--owned" "--shared" "--public")))
            (image-cmd "list" #f #f #f #f #f #f (substring (cadr args) 2)))
           ((and (> (length args) 1) (member (cadr args) '("--grant" "--revoke" "--transfer")))
            (if (< (length args) 4)
                (begin
                  (format (current-error-port) "~aError: ~a requires ID KEY~a\n" red (cadr args) reset)
                  (exit 1))
                (let ((img-id (caddr args))
                      (key (list-ref args 3)))
                  (cond
                    ((equal? (cadr args) "--grant") (image-grant-access img-id key))
                    ((equal? (cadr args) "--revoke") (image-revoke-access img-id key))
                    (else (image-transfer img-id key))))))
           ((and (> (length args) 1) (equal? (cadr args) "--trusted"))
            (if (< (length args) 3)
                (begin
                  (format (current-error-port) "~aError: --trusted requires ID~a\n" red reset)
                  (exit 1))
                (image-list-trusted (caddr args))))
           ((and (> (length args) 2) (equal? (cadr args) "--info"))
            (image-cmd "info" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--delete"))
            (image-cmd "delete" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--lock"))
            (image-cmd "lock" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--unlock"))
            (image-cmd "unlock" (caddr args) #f #f #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--publish"))
            (let* ((publish-id (caddr args))
                   (rest-args (cdddr args))
                   (source-type #f)
                   (name #f)
                   (description #f))
              (let loop ((args rest-args))
                (when (pair? args)
                  (cond
                    ((and (equal? (car args) "--source-type") (pair? (cdr args)))
                     (set! source-type (cadr args))
                     (loop (cddr args)))
                    ((and (equal? (car args) "--name") (pair? (cdr args)))
                     (set! name (cadr args))
                     (loop (cddr args)))
                    ((and (equal? (car args) "--description") (pair? (cdr args)))
                     (set! description (cadr args))
                     (loop (cddr args)))
                    (else (loop (cdr args))))))
              (image-cmd "publish" publish-id source-type #f name #f description)))
           ((and (> (length args) 3) (equal? (cadr args) "--visibility"))
            (image-cmd "visibility" (caddr args) #f (list-ref args 3) #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--spawn"))
            (let* ((spawn-id (caddr args))
                   (rest-args (cdddr args))
                   (name #f)
                   (ports #f))
              (let loop ((args rest-args))
                (when (pair? args)
                  (cond
                    ((and (equal? (car args) "--name") (pair? (cdr args)))
                     (set! name (cadr args))
                     (loop (cddr args)))
                    ((and (equal? (car args) "--ports") (pair? (cdr args)))
                     (set! ports (cadr args))
                     (loop (cddr args)))
                    (else (loop (cdr args))))))
              (image-cmd "spawn" spawn-id #f #f name ports)))
           ((and (> (length args) 2) (equal? (cadr args) "--clone"))
            (let* ((clone-id (caddr args))
                   (rest-args (cdddr args))
                   (name #f)
                   (description #f))
              (let loop ((args rest-args))
                (when (pair? args)
                  (cond
                    ((and (equal? (car args) "--name") (pair? (cdr args)))
                     (set! name (cadr args))
                     (loop (cddr args)))
                    ((and (equal? (car args) "--description") (pair? (cdr args)))
                     (set! description (cadr args))
                     (loop (cddr args)))
                    (else (loop (cdr args))))))
              (image-cmd "clone" clone-id #f #f name #f description)))
           (else
             (display "Error: Invalid image command\n" (current-error-port))
             (exit 1))))
        ((equal? (car args) "session")
         (cond
           ((and (> (length args) 1) (equal? (cadr args) "--list"))
            (session-cmd "list" #f #f '()))
           ((and (> (length args) 2) (equal? (cadr args) "--kill"))
            (session-cmd "kill" (caddr args) #f '()))
           ((and (> (length args) 1) (equal? (cadr args) "--freeze"))
            (if (or (< (length args) 3)
                    (= (string-length (caddr args)) 0)
                    (char=? (string-ref (caddr args) 0) #\-))
                (begin
                  (format (current-error-port) "~aError: --freeze requires session ID~a\n" red reset)
                  (exit 1))
                (session-cmd "freeze" (caddr args) #f '())))
           ((and (> (length args) 1) (equal? (cadr args) "--unfreeze"))
            (if (or (< (length args) 3)
                    (= (string-length (caddr args)) 0)
                    (char=? (string-ref (caddr args) 0) #\-))
                (begin
                  (format (current-error-port) "~aError: --unfreeze requires session ID~a\n" red reset)
                  (exit 1))
                (session-cmd "unfreeze" (caddr args) #f '())))
           ((and (> (length args) 1) (equal? (cadr args) "--boost"))
            (if (< (length args) 3)
                (begin
                  (format (current-error-port) "~aError: --boost requires session ID~a\n" red reset)
                  (exit 1))
                (let* ((boost-id (caddr args))
                       (rest-args (cdddr args))
                       (vcpu-val 2))
                  (let loop ((a rest-args))
                    (when (pair? a)
                      (cond
                        ((or (equal? (car a) "-v") (equal? (car a) "--vcpu"))
                         (if (pair? (cdr a))
                             (let ((parsed (string->number (cadr a))))
                               (if (and (exact-integer? parsed) (>= parsed 1) (<= parsed 8))
                                   (begin
                                     (set! vcpu-val parsed)
                                     (loop (cddr a)))
                                   (begin
                                     (format (current-error-port) "~aError: --vcpu must be between 1 and 8~a\n" red reset)
                                     (exit 1))))
                             (begin
                               (format (current-error-port) "~aError: ~a requires a value (1-8)~a\n" red (car a) reset)
                               (exit 1))))
                        (else (loop (cdr a))))))
                  (session-boost boost-id vcpu-val))))
           ((and (> (length args) 1) (equal? (cadr args) "--unboost"))
            (if (< (length args) 3)
                (begin
                  (format (current-error-port) "~aError: --unboost requires session ID~a\n" red reset)
                  (exit 1))
                (session-unboost (caddr args))))
           ((and (pair? (cdr args))
                 (member "--snapshot" (cdr args))
                 (member (cadr args) '("--snapshot" "--snapshot-name" "--hot")))
            (let* ((rest-args (cdr args))
                   (snap-tail (member "--snapshot" rest-args))
                   (snap-id (and snap-tail (pair? (cdr snap-tail)) (cadr snap-tail)))
                   (name-tail (member "--snapshot-name" rest-args))
                   (snap-name (and name-tail (pair? (cdr name-tail)) (cadr name-tail)))
                   (hot (and (member "--hot" rest-args) #t)))
              (when (or (not snap-id) (and (> (string-length snap-id) 0) (char=? (string-ref snap-id 0) #\-)))
                (format (current-error-port) "~aError: --snapshot requires session ID~a\n" red reset)
                (exit 1))
              (when (and name-tail (or (not snap-name) (and (> (string-length snap-name) 0) (char=? (string-ref snap-name 0) #\-))))
                (format (current-error-port) "~aError: --snapshot-name requires a name~a\n" red reset)
                (exit 1))
              (snapshot-session snap-id snap-name hot)))
           (else
             ;; Parse session create options including -f, --tmux, --screen, and -v/--vcpu
             (let* ((rest-args (cdr args))
                    (input-files (parse-input-files rest-args))
                    (shell #f)
                    (vcpu #f)
                    (multiplexer #f))
               ;; Parse --shell, --tmux, --screen, and -v/--vcpu options
               (let loop ((args rest-args))
                 (when (pair? args)
                   (cond
                     ((and (or (equal? (car args) "--shell") (equal? (car args) "-s")) (pair? (cdr args)))
                      (set! shell (cadr args))
                      (loop (cddr args)))
                     ((or (equal? (car args) "-v") (equal? (car args) "--vcpu"))
                      (if (pair? (cdr args))
                          (begin
                            (set! vcpu (parse-vcpu-arg (cadr args)))
                            (loop (cddr args)))
                          (begin
                            (format (current-error-port) "~aError: ~a requires a value (1-8)~a\n" red (car args) reset)
                            (exit 1))))
                     ((equal? (car args) "--tmux")
                      (set! multiplexer "tmux")
                      (loop (cdr args)))
                     ((equal? (car args) "--screen")
                      (set! multiplexer "screen")
                      (loop (cdr args)))
                     ((and (member (car args) '("-f" "--file" "-F" "--file-path")) (pair? (cdr args)))
                      (loop (cddr args)))  ; skip file flags and values, already parsed
                     ((and (string? (car args)) (> (string-length (car args)) 0) (char=? (string-ref (car args) 0) #\-))
                      (format (current-error-port) "~aUnknown option: ~a~a\n" red (car args) reset)
                      (format (current-error-port) "Usage: un.scm session [options]\n")
                      (exit 1))
                     (else (loop (cdr args))))))
               (session-cmd "create" #f shell input-files vcpu multiplexer)))))
        ((equal? (car args) "service")
         (cond
           ((and (member "--no-start" (cdr args))
                 (not (member "--fork" (cdr args))))
            (format (current-error-port) "~aError: --no-start applies to --fork~a\n" red reset)
            (exit 1))
           ((or (member "--fork" (cdr args))
                (member "--cron" (cdr args))
                (member "--cron-set" (cdr args))
                (member "--cron-sync" (cdr args))
                (member "--cron-clear" (cdr args))
                (member "--max-unattended" (cdr args)))
            (let ((op #f)
                  (target-id #f)
                  (cron-sched #f)
                  (cron-cmd #f)
                  (max-unattended #f)
                  (fork-name #f)
                  (fork-ports #f)
                  (fork-vcpu #f)
                  (fork-no-start #f)
                  (as-json #f))
              (let loop ((tail (cdr args)))
                (when (pair? tail)
                  (let ((opt (car tail)))
                    (cond
                      ((equal? opt "--fork")
                       (when op
                         (format (current-error-port) "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a\n" red reset)
                         (exit 1))
                       (when (or (not (pair? (cdr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: --fork requires a service ID~a\n" red reset)
                         (exit 1))
                       (set! op 'fork)
                       (set! target-id (cadr tail))
                       (loop (cddr tail)))
                      ((equal? opt "--cron")
                       (when op
                         (format (current-error-port) "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a\n" red reset)
                         (exit 1))
                       (when (or (not (pair? (cdr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: --cron requires a service ID~a\n" red reset)
                         (exit 1))
                       (set! op 'cron-get)
                       (set! target-id (cadr tail))
                       (loop (cddr tail)))
                      ((equal? opt "--cron-set")
                       (when op
                         (format (current-error-port) "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a\n" red reset)
                         (exit 1))
                       (when (or (not (pair? (cdr tail)))
                                 (not (pair? (cddr tail)))
                                 (not (pair? (cdddr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: --cron-set requires <service_id> <schedule> <command>~a\n" red reset)
                         (exit 1))
                       (set! op 'cron-set)
                       (set! target-id (cadr tail))
                       (set! cron-sched (caddr tail))
                       (set! cron-cmd (cadddr tail))
                       (loop (cddddr tail)))
                      ((equal? opt "--cron-sync")
                       (when op
                         (format (current-error-port) "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a\n" red reset)
                         (exit 1))
                       (when (or (not (pair? (cdr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: --cron-sync requires a service ID~a\n" red reset)
                         (exit 1))
                       (set! op 'cron-sync)
                       (set! target-id (cadr tail))
                       (loop (cddr tail)))
                      ((equal? opt "--cron-clear")
                       (when op
                         (format (current-error-port) "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a\n" red reset)
                         (exit 1))
                       (when (or (not (pair? (cdr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: --cron-clear requires a service ID~a\n" red reset)
                         (exit 1))
                       (set! op 'cron-clear)
                       (set! target-id (cadr tail))
                       (loop (cddr tail)))
                      ((equal? opt "--max-unattended")
                       (when (not (pair? (cdr tail)))
                         (format (current-error-port) "~aError: --max-unattended requires an integer 1-100~a\n" red reset)
                         (exit 1))
                       (set! max-unattended (validate-max-unattended (cadr tail)))
                       (loop (cddr tail)))
                      ((equal? opt "--name")
                       (when (not (pair? (cdr tail)))
                         (format (current-error-port) "~aError: --name requires a value~a\n" red reset)
                         (exit 1))
                       (set! fork-name (cadr tail))
                       (loop (cddr tail)))
                      ((equal? opt "--ports")
                       (when (not (pair? (cdr tail)))
                         (format (current-error-port) "~aError: --ports requires a value~a\n" red reset)
                         (exit 1))
                       (set! fork-ports (cadr tail))
                       (loop (cddr tail)))
                      ((or (equal? opt "-v") (equal? opt "--vcpu"))
                       (when (not (pair? (cdr tail)))
                         (format (current-error-port) "~aError: ~a requires a value (1-8)~a\n" red opt reset)
                         (exit 1))
                       (set! fork-vcpu (parse-vcpu-arg (cadr tail)))
                       (loop (cddr tail)))
                      ((equal? opt "--no-start")
                       (set! fork-no-start #t)
                       (loop (cdr tail)))
                      ((equal? opt "--json")
                       (set! as-json #t)
                       (loop (cdr tail)))
                      (else (loop (cdr tail)))))))
              (when (and fork-no-start (not (eq? op 'fork)))
                (format (current-error-port) "~aError: --no-start applies to --fork~a\n" red reset)
                (exit 1))
              (when (and max-unattended (not (or (eq? op 'cron-set) (eq? op 'cron-sync))))
                (format (current-error-port) "~aError: --max-unattended applies only to --cron-set or --cron-sync~a\n" red reset)
                (exit 1))
              (cond
                ((eq? op 'fork)
                 (let* ((opts '())
                        (opts (if fork-name (cons (cons 'name fork-name) opts) opts))
                        (opts (if fork-ports (cons (cons 'ports fork-ports) opts) opts))
                        (opts (if fork-vcpu (cons (cons 'vcpu fork-vcpu) opts) opts))
                        (opts (if *network-mode* (cons (cons 'network *network-mode*) opts) opts))
                        (opts (if fork-no-start (cons (cons 'start #f) opts) opts))
                        (response (service-fork target-id opts)))
                   (if as-json
                       (begin (display response) (newline))
                       (let ((new-id (or (json-extract-string response "id")
                                         (json-extract-string response "service_id")
                                         ""))
                             (new-name (json-extract-string response "name"))
                             (forked-from (json-extract-string response "forked_from"))
                             (url (json-extract-string response "url"))
                             (status (json-extract-string response "status")))
                         (format #t "~aService forked: ~a~a\n" green new-id reset)
                         (when new-name (format #t "Name: ~a\n" new-name))
                         (when forked-from (format #t "Forked from: ~a\n" forked-from))
                         (when url (format #t "URL: ~a\n" url))
                         (when status (format #t "Status: ~a\n" status))))))
                ((eq? op 'cron-get)
                 (let ((response (service-cron-get target-id)))
                   (if as-json
                       (begin (display response) (newline))
                       (if (string-contains response "\"entries\":[]")
                           (format #t "No cron entries configured for service: ~a\n" target-id)
                           (begin (display response) (newline))))))
                ((eq? op 'cron-set)
                 (let ((response (service-cron-set target-id cron-sched cron-cmd max-unattended)))
                   (if as-json
                       (begin (display response) (newline))
                       (format #t "~aCron schedule updated: ~a~a\n" green target-id reset))))
                ((eq? op 'cron-sync)
                 (let ((response (service-cron-sync target-id max-unattended)))
                   (if as-json
                       (begin (display response) (newline))
                       (format #t "~aCrontab synced: ~a~a\n" green target-id reset))))
                ((eq? op 'cron-clear)
                 (let ((response (service-cron-clear target-id)))
                   (if as-json
                       (begin (display response) (newline))
                       (format #t "~aCron schedule cleared: ~a~a\n" green target-id reset))))
                (else
                 (format (current-error-port) "~aError: --max-unattended applies only to --cron-set or --cron-sync~a\n" red reset)
                 (exit 1)))))
           ((and (> (length args) 1) (equal? (cadr args) "--list"))
            (service-cmd "list" #f #f #f #f #f #f '() '() #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--info"))
            (service-cmd "info" (caddr args) #f #f #f #f #f '() '() #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--logs"))
            (service-cmd "logs" (caddr args) #f #f #f #f #f '() '() #f #f))
           ((and (> (length args) 1) (equal? (cadr args) "--tail"))
            (let ((id (and (> (length args) 2) (caddr args))))
              (when (or (not id) (= (string-length id) 0) (char=? (string-ref id 0) #\-))
                (format (current-error-port) "~aError: --tail requires service ID~a\n" red reset)
                (exit 1))
              (service-cmd "tail" id #f #f #f #f #f '() '() #f #f)))
           ((and (> (length args) 2) (equal? (cadr args) "--freeze"))
            (service-cmd "sleep" (caddr args) #f #f #f #f #f '() '() #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--unfreeze"))
            (service-cmd "wake" (caddr args) #f #f #f #f #f '() '() #f #f))
           ((and (> (length args) 2) (equal? (cadr args) "--destroy"))
            (service-cmd "destroy" (caddr args) #f #f #f #f #f '() '() #f #f))
           ((and (> (length args) 1) (equal? (cadr args) "--lock"))
            (let ((id (and (> (length args) 2) (caddr args))))
              (when (or (not id) (= (string-length id) 0) (char=? (string-ref id 0) #\-))
                (format (current-error-port) "~aError: --lock requires service ID~a\n" red reset)
                (exit 1))
              (service-lock id)))
           ((and (> (length args) 1) (equal? (cadr args) "--unlock"))
            (let ((id (and (> (length args) 2) (caddr args))))
              (when (or (not id) (= (string-length id) 0) (char=? (string-ref id 0) #\-))
                (format (current-error-port) "~aError: --unlock requires service ID~a\n" red reset)
                (exit 1))
              (service-unlock id)))
           ((and (> (length args) 2) (equal? (cadr args) "--resize"))
            ;; Parse --resize ID -v N
            (let* ((resize-id (caddr args))
                   (rest-args (cdddr args))
                   (vcpu-val #f))
              ;; Look for -v or --vcpu
              (let loop ((args rest-args))
                (when (pair? args)
                  (cond
                    ((or (equal? (car args) "-v") (equal? (car args) "--vcpu"))
                     (if (pair? (cdr args))
                         (begin
                           (set! vcpu-val (parse-vcpu-arg (cadr args)))
                           (loop (cddr args)))
                         (begin
                           (format (current-error-port) "~aError: ~a requires a value (1-8)~a\n" red (car args) reset)
                           (exit 1))))
                    (else (loop (cdr args))))))
              (service-cmd "resize" resize-id #f #f #f #f #f '() '() #f vcpu-val)))
           ((and (> (length args) 1) (equal? (cadr args) "--set-unfreeze-on-demand"))
            ;; Parse --set-unfreeze-on-demand ID true|false
            (if (or (<= (length args) 3)
                    (= (string-length (caddr args)) 0)
                    (char=? (string-ref (caddr args) 0) #\-)
                    (= (string-length (list-ref args 3)) 0))
                (begin
                  (format (current-error-port) "~aError: --set-unfreeze-on-demand requires <service_id> <true|false>~a\n" red reset)
                  (exit 1))
                (let* ((service-id (caddr args))
                       (enabled-val (list-ref args 3)))
                  (service-cmd "set-unfreeze-on-demand" service-id #f #f enabled-val #f #f '() '() #f #f))))
           ((and (> (length args) 1)
                 (or (equal? (cadr args) "--show-freeze-page")
                     (equal? (cadr args) "--no-show-freeze-page")
                     (equal? (cadr args) "--auto-unfreeze")
                     (equal? (cadr args) "--no-auto-unfreeze")))
            (let ((flag (cadr args)))
              (if (or (<= (length args) 2)
                      (= (string-length (caddr args)) 0)
                      (char=? (string-ref (caddr args) 0) #\-))
                  (begin
                    (format (current-error-port) "~aError: ~a requires a service ID~a\n" red flag reset)
                    (exit 1))
                  (let ((service-id (caddr args)))
                    (cond
                      ((equal? flag "--show-freeze-page")
                       (service-cmd "set-show-freeze-page" service-id #f #f "true" #f #f '() '() #f #f))
                      ((equal? flag "--no-show-freeze-page")
                       (service-cmd "set-show-freeze-page" service-id #f #f "false" #f #f '() '() #f #f))
                      ((equal? flag "--auto-unfreeze")
                       (service-cmd "set-unfreeze-on-demand" service-id #f #f "true" #f #f '() '() #f #f))
                      (else
                       (service-cmd "set-unfreeze-on-demand" service-id #f #f "false" #f #f '() '() #f #f)))))))
           ((or (member "--add-domain" (cdr args))
                (member "--remove-domain" (cdr args))
                (member "--set-domains" (cdr args)))
            (let ((dom-flag #f)
                  (dom-mode #f)
                  (dom-id #f)
                  (dom-raw "")
                  (has-domains #f))
              (let loop ((tail (cdr args)))
                (when (pair? tail)
                  (let ((opt (car tail)))
                    (cond
                      ((or (equal? opt "--add-domain")
                           (equal? opt "--remove-domain")
                           (equal? opt "--set-domains"))
                       (set! dom-flag opt)
                       (set! dom-mode (cond
                                        ((equal? opt "--add-domain") "add")
                                        ((equal? opt "--remove-domain") "remove")
                                        (else "set")))
                       (when (or (not (pair? (cdr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: ~a requires service ID~a\n" red opt reset)
                         (exit 1))
                       (set! dom-id (cadr tail))
                       (loop (cddr tail)))
                      ((equal? opt "--domains")
                       (when (not (pair? (cdr tail)))
                         (format (current-error-port) "~aError: --domains requires a value~a\n" red reset)
                         (exit 1))
                       (set! dom-raw (cadr tail))
                       (set! has-domains #t)
                       (loop (cddr tail)))
                      (else (loop (cdr tail)))))))
              (unless has-domains
                (format (current-error-port) "~aError: --domains required with ~a~a\n" red dom-flag reset)
                (exit 1))
              (service-domains-update dom-id dom-mode dom-raw)))
           ((and (> (length args) 3) (equal? (cadr args) "--execute"))
            (service-cmd "execute" (caddr args) #f #f (list-ref args 3) #f #f '() '() #f #f))
           ((or (and (> (length args) 1) (equal? (cadr args) "--dump-bootstrap"))
                (and (> (length args) 1) (equal? (cadr args) "--dump-file")))
            (let ((dump-id #f)
                  (dump-file #f))
              (let loop ((tail (cdr args)))
                (when (pair? tail)
                  (let ((opt (car tail)))
                    (cond
                      ((equal? opt "--dump-bootstrap")
                       (when (or (not (pair? (cdr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: --dump-bootstrap requires service ID~a\n" red reset)
                         (exit 1))
                       (set! dump-id (cadr tail))
                       (let ((after-id (cddr tail)))
                         (if (and (pair? after-id)
                                  (> (string-length (car after-id)) 0)
                                  (not (char=? (string-ref (car after-id) 0) #\-)))
                             (begin
                               (set! dump-file (car after-id))
                               (loop (cdr after-id)))
                             (loop after-id))))
                      ((equal? opt "--dump-file")
                       (when (or (not (pair? (cdr tail)))
                                 (= (string-length (cadr tail)) 0)
                                 (char=? (string-ref (cadr tail) 0) #\-))
                         (format (current-error-port) "~aError: --dump-file requires a file path~a\n" red reset)
                         (exit 1))
                       (set! dump-file (cadr tail))
                       (loop (cddr tail)))
                      (else (loop (cdr tail)))))))
              (unless dump-id
                (format (current-error-port) "~aError: --dump-bootstrap requires service ID~a\n" red reset)
                (exit 1))
              (service-cmd "dump-bootstrap" dump-id #f #f #f #f dump-file '() '() #f #f)))
           ;; Service env subcommand: service env <action> <id> [options]
           ((and (> (length args) 1) (equal? (cadr args) "env"))
            (if (< (length args) 4)
                (begin
                  (display "Usage: un.scm service env <status|set|export|delete> <service_id> [options]\n" (current-error-port))
                  (exit 1))
                (let* ((env-action (caddr args))
                       (service-id (list-ref args 3))
                       (rest-args (if (> (length args) 4) (list-tail args 4) '())))
                  (cond
                    ((equal? env-action "status")
                     (service-cmd "env-status" service-id #f #f #f #f #f '() '() #f #f))
                    ((equal? env-action "set")
                     ;; Parse -e and --env-file from rest-args
                     (let loop ((args rest-args) (env-vars '()) (env-file #f))
                       (if (null? args)
                           (service-cmd "env-set" service-id #f #f #f #f #f '() env-vars env-file #f)
                           (cond
                             ((and (or (equal? (car args) "-e") (equal? (car args) "--env")) (pair? (cdr args)))
                              (loop (cddr args) (cons (cadr args) env-vars) env-file))
                             ((and (equal? (car args) "--env-file") (pair? (cdr args)))
                              (loop (cddr args) env-vars (cadr args)))
                             (else (loop (cdr args) env-vars env-file))))))
                    ((equal? env-action "export")
                     (service-cmd "env-export" service-id #f #f #f #f #f '() '() #f #f))
                    ((equal? env-action "delete")
                     (service-cmd "env-delete" service-id #f #f #f #f #f '() '() #f #f))
                    (else
                      (format (current-error-port) "~aUnknown env action: ~a~a\n" red env-action reset)
                      (exit 1))))))
           ((and (pair? (cdr args))
                 (member "--snapshot" (cdr args))
                 (member (cadr args) '("--snapshot" "--snapshot-name" "--hot")))
            (let* ((rest-args (cdr args))
                   (snap-tail (member "--snapshot" rest-args))
                   (snap-id (and snap-tail (pair? (cdr snap-tail)) (cadr snap-tail)))
                   (name-tail (member "--snapshot-name" rest-args))
                   (snap-name (and name-tail (pair? (cdr name-tail)) (cadr name-tail)))
                   (hot (and (member "--hot" rest-args) #t)))
              (when (or (not snap-id) (and (> (string-length snap-id) 0) (char=? (string-ref snap-id 0) #\-)))
                (format (current-error-port) "~aError: --snapshot requires service ID~a\n" red reset)
                (exit 1))
              (when (and name-tail (or (not snap-name) (and (> (string-length snap-name) 0) (char=? (string-ref snap-name 0) #\-))))
                (format (current-error-port) "~aError: --snapshot-name requires a name~a\n" red reset)
                (exit 1))
              (snapshot-service-create snap-id snap-name hot)))
           ((member "--redeploy" (cdr args))
            (let* ((rest-args (cdr args))
                   (redeploy-id #f)
                   (bootstrap #f)
                   (bootstrap-file #f)
                   (input-files (parse-input-files rest-args)))
              (let loop ((args rest-args))
                (when (pair? args)
                  (cond
                    ((and (pair? (cdr args)) (equal? (car args) "--redeploy"))
                     (set! redeploy-id (cadr args))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--bootstrap"))
                     (set! bootstrap (cadr args))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--bootstrap-file"))
                     (set! bootstrap-file (cadr args))
                     (loop (cddr args)))
                    ((and (member (car args) '("-f" "--file" "-F" "--file-path")) (pair? (cdr args)))
                     (loop (cddr args)))
                    (else (loop (cdr args))))))
              (when (or (not redeploy-id) (and (> (string-length redeploy-id) 0) (char=? (string-ref redeploy-id 0) #\-)))
                (format (current-error-port) "~aError: --redeploy requires service ID~a\n" red reset)
                (exit 1))
              (service-cmd "redeploy" redeploy-id #f #f bootstrap bootstrap-file #f input-files '() #f #f)))
           ((member "--name" (cdr args))
            (let* ((rest-args (cdr args))
                   (name #f)
                   (ports #f)
                   (bootstrap #f)
                   (bootstrap-file #f)
                   (type #f)
                   (vcpu #f)
                   (env-vars '())
                   (env-file #f)
                   (unfreeze-on-demand-flag #f)
                   (input-files (parse-input-files rest-args)))
              ;; Parse remaining args
              (let loop ((args rest-args))
                (when (pair? args)
                  (cond
                    ((and (pair? (cdr args)) (equal? (car args) "--name"))
                     (set! name (cadr args))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--ports"))
                     (set! ports (cadr args))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--bootstrap"))
                     (set! bootstrap (cadr args))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--bootstrap-file"))
                     (set! bootstrap-file (cadr args))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--type"))
                     (set! type (cadr args))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--domains"))
                     (set! *service-domains* (cadr args))
                     (loop (cddr args)))
                    ((or (equal? (car args) "-v") (equal? (car args) "--vcpu"))
                     (if (pair? (cdr args))
                         (begin
                           (set! vcpu (parse-vcpu-arg (cadr args)))
                           (loop (cddr args)))
                         (begin
                           (format (current-error-port) "~aError: ~a requires a value (1-8)~a\n" red (car args) reset)
                           (exit 1))))
                    ((and (pair? (cdr args)) (or (equal? (car args) "-e") (equal? (car args) "--env")))
                     (set! env-vars (cons (cadr args) env-vars))
                     (loop (cddr args)))
                    ((and (pair? (cdr args)) (equal? (car args) "--env-file"))
                     (set! env-file (cadr args))
                     (loop (cddr args)))
                    ((equal? (car args) "--unfreeze-on-demand")
                     (set! unfreeze-on-demand-flag #t)
                     (loop (cdr args)))
                    ((and (member (car args) '("-f" "--file" "-F" "--file-path")) (pair? (cdr args)))
                     (loop (cddr args))) ; skip file flags, already parsed
                    (else (loop (cdr args))))))
              (service-cmd "create" #f name ports bootstrap bootstrap-file type input-files (reverse env-vars) env-file vcpu unfreeze-on-demand-flag)))
           (else
             (display "Error: Invalid service command\n" (current-error-port))
             (exit 1))))
        (else
          (execute-main args)))))

(define (strip-account-flag args)
  "Remove --account N / --account=N from args list, setting *account-index* as side-effect."
  (define (set-account! raw)
    (let ((n (parse-nonneg-account raw)))
      (if n
          (set! *account-index* n)
          (begin
            (format (current-error-port)
                    "Error: --account requires a non-negative integer, got: ~a\n" raw)
            (exit 1)))))
  (let loop ((in args) (out '()))
    (cond
      ((null? in) (reverse out))
      ((equal? (car in) "--account")
       (if (pair? (cdr in))
           (begin
             (set-account! (cadr in))
             (loop (cddr in) out))
           (begin
             (display "Error: --account requires a non-negative integer\n" (current-error-port))
             (exit 1))))
      ((and (>= (string-length (car in)) 10)
            (string=? (substring (car in) 0 10) "--account="))
       (set-account! (substring (car in) 10))
       (loop (cdr in) out))
      (else (loop (cdr in) (cons (car in) out))))))

;; Global --os OS / --os=OS: linux | freebsd, case-insensitive, sent as "os"
;; in POST /execute, /sessions, /services only when given. Invalid or missing
;; values exit 1 before any credential lookup or request.
(define *target-os* #f)

(define (os-json)
  (if *target-os* (format #f ",\"os\":\"~a\"" (escape-json *target-os*)) ""))

;; service --domains a.com,b.com -> "custom_domains":["a.com","b.com"]
(define *service-domains* #f)

(define (domains-json)
  (let ((domains (filter (lambda (d) (not (string-null? d)))
                         (map string-trim-both
                              (if *service-domains* (string-split *service-domains* #\,) '())))))
    (if (null? domains)
        ""
        (string-append ",\"custom_domains\":["
                       (string-join (map (lambda (d) (format #f "\"~a\"" (escape-json d))) domains) ",")
                       "]"))))

(define (normalize-os value)
  (let ((lower (string-downcase value)))
    (if (member lower '("linux" "freebsd"))
        lower
        (begin
          (format (current-error-port) "Error: invalid --os '~a' (expected linux or freebsd)\n" value)
          (exit 1)))))

(define (strip-os-flag args)
  "Remove --os OS / --os=OS from args list, setting *target-os* as side-effect."
  (let loop ((in args) (out '()))
    (cond
      ((null? in) (reverse out))
      ((equal? (car in) "--os")
       (when (null? (cdr in))
         (display "Error: --os requires a value: linux or freebsd\n" (current-error-port))
         (exit 1))
       (set! *target-os* (normalize-os (cadr in)))
       (loop (cddr in) out))
      ((string-prefix? "--os=" (car in))
       (set! *target-os* (normalize-os (substring (car in) 5)))
       (loop (cdr in) out))
      (else (loop (cdr in) (cons (car in) out))))))

;; Global -n / --network MODE / --network=MODE: zerotrust | semitrusted
(define *network-mode* #f)

(define (network-json)
  (if *network-mode* (format #f ",\"network_mode\":\"~a\"" (escape-json *network-mode*)) ""))

(define (normalize-network value)
  (if (member value '("zerotrust" "semitrusted"))
      value
      (begin
        (format (current-error-port) "Error: invalid network mode '~a' (expected zerotrust or semitrusted)\n" value)
        (exit 1))))

(define (strip-network-flag args)
  "Remove -n/--network MODE / --network=MODE, preserving paas subcommand args and -s LANG CODE."
  (let loop ((in args) (out '()))
    (cond
      ((null? in) (reverse out))
      ((equal? (car in) "paas")
       (append (reverse out) in))
      ((and (or (equal? (car in) "-s") (equal? (car in) "--shell"))
            (pair? (cdr in)) (pair? (cddr in)))
       (loop (cdddr in) (cons (caddr in) (cons (cadr in) (cons (car in) out)))))
      ((or (equal? (car in) "-n") (equal? (car in) "--network"))
       (when (null? (cdr in))
         (display "Error: -n/--network requires a value: zerotrust or semitrusted\n" (current-error-port))
         (exit 1))
       (set! *network-mode* (normalize-network (cadr in)))
       (loop (cddr in) out))
      ((string-prefix? "--network=" (car in))
       (set! *network-mode* (normalize-network (substring (car in) 10)))
       (loop (cdr in) out))
      (else (loop (cdr in) (cons (car in) out))))))

(catch 'unsandbox-api-error
  (lambda () (main (strip-network-flag (strip-os-flag (strip-account-flag (cdr (command-line)))))))
  (lambda (key status msg url retry)
    (print-api-error status msg url retry)
    (exit 1)))
