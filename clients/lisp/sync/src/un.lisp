#!/usr/bin/env -S sbcl --script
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


;;;; Common Lisp UN CLI - Unsandbox CLI Client
;;;;
;;;; Full-featured CLI matching un.py capabilities
;;;; Uses curl for HTTP (no external dependencies)

(require :asdf)
(require :sb-posix)

(defpackage :un-cli
  (:use :cl))

(in-package :un-cli)

(defparameter *blue* (format nil "~C[34m" #\Escape))
(defparameter *red* (format nil "~C[31m" #\Escape))
(defparameter *green* (format nil "~C[32m" #\Escape))
(defparameter *yellow* (format nil "~C[33m" #\Escape))
(defparameter *reset* (format nil "~C[0m" #\Escape))

(defparameter *api-base*
  (string-right-trim "/" (or (sb-ext:posix-getenv "UNSANDBOX_API_URL") "https://api.unsandbox.com")))

(defparameter *portal-base*
  ;; UNSANDBOX_PORTAL_URL: portal for /logs/{source} and /buy-credit?key= (buy credit)
  (let ((u (sb-ext:posix-getenv "UNSANDBOX_PORTAL_URL")))
    (string-right-trim "/" (if (and u (plusp (length u))) u "https://unsandbox.com"))))

(defparameter *languages-cache-ttl* 3600) ;; 1 hour in seconds

(defparameter *ext-map*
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

(defun get-extension (filename)
  (let ((dot-pos (position #\. filename :from-end t)))
    (if dot-pos (subseq filename dot-pos) "")))

;; Compound suffixes pick a runtime that a single extension cannot: .deno.ts
;; runs on deno (not typescript), .dotnet.cs on dotnet (not csharp).
(defparameter *compound-ext-map*
  '((".deno.ts" . "deno") (".dotnet.cs" . "dotnet")))

(defun detect-language (filename)
  "Language for FILENAME: compound suffixes first, then our single-extension map."
  (or (cdr (assoc-if (lambda (suffix)
                       (let ((n (length suffix)) (len (length filename)))
                         (and (>= len n) (string= suffix filename :start2 (- len n)))))
                     *compound-ext-map*))
      (cdr (assoc (get-extension filename) *ext-map* :test #'string=))))

(defun escape-json (s)
  (with-output-to-string (out)
    (loop for c across s do
      (cond
        ((char= c #\\) (write-string "\\\\" out))
        ((char= c #\") (write-string "\\\"" out))
        ((char= c #\Newline) (write-string "\\n" out))
        ((char= c #\Return) (write-string "\\r" out))
        ((char= c #\Tab) (write-string "\\t" out))
        ((char= c #\Backspace) (write-string "\\b" out))
        ((char= c #\Page) (write-string "\\f" out))
        ((< (char-code c) #x20) (format out "\\u~4,'0x" (char-code c)))
        (t (write-char c out))))))

(defun ports-csv (ports)
  "Ports go into JSON unquoted, so every CSV token must be an integer 1..65535.
   Anything else exits 1 with a message before any request is built."
  (let* ((tokens (mapcar (lambda (tok) (string-trim '(#\Space #\Tab) tok))
                         (uiop:split-string ports :separator '(#\,))))
         (nums (mapcar (lambda (tok)
                         (and (<= 1 (length tok) 5)
                              (every #'digit-char-p tok)
                              (let ((n (parse-integer tok)))
                                (and (<= 1 n 65535) n))))
                       tokens)))
    (if (and tokens (every #'identity nums))
        (format nil "~{~d~^,~}" nums)
        (progn
          (format *error-output* "~aError: invalid --ports value (expected comma-separated integers 1-65535)~a~%" *red* *reset*)
          (uiop:quit 1)))))

(defun read-file (filename)
  (with-open-file (stream filename)
    (let ((contents (make-string (file-length stream))))
      (read-sequence contents stream)
      contents)))

(defun read-file-binary (filename)
  "Read file as binary and return as vector of bytes"
  (with-open-file (stream filename :element-type '(unsigned-byte 8))
    (let* ((len (file-length stream))
           (data (make-array len :element-type '(unsigned-byte 8))))
      (read-sequence data stream)
      data)))

(defun base64-encode-file (filename)
  "Base64 encode a file via base64(1) with an argv list (no shell; -- ends options).
   No -w0 (GNU-only): we strip line wrapping (CR/LF) here so macOS/BSD base64 works too."
  (let ((raw (uiop:run-program (list "base64" "--" (namestring filename))
                               :output :string)))
    (remove-if (lambda (c) (member c '(#\Newline #\Return #\Space #\Tab))) raw)))

(defun build-input-files-json (files)
  "Build input_files JSON array from list of filenames or (filepath . preserve-path) pairs"
  (if (null files)
      ""
      (format nil ",\"input_files\":[~{~a~^,~}]"
              (mapcar (lambda (entry)
                        (let* ((f (if (consp entry) (car entry) entry))
                               (preserve-path (if (consp entry) (cdr entry) nil))
                               (fname (if preserve-path f (file-namestring f)))
                               (content (base64-encode-file f)))
                          (format nil "{\"filename\":\"~a\",\"content\":\"~a\"}"
                                  (escape-json fname) content)))
                      files))))

(defparameter *curl-max-time* "120"
  "Seconds before a non-streaming curl call gives up (curl --max-time).")

(defun write-temp-file (data)
  "Write DATA to a fresh mkstemp file (0600, O_EXCL); callers delete it in unwind-protect."
  (let ((tmp-file (make-private-temp-path "body")))
    (handler-bind ((error (lambda (c) (declare (ignore c))
                            (when (probe-file tmp-file) (delete-file tmp-file)))))
      (with-open-file (stream tmp-file :direction :output :if-exists :supersede)
        (write-string data stream)))
    tmp-file))

(defun delete-temp-file (path)
  "Remove a temp file made by write-temp-file / make-private-temp-path, if present."
  (when (and path (probe-file path)) (ignore-errors (delete-file path))))

(defparameter *curl-secret-headers*
  '("authorization:" "x-timestamp:" "x-signature:" "x-sudo-otp:" "x-sudo-challenge:")
  "Headers that must never reach curl's argv (visible via ps / /proc/*/cmdline).")

(defun secret-header-p (h)
  (and (stringp h)
       (some (lambda (p) (and (>= (length h) (length p)) (string-equal p h :end2 (length p))))
             *curl-secret-headers*)))

(defun strip-header-ctl (value)
  "VALUE with every control char (code < 32 or = 127) dropped, so a header
   value can never smuggle CR/LF into extra headers or curl config lines."
  (remove-if (lambda (c) (let ((code (char-code c))) (or (< code 32) (= code 127))))
             (or value "")))

(defun secret-header (text)
  "A secret header for our dedicated header list: a (:secret-header . TEXT)
   cons that call-with-curl-config writes into a private -K config. It is not
   a string, so it can never be launched as a curl argv element by accident."
  (cons :secret-header (strip-header-ctl text)))

(defun secret-header-entry-p (x)
  (and (consp x) (eq (car x) :secret-header)))

(defun curl-config-quote (value)
  "VALUE as a double-quoted curl config string: CR/LF/NUL dropped, backslash and quote escaped."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for c across value
          do (cond ((member (char-code c) '(0 10 13)))
                   ((or (char= c #\\) (char= c #\")) (write-char #\\ out) (write-char c out))
                   (t (write-char c out))))
    (write-char #\" out)))

(defun split-secret-headers (args)
  "Split curl ARGS into (values argv config-text): each -H whose header is in
   *curl-secret-headers* moves into curl config syntax for -K."
  (let ((argv '()) (lines '()))
    (loop while args
          do (let ((a (pop args)))
               (cond ((secret-header-entry-p a)
                      (push (format nil "header = ~a~%" (curl-config-quote (strip-header-ctl (cdr a)))) lines))
                     ((and (equal a "-H") args (secret-header-p (first args)))
                      (push (format nil "header = ~a~%" (curl-config-quote (strip-header-ctl (pop args)))) lines))
                     (t (push a argv)))))
    (values (nreverse argv) (format nil "~{~a~}" (nreverse lines)))))

(defun call-with-curl-config (args fn)
  "Call FN with curl ARGS rewritten so secret headers ride in a 0600 mkstemp
   -K config file (never argv); the file is deleted afterwards whatever happens."
  (multiple-value-bind (argv config) (split-secret-headers args)
    (if (zerop (length config))
        (funcall fn argv)
        (let ((cfg nil))
          (unwind-protect
               (progn
                 (setf cfg (write-temp-file config))
                 (funcall fn (append (list (first argv) "-K" cfg) (rest argv))))
            (delete-temp-file cfg))))))

(defun home-dir ()
  "HOME when set and non-empty, else nil: callers skip ~/.unsandbox entirely
   (no \".\" fallback, and an empty HOME must not turn into /.unsandbox)."
  (let ((h (uiop:getenv "HOME")))
    (if (and h (plusp (length h))) h nil)))

(defun home-accounts-csv ()
  "~/.unsandbox/accounts.csv, or nil when HOME is unset/empty."
  (let ((home (home-dir)))
    (and home (format nil "~a/.unsandbox/accounts.csv" home))))

;; HTTP 402 (payment / credit required) and 429 (rate limited) surface as a
;; structured condition so library callers can react; our CLI prints it cleanly.
(define-condition unsandbox-api-error (error)
  ((status :initarg :status :reader api-error-status)
   (message :initarg :message :reader api-error-message)
   (url :initarg :url :initform nil :reader api-error-url)
   (retry-after :initarg :retry-after :initform nil :reader api-error-retry-after))
  (:report (lambda (c stream)
             (format stream "HTTP ~a: ~a" (api-error-status c) (api-error-message c))
             (when (api-error-url c)
               (format stream " (top up credit: ~a)" (api-error-url c)))
             (when (api-error-retry-after c)
               (format stream " (retry after ~as)" (api-error-retry-after c))))))

(defun print-api-error (e)
  "CLI rendering of an unsandbox-api-error on stderr."
  (format *error-output* "Error: ~a~%" (api-error-message e))
  (when (api-error-url e)
    (format *error-output* "Top up credit: ~a~%" (api-error-url e)))
  (when (api-error-retry-after e)
    (format *error-output* "Retry after ~as~%" (api-error-retry-after e))))

(defun make-private-temp-path (kind)
  "Create an empty 0600 file with an unguessable name via mkstemp(3)
   (O_CREAT|O_EXCL, so never a planted symlink); returns its path string."
  (let ((dir (let ((d (uiop:getenv "TMPDIR"))) (if (and d (plusp (length d))) (string-right-trim "/" d) "/tmp"))))
    (multiple-value-bind (fd path)
        (sb-posix:mkstemp (format nil "~a/un_lisp_~a_XXXXXX" dir kind))
      (sb-posix:close fd)
      (sb-posix:chmod path #o600)
      path)))

(defun parse-curl-headers (text)
  "From a curl -D dump return (status . retry-after-string) of the final response."
  (let ((status 0) (retry nil))
    (dolist (raw (uiop:split-string text :separator '(#\Newline)))
      (let ((line (string-trim '(#\Space #\Tab #\Return) raw)))
        (cond
          ((and (> (length line) 5) (string-equal "HTTP/" line :end2 5))
           (let ((sp (position #\Space line)))
             (setf status (or (and sp (ignore-errors (parse-integer line :start (1+ sp) :junk-allowed t))) 0)
                   retry nil)))
          ((and (> (length line) 12) (string-equal "retry-after:" line :end2 12))
           (setf retry (string-trim '(#\Space #\Tab) (subseq line 12)))))))
    (cons status retry)))

(defun ceiling-seconds (v)
  "Whole seconds (rounded up) from a JSON number (integer or numeric token string)."
  (cond
    ((integerp v) v)
    ((stringp v)
     (let* ((dot (position #\. v))
            (whole (ignore-errors (parse-integer v :end dot)))
            (frac (and dot (find-if (lambda (c) (and (digit-char-p c) (char/= c #\0))) v :start (1+ dot)))))
       (when whole (if frac (1+ whole) whole))))
    (t nil)))

(defparameter *credit-required-errors*
  '("credit_required" "out_of_credit" "payment_required" "insufficient_credit"))

(defun payment-rate-p (status body)
  "True for HTTP 402, 429, or a 403 whose body says credit is required (an
   error in *credit-required-errors*, or a buy_credit_url / fund.card_url / topup_url)."
  (or (member status '(402 429))
      (and (eql status 403)
           (let* ((json (json-parse (or body "")))
                  (nonempty (lambda (v) (and (stringp v) (plusp (length v)) v))))
             (or (member (json-get json "error") *credit-required-errors* :test #'equal)
                 (funcall nonempty (json-get json "buy_credit_url"))
                 (funcall nonempty (json-get (json-get json "fund") "card_url"))
                 (funcall nonempty (json-get json "topup_url")))))))

(defun check-api-http-error (status retry-header body)
  "Signal unsandbox-api-error on HTTP 402 / credit-403 / 429 instead of treating the body as success."
  (when (payment-rate-p status body)
    (let* ((json (json-parse (or body "")))
           (nonempty (lambda (v) (and (stringp v) (plusp (length v)) v)))
           (msg (or (funcall nonempty (json-get json "message"))
                    (funcall nonempty (json-get json "error"))
                    (format nil "HTTP ~a" status)))
           (url (or (funcall nonempty (json-get json "buy_credit_url"))
                    (funcall nonempty (json-get (json-get json "fund") "card_url"))
                    (funcall nonempty (json-get json "topup_url"))))
           (retry (when (= status 429)
                    (or (and retry-header (every #'digit-char-p retry-header) (plusp (length retry-header))
                             (parse-integer retry-header))
                        (ceiling-seconds (json-get json "retry_after_s"))
                        (ceiling-seconds (json-get json "retry_after"))))))
      (error 'unsandbox-api-error :status status :message msg :url url :retry-after retry))))

(defun check-api-http-status (status body)
  "Signal unsandbox-api-error on any non-2xx HTTP status, including status 0
   (network failure / no response). Clock-drift 401s keep their NTP hint."
  (unless (and (integerp status) (<= 200 status 299))
    (when (and (eql status 401) body)
      (check-clock-drift body))
    (let* ((json (json-parse (or body "")))
           (nonempty (lambda (v) (and (stringp v) (plusp (length v)) v)))
           (detail (or (funcall nonempty (json-get json "message"))
                       (funcall nonempty (json-get json "error"))
                       (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or body ""))))
                         (and (plusp (length trimmed))
                              (subseq trimmed 0 (min 500 (length trimmed)))))))
           (msg (if (eql status 0)
                    "HTTP 0: no response from server (network error or timeout)"
                    (if detail
                        (format nil "HTTP ~a: ~a" status detail)
                        (format nil "HTTP ~a" status)))))
      (error 'unsandbox-api-error :status (or status 0) :message msg))))

(defun run-curl (args &key (check-status t))
  "Run curl (never following redirects); signals unsandbox-api-error on 402/credit-403/429.
   With CHECK-STATUS (our default) any other non-2xx status -- including 0 for
   a network failure -- also signals unsandbox-api-error. Status-inspecting
   callers (428 sudo, /keys/validate, key rotation, logs) pass :check-status nil
   and parse the -w status code themselves."
  (let* ((hdr-file (make-private-temp-path "hdr"))
         (output
           (unwind-protect
                (call-with-curl-config
                 args
                 (lambda (argv)
                   (let ((output (with-output-to-string (out)
                                   (let ((process (uiop:launch-program (append (list (first argv) "--connect-timeout" "30"
                                                                                     "--max-time" *curl-max-time*)
                                                                               (rest argv)
                                                                               (list "-D" hdr-file))
                                                                       :output :stream :error-output nil)))
                                     (loop for line = (read-line (uiop:process-info-output process) nil)
                                           while line do (format out "~a~%" line))
                                     (uiop:wait-process process)))))
                     (let ((hdr (parse-curl-headers (or (ignore-errors (read-file hdr-file)) ""))))
                       (check-api-http-error (car hdr) (cdr hdr) output)
                       (when check-status
                         (check-api-http-status (car hdr) output)))
                     output)))
             (when (probe-file hdr-file) (delete-file hdr-file)))))
    output))

(defun check-clock-drift (response)
  "Check if response indicates clock drift error"
  (when (and (search "timestamp" response)
             (or (search "401" response)
                 (search "expired" response)
                 (search "invalid" response)))
    (format t "~aError: Request timestamp expired (must be within 5 minutes of server time)~a~%" *red* *reset*)
    (format t "~aYour computer's clock may have drifted.~a~%" *yellow* *reset*)
    (format t "Check your system time and sync with NTP if needed:~%")
    (format t "  Linux:   sudo ntpdate -s time.nist.gov~%")
    (format t "  macOS:   sudo sntp -sS time.apple.com~%")
    (format t "  Windows: w32tm /resync~a~%" *reset*)
    (uiop:quit 1)))

;; Resource ID validation: IDs are interpolated into URL paths, so only
;; allow [A-Za-z0-9._-], 1-256 chars, and never "..".
(defun validate-resource-id (id)
  "Return ID if it is a safe URL path segment; otherwise print an error and exit 1."
  (if (and (stringp id)
           (plusp (length id))
           (<= (length id) 256)
           (not (search ".." id))
           (every (lambda (c)
                    (or (char<= #\A c #\Z) (char<= #\a c #\z) (char<= #\0 c #\9)
                        (char= c #\.) (char= c #\_) (char= c #\-)))
                  id))
      id
      (progn
        (format *error-output* "~aError: invalid resource ID '~a' (allowed: A-Z a-z 0-9 . _ -, max 256 chars, no '..')~a~%" *red* id *reset*)
        (uiop:quit 1))))

(defun curl-post (api-key endpoint json-data)
  (let ((tmp-file (write-temp-file json-data)))
    (unwind-protect
         (destructuring-bind (public-key secret-key) (get-api-keys)
           (let* ((auth-headers (build-auth-headers public-key secret-key "POST" endpoint json-data))
                  (base-args (list "curl" "-s" "-X" "POST"
                                  (format nil "~a~a" *api-base* endpoint)
                                  "-H" "Content-Type: application/json"))
                  (response (run-curl (append base-args auth-headers (list "--data-binary" (format nil "@~a" tmp-file))))))
             (check-clock-drift response)
             response))
      (delete-temp-file tmp-file))))

(defun curl-get (api-key endpoint)
  (destructuring-bind (public-key secret-key) (get-api-keys)
    (let* ((auth-headers (build-auth-headers public-key secret-key "GET" endpoint ""))
           (base-args (list "curl" "-s"
                           (format nil "~a~a" *api-base* endpoint)))
           (response (run-curl (append base-args auth-headers))))
      (check-clock-drift response)
      response)))

(defun curl-delete (api-key endpoint)
  (destructuring-bind (public-key secret-key) (get-api-keys)
    (let* ((auth-headers (build-auth-headers public-key secret-key "DELETE" endpoint ""))
           (base-args (list "curl" "-s" "-X" "DELETE"
                           (format nil "~a~a" *api-base* endpoint)))
           (response (run-curl (append base-args auth-headers))))
      (check-clock-drift response)
      response)))

(defun run-curl-with-status (args)
  "Run curl and return (response-body . http-code)"
  (call-with-curl-config
   args
   (lambda (argv)
     (with-output-to-string (out)
       (let ((process (uiop:launch-program
                       (append (list (first argv) "--connect-timeout" "30" "--max-time" *curl-max-time*)
                               (rest argv)
                               (list "-w" "\\n%{http_code}"))
                       :output :stream :error-output nil)))
         (loop for line = (read-line (uiop:process-info-output process) nil)
               while line do (format out "~a~%" line))
         (uiop:wait-process process))))))

(defun parse-response-with-status (response)
  "Parse response to extract body and HTTP status code"
  (let* ((lines (remove-if (lambda (s) (zerop (length s)))
                           (uiop:split-string response :separator '(#\Newline))))
         (last-line (car (last lines)))
         (code (ignore-errors (parse-integer last-line))))
    (if code
        (cons (format nil "~{~a~^~%~}" (butlast lines)) code)
        (cons response 0))))

(defun handle-sudo-challenge (response-data public-key secret-key method endpoint body)
  "Handle 428 sudo OTP challenge - prompts user for OTP and retries"
  (let ((challenge-id (parse-json-field response-data "challenge_id")))
    (unless (stdin-tty-p)
      (format *error-output* "~aError: confirmation required but stdin is not a terminal; re-run interactively~a~%" *red* *reset*)
      (uiop:quit 1))
    (format *error-output* "~aConfirmation required. Check your email for a one-time code.~a~%" *yellow* *reset*)
    (format *error-output* "Enter OTP: ")
    (force-output *error-output*)
    (let ((otp (string-trim '(#\Space #\Tab #\Newline #\Return) (read-line))))
      (when (zerop (length otp))
        (format *error-output* "Error: Operation cancelled~%")
        (uiop:quit 1))
      ;; Retry the request with sudo headers
      (let* ((auth-headers (build-auth-headers public-key secret-key method endpoint (or body "")))
             ;; dedicated secret header list: rides the private -K config, never argv
             (sudo-headers (sudo-header-list otp challenge-id))
             (method-args (cond
                           ((string= method "DELETE") (list "-X" "DELETE"))
                           ((string= method "POST") (list "-X" "POST"))
                           (t (list "-X" method))))
             (content-headers (if body (list "-H" "Content-Type: application/json") nil))
             (body-file nil))
        ;; Body travels in a 0600 mkstemp file via --data-binary (never argv, newlines kept)
        (unwind-protect
             (progn
               (when body (setf body-file (write-temp-file body)))
               (let* ((body-args (if body-file (list "--data-binary" (format nil "@~a" body-file)) nil))
                      (all-args (append (list "curl" "-s" "-w" "\\n%{http_code}")
                                        method-args
                                        (list (format nil "~a~a" *api-base* endpoint))
                                        auth-headers
                                        sudo-headers
                                        content-headers
                                        body-args))
                      (response (run-curl all-args :check-status nil))
                      (parsed (parse-response-with-status response))
                      (resp-body (car parsed))
                      (http-code (cdr parsed)))
                 (if (and (>= http-code 200) (< http-code 300))
                     (list t resp-body)
                     (progn
                       (format *error-output* "~aError: HTTP ~a~a~%" *red* http-code *reset*)
                       (format *error-output* "~a~%" resp-body)
                       (list nil resp-body)))))
          (delete-temp-file body-file))))))

(defun curl-delete-with-sudo (api-key endpoint)
  "DELETE request that handles 428 sudo OTP challenge"
  (destructuring-bind (public-key secret-key) (get-api-keys)
    (let* ((auth-headers (build-auth-headers public-key secret-key "DELETE" endpoint ""))
           (base-args (append (list "curl" "-s" "-w" "\\n%{http_code}" "-X" "DELETE"
                                   (format nil "~a~a" *api-base* endpoint))
                             auth-headers))
           (response (run-curl base-args :check-status nil))
           (parsed (parse-response-with-status response))
           (body (car parsed))
           (http-code (cdr parsed)))
      (check-clock-drift body)
      (if (= http-code 428)
          (handle-sudo-challenge body public-key secret-key "DELETE" endpoint nil)
          (list (and (>= http-code 200) (< http-code 300)) body)))))

(defun curl-post-with-sudo (api-key endpoint json-data)
  "POST request that handles 428 sudo OTP challenge"
  (let ((tmp-file (write-temp-file json-data)))
    (unwind-protect
         (destructuring-bind (public-key secret-key) (get-api-keys)
           (let* ((auth-headers (build-auth-headers public-key secret-key "POST" endpoint json-data))
                  (base-args (append (list "curl" "-s" "-w" "\\n%{http_code}" "-X" "POST"
                                          (format nil "~a~a" *api-base* endpoint)
                                          "-H" "Content-Type: application/json")
                                    auth-headers
                                    (list "--data-binary" (format nil "@~a" tmp-file))))
                  (response (run-curl base-args :check-status nil))
                  (parsed (parse-response-with-status response))
                  (body (car parsed))
                  (http-code (cdr parsed)))
             (check-clock-drift body)
             (if (= http-code 428)
                 (handle-sudo-challenge body public-key secret-key "POST" endpoint json-data)
                 (list (and (>= http-code 200) (< http-code 300)) body))))
      (delete-temp-file tmp-file))))

(defun curl-patch (api-key endpoint json-data)
  (let ((tmp-file (write-temp-file json-data)))
    (unwind-protect
         (destructuring-bind (public-key secret-key) (get-api-keys)
           (let* ((auth-headers (build-auth-headers public-key secret-key "PATCH" endpoint json-data))
                  (base-args (list "curl" "-s" "-X" "PATCH"
                                  (format nil "~a~a" *api-base* endpoint)
                                  "-H" "Content-Type: application/json"))
                  (response (run-curl (append base-args auth-headers (list "--data-binary" (format nil "@~a" tmp-file))))))
             (check-clock-drift response)
             response))
      (delete-temp-file tmp-file))))

(defun curl-put (api-key endpoint json-data)
  (let ((tmp-file (write-temp-file json-data)))
    (unwind-protect
         (destructuring-bind (public-key secret-key) (get-api-keys)
           (let* ((auth-headers (build-auth-headers public-key secret-key "PUT" endpoint json-data))
                  (base-args (list "curl" "-s" "-X" "PUT"
                                  (format nil "~a~a" *api-base* endpoint)
                                  "-H" "Content-Type: application/json"))
                  (response (run-curl (append base-args auth-headers (list "--data-binary" (format nil "@~a" tmp-file))))))
             (check-clock-drift response)
             response))
      (delete-temp-file tmp-file))))

(defun service-fork (service-id &key name ports vcpu network (start nil start-supplied-p))
  "Fork an existing service (POST /services/:id/fork). Only given overrides are sent."
  (let* ((valid-id (validate-resource-id service-id))
         (parts nil))
    (when (and name (> (length name) 0))
      (push (format nil "\"name\":\"~a\"" (escape-json name)) parts))
    (when ports
      (push (format nil "\"ports\":[~a]" (ports-csv (format nil "~a" ports))) parts))
    (when vcpu
      (let ((v (if (integerp vcpu) vcpu (parse-vcpu-arg (format nil "~a" vcpu)))))
        (unless (and (integerp v) (<= 1 v 8))
          (format *error-output* "~aError: invalid --vcpu '~a' (expected integer 1-8)~a~%" *red* vcpu *reset*)
          (uiop:quit 1))
        (push (format nil "\"vcpu\":~d" v) parts)))
    (when (and network (> (length network) 0))
      (unless (or (string= network "zerotrust") (string= network "semitrusted"))
        (format *error-output* "~aError: invalid --network '~a' (expected zerotrust or semitrusted)~a~%" *red* network *reset*)
        (uiop:quit 1))
      (push (format nil "\"network_mode\":\"~a\"" network) parts))
    (when start-supplied-p
      (push (format nil "\"start\":~a" (if start "true" "false")) parts))
    (let* ((json (format nil "{~{~a~^,~}}" (nreverse parts)))
           (api-key (get-api-key)))
      (curl-post api-key (format nil "/services/~a/fork" valid-id) json))))

(defun validate-max-unattended (raw)
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline) (format nil "~a" raw)))
         (all-digits (and (> (length s) 0) (every #'digit-char-p s)))
         (n (when all-digits (ignore-errors (parse-integer s :junk-allowed nil)))))
    (unless (and (integerp n) (<= 1 n 100))
      (format *error-output* "~aError: --max-unattended requires an integer 1-100, got: ~a~a~%" *red* raw *reset*)
      (uiop:quit 1))
    n))

(defun service-cron-get (service-id)
  "Get service cron configuration (GET /services/:id/cron)."
  (let* ((valid-id (validate-resource-id service-id))
         (api-key (get-api-key)))
    (curl-get api-key (format nil "/services/~a/cron" valid-id))))

(defun service-cron-set (service-id schedule command &key max-unattended)
  "Set service cron entry (PUT /services/:id/cron)."
  (let ((valid-id (validate-resource-id service-id)))
    (when (zerop (length (string-trim '(#\Space #\Tab #\Return #\Newline) (or schedule ""))))
      (format *error-output* "~aError: --cron-set schedule must not be empty~a~%" *red* *reset*)
      (uiop:quit 1))
    (when (zerop (length (string-trim '(#\Space #\Tab #\Return #\Newline) (or command ""))))
      (format *error-output* "~aError: --cron-set command must not be empty~a~%" *red* *reset*)
      (uiop:quit 1))
    (let* ((max-part (if max-unattended
                         (format nil ",\"max_unattended\":~d" (validate-max-unattended max-unattended))
                         ""))
           (json (format nil "{\"entries\":[{\"schedule\":\"~a\",\"command\":\"~a\"}]~a}"
                         (escape-json schedule) (escape-json command) max-part))
           (api-key (get-api-key)))
      (curl-put api-key (format nil "/services/~a/cron" valid-id) json))))

(defun service-cron-sync (service-id &key max-unattended)
  "Sync service crontab (PUT /services/:id/cron)."
  (let* ((valid-id (validate-resource-id service-id))
         (max-part (if max-unattended
                       (format nil ",\"max_unattended\":~d" (validate-max-unattended max-unattended))
                       ""))
         (json (format nil "{\"sync_crontab\":true~a}" max-part))
         (api-key (get-api-key)))
    (curl-put api-key (format nil "/services/~a/cron" valid-id) json)))

(defun service-cron-clear (service-id)
  "Clear service cron configuration (DELETE /services/:id/cron)."
  (let* ((valid-id (validate-resource-id service-id))
         (api-key (get-api-key)))
    (curl-delete api-key (format nil "/services/~a/cron" valid-id))))

(defun service-domains-update (id mode domains-raw)
  (let* ((valid-id (validate-resource-id id))
         (domains (remove "" (mapcar (lambda (d) (string-trim '(#\Space #\Tab #\Return #\Newline) d))
                                     (uiop:split-string domains-raw :separator '(#\,)))
                          :test #'string=))
         (wire-key (cond
                     ((string= mode "add") "add")
                     ((string= mode "remove") "remove")
                     (t "custom_domains"))))
    (when (and (or (string= mode "add") (string= mode "remove")) (null domains))
      (format *error-output* "~aError: --domains must contain at least one domain~a~%" *red* *reset*)
      (uiop:quit 1))
    (let* ((api-key (get-api-key))
           (json (format nil "{\"~a\":[~{\"~a\"~^,~}]}" wire-key (mapcar #'escape-json domains)))
           (response (curl-put api-key (format nil "/services/~a/domains" valid-id) json)))
      (format t "~a~%" response))))

(defun curl-put-text (api-key endpoint content)
  "PUT request with text/plain content type (for vault)"
  (let ((tmp-file (write-temp-file content)))
    (unwind-protect
         (destructuring-bind (public-key secret-key) (get-api-keys)
           (let* ((auth-headers (build-auth-headers public-key secret-key "PUT" endpoint content))
                  (base-args (list "curl" "-s" "-X" "PUT"
                                  (format nil "~a~a" *api-base* endpoint)
                                  "-H" "Content-Type: text/plain"))
                  (response (run-curl (append base-args auth-headers (list "--data-binary" (format nil "@~a" tmp-file))))))
             (check-clock-drift response)
             response))
      (delete-temp-file tmp-file))))

(defun build-env-content (env-vars env-file)
  "Build env content from list of env vars and env file"
  (let ((lines '()))
    ;; Add env vars
    (dolist (var env-vars)
      (push var lines))
    ;; Add env file contents
    (when (and env-file (probe-file env-file))
      (with-open-file (stream env-file)
        (loop for line = (read-line stream nil)
              while line
              do (let ((trimmed (string-trim '(#\Space #\Tab) line)))
                   (when (and (> (length trimmed) 0)
                             (not (char= (char trimmed 0) #\#)))
                     (push line lines))))))
    (format nil "~{~a~^~%~}" (nreverse lines))))

(defun service-env-status (api-key service-id)
  (format t "~a~%" (curl-get api-key (format nil "/services/~a/env" (validate-resource-id service-id)))))

(defun service-env-set (api-key service-id content)
  (format t "~a~%" (curl-put-text api-key (format nil "/services/~a/env" (validate-resource-id service-id)) content)))

(defun service-env-export (api-key service-id)
  (let* ((response (curl-post api-key (format nil "/services/~a/env/export" (validate-resource-id service-id)) "{}"))
         (content (or (parse-json-field response "env")
                      (parse-json-field response "content"))))
    (when content (format t "~a" content))))

(defun service-env-delete (api-key service-id)
  (curl-delete api-key (format nil "/services/~a/env" (validate-resource-id service-id)))
  (format t "~aVault deleted: ~a~a~%" *green* service-id *reset*))

(defparameter *account-index* nil)

;; --os OS: target OS for execute/session/service, nil = API default (linux)
(defparameter *target-os* nil)

(defun normalize-os (value)
  "Lowercase and validate a target OS. Returns \"linux\" or \"freebsd\", nil on invalid."
  (let ((v (string-downcase (or value ""))))
    (when (member v '("linux" "freebsd") :test #'string=) v)))

(defun os-json ()
  "JSON fragment adding \"os\" to a request body only when --os was given."
  (if *target-os* (format nil ",\"os\":\"~a\"" *target-os*) ""))

;; -n/--network MODE: zerotrust | semitrusted for execute/session/service, nil = API default
(defparameter *network-mode* nil)

;; service --domains a.com,b.com -> "custom_domains":["a.com","b.com"]
(defparameter *service-domains* nil)

(defun domains-json ()
  "JSON fragment adding \"custom_domains\" to a service create body only when --domains was given."
  (let ((domains (remove "" (mapcar (lambda (d) (string-trim '(#\Space #\Tab) d))
                                    (uiop:split-string (or *service-domains* "") :separator '(#\,)))
                         :test #'string=)))
    (if domains
        (format nil ",\"custom_domains\":[~{\"~a\"~^,~}]" (mapcar #'escape-json domains))
        "")))

(defun normalize-network (value)
  "Validate a network mode. Returns \"zerotrust\" or \"semitrusted\", nil on invalid."
  (when (member (or value "") '("zerotrust" "semitrusted") :test #'string=)
    value))

(defun network-json ()
  "JSON fragment adding \"network_mode\" to a request body only when -n/--network was given."
  (if *network-mode* (format nil ",\"network_mode\":\"~a\"" *network-mode*) ""))

(defun load-accounts-csv (path index)
  "Load row INDEX from a CSV file of public_key,secret_key pairs.
   Skips blank lines and lines starting with #. Returns (list pk sk) or nil."
  (when (probe-file path)
    (handler-case
      (with-open-file (stream path)
        (let ((rows nil))
          (loop for line = (read-line stream nil nil)
                while line do
                (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                  (when (and (> (length trimmed) 0)
                             (not (char= (char trimmed 0) #\#)))
                    (let* ((comma-pos (position #\, trimmed))
                           (end-pos (and comma-pos (position #\, trimmed :start (1+ comma-pos)))))
                      ;; public_key,secret_key[,label...] -- only field 2 is the secret
                      (when comma-pos
                        (push (list (string-trim '(#\Space #\Tab) (subseq trimmed 0 comma-pos))
                                    (string-trim '(#\Space #\Tab) (subseq trimmed (1+ comma-pos) end-pos)))
                              rows))))))
          (let ((rows (nreverse rows)))
            (when (and (>= index 0) (< index (length rows)))
              (nth index rows)))))
      (error () nil))))

(defun get-api-keys ()
  (let ((public-key (uiop:getenv "UNSANDBOX_PUBLIC_KEY"))
        (secret-key (uiop:getenv "UNSANDBOX_SECRET_KEY"))
        (api-key (uiop:getenv "UNSANDBOX_API_KEY"))
        (home-csv (home-accounts-csv)))
    (cond
      ;; --account N: load row N from accounts.csv, bypasses env vars
      ((not (null *account-index*))
       (let ((result (or (and home-csv (load-accounts-csv home-csv *account-index*))
                         (load-accounts-csv "./accounts.csv" *account-index*))))
         (or result
             (progn
               (format *error-output* "Error: account ~a not found in accounts.csv~%" *account-index*)
               (uiop:quit 1)))))
      ;; env vars
      ((and public-key secret-key) (list public-key secret-key))
      (api-key (list api-key nil))
      ;; accounts.csv fallback (row 0 or UNSANDBOX_ACCOUNT env var)
      (t
       (let* ((acc-env (uiop:getenv "UNSANDBOX_ACCOUNT"))
              (row-idx (if acc-env
                           (handler-case
                               (let ((n (parse-integer acc-env :junk-allowed nil)))
                                 (if (>= n 0) n 0))
                             (error () 0))
                           0))
              (result (or (and home-csv (load-accounts-csv home-csv row-idx))
                          (load-accounts-csv "./accounts.csv" row-idx))))
         (or result
             (progn
               (format *error-output* "Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set (or UNSANDBOX_API_KEY for backwards compat)~%")
               (uiop:quit 1))))))))

(defun get-api-key ()
  (first (get-api-keys)))

;; SHA-256 in pure Lisp (FIPS 180-4). Signing stays in-process, so no
;; subprocess ever sees the secret on its command line.
(defparameter +sha256-k+
  (coerce '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
            #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
            #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
            #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
            #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
            #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
            #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
            #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
          'vector))

(defun sha256-octets (msg)
  "SHA-256 of octet vector MSG; returns the 32-byte raw digest."
  (flet ((u32 (x) (logand x #xFFFFFFFF))
         (rotr (x n) (logand (logior (ash x (- n)) (ash x (- 32 n))) #xFFFFFFFF)))
    (let* ((len (length msg))
           (r (mod (+ len 9) 64))
           (total (+ len 9 (if (zerop r) 0 (- 64 r))))
           (buf (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
           (h (vector #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                      #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
           (w (make-array 64 :initial-element 0))
           (bitlen (* len 8)))
      (replace buf msg)
      (setf (aref buf len) #x80)
      (dotimes (i 8)
        (setf (aref buf (- total 1 i)) (ldb (byte 8 (* 8 i)) bitlen)))
      (loop for off from 0 below total by 64 do
        (dotimes (i 16)
          (let ((p (+ off (* 4 i))))
            (setf (aref w i) (logior (ash (aref buf p) 24) (ash (aref buf (+ p 1)) 16)
                                     (ash (aref buf (+ p 2)) 8) (aref buf (+ p 3))))))
        (loop for i from 16 below 64 do
          (let* ((x (aref w (- i 15)))
                 (y (aref w (- i 2)))
                 (s0 (logxor (rotr x 7) (rotr x 18) (ash x -3)))
                 (s1 (logxor (rotr y 17) (rotr y 19) (ash y -10))))
            (setf (aref w i) (u32 (+ (aref w (- i 16)) s0 (aref w (- i 7)) s1)))))
        (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
              (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
          (dotimes (i 64)
            (let* ((s1 (logxor (rotr e 6) (rotr e 11) (rotr e 25)))
                   (ch (logxor (logand e f) (logand (u32 (lognot e)) g)))
                   (t1 (u32 (+ hh s1 ch (aref +sha256-k+ i) (aref w i))))
                   (s0 (logxor (rotr a 2) (rotr a 13) (rotr a 22)))
                   (maj (logxor (logand a b) (logand a c) (logand b c)))
                   (t2 (u32 (+ s0 maj))))
              (setf hh g g f f e e (u32 (+ d t1)) d c c b b a a (u32 (+ t1 t2)))))
          (loop for v in (list a b c d e f g hh)
                for i from 0
                do (setf (aref h i) (u32 (+ (aref h i) v))))))
      (let ((out (make-array 32 :element-type '(unsigned-byte 8))))
        (dotimes (i 8 out)
          (dotimes (j 4)
            (setf (aref out (+ (* 4 i) j)) (ldb (byte 8 (- 24 (* 8 j))) (aref h i)))))))))

(defun hmac-sha256 (secret message)
  "Compute HMAC-SHA256 (RFC 2104) in-process; returns lowercase hex."
  (let* ((k0 (sb-ext:string-to-octets secret :external-format :utf-8))
         (k1 (if (> (length k0) 64) (sha256-octets k0) k0))
         (key (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace key k1)
    (flet ((pad-key (pad)
             (map '(vector (unsigned-byte 8)) (lambda (b) (logxor b pad)) key)))
      (let* ((inner (sha256-octets
                     (concatenate '(vector (unsigned-byte 8)) (pad-key #x36)
                                  (sb-ext:string-to-octets message :external-format :utf-8))))
             (mac (sha256-octets (concatenate '(vector (unsigned-byte 8)) (pad-key #x5c) inner))))
        (format nil "~(~{~2,'0x~}~)" (coerce mac 'list))))))

(defun make-signature (secret-key timestamp method path body)
  ;; The server verifies against the request path without the query string
  ;; (conn.request_path), so sign only the part before '?'.
  (let ((message (format nil "~a:~a:~a:~a" timestamp method
                         (subseq path 0 (or (position #\? path) (length path))) body)))
    (hmac-sha256 secret-key message)))

(defun build-auth-headers (public-key secret-key method path body)
  (if secret-key
      (let* ((timestamp (write-to-string (- (get-universal-time) 2208988800)))
             (signature (make-signature secret-key timestamp method path body)))
        (list (secret-header (format nil "Authorization: Bearer ~a" (strip-header-ctl public-key)))
              (secret-header (format nil "X-Timestamp: ~a" timestamp))
              (secret-header (format nil "X-Signature: ~a" signature))))
      (list (secret-header (format nil "Authorization: Bearer ~a" (strip-header-ctl public-key))))))

(defun sudo-header-list (otp challenge-id)
  "X-Sudo-OTP / X-Sudo-Challenge as a dedicated secret header list (control
   chars stripped) for run-curl's private -K config; never argv."
  (list (secret-header (format nil "X-Sudo-OTP: ~a" (strip-header-ctl otp)))
        (secret-header (format nil "X-Sudo-Challenge: ~a" (strip-header-ctl challenge-id)))))

(defun execute-cmd (file &key artifacts output-dir input-files)
  "Execute FILE via POST /execute. ARTIFACTS (-a) sends return_artifact:true;
   OUTPUT-DIR (-o DIR) implies -a. An HTTP 202 job_id is polled to completion.
   Prints stdout/stderr, saves artifacts, and exits with our remote exit_code
   (or 1 when any artifact could not be saved)."
  (let* ((api-key (get-api-key))
         (ext (get-extension file))
         (language (detect-language file))
         (want-artifacts (or artifacts output-dir)))
    (unless language
      (format *error-output* "Error: Unknown extension: ~a~%" ext)
      (uiop:quit 1))
    (let* ((code (read-file file))
           (input-files-json (build-input-files-json input-files))
           (json (format nil "{\"language\":\"~a\",\"code\":\"~a\"~a~a~a~a}"
                         language (escape-json code) input-files-json (os-json) (network-json)
                         (if want-artifacts ",\"return_artifact\":true" "")))
           (response (curl-post api-key "/execute" json))
           (parsed (json-parse response))
           (job-id (json-get parsed "job_id"))
           (status (json-get parsed "status")))
      (unless (and (consp parsed) (eq (car parsed) :obj))
        (format *error-output* "~aError: unexpected execute response: ~a~a~%" *red* response *reset*)
        (uiop:quit 1))
      ;; HTTP 202: our API queued our job and returned only a job_id -- poll it
      (when (and (stringp job-id)
                 (or (member status '("pending" "running" "queued") :test #'equal)
                     (and (null (json-get parsed "stdout"))
                          (null (json-get parsed "exit_code")))))
        (setf parsed (wait-for-job api-key job-id)))
      (print-exec-result parsed
                         (and want-artifacts
                              (lambda ()
                                (save-artifacts (job-result-field parsed "artifacts") output-dir)))))))

(defun parse-vcpu-arg (raw)
  "Validate a --vcpu value (integer 1..8) and return it, or exit 1."
  (let ((parsed (and (stringp raw)
                     (plusp (length raw))
                     (every #'digit-char-p raw)
                     (ignore-errors (parse-integer raw :junk-allowed nil)))))
    (if (and (integerp parsed) (>= parsed 1) (<= parsed 8))
        parsed
        (progn
          (format *error-output* "~aError: --vcpu must be between 1 and 8~a~%" *red* *reset*)
          (uiop:quit 1)))))

(defun session-cmd (action id shell input-files &optional vcpu multiplexer)
  (let ((api-key (get-api-key)))
    (cond
      ((string= action "list")
       (format t "~a~%" (curl-get api-key "/sessions")))
      ((string= action "kill")
       (curl-delete api-key (format nil "/sessions/~a" (validate-resource-id id)))
       (format t "~aSession terminated: ~a~a~%" *green* id *reset*))
      ((string= action "freeze")
       (curl-post api-key (format nil "/sessions/~a/freeze" (validate-resource-id id)) "{}")
       (format t "~aSession frozen: ~a~a~%" *green* id *reset*))
      ((string= action "unfreeze")
       (curl-post api-key (format nil "/sessions/~a/unfreeze" (validate-resource-id id)) "{}")
       (format t "~aSession unfreezing: ~a~a~%" *green* id *reset*))
      (t
        (let* ((sh (or shell "bash"))
               (vcpu-json (if vcpu (format nil ",\"vcpu\":~d" vcpu) ""))
               (multiplexer-json (if (and (stringp multiplexer) (plusp (length multiplexer)))
                                     (format nil ",\"multiplexer\":\"~a\"" (escape-json multiplexer))
                                     ""))
               (input-files-json (build-input-files-json input-files))
               (json (format nil "{\"shell\":\"~a\"~a~a~a~a~a}" (escape-json sh) (os-json) (network-json) vcpu-json multiplexer-json input-files-json))
               (response (curl-post api-key "/sessions" json))
               (session-id (or (parse-json-field response "session_id")
                               (parse-json-field response "id"))))
          (format t "~aSession created (WebSocket required)~a~%" *yellow* *reset*)
          (when session-id
            (format t "Session ID: ~a~%" session-id))
          (format t "~a~%" response))))))

(defun service-cmd (action id name ports bootstrap bootstrap-file service-type input-files env-vars env-file &optional vcpu unfreeze-on-demand)
  (let ((api-key (get-api-key)))
    (cond
      ((string= action "list")
       (format t "~a~%" (curl-get api-key "/services")))
      ((string= action "info")
       (format t "~a~%" (curl-get api-key (format nil "/services/~a" (validate-resource-id id)))))
      ((string= action "logs")
       (format t "~a~%" (curl-get api-key (format nil "/services/~a/logs?all=true" (validate-resource-id id)))))
      ((string= action "tail")
       (format t "~a~%" (curl-get api-key (format nil "/services/~a/logs" (validate-resource-id id)))))
      ((string= action "sleep")
       (curl-post api-key (format nil "/services/~a/freeze" (validate-resource-id id)) "{}")
       (format t "~aService frozen: ~a~a~%" *green* id *reset*))
      ((string= action "wake")
       (curl-post api-key (format nil "/services/~a/unfreeze" (validate-resource-id id)) "{}")
       (format t "~aService unfreezing: ~a~a~%" *green* id *reset*))
      ((string= action "destroy")
       (let ((result (curl-delete-with-sudo api-key (format nil "/services/~a" (validate-resource-id id)))))
         (if (first result)
             (format t "~aService destroyed: ~a~a~%" *green* id *reset*)
             (progn
               (format *error-output* "~aError destroying service~a~%" *red* *reset*)
               (uiop:quit 1)))))
      ((string= action "redeploy")
       (when id
         (let ((parts nil))
           (when bootstrap
             (push (format nil "\"bootstrap\":\"~a\"" (escape-json bootstrap)) parts))
           (when bootstrap-file
             (unless (probe-file bootstrap-file)
               (format *error-output* "~aError: Bootstrap file not found: ~a~a~%" *red* bootstrap-file *reset*)
               (uiop:quit 1))
             (push (format nil "\"bootstrap_content\":\"~a\"" (escape-json (read-file bootstrap-file))) parts))
           (let ((input-files-json (build-input-files-json input-files)))
             (when (plusp (length input-files-json))
               (push (subseq input-files-json 1) parts)))
           (let ((json (format nil "{~{~a~^,~}}" (nreverse parts))))
             (curl-post api-key (format nil "/services/~a/redeploy" (validate-resource-id id)) json)
             (format t "~aService redeploying: ~a~a~%" *green* id *reset*)))))
      ((string= action "resize")
       (if (or (null service-type) (string= service-type ""))
           (progn
             (format *error-output* "~aError: --resize requires --vcpu N (1-8)~a~%" *red* *reset*)
             (uiop:quit 1))
           (let* ((vcpu (let ((v (parse-integer service-type :junk-allowed t)))
                          (if (and (integerp v) (plusp v))
                              v
                              (progn
                                (format *error-output* "~aError: invalid vcpu '~a' (expected a positive integer)~a~%" *red* service-type *reset*)
                                (uiop:quit 1)))))
                  (ram (* vcpu 2))
                  (json (format nil "{\"vcpu\":~a}" vcpu)))
             (curl-patch api-key (format nil "/services/~a" (validate-resource-id id)) json)
             (format t "~aService resized to ~a vCPU, ~a GB RAM~a~%" *green* vcpu ram *reset*))))
      ((string= action "set-unfreeze-on-demand")
       (if (or (null id) (zerop (length id)) (null service-type) (zerop (length service-type)))
           (progn
             (format *error-output* "~aError: --set-unfreeze-on-demand requires <service_id> <true|false>~a~%" *red* *reset*)
             (uiop:quit 1))
           (let* ((lower (string-downcase service-type))
                  (enabled (cond
                             ((or (string= lower "true") (string= lower "1")) t)
                             ((or (string= lower "false") (string= lower "0")) nil)
                             (t
                              (format *error-output* "~aError: --set-unfreeze-on-demand requires true or false, got: ~a~a~%" *red* service-type *reset*)
                              (uiop:quit 1))))
                  (json (format nil "{\"unfreeze_on_demand\":~a}" (if enabled "true" "false"))))
             (curl-patch api-key (format nil "/services/~a" (validate-resource-id id)) json)
             (format t "~aService unfreeze_on_demand set to ~a: ~a~a~%" *green* (if enabled "true" "false") id *reset*))))
      ((string= action "set-show-freeze-page")
       (let* ((enabled (string= service-type "true"))
              (json (format nil "{\"show_freeze_page\":~a}" (if enabled "true" "false"))))
         (curl-patch api-key (format nil "/services/~a" (validate-resource-id id)) json)
         (format t "~aService show_freeze_page set to ~a: ~a~a~%" *green* (if enabled "true" "false") id *reset*)))
      ((string= action "execute")
       (when (and id bootstrap)
         (let* ((json (format nil "{\"command\":\"~a\"}" (escape-json bootstrap)))
                (response (curl-post api-key (format nil "/services/~a/execute" (validate-resource-id id)) json))
                (parsed (json-parse response))
                (job-id (json-get parsed "job_id")))
           (cond
             ;; HTTP 202: only a job_id came back, so poll our job to completion
             ((and (stringp job-id) (null (json-get parsed "stdout")))
              (print-exec-result (wait-for-job api-key job-id)))
             ((or (json-get parsed "stdout") (json-get parsed "stderr") (json-get parsed "exit_code"))
              (print-exec-result parsed))
             (t
              (format *error-output* "~aError: unexpected service execute response: ~a~a~%" *red* response *reset*)
              (uiop:quit 1))))))
      ((string= action "dump-bootstrap")
       (when id
         (format *error-output* "Fetching bootstrap script from ~a...~%" id)
         (let* ((json "{\"command\":\"cat /tmp/bootstrap.sh\"}")
                (response (curl-post api-key (format nil "/services/~a/execute" (validate-resource-id id)) json))
                (parsed (json-parse response))
                (job-id (json-get parsed "job_id"))
                (stdout-val
                  (if (and (stringp job-id) (null (json-get parsed "stdout")))
                      ;; HTTP 202: only a job_id came back, so poll our job to completion
                      (let* ((job (wait-for-job api-key job-id))
                             (status (json-get job "status")))
                        (unless (equal status "completed")
                          (format *error-output* "~aError: bootstrap fetch job ~a ended with status ~a~a~%"
                                  *red* job-id status *reset*)
                          (uiop:quit 1))
                        (job-result-field job "stdout"))
                      (parse-json-field response "stdout"))))
           (if (and (stringp stdout-val) (plusp (length stdout-val)))
               (if service-type
                   (progn
                     (write-private-file service-type stdout-val #o700)
                     (format t "Bootstrap saved to ~a~%" service-type))
                   (format t "~a" stdout-val))
               (progn
                 (format *error-output* "~aError: Failed to fetch bootstrap (service not running or no bootstrap file)~a~%" *red* *reset*)
                 (uiop:quit 1))))))
      ;; Vault commands
      ((string= action "env-status")
       (service-env-status api-key id))
      ((string= action "env-set")
       (let ((content (build-env-content env-vars env-file)))
         (if (> (length content) 0)
             (service-env-set api-key id content)
             (progn
               (format *error-output* "~aError: No environment variables to set~a~%" *red* *reset*)
               (uiop:quit 1)))))
      ((string= action "env-export")
       (service-env-export api-key id))
      ((string= action "env-delete")
       (service-env-delete api-key id))
      ;; Create service
      ((and (string= action "create") name)
       (let* ((ports-json (if ports (format nil ",\"ports\":[~a]" (ports-csv ports)) ""))
              (bootstrap-json (if bootstrap (format nil ",\"bootstrap\":\"~a\"" (escape-json bootstrap)) ""))
              (bootstrap-content-json (if bootstrap-file
                                          (format nil ",\"bootstrap_content\":\"~a\"" (escape-json (read-file bootstrap-file)))
                                          ""))
              (type-json (if service-type (format nil ",\"service_type\":\"~a\"" (escape-json service-type)) ""))
              (vcpu-json (if vcpu (format nil ",\"vcpu\":~d" vcpu) ""))
              (unfreeze-on-demand-json (if unfreeze-on-demand ",\"unfreeze_on_demand\":true" ""))
              (input-files-json (build-input-files-json input-files))
              (json (format nil "{\"name\":\"~a\"~a~a~a~a~a~a~a~a~a~a}" (escape-json name) ports-json bootstrap-json bootstrap-content-json type-json vcpu-json (domains-json) (os-json) (network-json) unfreeze-on-demand-json input-files-json))
              (response (curl-post api-key "/services" json))
              (service-id (or (parse-json-field response "service_id")
                              (parse-json-field response "id"))))
         (format t "~aService created~a~%" *green* *reset*)
         (when service-id
           (format t "Service ID: ~a~%" service-id))
         (format t "~a~%" response)
         ;; Auto-set vault if env vars were provided
         (let ((env-content (build-env-content env-vars env-file)))
           (when (and service-id (> (length env-content) 0))
             (format t "~aSetting vault for service...~a~%" *yellow* *reset*)
             (service-env-set api-key service-id env-content)))))
      (t
        (format t "Error: --name required to create service, or use env subcommand~%")
        (uiop:quit 1)))))

(defun parse-json-field (json field)
  "Escape-aware JSON field extractor returning a string for string/number/bool values, or nil."
  (when (and (stringp json) (stringp field))
    (let* ((parsed (json-parse json))
           (val (json-get parsed field)))
      (cond
        ((stringp val) val)
        ((numberp val) (format nil "~a" val))
        ((eq val :true) "true")
        ((eq val :false) "false")
        (t nil)))))

(defun safe-browser-url-p (url)
  "True only for http(s)://HOST... with a non-empty host not starting with '-'
   and no whitespace or control characters anywhere."
  (and (stringp url)
       (notany (lambda (c) (or (<= (char-code c) 32) (= (char-code c) 127))) url)
       (let ((rest (cond ((and (> (length url) 8) (string-equal "https://" url :end2 8)) (subseq url 8))
                         ((and (> (length url) 7) (string-equal "http://" url :end2 7)) (subseq url 7)))))
         (and rest
              (plusp (length rest))
              (not (find (char rest 0) "-/?#@:"))))))

(defun open-browser (url)
  "Open URL in default browser (argv list, no shell; http(s) URLs only)"
  (if (safe-browser-url-p url)
      (uiop:run-program (list "xdg-open" url) :ignore-error-status t)
      (progn (format *error-output* "Error: Refusing to open unsafe URL~%") nil)))

(defun json-int-field (json field)
  "Integer value of FIELD in JSON, or nil."
  (let ((raw (parse-json-field json field)))
    (when raw (ignore-errors (parse-integer raw :junk-allowed t)))))

(defun validate-key (buy-credit-flag)
  "un key: POST /keys/validate (empty body, signed); display per CLI_SPEC.md."
  (destructuring-bind (public-key secret-key) (get-api-keys)
    (when buy-credit-flag
      ;; --buy-credit: open our portal's buy credit page
      (let ((url (format nil "~a/buy-credit?key=~a" *portal-base* (url-encode public-key))))
        (format t "Opening buy credit page in browser...~%")
        (format t "If browser doesn't open, visit: ~a~%" url)
        (finish-output)
        (ignore-errors (open-browser url)))
      (return-from validate-key))
    (let* ((result (parse-response-with-status
                    (run-curl (append (list "curl" "-s" "-w" "\\n%{http_code}" "-X" "POST"
                                            (format nil "~a/keys/validate" *api-base*)
                                            "-H" "Content-Type: application/json")
                                      (build-auth-headers public-key secret-key "POST" "/keys/validate" ""))
                              :check-status nil)))
           (response (car result))
           (code (cdr result))
           (state nil)
           (reason nil))
      (cond
        ((= code 200)
         (setf state (or (parse-json-field response "status")
                         (if (equal (parse-json-field response "valid") "true") "active" "invalid"))
               reason (format nil "status ~a" state)))
        ((= code 401)
         (let ((err (or (parse-json-field response "error") "unauthorized")))
           (setf reason err
                 state (cond ((member err '(":expired" "expired") :test #'string=) "expired")
                             ((member err '(":suspended" "suspended") :test #'string=) "suspended")
                             (t "invalid")))))
        ((= code 0)
         (format *error-output* "~aError: request to ~a/keys/validate failed~a~%" *red* *api-base* *reset*)
         (uiop:quit 1))
        (t
         (format *error-output* "~aError: HTTP ~a ~a~a~%" *red* code
                 (or (parse-json-field response "error") (parse-json-field response "message") "") *reset*)
         (uiop:quit 4)))
      (cond
        ((string= state "active")
         (let* ((tier (json-int-field response "tier"))
                ;; Billing (ticket #155): "billing" wins; else derive from deprecated
                ;; "tier" (-1 free, 0 demo, other credit). Tier itself is never printed.
                (billing-raw (parse-json-field response "billing"))
                (billing (cond ((and billing-raw (plusp (length billing-raw))) billing-raw)
                               ((null tier) "N/A")
                               ((= tier -1) "free")
                               ((= tier 0) "demo")
                               (t "credit")))
                (concurrency (json-int-field response "concurrency"))
                (credit (when (string= billing "credit")
                          (parse-json-field response "credit_balance_usd")))
                (status (parse-json-field response "status"))
                (vt (json-int-field response "valid_through"))
                (expires "N/A")
                (remaining "N/A"))
           (when vt
             (let* ((secs (floor vt 1000))
                    (left (- secs (- (get-universal-time) 2208988800))))
               (multiple-value-bind (sec min hour day mon year)
                   (decode-universal-time (+ secs 2208988800) 0)
                 (setf expires (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" year mon day hour min sec)))
               (setf remaining
                     (if (<= left 0)
                         "expired"
                         (format nil "~ad ~ah ~am" (floor left 86400) (floor (mod left 86400) 3600)
                                 (floor (mod left 3600) 60))))))
           (format t "~aValid~a~%" *green* *reset*)
           (format t "Public Key: ~a~%" public-key)
           (format t "Billing: ~a~%" billing)
           (format t "Concurrency: ~a~%" (or concurrency "N/A"))
           (when credit (format t "Credit: $~a~%" credit))
           (format t "Status: ~a~%" (or status "N/A"))
           (format t "Expires: ~a~%" expires)
           (format t "Time Remaining: ~a~%" remaining)))
        ((string= state "expired")
         (format t "~aExpired~a~%" *red* *reset*)
         (format t "Public Key: ~a~%" public-key)
         (format t "~aTo buy credit: Visit ~a/buy-credit?key=~a~a~%" *yellow* *portal-base* (url-encode public-key) *reset*)
         (finish-output)
         (uiop:quit 3))
        ((string= state "suspended")
         (format t "~aSuspended~a~%" *red* *reset*)
         (format t "Public Key: ~a~%" public-key)
         (finish-output)
         (uiop:quit 3))
        (t
         (format t "~aInvalid~a~%" *red* *reset*)
         (format t "Public Key: ~a~%" public-key)
         (format t "Reason: ~a~%" reason)
         (finish-output)
         (uiop:quit 3))))))

(defun key-cmd (buy-credit-flag)
  (validate-key buy-credit-flag))

;; ---------------------------------------------------------------------------
;; un key --rotate [--otp CODE]  (see CLI_SPEC.md)
;; ---------------------------------------------------------------------------

(defun credentials-csv-path ()
  "The accounts.csv our credentials came from, or nil (env vars). Mirrors get-api-keys tiers."
  (let ((home-csv (home-accounts-csv)))
    (flet ((find-csv (idx)
             (loop for path in (remove nil (list home-csv "./accounts.csv"))
                   when (load-accounts-csv path idx) return path)))
      (cond
        ((not (null *account-index*)) (find-csv *account-index*))
        ((and (uiop:getenv "UNSANDBOX_PUBLIC_KEY") (uiop:getenv "UNSANDBOX_SECRET_KEY")) nil)
        ((uiop:getenv "UNSANDBOX_API_KEY") nil)
        (t (let* ((acc-env (uiop:getenv "UNSANDBOX_ACCOUNT"))
                  (row-idx (if acc-env
                               (handler-case
                                   (let ((n (parse-integer acc-env :junk-allowed nil)))
                                     (if (>= n 0) n 0))
                                 (error () 0))
                               0)))
             (find-csv row-idx)))))))

(defvar *private-file-random-state* (make-random-state t))

(defun write-private-file (path content &optional (mode #o600))
  "Atomically write CONTENT to PATH (default mode 0600). Refuses a symlink at
   PATH (dangling ones too), creates a random O_CREAT|O_EXCL temp in the same
   directory, writes, then rename(2)s it over PATH. On error the temp is removed
   and the error re-signalled."
  (let ((path (namestring path)))
    (handler-case
        (let ((st (sb-posix:lstat path)))
          (when (sb-posix:s-islnk (sb-posix:stat-mode st))
            (error "Refusing to write ~a: it is a symlink" path)))
      (sb-posix:syscall-error (c)
        (unless (eql (sb-posix:syscall-errno c) sb-posix:enoent)
          (error c))))
    (let ((fd nil) (tmp nil) (done nil))
      (loop for attempt from 1 to 8 do
        (setf tmp (format nil "~a.~a.~36r.tmp" path (sb-posix:getpid)
                          (random (expt 2 62) *private-file-random-state*)))
        (handler-case
            (progn
              (setf fd (sb-posix:open tmp (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly) #o600))
              (return))
          (sb-posix:syscall-error (c)
            (unless (and (eql (sb-posix:syscall-errno c) sb-posix:eexist) (< attempt 8))
              (error c)))))
      (unwind-protect
           (let ((stream (sb-sys:make-fd-stream fd :output t :external-format :utf-8 :buffering :full)))
             (setf fd nil) ; closing the stream closes the fd
             (unwind-protect
                  (progn
                    (write-string content stream)
                    (finish-output stream))
               (close stream))
             (sb-posix:chmod tmp mode)
             (sb-posix:rename tmp path)
             (setf done t))
        (when fd (ignore-errors (sb-posix:close fd)))
        (unless done (ignore-errors (sb-posix:unlink tmp)))))))

(defun symlink-path-p (path)
  "True when PATH itself (not its target) is a symlink, dangling ones included.
   Uses lstat(2), so it never follows the link. Missing PATH is not a symlink."
  (handler-case
      (sb-posix:s-islnk (sb-posix:stat-mode (sb-posix:lstat (namestring path))))
    (sb-posix:syscall-error (c)
      (if (eql (sb-posix:syscall-errno c) sb-posix:enoent)
          nil
          (error c)))))

(defun rewrite-accounts-csv (path public-key new-secret)
  "Replace the secret on the line whose first field is PUBLIC-KEY. Every other line,
   field, comment and the order stay as they are. Temp file (0600) + rename.
   Refuses a symlinked PATH (returns NIL so our caller prints the new secret
   instead of losing it): never read through or rewrite a link target."
  (when (symlink-path-p path)
    (format *error-output* "Warning: ~a is a symlink; not rewriting it~%" path)
    (return-from rewrite-accounts-csv nil))
  (let* ((lines (uiop:split-string (read-file path) :separator '(#\Newline)))
         (changed nil)
         (new-lines
           (mapcar (lambda (line)
                     (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                       (if (or changed (zerop (length trimmed)) (char= (char trimmed 0) #\#))
                           line
                           (let ((fields (uiop:split-string line :separator '(#\,))))
                             (if (and (>= (length fields) 2)
                                      (string= (string-trim '(#\Space #\Tab) (first fields)) public-key))
                                 (progn (setf changed t)
                                        (setf (second fields) new-secret)
                                        (format nil "~{~a~^,~}" fields))
                                 line)))))
                   lines)))
    (when changed
      (write-private-file path (format nil "~{~a~^~%~}" new-lines)))
    changed))

(defun stdin-tty-p ()
  (let ((r (ignore-errors (sb-unix:unix-isatty 0))))
    (and r (not (eql r 0)))))

(defun rotate-post (public-key secret-key otp challenge)
  "POST /keys/self/rotate-secret, body {}. Returns (body . http-code) and, as a
   second value, the unsandbox-api-error (402 / credit-403 / 429, with its
   Retry-After and buy-credit URL) so key-rotate-cmd handles our OTP challenge
   file before reporting it.
   OTP + challenge headers (control chars stripped) ride run-curl's private
   0600 -K config with the auth headers, never a command line."
  (let* ((endpoint "/keys/self/rotate-secret")
         (body "{}")
         (auth-headers (build-auth-headers public-key secret-key "POST" endpoint body))
         (sudo-headers (when otp (sudo-header-list otp challenge)))
         (body-file nil))
    (unwind-protect
         (progn
           (setf body-file (write-temp-file body))
           (handler-case
               (parse-response-with-status
                (run-curl (append (list "curl" "-s" "-w" "\\n%{http_code}" "-X" "POST"
                                        (format nil "~a~a" *api-base* endpoint)
                                        "-H" "Content-Type: application/json")
                                  auth-headers
                                  sudo-headers
                                  (list "--data-binary" (format nil "@~a" body-file)))
                          :check-status nil))
             (unsandbox-api-error (e)
               (values (cons "" (api-error-status e)) e))))
      (delete-temp-file body-file))))

(defun rotate-fail (resp-body http-code)
  (let ((err (parse-json-field resp-body "error"))
        (msg (parse-json-field resp-body "message")))
    (cond
      ((and (= http-code 403) (equal err "email_required"))
       (format *error-output* "Error: this key has no email; add one or use POST /keys/recover~%")
       (uiop:quit 3))
      ((= http-code 401)
       (format *error-output* "Error: authentication failed~%")
       (uiop:quit 3))
      (t
       (format *error-output* "Error: ~a~%" (or msg err (format nil "HTTP ~a" http-code)))
       (uiop:quit 4)))))

(defun key-rotate-cmd (otp-arg)
  (destructuring-bind (public-key secret-key) (get-api-keys)
    (let* ((home (or (home-dir)
                     (progn
                       (format *error-output* "Error: HOME is not set; cannot locate ~~/.unsandbox for the rotation challenge~%")
                       (uiop:quit 1))))
           (unsandbox-dir (format nil "~a/.unsandbox/" home))
           (digest (string-trim '(#\Space #\Tab #\Newline #\Return)
                                (uiop:run-program (list "sha256sum") :output :string
                                                  :input (make-string-input-stream public-key))))
           (challenge-file (format nil "~arotate-~a.challenge" unsandbox-dir (subseq digest 0 16)))
           (result nil)
           (api-err nil))
      (if otp-arg
          (let ((challenge (and (progn
                                  (when (symlink-path-p challenge-file)
                                    (format *error-output* "Error: refusing to read ~a: it is a symlink~%" challenge-file)
                                    (uiop:quit 2))
                                  (probe-file challenge-file))
                                (string-trim '(#\Space #\Tab #\Newline #\Return) (read-file challenge-file)))))
            (unless challenge
              (format *error-output* "Error: no rotation in progress; run: un key --rotate~%")
              (uiop:quit 2))
            (multiple-value-setq (result api-err)
              (rotate-post public-key secret-key
                           (string-trim '(#\Space #\Tab #\Newline #\Return) otp-arg) challenge))
            ;; Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx so
            ;; a mistyped code or a rate limit can be retried.
            (let ((code (cdr result)))
              (when (and (or (<= 200 code 299) (= code 404) (= code 410))
                         (probe-file challenge-file))
                (delete-file challenge-file))))
          (progn
            (multiple-value-setq (result api-err) (rotate-post public-key secret-key nil nil))
            (when (= (cdr result) 428)
              (let ((challenge (or (parse-json-field (car result) "challenge_id") "")))
                (if (stdin-tty-p)
                    (progn
                      (format *error-output* "One-time code emailed to the key owner.~%Code: ")
                      (force-output *error-output*)
                      (let ((otp (string-trim '(#\Space #\Tab #\Newline #\Return)
                                              (or (read-line *standard-input* nil) ""))))
                        (when (zerop (length otp))
                          (format *error-output* "Error: cancelled~%")
                          (uiop:quit 1))
                        (multiple-value-setq (result api-err)
                          (rotate-post public-key secret-key otp challenge))))
                    (progn
                      (ensure-directories-exist unsandbox-dir)
                      (sb-posix:chmod unsandbox-dir #o700)
                      (write-private-file challenge-file challenge)
                      (format t "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE~%")
                      (finish-output)
                      (uiop:quit 0)))))))
      (when api-err
        (print-api-error api-err)
        (uiop:quit 4))
      (unless (= (cdr result) 200)
        (rotate-fail (car result) (cdr result)))
      (let ((new-secret (parse-json-field (car result) "secret"))
            (csv-path (credentials-csv-path)))
        (unless (and new-secret (> (length new-secret) 0))
          (format *error-output* "Error: API returned no secret~%")
          (uiop:quit 4))
        (if (and csv-path (rewrite-accounts-csv csv-path public-key new-secret))
            (format t "Secret rotated. Updated ~a (public key ~a).~%" csv-path public-key)
            (progn
              (format t "New secret (shown once, store it now): ~a~%" new-secret)
              (format t "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.~%")))))))

;; Image access management functions
(defun image-grant-access (id trusted-key)
  (let* ((api-key (get-api-key))
         (json (format nil "{\"api_key\":\"~a\"}" (escape-json trusted-key))))
    (curl-post api-key (format nil "/images/~a/grant" (validate-resource-id id)) json)
    (format t "~aImage ~a access granted to ~a~a~%" *green* id trusted-key *reset*)))

(defun image-revoke-access (id trusted-key)
  (let* ((api-key (get-api-key))
         (json (format nil "{\"api_key\":\"~a\"}" (escape-json trusted-key))))
    (curl-post api-key (format nil "/images/~a/revoke" (validate-resource-id id)) json)
    (format t "~aImage ~a access revoked from ~a~a~%" *green* id trusted-key *reset*)))

(defun image-list-trusted (id)
  "GET /images/{id}/trusted; print one key per line from trusted_keys (fallback trusted).
   Elements may be strings or objects (print their api_key)."
  (let* ((api-key (get-api-key))
         (response (curl-get api-key (format nil "/images/~a/trusted" (validate-resource-id id))))
         (json (json-parse (or response "")))
         (keys (cond
                 ((vectorp json) json)
                 ((consp json) (or (json-get json "trusted_keys") (json-get json "trusted")))
                 (t nil)))
         (key-list (if (and (vectorp keys) (not (stringp keys))) (coerce keys 'list) nil)))
    (if (null key-list)
        (format t "No trusted API keys.~%")
        (dolist (k key-list)
          (cond
            ((stringp k) (format t "~a~%" k))
            ((consp k) (format t "~a~%" (or (json-get k "api_key") (json-get k "trusted_api_key") "")))
            (t (format t "~a~%" k)))))))

(defun image-transfer (id to-key)
  (let* ((api-key (get-api-key))
         (json (format nil "{\"to_api_key\":\"~a\"}" (escape-json to-key)))
         (result (curl-post-with-sudo api-key (format nil "/images/~a/transfer" (validate-resource-id id)) json)))
    (if (first result)
        (format t "~aImage ~a transferred to ~a~a~%" *green* id to-key *reset*)
        (progn
          (format *error-output* "~aError transferring image~a~%" *red* *reset*)
          (uiop:quit 1)))))

;; Snapshot functions
(defun snapshot-list ()
  (let ((api-key (get-api-key)))
    (format t "~a~%" (curl-get api-key "/snapshots"))))

(defun snapshot-info (id)
  (let ((api-key (get-api-key)))
    (format t "~a~%" (curl-get api-key (format nil "/snapshots/~a" (validate-resource-id id))))))

(defun snapshot-session (session-id name hot)
  (let* ((api-key (get-api-key))
         (sid (validate-resource-id session-id))
         (parts (remove nil (list (when name (format nil "\"name\":\"~a\"" (escape-json name)))
                                  (when hot "\"hot\":true"))))
         (json (format nil "{~{~a~^,~}}" parts))
         (resp (curl-post api-key (format nil "/sessions/~a/snapshot" sid) json)))
    (format t "~aSnapshot created~a~%" *green* *reset*)
    (format t "~a~%" resp)))

(defun snapshot-service (service-id name hot)
  (let* ((api-key (get-api-key))
         (sid (validate-resource-id service-id))
         (parts (remove nil (list (when name (format nil "\"name\":\"~a\"" (escape-json name)))
                                  (when hot "\"hot\":true"))))
         (json (format nil "{~{~a~^,~}}" parts))
         (resp (curl-post api-key (format nil "/services/~a/snapshot" sid) json)))
    (format t "~aSnapshot created~a~%" *green* *reset*)
    (format t "~a~%" resp)))

(defun snapshot-restore (id)
  (let ((api-key (get-api-key)))
    (curl-post api-key (format nil "/snapshots/~a/restore" (validate-resource-id id)) "{}")
    (format t "~aSnapshot restored: ~a~a~%" *green* id *reset*)))

(defun snapshot-delete (id)
  (let* ((api-key (get-api-key))
         (result (curl-delete-with-sudo api-key (format nil "/snapshots/~a" (validate-resource-id id)))))
    (if (first result)
        (format t "~aSnapshot deleted: ~a~a~%" *green* id *reset*)
        (progn
          (format *error-output* "~aError deleting snapshot~a~%" *red* *reset*)
          (uiop:quit 1)))))

(defun snapshot-lock (id)
  (let ((api-key (get-api-key)))
    (curl-post api-key (format nil "/snapshots/~a/lock" (validate-resource-id id)) "{}")
    (format t "~aSnapshot locked: ~a~a~%" *green* id *reset*)))

(defun snapshot-unlock (id)
  (let* ((api-key (get-api-key))
         (result (curl-post-with-sudo api-key (format nil "/snapshots/~a/unlock" (validate-resource-id id)) "{}")))
    (if (first result)
        (format t "~aSnapshot unlocked: ~a~a~%" *green* id *reset*)
        (progn
          (format *error-output* "~aError unlocking snapshot~a~%" *red* *reset*)
          (uiop:quit 1)))))

(defun snapshot-clone (id clone-type name ports shell)
  (let* ((api-key (get-api-key))
         (type-json (format nil "\"type\":\"~a\"" (escape-json (or clone-type "session"))))
         (name-json (if name (format nil ",\"name\":\"~a\"" (escape-json name)) ""))
         (ports-json (if ports (format nil ",\"ports\":[~a]" (ports-csv ports)) ""))
         (shell-json (if shell (format nil ",\"shell\":\"~a\"" (escape-json shell)) ""))
         (json (format nil "{~a~a~a~a}" type-json name-json ports-json shell-json))
         (response (curl-post api-key (format nil "/snapshots/~a/clone" (validate-resource-id id)) json)))
    (format t "~aSnapshot cloned~a~%" *green* *reset*)
    (format t "~a~%" response)))

(defun snapshot-cmd (action id name ports shell hot &optional clone-type)
  (cond
    ((string= action "list") (snapshot-list))
    ((string= action "info") (snapshot-info id))
    ((string= action "session") (snapshot-session id name hot))
    ((string= action "service") (snapshot-service id name hot))
    ((string= action "restore") (snapshot-restore id))
    ((string= action "delete") (snapshot-delete id))
    ((string= action "lock") (snapshot-lock id))
    ((string= action "unlock") (snapshot-unlock id))
    ((string= action "clone") (snapshot-clone id (or clone-type "session") name ports shell))
    (t (format t "~aError: Unknown snapshot action~a~%" *red* *reset*)
       (uiop:quit 1))))

;; Session additional functions
(defun session-info (id)
  (let ((api-key (get-api-key)))
    (format t "~a~%" (curl-get api-key (format nil "/sessions/~a" (validate-resource-id id))))))

(defun session-boost (id vcpu)
  (unless (and (integerp vcpu) (plusp vcpu))
    (format *error-output* "~aError: invalid vcpu '~a' (expected a positive integer)~a~%" *red* vcpu *reset*)
    (uiop:quit 1))
  (let* ((api-key (get-api-key))
         (json (format nil "{\"vcpu\":~d}" vcpu)))
    (curl-post api-key (format nil "/sessions/~a/boost" (validate-resource-id id)) json)
    (format t "~aSession boosted to ~a vCPU~a~%" *green* vcpu *reset*)))

(defun session-unboost (id)
  (let* ((api-key (get-api-key))
         (json "{}"))
    (curl-post api-key (format nil "/sessions/~a/unboost" (validate-resource-id id)) json)
    (format t "~aSession unboosted to 1 vCPU~a~%" *green* *reset*)))

(defun session-execute (id command)
  (let* ((api-key (get-api-key))
         (json (format nil "{\"language\":\"bash\",\"code\":\"~a\"}" (escape-json command)))
         (response (curl-post api-key (format nil "/sessions/~a/execute" (validate-resource-id id)) json))
         (parsed (json-parse response))
         (job-id (json-get parsed "job_id"))
         (status (json-get parsed "status")))
    (cond
      ;; HTTP 202: only a job_id came back, so poll our job to completion
      ((and (stringp job-id)
            (plusp (length job-id))
            (not (and (stringp status)
                      (member status '("completed" "failed" "timeout" "cancelled") :test #'string=)))
            (or (null (json-get parsed "stdout"))
                (and (stringp status)
                     (member status '("pending" "running" "queued") :test #'string=))))
       (print-exec-result (wait-for-job api-key job-id)))
      ((or (json-get parsed "stdout") (json-get parsed "stderr") (json-get parsed "exit_code")
           (json-get parsed "status") (json-get parsed "result"))
       (print-exec-result parsed))
      (t
       (format *error-output* "~aError: unexpected session execute response: ~a~a~%" *red* response *reset*)
       (uiop:quit 1)))))

;; Service additional functions
(defun service-lock (id)
  (let ((api-key (get-api-key)))
    (curl-post api-key (format nil "/services/~a/lock" (validate-resource-id id)) "{}")
    (format t "~aService locked: ~a~a~%" *green* id *reset*)))

(defun service-unlock (id)
  (let* ((api-key (get-api-key))
         (result (curl-post-with-sudo api-key (format nil "/services/~a/unlock" (validate-resource-id id)) "{}")))
    (if (first result)
        (format t "~aService unlocked: ~a~a~%" *green* id *reset*)
        (progn
          (format *error-output* "~aError unlocking service~a~%" *red* *reset*)
          (uiop:quit 1)))))

(defun service-redeploy (id bootstrap)
  (let* ((api-key (get-api-key))
         (json (if bootstrap
                   (format nil "{\"bootstrap\":\"~a\"}" (escape-json bootstrap))
                   "{}")))
    (curl-post api-key (format nil "/services/~a/redeploy" (validate-resource-id id)) json)
    (format t "~aService redeploying: ~a~a~%" *green* id *reset*)))

;; PaaS logs: GET {portal}/logs/{source}[/stream], HMAC over the path only.
;; Partner keys with log access; anything else answers 401/403.
(defun unix-now () (- (get-universal-time) 2208988800))

(defun url-encode (str)
  (with-output-to-string (out)
    (loop for b across (sb-ext:string-to-octets str :external-format :utf-8)
          for c = (code-char b)
          do (if (and (< b 128) (or (alphanumericp c) (find c "-_.~")))
                 (write-char c out)
                 (format out "%~2,'0X" b)))))

(defun logs-query (base params)
  "PARAMS: list of (key . value); empty/nil values are skipped."
  (let ((url base) (sep "?"))
    (dolist (p params url)
      (when (and (cdr p) (plusp (length (cdr p))))
        (setf url (format nil "~a~a~a=~a" url sep (car p) (url-encode (cdr p))) sep "&")))))

;; Minimal JSON reader: objects -> (:obj (key . val) ...), arrays -> vector,
;; strings, numbers, :true/:false/:null.
(defun json-parse (str)
  (let ((pos 0) (len (length str)))
    (labels ((peek () (if (< pos len) (char str pos) #\Nul))
             (skip-ws () (loop while (and (< pos len) (member (peek) '(#\Space #\Tab #\Newline #\Return))) do (incf pos)))
             (pstring ()
               (incf pos)
               (with-output-to-string (out)
                 (loop while (< pos len)
                       do (let ((c (char str pos)))
                            (incf pos)
                            (cond ((char= c #\") (return))
                                  ((char= c #\\)
                                   (let ((e (peek)))
                                     (incf pos)
                                     (case e
                                       (#\n (write-char #\Newline out))
                                       (#\t (write-char #\Tab out))
                                       (#\r (write-char #\Return out))
                                       (#\b (write-char #\Backspace out))
                                       (#\f (write-char #\Page out))
                                       (#\u (let ((n (ignore-errors (parse-integer str :start pos :end (min len (+ pos 4)) :radix 16))))
                                              (incf pos 4)
                                              (write-char (code-char (or n 63)) out)))
                                       (t (write-char e out)))))
                                  (t (write-char c out)))))))
             (pvalue ()
               (skip-ws)
               (let ((c (peek)))
                 (cond
                   ((char= c #\{)
                    (incf pos)
                    (let ((acc nil))
                      (loop (skip-ws)
                            (case (peek)
                              (#\} (incf pos) (return (cons :obj (nreverse acc))))
                              (#\, (incf pos))
                              (#\" (let ((k (pstring))) (skip-ws) (incf pos) (push (cons k (pvalue)) acc)))
                              (t (setf pos len) (return (cons :obj (nreverse acc))))))))
                   ((char= c #\[)
                    (incf pos)
                    (let ((acc nil))
                      (loop (skip-ws)
                            (cond ((char= (peek) #\]) (incf pos) (return (coerce (nreverse acc) 'vector)))
                                  ((char= (peek) #\,) (incf pos))
                                  ((>= pos len) (return (coerce (nreverse acc) 'vector)))
                                  (t (push (pvalue) acc))))))
                   ((char= c #\") (pstring))
                   (t (let* ((end (or (position-if (lambda (ch) (member ch '(#\, #\} #\] #\Space #\Tab #\Newline #\Return)))
                                                   str :start pos)
                                      len))
                             (tok (subseq str pos end)))
                        (setf pos end)
                        (cond ((string= tok "true") :true) ((string= tok "false") :false)
                              ((string= tok "null") :null)
                              (t (or (ignore-errors (parse-integer tok)) tok)))))))))
      (ignore-errors (pvalue)))))

(defun json-get (obj key)
  (and (consp obj) (eq (car obj) :obj) (cdr (assoc key (cdr obj) :test #'string=))))

;; Service execute: our API may answer HTTP 202 with only a job_id instead of
;; output. We poll GET /jobs/:id until our job reaches a terminal status.
(defparameter *job-terminal-statuses* '("completed" "failed" "timeout" "cancelled"))
(defparameter *job-poll-max-seconds* 600)
(defparameter *job-poll-max-bad-responses* 10)

(defun job-result-field (obj key)
  "KEY from OBJ, falling back to a nested \"result\" object."
  (or (json-get obj key)
      (json-get (json-get obj "result") key)))

(defun execute-async (language code &key api-key artifacts network vcpu)
  "Submit CODE asynchronously via POST /execute/async and return the parsed response."
  (let* ((key (or api-key (get-api-key)))
         (net-json (if network
                       (format nil ",\"network_mode\":\"~a\"" (escape-json network))
                       (network-json)))
         (vcpu-json (if vcpu (format nil ",\"vcpu\":~d" (parse-vcpu-arg (princ-to-string vcpu))) ""))
         (artifacts-json (if artifacts ",\"return_artifact\":true" ""))
         (json (format nil "{\"language\":\"~a\",\"code\":\"~a\"~a~a~a~a}"
                       (escape-json language) (escape-json code) (os-json) net-json vcpu-json artifacts-json))
         (response (curl-post key "/execute/async" json)))
    (or (json-parse response) response)))

(defun get-job (job-id &optional api-key)
  "Fetch async job status/result via GET /jobs/JOB-ID."
  (let* ((key (or api-key (get-api-key)))
         (path (format nil "/jobs/~a" (validate-resource-id job-id)))
         (response (curl-get key path)))
    (or (json-parse response) response)))

(defun cancel-job (job-id &optional api-key)
  "Cancel an async job via DELETE /jobs/JOB-ID."
  (let* ((key (or api-key (get-api-key)))
         (path (format nil "/jobs/~a" (validate-resource-id job-id)))
         (response (curl-delete key path)))
    (or (json-parse response) response)))

(defun wait-for-job (api-key job-id)
  "Poll GET /jobs/JOB-ID, sleeping 1s growing to 5s, until a terminal status;
   returns our parsed job object. Exits 1 loudly once our wait cap or our
   consecutive bad-response limit is exceeded -- never fakes success."
  (let ((path (format nil "/jobs/~a" (validate-resource-id job-id)))
        (delay 1)
        (waited 0)
        (bad 0)
        (last-status "unknown"))
    (loop
      (let* ((pause delay)
             (job (handler-case
                      (let* ((response (curl-get api-key path))
                             (parsed (json-parse response))
                             (status (json-get parsed "status")))
                        (if (stringp status)
                            (progn (setf bad 0 last-status status) parsed)
                            (progn
                              (incf bad)
                              (format *error-output* "~aWarning: unexpected job response (~a/~a): ~a~a~%"
                                      *yellow* bad *job-poll-max-bad-responses* response *reset*)
                              nil)))
                    (unsandbox-api-error (e)
                      ;; 429 / 0 / 5xx gateway errors are transient: back off and retry;
                      ;; anything else is fatal
                      (unless (member (api-error-status e) '(0 429 500 502 503 504))
                        (error e))
                      (incf bad)
                      (let ((ra (api-error-retry-after e)))
                        (when (integerp ra)
                          (setf pause (min 60 (max pause ra)))))
                      nil))))
        (when (and job (member (json-get job "status") *job-terminal-statuses* :test #'string=))
          (return job))
        (when (>= bad *job-poll-max-bad-responses*)
          (format *error-output* "~aError: polling job ~a failed after ~a consecutive bad responses~a~%"
                  *red* job-id bad *reset*)
          (uiop:quit 1))
        (when (>= waited *job-poll-max-seconds*)
          (format *error-output* "~aError: job ~a did not finish within ~a seconds (last status: ~a)~a~%"
                  *red* job-id *job-poll-max-seconds* last-status *reset*)
          (uiop:quit 1))
        (sleep pause)
        (incf waited pause)
        (setf delay (min 5 (1+ delay)))))))

(defun print-exec-result (obj &optional after-print)
  "Print stdout (blue) and stderr from an execute or job result, then exit
   non-zero when our command failed: its exit_code if non-zero, else 1 for a
   failed/timeout/cancelled job status. AFTER-PRINT, when given, runs after
   printing (e.g. saving artifacts) and returns a failure count; a positive
   count exits 1 when our remote command itself succeeded."
  (let* ((stdout (job-result-field obj "stdout"))
         (stderr (job-result-field obj "stderr"))
         (raw-code (job-result-field obj "exit_code"))
         (code (cond ((integerp raw-code) raw-code)
                     ((stringp raw-code) (ignore-errors (parse-integer raw-code :junk-allowed t)))
                     (t nil)))
         (status (json-get obj "status")))
    (when (and (stringp stdout) (plusp (length stdout)))
      (format t "~a~a~a" *blue* stdout *reset*))
    (when (and (stringp stderr) (plusp (length stderr)))
      (format *error-output* "~a~a~a" *red* stderr *reset*))
    (finish-output)
    (finish-output *error-output*)
    (let ((failures (if after-print (funcall after-print) 0)))
      (finish-output)
      (finish-output *error-output*)
      (cond
        ((and code (/= code 0))
         (uiop:quit (if (<= 1 code 255) code 1)))
        ((and (stringp status) (member status '("failed" "timeout" "cancelled") :test #'string=))
         (let ((err (json-get obj "error")))
           (format *error-output* "~aError: job ~a~@[: ~a~]~a~%" *red* status (and (stringp err) err) *reset*))
         (uiop:quit 1))
        ((and (integerp failures) (plusp failures))
         (format *error-output* "~aError: ~a artifact(s) could not be saved~a~%" *red* failures *reset*)
         (uiop:quit 1))))))

;; ---------------------------------------------------------------------------
;; Artifacts (-a / -o DIR): base64-decoded, strict-basename, symlink-refusing,
;; atomically written (O_CREAT|O_EXCL temp + rename) with mode 0700.
;; ---------------------------------------------------------------------------

(defun base64-decode-octets (text)
  "Decode standard (and URL-safe) base64 TEXT into an octet vector. Whitespace
   is ignored; decoding stops at '='. Signals an error on any other character."
  (let ((out (make-array (floor (* 3 (length text)) 4)
                         :element-type '(unsigned-byte 8) :fill-pointer 0))
        (acc 0) (bits 0))
    (loop for c across text
          do (let ((v (cond ((char<= #\A c #\Z) (- (char-code c) 65))
                            ((char<= #\a c #\z) (+ 26 (- (char-code c) 97)))
                            ((char<= #\0 c #\9) (+ 52 (- (char-code c) 48)))
                            ((or (char= c #\+) (char= c #\-)) 62)
                            ((or (char= c #\/) (char= c #\_)) 63)
                            ((member c '(#\Space #\Tab #\Newline #\Return)) nil)
                            ((char= c #\=) :pad)
                            (t (error "invalid base64 character ~s" c)))))
               (cond ((eq v :pad) (loop-finish))
                     (v (setf acc (logior (ash (logand acc #xffff) 6) v))
                        (incf bits 6)
                        (when (>= bits 8)
                          (decf bits 8)
                          (vector-push-extend (ldb (byte 8 bits) acc) out))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun safe-artifact-filename-p (name)
  "Strict basename check for a server-supplied artifact filename: non-empty,
   at most 255 UTF-8 bytes, not . or .., no leading -, no / or \\, and no
   control characters or DEL."
  (and (stringp name)
       (plusp (length name))
       (not (member name '("." "..") :test #'string=))
       (char/= (char name 0) #\-)
       (let ((octets (ignore-errors (sb-ext:string-to-octets name :external-format :utf-8))))
         (and octets
              (<= (length octets) 255)
              (every (lambda (b) (and (>= b #x20) (/= b #x7f) (/= b #x2f) (/= b #x5c)))
                     octets)))))

(defun write-artifact-file (dir name octets)
  "Write OCTETS to DIR/NAME with mode 0700: refuse a symlink at our target,
   write a random O_CREAT|O_EXCL temp in DIR, then rename(2) it into place."
  (let ((target (format nil "~a/~a" dir name))
        (fd nil) (tmp nil) (done nil))
    (when (symlink-path-p target)
      (error "refusing to write through symlink ~a" target))
    (loop for attempt from 1 to 8 do
      (setf tmp (format nil "~a/.un-artifact.~a.~36r.tmp" dir (sb-posix:getpid)
                        (random (expt 2 62) *private-file-random-state*)))
      (handler-case
          (progn
            (setf fd (sb-posix:open tmp (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly) #o700))
            (return))
        (sb-posix:syscall-error (c)
          (unless (and (eql (sb-posix:syscall-errno c) sb-posix:eexist) (< attempt 8))
            (error c)))))
    (unwind-protect
         (let ((stream (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8)
                                                 :buffering :full)))
           (setf fd nil) ; closing the stream closes the fd
           (unwind-protect
                (progn
                  (write-sequence octets stream)
                  (finish-output stream))
             (close stream))
           (sb-posix:chmod tmp #o700)
           (sb-posix:rename tmp target)
           (setf done t))
      (when fd (ignore-errors (sb-posix:close fd)))
      (unless done (ignore-errors (sb-posix:unlink tmp))))
    target))

(defun ensure-artifact-dir (out-dir)
  "Return our artifact directory path (OUT-DIR or \".\"), creating it 0700 when
   missing. Returns nil (after printing an error) if it is not a directory."
  (let ((dir (string-right-trim "/" (if (and (stringp out-dir) (plusp (length out-dir))) out-dir "."))))
    (when (zerop (length dir)) (setf dir "/"))
    (handler-case
        (let ((st (handler-case (sb-posix:stat dir)
                    (sb-posix:syscall-error (c)
                      (unless (eql (sb-posix:syscall-errno c) sb-posix:enoent)
                        (error c))
                      nil))))
          (cond
            ((null st)
             (ensure-directories-exist (format nil "~a/" dir))
             (sb-posix:chmod dir #o700)
             dir)
            ((sb-posix:s-isdir (sb-posix:stat-mode st)) dir)
            (t
             (format *error-output* "~aError: artifact output path is not a directory: ~a~a~%" *red* dir *reset*)
             nil)))
      (error (e)
        (format *error-output* "~aError: cannot create artifact directory ~a: ~a~a~%" *red* dir e *reset*)
        nil))))

(defun save-artifacts (artifacts out-dir)
  "Write each artifact ({filename, content_base64|content}) into OUT-DIR.
   Returns our count of artifacts that could not be saved."
  (let ((items (if (vectorp artifacts) (coerce artifacts 'list) nil)))
    (if (null items)
        0
        (let ((dir (ensure-artifact-dir out-dir))
              (failures 0))
          (if (null dir)
              (length items)
              (progn
                (dolist (artifact items failures)
                  (let* ((filename (json-get artifact "filename"))
                         (b64 (json-get artifact "content_base64"))
                         (encoded (if (stringp b64) b64 (json-get artifact "content"))))
                    (cond
                      ((not (safe-artifact-filename-p filename))
                       (format *error-output* "~aWarning: skipping artifact with unsafe filename ~s~a~%"
                               *yellow* filename *reset*)
                       (incf failures))
                      ((not (stringp encoded))
                       (format *error-output* "~aWarning: skipping artifact ~s with no content~a~%"
                               *yellow* filename *reset*)
                       (incf failures))
                      (t
                       (handler-case
                           (let ((path (write-artifact-file dir filename (base64-decode-octets encoded))))
                             (format *error-output* "Saved: ~a~%" path))
                         (error (e)
                           (format *error-output* "~aError: could not write artifact ~a: ~a~a~%"
                                   *red* filename e *reset*)
                           (incf failures)))))))))))))

(defun custom-cursor-file-p (cursor-file)
  (and (stringp cursor-file) (plusp (length cursor-file))))

(defun log-cursor-path (&optional cursor-file)
  "A non-empty --cursor-file PATH as-is (HOME never consulted), else
   ~/.unsandbox/paas_log_cursor, or nil when HOME is unset/empty (no cursor)."
  (if (custom-cursor-file-p cursor-file)
      cursor-file
      (let ((home (home-dir)))
        (and home (format nil "~a/.unsandbox/paas_log_cursor" home)))))

(defun read-log-cursor (&optional cursor-file)
  "Seconds since our last successful fetch as \"Ns\" (min 5), or nil."
  (ignore-errors
    (let ((path (log-cursor-path cursor-file)))
      (when (or (null path) (symlink-path-p path))
        (return-from read-log-cursor nil))
      (with-open-file (in path :if-does-not-exist nil)
        (when in
          (let ((ts (ignore-errors (parse-integer (string-trim '(#\Space #\Newline #\Return) (or (read-line in nil) ""))))))
            (when (and ts (plusp ts)) (format nil "~as" (max 5 (- (unix-now) ts))))))))))

(defun write-log-cursor (&optional cursor-file)
  "Atomic 0600 symlink-refusing write. Only our default ~/.unsandbox is
   created (0700); a custom --cursor-file's parent directory is untouched."
  (ignore-errors
    (if (custom-cursor-file-p cursor-file)
        (write-private-file cursor-file (format nil "~a~%" (unix-now)))
        (let ((dir (and (home-dir) (format nil "~a/.unsandbox/" (home-dir)))))
          (unless dir (return-from write-log-cursor nil))
          (unless (probe-file dir) (sb-posix:mkdir dir #o700))
          (write-private-file (log-cursor-path) (format nil "~a~%" (unix-now)))))))

(defun logs-curl-args (public-key secret-key path url stream-p)
  "argv for curl (no shell); the secret only signs, it never reaches argv."
  (append (list "curl" "-s" "-A" "un-cli/2.0")
          (if stream-p
              (list "-N" "--http1.1" "-H" "Accept: text/event-stream"
                    "--connect-timeout" "30" "--speed-time" "120" "--speed-limit" "1")
              (list "--connect-timeout" "30" "--max-time" "120"))
          (list "-w" (format nil "~%__UN_HTTP__%{http_code}~%"))
          (build-auth-headers public-key secret-key "GET" path "")
          (list url)))

(defun logs-print-line (source line)
  (if (and (stringp source) (plusp (length source)))
      (format t "~12a ~a~%" source line)
      (format t "~a~%" line))
  (finish-output))

(defun logs-error-text (body)
  (let ((e (json-get (json-parse body) "error")))
    (if (stringp e) (format nil " ~a ~a" (code-char 8212) e) "")))

(defun paas-logs-fetch (public-key secret-key source lines since grep-pattern level json-output
                        &optional cursor-file)
  "Batch fetch; prints lines (or raw JSON). Returns 0 or 1."
  (let* ((path (format nil "/logs/~a" source))
         (url (logs-query (format nil "~a~a" *portal-base* path)
                          (list (cons "lines" (princ-to-string lines)) (cons "since" since)
                                (cons "grep" grep-pattern) (cons "level" level))))
         (out (run-curl (logs-curl-args public-key secret-key path url nil) :check-status nil))
         (mark (search (format nil "~%__UN_HTTP__") out))
         (body (if mark (subseq out 0 mark) out))
         (code (or (and mark (ignore-errors (parse-integer (string-trim '(#\Space #\Newline #\Return) (subseq out (+ mark 12)))))) 0)))
    (cond
      ((= code 0) (format *error-output* "Error: Network error fetching logs~%") 1)
      ((/= code 200) (format *error-output* "Error: HTTP ~a~a~%" code (logs-error-text body)) 1)
      (t
       (write-log-cursor cursor-file)
       (if json-output
           (progn (format t "~a~%" body) 0)
           (let* ((j (json-parse body)) (ls (json-get j "lines")) (all (json-get j "sources")))
             (if (not (vectorp ls))
                 (progn (format *error-output* "Error: Invalid response format~%") 1)
                 (progn
                   (loop for e across ls
                         do (cond ((stringp e) (logs-print-line nil e))
                                  ((stringp (json-get e "line"))
                                   (logs-print-line (and all (json-get e "source")) (json-get e "line")))))
                   0))))))))

(defun paas-logs-stream (public-key secret-key source grep-pattern level)
  "Follow via SSE; reconnects with backoff, re-signing each time. Returns exit code."
  (let ((path (format nil "/logs/~a/stream" source))
        (delay 2) (last-recv 0) (reconnect nil))
    (format *error-output* "Streaming ~a logs... (Ctrl+C to stop)~%" source)
    (loop
      (let* ((since (when (and reconnect (plusp last-recv))
                      (format nil "~as" (max 10 (+ (- (unix-now) last-recv) 5)))))
             (url (logs-query (format nil "~a~a" *portal-base* path)
                              (list (cons "grep" grep-pattern) (cons "level" level) (cons "since" since))))
             (started (unix-now))
             (code
               ;; auth headers ride in a 0600 -K config file, never argv
               (call-with-curl-config
                (logs-curl-args public-key secret-key path url t)
                (lambda (argv)
                  (let* ((proc (uiop:launch-program argv :output :stream :error-output nil :external-format :utf-8))
                         (in (uiop:process-info-output proc))
                         (code 0))
                    (loop for line = (read-line in nil) while line
                          do (cond
                               ((and (>= (length line) 11) (string= "__UN_HTTP__" line :end2 11))
                                (setf code (or (ignore-errors (parse-integer (string-trim '(#\Space #\Return) (subseq line 11)))) 0)))
                               ((and (>= (length line) 6) (string= "data: " line :end2 6))
                                (let* ((payload (subseq line 6)) (j (json-parse payload)) (l (json-get j "line")))
                                  (cond ((string= payload ":keepalive"))
                                        ((stringp l) (logs-print-line (json-get j "source") l) (setf last-recv (unix-now)))
                                        ((json-get j "event"))
                                        (t (logs-print-line nil payload) (setf last-recv (unix-now))))))))
                    (uiop:wait-process proc)
                    code)))))
        (cond
          ((member code '(401 403))
           (format *error-output* "Error: HTTP ~a (auth failed)~%" code) (return 1))
          ((or (= code 0) (= code 200) (>= code 500))
           (when (> (- (unix-now) started) 30) (setf delay 2))
           (sleep delay)
           (setf delay (min 30 (* delay 2)) reconnect t))
          (t (format *error-output* "Error: HTTP ~a~%" code) (return 1)))))))

(defun paas-logs-help ()
  (format *error-output* "~{~a~%~}"
          '("Usage: un.lisp paas logs [options]" ""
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

(defun paas-cmd (args)
  (cond
    ((null args)
     (format *error-output* "Usage: un.lisp paas <command> [options]~%~%Commands:~%  logs    Fetch or stream production logs~%")
     (uiop:quit 1))
    ((string/= (first args) "logs")
     (format *error-output* "Error: Unknown paas command '~a'~%" (first args))
     (uiop:quit 1))
    (t
     (let ((source "all") (lines 100) since grep-pattern level follow json-output pk sk cursor-file
           (a (rest args)))
       (loop while a
             do (let ((opt (first a)) (val (second a)))
                  (cond
                    ((member opt '("-h" "--help") :test #'string=) (paas-logs-help) (uiop:quit 0))
                    ((string= opt "--all") (setf source "all"))
                    ((string= opt "--api") (setf source "api"))
                    ((string= opt "--portal") (setf source "portal"))
                    ((member opt '("--follow" "-f") :test #'string=) (setf follow t))
                    ((string= opt "--json") (setf json-output t))
                    ((uiop:string-prefix-p "--cursor-file=" opt)
                     (let ((v (subseq opt (length "--cursor-file="))))
                       (setf cursor-file (and (plusp (length v)) v))))
                    ((null val))
                    ((string= opt "--pool") (setf source (format nil "pool/~a" val)) (pop a))
                    ((string= opt "--source") (setf source val) (pop a))
                    ((member opt '("--lines" "-n") :test #'string=)
                     (setf lines (max 1 (min 10000 (or (ignore-errors (parse-integer val)) 1)))) (pop a))
                    ((string= opt "--since") (setf since val) (pop a))
                    ((string= opt "--cursor-file") (setf cursor-file (and (plusp (length val)) val)) (pop a))
                    ((string= opt "--grep") (setf grep-pattern val) (pop a))
                    ((member opt '("--level" "-l") :test #'string=) (setf level val) (pop a))
                    ((string= opt "-p") (setf pk val) (pop a))
                    ((string= opt "-k") (setf sk val) (pop a))))
                (pop a))
       (destructuring-bind (public-key secret-key) (if (and pk sk) (list pk sk) (get-api-keys))
         (uiop:quit (if follow
                        (paas-logs-stream public-key secret-key source grep-pattern level)
                        (paas-logs-fetch public-key secret-key source lines
                                         (or since (read-log-cursor cursor-file) "5m")
                                         grep-pattern level json-output cursor-file))))))))

;; Library form kept for callers: prints the raw JSON response.
(defun logs-fetch (source lines since grep-pattern &optional level)
  (destructuring-bind (public-key secret-key) (get-api-keys)
    (paas-logs-fetch public-key secret-key (or source "all") (or lines 100)
                     (or since "5m") grep-pattern level t)))

;; Utility functions
(defun health-check ()
  (let* ((result (uiop:run-program (list "curl" "-s" "--connect-timeout" "30" "--max-time" *curl-max-time*
                                         (format nil "~a/health" *api-base*))
                                   :output :string)))
    (format t "~a~%" result)
    (search "ok" result)))

(defun sdk-version ()
  "4.4.0")

(defun image-cmd (action id name ports source-type visibility-mode &optional description)
  "For action \"list\", ID is an optional filter: owned, shared, or public."
  (let ((api-key (get-api-key)))
    (cond
      ((string= action "list")
       (cond
         ((null id)
          (format t "~a~%" (curl-get api-key "/images")))
         ((member id '("owned" "shared" "public") :test #'string=)
          (format t "~a~%" (curl-get api-key (format nil "/images/~a" id))))
         (t
          (format *error-output* "~aError: invalid image list filter '~a' (expected owned, shared, or public)~a~%" *red* id *reset*)
          (uiop:quit 1))))
      ((string= action "info")
       (format t "~a~%" (curl-get api-key (format nil "/images/~a" (validate-resource-id id)))))
      ((string= action "delete")
       (let ((result (curl-delete-with-sudo api-key (format nil "/images/~a" (validate-resource-id id)))))
         (if (first result)
             (format t "~aImage deleted: ~a~a~%" *green* id *reset*)
             (progn
               (format *error-output* "~aError deleting image~a~%" *red* *reset*)
               (uiop:quit 1)))))
      ((string= action "lock")
       (curl-post api-key (format nil "/images/~a/lock" (validate-resource-id id)) "{}")
       (format t "~aImage locked: ~a~a~%" *green* id *reset*))
      ((string= action "unlock")
       (let ((result (curl-post-with-sudo api-key (format nil "/images/~a/unlock" (validate-resource-id id)) "{}")))
         (if (first result)
             (format t "~aImage unlocked: ~a~a~%" *green* id *reset*)
             (progn
               (format *error-output* "~aError unlocking image~a~%" *red* *reset*)
               (uiop:quit 1)))))
      ((string= action "publish")
       (if (or (null source-type) (string= source-type ""))
           (progn
             (format *error-output* "~aError: --source-type required (service or snapshot)~a~%" *red* *reset*)
             (uiop:quit 1))
           (let* ((name-json (if name (format nil ",\"name\":\"~a\"" (escape-json name)) ""))
                  (description-json (if description (format nil ",\"description\":\"~a\"" (escape-json description)) ""))
                  (json (format nil "{\"source_type\":\"~a\",\"source_id\":\"~a\"~a~a}" (escape-json source-type) (escape-json id) name-json description-json))
                  (response (curl-post api-key "/images" json))
                  (job-id (or (parse-json-field response "job_id")
                              (parse-json-field response "id"))))
             (format t "~aImage published~a~%" *green* *reset*)
             (when job-id
               (format t "Job ID: ~a~%" job-id))
             (format t "~a~%" response))))
      ((string= action "visibility")
       (if (or (null visibility-mode) (string= visibility-mode ""))
           (progn
             (format *error-output* "~aError: --visibility requires MODE (private, unlisted, or public)~a~%" *red* *reset*)
             (uiop:quit 1))
           (let ((json (format nil "{\"visibility\":\"~a\"}" (escape-json visibility-mode))))
             (curl-post api-key (format nil "/images/~a/visibility" (validate-resource-id id)) json)
             (format t "~aImage visibility set to ~a: ~a~a~%" *green* visibility-mode id *reset*))))
      ((string= action "spawn")
       (let* ((name-json (if name (format nil "\"name\":\"~a\"" (escape-json name)) ""))
              (ports-json (if ports (format nil "\"ports\":[~a]" (ports-csv ports)) ""))
              (content (cond
                        ((and name ports) (format nil "~a,~a" name-json ports-json))
                        (name name-json)
                        (ports ports-json)
                        (t "")))
              (json (format nil "{~a}" content))
              (response (curl-post api-key (format nil "/images/~a/spawn" (validate-resource-id id)) json))
              (service-id (or (parse-json-field response "service_id")
                              (parse-json-field response "id"))))
         (format t "~aService spawned from image~a~%" *green* *reset*)
         (when service-id
           (format t "Service ID: ~a~%" service-id))
         (format t "~a~%" response)))
      ((string= action "clone")
       (let* ((name-json (if name (format nil "\"name\":\"~a\"" (escape-json name)) ""))
              (description-json (if description (format nil "\"description\":\"~a\"" (escape-json description)) ""))
              (json (format nil "{~{~a~^,~}}" (remove "" (list name-json description-json) :test #'string=)))
              (response (curl-post api-key (format nil "/images/~a/clone" (validate-resource-id id)) json)))
         (format t "~aImage cloned~a~%" *green* *reset*)
         (format t "~a~%" response)))
      (t
        (format t "~aError: Use --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY~a~%" *red* *reset*)
        (uiop:quit 1)))))

(defun parse-input-files (args)
  "Parse -f/--file and -F/--file-path flags from args and return list of (filepath . preserve-path) pairs"
  (let ((files nil))
    (do ((tail args (cdr tail)))
        ((null tail))
      (let ((opt (car tail)))
        (cond
          ((or (string= opt "-f") (string= opt "--file"))
           (unless (cdr tail)
             (format *error-output* "~aError: ~a requires a value~a~%" *red* opt *reset*)
             (uiop:quit 1))
           (let ((file (cadr tail)))
             (if (probe-file file)
                 (push (cons file nil) files)
                 (progn
                   (format *error-output* "Error: File not found: ~a~%" file)
                   (uiop:quit 1))))
           (setf tail (cdr tail)))
          ((or (string= opt "-F") (string= opt "--file-path"))
           (unless (cdr tail)
             (format *error-output* "~aError: ~a requires a value~a~%" *red* opt *reset*)
             (uiop:quit 1))
           (let ((file (cadr tail)))
             (if (probe-file file)
                 (push (cons file t) files)
                 (progn
                   (format *error-output* "Error: File not found: ~a~%" file)
                   (uiop:quit 1))))
           (setf tail (cdr tail))))))
    (nreverse files)))

(defun get-languages-cache-path ()
  "Get the path to the languages cache file, or nil when HOME is unset/empty"
  (let ((home (home-dir)))
    (and home (format nil "~a/.unsandbox/languages.json" home))))

(defun load-languages-cache ()
  "Load languages from cache if valid"
  (let ((cache-path (get-languages-cache-path)))
    ;; Never read through a symlinked cache (lstat, does not follow);
    ;; an lstat error other than ENOENT fails closed (no cache read).
    (when (and cache-path
               (not (handler-case (symlink-path-p cache-path) (error () t)))
               (probe-file cache-path))
      (handler-case
          (let* ((content (read-file cache-path))
                 (timestamp-str (parse-json-field content "timestamp")))
            (when timestamp-str
              (let* ((cache-time (parse-integer timestamp-str))
                     (now (get-universal-time)))
                (when (< (- now cache-time) *languages-cache-ttl*)
                  content))))
        (error () nil)))))

(defun save-languages-cache (languages-json)
  "Save languages to cache"
  ;; Best effort: a cache failure (symlink refused, read-only HOME) must not
  ;; break our languages command. write-private-file refuses symlinks and
  ;; writes atomically (O_CREAT|O_EXCL 0600 temp + rename).
  (ignore-errors
    (let ((cache-path (get-languages-cache-path)))
      ;; No HOME: no cache (never "./.unsandbox")
      (unless cache-path (return-from save-languages-cache nil))
      (ensure-directories-exist cache-path)
      (let* ((timestamp (get-universal-time))
             (cache-content (format nil "{\"languages\":~a,\"timestamp\":~a}" languages-json timestamp)))
        (write-private-file cache-path cache-content)))))

(defun languages-cmd (json-output)
  "List available programming languages"
  (let* ((api-key (get-api-key))
         ;; Try cache first
         (cached (load-languages-cache))
         (response (if cached
                       cached
                       (let ((resp (curl-get api-key "/languages")))
                         ;; Extract and cache the languages array
                         (let ((start (search "\"languages\":[" resp)))
                           (when start
                             (let* ((array-start (+ start (length "\"languages\":")))
                                    (array-end (position #\] resp :start array-start)))
                               (when array-end
                                 (let ((languages-json (subseq resp array-start (1+ array-end))))
                                   (save-languages-cache languages-json))))))
                         resp)))
         (languages-start (search "\"languages\":[" response)))
    (if json-output
        ;; JSON output - extract and print the languages array
        (if languages-start
            (let* ((array-start (+ languages-start (length "\"languages\":")))
                   (array-end (position #\] response :start array-start))
                   (array-content (subseq response array-start (1+ array-end))))
              (format t "~a~%" array-content))
            (format t "[]~%"))
        ;; Plain output - one language per line
        (if languages-start
            (let* ((array-start (+ languages-start (length "\"languages\":[")))
                   (array-end (position #\] response :start array-start))
                   (array-content (subseq response array-start array-end)))
              ;; Parse each quoted string
              (loop for i = 0 then (+ j 1)
                    for start = (position #\" array-content :start i)
                    while start
                    for end = (position #\" array-content :start (1+ start))
                    while end
                    for j = end
                    do (format t "~a~%" (subseq array-content (1+ start) end))))
            (format t "")))))

(defun parse-account-index-strict (raw)
  "Parse RAW as a non-negative integer for --account; quit 1 on invalid."
  (let* ((trimmed (string-trim '(#\Space #\Tab) raw))
         (parsed (handler-case (parse-integer raw :junk-allowed nil) (error () nil))))
    (when (or (null parsed) (< parsed 0) (and (> (length trimmed) 0) (char= (char trimmed 0) #\-)))
      (format *error-output* "Error: --account requires a non-negative integer, got: ~a~%" raw)
      (uiop:quit 1))
    parsed))

(defun strip-account-flag (args)
  "Remove --account N / --account=N from args, set *account-index* as side-effect. Returns filtered args."
  (let ((result nil)
        (i 0)
        (vec (coerce args 'vector)))
    (loop while (< i (length vec)) do
      (let ((arg (aref vec i)))
        (cond
          ((string= arg "--account")
           (when (>= (+ i 1) (length vec))
             (format *error-output* "Error: --account requires a non-negative integer~%")
             (uiop:quit 1))
           (setf *account-index* (parse-account-index-strict (aref vec (+ i 1))))
           (incf i 2))
          ((and (>= (length arg) 10) (string= (subseq arg 0 10) "--account="))
           (setf *account-index* (parse-account-index-strict (subseq arg 10)))
           (incf i))
          (t
           (push arg result)
           (incf i)))))
    (nreverse result)))

(defun strip-os-flag (args)
  "Remove --os OS / --os=OS from args, set *target-os* as side-effect. Returns filtered args.
Exits non-zero on a missing or invalid value, before any credential or HTTP use."
  (let ((result nil)
        (raw nil))
    (loop while args do
      (let ((arg (pop args)))
        (cond
          ((string= arg "--os")
           (when (null args)
             (format *error-output* "Error: --os requires a value: linux or freebsd~%")
             (uiop:quit 2))
           (setf raw (pop args)))
          ((and (> (length arg) 5) (string= (subseq arg 0 5) "--os="))
           (setf raw (subseq arg 5)))
          ((string= arg "--os=")
           (setf raw ""))
          (t (push arg result)))))
    (when raw
      (setf *target-os* (normalize-os raw))
      (unless *target-os*
        (format *error-output* "Error: invalid --os '~a' (expected linux or freebsd)~%" raw)
        (uiop:quit 2)))
    (nreverse result)))

(defun strip-network-flag (args)
  "Remove -n/--network MODE / --network=MODE from args, setting *network-mode*.
Preserves `paas` subcommand arguments (where -n means --lines) and exits on invalid value."
  (let ((result nil)
        (raw nil)
        (in-paas nil))
    (loop while args do
      (let ((arg (pop args)))
        (cond
          (in-paas
           (push arg result))
          ((string= arg "paas")
           (setf in-paas t)
           (push arg result))
          ((or (string= arg "-n") (string= arg "--network"))
           (when (null args)
             (format *error-output* "Error: -n/--network requires a value: zerotrust or semitrusted~%")
             (uiop:quit 2))
           (setf raw (pop args)))
          ((and (> (length arg) 10) (string= (subseq arg 0 10) "--network="))
           (setf raw (subseq arg 10)))
          ((string= arg "--network=")
           (setf raw ""))
          (t (push arg result)))))
    (when raw
      (setf *network-mode* (normalize-network raw))
      (unless *network-mode*
        (format *error-output* "Error: invalid network mode '~a' (expected zerotrust or semitrusted)~%" raw)
        (uiop:quit 2)))
    (nreverse result)))

(defun main ()
  (let* ((raw-args (uiop:command-line-arguments))
         (args (strip-network-flag (strip-account-flag (strip-os-flag raw-args)))))
    (if (null args)
        (progn
          (format t "Usage: un.lisp [options] <source_file>~%")
          (format t "       un.lisp session [options]~%")
          (format t "       un.lisp service [options]~%")
          (format t "       un.lisp image [options]~%")
          (format t "       un.lisp languages [--json]~%")
          (format t "       un.lisp paas logs [options]~%")
          (format t "       un.lisp key [--buy-credit] (buy credit) | key --rotate [--otp CODE]~%")
          (format t "~%Execute options:~%")
          (format t "  -a, --artifacts     Return compiled artifacts (return_artifact)~%")
          (format t "  -o, --output DIR    Save artifacts to DIR (created 0700; implies -a)~%")
          (format t "~%Global options:~%")
          (format t "  --os OS             Target OS: linux (default) or freebsd (execute, session, service)~%")
          (format t "  -n, --network MODE  Network mode: zerotrust or semitrusted (execute, session, service)~%")
          (format t "~%Session options:~%")
          (format t "  --list              List active sessions~%")
          (format t "  --kill ID           Terminate a session~%")
          (format t "  --boost ID [-v N]   Boost session vCPU (optional -v/--vcpu N, default 2, 1-8)~%")
          (format t "  --unboost ID        Reset session to default resources~%")
          (format t "~%Service options:~%")
          (format t "  --list              List active services~%")
          (format t "  --info ID           Get service details~%")
          (format t "  --logs ID           Get all service logs~%")
          (format t "  --tail ID           Get last 9000 lines of service logs~%")
          (format t "  --add-domain ID     Add custom domains (requires --domains)~%")
          (format t "  --remove-domain ID  Remove custom domains (requires --domains)~%")
          (format t "  --set-domains ID    Replace all custom domains (requires --domains)~%")
          (format t "  --domains DOMAINS   Comma-separated custom domains~%")
          (format t "  --show-freeze-page ID     Show freeze page when service is frozen~%")
          (format t "  --no-show-freeze-page ID  Hide freeze page when service is frozen~%")
          (format t "  --fork ID                 Fork service (optional: --name, --ports, -v/--vcpu, -n/--network, --no-start, --json)~%")
          (format t "  --no-start                Create forked service without starting it (with --fork)~%")
          (format t "  --cron ID                 Show service cron schedule (optional: --json)~%")
          (format t "  --cron-set ID SCHED CMD   Set service cron entry (optional: --max-unattended N, --json)~%")
          (format t "  --cron-sync ID            Sync crontab from service (optional: --max-unattended N, --json)~%")
          (format t "  --cron-clear ID           Clear service cron schedule (optional: --json)~%")
          (format t "  --max-unattended N        Max consecutive unattended cron wakes 1-100 (with --cron-set or --cron-sync)~%")
          (format t "  --json                    Output raw JSON response~%")
          (format t "  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request~%")
          (format t "  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request~%")
          (format t "  --dump-bootstrap ID [FILE]  Dump service bootstrap script~%")
          (format t "  --dump-file FILE    Save dumped bootstrap script to FILE (with --dump-bootstrap)~%")
          (format t "~%Image options:~%")
          (format t "  --list              List all images~%")
          (format t "  --owned             List images you own~%")
          (format t "  --shared            List images shared with you~%")
          (format t "  --public            List public images~%")
          (format t "  --info ID           Get image details~%")
          (format t "  --delete ID         Delete an image~%")
          (format t "  --lock ID           Lock image to prevent deletion~%")
          (format t "  --unlock ID         Unlock image~%")
          (format t "  --publish ID        Publish image (requires --source-type)~%")
          (format t "  --source-type TYPE  Source type: service or snapshot~%")
          (format t "  --visibility ID MODE  Set visibility: private, unlisted, public~%")
          (format t "  --spawn ID          Spawn service from image~%")
          (format t "  --clone ID          Clone an image~%")
          (format t "  --name NAME         Name for spawned service or cloned image~%")
          (format t "  --description TEXT  Description for published or cloned image~%")
          (format t "  --grant ID KEY      Grant image access to API key~%")
          (format t "  --revoke ID KEY     Revoke image access from API key~%")
          (format t "  --trusted ID        List API keys trusted for image~%")
          (format t "  --transfer ID KEY   Transfer image ownership to API key~%")
          (format t "  --ports PORTS       Ports for spawned service~%")
          (uiop:quit 1))
        (cond
          ((string= (first args) "paas")
           (paas-cmd (rest args)))
          ((string= (first args) "languages")
           (let ((json-flag (and (> (length args) 1) (string= (second args) "--json"))))
             (languages-cmd json-flag)))
          ((string= (first args) "session")
           (cond
             ((and (> (length args) 1) (string= (second args) "--list"))
              (session-cmd "list" nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--kill"))
              (session-cmd "kill" (third args) nil nil))
             ((and (> (length args) 1) (string= (second args) "--freeze"))
              (if (or (< (length args) 3)
                      (= (length (third args)) 0)
                      (char= (char (third args) 0) #\-))
                  (progn
                    (format *error-output* "~aError: --freeze requires session ID~a~%" *red* *reset*)
                    (uiop:quit 1))
                  (session-cmd "freeze" (third args) nil nil)))
             ((and (> (length args) 1) (string= (second args) "--unfreeze"))
              (if (or (< (length args) 3)
                      (= (length (third args)) 0)
                      (char= (char (third args) 0) #\-))
                  (progn
                    (format *error-output* "~aError: --unfreeze requires session ID~a~%" *red* *reset*)
                    (uiop:quit 1))
                  (session-cmd "unfreeze" (third args) nil nil)))
             ((and (> (length args) 1) (string= (second args) "--boost"))
              (if (< (length args) 3)
                  (progn
                    (format *error-output* "~aError: --boost requires session ID~a~%" *red* *reset*)
                    (uiop:quit 1))
                  (let ((id (third args))
                        (rest-args (nthcdr 3 args))
                        (vcpu 2))
                    (do ((tail rest-args (cdr tail)))
                        ((null tail))
                      (let ((opt (car tail)))
                        (when (or (string= opt "-v") (string= opt "--vcpu"))
                          (if (cdr tail)
                              (let* ((raw (cadr tail))
                                     (parsed (ignore-errors (parse-integer raw :junk-allowed nil))))
                                (unless (and (integerp parsed) (>= parsed 1) (<= parsed 8))
                                  (format *error-output* "~aError: --vcpu must be between 1 and 8~a~%" *red* *reset*)
                                  (uiop:quit 1))
                                (setf vcpu parsed)
                                (setf tail (cdr tail)))
                              (progn
                                (format *error-output* "~aError: ~a requires a value (1-8)~a~%" *red* opt *reset*)
                                (uiop:quit 1))))))
                    (session-boost id vcpu))))
             ((and (> (length args) 1) (string= (second args) "--unboost"))
              (if (< (length args) 3)
                  (progn
                    (format *error-output* "~aError: --unboost requires session ID~a~%" *red* *reset*)
                    (uiop:quit 1))
                  (session-unboost (third args))))
             ((and (member "--snapshot" (cdr args) :test #'string=)
                   (member (second args) '("--snapshot" "--snapshot-name" "--hot") :test #'string=))
              (let* ((rest-args (cdr args))
                     (snap-tail (member "--snapshot" rest-args :test #'string=))
                     (snap-id (second snap-tail))
                     (name-tail (member "--snapshot-name" rest-args :test #'string=))
                     (snap-name (second name-tail))
                     (hot (and (member "--hot" rest-args :test #'string=) t)))
                (when (or (null snap-id) (and (> (length snap-id) 0) (char= (char snap-id 0) #\-)))
                  (format *error-output* "~aError: --snapshot requires session ID~a~%" *red* *reset*)
                  (uiop:quit 1))
                (when (and name-tail (or (null snap-name) (and (> (length snap-name) 0) (char= (char snap-name 0) #\-))))
                  (format *error-output* "~aError: --snapshot-name requires a name~a~%" *red* *reset*)
                  (uiop:quit 1))
                (snapshot-session snap-id snap-name hot)))
             (t
               ;; Parse session create options including -f, --tmux, --screen, and -v/--vcpu
               (let* ((rest-args (cdr args))
                      (shell nil)
                      (vcpu nil)
                      (multiplexer nil)
                      (input-files (parse-input-files rest-args)))
                 (do ((tail rest-args (cdr tail)))
                     ((null tail))
                   (let ((opt (car tail)))
                     (cond
                       ((or (string= opt "--shell") (string= opt "-s"))
                        (unless (cdr tail)
                          (format *error-output* "~aError: ~a requires a value~a~%" *red* opt *reset*)
                          (uiop:quit 1))
                        (setf shell (cadr tail) tail (cdr tail)))
                       ((or (string= opt "-v") (string= opt "--vcpu"))
                        (unless (cdr tail)
                          (format *error-output* "~aError: ~a requires a value (1-8)~a~%" *red* opt *reset*)
                          (uiop:quit 1))
                        (setf vcpu (parse-vcpu-arg (cadr tail)) tail (cdr tail)))
                       ((string= opt "--tmux")
                        (setf multiplexer "tmux"))
                       ((string= opt "--screen")
                        (setf multiplexer "screen"))
                       ((or (string= opt "-f") (string= opt "--file")
                            (string= opt "-F") (string= opt "--file-path"))
                        (when (cdr tail) (setf tail (cdr tail)))) ; already parsed
                       ((and (> (length opt) 0) (char= (char opt 0) #\-))
                        (format *error-output* "Unknown option: ~a~%" opt)
                        (format *error-output* "Usage: un.lisp session [options]~%")
                        (uiop:quit 1)))))
                 (session-cmd "create" nil shell input-files vcpu multiplexer)))))
          ((string= (first args) "service")
           (cond
             ((and (member "--no-start" (cdr args) :test #'string=)
                   (not (member "--fork" (cdr args) :test #'string=)))
              (format *error-output* "~aError: --no-start applies to --fork~a~%" *red* *reset*)
              (uiop:quit 1))
             ((or (member "--fork" (cdr args) :test #'string=)
                  (member "--cron" (cdr args) :test #'string=)
                  (member "--cron-set" (cdr args) :test #'string=)
                  (member "--cron-sync" (cdr args) :test #'string=)
                  (member "--cron-clear" (cdr args) :test #'string=)
                  (member "--max-unattended" (cdr args) :test #'string=))
              (let ((op nil)
                    (target-id nil)
                    (cron-sched nil)
                    (cron-cmd nil)
                    (max-unattended nil)
                    (fork-name nil)
                    (fork-ports nil)
                    (fork-vcpu nil)
                    (fork-no-start nil)
                    (as-json nil))
                (do ((tail (cdr args) (cdr tail)))
                    ((null tail))
                  (let ((opt (car tail)))
                    (cond
                      ((string= opt "--fork")
                       (when op
                         (format *error-output* "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (when (or (null (cdr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: --fork requires a service ID~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf op :fork
                             target-id (cadr tail)
                             tail (cdr tail)))
                      ((string= opt "--cron")
                       (when op
                         (format *error-output* "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (when (or (null (cdr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: --cron requires a service ID~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf op :cron-get
                             target-id (cadr tail)
                             tail (cdr tail)))
                      ((string= opt "--cron-set")
                       (when op
                         (format *error-output* "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (when (or (null (cdr tail))
                                 (null (cddr tail))
                                 (null (cdddr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: --cron-set requires <service_id> <schedule> <command>~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf op :cron-set
                             target-id (cadr tail)
                             cron-sched (caddr tail)
                             cron-cmd (cadddr tail)
                             tail (cdddr tail)))
                      ((string= opt "--cron-sync")
                       (when op
                         (format *error-output* "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (when (or (null (cdr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: --cron-sync requires a service ID~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf op :cron-sync
                             target-id (cadr tail)
                             tail (cdr tail)))
                      ((string= opt "--cron-clear")
                       (when op
                         (format *error-output* "~aError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (when (or (null (cdr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: --cron-clear requires a service ID~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf op :cron-clear
                             target-id (cadr tail)
                             tail (cdr tail)))
                      ((string= opt "--max-unattended")
                       (when (null (cdr tail))
                         (format *error-output* "~aError: --max-unattended requires an integer 1-100~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf max-unattended (validate-max-unattended (cadr tail))
                             tail (cdr tail)))
                      ((string= opt "--name")
                       (when (null (cdr tail))
                         (format *error-output* "~aError: --name requires a value~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf fork-name (cadr tail)
                             tail (cdr tail)))
                      ((string= opt "--ports")
                       (when (null (cdr tail))
                         (format *error-output* "~aError: --ports requires a value~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf fork-ports (cadr tail)
                             tail (cdr tail)))
                      ((or (string= opt "-v") (string= opt "--vcpu"))
                       (when (null (cdr tail))
                         (format *error-output* "~aError: ~a requires a value (1-8)~a~%" *red* opt *reset*)
                         (uiop:quit 1))
                       (setf fork-vcpu (parse-vcpu-arg (cadr tail))
                             tail (cdr tail)))
                      ((string= opt "--no-start")
                       (setf fork-no-start t))
                      ((string= opt "--json")
                       (setf as-json t)))))
                (when (and fork-no-start (not (eq op :fork)))
                  (format *error-output* "~aError: --no-start applies to --fork~a~%" *red* *reset*)
                  (uiop:quit 1))
                (when (and max-unattended (not (or (eq op :cron-set) (eq op :cron-sync))))
                  (format *error-output* "~aError: --max-unattended applies only to --cron-set or --cron-sync~a~%" *red* *reset*)
                  (uiop:quit 1))
                (case op
                  (:fork
                   (let ((response
                           (if fork-no-start
                               (service-fork target-id :name fork-name :ports fork-ports
                                             :vcpu fork-vcpu :network *network-mode* :start nil)
                               (service-fork target-id :name fork-name :ports fork-ports
                                             :vcpu fork-vcpu :network *network-mode*))))
                     (if as-json
                         (format t "~a~%" response)
                         (let ((new-id (or (parse-json-field response "id")
                                           (parse-json-field response "service_id")
                                           ""))
                               (new-name (parse-json-field response "name"))
                               (forked-from (parse-json-field response "forked_from"))
                               (url (parse-json-field response "url"))
                               (status (parse-json-field response "status")))
                           (format t "~aService forked: ~a~a~%" *green* new-id *reset*)
                           (when new-name (format t "Name: ~a~%" new-name))
                           (when forked-from (format t "Forked from: ~a~%" forked-from))
                           (when url (format t "URL: ~a~%" url))
                           (when status (format t "Status: ~a~%" status))))))
                  (:cron-get
                   (let ((response (service-cron-get target-id)))
                     (if as-json
                         (format t "~a~%" response)
                         (if (search "\"entries\":[]" response)
                             (format t "No cron entries configured for service: ~a~%" target-id)
                             (format t "~a~%" response)))))
                  (:cron-set
                   (let ((response (service-cron-set target-id cron-sched cron-cmd :max-unattended max-unattended)))
                     (if as-json
                         (format t "~a~%" response)
                         (format t "~aCron schedule updated: ~a~a~%" *green* target-id *reset*))))
                  (:cron-sync
                   (let ((response (service-cron-sync target-id :max-unattended max-unattended)))
                     (if as-json
                         (format t "~a~%" response)
                         (format t "~aCrontab synced: ~a~a~%" *green* target-id *reset*))))
                  (:cron-clear
                   (let ((response (service-cron-clear target-id)))
                     (if as-json
                         (format t "~a~%" response)
                         (format t "~aCron schedule cleared: ~a~a~%" *green* target-id *reset*))))
                  (otherwise
                   (format *error-output* "~aError: --max-unattended applies only to --cron-set or --cron-sync~a~%" *red* *reset*)
                   (uiop:quit 1)))))
             ((and (> (length args) 1) (string= (second args) "--list"))
              (service-cmd "list" nil nil nil nil nil nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--info"))
              (service-cmd "info" (third args) nil nil nil nil nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--logs"))
              (service-cmd "logs" (third args) nil nil nil nil nil nil nil nil))
             ((and (> (length args) 1) (string= (second args) "--tail"))
              (let ((id (third args)))
                (when (or (null id) (zerop (length id)) (char= (char id 0) #\-))
                  (format *error-output* "~aError: --tail requires service ID~a~%" *red* *reset*)
                  (uiop:quit 1))
                (service-cmd "tail" id nil nil nil nil nil nil nil nil)))
             ((and (> (length args) 2) (string= (second args) "--freeze"))
              (service-cmd "sleep" (third args) nil nil nil nil nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--unfreeze"))
              (service-cmd "wake" (third args) nil nil nil nil nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--destroy"))
              (service-cmd "destroy" (third args) nil nil nil nil nil nil nil nil))
             ((and (> (length args) 1) (string= (second args) "--lock"))
              (let ((id (third args)))
                (when (or (null id) (zerop (length id)) (char= (char id 0) #\-))
                  (format *error-output* "~aError: --lock requires service ID~a~%" *red* *reset*)
                  (uiop:quit 1))
                (service-lock id)))
             ((and (> (length args) 1) (string= (second args) "--unlock"))
              (let ((id (third args)))
                (when (or (null id) (zerop (length id)) (char= (char id 0) #\-))
                  (format *error-output* "~aError: --unlock requires service ID~a~%" *red* *reset*)
                  (uiop:quit 1))
                (service-unlock id)))
             ((and (> (length args) 3) (string= (second args) "--resize"))
              ;; --resize ID --vcpu N: id is third, vcpu is fourth (after -v flag)
              (let ((id (third args))
                    (vcpu (if (and (> (length args) 4)
                                   (or (string= (fourth args) "-v")
                                       (string= (fourth args) "--vcpu")))
                              (fifth args)
                              nil)))
                (service-cmd "resize" id nil nil nil nil vcpu nil nil nil)))
             ((and (> (length args) 1) (string= (second args) "--set-unfreeze-on-demand"))
              ;; --set-unfreeze-on-demand ID true|false: id is third, value is fourth
              (when (or (< (length args) 4)
                        (zerop (length (third args)))
                        (char= (char (third args) 0) #\-)
                        (zerop (length (fourth args))))
                (format *error-output* "~aError: --set-unfreeze-on-demand requires <service_id> <true|false>~a~%" *red* *reset*)
                (uiop:quit 1))
              (let ((id (third args))
                    (value (fourth args)))
                (service-cmd "set-unfreeze-on-demand" id nil nil nil nil value nil nil nil)))
             ((and (> (length args) 1)
                   (or (string= (second args) "--show-freeze-page")
                       (string= (second args) "--no-show-freeze-page")
                       (string= (second args) "--auto-unfreeze")
                       (string= (second args) "--no-auto-unfreeze")))
              (let ((flag (second args)))
                (when (or (< (length args) 3)
                          (zerop (length (third args)))
                          (char= (char (third args) 0) #\-))
                  (format *error-output* "~aError: ~a requires a service ID~a~%" *red* flag *reset*)
                  (uiop:quit 1))
                (let ((id (third args)))
                  (cond
                    ((string= flag "--show-freeze-page")
                     (service-cmd "set-show-freeze-page" id nil nil nil nil "true" nil nil nil))
                    ((string= flag "--no-show-freeze-page")
                     (service-cmd "set-show-freeze-page" id nil nil nil nil "false" nil nil nil))
                    ((string= flag "--auto-unfreeze")
                     (service-cmd "set-unfreeze-on-demand" id nil nil nil nil "true" nil nil nil))
                    (t
                     (service-cmd "set-unfreeze-on-demand" id nil nil nil nil "false" nil nil nil))))))
             ((or (member "--add-domain" (cdr args) :test #'string=)
                  (member "--remove-domain" (cdr args) :test #'string=)
                  (member "--set-domains" (cdr args) :test #'string=))
              (let ((rest-args (cdr args))
                    (dom-flag nil)
                    (dom-mode nil)
                    (dom-id nil)
                    (dom-raw "")
                    (has-domains nil))
                (do ((tail rest-args (cdr tail)))
                    ((null tail))
                  (let ((opt (car tail)))
                    (cond
                      ((or (string= opt "--add-domain")
                           (string= opt "--remove-domain")
                           (string= opt "--set-domains"))
                       (setf dom-flag opt
                             dom-mode (cond
                                        ((string= opt "--add-domain") "add")
                                        ((string= opt "--remove-domain") "remove")
                                        (t "set")))
                       (when (or (null (cdr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: ~a requires service ID~a~%" *red* opt *reset*)
                         (uiop:quit 1))
                       (setf dom-id (cadr tail)
                             tail (cdr tail)))
                      ((string= opt "--domains")
                       (when (null (cdr tail))
                         (format *error-output* "~aError: --domains requires a value~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf dom-raw (cadr tail)
                             has-domains t
                             tail (cdr tail))))))
                (unless has-domains
                  (format *error-output* "~aError: --domains required with ~a~a~%" *red* dom-flag *reset*)
                  (uiop:quit 1))
                (service-domains-update dom-id dom-mode dom-raw)))
             ((and (> (length args) 3) (string= (second args) "--execute"))
              (service-cmd "execute" (third args) nil nil (fourth args) nil nil nil nil nil))
             ((or (and (> (length args) 1) (string= (second args) "--dump-bootstrap"))
                  (and (> (length args) 1) (string= (second args) "--dump-file")))
              (let ((rest-args (cdr args))
                    (dump-id nil)
                    (dump-file nil))
                (do ((tail rest-args (cdr tail)))
                    ((null tail))
                  (let ((opt (car tail)))
                    (cond
                      ((string= opt "--dump-bootstrap")
                       (when (or (null (cdr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: --dump-bootstrap requires service ID~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf dump-id (cadr tail)
                             tail (cdr tail))
                       (when (and (cdr tail)
                                  (> (length (cadr tail)) 0)
                                  (not (char= (char (cadr tail) 0) #\-)))
                         (setf dump-file (cadr tail)
                               tail (cdr tail))))
                      ((string= opt "--dump-file")
                       (when (or (null (cdr tail))
                                 (zerop (length (cadr tail)))
                                 (char= (char (cadr tail) 0) #\-))
                         (format *error-output* "~aError: --dump-file requires a file path~a~%" *red* *reset*)
                         (uiop:quit 1))
                       (setf dump-file (cadr tail)
                             tail (cdr tail))))))
                (unless dump-id
                  (format *error-output* "~aError: --dump-bootstrap requires service ID~a~%" *red* *reset*)
                  (uiop:quit 1))
                (service-cmd "dump-bootstrap" dump-id nil nil nil nil dump-file nil nil nil)))
             ;; Service env subcommand: service env <action> <id> [options]
             ((and (> (length args) 1) (string= (second args) "env"))
              (if (< (length args) 4)
                  (progn
                    (format *error-output* "Usage: un.lisp service env <status|set|export|delete> <service_id> [options]~%")
                    (uiop:quit 1))
                  (let* ((env-action (third args))
                         (service-id (fourth args))
                         (rest-args (if (> (length args) 4) (nthcdr 4 args) nil)))
                    (cond
                      ((string= env-action "status")
                       (service-cmd "env-status" service-id nil nil nil nil nil nil nil nil))
                      ((string= env-action "set")
                       ;; Parse -e and --env-file from rest-args
                       (let ((env-vars nil)
                             (env-file nil))
                         (loop for i from 0 below (1- (length rest-args))
                               do (let ((opt (nth i rest-args))
                                        (val (nth (1+ i) rest-args)))
                                    (cond
                                      ((or (string= opt "-e") (string= opt "--env")) (push val env-vars))
                                      ((string= opt "--env-file") (setf env-file val)))))
                         (service-cmd "env-set" service-id nil nil nil nil nil nil (nreverse env-vars) env-file)))
                      ((string= env-action "export")
                       (service-cmd "env-export" service-id nil nil nil nil nil nil nil nil))
                      ((string= env-action "delete")
                       (service-cmd "env-delete" service-id nil nil nil nil nil nil nil nil))
                      (t
                        (format *error-output* "~aUnknown env action: ~a~a~%" *red* env-action *reset*)
                        (uiop:quit 1))))))
             ((and (member "--snapshot" (cdr args) :test #'string=)
                   (member (second args) '("--snapshot" "--snapshot-name" "--hot") :test #'string=))
              (let* ((rest-args (cdr args))
                     (snap-tail (member "--snapshot" rest-args :test #'string=))
                     (snap-id (second snap-tail))
                     (name-tail (member "--snapshot-name" rest-args :test #'string=))
                     (snap-name (second name-tail))
                     (hot (and (member "--hot" rest-args :test #'string=) t)))
                (when (or (null snap-id) (and (> (length snap-id) 0) (char= (char snap-id 0) #\-)))
                  (format *error-output* "~aError: --snapshot requires service ID~a~%" *red* *reset*)
                  (uiop:quit 1))
                (when (and name-tail (or (null snap-name) (and (> (length snap-name) 0) (char= (char snap-name 0) #\-))))
                  (format *error-output* "~aError: --snapshot-name requires a name~a~%" *red* *reset*)
                  (uiop:quit 1))
                (snapshot-service snap-id snap-name hot)))
             ((member "--redeploy" (cdr args) :test #'string=)
              (let* ((rest-args (cdr args))
                     (redeploy-id nil)
                     (bootstrap nil)
                     (bootstrap-file nil)
                     (input-files (parse-input-files rest-args)))
                (do ((tail rest-args (cdr tail)))
                    ((null tail))
                  (let ((opt (car tail)))
                    (cond
                      ((and (string= opt "--redeploy") (cdr tail)) (setf redeploy-id (cadr tail) tail (cdr tail)))
                      ((and (string= opt "--bootstrap") (cdr tail)) (setf bootstrap (cadr tail) tail (cdr tail)))
                      ((and (string= opt "--bootstrap-file") (cdr tail)) (setf bootstrap-file (cadr tail) tail (cdr tail)))
                      ((and (or (string= opt "-f") (string= opt "--file")
                                (string= opt "-F") (string= opt "--file-path"))
                            (cdr tail)) (setf tail (cdr tail))))))
                (when (or (null redeploy-id) (and (> (length redeploy-id) 0) (char= (char redeploy-id 0) #\-)))
                  (format *error-output* "~aError: --redeploy requires service ID~a~%" *red* *reset*)
                  (uiop:quit 1))
                (service-cmd "redeploy" redeploy-id nil nil bootstrap bootstrap-file nil input-files nil nil)))
             ((member "--name" (cdr args) :test #'string=)
              (let* ((rest-args (cdr args))
                     (name nil)
                     (ports nil)
                     (bootstrap nil)
                     (bootstrap-file nil)
                     (service-type nil)
                     (vcpu nil)
                     (unfreeze-on-demand nil)
                     (env-vars nil)
                     (env-file nil)
                     (input-files (parse-input-files rest-args)))
                (do ((tail rest-args (cdr tail)))
                    ((null tail))
                  (let ((opt (car tail)))
                    (cond
                      ((and (string= opt "--name") (cdr tail)) (setf name (cadr tail) tail (cdr tail)))
                      ((and (string= opt "--ports") (cdr tail)) (setf ports (cadr tail) tail (cdr tail)))
                      ((and (string= opt "--bootstrap") (cdr tail)) (setf bootstrap (cadr tail) tail (cdr tail)))
                      ((and (string= opt "--bootstrap-file") (cdr tail)) (setf bootstrap-file (cadr tail) tail (cdr tail)))
                      ((and (string= opt "--type") (cdr tail)) (setf service-type (cadr tail) tail (cdr tail)))
                      ((and (string= opt "--domains") (cdr tail)) (setf *service-domains* (cadr tail) tail (cdr tail)))
                      ((string= opt "--unfreeze-on-demand") (setf unfreeze-on-demand t))
                      ((or (string= opt "-v") (string= opt "--vcpu"))
                       (unless (cdr tail)
                         (format *error-output* "~aError: ~a requires a value (1-8)~a~%" *red* opt *reset*)
                         (uiop:quit 1))
                       (setf vcpu (parse-vcpu-arg (cadr tail)) tail (cdr tail)))
                      ((and (or (string= opt "-e") (string= opt "--env")) (cdr tail)) (push (cadr tail) env-vars) (setf tail (cdr tail)))
                      ((and (string= opt "--env-file") (cdr tail)) (setf env-file (cadr tail) tail (cdr tail)))
                      ((and (or (string= opt "-f") (string= opt "--file")
                                (string= opt "-F") (string= opt "--file-path"))
                            (cdr tail)) (setf tail (cdr tail))))))
                (service-cmd "create" nil name ports bootstrap bootstrap-file service-type input-files (nreverse env-vars) env-file vcpu unfreeze-on-demand)))
             (t
               (format t "Error: Invalid service command~%")
               (uiop:quit 1))))
          ((string= (first args) "key")
           (let ((buy-credit-flag (member "--buy-credit" (cdr args) :test #'string=))
                 (rotate-flag (member "--rotate" (cdr args) :test #'string=))
                 (otp-tail (member "--otp" (cdr args) :test #'string=)))
             (when (and otp-tail (null (second otp-tail)))
               (format *error-output* "Error: --otp requires CODE~%")
               (uiop:quit 2))
             (if (or rotate-flag otp-tail)
                 (key-rotate-cmd (second otp-tail))
                 (key-cmd buy-credit-flag))))
          ((string= (first args) "snapshot")
           (cond
             ((and (> (length args) 1) (string= (second args) "--list"))
              (snapshot-cmd "list" nil nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--info"))
              (snapshot-cmd "info" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--session"))
              ;; --session ID [--name NAME] [--hot]: --hot -> "hot": true
              (let ((rest-args (nthcdr 3 args)))
                (snapshot-cmd "session" (third args)
                              (second (member "--name" rest-args :test #'string=))
                              nil nil
                              (and (member "--hot" rest-args :test #'string=) t))))
             ((and (> (length args) 2) (string= (second args) "--service"))
              ;; --service ID [--name NAME] [--hot]: --hot -> "hot": true
              (let ((rest-args (nthcdr 3 args)))
                (snapshot-cmd "service" (third args)
                              (second (member "--name" rest-args :test #'string=))
                              nil nil
                              (and (member "--hot" rest-args :test #'string=) t))))
             ((and (> (length args) 2) (string= (second args) "--restore"))
              (snapshot-cmd "restore" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--delete"))
              (snapshot-cmd "delete" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--lock"))
              (snapshot-cmd "lock" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--unlock"))
              (snapshot-cmd "unlock" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--clone"))
              (let* ((rest-args (nthcdr 3 args))
                     (clone-type (or (second (member "--type" rest-args :test #'string=))
                                     (second (member "--clone-type" rest-args :test #'string=))
                                     "session"))
                     (clone-name (second (member "--name" rest-args :test #'string=)))
                     (clone-ports (second (member "--ports" rest-args :test #'string=)))
                     (clone-shell (or (second (member "--shell" rest-args :test #'string=))
                                      (second (member "-s" rest-args :test #'string=)))))
                (snapshot-cmd "clone" (third args) clone-name clone-ports clone-shell nil clone-type)))
             (t
               (snapshot-cmd "list" nil nil nil nil nil))))
          ((string= (first args) "image")
           (cond
             ((and (> (length args) 1) (string= (second args) "--list"))
              (image-cmd "list" nil nil nil nil nil))
             ((and (> (length args) 1) (string= (second args) "--owned"))
              (image-cmd "list" "owned" nil nil nil nil))
             ((and (> (length args) 1) (string= (second args) "--shared"))
              (image-cmd "list" "shared" nil nil nil nil))
             ((and (> (length args) 1) (string= (second args) "--public"))
              (image-cmd "list" "public" nil nil nil nil))
             ((and (> (length args) 1) (member (second args) '("--grant" "--revoke" "--transfer") :test #'string=))
              ;; --grant ID KEY | --revoke ID KEY | --transfer ID KEY
              (if (< (length args) 4)
                  (progn
                    (format *error-output* "~aError: ~a requires ID and KEY~a~%" *red* (second args) *reset*)
                    (uiop:quit 1))
                  (cond
                    ((string= (second args) "--grant") (image-grant-access (third args) (fourth args)))
                    ((string= (second args) "--revoke") (image-revoke-access (third args) (fourth args)))
                    (t (image-transfer (third args) (fourth args))))))
             ((and (> (length args) 1) (string= (second args) "--trusted"))
              ;; --trusted ID
              (if (< (length args) 3)
                  (progn
                    (format *error-output* "~aError: --trusted requires ID~a~%" *red* *reset*)
                    (uiop:quit 1))
                  (image-list-trusted (third args))))
             ((and (> (length args) 2) (string= (second args) "--info"))
              (image-cmd "info" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--delete"))
              (image-cmd "delete" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--lock"))
              (image-cmd "lock" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--unlock"))
              (image-cmd "unlock" (third args) nil nil nil nil))
             ((and (> (length args) 2) (string= (second args) "--publish"))
              ;; --publish ID --source-type TYPE [--name NAME] [--description TEXT]
              (let* ((source-id (third args))
                     (rest-args (nthcdr 3 args))
                     (source-type nil)
                     (name nil)
                     (description nil))
                (loop for i from 0 below (1- (length rest-args))
                      do (let ((opt (nth i rest-args))
                               (val (nth (1+ i) rest-args)))
                           (cond
                             ((string= opt "--source-type") (setf source-type val))
                             ((string= opt "--name") (setf name val))
                             ((string= opt "--description") (setf description val)))))
                (image-cmd "publish" source-id name nil source-type nil description)))
             ((and (> (length args) 3) (string= (second args) "--visibility"))
              ;; --visibility ID MODE
              (image-cmd "visibility" (third args) nil nil nil (fourth args)))
             ((and (> (length args) 2) (string= (second args) "--spawn"))
              ;; --spawn ID [--name NAME] [--ports PORTS]
              (let* ((image-id (third args))
                     (rest-args (nthcdr 3 args))
                     (name nil)
                     (ports nil))
                (loop for i from 0 below (1- (length rest-args))
                      do (let ((opt (nth i rest-args))
                               (val (nth (1+ i) rest-args)))
                           (cond
                             ((string= opt "--name") (setf name val))
                             ((string= opt "--ports") (setf ports val)))))
                (image-cmd "spawn" image-id name ports nil nil)))
             ((and (> (length args) 2) (string= (second args) "--clone"))
              ;; --clone ID [--name NAME] [--description TEXT]
              (let* ((image-id (third args))
                     (rest-args (nthcdr 3 args))
                     (name nil)
                     (description nil))
                (loop for i from 0 below (1- (length rest-args))
                      do (let ((opt (nth i rest-args))
                               (val (nth (1+ i) rest-args)))
                           (cond
                             ((string= opt "--name") (setf name val))
                             ((string= opt "--description") (setf description val)))))
                (image-cmd "clone" image-id name nil nil nil description)))
             (t
               (format t "~aError: Invalid image command~a~%" *red* *reset*)
               (uiop:quit 1))))
          (t
            ;; Execute: un.lisp [-a|--artifacts] [-o|--output DIR] [-f|--file FILE] [-F|--file-path FILE] <source_file>
            ;; (-o DIR implies -a)
            (let ((artifacts nil) (output-dir nil) (input-files nil) (file nil))
              (loop while args
                    do (let ((opt (pop args)))
                         (cond
                           ((or (string= opt "-a") (string= opt "--artifacts"))
                            (setf artifacts t))
                           ((or (string= opt "-o") (string= opt "--output"))
                            (unless (and args (plusp (length (first args))))
                              (format *error-output* "Error: ~a requires DIR~%" opt)
                              (uiop:quit 2))
                            (setf output-dir (pop args) artifacts t))
                           ((or (string= opt "-f") (string= opt "--file"))
                            (unless (and args (plusp (length (first args))))
                              (format *error-output* "Error: ~a requires FILE~%" opt)
                              (uiop:quit 2))
                            (let ((f (pop args)))
                              (unless (probe-file f)
                                (format *error-output* "Error: File not found: ~a~%" f)
                                (uiop:quit 1))
                              (push (cons f nil) input-files)))
                           ((or (string= opt "-F") (string= opt "--file-path"))
                            (unless (and args (plusp (length (first args))))
                              (format *error-output* "Error: ~a requires FILE~%" opt)
                              (uiop:quit 2))
                            (let ((f (pop args)))
                              (unless (probe-file f)
                                (format *error-output* "Error: File not found: ~a~%" f)
                                (uiop:quit 1))
                              (push (cons f t) input-files)))
                           ((and (null file) (plusp (length opt)) (char/= (char opt 0) #\-))
                            (setf file opt))
                           (t
                            (format *error-output* "Error: unexpected argument: ~a~%" opt)
                            (format *error-output* "Usage: un.lisp [-a] [-o DIR] [-f FILE] [-F FILE] <source_file>~%")
                            (uiop:quit 2)))))
              (unless file
                (format *error-output* "Error: source file required~%")
                (uiop:quit 2))
              (execute-cmd file :artifacts artifacts :output-dir output-dir :input-files (nreverse input-files))))))))

(handler-case (main)
  (unsandbox-api-error (e)
    (print-api-error e)
    (uiop:quit 1)))
