#!/usr/bin/env bb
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



;; Clojure UN CLI - Unsandbox CLI Client
;;
;; Full-featured CLI matching un.py capabilities:
;; - Execute code with env vars, input files, artifacts
;; - Interactive sessions with shell/REPL support
;; - Persistent services with domains and ports
;;
;; Usage:
;;   chmod +x un.clj
;;   export UNSANDBOX_API_KEY="your_key_here"
;;   ./un.clj [options] <source_file>
;;   ./un.clj session [options]
;;   ./un.clj service [options]
;;
;; Uses curl for HTTP (no external dependencies)

(require '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[clojure.java.shell :refer [sh]])

(def blue "\u001b[34m")
(def red "\u001b[31m")
(def green "\u001b[32m")
(def yellow "\u001b[33m")
(def reset "\u001b[0m")

(def portal-base
  ;; UNSANDBOX_PORTAL_URL: portal for /logs/{source} and /buy-credit?key= (buy credit)
  (str/replace (let [u (System/getenv "UNSANDBOX_PORTAL_URL")] (if (str/blank? u) "https://unsandbox.com" u)) #"/+$" ""))

;; API base URL: UNSANDBOX_API_URL overrides (staging / local), no trailing slash
(def api-base
  (str/replace (or (System/getenv "UNSANDBOX_API_URL") "https://api.unsandbox.com") #"/+$" ""))

(def languages-cache-ttl 3600) ;; 1 hour in seconds

(def ext-map
  ;; Matches detect_language_from_extension in clients/c/src/un.c
  {".py" "python"
   ".js" "javascript" ".mjs" "javascript" ".cjs" "javascript"
   ".ts" "typescript"
   ".rb" "ruby"
   ".php" "php"
   ".pl" "perl" ".pm" "perl"
   ".raku" "raku" ".rakumod" "raku" ".p6" "raku" ".pl6" "raku"
   ".sh" "bash" ".bash" "bash"
   ".r" "r" ".R" "r"
   ".lua" "lua"
   ".go" "go"
   ".rs" "rust"
   ".c" "c"
   ".cpp" "cpp" ".cc" "cpp" ".cxx" "cpp"
   ".java" "java"
   ".kt" "kotlin" ".kts" "kotlin"
   ".m" "objc"
   ".cs" "csharp"
   ".fs" "fsharp" ".fsx" "fsharp"
   ".hs" "haskell"
   ".ml" "ocaml"
   ".clj" "clojure"
   ".scm" "scheme" ".ss" "scheme"
   ".erl" "erlang"
   ".ex" "elixir" ".exs" "elixir"
   ".jl" "julia"
   ".d" "d"
   ".nim" "nim"
   ".zig" "zig"
   ".v" "v"
   ".cr" "crystal"
   ".dart" "dart"
   ".groovy" "groovy"
   ".f" "fortran" ".f90" "fortran" ".f95" "fortran" ".f03" "fortran" ".f08" "fortran"
   ".lisp" "commonlisp" ".cl" "commonlisp"
   ".lsp" "lumbda"
   ".cob" "cobol" ".cbl" "cobol"
   ".tcl" "tcl"
   ".awk" "awk"
   ".pro" "prolog" ".p" "prolog"
   ".4th" "forth" ".forth" "forth" ".fth" "forth"
   ".ps1" "powershell"})

(def shebang-map
  ;; Matches shebang_interpreter_language in clients/c/src/un.c
  {"perl6" "raku" "raku" "raku" "rakudo" "raku"
   "perl" "perl"
   "python" "python" "python2" "python" "python3" "python"
   "pypy" "python" "pypy3" "python"
   "node" "javascript" "nodejs" "javascript"
   "tsx" "typescript" "ts-node" "typescript"
   "deno" "deno"
   "lumbda" "lumbda" "lumbda-py" "lumbda" "lumbda-asm" "lumbda"
   "pwsh" "powershell" "powershell" "powershell"
   "Rscript" "r"
   "escript" "erlang"
   "elixir" "elixir"
   "ruby" "ruby"
   "php" "php"
   "lua" "lua" "luajit" "lua"
   "bash" "bash" "sh" "bash"
   "tclsh" "tcl" "wish" "tcl"
   "guile" "scheme" "scheme" "scheme"
   "sbcl" "commonlisp" "clisp" "commonlisp"
   "clojure" "clojure" "bb" "clojure"
   "crystal" "crystal"
   "groovy" "groovy"
   "awk" "awk" "gawk" "awk" "mawk" "awk" "nawk" "awk"
   "julia" "julia"
   "dart" "dart"
   "kotlin" "kotlin"
   "swipl" "prolog"
   "gforth" "forth"
   "ocaml" "ocaml"
   "runhaskell" "haskell" "runghc" "haskell"})

(defn detect-language-from-shebang
  "Language from a shebang on line 1 (\"#!/usr/bin/python3\", \"#!/usr/bin/env -S deno run\"), or nil."
  [code]
  (when (and code (str/starts-with? code "#!"))
    (let [line (first (str/split (subs code 2) #"[\r\n]" 2))
          toks (remove str/blank? (str/split (or line "") #"[ \t]+"))]
      (loop [[tok & more] toks via-env false]
        (when tok
          (let [tok (if (and via-env (str/starts-with? tok "-S") (> (count tok) 2)) (subs tok 2) tok)]
            (cond
              (and via-env (str/starts-with? tok "-")) (recur more via-env)
              (and via-env (str/includes? tok "=")) (recur more via-env)
              :else
              (let [base (last (str/split tok #"/"))]
                (cond
                  (str/blank? base) nil
                  (and (not via-env) (= base "env")) (recur more true)
                  :else
                  (or (get shebang-map base)
                      ;; Strip version suffix: "python3.12" -> python, "gforth-0.7" -> gforth
                      (let [stripped (str/replace base #"[0-9.\-]+$" "")]
                        (when (and (seq stripped) (not= stripped base))
                          (get shebang-map stripped)))))))))))))

(defn get-extension [filename]
  (let [dot-pos (str/last-index-of filename ".")]
    ;; A dot in a directory name ("pkg.d/run") is not an extension
    (if (and dot-pos (not (str/includes? (subs filename dot-pos) "/")))
      (subs filename dot-pos)
      "")))

(defn compound-extension-language
  "Language for a compound suffix (\".deno.ts\" -> deno, \".dotnet.cs\" -> dotnet),
  checked before our single-extension lookup; nil otherwise."
  [filename]
  (let [f (str/lower-case (str filename))]
    (cond
      (str/ends-with? f ".deno.ts") "deno"
      (str/ends-with? f ".dotnet.cs") "dotnet"
      :else nil)))

(defn escape-json
  "Escape s for a JSON string literal: quotes, backslash, \\b \\f \\n \\r \\t,
  and every other control char < 0x20 as \\u00XX (RFC 8259)."
  [s]
  (let [s (str s)
        sb (StringBuilder. (count s))]
    (doseq [c s]
      (case c
        \\ (.append sb "\\\\")
        \" (.append sb "\\\"")
        \newline (.append sb "\\n")
        \return (.append sb "\\r")
        \tab (.append sb "\\t")
        \backspace (.append sb "\\b")
        \formfeed (.append sb "\\f")
        (if (< (int c) 0x20)
          (.append sb (format "\\u%04x" (int c)))
          (.append sb c))))
    (.toString sb)))

(defn unescape-json [s]
  (-> s
      (str/replace "\\n" "\n")
      (str/replace "\\t" "\t")
      (str/replace "\\\"" "\"")
      (str/replace "\\\\" "\\")))

(defn read-and-base64 [filepath]
  (let [f (io/file filepath)]
    (when-not (.exists f)
      (binding [*out* *err*]
        (println (str red "Error: Input file not found: " filepath reset)))
      (System/exit 1))
    (let [bytes (java.nio.file.Files/readAllBytes (.toPath f))]
      (.encodeToString (java.util.Base64/getEncoder) bytes))))

(defn build-input-files-json [files]
  (if (empty? files)
    ""
    (let [file-jsons (map (fn [entry]
                            (let [[f preserve-path] (if (map? entry)
                                                      [(:path entry) (:preserve-path entry)]
                                                      [entry false])
                                  fname (if preserve-path f (-> (io/file f) .getName))
                                  b64 (read-and-base64 f)]
                              (str "{\"filename\":\"" (escape-json fname) "\",\"content\":\"" b64 "\"}")))
                          files)]
      (str ",\"input_files\":[" (str/join "," file-jsons) "]"))))

(defn- parse-json-string-at [^String s start]
  (let [n (count s)
        sb (StringBuilder.)]
    (loop [i (inc start)]
      (when (< i n)
        (let [c (.charAt s i)]
          (cond
            (= c \") (str sb)
            (= c \\) (when (< (inc i) n)
                       (let [e (.charAt s (inc i))]
                         (case e
                           \n (do (.append sb \newline) (recur (+ i 2)))
                           \t (do (.append sb \tab) (recur (+ i 2)))
                           \r (do (.append sb \return) (recur (+ i 2)))
                           \b (do (.append sb \backspace) (recur (+ i 2)))
                           \f (do (.append sb \formfeed) (recur (+ i 2)))
                           \/ (do (.append sb \/) (recur (+ i 2)))
                           \u (let [end (min n (+ i 6))
                                    h (subs s (+ i 2) end)]
                                (.append sb (char (try (Integer/parseInt h 16) (catch Exception _ 63))))
                                (recur end))
                           (do (.append sb e) (recur (+ i 2))))))
            :else (do (.append sb c) (recur (inc i)))))))))

(declare json-parse)

(defn extract-field [field json-str]
  (when (and field json-str)
    (let [s (str json-str)
          parsed (when (str/starts-with? (str/trim s) "{")
                   (try (json-parse s) (catch Exception _ nil)))]
      (if (map? parsed)
        (let [v (get parsed field)]
          (cond
            (string? v) v
            (number? v) (str v)
            (boolean? v) (str v)
            :else nil))
        (let [key-pat (re-pattern (str "\"" (java.util.regex.Pattern/quote (str field)) "\"\\s*:\\s*"))
              m (re-matcher key-pat s)]
          (when (.find m)
            (let [pos (.end m)]
              (when (< pos (count s))
                (if (= (.charAt s pos) \")
                  (parse-json-string-at s pos)
                  (let [rest-str (subs s pos)]
                    (or (second (re-find #"^(-?\d+)" rest-str))
                        (second (re-find #"^(true|false)\b" rest-str)))))))))))))

(def ^:dynamic *account-index* nil)

;; --os OS: target OS for execute/session/service, nil = API default (linux)
(def ^:dynamic *target-os* nil)

(defn normalize-os
  "Lowercase and validate a target OS. Returns \"linux\" or \"freebsd\", nil on invalid."
  [v]
  (let [s (str/lower-case (or v ""))]
    (when (#{"linux" "freebsd"} s) s)))

(defn os-json
  "JSON fragment adding \"os\" to a request body only when --os was given."
  []
  (if *target-os* (str ",\"os\":\"" *target-os* "\"") ""))

(defn- unsandbox-home-dir
  "~/.unsandbox, or nil when HOME is unset or empty (never \"/.unsandbox\")."
  []
  (let [h (System/getenv "HOME")]
    (when (seq h) (str h "/.unsandbox"))))

(defn load-accounts-csv [path index]
  (when (and path (.exists (io/file path)))
    (try
      (let [lines (str/split-lines (slurp path))
            rows (->> lines
                      (filter #(and (> (count %) 0)
                                    (not (str/starts-with? % "#"))))
                      ;; public_key,secret_key[,label...] -- extra fields are labels
                      (map #(str/split % #"," -1))
                      (filter #(>= (count %) 2)))]
        (when (and (>= index 0) (< index (count rows)))
          (let [row (nth rows index)]
            [(str/trim (first row)) (str/trim (second row))])))
      (catch Exception _ nil))))

(defn get-api-keys []
  (let [public-key (System/getenv "UNSANDBOX_PUBLIC_KEY")
        secret-key (System/getenv "UNSANDBOX_SECRET_KEY")
        api-key (System/getenv "UNSANDBOX_API_KEY")
        home-csv (some-> (unsandbox-home-dir) (str "/accounts.csv"))
        account-idx (or *account-index* 0)]
    (cond
      ;; --account N: load row N from accounts.csv, bypasses env vars
      (some? *account-index*)
      (or (load-accounts-csv home-csv account-idx)
          (load-accounts-csv "./accounts.csv" account-idx)
          (do
            (binding [*out* *err*]
              (println (str "Error: account " account-idx " not found in accounts.csv")))
            (System/exit 1)))
      ;; env vars
      (and public-key secret-key) [public-key secret-key]
      api-key [api-key nil]
      ;; accounts.csv fallback (row 0 or UNSANDBOX_ACCOUNT)
      :else
      (let [row-idx (if-let [acc (System/getenv "UNSANDBOX_ACCOUNT")]
                      (try
                        (let [n (Integer/parseInt (str/trim acc))]
                          (if (>= n 0) n 0))
                        (catch Exception _ 0))
                      0)]
        (or (load-accounts-csv home-csv row-idx)
            (load-accounts-csv "./accounts.csv" row-idx)
            (do
              (binding [*out* *err*]
                (println "Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set (or UNSANDBOX_API_KEY for backwards compat)"))
              (System/exit 1)))))))

(defn get-api-key []
  (first (get-api-keys)))

(defn hmac-sha256 [secret message]
  (let [mac (javax.crypto.Mac/getInstance "HmacSHA256")
        secret-key (javax.crypto.spec.SecretKeySpec. (.getBytes secret "UTF-8") "HmacSHA256")]
    (.init mac secret-key)
    (let [bytes (.doFinal mac (.getBytes message "UTF-8"))]
      (apply str (map #(format "%02x" %) bytes)))))

(defn make-signature [secret-key timestamp method path body]
  ;; Server verifies HMAC against our path without its query string
  (let [message (str timestamp ":" method ":" (first (str/split path #"\?" 2)) ":" body)]
    (hmac-sha256 secret-key message)))

(defn check-clock-drift-error [response]
  (let [has-timestamp (or (str/includes? response "timestamp")
                          (str/includes? response "\"timestamp\""))
        has-401 (str/includes? response "401")
        has-expired (str/includes? response "expired")
        has-invalid (str/includes? response "invalid")]
    (when (and has-timestamp (or has-401 has-expired has-invalid))
      (binding [*out* *err*]
        (println (str red "Error: Request timestamp expired (must be within 5 minutes of server time)" reset))
        (println (str yellow "Your computer's clock may have drifted." reset))
        (println "Check your system time and sync with NTP if needed:")
        (println "  Linux:   sudo ntpdate -s time.nist.gov")
        (println "  macOS:   sudo sntp -sS time.apple.com")
        (println "  Windows: w32tm /resync"))
      (System/exit 1))))

(defn- strip-header-ctl
  "Drop every control char (0x00-0x1f, 0x7f) so a header value can never
  inject CR/LF into extra HTTP headers or curl config lines."
  [s]
  (str/replace (str s) #"[\x00-\x1f\x7f]" ""))

(defn- secret-header
  "One entry of our dedicated secret header list: a {:secret-header text} map
  (control chars stripped) that curl-run writes into a private 0600 -K config.
  It is not a string, so it can never ride curl's argv."
  [text]
  {:secret-header (strip-header-ctl text)})

(defn- sudo-header-list
  "X-Sudo-OTP / X-Sudo-Challenge as a dedicated secret header list for -K."
  [otp challenge-id]
  [(secret-header (str "X-Sudo-OTP: " (strip-header-ctl otp)))
   (secret-header (str "X-Sudo-Challenge: " (strip-header-ctl (or challenge-id ""))))])

(defn validate-ports!
  "Comma-separated integers 1..65535, normalised; prints an error to *err*
  and exits 1 on anything else so raw input never reaches our JSON body."
  [ports]
  (let [parts (map str/trim (str/split (str ports) #"," -1))]
    (if (every? (fn [p] (and (re-matches #"[0-9]{1,5}" p)
                             (<= 1 (Long/parseLong p) 65535)))
                parts)
      (str/join "," (map #(str (Long/parseLong %)) parts))
      (do
        (binding [*out* *err*]
          (println (str "Error: invalid ports '" ports "' (expected comma-separated integers 1-65535)")))
        (System/exit 1)))))

(defn validate-vcpu!
  "vcpu as a positive integer; prints an error to *err* and exits 1 otherwise."
  [vcpu]
  (let [s (str/trim (str vcpu))]
    (if (and (re-matches #"[0-9]{1,9}" s) (pos? (Long/parseLong s)))
      (Long/parseLong s)
      (do
        (binding [*out* *err*]
          (println (str "Error: invalid vcpu '" vcpu "' (expected a positive integer)")))
        (System/exit 1)))))

(defn validate-resource-id!
  "Resource ID safe for a URL path segment ([A-Za-z0-9._-], 1-256 chars, no '..');
  prints an error to *err* and exits 1 otherwise."
  [id]
  (let [s (str id)]
    (if (and (<= 1 (count s) 256)
             (re-matches #"[A-Za-z0-9._-]+" s)
             (not (str/includes? s "..")))
      s
      (do
        (binding [*out* *err*]
          (println (str "Error: invalid resource id '" s "' (expected 1-256 chars of [A-Za-z0-9._-], no '..')")))
        (System/exit 1)))))

(defn build-auth-headers
  "Auth headers as a dedicated secret header list (never -H argv pairs)."
  [public-key secret-key method path body]
  (if secret-key
    (let [timestamp (str (quot (System/currentTimeMillis) 1000))
          signature (make-signature secret-key timestamp method path body)]
      [(secret-header (str "Authorization: Bearer " (strip-header-ctl public-key)))
       (secret-header (str "X-Timestamp: " timestamp))
       (secret-header (str "X-Signature: " signature))])
    [(secret-header (str "Authorization: Bearer " (strip-header-ctl public-key)))]))

(declare json-parse extract-http-code extract-body)

(defn- non-empty-str [v]
  (when (and (string? v) (seq v)) v))

(defn api-error-info
  "Pull our API's message, top-up URL (buy_credit_url, fund.card_url, topup_url)
  and retry hint (Retry-After header, else retry_after_s / retry_after) from an error response."
  [http-code body retry-after-header]
  (let [j (let [b (str/trim (or body ""))]
            (when (str/starts-with? b "{") (try (json-parse b) (catch Exception _ nil))))
        j (if (map? j) j {})
        fund (get j "fund")
        ->secs (fn [v]
                 (cond
                   (number? v) (max 0 (long (Math/ceil (double v))))
                   (string? v) (try (max 0 (long (Math/ceil (Double/parseDouble (str/trim v)))))
                                    (catch Exception _ nil))
                   :else nil))
        header-secs (when retry-after-header
                      (try (let [v (Long/parseLong (str/trim retry-after-header))] (when (>= v 0) v))
                           (catch Exception _ nil)))]
    {:status http-code
     :message (or (non-empty-str (get j "message")) (non-empty-str (get j "error")))
     :upgrade-url (or (non-empty-str (get j "buy_credit_url"))
                      (when (map? fund) (non-empty-str (get fund "card_url")))
                      (non-empty-str (get j "topup_url")))
     :retry-after (or header-secs
                      (->secs (get j "retry_after_s"))
                      (->secs (get j "retry_after")))}))

(defn format-api-error
  "\"Error: msg\" plus top-up and retry lines when known (402, credit 403, 429)."
  [{:keys [status message upgrade-url retry-after]}]
  (str "Error: " (or message (str "HTTP " status))
       (when upgrade-url (str "\nTop up credit: " upgrade-url))
       (when (and (= status 429) retry-after) (str "\nRetry after " retry-after "s"))))

(defn fail-http!
  "Print a structured API error to stderr and exit 1."
  [http-code body retry-after-header]
  (binding [*out* *err*]
    (println (str red (format-api-error (api-error-info http-code body retry-after-header)) reset)))
  (System/exit 1))

(defn- retry-after-from-headers
  "Last Retry-After value in a curl -D header dump, or nil."
  [header-file]
  (try
    (some->> (str/split-lines (slurp header-file))
             (keep #(second (re-find #"(?i)^retry-after:\s*(.+)$" %)))
             last
             str/trim)
    (catch Exception _ nil)))

(defn- secure-temp-file
  "Create an unpredictable temp file (Files/createTempFile, O_EXCL) with mode
  0600 from birth; returns its java.io.File. Callers delete it in finally."
  ^java.io.File [prefix suffix]
  (.toFile (java.nio.file.Files/createTempFile prefix suffix
             (into-array java.nio.file.attribute.FileAttribute
                         [(java.nio.file.attribute.PosixFilePermissions/asFileAttribute
                            (java.nio.file.attribute.PosixFilePermissions/fromString "rw-------"))]))))

(def ^:private curl-max-time "120")

(def ^:private curl-secret-header-re
  #"(?i)^(authorization|x-timestamp|x-signature|x-sudo-otp|x-sudo-challenge)\s*:")

(defn- curl-config-quote
  "s as a double-quoted curl config string: CR/LF/NUL dropped, backslash and quote escaped."
  [^String s]
  (str "\""
       (-> s
           (str/replace #"[\r\n\x00]" "")
           (str/replace "\\" "\\\\")
           (str/replace "\"" "\\\""))
       "\""))

(defn- split-secret-headers
  "[argv config-text]: each -H whose header is Authorization / X-Timestamp /
  X-Signature / X-Sudo-* moves out of argv into curl config syntax for -K."
  [args]
  (loop [xs (seq args) argv [] cfg []]
    (if-not xs
      [argv (apply str cfg)]
      (let [a (first xs) more (next xs)]
        (cond
          (map? a)
          (recur more argv (conj cfg (str "header = " (curl-config-quote (strip-header-ctl (:secret-header a))) "\n")))
          (and (= a "-H") more (re-find curl-secret-header-re (str (first more))))
          (recur (next more) argv (conj cfg (str "header = " (curl-config-quote (strip-header-ctl (first more))) "\n")))
          :else
          (recur more (conj argv a) cfg))))))

(defn curl-run
  "Run curl (never following redirects, so HMAC headers stay on our API host)
  with --connect-timeout / --max-time caps; returns {:code :body :retry-after}.
  Auth and sudo headers travel in a 0600 -K config file (deleted in finally),
  never on argv where ps / /proc could read them."
  [args]
  (let [hdr (secure-temp-file "un_clj_hdr" ".txt")
        cfg (atom nil)]
    (try
      (let [[argv cfg-text] (split-secret-headers args)
            _ (when (seq cfg-text)
                (reset! cfg (secure-temp-file "un_clj_cfg" ".conf"))
                (spit @cfg cfg-text))
            {:keys [out]} (apply sh (concat [(first argv) "--connect-timeout" "30" "--max-time" curl-max-time]
                                            (when @cfg ["-K" (.getPath ^java.io.File @cfg)])
                                            (rest argv)
                                            ["-D" (.getPath hdr) "-w" "\n%{http_code}"]))]
        {:code (extract-http-code out)
         :body (extract-body out)
         :retry-after (retry-after-from-headers hdr)})
      (finally
        (.delete hdr)
        (when-let [f @cfg] (.delete ^java.io.File f))))))

(defn- body-or-fail
  "Return body for 2xx; on any other status print our API's error and exit 1."
  [{:keys [code body retry-after]}]
  (check-clock-drift-error body)
  (if (< 199 code 300)
    body
    (fail-http! code body retry-after)))

(defn credit-or-rate-limited?
  "True for 402, 429, and 403 responses that ask for credit/payment."
  [code body]
  (or (= code 402) (= code 429)
      (and (= code 403)
           (let [{:keys [upgrade-url]} (api-error-info code body nil)
                 e (str/lower-case (str (extract-field "error" body) " " (extract-field "code" body)))]
             (boolean (or upgrade-url (re-find #"credit|payment|insufficient" e)))))))

(defn curl-post [api-key endpoint json-data]
  (let [tmp-file (secure-temp-file "un_clj_" ".json")
        [public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "POST" endpoint json-data)]
    (spit tmp-file json-data)
    (let [args (concat ["curl" "-s" "-X" "POST"
                        (str api-base endpoint)
                        "-H" "Content-Type: application/json"]
                       auth-headers
                       ["--data-binary" (str "@" (.getPath tmp-file))])
          resp (try (curl-run args) (finally (io/delete-file tmp-file true)))]
      (body-or-fail resp))))

(defn curl-get [api-key endpoint]
  (let [[public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "GET" endpoint "")
        args (concat ["curl" "-s"
                      (str api-base endpoint)]
                     auth-headers)]
    (body-or-fail (curl-run args))))

(defn curl-delete [api-key endpoint]
  (let [[public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "DELETE" endpoint "")
        args (concat ["curl" "-s" "-X" "DELETE"
                      (str api-base endpoint)]
                     auth-headers)]
    (body-or-fail (curl-run args))))

(defn extract-http-code
  "Extract HTTP code from response with status code appended"
  [response]
  (let [lines (str/split response #"\n")
        last-line (last lines)]
    (try
      (Integer/parseInt (str/trim last-line))
      (catch Exception _ 0))))

(defn extract-body
  "Extract body from response (everything except last line which is status code)"
  [response]
  (let [lines (str/split response #"\n")]
    (str/join "\n" (butlast lines))))

(defn handle-sudo-challenge
  "Handle 428 sudo OTP challenge - prompts user for OTP and retries the request"
  [response-data public-key secret-key method endpoint body]
  (let [challenge-id (extract-field "challenge_id" response-data)]
    (binding [*out* *err*]
      (println (str yellow "Confirmation required. Check your email for a one-time code." reset)))
    (when (nil? (System/console))
      (binding [*out* *err*]
        (println (str red "Error: sudo OTP required but stdin is not a terminal; re-run interactively" reset)))
      (System/exit 1))
    (print "Enter OTP: ")
    (flush)
    (let [otp (str/trim (or (read-line) ""))]
      (when (empty? otp)
        (binding [*out* *err*]
          (println "Error: Operation cancelled"))
        (System/exit 1))
      ;; Retry the request with sudo headers
      (let [auth-headers (build-auth-headers public-key secret-key method endpoint (or body ""))
            ;; dedicated secret header list: rides the private -K config, never argv
            sudo-headers (sudo-header-list otp challenge-id)
            content-type-headers (if body ["-H" "Content-Type: application/json"] [])
            ;; Body travels via a 0600 temp file, never on curl argv (ps / /proc).
            tmp (when (seq body) (secure-temp-file "un_clj_sudo" ".json"))
            _ (when tmp (spit tmp body))
            body-args (if tmp ["--data-binary" (str "@" (.getPath ^java.io.File tmp))] [])
            method-args (cond
                          (= method "DELETE") ["-X" "DELETE"]
                          (= method "POST") ["-X" "POST"]
                          :else ["-X" method])
            args (concat ["curl" "-s"]
                         method-args
                         [(str api-base endpoint)]
                         auth-headers
                         sudo-headers
                         content-type-headers
                         body-args)
            {http-code :code resp-body :body retry-after :retry-after}
            (try (curl-run args) (finally (when tmp (.delete ^java.io.File tmp))))]
        (if (and (>= http-code 200) (< http-code 300))
          {:success true :response resp-body}
          (do
            (binding [*out* *err*]
              (println (str red (format-api-error (api-error-info http-code resp-body retry-after)) reset)))
            {:success false}))))))

(defn curl-delete-with-sudo [api-key endpoint]
  "DELETE request that handles 428 sudo OTP challenge"
  (let [[public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "DELETE" endpoint "")
        args (concat ["curl" "-s" "-X" "DELETE"
                      (str api-base endpoint)]
                     auth-headers)
        {http-code :code body :body retry-after :retry-after} (curl-run args)]
    (check-clock-drift-error body)
    (cond
      (= http-code 428) (handle-sudo-challenge body public-key secret-key "DELETE" endpoint nil)
      (credit-or-rate-limited? http-code body) (fail-http! http-code body retry-after)
      :else {:success (and (>= http-code 200) (< http-code 300)) :response body :http-code http-code})))

(defn curl-post-with-sudo [api-key endpoint json-data]
  "POST request that handles 428 sudo OTP challenge"
  (let [tmp-file (secure-temp-file "un_clj_" ".json")
        [public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "POST" endpoint json-data)]
    (spit tmp-file json-data)
    (let [args (concat ["curl" "-s" "-X" "POST"
                        (str api-base endpoint)
                        "-H" "Content-Type: application/json"]
                       auth-headers
                       ["--data-binary" (str "@" (.getPath tmp-file))])
          {http-code :code body :body retry-after :retry-after}
          (try (curl-run args) (finally (io/delete-file tmp-file true)))]
      (do
        (check-clock-drift-error body)
        (cond
          (= http-code 428) (handle-sudo-challenge body public-key secret-key "POST" endpoint json-data)
          (credit-or-rate-limited? http-code body) (fail-http! http-code body retry-after)
          :else {:success (and (>= http-code 200) (< http-code 300)) :response body :http-code http-code})))))

(defn curl-put-text [endpoint body]
  (let [tmp-file (secure-temp-file "un_clj_" ".txt")
        [public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "PUT" endpoint body)]
    (spit tmp-file body)
    (let [args (concat ["curl" "-s" "-X" "PUT"
                        (str api-base endpoint)
                        "-H" "Content-Type: text/plain"]
                       auth-headers
                       ["--data-binary" (str "@" (.getPath tmp-file))])
          {status :code resp-body :body retry-after :retry-after}
          (try (curl-run args) (finally (io/delete-file tmp-file true)))]
      (check-clock-drift-error resp-body)
      (if (and (>= status 200) (< status 300))
        true
        (if (credit-or-rate-limited? status resp-body)
          (fail-http! status resp-body retry-after)
          (do (binding [*out* *err*]
                (println (str red (format-api-error (api-error-info status resp-body retry-after)) reset)))
              false))))))

(defn curl-patch [api-key endpoint json-data]
  (let [tmp-file (secure-temp-file "un_clj_" ".json")
        [public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "PATCH" endpoint json-data)]
    (spit tmp-file json-data)
    (let [args (concat ["curl" "-s" "-X" "PATCH"
                        (str api-base endpoint)
                        "-H" "Content-Type: application/json"]
                       auth-headers
                       ["--data-binary" (str "@" (.getPath tmp-file))])
          resp (try (curl-run args) (finally (io/delete-file tmp-file true)))]
      (body-or-fail resp))))

(defn curl-put [api-key endpoint json-data]
  (let [tmp-file (secure-temp-file "un_clj_" ".json")
        [public-key secret-key] (get-api-keys)
        auth-headers (build-auth-headers public-key secret-key "PUT" endpoint json-data)]
    (spit tmp-file json-data)
    (let [args (concat ["curl" "-s" "-X" "PUT"
                        (str api-base endpoint)
                        "-H" "Content-Type: application/json"]
                       auth-headers
                       ["--data-binary" (str "@" (.getPath tmp-file))])
          resp (try (curl-run args) (finally (io/delete-file tmp-file true)))]
      (body-or-fail resp))))

(defn service-domains-update [service-id mode domains-str]
  (let [api-key (get-api-key)
        valid-id (validate-resource-id! service-id)
        domains (->> (if (string? domains-str) (str/split domains-str #",") [])
                     (map str/trim)
                     (remove str/blank?))
        _ (when (and (or (= mode :add) (= mode :remove)) (empty? domains))
            (binding [*out* *err*]
              (println (str red "Error: --domains must contain at least one domain" reset)))
            (System/exit 1))
        wire-key (case mode
                   :add "add"
                   :remove "remove"
                   :set "custom_domains")
        items (str/join "," (map #(str "\"" (escape-json %) "\"") domains))
        json (str "{\"" wire-key "\":[" items "]}")
        endpoint (str "/services/" valid-id "/domains")]
    (println (curl-put api-key endpoint json))))

(defn set-unfreeze-on-demand [service-id enabled]
  (let [api-key (get-api-key)
        json (str "{\"unfreeze_on_demand\":" (if enabled "true" "false") "}")]
    (curl-patch api-key (str "/services/" (validate-resource-id! service-id)) json)
    (println (str green "Service unfreeze_on_demand set to " (if enabled "true" "false") reset))))

(defn set-show-freeze-page [service-id enabled]
  (let [api-key (get-api-key)
        json (str "{\"show_freeze_page\":" (if enabled "true" "false") "}")]
    (curl-patch api-key (str "/services/" (validate-resource-id! service-id)) json)
    (println (str green "Service show_freeze_page set to " (if enabled "true" "false") reset))))

(defn service-fork
  "Fork an existing service (POST /services/:id/fork). Only provided fields are sent."
  ([service-id] (service-fork service-id {}))
  ([service-id opts]
   (let [valid-id (validate-resource-id! service-id)
         name (:name opts)
         ports (:ports opts)
         vcpu (:vcpu opts)
         network (or (:network-mode opts) (:network_mode opts) (:network opts))
         start (:start opts)
         parts (cond-> []
                 (and name (not (str/blank? (str name))))
                 (conj (str "\"name\":\"" (escape-json (str name)) "\""))

                 (some? ports)
                 (conj (str "\"ports\":[" (validate-ports! (if (sequential? ports) (str/join "," ports) (str ports))) "]"))

                 (some? vcpu)
                 (conj (let [v (validate-vcpu! vcpu)]
                         (when (or (< v 1) (> v 8))
                           (binding [*out* *err*]
                             (println (str red "Error: invalid --vcpu '" vcpu "' (expected integer 1-8)" reset)))
                           (System/exit 1))
                         (str "\"vcpu\":" v)))

                 (and network (not (str/blank? (str network))))
                 (conj (let [nm (str network)]
                         (when-not (or (= nm "zerotrust") (= nm "semitrusted"))
                           (binding [*out* *err*]
                             (println (str red "Error: invalid --network '" nm "' (expected zerotrust or semitrusted)" reset)))
                           (System/exit 1))
                         (str "\"network_mode\":\"" nm "\"")))

                 (some? start)
                 (conj (str "\"start\":" (if start "true" "false"))))
         json (str "{" (str/join "," parts) "}")
         api-key (get-api-key)]
     (curl-post api-key (str "/services/" valid-id "/fork") json))))

(defn cli-service-fork [service-id name ports vcpu network no-start as-json]
  (let [opts (cond-> {}
               (and name (not (str/blank? name))) (assoc :name name)
               (some? ports) (assoc :ports ports)
               (some? vcpu) (assoc :vcpu vcpu)
               (and network (not (str/blank? network))) (assoc :network network)
               no-start (assoc :start false))
        response (service-fork service-id opts)]
    (if as-json
      (println response)
      (let [new-id (or (extract-field "id" response) (extract-field "service_id" response) "")
            new-name (extract-field "name" response)
            forked-from (extract-field "forked_from" response)
            url (extract-field "url" response)
            status (extract-field "status" response)]
        (println (str green "Service forked: " new-id reset))
        (when (and new-name (not (str/blank? new-name))) (println (str "Name: " new-name)))
        (when (and forked-from (not (str/blank? forked-from))) (println (str "Forked from: " forked-from)))
        (when (and url (not (str/blank? url))) (println (str "URL: " url)))
        (when (and status (not (str/blank? status))) (println (str "Status: " status)))))))

(defn validate-max-unattended! [raw]
  (let [s (str/trim (str raw))]
    (if (re-matches #"[0-9]+" s)
      (let [n (try (Integer/parseInt s) (catch Exception _ -1))]
        (if (and (>= n 1) (<= n 100))
          n
          (do
            (binding [*out* *err*]
              (println (str red "Error: --max-unattended requires an integer 1-100, got: " raw reset)))
            (System/exit 1))))
      (do
        (binding [*out* *err*]
          (println (str red "Error: --max-unattended requires an integer 1-100, got: " raw reset)))
        (System/exit 1)))))

(defn service-cron-get
  "Get service cron configuration (GET /services/:id/cron)."
  [service-id]
  (let [valid-id (validate-resource-id! service-id)
        api-key (get-api-key)]
    (curl-get api-key (str "/services/" valid-id "/cron"))))

(defn service-cron-set
  "Set service cron entry (PUT /services/:id/cron)."
  ([service-id schedule command] (service-cron-set service-id schedule command nil))
  ([service-id schedule command max-unattended]
   (let [valid-id (validate-resource-id! service-id)
         _ (when (str/blank? (str schedule))
             (binding [*out* *err*]
               (println (str red "Error: --cron-set schedule must not be empty" reset)))
             (System/exit 1))
         _ (when (str/blank? (str command))
             (binding [*out* *err*]
               (println (str red "Error: --cron-set command must not be empty" reset)))
             (System/exit 1))
         max-part (when (some? max-unattended)
                    (str ",\"max_unattended\":" (validate-max-unattended! max-unattended)))
         json (str "{\"entries\":[{\"schedule\":\"" (escape-json (str schedule))
                   "\",\"command\":\"" (escape-json (str command)) "\"}]" (or max-part "") "}")
         api-key (get-api-key)]
     (curl-put api-key (str "/services/" valid-id "/cron") json))))

(defn service-cron-sync
  "Sync service crontab (PUT /services/:id/cron)."
  ([service-id] (service-cron-sync service-id nil))
  ([service-id max-unattended]
   (let [valid-id (validate-resource-id! service-id)
         max-part (when (some? max-unattended)
                    (str ",\"max_unattended\":" (validate-max-unattended! max-unattended)))
         json (str "{\"sync_crontab\":true" (or max-part "") "}")
         api-key (get-api-key)]
     (curl-put api-key (str "/services/" valid-id "/cron") json))))

(defn service-cron-clear
  "Clear service cron configuration (DELETE /services/:id/cron)."
  [service-id]
  (let [valid-id (validate-resource-id! service-id)
        api-key (get-api-key)]
    (curl-delete api-key (str "/services/" valid-id "/cron"))))

(defn cli-service-cron [mode service-id schedule command max-unattended as-json]
  (case mode
    :get (let [response (service-cron-get service-id)]
           (if as-json
             (println response)
             (if (re-find #"\"entries\"\s*:\s*\[\s*\]" response)
               (println (str "No cron entries configured for service: " service-id))
               (println response))))
    :set (let [response (service-cron-set service-id schedule command max-unattended)]
           (if as-json
             (println response)
             (println (str green "Cron schedule updated: " service-id reset))))
    :sync (let [response (service-cron-sync service-id max-unattended)]
            (if as-json
              (println response)
              (println (str green "Crontab synced: " service-id reset))))
    :clear (let [response (service-cron-clear service-id)]
             (if as-json
               (println response)
               (println (str green "Cron schedule cleared: " service-id reset))))))

(def max-env-content-size 65536)

(defn read-env-file [path]
  (if (.exists (io/file path))
    (slurp path)
    (do
      (binding [*out* *err*]
        (println (str red "Error: Env file not found: " path reset)))
      (System/exit 1))))

(defn build-env-content [envs env-file]
  (let [file-lines (if env-file
                     (->> (str/split (read-env-file env-file) #"\n")
                          (map str/trim)
                          (filter #(and (> (count %) 0) (not (.startsWith % "#")))))
                     [])]
    (str/join "\n" (concat envs file-lines))))

(defn service-env-status [service-id]
  (let [api-key (get-api-key)]
    (curl-get api-key (str "/services/" (validate-resource-id! service-id) "/env"))))

(defn service-env-set [service-id env-content]
  (if (> (count env-content) max-env-content-size)
    (do
      (binding [*out* *err*]
        (println (str red "Error: Env content exceeds maximum size of 64KB" reset)))
      false)
    (curl-put-text (str "/services/" (validate-resource-id! service-id) "/env") env-content)))

(defn service-env-export [service-id]
  (let [api-key (get-api-key)]
    (curl-post api-key (str "/services/" (validate-resource-id! service-id) "/env/export") "{}")))

(defn service-env-delete [service-id]
  (let [api-key (get-api-key)]
    (try
      (curl-delete api-key (str "/services/" (validate-resource-id! service-id) "/env"))
      true
      (catch Exception _ false))))

(defn service-env-command [action target envs env-file]
  (case action
    "status" (if target
               (let [response (service-env-status target)
                     has-vault (= (extract-field "has_vault" response) "true")]
                 (if has-vault
                   (do
                     (println (str green "Vault: configured" reset))
                     (when-let [env-count (extract-field "env_count" response)]
                       (println (str "Variables: " env-count)))
                     (when-let [updated-at (extract-field "updated_at" response)]
                       (println (str "Updated: " updated-at))))
                   (println (str yellow "Vault: not configured" reset))))
               (do
                 (binding [*out* *err*]
                   (println (str red "Error: service env status requires service ID" reset)))
                 (System/exit 1)))
    "set" (if target
            (if (and (empty? envs) (nil? env-file))
              (do
                (binding [*out* *err*]
                  (println (str red "Error: service env set requires -e or --env-file" reset)))
                (System/exit 1))
              (let [env-content (build-env-content envs env-file)]
                (if (service-env-set target env-content)
                  (println (str green "Vault updated for service " target reset))
                  (do
                    (binding [*out* *err*]
                      (println (str red "Error: Failed to update vault" reset)))
                    (System/exit 1)))))
            (do
              (binding [*out* *err*]
                (println (str red "Error: service env set requires service ID" reset)))
              (System/exit 1)))
    "export" (if target
               (let [response (service-env-export target)
                     content (or (extract-field "env" response) (extract-field "content" response))]
                 (when content (print content)))
               (do
                 (binding [*out* *err*]
                   (println (str red "Error: service env export requires service ID" reset)))
                 (System/exit 1)))
    "delete" (if target
               (if (service-env-delete target)
                 (println (str green "Vault deleted for service " target reset))
                 (do
                   (binding [*out* *err*]
                     (println (str red "Error: Failed to delete vault" reset)))
                   (System/exit 1)))
               (do
                 (binding [*out* *err*]
                   (println (str red "Error: service env delete requires service ID" reset)))
                 (System/exit 1)))
    (do
      (binding [*out* *err*]
        (println (str red "Error: Unknown env action: " action reset))
        (println "Usage: un.clj service env <status|set|export|delete> <service_id>"))
      (System/exit 1))))

(defn- response-id
  "First non-empty id among keys (e.g. \"service_id\" then \"id\") in a JSON response."
  [response & ks]
  (some #(non-empty-str (extract-field % (str response))) ks))

(defn- require-response-id!
  "Our id from response under ks, or print an error naming what is missing and exit 1."
  [response what & ks]
  (or (apply response-id response ks)
      (do
        (binding [*out* *err*]
          (println (str red "Error: " what " response has no " (str/join " or " ks) reset)))
        (System/exit 1))))

(def ^:private job-terminal-statuses #{"completed" "failed" "timeout" "cancelled"})
(def ^:private job-max-wait-ms (* 10 60 1000))

(defn execute-async
  "Submit code asynchronously via POST /execute/async and return the parsed response map."
  ([language code]
   (execute-async (get-api-key) language code {}))
  ([a b c]
   (if (map? c)
     (execute-async (get-api-key) a b c)
     (execute-async a b c {})))
  ([api-key language code opts]
   (let [{:keys [env network vcpu return-artifact]} opts
         env-json (if (empty? env) ""
                    (str ",\"env\":{"
                         (str/join "," (map (fn [[k v]]
                                              (str "\"" (escape-json (if (keyword? k) (name k) (str k)))
                                                   "\":\"" (escape-json (str v)) "\""))
                                            env))
                         "}"))
         artifacts-json (if return-artifact ",\"return_artifact\":true" "")
         network-json (if network (str ",\"network_mode\":\"" (escape-json network) "\"") "")
         vcpu-json (if vcpu (str ",\"vcpu\":" (validate-vcpu! vcpu)) "")
         json (str "{\"language\":\"" (escape-json language) "\",\"code\":\"" (escape-json code) "\""
                   env-json artifacts-json network-json vcpu-json (os-json) "}")
         body (curl-post api-key "/execute/async" json)]
     (or (json-parse body) body))))

(defn get-job
  "Fetch async job status/result via GET /jobs/:id."
  ([job-id] (get-job (get-api-key) job-id))
  ([api-key job-id]
   (let [jid (validate-resource-id! job-id)
         body (curl-get api-key (str "/jobs/" jid))]
     (or (json-parse body) body))))

(defn cancel-job
  "Cancel an async job via DELETE /jobs/:id."
  ([job-id] (cancel-job (get-api-key) job-id))
  ([api-key job-id]
   (let [jid (validate-resource-id! job-id)
         body (curl-delete api-key (str "/jobs/" jid))]
     (or (json-parse body) body))))

(defn wait-for-job
  "Poll GET /jobs/:id (1s growing to 5s) until a terminal status; returns our
  parsed job map. Exits 1 loudly on a bad id, an unparseable body, or after
  ~10 minutes without a terminal status - never a faked result."
  [api-key job-id]
  (let [jid (validate-resource-id! job-id)
        deadline (+ (System/currentTimeMillis) job-max-wait-ms)]
    (loop [delay-ms 1000]
      (let [body (curl-get api-key (str "/jobs/" jid))
            job (json-parse body)]
        (when-not (map? job)
          (binding [*out* *err*]
            (println (str red "Error: unparseable job response for " jid ": " body reset)))
          (System/exit 1))
        (cond
          (contains? job-terminal-statuses (get job "status"))
          ;; Some job payloads nest stdout/stderr/exit_code under "result";
          ;; flatten them to top level, keeping our job's status & job_id.
          (if (and (not (contains? job "stdout")) (map? (get job "result")))
            (merge job (get job "result") (select-keys job ["status" "job_id"]))
            job)
          (>= (System/currentTimeMillis) deadline)
          (do
            (binding [*out* *err*]
              (println (str red "Error: job " jid " did not finish within "
                            (quot job-max-wait-ms 1000) "s (last status: " (get job "status") ")" reset)))
            (System/exit 1))
          :else (do
                  (Thread/sleep (long delay-ms))
                  (recur (min 5000 (long (* delay-ms 1.5))))))))))

(defn- job-exit-code
  "Integer exit_code from a parsed result map, or default when absent. A
  failed/timeout/cancelled status never yields 0, so a dead job cannot pass."
  [m default]
  (let [v (get m "exit_code")
        code (cond
               (number? v) (int v)
               (string? v) (or (try (Integer/parseInt v) (catch Exception _ nil)) default)
               :else default)]
    ;; Clamp to a valid process exit status: 0 stays 0 unless the job died,
    ;; 1..255 pass through, anything else (negative, >= 256) becomes 1.
    (cond
      (zero? code) (if (#{"failed" "timeout" "cancelled"} (get m "status")) 1 0)
      (and (> code 0) (< code 256)) (int code)
      :else 1)))

(defn- safe-artifact-filename?
  "Strict basename check for a server-supplied artifact filename: non-empty,
  at most 255 UTF-8 bytes, not \".\" or \"..\", no leading \"-\", no \"/\" or
  \"\\\", and no control bytes (< 0x20) or DEL (0x7F)."
  [name]
  (boolean
    (and (string? name)
         (seq name)
         (not (#{"." ".."} name))
         (not (str/starts-with? name "-"))
         (let [^bytes raw (.getBytes ^String name "UTF-8")]
           (and (<= (alength raw) 255)
                (not-any? (fn [b]
                            (let [u (bit-and (int b) 0xff)]
                              (or (< u 0x20) (= u 0x7F) (= u 0x2F) (= u 0x5C))))
                          raw))))))

(defn save-artifacts
  "Write execute-response artifacts into out-dir (or \".\"), creating it 0700
  if missing. Unsafe names are skipped, a symlink at our target is refused,
  and each file goes to a temp file in our directory (0700) that is then
  atomically renamed into place. Returns our count of artifacts not saved."
  [artifacts out-dir]
  (if-not (and (sequential? artifacts) (seq artifacts))
    0
    (let [dir (java.nio.file.Paths/get (or out-dir ".") (make-array String 0))
          no-links (make-array java.nio.file.LinkOption 0)
          perms (java.nio.file.attribute.PosixFilePermissions/fromString "rwx------")
          perm-attrs (into-array java.nio.file.attribute.FileAttribute
                                 [(java.nio.file.attribute.PosixFilePermissions/asFileAttribute perms)])
          dir-ok? (cond
                    (not (java.nio.file.Files/exists dir no-links))
                    (try
                      (java.nio.file.Files/createDirectories dir perm-attrs)
                      true
                      (catch Exception e
                        (binding [*out* *err*]
                          (println (str red "Error: cannot create artifact directory " dir ": " (.getMessage e) reset)))
                        false))
                    (not (java.nio.file.Files/isDirectory dir no-links))
                    (do
                      (binding [*out* *err*]
                        (println (str red "Error: artifact output path is not a directory: " dir reset)))
                      false)
                    :else true)]
      (if-not dir-ok?
        (count artifacts)
        (reduce
          (fn [failures artifact]
            (let [filename (when (map? artifact) (get artifact "filename"))
                  encoded (when (map? artifact)
                            (let [b (get artifact "content_base64")]
                              (if (string? b) b (get artifact "content"))))]
              (cond
                (not (safe-artifact-filename? filename))
                (do
                  (binding [*out* *err*]
                    (println (str "Warning: skipping artifact with unsafe filename " (pr-str filename))))
                  (inc failures))
                (not (string? encoded))
                (do
                  (binding [*out* *err*]
                    (println (str "Warning: skipping artifact " (pr-str filename) " with no content")))
                  (inc failures))
                :else
                (let [data (try (.decode (java.util.Base64/getMimeDecoder) ^String encoded)
                                (catch IllegalArgumentException e
                                  (binding [*out* *err*]
                                    (println (str "Warning: skipping artifact " (pr-str filename)
                                                  ": invalid base64 (" (.getMessage e) ")")))
                                  nil))]
                  (if (nil? data)
                    (inc failures)
                    (let [target (.resolve dir ^String filename)]
                      (try
                        (when (java.nio.file.Files/isSymbolicLink target)
                          (throw (java.io.IOException. "refusing to write through symlink")))
                        (let [tmp (java.nio.file.Files/createTempFile dir ".un-artifact." ".tmp" perm-attrs)]
                          (try
                            (java.nio.file.Files/write tmp ^bytes data (make-array java.nio.file.OpenOption 0))
                            (java.nio.file.Files/setPosixFilePermissions tmp perms)
                            (java.nio.file.Files/move tmp target
                              (into-array java.nio.file.CopyOption
                                          [java.nio.file.StandardCopyOption/ATOMIC_MOVE
                                           java.nio.file.StandardCopyOption/REPLACE_EXISTING]))
                            (finally
                              (java.nio.file.Files/deleteIfExists tmp))))
                        (binding [*out* *err*]
                          (println (str "Saved: " target)))
                        failures
                        (catch Exception e
                          (binding [*out* *err*]
                            (println (str red "Error: could not write artifact " target ": " (.getMessage e) reset)))
                          (inc failures)))))))))
          0
          artifacts)))))

(defn service-execute-result
  "POST /services/:id/execute and return our parsed result map. A 202 body
  carrying job_id without stdout is polled via GET /jobs/:job_id until
  terminal. Exits 1 if our response cannot be parsed."
  [api-key sid command]
  (let [json (str "{\"command\":\"" (escape-json command) "\"}")
        response (curl-post api-key (str "/services/" (validate-resource-id! sid) "/execute") json)
        parsed (json-parse response)]
    (when-not (map? parsed)
      (binding [*out* *err*]
        (println (str red "Error: unparseable service execute response: " response reset)))
      (System/exit 1))
    (if (and (non-empty-str (get parsed "job_id"))
             (not (contains? parsed "stdout")))
      (wait-for-job api-key (get parsed "job_id"))
      parsed)))

(def ^:private execute-input-files (atom []))

(defn execute-command
  ([file env-vars artifacts out-dir network vcpu]
   (execute-command file env-vars artifacts out-dir network vcpu @execute-input-files))
  ([file env-vars artifacts out-dir network vcpu input-files]
   (let [api-key (get-api-key)
         ext (get-extension file)
         code (slurp file)
         language (or (compound-extension-language file)
                      (get ext-map ext)
                      (detect-language-from-shebang code))
         ;; -a requests artifacts; -o DIR implies -a
         want-artifacts (boolean (or artifacts out-dir))]
     (when-not language
       (binding [*out* *err*]
         (println (str "Error: Unknown extension: " ext)))
       (System/exit 1))
     (let [env-json (if (empty? env-vars) ""
                      (str ",\"env\":{"
                           (str/join "," (map (fn [[k v]]
                                                (str "\"" (escape-json k) "\":\"" (escape-json v) "\""))
                                              env-vars))
                           "}"))
           input-files-json (build-input-files-json input-files)
           artifacts-json (if want-artifacts ",\"return_artifact\":true" "")
           network-json (if network (str ",\"network_mode\":\"" (escape-json network) "\"") "")
           vcpu-json (if vcpu (str ",\"vcpu\":" (validate-vcpu! vcpu)) "")
           json (str "{\"language\":\"" (escape-json language) "\",\"code\":\"" (escape-json code) "\""
                     env-json input-files-json artifacts-json network-json vcpu-json (os-json) "}")]
      (let [response (curl-post api-key "/execute" json)
            parsed (json-parse response)
            result (if (and (map? parsed)
                            (non-empty-str (get parsed "job_id"))
                            (not (#{"completed" "failed" "timeout" "cancelled"} (get parsed "status")))
                            (or (not (contains? parsed "stdout"))
                                (#{"pending" "running" "queued"} (get parsed "status"))))
                     (wait-for-job api-key (get parsed "job_id"))
                     parsed)
            [stdout-val stderr-val exit-code]
            (if (map? result)
              [(non-empty-str (get result "stdout"))
               (non-empty-str (get result "stderr"))
               (job-exit-code result 0)]
              [(extract-field "stdout" response)
               (extract-field "stderr" response)
               (job-exit-code {"exit_code" (extract-field "exit_code" response)
                               "status" (extract-field "status" response)}
                              0)])]
        (when stdout-val
          (print (str blue stdout-val reset))
          (flush))
        (when stderr-val
          (binding [*out* *err*]
            (print (str red stderr-val reset))
            (flush)))
        (let [artifact-failures (if want-artifacts
                                  (if (map? result)
                                    (save-artifacts (get result "artifacts") out-dir)
                                    (do
                                      (binding [*out* *err*]
                                        (println (str red "Error: could not parse execute response for artifacts" reset)))
                                      1))
                                  0)]
          (when (pos? artifact-failures)
            (binding [*out* *err*]
              (println (str red "Error: " artifact-failures " artifact(s) not saved" reset))))
          (System/exit (if (and (zero? exit-code) (pos? artifact-failures)) 1 exit-code))))))))

(declare write-owner-only)

(def ^:private session-multiplexer (atom nil))

(defn session-command
  ([action sid shell network vcpu input-files]
   (session-command action sid shell network vcpu input-files @session-multiplexer))
  ([action sid shell network vcpu input-files multiplexer]
   (let [api-key (get-api-key)]
     (case action
       :list (println (curl-get api-key "/sessions"))
       :kill (do
               (curl-delete api-key (str "/sessions/" (validate-resource-id! sid)))
               (println (str green "Session terminated: " sid reset)))
       :freeze (do
                 (curl-post api-key (str "/sessions/" (validate-resource-id! sid) "/freeze") "{}")
                 (println (str green "Session frozen: " sid reset)))
       :unfreeze (do
                   (curl-post api-key (str "/sessions/" (validate-resource-id! sid) "/unfreeze") "{}")
                   (println (str green "Session unfreezing: " sid reset)))
       :boost (let [v (if (nil? vcpu) 2 vcpu)]
                (if (or (not (integer? v)) (< v 1) (> v 8))
                  (do
                    (binding [*out* *err*]
                      (println (str red "Error: --vcpu must be between 1 and 8" reset)))
                    (System/exit 1))
                  (let [json (str "{\"vcpu\":" (validate-vcpu! v) "}")]
                    (curl-post api-key (str "/sessions/" (validate-resource-id! sid) "/boost") json)
                    (println (str green "Session boosted to " v " vCPU: " sid reset)))))
       :unboost (do
                  (curl-post api-key (str "/sessions/" (validate-resource-id! sid) "/unboost") "{}")
                  (println (str green "Session unboosted: " sid reset)))
       :create (let [sh (or shell "bash")
                     network-json (if network (str ",\"network_mode\":\"" (escape-json network) "\"") "")
                     vcpu-json (if vcpu (str ",\"vcpu\":" (validate-vcpu! vcpu)) "")
                     multiplexer-json (if (seq multiplexer) (str ",\"multiplexer\":\"" (escape-json multiplexer) "\"") "")
                     input-files-json (build-input-files-json input-files)
                     json (str "{\"shell\":\"" (escape-json sh) "\"" network-json vcpu-json multiplexer-json (os-json) input-files-json "}")]
                 (let [response (curl-post api-key "/sessions" json)
                       session-id (require-response-id! response "session create" "session_id" "id")]
                   (println (str yellow "Session created (WebSocket required)" reset))
                   (println (str "Session ID: " session-id))
                   (println response)))))))

;; --domains a.com,b.com on service create, sent as "custom_domains"
(def ^:private service-custom-domains (atom nil))
(def ^:private service-fork-id (atom nil))
(def ^:private service-fork-no-start (atom false))
(def ^:private service-fork-json (atom false))
(def ^:private service-cron-mode (atom nil))
(def ^:private service-cron-id (atom nil))
(def ^:private service-cron-schedule (atom nil))
(def ^:private service-cron-command (atom nil))
(def ^:private service-max-unattended (atom nil))

(declare service-lock service-unlock)

(defn service-command [action sid name ports bootstrap bootstrap-file service-type network vcpu input-files envs env-file unfreeze-on-demand]
  (let [api-key (get-api-key)]
    (case action
      :env (service-env-command sid name envs env-file)
      :list (println (curl-get api-key "/services"))
      :info (println (curl-get api-key (str "/services/" (validate-resource-id! sid))))
      :logs (println (curl-get api-key (str "/services/" (validate-resource-id! sid) "/logs?all=true")))
      :tail (println (curl-get api-key (str "/services/" (validate-resource-id! sid) "/logs")))
      :sleep (do
               (curl-post api-key (str "/services/" (validate-resource-id! sid) "/freeze") "{}")
               (println (str green "Service frozen: " sid reset)))
      :wake (do
              (curl-post api-key (str "/services/" (validate-resource-id! sid) "/unfreeze") "{}")
              (println (str green "Service unfreezing: " sid reset)))
      :destroy (let [result (curl-delete-with-sudo api-key (str "/services/" (validate-resource-id! sid)))]
                 (if (:success result)
                   (println (str green "Service destroyed: " sid reset))
                   (do
                     (binding [*out* *err*]
                       (println (str red "Error destroying service" reset)))
                     (System/exit 1))))
      :lock (service-lock sid)
      :unlock (service-unlock sid)
      :redeploy (if sid
                  (let [bootstrap-part (when bootstrap (str "\"bootstrap\":\"" (escape-json bootstrap) "\""))
                        bootstrap-content-part (when bootstrap-file
                                                 (if (.exists (io/file bootstrap-file))
                                                   (str "\"bootstrap_content\":\"" (escape-json (slurp bootstrap-file)) "\"")
                                                   (do
                                                     (binding [*out* *err*]
                                                       (println (str red "Error: Bootstrap file not found: " bootstrap-file reset)))
                                                     (System/exit 1))))
                        input-files-raw (build-input-files-json input-files)
                        input-files-part (when (seq input-files-raw)
                                           (subs input-files-raw 1))
                        parts (remove nil? [bootstrap-part bootstrap-content-part input-files-part])
                        json (str "{" (str/join "," parts) "}")]
                    (curl-post api-key (str "/services/" (validate-resource-id! sid) "/redeploy") json)
                    (println (str green "Service redeploying: " sid reset)))
                  (do
                    (binding [*out* *err*]
                      (println (str red "Error: --redeploy requires service ID" reset)))
                    (System/exit 1)))
      :resize (when sid
                (if (or (nil? vcpu) (< vcpu 1) (> vcpu 8))
                  (do
                    (binding [*out* *err*]
                      (println (str red "Error: --resize requires -v N (1-8)" reset)))
                    (System/exit 1))
                  (let [json (str "{\"vcpu\":" (validate-vcpu! vcpu) "}")
                        _ (curl-patch api-key (str "/services/" (validate-resource-id! sid)) json)
                        ram (* vcpu 2)]
                    (println (str green "Service resized to " vcpu " vCPU, " ram " GB RAM" reset)))))
      :set-unfreeze-on-demand (when sid
                                (set-unfreeze-on-demand sid unfreeze-on-demand))
      :show-freeze-page (when sid
                          (set-show-freeze-page sid true))
      :no-show-freeze-page (when sid
                             (set-show-freeze-page sid false))
      :auto-unfreeze (when sid
                       (set-unfreeze-on-demand sid true))
      :no-auto-unfreeze (when sid
                          (set-unfreeze-on-demand sid false))
      :add-domain (if (nil? @service-custom-domains)
                    (do
                      (binding [*out* *err*]
                        (println (str red "Error: --domains required with --add-domain" reset)))
                      (System/exit 1))
                    (service-domains-update sid :add @service-custom-domains))
      :remove-domain (if (nil? @service-custom-domains)
                       (do
                         (binding [*out* *err*]
                           (println (str red "Error: --domains required with --remove-domain" reset)))
                         (System/exit 1))
                       (service-domains-update sid :remove @service-custom-domains))
      :set-domains (if (nil? @service-custom-domains)
                     (do
                       (binding [*out* *err*]
                         (println (str red "Error: --domains required with --set-domains" reset)))
                       (System/exit 1))
                     (service-domains-update sid :set @service-custom-domains))
      :execute (when (and sid bootstrap)
                 (let [result (service-execute-result api-key sid bootstrap)
                       stdout-val (non-empty-str (get result "stdout"))
                       stderr-val (non-empty-str (get result "stderr"))
                       exit-code (job-exit-code result 0)]
                   (when stdout-val
                     (print (str blue stdout-val reset))
                     (flush))
                   (when stderr-val
                     (binding [*out* *err*]
                       (print (str red stderr-val reset))
                       (flush)))
                   (when-not (zero? exit-code)
                     (System/exit exit-code))))
      :dump-bootstrap (when sid
                        (binding [*out* *err*]
                          (println (str "Fetching bootstrap script from " sid "...")))
                        (let [result (service-execute-result api-key sid "cat /tmp/bootstrap.sh")
                              stdout-val (when (zero? (job-exit-code result 0))
                                           (non-empty-str (get result "stdout")))]
                          (if stdout-val
                            (let [script stdout-val
                                  dump-file (or bootstrap-file service-type)]
                              (if dump-file
                                (do
                                  (try
                                    (write-owner-only (java.nio.file.Paths/get dump-file (make-array String 0))
                                                      script "rwx------")
                                    (catch java.io.IOException e
                                      (binding [*out* *err*]
                                        (println (str red "Error: cannot write " dump-file ": " (.getMessage e) reset)))
                                      (System/exit 1)))
                                  (println (str "Bootstrap saved to " dump-file)))
                                (print script)))
                            (do
                              (binding [*out* *err*]
                                (println (str red "Error: Failed to fetch bootstrap (service not running or no bootstrap file)" reset)))
                              (System/exit 1)))))
      :create (when name
                (let [ports-json (if ports (str ",\"ports\":[" (validate-ports! ports) "]") "")
                      bootstrap-json (if bootstrap (str ",\"bootstrap\":\"" (escape-json bootstrap) "\"") "")
                      bootstrap-content-json (if bootstrap-file
                                               (str ",\"bootstrap_content\":\"" (escape-json (slurp bootstrap-file)) "\"")
                                               "")
                      service-type-json (if service-type (str ",\"service_type\":\"" (escape-json service-type) "\"") "")
                      network-json (if network (str ",\"network_mode\":\"" (escape-json network) "\"") "")
                      vcpu-json (if vcpu (str ",\"vcpu\":" (validate-vcpu! vcpu)) "")
                      unfreeze-on-demand-json (if (some? unfreeze-on-demand) (str ",\"unfreeze_on_demand\":" (if unfreeze-on-demand "true" "false")) "")
                      input-files-json (build-input-files-json input-files)
                      domains-json (if-let [d @service-custom-domains]
                                     (str ",\"custom_domains\":["
                                          (str/join "," (map #(str "\"" (escape-json %) "\"")
                                                             (remove str/blank? (map str/trim (str/split d #",")))))
                                          "]")
                                     "")
                      json (str "{\"name\":\"" (escape-json name) "\"" ports-json domains-json bootstrap-json bootstrap-content-json service-type-json network-json vcpu-json (os-json) unfreeze-on-demand-json input-files-json "}")
                      response (curl-post api-key "/services" json)
                      service-id (require-response-id! response "service create" "service_id" "id")]
                  (println (str green "Service created" reset))
                  (println (str "Service ID: " service-id))
                  (println response)
                  ;; Auto-set vault if env vars were provided
                  (when (and service-id (or (seq envs) env-file))
                    (let [env-content (build-env-content envs env-file)]
                      (when (> (count env-content) 0)
                        (if (service-env-set service-id env-content)
                          (println (str green "Vault configured with environment variables" reset))
                          (println (str yellow "Warning: Failed to set vault" reset)))))))))))

(defn- signed-post-http
  "Signed POST via java.net (no subprocess); returns [http-code body] for any status."
  [public-key secret-key endpoint body]
  (let [timestamp (str (quot (System/currentTimeMillis) 1000))
        conn (doto ^java.net.HttpURLConnection (.openConnection (java.net.URL. (str api-base endpoint)))
               ;; Never follow redirects: HMAC headers must not leak to another host
               (.setInstanceFollowRedirects false)
               (.setRequestMethod "POST")
               (.setConnectTimeout 30000)
               (.setReadTimeout 30000)
               (.setRequestProperty "Authorization" (str "Bearer " (strip-header-ctl public-key)))
               (.setRequestProperty "Content-Type" "application/json")
               (.setDoOutput true))]
    (when secret-key
      (.setRequestProperty conn "X-Timestamp" timestamp)
      (.setRequestProperty conn "X-Signature" (make-signature secret-key timestamp "POST" endpoint body)))
    (with-open [os (.getOutputStream conn)] (.write os (.getBytes ^String body "UTF-8")))
    (let [code (.getResponseCode conn)
          stream (if (< 199 code 300) (.getInputStream conn) (.getErrorStream conn))]
      [code (if stream (slurp stream :encoding "UTF-8") "")])))

(defn- fmt-expiry
  "valid_through (ms since epoch, string) -> [ISO-8601 UTC, \"<d>d <h>h <m>m\"]"
  [vt]
  (if-let [ms (when vt (try (Long/parseLong vt) (catch Exception _ nil)))]
    (let [secs (quot ms 1000)
          left (- secs (quot (System/currentTimeMillis) 1000))]
      [(.format (.withZone (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss'Z'")
                           java.time.ZoneOffset/UTC)
                (java.time.Instant/ofEpochSecond secs))
       (if (<= left 0) "expired"
           (str (quot left 86400) "d " (quot (mod left 86400) 3600) "h " (quot (mod left 3600) 60) "m"))])
    ["N/A" "N/A"]))

(defn- percent-encode
  "Percent-encode every UTF-8 byte outside [A-Za-z0-9._~-] as %XX."
  [^String s]
  (apply str (map (fn [b]
                    (let [b (bit-and (int b) 0xff)
                          c (char b)]
                      (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (#{\. \_ \~ \-} c))
                        (str c)
                        (format "%%%02X" b))))
                  (.getBytes s "UTF-8"))))

(defn safe-browser-url?
  "True only for http(s)://HOST... with a non-empty host not starting with '-'
  and no whitespace or control characters anywhere."
  [url]
  (boolean
   (and (string? url)
        (not-any? #(let [n (int %)] (or (<= n 32) (= n 127))) url)
        (let [lower (str/lower-case url)
              rest-part (cond (str/starts-with? lower "https://") (subs url 8)
                              (str/starts-with? lower "http://") (subs url 7))]
          (and rest-part
               (seq rest-part)
               (not (#{\- \/ \? \# \@ \:} (first rest-part))))))))

(defn open-browser
  "Launch xdg-open with an argv vector (ProcessBuilder, no shell) for safe http(s) URLs only."
  [url]
  (if (safe-browser-url? url)
    (try
      (-> (ProcessBuilder. ^"[Ljava.lang.String;" (into-array String ["xdg-open" url]))
          (.redirectErrorStream true)
          (.redirectOutput java.lang.ProcessBuilder$Redirect/DISCARD)
          (.start))
      (catch Exception _ nil))
    (binding [*out* *err*]
      (println (str red "Error: Refusing to open unsafe URL" reset)))))

(defn validate-key [api-key buy-credit?]
  (let [[public-key secret-key] (get-api-keys)]
    (if buy-credit?
      (let [url (str portal-base "/buy-credit?key=" (percent-encode public-key))]
        (println "Opening buy credit page in browser...")
        (println (str "If browser doesn't open, visit: " url))
        (open-browser url))
      (let [[code response] (try (signed-post-http public-key secret-key "/keys/validate" "")
                                 (catch java.io.IOException e
                                   (binding [*out* *err*] (println (str red "Error: " (.getMessage e) reset)))
                                   (System/exit 1)))
            [state reason]
            (cond
              (= code 200) (let [st (or (extract-field "status" response)
                                        (if (re-find #"\"valid\"\s*:\s*true" response) "active" "invalid"))]
                             [st (str "status " st)])
              (= code 401) (let [r (or (extract-field "error" response) "unauthorized")]
                             [(cond (#{":expired" "expired"} r) "expired"
                                    (#{":suspended" "suspended"} r) "suspended"
                                    :else "invalid") r])
              :else (do (binding [*out* *err*]
                          (println (str red (format-api-error (api-error-info code response nil)) reset)))
                        (System/exit 4)))]
        (case state
          "active"
          (let [[expires remaining] (fmt-expiry (extract-field "valid_through" response))]
            (println (str green "Valid" reset))
            (println (str "Public Key: " public-key))
            ;; Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
            ;; (-1 free, 0 demo, other credit). Tier itself is never printed.
            (let [b (extract-field "billing" response)
                  tier (second (re-find #"\"tier\"\s*:\s*(-?\d+)" response))
                  billing (cond (seq b) b
                                (= tier "-1") "free"
                                (= tier "0") "demo"
                                tier "credit"
                                :else "N/A")
                  credit (when (= billing "credit")
                           (second (re-find #"\"credit_balance_usd\"\s*:\s*\"([^\"]*)\"" response)))]
              (println (str "Billing: " billing))
              (println (str "Concurrency: " (or (extract-field "concurrency" response) "N/A")))
              (when credit (println (str "Credit: $" credit))))
            (println (str "Status: " (or (extract-field "status" response) "N/A")))
            (println (str "Expires: " expires))
            (println (str "Time Remaining: " remaining)))
          "expired"
          (do (println (str red "Expired" reset))
              (println (str "Public Key: " public-key))
              (println (str yellow "To buy credit: Visit " portal-base "/buy-credit?key=" (percent-encode public-key) reset))
              (System/exit 3))
          "suspended"
          (do (println (str red "Suspended" reset))
              (println (str "Public Key: " public-key))
              (System/exit 3))
          (do (println (str red "Invalid" reset))
              (println (str "Public Key: " public-key))
              (println (str "Reason: " reason))
              (System/exit 3)))))))

(defn key-command [buy-credit?]
  (let [api-key (get-api-key)]
    (validate-key api-key buy-credit?)))

;; ---------------------------------------------------------------------------
;; un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
;; ---------------------------------------------------------------------------

(def ^:private owner-only-file
  (java.nio.file.attribute.PosixFilePermissions/fromString "rw-------"))

(defn- sha256-hex [s]
  (let [md (java.security.MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" %) (.digest md (.getBytes s "UTF-8"))))))

(defn- stdin-tty? []
  (when-let [console (System/console)]
    ;; Java 22+ returns a Console even when redirected; ask isTerminal() there
    (try
      (boolean (clojure.lang.Reflector/invokeInstanceMethod console "isTerminal" (object-array 0)))
      (catch Exception _ true))))

(defn- write-owner-only
  "Atomic private write: refuse symlinks (dangling ones too), create a random
  CREATE_NEW (O_CREAT|O_EXCL) 0600 temp in path's directory BEFORE writing
  content, then atomically rename over path. Our temp is removed on any error.
  Optional perms (e.g. \"rwx------\" for an executable bootstrap) are applied
  to our temp before our rename; default is 0600."
  ([^java.nio.file.Path path ^String content]
   (write-owner-only path content "rw-------"))
  ([^java.nio.file.Path path ^String content ^String perms]
  (let [^java.nio.file.Path path (.toAbsolutePath path)
        final-perms (java.nio.file.attribute.PosixFilePermissions/fromString perms)]
    (when (java.nio.file.Files/isSymbolicLink path)
      (throw (java.io.IOException. (str "Refusing to follow symlink: " path))))
    (let [prefix (str "." (.getFileName path) ".")
          ;; [tmp posix?]: 0600 at creation on POSIX; on a filesystem without
          ;; POSIX attributes (e.g. Windows) fall back to File owner-only bits.
          [tmp posix?] (try
                         [(java.nio.file.Files/createTempFile (.getParent path) prefix ".tmp"
                            (into-array java.nio.file.attribute.FileAttribute
                                        [(java.nio.file.attribute.PosixFilePermissions/asFileAttribute owner-only-file)]))
                          true]
                         (catch UnsupportedOperationException _
                           [(java.nio.file.Files/createTempFile (.getParent path) prefix ".tmp"
                              (make-array java.nio.file.attribute.FileAttribute 0))
                            false]))]
      (try
        (if posix?
          (java.nio.file.Files/setPosixFilePermissions tmp owner-only-file)
          (let [f (.toFile tmp)]
            (.setReadable f false false) (.setReadable f true true)
            (.setWritable f false false) (.setWritable f true true)))
        (java.nio.file.Files/write tmp (.getBytes content "UTF-8") (make-array java.nio.file.OpenOption 0))
        (if posix?
          (java.nio.file.Files/setPosixFilePermissions tmp final-perms)
          (when (.contains perms "x")
            (.setExecutable (.toFile tmp) true true)))
        (try
          (java.nio.file.Files/move tmp path
            (into-array java.nio.file.CopyOption
                        [java.nio.file.StandardCopyOption/ATOMIC_MOVE
                         java.nio.file.StandardCopyOption/REPLACE_EXISTING]))
          (catch java.nio.file.AtomicMoveNotSupportedException _
            (java.nio.file.Files/move tmp path
              (into-array java.nio.file.CopyOption
                          [java.nio.file.StandardCopyOption/REPLACE_EXISTING]))))
        (finally
          (java.nio.file.Files/deleteIfExists tmp)))))))

(defn- credentials-csv-path []
  "The accounts.csv the credentials came from, or nil (env vars). Mirrors get-api-keys."
  (let [env-creds? (or (and (System/getenv "UNSANDBOX_PUBLIC_KEY") (System/getenv "UNSANDBOX_SECRET_KEY"))
                       (System/getenv "UNSANDBOX_API_KEY"))
        idx (cond
              (some? *account-index*) *account-index*
              env-creds? nil
              :else (if-let [acc (System/getenv "UNSANDBOX_ACCOUNT")]
                      (try
                        (let [n (Integer/parseInt (str/trim acc))]
                          (if (>= n 0) n 0))
                        (catch Exception _ 0))
                      0))]
    (when (some? idx)
      (first (filter #(load-accounts-csv % idx)
                     (remove nil? [(some-> (unsandbox-home-dir) (str "/accounts.csv")) "./accounts.csv"]))))))

(defn- rewrite-accounts-csv [csv-path public-key new-secret]
  "Replace the secret on the line whose first field equals public-key. Every other
  line, field, comment and the order stay as they are. Refuses symlinks; random
  O_EXCL 0600 temp + atomic rename (write-owner-only)."
  (let [path (.toAbsolutePath (java.nio.file.Paths/get csv-path (make-array String 0)))
        lines (str/split (slurp (.toFile path)) #"\n" -1)
        idx (first (keep-indexed
                     (fn [i line]
                       (let [t (str/trim line)
                             fields (str/split line #"," -1)]
                         (when (and (seq t) (not (str/starts-with? t "#"))
                                    (>= (count fields) 2)
                                    (= (str/trim (first fields)) public-key))
                           i)))
                     lines))]
    (when idx
      (let [fields (str/split (nth lines idx) #"," -1)
            updated (assoc (vec lines) idx (str/join "," (assoc (vec fields) 1 new-secret)))]
        (write-owner-only path (str/join "\n" updated))
        true))))

(defn- rotate-post
  "POST /keys/self/rotate-secret; returns [http-code body retry-after]. Sudo
  headers (control chars stripped) ride curl-run's private 0600 -K config,
  never the command line. 402 /
  credit-403 / 429 are reported by key-rotate-command after our OTP challenge
  file is handled."
  [public-key secret-key otp challenge]
  (let [endpoint "/keys/self/rotate-secret"
        body "{}"
        auth-headers (build-auth-headers public-key secret-key "POST" endpoint body)
        sudo-headers (if otp (sudo-header-list otp challenge) [])
        args (concat ["curl" "-s" "-X" "POST"
                      (str api-base endpoint)
                      "-H" "Content-Type: application/json"]
                     auth-headers
                     sudo-headers
                     ["--data-binary" body])
        {:keys [code body retry-after]} (curl-run args)]
    [code body retry-after]))

(defn- rotate-fail [http-code body]
  (binding [*out* *err*]
    (cond
      (and (= http-code 403) (= (extract-field "error" body) "email_required"))
      (do (println "Error: this key has no email; add one or use POST /keys/recover")
          (System/exit 3))
      (= http-code 401)
      (do (println "Error: authentication failed")
          (System/exit 3))
      :else
      (do (println (str "Error: " (or (extract-field "message" body)
                                      (extract-field "error" body)
                                      (str "HTTP " http-code))))
          (System/exit 4)))))

(defn key-rotate-command [otp]
  (let [[public-key secret-key] (get-api-keys)
        unsandbox-dir (java.nio.file.Paths/get
                       (or (unsandbox-home-dir)
                           (do (binding [*out* *err*]
                                 (println "Error: HOME is not set; cannot store rotation challenge"))
                               (System/exit 2)))
                       (make-array String 0))
        challenge-file (.resolve unsandbox-dir
                                 (str "rotate-" (subs (sha256-hex public-key) 0 16) ".challenge"))
        [http-code body retry-after]
        (if otp
          (let [challenge (try (str/trim (slurp (.toFile challenge-file)))
                               (catch Exception _
                                 (binding [*out* *err*]
                                   (println "Error: no rotation in progress; run: un key --rotate"))
                                 (System/exit 2)))
                [code :as result] (rotate-post public-key secret-key (str/trim otp) challenge)]
            ;; Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx
            ;; so a mistyped code or a rate limit can be retried.
            (when (or (< 199 code 300) (= code 404) (= code 410))
              (java.nio.file.Files/deleteIfExists challenge-file))
            result)
          (let [[code resp :as result] (rotate-post public-key secret-key nil nil)]
            (if (not= code 428)
              result
              (let [challenge (or (extract-field "challenge_id" resp) "")]
                (if (stdin-tty?)
                  (do
                    (binding [*out* *err*]
                      (println "One-time code emailed to the key owner.")
                      (print "Code: ")
                      (flush))
                    (let [code-in (str/trim (or (read-line) ""))]
                      (when (empty? code-in)
                        (binding [*out* *err*] (println "Error: cancelled"))
                        (System/exit 1))
                      (rotate-post public-key secret-key code-in challenge)))
                  (do
                    (when-not (java.nio.file.Files/isDirectory unsandbox-dir (make-array java.nio.file.LinkOption 0))
                      (java.nio.file.Files/createDirectories unsandbox-dir
                        (into-array java.nio.file.attribute.FileAttribute
                                    [(java.nio.file.attribute.PosixFilePermissions/asFileAttribute
                                       (java.nio.file.attribute.PosixFilePermissions/fromString "rwx------"))])))
                    (write-owner-only challenge-file challenge)
                    (println "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
                    (System/exit 0)))))))]
    (when (credit-or-rate-limited? http-code body)
      (binding [*out* *err*]
        (println (str red (format-api-error (api-error-info http-code body retry-after)) reset)))
      (System/exit 4))
    (when (not= http-code 200)
      (rotate-fail http-code body))
    (let [new-secret (extract-field "secret" body)]
      (when-not new-secret
        (binding [*out* *err*] (println "Error: API returned no secret"))
        (System/exit 4))
      (let [csv-path (credentials-csv-path)]
        (if (and csv-path (rewrite-accounts-csv csv-path public-key new-secret))
          (println (str "Secret rotated. Updated " csv-path " (public key " public-key ")."))
          (do
            (println (str "New secret (shown once, store it now): " new-secret))
            (println "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")))))))

(defn get-languages-cache-path []
  (some-> (unsandbox-home-dir) (str "/languages.json")))

(defn load-languages-cache []
  (let [cache-path (get-languages-cache-path)]
    ;; Never read through a symlinked cache (dangling ones included)
    (when (and cache-path
               (not (java.nio.file.Files/isSymbolicLink (.toPath (io/file cache-path))))
               (.exists (io/file cache-path)))
      (try
        (let [content (slurp cache-path)
              timestamp (extract-field "timestamp" content)]
          (when timestamp
            (let [cache-time (Long/parseLong timestamp)
                  now (quot (System/currentTimeMillis) 1000)]
              (when (< (- now cache-time) languages-cache-ttl)
                content))))
        (catch Exception _ nil)))))

(defn save-languages-cache
  "Best effort: refuses a symlinked cache and writes atomically (0600 temp +
  rename) via write-owner-only. A cache failure never breaks our command."
  [languages-json]
  (when-let [cache-path (get-languages-cache-path)]
    (try
      (let [cache-dir (.getParent (io/file cache-path))]
        (.mkdirs (io/file cache-dir))
        (let [timestamp (quot (System/currentTimeMillis) 1000)
              cache-content (str "{\"languages\":" languages-json ",\"timestamp\":" timestamp "}")]
          (write-owner-only (.toPath (io/file cache-path)) cache-content)))
      (catch Exception _ nil))))

(defn languages-command [json-output?]
  (let [api-key (get-api-key)
        ;; Try cache first
        cached (load-languages-cache)
        response (if cached
                   cached
                   (let [resp (curl-get api-key "/languages")]
                     ;; Extract and cache the languages array
                     (when-let [match (re-find #"\"languages\":\s*\[([^\]]*)\]" resp)]
                       (save-languages-cache (str "[" (second match) "]")))
                     resp))]
    (if json-output?
      ;; Extract language names and output as JSON array
      (let [langs (re-seq #"\"name\":\"([^\"]+)\"" response)
            names (map second langs)]
        (println (str "[" (str/join "," (map #(str "\"" % "\"") names)) "]")))
      ;; Output one language per line
      (let [langs (re-seq #"\"name\":\"([^\"]+)\"" response)
            names (map second langs)]
        (doseq [name names]
          (println name))))))

;; Image command functions
(def image-list-filters #{"owned" "shared" "public"})

(defn image-list
  ([] (image-list nil))
  ([filter-type]
   (when (and filter-type (not (image-list-filters filter-type)))
     (binding [*out* *err*]
       (println (str red "Error: invalid image list filter '" filter-type "' (expected owned, shared, or public)" reset)))
     (System/exit 1))
   (let [api-key (get-api-key)]
     (println (curl-get api-key (if filter-type (str "/images/" filter-type) "/images"))))))

(defn image-info [id]
  (let [api-key (get-api-key)]
    (println (curl-get api-key (str "/images/" (validate-resource-id! id))))))

(defn image-delete [id]
  (let [api-key (get-api-key)
        result (curl-delete-with-sudo api-key (str "/images/" (validate-resource-id! id)))]
    (if (:success result)
      (println (str green "Image deleted: " id reset))
      (do
        (binding [*out* *err*]
          (println (str red "Error deleting image" reset)))
        (System/exit 1)))))

(defn image-lock [id]
  (let [api-key (get-api-key)]
    (curl-post api-key (str "/images/" (validate-resource-id! id) "/lock") "{}")
    (println (str green "Image locked: " id reset))))

(defn image-unlock [id]
  (let [api-key (get-api-key)
        result (curl-post-with-sudo api-key (str "/images/" (validate-resource-id! id) "/unlock") "{}")]
    (if (:success result)
      (println (str green "Image unlocked: " id reset))
      (do
        (binding [*out* *err*]
          (println (str red "Error unlocking image" reset)))
        (System/exit 1)))))

(defn image-publish
  ([source-id source-type name] (image-publish source-id source-type name nil))
  ([source-id source-type name description]
   (let [api-key (get-api-key)
         json (str "{\"source_type\":\"" (escape-json source-type) "\",\"source_id\":\"" (escape-json source-id) "\""
                   (if name (str ",\"name\":\"" (escape-json name) "\"") "")
                   (if description (str ",\"description\":\"" (escape-json description) "\"") "")
                   "}")]
     (let [response (curl-post api-key "/images" json)
           job-id (require-response-id! response "image publish" "job_id" "id")]
       (println (str green "Image published" reset))
       (println (str "Job ID: " job-id))
       (println response)))))

(defn image-visibility [id visibility]
  (let [api-key (get-api-key)
        json (str "{\"visibility\":\"" (escape-json visibility) "\"}")]
    (curl-post api-key (str "/images/" (validate-resource-id! id) "/visibility") json)
    (println (str green "Image visibility set to: " visibility reset))))

(defn image-spawn [id name ports]
  (let [api-key (get-api-key)
        json (str "{"
                  (if name (str "\"name\":\"" (escape-json name) "\"") "")
                  (if (and name ports) "," "")
                  (if ports (str "\"ports\":[" (validate-ports! ports) "]") "")
                  "}")]
    (let [response (curl-post api-key (str "/images/" (validate-resource-id! id) "/spawn") json)
          service-id (require-response-id! response "image spawn" "service_id" "id")]
      (println (str green "Service spawned from image" reset))
      (println (str "Service ID: " service-id))
      (println response))))

(defn image-clone
  ([id name] (image-clone id name nil))
  ([id name description]
   (let [api-key (get-api-key)
         json (str "{"
                   (if name (str "\"name\":\"" (escape-json name) "\"") "")
                   (if (and name description) "," "")
                   (if description (str "\"description\":\"" (escape-json description) "\"") "")
                   "}")]
     (println (str green "Image cloned" reset))
     (println (curl-post api-key (str "/images/" (validate-resource-id! id) "/clone") json)))))

;; Image access management functions
(defn image-grant-access [id trusted-key]
  (let [api-key (get-api-key)
        json (str "{\"api_key\":\"" (escape-json trusted-key) "\"}")]
    (curl-post api-key (str "/images/" (validate-resource-id! id) "/grant") json)
    (println (str green "Image " id " access granted to " trusted-key reset))))

(defn image-revoke-access [id trusted-key]
  (let [api-key (get-api-key)
        json (str "{\"api_key\":\"" (escape-json trusted-key) "\"}")]
    (curl-post api-key (str "/images/" (validate-resource-id! id) "/revoke") json)
    (println (str green "Image " id " access revoked from " trusted-key reset))))

(defn image-list-trusted [id]
  (let [api-key (get-api-key)
        response (curl-get api-key (str "/images/" (validate-resource-id! id) "/trusted"))
        j (let [b (str/trim (or response ""))]
            (when (str/starts-with? b "{") (try (json-parse b) (catch Exception _ nil))))
        j (if (map? j) j {})
        arr (or (get j "trusted_keys") (get j "trusted") [])
        trusted (keep (fn [e]
                        (cond
                          (map? e) (non-empty-str (get e "api_key"))
                          (string? e) e
                          :else nil))
                      (if (sequential? arr) arr []))]
    (if (empty? trusted)
      (println "No trusted API keys.")
      (doseq [k trusted] (println k)))))

(defn image-transfer [id to-key]
  (let [api-key (get-api-key)
        json (str "{\"to_api_key\":\"" (escape-json to-key) "\"}")
        result (curl-post-with-sudo api-key (str "/images/" (validate-resource-id! id) "/transfer") json)]
    (if (:success result)
      (println (str green "Image " id " transferred to " to-key reset))
      (do
        (binding [*out* *err*]
          (println (str red "Error transferring image" reset)))
        (System/exit 1)))))

;; Snapshot functions
(defn snapshot-list []
  (let [api-key (get-api-key)]
    (println (curl-get api-key "/snapshots"))))

(defn snapshot-info [id]
  (let [api-key (get-api-key)]
    (println (curl-get api-key (str "/snapshots/" (validate-resource-id! id))))))

(defn snapshot-session [session-id name hot]
  (let [api-key (get-api-key)
        sid (validate-resource-id! session-id)
        parts (cond-> []
                name (conj (str "\"name\":\"" (escape-json name) "\""))
                hot (conj "\"hot\":true"))
        json (str "{" (clojure.string/join "," parts) "}")
        resp (curl-post api-key (str "/sessions/" sid "/snapshot") json)]
    (println (str green "Snapshot created" reset))
    (println resp)))

(defn snapshot-service [service-id name hot]
  (let [api-key (get-api-key)
        sid (validate-resource-id! service-id)
        parts (cond-> []
                name (conj (str "\"name\":\"" (escape-json name) "\""))
                hot (conj "\"hot\":true"))
        json (str "{" (clojure.string/join "," parts) "}")
        resp (curl-post api-key (str "/services/" sid "/snapshot") json)]
    (println (str green "Snapshot created" reset))
    (println resp)))

(defn snapshot-restore [id]
  (let [api-key (get-api-key)]
    (curl-post api-key (str "/snapshots/" (validate-resource-id! id) "/restore") "{}")
    (println (str green "Snapshot restored: " id reset))))

(defn snapshot-delete [id]
  (let [api-key (get-api-key)
        result (curl-delete-with-sudo api-key (str "/snapshots/" (validate-resource-id! id)))]
    (if (:success result)
      (println (str green "Snapshot deleted: " id reset))
      (do
        (binding [*out* *err*]
          (println (str red "Error deleting snapshot" reset)))
        (System/exit 1)))))

(defn snapshot-lock [id]
  (let [api-key (get-api-key)]
    (curl-post api-key (str "/snapshots/" (validate-resource-id! id) "/lock") "{}")
    (println (str green "Snapshot locked: " id reset))))

(defn snapshot-unlock [id]
  (let [api-key (get-api-key)
        result (curl-post-with-sudo api-key (str "/snapshots/" (validate-resource-id! id) "/unlock") "{}")]
    (if (:success result)
      (println (str green "Snapshot unlocked: " id reset))
      (do
        (binding [*out* *err*]
          (println (str red "Error unlocking snapshot" reset)))
        (System/exit 1)))))

(defn snapshot-clone [id clone-type name ports shell]
  (let [api-key (get-api-key)
        ct (or clone-type "session")
        json (str "{\"type\":\"" (escape-json ct) "\""
                  (if name (str ",\"name\":\"" (escape-json name) "\"") "")
                  (if ports (str ",\"ports\":[" (validate-ports! ports) "]") "")
                  (if shell (str ",\"shell\":\"" (escape-json shell) "\"") "")
                  "}")
        response (curl-post api-key (str "/snapshots/" (validate-resource-id! id) "/clone") json)]
    (println (str green "Snapshot cloned" reset))
    (println response)))

(defn snapshot-command
  ([action id name ports shell hot]
   (snapshot-command action id name ports shell hot "session"))
  ([action id name ports shell hot clone-type]
   (case action
     :list (snapshot-list)
     :info (snapshot-info id)
     :session (snapshot-session id name hot)
     :service (snapshot-service id name hot)
     :restore (snapshot-restore id)
     :delete (snapshot-delete id)
     :lock (snapshot-lock id)
     :unlock (snapshot-unlock id)
     :clone (snapshot-clone id (or clone-type "session") name ports shell))))

;; Session additional functions
(defn session-info [id]
  (let [api-key (get-api-key)]
    (println (curl-get api-key (str "/sessions/" (validate-resource-id! id))))))

(defn session-boost [id vcpu]
  (let [api-key (get-api-key)
        json (str "{\"vcpu\":" (validate-vcpu! vcpu) "}")]
    (curl-post api-key (str "/sessions/" (validate-resource-id! id) "/boost") json)
    (println (str green "Session boosted to " vcpu " vCPU" reset))))

(defn session-unboost [id]
  (let [api-key (get-api-key)
        json "{}"]
    (curl-post api-key (str "/sessions/" (validate-resource-id! id) "/unboost") json)
    (println (str green "Session unboosted to 1 vCPU" reset))))

(defn session-execute [id command]
  (let [api-key (get-api-key)
        json (str "{\"language\":\"bash\",\"code\":\"" (escape-json command) "\"}")
        response (curl-post api-key (str "/sessions/" (validate-resource-id! id) "/execute") json)
        parsed (json-parse response)
        raw-result (if (and (map? parsed)
                            (non-empty-str (get parsed "job_id"))
                            (not (#{"completed" "failed" "timeout" "cancelled"} (get parsed "status")))
                            (or (not (contains? parsed "stdout"))
                                (#{"pending" "running" "queued"} (get parsed "status"))))
                     (wait-for-job api-key (get parsed "job_id"))
                     parsed)
        result (if (and (map? raw-result)
                        (map? (get raw-result "result")))
                 (merge raw-result (get raw-result "result") (select-keys raw-result ["status" "job_id"]))
                 raw-result)
        [stdout-val stderr-val exit-code]
        (if (map? result)
          [(non-empty-str (get result "stdout"))
           (non-empty-str (get result "stderr"))
           (job-exit-code result 0)]
          [(extract-field "stdout" response)
           (extract-field "stderr" response)
           (job-exit-code {"exit_code" (extract-field "exit_code" response)
                           "status" (extract-field "status" response)}
                          0)])]
    (when stdout-val
      (print (str blue stdout-val reset))
      (flush))
    (when stderr-val
      (binding [*out* *err*]
        (print (str red stderr-val reset))
        (flush)))
    (when-not (zero? exit-code)
      (System/exit exit-code))))

;; Service additional functions
(defn service-lock [id]
  (let [api-key (get-api-key)]
    (curl-post api-key (str "/services/" (validate-resource-id! id) "/lock") "{}")
    (println (str green "Service locked: " id reset))))

(defn service-unlock [id]
  (let [api-key (get-api-key)
        result (curl-post-with-sudo api-key (str "/services/" (validate-resource-id! id) "/unlock") "{}")]
    (if (:success result)
      (println (str green "Service unlocked: " id reset))
      (do
        (binding [*out* *err*]
          (println (str red "Error unlocking service" reset)))
        (System/exit 1)))))

(defn service-redeploy [id bootstrap]
  (let [api-key (get-api-key)
        json (if bootstrap
               (str "{\"bootstrap\":\"" (escape-json bootstrap) "\"}")
               "{}")]
    (curl-post api-key (str "/services/" (validate-resource-id! id) "/redeploy") json)
    (println (str green "Service redeploying: " id reset))))

;; PaaS logs: GET {portal}/logs/{source}[/stream], HMAC over the path only.
;; Partner keys with log access; anything else answers 401/403. In-process HTTP.
(defn- unix-now [] (quot (System/currentTimeMillis) 1000))

(defn- url-encode [^String v]
  (-> (java.net.URLEncoder/encode v "UTF-8") (str/replace "+" "%20") (str/replace "*" "%2A") (str/replace "%7E" "~")))

(defn- logs-query [base params]
  (let [ps (keep (fn [[k v]] (when-not (str/blank? v) (str k "=" (url-encode v)))) params)]
    (if (seq ps) (str base "?" (str/join "&" ps)) base)))

(defn- json-parse
  "Minimal JSON reader: maps with string keys, vectors, strings, numbers, true/false/nil."
  [^String s]
  (let [pos (volatile! 0) n (count s)
        peek (fn [] (if (< @pos n) (.charAt s @pos) \u0000))
        skip-ws (fn [] (while (and (< @pos n) (Character/isWhitespace (.charAt s @pos))) (vswap! pos inc)))
        pstr (fn []
               (vswap! pos inc)
               (let [sb (StringBuilder.)]
                 (loop []
                   (when (< @pos n)
                     (let [c (.charAt s @pos)]
                       (vswap! pos inc)
                       (cond
                         (= c \") nil
                         (= c \\) (let [e (peek)]
                                    (vswap! pos inc)
                                    (case e
                                      \n (.append sb \newline) \t (.append sb \tab) \r (.append sb \return)
                                      \b (.append sb \backspace) \f (.append sb \formfeed)
                                      \u (let [h (subs s @pos (min n (+ @pos 4)))]
                                           (vswap! pos + 4)
                                           (.append sb (char (try (Integer/parseInt h 16) (catch Exception _ 63)))))
                                      (.append sb e))
                                    (recur))
                         :else (do (.append sb c) (recur))))))
                 (str sb)))]
    (letfn [(pval []
              (skip-ws)
              (let [c (peek)]
                (cond
                  (= c \{) (do (vswap! pos inc)
                               (loop [m {}]
                                 (skip-ws)
                                 (case (peek)
                                   \} (do (vswap! pos inc) m)
                                   \, (do (vswap! pos inc) (recur m))
                                   \" (let [k (pstr)] (skip-ws) (vswap! pos inc) (recur (assoc m k (pval))))
                                   (do (vreset! pos n) m))))
                  (= c \[) (do (vswap! pos inc)
                               (loop [v []]
                                 (skip-ws)
                                 (cond
                                   (= (peek) \]) (do (vswap! pos inc) v)
                                   (= (peek) \,) (do (vswap! pos inc) (recur v))
                                   (>= @pos n) v
                                   :else (recur (conj v (pval))))))
                  (= c \") (pstr)
                  :else (let [start @pos]
                          (while (and (< @pos n) (not (#{\, \} \] \space \newline \return \tab} (.charAt s @pos)))) (vswap! pos inc))
                          (let [tok (subs s start @pos)]
                            (case tok "true" true "false" false "null" nil
                                  (or (try (Long/parseLong tok) (catch Exception _ nil)) tok)))))))]
      (try (pval) (catch Exception _ nil)))))

(defn- log-cursor-file
  "--cursor-file PATH when non-empty (HOME never consulted), else
  ~/.unsandbox/paas_log_cursor, or nil without a usable HOME."
  ([] (log-cursor-file nil))
  ([cursor-file]
   (if (seq cursor-file)
     (io/file cursor-file)
     (some-> (unsandbox-home-dir) (str "/paas_log_cursor") io/file))))

(defn- read-log-cursor
  "Seconds since our last successful fetch as \"Ns\" (min 5), or nil."
  [& [cursor-file]]
  (try
    (let [f (log-cursor-file cursor-file)
          _ (when (java.nio.file.Files/isSymbolicLink (.toPath f))
              (throw (java.io.IOException. "Refusing to read symlinked paas_log_cursor")))
          ts (Long/parseLong (str/trim (slurp f)))]
      (when (pos? ts) (str (max 5 (- (unix-now) ts)) "s")))
    (catch Exception _ nil)))

(defn- write-log-cursor
  "Atomic 0600 symlink-refusing write. Only our default ~/.unsandbox is
  created & tightened to 0700; a custom --cursor-file's parent is untouched."
  [& [cursor-file]]
  (try
    (when-let [f (log-cursor-file cursor-file)]
      (let [d (.getParentFile f)]
        (when (and (not (seq cursor-file)) d (not (.exists d)))
          (.mkdirs d)
          (.setReadable d false false) (.setReadable d true true)
          (.setWritable d false false) (.setWritable d true true)
          (.setExecutable d false false) (.setExecutable d true true))
        (write-owner-only (.toPath f) (str (unix-now) "\n"))))
    (catch Exception _ nil)))

(defn- logs-open
  "Signed GET; the secret only signs in-process. Returns [code conn]."
  [public-key secret-key path url stream?]
  (let [timestamp (str (unix-now))
        conn (doto ^java.net.HttpURLConnection (.openConnection (java.net.URL. url))
               ;; Never follow redirects: HMAC headers must not leak to another host
               (.setInstanceFollowRedirects false)
               (.setRequestMethod "GET")
               (.setConnectTimeout 30000)
               (.setReadTimeout (if stream? 120000 300000))
               (.setRequestProperty "User-Agent" "un-cli/2.0")
               (.setRequestProperty "Authorization" (str "Bearer " (strip-header-ctl public-key))))]
    (when stream? (.setRequestProperty conn "Accept" "text/event-stream"))
    (when secret-key
      (.setRequestProperty conn "X-Timestamp" timestamp)
      (.setRequestProperty conn "X-Signature" (make-signature secret-key timestamp "GET" path "")))
    [(.getResponseCode conn) conn]))

(defn- conn-body [^java.net.HttpURLConnection conn code]
  (let [st (if (< 199 code 300) (.getInputStream conn) (.getErrorStream conn))]
    (if st (slurp st :encoding "UTF-8") "")))

(defn- logs-print-line [source line]
  (if (str/blank? source)
    (println line)
    (println (format "%-12s %s" source line)))
  (flush))

(defn paas-logs-fetch
  "Batch fetch; prints lines (or raw JSON). Returns 0 or 1."
  ([public-key secret-key source lines since grep-pattern level json-output]
   (paas-logs-fetch public-key secret-key source lines since grep-pattern level json-output nil))
  ([public-key secret-key source lines since grep-pattern level json-output cursor-file]
  (let [path (str "/logs/" source)
        url (logs-query (str portal-base path) [["lines" (str lines)] ["since" since] ["grep" grep-pattern] ["level" level]])
        res (try (let [[code ^java.net.HttpURLConnection conn] (logs-open public-key secret-key path url false)]
                   [code (conn-body conn code) (.getHeaderField conn "Retry-After")])
                 (catch Exception e (binding [*out* *err*] (println (str "Error: Network error fetching logs: " (.getMessage e)))) nil))]
    (if-not res
      1
      (let [[code body retry-after] res]
        (if (not= code 200)
          (do (binding [*out* *err*] (println (format-api-error (api-error-info code body retry-after)))) 1)
          (do
            (write-log-cursor cursor-file)
            (if json-output
              (do (println body) 0)
              (let [j (json-parse body) ls (get j "lines")]
                (if-not (vector? ls)
                  (do (binding [*out* *err*] (println "Error: Invalid response format")) 1)
                  (do (doseq [e ls]
                        (cond (string? e) (logs-print-line nil e)
                              (string? (get e "line")) (logs-print-line (when (get j "sources") (get e "source")) (get e "line"))))
                      0)))))))))))

(defn paas-logs-stream
  "Follow via SSE; reconnects with backoff, re-signing each time. Returns exit code."
  [public-key secret-key source grep-pattern level]
  (let [path (str "/logs/" source "/stream")]
    (binding [*out* *err*] (println (str "Streaming " source " logs... (Ctrl+C to stop)")))
    (loop [delay 2 last-recv 0 reconnect? false]
      (let [since (when (and reconnect? (pos? last-recv)) (str (max 10 (+ (- (unix-now) last-recv) 5)) "s"))
            url (logs-query (str portal-base path) [["grep" grep-pattern] ["level" level] ["since" since]])
            started (unix-now)
            last (volatile! last-recv)
            err (volatile! nil)
            code (try
                   (let [[code ^java.net.HttpURLConnection conn] (logs-open public-key secret-key path url true)]
                     (when-not (= code 200)
                       (vreset! err [(try (conn-body conn code) (catch java.io.IOException _ ""))
                                     (.getHeaderField conn "Retry-After")]))
                     (when (= code 200)
                       (try
                         (with-open [rdr (io/reader (.getInputStream conn) :encoding "UTF-8")]
                           (doseq [line (line-seq rdr)]
                             (when (str/starts-with? line "data: ")
                               (let [payload (subs line 6) j (json-parse payload) l (when (map? j) (get j "line"))]
                                 (cond (= payload ":keepalive") nil
                                       (string? l) (do (logs-print-line (get j "source") l) (vreset! last (unix-now)))
                                       (and (map? j) (contains? j "event")) nil
                                       :else (do (logs-print-line nil payload) (vreset! last (unix-now))))))))
                         (catch java.io.IOException _ nil)))
                     code)
                   (catch java.io.IOException _ 0))]
        (cond
          (#{401 403} code) (do (binding [*out* *err*]
                                  (println (if (credit-or-rate-limited? code (first @err))
                                             (format-api-error (api-error-info code (first @err) (second @err)))
                                             (str "Error: HTTP " code " (auth failed)")))) 1)
          (or (= code 0) (= code 200) (>= code 500))
          (let [delay (if (> (- (unix-now) started) 30) 2 delay)]
            (Thread/sleep (* 1000 delay))
            (recur (min 30 (* 2 delay)) @last true))
          :else (do (binding [*out* *err*]
                      (println (format-api-error (api-error-info code (first @err) (second @err))))) 1))))))

(def ^:private paas-logs-help-text
  ["Usage: un.clj paas logs [options]" ""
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
   "Requires a partner API key with log access enabled."])

(defn paas-command [args]
  (cond
    (empty? args)
    (do (binding [*out* *err*] (println "Usage: un.clj paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs")) 1)
    (not= (first args) "logs")
    (do (binding [*out* *err*] (println (str "Error: Unknown paas command '" (first args) "'"))) 1)
    :else
    (loop [a (rest args) o {:source "all" :lines 100}]
      (if (empty? a)
        (let [[public-key secret-key] (if (and (:pk o) (:sk o)) [(:pk o) (:sk o)] (get-api-keys))]
          (if (:follow o)
            (paas-logs-stream public-key secret-key (:source o) (:grep o) (:level o))
            (paas-logs-fetch public-key secret-key (:source o) (:lines o)
                             (or (:since o) (read-log-cursor (:cursor-file o)) "5m") (:grep o) (:level o) (:json o)
                             (:cursor-file o))))
        (let [[opt val] a has-val (some? val)]
          (cond
            (#{"-h" "--help"} opt) (do (binding [*out* *err*] (doseq [l paas-logs-help-text] (println l))) 0)
            (= opt "--all") (recur (rest a) (assoc o :source "all"))
            (= opt "--api") (recur (rest a) (assoc o :source "api"))
            (= opt "--portal") (recur (rest a) (assoc o :source "portal"))
            (#{"--follow" "-f"} opt) (recur (rest a) (assoc o :follow true))
            (= opt "--json") (recur (rest a) (assoc o :json true))
            (str/starts-with? opt "--cursor-file=")
            (recur (rest a) (assoc o :cursor-file (not-empty (subs opt (count "--cursor-file=")))))
            (not has-val) (recur (rest a) o)
            (= opt "--pool") (recur (drop 2 a) (assoc o :source (str "pool/" val)))
            (= opt "--source") (recur (drop 2 a) (assoc o :source val))
            (#{"--lines" "-n"} opt) (recur (drop 2 a) (assoc o :lines (max 1 (min 10000 (try (Integer/parseInt val) (catch Exception _ 1))))))
            (= opt "--since") (recur (drop 2 a) (assoc o :since val))
            (= opt "--cursor-file") (recur (drop 2 a) (assoc o :cursor-file (not-empty val)))
            (= opt "--grep") (recur (drop 2 a) (assoc o :grep val))
            (#{"--level" "-l"} opt) (recur (drop 2 a) (assoc o :level val))
            (= opt "-p") (recur (drop 2 a) (assoc o :pk val))
            (= opt "-k") (recur (drop 2 a) (assoc o :sk val))
            :else (recur (rest a) o)))))))

;; Library form kept for callers: prints the raw JSON response.
(defn logs-fetch
  ([source lines since grep-pattern] (logs-fetch source lines since grep-pattern nil))
  ([source lines since grep-pattern level]
   (let [[public-key secret-key] (get-api-keys)]
     (paas-logs-fetch public-key secret-key (or source "all") (or lines 100) (or since "5m") grep-pattern level true))))

;; Utility functions
(defn health-check []
  (try
    (let [result (:out (sh "curl" "-s" "--connect-timeout" "30" "--max-time" curl-max-time (str api-base "/health")))]
      (println result)
      (str/includes? result "ok"))
    (catch Exception _ false)))

(defn version []
  "4.4.0")

(defn image-usage []
  (println "Usage: un.clj image [options]")
  (println "Options:")
  (println "  --list, -l                 List images")
  (println "  --owned                    List images you own")
  (println "  --shared                   List images shared with you")
  (println "  --public                   List public images")
  (println "  --info ID                  Get image details")
  (println "  --delete ID                Delete an image")
  (println "  --lock ID                  Lock an image")
  (println "  --unlock ID                Unlock an image")
  (println "  --publish ID               Publish image from service or snapshot")
  (println "  --source-type TYPE         Source type for --publish: service or snapshot")
  (println "  --name NAME                Name for --publish, --spawn, or --clone")
  (println "  --description TEXT         Description for --publish or --clone")
  (println "  --visibility ID MODE       Set visibility: private, unlisted, public")
  (println "  --spawn ID                 Spawn a service from an image")
  (println "  --ports PORTS              Ports for --spawn")
  (println "  --clone ID                 Clone an image")
  (println "  --grant ID KEY             Grant API key access to an image")
  (println "  --revoke ID KEY            Revoke API key access to an image")
  (println "  --trusted ID               List API keys trusted on an image")
  (println "  --transfer ID KEY          Transfer image ownership to an API key"))

(defn- image-usage-error [msg]
  (binding [*out* *err*]
    (println (str red "Error: " msg reset))
    (image-usage))
  (System/exit 1))

(defn image-command [action id source-type visibility name ports description target-key]
  (case action
    :list (image-list)
    (:owned :shared :public) (image-list (clojure.core/name action))
    :info (image-info id)
    :delete (image-delete id)
    :lock (image-lock id)
    :unlock (image-unlock id)
    :publish (if source-type
               (image-publish id source-type name description)
               (do
                 (binding [*out* *err*]
                   (println (str red "Error: --publish requires --source-type (service or snapshot)" reset)))
                 (System/exit 1)))
    :visibility (if visibility
                  (image-visibility id visibility)
                  (do
                    (binding [*out* *err*]
                      (println (str red "Error: --visibility requires visibility mode (private, unlisted, public)" reset)))
                    (System/exit 1)))
    :spawn (image-spawn id name ports)
    :clone (image-clone id name description)
    :grant (if (and id target-key)
             (image-grant-access id target-key)
             (image-usage-error "--grant requires ID and KEY"))
    :revoke (if (and id target-key)
              (image-revoke-access id target-key)
              (image-usage-error "--revoke requires ID and KEY"))
    :transfer (if (and id target-key)
                (image-transfer id target-key)
                (image-usage-error "--transfer requires ID and KEY"))
    :trusted (if id
               (image-list-trusted id)
               (image-usage-error "--trusted requires ID"))))

(defn- require-arg
  [args]
  (if (< (count args) 2)
    (do
      (binding [*out* *err*]
        (println (str red "Error: " (first args) " requires a value" reset)))
      (System/exit 1))
    (second args)))

(defn- require-two-args
  [args]
  (if (< (count args) 3)
    (do
      (binding [*out* *err*]
        (println (str red "Error: " (first args) " requires 2 arguments" reset)))
      (System/exit 1))
    [(second args) (nth args 2)]))

(defn parse-args [args]
  (reset! execute-input-files [])
  (reset! service-custom-domains nil)
  (reset! service-fork-id nil)
  (reset! service-fork-no-start false)
  (reset! service-fork-json false)
  (reset! service-cron-mode nil)
  (reset! service-cron-id nil)
  (reset! service-cron-schedule nil)
  (reset! service-cron-command nil)
  (reset! service-max-unattended nil)
  (loop [args args
         file nil
         env-vars []
         artifacts false
         out-dir nil
         network nil
         vcpu nil
         session-action nil
         session-id nil
         session-shell nil
         session-input-files []
         service-action nil
         service-id nil
         service-name nil
         service-ports nil
         service-bootstrap nil
         service-bootstrap-file nil
         service-type nil
         service-input-files []
         service-envs []
         service-env-file nil
         service-unfreeze-on-demand nil
         key-buy-credit false
         image-action nil
         image-id nil
         image-source-type nil
         image-visibility nil
         image-name nil
         image-ports nil
         image-description nil
         image-key nil
         mode :execute]
    (cond
      (empty? args)
      (case mode
        :session (session-command (or session-action :create) session-id session-shell network vcpu session-input-files)
        :service (cond
                   (and @service-fork-no-start (nil? @service-fork-id))
                   (do
                     (binding [*out* *err*]
                       (println (str red "Error: --no-start applies to --fork" reset)))
                     (System/exit 1))

                   (and (some? @service-max-unattended)
                        (not (or (= @service-cron-mode :set) (= @service-cron-mode :sync))))
                   (do
                     (binding [*out* *err*]
                       (println (str red "Error: --max-unattended applies only to --cron-set or --cron-sync" reset)))
                     (System/exit 1))

                   @service-cron-mode
                   (cli-service-cron @service-cron-mode @service-cron-id @service-cron-schedule @service-cron-command @service-max-unattended @service-fork-json)

                   @service-fork-id
                   (cli-service-fork @service-fork-id service-name service-ports vcpu network @service-fork-no-start @service-fork-json)

                   :else
                   (service-command (or service-action :create) service-id service-name service-ports service-bootstrap service-bootstrap-file service-type network vcpu service-input-files service-envs service-env-file service-unfreeze-on-demand))
        :key (key-command key-buy-credit)
        :languages (languages-command false)
        :image (image-command (or image-action :list) image-id image-source-type image-visibility image-name image-ports image-description image-key)
        :execute (if file
                   (execute-command file env-vars artifacts out-dir network vcpu)
                   (do (println "Usage: un.clj [options] <source_file>")
                       (println "  --os OS        Target OS: linux (default) or freebsd (execute, session, service)")
                       (println "       un.clj languages [--json]")
                       (println "       un.clj session [options]  (--list, --kill ID, --boost ID [--vcpu/-v N], --unboost ID)")
                       (println "       un.clj service [options]  (--list, --info ID, --logs ID, --tail ID, --freeze ID, --unfreeze ID, --destroy ID, --show-freeze-page ID, --no-show-freeze-page ID, --auto-unfreeze ID, --no-auto-unfreeze ID, --add-domain ID --domains D, --remove-domain ID --domains D, --set-domains ID --domains D, --fork ID [--name N] [--ports P] [-v N] [-n MODE] [--no-start] [--json], --cron ID [--json], --cron-set ID SCHEDULE COMMAND [--max-unattended N] [--json], --cron-sync ID [--max-unattended N] [--json], --cron-clear ID [--json], --dump-bootstrap ID [FILE], --dump-file FILE)")
                       (println "       un.clj service env <action> <service_id>")
                       (println "       un.clj image [options]")
                       (println "       un.clj key [options]")
                       (println "       un.clj key --buy-credit    (buy credit)")
                       (println "       un.clj paas logs [options]")
                       (System/exit 1))))

      (= (first args) "session")
      (let [rest-args (rest args)]
        (if (and (some #{"--snapshot"} rest-args)
                 (#{"--snapshot" "--snapshot-name" "--hot"} (first rest-args)))
          (let [snap-id (second (drop-while #(not= % "--snapshot") rest-args))
                snap-name (second (drop-while #(not= % "--snapshot-name") rest-args))
                snap-hot (boolean (some #{"--hot"} rest-args))]
            (when (or (nil? snap-id) (.startsWith ^String snap-id "-"))
              (binding [*out* *err*]
                (println (str red "Error: --snapshot requires session ID" reset)))
              (System/exit 1))
            (when (and (some #{"--snapshot-name"} rest-args)
                       (or (nil? snap-name) (.startsWith ^String snap-name "-")))
              (binding [*out* *err*]
                (println (str red "Error: --snapshot-name requires a name" reset)))
              (System/exit 1))
            (snapshot-session snap-id snap-name snap-hot)
            (System/exit 0))
          (recur rest-args file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key :session)))

      (= (first args) "service")
      (let [rest-args (rest args)]
        (if (and (some #{"--snapshot"} rest-args)
                 (#{"--snapshot" "--snapshot-name" "--hot"} (first rest-args)))
          (let [snap-id (second (drop-while #(not= % "--snapshot") rest-args))
                snap-name (second (drop-while #(not= % "--snapshot-name") rest-args))
                snap-hot (boolean (some #{"--hot"} rest-args))]
            (when (or (nil? snap-id) (.startsWith ^String snap-id "-"))
              (binding [*out* *err*]
                (println (str red "Error: --snapshot requires service ID" reset)))
              (System/exit 1))
            (when (and (some #{"--snapshot-name"} rest-args)
                       (or (nil? snap-name) (.startsWith ^String snap-name "-")))
              (binding [*out* *err*]
                (println (str red "Error: --snapshot-name requires a name" reset)))
              (System/exit 1))
            (snapshot-service snap-id snap-name snap-hot)
            (System/exit 0))
          (recur rest-args file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key :service)))

      (= (first args) "key")
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key :key)

      (= (first args) "languages")
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key :languages)

      (= (first args) "image")
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key :image)

      (= (first args) "snapshot")
      (let [rest-args (rest args)
            ;; --hot -> "hot": true (live snapshot, no freeze); --name NAME
            snap-hot (boolean (some #{"--hot"} rest-args))
            snap-name (second (drop-while #(not= % "--name") rest-args))
            snap-type (or (second (drop-while #(not= % "--type") rest-args))
                          (second (drop-while #(not= % "--clone-type") rest-args))
                          "session")
            snap-ports (second (drop-while #(not= % "--ports") rest-args))
            snap-shell (or (second (drop-while #(not= % "--shell") rest-args))
                           (second (drop-while #(not= % "-s") rest-args)))]
        (cond
          (empty? rest-args) (do (snapshot-list) (System/exit 0))
          (= (first rest-args) "--list") (do (snapshot-list) (System/exit 0))
          (= (first rest-args) "-l") (do (snapshot-list) (System/exit 0))
          (= (first rest-args) "--info") (do (snapshot-info (require-arg rest-args)) (System/exit 0))
          (= (first rest-args) "--session") (do (snapshot-session (require-arg rest-args) snap-name snap-hot) (System/exit 0))
          (= (first rest-args) "--service") (do (snapshot-service (require-arg rest-args) snap-name snap-hot) (System/exit 0))
          (= (first rest-args) "--restore") (do (snapshot-restore (require-arg rest-args)) (System/exit 0))
          (= (first rest-args) "--delete") (do (snapshot-delete (require-arg rest-args)) (System/exit 0))
          (= (first rest-args) "--lock") (do (snapshot-lock (require-arg rest-args)) (System/exit 0))
          (= (first rest-args) "--unlock") (do (snapshot-unlock (require-arg rest-args)) (System/exit 0))
          (= (first rest-args) "--clone") (do (snapshot-clone (require-arg rest-args) snap-type snap-name snap-ports snap-shell) (System/exit 0))
          :else (do (println "Error: Unknown snapshot action") (System/exit 1))))

      ;; Image options
      (and (= mode :image) (or (= (first args) "--list") (= (first args) "-l")))
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :list image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      (and (= mode :image) (= (first args) "--info"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :info v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--delete"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :delete v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--lock"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :lock v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--unlock"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :unlock v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--publish"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :publish v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--source-type"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id v image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--visibility"))
      (let [[v1 v2] (require-two-args args)]
        (recur (rest (rest (rest args))) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :visibility v1 image-source-type v2 image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--spawn"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :spawn v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--clone"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :clone v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--name"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility v image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--ports"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name v image-description image-key mode))

      (and (= mode :image) (#{"--owned" "--shared" "--public"} (first args)))
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit (keyword (subs (first args) 2)) image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      (and (= mode :image) (= (first args) "--grant"))
      (let [[v1 v2] (require-two-args args)]
        (recur (drop 3 args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :grant v1 image-source-type image-visibility image-name image-ports image-description v2 mode))

      (and (= mode :image) (= (first args) "--revoke"))
      (let [[v1 v2] (require-two-args args)]
        (recur (drop 3 args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :revoke v1 image-source-type image-visibility image-name image-ports image-description v2 mode))

      (and (= mode :image) (= (first args) "--transfer"))
      (let [[v1 v2] (require-two-args args)]
        (recur (drop 3 args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :transfer v1 image-source-type image-visibility image-name image-ports image-description v2 mode))

      (and (= mode :image) (= (first args) "--trusted"))
      (let [v (require-arg args)]
        (recur (drop 2 args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit :trusted v image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :image) (= (first args) "--description"))
      (let [v (require-arg args)]
        (recur (drop 2 args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports v image-key mode))

      (and (= mode :image) (#{"--help" "-h"} (first args)))
      (do
        (image-usage)
        (System/exit 0))

      ;; Key options
      (and (= mode :key) (#{"--buy-credit"} (first args)))
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand true image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      ;; Languages options
      (and (= mode :languages) (= (first args) "--json"))
      (do
        (languages-command true)
        (System/exit 0))

      ;; Session options
      (and (= mode :session) (= (first args) "--list"))
      (recur (rest args) file env-vars artifacts out-dir network vcpu :list session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      (and (= mode :session) (= (first args) "--kill"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu :kill v session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (= (first args) "--freeze"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --freeze requires session ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu :freeze (second args) session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (= (first args) "--unfreeze"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --unfreeze requires session ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu :unfreeze (second args) session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (= (first args) "--boost"))
      (if (< (count args) 2)
        (do
          (binding [*out* *err*]
            (println (str red "Error: --boost requires session ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu :boost (second args) session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (= (first args) "--unboost"))
      (if (< (count args) 2)
        (do
          (binding [*out* *err*]
            (println (str red "Error: --unboost requires session ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu :unboost (second args) session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (or (= (first args) "--shell") (= (first args) "-s")))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id v session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (= (first args) "--tmux"))
      (do
        (reset! session-multiplexer "tmux")
        (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (= (first args) "--screen"))
      (do
        (reset! session-multiplexer "screen")
        (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (#{"-f" "--file"} (first args)))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell (conj session-input-files {:path v :preserve-path false})
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :session) (#{"-F" "--file-path"} (first args)))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell (conj session-input-files {:path v :preserve-path true})
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      ;; Service options
      (and (= mode :service) (= (first args) "--list"))
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             :list service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      (and (= mode :service) (= (first args) "--info"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :info v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--logs"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :logs v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--tail"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :tail v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--freeze"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :sleep v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--unfreeze"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :wake v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--destroy"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :destroy v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--lock"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --lock requires service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :lock (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--unlock"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --unlock requires service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :unlock (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--redeploy"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :redeploy v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--resize"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :resize v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--set-unfreeze-on-demand"))
      (let [[v1 v2] (require-two-args args)
            _ (when (or (str/blank? v1) (.startsWith ^String v1 "-") (str/blank? v2))
                (binding [*out* *err*]
                  (println (str red "Error: --set-unfreeze-on-demand requires <service_id> <true|false>" reset)))
                (System/exit 1))
            lower (str/lower-case v2)
            enabled (cond
                      (or (= lower "true") (= lower "1")) true
                      (or (= lower "false") (= lower "0")) false
                      :else (do
                              (binding [*out* *err*]
                                (println (str red "Error: --set-unfreeze-on-demand requires true or false, got: " v2 reset)))
                              (System/exit 1)))]
        (recur (rest (rest (rest args))) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :set-unfreeze-on-demand v1 service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file enabled key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--show-freeze-page"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --show-freeze-page requires a service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :show-freeze-page (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--no-show-freeze-page"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --no-show-freeze-page requires a service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :no-show-freeze-page (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--auto-unfreeze"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --auto-unfreeze requires a service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :auto-unfreeze (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--no-auto-unfreeze"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --no-auto-unfreeze requires a service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :no-auto-unfreeze (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--fork"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --fork requires a service ID" reset)))
          (System/exit 1))
        (do
          (when (or @service-fork-id @service-cron-mode)
            (binding [*out* *err*]
              (println (str red "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified" reset)))
            (System/exit 1))
          (reset! service-fork-id (second args))
          (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)))

      (and (= mode :service) (= (first args) "--cron"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --cron requires a service ID" reset)))
          (System/exit 1))
        (do
          (when (or @service-fork-id @service-cron-mode)
            (binding [*out* *err*]
              (println (str red "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified" reset)))
            (System/exit 1))
          (reset! service-cron-mode :get)
          (reset! service-cron-id (second args))
          (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)))

      (and (= mode :service) (= (first args) "--cron-set"))
      (if (or (< (count args) 4) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --cron-set requires <service_id> <schedule> <command>" reset)))
          (System/exit 1))
        (let [cid (second args)
              sched (nth args 2)
              cmd (nth args 3)]
          (when (or @service-fork-id @service-cron-mode)
            (binding [*out* *err*]
              (println (str red "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified" reset)))
            (System/exit 1))
          (when (str/blank? sched)
            (binding [*out* *err*]
              (println (str red "Error: --cron-set schedule must not be empty" reset)))
            (System/exit 1))
          (when (str/blank? cmd)
            (binding [*out* *err*]
              (println (str red "Error: --cron-set command must not be empty" reset)))
            (System/exit 1))
          (reset! service-cron-mode :set)
          (reset! service-cron-id cid)
          (reset! service-cron-schedule sched)
          (reset! service-cron-command cmd)
          (recur (drop 4 args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)))

      (and (= mode :service) (= (first args) "--cron-sync"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --cron-sync requires a service ID" reset)))
          (System/exit 1))
        (do
          (when (or @service-fork-id @service-cron-mode)
            (binding [*out* *err*]
              (println (str red "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified" reset)))
            (System/exit 1))
          (reset! service-cron-mode :sync)
          (reset! service-cron-id (second args))
          (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)))

      (and (= mode :service) (= (first args) "--cron-clear"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --cron-clear requires a service ID" reset)))
          (System/exit 1))
        (do
          (when (or @service-fork-id @service-cron-mode)
            (binding [*out* *err*]
              (println (str red "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified" reset)))
            (System/exit 1))
          (reset! service-cron-mode :clear)
          (reset! service-cron-id (second args))
          (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)))

      (and (= mode :service) (= (first args) "--max-unattended"))
      (if (< (count args) 2)
        (do
          (binding [*out* *err*]
            (println (str red "Error: --max-unattended requires an integer 1-100" reset)))
          (System/exit 1))
        (do
          (reset! service-max-unattended (validate-max-unattended! (second args)))
          (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
                 service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)))

      (and (= mode :service) (= (first args) "--no-start"))
      (do
        (reset! service-fork-no-start true)
        (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--json"))
      (do
        (reset! service-fork-json true)
        (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--execute"))
      (let [[v1 v2] (require-two-args args)]
        (recur (rest (rest (rest args))) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :execute v1 service-name service-ports v2 service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--dump-bootstrap") (>= (count args) 3) (not (.startsWith ^String (nth args 2) "-")))
      (recur (rest (rest (rest args))) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             :dump-bootstrap (second args) service-name service-ports service-bootstrap (nth args 2) service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      (and (= mode :service) (= (first args) "--dump-bootstrap"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :dump-bootstrap v service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--dump-file"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --dump-file requires a file path" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap (second args) service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--name"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :create service-id v service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--add-domain"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --add-domain requires service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :add-domain (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--remove-domain"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --remove-domain requires service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :remove-domain (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--set-domains"))
      (if (or (< (count args) 2) (str/blank? (second args)) (.startsWith ^String (second args) "-"))
        (do
          (binding [*out* *err*]
            (println (str red "Error: --set-domains requires service ID" reset)))
          (System/exit 1))
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :set-domains (second args) service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--domains"))
      (let [v (require-arg args)]
        (reset! service-custom-domains v)
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--ports"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name v service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--bootstrap"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports v service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--bootstrap-file"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap v service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--type"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file v service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (#{"-f" "--file"} (first args)))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type (conj service-input-files {:path v :preserve-path false}) service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (#{"-F" "--file-path"} (first args)))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type (conj service-input-files {:path v :preserve-path true}) service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "env") (>= (count args) 2))
      (let [env-action (second args)
            env-target (when (and (>= (count args) 3) (not (.startsWith (nth args 2) "-"))) (nth args 2))
            rest-args (if env-target (drop 3 args) (drop 2 args))]
        (recur rest-args file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               :env env-action env-target service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (#{"-e" "--env"} (first args)))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files (conj service-envs v) service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--env-file"))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs v service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (and (= mode :service) (= (first args) "--unfreeze-on-demand"))
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file true key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      ;; Execute options
      (#{"-e" "--env"} (first args))
      (let [v (require-arg args)
            [k val] (str/split v #"=" 2)]
        (recur (rest (rest args)) file (conj env-vars [k val]) artifacts out-dir network vcpu
               session-action session-id session-shell session-input-files service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (#{"-f" "--file"} (first args))
      (let [v (require-arg args)]
        (swap! execute-input-files conj {:path v :preserve-path false})
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (#{"-F" "--file-path"} (first args))
      (let [v (require-arg args)]
        (swap! execute-input-files conj {:path v :preserve-path true})
        (recur (rest (rest args)) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (#{"-a" "--artifacts"} (first args))
      (recur (rest args) file env-vars true out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      (#{"-o" "--output" "--output-dir"} (first args))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts v network vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (#{"-n" "--network"} (first args))
      (let [v (require-arg args)]
        (recur (rest (rest args)) file env-vars artifacts out-dir v vcpu session-action session-id session-shell session-input-files
               service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))

      (#{"-v" "--vcpu"} (first args))
      (if (< (count args) 2)
        (do
          (binding [*out* *err*]
            (println (str red "Error: " (first args) " requires an integer (1-8)" reset)))
          (System/exit 1))
        (let [raw-vcpu (second args)
              parsed-vcpu (when (re-matches #"\d+" raw-vcpu)
                            (try (Integer/parseInt raw-vcpu) (catch Exception _ nil)))]
          (if (and (integer? parsed-vcpu) (<= 1 parsed-vcpu 8))
            (recur (rest (rest args)) file env-vars artifacts out-dir network parsed-vcpu session-action session-id session-shell session-input-files
                   service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)
            (do
              (binding [*out* *err*]
                (println (str red "Error: " (first args) " requires an integer (1-8), got: " raw-vcpu reset)))
              (System/exit 1)))))

      ;; Source file
      (and (= mode :execute) (not (.startsWith (first args) "-")) (nil? file))
      (recur (rest args) (first args) env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode)

      ;; Unknown option check
      (and (= mode :session) (.startsWith (first args) "-"))
      (do
        (binding [*out* *err*]
          (println (str red "Unknown option: " (first args) reset))
          (println "Usage: un.clj session [options]")
          (println "Options: --list, --kill ID, --freeze ID, --unfreeze ID, --boost ID [--vcpu/-v N], --unboost ID, --shell SHELL, -s SHELL, --tmux, --screen, -f/--file FILE, -F/--file-path FILE, -n NETWORK, -v/--vcpu VCPU"))
        (System/exit 1))

      :else
      (recur (rest args) file env-vars artifacts out-dir network vcpu session-action session-id session-shell session-input-files
             service-action service-id service-name service-ports service-bootstrap service-bootstrap-file service-type service-input-files service-envs service-env-file service-unfreeze-on-demand key-buy-credit image-action image-id image-source-type image-visibility image-name image-ports image-description image-key mode))))

(let [raw-args *command-line-args*
      account-idx (loop [in raw-args found nil]
                    (cond
                      (empty? in) found
                      (= (first in) "--account")
                      (if (next in)
                        (let [raw (second in)
                              parsed (try (Integer/parseInt raw) (catch Exception _ nil))]
                          (if (and (some? parsed) (>= parsed 0) (not (str/starts-with? (str/trim raw) "-")))
                            (recur (drop 2 in) parsed)
                            (do (binding [*out* *err*]
                                  (println (str "Error: --account requires a non-negative integer, got: " raw)))
                                (System/exit 1))))
                        (do (binding [*out* *err*]
                              (println "Error: --account requires a non-negative integer"))
                            (System/exit 1)))
                      (.startsWith ^String (first in) "--account=")
                      (let [raw (subs (first in) 10)
                            parsed (try (Integer/parseInt raw) (catch Exception _ nil))]
                        (if (and (some? parsed) (>= parsed 0) (not (str/starts-with? (str/trim raw) "-")))
                          (recur (rest in) parsed)
                          (do (binding [*out* *err*]
                                (println (str "Error: --account requires a non-negative integer, got: " raw)))
                              (System/exit 1))))
                      :else (recur (rest in) found)))
      ;; --os OS / --os=OS: global, validated before any credential or HTTP use
      os-raw (loop [in raw-args found nil]
               (cond
                 (empty? in) found
                 (= (first in) "--os") (recur (drop 2 in) (if (next in) (second in) ::missing))
                 (.startsWith ^String (first in) "--os=") (recur (rest in) (subs (first in) 5))
                 :else (recur (rest in) found)))
      target-os (cond
                  (nil? os-raw) nil
                  (= os-raw ::missing)
                  (do (binding [*out* *err*] (println "Error: --os requires a value: linux or freebsd"))
                      (System/exit 2))
                  :else
                  (or (normalize-os os-raw)
                      (do (binding [*out* *err*]
                            (println (str "Error: invalid --os '" os-raw "' (expected linux or freebsd)")))
                          (System/exit 2))))
      filtered-args (loop [in raw-args out []]
                      (cond
                        (empty? in) out
                        (= (first in) "--account") (recur (drop 2 in) out)
                        (.startsWith ^String (first in) "--account=") (recur (rest in) out)
                        (= (first in) "--os") (recur (drop 2 in) out)
                        (.startsWith ^String (first in) "--os=") (recur (rest in) out)
                        :else (recur (rest in) (conj out (first in)))))]
  (binding [*account-index* account-idx
            *target-os* target-os]
    (cond
      (= (first filtered-args) "paas")
      (let [rc (paas-command (rest filtered-args))]
        (shutdown-agents)
        (System/exit rc))
      (and (= (first filtered-args) "key") (some #{"--rotate"} filtered-args))
      (do
        (key-rotate-command (second (drop-while #(not= % "--otp") filtered-args)))
        (shutdown-agents))
      :else (parse-args filtered-args))))
