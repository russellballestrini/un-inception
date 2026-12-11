       >>SOURCE FORMAT IS FREE
      *> PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
      *>
      *> This is free public domain software for the public good of a permacomputer hosted
      *> at permacomputer.com - an always-on computer by the people, for the people. One
      *> which is durable, easy to repair, and distributed like tap water for machine
      *> learning intelligence.
      *>
      *> The permacomputer is community-owned infrastructure optimized around four values:
      *>
      *>   TRUTH    - First principles, math & science, open source code freely distributed
      *>   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
      *>   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
      *>   LOVE     - Be yourself without hurting others, cooperation through natural law
      *>
      *> This software contributes to that vision by enabling code execution across 42+
      *> programming languages through a unified interface, accessible to all. Code is
      *> seeds to sprout on any abandoned technology.
      *>
      *> Learn more: https://www.permacomputer.com
      *>
      *> Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
      *> software, either in source code form or as a compiled binary, for any purpose,
      *> commercial or non-commercial, and by any means.
      *>
      *> NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
      *>
      *> That said, our permacomputer's digital membrane stratum continuously runs unit,
      *> integration, and functional tests on all of it's own software - with our
      *> permacomputer monitoring itself, repairing itself, with minimal human in the
      *> loop guidance. Our agents do their best.
      *>
      *> Copyright 2025 TimeHexOn & foxhop & russell@unturf
      *> https://www.timehexon.com
      *> https://www.foxhop.net
      *> https://www.unturf.com/software


       IDENTIFICATION DIVISION.
       PROGRAM-ID. UNSANDBOX-CLI.
       AUTHOR. UNSANDBOX.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SOURCE-FILE ASSIGN TO WS-FILENAME
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FILE-STATUS.
           SELECT CRED-FILE ASSIGN TO WS-CRED-PATH
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-CRED-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  SOURCE-FILE.
       01  SOURCE-LINE         PIC X(1024).
       FD  CRED-FILE.
       01  CRED-LINE           PIC X(512).

       WORKING-STORAGE SECTION.
       01  WS-SDK-VERSION      PIC X(16) VALUE "4.4.0".
       01  WS-FILENAME         PIC X(256).
       01  WS-FILE-STATUS      PIC XX.
       01  WS-CRED-STATUS      PIC XX.
       01  WS-API-KEY          PIC X(256).
       01  WS-PUBLIC-KEY       PIC X(256).
       01  WS-SECRET-KEY       PIC X(256).
       01  WS-LANGUAGE         PIC X(32).
       01  WS-EXTENSION        PIC X(16).
       01  WS-CURL-CMD         PIC X(4096).
       01  WS-EXIT-CODE        PIC S9(9) VALUE 0.
       01  WS-DOT-POS          PIC 9(4) VALUE 0.
       01  WS-LEN              PIC 9(4) VALUE 0.
       01  WS-I                PIC 9(4) VALUE 0.
       01  WS-ARG1             PIC X(256).
       01  WS-ARG2             PIC X(256).
       01  WS-ARG3             PIC X(256).
       01  WS-COMMAND          PIC X(32).
       01  WS-OPERATION        PIC X(32).
      *> Resource ids are 1024 wide so an over-long id (> 256) is seen
      *> and rejected by VALIDATE-PATH-ID rather than silently truncated
       01  WS-ID               PIC X(1024).
       01  WS-NAME             PIC X(256).
       01  WS-PORTS            PIC X(256).
       01  WS-DOMAINS          PIC X(256).
       01  WS-SERVICE-TYPE     PIC X(64).
       01  WS-BOOTSTRAP        PIC X(2048).
       01  WS-BOOTSTRAP-FILE   PIC X(256).
       01  WS-EXEC-CMD         PIC X(2048).
       01  WS-INPUT-FILES      PIC X(1024).
       01  WS-INPUT-FILE-PATHS PIC X(1024).
       01  WS-PORTAL-BASE      PIC X(256) VALUE
           "https://unsandbox.com".
       01  WS-LANGUAGES-CACHE-TTL PIC 9(8) VALUE 3600.
       01  WS-BUY-CREDIT-FLAG      PIC X(8).
       01  WS-SVC-ENVS         PIC X(2048).
       01  WS-SVC-ENV-FILE     PIC X(256).
       01  WS-ENV-ACTION       PIC X(32).
       01  WS-ENV-TARGET       PIC X(1024).
       01  WS-VCPU             PIC 9(2) VALUE 0.
       01  WS-VCPU-STR         PIC X(8).
       01  WS-RAM              PIC 9(4) VALUE 0.
       01  WS-JSON-OUTPUT      PIC X(8).
       01  WS-IMAGE-SOURCE-TYPE PIC X(32).
       01  WS-IMAGE-VISIBILITY PIC X(32).
       01  WS-IMAGE-FILTER     PIC X(16).
       01  WS-IMAGE-ACTION     PIC X(16).
       01  WS-IMAGE-KEY        PIC X(256).
       01  WS-IMAGE-DESC       PIC X(1024).
       01  WS-PID-VAL          PIC X(1024).
       01  WS-PID-LEN          PIC 9(4) VALUE 0.
       01  WS-PID-I            PIC 9(4) VALUE 0.
       01  WS-PID-HITS         PIC 9(4) VALUE 0.
       01  WS-PID-CH           PIC X.
       01  WS-PID-BAD          PIC X VALUE "N".
       01  WS-ARG4             PIC X(256).
       01  WS-ARG5             PIC X(256).
       01  WS-UNFREEZE-ON-DEMAND PIC X(8).
       01  WS-UOD-ENABLED      PIC X(8).
       01  WS-DOMAINS-MODE     PIC X(20).
       01  WS-DOMAINS-KEY      PIC X(16).
       01  WS-DOMAINS-SET      PIC X VALUE "N".
       01  WS-FORK-ID          PIC X(1024).
       01  WS-FORK-NO-START    PIC X VALUE "N".
       01  WS-FORK-JSON        PIC X VALUE "N".
       01  WS-FORK-PORTS-SET   PIC X VALUE "N".
       01  WS-CRON-MODE        PIC X(8).
       01  WS-CRON-SCHED       PIC X(256).
       01  WS-CRON-CMD         PIC X(2048).
       01  WS-MAX-UNATT        PIC X(16).
       01  WS-MAX-UNATT-SET    PIC X VALUE "N".
       01  WS-MU-POS           PIC 9(4) VALUE 0.
       01  WS-MU-LEN           PIC 9(4) VALUE 0.
       01  WS-MU-CH            PIC X.
       01  WS-MU-BAD           PIC X VALUE "N".
       01  WS-MU-NUM           PIC 9(8) VALUE 0.
       01  WS-ARG-EOF          PIC X VALUE "N".
       01  WS-TYPE             PIC X(32).
       01  WS-SHELL            PIC X(32).
       01  WS-MULTIPLEXER      PIC X(16) VALUE SPACES.
       01  WS-ASYNC            PIC X(1) VALUE "0".
       01  WS-HOT              PIC X(8) VALUE "false".
       01  WS-ACCOUNT-INDEX    PIC S9(4) VALUE -1.
       01  WS-ACCOUNT-STR      PIC X(16).
       01  WS-ACCT-POS         PIC 9(4) VALUE 0.
       01  WS-ACCT-LEN         PIC 9(4) VALUE 0.
       01  WS-ACCT-CH          PIC X.
       01  WS-ACCT-BAD         PIC X VALUE "N".
       01  WS-ACCT-NUM         PIC 9(16) VALUE 0.
       01  WS-ERROR-MSG        PIC X(256).
       01  WS-API-BASE         PIC X(512).
       01  WS-CRED-SRC         PIC X(512).
       01  WS-ROTATE-FLAG      PIC X(8).
       01  WS-OTP              PIC X(64).
       01  WS-ROT-CMD          PIC X(8192).
       01  WS-CRED-PATH        PIC X(512).
      *> paas logs options (passed to our script via UN_L* env vars)
       01  WS-LOG-ARG          PIC X(1024).
       01  WS-LOG-VAL          PIC X(1024).
       01  WS-LOG-HAS          PIC X(1).
       01  WS-LOG-SRC          PIC X(1024).
       01  WS-LOG-LINES        PIC X(64).
       01  WS-LOG-SINCE        PIC X(256).
       01  WS-LOG-SINCE-SET    PIC X(1).
       01  WS-LOG-GREP         PIC X(1024).
       01  WS-LOG-LEVEL        PIC X(64).
       01  WS-LOG-JSON         PIC X(1).
       01  WS-LOG-FOLLOW       PIC X(1).
       01  WS-LOG-CURSOR       PIC X(1024).
      *> Global --os flag: WS-TARGET-OS is linux, freebsd, or SPACES (the
      *> "os" field is then left out of request bodies; API default linux)
       01  WS-TARGET-OS        PIC X(16) VALUE SPACES.
       01  WS-OS-VAL           PIC X(256) VALUE SPACES.
       01  WS-OS-JSON          PIC X(32) VALUE SPACES.
       01  WS-OS-JQ            PIC X(32) VALUE SPACES.
      *> Execute -a/--artifacts and -o/--output DIR (-o implies -a);
      *> reach our execute script as UN_ARTIFACTS / UN_OUT_DIR
       01  WS-ARTIFACTS        PIC X(1) VALUE "0".
       01  WS-OUT-DIR          PIC X(1024) VALUE SPACES.
      *> -n/--network MODE (execute, session, service create):
      *> zerotrust or semitrusted; reaches jq as env.UN_NETWORK and is
      *> sent as "network_mode" (left out when SPACES; API default)
       01  WS-NETWORK          PIC X(16) VALUE SPACES.
       01  WS-NET-VAL          PIC X(256) VALUE SPACES.
      *> Artifact saver (POSIX sh). Usage:
      *>   sh -c "$UNSB_SAVEART" _ RESULT_JSON_FILE OUT_DIR
      *> Writes each .artifacts[] entry (content_base64, else content)
      *> as OUT_DIR/<filename>. Filenames must be a plain basename: not
      *> empty, ".", "..", no leading "-", no "/" or "\", no control
      *> chars (0x00-0x1f, 0x7f), <= 255 UTF-8 bytes. Symlink (or dir)
      *> targets are refused; each file lands via mktemp + mv, mode 0700,
      *> "Saved: <path>" goes to stderr. Exits 1 if any artifact failed.
       01  WS-SAVEART-SH       PIC X(2048)
           VALUE "R=$1; O=${2:-.}; "
           & "case ""$O"" in -*) O=""./$O"";; esac; "
           & "N=$(jq -r '(.artifacts // .result.artifacts // []) | "
           & "length' ""$R"" 2>/dev/null)"
           & " || N=0; "
           & "case ""$N"" in ''|*[!0-9]*) N=0;; esac; "
           & "[ ""$N"" -gt 0 ] || exit 0; "
           & "if [ ! -e ""$O"" ]; then mkdir -p -- ""$O"" || { echo "
           & """Error: cannot create artifact directory: $O"" >&2; "
           & "exit 1; }; elif [ ! -d ""$O"" ]; then echo ""Error: "
           & "artifact output path is not a directory: $O"" >&2; "
           & "exit 1; fi; F=0; I=0; "
           & "while [ ""$I"" -lt ""$N"" ]; do "
           & "V=$(jq -r --argjson i ""$I"" '(.artifacts // "
           & ".result.artifacts)[$i].filename | "
           & "if type == ""string"" and . != """" and . != ""."" and "
           & ". != "".."" and (startswith(""-"") | not) and "
           & "(utf8bytelength <= 255) and (explode | all(. > 31 and "
           & ". != 127 and . != 47 and . != 92)) then ""ok:"" + . "
           & "else ""bad"" end' ""$R"" 2>/dev/null); "
           & "B=$(jq -r --argjson i ""$I"" '(.artifacts // "
           & ".result.artifacts)[$i] | "
           & ".content_base64 // .content // empty' ""$R"" 2>/dev/null); "
           & "I=$((I + 1)); "
           & "case ""$V"" in ok:*) FN=${V#ok:};; *) FN=;; esac; "
           & "case ""$FN"" in ''|.|..|-*|*/*|*\\*) echo ""Warning: "
           & "skipping artifact with unsafe filename"" >&2; "
           & "F=$((F + 1)); continue;; esac; "
           & "if [ -z ""$B"" ]; then echo ""Warning: skipping artifact "
           & "$FN with no content"" >&2; F=$((F + 1)); continue; fi; "
           & "T=""$O/$FN""; "
           & "if [ -L ""$T"" ] || [ -d ""$T"" ]; then echo ""Error: "
           & "refusing to write artifact through symlink or directory: "
           & "$T"" >&2; F=$((F + 1)); continue; fi; "
           & "TMP=$(mktemp ""$O/.un-artifact.XXXXXX"") || { "
           & "F=$((F + 1)); continue; }; "
           & "if printf '%s' ""$B"" | base64 -d > ""$TMP"" 2>/dev/null "
           & "&& chmod 700 ""$TMP"" && mv -f -- ""$TMP"" ""$T""; then "
           & "echo ""Saved: $T"" >&2; else rm -f -- ""$TMP""; "
           & "echo ""Error: could not write artifact: $T"" >&2; "
           & "F=$((F + 1)); fi; done; [ ""$F"" -eq 0 ]".
      *> Request signing helper (POSIX sh). Every request command pipes
      *> "ts:METHOD:path:body" into sh -c "$UNSB_HMAC", which prints the hex
      *> HMAC-SHA256 keyed by $UNSB_SK. GET-CREDENTIALS exports both: the
      *> environment reaches only our own user, argv reaches everyone (ps).
      *> HMAC from plain SHA-256, K zero-padded to 64 bytes (hashed if >64):
      *> sha256((K xor opad) || sha256((K xor ipad) || msg))
       01  WS-HMAC-SH          PIC X(1024)
           VALUE "S=sha256sum; "
           & "command -v sha256sum >/dev/null 2>&1 || S=""openssl dgst -sha256 -r""; "
           & "if [ ${#UNSB_SK} -gt 64 ]; "
           & "then kb=$(printf %s ""$UNSB_SK"" | $S | cut -c1-64 | sed ""s/../0x& /g""); "
           & "else kb=$(printf %s ""$UNSB_SK"" | od -An -v -tu1); fi; ip=; "
           & "op=; n=0; for c in $kb; do v=$((c^54)); "
           & "ip=""$ip\\$((v>>6))$((v>>3&7))$((v&7))""; v=$((c^92)); "
           & "op=""$op\\$((v>>6))$((v>>3&7))$((v&7))""; n=$((n+1)); done; "
           & "while [ $n -lt 64 ]; do ip=""$ip\\066""; op=""$op\\134""; "
           & "n=$((n+1)); done; ih=$( { printf ""$ip""; cat; "
           & "} | $S | cut -c1-64 | sed ""s/../0x& /g""); x=; "
           & "for c in $ih; do x=""$x\\$((c>>6))$((c>>3&7))$((c&7))""; "
           & "done; { printf ""$op""; printf ""$x""; } | $S | cut -c1-64".
      *> HTTP 402/429/credit-403 reporter (POSIX sh, mirrors C
      *> print_http_error).
      *> Usage: printf %s "$BODY" | sh -c "$UNSB_PAYERR" _ CODE [HDRFILE]
      *> Reads the JSON body on stdin. For 402/429, and a 403 whose body
      *> says credit is required (credit_required / out_of_credit /
      *> payment_required / insufficient_credit error, or a buy_credit_url /
      *> fund.card_url / topup_url link), it prints the formatted error to
      *> stderr and exits 1; for any other code it exits 0.
      *> HDRFILE (optional, from curl -D) supplies the Retry-After header.
       01  WS-PAYERR-SH        PIC X(1536)
           VALUE "b=$(cat); case ""$1"" in 402|403|429) ;; *) exit 0;; "
           & "esac; "
           & "J() { printf %s ""$b"" | jq -r ""$1"" 2>/dev/null; }; "
           & "m=$(J '.message // .error // empty'); "
           & "u=$(J '.buy_credit_url // .fund.card_url? // .topup_url "
           & "// empty'); e=$(J '.error // empty'); "
           & "if [ ""$1"" = 403 ]; then case ""$e"" in "
           & "credit_required|out_of_credit|payment_required|"
           & "insufficient_credit) ;; *) [ -n ""$u"" ] || exit 0;; esac; "
           & "fi; "
           & "if [ ""$1"" != 429 ]; then "
           & "case ""$e"" in "
           & "out_of_credit) t='Out of credit';; "
           & "deep_freeze) t='Account in deep freeze';; "
           & "*) t='Payment required';; esac; "
           & "[ ""$1"" = 403 ] && [ ""$e"" != out_of_credit ] && "
           & "t='Credit required'; "
           & "echo ""Error: $t (HTTP $1)"" >&2; "
           & "[ -z ""$m"" ] || echo ""  $m"" >&2; "
           & "else if [ -n ""$m"" ]; then "
           & "echo ""Error: Rate limit exceeded (HTTP 429): $m"" >&2; "
           & "else echo 'Error: Too many requests (HTTP 429). "
           & "Please wait and try again.' >&2; fi; r=; "
           & "[ -n ""$2"" ] && [ -f ""$2"" ] && r=$(tr -d '\r' < ""$2"" | "
           & "sed -n 's/^[Rr][Ee][Tt][Rr][Yy]-[Aa][Ff][Tt][Ee][Rr]:"
           & "[[:space:]]*\([0-9][0-9]*\)[[:space:]]*$/\1/p' | tail -n 1); "
           & "[ -n ""$r"" ] || r=$(J '(.retry_after_s // .retry_after "
           & "// 0) | tonumber? // 0 | floor'); "
           & "[ ""${r:-0}"" -gt 0 ] 2>/dev/null && "
           & "echo ""  Retry after $r seconds."" >&2; fi; "
           & "[ -z ""$u"" ] || echo ""  Buy credit: $u"" >&2; exit 1".

      *> Shared curl wrapper (POSIX sh). Usage:
      *>   sh -c "$UNSB_REQ" _ <curl args...>
      *> Captures headers and body in private mktemp files (removed on
      *> exit), reports 402/429/credit-403 through UNSB_PAYERR (Retry-After from our
      *> captured headers), prints our body on 2xx, and otherwise prints
      *> "Error: HTTP <code>" plus body to stderr and exits 1. Curl
      *> failures (DNS, TLS, timeout) also exit 1.
      *> Auth: callers set UNSB_TS / UNSB_SIG (UNSB_OTP / UNSB_CH for
      *> sudo) in our environment and UNSB_HDR writes them into a private
      *> 0600 -K config; bodies come on stdin (--data-binary @-), so no
      *> header value or body rides any argv.
      *> Any stray secret -H headers (Authorization, X-Timestamp, X-Signature,
      *> X-Sudo-*) are pulled off curl's argv into a private 0600 -K config
      *> file (control chars stripped, \ and " escaped as in UNSB_HDR) that
      *> our EXIT trap removes, so ps / /proc/PID/cmdline never show them.
       01  WS-REQ-SH           PIC X(2048)
           VALUE "HF=$(mktemp) && BF=$(mktemp) && "
           & "KF=$(umask 077; mktemp) || exit 1; "
           & "trap 'rm -f ""$HF"" ""$BF"" ""$KF""' EXIT; "
           & "chmod 600 ""$KF"" || exit 1; "
           & "[ -z ""$UNSB_SIG"" ] || sh -c ""$UNSB_HDR"" >> ""$KF"" "
           & "|| exit 1; "
           & "p=; for a do shift; if [ -n ""$p"" ]; then p=; "
           & "case ""$a"" in "
           & "Authorization:*|X-Timestamp:*|X-Signature:*|X-Sudo-*|"
           & "authorization:*|x-timestamp:*|x-signature:*|x-sudo-*) "
           & "printf 'header = ""%s""\n' ""$(printf %s ""$a"" | "
           & "tr -d '\000-\037\177' | sed 's/[\\""]/\\&/g')"" "
           & ">> ""$KF"" || exit 1;; "
           & "*) set -- ""$@"" -H ""$a"";; esac; continue; fi; "
           & "case ""$a"" in -H|--header) p=1;; "
           & "*) set -- ""$@"" ""$a"";; esac; done; "
           & "[ -z ""$p"" ] || set -- ""$@"" -H; "
           & "curl -s --connect-timeout 30 --max-time 120 -K ""$KF"" "
           & "-D ""$HF"" "
           & "-w '\n%{http_code}' ""$@"" > ""$BF""; "
           & "rc=$?; if [ $rc -ne 0 ]; then "
           & "echo ""Error: request failed (curl exit $rc)"" >&2; "
           & "exit 1; fi; "
           & "c=$(tail -n 1 ""$BF""); b=$(sed '$d' ""$BF""); "
           & "printf %s ""$b"" | sh -c ""$UNSB_PAYERR"" _ ""$c"" ""$HF"" "
           & "|| exit 1; "
           & "case ""$c"" in 2??) printf '%s\n' ""$b"";; "
           & "*) echo ""Error: HTTP $c"" >&2; "
           & "[ -z ""$b"" ] || printf '%s\n' ""$b"" >&2; exit 1;; esac".
      *> Curl config for our auth (and sudo) headers (POSIX sh). Usage:
      *>   UNSB_TS=TS UNSB_SIG=SIG [UNSB_OTP=OTP UNSB_CH=CHALLENGE] \
      *>     sh -c "$UNSB_HDR" | curl -K - ...
      *> Values come from our environment, never from sh's argv.
      *> Keeps our public key, signature, OTP and challenge off curl's argv
      *> (ps shows argv to every user). Each value loses control chars and gets \
      *> and " escaped for curl's quoted config syntax; empty ones are
      *> left out.
       01  WS-HDR-SH           PIC X(512)
           VALUE "q() { printf %s ""$1"" | tr -d '\000-\037\177' | "
           & "sed 's/[\\""]/\\&/g'; }; "
           & "h() { [ -z ""$2"" ] || "
           & "printf 'header = ""%s: %s""\n' ""$1"" ""$(q ""$2"")""; }; "
           & "h Authorization ""Bearer $UN_PK""; "
           & "h X-Timestamp ""$UNSB_TS""; h X-Signature ""$UNSB_SIG""; "
           & "h X-Sudo-OTP ""$UNSB_OTP""; h X-Sudo-Challenge ""$UNSB_CH""".
      *> Input file collector (POSIX sh). Usage:
      *>   sh -c "$UNSB_FILES" _ OUT_FILE
      *> Encodes $UN_FILES (basename) and $UN_FILE_PATHS (rel path).
       01  WS-FILES-SH         PIC X(1024)
           VALUE "FL=$1; rest=""$UN_FILES,""; "
           & "while [ -n ""$rest"" ]; do f=""${rest%%,*}""; "
           & "rest=""${rest#*,}""; [ -n ""$f"" ] || continue; "
           & "[ -f ""$f"" ] && [ -r ""$f"" ] || { echo "
           & """Error: File not found: $f"" >&2; exit 1; }; "
           & "base64 < ""$f"" | tr -d '\n' | jq -Rsc "
           & "--arg n ""$(basename -- ""$f"")"" "
           & "'{filename: $n, content: .}' >> ""$FL"" || exit 1; "
           & "done; rest=""$UN_FILE_PATHS,""; "
           & "while [ -n ""$rest"" ]; do f=""${rest%%,*}""; "
           & "rest=""${rest#*,}""; [ -n ""$f"" ] || continue; "
           & "[ -f ""$f"" ] && [ -r ""$f"" ] || { echo "
           & """Error: File not found: $f"" >&2; exit 1; }; "
           & "base64 < ""$f"" | tr -d '\n' | jq -Rsc "
           & "--arg n ""$f"" "
           & "'{filename: $n, content: .}' >> ""$FL"" || exit 1; "
           & "done".

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
      *> API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com),
      *> trailing slashes stripped, exported as UN_API for every request
           ACCEPT WS-API-BASE FROM ENVIRONMENT "UNSANDBOX_API_URL".
           IF WS-API-BASE = SPACES
               MOVE "https://api.unsandbox.com" TO WS-API-BASE
           END-IF.
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-API-BASE TRAILING))
               TO WS-LEN.
           PERFORM UNTIL WS-LEN < 2 OR WS-API-BASE(WS-LEN:1) NOT = "/"
               MOVE SPACE TO WS-API-BASE(WS-LEN:1)
               SUBTRACT 1 FROM WS-LEN
           END-PERFORM.
           DISPLAY "UN_API" UPON ENVIRONMENT-NAME.
           DISPLAY WS-API-BASE UPON ENVIRONMENT-VALUE.

      *> Get first command line argument
           ACCEPT WS-ARG1 FROM ARGUMENT-VALUE.

      *> Pre-scan: handle --account N and --os OS global flags before
      *> subcommand (--os is validated here, before any request)
      *> -a/--artifacts and -o/--output DIR (execute) may come first too
           PERFORM UNTIL WS-ARG1 NOT = "--account"
                   AND WS-ARG1 NOT = "--os"
                   AND WS-ARG1(1:5) NOT = "--os="
                   AND WS-ARG1 NOT = "-a"
                   AND WS-ARG1 NOT = "--artifacts"
                   AND WS-ARG1 NOT = "--async"
                   AND WS-ARG1 NOT = "-o"
                   AND WS-ARG1 NOT = "--output"
                   AND WS-ARG1(1:9) NOT = "--output="
                   AND WS-ARG1 NOT = "-n"
                   AND WS-ARG1 NOT = "--network"
                   AND WS-ARG1 NOT = "-f"
                   AND WS-ARG1 NOT = "--file"
                   AND WS-ARG1 NOT = "-F"
                   AND WS-ARG1 NOT = "--file-path"
               EVALUATE TRUE
                   WHEN WS-ARG1 = "--async"
                       MOVE "1" TO WS-ASYNC
                   WHEN WS-ARG1 = "-n" OR WS-ARG1 = "--network"
                       PERFORM PARSE-NETWORK-FLAG
                   WHEN WS-ARG1 = "-f" OR WS-ARG1 = "--file"
                       PERFORM PARSE-FILE-FLAG
                   WHEN WS-ARG1 = "-F" OR WS-ARG1 = "--file-path"
                       PERFORM PARSE-FILE-PATH-FLAG
                   WHEN WS-ARG1 = "--account"
                       MOVE SPACES TO WS-ACCOUNT-STR
                       ACCEPT WS-ACCOUNT-STR FROM ARGUMENT-VALUE
                           ON EXCEPTION
                               DISPLAY "Error: --account requires a "
                                   "non-negative integer" UPON SYSERR
                               MOVE 1 TO RETURN-CODE
                               STOP RUN
                       END-ACCEPT
                       MOVE FUNCTION TRIM(WS-ACCOUNT-STR)
                           TO WS-ACCOUNT-STR
                       MOVE "N" TO WS-ACCT-BAD
                       IF WS-ACCOUNT-STR = SPACES
                           MOVE "Y" TO WS-ACCT-BAD
                       ELSE
                           MOVE FUNCTION LENGTH(
                               FUNCTION TRIM(WS-ACCOUNT-STR TRAILING))
                               TO WS-ACCT-LEN
                           IF WS-ACCT-LEN = 0
                               MOVE "Y" TO WS-ACCT-BAD
                           ELSE
                               PERFORM VARYING WS-ACCT-POS
                                   FROM 1 BY 1
                                   UNTIL WS-ACCT-POS > WS-ACCT-LEN
                                       OR WS-ACCT-BAD = "Y"
                                   MOVE WS-ACCOUNT-STR(WS-ACCT-POS:1)
                                       TO WS-ACCT-CH
                                   IF WS-ACCT-CH < "0"
                                       OR WS-ACCT-CH > "9"
                                       MOVE "Y" TO WS-ACCT-BAD
                                   END-IF
                               END-PERFORM
                           END-IF
                       END-IF
                       IF WS-ACCT-BAD = "Y"
                           DISPLAY "Error: --account must be a "
                               "non-negative integer" UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                       MOVE FUNCTION NUMVAL(
                           WS-ACCOUNT-STR(1:WS-ACCT-LEN))
                           TO WS-ACCT-NUM
                       IF WS-ACCT-NUM > 9999
                           DISPLAY "Error: --account index out of range"
                               UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                       MOVE WS-ACCT-NUM TO WS-ACCOUNT-INDEX
                   WHEN WS-ARG1 = "--os" OR WS-ARG1(1:5) = "--os="
                       PERFORM PARSE-OS-FLAG
                   WHEN OTHER
                       PERFORM PARSE-ARTIFACT-FLAG
               END-EVALUATE
               MOVE SPACES TO WS-ARG1
               ACCEPT WS-ARG1 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG1
               END-ACCEPT
           END-PERFORM.

           IF WS-ARG1 = SPACES
               DISPLAY "Usage: un.cob <source_file>" UPON SYSERR
               DISPLAY "       un.cob session [options]" UPON SYSERR
               DISPLAY "       un.cob service [options]" UPON SYSERR
               DISPLAY "         --fork ID [--name NAME] [--ports P] "
                   "[-v N] [-n MODE] [--no-start] [--json]" UPON SYSERR
               DISPLAY "         --cron ID [--json]" UPON SYSERR
               DISPLAY "         --cron-set ID SCHEDULE COMMAND "
                   "[--max-unattended N] [--json]" UPON SYSERR
               DISPLAY "         --cron-sync ID [--max-unattended N] "
                   "[--json]" UPON SYSERR
               DISPLAY "         --cron-clear ID [--json]" UPON SYSERR
               DISPLAY "       un.cob key [--buy-credit | --rotate [--otp CODE]]"
               DISPLAY "         --buy-credit: open portal to buy credit"
                   UPON SYSERR
               DISPLAY "       un.cob paas logs [options]" UPON SYSERR
               DISPLAY "  paas logs     Fetch or stream platform logs "
                   "(partner keys; see paas logs -h)" UPON SYSERR
               DISPLAY "  --os OS   Target OS: linux (default) or freebsd "
                   "(execute, session, service)" UPON SYSERR
               DISPLAY "  -n MODE   Network: zerotrust or semitrusted "
                   "(execute, session, service)" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

      *> Check for subcommands
           IF WS-ARG1 = "session"
               PERFORM HANDLE-SESSION
               STOP RUN
           END-IF.

           IF WS-ARG1 = "service"
               PERFORM HANDLE-SERVICE
               STOP RUN
           END-IF.

           IF WS-ARG1 = "key"
               PERFORM HANDLE-KEY
               STOP RUN
           END-IF.

           IF WS-ARG1 = "languages"
               PERFORM HANDLE-LANGUAGES
               STOP RUN
           END-IF.

           IF WS-ARG1 = "image"
               PERFORM HANDLE-IMAGE
               STOP RUN
           END-IF.

           IF WS-ARG1 = "snapshot"
               PERFORM HANDLE-SNAPSHOT
               STOP RUN
           END-IF.

           IF WS-ARG1 = "jobs"
               PERFORM HANDLE-JOBS
               STOP RUN
           END-IF.

           IF WS-ARG1 = "paas"
               PERFORM HANDLE-PAAS
               STOP RUN
           END-IF.

      *> Default: execute command
           MOVE WS-ARG1 TO WS-FILENAME.
           PERFORM HANDLE-EXECUTE.
           STOP RUN.

       GET-CREDENTIALS.
      *> If already set (e.g. paas logs -p KEY -k KEY), only export them
           IF WS-PUBLIC-KEY NOT = SPACES AND WS-SECRET-KEY NOT = SPACES
               PERFORM EXPORT-SIGNING-ENV
               EXIT PARAGRAPH
           END-IF.

      *> Resolved keys pass back through a file in our private 0700
      *> ~/.unsandbox (never a shared /tmp name), deleted right after reading
           ACCEPT WS-CRED-PATH FROM ENVIRONMENT "HOME".
           IF WS-CRED-PATH = SPACES
               MOVE "." TO WS-CRED-PATH
           END-IF.
           STRING FUNCTION TRIM(WS-CRED-PATH) "/.unsandbox/.creds.tmp"
               DELIMITED BY SIZE INTO WS-ROT-CMD
           END-STRING.
           MOVE WS-ROT-CMD TO WS-CRED-PATH.
           MOVE SPACES TO WS-ROT-CMD.
      *> Path and account index reach our resolver script through the
      *> environment, so nothing dynamic is spliced into its text
           DISPLAY "UN_CRED_F" UPON ENVIRONMENT-NAME.
           DISPLAY WS-CRED-PATH UPON ENVIRONMENT-VALUE.

      *> Build shell script to resolve credentials with full priority
           IF WS-ACCOUNT-INDEX >= 0
               MOVE WS-ACCOUNT-INDEX TO WS-ACCOUNT-STR
               DISPLAY "UN_ACCT" UPON ENVIRONMENT-NAME
               DISPLAY WS-ACCOUNT-STR UPON ENVIRONMENT-VALUE
               STRING "umask 077; F=""$UN_CRED_F""; "
                   "mkdir -p ""${F%/*}"" && [ ! -L ""${F%/*}"" ] && "
                   "chmod 700 ""${F%/*}"" && rm -f ""$F"" || exit 1; SRC=''; "
                   "IDX=""$UN_ACCT""; "
                   "PK=''; SK=''; CNT=-1; "
                   "for CSV in ${HOME:+""$HOME/.unsandbox/accounts.csv""} "
                   """./accounts.csv""; do "
                   "[ ! -L ""$CSV"" ] && [ -f ""$CSV"" ] || continue; "
                   "while IFS= read -r line || [ -n ""$line"" ]; do "
                   "case ""$line"" in ""#""*|""""|"" ""*) continue ;; esac; "
                   "CNT=$((CNT+1)); "
                   "if [ ""$CNT"" -eq ""$IDX"" ]; then "
                   "PK=$(echo ""$line"" | cut -d',' -f1 | tr -d ' '); "
                   "SK=$(echo ""$line"" | cut -d',' -f2 | tr -d ' '); "
                   "SRC=""$CSV""; break 2; fi; "
                   "done < ""$CSV""; done; "
                   "if [ -z ""$PK"" ]; then "
                   "printf '\033[31m%s\033[0m\n' ""Error: Account index "
                   "$IDX not found in accounts.csv"" >&2; exit 1; fi; "
                   "T=$(mktemp ""${F%/*}/.creds.XXXXXX"") || exit 1; "
                   "if chmod 600 ""$T"" && printf '%s\n%s\n%s\n' ""$PK"" "
                   """$SK"" ""$SRC"" > ""$T"" && mv -f ""$T"" ""$F""; then :; "
                   "else rm -f ""$T""; exit 1; fi"
                   DELIMITED BY SIZE INTO WS-CURL-CMD
               END-STRING
           ELSE
               STRING "umask 077; F=""$UN_CRED_F""; "
                   "mkdir -p ""${F%/*}"" && [ ! -L ""${F%/*}"" ] && "
                   "chmod 700 ""${F%/*}"" && rm -f ""$F"" || exit 1; SRC=''; "
                   "PK=""$UNSANDBOX_PUBLIC_KEY""; "
                   "SK=""$UNSANDBOX_SECRET_KEY""; "
                   "if [ -z ""$PK"" ]; then PK=""$UNSANDBOX_API_KEY""; SK=''; fi; "
                   "if [ -z ""$PK"" ]; then "
                   "IDX=""${UNSANDBOX_ACCOUNT:-0}""; "
                   "case ""$IDX"" in ''|*[!0-9]*) IDX=0 ;; esac; "
                   "CNT=-1; "
                   "for CSV in ${HOME:+""$HOME/.unsandbox/accounts.csv""} "
                   """./accounts.csv""; do "
                   "[ ! -L ""$CSV"" ] && [ -f ""$CSV"" ] || continue; "
                   "while IFS= read -r line || [ -n ""$line"" ]; do "
                   "case ""$line"" in ""#""*|""""|"" ""*) continue ;; esac; "
                   "CNT=$((CNT+1)); "
                   "if [ ""$CNT"" -eq ""$IDX"" ]; then "
                   "PK=$(echo ""$line"" | cut -d',' -f1 | tr -d ' '); "
                   "SK=$(echo ""$line"" | cut -d',' -f2 | tr -d ' '); "
                   "SRC=""$CSV""; break 2; fi; "
                   "done < ""$CSV""; done; fi; "
                   "if [ -z ""$PK"" ]; then "
                   "printf '\033[31m%s\033[0m\n' 'Error: No credentials found' "
                   ">&2; exit 1; fi; "
                   "T=$(mktemp ""${F%/*}/.creds.XXXXXX"") || exit 1; "
                   "if chmod 600 ""$T"" && printf '%s\n%s\n%s\n' ""$PK"" "
                   """$SK"" ""$SRC"" > ""$T"" && mv -f ""$T"" ""$F""; then :; "
                   "else rm -f ""$T""; exit 1; fi"
                   DELIMITED BY SIZE INTO WS-CURL-CMD
               END-STRING
           END-IF.

           CALL "SYSTEM" USING WS-CURL-CMD
               RETURNING WS-EXIT-CODE.
      *> STRING never blanks the rest of its target: clear the credential
      *> script so it cannot trail into the next command built here
           MOVE SPACES TO WS-CURL-CMD.
           IF WS-EXIT-CODE NOT = 0
               IF WS-EXIT-CODE > 255
                   DIVIDE WS-EXIT-CODE BY 256 GIVING WS-EXIT-CODE
               END-IF
               MOVE WS-EXIT-CODE TO RETURN-CODE
               STOP RUN
           END-IF.

      *> Read resolved credentials from temp file
           MOVE SPACES TO WS-PUBLIC-KEY.
           MOVE SPACES TO WS-SECRET-KEY.
           OPEN INPUT CRED-FILE.
           IF WS-CRED-STATUS = "00"
               READ CRED-FILE INTO WS-PUBLIC-KEY
               READ CRED-FILE INTO WS-SECRET-KEY
               MOVE SPACES TO WS-CRED-SRC
               READ CRED-FILE INTO WS-CRED-SRC
                   AT END MOVE SPACES TO WS-CRED-SRC
               END-READ
               CLOSE CRED-FILE
           END-IF.
           CALL "CBL_DELETE_FILE" USING WS-CRED-PATH.
           PERFORM EXPORT-SIGNING-ENV.

           IF WS-PUBLIC-KEY = SPACES
               DISPLAY "Error: Could not resolve credentials"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

       EXPORT-SIGNING-ENV.
      *> Secret and signing helper reach child shells via the environment
           DISPLAY "UNSB_SK" UPON ENVIRONMENT-NAME.
           DISPLAY WS-SECRET-KEY UPON ENVIRONMENT-VALUE.
           DISPLAY "UNSB_HMAC" UPON ENVIRONMENT-NAME.
           DISPLAY WS-HMAC-SH UPON ENVIRONMENT-VALUE.
           DISPLAY "UNSB_PAYERR" UPON ENVIRONMENT-NAME.
           DISPLAY WS-PAYERR-SH UPON ENVIRONMENT-VALUE.
           DISPLAY "UNSB_REQ" UPON ENVIRONMENT-NAME.
           DISPLAY WS-REQ-SH UPON ENVIRONMENT-VALUE.
           DISPLAY "UNSB_HDR" UPON ENVIRONMENT-NAME.
           DISPLAY WS-HDR-SH UPON ENVIRONMENT-VALUE.
           DISPLAY "UNSB_SAVEART" UPON ENVIRONMENT-NAME.
           DISPLAY WS-SAVEART-SH UPON ENVIRONMENT-VALUE.
           DISPLAY "UNSB_FILES" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FILES-SH UPON ENVIRONMENT-VALUE.
      *> Public key for every Authorization header ("$UN_PK" in scripts)
           DISPLAY "UN_PK" UPON ENVIRONMENT-NAME.
           DISPLAY WS-PUBLIC-KEY UPON ENVIRONMENT-VALUE.

       PARSE-OS-FLAG.
      *> --os OS or --os=OS: linux or freebsd, case-insensitive
           MOVE SPACES TO WS-OS-VAL.
           IF WS-ARG1 = "--os"
               ACCEPT WS-OS-VAL FROM ARGUMENT-VALUE
                   ON EXCEPTION
                       DISPLAY "Error: --os requires a value: "
                           "linux or freebsd" UPON SYSERR
                       MOVE 1 TO RETURN-CODE
                       STOP RUN
               END-ACCEPT
           ELSE
               MOVE WS-ARG1(6:) TO WS-OS-VAL
           END-IF.
           MOVE FUNCTION LOWER-CASE(WS-OS-VAL) TO WS-TARGET-OS.
           IF WS-OS-VAL(17:) NOT = SPACES
               OR (WS-TARGET-OS NOT = "linux"
                   AND WS-TARGET-OS NOT = "freebsd")
               DISPLAY "Error: invalid --os '" FUNCTION TRIM(WS-OS-VAL)
                   "' (expected linux or freebsd)" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           MOVE SPACES TO WS-OS-JSON WS-OS-JQ.
           STRING ",""os"":""" FUNCTION TRIM(WS-TARGET-OS) """"
               DELIMITED BY SIZE INTO WS-OS-JSON
           END-STRING.
           STRING ", os: """ FUNCTION TRIM(WS-TARGET-OS) """"
               DELIMITED BY SIZE INTO WS-OS-JQ
           END-STRING.

       PARSE-NETWORK-FLAG.
      *> -n MODE / --network MODE: zerotrust or semitrusted. Our flag
      *> was just read; ACCEPT takes its value from our next argument.
           MOVE SPACES TO WS-NET-VAL.
           ACCEPT WS-NET-VAL FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-NET-VAL
           END-ACCEPT.
           IF WS-NET-VAL = SPACES
               DISPLAY "Error: -n/--network requires a value: "
                   "zerotrust or semitrusted" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           IF WS-NET-VAL(17:) NOT = SPACES
               OR (WS-NET-VAL(1:16) NOT = "zerotrust"
                   AND WS-NET-VAL(1:16) NOT = "semitrusted")
               DISPLAY "Error: invalid network mode '"
                   FUNCTION TRIM(WS-NET-VAL)
                   "' (expected zerotrust or semitrusted)" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           MOVE WS-NET-VAL(1:16) TO WS-NETWORK.

       PARSE-ARTIFACT-FLAG.
      *> -a/--artifacts, or -o/--output DIR / --output=DIR (implies -a)
           IF WS-ARG1 = "-a" OR WS-ARG1 = "--artifacts"
               MOVE "1" TO WS-ARTIFACTS
           ELSE
               IF WS-ARG1 = "-o" OR WS-ARG1 = "--output"
                   MOVE SPACES TO WS-OUT-DIR
                   ACCEPT WS-OUT-DIR FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE SPACES TO WS-OUT-DIR
                   END-ACCEPT
               ELSE
                   MOVE WS-ARG1(10:) TO WS-OUT-DIR
               END-IF
               IF WS-OUT-DIR = SPACES
                   DISPLAY "Error: -o/--output requires a directory"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE "1" TO WS-ARTIFACTS
           END-IF.

       PARSE-FILE-FLAG.
      *> -f / --file FILE: upload input file using basename
           MOVE SPACES TO WS-ARG4.
           ACCEPT WS-ARG4 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG4
           END-ACCEPT.
           IF WS-ARG4 = SPACES
               DISPLAY "Error: -f/--file requires a file path"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           IF WS-INPUT-FILES NOT = SPACES
               STRING FUNCTION TRIM(WS-INPUT-FILES) ","
                   FUNCTION TRIM(WS-ARG4)
                   DELIMITED BY SIZE INTO WS-INPUT-FILES
               END-STRING
           ELSE
               MOVE WS-ARG4 TO WS-INPUT-FILES
           END-IF.

       PARSE-FILE-PATH-FLAG.
      *> -F / --file-path FILE: upload preserving relative path
           MOVE SPACES TO WS-ARG4.
           ACCEPT WS-ARG4 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG4
           END-ACCEPT.
           IF WS-ARG4 = SPACES
               DISPLAY "Error: -F/--file-path requires a file path"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           IF WS-INPUT-FILE-PATHS NOT = SPACES
               STRING FUNCTION TRIM(WS-INPUT-FILE-PATHS) ","
                   FUNCTION TRIM(WS-ARG4)
                   DELIMITED BY SIZE INTO WS-INPUT-FILE-PATHS
               END-STRING
           ELSE
               MOVE WS-ARG4 TO WS-INPUT-FILE-PATHS
           END-IF.

       HANDLE-EXECUTE.
      *> Flags after our source file: -a/-o/-n/-f/-F/--async
           MOVE SPACES TO WS-ARG1.
           ACCEPT WS-ARG1 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG1
           END-ACCEPT.
           PERFORM UNTIL WS-ARG1 = SPACES
               IF WS-ARG1 = "-a" OR WS-ARG1 = "--artifacts"
                   OR WS-ARG1 = "-o" OR WS-ARG1 = "--output"
                   OR WS-ARG1(1:9) = "--output="
                   PERFORM PARSE-ARTIFACT-FLAG
               END-IF
               IF WS-ARG1 = "-n" OR WS-ARG1 = "--network"
                   PERFORM PARSE-NETWORK-FLAG
               END-IF
               IF WS-ARG1 = "-f" OR WS-ARG1 = "--file"
                   PERFORM PARSE-FILE-FLAG
               END-IF
               IF WS-ARG1 = "-F" OR WS-ARG1 = "--file-path"
                   PERFORM PARSE-FILE-PATH-FLAG
               END-IF
               IF WS-ARG1 = "--async"
                   MOVE "1" TO WS-ASYNC
               END-IF
               MOVE SPACES TO WS-ARG1
               ACCEPT WS-ARG1 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG1
               END-ACCEPT
           END-PERFORM.

      *> Get credentials
           PERFORM GET-CREDENTIALS.
           IF WS-API-KEY = SPACES
               MOVE WS-PUBLIC-KEY TO WS-API-KEY
           END-IF.

      *> Check if file exists
           OPEN INPUT SOURCE-FILE.
           IF WS-FILE-STATUS NOT = "00"
               DISPLAY "Error: File not found: " WS-FILENAME
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           CLOSE SOURCE-FILE.

      *> Detect language from extension
           PERFORM DETECT-LANGUAGE.

           IF WS-LANGUAGE = "unknown"
               DISPLAY "Error: Unknown language for file: "
                   WS-FILENAME UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

      *> Use curl to make request
           IF WS-ASYNC = "1"
               PERFORM MAKE-EXECUTE-ASYNC-REQUEST
           ELSE
               PERFORM MAKE-EXECUTE-REQUEST
           END-IF.

       HANDLE-JOBS.
      *> Handle jobs subcommand: jobs --get ID | jobs --cancel ID
           MOVE SPACES TO WS-ARG2.
           ACCEPT WS-ARG2 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG2
           END-ACCEPT.
           IF WS-ARG2 = "--get"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               IF WS-ID = SPACES OR WS-ID(1:1) = "-"
                   DISPLAY "Error: --get requires a job ID"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE WS-ID TO WS-PID-VAL
               PERFORM VALIDATE-PATH-ID
               PERFORM GET-CREDENTIALS
               IF WS-API-KEY = SPACES
                   MOVE WS-PUBLIC-KEY TO WS-API-KEY
               END-IF
               PERFORM JOB-GET
           ELSE IF WS-ARG2 = "--cancel"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               IF WS-ID = SPACES OR WS-ID(1:1) = "-"
                   DISPLAY "Error: --cancel requires a job ID"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE WS-ID TO WS-PID-VAL
               PERFORM VALIDATE-PATH-ID
               PERFORM GET-CREDENTIALS
               IF WS-API-KEY = SPACES
                   MOVE WS-PUBLIC-KEY TO WS-API-KEY
               END-IF
               PERFORM JOB-CANCEL
           ELSE
               DISPLAY "Usage: un.cob jobs --get ID | --cancel ID"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF END-IF.

       HANDLE-SESSION.
      *> Get credentials
           PERFORM GET-CREDENTIALS.
           IF WS-API-KEY = SPACES
               MOVE WS-PUBLIC-KEY TO WS-API-KEY
           END-IF.

      *> Initialize session parameters
           MOVE SPACES TO WS-INPUT-FILES.
           MOVE SPACES TO WS-INPUT-FILE-PATHS.
           MOVE SPACES TO WS-EXEC-CMD.
           MOVE SPACES TO WS-SHELL.
           MOVE SPACES TO WS-MULTIPLEXER.
           MOVE 0 TO WS-VCPU.

      *> Parse session arguments
           MOVE SPACES TO WS-ARG2.
           ACCEPT WS-ARG2 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG2
           END-ACCEPT.
      *> -n/--network MODE may lead our session options
           PERFORM UNTIL WS-ARG2 NOT = "-n" AND WS-ARG2 NOT = "--network"
               PERFORM PARSE-NETWORK-FLAG
               MOVE SPACES TO WS-ARG2
               ACCEPT WS-ARG2 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG2
               END-ACCEPT
           END-PERFORM.

           IF WS-ARG2 = "-l" OR WS-ARG2 = "--list"
               PERFORM SESSION-LIST
           ELSE IF WS-ARG2 = "--kill"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SESSION-KILL
           ELSE IF WS-ARG2 = "--freeze"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               IF WS-ID = SPACES
                   DISPLAY "Error: --freeze requires session ID"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM SESSION-FREEZE
           ELSE IF WS-ARG2 = "--unfreeze"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               IF WS-ID = SPACES
                   DISPLAY "Error: --unfreeze requires session ID"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM SESSION-UNFREEZE
           ELSE IF WS-ARG2 = "--boost"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               MOVE 0 TO WS-VCPU
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG3
               END-ACCEPT
               IF WS-ARG3 = "-v" OR WS-ARG3 = "--vcpu"
                   MOVE SPACES TO WS-VCPU-STR
                   ACCEPT WS-VCPU-STR FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE SPACES TO WS-VCPU-STR
                   END-ACCEPT
                   MOVE FUNCTION NUMVAL(WS-VCPU-STR) TO WS-VCPU
                   IF WS-VCPU < 1 OR WS-VCPU > 8
                       DISPLAY "Error: vCPU must be between 1 and 8"
                           UPON SYSERR
                       MOVE 1 TO RETURN-CODE
                       STOP RUN
                   END-IF
               END-IF
               PERFORM SESSION-BOOST
           ELSE IF WS-ARG2 = "--unboost"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               PERFORM SESSION-UNBOOST
           ELSE IF WS-ARG2 = "--execute"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               MOVE SPACES TO WS-EXEC-CMD
               ACCEPT WS-EXEC-CMD FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-EXEC-CMD
               END-ACCEPT
               IF WS-EXEC-CMD = "--command"
                   MOVE SPACES TO WS-EXEC-CMD
                   ACCEPT WS-EXEC-CMD FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE SPACES TO WS-EXEC-CMD
                   END-ACCEPT
               END-IF
               IF WS-ID = SPACES OR WS-ID = "--command"
                   OR WS-EXEC-CMD = SPACES
                   DISPLAY "Error: --execute requires ID and CMD"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM SESSION-EXECUTE
           ELSE IF WS-ARG2 = "--snapshot"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               MOVE "sessions" TO WS-TYPE
               PERFORM PARSE-SNAPSHOT-CREATE-ARGS
               PERFORM SNAPSHOT-CREATE
           ELSE
               PERFORM PARSE-SESSION-CREATE-ARGS
               PERFORM SESSION-CREATE
           END-IF.

       HANDLE-SERVICE.
      *> Initialize service parameters
           MOVE SPACES TO WS-NAME.
           MOVE SPACES TO WS-PORTS.
           MOVE SPACES TO WS-DOMAINS.
           MOVE SPACES TO WS-SERVICE-TYPE.
           MOVE SPACES TO WS-BOOTSTRAP.
           MOVE SPACES TO WS-BOOTSTRAP-FILE.
           MOVE SPACES TO WS-EXEC-CMD.
           MOVE SPACES TO WS-INPUT-FILES.
           MOVE SPACES TO WS-INPUT-FILE-PATHS.
           MOVE SPACES TO WS-SVC-ENVS.
           MOVE SPACES TO WS-SVC-ENV-FILE.
           MOVE SPACES TO WS-ENV-ACTION.
           MOVE SPACES TO WS-ENV-TARGET.
           MOVE SPACES TO WS-FORK-ID.
           MOVE "N" TO WS-FORK-NO-START.
           MOVE "N" TO WS-FORK-JSON.
           MOVE "N" TO WS-FORK-PORTS-SET.
           MOVE SPACES TO WS-CRON-MODE.
           MOVE SPACES TO WS-CRON-SCHED.
           MOVE SPACES TO WS-CRON-CMD.
           MOVE SPACES TO WS-MAX-UNATT.
           MOVE "N" TO WS-MAX-UNATT-SET.
           MOVE 0 TO WS-VCPU.

      *> Parse service arguments
           MOVE SPACES TO WS-ARG2.
           ACCEPT WS-ARG2 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG2
           END-ACCEPT.
      *> Leading -n/--network, --no-start, --json, or --max-unattended
           PERFORM UNTIL WS-ARG2 NOT = "-n"
               AND WS-ARG2 NOT = "--network"
               AND WS-ARG2 NOT = "--no-start"
               AND WS-ARG2 NOT = "--json"
               AND WS-ARG2 NOT = "--max-unattended"
               IF WS-ARG2 = "-n" OR WS-ARG2 = "--network"
                   PERFORM PARSE-NETWORK-FLAG
               ELSE IF WS-ARG2 = "--no-start"
                   MOVE "Y" TO WS-FORK-NO-START
               ELSE IF WS-ARG2 = "--json"
                   MOVE "Y" TO WS-FORK-JSON
               ELSE IF WS-ARG2 = "--max-unattended"
                   MOVE "N" TO WS-ARG-EOF
                   MOVE SPACES TO WS-MAX-UNATT
                   ACCEPT WS-MAX-UNATT FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-MAX-UNATT = SPACES
                       DISPLAY "Error: --max-unattended requires an "
                           "integer 1-100" UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   PERFORM VALIDATE-MAX-UNATTENDED
                   MOVE "Y" TO WS-MAX-UNATT-SET
               END-IF END-IF END-IF END-IF
               MOVE SPACES TO WS-ARG2
               ACCEPT WS-ARG2 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG2
               END-ACCEPT
           END-PERFORM.

           IF WS-ARG2 = "--fork"
               IF WS-MAX-UNATT-SET = "Y"
                   DISPLAY "Error: --max-unattended applies only to "
                       "--cron-set or --cron-sync" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE SPACES TO WS-ID
               MOVE "N" TO WS-ARG-EOF
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
               END-ACCEPT
               IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                   OR WS-ID(1:1) = "-"
                   DISPLAY "Error: --fork requires a service ID"
                       UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM PARSE-SERVICE-FORK-ARGS
               MOVE WS-ID TO WS-PID-VAL
               PERFORM VALIDATE-PATH-ID
               PERFORM GET-CREDENTIALS
               PERFORM SERVICE-FORK
               EXIT PARAGRAPH
           END-IF.

           IF WS-ARG2 = "--cron" OR WS-ARG2 = "--cron-set"
               OR WS-ARG2 = "--cron-sync" OR WS-ARG2 = "--cron-clear"
               IF WS-FORK-NO-START = "Y"
                   DISPLAY "Error: --no-start applies to --fork"
                       UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF
               IF WS-ARG2 = "--cron"
                   MOVE SPACES TO WS-ID
                   MOVE "N" TO WS-ARG-EOF
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                       OR WS-ID(1:1) = "-"
                       DISPLAY "Error: --cron requires a service ID"
                           UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE "get" TO WS-CRON-MODE
               ELSE IF WS-ARG2 = "--cron-set"
                   MOVE SPACES TO WS-ID
                   MOVE SPACES TO WS-CRON-SCHED
                   MOVE SPACES TO WS-CRON-CMD
                   MOVE "N" TO WS-ARG-EOF
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                       OR WS-ID(1:1) = "-"
                       DISPLAY "Error: --cron-set requires "
                           "<service_id> <schedule> <command>"
                           UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE "N" TO WS-ARG-EOF
                   ACCEPT WS-CRON-SCHED FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y"
                       DISPLAY "Error: --cron-set requires "
                           "<service_id> <schedule> <command>"
                           UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE "N" TO WS-ARG-EOF
                   ACCEPT WS-CRON-CMD FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y"
                       DISPLAY "Error: --cron-set requires "
                           "<service_id> <schedule> <command>"
                           UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   IF FUNCTION TRIM(WS-CRON-SCHED) = SPACES
                       DISPLAY "Error: --cron-set schedule must not "
                           "be empty" UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   IF FUNCTION TRIM(WS-CRON-CMD) = SPACES
                       DISPLAY "Error: --cron-set command must not "
                           "be empty" UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE "set" TO WS-CRON-MODE
               ELSE IF WS-ARG2 = "--cron-sync"
                   MOVE SPACES TO WS-ID
                   MOVE "N" TO WS-ARG-EOF
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                       OR WS-ID(1:1) = "-"
                       DISPLAY "Error: --cron-sync requires a "
                           "service ID" UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE "sync" TO WS-CRON-MODE
               ELSE
                   MOVE SPACES TO WS-ID
                   MOVE "N" TO WS-ARG-EOF
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                       OR WS-ID(1:1) = "-"
                       DISPLAY "Error: --cron-clear requires a "
                           "service ID" UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE "clear" TO WS-CRON-MODE
               END-IF END-IF END-IF
               PERFORM PARSE-SERVICE-CRON-ARGS
               IF WS-MAX-UNATT-SET = "Y"
                   AND WS-CRON-MODE NOT = "set"
                   AND WS-CRON-MODE NOT = "sync"
                   DISPLAY "Error: --max-unattended applies only to "
                       "--cron-set or --cron-sync" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE WS-ID TO WS-PID-VAL
               PERFORM VALIDATE-PATH-ID
               PERFORM GET-CREDENTIALS
               IF WS-CRON-MODE = "get"
                   PERFORM SERVICE-CRON-GET
               ELSE IF WS-CRON-MODE = "set"
                   PERFORM SERVICE-CRON-SET
               ELSE IF WS-CRON-MODE = "sync"
                   PERFORM SERVICE-CRON-SYNC
               ELSE
                   PERFORM SERVICE-CRON-CLEAR
               END-IF END-IF END-IF
               EXIT PARAGRAPH
           END-IF.

           IF WS-FORK-NO-START = "Y"
               DISPLAY "Error: --no-start applies to --fork"
                   UPON SYSERR
               MOVE 2 TO RETURN-CODE
               STOP RUN
           END-IF.

           IF WS-MAX-UNATT-SET = "Y"
               DISPLAY "Error: --max-unattended applies only to "
                   "--cron-set or --cron-sync" UPON SYSERR
               MOVE 2 TO RETURN-CODE
               STOP RUN
           END-IF.

           IF WS-ARG2 = "--name"
               MOVE SPACES TO WS-NAME
               ACCEPT WS-NAME FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-NAME
               END-ACCEPT
               PERFORM PARSE-SERVICE-CREATE-ARGS
               IF WS-FORK-ID NOT = SPACES
                   MOVE WS-FORK-ID TO WS-ID
                   MOVE WS-ID TO WS-PID-VAL
                   PERFORM VALIDATE-PATH-ID
                   PERFORM GET-CREDENTIALS
                   PERFORM SERVICE-FORK
                   EXIT PARAGRAPH
               END-IF
               IF WS-FORK-NO-START = "Y"
                   DISPLAY "Error: --no-start applies to --fork"
                       UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM GET-CREDENTIALS
               PERFORM SERVICE-CREATE
               EXIT PARAGRAPH
           END-IF.

           IF WS-ARG2 = "-l" OR WS-ARG2 = "--list"
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG3
               END-ACCEPT
               IF WS-ARG3 = "--no-start"
                   DISPLAY "Error: --no-start applies to --fork"
                       UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF
               IF WS-ARG3 = "--max-unattended"
                   DISPLAY "Error: --max-unattended applies only to "
                       "--cron-set or --cron-sync" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM GET-CREDENTIALS
               PERFORM SERVICE-LIST
               EXIT PARAGRAPH
           END-IF.

      *> Get credentials for all remaining service actions
           PERFORM GET-CREDENTIALS.

           IF WS-ARG2 = "env"
               ACCEPT WS-ENV-ACTION FROM ARGUMENT-VALUE
               ACCEPT WS-ENV-TARGET FROM ARGUMENT-VALUE
               PERFORM PARSE-SERVICE-ENV-ARGS
               PERFORM SERVICE-ENV
           ELSE IF WS-ARG2 = "--info"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-INFO
           ELSE IF WS-ARG2 = "--logs"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-LOGS
           ELSE IF WS-ARG2 = "--tail"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               IF WS-ID = SPACES
                   DISPLAY "Error: --tail requires service ID"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM SERVICE-TAIL
           ELSE IF WS-ARG2 = "--freeze"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-SLEEP
           ELSE IF WS-ARG2 = "--unfreeze"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-WAKE
           ELSE IF WS-ARG2 = "--destroy"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-DESTROY
           ELSE IF WS-ARG2 = "--lock"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-LOCK
           ELSE IF WS-ARG2 = "--unlock"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-UNLOCK
           ELSE IF WS-ARG2 = "--redeploy"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM PARSE-SERVICE-CREATE-ARGS
               PERFORM SERVICE-REDEPLOY
           ELSE IF WS-ARG2 = "--dump-bootstrap"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM SERVICE-DUMP-BOOTSTRAP
           ELSE IF WS-ARG2 = "--execute"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               MOVE SPACES TO WS-EXEC-CMD
               ACCEPT WS-EXEC-CMD FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-EXEC-CMD
               END-ACCEPT
               IF WS-ID = SPACES OR WS-EXEC-CMD = SPACES
                   DISPLAY "Error: --execute requires ID and CMD"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM SERVICE-EXECUTE
           ELSE IF WS-ARG2 = "--resize"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM PARSE-SERVICE-RESIZE-ARGS
               PERFORM SERVICE-RESIZE
           ELSE IF WS-ARG2 = "--set-unfreeze-on-demand"
               MOVE SPACES TO WS-ID
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ID
               END-ACCEPT
               IF WS-ID = SPACES
                   DISPLAY "Error: --set-unfreeze-on-demand requires "
                       "ID true|false" UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM PARSE-SERVICE-UOD-ARGS
               PERFORM SERVICE-SET-UNFREEZE-ON-DEMAND
           ELSE IF WS-ARG2 = "--show-freeze-page"
               OR WS-ARG2 = "--no-show-freeze-page"
               OR WS-ARG2 = "--auto-unfreeze"
               OR WS-ARG2 = "--no-auto-unfreeze"
               MOVE SPACES TO WS-ID
               MOVE "N" TO WS-ARG-EOF
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
               END-ACCEPT
               IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                   OR WS-ID(1:1) = "-"
                   DISPLAY "Error: " FUNCTION TRIM(WS-ARG2)
                       " requires a service ID" UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               EVALUATE WS-ARG2
                   WHEN "--show-freeze-page"
                       MOVE "true" TO WS-UOD-ENABLED
                       PERFORM SERVICE-SET-SHOW-FREEZE-PAGE
                   WHEN "--no-show-freeze-page"
                       MOVE "false" TO WS-UOD-ENABLED
                       PERFORM SERVICE-SET-SHOW-FREEZE-PAGE
                   WHEN "--auto-unfreeze"
                       MOVE "true" TO WS-UOD-ENABLED
                       PERFORM SERVICE-SET-UNFREEZE-ON-DEMAND
                   WHEN "--no-auto-unfreeze"
                       MOVE "false" TO WS-UOD-ENABLED
                       PERFORM SERVICE-SET-UNFREEZE-ON-DEMAND
               END-EVALUATE
           ELSE IF WS-ARG2 = "--add-domain"
               OR WS-ARG2 = "--remove-domain"
               OR WS-ARG2 = "--set-domains"
               MOVE WS-ARG2 TO WS-DOMAINS-MODE
               MOVE SPACES TO WS-ID
               MOVE "N" TO WS-ARG-EOF
               ACCEPT WS-ID FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
               END-ACCEPT
               IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                   OR WS-ID(1:1) = "-"
                   DISPLAY "Error: " FUNCTION TRIM(WS-DOMAINS-MODE)
                       " requires service ID" UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE "N" TO WS-DOMAINS-SET
               MOVE SPACES TO WS-DOMAINS
               PERFORM PARSE-SERVICE-DOMAINS-ARGS
               PERFORM SERVICE-DOMAINS-UPDATE
           ELSE IF WS-ARG2 = "--domains"
               MOVE "N" TO WS-ARG-EOF
               MOVE SPACES TO WS-DOMAINS
               ACCEPT WS-DOMAINS FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
               END-ACCEPT
               IF WS-ARG-EOF = "Y"
                   DISPLAY "Error: --domains requires a value"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE "Y" TO WS-DOMAINS-SET
               MOVE SPACES TO WS-DOMAINS-MODE
               MOVE SPACES TO WS-ID
               PERFORM PARSE-SERVICE-DOMAINS-ARGS
               IF WS-DOMAINS-MODE = SPACES
                   DISPLAY "Error: --domains requires --add-domain, "
                       "--remove-domain, --set-domains, or --name"
                       UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
               END-IF
               PERFORM SERVICE-DOMAINS-UPDATE
           ELSE IF WS-ARG2 = "--snapshot"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               MOVE "services" TO WS-TYPE
               PERFORM PARSE-SNAPSHOT-CREATE-ARGS
               PERFORM SNAPSHOT-CREATE
           ELSE
               DISPLAY "Error: Use --list, --info, --logs, --tail, "
                   "--freeze, --unfreeze, --destroy, --lock, --unlock, "
                   "--snapshot, --fork ID [--no-start] [--json], "
                   "--cron ID, --cron-set ID SCHED CMD, "
                   "--cron-sync ID, --cron-clear ID, "
                   "--max-unattended N, "
                   "--redeploy, --execute, "
                   "--dump-bootstrap, --resize, "
                   "--add-domain, --remove-domain, --set-domains, "
                   "--show-freeze-page, --no-show-freeze-page, "
                   "--auto-unfreeze, --no-auto-unfreeze, "
                   "--set-unfreeze-on-demand, --name, or env"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
           END-IF.

       DETECT-LANGUAGE.
      *> Compound suffixes (.deno.ts, .dotnet.cs) win over our single
      *> extension, as in clients/c/src/un.c; our basename must be longer
      *> than its suffix (x.deno.ts, not .deno.ts alone)
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-FILENAME)) TO WS-LEN.
           IF WS-LEN > 8
               IF WS-FILENAME(WS-LEN - 7:8) = ".deno.ts"
                   AND WS-FILENAME(WS-LEN - 8:1) NOT = "/"
                   MOVE "deno" TO WS-LANGUAGE
                   EXIT PARAGRAPH
               END-IF
           END-IF.
           IF WS-LEN > 10
               IF WS-FILENAME(WS-LEN - 9:10) = ".dotnet.cs"
                   AND WS-FILENAME(WS-LEN - 10:1) NOT = "/"
                   MOVE "dotnet" TO WS-LANGUAGE
                   EXIT PARAGRAPH
               END-IF
           END-IF.
      *> Find last dot in filename
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-FILENAME)) TO WS-LEN.
           MOVE 0 TO WS-DOT-POS.
           PERFORM VARYING WS-I FROM WS-LEN BY -1
               UNTIL WS-I < 1 OR WS-DOT-POS > 0
               IF WS-FILENAME(WS-I:1) = "."
                   MOVE WS-I TO WS-DOT-POS
               END-IF
           END-PERFORM.

           IF WS-DOT-POS = 0
               MOVE "unknown" TO WS-LANGUAGE
           ELSE
               COMPUTE WS-I = WS-LEN - WS-DOT-POS + 1
               MOVE WS-FILENAME(WS-DOT-POS:WS-I) TO WS-EXTENSION

               EVALUATE WS-EXTENSION
                   WHEN ".py"      MOVE "python"     TO WS-LANGUAGE
                   WHEN ".js"      MOVE "javascript" TO WS-LANGUAGE
                   WHEN ".mjs"     MOVE "javascript" TO WS-LANGUAGE
                   WHEN ".cjs"     MOVE "javascript" TO WS-LANGUAGE
                   WHEN ".ts"      MOVE "typescript" TO WS-LANGUAGE
                   WHEN ".rb"      MOVE "ruby"       TO WS-LANGUAGE
                   WHEN ".php"     MOVE "php"        TO WS-LANGUAGE
                   WHEN ".pl"      MOVE "perl"       TO WS-LANGUAGE
                   WHEN ".pm"      MOVE "perl"       TO WS-LANGUAGE
                   WHEN ".raku"    MOVE "raku"       TO WS-LANGUAGE
                   WHEN ".rakumod" MOVE "raku"       TO WS-LANGUAGE
                   WHEN ".p6"      MOVE "raku"       TO WS-LANGUAGE
                   WHEN ".pl6"     MOVE "raku"       TO WS-LANGUAGE
                   WHEN ".sh"      MOVE "bash"       TO WS-LANGUAGE
                   WHEN ".bash"    MOVE "bash"       TO WS-LANGUAGE
                   WHEN ".r"       MOVE "r"          TO WS-LANGUAGE
                   WHEN ".R"       MOVE "r"          TO WS-LANGUAGE
                   WHEN ".lua"     MOVE "lua"        TO WS-LANGUAGE
                   WHEN ".go"      MOVE "go"         TO WS-LANGUAGE
                   WHEN ".rs"      MOVE "rust"       TO WS-LANGUAGE
                   WHEN ".c"       MOVE "c"          TO WS-LANGUAGE
                   WHEN ".cpp"     MOVE "cpp"        TO WS-LANGUAGE
                   WHEN ".cc"      MOVE "cpp"        TO WS-LANGUAGE
                   WHEN ".cxx"     MOVE "cpp"        TO WS-LANGUAGE
                   WHEN ".java"    MOVE "java"       TO WS-LANGUAGE
                   WHEN ".kt"      MOVE "kotlin"     TO WS-LANGUAGE
                   WHEN ".kts"     MOVE "kotlin"     TO WS-LANGUAGE
                   WHEN ".m"       MOVE "objc"       TO WS-LANGUAGE
                   WHEN ".cs"      MOVE "csharp"     TO WS-LANGUAGE
                   WHEN ".fs"      MOVE "fsharp"     TO WS-LANGUAGE
                   WHEN ".fsx"     MOVE "fsharp"     TO WS-LANGUAGE
                   WHEN ".hs"      MOVE "haskell"    TO WS-LANGUAGE
                   WHEN ".ml"      MOVE "ocaml"      TO WS-LANGUAGE
                   WHEN ".clj"     MOVE "clojure"    TO WS-LANGUAGE
                   WHEN ".scm"     MOVE "scheme"     TO WS-LANGUAGE
                   WHEN ".ss"      MOVE "scheme"     TO WS-LANGUAGE
                   WHEN ".erl"     MOVE "erlang"     TO WS-LANGUAGE
                   WHEN ".ex"      MOVE "elixir"     TO WS-LANGUAGE
                   WHEN ".exs"     MOVE "elixir"     TO WS-LANGUAGE
                   WHEN ".jl"      MOVE "julia"      TO WS-LANGUAGE
                   WHEN ".d"       MOVE "d"          TO WS-LANGUAGE
                   WHEN ".nim"     MOVE "nim"        TO WS-LANGUAGE
                   WHEN ".zig"     MOVE "zig"        TO WS-LANGUAGE
                   WHEN ".v"       MOVE "v"          TO WS-LANGUAGE
                   WHEN ".cr"      MOVE "crystal"    TO WS-LANGUAGE
                   WHEN ".dart"    MOVE "dart"       TO WS-LANGUAGE
                   WHEN ".groovy"  MOVE "groovy"     TO WS-LANGUAGE
                   WHEN ".f"       MOVE "fortran"    TO WS-LANGUAGE
                   WHEN ".f90"     MOVE "fortran"    TO WS-LANGUAGE
                   WHEN ".f95"     MOVE "fortran"    TO WS-LANGUAGE
                   WHEN ".f03"     MOVE "fortran"    TO WS-LANGUAGE
                   WHEN ".f08"     MOVE "fortran"    TO WS-LANGUAGE
                   WHEN ".lisp"    MOVE "commonlisp" TO WS-LANGUAGE
                   WHEN ".cl"      MOVE "commonlisp" TO WS-LANGUAGE
                   WHEN ".lsp"     MOVE "lumbda"     TO WS-LANGUAGE
                   WHEN ".cob"     MOVE "cobol"      TO WS-LANGUAGE
                   WHEN ".cbl"     MOVE "cobol"      TO WS-LANGUAGE
                   WHEN ".tcl"     MOVE "tcl"        TO WS-LANGUAGE
                   WHEN ".awk"     MOVE "awk"        TO WS-LANGUAGE
                   WHEN ".pro"     MOVE "prolog"     TO WS-LANGUAGE
                   WHEN ".p"       MOVE "prolog"     TO WS-LANGUAGE
                   WHEN ".4th"     MOVE "forth"      TO WS-LANGUAGE
                   WHEN ".forth"   MOVE "forth"      TO WS-LANGUAGE
                   WHEN ".fth"     MOVE "forth"      TO WS-LANGUAGE
                   WHEN ".ps1"     MOVE "powershell" TO WS-LANGUAGE
                   WHEN OTHER     MOVE "unknown"    TO WS-LANGUAGE
               END-EVALUATE
           END-IF.

       MAKE-EXECUTE-REQUEST.
      *> Credentials already resolved by caller (GET-CREDENTIALS)

      *> Build curl command using shell with HMAC signature
           STRING "FL=$(mktemp) && HF=$(mktemp) && RF=$(mktemp) && "
               "DF=$(umask 077; mktemp) || exit 1; "
               "trap 'rm -f ""$FL"" ""$HF"" ""$RF"" ""$DF""' EXIT; "
               "sh -c ""$UNSB_FILES"" _ ""$FL"" || exit 1; "
               "TS=$(date +%s); "
               "BODY=$(jq -Rs --arg l ""$UN_LANG"" --arg os ""$UN_OS"" "
               "--slurpfile fl ""$FL"" "
               "'{language: $l, code: .} + (if $os != """" then "
               "{os: $os} else {} end) + (if env.UN_ARTIFACTS == ""1"" "
               "then {return_artifact: true} else {} end) + "
               "(if (env.UN_NETWORK // """") != """" then "
               "{network_mode: env.UN_NETWORK} else {} end) + "
               "(if ($fl | length) > 0 then {input_files: $fl} "
               "else {} end)' < ""$UN_FILE"") || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/execute:$BODY"" | "
               "sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" > ""$DF"" || exit 1; "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X POST "
               """$UN_API/execute"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @""$DF"") || { echo 'Error: request "
               "to /execute failed' >&2; exit 1; }; "
               "HTTP_CODE=$(echo ""$RESP"" | tail -n1); "
               "BODY=$(echo ""$RESP"" | sed '$d'); "
               "echo ""$BODY"" > ""$RF""; "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE"" ""$HF"" "
               "< ""$RF"" || exit 1; "
               "if echo ""$BODY"" | grep -q '""timestamp""' && "
               "(echo ""$HTTP_CODE"" | grep -q '401' || "
               "echo ""$BODY"" | grep -qi 'expired' || "
               "echo ""$BODY"" | grep -qi 'invalid'); then "
               "printf '\033[31m%s\033[0m\n' 'Error: Request timestamp expired "
               "(must be within 5 minutes of server time)' >&2; "
               "printf '\033[33m%s\033[0m\n' 'Your computer'""'""'s clock may have "
               "drifted.' >&2; "
               "echo 'Check your system time and sync with NTP if "
               "needed:' >&2; "
               "echo '  Linux:   sudo ntpdate -s time.nist.gov' >&2; "
               "echo '  macOS:   sudo sntp -sS time.apple.com' >&2; "
               "echo '  Windows: w32tm /resync' >&2; "
               "exit 1; fi; "
               "case ""$HTTP_CODE"" in 2??) ;; *) echo ""Error: HTTP "
               "$HTTP_CODE"" >&2; cat ""$RF"" >&2; exit 1;; esac; "
      *> HTTP 202 {job_id} (pending/running, no stdout yet): poll
      *> GET /jobs/ID with a 1,2,4,5,5.. s backoff until a terminal
      *> status, giving up loudly after 600 s
               "JID=$(jq -r 'if (.stdout // .result.stdout) == null or "
               ".status == ""pending"" "
               "or .status == ""running"" "
               "or .status == ""queued"" then .job_id // empty "
               "else empty end' ""$RF""); "
               "if [ -n ""$JID"" ]; then "
               "case ""$JID"" in *[!A-Za-z0-9_-]*) JID=;; esac; "
               "if [ -z ""$JID"" ] || [ ${#JID} -gt 128 ]; then "
               "echo 'Error: server returned an invalid job id' >&2; "
               "exit 1; fi; D=1; W=0; ST=; "
               "while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); "
               "D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/jobs/$JID:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X GET ""$UN_API/jobs/$JID"") || continue; "
               "ST=$(printf '%s\n' ""$R"" | jq -r '.status // empty'); "
               "case ""$ST"" in completed|failed|timeout|cancelled) "
               "printf '%s\n' ""$R"" > ""$RF""; break;; esac; done; "
               "case ""$ST"" in completed|failed|timeout|cancelled) ;; "
               "*) echo ""Error: job $JID not finished after ${W}s"" >&2; "
               "exit 1;; esac; fi; "
               "jq -r '.stdout // .result.stdout // empty' ""$RF"" | "
               "sed 's/^/\x1b[34m/' | sed 's/$/\x1b[0m/'; "
               "jq -r '.stderr // .result.stderr // empty' ""$RF"" | "
               "sed 's/^/\x1b[31m/' | sed 's/$/\x1b[0m/' >&2; "
      *> Save artifacts even on a failed run, then exit with our remote
      *> exit_code if non-zero (clamped into 1..255), else 1 for a
      *> failed/timeout/cancelled job (even with exit_code 0), else 1 if
      *> any artifact failed
               "AR=0; if [ ""$UN_ARTIFACTS"" = 1 ]; then "
               "sh -c ""$UNSB_SAVEART"" _ ""$RF"" ""${UN_OUT_DIR:-.}"" "
               "|| AR=1; fi; "
               "EC=$(jq -r '.exit_code // .result.exit_code // 0' ""$RF"" "
               "2>/dev/null); "
               "case ""$EC"" in ''|*[!0-9-]*) EC=1;; esac; "
               "if [ ""$EC"" -eq 0 ] 2>/dev/null; then "
               "case ""$(jq -r '.status // .result.status // empty' "
               """$RF"" 2>/dev/null)"" in failed|timeout|cancelled) "
               "echo ""Error: job did not complete"" >&2; EC=1;; esac; fi; "
               "if [ ""$EC"" -ne 0 ] 2>/dev/null; then "
               "[ ""$EC"" -gt 0 ] && [ ""$EC"" -le 255 ] || EC=1; "
               "exit ""$EC""; fi; exit ""$AR"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       MAKE-EXECUTE-ASYNC-REQUEST.
      *> Submit async execution via POST /execute/async
           STRING "FL=$(mktemp) || exit 1; trap 'rm -f ""$FL""' EXIT; "
               "sh -c ""$UNSB_FILES"" _ ""$FL"" || exit 1; "
               "TS=$(date +%s); "
               "BODY=$(jq -Rs --arg l ""$UN_LANG"" --arg os ""$UN_OS"" "
               "--slurpfile fl ""$FL"" "
               "'{language: $l, code: ., ttl: 300} + "
               "(if $os != """" then {os: $os} else {} end) + "
               "(if (env.UN_NETWORK // """") != """" then "
               "{network_mode: env.UN_NETWORK} else {} end) + "
               "(if ($fl | length) > 0 then {input_files: $fl} "
               "else {} end)' < ""$UN_FILE"") || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/execute/async:$BODY"" | "
               "sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/execute/async"" "
               "-H 'Content-Type: application/json' --data-binary @-"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       JOB-GET.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/jobs/$UN_ID:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X GET ""$UN_API/jobs/$UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       JOB-CANCEL.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:DELETE:/jobs/$UN_ID:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X DELETE ""$UN_API/jobs/$UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SESSION-LIST.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/sessions:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/sessions"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq -r '.sessions[] | "
               '"\(.id) \(.shell) \(.status) \(.created_at)"'' '
               "2>/dev/null || echo 'No active sessions'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SESSION-KILL.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:DELETE:/sessions/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X DELETE "
               """$UN_API/sessions/$UN_ID"" "
               ">/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Session terminated: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SESSION-BOOST.
           STRING "TS=$(date +%s); "
               "V=$(jq -n --arg v ""$UN_VCPU"" '$v | tonumber') || exit 1; "
               "if [ ""$V"" -gt 0 ]; then BODY=""{\""vcpu\"":$V}""; "
               "else BODY='{}'; fi; "
               "SIG=$(printf %s ""$TS:POST:/sessions/$UN_ID/boost:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/sessions/$UN_ID/boost"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Session boosted: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SESSION-UNBOOST.
           STRING "TS=$(date +%s); BODY='{}'; "
               "SIG=$(printf %s ""$TS:POST:/sessions/$UN_ID/unboost:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/sessions/$UN_ID/unboost"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Session unboosted: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SESSION-EXECUTE.
           STRING "BODY=$(jq -cn --arg c ""$UN_EXEC_CMD"" "
               "'{language: ""bash"", code: $c}') || exit 1; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/sessions/$UN_ID/execute:$BODY"" "
               "| sh -c ""$UNSB_HMAC""); "
               "RESP=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/sessions/$UN_ID/execute"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-) || exit 1; "
               "JID=$(printf '%s\n' ""$RESP"" | jq -r 'if (.stdout // "
               ".result.stdout) == null or .status == ""pending"" or "
               ".status == ""running"" or .status == ""queued"" then "
               ".job_id // empty else empty end'); "
               "if [ -n ""$JID"" ]; then "
               "case ""$JID"" in *[!A-Za-z0-9_-]*) JID=;; esac; "
               "if [ -z ""$JID"" ] || [ ${#JID} -gt 128 ]; then "
               "echo 'Error: server returned an invalid job id' >&2; "
               "exit 1; fi; D=1; W=0; ST=; "
               "while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); "
               "D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/jobs/$JID:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X GET ""$UN_API/jobs/$JID"") || continue; "
               "ST=$(printf '%s\n' ""$R"" | jq -r '.status // empty'); "
               "case ""$ST"" in completed|failed|timeout|cancelled) "
               "RESP=$R; break;; esac; done; "
               "case ""$ST"" in completed|failed|timeout|cancelled) ;; "
               "*) echo ""Error: job $JID not finished after ${W}s"" >&2; "
               "exit 1;; esac; fi; "
               "printf '%s\n' ""$RESP"" | jq -j '.stdout // .result.stdout // empty'; "
               "printf '%s\n' ""$RESP"" | jq -j '.stderr // .result.stderr // empty' >&2; "
               "EC=$(printf '%s\n' ""$RESP"" | jq -r '.exit_code // "
               ".result.exit_code // 0'); "
               "case ""$EC"" in ''|-|*[!0-9-]*) EC=1;; esac; "
               "case ""$(printf '%s\n' ""$RESP"" | jq -r '.status // "
               ".result.status // empty')"" in failed|timeout|cancelled) "
               "[ ""$EC"" -ne 0 ] 2>/dev/null || EC=1;; esac; "
               "if [ ""$EC"" -ne 0 ] 2>/dev/null; then "
               "[ ""$EC"" -gt 0 ] && [ ""$EC"" -le 255 ] || EC=1; "
               "exit ""$EC""; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SESSION-FREEZE.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/sessions/$UN_ID/freeze:"" "
               "| sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X POST ""$UN_API/sessions/$UN_ID/freeze"" "
               ">/dev/null && "
               "printf '\033[32m%s\033[0m\n' "
               """Session frozen: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SESSION-UNFREEZE.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s "
               """$TS:POST:/sessions/$UN_ID/unfreeze:"" "
               "| sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X POST ""$UN_API/sessions/$UN_ID/unfreeze"" "
               ">/dev/null && "
               "printf '\033[32m%s\033[0m\n' "
               """Session unfreezing: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-SESSION-CREATE-ARGS.
      *> Parse arguments for session creation (starting with WS-ARG2)
           MOVE WS-ARG2 TO WS-ARG3.
           PERFORM UNTIL WS-ARG3 = SPACES
               EVALUATE TRUE
                   WHEN WS-ARG3 = "--shell" OR WS-ARG3 = "-s"
                       MOVE SPACES TO WS-SHELL
                       ACCEPT WS-SHELL FROM ARGUMENT-VALUE
                           ON EXCEPTION MOVE SPACES TO WS-SHELL
                       END-ACCEPT
                       IF WS-SHELL = SPACES
                           DISPLAY "Error: --shell requires a value"
                               UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                   WHEN WS-ARG3 = "--tmux"
                       MOVE "tmux" TO WS-MULTIPLEXER
                   WHEN WS-ARG3 = "--screen"
                       MOVE "screen" TO WS-MULTIPLEXER
                   WHEN WS-ARG3 = "-v" OR WS-ARG3 = "--vcpu"
                       MOVE SPACES TO WS-VCPU-STR
                       ACCEPT WS-VCPU-STR FROM ARGUMENT-VALUE
                           ON EXCEPTION MOVE SPACES TO WS-VCPU-STR
                       END-ACCEPT
                       MOVE FUNCTION NUMVAL(WS-VCPU-STR) TO WS-VCPU
                       IF WS-VCPU < 1 OR WS-VCPU > 8
                           DISPLAY "Error: vCPU must be between 1 and 8"
                               UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                   WHEN WS-ARG3 = "-f" OR WS-ARG3 = "--file"
                       PERFORM PARSE-FILE-FLAG
                   WHEN WS-ARG3 = "-F" OR WS-ARG3 = "--file-path"
                       PERFORM PARSE-FILE-PATH-FLAG
                   WHEN WS-ARG3 = "-n" OR WS-ARG3 = "--network"
                       PERFORM PARSE-NETWORK-FLAG
                   WHEN OTHER
                       IF WS-ARG3(1:1) = "-"
                           STRING "Unknown option: "
                               FUNCTION TRIM(WS-ARG3)
                               DELIMITED BY SIZE INTO WS-ERROR-MSG
                           END-STRING
                           DISPLAY WS-ERROR-MSG UPON SYSERR
                           DISPLAY "Usage: un.cob session [options]"
                               UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
               END-EVALUATE
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG3
               END-ACCEPT
           END-PERFORM.

       SESSION-CREATE.
      *> Build curl command for session creation with input_files support.
      *> -f paths come from $UN_FILES (comma list); jq builds every JSON
      *> string, so file names and contents are escaped, never spliced.
           STRING "FL=$(mktemp) || exit 1; trap 'rm -f ""$FL""' EXIT; "
               "sh -c ""$UNSB_FILES"" _ ""$FL"" || exit 1; "
               "JSON=$(jq -sc --arg os ""$UN_OS"" --arg v ""$UN_VCPU"" "
               "'{shell: (if (env.UN_SHELL // """") != """" "
               "then env.UN_SHELL else ""bash"" end)} + "
               "(if $os != """" then {os: $os} else {} end) + "
               "(if (env.UN_NETWORK // """") != """" then "
               "{network_mode: env.UN_NETWORK} else {} end) + "
               "(if (env.UN_MULTIPLEXER // """") != """" then "
               "{multiplexer: env.UN_MULTIPLEXER} else {} end) + "
               "(if ($v != """" and (($v | tonumber? // 0) >= 1) "
               "and (($v | tonumber? // 0) <= 8)) then "
               "{vcpu: ($v | tonumber)} else {} end) + "
               "(if length > 0 then {input_files: .} else {} end)' "
               """$FL"") || exit 1; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/sessions:$JSON"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$JSON"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/sessions"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- && "
               "printf '\033[33m%s\033[0m\n' 'Session created (WebSocket required)'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-LIST.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/services:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/services"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq -r '.services[] | "
               '"\(.id) \(.name) \(.status)"'' '
               "2>/dev/null || echo 'No services'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-INFO.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/services/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET "
               """$UN_API/services/$UN_ID"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-LOGS.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/services/$UN_ID/logs:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET "
               """$UN_API/services/$UN_ID/logs?all=true"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq -r '.log // .logs // empty'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-TAIL.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/services/$UN_ID/logs:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET "
               """$UN_API/services/$UN_ID/logs"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq -r '.log // .logs // empty'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-SLEEP.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/services/$UN_ID/freeze:"" | sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/services/$UN_ID/freeze"" "
               ">/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Service frozen: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-WAKE.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/services/$UN_ID/unfreeze:"" | sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/services/$UN_ID/unfreeze"" "
               ">/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Service unfreezing: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-REDEPLOY.
      *> POST /services/ID/redeploy with optional bootstrap,
      *> bootstrap_content ($UN_BOOT_FILE) and input_files ($UN_FILES)
           STRING "FL=$(mktemp) || exit 1; "
               "trap 'rm -f ""$FL""' EXIT; "
               "sh -c ""$UNSB_FILES"" _ ""$FL"" || exit 1; "
               "BC=; [ -z ""$UN_BOOT_FILE"" ] || "
               "BC=$(cat -- ""$UN_BOOT_FILE"") || { echo "
               """Error: cannot read bootstrap file: "
               "$UN_BOOT_FILE"" >&2; exit 1; }; "
               "BODY=$(jq -cn --arg b ""$UN_BOOTSTRAP"" "
               "--arg bc ""$BC"" --slurpfile fl ""$FL"" "
               "'{} + (if $b != """" then {bootstrap: $b} else {} end)"
               " + (if $bc != """" then {bootstrap_content: $bc} "
               "else {} end) + (if ($fl | length) > 0 then "
               "{input_files: $fl} else {} end)') || exit 1; "
               "TS=$(date +%s); "
               "SIG=$(printf %s "
               """$TS:POST:/services/$UN_ID/redeploy:$BODY"" | "
               "sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/services/$UN_ID/redeploy"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' "
               """Service redeployed: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-DESTROY.
           STRING "HF=$(mktemp) || exit 1; trap 'rm -f ""$HF""' EXIT; TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:DELETE:/services/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X DELETE "
               """$UN_API/services/$UN_ID""); "
               "HTTP_CODE=$(echo ""$RESP"" | tail -n1); "
               "BODY=$(echo ""$RESP"" | sed '$d'); "
               "if [ ""$HTTP_CODE"" = ""428"" ]; then "
               "CHALLENGE_ID=$(echo ""$BODY"" | jq -r '.challenge_id // empty'); "
               "printf '\033[33m%s\033[0m\n' 'Confirmation required. Check your email "
               "for a one-time code.' >&2; "
               "if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin "
               "is not a terminal; re-run interactively' >&2; exit 1; fi; "
               "echo -n 'Enter OTP: ' >&2; read OTP; "
               "if [ -z ""$OTP"" ]; then "
               "printf '\033[31m%s\033[0m\n' 'Error: Operation cancelled' >&2; "
               "exit 1; fi; "
               "TS2=$(date +%s); "
               "SIG2=$(printf %s ""$TS2:DELETE:/services/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "RESP2=$(UNSB_TS=""$TS2"" UNSB_SIG=""$SIG2"" UNSB_OTP=""$OTP"" "
               "UNSB_CH=""$CHALLENGE_ID"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X DELETE "
               """$UN_API/services/$UN_ID""); "
               "HTTP_CODE2=$(echo ""$RESP2"" | tail -n1); "
               "if [ ""$HTTP_CODE2"" = ""200"" ] || "
               "[ ""$HTTP_CODE2"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Service destroyed: $UN_ID""; "
               "else echo ""$RESP2"" | sed '$d' | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE2"" ""$HF"" || exit 1; "
               "echo ""$RESP2"" | sed '$d' | jq . 2>/dev/null || "
               "echo ""$RESP2"" | sed '$d'; exit 1; fi; "
               "elif [ ""$HTTP_CODE"" = ""200"" ] || "
               "[ ""$HTTP_CODE"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Service destroyed: $UN_ID""; "
               "else printf %s ""$BODY"" | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE"" ""$HF"" || exit 1; "
               "echo ""$BODY"" | jq . 2>/dev/null || "
               "echo ""$BODY""; exit 1; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-LOCK.
           STRING "TS=$(date +%s); "
               "BODY='{}'; "
               "SIG=$(printf %s ""$TS:POST:/services/$UN_ID/lock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/services/$UN_ID/lock"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Service locked: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-UNLOCK.
           STRING "HF=$(mktemp) || exit 1; trap 'rm -f ""$HF""' EXIT; TS=$(date +%s); "
               "BODY='{}'; "
               "SIG=$(printf %s ""$TS:POST:/services/$UN_ID/unlock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X POST "
               """$UN_API/services/$UN_ID/unlock"" "
               "-H 'Content-Type: application/json' "
               "-d {}); "
               "HTTP_CODE=$(echo ""$RESP"" | tail -n1); "
               "RESP_BODY=$(echo ""$RESP"" | sed '$d'); "
               "if [ ""$HTTP_CODE"" = ""428"" ]; then "
               "CHALLENGE_ID=$(echo ""$RESP_BODY"" | jq -r '.challenge_id // empty'); "
               "printf '\033[33m%s\033[0m\n' 'Confirmation required. Check your email "
               "for a one-time code.' >&2; "
               "if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin "
               "is not a terminal; re-run interactively' >&2; exit 1; fi; "
               "echo -n 'Enter OTP: ' >&2; read OTP; "
               "if [ -z ""$OTP"" ]; then "
               "printf '\033[31m%s\033[0m\n' 'Error: Operation cancelled' >&2; "
               "exit 1; fi; "
               "TS2=$(date +%s); "
               "SIG2=$(printf %s ""$TS2:POST:/services/$UN_ID/unlock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "RESP2=$(UNSB_TS=""$TS2"" UNSB_SIG=""$SIG2"" UNSB_OTP=""$OTP"" "
               "UNSB_CH=""$CHALLENGE_ID"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X POST "
               """$UN_API/services/$UN_ID/unlock"" "
               "-H 'Content-Type: application/json' "
               "-d {}); "
               "HTTP_CODE2=$(echo ""$RESP2"" | tail -n1); "
               "if [ ""$HTTP_CODE2"" = ""200"" ] || "
               "[ ""$HTTP_CODE2"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Service unlocked: $UN_ID""; "
               "else echo ""$RESP2"" | sed '$d' | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE2"" ""$HF"" || exit 1; "
               "echo ""$RESP2"" | sed '$d' | jq . 2>/dev/null || "
               "echo ""$RESP2"" | sed '$d'; exit 1; fi; "
               "elif [ ""$HTTP_CODE"" = ""200"" ] || "
               "[ ""$HTTP_CODE"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Service unlocked: $UN_ID""; "
               "else printf %s ""$RESP_BODY"" | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE"" ""$HF"" || exit 1; "
               "echo ""$RESP_BODY"" | jq . 2>/dev/null || "
               "echo ""$RESP_BODY""; exit 1; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-DUMP-BOOTSTRAP.
      *> Check if WS-ARG3 contains --dump-file argument
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE.
           MOVE SPACES TO WS-BOOTSTRAP.
           IF WS-ARG3 = "--dump-file"
               ACCEPT WS-BOOTSTRAP FROM ARGUMENT-VALUE
           END-IF.

           STRING "echo ""Fetching bootstrap script from $UN_ID..."" >&2; "
               "DBODY='{""command"":""cat /tmp/bootstrap.sh""}'; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/services/$UN_ID/execute:$DBODY"" | sh -c ""$UNSB_HMAC""); "
               "RESP=$(printf %s ""$DBODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/services/$UN_ID/execute"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-) || exit 1; "
      *> An async run answers HTTP 202 {job_id} with no stdout: poll
      *> GET /jobs/ID (signed like every GET) with a 1,2,4,5,5.. s
      *> backoff until a terminal status, giving up loudly after 600 s
               "JID=$(printf '%s\n' ""$RESP"" | jq -r 'select((.stdout // "
               ".result.stdout) == null) | .job_id // empty'); "
               "if [ -n ""$JID"" ]; then "
               "case ""$JID"" in *[!A-Za-z0-9_-]*) JID=;; esac; "
               "if [ -z ""$JID"" ] || [ ${#JID} -gt 128 ]; then "
               "echo 'Error: server returned an invalid job id' >&2; "
               "exit 1; fi; D=1; W=0; ST=; "
               "while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); "
               "D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/jobs/$JID:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X GET ""$UN_API/jobs/$JID"") || continue; "
               "ST=$(printf '%s\n' ""$R"" | jq -r '.status // empty'); "
               "case ""$ST"" in completed|failed|timeout|cancelled) "
               "RESP=$R; break;; esac; done; "
               "case ""$ST"" in completed|failed|timeout|cancelled) ;; "
               "*) echo ""Error: job $JID not finished after ${W}s"" >&2; "
               "exit 1;; esac; fi; "
               "EC=$(printf '%s\n' ""$RESP"" | jq -r '.exit_code // "
               ".result.exit_code // 0'); "
               "case ""$EC"" in ''|*[!0-9-]*) EC=1;; esac; "
               "[ ""$EC"" -ge 0 ] && [ ""$EC"" -le 255 ] || EC=1; "
               "case ""$(printf '%s\n' ""$RESP"" | jq -r '.status // "
               ".result.status // empty')"" in failed|timeout|cancelled) "
               "[ ""$EC"" -ne 0 ] || EC=1;; esac; "
               "if [ ""$EC"" != 0 ]; then echo ""Error: Failed to fetch "
               "bootstrap (exit $EC)"" >&2; exit 1; fi; "
               "STDOUT=$(echo ""$RESP"" | jq -r '.stdout // "
               ".result.stdout // empty'); "
               "if [ -n ""$STDOUT"" ]; then "
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           IF WS-BOOTSTRAP NOT = SPACES
               STRING FUNCTION TRIM(WS-CURL-CMD)
      *> Leading space: TRIM drops our "then " trailing blank
                   " if [ -L ""$UN_BOOTSTRAP"" ]; then echo ""Error: refusing "
                   "to write through symlink: $UN_BOOTSTRAP"" >&2; exit 1; fi; "
                   "DT=$(mktemp ""$(dirname -- ""$UN_BOOTSTRAP"")/.un-bootstrap"
                   ".XXXXXX"") || exit 1; "
                   "if chmod 600 ""$DT"" && printf '%s\n' ""$STDOUT"" > ""$DT"" "
                   "&& mv -f -- ""$DT"" ""$UN_BOOTSTRAP""; then "
                   "echo ""Bootstrap saved to $UN_BOOTSTRAP""; else "
                   "rm -f -- ""$DT""; echo ""Error: could not write "
                   "$UN_BOOTSTRAP"" >&2; exit 1; fi; "
                   DELIMITED BY SIZE INTO WS-CURL-CMD
               END-STRING
           ELSE
               STRING FUNCTION TRIM(WS-CURL-CMD)
                   " echo ""$STDOUT""; "
                   DELIMITED BY SIZE INTO WS-CURL-CMD
               END-STRING
           END-IF.

           STRING FUNCTION TRIM(WS-CURL-CMD)
               "else printf '\033[31m%s\033[0m\n' 'Error: Failed to fetch "
               "bootstrap' >&2; exit 1; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-EXECUTE.
           STRING "BODY=$(jq -cn --arg c ""$UN_EXEC_CMD"" "
               "'{command: $c}') || exit 1; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/services/$UN_ID/execute:$BODY"" "
               "| sh -c ""$UNSB_HMAC""); "
               "RESP=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/services/$UN_ID/execute"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-) || exit 1; "
               "JID=$(printf '%s\n' ""$RESP"" | jq -r 'if (.stdout // "
               ".result.stdout) == null or .status == ""pending"" or "
               ".status == ""running"" or .status == ""queued"" then "
               ".job_id // empty else empty end'); "
               "if [ -n ""$JID"" ]; then "
               "case ""$JID"" in *[!A-Za-z0-9_-]*) JID=;; esac; "
               "if [ -z ""$JID"" ] || [ ${#JID} -gt 128 ]; then "
               "echo 'Error: server returned an invalid job id' >&2; "
               "exit 1; fi; D=1; W=0; ST=; "
               "while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); "
               "D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/jobs/$JID:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" "
               "_ -X GET ""$UN_API/jobs/$JID"") || continue; "
               "ST=$(printf '%s\n' ""$R"" | jq -r '.status // empty'); "
               "case ""$ST"" in completed|failed|timeout|cancelled) "
               "RESP=$R; break;; esac; done; "
               "case ""$ST"" in completed|failed|timeout|cancelled) ;; "
               "*) echo ""Error: job $JID not finished after ${W}s"" >&2; "
               "exit 1;; esac; fi; "
               "printf '%s\n' ""$RESP"" | jq -j '.stdout // .result.stdout // empty'; "
               "printf '%s\n' ""$RESP"" | jq -j '.stderr // .result.stderr // empty' >&2; "
               "EC=$(printf '%s\n' ""$RESP"" | jq -r '.exit_code // "
               ".result.exit_code // 0'); "
               "case ""$EC"" in ''|-|*[!0-9-]*) EC=1;; esac; "
               "case ""$(printf '%s\n' ""$RESP"" | jq -r '.status // "
               ".result.status // empty')"" in failed|timeout|cancelled) "
               "[ ""$EC"" -ne 0 ] 2>/dev/null || EC=1;; esac; "
               "if [ ""$EC"" -ne 0 ] 2>/dev/null; then "
               "[ ""$EC"" -gt 0 ] && [ ""$EC"" -le 255 ] || EC=1; "
               "exit ""$EC""; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-SERVICE-CREATE-ARGS.
      *> Parse remaining arguments for service creation and redeploy
      *> This is a simplified parser that looks for specific flags
           MOVE SPACES TO WS-UNFREEZE-ON-DEMAND.
           MOVE 0 TO WS-VCPU.
           MOVE SPACES TO WS-ARG3.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG3
           END-ACCEPT.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "--ports"
                   ACCEPT WS-PORTS FROM ARGUMENT-VALUE
                   MOVE "Y" TO WS-FORK-PORTS-SET
               ELSE IF WS-ARG3 = "--domains"
                   ACCEPT WS-DOMAINS FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--type"
                   ACCEPT WS-SERVICE-TYPE FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--bootstrap"
                   ACCEPT WS-BOOTSTRAP FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--bootstrap-file"
                   ACCEPT WS-BOOTSTRAP-FILE FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--unfreeze-on-demand"
                   MOVE "true" TO WS-UNFREEZE-ON-DEMAND
               ELSE IF WS-ARG3 = "-e" OR WS-ARG3 = "--env"
                   ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   IF WS-SVC-ENVS NOT = SPACES
                       STRING FUNCTION TRIM(WS-SVC-ENVS) X"0A"
                           FUNCTION TRIM(WS-ARG3)
                           DELIMITED BY SIZE INTO WS-SVC-ENVS
                       END-STRING
                   ELSE
                       MOVE WS-ARG3 TO WS-SVC-ENVS
                   END-IF
               ELSE IF WS-ARG3 = "--env-file"
                   ACCEPT WS-SVC-ENV-FILE FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "-n" OR WS-ARG3 = "--network"
                   PERFORM PARSE-NETWORK-FLAG
               ELSE IF WS-ARG3 = "-v" OR WS-ARG3 = "--vcpu"
                   MOVE SPACES TO WS-VCPU-STR
                   ACCEPT WS-VCPU-STR FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE SPACES TO WS-VCPU-STR
                   END-ACCEPT
                   EVALUATE FUNCTION TRIM(WS-VCPU-STR)
                       WHEN "1" WHEN "2" WHEN "3" WHEN "4"
                       WHEN "5" WHEN "6" WHEN "7" WHEN "8"
                           MOVE FUNCTION NUMVAL(WS-VCPU-STR)
                               TO WS-VCPU
                       WHEN OTHER
                           DISPLAY "Error: --vcpu must be 1-8"
                               UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                   END-EVALUATE
               ELSE IF WS-ARG3 = "-f" OR WS-ARG3 = "--file"
                   PERFORM PARSE-FILE-FLAG
               ELSE IF WS-ARG3 = "-F" OR WS-ARG3 = "--file-path"
                   PERFORM PARSE-FILE-PATH-FLAG
               ELSE IF WS-ARG3 = "--fork"
                   MOVE SPACES TO WS-FORK-ID
                   MOVE "N" TO WS-ARG-EOF
                   ACCEPT WS-FORK-ID FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-FORK-ID = SPACES
                       OR WS-FORK-ID(1:1) = "-"
                       DISPLAY "Error: --fork requires a service ID"
                           UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
               ELSE IF WS-ARG3 = "--no-start"
                   MOVE "Y" TO WS-FORK-NO-START
               ELSE IF WS-ARG3 = "--json"
                   MOVE "Y" TO WS-FORK-JSON
               ELSE IF WS-ARG3 = "--max-unattended"
                   DISPLAY "Error: --max-unattended applies only to "
                       "--cron-set or --cron-sync" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               ELSE IF WS-ARG3 = "--cron" OR WS-ARG3 = "--cron-set"
                   OR WS-ARG3 = "--cron-sync" OR WS-ARG3 = "--cron-clear"
                   DISPLAY "Error: only one of --fork, --cron, "
                       "--cron-set, --cron-sync, --cron-clear may "
                       "be specified" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF END-IF END-IF END-IF END-IF END-IF END-IF END-IF
               END-IF END-IF END-IF END-IF END-IF END-IF END-IF END-IF
               END-IF
      *> One END-IF per ELSE IF above, so this ACCEPT runs every pass.
      *> Past our last argument ACCEPT leaves WS-ARG3 unchanged: clear it
      *> so our loop ends instead of re-reading our last flag forever
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG3
               END-ACCEPT
           END-PERFORM.

       PARSE-SERVICE-ENV-ARGS.
      *> Parse -e/--env and --env-file for env set command
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "-e" OR WS-ARG3 = "--env"
                   ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   IF WS-SVC-ENVS NOT = SPACES
                       STRING FUNCTION TRIM(WS-SVC-ENVS) X"0A"
                           FUNCTION TRIM(WS-ARG3)
                           DELIMITED BY SIZE INTO WS-SVC-ENVS
                       END-STRING
                   ELSE
                       MOVE WS-ARG3 TO WS-SVC-ENVS
                   END-IF
               ELSE IF WS-ARG3 = "--env-file"
                   ACCEPT WS-SVC-ENV-FILE FROM ARGUMENT-VALUE
               END-IF
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
           END-PERFORM.

       SERVICE-ENV.
      *> Handle env subcommand (status/set/export/delete)
           IF WS-ENV-ACTION = "status"
               PERFORM SERVICE-ENV-STATUS
           ELSE IF WS-ENV-ACTION = "set"
               PERFORM SERVICE-ENV-SET
           ELSE IF WS-ENV-ACTION = "export"
               PERFORM SERVICE-ENV-EXPORT
           ELSE IF WS-ENV-ACTION = "delete"
               PERFORM SERVICE-ENV-DELETE
           ELSE
               DISPLAY "Error: Unknown env action: "
                   FUNCTION TRIM(WS-ENV-ACTION) UPON SYSERR
               DISPLAY "Usage: un.cob service env "
                   "<status|set|export|delete> <service_id>" UPON SYSERR
               MOVE 1 TO RETURN-CODE
           END-IF.

       SERVICE-ENV-STATUS.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/services/$UN_TARGET/env:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/services/$UN_TARGET/env"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-ENV-SET.
           STRING "ENV_CONTENT=''; "
               "ENV_LINES=""$UN_ENVS""; "
               "if [ -n ""$ENV_LINES"" ]; then "
               "ENV_CONTENT=""$ENV_LINES""; fi; "
               "ENV_FILE=""$UN_ENV_FILE""; "
               "if [ -n ""$ENV_FILE"" ] && [ -f ""$ENV_FILE"" ]; then "
               "while IFS= read -r line || [ -n ""$line"" ]; do "
               "case ""$line"" in ""#""*|"""") continue ;; esac; "
               "if [ -n ""$ENV_CONTENT"" ]; then "
               "ENV_CONTENT=""$ENV_CONTENT"
               X"0A"
               """; fi; "
               "ENV_CONTENT=""$ENV_CONTENT$line""; "
               "done < ""$ENV_FILE""; fi; "
               "if [ -z ""$ENV_CONTENT"" ]; then "
               "printf '\033[31m%s\033[0m\n' 'Error: No environment variables "
               "to set' >&2; exit 1; fi; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:PUT:/services/$UN_TARGET/env:$ENV_CONTENT"" | sh -c ""$UNSB_HMAC""); "
               "R=$(printf %s ""$ENV_CONTENT"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X PUT ""$UN_API/services/$UN_TARGET/env"" "
               "-H 'Content-Type: text/plain' "
               "--data-binary @-) || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-ENV-EXPORT.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/services/$UN_TARGET/env/export:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/services/$UN_TARGET/env/export"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq -r '.env // .content // empty'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-ENV-DELETE.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:DELETE:/services/$UN_TARGET/env:"" | sh -c ""$UNSB_HMAC""); "
               "UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X DELETE ""$UN_API/services/$UN_TARGET/env"" "
               ">/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Vault deleted for: $UN_TARGET"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-CREATE.
      *> Build service creation with HMAC auth and auto-vault. jq builds
      *> our JSON body from $UN_NAME, $UN_PORTS, ... so every value is
      *> escaped; optional fields are left out when empty.
           STRING "FL=$(mktemp) || exit 1; "
               "trap 'rm -f ""$FL""' EXIT; "
               "sh -c ""$UNSB_FILES"" _ ""$FL"" || exit 1; "
               "BC=; [ -z ""$UN_BOOT_FILE"" ] || "
               "BC=$(cat -- ""$UN_BOOT_FILE"") || { echo "
               """Error: cannot read bootstrap file: "
               "$UN_BOOT_FILE"" >&2; exit 1; }; "
               "BODY=$(jq -cn --arg n ""$UN_NAME"" "
               "--arg p ""$UN_PORTS"" --arg d ""$UN_DOMAINS"" "
               "--arg t ""$UN_SVC_TYPE"" --arg b ""$UN_BOOTSTRAP"" "
               "--arg bc ""$BC"" --arg u ""$UN_UOD"" "
               "--arg os ""$UN_OS"" --arg v ""$UN_VCPU"" "
               "--slurpfile fl ""$FL"" '{name: $n} "
               "+ (if $p != """" then {ports: ($p | split("","") | "
               "map(gsub(""^[[:space:]]+|[[:space:]]+$""; """")) | "
               "map(select(. != """")) | "
               "if length == 0 then error(""invalid ports"") else . "
               "end | map(if test(""^[0-9]+$"") then tonumber else "
               "error(""invalid port: "" + .) end | if . >= 1 and "
               ". <= 65535 then . else error(""port out of range"") "
               "end))} else {} end) "
               "+ (if $d != """" then "
               "{custom_domains: ($d | split("",""))} "
               "else {} end) "
               "+ (if $t != """" then {service_type: $t} else {} end) "
               "+ (if $b != """" then {bootstrap: $b} else {} end) "
               "+ (if $bc != """" then "
               "{bootstrap_content: $bc} else {} end) "
               "+ (if $u != """" then {unfreeze_on_demand: ($u | "
               "ascii_downcase | test(""^(true|1|yes|on)$""))} "
               "else {} end) "
               "+ (if $os != """" then {os: $os} else {} end) "
               "+ (if ($v != """" and (($v | tonumber? // 0) >= 1) "
               "and (($v | tonumber? // 0) <= 8)) then "
               "{vcpu: ($v | tonumber)} else {} end) "
               "+ (if (env.UN_NETWORK // """") != """" then "
               "{network_mode: env.UN_NETWORK} else {} end) "
               "+ (if ($fl | length) > 0 then "
               "{input_files: $fl} else {} end)') "
               "|| exit 1; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/services:$BODY"" | "
               "sh -c ""$UNSB_HMAC""); "
               "RESP=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/services"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-) || exit 1; "
               "SVC_ID=$(echo ""$RESP"" | "
               "jq -r '.service_id // .id // empty'); "
               "case ""$SVC_ID"" in *[!A-Za-z0-9._-]*|*..*) echo "
               """Error: server returned an invalid service id"" >&2; "
               "exit 1;; esac; "
               "if [ -n ""$SVC_ID"" ]; then "
               "printf '\033[32m%s\033[0m\n' ''""$SVC_ID""' created'; "
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

      *> Add auto-vault logic
           STRING FUNCTION TRIM(WS-CURL-CMD)
               "ENV_CONTENT=''; "
               "ENV_LINES=""$UN_ENVS""; "
               "if [ -n ""$ENV_LINES"" ]; then ENV_CONTENT=""$ENV_LINES""; fi; "
               "ENV_FILE=""$UN_ENV_FILE""; "
               "if [ -n ""$ENV_FILE"" ] && [ -f ""$ENV_FILE"" ]; then "
               "while IFS= read -r line || [ -n ""$line"" ]; do "
               "case ""$line"" in ""#""*|"""") continue ;; esac; "
               "if [ -n ""$ENV_CONTENT"" ]; then "
               "ENV_CONTENT=""$ENV_CONTENT" X"0A" """; fi; "
               "ENV_CONTENT=""$ENV_CONTENT$line""; "
               "done < ""$ENV_FILE""; fi; "
               "if [ -n ""$ENV_CONTENT"" ]; then "
               "TS2=$(date +%s); "
               "SIG2=$(printf %s ""$TS2:PUT:/services/$SVC_ID/env:$ENV_CONTENT"" | "
               "sh -c ""$UNSB_HMAC""); "
               "printf %s ""$ENV_CONTENT"" | UNSB_TS=""$TS2"" UNSB_SIG=""$SIG2"" "
               "sh -c ""$UNSB_REQ"" _ -X PUT ""$UN_API/services/$SVC_ID/env"" "
               "-H 'Content-Type: text/plain' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' 'Vault configured'; fi; "
               "else echo ""$RESP"" | jq .; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       HANDLE-KEY.
      *> Get credentials
           PERFORM GET-CREDENTIALS.
           IF WS-API-KEY = SPACES
               MOVE WS-PUBLIC-KEY TO WS-API-KEY
           END-IF.

      *> Parse key arguments: --buy-credit, --rotate, --otp CODE
           MOVE SPACES TO WS-BUY-CREDIT-FLAG.
           MOVE SPACES TO WS-ROTATE-FLAG.
           MOVE SPACES TO WS-OTP.
           MOVE "x" TO WS-ARG2.
           PERFORM UNTIL WS-ARG2 = SPACES
               MOVE SPACES TO WS-ARG2
               ACCEPT WS-ARG2 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG2
               END-ACCEPT
               EVALUATE WS-ARG2
                   WHEN "--buy-credit" MOVE "true" TO WS-BUY-CREDIT-FLAG
                   WHEN "--rotate" MOVE "true" TO WS-ROTATE-FLAG
                   WHEN "--otp"
                       ACCEPT WS-OTP FROM ARGUMENT-VALUE
                           ON EXCEPTION MOVE SPACES TO WS-OTP
                       END-ACCEPT
               END-EVALUATE
           END-PERFORM.

           IF WS-ROTATE-FLAG = "true"
               PERFORM ROTATE-KEY
           ELSE
      *> Validate key
               PERFORM VALIDATE-KEY
           END-IF.

       ROTATE-KEY.
      *> un key --rotate [--otp CODE]: rotate this key's secret (CLI_SPEC.md).
      *> Keys, OTP and the accounts.csv path reach the script through the
      *> environment only; the script text itself is static, so nothing
      *> secret ever appears on a process command line.
           DISPLAY "UN_PK" UPON ENVIRONMENT-NAME.
           DISPLAY WS-PUBLIC-KEY UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_SK" UPON ENVIRONMENT-NAME.
           DISPLAY WS-SECRET-KEY UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_CSV" UPON ENVIRONMENT-NAME.
           DISPLAY WS-CRED-SRC UPON ENVIRONMENT-VALUE.
           IF WS-OTP NOT = SPACES
               DISPLAY "UN_OTP" UPON ENVIRONMENT-NAME
               DISPLAY WS-OTP UPON ENVIRONMENT-VALUE
           END-IF.
           MOVE SPACES TO WS-SECRET-KEY.
           STRING
               "exec bash -c 'A=${UNSANDBOX_API_URL:-https://api.unsandbox.c"
               "om}; while [ ""${A%/}"" != ""$A"" ]; do A=${A%/}; done"
               X"0A"
               "[ -n ""${HOME:-}"" ] || { echo ""Error: HOME is not set; c"
               "annot locate ~/.unsandbox"" >&2; exit 1; }"
               X"0A"
               "P=/keys/self/rotate-secret; D=""$HOME/.unsandbox"""
               X"0A"
               "if command -v sha256sum >/dev/null 2>&1; then S=sha256sum; e"
               "lse S=""shasum -a 256""; fi"
               X"0A"
               "CF=""$D/rotate-$(printf %s ""$UN_PK"" | $S | cut -c1-16).challe"
               "nge"""
               X"0A"
               "RB=$(mktemp) && HF=$(mktemp) || exit 1; trap '\''rm -f ""$RB"" "
               """$HF""'\'' EXIT"
               X"0A"
               "hmac() { local k=$1 i c ip= op= ih= x"
               X"0A"
               "  for ((i=0;i<64;i++)); do if ((i<${#k})); then printf -v c "
               "%d ""'\''${k:i:1}""; else c=0; fi"
               X"0A"
               "    printf -v ip '\''%s\\x%02x'\'' ""$ip"" $((c^54)); printf -"
               "v op '\''%s\\x%02x'\'' ""$op"" $((c^92)); done"
               X"0A"
               "  ih=$( { printf ""$ip""; printf %s ""$2""; } | $S | cut -c1-64)"
               X"0A"
               "  for ((i=0;i<64;i+=2)); do x=""$x\\x${ih:i:2}""; done"
               X"0A"
               "  { printf ""$op""; printf ""$x""; } | $S | cut -c1-64; }"
               X"0A"
      *> url = value: control chars stripped, \ and " escaped (curl -K syntax)
               "ce() { local v=$1; v=${v//[[:cntrl:]]/}; v=${v//\\/\\\\}; "
               "v=${v//\""/\\\""}; printf %s ""$v""; }"
               X"0A"
               "post() { local ts sig; ts=$(date +%s); sig=$(hmac ""$UN_SK"" """
               "$ts:POST:$P:{}"")"
               X"0A"
               "  { printf '\''url = ""%s""\nrequest = ""POST""\n'\'' ""$(ce ""$A$P"")"""
               X"0A"
               "    printf '\''header = ""Content-Type: application/json""\n'\''"
               X"0A"
      *> Auth + sudo headers via UNSB_HDR: CR/LF stripped, \ and " escaped
               "    UNSB_TS=""$ts"" UNSB_SIG=""$sig"" UNSB_OTP=""$1"" UNSB_CH=""$2"" sh -c ""$UNSB_HDR"""
               X"0A"
               "    printf '\''data = ""{}""\n'\''; } | curl -s --connect-timeout 30 "
               "--max-time 120 -K - -D ""$HF"" -o ""$RB"" "
               "-w '\''%{http_code}'\''; }"
               X"0A"
               "if [ -n ""${UN_OTP:-}"" ]; then"
               X"0A"
               "  [ ! -L ""$CF"" ] && CH=$(cat ""$CF"" 2>/dev/null) || { echo "
               """Error: no rotation in progress; run: un key --rotate"" >&2; "
               "exit 2; }"
               X"0A"
               "  CODE=$(post ""$UN_OTP"" ""$CH"")"
               X"0A"
      *> Drop the challenge only once spent (2xx) or gone (404/410); keep
      *> it on 400/401/403/429/5xx/000 so a mistyped code can be retried.
               "  case ""$CODE"" in 2??|404|410) rm -f ""$CF"";; esac"
               X"0A"
               "else"
               X"0A"
               "  CODE=$(post)"
               X"0A"
               "  if [ ""$CODE"" = 428 ]; then CH=$(jq -r '\''.challenge_id //"
               " empty'\'' ""$RB"")"
               X"0A"
               "    if [ -t 0 ]; then echo ""One-time code emailed to the key"
               " owner."" >&2; printf '\''Code: '\'' >&2; read -r OTP"
               X"0A"
               "      [ -n ""$OTP"" ] || { echo ""Error: cancelled"" >&2; exit 1"
               "; }; CODE=$(post ""$OTP"" ""$CH"")"
               X"0A"
      *> Save our challenge atomically: refuse a symlinked target, write a
      *> private 0600 temp file in our 0700 dir, then rename it into place.
               "    else mkdir -p ""$D"" && chmod 700 ""$D"" && [ ! -L ""$CF"" ] &&"
               " CT=$(mktemp ""$D/.challenge.XXXXXX"") && chmod 600 ""$CT"" && "
               "printf %s ""$CH"" > ""$CT"" && mv -f ""$CT"" ""$CF"" || { rm -f "
               """${CT:-}""; echo ""Error: could not save rotation challenge"" "
               ">&2; exit 1; }"
               X"0A"
               "      echo ""One-time code emailed to the key owner. Finish w"
               "ith: un key --rotate --otp CODE""; exit 0; fi; fi"
               X"0A"
               "fi"
               X"0A"
               "if [ ""$CODE"" != 200 ]; then"
               X"0A"
               "  sh -c ""$UNSB_PAYERR"" _ ""$CODE"" ""$HF"" < ""$RB"" || exit 4"
               X"0A"
               "  if [ ""$CODE"" = 403 ] && [ ""$(jq -r '\''.error // empty'\''"
               " ""$RB"" 2>/dev/null)"" = email_required ]; then"
               X"0A"
               "    echo ""Error: this key has no email; add one or use POST "
               "/keys/recover"" >&2; exit 3; fi"
               X"0A"
               "  [ ""$CODE"" = 401 ] && { echo ""Error: authentication failed"""
               " >&2; exit 3; }"
               X"0A"
               "  M=$(jq -r '\''.message // .error // empty'\'' ""$RB"" 2>/dev"
               "/null); echo ""Error: ${M:-HTTP $CODE}"" >&2; exit 4; fi"
               X"0A"
               "NS=$(jq -r '\''.secret // empty'\'' ""$RB""); [ -n ""$NS"" ] || "
               "{ echo ""Error: API returned no secret"" >&2; exit 4; }"
               X"0A"
               "if [ -n ""${UN_CSV:-}"" ] && [ -f ""$UN_CSV"" ] && T=$(mktemp ""$"
               "(dirname ""$UN_CSV"")/.accounts.csv.XXXXXX""); then"
               X"0A"
               "  chmod 600 ""$T""; NS=""$NS"" awk -F, -v OFS=, -v pk=""$UN_PK"" '"
               "\''BEGIN{d=0} { t=$1; gsub(/^[ \t]+|[ \t\r]+$/,"""",t)"
               X"0A"
               "    if (!d && $0 !~ /^[ \t]*(#|$)/ && NF>=2 && t==pk) { $2=E"
               "NVIRON[""NS""]; d=1 } print } END{exit d?0:1}'\'' ""$UN_CSV"" > "
               """$T"" \"
               X"0A"
               "    && mv -f ""$T"" ""$UN_CSV"" && { echo ""Secret rotated. Updat"
               "ed $UN_CSV (public key $UN_PK).""; exit 0; }; rm -f ""$T""; fi"
               X"0A"
               "echo ""New secret (shown once, store it now): $NS"""
               X"0A"
               "echo ""Warning: UNSANDBOX_SECRET_KEY / -k still hold the old,"
               " now invalid, secret.""'"
               DELIMITED BY SIZE INTO WS-ROT-CMD
           END-STRING.
           CALL "SYSTEM" USING WS-ROT-CMD
               RETURNING WS-EXIT-CODE.
      *> SYSTEM hands back the raw wait status (exit code * 256)
           IF WS-EXIT-CODE > 255
               DIVIDE WS-EXIT-CODE BY 256 GIVING WS-EXIT-CODE
           END-IF.
           MOVE WS-EXIT-CODE TO RETURN-CODE.

       VALIDATE-KEY.
      *> Signed POST $UN_API/keys/validate, empty body (UNSB_SK/UNSB_HMAC
      *> come from GET-CREDENTIALS through the environment). Display per
      *> CLI_SPEC.md "un key output": the API returns no public key, so
      *> we print ours; expiry derives from valid_through (ms).
      *> --buy-credit: open our portal's buy credit page
      *> (ticket #155); portal base honors UNSANDBOX_PORTAL_URL.
           IF WS-BUY-CREDIT-FLAG = "true"
               MOVE SPACES TO WS-ROT-CMD
      *> Percent-encode our public key (every byte outside A-Za-z0-9._~-),
      *> then refuse any URL that is not http(s)://host with only printable
      *> ASCII and none of ' " \ ` $ (no spaces or control characters).
               STRING "PK=$(printf %s ""$UN_PK"" | od -An -v -tu1 | awk '{f"
               "or(i=1;i<=NF;i++){c=$i+0; if((c>=48&&c<=57)||(c>=65&&c<=90)"
               "||(c>=97&&c<=122)||c==45||c==46||c==95||c==126) printf ""%c"
               """,c; else printf ""%%%02X"",c}}') || exit 1"
               X"0A"
               "PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while"
               " [ ""${PB%/}"" != ""$PB"" ]; do PB=${PB%/}; done"
               X"0A"
               "U=""$PB/buy-credit?key=$PK""; H=${U#*://}"
               X"0A"
               "case ""$U"" in http://*|https://*) ;; *) H=;; esac"
               X"0A"
               "case ""$H"" in ''|-*|/*|'?'*|'#'*) U=;; esac"
               X"0A"
               "[ ""$(printf %s ""$U"" | LC_ALL=C tr -d '\041\043\045-\046\050"
               "-\133\135-\137\141-\176' | wc -c | tr -d ' ')"" = 0 ] || U="
               X"0A"
               "[ -n ""$U"" ] || { echo 'Error: refusing to open unsafe buy cr"
               "edit URL (check UNSANDBOX_PORTAL_URL)' >&2; exit 1; }"
               X"0A"
               "echo 'Opening buy credit page in browser...'; echo ""If brow"
               "ser doesn't open, visit: $U"""
               X"0A"
               "(xdg-open ""$U"" || open ""$U"") >/dev/null 2>&1; exit 0"
               X"0A"
                   DELIMITED BY SIZE INTO WS-ROT-CMD
               END-STRING
               CALL "SYSTEM" USING WS-ROT-CMD
                   RETURNING WS-EXIT-CODE
               IF WS-EXIT-CODE > 255
                   DIVIDE WS-EXIT-CODE BY 256 GIVING WS-EXIT-CODE
               END-IF
               MOVE WS-EXIT-CODE TO RETURN-CODE
               EXIT PARAGRAPH
           END-IF.
           MOVE SPACES TO WS-ROT-CMD.
           STRING "PK=""$UN_PK"""
               X"0A"
               "PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while"
               " [ ""${PB%/}"" != ""$PB"" ]; do PB=${PB%/}; done"
               X"0A"
               "TS=$(date +%s); SIG=$(printf %s ""$TS:POST:/keys/validate"
               ":"" | sh -c ""$UNSB_HMAC"")"
               X"0A"
               "HF=$(mktemp) || exit 1; trap 'rm -f ""$HF""' EXIT"
               X"0A"
               "raw=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X POST ""$UN_API/keys/"
               "validate"") || { echo 'Error: request"
               " to /keys/validate failed' >&2; exit 1; }"
               X"0A"
               "code=$(printf '%s\n' ""$raw"" | tail -n 1); resp=$(printf "
               "'%s\n' ""$raw"" | sed '$d')"
               X"0A"
               "case ""$code"" in 200) st=$(printf '%s' ""$resp"" | jq -r '."
               "status // (if .valid then ""active"" else ""invalid"" end)')"
               "; reason=""status $st"";; 401) reason=$(printf '%s' ""$resp"
               """ | jq -r '.error // ""unauthorized""'); case ""$reason"" in"
               " :expired|expired) st=expired;; :suspended|suspended) st"
               "=suspended;; *) st=invalid;; esac;; *) printf '%s' ""$res"
               "p"" | sh -c ""$UNSB_PAYERR"" _ ""$code"" ""$HF"" || exit 4; echo """
               "Error: HTTP $code"" >&2; exit 4;; esac"
               X"0A"
               "case ""$st"" in active) ;; expired) printf '\033[31mExpire"
               "d\033[0m\nPublic Key: %s\n\033[33mTo buy credit: Visit "
               "%s/buy-credit?key=%s\033[0m\n' ""$PK"" ""$PB"" ""$PK""; e"
               "xit 3;; su"
               "spended) printf '\033[31mSuspended\033[0m\nPublic Key: %"
               "s\n' ""$PK""; exit 3;; *) printf '\033[31mInvalid\033[0m\n"
               "Public Key: %s\nReason: %s\n' ""$PK"" ""$reason""; exit 3;; "
               "esac"
               X"0A"
               "billing=$(printf '%s' ""$resp"" | jq -r 'if (.billing|type)"
               "==""string"" and .billing!="""" then .billing elif (.tier|t"
               "ype)==""number"" then (if .tier==-1 then ""free"" elif .ti"
               "er==0 then ""demo"" else ""credit"" end) else ""N/A"" end')"
               X"0A"
               "conc=$(printf '%s' ""$resp"" | jq -r '.concurrency // ""N/A"
               """'); credit=$(printf '%s' ""$resp"" | jq -r '.credit_bala"
               "nce_usd // empty')"
               X"0A"
               "st"
               "atus=$(printf '%s' ""$resp"" | jq -r '.status // ""N/A""'); "
               "vt=$(printf '%s' ""$resp"" | jq -r '.valid_through // empt"
               "y | floor'); exp=N/A; rem=N/A"
               X"0A"
               "if [ -n ""$vt"" ]; then s=$((vt / 1000)); exp=$(date -u -d"
               " ""@$s"" +%Y-%m-%dT%H:%M:%SZ 2>/dev/null || date -u -r ""$s"
               """ +%Y-%m-%dT%H:%M:%SZ); l=$((s - $(date +%s))); if [ ""$l"
               """ -le 0 ]; then rem=expired; else rem=""$((l / 86400))d $"
               "((l % 86400 / 3600))h $((l % 3600 / 60))m""; fi; fi"
               X"0A"
               "printf '\033[32mValid\033[0m\nPublic Key: %s\nBilling: %s"
               "\nConcurrency: %s\n' ""$PK"" ""$billing"" ""$conc"""
               X"0A"
               "if [ ""$billing"" = credit ] && [ -n ""$credit"" ]; then pr"
               "intf 'Credit: $%s\n' ""$credit""; fi"
               X"0A"
               "printf 'Status: %s\nExpires: %s\nTime Remaining: %s\n' ""$"
               "status"" ""$exp"" ""$rem"""
               X"0A"
               DELIMITED BY SIZE INTO WS-ROT-CMD
           END-STRING.
           CALL "SYSTEM" USING WS-ROT-CMD
               RETURNING WS-EXIT-CODE.
      *> SYSTEM hands back the raw wait status (exit code * 256)
           IF WS-EXIT-CODE > 255
               DIVIDE WS-EXIT-CODE BY 256 GIVING WS-EXIT-CODE
           END-IF.
           MOVE WS-EXIT-CODE TO RETURN-CODE.

       PARSE-SERVICE-RESIZE-ARGS.
      *> Parse -v argument for vcpu
           MOVE 0 TO WS-VCPU.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "-v" OR WS-ARG3 = "--vcpu"
                   ACCEPT WS-VCPU-STR FROM ARGUMENT-VALUE
                   MOVE FUNCTION NUMVAL(WS-VCPU-STR) TO WS-VCPU
               END-IF
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
           END-PERFORM.

       SERVICE-RESIZE.
      *> Validate vcpu
           IF WS-VCPU < 1 OR WS-VCPU > 8
               DISPLAY "Error: --resize requires -v/--vcpu N (1-8)"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

      *> Calculate RAM
           COMPUTE WS-RAM = WS-VCPU * 2.

      *> Build and execute resize request with HMAC auth
           STRING "TS=$(date +%s); "
               "V=$(jq -n --arg v ""$UN_VCPU"" '$v | tonumber') || exit 1; "
               "BODY=""{\""vcpu\"":$V}""; "
               "SIG=$(printf %s ""$TS:PATCH:/services/$UN_ID:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X PATCH ""$UN_API/services/$UN_ID"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Service resized to $V vCPU, "
               "$((V * 2)) GB RAM"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-SERVICE-UOD-ARGS.
      *> Parse --enabled true|false or positional true|false for UOD
           MOVE SPACES TO WS-UOD-ENABLED.
           MOVE SPACES TO WS-ARG3.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG3
           END-ACCEPT.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "--enabled"
                   MOVE SPACES TO WS-ARG4
                   ACCEPT WS-ARG4 FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE SPACES TO WS-ARG4
                   END-ACCEPT
                   IF WS-ARG4(9:) NOT = SPACES
                       MOVE "invalid" TO WS-UOD-ENABLED
                   ELSE
                       MOVE WS-ARG4(1:8) TO WS-UOD-ENABLED
                   END-IF
               ELSE IF WS-ARG3(1:1) NOT = "-"
                   AND WS-UOD-ENABLED = SPACES
                   IF WS-ARG3(9:) NOT = SPACES
                       MOVE "invalid" TO WS-UOD-ENABLED
                   ELSE
                       MOVE WS-ARG3(1:8) TO WS-UOD-ENABLED
                   END-IF
               END-IF END-IF
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG3
               END-ACCEPT
           END-PERFORM.

       SERVICE-SET-UNFREEZE-ON-DEMAND.
      *> Validate enabled value (accept true/false/1/0, reject others)
           MOVE FUNCTION LOWER-CASE(FUNCTION TRIM(WS-UOD-ENABLED))
               TO WS-UOD-ENABLED.
           IF WS-UOD-ENABLED = "1"
               MOVE "true" TO WS-UOD-ENABLED
           ELSE IF WS-UOD-ENABLED = "0"
               MOVE "false" TO WS-UOD-ENABLED
           END-IF END-IF.
           IF WS-UOD-ENABLED NOT = "true"
               AND WS-UOD-ENABLED NOT = "false"
               DISPLAY "Error: --set-unfreeze-on-demand requires "
                   "true|false (or --enabled true|false)" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

      *> Build and execute set unfreeze_on_demand request with HMAC auth
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --argjson u ""$UN_UOD_ENABLED"" "
               "'{unfreeze_on_demand: $u}') || exit 1; "
               "SIG=$(printf %s ""$TS:PATCH:/services/$UN_ID:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X PATCH ""$UN_API/services/$UN_ID"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' "
               """Service unfreeze_on_demand set to $UN_UOD_ENABLED"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SERVICE-SET-SHOW-FREEZE-PAGE.
      *> Build and execute set show_freeze_page request with HMAC auth
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --argjson s ""$UN_UOD_ENABLED"" "
               "'{show_freeze_page: $s}') || exit 1; "
               "SIG=$(printf %s ""$TS:PATCH:/services/$UN_ID:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X PATCH ""$UN_API/services/$UN_ID"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' "
               """Service show_freeze_page set to $UN_UOD_ENABLED"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-SERVICE-DOMAINS-ARGS.
           MOVE "N" TO WS-ARG-EOF.
           MOVE SPACES TO WS-ARG3.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
           END-ACCEPT.
           PERFORM UNTIL WS-ARG-EOF = "Y"
               IF WS-ARG3 = "--domains"
                   MOVE "N" TO WS-ARG-EOF
                   MOVE SPACES TO WS-ARG4
                   ACCEPT WS-ARG4 FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y"
                       DISPLAY "Error: --domains requires a value"
                           UPON SYSERR
                       MOVE 1 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE WS-ARG4 TO WS-DOMAINS
                   MOVE "Y" TO WS-DOMAINS-SET
               ELSE IF WS-ARG3 = "--add-domain"
                   OR WS-ARG3 = "--remove-domain"
                   OR WS-ARG3 = "--set-domains"
                   MOVE WS-ARG3 TO WS-DOMAINS-MODE
                   MOVE "N" TO WS-ARG-EOF
                   MOVE SPACES TO WS-ID
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-ID = SPACES
                       OR WS-ID(1:1) = "-"
                       DISPLAY "Error: " FUNCTION TRIM(WS-DOMAINS-MODE)
                           " requires service ID" UPON SYSERR
                       MOVE 1 TO RETURN-CODE
                       STOP RUN
                   END-IF
               END-IF END-IF
               MOVE "N" TO WS-ARG-EOF
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
               END-ACCEPT
           END-PERFORM.

       SERVICE-DOMAINS-UPDATE.
           IF WS-DOMAINS-SET NOT = "Y"
               DISPLAY "Error: --domains required with "
                   FUNCTION TRIM(WS-DOMAINS-MODE) UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           IF WS-DOMAINS-MODE = "--add-domain"
               MOVE "add" TO WS-DOMAINS-KEY
           ELSE IF WS-DOMAINS-MODE = "--remove-domain"
               MOVE "remove" TO WS-DOMAINS-KEY
           ELSE
               MOVE "custom_domains" TO WS-DOMAINS-KEY
           END-IF END-IF.
           DISPLAY "UN_DOMAINS_KEY" UPON ENVIRONMENT-NAME.
           DISPLAY FUNCTION TRIM(WS-DOMAINS-KEY) UPON ENVIRONMENT-VALUE.
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --arg k ""$UN_DOMAINS_KEY"" "
               "--arg d ""$UN_DOMAINS"" "
               "'($d | split("","") | "
               "map(gsub(""^[[:space:]]+|[[:space:]]+$""; """")) | "
               "map(select(length > 0))) as $arr | "
               "if ($k == ""add"" or $k == ""remove"") "
               "and ($arr | length) == 0 then error(""empty"") "
               "else {($k): $arr} end' 2>/dev/null) || "
               "{ printf '\033[31mError: --domains must contain at "
               "least one domain\033[0m\n' >&2; exit 1; }; "
               "SIG=$(printf %s ""$TS:PUT:/services/$UN_ID/domains:$BODY"" "
               "| sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X PUT "
               """$UN_API/services/$UN_ID/domains"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.
           PERFORM RUN-SYSTEM-CMD.

       PARSE-SERVICE-FORK-ARGS.
           MOVE "N" TO WS-ARG-EOF.
           MOVE SPACES TO WS-ARG3.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
           END-ACCEPT.
           PERFORM UNTIL WS-ARG-EOF = "Y"
               IF WS-ARG3 = "--name"
                   MOVE "N" TO WS-ARG-EOF
                   MOVE SPACES TO WS-NAME
                   ACCEPT WS-NAME FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y"
                       DISPLAY "Error: --name requires a value"
                           UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
               ELSE IF WS-ARG3 = "--ports"
                   MOVE "N" TO WS-ARG-EOF
                   MOVE SPACES TO WS-PORTS
                   ACCEPT WS-PORTS FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y"
                       DISPLAY "Error: --ports requires a value"
                           UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   MOVE "Y" TO WS-FORK-PORTS-SET
               ELSE IF WS-ARG3 = "-v" OR WS-ARG3 = "--vcpu"
                   MOVE SPACES TO WS-VCPU-STR
                   ACCEPT WS-VCPU-STR FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE SPACES TO WS-VCPU-STR
                   END-ACCEPT
                   EVALUATE FUNCTION TRIM(WS-VCPU-STR)
                       WHEN "1" WHEN "2" WHEN "3" WHEN "4"
                       WHEN "5" WHEN "6" WHEN "7" WHEN "8"
                           MOVE FUNCTION NUMVAL(WS-VCPU-STR)
                               TO WS-VCPU
                       WHEN OTHER
                           DISPLAY "Error: --vcpu must be 1-8"
                               UPON SYSERR
                           MOVE 2 TO RETURN-CODE
                           STOP RUN
                   END-EVALUATE
               ELSE IF WS-ARG3 = "-n" OR WS-ARG3 = "--network"
                   PERFORM PARSE-NETWORK-FLAG
               ELSE IF WS-ARG3 = "--no-start"
                   MOVE "Y" TO WS-FORK-NO-START
               ELSE IF WS-ARG3 = "--json"
                   MOVE "Y" TO WS-FORK-JSON
               ELSE IF WS-ARG3 = "--max-unattended"
                   DISPLAY "Error: --max-unattended applies only to "
                       "--cron-set or --cron-sync" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               ELSE IF WS-ARG3 = "--fork" OR WS-ARG3 = "--cron"
                   OR WS-ARG3 = "--cron-set" OR WS-ARG3 = "--cron-sync"
                   OR WS-ARG3 = "--cron-clear"
                   DISPLAY "Error: only one of --fork, --cron, "
                       "--cron-set, --cron-sync, --cron-clear may "
                       "be specified" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF END-IF END-IF END-IF END-IF END-IF END-IF END-IF
               MOVE "N" TO WS-ARG-EOF
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
               END-ACCEPT
           END-PERFORM.

       SERVICE-FORK.
           DISPLAY "UN_FORK_PORTS_SET" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FORK-PORTS-SET UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_FORK_NO_START" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FORK-NO-START UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_FORK_JSON" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FORK-JSON UPON ENVIRONMENT-VALUE.
           STRING "ID=$(printf %s ""$UN_ID"" | sed 's/ *$//'); "
               "N=$(printf %s ""$UN_NAME"" | sed 's/ *$//'); "
               "P=$(printf %s ""$UN_PORTS"" | sed 's/ *$//'); "
               "NET=$(printf %s ""$UN_NETWORK"" | sed 's/ *$//'); "
               "V=$(printf %s ""$UN_VCPU"" | sed 's/^0*//'); "
               "[ -z ""$V"" ] && V=0; "
               "BODY='{}'; "
               "if [ -n ""$N"" ]; then "
               "BODY=$(jq -cn --argjson b ""$BODY"" --arg n ""$N"" "
               "'$b + {name: $n}'); fi; "
               "if [ ""$UN_FORK_PORTS_SET"" = ""Y"" ] "
               "|| [ -n ""$P"" ]; then "
               "PJ=$(jq -cn --arg p ""$P"" "
               "'($p | split("","")) as $parts | "
               "if ($parts | length) == 0 then error(""bad"") else "
               "[$parts[] | "
               "gsub(""^[[:space:]]+|[[:space:]]+$""; """") | "
               "if test(""^[0-9]+$"") then tonumber | "
               "if . >= 1 and . <= 65535 then . else error(""bad"") end "
               "else error(""bad"") end] end' 2>/dev/null) || "
               "{ printf 'Error: invalid ports list\n' >&2; exit 2; }; "
               "BODY=$(jq -cn --argjson b ""$BODY"" --argjson p ""$PJ"" "
               "'$b + {ports: $p}'); fi; "
               "if [ ""$V"" -ge 1 ] && [ ""$V"" -le 8 ]; then "
               "BODY=$(jq -cn --argjson b ""$BODY"" --argjson v ""$V"" "
               "'$b + {vcpu: $v}'); fi; "
               "if [ -n ""$NET"" ]; then "
               "case ""$NET"" in zerotrust|semitrusted) "
               "BODY=$(jq -cn --argjson b ""$BODY"" --arg net ""$NET"" "
               "'$b + {network_mode: $net}');; "
               "*) printf 'Error: network must be zerotrust or "
               "semitrusted\n' >&2; exit 2;; esac; fi; "
               "if [ ""$UN_FORK_NO_START"" = ""Y"" ]; then "
               "BODY=$(jq -cn --argjson b ""$BODY"" "
               "'$b + {start: false}'); fi; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/services/$ID/fork:$BODY"" "
               "| sh -c ""$UNSB_HMAC""); "
               "RESP=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" "
               "UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/services/$ID/fork"" "
               "-H 'Content-Type: application/json' --data-binary @-) "
               "|| exit 1; "
               "if [ ""$UN_FORK_JSON"" = ""Y"" ]; then "
               "printf '%s\n' ""$RESP""; "
               "else printf 'Service forked\n'; "
               "printf %s ""$RESP"" | jq -r --arg src ""$ID"" "
               "'(.service // .) as $s | ["
               "(if ($s.id // $s.service_id // """") != """" then "
               """Service ID: \($s.id // $s.service_id)"" else empty end),"
               "(if ($s.name // """") != """" then ""Name: \($s.name)"" "
               "else empty end),"
               """Forked from: \($s.forked_from // .forked_from // $src)"","
               "(if ($s.state // $s.status // """") != """" then "
               """State: \($s.state // $s.status)"" else empty end),"
               "(if ($s.url // """") != """" then ""URL: \($s.url)"" "
               "else empty end),"
               "(if ($s.fork_ms // .fork_ms) != null then "
               """Fork time: \($s.fork_ms // .fork_ms) ms"" else empty end)"
               "] | .[]'; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.
           PERFORM RUN-SYSTEM-CMD.

       VALIDATE-MAX-UNATTENDED.
           MOVE "N" TO WS-MU-BAD.
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-MAX-UNATT))
               TO WS-MU-LEN.
           IF WS-MU-LEN < 1 OR WS-MU-LEN > 3
               MOVE "Y" TO WS-MU-BAD
           ELSE
               PERFORM VARYING WS-MU-POS FROM 1 BY 1
                   UNTIL WS-MU-POS > WS-MU-LEN OR WS-MU-BAD = "Y"
                   MOVE FUNCTION TRIM(WS-MAX-UNATT)(WS-MU-POS:1)
                       TO WS-MU-CH
                   IF WS-MU-CH < "0" OR WS-MU-CH > "9"
                       MOVE "Y" TO WS-MU-BAD
                   END-IF
               END-PERFORM
           END-IF.
           IF WS-MU-BAD = "N"
               MOVE FUNCTION NUMVAL(FUNCTION TRIM(WS-MAX-UNATT))
                   TO WS-MU-NUM
               IF WS-MU-NUM < 1 OR WS-MU-NUM > 100
                   MOVE "Y" TO WS-MU-BAD
               END-IF
           END-IF.
           IF WS-MU-BAD = "Y"
               DISPLAY "Error: --max-unattended requires an integer "
                   "1-100, got: " FUNCTION TRIM(WS-MAX-UNATT)
                   UPON SYSERR
               MOVE 2 TO RETURN-CODE
               STOP RUN
           END-IF.

       PARSE-SERVICE-CRON-ARGS.
           MOVE "N" TO WS-ARG-EOF.
           MOVE SPACES TO WS-ARG3.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
           END-ACCEPT.
           PERFORM UNTIL WS-ARG-EOF = "Y"
               IF WS-ARG3 = "--json"
                   MOVE "Y" TO WS-FORK-JSON
               ELSE IF WS-ARG3 = "--max-unattended"
                   MOVE "N" TO WS-ARG-EOF
                   MOVE SPACES TO WS-MAX-UNATT
                   ACCEPT WS-MAX-UNATT FROM ARGUMENT-VALUE
                       ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
                   END-ACCEPT
                   IF WS-ARG-EOF = "Y" OR WS-MAX-UNATT = SPACES
                       DISPLAY "Error: --max-unattended requires an "
                           "integer 1-100" UPON SYSERR
                       MOVE 2 TO RETURN-CODE
                       STOP RUN
                   END-IF
                   PERFORM VALIDATE-MAX-UNATTENDED
                   MOVE "Y" TO WS-MAX-UNATT-SET
               ELSE IF WS-ARG3 = "--no-start"
                   DISPLAY "Error: --no-start applies to --fork"
                       UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               ELSE IF WS-ARG3 = "--fork" OR WS-ARG3 = "--cron"
                   OR WS-ARG3 = "--cron-set" OR WS-ARG3 = "--cron-sync"
                   OR WS-ARG3 = "--cron-clear"
                   DISPLAY "Error: only one of --fork, --cron, "
                       "--cron-set, --cron-sync, --cron-clear may "
                       "be specified" UPON SYSERR
                   MOVE 2 TO RETURN-CODE
                   STOP RUN
               END-IF END-IF END-IF END-IF
               MOVE "N" TO WS-ARG-EOF
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE "Y" TO WS-ARG-EOF
               END-ACCEPT
           END-PERFORM.

       SERVICE-CRON-GET.
           DISPLAY "UN_FORK_JSON" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FORK-JSON UPON ENVIRONMENT-VALUE.
           MOVE SPACES TO WS-CURL-CMD.
           STRING "ID=$(printf %s ""$UN_ID"" | sed 's/ *$//'); "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/services/$ID/cron:"" "
               "| sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X GET "
               """$UN_API/services/$ID/cron"") || exit 1; "
               "if [ ""$UN_FORK_JSON"" = ""Y"" ]; then "
               "printf '%s\n' ""$RESP""; "
               "else printf %s ""$RESP"" | jq -r "
               "'if (.entries // [] | length) == 0 then "
               """No cron entries configured"" "
               "else (.entries[] | ""  \(.schedule)  \(.command)"") "
               "end' 2>/dev/null || printf '%s\n' ""$RESP""; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.
           PERFORM RUN-SYSTEM-CMD.

       SERVICE-CRON-SET.
           DISPLAY "UN_CRON_SCHED" UPON ENVIRONMENT-NAME.
           DISPLAY FUNCTION TRIM(WS-CRON-SCHED)
               UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_CRON_CMD" UPON ENVIRONMENT-NAME.
           DISPLAY FUNCTION TRIM(WS-CRON-CMD) UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_MAX_UNATT" UPON ENVIRONMENT-NAME.
           IF WS-MAX-UNATT-SET = "Y"
               DISPLAY FUNCTION TRIM(WS-MAX-UNATT)
                   UPON ENVIRONMENT-VALUE
           ELSE
               DISPLAY "" UPON ENVIRONMENT-VALUE
           END-IF.
           DISPLAY "UN_FORK_JSON" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FORK-JSON UPON ENVIRONMENT-VALUE.
           MOVE SPACES TO WS-CURL-CMD.
           STRING "ID=$(printf %s ""$UN_ID"" | sed 's/ *$//'); "
               "BODY=$(jq -cn --arg s ""$UN_CRON_SCHED"" "
               "--arg c ""$UN_CRON_CMD"" "
               "'{""entries"":[{""schedule"":$s,""command"":$c}]}'); "
               "if [ -n ""$UN_MAX_UNATT"" ]; then "
               "BODY=$(printf %s ""$BODY"" | jq -c "
               "--argjson m ""$UN_MAX_UNATT"" "
               "'. + {""max_unattended"":$m}'); fi; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:PUT:/services/$ID/cron:$BODY"" "
               "| sh -c ""$UNSB_HMAC""); "
               "RESP=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" "
               "UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X PUT "
               """$UN_API/services/$ID/cron"" "
               "-H 'Content-Type: application/json' --data-binary @-) "
               "|| exit 1; "
               "if [ ""$UN_FORK_JSON"" = ""Y"" ]; then "
               "printf '%s\n' ""$RESP""; "
               "else printf 'Cron schedule updated: %s\n' ""$ID""; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.
           PERFORM RUN-SYSTEM-CMD.

       SERVICE-CRON-SYNC.
           DISPLAY "UN_MAX_UNATT" UPON ENVIRONMENT-NAME.
           IF WS-MAX-UNATT-SET = "Y"
               DISPLAY FUNCTION TRIM(WS-MAX-UNATT)
                   UPON ENVIRONMENT-VALUE
           ELSE
               DISPLAY "" UPON ENVIRONMENT-VALUE
           END-IF.
           DISPLAY "UN_FORK_JSON" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FORK-JSON UPON ENVIRONMENT-VALUE.
           MOVE SPACES TO WS-CURL-CMD.
           STRING "ID=$(printf %s ""$UN_ID"" | sed 's/ *$//'); "
               "BODY='{""sync_crontab"":true}'; "
               "if [ -n ""$UN_MAX_UNATT"" ]; then "
               "BODY=$(printf %s ""$BODY"" | jq -c "
               "--argjson m ""$UN_MAX_UNATT"" "
               "'. + {""max_unattended"":$m}'); fi; "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:PUT:/services/$ID/cron:$BODY"" "
               "| sh -c ""$UNSB_HMAC""); "
               "RESP=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" "
               "UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X PUT "
               """$UN_API/services/$ID/cron"" "
               "-H 'Content-Type: application/json' --data-binary @-) "
               "|| exit 1; "
               "if [ ""$UN_FORK_JSON"" = ""Y"" ]; then "
               "printf '%s\n' ""$RESP""; "
               "else printf 'Crontab synced: %s\n' ""$ID""; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.
           PERFORM RUN-SYSTEM-CMD.

       SERVICE-CRON-CLEAR.
           DISPLAY "UN_FORK_JSON" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FORK-JSON UPON ENVIRONMENT-VALUE.
           MOVE SPACES TO WS-CURL-CMD.
           STRING "ID=$(printf %s ""$UN_ID"" | sed 's/ *$//'); "
               "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:DELETE:/services/$ID/cron:"" "
               "| sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X DELETE "
               """$UN_API/services/$ID/cron"") || exit 1; "
               "if [ ""$UN_FORK_JSON"" = ""Y"" ]; then "
               "printf '%s\n' ""$RESP""; "
               "else printf 'Cron schedule cleared: %s\n' ""$ID""; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.
           PERFORM RUN-SYSTEM-CMD.

       HANDLE-LANGUAGES.
      *> Get credentials
           PERFORM GET-CREDENTIALS.

      *> Parse --json flag
           MOVE SPACES TO WS-JSON-OUTPUT.
           ACCEPT WS-ARG2 FROM ARGUMENT-VALUE.
           IF WS-ARG2 = "--json"
               MOVE "true" TO WS-JSON-OUTPUT
           END-IF.

      *> Perform languages list
           PERFORM LANGUAGES-LIST.

       LANGUAGES-LIST.
      *> Languages list with 1-hour cache
           IF WS-JSON-OUTPUT = "true"
      *> JSON output: extract language names as array with caching
               STRING "CACHE_TTL=3600; "
                   "CACHE_DIR=; [ -n ""$HOME"" ] && CACHE_DIR=""$HOME/.unsandbox""; "
                   "CACHE_FILE=${CACHE_DIR:+$CACHE_DIR/languages.json}; "
                   "if [ -n ""$CACHE_FILE"" ] && [ ! -L ""$CACHE_FILE"" ] && "
                   "[ -f ""$CACHE_FILE"" ]; then "
                   "CACHE_TS=$(jq -r '.timestamp // 0' ""$CACHE_FILE"" 2>/dev/null); "
                   "CURRENT_TS=$(date +%s); "
                   "AGE=$((CURRENT_TS - CACHE_TS)); "
                   "if [ ""$AGE"" -lt ""$CACHE_TTL"" ]; then "
                   "jq -c '.languages' ""$CACHE_FILE""; exit 0; fi; fi; "
                   "TS=$(date +%s); "
                   "SIG=$(printf %s ""$TS:GET:/languages:"" | "
                   "sh -c ""$UNSB_HMAC""); "
                   "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
                   "sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/languages"" "
                   ") || exit 1; "
                   "LANGS=$(echo ""$RESP"" | jq -c '[.languages[].name]'); "
                   "if [ -n ""$CACHE_DIR"" ] && mkdir -p ""$CACHE_DIR"" 2>/dev/null "
                   "&& [ ! -L ""$CACHE_DIR"" ] && chmod 700 ""$CACHE_DIR"" && "
                   "[ ! -L ""$CACHE_FILE"" ] && CT=$(mktemp "
                   """$CACHE_DIR/.languages.json.XXXXXX"" 2>/dev/null); then "
                   "if chmod 600 ""$CT"" && printf '{""languages"":%s,"
                   """timestamp"":%s}\n' ""$LANGS"" ""$(date +%s)"" > ""$CT"" && "
                   "mv -f -- ""$CT"" ""$CACHE_FILE""; then :; "
                   "else rm -f -- ""$CT""; fi; fi; "
                   "echo ""$LANGS"""
                   DELIMITED BY SIZE INTO WS-CURL-CMD
               END-STRING
           ELSE
      *> Plain output: one language per line with caching
               STRING "CACHE_TTL=3600; "
                   "CACHE_DIR=; [ -n ""$HOME"" ] && CACHE_DIR=""$HOME/.unsandbox""; "
                   "CACHE_FILE=${CACHE_DIR:+$CACHE_DIR/languages.json}; "
                   "if [ -n ""$CACHE_FILE"" ] && [ ! -L ""$CACHE_FILE"" ] && "
                   "[ -f ""$CACHE_FILE"" ]; then "
                   "CACHE_TS=$(jq -r '.timestamp // 0' ""$CACHE_FILE"" 2>/dev/null); "
                   "CURRENT_TS=$(date +%s); "
                   "AGE=$((CURRENT_TS - CACHE_TS)); "
                   "if [ ""$AGE"" -lt ""$CACHE_TTL"" ]; then "
                   "jq -r '.languages[]' ""$CACHE_FILE""; exit 0; fi; fi; "
                   "TS=$(date +%s); "
                   "SIG=$(printf %s ""$TS:GET:/languages:"" | "
                   "sh -c ""$UNSB_HMAC""); "
                   "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
                   "sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/languages"" "
                   ") || exit 1; "
                   "LANGS=$(echo ""$RESP"" | jq -c '[.languages[].name]'); "
                   "if [ -n ""$CACHE_DIR"" ] && mkdir -p ""$CACHE_DIR"" 2>/dev/null "
                   "&& [ ! -L ""$CACHE_DIR"" ] && chmod 700 ""$CACHE_DIR"" && "
                   "[ ! -L ""$CACHE_FILE"" ] && CT=$(mktemp "
                   """$CACHE_DIR/.languages.json.XXXXXX"" 2>/dev/null); then "
                   "if chmod 600 ""$CT"" && printf '{""languages"":%s,"
                   """timestamp"":%s}\n' ""$LANGS"" ""$(date +%s)"" > ""$CT"" && "
                   "mv -f -- ""$CT"" ""$CACHE_FILE""; then :; "
                   "else rm -f -- ""$CT""; fi; fi; "
                   "echo ""$RESP"" | jq -r '.languages[].name'"
                   DELIMITED BY SIZE INTO WS-CURL-CMD
               END-STRING
           END-IF.

           PERFORM RUN-SYSTEM-CMD.

       HANDLE-IMAGE.
      *> Get credentials
           PERFORM GET-CREDENTIALS.

      *> Initialize image parameters
           MOVE SPACES TO WS-ID.
           MOVE SPACES TO WS-NAME.
           MOVE SPACES TO WS-PORTS.
           MOVE SPACES TO WS-IMAGE-SOURCE-TYPE.
           MOVE SPACES TO WS-IMAGE-VISIBILITY.
           MOVE SPACES TO WS-IMAGE-FILTER.
           MOVE SPACES TO WS-IMAGE-ACTION.
           MOVE SPACES TO WS-IMAGE-KEY.

      *> Parse image arguments
           ACCEPT WS-ARG2 FROM ARGUMENT-VALUE.

           IF WS-ARG2 = "-l" OR WS-ARG2 = "--list"
               PERFORM IMAGE-LIST
           ELSE IF WS-ARG2 = "--info"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM IMAGE-INFO
           ELSE IF WS-ARG2 = "--delete"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM IMAGE-DELETE
           ELSE IF WS-ARG2 = "--lock"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM IMAGE-LOCK
           ELSE IF WS-ARG2 = "--unlock"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM IMAGE-UNLOCK
           ELSE IF WS-ARG2 = "--publish"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM PARSE-IMAGE-PUBLISH-ARGS
               PERFORM IMAGE-PUBLISH
           ELSE IF WS-ARG2 = "--visibility"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               ACCEPT WS-IMAGE-VISIBILITY FROM ARGUMENT-VALUE
               PERFORM IMAGE-VISIBILITY
           ELSE IF WS-ARG2 = "--spawn"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM PARSE-IMAGE-SPAWN-ARGS
               PERFORM IMAGE-SPAWN
           ELSE IF WS-ARG2 = "--clone"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM PARSE-IMAGE-CLONE-ARGS
               PERFORM IMAGE-CLONE
           ELSE IF WS-ARG2 = "--owned"
               MOVE "owned" TO WS-IMAGE-FILTER
               PERFORM IMAGE-FILTER-LIST
           ELSE IF WS-ARG2 = "--shared"
               MOVE "shared" TO WS-IMAGE-FILTER
               PERFORM IMAGE-FILTER-LIST
           ELSE IF WS-ARG2 = "--public"
               MOVE "public" TO WS-IMAGE-FILTER
               PERFORM IMAGE-FILTER-LIST
           ELSE IF WS-ARG2 = "--grant" OR WS-ARG2 = "--revoke"
               IF WS-ARG2 = "--grant"
                   MOVE "grant" TO WS-IMAGE-ACTION
               ELSE
                   MOVE "revoke" TO WS-IMAGE-ACTION
               END-IF
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               ACCEPT WS-IMAGE-KEY FROM ARGUMENT-VALUE
               PERFORM IMAGE-ACCESS
           ELSE IF WS-ARG2 = "--trusted"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               PERFORM IMAGE-TRUSTED
           ELSE IF WS-ARG2 = "--transfer"
               ACCEPT WS-ID FROM ARGUMENT-VALUE
               ACCEPT WS-IMAGE-KEY FROM ARGUMENT-VALUE
               PERFORM IMAGE-TRANSFER
           ELSE
               DISPLAY "Error: Use --list, --info, --delete, "
                   "--lock, --unlock, --publish, --visibility, "
                   "--spawn, --clone, --owned, --shared, --public, "
                   "--publish ID --source-type T [--name N] "
                   "[--description TEXT], "
                   "--grant ID KEY, --revoke ID KEY, --trusted ID, "
                   "or --transfer ID KEY" UPON SYSERR
               MOVE 1 TO RETURN-CODE
           END-IF.

       IMAGE-LIST.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/images:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/images"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-INFO.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/images/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/images/$UN_ID"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-DELETE.
           STRING "HF=$(mktemp) || exit 1; trap 'rm -f ""$HF""' EXIT; TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:DELETE:/images/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X DELETE "
               """$UN_API/images/$UN_ID""); "
               "HTTP_CODE=$(echo ""$RESP"" | tail -n1); "
               "BODY=$(echo ""$RESP"" | sed '$d'); "
               "if [ ""$HTTP_CODE"" = ""428"" ]; then "
               "CHALLENGE_ID=$(echo ""$BODY"" | jq -r '.challenge_id // empty'); "
               "printf '\033[33m%s\033[0m\n' 'Confirmation required. Check your email "
               "for a one-time code.' >&2; "
               "if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin "
               "is not a terminal; re-run interactively' >&2; exit 1; fi; "
               "echo -n 'Enter OTP: ' >&2; read OTP; "
               "if [ -z ""$OTP"" ]; then "
               "printf '\033[31m%s\033[0m\n' 'Error: Operation cancelled' >&2; "
               "exit 1; fi; "
               "TS2=$(date +%s); "
               "SIG2=$(printf %s ""$TS2:DELETE:/images/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "RESP2=$(UNSB_TS=""$TS2"" UNSB_SIG=""$SIG2"" UNSB_OTP=""$OTP"" "
               "UNSB_CH=""$CHALLENGE_ID"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X DELETE "
               """$UN_API/images/$UN_ID""); "
               "HTTP_CODE2=$(echo ""$RESP2"" | tail -n1); "
               "if [ ""$HTTP_CODE2"" = ""200"" ] || "
               "[ ""$HTTP_CODE2"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Image deleted: $UN_ID""; "
               "else echo ""$RESP2"" | sed '$d' | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE2"" ""$HF"" || exit 1; "
               "echo ""$RESP2"" | sed '$d' | jq . 2>/dev/null || "
               "echo ""$RESP2"" | sed '$d'; exit 1; fi; "
               "elif [ ""$HTTP_CODE"" = ""200"" ] || "
               "[ ""$HTTP_CODE"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Image deleted: $UN_ID""; "
               "else printf %s ""$BODY"" | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE"" ""$HF"" || exit 1; "
               "echo ""$BODY"" | jq . 2>/dev/null || "
               "echo ""$BODY""; exit 1; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-LOCK.
           STRING "TS=$(date +%s); "
               "BODY='{}'; "
               "SIG=$(printf %s ""$TS:POST:/images/$UN_ID/lock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/images/$UN_ID/lock"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Image locked: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-UNLOCK.
           STRING "HF=$(mktemp) || exit 1; trap 'rm -f ""$HF""' EXIT; TS=$(date +%s); "
               "BODY='{}'; "
               "SIG=$(printf %s ""$TS:POST:/images/$UN_ID/unlock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X POST "
               """$UN_API/images/$UN_ID/unlock"" "
               "-H 'Content-Type: application/json' "
               "-d {}); "
               "HTTP_CODE=$(echo ""$RESP"" | tail -n1); "
               "RESP_BODY=$(echo ""$RESP"" | sed '$d'); "
               "if [ ""$HTTP_CODE"" = ""428"" ]; then "
               "CHALLENGE_ID=$(echo ""$RESP_BODY"" | jq -r '.challenge_id // empty'); "
               "printf '\033[33m%s\033[0m\n' 'Confirmation required. Check your email "
               "for a one-time code.' >&2; "
               "if [ ! -t 0 ]; then echo 'Error: sudo OTP required but stdin "
               "is not a terminal; re-run interactively' >&2; exit 1; fi; "
               "echo -n 'Enter OTP: ' >&2; read OTP; "
               "if [ -z ""$OTP"" ]; then "
               "printf '\033[31m%s\033[0m\n' 'Error: Operation cancelled' >&2; "
               "exit 1; fi; "
               "TS2=$(date +%s); "
               "SIG2=$(printf %s ""$TS2:POST:/images/$UN_ID/unlock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "RESP2=$(UNSB_TS=""$TS2"" UNSB_SIG=""$SIG2"" UNSB_OTP=""$OTP"" "
               "UNSB_CH=""$CHALLENGE_ID"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X POST "
               """$UN_API/images/$UN_ID/unlock"" "
               "-H 'Content-Type: application/json' "
               "-d {}); "
               "HTTP_CODE2=$(echo ""$RESP2"" | tail -n1); "
               "if [ ""$HTTP_CODE2"" = ""200"" ] || "
               "[ ""$HTTP_CODE2"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Image unlocked: $UN_ID""; "
               "else echo ""$RESP2"" | sed '$d' | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE2"" ""$HF"" || exit 1; "
               "echo ""$RESP2"" | sed '$d' | jq . 2>/dev/null || "
               "echo ""$RESP2"" | sed '$d'; exit 1; fi; "
               "elif [ ""$HTTP_CODE"" = ""200"" ] || "
               "[ ""$HTTP_CODE"" = ""204"" ]; then "
               "printf '\033[32m%s\033[0m\n' ""Image unlocked: $UN_ID""; "
               "else printf %s ""$RESP_BODY"" | "
               "sh -c ""$UNSB_PAYERR"" _ ""$HTTP_CODE"" ""$HF"" || exit 1; "
               "echo ""$RESP_BODY"" | jq . 2>/dev/null || "
               "echo ""$RESP_BODY""; exit 1; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-IMAGE-PUBLISH-ARGS.
      *> Parse --source-type, --name and --description for publish
           MOVE SPACES TO WS-IMAGE-SOURCE-TYPE.
           MOVE SPACES TO WS-NAME.
           MOVE SPACES TO WS-IMAGE-DESC.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "--source-type"
                   ACCEPT WS-IMAGE-SOURCE-TYPE FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--name"
                   ACCEPT WS-NAME FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--description"
                   ACCEPT WS-IMAGE-DESC FROM ARGUMENT-VALUE
               END-IF
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
           END-PERFORM.

       IMAGE-PUBLISH.
      *> Validate source-type
           IF WS-IMAGE-SOURCE-TYPE = SPACES
               DISPLAY "Error: --publish requires --source-type "
                   "(service or snapshot)" UPON SYSERR
               DISPLAY "Usage: un.cob image --publish ID --source-type "
                   "TYPE [--name NAME] [--description TEXT]" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

      *> Build publish request (jq escapes every value; the description
      *> is read from env.UN_IMG_DESC, never placed on any argv)
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --arg t ""$UN_SRC_TYPE"" --arg i ""$UN_ID"" "
               "--arg n ""$UN_NAME"" '{source_type: $t, source_id: $i} + "
               "(if $n != """" then {name: $n} else {} end) + "
               "(if (env.UN_IMG_DESC // """") != """" then "
               "{description: env.UN_IMG_DESC} else {} end)') || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/images:$BODY"" | "
               "sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/images"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- && "
               "printf '\033[32m%s\033[0m\n' 'Image published'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-VISIBILITY.
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --arg v ""$UN_VIS"" '{visibility: $v}') "
               "|| exit 1; "
               "SIG=$(printf %s ""$TS:POST:/images/$UN_ID/visibility:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/images/$UN_ID/visibility"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Image visibility set to: $UN_VIS"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-IMAGE-SPAWN-ARGS.
      *> Parse --name and --ports for spawn
           MOVE SPACES TO WS-NAME.
           MOVE SPACES TO WS-PORTS.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "--name"
                   ACCEPT WS-NAME FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--ports"
                   ACCEPT WS-PORTS FROM ARGUMENT-VALUE
               END-IF
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
           END-PERFORM.

       IMAGE-SPAWN.
      *> Build spawn request (jq escapes every value)
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --arg n ""$UN_NAME"" --arg p ""$UN_PORTS"" "
               "'(if $n != """" then {name: $n} else {} end) + "
               "(if $p != """" then {ports: ($p | split("","") | "
               "map(gsub(""^[[:space:]]+|[[:space:]]+$""; """")) | "
               "map(select(. != """")) | "
               "if length == 0 then error(""invalid ports"") else . "
               "end | map(if test(""^[0-9]+$"") then tonumber else "
               "error(""invalid port: "" + .) end | if . >= 1 and "
               ". <= 65535 then . else error(""port out of range"") "
               "end))} else {} end)') || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/images/$UN_ID/spawn:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/images/$UN_ID/spawn"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- && "
               "printf '\033[32m%s\033[0m\n' 'Service spawned from image'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-IMAGE-CLONE-ARGS.
      *> Parse --name for clone
           MOVE SPACES TO WS-NAME.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "--name"
                   ACCEPT WS-NAME FROM ARGUMENT-VALUE
               END-IF
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
           END-PERFORM.

       IMAGE-CLONE.
      *> Build clone request (jq escapes every value)
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --arg n ""$UN_NAME"" "
               "'if $n != """" then {name: $n} else {} end') || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/images/$UN_ID/clone:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/images/$UN_ID/clone"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- && "
               "printf '\033[32m%s\033[0m\n' 'Image cloned'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-FILTER-LIST.
      *> GET /images/owned, /images/shared or /images/public
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/images/$UN_IMG_FILTER:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ "
               "-X GET ""$UN_API/images/$UN_IMG_FILTER"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-ACCESS.
      *> POST /images/ID/grant or /images/ID/revoke, body api_key = KEY
           IF WS-ID = SPACES OR WS-IMAGE-KEY = SPACES
               DISPLAY "Error: --grant/--revoke requires ID and KEY"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn '{api_key: env.UN_IMG_KEY}') || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/images/$UN_ID/$UN_IMG_ACT:$BODY"" | "
               "sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/images/$UN_ID/$UN_IMG_ACT"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Image $UN_IMG_ACT ok: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-TRUSTED.
      *> GET /images/ID/trusted (trusted_keys, falling back to trusted)
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/images/$UN_ID/trusted:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ "
               "-X GET ""$UN_API/images/$UN_ID/trusted"" "
               ") || exit 1; printf '%s\n' ""$R"" | "
               "jq '.trusted_keys // .trusted // []'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       IMAGE-TRANSFER.
      *> POST /images/ID/transfer, body to_api_key = KEY
           IF WS-ID = SPACES OR WS-IMAGE-KEY = SPACES
               DISPLAY "Error: --transfer requires ID and KEY"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn '{to_api_key: env.UN_IMG_KEY}') || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/images/$UN_ID/transfer:$BODY"" | "
               "sh -c ""$UNSB_HMAC""); "
               "printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/images/$UN_ID/transfer"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @- >/dev/null && "
               "printf '\033[32m%s\033[0m\n' ""Image transferred: $UN_ID"""
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       HANDLE-SNAPSHOT.
      *> Get credentials
           PERFORM GET-CREDENTIALS.

      *> Get second argument (operation or --list)
           ACCEPT WS-ARG2 FROM ARGUMENT-VALUE.

           EVALUATE WS-ARG2
               WHEN "--list"
               WHEN "-l"
                   PERFORM SNAPSHOT-LIST
               WHEN "--info"
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                   PERFORM SNAPSHOT-INFO
               WHEN "--delete"
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                   PERFORM SNAPSHOT-DELETE
               WHEN "--lock"
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                   PERFORM SNAPSHOT-LOCK
               WHEN "--unlock"
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                   PERFORM SNAPSHOT-UNLOCK
               WHEN "--restore"
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                   PERFORM SNAPSHOT-RESTORE
               WHEN "--clone"
                   ACCEPT WS-ID FROM ARGUMENT-VALUE
                   PERFORM PARSE-SNAPSHOT-CLONE-ARGS
                   PERFORM SNAPSHOT-CLONE
               WHEN OTHER
                   DISPLAY "Usage: un snapshot [options]" UPON SYSERR
                   DISPLAY "  --list, -l       List snapshots" UPON SYSERR
                   DISPLAY "  --info ID        Get snapshot details"
                       UPON SYSERR
                   DISPLAY "  --delete ID      Delete snapshot"
                       UPON SYSERR
                   DISPLAY "  --lock ID        Lock snapshot" UPON SYSERR
                   DISPLAY "  --unlock ID      Unlock snapshot" UPON SYSERR
                   DISPLAY "  --restore ID     Restore snapshot"
                       UPON SYSERR
                   DISPLAY "  --clone ID       Clone snapshot" UPON SYSERR
                   MOVE 1 TO RETURN-CODE
                   STOP RUN
           END-EVALUATE.

       SNAPSHOT-LIST.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/snapshots:"" | "
               "sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/snapshots"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SNAPSHOT-INFO.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:GET:/snapshots/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X GET ""$UN_API/snapshots/$UN_ID"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq ."
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SNAPSHOT-DELETE.
           STRING "HF=$(mktemp) || exit 1; trap 'rm -f ""$HF""' EXIT; TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:DELETE:/snapshots/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X DELETE "
               """$UN_API/snapshots/$UN_ID""); "
               "HTTP_CODE=$(echo ""$RESP"" | tail -1); "
               "BODY=$(echo ""$RESP"" | head -n -1); "
               "if [ ""$HTTP_CODE"" = ""428"" ]; then "
               "OTP=$(echo ""$BODY"" | jq -r '.otp // empty'); "
               "if [ -n ""$OTP"" ]; then "
               "TS2=$(date +%s); "
               "SIG2=$(printf %s ""$TS2:DELETE:/snapshots/$UN_ID:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS2"" UNSB_SIG=""$SIG2"" UNSB_OTP=""$OTP"" "
               "sh -c ""$UNSB_REQ"" _ -X DELETE ""$UN_API/snapshots/$UN_ID"""
               ") || exit 1; printf '%s\n' ""$R"" | jq .; "
               "printf '\033[32m%s\033[0m\n' 'Snapshot deleted'; fi; "
               "else printf %s ""$BODY"" | sh -c ""$UNSB_PAYERR"" _ "
               """$HTTP_CODE"" ""$HF"" || exit 1; echo ""$BODY"" | jq .; "
               "case ""$HTTP_CODE"" in 2??) ;; *) exit 1;; esac; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SNAPSHOT-LOCK.
           STRING "TS=$(date +%s); "
               "SIG=$(printf %s ""$TS:POST:/snapshots/$UN_ID/lock:"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/snapshots/$UN_ID/lock"" "
               ") || exit 1; printf '%s\n' ""$R"" | jq . && "
               "printf '\033[32m%s\033[0m\n' 'Snapshot locked'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SNAPSHOT-UNLOCK.
           STRING "HF=$(mktemp) || exit 1; trap 'rm -f ""$HF""' EXIT; TS=$(date +%s); "
               "BODY='{}'; "
               "SIG=$(printf %s ""$TS:POST:/snapshots/$UN_ID/unlock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "RESP=$(UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - "
               "-D ""$HF"" -w '\n%{http_code}' -X POST "
               """$UN_API/snapshots/$UN_ID/unlock"" "
               "-H 'Content-Type: application/json' "
               "-d {}); "
               "HTTP_CODE=$(echo ""$RESP"" | tail -1); "
               "BODY_RESP=$(echo ""$RESP"" | head -n -1); "
               "if [ ""$HTTP_CODE"" = ""428"" ]; then "
               "OTP=$(echo ""$BODY_RESP"" | jq -r '.otp // empty'); "
               "if [ -n ""$OTP"" ]; then "
               "TS2=$(date +%s); "
               "SIG2=$(printf %s ""$TS2:POST:/snapshots/$UN_ID/unlock:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "R=$(UNSB_TS=""$TS2"" UNSB_SIG=""$SIG2"" UNSB_OTP=""$OTP"" "
               "sh -c ""$UNSB_REQ"" _ -X POST "
               """$UN_API/snapshots/$UN_ID/unlock"" "
               "-H 'Content-Type: application/json' "
               "-d {}) || exit 1; printf '%s\n' ""$R"" | jq .; "
               "printf '\033[32m%s\033[0m\n' 'Snapshot unlocked'; fi; "
               "else printf %s ""$BODY_RESP"" | sh -c ""$UNSB_PAYERR"" _ "
               """$HTTP_CODE"" ""$HF"" || exit 1; echo ""$BODY_RESP"" | jq .; "
               "case ""$HTTP_CODE"" in 2??) ;; *) exit 1;; esac; fi"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       SNAPSHOT-RESTORE.
           STRING "TS=$(date +%s); "
               "BODY='{}'; "
               "SIG=$(printf %s ""$TS:POST:/snapshots/$UN_ID/restore:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "R=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/snapshots/$UN_ID/restore"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-) || exit 1; printf '%s\n' ""$R"" | jq . && "
               "printf '\033[32m%s\033[0m\n' 'Snapshot restored'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-SNAPSHOT-CLONE-ARGS.
      *> Parse --type, --name, --ports, --shell
           MOVE SPACES TO WS-TYPE.
           MOVE SPACES TO WS-NAME.
           MOVE SPACES TO WS-PORTS.
           MOVE SPACES TO WS-SHELL.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE.
           PERFORM UNTIL WS-ARG3 = SPACES
               IF WS-ARG3 = "--type"
                   ACCEPT WS-TYPE FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--name"
                   ACCEPT WS-NAME FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--ports"
                   ACCEPT WS-PORTS FROM ARGUMENT-VALUE
               ELSE IF WS-ARG3 = "--shell"
                   ACCEPT WS-SHELL FROM ARGUMENT-VALUE
               END-IF
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
           END-PERFORM.

           IF WS-TYPE = SPACES
               DISPLAY "Error: --type required (session or service)"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

       SNAPSHOT-CLONE.
      *> Build clone request (jq escapes every value)
           STRING "TS=$(date +%s); "
               "BODY=$(jq -cn --arg t ""$UN_TYPE"" --arg n ""$UN_NAME"" "
               "--arg p ""$UN_PORTS"" --arg sh ""$UN_SHELL"" '{type: $t} + "
               "(if $n != """" then {name: $n} else {} end) + "
               "(if $p != """" then {ports: ($p | split("","") | "
               "map(gsub(""^[[:space:]]+|[[:space:]]+$""; """")) | "
               "map(select(. != """")) | "
               "if length == 0 then error(""invalid ports"") else . "
               "end | map(if test(""^[0-9]+$"") then tonumber else "
               "error(""invalid port: "" + .) end | if . >= 1 and "
               ". <= 65535 then . else error(""port out of range"") "
               "end))} else {} end) + "
               "(if $sh != """" then {shell: $sh} else {} end)') || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/snapshots/$UN_ID/clone:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "R=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/snapshots/$UN_ID/clone"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-) || exit 1; printf '%s\n' ""$R"" | jq . && "
               "printf '\033[32m%s\033[0m\n' 'Snapshot cloned'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       PARSE-SNAPSHOT-CREATE-ARGS.
      *> Parse --snapshot-name NAME and --hot (live snapshot, no freeze)
           MOVE SPACES TO WS-NAME.
           MOVE "false" TO WS-HOT.
           MOVE SPACES TO WS-ARG3.
           ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG3
           END-ACCEPT.
           PERFORM UNTIL WS-ARG3 = SPACES
               EVALUATE TRUE
                   WHEN WS-ARG3 = "--snapshot-name"
                       ACCEPT WS-NAME FROM ARGUMENT-VALUE
                   WHEN WS-ARG3 = "--hot"
                       MOVE "true" TO WS-HOT
               END-EVALUATE
               MOVE SPACES TO WS-ARG3
               ACCEPT WS-ARG3 FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-ARG3
               END-ACCEPT
           END-PERFORM.

       SNAPSHOT-CREATE.
      *> POST /sessions|services/ID/snapshot (jq builds our body);
      *> --hot sends "hot": true for a live snapshot without freezing
           STRING "case ""$UN_TYPE"" in sessions*) K=sessions;; "
               "*) K=services;; esac; "
               "case ""$UN_HOT"" in true*) H=true;; *) H=false;; esac; "
               "TS=$(date +%s); "
               "BODY=$(jq -cn --arg n ""$UN_NAME"" --argjson h ""$H"" "
               "'{""hot"": $h} + "
               "(if $n != """" then {name: $n} else {} end)') || exit 1; "
               "SIG=$(printf %s ""$TS:POST:/$K/$UN_ID/snapshot:$BODY"" | sh -c ""$UNSB_HMAC""); "
               "R=$(printf %s ""$BODY"" | UNSB_TS=""$TS"" UNSB_SIG=""$SIG"" "
               "sh -c ""$UNSB_REQ"" _ -X POST ""$UN_API/$K/$UN_ID/snapshot"" "
               "-H 'Content-Type: application/json' "
               "--data-binary @-) || exit 1; printf '%s\n' ""$R"" | jq . && "
               "printf '\033[32m%s\033[0m\n' 'Snapshot created'"
               DELIMITED BY SIZE INTO WS-CURL-CMD
           END-STRING.

           PERFORM RUN-SYSTEM-CMD.

       HANDLE-PAAS.
      *> un paas logs [options]: fetch or stream platform logs from our
      *> portal (partner keys with log access). Flags are parsed here and
      *> every value reaches our shell script through the environment
      *> (UN_LSRC, UN_LLINES, UN_LSINCE, ...), referenced double-quoted;
      *> the script text itself is static. Signing via $UNSB_HMAC over
      *> "ts:GET:/logs/SOURCE[/stream]:" (path only, no query).
           MOVE SPACES TO WS-ARG2.
           ACCEPT WS-ARG2 FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE SPACES TO WS-ARG2
           END-ACCEPT.
           IF WS-ARG2 = SPACES
               DISPLAY "Usage: un.cob paas <command> [options]"
                   UPON SYSERR
               DISPLAY " " UPON SYSERR
               DISPLAY "Commands:" UPON SYSERR
               DISPLAY "  logs    Fetch or stream production logs"
                   UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
           IF WS-ARG2 NOT = "logs"
               DISPLAY "Error: Unknown paas command '"
                   FUNCTION TRIM(WS-ARG2) "'" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.

           MOVE "all" TO WS-LOG-SRC.
           MOVE "100" TO WS-LOG-LINES.
           MOVE SPACES TO WS-LOG-SINCE WS-LOG-GREP WS-LOG-LEVEL
               WS-LOG-CURSOR.
           MOVE "0" TO WS-LOG-SINCE-SET WS-LOG-JSON WS-LOG-FOLLOW.
           MOVE "x" TO WS-LOG-ARG.
           PERFORM UNTIL WS-LOG-ARG = SPACES
               MOVE SPACES TO WS-LOG-ARG
               ACCEPT WS-LOG-ARG FROM ARGUMENT-VALUE
                   ON EXCEPTION MOVE SPACES TO WS-LOG-ARG
               END-ACCEPT
               EVALUATE WS-LOG-ARG
                   WHEN SPACES
                       CONTINUE
                   WHEN "-h"
                   WHEN "--help"
                       PERFORM PAAS-LOGS-HELP
                       MOVE 0 TO RETURN-CODE
                       STOP RUN
                   WHEN "--all"
                       MOVE "all" TO WS-LOG-SRC
                   WHEN "--api"
                       MOVE "api" TO WS-LOG-SRC
                   WHEN "--portal"
                       MOVE "portal" TO WS-LOG-SRC
                   WHEN "--source"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-LOG-SRC
                       END-IF
                   WHEN "--pool"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE SPACES TO WS-LOG-SRC
                           STRING "pool/" FUNCTION TRIM(WS-LOG-VAL)
                               DELIMITED BY SIZE INTO WS-LOG-SRC
                           END-STRING
                       END-IF
                   WHEN "--lines"
                   WHEN "-n"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-LOG-LINES
                       END-IF
                   WHEN "--since"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-LOG-SINCE
                           MOVE "1" TO WS-LOG-SINCE-SET
                       END-IF
                   WHEN "--grep"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-LOG-GREP
                       END-IF
                   WHEN "--level"
                   WHEN "-l"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-LOG-LEVEL
                       END-IF
                   WHEN "--cursor-file"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-LOG-CURSOR
                       END-IF
                   WHEN "-p"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-PUBLIC-KEY
                       END-IF
                   WHEN "-k"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "Y"
                           MOVE WS-LOG-VAL TO WS-SECRET-KEY
                       END-IF
                   WHEN "--account"
                       PERFORM PAAS-NEXT-VAL
                       IF WS-LOG-HAS = "N"
                           DISPLAY "Error: --account requires a "
                               "non-negative integer" UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                       IF WS-LOG-VAL(17:) NOT = SPACES
                           DISPLAY "Error: --account must be a "
                               "non-negative integer" UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                       MOVE FUNCTION TRIM(WS-LOG-VAL(1:16))
                           TO WS-ACCOUNT-STR
                       MOVE "N" TO WS-ACCT-BAD
                       IF WS-ACCOUNT-STR = SPACES
                           MOVE "Y" TO WS-ACCT-BAD
                       ELSE
                           MOVE FUNCTION LENGTH(
                               FUNCTION TRIM(WS-ACCOUNT-STR TRAILING))
                               TO WS-ACCT-LEN
                           IF WS-ACCT-LEN = 0
                               MOVE "Y" TO WS-ACCT-BAD
                           ELSE
                               PERFORM VARYING WS-ACCT-POS
                                   FROM 1 BY 1
                                   UNTIL WS-ACCT-POS > WS-ACCT-LEN
                                       OR WS-ACCT-BAD = "Y"
                                   MOVE WS-ACCOUNT-STR(WS-ACCT-POS:1)
                                       TO WS-ACCT-CH
                                   IF WS-ACCT-CH < "0"
                                       OR WS-ACCT-CH > "9"
                                       MOVE "Y" TO WS-ACCT-BAD
                                   END-IF
                               END-PERFORM
                           END-IF
                       END-IF
                       IF WS-ACCT-BAD = "Y"
                           DISPLAY "Error: --account must be a "
                               "non-negative integer" UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                       MOVE FUNCTION NUMVAL(
                           WS-ACCOUNT-STR(1:WS-ACCT-LEN))
                           TO WS-ACCT-NUM
                       IF WS-ACCT-NUM > 9999
                           DISPLAY "Error: --account index out of range"
                               UPON SYSERR
                           MOVE 1 TO RETURN-CODE
                           STOP RUN
                       END-IF
                       MOVE WS-ACCT-NUM TO WS-ACCOUNT-INDEX
                   WHEN "--json"
                       MOVE "1" TO WS-LOG-JSON
                   WHEN "-f"
                   WHEN "--follow"
                       MOVE "1" TO WS-LOG-FOLLOW
                   WHEN OTHER
      *> --cursor-file=PATH (empty value keeps our default cursor);
      *> bare positional source (paas logs api); unknown flags ignored
                       IF WS-LOG-ARG(1:14) = "--cursor-file="
                           MOVE SPACES TO WS-LOG-CURSOR
                           MOVE WS-LOG-ARG(15:) TO WS-LOG-CURSOR
                       ELSE
                           IF WS-LOG-ARG(1:1) NOT = "-"
                               MOVE WS-LOG-ARG TO WS-LOG-SRC
                           END-IF
                       END-IF
               END-EVALUATE
           END-PERFORM.

      *> -p and -k together skip resolution; otherwise our usual chain
           IF WS-PUBLIC-KEY = SPACES OR WS-SECRET-KEY = SPACES
               MOVE SPACES TO WS-PUBLIC-KEY WS-SECRET-KEY
           END-IF.
           PERFORM GET-CREDENTIALS.

           DISPLAY "UN_LSRC" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-SRC UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LLINES" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-LINES UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LSINCE" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-SINCE UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LSINCE_SET" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-SINCE-SET UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LGREP" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-GREP UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LLEVEL" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-LEVEL UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LJSON" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-JSON UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LFOLLOW" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-FOLLOW UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LCURSOR" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LOG-CURSOR UPON ENVIRONMENT-VALUE.

      *> Cursor: $HOME/.unsandbox/paas_log_cursor (shared by every SDK) or
      *> --cursor-file, unix seconds + newline, written atomically 0600
      *> (temp file in our dir + rename, symlinks refused) after a batch
      *> fetch and when a follow stream is stopped with Ctrl+C.
           MOVE SPACES TO WS-ROT-CMD.
           STRING
               "PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; "
               "while [ ""${PB%/}"" != ""$PB"" ]; do PB=${PB%/}; done"
               X"0A"
               "S=${UN_LSRC:-all}; case ""$S"" in all|api|portal) ;; "
               "pool/*) N=${S#pool/}"
               X"0A"
               "  case ""$N"" in ''|.|..|*[!A-Za-z0-9._-]*) echo ""Error: "
               "Invalid log source: $S"" >&2; exit 1;; esac;;"
               X"0A"
               "  *) echo ""Error: Invalid log source: $S"" >&2; exit 1;; "
               "esac"
               X"0A"
               "L=$(printf %s ""${UN_LLINES:-100}"" | sed -n "
               "'s/^[[:space:]]*\(-\{0,1\}[0-9]\{1,9\}\).*/\1/p')"
               X"0A"
               "[ -n ""$L"" ] || L=0; [ ""$L"" -lt 1 ] && L=1; [ ""$L"" -gt "
               "10000 ] && L=10000"
               X"0A"
               "CF=$UN_LCURSOR; [ -z ""$CF"" ] && [ -n ""$HOME"" ] && "
               "CF=$HOME/.unsandbox/paas_log_cursor"
               X"0A"
               "CD=; [ -z ""$CF"" ] || CD=$(dirname -- ""$CF"")"
               X"0A"
      *> Only our default cursor gets its parent created; a custom
      *> --cursor-file parent must already exist
               "wcur() { [ -n ""$CF"" ] || return 0"
               X"0A"
               "  if [ -z ""$UN_LCURSOR"" ]; then mkdir -p -- ""$CD"" "
               "&& chmod 700 -- ""$CD"" || return 0; fi"
               X"0A"
               "  [ ! -L ""$CF"" ] || return 0; T=$(mktemp "
               """$CD/.paas_log_cursor.XXXXXX"") || return 0"
               X"0A"
               "  chmod 600 -- ""$T"" && date +%s > ""$T"" && "
               "mv -f -- ""$T"" ""$CF"" || rm -f -- ""$T""; } 2>/dev/null"
               X"0A"
               "C0=; [ -n ""$CF"" ] && [ ! -L ""$CF"" ] && [ -f ""$CF"" ] && "
               "C0=$(head -n 1 -- ""$CF"" 2>/dev/null)"
               X"0A"
               "if [ ""$UN_LSINCE_SET"" = 1 ]; then SN=$UN_LSINCE; else "
               "SN=5m"
               X"0A"
               "  case ""$C0"" in ''|*[!0-9]*) ;; *) if [ ""$C0"" -gt 0 ] "
               "2>/dev/null; then"
               X"0A"
               "    A=$(( $(date +%s) - C0 )); [ ""$A"" -lt 5 ] && A=5; "
               "SN=""${A}s""; fi;; esac; fi"
               X"0A"
               "q() { [ -n ""$2"" ] || return 0; V=$(jq -rn --arg v ""$2"" "
               "'$v|@uri') || exit 1; Q=""${Q:+$Q&}$1=$V""; }"
               X"0A"
               "sig() { printf %s ""$1:GET:$2:"" | sh -c ""$UNSB_HMAC""; }"
               X"0A"
               "W=$(mktemp -d) || exit 1; trap 'rm -rf ""$W""' EXIT; "
               "HF=""$W/h""; BF=""$W/b"""
               X"0A"
               "cred() { sh -c ""$UNSB_PAYERR"" _ ""$1"" ""$HF"" < ""$BF"" && "
               "return 0"
               X"0A"
               "  [ ""$1"" = 429 ] || echo ""  Visit $PB/buy-credit"" >&2; "
               "exit 1; }"
               X"0A"
               "E() { jq -r '.error // .message // empty' ""$BF"" "
               "2>/dev/null; }"
               X"0A"
               "F='if type == ""object"" then (if .source != null then "
               "((.source|tostring) as $s | $s + ("" "" * ([12 - "
               "($s|length), 0] | max)) + "" "") else """" end) + ((.line "
               "// """")|tostring) elif type == ""string"" then . else "
               "tostring end'"
               X"0A"
               "if [ ""$UN_LFOLLOW"" != 1 ]; then P=""/logs/$S""; Q="
               X"0A"
               "  q lines ""$L""; q since ""$SN""; q grep ""$UN_LGREP""; q "
               "level ""$UN_LLEVEL"""
               X"0A"
               "  TS=$(date +%s); SG=$(sig ""$TS"" ""$P"")"
               X"0A"
               "  C=$(UNSB_TS=""$TS"" UNSB_SIG=""$SG"" sh -c ""$UNSB_HDR"" | "
               "curl -s --connect-timeout 30 --max-time 120 -K - -D "
               """$HF"" -o ""$BF"" -w '%{http_code}' \"
               X"0A"
               "    ""$PB$P${Q:+?$Q}"") || { echo ""Error: Network error "
               "fetching logs (curl exit $?)"" >&2; exit 1; }"
               X"0A"
               "  if [ ""$C"" != 200 ]; then case ""$C"" in 402|403|429) "
               "cred ""$C"";; esac; R=$(E)"
               X"0A"
               "    case ""$C"" in 401) echo ""Error: HTTP 401 — "
               "authentication failed${R:+ ($R)}"" >&2;;"
               X"0A"
               "      403) echo ""Error: HTTP 403 — forbidden (log "
               "access not enabled for this key)"" >&2;;"
               X"0A"
               "      *) echo ""Error: HTTP $C${R:+ — $R}"" >&2;; esac; "
               "exit 1; fi"
               X"0A"
               "  wcur; if [ ""$UN_LJSON"" = 1 ]; then cat ""$BF""; echo; "
               "exit 0; fi"
               X"0A"
               "  jq -e '.lines | type == ""array""' ""$BF"" >/dev/null "
               "2>&1 || { echo ""Error: Invalid response format"" >&2; "
               "exit 1; }"
               X"0A"
               "  jq -r "".lines[] | $F"" ""$BF""; exit; fi"
               X"0A"
               "P=""/logs/$S/stream""; DL=2; LR=0; LID=; CR=$(printf '\r')"
               X"0A"
               "echo ""Streaming $S logs... (Ctrl+C to stop)"" >&2"
               X"0A"
               "trap 'wcur; echo >&2; echo ""Stream stopped."" >&2; exit "
               "0' INT"
               X"0A"
               "while :; do Q=; q grep ""$UN_LGREP""; q level ""$UN_LLEVEL"""
               X"0A"
               "  if [ ""$LR"" -gt 0 ]; then G=$(( $(date +%s) - LR + 5 "
               ")); [ ""$G"" -lt 10 ] && G=10; q since ""${G}s""; fi"
               X"0A"
               "  q since_id ""$LID""; set --; [ -z ""$LID"" ] || set -- -H "
               """Last-Event-ID: $LID"""
               X"0A"
               "  : > ""$HF""; : > ""$BF""; rm -f ""$W/t""; ST=$(date +%s); "
               "SG=$(sig ""$ST"" ""$P"")"
               X"0A"
               "  UNSB_TS=""$ST"" UNSB_SIG=""$SG"" sh -c ""$UNSB_HDR"" | "
               "curl -s -N --connect-timeout 30 -y 120 -Y 1 -K - -D ""$HF"" "
               "-H ""Accept: text/event-stream"" ""$@"" \"
               X"0A"
               "    ""$PB$P${Q:+?$Q}"" 2>/dev/null | while IFS= read -r "
               "LN || [ -n ""$LN"" ]; do LN=${LN%""$CR""}"
               X"0A"
               "    case ""$LN"" in 'id:'*) V=${LN#id:}; printf %s ""${V# "
               "}"" > ""$W/i"";;"
               X"0A"
               "      'data:'*) D=${LN#data:}; D=${D# }; [ ""$D"" = "
               ":keepalive ] && continue; date +%s > ""$W/t"""
               X"0A"
               "        printf %s ""$D"" | jq -r ""if type == \""object\"" "
               "and has(\""line\"") then $F elif type == \""object\"" then "
               "empty else error end"" 2>/dev/null || printf '%s\n' "
               """$D"";;"
               X"0A"
               "      ''|:*|'event:'*|'retry:'*) ;; *) printf '%s\n' "
               """$LN"" >> ""$BF"";; esac; done"
               X"0A"
               "  [ -s ""$W/t"" ] && LR=$(cat ""$W/t""); [ -s ""$W/i"" ] && "
               "LID=$(cat ""$W/i"")"
               X"0A"
               "  C=$(tr -d '\r' < ""$HF"" | sed -n 's/^HTTP\/[0-9.]* "
               "\([0-9][0-9]*\).*/\1/p' | tail -n 1)"
               X"0A"
               "  case ""${C:-000}"" in 401|403) cred ""$C""; echo ""Error: "
               "HTTP $C (auth failed)"" >&2; exit 1;;"
               X"0A"
               "    402) cred ""$C""; exit 1;; 429) ;; 4??) R=$(E); echo "
               """Error: HTTP $C${R:+ — $R}"" >&2; exit 1;; esac"
               X"0A"
               "  [ ""$(( $(date +%s) - ST ))"" -gt 30 ] && DL=2"
               X"0A"
               "  sleep ""$DL""; DL=$(( DL * 2 )); [ ""$DL"" -gt 30 ] && "
               "DL=30"
               X"0A"
               "done"
               X"0A"
               DELIMITED BY SIZE INTO WS-ROT-CMD
           END-STRING.
           CALL "SYSTEM" USING WS-ROT-CMD
               RETURNING WS-EXIT-CODE.
      *> SYSTEM hands back the raw wait status (exit code * 256)
           IF WS-EXIT-CODE > 255
               DIVIDE WS-EXIT-CODE BY 256 GIVING WS-EXIT-CODE
           END-IF.
           MOVE WS-EXIT-CODE TO RETURN-CODE.

       PAAS-NEXT-VAL.
      *> Next argument as an option value; WS-LOG-HAS = "N" past our end
           MOVE SPACES TO WS-LOG-VAL.
           MOVE "Y" TO WS-LOG-HAS.
           ACCEPT WS-LOG-VAL FROM ARGUMENT-VALUE
               ON EXCEPTION MOVE "N" TO WS-LOG-HAS
           END-ACCEPT.

       PAAS-LOGS-HELP.
           DISPLAY "Usage: un.cob paas logs [options]" UPON SYSERR.
           DISPLAY " " UPON SYSERR.
           DISPLAY "Fetch or stream PaaS production logs." UPON SYSERR.
           DISPLAY " " UPON SYSERR.
           DISPLAY "Sources:" UPON SYSERR.
           DISPLAY "  --all              All sources (default)" UPON SYSERR.
           DISPLAY "  --api              API server logs" UPON SYSERR.
           DISPLAY "  --portal           Portal server logs" UPON SYSERR.
           DISPLAY "  --pool NODE        Pool node logs (e.g., cammy, ai)"
               UPON SYSERR.
           DISPLAY "  --source SOURCE    Source string (api, portal, "
               "pool/cammy, all)" UPON SYSERR.
           DISPLAY " " UPON SYSERR.
           DISPLAY "Options:" UPON SYSERR.
           DISPLAY "  --lines N, -n N    Number of lines (default: 100, "
               "max: 10000)" UPON SYSERR.
           DISPLAY "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, "
               "1d (default: 5m)" UPON SYSERR.
           DISPLAY "  --grep PATTERN     Filter log lines by pattern"
               UPON SYSERR.
           DISPLAY "  --level LVL, -l    Min log level: debug, info, "
               "notice, warning, err, crit" UPON SYSERR.
           DISPLAY "  --follow, -f       Follow logs in real-time "
               "(Ctrl+C to stop)" UPON SYSERR.
           DISPLAY "  --json             Output raw JSON response"
               UPON SYSERR.
           DISPLAY "  --cursor-file PATH Cursor file (default: "
               "~/.unsandbox/paas_log_cursor)" UPON SYSERR.
           DISPLAY "  -p KEY             Public key" UPON SYSERR.
           DISPLAY "  -k KEY             Secret key" UPON SYSERR.
           DISPLAY "  -h                 Show this help" UPON SYSERR.
           DISPLAY " " UPON SYSERR.
           DISPLAY "Requires a partner API key with log access enabled."
               UPON SYSERR.

       EXPORT-REQUEST-ENV.
      *> Every user-supplied value (ids, names, file paths, env lines,
      *> bootstrap, ports, ...) reaches our request scripts through the
      *> environment and is referenced there double-quoted ("$UN_ID").
      *> Nothing dynamic is spliced into script text, so quotes, $( ) or
      *> ; inside an argument can never run as shell code.
           DISPLAY "UN_ID" UPON ENVIRONMENT-NAME.
           DISPLAY WS-ID UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_TARGET" UPON ENVIRONMENT-NAME.
           DISPLAY WS-ENV-TARGET UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_FILE" UPON ENVIRONMENT-NAME.
           DISPLAY WS-FILENAME UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_ARTIFACTS" UPON ENVIRONMENT-NAME.
           DISPLAY WS-ARTIFACTS UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_NETWORK" UPON ENVIRONMENT-NAME.
           DISPLAY WS-NETWORK UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_OUT_DIR" UPON ENVIRONMENT-NAME.
           DISPLAY WS-OUT-DIR UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_LANG" UPON ENVIRONMENT-NAME.
           DISPLAY WS-LANGUAGE UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_FILES" UPON ENVIRONMENT-NAME.
           DISPLAY WS-INPUT-FILES UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_FILE_PATHS" UPON ENVIRONMENT-NAME.
           DISPLAY WS-INPUT-FILE-PATHS UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_ENVS" UPON ENVIRONMENT-NAME.
           DISPLAY WS-SVC-ENVS UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_ENV_FILE" UPON ENVIRONMENT-NAME.
           DISPLAY WS-SVC-ENV-FILE UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_BOOTSTRAP" UPON ENVIRONMENT-NAME.
           DISPLAY WS-BOOTSTRAP UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_BOOT_FILE" UPON ENVIRONMENT-NAME.
           DISPLAY WS-BOOTSTRAP-FILE UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_NAME" UPON ENVIRONMENT-NAME.
           DISPLAY WS-NAME UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_PORTS" UPON ENVIRONMENT-NAME.
           DISPLAY WS-PORTS UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_DOMAINS" UPON ENVIRONMENT-NAME.
           DISPLAY WS-DOMAINS UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_SVC_TYPE" UPON ENVIRONMENT-NAME.
           DISPLAY WS-SERVICE-TYPE UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_UOD" UPON ENVIRONMENT-NAME.
           DISPLAY WS-UNFREEZE-ON-DEMAND UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_UOD_ENABLED" UPON ENVIRONMENT-NAME.
           DISPLAY WS-UOD-ENABLED UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_SRC_TYPE" UPON ENVIRONMENT-NAME.
           DISPLAY WS-IMAGE-SOURCE-TYPE UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_VIS" UPON ENVIRONMENT-NAME.
           DISPLAY WS-IMAGE-VISIBILITY UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_IMG_FILTER" UPON ENVIRONMENT-NAME.
           DISPLAY WS-IMAGE-FILTER UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_IMG_ACT" UPON ENVIRONMENT-NAME.
           DISPLAY WS-IMAGE-ACTION UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_IMG_KEY" UPON ENVIRONMENT-NAME.
           DISPLAY WS-IMAGE-KEY UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_IMG_DESC" UPON ENVIRONMENT-NAME.
           DISPLAY WS-IMAGE-DESC UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_TYPE" UPON ENVIRONMENT-NAME.
           DISPLAY WS-TYPE UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_SHELL" UPON ENVIRONMENT-NAME.
           DISPLAY WS-SHELL UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_MULTIPLEXER" UPON ENVIRONMENT-NAME.
           DISPLAY WS-MULTIPLEXER UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_HOT" UPON ENVIRONMENT-NAME.
           DISPLAY WS-HOT UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_OS" UPON ENVIRONMENT-NAME.
           DISPLAY WS-TARGET-OS UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_VCPU" UPON ENVIRONMENT-NAME.
           DISPLAY WS-VCPU UPON ENVIRONMENT-VALUE.
           DISPLAY "UN_EXEC_CMD" UPON ENVIRONMENT-NAME.
           DISPLAY WS-EXEC-CMD UPON ENVIRONMENT-VALUE.

       RUN-SYSTEM-CMD.
      *> Run WS-CURL-CMD through /bin/sh and propagate its exit status.
      *> SYSTEM hands back the raw wait status (exit code * 256).
      *> Any script that splices $UN_ID / $UN_TARGET into a /jobs/,
      *> /sessions/, /services/, /snapshots/ or /images/ path has that
      *> id checked first; an invalid id exits 1 with no request sent.
           MOVE 0 TO WS-PID-HITS.
           INSPECT WS-CURL-CMD TALLYING WS-PID-HITS FOR ALL "$UN_ID".
           IF WS-PID-HITS > 0
               MOVE WS-ID TO WS-PID-VAL
               PERFORM VALIDATE-PATH-ID
           END-IF.
           MOVE 0 TO WS-PID-HITS.
           INSPECT WS-CURL-CMD TALLYING WS-PID-HITS FOR ALL "$UN_TARGET".
           IF WS-PID-HITS > 0
               MOVE WS-ENV-TARGET TO WS-PID-VAL
               PERFORM VALIDATE-PATH-ID
           END-IF.
           PERFORM EXPORT-REQUEST-ENV.
           CALL "SYSTEM" USING WS-CURL-CMD
               RETURNING WS-EXIT-CODE.
           IF WS-EXIT-CODE > 255
               DIVIDE WS-EXIT-CODE BY 256 GIVING WS-EXIT-CODE
           END-IF.
           MOVE WS-EXIT-CODE TO RETURN-CODE.
      *> STRING never blanks the rest of its target: clear our command so
      *> it cannot trail into the next one built here
           MOVE SPACES TO WS-CURL-CMD.

       VALIDATE-PATH-ID.
      *> Reject a resource id (in WS-PID-VAL) that is empty, longer than
      *> 256 chars, contains "..", or has any char outside [A-Za-z0-9._-]
      *> before it is interpolated into a URL path segment.
           MOVE "N" TO WS-PID-BAD.
           IF WS-PID-VAL = SPACES
               MOVE "Y" TO WS-PID-BAD
               MOVE 0 TO WS-PID-LEN
           ELSE
               MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-PID-VAL TRAILING))
                   TO WS-PID-LEN
           END-IF.
           IF WS-PID-LEN > 256
               MOVE "Y" TO WS-PID-BAD
           END-IF.
           IF WS-PID-BAD = "N"
               MOVE 0 TO WS-PID-HITS
               INSPECT WS-PID-VAL(1:WS-PID-LEN)
                   TALLYING WS-PID-HITS FOR ALL ".."
               IF WS-PID-HITS > 0
                   MOVE "Y" TO WS-PID-BAD
               END-IF
           END-IF.
           IF WS-PID-BAD = "N"
               PERFORM VARYING WS-PID-I FROM 1 BY 1
                   UNTIL WS-PID-I > WS-PID-LEN OR WS-PID-BAD = "Y"
                   MOVE WS-PID-VAL(WS-PID-I:1) TO WS-PID-CH
                   IF NOT ((WS-PID-CH >= "A" AND WS-PID-CH <= "Z")
                       OR (WS-PID-CH >= "a" AND WS-PID-CH <= "z")
                       OR (WS-PID-CH >= "0" AND WS-PID-CH <= "9")
                       OR WS-PID-CH = "." OR WS-PID-CH = "_"
                       OR WS-PID-CH = "-")
                       MOVE "Y" TO WS-PID-BAD
                   END-IF
               END-PERFORM
           END-IF.
           IF WS-PID-BAD = "Y"
               DISPLAY "Error: invalid resource id (must be 1-256 chars "
                   "of [A-Za-z0-9._-], no '..')" UPON SYSERR
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF.
