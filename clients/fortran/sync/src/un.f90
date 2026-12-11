! PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
!
! This is free public domain software for the public good of a permacomputer hosted
! at permacomputer.com - an always-on computer by the people, for the people. One
! which is durable, easy to repair, and distributed like tap water for machine
! learning intelligence.
!
! The permacomputer is community-owned infrastructure optimized around four values:
!
!   TRUTH    - First principles, math & science, open source code freely distributed
!   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
!   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
!   LOVE     - Be yourself without hurting others, cooperation through natural law
!
! This software contributes to that vision by enabling code execution across 42+
! programming languages through a unified interface, accessible to all. Code is
! seeds to sprout on any abandoned technology.
!
! Learn more: https://www.permacomputer.com
!
! Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
! software, either in source code form or as a compiled binary, for any purpose,
! commercial or non-commercial, and by any means.
!
! NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
!
! That said, our permacomputer's digital membrane stratum continuously runs unit,
! integration, and functional tests on all of it's own software - with our
! permacomputer monitoring itself, repairing itself, with minimal human in the
! loop guidance. Our agents do their best.
!
! Copyright 2025 TimeHexOn & foxhop & russell@unturf
! https://www.timehexon.com
! https://www.foxhop.net
! https://www.unturf.com/software


!==============================================================================
! unsandbox SDK for Fortran - Execute code in secure sandboxes
! https://unsandbox.com | https://api.unsandbox.com/openapi
!
! Library Usage:
!   use unsandbox_sdk
!
!   type(unsandbox_client) :: client
!   type(execution_result) :: result
!   integer :: status
!
!   ! Initialize client (loads credentials from environment)
!   call client%init(status)
!
!   ! Execute code synchronously
!   call client%execute("python", 'print("Hello")', result, status)
!   print *, trim(result%stdout)
!
!   ! Execute code asynchronously
!   call client%execute_async("python", code, job_id, status)
!   call client%wait(job_id, result, status)
!
! CLI Usage:
!   ./un script.py
!   ./un session [options]
!   ./un service [options]
!   ./un key [--buy-credit]   (buy credit)
!
! Authentication (in priority order):
!   1. --account N flag -> accounts.csv row N (bypasses env vars)
!   2. Environment variables: UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY
!   3. Config file: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT)
!   4. ./accounts.csv row 0
!   5. Legacy: UNSANDBOX_API_KEY (deprecated)
!
! Compile:
!   gfortran -o un un.f90
!
!==============================================================================

!------------------------------------------------------------------------------
! Module: unsandbox_sdk
! Description: Unsandbox API client library for Fortran
!
! This module provides a type-safe interface to the unsandbox API for
! executing code in secure sandboxes. Due to Fortran's limited HTTP/JSON
! support, this implementation uses shell commands (curl/jq) for API calls.
!
! Types:
!   unsandbox_client   - Main client class with stored credentials
!   execution_result   - Result from code execution
!   job_info           - Information about an async job
!
! Functions:
!   execute            - Execute code synchronously
!   execute_async      - Execute code asynchronously, returns job_id
!   get_job            - Get status of an async job
!   wait               - Wait for async job completion
!   cancel_job         - Cancel a running job
!   list_jobs          - List all active jobs
!   run                - Execute code with shebang auto-detection
!   run_async          - Execute with auto-detection, returns job_id
!   image              - Generate image from text prompt
!   languages          - Get list of supported languages
!
!------------------------------------------------------------------------------
module unsandbox_sdk
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    implicit none
    private

    ! Export public types and procedures
    public :: unsandbox_client
    public :: execution_result
    public :: job_info
    public :: get_credentials
    public :: sign_request
    public :: detect_language
    public :: api_base_url
    public :: set_env
    public :: valid_path_id
    public :: validate_path_id
    public :: validate_strict_ports
    public :: service_fork
    public :: service_cron_get
    public :: service_cron_set
    public :: service_cron_sync
    public :: service_cron_clear
    public :: parse_max_unattended_str
    public :: normalize_os

    ! API configuration
    ! Default API base; override with UNSANDBOX_API_URL (see api_base_url())
    character(len=*), parameter, public :: API_BASE = 'https://api.unsandbox.com'

    ! SDK version (kept in sync with VERSION by scripts/set-version.sh)
    character(len=*), parameter, public :: SDK_VERSION = '4.4.0'

    ! Request signing helper (POSIX sh). Every request command pipes
    ! "ts:METHOD:path:body" into `sh -c "$UNSB_HMAC"`, which prints the hex
    ! HMAC-SHA256 keyed by $UNSB_SK. Key and helper reach the shell through the
    ! environment (export_signing_env), never a command line: ps shows argv to
    ! every user, the environment only to the owner. HMAC from plain SHA-256:
    ! sha256((K^opad) || sha256((K^ipad) || msg)), K zero-padded to 64 bytes.
    character(len=*), parameter :: HMAC_SH = &
        'S=sha256sum; command -v sha256sum >/dev/null 2>&1 || S="openssl dgst -sha256 -r"; ' // &
        'if [ ${#UNSB_SK} -gt 64 ]; then kb=$(printf %s "$UNSB_SK" | $S | cut -c1-64 | sed "s/../0x& /g"); ' // &
        'else kb=$(printf %s "$UNSB_SK" | od -An -v -tu1); fi; ip=; op=; n=0; ' // &
        'for c in $kb; do v=$((c^54)); ip="$ip\\$((v>>6))$((v>>3&7))$((v&7))"; ' // &
        'v=$((c^92)); op="$op\\$((v>>6))$((v>>3&7))$((v&7))"; n=$((n+1)); done; ' // &
        'while [ $n -lt 64 ]; do ip="$ip\\066"; op="$op\\134"; n=$((n+1)); done; ' // &
        'ih=$( { printf "$ip"; cat; } | $S | cut -c1-64 | sed "s/../0x& /g"); ' // &
        'x=; for c in $ih; do x="$x\\$((c>>6))$((c>>3&7))$((c&7))"; done; ' // &
        '{ printf "$op"; printf "$x"; } | $S | cut -c1-64'

    ! HTTP 402/429/credit-403 reporter (POSIX sh, mirrors C print_http_error).
    ! Exported as UNSB_PAYERR.
    ! Usage: printf %s "$BODY" | sh -c "$UNSB_PAYERR" _ CODE [HDRFILE]
    ! Reads the JSON body on stdin; for 402/429, and a 403 whose body says credit
    ! is required (credit_required / out_of_credit / payment_required /
    ! insufficient_credit error, or a buy_credit_url / fund.card_url / topup_url
    ! link), prints the formatted error to stderr and exits 1, otherwise exits 0.
    ! HDRFILE (curl -D) gives Retry-After.
    character(len=*), parameter :: PAYERR_SH = &
        'b=$(cat); case "$1" in 402|403|429) ;; *) exit 0;; esac; ' // &
        'J() { printf %s "$b" | jq -r "$1" 2>/dev/null; }; ' // &
        'm=$(J ''.message // .error // empty''); ' // &
        'u=$(J ''.buy_credit_url // .fund.card_url? // .topup_url // empty''); ' // &
        'e=$(J ''.error // empty''); ' // &
        'if [ "$1" = 403 ]; then case "$e" in ' // &
        'credit_required|out_of_credit|payment_required|insufficient_credit) ;; ' // &
        '*) [ -n "$u" ] || exit 0;; esac; fi; ' // &
        'if [ "$1" != 429 ]; then case "$e" in ' // &
        'out_of_credit) t=''Out of credit'';; deep_freeze) t=''Account in deep freeze'';; ' // &
        '*) t=''Payment required'';; esac; ' // &
        '[ "$1" = 403 ] && [ "$e" != out_of_credit ] && t=''Credit required''; ' // &
        'echo "Error: $t (HTTP $1)" >&2; ' // &
        '[ -z "$m" ] || echo "  $m" >&2; ' // &
        'else if [ -n "$m" ]; then echo "Error: Rate limit exceeded (HTTP 429): $m" >&2; ' // &
        'else echo ''Error: Too many requests (HTTP 429). Please wait and try again.'' >&2; fi; ' // &
        'r=; [ -n "$2" ] && [ -f "$2" ] && r=$(tr -d ''\r'' < "$2" | ' // &
        'sed -n ''s/^[Rr][Ee][Tt][Rr][Yy]-[Aa][Ff][Tt][Ee][Rr]:[[:space:]]*\([0-9][0-9]*\)[[:space:]]*$/\1/p'' ' // &
        '| tail -n 1); ' // &
        '[ -n "$r" ] || r=$(J ''(.retry_after_s // .retry_after // 0) | tonumber? // 0 | floor''); ' // &
        '[ "${r:-0}" -gt 0 ] 2>/dev/null && echo "  Retry after $r seconds." >&2; fi; ' // &
        '[ -z "$u" ] || echo "  Buy credit: $u" >&2; exit 1'

    ! Shared API request helper (POSIX sh). Exported as UNSB_CURL.
    ! Usage: R=$(sh -c "$UNSB_CURL" _ CURL_ARGS...) || exit 1
    ! Headers and body land in private mktemp files (no fixed /tmp paths), curl
    ! runs with -D "$HF" -w '%{http_code}', 402/429/credit-403 go through UNSB_PAYERR
    ! (Retry-After from $HF), other non-2xx print "Error: HTTP N" plus body to
    ! stderr. Prints the body on stdout and exits 0 only on 2xx; exits 1
    ! otherwise. Temp files are removed on every path (trap EXIT).
    ! Auth: callers set UNSB_TS / UNSB_SIG (and UNSB_OTP / UNSB_CH for sudo) in
    ! our environment; UNSB_HDR turns them into a private 0600 -K config, so no
    ! header value rides any argv. Bodies arrive on stdin (--data-binary @-).
    ! Any stray secret -H headers (Authorization, X-Timestamp, X-Signature, X-Sudo-*) are
    ! still pulled off curl's argv into a private 0600 -K config file (control chars
    ! stripped, backslash and double quote escaped, as in HDR_SH), so ps and
    ! /proc/PID/cmdline never show them; every other argument passes through.
    character(len=*), parameter :: CURL_SH = &
        'HF=$(mktemp) || exit 1; BF=$(mktemp) || { rm -f "$HF"; exit 1; }; ' // &
        'KF=$(umask 077; mktemp) || { rm -f "$HF" "$BF"; exit 1; }; ' // &
        'trap ''rm -f "$HF" "$BF" "$KF"'' EXIT; chmod 600 "$KF" || exit 1; ' // &
        '[ -z "$UNSB_SIG" ] || sh -c "$UNSB_HDR" >> "$KF" || exit 1; ' // &
        'p=; for a do shift; if [ -n "$p" ]; then p=; case "$a" in ' // &
        'Authorization:*|X-Timestamp:*|X-Signature:*|X-Sudo-*|' // &
        'authorization:*|x-timestamp:*|x-signature:*|x-sudo-*) ' // &
        'printf ''header = "%s"\n'' "$(printf %s "$a" | tr -d ''\000-\037\177'' | ' // &
        'sed ''s/[\\"]/\\&/g'')" >> "$KF" || exit 1;; ' // &
        '*) set -- "$@" -H "$a";; esac; continue; fi; ' // &
        'case "$a" in -H|--header) p=1;; *) set -- "$@" "$a";; esac; done; ' // &
        '[ -z "$p" ] || set -- "$@" -H; ' // &
        'C=$(curl -s --connect-timeout 30 --max-time 120 -K "$KF" -D "$HF" -o "$BF" -w ''%{http_code}'' "$@") || ' // &
        '{ e=$?; echo "Error: request failed (curl exit $e)" >&2; exit 1; }; ' // &
        'sh -c "$UNSB_PAYERR" _ "$C" "$HF" < "$BF" || exit 1; ' // &
        'case "$C" in 2??) cat "$BF";; ' // &
        '*) echo "Error: HTTP $C" >&2; cat "$BF" >&2; echo >&2; exit 1;; esac'

    ! Curl config for our auth (and sudo) headers (POSIX sh). Exported as UNSB_HDR.
    ! Usage: UNSB_TS=TS UNSB_SIG=SIG [UNSB_OTP=OTP UNSB_CH=CHALLENGE] sh -c "$UNSB_HDR" | curl -K - ...
    ! Values come from our environment, never from sh's argv.
    ! Keeps our public key, signature, OTP and challenge off curl's argv (ps shows
    ! argv to every user). Each value loses control chars and gets backslash and double
    ! quote escaped for curl's quoted config syntax; empty values are left out.
    character(len=*), parameter :: HDR_SH = &
        'q() { printf %s "$1" | tr -d ''\000-\037\177'' | sed ''s/[\\"]/\\&/g''; }; ' // &
        'h() { [ -z "$2" ] || printf ''header = "%s: %s"\n'' "$1" "$(q "$2")"; }; ' // &
        'h Authorization "Bearer $UN_PK"; h X-Timestamp "$UNSB_TS"; h X-Signature "$UNSB_SIG"; ' // &
        'h X-Sudo-OTP "$UNSB_OTP"; h X-Sudo-Challenge "$UNSB_CH"'

    ! Artifact saver (POSIX sh). Exported as UNSB_SAVEART.
    ! Usage: sh -c "$UNSB_SAVEART" _ RESULT_JSON_FILE OUT_DIR
    ! Writes each .artifacts[] entry (content_base64, else content) as
    ! OUT_DIR/<filename>. A filename must be a plain basename: not empty, "."
    ! or "..", no leading "-", no "/" or "\", no control chars (0x00-0x1f,
    ! 0x7f), <= 255 UTF-8 bytes. Symlink (or directory) targets are refused;
    ! each file lands via mktemp + mv with mode 0700 and "Saved: <path>" goes to
    ! stderr. Exits 1 if any artifact failed.
    character(len=*), parameter :: SAVEART_SH = &
        'R=$1; O=${2:-.}; case "$O" in -*) O="./$O";; esac; ' // &
        'N=$(jq -r ''(.artifacts // .result.artifacts // []) | length'' "$R" 2>/dev/null) || N=0; ' // &
        'case "$N" in ''''|*[!0-9]*) N=0;; esac; [ "$N" -gt 0 ] || exit 0; ' // &
        'if [ ! -e "$O" ]; then mkdir -p -- "$O" || ' // &
        '{ echo "Error: cannot create artifact directory: $O" >&2; exit 1; }; ' // &
        'elif [ ! -d "$O" ]; then echo "Error: artifact output path is not a directory: $O" >&2; exit 1; fi; ' // &
        'F=0; I=0; while [ "$I" -lt "$N" ]; do ' // &
        'V=$(jq -r --argjson i "$I" ''(.artifacts // .result.artifacts)[$i].filename | ' // &
        'if type == "string" and . != "" and ' // &
        '. != "." and . != ".." and (startswith("-") | not) and (utf8bytelength <= 255) and ' // &
        '(explode | all(. > 31 and . != 127 and . != 47 and . != 92)) then "ok:" + . else "bad" end'' ' // &
        '"$R" 2>/dev/null); ' // &
        'B=$(jq -r --argjson i "$I" ''(.artifacts // .result.artifacts)[$i] | ' // &
        '.content_base64 // .content // empty'' "$R" 2>/dev/null); ' // &
        'I=$((I + 1)); case "$V" in ok:*) FN=${V#ok:};; *) FN=;; esac; ' // &
        'case "$FN" in ''''|.|..|-*|*/*|*\\*) echo "Warning: skipping artifact with unsafe filename" >&2; ' // &
        'F=$((F + 1)); continue;; esac; ' // &
        'if [ -z "$B" ]; then echo "Warning: skipping artifact $FN with no content" >&2; F=$((F + 1)); continue; fi; ' // &
        'T="$O/$FN"; if [ -L "$T" ] || [ -d "$T" ]; then ' // &
        'echo "Error: refusing to write artifact through symlink or directory: $T" >&2; F=$((F + 1)); continue; fi; ' // &
        'TMP=$(mktemp "$O/.un-artifact.XXXXXX") || { F=$((F + 1)); continue; }; ' // &
        'if printf ''%s'' "$B" | base64 -d > "$TMP" 2>/dev/null && chmod 700 "$TMP" && mv -f -- "$TMP" "$T"; then ' // &
        'echo "Saved: $T" >&2; else rm -f -- "$TMP"; echo "Error: could not write artifact: $T" >&2; ' // &
        'F=$((F + 1)); fi; done; [ "$F" -eq 0 ]'
    ! Input file collector (POSIX sh). Exported as UNSB_FILES.
    ! Usage: sh -c "$UNSB_FILES" _ OUT_FILE
    ! Encodes $UN_FILES (basename) and $UN_FILE_PATHS (preserving relative path).
    character(len=*), parameter :: FILES_SH = &
        'FL=$1; rest="$UN_FILES,"; ' // &
        'while [ -n "$rest" ]; do f="${rest%%,*}"; rest="${rest#*,}"; ' // &
        '[ -n "$f" ] || continue; ' // &
        '[ -f "$f" ] && [ -r "$f" ] || { echo "Error: File not found: $f" >&2; exit 1; }; ' // &
        'base64 < "$f" | tr -d ''\n'' | jq -Rsc --arg n "$(basename -- "$f")" ' // &
        '''{filename: $n, content: .}'' >> "$FL" || exit 1; done; ' // &
        'rest="$UN_FILE_PATHS,"; ' // &
        'while [ -n "$rest" ]; do f="${rest%%,*}"; rest="${rest#*,}"; ' // &
        '[ -n "$f" ] || continue; ' // &
        '[ -f "$f" ] && [ -r "$f" ] || { echo "Error: File not found: $f" >&2; exit 1; }; ' // &
        'base64 < "$f" | tr -d ''\n'' | jq -Rsc --arg n "$f" ' // &
        '''{filename: $n, content: .}'' >> "$FL" || exit 1; done'
    character(len=*), parameter, public :: PORTAL_BASE = 'https://unsandbox.com'
    integer, parameter, public :: DEFAULT_TTL = 60
    integer, parameter, public :: DEFAULT_TIMEOUT = 300
    integer, parameter, public :: LANGUAGES_CACHE_TTL = 3600  ! 1 hour cache TTL

    !--------------------------------------------------------------------------
    ! Type: execution_result
    ! Description: Result from code execution
    !
    ! Fields:
    !   success    - Whether execution succeeded
    !   stdout     - Standard output from execution
    !   stderr     - Standard error from execution
    !   exit_code  - Exit code from execution
    !   job_id     - Job ID for async execution
    !   language   - Detected or specified language
    !   time_ms    - Execution time in milliseconds
    !--------------------------------------------------------------------------
    type :: execution_result
        logical :: success = .false.
        character(len=65536) :: stdout = ''
        character(len=65536) :: stderr = ''
        integer :: exit_code = 0
        character(len=256) :: job_id = ''
        character(len=64) :: language = ''
        integer :: time_ms = 0
    end type execution_result

    !--------------------------------------------------------------------------
    ! Type: job_info
    ! Description: Information about an async job
    !
    ! Fields:
    !   job_id     - Unique job identifier
    !   status     - Job status (pending, running, completed, failed, timeout, cancelled)
    !   language   - Programming language
    !   submitted  - Submission timestamp
    !--------------------------------------------------------------------------
    type :: job_info
        character(len=256) :: job_id = ''
        character(len=32) :: status = ''
        character(len=64) :: language = ''
        character(len=64) :: submitted = ''
    end type job_info

    !--------------------------------------------------------------------------
    ! Type: unsandbox_client
    ! Description: API client with stored credentials
    !
    ! Use the client class when making multiple API calls to avoid
    ! repeated credential resolution.
    !
    ! Example:
    !   type(unsandbox_client) :: client
    !   call client%init(status)
    !   call client%execute("python", code, result, status)
    !--------------------------------------------------------------------------
    type :: unsandbox_client
        character(len=256) :: public_key = ''
        character(len=256) :: secret_key = ''
        logical :: initialized = .false.
    contains
        procedure :: init => client_init
        procedure :: execute => client_execute
        procedure :: execute_async => client_execute_async
        procedure :: get_job => client_get_job
        procedure :: wait => client_wait
        procedure :: cancel_job => client_cancel_job
        procedure :: list_jobs => client_list_jobs
        procedure :: run => client_run
        procedure :: run_async => client_run_async
        procedure :: languages => client_languages
        procedure :: service_fork => client_service_fork
        procedure :: service_cron_get => client_service_cron_get
        procedure :: service_cron_set => client_service_cron_set
        procedure :: service_cron_sync => client_service_cron_sync
        procedure :: service_cron_clear => client_service_cron_clear
    end type unsandbox_client

    interface
        function c_setenv(name, value, overwrite) bind(C, name='setenv') result(rc)
            import :: c_char, c_int
            character(kind=c_char), dimension(*), intent(in) :: name, value
            integer(c_int), value :: overwrite
            integer(c_int) :: rc
        end function c_setenv

        function c_mkstemp(tmpl) bind(C, name='mkstemp') result(fd)
            import :: c_char, c_int
            character(kind=c_char), dimension(*), intent(inout) :: tmpl
            integer(c_int) :: fd
        end function c_mkstemp

        function c_close(fd) bind(C, name='close') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_close
    end interface

contains

    !--------------------------------------------------------------------------
    ! Function: api_base_url
    ! Description: API base URL from UNSANDBOX_API_URL (default API_BASE),
    !              trailing slashes stripped. Used for every API request.
    !--------------------------------------------------------------------------
    function api_base_url() result(base)
        character(len=1024) :: base
        integer :: ios, n

        call get_environment_variable('UNSANDBOX_API_URL', base, status=ios)
        if (ios /= 0 .or. len_trim(base) == 0) base = API_BASE
        n = len_trim(base)
        do while (n > 1 .and. base(n:n) == '/')
            base(n:n) = ' '
            n = n - 1
        end do
    end function api_base_url

    !--------------------------------------------------------------------------
    ! Subroutine: set_env
    ! Description: Export a variable to child shells. Secrets travel to helper
    !              shells this way, never on a command line (ps sees those).
    !--------------------------------------------------------------------------
    subroutine set_env(name, value)
        character(len=*), intent(in) :: name, value
        integer(c_int) :: rc

        rc = c_setenv(trim(name) // c_null_char, value // c_null_char, 1_c_int)
    end subroutine set_env

    !--------------------------------------------------------------------------
    ! Function: valid_path_id
    ! Description: True when id is safe to splice into a URL path segment
    !              (/jobs/ID, /sessions/ID, /services/ID, /snapshots/ID,
    !              /images/ID): 1..256 chars of [A-Za-z0-9._-], no "..".
    !--------------------------------------------------------------------------
    logical function valid_path_id(id)
        character(len=*), intent(in) :: id
        integer :: k, n
        character :: c

        valid_path_id = .false.
        n = len_trim(id)
        if (n < 1 .or. n > 256) return
        if (index(id(1:n), '..') > 0) return
        do k = 1, n
            c = id(k:k)
            if (.not. ((c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z') .or. &
                       (c >= '0' .and. c <= '9') .or. c == '.' .or. c == '_' .or. c == '-')) return
        end do
        valid_path_id = .true.
    end function valid_path_id

    !--------------------------------------------------------------------------
    ! Subroutine: validate_path_id
    ! Description: CLI guard: print a clean error and exit 1 when id is not a
    !              valid path segment (see valid_path_id).
    !--------------------------------------------------------------------------
    subroutine validate_path_id(id, what)
        character(len=*), intent(in) :: id, what
        integer :: n

        if (valid_path_id(id)) return
        n = min(len_trim(id), 64)
        if (n > 0) then
            write(0, '(5A)') 'Error: invalid ', trim(what), ' ID: "', id(1:n), &
                '" (1-256 chars of A-Z a-z 0-9 . _ -, no "..")'
        else
            write(0, '(3A)') 'Error: invalid ', trim(what), ' ID: empty'
        end if
        stop 1
    end subroutine validate_path_id

    !--------------------------------------------------------------------------
    ! Subroutine: export_request_env
    ! Description: Export our API base (UN_API) and public key (UN_PK) for a
    !              request script. Scripts reference every dynamic value as a
    !              double-quoted variable ("$UN_API", "$UN_PK", "$UN_JOB_ID",
    !              ...); nothing user-supplied is spliced into script text.
    !--------------------------------------------------------------------------
    subroutine export_request_env(public_key)
        character(len=*), intent(in) :: public_key

        call set_env('UN_API', trim(api_base_url()))
        call set_env('UN_PK', trim(public_key))
    end subroutine export_request_env

    !--------------------------------------------------------------------------
    ! Subroutine: normalize_os
    ! Description: Validate a target OS (linux or freebsd, any case) and
    !              return it lowercased. status = 1 for any other value,
    !              including an empty string. Sent as "os" only when given.
    !--------------------------------------------------------------------------
    subroutine normalize_os(value, normalized, status)
        character(len=*), intent(in) :: value
        character(len=*), intent(out) :: normalized
        integer, intent(out) :: status
        character(len=len(value)) :: low
        integer :: k, c

        low = value
        do k = 1, len(low)
            c = iachar(low(k:k))
            if (c >= 65 .and. c <= 90) low(k:k) = achar(c + 32)
        end do
        normalized = ''
        status = 1
        if (low == 'linux' .or. low == 'freebsd') then
            normalized = trim(low)
            status = 0
        end if
    end subroutine normalize_os

    !--------------------------------------------------------------------------
    ! Subroutine: load_csv_row
    ! Description: Load public_key,secret_key from a CSV file at row_index
    !              (0-based, skipping blank lines and '#' comments).
    !
    ! Arguments:
    !   csv_path   - Path to CSV file
    !   row_index  - Zero-based data row to read
    !   public_key - Output: public key (empty if not found)
    !   secret_key - Output: secret key (empty if not found)
    !--------------------------------------------------------------------------
    subroutine load_csv_row(csv_path, row_index, public_key, secret_key)
        character(len=*), intent(in)  :: csv_path
        integer,          intent(in)  :: row_index
        character(len=*), intent(out) :: public_key, secret_key
        character(len=1024) :: line
        integer :: unit_num, ios, data_index
        logical :: file_exists

        public_key = ''
        secret_key = ''
        data_index = 0

        inquire(file=trim(csv_path), exist=file_exists)
        if (.not. file_exists) return

        open(newunit=unit_num, file=trim(csv_path), status='old', action='read', iostat=ios)
        if (ios /= 0) return

        do
            read(unit_num, '(A)', iostat=ios) line
            if (ios /= 0) exit
            line = adjustl(line)
            if (len_trim(line) == 0) cycle
            if (line(1:1) == '#') cycle
            if (data_index == row_index) then
                call parse_csv_line(line, public_key, secret_key)
                close(unit_num)
                return
            end if
            data_index = data_index + 1
        end do
        close(unit_num)
    end subroutine load_csv_row

    !--------------------------------------------------------------------------
    ! Subroutine: get_credentials
    ! Description: Get API credentials from environment or config file
    !
    ! Priority order:
    !   1. account_index >= 0 -> accounts.csv row N (bypasses env vars)
    !   2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
    !   3. Config file (~/.unsandbox/accounts.csv row 0 or UNSANDBOX_ACCOUNT)
    !   4. ./accounts.csv row 0
    !   5. Legacy UNSANDBOX_API_KEY (deprecated)
    !
    ! Arguments:
    !   public_key    - Output: API public key
    !   secret_key    - Output: API secret key
    !   status        - Output: 0 on success, non-zero on error
    !   account_index - Optional input: if >= 0, load that CSV row directly
    !--------------------------------------------------------------------------
    subroutine get_credentials(public_key, secret_key, status, account_index, source_csv)
        character(len=*), intent(out) :: public_key, secret_key
        integer, intent(out) :: status
        integer, intent(in), optional :: account_index
        character(len=*), intent(out), optional :: source_csv

        call resolve_credentials(public_key, secret_key, status, account_index, source_csv)
        if (status == 0) then
            call export_signing_env(secret_key)
            call set_env('UN_PK', trim(public_key))
        end if
    end subroutine get_credentials

    !--------------------------------------------------------------------------
    ! Subroutine: export_signing_env
    ! Description: Hand the secret and the signing helper to child shells via
    !              the environment (UNSB_SK, UNSB_HMAC, UNSB_PAYERR, UNSB_CURL,
    !              UNSB_HDR, UNSB_SAVEART). See HMAC_SH, PAYERR_SH, CURL_SH,
    !              HDR_SH and SAVEART_SH.
    !--------------------------------------------------------------------------
    subroutine export_signing_env(secret_key)
        character(len=*), intent(in) :: secret_key

        call set_env('UNSB_SK', trim(secret_key))
        call set_env('UNSB_HMAC', HMAC_SH)
        call set_env('UNSB_PAYERR', PAYERR_SH)
        call set_env('UNSB_CURL', CURL_SH)
        call set_env('UNSB_HDR', HDR_SH)
        call set_env('UNSB_SAVEART', SAVEART_SH)
        call set_env('UNSB_FILES', FILES_SH)
    end subroutine export_signing_env

    !--------------------------------------------------------------------------
    ! Subroutine: resolve_credentials
    ! Description: Credential lookup behind get_credentials (priority above)
    !--------------------------------------------------------------------------
    subroutine resolve_credentials(public_key, secret_key, status, account_index, source_csv)
        character(len=*), intent(out) :: public_key, secret_key
        integer, intent(out) :: status
        integer, intent(in), optional :: account_index
        character(len=*), intent(out), optional :: source_csv   ! accounts.csv used, or ''
        character(len=1024) :: home_dir, accounts_path, api_key, acct_env
        integer :: ios, acct_idx, default_index

        status = 0
        public_key = ''
        secret_key = ''
        if (present(source_csv)) source_csv = ''

        ! Priority 1: account_index >= 0 -> load that CSV row (bypasses env vars)
        if (present(account_index)) then
            if (account_index >= 0) then
                acct_idx = account_index
                call get_environment_variable('HOME', home_dir, status=ios)
                if (ios == 0) then
                    accounts_path = trim(home_dir) // '/.unsandbox/accounts.csv'
                    call load_csv_row(accounts_path, acct_idx, public_key, secret_key)
                    if (len_trim(public_key) > 0) then
                        if (present(source_csv)) source_csv = accounts_path
                        return
                    end if
                end if
                call load_csv_row('accounts.csv', acct_idx, public_key, secret_key)
                if (len_trim(public_key) > 0) then
                    if (present(source_csv)) source_csv = 'accounts.csv'
                    return
                end if
                status = 1
                return
            end if
        end if

        ! Priority 2: Environment variables
        call get_environment_variable('UNSANDBOX_PUBLIC_KEY', public_key, status=ios)
        if (ios == 0 .and. len_trim(public_key) > 0) then
            call get_environment_variable('UNSANDBOX_SECRET_KEY', secret_key, status=ios)
            if (ios == 0 .and. len_trim(secret_key) > 0) then
                return
            end if
        end if

        ! Priority 3: ~/.unsandbox/accounts.csv (default row)
        call get_environment_variable('UNSANDBOX_ACCOUNT', acct_env, status=ios)
        if (ios == 0 .and. len_trim(acct_env) > 0) then
            read(acct_env, *, iostat=ios) default_index
            if (ios /= 0) default_index = 0
        else
            default_index = 0
        end if

        call get_environment_variable('HOME', home_dir, status=ios)
        if (ios == 0) then
            accounts_path = trim(home_dir) // '/.unsandbox/accounts.csv'
            call load_csv_row(accounts_path, default_index, public_key, secret_key)
            if (len_trim(public_key) > 0) then
                if (present(source_csv)) source_csv = accounts_path
                return
            end if
        end if

        ! Priority 4: ./accounts.csv
        call load_csv_row('accounts.csv', default_index, public_key, secret_key)
        if (len_trim(public_key) > 0) then
            if (present(source_csv)) source_csv = 'accounts.csv'
            return
        end if

        ! Priority 5: Legacy API key
        call get_environment_variable('UNSANDBOX_API_KEY', api_key, status=ios)
        if (ios == 0 .and. len_trim(api_key) > 0) then
            public_key = api_key
            secret_key = api_key
            return
        end if

        ! No credentials found
        status = 1
    end subroutine resolve_credentials

    !--------------------------------------------------------------------------
    ! Subroutine: parse_csv_line
    ! Description: Parse a CSV line into two fields
    !--------------------------------------------------------------------------
    subroutine parse_csv_line(line, field1, field2)
        character(len=*), intent(in) :: line
        character(len=*), intent(out) :: field1, field2
        integer :: comma_pos

        field1 = ''
        field2 = ''
        comma_pos = index(line, ',')
        if (comma_pos > 0) then
            field1 = line(1:comma_pos-1)
            field2 = line(comma_pos+1:)
            ! Only the 2nd field: later fields (labels) are not part of the secret
            comma_pos = index(field2, ',')
            if (comma_pos > 0) field2 = field2(1:comma_pos-1)
        end if
    end subroutine parse_csv_line

    !--------------------------------------------------------------------------
    ! Subroutine: sign_request
    ! Description: Generate HMAC-SHA256 signature for API request
    !
    ! Signature format: HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
    !
    ! Note: Signs in a child shell (HMAC_SH) due to Fortran limitations
    !
    ! Arguments:
    !   secret_key  - API secret key
    !   timestamp   - Unix timestamp as string
    !   method      - HTTP method (GET, POST, etc.)
    !   path        - API endpoint path
    !   body        - Request body (empty string if none)
    !   signature   - Output: Hex-encoded signature
    !--------------------------------------------------------------------------
    subroutine sign_request(secret_key, timestamp, method, path, body, signature)
        character(len=*), intent(in) :: secret_key, timestamp, method, path, body
        character(len=*), intent(out) :: signature
        character(len=22), parameter :: MSG_PAT = '/tmp/un-f90-msg-XXXXXX'
        character(len=22), parameter :: SIG_PAT = '/tmp/un-f90-sig-XXXXXX'
        character(kind=c_char) :: msg_buf(23), sig_buf(23)
        character(len=512) :: sign_path
        character(len=22) :: msg_file, sig_file
        integer(c_int) :: fd1, fd2, crc
        integer :: qpos, i, unit_num, ios, rc

        signature = ''
        qpos = index(path, '?')
        if (qpos > 0) then
            sign_path = path(1:qpos - 1)
        else
            sign_path = path
        end if

        do i = 1, 22
            msg_buf(i) = MSG_PAT(i:i)
            sig_buf(i) = SIG_PAT(i:i)
        end do
        msg_buf(23) = c_null_char
        sig_buf(23) = c_null_char

        fd1 = c_mkstemp(msg_buf)
        if (fd1 < 0_c_int) return
        crc = c_close(fd1)

        do i = 1, 22
            msg_file(i:i) = msg_buf(i)
        end do

        fd2 = c_mkstemp(sig_buf)
        if (fd2 < 0_c_int) then
            open(newunit=unit_num, file=msg_file, status='old', iostat=ios)
            if (ios == 0) close(unit_num, status='delete', iostat=ios)
            return
        end if
        crc = c_close(fd2)

        do i = 1, 22
            sig_file(i:i) = sig_buf(i)
        end do

        ! Write signing payload directly to owner-only mkstemp file (never argv)
        open(newunit=unit_num, file=msg_file, status='old', action='write', &
             access='stream', form='unformatted', iostat=ios)
        if (ios == 0) then
            write(unit_num, iostat=ios) trim(timestamp) // ':' // trim(method) // &
                ':' // trim(sign_path) // ':' // trim(body)
            close(unit_num, iostat=ios)
        end if

        if (ios == 0) then
            call export_signing_env(secret_key)
            call set_env('UN_MSG_FILE', msg_file)
            call set_env('UN_SIG_FILE', sig_file)
            call execute_command_line( &
                'sh -c "$UNSB_HMAC" < "$UN_MSG_FILE" > "$UN_SIG_FILE"', &
                wait=.true., exitstat=rc)
            if (rc == 0) then
                open(newunit=unit_num, file=sig_file, status='old', action='read', iostat=ios)
                if (ios == 0) then
                    read(unit_num, '(A)', iostat=ios) signature
                    close(unit_num, status='delete', iostat=ios)
                end if
            else
                open(newunit=unit_num, file=sig_file, status='old', iostat=ios)
                if (ios == 0) close(unit_num, status='delete', iostat=ios)
            end if
        else
            open(newunit=unit_num, file=sig_file, status='old', iostat=ios)
            if (ios == 0) close(unit_num, status='delete', iostat=ios)
        end if

        open(newunit=unit_num, file=msg_file, status='old', iostat=ios)
        if (ios == 0) close(unit_num, status='delete', iostat=ios)
    end subroutine sign_request

    !--------------------------------------------------------------------------
    ! Subroutine: detect_language
    ! Description: Detect programming language from file extension
    !
    ! Arguments:
    !   filename  - File path
    !   language  - Output: Detected language name
    !   status    - Output: 0 on success, 1 if unknown
    !--------------------------------------------------------------------------
    subroutine detect_language(filename, language, status)
        character(len=*), intent(in) :: filename
        character(len=*), intent(out) :: language
        integer, intent(out) :: status
        integer :: dot_pos, n, b
        character(len=16) :: ext

        status = 0
        language = 'unknown'

        ! Compound suffixes (.deno.ts, .dotnet.cs) win over our single
        ! extension, as in clients/c/src/un.c; our basename (after its last
        ! '/') must be longer than its suffix: x.deno.ts, not .deno.ts alone.
        ! Nested ifs: Fortran .and. does not short-circuit substrings.
        n = len_trim(filename)
        b = index(filename(1:n), '/', back=.true.)
        if (n - b > 8) then
            if (filename(n-7:n) == '.deno.ts') then
                language = 'deno'
                return
            end if
        end if
        if (n - b > 10) then
            if (filename(n-9:n) == '.dotnet.cs') then
                language = 'dotnet'
                return
            end if
        end if

        dot_pos = index(trim(filename), '.', back=.true.)
        if (dot_pos == 0) then
            status = 1
            return
        end if

        ext = filename(dot_pos:)

        ! Extension mapping
        select case (trim(ext))
            case ('.py')
                language = 'python'
            case ('.js', '.mjs', '.cjs')
                language = 'javascript'
            case ('.ts')
                language = 'typescript'
            case ('.rb')
                language = 'ruby'
            case ('.php')
                language = 'php'
            case ('.pl', '.pm')
                language = 'perl'
            case ('.raku', '.rakumod', '.p6', '.pl6')
                language = 'raku'
            case ('.sh', '.bash')
                language = 'bash'
            case ('.r', '.R')
                language = 'r'
            case ('.lua')
                language = 'lua'
            case ('.go')
                language = 'go'
            case ('.rs')
                language = 'rust'
            case ('.c')
                language = 'c'
            case ('.cpp', '.cc', '.cxx')
                language = 'cpp'
            case ('.java')
                language = 'java'
            case ('.kt', '.kts')
                language = 'kotlin'
            case ('.m')
                language = 'objc'
            case ('.cs')
                language = 'csharp'
            case ('.fs', '.fsx')
                language = 'fsharp'
            case ('.hs')
                language = 'haskell'
            case ('.ml')
                language = 'ocaml'
            case ('.clj')
                language = 'clojure'
            case ('.scm', '.ss')
                language = 'scheme'
            case ('.erl')
                language = 'erlang'
            case ('.ex', '.exs')
                language = 'elixir'
            case ('.jl')
                language = 'julia'
            case ('.d')
                language = 'd'
            case ('.nim')
                language = 'nim'
            case ('.zig')
                language = 'zig'
            case ('.v')
                language = 'v'
            case ('.cr')
                language = 'crystal'
            case ('.dart')
                language = 'dart'
            case ('.groovy')
                language = 'groovy'
            case ('.f', '.f90', '.f95', '.f03', '.f08')
                language = 'fortran'
            case ('.lisp', '.cl')
                language = 'commonlisp'
            case ('.lsp')
                language = 'lumbda'
            case ('.cob', '.cbl')
                language = 'cobol'
            case ('.tcl')
                language = 'tcl'
            case ('.awk')
                language = 'awk'
            case ('.pro', '.p')
                language = 'prolog'
            case ('.4th', '.forth', '.fth')
                language = 'forth'
            case ('.ps1')
                language = 'powershell'
            case default
                status = 1
        end select
    end subroutine detect_language

    !--------------------------------------------------------------------------
    ! Client methods
    !--------------------------------------------------------------------------

    !--------------------------------------------------------------------------
    ! Subroutine: client_init
    ! Description: Initialize client with credentials
    !
    ! Loads credentials from environment variables or config file.
    !
    ! Arguments:
    !   self    - Client instance
    !   status  - Output: 0 on success, non-zero on error
    !--------------------------------------------------------------------------
    subroutine client_init(self, status)
        class(unsandbox_client), intent(inout) :: self
        integer, intent(out) :: status

        call get_credentials(self%public_key, self%secret_key, status)
        if (status == 0) then
            self%initialized = .true.
        end if
    end subroutine client_init

    !--------------------------------------------------------------------------
    ! Subroutine: client_execute
    ! Description: Execute code synchronously and return results
    !
    ! Arguments:
    !   self        - Client instance
    !   language    - Programming language (python, javascript, etc.)
    !   code        - Source code to execute
    !   result      - Output: Execution result
    !   status      - Output: 0 on success, non-zero on error
    !   network     - Optional: Network mode (zerotrust/semitrusted)
    !   ttl         - Optional: Timeout in seconds
    !   vcpu        - Optional: vCPU count (1-8)
    !   target_os   - Optional: Target OS (linux or freebsd); omitted = API default
    !--------------------------------------------------------------------------
    subroutine client_execute(self, language, code, result, status, network, ttl, vcpu, target_os)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: language, code
        type(execution_result), intent(out) :: result
        integer, intent(out) :: status
        character(len=*), intent(in), optional :: network
        integer, intent(in), optional :: ttl, vcpu
        character(len=*), intent(in), optional :: target_os
        character(len=4096) :: cmd
        character(len=32) :: net_mode, os_val, ttl_str
        integer :: exec_ttl, exec_vcpu

        status = 0
        net_mode = 'zerotrust'
        exec_ttl = DEFAULT_TTL
        exec_vcpu = 1

        if (present(network)) net_mode = network
        if (present(ttl)) exec_ttl = ttl
        if (present(vcpu)) exec_vcpu = vcpu

        os_val = ''
        if (present(target_os)) then
            call normalize_os(target_os, os_val, status)
            if (status /= 0) then
                result%stderr = 'Invalid target_os (expected linux or freebsd)'
                return
            end if
        end if

        if (.not. self%initialized) then
            status = 1
            result%stderr = 'Client not initialized'
            return
        end if

        ! Code, language, network mode, ttl and os reach jq through the
        ! environment: source text can never close a quote or a heredoc
        write(ttl_str, '(I0)') exec_ttl
        call export_request_env(self%public_key)
        call set_env('UN_CODE', trim(code))
        call set_env('UN_LANG', trim(language))
        call set_env('UN_NET', trim(net_mode))
        call set_env('UN_TTL', trim(ttl_str))
        call set_env('UN_OS', trim(os_val))

        ! Build and execute shell command with HMAC auth
        write(cmd, '(40A)') &
            'BODY=$(printf %s "$UN_CODE" | jq -Rs --arg l "$UN_LANG" --arg n "$UN_NET" ', &
            '--argjson t "$UN_TTL" --arg os "$UN_OS" ''{language: $l, code: ., ', &
            'network_mode: $n, ttl: $t} + (if $os != "" then {os: $os} else {} end)'') || exit 1; ', &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:POST:/execute:$BODY" | sh -c "$UNSB_HMAC"); ', &
            'RESP=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/execute" ', &
            '-H "Content-Type: application/json" ', &
            '--data-binary @-) || exit 1; ', &
            'echo "$RESP" | jq -r ".stdout // .result.stdout // empty"; ', &
            'echo "$RESP" | jq -r ".stderr // .result.stderr // empty" >&2; ', &
            'echo "$RESP" | jq -r ".exit_code // .result.exit_code // 0"'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
        result%success = (status == 0)
        result%language = language
    end subroutine client_execute

    !--------------------------------------------------------------------------
    ! Subroutine: client_execute_async
    ! Description: Execute code asynchronously, returns job_id for polling
    !
    ! Arguments:
    !   self     - Client instance
    !   language - Programming language
    !   code     - Source code to execute
    !   job_id   - Output: Job ID for polling
    !   status   - Output: 0 on success, non-zero on error
    !   target_os - Optional: Target OS (linux or freebsd); omitted = API default
    !--------------------------------------------------------------------------
    subroutine client_execute_async(self, language, code, job_id, status, target_os)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: language, code
        character(len=*), intent(out) :: job_id
        integer, intent(out) :: status
        character(len=*), intent(in), optional :: target_os
        character(len=4096) :: cmd
        character(len=32) :: os_val

        status = 0
        job_id = ''

        os_val = ''
        if (present(target_os)) then
            call normalize_os(target_os, os_val, status)
            if (status /= 0) return
        end if

        if (.not. self%initialized) then
            status = 1
            return
        end if

        call export_request_env(self%public_key)
        call set_env('UN_CODE', trim(code))
        call set_env('UN_LANG', trim(language))
        call set_env('UN_OS', trim(os_val))

        write(cmd, '(40A)') &
            'BODY=$(printf %s "$UN_CODE" | jq -Rs --arg l "$UN_LANG" --arg os "$UN_OS" ', &
            '''{language: $l, code: .} + (if $os != "" then {os: $os} else {} end)'') || exit 1; ', &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:POST:/execute/async:$BODY" | sh -c "$UNSB_HMAC"); ', &
            'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/execute/async" ', &
            '-H "Content-Type: application/json" ', &
            '--data-binary @-) || exit 1; ', &
            'printf "%s\n" "$R" | jq -r ".job_id // empty"'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine client_execute_async

    !--------------------------------------------------------------------------
    ! Subroutine: client_get_job
    ! Description: Get status and results of an async job
    !
    ! Arguments:
    !   self    - Client instance
    !   job_id  - Job ID from execute_async
    !   info    - Output: Job information
    !   status  - Output: 0 on success, non-zero on error
    !--------------------------------------------------------------------------
    subroutine client_get_job(self, job_id, info, status)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: job_id
        type(job_info), intent(out) :: info
        integer, intent(out) :: status
        character(len=4096) :: cmd

        status = 0
        info%job_id = job_id

        call export_request_env(self%public_key)
        if (.not. valid_path_id(job_id)) then
            write(0, '(A)') 'Error: invalid job ID (1-256 chars of A-Z a-z 0-9 . _ -, no "..")'
            status = 1
            return
        end if
        call set_env('UN_JOB_ID', trim(job_id))
        write(cmd, '(40A)') &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:GET:/jobs/$UN_JOB_ID:" | sh -c "$UNSB_HMAC"); ', &
            'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/jobs/$UN_JOB_ID" ', &
            ') || exit 1; ', &
            'printf "%s\n" "$R" | jq .'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine client_get_job

    !--------------------------------------------------------------------------
    ! Subroutine: client_wait
    ! Description: Wait for async job completion with polling
    !
    ! Arguments:
    !   self      - Client instance
    !   job_id    - Job ID from execute_async
    !   result    - Output: Execution result
    !   status    - Output: 0 on success, non-zero on error
    !   max_polls - Optional: Maximum poll attempts (default 100)
    !--------------------------------------------------------------------------
    subroutine client_wait(self, job_id, result, status, max_polls)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: job_id
        type(execution_result), intent(out) :: result
        integer, intent(out) :: status
        integer, intent(in), optional :: max_polls
        character(len=8192) :: cmd
        integer :: polls

        polls = 100
        if (present(max_polls)) polls = max_polls

        status = 0

        call export_request_env(self%public_key)
        if (.not. valid_path_id(job_id)) then
            write(0, '(A)') 'Error: invalid job ID (1-256 chars of A-Z a-z 0-9 . _ -, no "..")'
            status = 1
            result%success = .false.
            return
        end if
        call set_env('UN_JOB_ID', trim(job_id))

        ! Use shell loop for polling with exponential backoff
        write(cmd, '(A,I0,40A)') &
            'i=0; while [ "$i" -lt ', polls, ' ]; do i=$((i+1)); ', &
            'D=$(echo "300 450 700 900 650 1600 2000" | cut -d" " -f"$(( (i-1) % 7 + 1 ))"); ', &
            'sleep "$(echo "scale=3; $D/1000" | bc)"; ', &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:GET:/jobs/$UN_JOB_ID:" | sh -c "$UNSB_HMAC"); ', &
            'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/jobs/$UN_JOB_ID" ', &
            ') || exit 1; ', &
            'STATUS=$(echo "$RESP" | jq -r ".status // empty"); ', &
            'case "$STATUS" in ', &
            'completed|failed|timeout|cancelled) ', &
            'echo "$RESP" | jq -r ".stdout // .result.stdout // empty"; ', &
            'echo "$RESP" | jq -r ".stderr // .result.stderr // empty" >&2; ', &
            'EC=$(printf "%s\n" "$RESP" | jq -r ".exit_code // .result.exit_code // 0" 2>/dev/null); ', &
            'case "$EC" in ''''|-|*[!0-9-]*) EC=1;; esac; ', &
            'if [ "$STATUS" != "completed" ] && [ "$EC" = 0 ]; then EC=1; fi; ', &
            'if [ "$EC" -ne 0 ] 2>/dev/null; then ', &
            '[ "$EC" -gt 0 ] && [ "$EC" -le 255 ] || EC=1; exit "$EC"; fi; ', &
            'exit 0;; ', &
            'esac; ', &
            'done; ', &
            'echo "Timeout waiting for job" >&2; exit 1'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
        result%success = (status == 0)
        result%job_id = job_id
    end subroutine client_wait

    !--------------------------------------------------------------------------
    ! Subroutine: client_cancel_job
    ! Description: Cancel a running job
    !
    ! Arguments:
    !   self    - Client instance
    !   job_id  - Job ID to cancel
    !   status  - Output: 0 on success, non-zero on error
    !--------------------------------------------------------------------------
    subroutine client_cancel_job(self, job_id, status)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: job_id
        integer, intent(out) :: status
        character(len=4096) :: cmd

        call export_request_env(self%public_key)
        if (.not. valid_path_id(job_id)) then
            write(0, '(A)') 'Error: invalid job ID (1-256 chars of A-Z a-z 0-9 . _ -, no "..")'
            status = 1
            return
        end if
        call set_env('UN_JOB_ID', trim(job_id))
        write(cmd, '(40A)') &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:DELETE:/jobs/$UN_JOB_ID:" | sh -c "$UNSB_HMAC"); ', &
            'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X DELETE "$UN_API/jobs/$UN_JOB_ID" ', &
            ') || exit 1; ', &
            'printf "%s\n" "$R" | jq .'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine client_cancel_job

    !--------------------------------------------------------------------------
    ! Subroutine: client_list_jobs
    ! Description: List all active jobs for this API key
    !
    ! Arguments:
    !   self    - Client instance
    !   status  - Output: 0 on success, non-zero on error
    !--------------------------------------------------------------------------
    subroutine client_list_jobs(self, status)
        class(unsandbox_client), intent(in) :: self
        integer, intent(out) :: status
        character(len=4096) :: cmd

        call export_request_env(self%public_key)
        write(cmd, '(40A)') &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:GET:/jobs:" | sh -c "$UNSB_HMAC"); ', &
            'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/jobs" ', &
            ') || exit 1; ', &
            'printf "%s\n" "$R" | jq .'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine client_list_jobs

    !--------------------------------------------------------------------------
    ! Subroutine: client_run
    ! Description: Execute code with automatic language detection from shebang
    !
    ! Arguments:
    !   self    - Client instance
    !   code    - Source code with shebang (e.g., #!/usr/bin/env python3)
    !   result  - Output: Execution result
    !   status  - Output: 0 on success, non-zero on error
    !--------------------------------------------------------------------------
    subroutine client_run(self, code, result, status)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: code
        type(execution_result), intent(out) :: result
        integer, intent(out) :: status
        character(len=8192) :: cmd

        status = 0

        ! Code reaches our script through the environment (UN_CODE), never
        ! its text, so no line of it can end a heredoc or run as shell
        call export_request_env(self%public_key)
        call set_env('UN_CODE', trim(code))

        write(cmd, '(30A)') &
            'BODY=$UN_CODE; ', &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:POST:/run:$BODY" | sh -c "$UNSB_HMAC"); ', &
            'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/run" ', &
            '-H "Content-Type: text/plain" ', &
            '--data-binary @-) || exit 1; ', &
            'printf "%s\n" "$R" | jq .'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
        result%success = (status == 0)
    end subroutine client_run

    !--------------------------------------------------------------------------
    ! Subroutine: client_run_async
    ! Description: Execute with auto-detection asynchronously
    !
    ! Arguments:
    !   self    - Client instance
    !   code    - Source code with shebang
    !   job_id  - Output: Job ID for polling
    !   status  - Output: 0 on success, non-zero on error
    !--------------------------------------------------------------------------
    subroutine client_run_async(self, code, job_id, status)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: code
        character(len=*), intent(out) :: job_id
        integer, intent(out) :: status
        character(len=8192) :: cmd

        status = 0
        job_id = ''

        ! Code reaches our script through the environment (UN_CODE), never
        ! its text, so no line of it can end a heredoc or run as shell
        call export_request_env(self%public_key)
        call set_env('UN_CODE', trim(code))

        write(cmd, '(30A)') &
            'BODY=$UN_CODE; ', &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:POST:/run/async:$BODY" | sh -c "$UNSB_HMAC"); ', &
            'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/run/async" ', &
            '-H "Content-Type: text/plain" ', &
            '--data-binary @-) || exit 1; ', &
            'printf "%s\n" "$R" | jq -r ".job_id // empty"'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine client_run_async

    !--------------------------------------------------------------------------
    ! Subroutine: client_languages
    ! Description: Get list of supported programming languages
    !
    ! Arguments:
    !   self    - Client instance
    !   status  - Output: 0 on success, non-zero on error
    !--------------------------------------------------------------------------
    subroutine client_languages(self, status)
        class(unsandbox_client), intent(in) :: self
        integer, intent(out) :: status
        character(len=4096) :: cmd

        call export_request_env(self%public_key)
        write(cmd, '(40A)') &
            'TS=$(date +%s); ', &
            'SIG=$(printf %s "$TS:GET:/languages:" | sh -c "$UNSB_HMAC"); ', &
            'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/languages" ', &
            ') || exit 1; ', &
            'printf "%s\n" "$R" | jq .'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine client_languages

    !--------------------------------------------------------------------------
    ! Function: validate_strict_ports
    ! Description: Strictly validate comma-separated ports (1..65535).
    !              Rejects empty/whitespace strings, empty tokens ("80,,443",
    !              "80,", ","), non-digits, and out-of-range values.
    !--------------------------------------------------------------------------
    logical function validate_strict_ports(ports_csv)
        character(len=*), intent(in) :: ports_csv
        integer :: nlen, start_pos, comma_pos, seg_end, lo, hi, k, val, ch
        logical :: done

        validate_strict_ports = .false.
        nlen = len_trim(ports_csv)
        if (nlen == 0) return

        start_pos = 1
        done = .false.
        do while (.not. done)
            if (start_pos > nlen) return
            comma_pos = index(ports_csv(start_pos:nlen), ',')
            if (comma_pos == 0) then
                seg_end = nlen
                done = .true.
            else
                seg_end = start_pos + comma_pos - 2
            end if

            lo = start_pos
            hi = seg_end
            do while (lo <= hi)
                ch = iachar(ports_csv(lo:lo))
                if (ch /= 32 .and. ch /= 9) exit
                lo = lo + 1
            end do
            do while (hi >= lo)
                ch = iachar(ports_csv(hi:hi))
                if (ch /= 32 .and. ch /= 9) exit
                hi = hi - 1
            end do

            if (lo > hi .or. (hi - lo + 1) > 5) return
            val = 0
            do k = lo, hi
                ch = iachar(ports_csv(k:k))
                if (ch < 48 .or. ch > 57) return
                val = val * 10 + (ch - 48)
            end do
            if (val < 1 .or. val > 65535) return

            if (.not. done) then
                start_pos = start_pos + comma_pos
                if (start_pos > nlen) return
            end if
        end do
        validate_strict_ports = .true.
    end function validate_strict_ports

    !--------------------------------------------------------------------------
    ! Subroutine: service_fork
    ! Description: Fork a running service (POST /services/:id/fork), piping
    !              the JSON body via stdin (--data-binary @-).
    !--------------------------------------------------------------------------
    subroutine service_fork(service_id, status, name, ports, vcpu, network_mode, &
                            start, json_out, public_key, secret_key)
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        character(len=*), intent(in), optional :: name
        character(len=*), intent(in), optional :: ports
        integer, intent(in), optional :: vcpu
        character(len=*), intent(in), optional :: network_mode
        logical, intent(in), optional :: start
        logical, intent(in), optional :: json_out
        character(len=*), intent(in), optional :: public_key
        character(len=*), intent(in), optional :: secret_key
        character(len=8192) :: cmd
        character(len=1024) :: pk, sk
        character(len=16) :: vcpu_buf
        integer :: cred_stat

        status = 0
        if (.not. valid_path_id(service_id)) then
            write(0, '(A,A,A)') 'Error: invalid service ID: ', trim(service_id), ''
            status = 1
            return
        end if

        if (present(vcpu)) then
            if (vcpu < 1 .or. vcpu > 8) then
                write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                status = 1
                return
            end if
        end if

        if (present(network_mode)) then
            if (len_trim(network_mode) > 0) then
                if (trim(network_mode) /= 'zerotrust' .and. &
                    trim(network_mode) /= 'semitrusted') then
                    write(0, '(A)') 'Error: --network must be zerotrust or semitrusted'
                    status = 1
                    return
                end if
            end if
        end if

        if (present(ports)) then
            if (len_trim(ports) > 0) then
                if (.not. validate_strict_ports(ports)) then
                    write(0, '(A,A,A)') 'Error: --ports must be comma-separated ' // &
                        'port numbers 1-65535 (got ''', trim(ports), ''')'
                    status = 1
                    return
                end if
            end if
        end if

        if (present(public_key) .and. present(secret_key)) then
            pk = public_key
            sk = secret_key
            call export_request_env(pk)
            call export_signing_env(sk)
        else
            call get_credentials(pk, sk, cred_stat)
            if (cred_stat /= 0) then
                write(0, '(A)') 'Error: No credentials found'
                status = 1
                return
            end if
            call export_request_env(pk)
            call export_signing_env(sk)
        end if

        call set_env('UN_ID', trim(service_id))
        if (present(name)) then
            call set_env('UN_NAME', trim(name))
        else
            call set_env('UN_NAME', '')
        end if
        if (present(ports)) then
            call set_env('UN_PORTS', trim(ports))
        else
            call set_env('UN_PORTS', '')
        end if
        vcpu_buf = ''
        if (present(vcpu)) write(vcpu_buf, '(I0)') vcpu
        call set_env('UN_VCPU', trim(vcpu_buf))
        if (present(network_mode)) then
            call set_env('UN_NETWORK', trim(network_mode))
        else
            call set_env('UN_NETWORK', '')
        end if
        if (present(start)) then
            if (start) then
                call set_env('UN_START', 'true')
            else
                call set_env('UN_START', 'false')
            end if
        else
            call set_env('UN_START', '')
        end if
        if (present(json_out)) then
            if (json_out) then
                call set_env('UN_JSON', '1')
            else
                call set_env('UN_JSON', '')
            end if
        else
            call set_env('UN_JSON', '1')
        end if

        cmd = &
            'BODY=$(jq -cn --arg n "$UN_NAME" --arg p "$UN_PORTS" ' // &
            '--arg v "$UN_VCPU" --arg net "$UN_NETWORK" --arg st "$UN_START" ' // &
            '''{} + (if $n != "" then {name: $n} else {} end) + ' // &
            '(if $p != "" then {ports: ($p | split(",") | ' // &
            'map(gsub("^[[:space:]]+|[[:space:]]+$"; "")) | ' // &
            'map(if test("^[0-9]+$") then tonumber else error("bad port") end | ' // &
            'if . >= 1 and . <= 65535 then . else error("port range") end))} ' // &
            'else {} end) + ' // &
            '(if $v != "" then {vcpu: ($v | tonumber)} else {} end) + ' // &
            '(if $net != "" then {network_mode: $net} else {} end) + ' // &
            '(if $st == "false" then {start: false} ' // &
            'elif $st == "true" then {start: true} else {} end)'') || exit 1; ' // &
            'TS=$(date +%s); ' // &
            'SIG=$(printf %s "$TS:POST:/services/$UN_ID/fork:$BODY" | ' // &
            'sh -c "$UNSB_HMAC"); ' // &
            'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ' // &
            'sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/fork" ' // &
            '-H "Content-Type: application/json" ' // &
            '--data-binary @-) || exit 1; ' // &
            'if [ "$UN_JSON" = "1" ]; then printf "%s\n" "$R"; else ' // &
            'printf "\033[32m%s\033[0m\n" "Service forked"; ' // &
            'printf "%s\n" "$R" | jq -r --arg src "$UN_ID" ''(.service // .) as $s | ' // &
            '(($s.id // $s.service_id // "") | ' // &
            'if . != "" then "Service ID: " + . else empty end), ' // &
            '(($s.name // "") | if . != "" then "Name: " + . else empty end), ' // &
            '("Forked from: " + (($s.forked_from // .forked_from // "") | ' // &
            'if . != "" then . else $src end)), ' // &
            '(($s.state // $s.status // "") | ' // &
            'if . != "" then "State: " + . else empty end), ' // &
            '(($s.url // "") | if . != "" then "URL: " + . else empty end), ' // &
            '(($s.fork_ms // .fork_ms) | ' // &
            'if . != null then "Fork time: " + tostring + " ms" else empty end)''; fi'

        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine service_fork

    subroutine client_service_fork(self, service_id, status, name, ports, vcpu, &
                                   network_mode, start, json_out)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        character(len=*), intent(in), optional :: name
        character(len=*), intent(in), optional :: ports
        integer, intent(in), optional :: vcpu
        character(len=*), intent(in), optional :: network_mode
        logical, intent(in), optional :: start
        logical, intent(in), optional :: json_out

        call service_fork(service_id, status, name=name, ports=ports, vcpu=vcpu, &
                          network_mode=network_mode, start=start, json_out=json_out, &
                          public_key=self%public_key, secret_key=self%secret_key)
    end subroutine client_service_fork

    logical function parse_max_unattended_str(raw, val) result(ok)
        character(len=*), intent(in) :: raw
        integer, intent(out) :: val
        character(len=64) :: s
        integer :: k, n, ch, ios

        ok = .false.
        val = 0
        s = adjustl(raw)
        n = len_trim(s)
        if (n < 1 .or. n > 3) return
        do k = 1, n
            ch = iachar(s(k:k))
            if (ch < iachar('0') .or. ch > iachar('9')) return
        end do
        read(s(1:n), *, iostat=ios) val
        if (ios /= 0) return
        if (val >= 1 .and. val <= 100) ok = .true.
    end function parse_max_unattended_str

    subroutine service_cron_get(service_id, status, json_out, public_key, secret_key)
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        logical, intent(in), optional :: json_out
        character(len=*), intent(in), optional :: public_key
        character(len=*), intent(in), optional :: secret_key
        character(len=8192) :: cmd
        character(len=1024) :: pk, sk
        integer :: cred_stat

        status = 0
        if (.not. valid_path_id(service_id)) then
            write(0, '(A,A)') 'Error: invalid service ID: ', trim(service_id)
            status = 1
            return
        end if

        if (present(public_key) .and. present(secret_key)) then
            pk = public_key
            sk = secret_key
        else
            call get_credentials(pk, sk, cred_stat)
            if (cred_stat /= 0) then
                write(0, '(A)') 'Error: No credentials found'
                status = 1
                return
            end if
        end if
        call export_request_env(pk)
        call export_signing_env(sk)
        call set_env('UN_ID', trim(service_id))
        if (present(json_out)) then
            if (json_out) then
                call set_env('UN_JSON', '1')
            else
                call set_env('UN_JSON', '')
            end if
        else
            call set_env('UN_JSON', '1')
        end if

        cmd = &
            'TS=$(date +%s); ' // &
            'SIG=$(printf %s "$TS:GET:/services/$UN_ID/cron:" | ' // &
            'sh -c "$UNSB_HMAC"); ' // &
            'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" ' // &
            'sh -c "$UNSB_CURL" _ -X GET "$UN_API/services/$UN_ID/cron") ' // &
            '|| exit 1; ' // &
            'if [ "$UN_JSON" = "1" ]; then printf "%s\n" "$R"; else ' // &
            'printf "%s\n" "$R" | jq -r ''if (.entries // [] | length) == 0 ' // &
            'then "No cron entries configured" else ' // &
            '(.entries[] | "  \(.schedule)  \(.command)") end'' ' // &
            '2>/dev/null || printf "%s\n" "$R"; fi'
        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine service_cron_get

    subroutine service_cron_set(service_id, schedule, command, status, &
                                max_unattended, json_out, public_key, secret_key)
        character(len=*), intent(in) :: service_id
        character(len=*), intent(in) :: schedule
        character(len=*), intent(in) :: command
        integer, intent(out) :: status
        integer, intent(in), optional :: max_unattended
        logical, intent(in), optional :: json_out
        character(len=*), intent(in), optional :: public_key
        character(len=*), intent(in), optional :: secret_key
        character(len=8192) :: cmd
        character(len=1024) :: pk, sk
        character(len=16) :: mu_buf
        integer :: cred_stat

        status = 0
        if (.not. valid_path_id(service_id)) then
            write(0, '(A,A)') 'Error: invalid service ID: ', trim(service_id)
            status = 1
            return
        end if
        if (len_trim(schedule) == 0) then
            write(0, '(A)') 'Error: --cron-set schedule must not be empty'
            status = 1
            return
        end if
        if (len_trim(command) == 0) then
            write(0, '(A)') 'Error: --cron-set command must not be empty'
            status = 1
            return
        end if
        mu_buf = ''
        if (present(max_unattended)) then
            if (max_unattended < 1 .or. max_unattended > 100) then
                write(0, '(A)') 'Error: --max-unattended requires an integer 1-100'
                status = 1
                return
            end if
            write(mu_buf, '(I0)') max_unattended
        end if

        if (present(public_key) .and. present(secret_key)) then
            pk = public_key
            sk = secret_key
        else
            call get_credentials(pk, sk, cred_stat)
            if (cred_stat /= 0) then
                write(0, '(A)') 'Error: No credentials found'
                status = 1
                return
            end if
        end if
        call export_request_env(pk)
        call export_signing_env(sk)
        call set_env('UN_ID', trim(service_id))
        call set_env('UN_SCHED', trim(schedule))
        call set_env('UN_CMD', trim(command))
        call set_env('UN_MAX_UNATT', trim(mu_buf))
        if (present(json_out)) then
            if (json_out) then
                call set_env('UN_JSON', '1')
            else
                call set_env('UN_JSON', '')
            end if
        else
            call set_env('UN_JSON', '1')
        end if

        cmd = &
            'BODY=$(jq -cn --arg s "$UN_SCHED" --arg c "$UN_CMD" ' // &
            '--arg m "$UN_MAX_UNATT" ' // &
            '''{"entries":[{"schedule":$s,"command":$c}]} + ' // &
            '(if $m != "" then {"max_unattended":($m|tonumber)} else {} end)'') ' // &
            '|| exit 1; ' // &
            'TS=$(date +%s); ' // &
            'SIG=$(printf %s "$TS:PUT:/services/$UN_ID/cron:$BODY" | ' // &
            'sh -c "$UNSB_HMAC"); ' // &
            'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ' // &
            'sh -c "$UNSB_CURL" _ -X PUT "$UN_API/services/$UN_ID/cron" ' // &
            '-H "Content-Type: application/json" ' // &
            '--data-binary @-) || exit 1; ' // &
            'if [ "$UN_JSON" = "1" ]; then printf "%s\n" "$R"; else ' // &
            'printf "\033[32mCron schedule updated: %s\033[0m\n" "$UN_ID"; fi'
        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine service_cron_set

    subroutine service_cron_sync(service_id, status, max_unattended, &
                                 json_out, public_key, secret_key)
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        integer, intent(in), optional :: max_unattended
        logical, intent(in), optional :: json_out
        character(len=*), intent(in), optional :: public_key
        character(len=*), intent(in), optional :: secret_key
        character(len=8192) :: cmd
        character(len=1024) :: pk, sk
        character(len=16) :: mu_buf
        integer :: cred_stat

        status = 0
        if (.not. valid_path_id(service_id)) then
            write(0, '(A,A)') 'Error: invalid service ID: ', trim(service_id)
            status = 1
            return
        end if
        mu_buf = ''
        if (present(max_unattended)) then
            if (max_unattended < 1 .or. max_unattended > 100) then
                write(0, '(A)') 'Error: --max-unattended requires an integer 1-100'
                status = 1
                return
            end if
            write(mu_buf, '(I0)') max_unattended
        end if

        if (present(public_key) .and. present(secret_key)) then
            pk = public_key
            sk = secret_key
        else
            call get_credentials(pk, sk, cred_stat)
            if (cred_stat /= 0) then
                write(0, '(A)') 'Error: No credentials found'
                status = 1
                return
            end if
        end if
        call export_request_env(pk)
        call export_signing_env(sk)
        call set_env('UN_ID', trim(service_id))
        call set_env('UN_MAX_UNATT', trim(mu_buf))
        if (present(json_out)) then
            if (json_out) then
                call set_env('UN_JSON', '1')
            else
                call set_env('UN_JSON', '')
            end if
        else
            call set_env('UN_JSON', '1')
        end if

        cmd = &
            'BODY=$(jq -cn --arg m "$UN_MAX_UNATT" ' // &
            '''{"sync_crontab":true} + ' // &
            '(if $m != "" then {"max_unattended":($m|tonumber)} else {} end)'') ' // &
            '|| exit 1; ' // &
            'TS=$(date +%s); ' // &
            'SIG=$(printf %s "$TS:PUT:/services/$UN_ID/cron:$BODY" | ' // &
            'sh -c "$UNSB_HMAC"); ' // &
            'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ' // &
            'sh -c "$UNSB_CURL" _ -X PUT "$UN_API/services/$UN_ID/cron" ' // &
            '-H "Content-Type: application/json" ' // &
            '--data-binary @-) || exit 1; ' // &
            'if [ "$UN_JSON" = "1" ]; then printf "%s\n" "$R"; else ' // &
            'printf "\033[32mCrontab synced: %s\033[0m\n" "$UN_ID"; fi'
        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine service_cron_sync

    subroutine service_cron_clear(service_id, status, json_out, public_key, secret_key)
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        logical, intent(in), optional :: json_out
        character(len=*), intent(in), optional :: public_key
        character(len=*), intent(in), optional :: secret_key
        character(len=8192) :: cmd
        character(len=1024) :: pk, sk
        integer :: cred_stat

        status = 0
        if (.not. valid_path_id(service_id)) then
            write(0, '(A,A)') 'Error: invalid service ID: ', trim(service_id)
            status = 1
            return
        end if

        if (present(public_key) .and. present(secret_key)) then
            pk = public_key
            sk = secret_key
        else
            call get_credentials(pk, sk, cred_stat)
            if (cred_stat /= 0) then
                write(0, '(A)') 'Error: No credentials found'
                status = 1
                return
            end if
        end if
        call export_request_env(pk)
        call export_signing_env(sk)
        call set_env('UN_ID', trim(service_id))
        if (present(json_out)) then
            if (json_out) then
                call set_env('UN_JSON', '1')
            else
                call set_env('UN_JSON', '')
            end if
        else
            call set_env('UN_JSON', '1')
        end if

        cmd = &
            'TS=$(date +%s); ' // &
            'SIG=$(printf %s "$TS:DELETE:/services/$UN_ID/cron:" | ' // &
            'sh -c "$UNSB_HMAC"); ' // &
            'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" ' // &
            'sh -c "$UNSB_CURL" _ -X DELETE "$UN_API/services/$UN_ID/cron") ' // &
            '|| exit 1; ' // &
            'if [ "$UN_JSON" = "1" ]; then printf "%s\n" "$R"; else ' // &
            'printf "\033[32mCron schedule cleared: %s\033[0m\n" "$UN_ID"; fi'
        call execute_command_line(trim(cmd), wait=.true., exitstat=status)
    end subroutine service_cron_clear

    subroutine client_service_cron_get(self, service_id, status, json_out)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        logical, intent(in), optional :: json_out

        call service_cron_get(service_id, status, json_out=json_out, &
                              public_key=self%public_key, secret_key=self%secret_key)
    end subroutine client_service_cron_get

    subroutine client_service_cron_set(self, service_id, schedule, command, &
                                       status, max_unattended, json_out)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: service_id, schedule, command
        integer, intent(out) :: status
        integer, intent(in), optional :: max_unattended
        logical, intent(in), optional :: json_out

        call service_cron_set(service_id, schedule, command, status, &
                              max_unattended=max_unattended, json_out=json_out, &
                              public_key=self%public_key, secret_key=self%secret_key)
    end subroutine client_service_cron_set

    subroutine client_service_cron_sync(self, service_id, status, &
                                        max_unattended, json_out)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        integer, intent(in), optional :: max_unattended
        logical, intent(in), optional :: json_out

        call service_cron_sync(service_id, status, max_unattended=max_unattended, &
                               json_out=json_out, public_key=self%public_key, &
                               secret_key=self%secret_key)
    end subroutine client_service_cron_sync

    subroutine client_service_cron_clear(self, service_id, status, json_out)
        class(unsandbox_client), intent(in) :: self
        character(len=*), intent(in) :: service_id
        integer, intent(out) :: status
        logical, intent(in), optional :: json_out

        call service_cron_clear(service_id, status, json_out=json_out, &
                                public_key=self%public_key, secret_key=self%secret_key)
    end subroutine client_service_cron_clear

end module unsandbox_sdk


!==============================================================================
! Main Program: unsandbox_cli
! Description: CLI interface for unsandbox API
!
! This is the command-line interface that uses the unsandbox_sdk module.
! Run without arguments for usage information.
!==============================================================================
program unsandbox_cli
    use unsandbox_sdk
    implicit none

    character(len=2048) :: cmd_line, curl_cmd
    character(len=1024) :: filename, language, api_key, ext, arg, subcommand
    character(len=256) :: session_id, service_id
    integer :: stat, i, nargs, dot_pos
    integer :: account_index   ! -1 = not set; >= 0 means use that CSV row
    logical :: list_flag, is_session, is_service, is_key
    ! Arguments with the global --os flag removed; handlers read these via
    ! get_arg/arg_count. target_os is '' (field omitted) or linux/freebsd.
    character(len=4096), allocatable :: cli_args(:)
    integer :: cli_argc
    character(len=16) :: target_os

    ! Initialize
    subcommand = ''
    list_flag = .false.
    is_session = .false.
    is_service = .false.
    is_key = .false.
    session_id = ''
    service_id = ''
    account_index = -1

    ! Every API request below targets $UN_API (UNSANDBOX_API_URL or default)
    call set_env('UN_API', trim(api_base_url()))

    ! Strip and validate the global --os flag before any request or credentials
    call extract_os_flag()

    ! Get command line arguments count
    nargs = arg_count()
    if (nargs < 1) then
        call print_help()
        stop 1
    end if

    ! Check for subcommands
    call get_arg(1, arg, status=stat)
    if (trim(arg) == '-h' .or. trim(arg) == '--help') then
        call print_help()
        stop 0
    else if (trim(arg) == 'session') then
        is_session = .true.
        call handle_session()
        stop 0
    else if (trim(arg) == 'service') then
        is_service = .true.
        call handle_service()
        stop 0
    else if (trim(arg) == 'key') then
        is_key = .true.
        call handle_key()
        stop 0
    else if (trim(arg) == 'languages') then
        call handle_languages()
        stop 0
    else if (trim(arg) == 'image') then
        call handle_image()
        stop 0
    else if (trim(arg) == 'snapshot') then
        call handle_snapshot()
        stop 0
    else if (trim(arg) == 'paas') then
        call handle_paas()
        stop 0
    else
        ! Default execute command
        filename = trim(arg)
        call handle_execute(filename)
        stop 0
    end if

contains

    ! Run one CLI request script and propagate failure: the shell's non-zero
    ! exit status (UNSB_CURL errors, 402/429, non-2xx) becomes our exit code.
    subroutine run_cli(script)
        character(len=*), intent(in) :: script
        integer :: rc

        rc = 0
        call execute_command_line(trim(script), wait=.true., exitstat=rc)
        if (rc /= 0) call exit(rc)
    end subroutine run_cli

    ! Parse a non-negative integer account index strictly (all ASCII digits).
    subroutine parse_account_index(raw, idx)
        character(len=*), intent(in) :: raw
        integer, intent(out) :: idx
        character(len=:), allocatable :: s
        integer :: j, c, ios, n

        s = trim(raw)
        n = len(s)
        if (n == 0) then
            write(0, '(A)') 'Error: --account requires a non-negative integer'
            stop 1
        end if
        do j = 1, n
            c = iachar(s(j:j))
            if (c < iachar('0') .or. c > iachar('9')) then
                write(0, '(A,A)') 'Error: --account requires a non-negative integer, got: ', s
                stop 1
            end if
        end do
        read(s, *, iostat=ios) idx
        if (ios /= 0 .or. idx < 0) then
            write(0, '(A,A)') 'Error: --account requires a non-negative integer, got: ', s
            stop 1
        end if
    end subroutine parse_account_index

    ! Remove --os OS / --os=OS and --account N / --account=N from arguments
    ! (any position) and validate them strictly before dispatch.
    subroutine extract_os_flag()
        character(len=4096) :: a, val
        integer :: k, n, ios

        target_os = ''
        n = command_argument_count()
        allocate(cli_args(max(n, 1)))
        cli_argc = 0
        k = 1
        do while (k <= n)
            call get_command_argument(k, a)
            if (trim(a) == '--os') then
                if (k + 1 > n) then
                    write(0, '(A)') 'Error: --os requires a value: linux or freebsd'
                    stop 1
                end if
                call get_command_argument(k + 1, val)
                call normalize_os(trim(val), target_os, ios)
                if (ios /= 0) then
                    write(0, '(A,A,A)') 'Error: invalid --os ''', trim(val), ''' (expected linux or freebsd)'
                    stop 1
                end if
                k = k + 2
            else if (len_trim(a) >= 5 .and. a(1:5) == '--os=') then
                val = a(6:)
                call normalize_os(trim(val), target_os, ios)
                if (ios /= 0) then
                    write(0, '(A,A,A)') 'Error: invalid --os ''', trim(val), ''' (expected linux or freebsd)'
                    stop 1
                end if
                k = k + 1
            else if (trim(a) == '--account') then
                if (k + 1 > n) then
                    write(0, '(A)') 'Error: --account requires a non-negative integer'
                    stop 1
                end if
                call get_command_argument(k + 1, val)
                call parse_account_index(val, account_index)
                k = k + 2
            else if (len_trim(a) >= 10 .and. a(1:10) == '--account=') then
                val = a(11:)
                call parse_account_index(val, account_index)
                k = k + 1
            else
                cli_argc = cli_argc + 1
                cli_args(cli_argc) = a
                k = k + 1
            end if
        end do
    end subroutine extract_os_flag

    integer function arg_count()
        arg_count = cli_argc
    end function arg_count

    subroutine get_arg(k, val, status)
        integer, intent(in) :: k
        character(len=*), intent(out) :: val
        integer, intent(out), optional :: status

        val = ''
        if (present(status)) status = 0
        if (k >= 1 .and. k <= cli_argc) then
            val = cli_args(k)
        else if (present(status)) then
            status = 1
        end if
    end subroutine get_arg

    ! JSON fragment for request bodies: ,"os":"freebsd" when --os was given
    function os_json() result(frag)
        character(len=:), allocatable :: frag
        frag = ''
        if (len_trim(target_os) > 0) frag = ',"os":"' // trim(target_os) // '"'
    end function os_json

    ! jq object fragment: , os: "freebsd" when --os was given
    function os_jq() result(frag)
        character(len=:), allocatable :: frag
        frag = ''
        if (len_trim(target_os) > 0) frag = ', os: "' // trim(target_os) // '"'
    end function os_jq

    subroutine print_help()
        write(*, '(A)') 'unsandbox SDK for Fortran - Execute code in secure sandboxes'
        write(*, '(A)') 'https://unsandbox.com | https://api.unsandbox.com/openapi'
        write(*, '(A)') ''
        write(*, '(A)') 'Usage: ./un [options] <source_file>'
        write(*, '(A)') '       ./un session [options]'
        write(*, '(A)') '       ./un service [options]'
        write(*, '(A)') '       ./un snapshot [options]'
        write(*, '(A)') '       ./un image [options]'
        write(*, '(A)') '       ./un key [--buy-credit]'
        write(*, '(A)') '       ./un key --rotate [--otp CODE]'
        write(*, '(A)') '       ./un languages [--json]'
        write(*, '(A)') '       ./un paas logs [options]'
        write(*, '(A)') ''
        write(*, '(A)') 'Commands:'
        write(*, '(A)') '  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)'
        write(*, '(A)') ''
        write(*, '(A)') 'Execute options:'
        write(*, '(A)') '  -e KEY=VALUE    Set environment variable'
        write(*, '(A)') '  -f FILE         Add input file'
        write(*, '(A)') '  -n MODE         Network mode (zerotrust/semitrusted)'
        write(*, '(A)') '  -v N            vCPU count (1-8)'
        write(*, '(A)') ''
        write(*, '(A)') 'Session options:'
        write(*, '(A)') '  -l, --list      List active sessions'
        write(*, '(A)') '  --kill ID       Terminate session'
        write(*, '(A)') '  --freeze ID     Freeze session'
        write(*, '(A)') '  --unfreeze ID   Unfreeze session'
        write(*, '(A)') '  --snapshot ID   Snapshot session (--snapshot-name N, --hot = live)'
        write(*, '(A)') '  --tmux          Enable tmux persistence'
        write(*, '(A)') '  --screen        Enable screen persistence'
        write(*, '(A)') ''
        write(*, '(A)') 'Service options:'
        write(*, '(A)') '  -l, --list      List services'
        write(*, '(A)') '  --name NAME     Service name (creates service)'
        write(*, '(A)') '  --info ID       Get service details'
        write(*, '(A)') '  --logs ID       Get service logs'
        write(*, '(A)') '  --tail ID       Get recent service logs (last 9000 lines)'
        write(*, '(A)') '  --freeze ID     Freeze service'
        write(*, '(A)') '  --unfreeze ID   Unfreeze service'
        write(*, '(A)') '  --destroy ID    Destroy service'
        write(*, '(A)') '  --lock ID       Lock service'
        write(*, '(A)') '  --unlock ID     Unlock service'
        write(*, '(A)') '  --redeploy ID   Redeploy service (re-run bootstrap)'
        write(*, '(A)') '  --resize ID     Resize service (with -v N)'
        write(*, '(A)') '  --add-domain ID Add custom domains (with --domains)'
        write(*, '(A)') '  --remove-domain ID  Remove custom domains (with --domains)'
        write(*, '(A)') '  --set-domains ID    Replace all custom domains (with --domains)'
        write(*, '(A)') '  --domains D1,D2 Custom domains (with --name or domain actions)'
        write(*, '(A)') '  --show-freeze-page ID     Show freeze page when frozen'
        write(*, '(A)') '  --no-show-freeze-page ID  Hide freeze page when frozen'
        write(*, '(A)') '  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request'
        write(*, '(A)') '  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request'
        write(*, '(A)') '  --bootstrap CMD Bootstrap command (with --name or --redeploy)'
        write(*, '(A)') '  --bootstrap-file FILE  Upload FILE as bootstrap script'
        write(*, '(A)') '  --snapshot ID   Snapshot service (--snapshot-name N, --hot = live)'
        write(*, '(A)') '  --fork ID       Fork a running service into a new service'
        write(*, '(A)') '  --no-start      Create the fork without starting it (with --fork)'
        write(*, '(A)') '  --cron ID       Show service cron schedule (optional: --json)'
        write(*, '(A)') '  --cron-set ID SCHED CMD   Set service cron entry (--max-unattended N)'
        write(*, '(A)') '  --cron-sync ID  Sync crontab from service (--max-unattended N)'
        write(*, '(A)') '  --cron-clear ID Clear service cron schedule (optional: --json)'
        write(*, '(A)') '  --max-unattended N        Max unattended cron wakes 1-100'
        write(*, '(A)') '  --json          Output raw JSON (with --fork, --cron*)'
        write(*, '(A)') ''
        write(*, '(A)') 'Vault commands:'
        write(*, '(A)') '  service env status <id>   Check vault status'
        write(*, '(A)') '  service env set <id>      Set vault (-e KEY=VAL)'
        write(*, '(A)') '  service env export <id>   Export vault'
        write(*, '(A)') '  service env delete <id>   Delete vault'
        write(*, '(A)') ''
        write(*, '(A)') 'Snapshot options:'
        write(*, '(A)') '  -l, --list          List all snapshots'
        write(*, '(A)') '  --info ID           Get snapshot details'
        write(*, '(A)') '  --delete ID         Delete a snapshot'
        write(*, '(A)') '  --lock ID           Lock snapshot'
        write(*, '(A)') '  --unlock ID         Unlock snapshot'
        write(*, '(A)') '  --restore ID        Restore from snapshot'
        write(*, '(A)') '  --clone ID          Clone snapshot (requires --type)'
        write(*, '(A)') '  --type TYPE         Clone type: session or service'
        write(*, '(A)') '  --name NAME         Name for cloned resource'
        write(*, '(A)') '  --shell SHELL       Shell for cloned session'
        write(*, '(A)') '  --ports PORTS       Ports for cloned service'
        write(*, '(A)') '  --domains D1,D2     Custom domains for cloned service'
        write(*, '(A)') ''
        write(*, '(A)') 'Image options:'
        write(*, '(A)') '  -l, --list          List all images'
        write(*, '(A)') '  --info ID           Get image details'
        write(*, '(A)') '  --delete ID         Delete an image'
        write(*, '(A)') '  --lock ID           Lock image'
        write(*, '(A)') '  --unlock ID         Unlock image'
        write(*, '(A)') '  --publish ID        Publish (requires --source-type)'
        write(*, '(A)') '  --source-type TYPE  Source: service or snapshot'
        write(*, '(A)') '  --description TEXT  Description for --publish'
        write(*, '(A)') '  --visibility ID MODE  Set: private/unlisted/public'
        write(*, '(A)') '  --spawn ID          Spawn service from image'
        write(*, '(A)') '  --clone ID          Clone an image'
        write(*, '(A)') '  --owned             List images you own'
        write(*, '(A)') '  --shared            List images shared with you'
        write(*, '(A)') '  --public            List public images'
        write(*, '(A)') '  --grant ID KEY      Grant API key access to image'
        write(*, '(A)') '  --revoke ID KEY     Revoke API key access to image'
        write(*, '(A)') '  --trusted ID        List API keys trusted on image'
        write(*, '(A)') '  --transfer ID KEY   Transfer image ownership to API key'
        write(*, '(A)') '  --name NAME         Name for spawn/clone'
        write(*, '(A)') '  --ports PORTS       Ports for spawn'
        write(*, '(A)') ''
        write(*, '(A)') 'Key options:'
        write(*, '(A)') '  --buy-credit    Open portal to buy credit'
        write(*, '(A)') ''
        write(*, '(A)') 'Languages options:'
        write(*, '(A)') '  --json          Output as JSON array'
        write(*, '(A)') ''
        write(*, '(A)') 'Credential options (global):'
        write(*, '(A)') '  --account N     Use row N from accounts.csv (bypasses env vars)'
        write(*, '(A)') ''
        write(*, '(A)') 'Global options:'
        write(*, '(A)') '  --os OS         Target OS: linux (default) or freebsd (execute, session, service)'
        write(*, '(A)') ''
        write(*, '(A)') 'Library Usage:'
        write(*, '(A)') '  use unsandbox_sdk'
        write(*, '(A)') '  type(unsandbox_client) :: client'
        write(*, '(A)') '  call client%init(status)'
        write(*, '(A)') '  call client%execute("python", code, result, status)'
    end subroutine print_help

    subroutine handle_execute(fname)
        character(len=*), intent(in) :: fname
        character(len=8192) :: full_cmd
        character(len=4096) :: a, src, out_dir
        character(len=1024) :: public_key, secret_key, input_files, input_file_paths
        integer :: k, n
        logical :: artifacts, file_exists

        ! Execute flags may sit before or after our source file:
        ! -a/--artifacts, -o/--output DIR or --output=DIR (-o implies -a),
        ! -f/--file FILE (basename), -F/--file-path FILE (preserve relative path).
        ! --account N was already consumed by our pre-scan; skip it here.
        artifacts = .false.
        out_dir = ''
        src = ''
        input_files = ''
        input_file_paths = ''
        n = arg_count()
        k = 1
        do while (k <= n)
            call get_arg(k, a)
            if (trim(a) == '-a' .or. trim(a) == '--artifacts') then
                artifacts = .true.
            else if (trim(a) == '-o' .or. trim(a) == '--output') then
                if (k + 1 > n) then
                    write(0, '(A)') 'Error: -o/--output requires a directory'
                    stop 1
                end if
                k = k + 1
                call get_arg(k, out_dir)
                if (len_trim(out_dir) == 0) then
                    write(0, '(A)') 'Error: -o/--output requires a directory'
                    stop 1
                end if
                artifacts = .true.
            else if (len_trim(a) > 9 .and. a(1:9) == '--output=') then
                out_dir = a(10:)
                artifacts = .true.
            else if (trim(a) == '-f' .or. trim(a) == '--file') then
                if (k + 1 > n) then
                    write(0, '(A)') 'Error: -f/--file requires a file path'
                    stop 1
                end if
                k = k + 1
                call get_arg(k, a)
                if (len_trim(a) == 0) then
                    write(0, '(A)') 'Error: -f/--file requires a file path'
                    stop 1
                end if
                if (len_trim(input_files) > 0) then
                    input_files = trim(input_files) // ',' // trim(a)
                else
                    input_files = trim(a)
                end if
            else if (trim(a) == '-F' .or. trim(a) == '--file-path') then
                if (k + 1 > n) then
                    write(0, '(A)') 'Error: -F/--file-path requires a file path'
                    stop 1
                end if
                k = k + 1
                call get_arg(k, a)
                if (len_trim(a) == 0) then
                    write(0, '(A)') 'Error: -F/--file-path requires a file path'
                    stop 1
                end if
                if (len_trim(input_file_paths) > 0) then
                    input_file_paths = trim(input_file_paths) // ',' // trim(a)
                else
                    input_file_paths = trim(a)
                end if
            else if (trim(a) == '--account') then
                k = k + 1
            else if (len_trim(src) == 0) then
                src = a
            end if
            k = k + 1
        end do
        if (len_trim(src) == 0) src = fname

        ! Check if file exists
        inquire(file=trim(src), exist=file_exists)
        if (.not. file_exists) then
            write(0, '(A,A)') 'Error: File not found: ', trim(src)
            stop 1
        end if

        ! Detect language from extension
        call detect_language(src, language, stat)
        if (stat /= 0) then
            write(0, '(A,A)') 'Error: Unknown language for file: ', trim(src)
            stop 1
        end if

        ! Get API keys
        call get_credentials(public_key, secret_key, stat, account_index)
        if (stat /= 0) then
            write(0, '(A)') 'Error: No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY'
            stop 1
        end if

        ! File name, language, os and artifact options reach our script
        ! through the environment
        call set_env('UN_FILE', trim(src))
        call set_env('UN_LANG', trim(language))
        call set_env('UN_OS', trim(target_os))
        if (artifacts) then
            call set_env('UN_ARTIFACTS', '1')
        else
            call set_env('UN_ARTIFACTS', '0')
        end if
        call set_env('UN_OUT_DIR', trim(out_dir))
        call set_env('UN_FILES', trim(input_files))
        call set_env('UN_FILE_PATHS', trim(input_file_paths))

        ! Build curl command with HMAC auth. An HTTP 202 {job_id} (pending /
        ! running, no stdout yet) is polled on GET /jobs/ID with a 1,2,4,5,5.. s
        ! backoff until a terminal status, giving up loudly after 600 s.
        ! Artifacts are saved even when our remote program failed; we then exit
        ! with its exit_code if non-zero, else 1 if any artifact failed.
        full_cmd = &
            'FL=$(mktemp) || exit 1; HF=$(mktemp) || { rm -f "$FL"; exit 1; }; ' // &
            'BF=$(mktemp) || { rm -f "$FL" "$HF"; exit 1; }; ' // &
            'DF=$(umask 077; mktemp) || { rm -f "$FL" "$HF" "$BF"; exit 1; }; ' // &
            'trap ''rm -f "$FL" "$HF" "$BF" "$DF"'' EXIT; ' // &
            'sh -c "$UNSB_FILES" _ "$FL" || exit 1; ' // &
            'TS=$(date +%s); ' // &
            'BODY=$(jq -Rs --arg l "$UN_LANG" --arg os "$UN_OS" --slurpfile fl "$FL" ''{language: $l, code: .} + ' // &
            '(if $os != "" then {os: $os} else {} end) + ' // &
            '(if env.UN_ARTIFACTS == "1" then {return_artifact: true} else {} end) + ' // &
            '(if ($fl | length) > 0 then {input_files: $fl} else {} end)'' < "$UN_FILE") || exit 1; ' // &
            'SIG=$(printf %s "$TS:POST:/execute:$BODY" | sh -c "$UNSB_HMAC"); ' // &
            'printf %s "$BODY" > "$DF" || exit 1; ' // &
            'CODE=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | curl -s --connect-timeout 30 --max-time 120 -K - ' // &
            '-D "$HF" -o "$BF" -w "%{http_code}" -X POST "$UN_API/execute" ' // &
            '-H "Content-Type: application/json" ' // &
            '--data-binary @"$DF") || { echo "Error: request failed (curl exit $?)" >&2; exit 1; }; ' // &
            'sh -c "$UNSB_PAYERR" _ "$CODE" "$HF" < "$BF" || exit 1; ' // &
            'RESP=$(cat "$BF"); ' // &
            'if echo "$RESP" | grep -q "timestamp" && ' // &
            '(echo "$RESP" | grep -Eq "(401|expired|invalid)"); then ' // &
            'printf "\033[31m%s\033[0m\n" "Error: Request timestamp expired (must be within 5 minutes of server time)" >&2; ' // &
            'printf "\033[33m%s\033[0m\n" "Your computer''s clock may have drifted." >&2; ' // &
            'echo "Check your system time and sync with NTP if needed:" >&2; ' // &
            'echo "  Linux:   sudo ntpdate -s time.nist.gov" >&2; ' // &
            'echo "  macOS:   sudo sntp -sS time.apple.com" >&2; ' // &
            'printf "%s\033[0m\n" "  Windows: w32tm /resync" >&2; ' // &
            'exit 1; fi; ' // &
            'case "$CODE" in 2??) ;; *) echo "Error: HTTP $CODE" >&2; echo "$RESP" >&2; exit 1;; esac; ' // &
            'JID=$(jq -r ''if (.stdout // .result.stdout) == null or .status == "pending" ' // &
            'or .status == "running" or .status == "queued" ' // &
            'then .job_id // empty else empty end'' "$BF"); ' // &
            'if [ -n "$JID" ]; then ' // &
            'case "$JID" in *[!A-Za-z0-9_-]*) JID=;; esac; ' // &
            'if [ -z "$JID" ] || [ ${#JID} -gt 128 ]; then ' // &
            'echo "Error: server returned an invalid job id" >&2; exit 1; fi; ' // &
            'D=1; W=0; ST=; ' // &
            'while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); ' // &
            'D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); ' // &
            'SIG=$(printf %s "$TS:GET:/jobs/$JID:" | sh -c "$UNSB_HMAC"); ' // &
            'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/jobs/$JID") || continue; ' // &
            'ST=$(printf "%s\n" "$R" | jq -r ".status // empty"); ' // &
            'case "$ST" in completed|failed|timeout|cancelled) printf "%s\n" "$R" > "$BF"; break;; esac; done; ' // &
            'case "$ST" in completed|failed|timeout|cancelled) ;; ' // &
            '*) echo "Error: job $JID not finished after ${W}s" >&2; exit 1;; esac; fi; ' // &
            'jq -r ".stdout // .result.stdout // empty" "$BF" | ' // &
            'sed "s/^/\x1b[34m/" | sed "s/$/\x1b[0m/"; ' // &
            'jq -r ".stderr // .result.stderr // empty" "$BF" | ' // &
            'sed "s/^/\x1b[31m/" | sed "s/$/\x1b[0m/" >&2; ' // &
            'AR=0; if [ "$UN_ARTIFACTS" = 1 ]; then ' // &
            'sh -c "$UNSB_SAVEART" _ "$BF" "${UN_OUT_DIR:-.}" || AR=1; fi; ' // &
            'EC=$(jq -r ".exit_code // .result.exit_code // 0" "$BF" 2>/dev/null); ' // &
            'case "$EC" in ''''|*[!0-9-]*) EC=1;; esac; ' // &
            'ST2=$(jq -r ".status // .result.status // empty" "$BF" 2>/dev/null); ' // &
            'if [ "$EC" = 0 ]; then case "$ST2" in failed|timeout|cancelled) ' // &
            'echo "Error: job $ST2" >&2; EC=1;; esac; fi; ' // &
            'if [ "$EC" -ne 0 ] 2>/dev/null; then [ "$EC" -gt 0 ] && [ "$EC" -le 255 ] || EC=1; exit "$EC"; fi; ' // &
            'exit "$AR"'

        ! Non-zero: request error (already reported on stderr) or our remote
        ! program's own exit code, passed through like our C CLI.
        call run_cli(full_cmd)
    end subroutine handle_execute

    subroutine handle_session()
        character(len=8192) :: full_cmd
        character(len=256) :: arg
        character(len=1024) :: session_id   ! wide enough to catch > 256-char IDs
        character(len=1024) :: public_key, secret_key, input_files, input_file_paths
        character(len=256) :: snap_name
        character(len=4096) :: exec_cmd
        integer :: i, stat, boost_vcpu, ios
        logical :: list_mode, kill_mode, snap_mode, hot_mode, boost_mode, unboost_mode
        logical :: freeze_mode, unfreeze_mode, execute_mode, tmux_mode, screen_mode

        list_mode = .false.
        kill_mode = .false.
        freeze_mode = .false.
        unfreeze_mode = .false.
        snap_mode = .false.
        hot_mode = .false.
        boost_mode = .false.
        unboost_mode = .false.
        execute_mode = .false.
        tmux_mode = .false.
        screen_mode = .false.
        boost_vcpu = 0
        session_id = ''
        input_files = ''
        input_file_paths = ''
        snap_name = ''
        exec_cmd = ''

        ! Parse session arguments
        i = 2
        do while (i <= arg_count())
            call get_arg(i, arg)
            if (trim(arg) == '-l' .or. trim(arg) == '--list') then
                list_mode = .true.
            else if (trim(arg) == '--kill') then
                kill_mode = .true.
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, session_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--freeze') then
                freeze_mode = .true.
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, session_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--unfreeze') then
                unfreeze_mode = .true.
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, session_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--boost') then
                boost_mode = .true.
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, session_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--unboost') then
                unboost_mode = .true.
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, session_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--execute') then
                execute_mode = .true.
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, session_id)
                    i = i + 1
                    if (trim(session_id) == '--command') then
                        write(0, '(A)') 'Error: --execute requires ID and CMD'
                        stop 1
                    end if
                end if
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, exec_cmd)
                    if (trim(exec_cmd) == '--command') then
                        exec_cmd = ''
                        i = i + 1
                        if (i+1 <= arg_count()) then
                            call get_arg(i+1, exec_cmd)
                            i = i + 1
                        else
                            write(0, '(A)') 'Error: --command requires a value'
                            stop 1
                        end if
                    else if (trim(exec_cmd) == '--account') then
                        exec_cmd = ''
                    else
                        i = i + 1
                    end if
                end if
            else if (trim(arg) == '--command') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, exec_cmd)
                    i = i + 1
                else
                    write(0, '(A)') 'Error: --command requires a value'
                    stop 1
                end if
            else if (trim(arg) == '-v' .or. trim(arg) == '--vcpu') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, arg)
                    i = i + 1
                    read(arg, *, iostat=ios) boost_vcpu
                    if (ios /= 0 .or. boost_vcpu < 1 .or. boost_vcpu > 8) then
                        write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                        stop 1
                    end if
                else
                    write(0, '(A)') 'Error: --vcpu requires a value'
                    stop 1
                end if
            else if (trim(arg) == '--snapshot') then
                snap_mode = .true.
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, session_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--snapshot-name') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, snap_name)
                    i = i + 1
                end if
            else if (trim(arg) == '--hot') then
                hot_mode = .true.
            else if (trim(arg) == '--tmux') then
                tmux_mode = .true.
            else if (trim(arg) == '--screen') then
                screen_mode = .true.
            else if (trim(arg) == '-f' .or. trim(arg) == '--file') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, arg)
                    i = i + 1
                    if (len_trim(arg) == 0) then
                        write(0, '(A)') 'Error: -f/--file requires a file path'
                        stop 1
                    end if
                    if (len_trim(input_files) > 0) then
                        input_files = trim(input_files) // ',' // trim(arg)
                    else
                        input_files = trim(arg)
                    end if
                else
                    write(0, '(A)') 'Error: -f/--file requires a file path'
                    stop 1
                end if
            else if (trim(arg) == '-F' .or. trim(arg) == '--file-path') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, arg)
                    i = i + 1
                    if (len_trim(arg) == 0) then
                        write(0, '(A)') 'Error: -F/--file-path requires a file path'
                        stop 1
                    end if
                    if (len_trim(input_file_paths) > 0) then
                        input_file_paths = trim(input_file_paths) // ',' // trim(arg)
                    else
                        input_file_paths = trim(arg)
                    end if
                else
                    write(0, '(A)') 'Error: -F/--file-path requires a file path'
                    stop 1
                end if
            else if (trim(arg) == '--account') then
                ! already processed in main pre-scan; skip this token and its value
                if (i+1 <= arg_count()) i = i + 1
            else
                if (len_trim(arg) > 0) then
                    if (arg(1:1) == '-') then
                        write(0, '(A,A)') 'Unknown option: ', trim(arg)
                        write(0, '(A)') 'Usage: ./un session [options]'
                        stop 1
                    end if
                end if
            end if
            i = i + 1
        end do

        ! Get API keys
        call get_credentials(public_key, secret_key, stat, account_index)
        if (stat /= 0) then
            write(0, '(A)') 'Error: No credentials found'
            stop 1
        end if

        ! Ids, -f paths and os reach our scripts through the environment
        if (len_trim(session_id) > 0) call validate_path_id(session_id, 'session')
        call set_env('UN_ID', trim(session_id))
        call set_env('UN_EXEC_CMD', trim(exec_cmd))
        call set_env('UN_FILES', trim(input_files))
        call set_env('UN_FILE_PATHS', trim(input_file_paths))
        call set_env('UN_OS', trim(target_os))
        call set_env('UN_SNAP_NAME', trim(snap_name))
        if (hot_mode) then
            call set_env('UN_HOT', 'true')
        else
            call set_env('UN_HOT', 'false')
        end if
        if (tmux_mode) then
            call set_env('UN_MULTIPLEXER', 'tmux')
        else if (screen_mode) then
            call set_env('UN_MULTIPLEXER', 'screen')
        else
            call set_env('UN_MULTIPLEXER', '')
        end if

        if (list_mode) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/sessions:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/sessions" ', &
                ') || exit 1; printf "%s\n" "$R" | ', &
                'jq -r ''.sessions[] | "\(.id) \(.shell) \(.status) \(.created_at)"'' ', &
                '2>/dev/null || echo "No active sessions"'
            call run_cli(full_cmd)
        else if (kill_mode .and. len_trim(session_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:DELETE:/sessions/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X DELETE "$UN_API/sessions/$UN_ID" ', &
                ') || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Session terminated: $UN_ID"'
            call run_cli(full_cmd)
        else if (freeze_mode) then
            if (len_trim(session_id) == 0) then
                write(0, '(A)') 'Error: --freeze requires a session ID'
                stop 1
            end if
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/sessions/$UN_ID/freeze:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions/$UN_ID/freeze" ', &
                ') || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Session frozen: $UN_ID"'
            call run_cli(full_cmd)
        else if (unfreeze_mode) then
            if (len_trim(session_id) == 0) then
                write(0, '(A)') 'Error: --unfreeze requires a session ID'
                stop 1
            end if
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/sessions/$UN_ID/unfreeze:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions/$UN_ID/unfreeze" ', &
                ') || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Session unfreezing: $UN_ID"'
            call run_cli(full_cmd)
        else if (boost_mode) then
            if (len_trim(session_id) == 0) then
                write(0, '(A)') 'Error: --boost requires a session ID'
                stop 1
            end if
            if (boost_vcpu > 0) then
                write(full_cmd, '(A,I0,20A)') &
                    'BODY="{\"vcpu\":', boost_vcpu, '}"; ', &
                    'TS=$(date +%s); ', &
                    'SIG=$(printf %s "$TS:POST:/sessions/$UN_ID/boost:$BODY" | sh -c "$UNSB_HMAC"); ', &
                    'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                    'sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions/$UN_ID/boost" ', &
                    '-H "Content-Type: application/json" ', &
                    '--data-binary @-) || exit 1; ', &
                    'printf "\033[32m%s\033[0m\n" "Session boosted: $UN_ID"'
            else
                write(full_cmd, '(20A)') &
                    'BODY="{}"; ', &
                    'TS=$(date +%s); ', &
                    'SIG=$(printf %s "$TS:POST:/sessions/$UN_ID/boost:$BODY" | sh -c "$UNSB_HMAC"); ', &
                    'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                    'sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions/$UN_ID/boost" ', &
                    '-H "Content-Type: application/json" ', &
                    '--data-binary @-) || exit 1; ', &
                    'printf "\033[32m%s\033[0m\n" "Session boosted: $UN_ID"'
            end if
            call run_cli(full_cmd)
        else if (unboost_mode) then
            if (len_trim(session_id) == 0) then
                write(0, '(A)') 'Error: --unboost requires a session ID'
                stop 1
            end if
            write(full_cmd, '(20A)') &
                'BODY="{}"; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/sessions/$UN_ID/unboost:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions/$UN_ID/unboost" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Session unboosted: $UN_ID"'
            call run_cli(full_cmd)
        else if (execute_mode) then
            if (len_trim(session_id) == 0 .or. len_trim(exec_cmd) == 0) then
                write(0, '(A)') 'Error: --execute requires ID and CMD'
                stop 1
            end if
            full_cmd = &
                'BODY=$(jq -cn --arg c "$UN_EXEC_CMD" ''{language: "bash", code: $c}'') || exit 1; ' // &
                'TS=$(date +%s); ' // &
                'SIG=$(printf %s "$TS:POST:/sessions/$UN_ID/execute:$BODY" | sh -c "$UNSB_HMAC"); ' // &
                'RESP=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ' // &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions/$UN_ID/execute" ' // &
                '-H "Content-Type: application/json" ' // &
                '--data-binary @-) || exit 1; ' // &
                'JID=$(printf "%s\n" "$RESP" | ' // &
                'jq -r ''if (.stdout // .result.stdout) == null or .status == "pending" ' // &
                'or .status == "running" or .status == "queued" ' // &
                'then .job_id // empty else empty end''); ' // &
                'if [ -n "$JID" ]; then ' // &
                'case "$JID" in *[!A-Za-z0-9_-]*) JID=;; esac; ' // &
                'if [ -z "$JID" ] || [ ${#JID} -gt 128 ]; then ' // &
                'echo "Error: server returned an invalid job id" >&2; exit 1; fi; ' // &
                'D=1; W=0; ST=; ' // &
                'while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); ' // &
                'D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); ' // &
                'SIG=$(printf %s "$TS:GET:/jobs/$JID:" | sh -c "$UNSB_HMAC"); ' // &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET ' // &
                '"$UN_API/jobs/$JID") || continue; ' // &
                'ST=$(printf "%s\n" "$R" | jq -r ".status // empty"); ' // &
                'case "$ST" in completed|failed|timeout|cancelled) RESP=$R; break;; esac; done; ' // &
                'case "$ST" in completed|failed|timeout|cancelled) ;; ' // &
                '*) echo "Error: job $JID not finished after ${W}s" >&2; exit 1;; esac; fi; ' // &
                'printf "%s\n" "$RESP" | jq -j ".stdout // .result.stdout // empty"; ' // &
                'printf "%s\n" "$RESP" | jq -j ".stderr // .result.stderr // empty" >&2; ' // &
                'EC=$(printf "%s\n" "$RESP" | jq -r ".exit_code // .result.exit_code // 0" 2>/dev/null); ' // &
                'case "$EC" in ''''|-|*[!0-9-]*) EC=1;; esac; ' // &
                'ST2=$(printf "%s\n" "$RESP" | jq -r ".status // .result.status // empty" 2>/dev/null); ' // &
                'if [ "$EC" = 0 ]; then case "$ST2" in failed|timeout|cancelled) ' // &
                'echo "Error: job $ST2" >&2; EC=1;; esac; fi; ' // &
                'if [ "$EC" -ne 0 ] 2>/dev/null; then ' // &
                '[ "$EC" -gt 0 ] && [ "$EC" -le 255 ] || EC=1; exit "$EC"; fi'
            call run_cli(full_cmd)
        else if (snap_mode .and. len_trim(session_id) > 0) then
            ! Live snapshot: --hot sends "hot": true (no freeze)
            write(full_cmd, '(20A)') &
                'BODY=$(jq -cn --arg n "$UN_SNAP_NAME" --argjson h "$UN_HOT" ', &
                '''{"hot": $h} + (if $n != "" then {name: $n} else {} end)'') || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/sessions/$UN_ID/snapshot:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions/$UN_ID/snapshot" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq .; ', &
                'printf "\033[32m%s\033[0m\n" "Snapshot created"'
            call run_cli(full_cmd)
        else
            ! jq builds every JSON string (file names, contents, os)
            write(full_cmd, '(30A)') &
                'FL=$(mktemp) || exit 1; trap ''rm -f "$FL"'' EXIT; ', &
                'sh -c "$UNSB_FILES" _ "$FL" || exit 1; ', &
                'BODY=$(jq -sc --arg os "$UN_OS" --arg mux "$UN_MULTIPLEXER" ''{shell: "bash"} + ', &
                '(if $os != "" then {os: $os} else {} end) + ', &
                '(if $mux != "" then {"multiplexer": $mux} else {} end) + ', &
                '(if length > 0 then {input_files: .} else {} end)'' "$FL") || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/sessions:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/sessions" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R"; ', &
                'printf "\033[33m%s\033[0m\n" "Session created (WebSocket required)"'
            call run_cli(full_cmd)
        end if
    end subroutine handle_session

    subroutine handle_service()
        character(len=8192) :: full_cmd
        character(len=256) :: arg, operation, service_type, service_name, op_arg
        character(len=4096) :: exec_cmd
        character(len=16) :: vcpu_str
        character(len=1024) :: service_id   ! wide enough to catch > 256-char IDs
        character(len=1024) :: fork_id
        character(len=1024) :: cron_id
        character(len=256) :: cron_sched
        character(len=2048) :: cron_cmd
        character(len=16) :: cron_mode
        character(len=64) :: mu_str
        character(len=1024) :: input_files, input_file_paths, public_key, secret_key
        character(len=2048) :: svc_envs, svc_env_file, env_action, env_target
        character(len=2048) :: svc_domains
        character(len=256) :: svc_ports, svc_network
        character(len=1024) :: boot_file
        character(len=4096) :: bootstrap
        character(len=256) :: snap_name
        integer :: i, k, ch_code, stat, ios, resize_vcpu, boot_unit
        integer :: max_unatt, excl_count
        logical :: list_mode, hot_mode, uod_mode, domains_set
        logical :: no_start_mode, json_mode, ports_set, network_set
        logical :: max_unatt_set

        list_mode = .false.
        hot_mode = .false.
        uod_mode = .false.
        domains_set = .false.
        no_start_mode = .false.
        json_mode = .false.
        ports_set = .false.
        network_set = .false.
        max_unatt_set = .false.
        max_unatt = 0
        excl_count = 0
        fork_id = ''
        cron_id = ''
        cron_sched = ''
        cron_cmd = ''
        cron_mode = ''
        mu_str = ''
        svc_domains = ''
        svc_ports = ''
        svc_network = ''
        boot_file = ''
        bootstrap = ''
        snap_name = ''
        operation = ''
        service_id = ''
        service_type = ''
        op_arg = ''
        exec_cmd = ''
        vcpu_str = ''
        service_name = ''
        input_files = ''
        input_file_paths = ''
        svc_envs = ''
        svc_env_file = ''
        env_action = ''
        env_target = ''
        resize_vcpu = 0

        ! Parse service arguments
        i = 2
        do while (i <= arg_count())
            call get_arg(i, arg)
            if (trim(arg) == '-l' .or. trim(arg) == '--list') then
                list_mode = .true.
            else if (trim(arg) == 'env') then
                if (i+2 <= arg_count()) then
                    call get_arg(i+1, env_action)
                    call get_arg(i+2, env_target)
                    i = i + 2
                end if
            else if (trim(arg) == '--name') then
                if (len_trim(operation) == 0) operation = 'create'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_name)
                    i = i + 1
                end if
            else if (trim(arg) == '--fork') then
                if (i+1 > arg_count()) then
                    write(0, '(A)') 'Error: --fork requires a service ID'
                    stop 1
                end if
                call get_arg(i+1, fork_id)
                i = i + 1
                if (len_trim(fork_id) == 0 .or. fork_id(1:1) == '-') then
                    write(0, '(A)') 'Error: --fork requires a service ID'
                    stop 1
                end if
                excl_count = excl_count + 1
                operation = 'fork'
            else if (len_trim(arg) >= 7 .and. arg(1:7) == '--fork=') then
                fork_id = arg(8:len_trim(arg))
                if (len_trim(fork_id) == 0) then
                    write(0, '(A)') 'Error: --fork requires a service ID'
                    stop 1
                end if
                excl_count = excl_count + 1
                operation = 'fork'
            else if (trim(arg) == '--cron') then
                if (i+1 > arg_count()) then
                    write(0, '(A)') 'Error: --cron requires a service ID'
                    stop 1
                end if
                call get_arg(i+1, cron_id)
                i = i + 1
                if (len_trim(cron_id) == 0 .or. cron_id(1:1) == '-') then
                    write(0, '(A)') 'Error: --cron requires a service ID'
                    stop 1
                end if
                excl_count = excl_count + 1
                cron_mode = 'get'
                operation = 'cron'
            else if (trim(arg) == '--cron-set') then
                if (i+3 > arg_count()) then
                    write(0, '(A)') &
                        'Error: --cron-set requires <service_id> <schedule> <command>'
                    stop 1
                end if
                call get_arg(i+1, cron_id)
                call get_arg(i+2, cron_sched)
                call get_arg(i+3, cron_cmd)
                i = i + 3
                if (len_trim(cron_id) == 0 .or. cron_id(1:1) == '-') then
                    write(0, '(A)') &
                        'Error: --cron-set requires <service_id> <schedule> <command>'
                    stop 1
                end if
                if (len_trim(cron_sched) == 0) then
                    write(0, '(A)') 'Error: --cron-set schedule must not be empty'
                    stop 1
                end if
                if (len_trim(cron_cmd) == 0) then
                    write(0, '(A)') 'Error: --cron-set command must not be empty'
                    stop 1
                end if
                excl_count = excl_count + 1
                cron_mode = 'set'
                operation = 'cron'
            else if (trim(arg) == '--cron-sync') then
                if (i+1 > arg_count()) then
                    write(0, '(A)') 'Error: --cron-sync requires a service ID'
                    stop 1
                end if
                call get_arg(i+1, cron_id)
                i = i + 1
                if (len_trim(cron_id) == 0 .or. cron_id(1:1) == '-') then
                    write(0, '(A)') 'Error: --cron-sync requires a service ID'
                    stop 1
                end if
                excl_count = excl_count + 1
                cron_mode = 'sync'
                operation = 'cron'
            else if (trim(arg) == '--cron-clear') then
                if (i+1 > arg_count()) then
                    write(0, '(A)') 'Error: --cron-clear requires a service ID'
                    stop 1
                end if
                call get_arg(i+1, cron_id)
                i = i + 1
                if (len_trim(cron_id) == 0 .or. cron_id(1:1) == '-') then
                    write(0, '(A)') 'Error: --cron-clear requires a service ID'
                    stop 1
                end if
                excl_count = excl_count + 1
                cron_mode = 'clear'
                operation = 'cron'
            else if (trim(arg) == '--max-unattended') then
                if (i+1 > arg_count()) then
                    write(0, '(A)') &
                        'Error: --max-unattended requires an integer 1-100'
                    stop 1
                end if
                call get_arg(i+1, mu_str)
                i = i + 1
                if (.not. parse_max_unattended_str(mu_str, max_unatt)) then
                    write(0, '(A,A)') &
                        'Error: --max-unattended requires an integer 1-100, got: ', &
                        trim(mu_str)
                    stop 1
                end if
                max_unatt_set = .true.
            else if (len_trim(arg) >= 17 .and. arg(1:17) == '--max-unattended=') then
                mu_str = arg(18:len_trim(arg))
                if (.not. parse_max_unattended_str(mu_str, max_unatt)) then
                    write(0, '(A,A)') &
                        'Error: --max-unattended requires an integer 1-100, got: ', &
                        trim(mu_str)
                    stop 1
                end if
                max_unatt_set = .true.
            else if (trim(arg) == '--no-start') then
                no_start_mode = .true.
            else if (trim(arg) == '--json') then
                json_mode = .true.
            else if (trim(arg) == '--type') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_type)
                    i = i + 1
                end if
            else if (trim(arg) == '--domains') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, svc_domains)
                    domains_set = .true.
                    i = i + 1
                else
                    write(0, '(A)') 'Error: --domains requires a value'
                    stop 1
                end if
            else if (trim(arg) == '--ports') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, svc_ports)
                    ports_set = .true.
                    i = i + 1
                else
                    write(0, '(A)') 'Error: --ports requires a value'
                    stop 1
                end if
            else if (len_trim(arg) >= 8 .and. arg(1:8) == '--ports=') then
                svc_ports = arg(9:len_trim(arg))
                ports_set = .true.
            else if (trim(arg) == '-n' .or. trim(arg) == '--network') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, svc_network)
                    network_set = .true.
                    i = i + 1
                else
                    write(0, '(A)') 'Error: -n/--network requires a value: zerotrust or semitrusted'
                    stop 1
                end if
                if (trim(svc_network) /= 'zerotrust' .and. trim(svc_network) /= 'semitrusted') then
                    write(0, '(A,A,A)') 'Error: invalid network mode ''', trim(svc_network), &
                        ''' (expected zerotrust or semitrusted)'
                    stop 1
                end if
            else if (len_trim(arg) >= 10 .and. arg(1:10) == '--network=') then
                svc_network = arg(11:len_trim(arg))
                network_set = .true.
                if (trim(svc_network) /= 'zerotrust' .and. trim(svc_network) /= 'semitrusted') then
                    write(0, '(A,A,A)') 'Error: invalid network mode ''', trim(svc_network), &
                        ''' (expected zerotrust or semitrusted)'
                    stop 1
                end if
            else if (trim(arg) == '--bootstrap') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, bootstrap)
                    i = i + 1
                end if
            else if (trim(arg) == '--bootstrap-file') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, boot_file)
                    i = i + 1
                end if
                if (len_trim(boot_file) == 0) then
                    write(0, '(A)') 'Error: --bootstrap-file requires a file path'
                    stop 1
                end if
                open(newunit=boot_unit, file=trim(boot_file), status='old', &
                     action='read', access='stream', iostat=stat)
                if (stat /= 0) then
                    write(0, '(A,A)') 'Error: cannot read bootstrap file: ', trim(boot_file)
                    stop 1
                end if
                close(boot_unit)
            else if (trim(arg) == '--snapshot') then
                operation = 'snapshot'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--snapshot-name') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, snap_name)
                    i = i + 1
                end if
            else if (trim(arg) == '--hot') then
                hot_mode = .true.
            else if (trim(arg) == '--unfreeze-on-demand') then
                uod_mode = .true.
            else if (trim(arg) == '-e' .or. trim(arg) == '--env') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, arg)
                    if (len_trim(svc_envs) > 0) then
                        svc_envs = trim(svc_envs) // char(10) // trim(arg)
                    else
                        svc_envs = trim(arg)
                    end if
                    i = i + 1
                end if
            else if (trim(arg) == '--env-file') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, svc_env_file)
                    i = i + 1
                end if
            else if (trim(arg) == '-f' .or. trim(arg) == '--file') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, arg)
                    i = i + 1
                    if (len_trim(arg) == 0) then
                        write(0, '(A)') 'Error: -f/--file requires a file path'
                        stop 1
                    end if
                    if (len_trim(input_files) > 0) then
                        input_files = trim(input_files) // ',' // trim(arg)
                    else
                        input_files = trim(arg)
                    end if
                else
                    write(0, '(A)') 'Error: -f/--file requires a file path'
                    stop 1
                end if
            else if (trim(arg) == '-F' .or. trim(arg) == '--file-path') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, arg)
                    i = i + 1
                    if (len_trim(arg) == 0) then
                        write(0, '(A)') 'Error: -F/--file-path requires a file path'
                        stop 1
                    end if
                    if (len_trim(input_file_paths) > 0) then
                        input_file_paths = trim(input_file_paths) // ',' // trim(arg)
                    else
                        input_file_paths = trim(arg)
                    end if
                else
                    write(0, '(A)') 'Error: -F/--file-path requires a file path'
                    stop 1
                end if
            else if (trim(arg) == '--info') then
                operation = 'info'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--logs') then
                operation = 'logs'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--tail') then
                operation = 'tail'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                else
                    write(0, '(A)') 'Error: --tail requires service ID'
                    stop 1
                end if
            else if (trim(arg) == '--freeze') then
                operation = 'sleep'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--unfreeze') then
                operation = 'wake'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--destroy') then
                operation = 'destroy'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--lock') then
                operation = 'lock'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--unlock') then
                operation = 'unlock'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--redeploy') then
                operation = 'redeploy'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--resize') then
                operation = 'resize'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--vcpu' .or. trim(arg) == '-v') then
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, arg)
                    i = i + 1
                    if (len_trim(arg) == 0) then
                        write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                        stop 1
                    end if
                    do k = 1, len_trim(arg)
                        ch_code = iachar(arg(k:k))
                        if (ch_code < 48 .or. ch_code > 57) then
                            write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                            stop 1
                        end if
                    end do
                    read(arg, *, iostat=ios) resize_vcpu
                    if (ios /= 0 .or. resize_vcpu < 1 .or. resize_vcpu > 8) then
                        write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                        stop 1
                    end if
                else
                    write(0, '(A)') 'Error: --vcpu requires a value'
                    stop 1
                end if
            else if (len_trim(arg) >= 7 .and. arg(1:7) == '--vcpu=') then
                arg = arg(8:len_trim(arg))
                if (len_trim(arg) == 0) then
                    write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                    stop 1
                end if
                do k = 1, len_trim(arg)
                    ch_code = iachar(arg(k:k))
                    if (ch_code < 48 .or. ch_code > 57) then
                        write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                        stop 1
                    end if
                end do
                read(arg, *, iostat=ios) resize_vcpu
                if (ios /= 0 .or. resize_vcpu < 1 .or. resize_vcpu > 8) then
                    write(0, '(A)') 'Error: --vcpu must be between 1 and 8'
                    stop 1
                end if
            else if (trim(arg) == '--dump-bootstrap') then
                operation = 'dump-bootstrap'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
            else if (trim(arg) == '--dump-file') then
                ! Only records our output path (UN_ARG); --dump-bootstrap
                ! keeps operation = 'dump-bootstrap' in either flag order
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, op_arg)
                    i = i + 1
                end if
            else if (trim(arg) == '--execute') then
                operation = 'execute'
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, service_id)
                    i = i + 1
                end if
                if (i+1 <= arg_count()) then
                    call get_arg(i+1, exec_cmd)
                    i = i + 1
                end if
            else if (trim(arg) == '--set-unfreeze-on-demand') then
                operation = 'set-unfreeze-on-demand'
                if (i+2 > arg_count()) then
                    write(0, '(A)') 'Error: --set-unfreeze-on-demand requires service ID and true|false'
                    stop 1
                end if
                call get_arg(i+1, service_id)
                call get_arg(i+2, op_arg)
                i = i + 2
                if (len_trim(service_id) == 0 .or. len_trim(op_arg) == 0) then
                    write(0, '(A)') 'Error: --set-unfreeze-on-demand requires service ID and true|false'
                    stop 1
                end if
            else if (trim(arg) == '--show-freeze-page' .or. trim(arg) == '--no-show-freeze-page' &
                .or. trim(arg) == '--auto-unfreeze' .or. trim(arg) == '--no-auto-unfreeze') then
                if (trim(arg) == '--show-freeze-page') then
                    operation = 'set-show-freeze-page'
                    op_arg = 'true'
                else if (trim(arg) == '--no-show-freeze-page') then
                    operation = 'set-show-freeze-page'
                    op_arg = 'false'
                else if (trim(arg) == '--auto-unfreeze') then
                    operation = 'set-unfreeze-on-demand'
                    op_arg = 'true'
                else
                    operation = 'set-unfreeze-on-demand'
                    op_arg = 'false'
                end if
                if (i+1 > arg_count()) then
                    write(0, '(A,A,A)') 'Error: ', trim(arg), ' requires a service ID'
                    stop 1
                end if
                call get_arg(i+1, service_id)
                i = i + 1
                if (len_trim(service_id) == 0 .or. service_id(1:1) == '-') then
                    write(0, '(A,A,A)') 'Error: ', trim(arg), ' requires a service ID'
                    stop 1
                end if
            else if (trim(arg) == '--add-domain' .or. trim(arg) == '--remove-domain' &
                .or. trim(arg) == '--set-domains') then
                if (trim(arg) == '--add-domain') then
                    operation = 'add-domain'
                else if (trim(arg) == '--remove-domain') then
                    operation = 'remove-domain'
                else
                    operation = 'set-domains'
                end if
                if (i+1 > arg_count()) then
                    write(0, '(A,A,A)') 'Error: ', trim(arg), ' requires service ID'
                    stop 1
                end if
                call get_arg(i+1, service_id)
                i = i + 1
                if (len_trim(service_id) == 0 .or. service_id(1:1) == '-') then
                    write(0, '(A,A,A)') 'Error: ', trim(arg), ' requires service ID'
                    stop 1
                end if
            end if
            i = i + 1
        end do

        if (excl_count > 1) then
            write(0, '(A)') 'Error: only one of --fork, --cron, --cron-set, ' // &
                '--cron-sync, --cron-clear may be specified'
            stop 1
        end if

        if (no_start_mode .and. len_trim(fork_id) == 0) then
            write(0, '(A)') 'Error: --no-start applies to --fork'
            stop 1
        end if

        if (max_unatt_set .and. trim(cron_mode) /= 'set' &
            .and. trim(cron_mode) /= 'sync') then
            write(0, '(A)') &
                'Error: --max-unattended applies only to --cron-set or --cron-sync'
            stop 1
        end if

        if (len_trim(cron_mode) > 0) then
            call validate_path_id(cron_id, 'service')
        end if

        if (len_trim(fork_id) > 0) then
            call validate_path_id(fork_id, 'service')
            if (ports_set) then
                if (.not. validate_strict_ports(svc_ports)) then
                    write(0, '(A,A,A)') 'Error: --ports must be comma-separated ' // &
                        'port numbers 1-65535 (got ''', trim(svc_ports), ''')'
                    stop 1
                end if
            end if
        end if

        if ((trim(operation) == 'add-domain' .or. trim(operation) == 'remove-domain' &
            .or. trim(operation) == 'set-domains') .and. .not. domains_set) then
            write(0, '(A,A)') 'Error: --domains required with --', trim(operation)
            stop 1
        end if

        ! Get API keys
        call get_credentials(public_key, secret_key, stat, account_index)
        if (stat /= 0) then
            write(0, '(A)') 'Error: No credentials found'
            stop 1
        end if

        ! Every user-supplied value reaches our scripts through the
        ! environment and is referenced there double-quoted ("$UN_ID")
        if (len_trim(service_id) > 0) call validate_path_id(service_id, 'service')
        if (len_trim(env_action) > 0) call validate_path_id(env_target, 'service')
        call set_env('UN_ID', trim(service_id))
        call set_env('UN_TARGET', trim(env_target))
        call set_env('UN_ENVS', trim(svc_envs))
        call set_env('UN_ENV_FILE', trim(svc_env_file))
        call set_env('UN_NAME', trim(service_name))
        call set_env('UN_ARG', trim(op_arg))         ! dump file or unfreeze value
        call set_env('UN_STYPE', trim(service_type))
        call set_env('UN_EXEC_CMD', trim(exec_cmd))
        if (resize_vcpu > 0) then
            write(vcpu_str, '(I0)') resize_vcpu
        end if
        call set_env('UN_VCPU', trim(vcpu_str))
        call set_env('UN_OS', trim(target_os))
        call set_env('UN_DOMAINS', trim(svc_domains))
        call set_env('UN_PORTS', trim(svc_ports))
        call set_env('UN_NETWORK', trim(svc_network))
        call set_env('UN_FILES', trim(input_files))
        call set_env('UN_FILE_PATHS', trim(input_file_paths))
        call set_env('UN_BOOT_FILE', trim(boot_file))
        call set_env('UN_BOOT', trim(bootstrap))
        call set_env('UN_SNAP_NAME', trim(snap_name))
        if (hot_mode) then
            call set_env('UN_HOT', 'true')
        else
            call set_env('UN_HOT', 'false')
        end if
        if (uod_mode) then
            call set_env('UN_UOD', 'true')
        else
            call set_env('UN_UOD', '')
        end if

        ! Handle cron before --name service creation
        if (len_trim(cron_mode) > 0) then
            if (trim(cron_mode) == 'get') then
                call service_cron_get(trim(cron_id), stat, json_out=json_mode, &
                                      public_key=trim(public_key), &
                                      secret_key=trim(secret_key))
            else if (trim(cron_mode) == 'set') then
                if (max_unatt_set) then
                    call service_cron_set(trim(cron_id), trim(cron_sched), &
                                          trim(cron_cmd), stat, &
                                          max_unattended=max_unatt, &
                                          json_out=json_mode, &
                                          public_key=trim(public_key), &
                                          secret_key=trim(secret_key))
                else
                    call service_cron_set(trim(cron_id), trim(cron_sched), &
                                          trim(cron_cmd), stat, &
                                          json_out=json_mode, &
                                          public_key=trim(public_key), &
                                          secret_key=trim(secret_key))
                end if
            else if (trim(cron_mode) == 'sync') then
                if (max_unatt_set) then
                    call service_cron_sync(trim(cron_id), stat, &
                                           max_unattended=max_unatt, &
                                           json_out=json_mode, &
                                           public_key=trim(public_key), &
                                           secret_key=trim(secret_key))
                else
                    call service_cron_sync(trim(cron_id), stat, &
                                           json_out=json_mode, &
                                           public_key=trim(public_key), &
                                           secret_key=trim(secret_key))
                end if
            else
                call service_cron_clear(trim(cron_id), stat, json_out=json_mode, &
                                        public_key=trim(public_key), &
                                        secret_key=trim(secret_key))
            end if
            if (stat /= 0) stop 1
            return
        end if

        ! Handle fork before --name service creation
        if (len_trim(fork_id) > 0) then
            if (resize_vcpu > 0) then
                if (no_start_mode) then
                    call service_fork(trim(fork_id), stat, name=trim(service_name), &
                                      ports=trim(svc_ports), vcpu=resize_vcpu, &
                                      network_mode=trim(svc_network), start=.false., &
                                      json_out=json_mode, public_key=trim(public_key), &
                                      secret_key=trim(secret_key))
                else
                    call service_fork(trim(fork_id), stat, name=trim(service_name), &
                                      ports=trim(svc_ports), vcpu=resize_vcpu, &
                                      network_mode=trim(svc_network), &
                                      json_out=json_mode, public_key=trim(public_key), &
                                      secret_key=trim(secret_key))
                end if
            else
                if (no_start_mode) then
                    call service_fork(trim(fork_id), stat, name=trim(service_name), &
                                      ports=trim(svc_ports), &
                                      network_mode=trim(svc_network), start=.false., &
                                      json_out=json_mode, public_key=trim(public_key), &
                                      secret_key=trim(secret_key))
                else
                    call service_fork(trim(fork_id), stat, name=trim(service_name), &
                                      ports=trim(svc_ports), &
                                      network_mode=trim(svc_network), &
                                      json_out=json_mode, public_key=trim(public_key), &
                                      secret_key=trim(secret_key))
                end if
            end if
            if (stat /= 0) stop 1
            return
        end if

        ! Handle env subcommand
        if (len_trim(env_action) > 0) then
            if (trim(env_action) == 'status') then
                write(full_cmd, '(20A)') &
                    'TS=$(date +%s); ', &
                    'SIG=$(printf %s "$TS:GET:/services/$UN_TARGET/env:" | ', &
                    'sh -c "$UNSB_HMAC"); ', &
                    'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/services/$UN_TARGET/env" ', &
                    ') || exit 1; printf "%s\n" "$R" | jq .'
                call run_cli(full_cmd)
                return
            else if (trim(env_action) == 'set') then
                write(full_cmd, '(50A)') &
                    'ENV_CONTENT=""; ', &
                    'ENV_LINES="$UN_ENVS"; ', &
                    'if [ -n "$ENV_LINES" ]; then ', &
                    'ENV_CONTENT="$ENV_LINES"; ', &
                    'fi; ', &
                    'ENV_FILE="$UN_ENV_FILE"; ', &
                    'if [ -n "$ENV_FILE" ] && [ -f "$ENV_FILE" ]; then ', &
                    'while IFS= read -r line || [ -n "$line" ]; do ', &
                    'case "$line" in "#"*|"") continue ;; esac; ', &
                    'if [ -n "$ENV_CONTENT" ]; then ENV_CONTENT="$ENV_CONTENT', char(10), '"; fi; ', &
                    'ENV_CONTENT="$ENV_CONTENT$line"; ', &
                    'done < "$ENV_FILE"; fi; ', &
                    'if [ -z "$ENV_CONTENT" ]; then ', &
                    'printf "\033[31m%s\033[0m\n" "Error: No environment variables to set" >&2; exit 1; fi; ', &
                    'TS=$(date +%s); ', &
                    'SIG=$(printf %s "$TS:PUT:/services/$UN_TARGET/env:$ENV_CONTENT" | ', &
                    'sh -c "$UNSB_HMAC"); ', &
                    'R=$(printf %s "$ENV_CONTENT" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                    'sh -c "$UNSB_CURL" _ -X PUT "$UN_API/services/$UN_TARGET/env" ', &
                    '-H "Content-Type: text/plain" ', &
                    '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq .'
                call run_cli(full_cmd)
                return
            else if (trim(env_action) == 'export') then
                write(full_cmd, '(20A)') &
                    'TS=$(date +%s); ', &
                    'SIG=$(printf %s "$TS:POST:/services/$UN_TARGET/env/export:" | ', &
                    'sh -c "$UNSB_HMAC"); ', &
                    'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_TARGET/env/export" ', &
                    ') || exit 1; printf "%s\n" "$R" | jq -r ".env // .content // empty"'
                call run_cli(full_cmd)
                return
            else if (trim(env_action) == 'delete') then
                write(full_cmd, '(20A)') &
                    'TS=$(date +%s); ', &
                    'SIG=$(printf %s "$TS:DELETE:/services/$UN_TARGET/env:" | ', &
                    'sh -c "$UNSB_HMAC"); ', &
                    'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X DELETE "$UN_API/services/$UN_TARGET/env" ', &
                    ') || exit 1; ', &
                    'printf "\033[32m%s\033[0m\n" "Vault deleted for: $UN_TARGET"'
                call run_cli(full_cmd)
                return
            else
                write(0, '(A,A)') 'Error: Unknown env action: ', trim(env_action)
                write(0, '(A)') 'Usage: ./un service env <status|set|export|delete> <service_id>'
                stop 1
            end if
        end if

        if (list_mode) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/services:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/services" ', &
                ') || exit 1; printf "%s\n" "$R" | ', &
                'jq -r ''.services[] | "\(.id) \(.name) \(.status)"'' ', &
                '2>/dev/null || echo "No services"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'info' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/services/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/services/$UN_ID" ', &
                ') || exit 1; printf "%s\n" "$R" | jq .'
            call run_cli(full_cmd)
        else if (trim(operation) == 'logs' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/services/$UN_ID/logs:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/services/$UN_ID/logs?all=true" ', &
                ') || exit 1; printf "%s\n" "$R" | jq -r ".log // .logs // empty"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'tail') then
            if (len_trim(service_id) == 0) then
                write(0, '(A)') 'Error: --tail requires service ID'
                stop 1
            end if
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/services/$UN_ID/logs:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/services/$UN_ID/logs" ', &
                ') || exit 1; printf "%s\n" "$R" | jq -r ".log // .logs // empty"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'sleep' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/freeze:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/freeze" ', &
                ') || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service frozen: $UN_ID"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'wake' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/unfreeze:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/unfreeze" ', &
                ') || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service unfreezing: $UN_ID"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'redeploy' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(60A)') &
                'FL=$(mktemp) || exit 1; trap ''rm -f "$FL"'' EXIT; ', &
                'sh -c "$UNSB_FILES" _ "$FL" || exit 1; ', &
                'BC=; [ -z "$UN_BOOT_FILE" ] || BC=$(cat -- "$UN_BOOT_FILE") || ', &
                '{ echo "Error: cannot read bootstrap file: $UN_BOOT_FILE" >&2; exit 1; }; ', &
                'BODY=$(jq -sc --arg b "$UN_BOOT" --arg bc "$BC" ', &
                '''{} + (if $b != "" then {bootstrap: $b} else {} end) + ', &
                '(if $bc != "" then {bootstrap_content: $bc} else {} end) + ', &
                '(if length > 0 then {input_files: .} else {} end)'' "$FL") || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/redeploy:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/redeploy" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service redeployed: $UN_ID"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'snapshot' .and. len_trim(service_id) > 0) then
            ! Live snapshot: --hot sends "hot": true (no freeze)
            write(full_cmd, '(20A)') &
                'BODY=$(jq -cn --arg n "$UN_SNAP_NAME" --argjson h "$UN_HOT" ', &
                '''{"hot": $h} + (if $n != "" then {name: $n} else {} end)'') || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/snapshot:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/snapshot" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq .; ', &
                'printf "\033[32m%s\033[0m\n" "Snapshot created"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'destroy' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(50A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:DELETE:/services/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'HF=$(mktemp) || exit 1; ' // &
                    'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | ' // &
                    'curl -s --connect-timeout 30 --max-time 120 -K - ' // &
                        '-D "$HF" -w "\n%{http_code}" -X DELETE "$UN_API/services/$UN_ID"); ', &
                'HTTP_CODE=$(echo "$RESP" | tail -n1); ', &
                'BODY=$(echo "$RESP" | sed ''$d''); ', &
                'printf %s "$BODY" | sh -c "$UNSB_PAYERR" _ "$HTTP_CODE" "$HF"; PE=$?; ', &
                'rm -f "$HF"; [ "$PE" -eq 0 ] || exit 1; ', &
                'if [ "$HTTP_CODE" = "428" ]; then ', &
                'CHALLENGE_ID=$(echo "$BODY" | jq -r ".challenge_id // empty"); ', &
                'printf "\033[33m%s\033[0m\n" "Confirmation required. Check your email for a one-time code." >&2; ', &
                'if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; ' // &
                    're-run interactively" >&2; exit 1; fi; ' // &
                    'echo -n "Enter OTP: " >&2; read OTP; ', &
                'if [ -z "$OTP" ]; then printf "\033[31m%s\033[0m\n" "Error: Operation cancelled" >&2; exit 1; fi; ', &
                'TS2=$(date +%s); ', &
                'SIG2=$(printf %s "$TS2:DELETE:/services/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" UNSB_OTP="$OTP" UNSB_CH="$CHALLENGE_ID" ', &
                'sh -c "$UNSB_CURL" _ -X DELETE "$UN_API/services/$UN_ID") || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service destroyed: $UN_ID"; ', &
                'elif [ "$HTTP_CODE" = "200" ] || [ "$HTTP_CODE" = "204" ]; then ', &
                'printf "\033[32m%s\033[0m\n" "Service destroyed: $UN_ID"; ', &
                'else printf "\033[31m%s\033[0m\n" "Error: HTTP $HTTP_CODE" >&2; echo "$BODY" >&2; exit 1; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'lock' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/lock:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/lock" ', &
                ') || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service locked: $UN_ID"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'unlock' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(50A)') &
                'TS=$(date +%s); BODY="{}"; ', &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/unlock:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'HF=$(mktemp) || exit 1; ' // &
                    'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | ' // &
                    'curl -s --connect-timeout 30 --max-time 120 -K - ' // &
                        '-D "$HF" -w "\n%{http_code}" -X POST "$UN_API/services/$UN_ID/unlock" ', &
                '-H "Content-Type: application/json" -d {}); ', &
                'HTTP_CODE=$(echo "$RESP" | tail -n1); ', &
                'RESPBODY=$(echo "$RESP" | sed ''$d''); ', &
                'printf %s "$RESPBODY" | sh -c "$UNSB_PAYERR" _ "$HTTP_CODE" "$HF"; PE=$?; ', &
                'rm -f "$HF"; [ "$PE" -eq 0 ] || exit 1; ', &
                'if [ "$HTTP_CODE" = "428" ]; then ', &
                'CHALLENGE_ID=$(echo "$RESPBODY" | jq -r ".challenge_id // empty"); ', &
                'printf "\033[33m%s\033[0m\n" "Confirmation required. Check your email for a one-time code." >&2; ', &
                'if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; ' // &
                    're-run interactively" >&2; exit 1; fi; ' // &
                    'echo -n "Enter OTP: " >&2; read OTP; ', &
                'if [ -z "$OTP" ]; then printf "\033[31m%s\033[0m\n" "Error: Operation cancelled" >&2; exit 1; fi; ', &
                'TS2=$(date +%s); ', &
                'SIG2=$(printf %s "$TS2:POST:/services/$UN_ID/unlock:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" UNSB_OTP="$OTP" UNSB_CH="$CHALLENGE_ID" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/unlock" ', &
                '-H "Content-Type: application/json" -d {}) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service unlocked: $UN_ID"; ', &
                'elif [ "$HTTP_CODE" = "200" ] || [ "$HTTP_CODE" = "204" ]; then ', &
                'printf "\033[32m%s\033[0m\n" "Service unlocked: $UN_ID"; ', &
                'else printf "\033[31m%s\033[0m\n" "Error: HTTP $HTTP_CODE" >&2; echo "$RESPBODY" >&2; exit 1; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'resize' .and. len_trim(service_id) > 0) then
            if (resize_vcpu < 1 .or. resize_vcpu > 8) then
                write(0, '(A)') char(27)//'[31mError: --vcpu must be between 1 and 8'//char(27)//'[0m'
                stop 1
            end if
            ! resize_vcpu is a validated integer (1-8), written with I0
            write(full_cmd, '(A,I0,40A)') &
                'VCPU=', resize_vcpu, '; ', &
                'case "$VCPU" in ""|*[!0-9]*|0*) echo "Error: vcpu must be a positive integer" >&2; exit 1;; esac; ', &
                'RAM=$((VCPU * 2)); ', &
                'BODY="{\"vcpu\":$VCPU}"; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:PATCH:/services/$UN_ID:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X PATCH "$UN_API/services/$UN_ID" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service resized to $VCPU vCPU, $RAM GB RAM"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'set-unfreeze-on-demand' .and. len_trim(service_id) > 0) then
            ! op_arg holds the enabled value (true/false/1/0)
            write(full_cmd, '(30A)') &
                'ENABLED_STR=$(printf %s "$UN_ARG" | tr "[:upper:]" "[:lower:]"); ', &
                'case "$ENABLED_STR" in true|1) ENABLED=true;; false|0) ENABLED=false;; ', &
                '*) echo "Error: --set-unfreeze-on-demand requires true/false or 1/0" >&2; exit 1;; esac; ', &
                'BODY="{\"unfreeze_on_demand\":$ENABLED}"; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:PATCH:/services/$UN_ID:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X PATCH "$UN_API/services/$UN_ID" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service unfreeze_on_demand set to $ENABLED: $UN_ID"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'set-show-freeze-page' .and. len_trim(service_id) > 0) then
            write(full_cmd, '(30A)') &
                'ENABLED="$UN_ARG"; ', &
                'BODY="{\"show_freeze_page\":$ENABLED}"; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:PATCH:/services/$UN_ID:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X PATCH "$UN_API/services/$UN_ID" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Service show_freeze_page set to $ENABLED: $UN_ID"'
            call run_cli(full_cmd)
        else if ((trim(operation) == 'add-domain' .or. trim(operation) == 'remove-domain' &
            .or. trim(operation) == 'set-domains') .and. len_trim(service_id) > 0) then
            if (trim(operation) == 'add-domain') then
                call set_env('UN_DOMAINS_KEY', 'add')
            else if (trim(operation) == 'remove-domain') then
                call set_env('UN_DOMAINS_KEY', 'remove')
            else
                call set_env('UN_DOMAINS_KEY', 'custom_domains')
            end if
            write(full_cmd, '(40A)') &
                'BODY=$(jq -cn --arg k "$UN_DOMAINS_KEY" --arg d "$UN_DOMAINS" ', &
                '''($d | split(",") | map(gsub("^[[:space:]]+|[[:space:]]+$"; "")) | ', &
                'map(select(length > 0))) as $arr | ', &
                'if ($k == "add" or $k == "remove") and ($arr | length) == 0 ', &
                'then error("empty") else {($k): $arr} end'' 2>/dev/null) || ', &
                '{ echo "Error: --domains must contain at least one domain" >&2; exit 1; }; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:PUT:/services/$UN_ID/domains:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X PUT ', &
                '"$UN_API/services/$UN_ID/domains" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-'
            call run_cli(full_cmd)
        else if (trim(operation) == 'dump-bootstrap' .and. len_trim(service_id) > 0) then
            ! An async run answers HTTP 202 {job_id} with no stdout: poll
            ! GET /jobs/ID (signed like every GET) with a 1,2,4,5,5.. s backoff
            ! until a terminal status, giving up loudly after 600 s
            write(full_cmd, '(80A)') &
                'echo "Fetching bootstrap script from $UN_ID..." >&2; ', &
                'BODY=''{"command":"cat /tmp/bootstrap.sh"}''; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/execute:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'RESP=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/execute" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'JID=$(printf "%s\n" "$RESP" | ', &
                'jq -r "select((.stdout // .result.stdout) == null) | .job_id // empty"); ', &
                'if [ -n "$JID" ]; then ', &
                'case "$JID" in *[!A-Za-z0-9_-]*) JID=;; esac; ', &
                'if [ -z "$JID" ] || [ ${#JID} -gt 128 ]; then ', &
                'echo "Error: server returned an invalid job id" >&2; exit 1; fi; ', &
                'D=1; W=0; ST=; ', &
                'while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); ', &
                'D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/jobs/$JID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/jobs/$JID") || continue; ', &
                'ST=$(printf "%s\n" "$R" | jq -r ".status // empty"); ', &
                'case "$ST" in completed|failed|timeout|cancelled) RESP=$R; break;; esac; done; ', &
                'case "$ST" in completed|failed|timeout|cancelled) ;; ', &
                '*) echo "Error: job $JID not finished after ${W}s" >&2; exit 1;; esac; fi; ', &
                'EC=$(printf "%s\n" "$RESP" | jq -r ".exit_code // .result.exit_code // 0"); ', &
                'if [ "$EC" != 0 ]; then echo "Error: Failed to fetch bootstrap (exit $EC)" >&2; exit 1; fi; ', &
                'STDOUT=$(echo "$RESP" | jq -r ".stdout // .result.stdout // empty"); ', &
                'if [ -n "$STDOUT" ]; then ', &
                'if [ -n "$UN_ARG" ]; then ', &
                'if [ -L "$UN_ARG" ]; then echo "Error: refusing to write through symlink: $UN_ARG" >&2; exit 1; fi; ', &
                'DT=$(mktemp "$(dirname -- "$UN_ARG")/.un-bootstrap.XXXXXX") || exit 1; ', &
                'if chmod 600 "$DT" && printf "%s\n" "$STDOUT" > "$DT" && mv -f -- "$DT" "$UN_ARG"; then ', &
                'echo "Bootstrap saved to $UN_ARG"; ', &
                'else rm -f -- "$DT"; echo "Error: could not write $UN_ARG" >&2; exit 1; fi; ', &
                'else echo "$STDOUT"; fi; ', &
                'else printf "\033[31m%s\033[0m\n" "Error: Failed to fetch bootstrap" >&2; exit 1; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'execute') then
            if (len_trim(service_id) == 0 .or. len_trim(exec_cmd) == 0) then
                write(0, '(A)') 'Error: --execute requires ID and CMD'
                stop 1
            end if
            full_cmd = &
                'BODY=$(jq -cn --arg c "$UN_EXEC_CMD" ''{command: $c}'') || exit 1; ' // &
                'TS=$(date +%s); ' // &
                'SIG=$(printf %s "$TS:POST:/services/$UN_ID/execute:$BODY" | sh -c "$UNSB_HMAC"); ' // &
                'RESP=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ' // &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/services/$UN_ID/execute" ' // &
                '-H "Content-Type: application/json" ' // &
                '--data-binary @-) || exit 1; ' // &
                'JID=$(printf "%s\n" "$RESP" | ' // &
                'jq -r ''if (.stdout // .result.stdout) == null or .status == "pending" ' // &
                'or .status == "running" or .status == "queued" ' // &
                'then .job_id // empty else empty end''); ' // &
                'if [ -n "$JID" ]; then ' // &
                'case "$JID" in *[!A-Za-z0-9_-]*) JID=;; esac; ' // &
                'if [ -z "$JID" ] || [ ${#JID} -gt 128 ]; then ' // &
                'echo "Error: server returned an invalid job id" >&2; exit 1; fi; ' // &
                'D=1; W=0; ST=; ' // &
                'while [ $W -lt 600 ]; do sleep $D; W=$((W + D)); ' // &
                'D=$((D * 2)); [ $D -le 5 ] || D=5; TS=$(date +%s); ' // &
                'SIG=$(printf %s "$TS:GET:/jobs/$JID:" | sh -c "$UNSB_HMAC"); ' // &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET ' // &
                '"$UN_API/jobs/$JID") || continue; ' // &
                'ST=$(printf "%s\n" "$R" | jq -r ".status // empty"); ' // &
                'case "$ST" in completed|failed|timeout|cancelled) RESP=$R; break;; esac; done; ' // &
                'case "$ST" in completed|failed|timeout|cancelled) ;; ' // &
                '*) echo "Error: job $JID not finished after ${W}s" >&2; exit 1;; esac; fi; ' // &
                'printf "%s\n" "$RESP" | jq -j ".stdout // .result.stdout // empty"; ' // &
                'printf "%s\n" "$RESP" | jq -j ".stderr // .result.stderr // empty" >&2; ' // &
                'EC=$(printf "%s\n" "$RESP" | jq -r ".exit_code // .result.exit_code // 0" 2>/dev/null); ' // &
                'case "$EC" in ''''|-|*[!0-9-]*) EC=1;; esac; ' // &
                'ST2=$(printf "%s\n" "$RESP" | jq -r ".status // .result.status // empty" 2>/dev/null); ' // &
                'if [ "$EC" = 0 ]; then case "$ST2" in failed|timeout|cancelled) ' // &
                'echo "Error: job $ST2" >&2; EC=1;; esac; fi; ' // &
                'if [ "$EC" -ne 0 ] 2>/dev/null; then ' // &
                '[ "$EC" -gt 0 ] && [ "$EC" -le 255 ] || EC=1; exit "$EC"; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'create' .and. len_trim(service_name) > 0) then
            ! --bootstrap-file -> bootstrap_content; -f -> input_files; --ports -> ports; -n -> network_mode
            write(full_cmd, '(100A)') &
                'FL=$(mktemp) || exit 1; trap ''rm -f "$FL"'' EXIT; ', &
                'sh -c "$UNSB_FILES" _ "$FL" || exit 1; ', &
                'BC=; [ -z "$UN_BOOT_FILE" ] || BC=$(cat -- "$UN_BOOT_FILE") || ', &
                '{ echo "Error: cannot read bootstrap file: $UN_BOOT_FILE" >&2; exit 1; }; ', &
                'BODY=$(jq -sc --arg n "$UN_NAME" --arg os "$UN_OS" --arg d "$UN_DOMAINS" ', &
                '--arg p "$UN_PORTS" --arg net "$UN_NETWORK" --arg uod "$UN_UOD" ', &
                '--arg b "$UN_BOOT" --arg bc "$BC" --arg t "$UN_STYPE" --arg v "$UN_VCPU" ''{name: $n} + ', &
                '(if $os != "" then {os: $os} else {} end) + ', &
                '(if $t != "" then {service_type: $t} else {} end) + ', &
                '(if $v != "" then {vcpu: ($v | tonumber)} else {} end) + ', &
                '(if $p != "" then {ports: ($p | split(",") | map(ltrimstr(" ") | rtrimstr(" ")) | ', &
                'map(select(. != "")) | if length == 0 then error("invalid ports") else . end | ', &
                'map(if test("^[0-9]+$") then tonumber else error("invalid port: " + .) end | ', &
                'if . >= 1 and . <= 65535 then . else error("port out of range") end))} else {} end) + ', &
                '(if $net != "" then {network_mode: $net} else {} end) + ', &
                '(if $uod == "true" then {unfreeze_on_demand: true} else {} end) + ', &
                '(if $b != "" then {bootstrap: $b} else {} end) + ', &
                '(if $bc != "" then {bootstrap_content: $bc} else {} end) + ', &
                '(if $d != "" then {custom_domains: ($d | split(",") | ', &
                'map(ltrimstr(" ") | rtrimstr(" ")) | map(select(. != "")))} else {} end) + ', &
                '(if length > 0 then {input_files: .} else {} end)'' "$FL") || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/services:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'RESP=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/services" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'SVC_ID=$(echo "$RESP" | jq -r ".service_id // .id // empty"); ', &
                'if [ -n "$SVC_ID" ]; then ', &
                'case "$SVC_ID" in *[!A-Za-z0-9._-]*|*..*) ', &
                'echo "Error: invalid service ID in response" >&2; exit 1;; esac; ', &
                'printf "\033[32m%s\033[0m\n" "$SVC_ID created"; ', &
                'ENV_CONTENT=""; ', &
                'ENV_LINES="$UN_ENVS"; ', &
                'if [ -n "$ENV_LINES" ]; then ENV_CONTENT="$ENV_LINES"; fi; ', &
                'ENV_FILE="$UN_ENV_FILE"; ', &
                'if [ -n "$ENV_FILE" ] && [ -f "$ENV_FILE" ]; then ', &
                'while IFS= read -r line || [ -n "$line" ]; do ', &
                'case "$line" in "#"*|"") continue ;; esac; ', &
                'if [ -n "$ENV_CONTENT" ]; then ENV_CONTENT="$ENV_CONTENT', char(10), '"; fi; ', &
                'ENV_CONTENT="$ENV_CONTENT$line"; ', &
                'done < "$ENV_FILE"; fi; ', &
                'if [ -n "$ENV_CONTENT" ]; then ', &
                'TS2=$(date +%s); ', &
                'SIG2=$(printf %s "$TS2:PUT:/services/$SVC_ID/env:$ENV_CONTENT" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$ENV_CONTENT" | UNSB_TS="$TS2" UNSB_SIG="$SIG2" ', &
                'sh -c "$UNSB_CURL" _ -X PUT "$UN_API/services/$SVC_ID/env" ', &
                '-H "Content-Type: text/plain" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Vault configured"; fi; ', &
                'else echo "$RESP" | jq .; fi'
            call run_cli(full_cmd)
        else
            write(0, '(A)') 'Error: Use --list, --info, --logs, --tail, --freeze, --unfreeze, --destroy, ' // &
                '--lock, --unlock, --redeploy, --resize, --execute, --snapshot, ' // &
                '--add-domain, --remove-domain, --set-domains, ' // &
                '--show-freeze-page, --no-show-freeze-page, --auto-unfreeze, --no-auto-unfreeze, ' // &
                '--set-unfreeze-on-demand, --dump-bootstrap, --fork, ' // &
                '--cron, --cron-set, --cron-sync, --cron-clear, --name, or env'
            stop 1
        end if
    end subroutine handle_service

    subroutine handle_snapshot()
        character(len=8192) :: full_cmd
        character(len=256) :: arg, operation, clone_type, name, ports, shell
        character(len=1024) :: snapshot_id   ! wide enough to catch > 256-char IDs
        character(len=1024) :: public_key, secret_key, domains
        integer :: i, stat
        logical :: list_mode

        snapshot_id = ''
        domains = ''
        operation = ''
        clone_type = ''
        name = ''
        ports = ''
        shell = ''
        list_mode = .false.

        ! Parse arguments
        do i = 2, arg_count()
            call get_arg(i, arg)
            if (trim(arg) == '-l' .or. trim(arg) == '--list') then
                list_mode = .true.
            else if (trim(arg) == '--info') then
                operation = 'info'
                if (i < arg_count()) then
                    call get_arg(i + 1, snapshot_id)
                end if
            else if (trim(arg) == '--delete') then
                operation = 'delete'
                if (i < arg_count()) then
                    call get_arg(i + 1, snapshot_id)
                end if
            else if (trim(arg) == '--lock') then
                operation = 'lock'
                if (i < arg_count()) then
                    call get_arg(i + 1, snapshot_id)
                end if
            else if (trim(arg) == '--unlock') then
                operation = 'unlock'
                if (i < arg_count()) then
                    call get_arg(i + 1, snapshot_id)
                end if
            else if (trim(arg) == '--restore') then
                operation = 'restore'
                if (i < arg_count()) then
                    call get_arg(i + 1, snapshot_id)
                end if
            else if (trim(arg) == '--clone') then
                operation = 'clone'
                if (i < arg_count()) then
                    call get_arg(i + 1, snapshot_id)
                end if
            else if (trim(arg) == '--type') then
                if (i < arg_count()) then
                    call get_arg(i + 1, clone_type)
                end if
            else if (trim(arg) == '--name') then
                if (i < arg_count()) then
                    call get_arg(i + 1, name)
                end if
            else if (trim(arg) == '--ports') then
                if (i < arg_count()) then
                    call get_arg(i + 1, ports)
                end if
            else if (trim(arg) == '--domains') then
                if (i < arg_count()) then
                    call get_arg(i + 1, domains)
                end if
            else if (trim(arg) == '--shell') then
                if (i < arg_count()) then
                    call get_arg(i + 1, shell)
                end if
            end if
        end do

        ! Get credentials
        call get_credentials(public_key, secret_key, stat, account_index)
        if (stat /= 0) then
            write(0, '(A)') 'Error: No credentials found'
            stop 1
        end if

        ! Every user-supplied value reaches our scripts via the environment
        if (len_trim(snapshot_id) > 0) call validate_path_id(snapshot_id, 'snapshot')
        call set_env('UN_ID', trim(snapshot_id))
        call set_env('UN_TYPE', trim(clone_type))
        call set_env('UN_NAME', trim(name))
        call set_env('UN_PORTS', trim(ports))
        call set_env('UN_SHELL', trim(shell))
        call set_env('UN_DOMAINS', trim(domains))

        if (list_mode) then
            ! List snapshots
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/snapshots:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/snapshots" ', &
                ') || exit 1; printf "%s\n" "$R" | jq .'
            call run_cli(full_cmd)
        else if (trim(operation) == 'info' .and. len_trim(snapshot_id) > 0) then
            ! Get snapshot info
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/snapshots/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/snapshots/$UN_ID" ', &
                ') || exit 1; printf "%s\n" "$R" | jq .'
            call run_cli(full_cmd)
        else if (trim(operation) == 'delete' .and. len_trim(snapshot_id) > 0) then
            ! Delete snapshot (with sudo)
            write(full_cmd, '(40A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:DELETE:/snapshots/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'HF=$(mktemp) || exit 1; ' // &
                    'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | ' // &
                    'curl -s --connect-timeout 30 --max-time 120 -K - ' // &
                        '-D "$HF" -w "\n%{http_code}" -X DELETE "$UN_API/snapshots/$UN_ID"); ', &
                'HTTP_CODE=$(echo "$RESP" | tail -1); ', &
                'BODY=$(echo "$RESP" | head -n -1); ', &
                'printf %s "$BODY" | sh -c "$UNSB_PAYERR" _ "$HTTP_CODE" "$HF"; PE=$?; ', &
                'rm -f "$HF"; [ "$PE" -eq 0 ] || exit 1; ', &
                'if [ "$HTTP_CODE" = "428" ]; then ', &
                'OTP=$(echo "$BODY" | jq -r ".otp // empty"); ', &
                'if [ -n "$OTP" ]; then ', &
                'TS2=$(date +%s); ', &
                'SIG2=$(printf %s "$TS2:DELETE:/snapshots/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" UNSB_OTP="$OTP" ', &
                'sh -c "$UNSB_CURL" _ -X DELETE "$UN_API/snapshots/$UN_ID") || exit 1; ', &
                'printf "%s\n" "$R" | jq .; ', &
                'printf "\033[32m%s\033[0m\n" "Snapshot deleted"; fi; ', &
                'elif [ "$HTTP_CODE" -ge 200 ] && [ "$HTTP_CODE" -lt 300 ]; then echo "$BODY" | jq .; ', &
                'else echo "Error: HTTP $HTTP_CODE" >&2; echo "$BODY" >&2; exit 1; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'lock' .and. len_trim(snapshot_id) > 0) then
            ! Lock snapshot
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/snapshots/$UN_ID/lock:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/snapshots/$UN_ID/lock" ', &
                ') || exit 1; printf "%s\n" "$R" | jq . && ', &
                'printf "\033[32m%s\033[0m\n" "Snapshot locked"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'unlock' .and. len_trim(snapshot_id) > 0) then
            ! Unlock snapshot (with sudo)
            write(full_cmd, '(50A)') &
                'TS=$(date +%s); ', &
                'BODY="{}"; ', &
                'SIG=$(printf %s "$TS:POST:/snapshots/$UN_ID/unlock:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'HF=$(mktemp) || exit 1; ' // &
                    'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | ' // &
                    'curl -s --connect-timeout 30 --max-time 120 -K - ' // &
                        '-D "$HF" -w "\n%{http_code}" -X POST "$UN_API/snapshots/$UN_ID/unlock" ', &
                '-H "Content-Type: application/json" ', &
                '-d {}); ', &
                'HTTP_CODE=$(echo "$RESP" | tail -1); ', &
                'BODY_RESP=$(echo "$RESP" | head -n -1); ', &
                'printf %s "$BODY_RESP" | sh -c "$UNSB_PAYERR" _ "$HTTP_CODE" "$HF"; PE=$?; ', &
                'rm -f "$HF"; [ "$PE" -eq 0 ] || exit 1; ', &
                'if [ "$HTTP_CODE" = "428" ]; then ', &
                'OTP=$(echo "$BODY_RESP" | jq -r ".otp // empty"); ', &
                'if [ -n "$OTP" ]; then ', &
                'TS2=$(date +%s); ', &
                'SIG2=$(printf %s "$TS2:POST:/snapshots/$UN_ID/unlock:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" UNSB_OTP="$OTP" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/snapshots/$UN_ID/unlock" ', &
                '-H "Content-Type: application/json" ', &
                '-d {}) || exit 1; printf "%s\n" "$R" | jq .; ', &
                'printf "\033[32m%s\033[0m\n" "Snapshot unlocked"; fi; ', &
                'elif [ "$HTTP_CODE" -ge 200 ] && [ "$HTTP_CODE" -lt 300 ]; then echo "$BODY_RESP" | jq .; ', &
                'else echo "Error: HTTP $HTTP_CODE" >&2; echo "$BODY_RESP" >&2; exit 1; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'restore' .and. len_trim(snapshot_id) > 0) then
            ! Restore snapshot
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'BODY="{}"; ', &
                'SIG=$(printf %s "$TS:POST:/snapshots/$UN_ID/restore:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/snapshots/$UN_ID/restore" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq . && ', &
                'printf "\033[32m%s\033[0m\n" "Snapshot restored"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'clone' .and. len_trim(snapshot_id) > 0) then
            ! Clone snapshot
            if (len_trim(clone_type) == 0) then
                write(0, '(A)') 'Error: --type required for --clone (session or service)'
                stop 1
            end if
            ! jq builds our body; optional fields are left out when empty
            write(full_cmd, '(30A)') &
                'TS=$(date +%s); ', &
                'BODY=$(jq -cn --arg t "$UN_TYPE" --arg n "$UN_NAME" --arg p "$UN_PORTS" --arg d "$UN_DOMAINS" ', &
                '--arg sh "$UN_SHELL" ''{type: $t} + (if $n != "" then {name: $n} else {} end) + ', &
                '(if $p != "" then {ports: ($p | split(",") | map(ltrimstr(" ") | rtrimstr(" ")) | ', &
                'map(select(. != "")) | if length == 0 then error("invalid ports") else . end | ', &
                'map(if test("^[0-9]+$") then tonumber else error("invalid port: " + .) end | ', &
                'if . >= 1 and . <= 65535 then . else error("port out of range") end))} else {} end) + ', &
                '(if $d != "" then {custom_domains: ($d | split(",") | map(ltrimstr(" ") | rtrimstr(" ")) ', &
                '| map(select(. != "")))} else {} end) + ', &
                '(if $sh != "" then {shell: $sh} else {} end)'') || exit 1; ', &
                'SIG=$(printf %s "$TS:POST:/snapshots/$UN_ID/clone:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/snapshots/$UN_ID/clone" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq . && ', &
                'printf "\033[32m%s\033[0m\n" "Snapshot cloned"'
            call run_cli(full_cmd)
        else
            write(0, '(A)') 'Error: Use --list, --info, --delete, --lock, --unlock, --restore, or --clone'
            stop 1
        end if
    end subroutine handle_snapshot

    subroutine handle_image()
        character(len=8192) :: full_cmd
        character(len=256) :: arg, operation, source_type, name, ports, visibility_mode
        character(len=1024) :: image_id   ! wide enough to catch > 256-char IDs
        character(len=1024) :: domains
        character(len=2048) :: description
        character(len=256) :: image_filter, access_key
        character(len=1024) :: public_key, secret_key
        integer :: i, stat
        logical :: list_mode

        image_id = ''
        description = ''
        operation = ''
        source_type = ''
        name = ''
        ports = ''
        domains = ''
        visibility_mode = ''
        image_filter = ''
        access_key = ''
        list_mode = .false.

        ! Get credentials
        call get_credentials(public_key, secret_key, stat, account_index)
        if (stat /= 0) then
            write(0, '(A)') 'Error: No credentials found'
            stop 1
        end if

        ! Parse image arguments
        do i = 2, arg_count()
            call get_arg(i, arg)
            if (trim(arg) == '-l' .or. trim(arg) == '--list') then
                list_mode = .true.
                operation = 'list'
            else if (trim(arg) == '--info') then
                operation = 'info'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--delete') then
                operation = 'delete'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--lock') then
                operation = 'lock'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--unlock') then
                operation = 'unlock'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--publish') then
                operation = 'publish'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--source-type') then
                if (i < arg_count()) then
                    call get_arg(i+1, source_type)
                end if
            else if (trim(arg) == '--description') then
                if (i < arg_count()) then
                    call get_arg(i+1, description)
                end if
            else if (trim(arg) == '--visibility') then
                operation = 'visibility'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
                if (i+1 < arg_count()) then
                    call get_arg(i+2, visibility_mode)
                end if
            else if (trim(arg) == '--spawn') then
                operation = 'spawn'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--clone') then
                operation = 'clone'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--owned' .or. trim(arg) == '--shared' .or. trim(arg) == '--public') then
                operation = 'filter'
                image_filter = arg(3:)
            else if (trim(arg) == '--grant' .or. trim(arg) == '--revoke' .or. trim(arg) == '--transfer') then
                operation = arg(3:)
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
                if (i+1 < arg_count()) then
                    call get_arg(i+2, access_key)
                end if
            else if (trim(arg) == '--trusted') then
                operation = 'trusted'
                if (i < arg_count()) then
                    call get_arg(i+1, image_id)
                end if
            else if (trim(arg) == '--name') then
                if (i < arg_count()) then
                    call get_arg(i+1, name)
                end if
            else if (trim(arg) == '--ports') then
                if (i < arg_count()) then
                    call get_arg(i+1, ports)
                end if
            else if (trim(arg) == '--domains') then
                if (i < arg_count()) then
                    call get_arg(i+1, domains)
                end if
            end if
        end do

        ! Every user-supplied value reaches our scripts via the environment
        if (len_trim(image_id) > 0) call validate_path_id(image_id, 'image')
        call set_env('UN_ID', trim(image_id))
        call set_env('UN_DESC', trim(description))
        call set_env('UN_SRC_TYPE', trim(source_type))
        call set_env('UN_NAME', trim(name))
        call set_env('UN_PORTS', trim(ports))
        call set_env('UN_DOMAINS', trim(domains))
        call set_env('UN_VIS', trim(visibility_mode))
        call set_env('UN_IMG_FILTER', trim(image_filter))
        call set_env('UN_IMG_ACT', trim(operation))
        call set_env('UN_IMG_KEY', trim(access_key))

        if (trim(operation) == 'list') then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/images:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/images" ', &
                ') || exit 1; printf "%s\n" "$R" | jq .'
            call run_cli(full_cmd)
        else if (trim(operation) == 'info' .and. len_trim(image_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/images/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/images/$UN_ID" ', &
                ') || exit 1; printf "%s\n" "$R" | jq .'
            call run_cli(full_cmd)
        else if (trim(operation) == 'delete' .and. len_trim(image_id) > 0) then
            write(full_cmd, '(50A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:DELETE:/images/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'HF=$(mktemp) || exit 1; ' // &
                    'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | ' // &
                    'curl -s --connect-timeout 30 --max-time 120 -K - ' // &
                        '-D "$HF" -w "\n%{http_code}" -X DELETE "$UN_API/images/$UN_ID"); ', &
                'HTTP_CODE=$(echo "$RESP" | tail -n1); ', &
                'BODY=$(echo "$RESP" | sed ''$d''); ', &
                'printf %s "$BODY" | sh -c "$UNSB_PAYERR" _ "$HTTP_CODE" "$HF"; PE=$?; ', &
                'rm -f "$HF"; [ "$PE" -eq 0 ] || exit 1; ', &
                'if [ "$HTTP_CODE" = "428" ]; then ', &
                'CHALLENGE_ID=$(echo "$BODY" | jq -r ".challenge_id // empty"); ', &
                'printf "\033[33m%s\033[0m\n" "Confirmation required. Check your email for a one-time code." >&2; ', &
                'if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; ' // &
                    're-run interactively" >&2; exit 1; fi; ' // &
                    'echo -n "Enter OTP: " >&2; read OTP; ', &
                'if [ -z "$OTP" ]; then printf "\033[31m%s\033[0m\n" "Error: Operation cancelled" >&2; exit 1; fi; ', &
                'TS2=$(date +%s); ', &
                'SIG2=$(printf %s "$TS2:DELETE:/images/$UN_ID:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" UNSB_OTP="$OTP" UNSB_CH="$CHALLENGE_ID" ', &
                'sh -c "$UNSB_CURL" _ -X DELETE "$UN_API/images/$UN_ID") || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Image deleted: $UN_ID"; ', &
                'elif [ "$HTTP_CODE" = "200" ] || [ "$HTTP_CODE" = "204" ]; then ', &
                'printf "\033[32m%s\033[0m\n" "Image deleted: $UN_ID"; ', &
                'else printf "\033[31m%s\033[0m\n" "Error: HTTP $HTTP_CODE" >&2; echo "$BODY" >&2; exit 1; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'lock' .and. len_trim(image_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/images/$UN_ID/lock:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/images/$UN_ID/lock" ', &
                ') || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Image locked: $UN_ID"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'unlock' .and. len_trim(image_id) > 0) then
            write(full_cmd, '(50A)') &
                'TS=$(date +%s); BODY="{}"; ', &
                'SIG=$(printf %s "$TS:POST:/images/$UN_ID/unlock:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'HF=$(mktemp) || exit 1; ' // &
                    'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | ' // &
                    'curl -s --connect-timeout 30 --max-time 120 -K - ' // &
                        '-D "$HF" -w "\n%{http_code}" -X POST "$UN_API/images/$UN_ID/unlock" ', &
                '-H "Content-Type: application/json" -d {}); ', &
                'HTTP_CODE=$(echo "$RESP" | tail -n1); ', &
                'RESPBODY=$(echo "$RESP" | sed ''$d''); ', &
                'printf %s "$RESPBODY" | sh -c "$UNSB_PAYERR" _ "$HTTP_CODE" "$HF"; PE=$?; ', &
                'rm -f "$HF"; [ "$PE" -eq 0 ] || exit 1; ', &
                'if [ "$HTTP_CODE" = "428" ]; then ', &
                'CHALLENGE_ID=$(echo "$RESPBODY" | jq -r ".challenge_id // empty"); ', &
                'printf "\033[33m%s\033[0m\n" "Confirmation required. Check your email for a one-time code." >&2; ', &
                'if [ ! -t 0 ]; then echo "Error: sudo OTP required but stdin is not a terminal; ' // &
                    're-run interactively" >&2; exit 1; fi; ' // &
                    'echo -n "Enter OTP: " >&2; read OTP; ', &
                'if [ -z "$OTP" ]; then printf "\033[31m%s\033[0m\n" "Error: Operation cancelled" >&2; exit 1; fi; ', &
                'TS2=$(date +%s); ', &
                'SIG2=$(printf %s "$TS2:POST:/images/$UN_ID/unlock:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS2" UNSB_SIG="$SIG2" UNSB_OTP="$OTP" UNSB_CH="$CHALLENGE_ID" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/images/$UN_ID/unlock" ', &
                '-H "Content-Type: application/json" -d {}) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Image unlocked: $UN_ID"; ', &
                'elif [ "$HTTP_CODE" = "200" ] || [ "$HTTP_CODE" = "204" ]; then ', &
                'printf "\033[32m%s\033[0m\n" "Image unlocked: $UN_ID"; ', &
                'else printf "\033[31m%s\033[0m\n" "Error: HTTP $HTTP_CODE" >&2; echo "$RESPBODY" >&2; exit 1; fi'
            call run_cli(full_cmd)
        else if (trim(operation) == 'publish' .and. len_trim(image_id) > 0) then
            if (len_trim(source_type) == 0) then
                write(0, '(A)') 'Error: --source-type required (service or snapshot)'
                stop 1
            end if
            write(full_cmd, '(25A)') &
                'BODY=$(jq -cn --arg t "$UN_SRC_TYPE" --arg i "$UN_ID" --arg n "$UN_NAME" ', &
                '''{source_type: $t, source_id: $i} + (if $n != "" then {name: $n} else {} end) + ', &
                '(env.UN_DESC as $d | if $d != "" then {description: $d} else {} end)'') ', &
                '|| exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/images:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X POST "$UN_API/images" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq .; ', &
                'printf "\033[32m%s\033[0m\n" "Image published"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'visibility' .and. len_trim(image_id) > 0 .and. len_trim(visibility_mode) > 0) then
            write(full_cmd, '(25A)') &
                'BODY=$(jq -cn --arg v "$UN_VIS" ''{visibility: $v}'') || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/images/$UN_ID/visibility:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/images/$UN_ID/visibility" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Image visibility set to $UN_VIS"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'spawn' .and. len_trim(image_id) > 0) then
            write(full_cmd, '(25A)') &
                'BODY=$(jq -cn --arg n "$UN_NAME" --arg p "$UN_PORTS" --arg d "$UN_DOMAINS" ', &
                '''(if $n != "" then {name: $n} else {} end) + ', &
                '(if $p != "" then {ports: ($p | split(",") | map(ltrimstr(" ") | rtrimstr(" ")) | ', &
                'map(select(. != "")) | if length == 0 then error("invalid ports") else . end | ', &
                'map(if test("^[0-9]+$") then tonumber else error("invalid port: " + .) end | ', &
                'if . >= 1 and . <= 65535 then . else error("port out of range") end))} else {} end) + ', &
                '(if $d != "" then {custom_domains: ($d | split(",") | map(ltrimstr(" ") | rtrimstr(" ")) ', &
                '| map(select(. != "")))} else {} end)'') ', &
                '|| exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/images/$UN_ID/spawn:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/images/$UN_ID/spawn" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq .; ', &
                'printf "\033[32m%s\033[0m\n" "Service spawned from image"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'clone' .and. len_trim(image_id) > 0) then
            write(full_cmd, '(25A)') &
                'BODY=$(jq -cn --arg n "$UN_NAME" ''if $n != "" then {name: $n} else {} end'') ', &
                '|| exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/images/$UN_ID/clone:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/images/$UN_ID/clone" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; printf "%s\n" "$R" | jq .; ', &
                'printf "\033[32m%s\033[0m\n" "Image cloned"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'filter') then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/images/$UN_IMG_FILTER:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X GET "$UN_API/images/$UN_IMG_FILTER" ', &
                ') || exit 1; printf "%s\n" "$R" | jq .'
            call run_cli(full_cmd)
        else if ((trim(operation) == 'grant' .or. trim(operation) == 'revoke') .and. &
                 len_trim(image_id) > 0 .and. len_trim(access_key) > 0) then
            write(full_cmd, '(25A)') &
                'BODY=$(jq -cn ''{api_key: env.UN_IMG_KEY}'') || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/images/$UN_ID/$UN_IMG_ACT:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/images/$UN_ID/$UN_IMG_ACT" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Image $UN_IMG_ACT ok: $UN_ID"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'trusted' .and. len_trim(image_id) > 0) then
            write(full_cmd, '(20A)') &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/images/$UN_ID/trusted:" | sh -c "$UNSB_HMAC"); ', &
                'R=$(UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X GET "$UN_API/images/$UN_ID/trusted" ', &
                ') || exit 1; printf "%s\n" "$R" | jq ".trusted_keys // .trusted // []"'
            call run_cli(full_cmd)
        else if (trim(operation) == 'transfer' .and. len_trim(image_id) > 0 .and. len_trim(access_key) > 0) then
            write(full_cmd, '(25A)') &
                'BODY=$(jq -cn ''{to_api_key: env.UN_IMG_KEY}'') || exit 1; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:POST:/images/$UN_ID/transfer:$BODY" | sh -c "$UNSB_HMAC"); ', &
                'R=$(printf %s "$BODY" | UNSB_TS="$TS" UNSB_SIG="$SIG" ', &
                'sh -c "$UNSB_CURL" _ -X POST "$UN_API/images/$UN_ID/transfer" ', &
                '-H "Content-Type: application/json" ', &
                '--data-binary @-) || exit 1; ', &
                'printf "\033[32m%s\033[0m\n" "Image transferred: $UN_ID"'
            call run_cli(full_cmd)
        else
            write(0, '(A)') 'Error: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, or --clone ID'
            write(0, '(A)') '       --owned, --shared, --public, --grant ID KEY, --revoke ID KEY, --trusted ID, --transfer ID KEY'
            stop 1
        end if
    end subroutine handle_image

    subroutine handle_key()
        character(len=256) :: arg, otp_code
        character(len=1024) :: public_key, secret_key, source_csv
        integer :: i, stat
        logical :: buy_credit_mode, rotate_mode
        character(len=:), allocatable :: script
        character(len=1), parameter :: nl = achar(10)

        buy_credit_mode = .false.
        rotate_mode = .false.
        otp_code = ''

        ! Check for --buy-credit, --rotate, --otp CODE
        do i = 2, arg_count()
            call get_arg(i, arg)
            if (trim(arg) == '--buy-credit') then
                buy_credit_mode = .true.
            else if (trim(arg) == '--rotate') then
                rotate_mode = .true.
            else if (trim(arg) == '--otp' .and. i < arg_count()) then
                call get_arg(i + 1, otp_code)
            end if
        end do

        ! Get API key
        call get_credentials(public_key, secret_key, stat, account_index, source_csv)
        if (stat /= 0) then
            write(0, '(A)') 'Error: No credentials found'
            stop 1
        end if

        if (rotate_mode) then
            call handle_key_rotate(public_key, secret_key, source_csv, otp_code)
            return
        end if

        ! Key validation: signed POST "$UN_API/keys/validate", empty body (get_credentials
        ! already exported UNSB_SK/UNSB_HMAC for the shell). Display per CLI_SPEC.md
        ! "`un key` output": the API returns no public key, so we print ours.
        ! --buy-credit: open our portal's buy credit page (ticket #155)
        if (buy_credit_mode) then
            script = 'PK="$UN_PK"' // nl // &
                'PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while [ "${PB%/}" != "$PB" ]; do PB=${PB%/}; done' // nl // &
                'echo "Opening buy credit page in browser..."; echo "If browser doesn''t open, visit: $PB/buy-credit?key=$PK"' // nl // &
                '(xdg-open "$PB/buy-credit?key=$PK" || open "$PB/buy-credit?key=$PK") >/dev/null 2>&1 || true' // nl
            call execute_command_line(script, wait=.true., exitstat=stat)
            return
        end if

        script = 'PK="$UN_PK"' // nl // &
            'PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while [ "${PB%/}" != "$PB" ]; do PB=${PB%/}; done' // nl // &
            'TS=$(date +%s); SIG=$(printf %s "$TS:POST:/keys/validate:" | sh -c "$UNSB_HMAC")' // nl // &
            'HF=$(mktemp) || exit 1; trap ''rm -f "$HF"'' EXIT' // nl // &
            'raw=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_HDR" | curl -s --connect-timeout 30 --max-time 120 -K - ' // &
                '-D "$HF" -w ''\n%{http_code}'' -X POST "$UN_API/keys/validate") || { echo ''Error: request to /keys' // &
            '/validate failed'' >&2; exit 1; }' // nl // &
            'code=$(printf ''%s\n'' "$raw" | tail -n 1); resp=$(printf ''%s\n'' "$raw" | sed ''$d'')' // nl // &
            'printf %s "$resp" | sh -c "$UNSB_PAYERR" _ "$code" "$HF" || exit 4' // nl // &
            'case "$code" in 200) st=$(printf ''%s'' "$resp" | jq -r ''.status // (if .valid then "acti' // &
            've" else "invalid" end)''); reason="status $st";; 401) reason=$(printf ''%s'' "$resp" | jq' // &
            ' -r ''.error // "unauthorized"''); case "$reason" in :expired|expired) st=expired;; :suspe' // &
            'nded|suspended) st=suspended;; *) st=invalid;; esac;; *) echo "Error: HTTP $code" >&2; exi' // &
            't 4;; esac' // nl // &
            'case "$st" in active) ;; expired) printf ''\033[31mExpired\033[0m\nPublic Key: %s\n\033[33' // &
            'mTo buy credit: Visit %s/buy-credit?key=%s\033[0m\n'' "$PK" "$PB" "$PK"; exit 3;; suspended) p' // &
            'rintf ''\033[31mSuspended\033[0m\nPublic Key: %s\n'' "$PK"; exit 3;; *) printf ''\033[31mI' // &
            'nvalid\033[0m\nPublic Key: %s\nReason: %s\n'' "$PK" "$reason"; exit 3;; esac' // nl // &
            'billing=$(printf ''%s'' "$resp" | jq -r ''if (.billing|type)=="string" and .billing!="" th' // &
            'en .billing elif (.tier|type)=="number" then (if .tier==-1 then "free" elif .tier==0 then "' // &
            'demo" else "credit" end) else "N/A" end'')' // nl // &
            'conc=$(printf ''%s'' "$resp" | jq -r ''.concurrency // "N/A"''); credit=$(printf ''%s'' "$r' // &
            'esp" | jq -r ''.credit_balance_usd // empty'')' // nl // &
            'status=$(printf ''%s'' "$resp" |' // &
            ' jq -r ''.status // "N/A"''); vt=$(printf ''%s'' "$resp" | jq -r ''.valid_through // empty' // &
            ' | floor''); exp=N/A; rem=N/A' // nl // &
            'if [ -n "$vt" ]; then s=$((vt / 1000)); exp=$(date -u -d "@$s" +%Y-%m-%dT%H:%M:%SZ 2>/dev/' // &
            'null || date -u -r "$s" +%Y-%m-%dT%H:%M:%SZ); l=$((s - $(date +%s))); if [ "$l" -le 0 ]; t' // &
            'hen rem=expired; else rem="$((l / 86400))d $((l % 86400 / 3600))h $((l % 3600 / 60))m"; fi' // &
            '; fi' // nl // &
            'printf ''\033[32mValid\033[0m\nPublic Key: %s\nBilling: %s\nConcurrency: %s\n'' "$PK" "$b' // &
            'illing" "$conc"' // nl // &
            'if [ "$billing" = credit ] && [ -n "$credit" ]; then printf ''Credit: $%s\n'' "$credit"; fi' // nl // &
            'printf ''Status: %s\nExpires: %s\nTime Remaining: %s\n'' "$status" "$exp" "$rem"' // nl
        call execute_command_line(script, wait=.true., exitstat=stat)
        if (stat /= 0) call exit(stat)
    end subroutine handle_key

    !--------------------------------------------------------------------------
    ! Subroutine: handle_key_rotate
    ! Description: un key --rotate [--otp CODE] -- rotate this key's secret
    !   (sudo OTP), then update the accounts.csv the keys came from. Flow per
    !   CLI_SPEC.md. Secrets reach the helper shell through the environment
    !   only; the script text holds none (HMAC computed with bash builtins).
    !--------------------------------------------------------------------------
    subroutine handle_key_rotate(public_key, secret_key, source_csv, otp_code)
        character(len=*), intent(in) :: public_key, secret_key, source_csv, otp_code
        character(len=:), allocatable :: script
        character(len=1), parameter :: nl = achar(10)
        integer :: stat

        script = &
            'A=${UNSANDBOX_API_URL:-https://api.unsandbox.com}; while [ "${A%/}" != "$A" ]; do A=${A%' // &
            '/}; done' // nl // &
            '[ -n "${HOME:-}" ] || { echo "Error: HOME is not set; cannot locate ~/.unsandbox" >&2; exit 1; }' // nl // &
            'P=/keys/self/rotate-secret; D="$HOME/.unsandbox"' // nl // &
            'if command -v sha256sum >/dev/null 2>&1; then S=sha256sum; else S="shasum -a 256"; fi' // nl // &
            'CF="$D/rotate-$(printf %s "$UN_PK" | $S | cut -c1-16).challenge"' // nl // &
            'RB=$(mktemp) || exit 1; RH=$(mktemp) || { rm -f "$RB"; exit 1; }' // nl // &
            'trap ''rm -f "$RB" "$RH"'' EXIT' // nl // &
            'hmac() { local k=$1 i c ip= op= ih= x' // nl // &
            '  for ((i=0;i<64;i++)); do if ((i<${#k})); then printf -v c %d "''${k:i:1}"; else c=0; f' // &
            'i' // nl // &
            '    printf -v ip ''%s\\x%02x'' "$ip" $((c^54)); printf -v op ''%s\\x%02x'' "$op" $((c^92' // &
            ')); done' // nl // &
            '  ih=$( { printf "$ip"; printf %s "$2"; } | $S | cut -c1-64)' // nl // &
            '  for ((i=0;i<64;i+=2)); do x="$x\\x${ih:i:2}"; done' // nl // &
            '  { printf "$op"; printf "$x"; } | $S | cut -c1-64; }' // nl // &
            'post() { local ts sig; ts=$(date +%s); sig=$(hmac "$UN_SK" "$ts:POST:$P:{}")' // nl // &
            '  { printf ''url = "%s"\nrequest = "POST"\n'' "$A$P"' // nl // &
            '    printf ''header = "Content-Type: application/json"\n''' // nl // &
            ! Auth + sudo headers via UNSB_HDR: CR/LF stripped, backslash and quote escaped
            '    UNSB_TS="$ts" UNSB_SIG="$sig" UNSB_OTP="$1" UNSB_CH="$2" sh -c "$UNSB_HDR"' // nl // &
            '    printf ''data = "{}"\n''; } | curl -s ' // &
            '--connect-timeout 30 --max-time 120 -K - -o "$RB" -D "$RH" -w ''%{http_code}''; }' // nl // &
            'if [ -n "${UN_OTP:-}" ]; then' // nl // &
            '  [ ! -L "$CF" ] && CH=$(cat "$CF" 2>/dev/null) || { echo "Error: no rotation in progres' // &
            's; run: un key --rotate" >&2; exit 2; }' // nl // &
            '  CODE=$(post "$UN_OTP" "$CH")' // nl // &
            ! Drop the challenge only once spent (2xx) or gone (404/410); keep it on
            ! 400/401/403/429/5xx/000 so a mistyped code or rate limit can be retried.
            '  case "$CODE" in 2??|404|410) rm -f "$CF";; esac' // nl // &
            'else' // nl // &
            '  CODE=$(post)' // nl // &
            '  if [ "$CODE" = 428 ]; then CH=$(jq -r ''.challenge_id // empty'' "$RB")' // nl // &
            '    if [ -t 0 ]; then echo "One-time code emailed to the key owner." >&2; printf ''Code:' // &
            ' '' >&2; read -r OTP' // nl // &
            '      [ -n "$OTP" ] || { echo "Error: cancelled" >&2; exit 1; }; CODE=$(post "$OTP" "$CH' // &
            '")' // nl // &
            ! Save our challenge atomically: refuse a symlinked target, write a
            ! private 0600 temp file in our 0700 dir, then rename it into place.
            '    else mkdir -p "$D" && chmod 700 "$D" && [ ! -L "$CF" ] && CT=$(mktemp "$D/.challenge.' // &
            'XXXXXX") && chmod 600 "$CT" && printf %s "$CH" > "$CT" && mv -f "$CT" "$CF" || { rm -f "' // &
            '${CT:-}"; echo "Error: could not save rotation challenge" >&2; exit 1; }' // nl // &
            '      echo "One-time code emailed to the key owner. Finish with: un key --rotate --otp C' // &
            'ODE"; exit 0; fi; fi' // nl // &
            'fi' // nl // &
            'if [ "$CODE" != 200 ]; then' // nl // &
            '  sh -c "$UNSB_PAYERR" _ "$CODE" "$RH" < "$RB" || exit 4' // nl // &
            '  if [ "$CODE" = 403 ] && [ "$(jq -r ''.error // empty'' "$RB" 2>/dev/null)" = email_req' // &
            'uired ]; then' // nl // &
            '    echo "Error: this key has no email; add one or use POST /keys/recover" >&2; exit 3; ' // &
            'fi' // nl // &
            '  [ "$CODE" = 401 ] && { echo "Error: authentication failed" >&2; exit 3; }' // nl // &
            '  M=$(jq -r ''.message // .error // empty'' "$RB" 2>/dev/null); echo "Error: ${M:-HTTP $' // &
            'CODE}" >&2; exit 4; fi' // nl // &
            'NS=$(jq -r ''.secret // empty'' "$RB"); [ -n "$NS" ] || { echo "Error: API returned no s' // &
            'ecret" >&2; exit 4; }' // nl // &
            'if [ -n "${UN_CSV:-}" ] && [ -f "$UN_CSV" ] && T=$(mktemp "$(dirname "$UN_CSV")/.account' // &
            's.csv.XXXXXX"); then' // nl // &
            '  chmod 600 "$T"; NS="$NS" awk -F, -v OFS=, -v pk="$UN_PK" ''BEGIN{d=0} { t=$1; gsub(/^[' // &
            ' \t]+|[ \t\r]+$/,"",t)' // nl // &
            '    if (!d && $0 !~ /^[ \t]*(#|$)/ && NF>=2 && t==pk) { $2=ENVIRON["NS"]; d=1 } print } ' // &
            'END{exit d?0:1}'' "$UN_CSV" > "$T" \' // nl // &
            '    && mv -f "$T" "$UN_CSV" && { echo "Secret rotated. Updated $UN_CSV (public key $UN_P' // &
            'K)."; exit 0; }; rm -f "$T"; fi' // nl // &
            'echo "New secret (shown once, store it now): $NS"' // nl // &
            'echo "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."' // nl

        call set_env('UN_PK', trim(public_key))
        call set_env('UN_SK', trim(secret_key))
        call set_env('UN_CSV', trim(source_csv))
        call set_env('UN_OTP', trim(otp_code))
        call set_env('UN_ROTATE_SH', script)
        stat = 1
        call execute_command_line('bash -c "$UN_ROTATE_SH"', wait=.true., exitstat=stat)
        call set_env('UN_SK', '')
        if (stat /= 0) stop stat, quiet=.true.
    end subroutine handle_key_rotate

    !--------------------------------------------------------------------------
    ! Subroutine: handle_paas
    ! Description: un paas logs [options] -- fetch or stream platform logs from
    !   our portal (partner keys with log access). Flags are parsed here; every
    !   value reaches our POSIX sh script through the environment (UN_LSRC,
    !   UN_LLINES, UN_LSINCE, ...) and is referenced double-quoted, so the
    !   script text is static. Requests are signed with $UNSB_HMAC over
    !   "ts:GET:/logs/SOURCE[/stream]:" (path only, no query string).
    !   Cursor: $HOME/.unsandbox/paas_log_cursor (shared with every SDK) or
    !   --cursor-file, unix seconds + newline, written atomically 0600 (temp
    !   file in our dir + rename, symlinks refused) after a batch fetch and
    !   when a follow stream is stopped with Ctrl+C.
    !--------------------------------------------------------------------------
    subroutine handle_paas()
        character(len=4096) :: arg, val
        character(len=4096) :: src, lines, since, grep_pat, level, cursor
        character(len=1024) :: public_key, secret_key, opt_pk, opt_sk
        character(len=1) :: since_set, json_flag, follow_flag
        character(len=:), allocatable :: script
        character(len=1), parameter :: nl = achar(10)
        integer :: i, stat, acct

        if (arg_count() < 2) then
            write(0, '(A)') 'Usage: ./un paas <command> [options]'
            write(0, '(A)') ''
            write(0, '(A)') 'Commands:'
            write(0, '(A)') '  logs    Fetch or stream production logs'
            stop 1
        end if
        call get_arg(2, arg)
        if (trim(arg) /= 'logs') then
            write(0, '(A,A,A)') 'Error: Unknown paas command ''', trim(arg), ''''
            stop 1
        end if

        src = 'all'
        lines = '100'
        since = ''
        grep_pat = ''
        level = ''
        cursor = ''
        opt_pk = ''
        opt_sk = ''
        since_set = '0'
        json_flag = '0'
        follow_flag = '0'
        acct = account_index
        i = 3
        do while (i <= arg_count())
            call get_arg(i, arg)
            val = ''
            if (i + 1 <= arg_count()) call get_arg(i + 1, val)
            select case (trim(arg))
            case ('-h', '--help')
                call paas_logs_help()
                stop 0
            case ('--all')
                src = 'all'
            case ('--api')
                src = 'api'
            case ('--portal')
                src = 'portal'
            case ('--json')
                json_flag = '1'
            case ('-f', '--follow')
                follow_flag = '1'
            case ('--source', '--pool', '--lines', '-n', '--since', '--grep', '--level', '-l', &
                  '--cursor-file', '-p', '-k', '--account')
                if (i + 1 <= arg_count()) then
                    select case (trim(arg))
                    case ('--source')
                        src = val
                    case ('--pool')
                        src = 'pool/' // trim(val)
                    case ('--lines', '-n')
                        lines = val
                    case ('--since')
                        since = val
                        since_set = '1'
                    case ('--grep')
                        grep_pat = val
                    case ('--level', '-l')
                        level = val
                    case ('--cursor-file')
                        cursor = val
                    case ('-p')
                        opt_pk = val
                    case ('-k')
                        opt_sk = val
                    case ('--account')
                        call parse_account_index(val, acct)
                    end select
                    i = i + 1
                else if (trim(arg) == '--account') then
                    write(0, '(A)') 'Error: --account requires a non-negative integer'
                    stop 1
                end if
            case default
                ! --cursor-file=PATH (empty value keeps our default cursor);
                ! bare positional source (paas logs api); unknown flags ignored
                if (len_trim(arg) >= 10) then
                    if (arg(1:10) == '--account=') then
                        call parse_account_index(arg(11:), acct)
                    end if
                end if
                if (len_trim(arg) > 14) then
                    if (arg(1:14) == '--cursor-file=') cursor = arg(15:)
                end if
                if (len_trim(arg) > 0) then
                    if (arg(1:1) /= '-') src = arg
                end if
            end select
            i = i + 1
        end do

        ! -p and -k together win over every other credential source
        if (len_trim(opt_pk) > 0 .and. len_trim(opt_sk) > 0) then
            call set_env('UNSANDBOX_PUBLIC_KEY', trim(opt_pk))
            call set_env('UNSANDBOX_SECRET_KEY', trim(opt_sk))
            call get_credentials(public_key, secret_key, stat)
        else
            call get_credentials(public_key, secret_key, stat, acct)
        end if
        if (stat /= 0) then
            write(0, '(A)') 'Error: API credentials required.'
            write(0, '(A)') '  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or'
            write(0, '(A)') '  Use -p PUBLIC_KEY -k SECRET_KEY flags, or'
            write(0, '(A)') '  Create ~/.unsandbox/accounts.csv with: public_key,secret_key'
            stop 1
        end if

        call set_env('UN_LSRC', trim(src))
        call set_env('UN_LLINES', trim(lines))
        call set_env('UN_LSINCE', trim(since))
        call set_env('UN_LSINCE_SET', since_set)
        call set_env('UN_LGREP', trim(grep_pat))
        call set_env('UN_LLEVEL', trim(level))
        call set_env('UN_LJSON', json_flag)
        call set_env('UN_LFOLLOW', follow_flag)
        call set_env('UN_LCURSOR', trim(cursor))

        script = &
            'PB=${UNSANDBOX_PORTAL_URL:-https://unsandbox.com}; while [ "${PB%/}" != "$PB" ]; do PB=${PB%/}; done' // nl // &
            'S=${UN_LSRC:-all}; case "$S" in all|api|portal) ;; pool/*) N=${S#pool/}' // nl // &
            '  case "$N" in ''''|.|..|*[!A-Za-z0-9._-]*) echo "Error: Invalid log source: $S" >&2; exit 1;; esac;' // &
            ';' // nl // &
            '  *) echo "Error: Invalid log source: $S" >&2; exit 1;; esac' // nl // &
            'L=$(printf %s "${UN_LLINES:-100}" | sed -n ''s/^[[:space:]]*\(-\{0,1\}[0-9]\{1,9\}\).*/\1/p'')' // nl // &
            '[ -n "$L" ] || L=0; [ "$L" -lt 1 ] && L=1; [ "$L" -gt 10000 ] && L=10000' // nl // &
            'CF=$UN_LCURSOR; [ -z "$CF" ] && [ -n "$HOME" ] && CF=$HOME/.unsandbox/paas_log_cursor' // nl // &
            'CD=; [ -z "$CF" ] || CD=$(dirname -- "$CF")' // nl // &
            ! Only our default cursor gets its parent created; a custom --cursor-file
            ! parent must already exist
            'wcur() { [ -n "$CF" ] || return 0' // nl // &
            '  if [ -z "$UN_LCURSOR" ]; then mkdir -p -- "$CD" && chmod 700 -- "$CD" || return 0; fi' // nl // &
            '  [ ! -L "$CF" ] || return 0; T=$(mktemp "$CD/.paas_log_cursor.XXXXXX") || return 0' // nl // &
            '  chmod 600 -- "$T" && date +%s > "$T" && mv -f -- "$T" "$CF" || rm -f -- "$T"; } 2>/dev/null' // nl // &
            'C0=; [ -n "$CF" ] && [ ! -L "$CF" ] && [ -f "$CF" ] && C0=$(head -n 1 -- "$CF" 2>/dev/null)' // nl // &
            'if [ "$UN_LSINCE_SET" = 1 ]; then SN=$UN_LSINCE; else SN=5m' // nl // &
            '  case "$C0" in ''''|*[!0-9]*) ;; *) if [ "$C0" -gt 0 ] 2>/dev/null; then' // nl // &
            '    A=$(( $(date +%s) - C0 )); [ "$A" -lt 5 ] && A=5; SN="${A}s"; fi;; esac; fi' // nl // &
            'q() { [ -n "$2" ] || return 0; V=$(jq -rn --arg v "$2" ''$v|@uri'') || exit 1; Q="${Q:+$Q&}$1=$V"; }' // nl // &
            'sig() { printf %s "$1:GET:$2:" | sh -c "$UNSB_HMAC"; }' // nl // &
            'W=$(mktemp -d) || exit 1; trap ''rm -rf "$W"'' EXIT; HF="$W/h"; BF="$W/b"' // nl // &
            'cred() { sh -c "$UNSB_PAYERR" _ "$1" "$HF" < "$BF" && return 0' // nl // &
            '  [ "$1" = 429 ] || echo "  Visit $PB/buy-credit" >&2; exit 1; }' // nl // &
            'E() { jq -r ''.error // .message // empty'' "$BF" 2>/dev/null; }' // nl // &
            'F=''if type == "object" then (if .source != null then ((.source|tostring) as $s | $s + (" " * ([12 -' // &
            ' ($s|length), 0] | max)) + " ") else "" end) + ((.line // "")|tostring) elif type == "string" then .' // &
            ' else tostring end''' // nl // &
            'if [ "$UN_LFOLLOW" != 1 ]; then P="/logs/$S"; Q=' // nl // &
            '  q lines "$L"; q since "$SN"; q grep "$UN_LGREP"; q level "$UN_LLEVEL"' // nl // &
            '  TS=$(date +%s); SG=$(sig "$TS" "$P")' // nl // &
            '  C=$(UNSB_TS="$TS" UNSB_SIG="$SG" sh -c "$UNSB_HDR" | curl -s --connect-timeout 30 --max-time 120 -K - \' // nl // &
            '    -D "$HF" -o "$BF" -w ''%{http_code}'' \' // nl // &
            '    "$PB$P${Q:+?$Q}") || { echo "Error: Network error fetching logs (curl exit $?)" >&2; exit 1; }' // nl // &
            '  if [ "$C" != 200 ]; then case "$C" in 402|403|429) cred "$C";; esac; R=$(E)' // nl // &
            '    case "$C" in 401) echo "Error: HTTP 401 — authentication failed${R:+ ($R)}" >&2;;' // nl // &
            '      403) echo "Error: HTTP 403 — forbidden (log access not enabled for this key)" >&2;;' // nl // &
            '      *) echo "Error: HTTP $C${R:+ — $R}" >&2;; esac; exit 1; fi' // nl // &
            '  wcur; if [ "$UN_LJSON" = 1 ]; then cat "$BF"; echo; exit 0; fi' // nl // &
            '  jq -e ''.lines | type == "array"'' "$BF" >/dev/null 2>&1 || { echo "Error: Invalid response format' // &
            '" >&2; exit 1; }' // nl // &
            '  jq -r ".lines[] | $F" "$BF"; exit; fi' // nl // &
            'P="/logs/$S/stream"; DL=2; LR=0; LID=; CR=$(printf ''\r'')' // nl // &
            'echo "Streaming $S logs... (Ctrl+C to stop)" >&2' // nl // &
            'trap ''wcur; echo >&2; echo "Stream stopped." >&2; exit 0'' INT' // nl // &
            'while :; do Q=; q grep "$UN_LGREP"; q level "$UN_LLEVEL"' // nl // &
            '  if [ "$LR" -gt 0 ]; then G=$(( $(date +%s) - LR + 5 )); [ "$G" -lt 10 ] && G=10; q since "${G}s"; ' // &
            'fi' // nl // &
            '  q since_id "$LID"; set --; [ -z "$LID" ] || set -- -H "Last-Event-ID: $LID"' // nl // &
            '  : > "$HF"; : > "$BF"; rm -f "$W/t"; ST=$(date +%s); SG=$(sig "$ST" "$P")' // nl // &
            '  UNSB_TS="$ST" UNSB_SIG="$SG" sh -c "$UNSB_HDR" | curl -s -N --connect-timeout 30 -y 120 -Y 1 -K - \' // nl // &
            '    -D "$HF" -H "Accept: text/event-stream" "$@" \' // nl // &
            '    "$PB$P${Q:+?$Q}" 2>/dev/null | while IFS= read -r LN || [ -n "$LN" ]; do LN=${LN%"$CR"}' // nl // &
            '    case "$LN" in ''id:''*) V=${LN#id:}; printf %s "${V# }" > "$W/i";;' // nl // &
            '      ''data:''*) D=${LN#data:}; D=${D# }; [ "$D" = :keepalive ] && continue; date +%s > "$W/t"' // nl // &
            '        printf %s "$D" | jq -r "if type == \"object\" and has(\"line\") then $F elif type == \"objec' // &
            't\" then empty else error end" 2>/dev/null || printf ''%s\n'' "$D";;' // nl // &
            '      ''''|:*|''event:''*|''retry:''*) ;; *) printf ''%s\n'' "$LN" >> "$BF";; esac; done' // nl // &
            '  [ -s "$W/t" ] && LR=$(cat "$W/t"); [ -s "$W/i" ] && LID=$(cat "$W/i")' // nl // &
            '  C=$(tr -d ''\r'' < "$HF" | sed -n ''s/^HTTP\/[0-9.]* \([0-9][0-9]*\).*/\1/p'' | tail -n 1)' // nl // &
            '  case "${C:-000}" in 401|403) cred "$C"; echo "Error: HTTP $C (auth failed)" >&2; exit 1;;' // nl // &
            '    402) cred "$C"; exit 1;; 429) ;; 4??) R=$(E); echo "Error: HTTP $C${R:+ — $R}" >&2; exit 1;; esa' // &
            'c' // nl // &
            '  [ "$(( $(date +%s) - ST ))" -gt 30 ] && DL=2' // nl // &
            '  sleep "$DL"; DL=$(( DL * 2 )); [ "$DL" -gt 30 ] && DL=30' // nl // &
            'done' // nl
        call set_env('UN_PAAS_SH', script)
        call run_cli('sh -c "$UN_PAAS_SH"')
    end subroutine handle_paas

    subroutine paas_logs_help()
        write(0, '(A)') 'Usage: ./un paas logs [options]'
        write(0, '(A)') ''
        write(0, '(A)') 'Fetch or stream PaaS production logs.'
        write(0, '(A)') ''
        write(0, '(A)') 'Sources:'
        write(0, '(A)') '  --all              All sources (default)'
        write(0, '(A)') '  --api              API server logs'
        write(0, '(A)') '  --portal           Portal server logs'
        write(0, '(A)') '  --pool NODE        Pool node logs (e.g., cammy, ai)'
        write(0, '(A)') '  --source SOURCE    Source string (api, portal, pool/cammy, all)'
        write(0, '(A)') ''
        write(0, '(A)') 'Options:'
        write(0, '(A)') '  --lines N, -n N    Number of lines (default: 100, max: 10000)'
        write(0, '(A)') '  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)'
        write(0, '(A)') '  --grep PATTERN     Filter log lines by pattern'
        write(0, '(A)') '  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit'
        write(0, '(A)') '  --follow, -f       Follow logs in real-time (Ctrl+C to stop)'
        write(0, '(A)') '  --json             Output raw JSON response'
        write(0, '(A)') '  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)'
        write(0, '(A)') '  -p KEY             Public key'
        write(0, '(A)') '  -k KEY             Secret key'
        write(0, '(A)') '  -h                 Show this help'
        write(0, '(A)') ''
        write(0, '(A)') 'Requires a partner API key with log access enabled.'
    end subroutine paas_logs_help

    subroutine handle_languages()
        character(len=8192) :: full_cmd
        character(len=256) :: arg
        character(len=1024) :: public_key, secret_key
        integer :: i, stat
        logical :: json_mode

        json_mode = .false.

        ! Check for --json flag
        do i = 2, arg_count()
            call get_arg(i, arg)
            if (trim(arg) == '--json') then
                json_mode = .true.
            end if
        end do

        ! Get API keys
        call get_credentials(public_key, secret_key, stat, account_index)
        if (stat /= 0) then
            write(0, '(A)') 'Error: No credentials found'
            stop 1
        end if

        if (json_mode) then
            ! Output as JSON array with caching
            write(full_cmd, '(40A)') &
                'CACHE_TTL=3600; ', &
                'CACHE_DIR=; [ -n "$HOME" ] && CACHE_DIR="$HOME/.unsandbox"; ', &
                'CACHE_FILE=${CACHE_DIR:+$CACHE_DIR/languages.json}; ', &
                'if [ -n "$CACHE_FILE" ] && [ ! -L "$CACHE_FILE" ] && [ -f "$CACHE_FILE" ]; then ', &
                'CACHE_TS=$(jq -r ".timestamp // 0" "$CACHE_FILE" 2>/dev/null); ', &
                'CURRENT_TS=$(date +%s); ', &
                'AGE=$((CURRENT_TS - CACHE_TS)); ', &
                'if [ "$AGE" -lt "$CACHE_TTL" ]; then ', &
                'jq -c ".languages" "$CACHE_FILE"; exit 0; fi; fi; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/languages:" | sh -c "$UNSB_HMAC"); ', &
                'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/languages" ', &
                ') || exit 1; ', &
                'LANGS=$(echo "$RESP" | jq -c ".languages // []"); ', &
                'if [ -n "$CACHE_DIR" ] && mkdir -p "$CACHE_DIR" 2>/dev/null && [ ! -L "$CACHE_DIR" ] && ', &
                'chmod 700 "$CACHE_DIR" && [ ! -L "$CACHE_FILE" ] && ', &
                'CT=$(mktemp "$CACHE_DIR/.languages.json.XXXXXX" 2>/dev/null); then ', &
                'if chmod 600 "$CT" && echo "{\"languages\":$LANGS,\"timestamp\":$(date +%s)}" > "$CT" && ', &
                'mv -f -- "$CT" "$CACHE_FILE"; then :; else rm -f -- "$CT"; fi; fi; ', &
                'echo "$LANGS"'
        else
            ! Output one language per line with caching
            write(full_cmd, '(40A)') &
                'CACHE_TTL=3600; ', &
                'CACHE_DIR=; [ -n "$HOME" ] && CACHE_DIR="$HOME/.unsandbox"; ', &
                'CACHE_FILE=${CACHE_DIR:+$CACHE_DIR/languages.json}; ', &
                'if [ -n "$CACHE_FILE" ] && [ ! -L "$CACHE_FILE" ] && [ -f "$CACHE_FILE" ]; then ', &
                'CACHE_TS=$(jq -r ".timestamp // 0" "$CACHE_FILE" 2>/dev/null); ', &
                'CURRENT_TS=$(date +%s); ', &
                'AGE=$((CURRENT_TS - CACHE_TS)); ', &
                'if [ "$AGE" -lt "$CACHE_TTL" ]; then ', &
                'jq -r ".languages[]" "$CACHE_FILE"; exit 0; fi; fi; ', &
                'TS=$(date +%s); ', &
                'SIG=$(printf %s "$TS:GET:/languages:" | sh -c "$UNSB_HMAC"); ', &
                'RESP=$(UNSB_TS="$TS" UNSB_SIG="$SIG" sh -c "$UNSB_CURL" _ -X GET "$UN_API/languages" ', &
                ') || exit 1; ', &
                'LANGS=$(echo "$RESP" | jq -c ".languages // []"); ', &
                'if [ -n "$CACHE_DIR" ] && mkdir -p "$CACHE_DIR" 2>/dev/null && [ ! -L "$CACHE_DIR" ] && ', &
                'chmod 700 "$CACHE_DIR" && [ ! -L "$CACHE_FILE" ] && ', &
                'CT=$(mktemp "$CACHE_DIR/.languages.json.XXXXXX" 2>/dev/null); then ', &
                'if chmod 600 "$CT" && echo "{\"languages\":$LANGS,\"timestamp\":$(date +%s)}" > "$CT" && ', &
                'mv -f -- "$CT" "$CACHE_FILE"; then :; else rm -f -- "$CT"; fi; fi; ', &
                'echo "$RESP" | jq -r ".languages[]"'
        end if

        call execute_command_line(trim(full_cmd), wait=.true., exitstat=stat)
        if (stat /= 0) call exit(stat)
    end subroutine handle_languages

end program unsandbox_cli
