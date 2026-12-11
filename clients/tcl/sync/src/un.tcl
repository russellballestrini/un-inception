#!/usr/bin/env tclsh
# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# unsandbox.com TCL SDK (Synchronous)
# Full API with execution, sessions, services, snapshots, and images.
#
# Library Usage:
#     source un.tcl
#     set result [Un::execute "python" "print(42)"]
#     puts [dict get $result stdout]
#
# CLI Usage:
#     tclsh un.tcl script.py
#     tclsh un.tcl -s python 'print(42)'
#     tclsh un.tcl session --list
#     tclsh un.tcl service --list
#
# Copyright 2025 TimeHexOn & foxhop & russell@unturf

package require http
package require json
package require json::write
package require tls
package require base64
package require sha256

# Register https support
::http::register https 443 ::tls::socket

namespace eval Un {
    variable VERSION "4.4.0"
    variable API_BASE [string trimright [expr {[info exists ::env(UNSANDBOX_API_URL)] && $::env(UNSANDBOX_API_URL) ne "" ? $::env(UNSANDBOX_API_URL) : "https://api.unsandbox.com"}] /]
    variable PORTAL_BASE [string trimright [expr {[info exists ::env(UNSANDBOX_PORTAL_URL)] && $::env(UNSANDBOX_PORTAL_URL) ne "" ? $::env(UNSANDBOX_PORTAL_URL) : "https://unsandbox.com"}] /]
    variable LANGUAGES_CACHE_TTL 3600
    # Our ~/.unsandbox dir, or "" when HOME is unset or empty (never "/.unsandbox" or CWD)
    proc unsandbox_dir {} {
        if {[info exists ::env(HOME)] && $::env(HOME) ne ""} {
            return [file join $::env(HOME) ".unsandbox"]
        }
        return ""
    }
    variable LANGUAGES_CACHE_FILE [expr {[unsandbox_dir] ne "" ? [file join [unsandbox_dir] "languages.json"] : ""}]
    variable LAST_ERROR ""
    variable ACCOUNT_INDEX -1
    # Set by the CLI: a 402 / 403 / 429 prints its details and exits 1
    variable CLI_MODE 0
    # HTTP status of the last failed request and, for a 429, the seconds to
    # wait (Retry-After header first, then body retry_after_s / retry_after)
    variable LAST_STATUS 0
    variable LAST_RETRY_AFTER ""
    # Target OS (--os): "" = API default (linux), else linux | freebsd
    variable TARGET_OS ""

    # Colors
    variable BLUE "\033\[34m"
    variable RED "\033\[31m"
    variable GREEN "\033\[32m"
    variable YELLOW "\033\[33m"
    variable RESET "\033\[0m"

    # Extension to language mapping, kept in sync with
    # detect_language_from_extension() in clients/c/src/un.c
    variable EXT_MAP
    array set EXT_MAP {
        .py python .js javascript .mjs javascript .cjs javascript
        .ts typescript .rb ruby .php php
        .pl perl .pm perl
        .raku raku .rakumod raku .p6 raku .pl6 raku
        .sh bash .bash bash .r r .R r .lua lua
        .go go .rs rust .c c
        .cpp cpp .cc cpp .cxx cpp .java java
        .kt kotlin .kts kotlin .m objc .cs csharp
        .fs fsharp .fsx fsharp .hs haskell .ml ocaml
        .clj clojure .scm scheme .ss scheme
        .erl erlang .ex elixir .exs elixir .jl julia
        .d d .nim nim .zig zig .v v .cr crystal
        .dart dart .groovy groovy
        .f fortran .f90 fortran .f95 fortran .f03 fortran .f08 fortran
        .lisp commonlisp .cl commonlisp .lsp lumbda
        .cob cobol .cbl cobol .tcl tcl .awk awk
        .pro prolog .p prolog
        .4th forth .forth forth .fth forth
        .ps1 powershell
    }

    # ============================================================================
    # Utility Functions
    # ============================================================================

    proc version {} {
        variable VERSION
        return $VERSION
    }

    proc last_error {} {
        variable LAST_ERROR
        return $LAST_ERROR
    }

    # Strip control characters (CR/LF/NUL/DEL...) from every header name and
    # value so a key, OTP or challenge id can never inject extra headers.
    proc header_clean {val} {
        regsub -all {[\x00-\x1f\x7f]} $val "" val
        return $val
    }

    proc clean_headers {headers} {
        set out {}
        foreach item $headers {
            lappend out [header_clean $item]
        }
        return $out
    }

    proc set_error {msg} {
        variable LAST_ERROR
        set LAST_ERROR $msg
    }

    # Validate a resource ID before substituting it into a URL path segment.
    # Rejects empty, >256 chars, "..", or any char outside [A-Za-z0-9._-]
    # (so /, \, ?, #, %, whitespace and control chars all fail).
    proc path_id {id {label "resource ID"}} {
        if {$id eq "" || [string length $id] > 256 \
                || [string first ".." $id] >= 0 \
                || ![regexp {^[A-Za-z0-9._-]+$} $id]} {
            set_error "invalid $label: must be 1-256 chars of \[A-Za-z0-9._-\] without '..'"
            error "invalid $label: must be 1-256 chars of \[A-Za-z0-9._-\] without '..'"
        }
        return $id
    }

    # Validate comma-separated port numbers (1..65535) and return a normalized
    # comma-separated list of integers safe to splice into a JSON array.
    proc validate_ports_csv {ports} {
        variable RED; variable RESET
        set out {}
        foreach raw [split $ports ","] {
            set p [string trim $raw]
            if {$p eq "" || ![regexp {^[0-9]+$} $p] || [string length $p] > 5} {
                set msg "Invalid port '$p' in '$ports' (expected comma-separated integers 1-65535)"
                set_error $msg
                puts stderr "${RED}Error: $msg${RESET}"
                exit 1
            }
            scan $p %d n
            if {$n < 1 || $n > 65535} {
                set msg "Invalid port '$p' in '$ports' (expected comma-separated integers 1-65535)"
                set_error $msg
                puts stderr "${RED}Error: $msg${RESET}"
                exit 1
            }
            lappend out $n
        }
        if {[llength $out] == 0} {
            set msg "Invalid ports '$ports' (expected comma-separated integers 1-65535)"
            set_error $msg
            puts stderr "${RED}Error: $msg${RESET}"
            exit 1
        }
        return [join $out ","]
    }

    proc detect_language {filename} {
        variable EXT_MAP
        if {$filename eq ""} { return "" }
        # Compound suffixes are checked before the single extension, and
        # need a stem before them ("x.deno.ts", not ".deno.ts" alone).
        set base [file tail $filename]
        foreach {suffix lang} {.deno.ts deno .dotnet.cs dotnet} {
            set slen [string length $suffix]
            if {[string length $base] > $slen \
                    && [string range $base end-[expr {$slen - 1}] end] eq $suffix} {
                return $lang
            }
        }
        set ext [file extension $filename]
        if {[info exists EXT_MAP($ext)]} {
            return $EXT_MAP($ext)
        }
        return ""
    }

    proc hmac_sign {secret message} {
        if {$secret eq "" || $message eq ""} { return "" }
        # HMAC over UTF-8 bytes; callers send [encoding convertto utf-8 ...]
        # of the same string, so signed bytes == sent bytes.
        return [::sha2::hmac -hex -key [encoding convertto utf-8 $secret] \
            [encoding convertto utf-8 $message]]
    }

    proc health_check {} {
        variable API_BASE
        if {[catch {
            set token [::http::geturl "$API_BASE/health" -timeout 5000]
            set ncode [::http::ncode $token]
            ::http::cleanup $token
            return [expr {$ncode == 200}]
        }]} {
            return 0
        }
    }

    # ============================================================================
    # Credential Management
    # ============================================================================

    # True when path is a symlink (lstat: dangling links count too).
    proc is_symlink {path} {
        return [expr {![catch {file lstat $path st}] && $st(type) eq "link"}]
    }

    # Open a private file for reading, refusing symlinks and non-regular files.
    # Returns the channel, or errors.
    proc open_private_read {path} {
        if {[catch {file lstat $path st}]} { error "cannot stat $path" }
        if {$st(type) ne "file"} { error "refusing to read $path: not a regular file" }
        return [open $path r]
    }

    proc load_accounts_csv {path {row 0}} {
        if {[catch {open_private_read $path} fp]} { return "" }
        set n 0
        set result ""
        while {[gets $fp line] >= 0} {
            if {[string index $line 0] eq "#" || [string trim $line] eq ""} { continue }
            if {$n == $row} { set result $line; break }
            incr n
        }
        close $fp
        return $result
    }

    proc default_account_row {} {
        if {[info exists ::env(UNSANDBOX_ACCOUNT)] && [string is integer -strict $::env(UNSANDBOX_ACCOUNT)] && $::env(UNSANDBOX_ACCOUNT) >= 0} {
            return $::env(UNSANDBOX_ACCOUNT)
        }
        return 0
    }

    # The accounts.csv our credentials came from, or "" (arguments / env vars).
    # Mirrors get_credentials' tiers.
    proc credentials_csv_path {{public_key ""} {secret_key ""}} {
        variable ACCOUNT_INDEX
        if {$public_key ne "" && $secret_key ne ""} { return "" }
        set row $ACCOUNT_INDEX
        if {$row < 0} {
            if {([info exists ::env(UNSANDBOX_PUBLIC_KEY)] && [info exists ::env(UNSANDBOX_SECRET_KEY)]) || [info exists ::env(UNSANDBOX_API_KEY)]} {
                return ""
            }
            set row [default_account_row]
        }
        set paths [list]
        if {[unsandbox_dir] ne ""} { lappend paths [file join [unsandbox_dir] "accounts.csv"] }
        lappend paths "./accounts.csv"
        foreach path $paths {
            if {[load_accounts_csv $path $row] ne ""} { return $path }
        }
        return ""
    }

    # Atomically write content to path (default mode 0600, 0700 for
    # executables): refuse a symlink at path (lstat catches dangling ones too)
    # and directories, write a random O_EXCL 0600 temp in our same directory,
    # chmod to mode, then rename over path. On error our temp is removed and
    # the error rethrown. translation matches what each caller wrote before.
    proc write_private_atomic {path content {translation lf} {mode 0600}} {
        if {[is_symlink $path]} {
            error "refusing to write $path: it is a symlink"
        }
        if {[file isdirectory $path]} {
            error "refusing to overwrite directory: $path"
        }
        set out ""
        set tmp ""
        for {set attempt 1} {$attempt <= 8} {incr attempt} {
            set tmp "$path.[pid].[expr {int(rand()*1e9)}].tmp"
            if {![catch {open $tmp {WRONLY CREAT EXCL} 0600} out]} { break }
            if {$attempt >= 8 || ![file exists $tmp]} {
                error "cannot create temp file for $path: $out"
            }
        }
        if {[catch {
            fconfigure $out -translation $translation
            puts -nonewline $out $content
            close $out
            set out ""
            file attributes $tmp -permissions $mode
            file rename -force $tmp $path
        } err opts]} {
            if {$out ne ""} { catch {close $out} }
            catch {file delete -force $tmp}
            return -options $opts $err
        }
    }

    # Replace our secret (2nd field) on the line whose 1st field equals pk.
    # Every other line, field, comment and our order stay as they are.
    # Temp file 0600 in the same directory, then rename.
    proc rewrite_accounts_csv {path pk new_secret} {
        if {[catch {open_private_read $path} fp]} { return 0 }
        fconfigure $fp -translation binary
        set lines [split [read $fp] "\n"]
        close $fp
        set changed 0
        for {set i 0} {$i < [llength $lines]} {incr i} {
            set line [lindex $lines $i]
            if {[string index [string trimleft $line] 0] eq "#"} { continue }
            set fields [split $line ","]
            if {[llength $fields] >= 2 && [string trim [lindex $fields 0]] eq $pk} {
                set cr [expr {[llength $fields] == 2 && [string index $line end] eq "\r" ? "\r" : ""}]
                lset fields 1 "$new_secret$cr"
                lset lines $i [join $fields ","]
                set changed 1
                break
            }
        }
        if {!$changed} { return 0 }
        if {[catch {write_private_atomic $path [join $lines "\n"] binary}]} {
            return 0
        }
        return 1
    }

    # POST /keys/self/rotate-secret, body {}, signed.
    # Returns {ncode response retry_after}.
    proc rotate_secret_request {pk sk {otp ""} {challenge ""}} {
        variable API_BASE
        set endpoint "/keys/self/rotate-secret"
        set body "{}"
        set timestamp [clock seconds]
        set headers [list Authorization "Bearer $pk" \
            X-Timestamp $timestamp \
            X-Signature [hmac_sign $sk "${timestamp}:POST:${endpoint}:${body}"]]
        if {$otp ne ""} {
            lappend headers X-Sudo-OTP $otp X-Sudo-Challenge $challenge
        }
        if {[catch {
            set token [::http::geturl "${API_BASE}${endpoint}" -method POST -headers [clean_headers $headers] \
                -type application/json -query $body -timeout 120000]
        } err]} {
            return [list 0 "{\"error\": \"[string map {\\ \\\\ \" \\\"} $err]\"}" ""]
        }
        set ncode [::http::ncode $token]
        set response [::http::data $token]
        set retry_after ""
        foreach {k v} [::http::meta $token] {
            if {[string tolower $k] eq "retry-after"} { set retry_after [string trim $v] }
        }
        ::http::cleanup $token
        return [list $ncode $response $retry_after]
    }

    # True for HTTP 402, 429, or a 403 whose body says credit is required
    # (error / code in credit_required, out_of_credit, payment_required,
    # insufficient_credit, or a buy_credit_url / fund.card_url / topup_url).
    proc is_payment_rate {ncode response} {
        if {$ncode == 402 || $ncode == 429} { return 1 }
        if {$ncode != 403} { return 0 }
        if {[catch {::json::json2dict $response} data] || [catch {dict size $data}]} { return 0 }
        set credit_errors {credit_required out_of_credit payment_required insufficient_credit}
        foreach k {error code} {
            if {[dict exists $data $k] && [lsearch -exact $credit_errors [dict get $data $k]] >= 0} { return 1 }
        }
        foreach path {buy_credit_url {fund card_url} topup_url} {
            if {![catch {dict get $data {*}$path} v] && $v ne "" && $v ne "null"} { return 1 }
        }
        return 0
    }

    proc json_field {response key} {
        if {[catch {::json::json2dict $response} d] || [catch {dict exists $d $key} has] || !$has} {
            return ""
        }
        return [dict get $d $key]
    }

    # un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
    proc cmd_key_rotate {otp_given otp} {
        variable RED; variable RESET
        if {[catch {get_credentials} creds]} {
            puts stderr "${RED}Error: no credentials found${RESET}"
            exit 3
        }
        lassign $creds pk sk
        if {$sk eq ""} {
            puts stderr "${RED}Error: no credentials found${RESET}"
            exit 3
        }
        set dir [unsandbox_dir]
        if {$dir eq ""} {
            puts stderr "${RED}Error: HOME is not set; cannot store our rotation challenge${RESET}"
            exit 2
        }
        set challenge_file [file join $dir "rotate-[string range [::sha2::sha256 -hex $pk] 0 15].challenge"]

        if {$otp_given} {
            if {[catch {open_private_read $challenge_file} fp]} {
                puts stderr "${RED}Error: no rotation in progress; run: un key --rotate${RESET}"
                exit 2
            }
            set challenge [string trim [read $fp]]
            close $fp
            lassign [rotate_secret_request $pk $sk [string trim $otp] $challenge] ncode response retry_after
            # Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx
            # so a mistyped code or a rate limit can be retried.
            if {($ncode >= 200 && $ncode < 300) || $ncode == 404 || $ncode == 410} {
                catch {file delete $challenge_file}
            }
        } else {
            lassign [rotate_secret_request $pk $sk] ncode response retry_after
            if {$ncode == 428} {
                set challenge [json_field $response challenge_id]
                if {[catch {exec test -t 0 <@ stdin}] == 0} {
                    puts stderr "One-time code emailed to the key owner."
                    puts -nonewline stderr "Code: "
                    flush stderr
                    if {[gets stdin code] < 0} { set code "" }
                    set code [string trim $code]
                    if {$code eq ""} {
                        puts stderr "${RED}Error: cancelled${RESET}"
                        exit 1
                    }
                    lassign [rotate_secret_request $pk $sk $code $challenge] ncode response retry_after
                } else {
                    if {![file isdirectory $dir]} { file mkdir $dir }
                    file attributes $dir -permissions 0700
                    write_private_atomic $challenge_file $challenge
                    puts "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
                    return
                }
            }
        }

        if {$ncode != 200} {
            if {$ncode == 403 && [json_field $response error] eq "email_required"} {
                puts stderr "${RED}Error: this key has no email; add one or use POST /keys/recover${RESET}"
                exit 3
            }
            if {$ncode == 401} {
                puts stderr "${RED}Error: authentication failed${RESET}"
                exit 3
            }
            if {[is_payment_rate $ncode $response]} {
                puts stderr "${RED}Error: [describe_http_error $ncode $response $retry_after]${RESET}"
                exit 4
            }
            set msg [json_field $response message]
            if {$msg eq ""} { set msg [json_field $response error] }
            if {$msg eq ""} { set msg "HTTP $ncode" }
            puts stderr "${RED}Error: ${msg}${RESET}"
            exit 4
        }
        set new_secret [json_field $response secret]
        if {$new_secret eq ""} {
            puts stderr "${RED}Error: API returned no secret${RESET}"
            exit 4
        }

        set csv_path [credentials_csv_path]
        if {$csv_path ne "" && [rewrite_accounts_csv $csv_path $pk $new_secret]} {
            puts "Secret rotated. Updated $csv_path (public key $pk)."
        } else {
            puts "New secret (shown once, store it now): $new_secret"
            puts "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."
        }
    }

    proc get_credentials {{public_key ""} {secret_key ""} {account_index -1}} {
        variable ACCOUNT_INDEX

        # Tier 1: Arguments
        if {$public_key ne "" && $secret_key ne ""} {
            return [list $public_key $secret_key]
        }

        # Tier 2: --account N flag → bypass env vars, load CSV row N directly
        set ai $account_index
        if {$ai < 0} { set ai $ACCOUNT_INDEX }
        if {$ai >= 0} {
            set creds ""
            if {[unsandbox_dir] ne ""} { set creds [load_accounts_csv [file join [unsandbox_dir] "accounts.csv"] $ai] }
            if {$creds eq ""} { set creds [load_accounts_csv "./accounts.csv" $ai] }
            if {$creds ne ""} {
                set parts [split $creds ","]
                return [list [lindex $parts 0] [lindex $parts 1]]
            }
            set_error "Account index $ai not found in accounts.csv"
            error "Account index $ai not found in accounts.csv"
        }

        # Tier 3: Environment
        if {[info exists ::env(UNSANDBOX_PUBLIC_KEY)] && [info exists ::env(UNSANDBOX_SECRET_KEY)]} {
            return [list $::env(UNSANDBOX_PUBLIC_KEY) $::env(UNSANDBOX_SECRET_KEY)]
        }

        # Legacy fallback
        if {[info exists ::env(UNSANDBOX_API_KEY)]} {
            return [list $::env(UNSANDBOX_API_KEY) ""]
        }

        # Tier 4: Home directory (row UNSANDBOX_ACCOUNT, default 0)
        set row [default_account_row]
        set creds ""
        if {[unsandbox_dir] ne ""} { set creds [load_accounts_csv [file join [unsandbox_dir] "accounts.csv"] $row] }
        if {$creds ne ""} {
            set parts [split $creds ","]
            return [list [lindex $parts 0] [lindex $parts 1]]
        }

        # Tier 5: Local directory
        set creds [load_accounts_csv "./accounts.csv" $row]
        if {$creds ne ""} {
            set parts [split $creds ","]
            return [list [lindex $parts 0] [lindex $parts 1]]
        }

        set_error "No credentials found"
        error "No credentials found"
    }

    # ============================================================================
    # API Communication
    # ============================================================================

    proc api_request {endpoint method body {public_key ""} {secret_key ""} {extra_headers {}} {content_type "application/json"}} {
        variable API_BASE

        lassign [get_credentials $public_key $secret_key] pk sk

        # Sign exactly the body we send: a GET sends none
        if {$method eq "GET"} { set body "" }

        set headers [list Authorization "Bearer $pk" Content-Type $content_type]

        # Add HMAC signature if secret key exists
        if {$sk ne ""} {
            set timestamp [clock seconds]
            # The server verifies against the path without its query string
            # (conn.request_path), so sign only the part before '?'.
            set sign_path [lindex [split $endpoint ?] 0]
            set sig_input "${timestamp}:${method}:${sign_path}:${body}"
            set signature [hmac_sign $sk $sig_input]
            lappend headers X-Timestamp $timestamp
            lappend headers X-Signature $signature
        }

        # Add extra headers
        foreach {k v} $extra_headers {
            lappend headers $k $v
        }

        set url "${API_BASE}${endpoint}"

        if {$method eq "GET"} {
            set token [::http::geturl $url -headers [clean_headers $headers] -timeout 300000]
        } elseif {$method eq "DELETE" && $body eq ""} {
            set token [::http::geturl $url -method DELETE -headers [clean_headers $headers] -timeout 300000]
        } else {
            # http writes -query with binary translation (one byte per char),
            # so hand it our UTF-8 bytes: exactly what hmac_sign signed.
            set token [::http::geturl $url -method $method -headers [clean_headers $headers] -query [encoding convertto utf-8 $body] -timeout 300000]
        }

        set ncode [::http::ncode $token]
        set response [::http::data $token]
        set retry_after ""
        foreach {k v} [::http::meta $token] {
            if {[string tolower $k] eq "retry-after"} { set retry_after [string trim $v] }
        }
        ::http::cleanup $token

        return [list $ncode $response $retry_after]
    }

    # Seconds to wait from a 429: a numeric Retry-After header wins, then the
    # body's retry_after_s / retry_after (matching clients/c/src/un.c).
    # Returns "" if none is usable.
    proc retry_after_of {data {retry_after ""}} {
        set h [string trim $retry_after]
        if {[regexp {^[0-9]+(\.[0-9]+)?$} $h]} { return $h }
        foreach k {retry_after_s retry_after} {
            if {[catch {dict exists $data $k} has] == 0 && $has} {
                set v [string trim [dict get $data $k]]
                if {[regexp {^[0-9]+(\.[0-9]+)?$} $v]} { return $v }
            }
        }
        return ""
    }

    # Describe an HTTP error. For 402 / 403 / 429 this surfaces the API
    # message, the buy-credit URL (buy_credit_url, fund.card_url, topup_url)
    # and Retry-After / retry_after(_s), matching print_http_error() in
    # clients/c/src/un.c.
    proc describe_http_error {ncode response {retry_after ""}} {
        set data {}
        catch {set data [::json::json2dict $response]}
        if {[catch {dict size $data}]} { set data {} }
        set err ""
        set msg ""
        if {[dict exists $data error]} { set err [dict get $data error] }
        if {[dict exists $data message]} { set msg [dict get $data message] }
        set lines {}
        if {$ncode == 402} {
            switch -exact -- $err {
                deep_freeze { lappend lines "Account in deep freeze (HTTP 402)" }
                out_of_credit { lappend lines "Out of credit (HTTP 402)" }
                default { lappend lines "Payment required (HTTP 402)" }
            }
            if {$msg ne ""} { lappend lines "  $msg" } elseif {$err ne ""} { lappend lines "  $err" }
            set bal ""
            if {[dict exists $data credit_balance_usd]} {
                set bal [dict get $data credit_balance_usd]
            } elseif {[dict exists $data balance]} {
                set bal [dict get $data balance]
            }
            if {$bal ne "" && $bal ne "null"} {
                lappend lines "  Balance: [expr {[string index $bal 0] eq {$} ? {} : {$}}]$bal"
            }
        } elseif {$ncode == 429} {
            if {$msg ne ""} {
                lappend lines "Rate limit exceeded (HTTP 429): $msg"
            } elseif {$err ne ""} {
                lappend lines "Rate limit exceeded (HTTP 429): $err"
            } else {
                lappend lines "Too many requests (HTTP 429). Please wait and try again."
            }
            set ra [retry_after_of $data $retry_after]
            if {$ra ne "" && $ra ne "0"} { lappend lines "  Retry after $ra seconds." }
        } elseif {$ncode == 403} {
            if {$msg ne ""} {
                lappend lines "HTTP 403: $msg"
            } elseif {$err ne ""} {
                lappend lines "HTTP 403: $err"
            } else {
                lappend lines "HTTP 403 Forbidden"
            }
        } else {
            return "API error ($ncode): $response"
        }
        set url ""
        if {[dict exists $data buy_credit_url]} { set url [dict get $data buy_credit_url] }
        if {($url eq "" || $url eq "null") && [dict exists $data fund card_url]} { set url [dict get $data fund card_url] }
        if {($url eq "" || $url eq "null") && [dict exists $data topup_url]} { set url [dict get $data topup_url] }
        if {$url ne "" && $url ne "null"} {
            lappend lines "  Buy credit: $url"
            lappend lines "Hint: add credit with 'un key --buy-credit' or open $url"
        }
        return [join $lines "\n"]
    }

    # Record an HTTP error and raise it. In CLI mode a 402 / 403 / 429 is
    # final: print the details and exit 1.
    proc fail_http {ncode response {retry_after ""}} {
        variable CLI_MODE; variable RED; variable RESET
        variable LAST_STATUS; variable LAST_RETRY_AFTER
        set LAST_STATUS $ncode
        set LAST_RETRY_AFTER ""
        if {$ncode == 429} {
            set data {}
            catch {set data [::json::json2dict $response]}
            set LAST_RETRY_AFTER [retry_after_of $data $retry_after]
        }
        set_error [describe_http_error $ncode $response $retry_after]
        if {$CLI_MODE && ($ncode == 402 || $ncode == 403 || $ncode == 429)} {
            puts stderr "${RED}Error: [last_error]${RESET}"
            exit 1
        }
        error "API error ($ncode)"
    }

    proc api_request_json {endpoint method body {public_key ""} {secret_key ""}} {
        lassign [api_request $endpoint $method $body $public_key $secret_key] ncode response retry_after
        if {$ncode >= 200 && $ncode < 300} {
            if {[catch {::json::json2dict $response} result]} {
                return $response
            }
            return $result
        }
        fail_http $ncode $response $retry_after
    }

    proc api_request_with_sudo {endpoint method body {public_key ""} {secret_key ""}} {
        variable YELLOW; variable RED; variable GREEN; variable RESET

        lassign [api_request $endpoint $method $body $public_key $secret_key] ncode response retry_after

        # Handle 428 - Sudo OTP required
        if {$ncode == 428} {
            set challenge_id ""
            if {[catch {::json::json2dict $response} resp_dict] == 0} {
                if {[dict exists $resp_dict challenge_id]} {
                    set challenge_id [dict get $resp_dict challenge_id]
                }
            }

            puts stderr "${YELLOW}Confirmation required. Check your email for a one-time code.${RESET}"
            # Never consume piped input as an OTP: require an interactive terminal.
            if {[catch {fconfigure stdin -mode}]} {
                puts stderr "${RED}Error: sudo OTP required but stdin is not a terminal; re-run interactively${RESET}"
                set_error "sudo OTP required but stdin is not a terminal"
                error "sudo OTP required but stdin is not a terminal"
            }
            puts -nonewline stderr "Enter OTP: "
            flush stderr

            gets stdin otp
            set otp [string trim $otp]

            if {$otp eq ""} {
                set_error "Operation cancelled"
                error "Operation cancelled"
            }

            # Retry with sudo headers
            set extra_headers [list X-Sudo-OTP $otp]
            if {$challenge_id ne ""} {
                lappend extra_headers X-Sudo-Challenge $challenge_id
            }

            lassign [api_request $endpoint $method $body $public_key $secret_key $extra_headers] ncode response retry_after
        }

        if {$ncode >= 200 && $ncode < 300} {
            if {[catch {::json::json2dict $response} result]} {
                return $response
            }
            return $result
        }
        fail_http $ncode $response $retry_after
    }

    # Target OS: returns lowercase linux or freebsd, raises an error otherwise
    proc normalize_os {value} {
        set os [string tolower $value]
        if {$os eq "linux" || $os eq "freebsd"} {
            return $os
        }
        set_error "invalid os '$value' (expected linux or freebsd)"
        error "invalid os '$value' (expected linux or freebsd)"
    }

    # Add "os" to a JSON object body when a target OS is given (or set via --os)
    proc with_os {body target_os} {
        variable TARGET_OS
        if {$target_os eq ""} { set target_os $TARGET_OS }
        if {$target_os eq ""} { return $body }
        set os [normalize_os $target_os]
        set body [string trimright $body "\}"]
        append body ",\"os\":[::json::write string $os]\}"
        return $body
    }

    # ============================================================================
    # Execution Functions (8)
    # ============================================================================

    # extra: flat list of key / already-JSON-encoded value pairs merged into
    # our body (env, input_files, vcpu). HTTP 202 job responses are polled
    # via wait_job until our job reaches a terminal state.
    proc execute {language code {network_mode "zerotrust"} {public_key ""} {secret_key ""} {target_os ""} {return_artifact 0} {extra {}}} {
        if {$return_artifact} {
            set body [::json::write object \
                language [::json::write string $language] \
                code [::json::write string $code] \
                network_mode [::json::write string $network_mode] \
                ttl 60 \
                return_artifact true]
        } else {
            set body [::json::write object \
                language [::json::write string $language] \
                code [::json::write string $code] \
                network_mode [::json::write string $network_mode] \
                ttl 60]
        }
        if {[llength $extra] > 0} {
            set body [string trimright $body "\}"]
            foreach {k v} $extra {
                append body ",[::json::write string $k]:$v"
            }
            append body "\}"
        }
        set body [with_os $body $target_os]
        set result [api_request_json "/execute" "POST" $body $public_key $secret_key]
        if {[dict exists $result job_id] && [dict get $result job_id] ne "" && ![dict exists $result stdout] && ![dict exists $result exit_code]} {
            return [wait_job [dict get $result job_id] $public_key $secret_key 1]
        }
        return $result
    }

    proc execute_async {language code {network_mode "zerotrust"} {public_key ""} {secret_key ""} {target_os ""}} {
        set body [::json::write object \
            language [::json::write string $language] \
            code [::json::write string $code] \
            network_mode [::json::write string $network_mode] \
            ttl 300]
        set body [with_os $body $target_os]
        return [api_request_json "/execute/async" "POST" $body $public_key $secret_key]
    }

    # return_terminal 1: return failed / timeout / cancelled jobs instead of
    # raising, so callers can show their stderr and exit non-zero.
    proc wait_job {job_id {public_key ""} {secret_key ""} {return_terminal 0}} {
        variable CLI_MODE; variable RED; variable RESET
        variable LAST_STATUS; variable LAST_RETRY_AFTER
        set delays {300 450 700 900 650 1600 2000}
        set cli $CLI_MODE
        set rate_limited 0
        set max_429 6
        for {set i 0} {$i < 120} {incr i} {
            # Suppress the CLI's immediate exit so a transient 429 can be retried.
            set LAST_STATUS 0
            set CLI_MODE 0
            set rc [catch {get_job $job_id $public_key $secret_key} job opts]
            set CLI_MODE $cli
            if {$rc != 0} {
                if {$LAST_STATUS == 429} {
                    incr rate_limited
                    if {$rate_limited > $max_429} {
                        set_error "[last_error]\n  Giving up after $max_429 rate-limit retries."
                        if {$cli} {
                            puts stderr "${RED}Error: [last_error]${RESET}"
                            exit 1
                        }
                        error "Rate limited (HTTP 429)"
                    }
                    if {$LAST_RETRY_AFTER ne ""} {
                        set wait $LAST_RETRY_AFTER
                    } else {
                        set wait [expr {2 ** $rate_limited}]
                    }
                    if {$wait < 1} { set wait 1 }
                    if {$wait > 30} { set wait 30 }
                    after [expr {int($wait * 1000)}]
                    continue
                }
                if {$cli && ($LAST_STATUS == 402 || $LAST_STATUS == 403)} {
                    puts stderr "${RED}Error: [last_error]${RESET}"
                    exit 1
                }
                return -options $opts $job
            }
            set rate_limited 0
            set status ""
            if {[dict exists $job status]} { set status [dict get $job status] }
            if {$status in {completed failed timeout cancelled}} {
                # Some job responses nest stdout / stderr / exit_code /
                # artifacts under "result": lift them to our top level.
                if {![dict exists $job stdout] && [dict exists $job result]} {
                    set nested [dict get $job result]
                    if {![catch {dict size $nested} n] && $n > 0} {
                        set job [dict merge $job $nested]
                    }
                }
                if {$status eq "completed" || $return_terminal} { return $job }
                set_error "Job $status"
                error "Job $status"
            }
            set delay [lindex $delays [expr {$i % 7}]]
            after $delay
        }
        set_error "Max polls exceeded"
        error "Max polls exceeded"
    }

    proc get_job {job_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/jobs/[path_id $job_id]" "GET" "" $public_key $secret_key]
    }

    proc cancel_job {job_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/jobs/[path_id $job_id]" "DELETE" "" $public_key $secret_key]
    }

    proc list_jobs {{public_key ""} {secret_key ""}} {
        return [api_request_json "/jobs" "GET" "" $public_key $secret_key]
    }

    proc get_languages {{public_key ""} {secret_key ""}} {
        variable LANGUAGES_CACHE_FILE; variable LANGUAGES_CACHE_TTL

        # Check cache
        if {$LANGUAGES_CACHE_FILE ne "" && ![catch {file lstat $LANGUAGES_CACHE_FILE cst}] && $cst(type) eq "file"} {
            set age [expr {[clock seconds] - $cst(mtime)}]
            if {$age < $LANGUAGES_CACHE_TTL} {
                if {[catch {open_private_read $LANGUAGES_CACHE_FILE} fp] == 0} {
                    set content [read $fp]
                    close $fp
                    if {[catch {::json::json2dict $content} cache] == 0 && [dict exists $cache languages]} {
                        return [dict get $cache languages]
                    }
                }
            }
        }

        # Fetch from API
        set result [api_request_json "/languages" "GET" "" $public_key $secret_key]

        # Save to cache (skipped when HOME is unset or empty)
        # Atomic 0600 O_EXCL temp + rename; a symlinked cache is refused.
        if {$LANGUAGES_CACHE_FILE ne ""} {
            catch {
                set cdir [file dirname $LANGUAGES_CACHE_FILE]
                if {![file isdirectory $cdir]} { file mkdir $cdir; file attributes $cdir -permissions 0700 }
                set langs_json [list]
                foreach l [dict get $result languages] { lappend langs_json [::json::write string $l] }
                set cache_json [::json::write object \
                    languages [::json::write array {*}$langs_json] \
                    timestamp [clock seconds]]
                write_private_atomic $LANGUAGES_CACHE_FILE $cache_json
            }
        }

        return [dict get $result languages]
    }

    # ============================================================================
    # Session Functions (9)
    # ============================================================================

    proc session_list {{public_key ""} {secret_key ""}} {
        return [api_request_json "/sessions" "GET" "" $public_key $secret_key]
    }

    proc session_get {session_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/sessions/[path_id $session_id]" "GET" "" $public_key $secret_key]
    }

    proc session_create {{shell "bash"} {network ""} {vcpu ""} {public_key ""} {secret_key ""} {target_os ""} {input_files ""} {multiplexer ""}} {
        set body [::json::write object shell [::json::write string $shell]]
        set body [with_os $body $target_os]
        if {$network ne ""} {
            set body [string trimright $body "\}"]
            append body ",\"network_mode\":[::json::write string $network]\}"
        }
        if {$vcpu ne ""} {
            if {![string is integer -strict $vcpu] || $vcpu <= 0} {
                error "Invalid vcpu: must be a positive integer"
            }
            set body [string trimright $body "\}"]
            append body ",\"vcpu\":$vcpu\}"
        }
        if {$multiplexer ne ""} {
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"multiplexer\":[::json::write string $multiplexer]\}"
        }
        if {[llength $input_files] > 0} {
            set file_items {}
            foreach item $input_files {
                if {[string index [string trimleft $item] 0] eq "\{"} {
                    lappend file_items $item
                } else {
                    lappend file_items [encode_input_file $item]
                }
            }
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"input_files\":[::json::write array {*}$file_items]\}"
        }
        return [api_request_json "/sessions" "POST" $body $public_key $secret_key]
    }

    proc session_destroy {session_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/sessions/[path_id $session_id]" "DELETE" "" $public_key $secret_key]
    }

    proc session_freeze {session_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/sessions/[path_id $session_id]/freeze" "POST" "\{\}" $public_key $secret_key]
    }

    proc session_unfreeze {session_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/sessions/[path_id $session_id]/unfreeze" "POST" "\{\}" $public_key $secret_key]
    }

    proc session_boost {session_id {vcpu 2} {public_key ""} {secret_key ""}} {
        if {![string is integer -strict $vcpu] || $vcpu <= 0} {
            error "Invalid vcpu: must be a positive integer"
        }
        set body "\{\"vcpu\":$vcpu\}"
        return [api_request_json "/sessions/[path_id $session_id]/boost" "POST" $body $public_key $secret_key]
    }

    proc session_unboost {session_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/sessions/[path_id $session_id]/unboost" "POST" "\{\}" $public_key $secret_key]
    }

    proc session_execute {session_id command {public_key ""} {secret_key ""}} {
        set body [::json::write object language [::json::write string bash] code [::json::write string $command]]
        set result [api_request_json "/sessions/[path_id $session_id]/execute" "POST" $body $public_key $secret_key]
        # 202 Accepted: our command runs as a job; poll until it finishes
        if {![catch {dict size $result}] && [dict exists $result job_id]} {
            set job_id [dict get $result job_id]
            set status [expr {[dict exists $result status] ? [dict get $result status] : ""}]
            if {$job_id ne "" && $job_id ne "null" && (![dict exists $result stdout] || $status in {pending running queued})} {
                return [wait_job [path_id $job_id "job id"] $public_key $secret_key]
            }
        }
        return $result
    }

    # ============================================================================
    # Service Functions (17)
    # ============================================================================

    proc service_list {{public_key ""} {secret_key ""}} {
        return [api_request_json "/services" "GET" "" $public_key $secret_key]
    }

    proc service_get {service_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/services/[path_id $service_id]" "GET" "" $public_key $secret_key]
    }

    # Read a file and return a JSON object {"filename":..., "content":<base64>}
    proc encode_input_file {path {keep_path 0}} {
        set fh [open $path rb]
        set raw [read $fh]
        close $fh
        set fname [expr {$keep_path ? $path : [file tail $path]}]
        set b64 [string map {"\n" "" "\r" ""} [binary encode base64 $raw]]
        return [::json::write object \
            filename [::json::write string $fname] \
            content [::json::write string $b64]]
    }

    proc service_create {name {ports ""} {bootstrap ""} {public_key ""} {secret_key ""} {target_os ""} {domains ""} {service_type ""} {bootstrap_content ""} {vcpu ""} {env_pairs ""} {env_file_content ""} {network_mode ""} {input_files ""} {unfreeze_on_demand ""}} {
        set body [::json::write object name [::json::write string $name]]
        set body [with_os $body $target_os]
        if {$ports ne ""} {
            set ports_csv [validate_ports_csv $ports]
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"ports\":\[$ports_csv\]\}"
        }
        if {$bootstrap ne ""} {
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"bootstrap\":[::json::write string $bootstrap]\}"
        }
        # --domains a.com,b.com -> "custom_domains": ["a.com","b.com"]
        set domain_items {}
        foreach d [split $domains ","] {
            set d [string trim $d]
            if {$d ne ""} { lappend domain_items [::json::write string $d] }
        }
        if {[llength $domain_items] > 0} {
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"custom_domains\":\[[join $domain_items ,]\]\}"
        }
        if {$service_type ne ""} {
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"service_type\":[::json::write string $service_type]\}"
        }
        if {$bootstrap_content ne ""} {
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"bootstrap_content\":[::json::write string $bootstrap_content]\}"
        }
        if {$vcpu ne ""} {
            if {![string is integer -strict $vcpu] || $vcpu < 1 || $vcpu > 8} {
                error "Invalid vcpu: must be an integer between 1 and 8"
            }
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"vcpu\":$vcpu\}"
        }
        if {[llength $env_pairs] > 0} {
            if {[llength $env_pairs] % 2 != 0} {
                error "Invalid env_pairs: must be key value pairs"
            }
            set env_items {}
            foreach {ek ev} $env_pairs {
                lappend env_items "[::json::write string $ek]:[::json::write string $ev]"
            }
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"env\":\{[join $env_items ,]\}\}"
        }
        if {$env_file_content ne ""} {
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"env_file\":[::json::write string $env_file_content]\}"
        }
        if {$network_mode ne ""} {
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"network_mode\":[::json::write string $network_mode]\}"
        }
        if {[llength $input_files] > 0} {
            set file_items {}
            foreach item $input_files {
                if {[string index [string trimleft $item] 0] eq "\{"} {
                    lappend file_items $item
                } else {
                    lappend file_items [encode_input_file $item]
                }
            }
            set body [string range [string trimright $body] 0 end-1]
            append body ",\"input_files\":[::json::write array {*}$file_items]\}"
        }
        if {$unfreeze_on_demand ne ""} {
            set uod_lower [string tolower $unfreeze_on_demand]
            if {$uod_lower eq "true" || $uod_lower eq "1"} {
                set body [string range [string trimright $body] 0 end-1]
                append body ",\"unfreeze_on_demand\":true\}"
            } elseif {$uod_lower eq "false" || $uod_lower eq "0"} {
                set body [string range [string trimright $body] 0 end-1]
                append body ",\"unfreeze_on_demand\":false\}"
            } else {
                error "Invalid unfreeze_on_demand value: must be true or false"
            }
        }
        return [api_request_json "/services" "POST" $body $public_key $secret_key]
    }

    proc service_destroy {service_id {public_key ""} {secret_key ""}} {
        return [api_request_with_sudo "/services/[path_id $service_id]" "DELETE" "" $public_key $secret_key]
    }

    proc service_freeze {service_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/services/[path_id $service_id]/freeze" "POST" "\{\}" $public_key $secret_key]
    }

    proc service_unfreeze {service_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/services/[path_id $service_id]/unfreeze" "POST" "\{\}" $public_key $secret_key]
    }

    proc service_lock {service_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/services/[path_id $service_id]/lock" "POST" "\{\}" $public_key $secret_key]
    }

    proc service_unlock {service_id {public_key ""} {secret_key ""}} {
        return [api_request_with_sudo "/services/[path_id $service_id]/unlock" "POST" "\{\}" $public_key $secret_key]
    }

    proc service_update_domains {service_id domains {action "custom_domains"} {public_key ""} {secret_key ""}} {
        if {$action ni {custom_domains add remove}} {
            set_error "Invalid domains action '$action': must be custom_domains, add, or remove"
            error "Invalid domains action '$action': must be custom_domains, add, or remove"
        }
        set domain_items {}
        foreach d $domains {
            set d [string trim $d]
            if {$d ne ""} {
                lappend domain_items [::json::write string $d]
            }
        }
        set body "\{\"$action\":\[[join $domain_items ,]\]\}"
        return [api_request_json "/services/[path_id $service_id]/domains" "PUT" $body $public_key $secret_key]
    }

    proc service_set_unfreeze_on_demand {service_id enabled {public_key ""} {secret_key ""}} {
        # Spliced into JSON unquoted: only a literal boolean may pass.
        if {$enabled ne "true" && $enabled ne "false"} {
            set_error "invalid unfreeze_on_demand value: must be true or false"
            error "invalid unfreeze_on_demand value: must be true or false"
        }
        set body "\{\"unfreeze_on_demand\":$enabled\}"
        return [api_request_json "/services/[path_id $service_id]" "PATCH" $body $public_key $secret_key]
    }

    proc service_set_show_freeze_page {service_id enabled {public_key ""} {secret_key ""}} {
        # Spliced into JSON unquoted: only a literal boolean may pass.
        if {$enabled ne "true" && $enabled ne "false"} {
            set_error "invalid show_freeze_page value: must be true or false"
            error "invalid show_freeze_page value: must be true or false"
        }
        set body "\{\"show_freeze_page\":$enabled\}"
        return [api_request_json "/services/[path_id $service_id]" "PATCH" $body $public_key $secret_key]
    }

    proc service_fork {service_id {name ""} {ports ""} {vcpu ""} {network_mode ""} {start ""} {public_key ""} {secret_key ""} {raw_json 0}} {
        set sid [path_id $service_id]
        set fields {}
        if {$name ne ""} {
            lappend fields "\"name\":[::json::write string $name]"
        }
        if {$ports ne ""} {
            set p_nums [validate_ports_csv $ports]
            lappend fields "\"ports\":\[[join $p_nums ,]\]"
        }
        if {$vcpu ne ""} {
            if {![string is integer -strict $vcpu] || $vcpu < 1 || $vcpu > 8} {
                set msg "invalid vcpu '$vcpu' (expected integer 1-8)"
                set_error $msg
                error $msg
            }
            lappend fields "\"vcpu\":$vcpu"
        }
        if {$network_mode ne ""} {
            if {$network_mode ne "zerotrust" && $network_mode ne "semitrusted"} {
                set msg "invalid network_mode '$network_mode' (expected zerotrust or semitrusted)"
                set_error $msg
                error $msg
            }
            lappend fields "\"network_mode\":[::json::write string $network_mode]"
        }
        if {$start ne ""} {
            if {$start ne "true" && $start ne "false"} {
                set msg "invalid start value '$start' (expected true or false)"
                set_error $msg
                error $msg
            }
            lappend fields "\"start\":$start"
        }
        set body "\{[join $fields ,]\}"
        if {$raw_json} {
            lassign [api_request "/services/$sid/fork" "POST" $body $public_key $secret_key] ncode response retry_after
            if {$ncode >= 200 && $ncode < 300} {
                return $response
            }
            fail_http $ncode $response $retry_after
        }
        return [api_request_json "/services/$sid/fork" "POST" $body $public_key $secret_key]
    }

    proc validate_max_unattended {val} {
        set s [string trim $val]
        if {![regexp {^[0-9]+$} $s] || $s < 1 || $s > 100} {
            set msg "invalid --max-unattended '$val' (expected integer 1-100)"
            set_error $msg
            error $msg
        }
        return [expr {int($s)}]
    }

    proc service_cron_get {service_id {public_key ""} {secret_key ""} {raw_json 0}} {
        set sid [path_id $service_id]
        if {$raw_json} {
            lassign [api_request "/services/$sid/cron" "GET" "" $public_key $secret_key] ncode response retry_after
            if {$ncode >= 200 && $ncode < 300} {
                return $response
            }
            fail_http $ncode $response $retry_after
        }
        return [api_request_json "/services/$sid/cron" "GET" "" $public_key $secret_key]
    }

    proc service_cron_set {service_id schedule command {max_unattended ""} {public_key ""} {secret_key ""} {raw_json 0}} {
        set sid [path_id $service_id]
        if {[string trim $schedule] eq ""} {
            set msg "--cron-set schedule must not be empty"
            set_error $msg
            error $msg
        }
        if {[string trim $command] eq ""} {
            set msg "--cron-set command must not be empty"
            set_error $msg
            error $msg
        }
        set entry "\{\"schedule\":[::json::write string $schedule],\"command\":[::json::write string $command]\}"
        set fields [list "\"entries\":\[$entry\]"]
        if {$max_unattended ne ""} {
            set m [validate_max_unattended $max_unattended]
            lappend fields "\"max_unattended\":$m"
        }
        set body "\{[join $fields ,]\}"
        if {$raw_json} {
            lassign [api_request "/services/$sid/cron" "PUT" $body $public_key $secret_key] ncode response retry_after
            if {$ncode >= 200 && $ncode < 300} {
                return $response
            }
            fail_http $ncode $response $retry_after
        }
        return [api_request_json "/services/$sid/cron" "PUT" $body $public_key $secret_key]
    }

    proc service_cron_sync {service_id {max_unattended ""} {public_key ""} {secret_key ""} {raw_json 0}} {
        set sid [path_id $service_id]
        set fields [list "\"sync_crontab\":true"]
        if {$max_unattended ne ""} {
            set m [validate_max_unattended $max_unattended]
            lappend fields "\"max_unattended\":$m"
        }
        set body "\{[join $fields ,]\}"
        if {$raw_json} {
            lassign [api_request "/services/$sid/cron" "PUT" $body $public_key $secret_key] ncode response retry_after
            if {$ncode >= 200 && $ncode < 300} {
                return $response
            }
            fail_http $ncode $response $retry_after
        }
        return [api_request_json "/services/$sid/cron" "PUT" $body $public_key $secret_key]
    }

    proc service_cron_clear {service_id {public_key ""} {secret_key ""} {raw_json 0}} {
        set sid [path_id $service_id]
        if {$raw_json} {
            lassign [api_request "/services/$sid/cron" "DELETE" "" $public_key $secret_key] ncode response retry_after
            if {$ncode >= 200 && $ncode < 300} {
                return $response
            }
            fail_http $ncode $response $retry_after
        }
        return [api_request_json "/services/$sid/cron" "DELETE" "" $public_key $secret_key]
    }

    proc service_redeploy {service_id {bootstrap ""} {public_key ""} {secret_key ""} {bootstrap_content ""} {input_files ""}} {
        set fields {}
        if {$bootstrap ne ""} {
            lappend fields "\"bootstrap\":[::json::write string $bootstrap]"
        }
        if {$bootstrap_content ne ""} {
            lappend fields "\"bootstrap_content\":[::json::write string $bootstrap_content]"
        }
        if {[llength $input_files] > 0} {
            set file_items {}
            foreach item $input_files {
                if {[string index [string trimleft $item] 0] eq "\{"} {
                    lappend file_items $item
                } else {
                    lappend file_items [encode_input_file $item]
                }
            }
            lappend fields "\"input_files\":[::json::write array {*}$file_items]"
        }
        set body "\{[join $fields ,]\}"
        return [api_request_json "/services/[path_id $service_id]/redeploy" "POST" $body $public_key $secret_key]
    }

    proc service_logs {service_id {lines ""} {public_key ""} {secret_key ""}} {
        set endpoint "/services/[path_id $service_id]/logs"
        if {$lines ne ""} {
            append endpoint "?lines=$lines"
        } else {
            append endpoint "?all=true"
        }
        return [api_request_json $endpoint "GET" "" $public_key $secret_key]
    }

    proc service_tail {service_id {public_key ""} {secret_key ""}} {
        set endpoint "/services/[path_id $service_id]/logs"
        return [api_request_json $endpoint "GET" "" $public_key $secret_key]
    }

    proc service_execute {service_id command {public_key ""} {secret_key ""} {return_terminal 0}} {
        set body [::json::write object command [::json::write string $command]]
        set result [api_request_json "/services/[path_id $service_id]/execute" "POST" $body $public_key $secret_key]
        # 202 Accepted: our command runs as a job; poll until it finishes
        if {![catch {dict size $result}] && [dict exists $result job_id]} {
            set job_id [dict get $result job_id]
            if {$job_id ne "" && $job_id ne "null" && ![dict exists $result stdout]} {
                return [wait_job [path_id $job_id "job id"] $public_key $secret_key $return_terminal]
            }
        }
        return $result
    }

    proc service_env_get {service_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/services/[path_id $service_id]/env" "GET" "" $public_key $secret_key]
    }

    proc service_env_set {service_id env_content {public_key ""} {secret_key ""}} {
        lassign [api_request "/services/[path_id $service_id]/env" "PUT" $env_content $public_key $secret_key {} "text/plain"] ncode response
        return [expr {$ncode >= 200 && $ncode < 300}]
    }

    proc service_env_delete {service_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/services/[path_id $service_id]/env" "DELETE" "" $public_key $secret_key]
    }

    proc service_env_export {service_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/services/[path_id $service_id]/env/export" "POST" "\{\}" $public_key $secret_key]
    }

    proc service_resize {service_id vcpu {public_key ""} {secret_key ""}} {
        if {![string is integer -strict $vcpu] || $vcpu <= 0} {
            error "Invalid vcpu: must be a positive integer"
        }
        set body "\{\"vcpu\":$vcpu\}"
        return [api_request_json "/services/[path_id $service_id]" "PATCH" $body $public_key $secret_key]
    }

    # ============================================================================
    # Snapshot Functions (9)
    # ============================================================================

    proc snapshot_list {{public_key ""} {secret_key ""}} {
        return [api_request_json "/snapshots" "GET" "" $public_key $secret_key]
    }

    proc snapshot_get {snapshot_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/snapshots/[path_id $snapshot_id]" "GET" "" $public_key $secret_key]
    }

    proc snapshot_session {session_id {name ""} {hot false} {public_key ""} {secret_key ""}} {
        set body "\{\}"
        if {$name ne "" || $hot} {
            set parts [list]
            if {$name ne ""} { lappend parts "\"name\":[::json::write string $name]" }
            if {$hot} { lappend parts "\"hot\":true" }
            set body "\{[join $parts ","]\}"
        }
        return [api_request_json "/sessions/[path_id $session_id]/snapshot" "POST" $body $public_key $secret_key]
    }

    proc snapshot_service {service_id {name ""} {hot false} {public_key ""} {secret_key ""}} {
        set body "\{\}"
        if {$name ne "" || $hot} {
            set parts [list]
            if {$name ne ""} { lappend parts "\"name\":[::json::write string $name]" }
            if {$hot} { lappend parts "\"hot\":true" }
            set body "\{[join $parts ","]\}"
        }
        return [api_request_json "/services/[path_id $service_id]/snapshot" "POST" $body $public_key $secret_key]
    }

    proc snapshot_restore {snapshot_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/snapshots/[path_id $snapshot_id]/restore" "POST" "\{\}" $public_key $secret_key]
    }

    proc snapshot_delete {snapshot_id {public_key ""} {secret_key ""}} {
        return [api_request_with_sudo "/snapshots/[path_id $snapshot_id]" "DELETE" "" $public_key $secret_key]
    }

    proc snapshot_lock {snapshot_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/snapshots/[path_id $snapshot_id]/lock" "POST" "\{\}" $public_key $secret_key]
    }

    proc snapshot_unlock {snapshot_id {public_key ""} {secret_key ""}} {
        return [api_request_with_sudo "/snapshots/[path_id $snapshot_id]/unlock" "POST" "\{\}" $public_key $secret_key]
    }

    proc snapshot_clone {snapshot_id {clone_type "session"} {name ""} {public_key ""} {secret_key ""} {ports ""} {shell ""}} {
        set parts [list "\"type\":[::json::write string $clone_type]"]
        if {$name ne ""} { lappend parts "\"name\":[::json::write string $name]" }
        if {$ports ne ""} {
            set ports_csv [validate_ports_csv $ports]
            lappend parts "\"ports\":\[$ports_csv\]"
        }
        if {$shell ne ""} { lappend parts "\"shell\":[::json::write string $shell]" }
        set body "\{[join $parts ","]\}"
        return [api_request_json "/snapshots/[path_id $snapshot_id]/clone" "POST" $body $public_key $secret_key]
    }

    # ============================================================================
    # Image Functions (13)
    # ============================================================================

    proc image_list {{filter ""} {public_key ""} {secret_key ""}} {
        set endpoint "/images"
        if {$filter ni {"" owned shared public}} {
            set_error "invalid image filter: must be owned, shared or public"
            error "invalid image filter: must be owned, shared or public"
        }
        if {$filter ne ""} {
            append endpoint "/[uri_escape $filter]"
        }
        return [api_request_json $endpoint "GET" "" $public_key $secret_key]
    }

    proc image_get {image_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/images/[path_id $image_id]" "GET" "" $public_key $secret_key]
    }

    proc image_publish {source_type source_id {name ""} {public_key ""} {secret_key ""} {description ""}} {
        path_id $source_id "source ID"
        set parts [list "\"source_type\":[::json::write string $source_type]" "\"source_id\":[::json::write string $source_id]"]
        if {$name ne ""} { lappend parts "\"name\":[::json::write string $name]" }
        if {$description ne ""} { lappend parts "\"description\":[::json::write string $description]" }
        set body "\{[join $parts ","]\}"
        return [api_request_json "/images" "POST" $body $public_key $secret_key]
    }

    proc image_delete {image_id {public_key ""} {secret_key ""}} {
        return [api_request_with_sudo "/images/[path_id $image_id]" "DELETE" "" $public_key $secret_key]
    }

    proc image_lock {image_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/images/[path_id $image_id]/lock" "POST" "\{\}" $public_key $secret_key]
    }

    proc image_unlock {image_id {public_key ""} {secret_key ""}} {
        return [api_request_with_sudo "/images/[path_id $image_id]/unlock" "POST" "\{\}" $public_key $secret_key]
    }

    proc image_set_visibility {image_id visibility {public_key ""} {secret_key ""}} {
        set body "\{\"visibility\":[::json::write string $visibility]\}"
        return [api_request_json "/images/[path_id $image_id]/visibility" "POST" $body $public_key $secret_key]
    }

    proc image_grant_access {image_id trusted_key {public_key ""} {secret_key ""}} {
        set body [::json::write object api_key [::json::write string $trusted_key]]
        return [api_request_json "/images/[path_id $image_id]/grant" "POST" $body $public_key $secret_key]
    }

    proc image_revoke_access {image_id trusted_key {public_key ""} {secret_key ""}} {
        set body [::json::write object api_key [::json::write string $trusted_key]]
        return [api_request_json "/images/[path_id $image_id]/revoke" "POST" $body $public_key $secret_key]
    }

    proc image_list_trusted {image_id {public_key ""} {secret_key ""}} {
        return [api_request_json "/images/[path_id $image_id]/trusted" "GET" "" $public_key $secret_key]
    }

    proc image_transfer {image_id to_key {public_key ""} {secret_key ""}} {
        set body "\{\"to_api_key\":[::json::write string $to_key]\}"
        return [api_request_with_sudo "/images/[path_id $image_id]/transfer" "POST" $body $public_key $secret_key]
    }

    proc image_spawn {image_id {name ""} {ports ""} {public_key ""} {secret_key ""}} {
        set parts [list]
        if {$name ne ""} { lappend parts "\"name\":[::json::write string $name]" }
        if {$ports ne ""} {
            set ports_csv [validate_ports_csv $ports]
            lappend parts "\"ports\":\[$ports_csv\]"
        }
        set body "\{[join $parts ","]\}"
        return [api_request_json "/images/[path_id $image_id]/spawn" "POST" $body $public_key $secret_key]
    }

    proc image_clone {image_id {name ""} {public_key ""} {secret_key ""}} {
        set body "\{\}"
        if {$name ne ""} {
            set body "\{\"name\":[::json::write string $name]\}"
        }
        return [api_request_json "/images/[path_id $image_id]/clone" "POST" $body $public_key $secret_key]
    }

    # ============================================================================
    # PaaS Logs Functions (2)
    # ============================================================================

    # Platform logs live on the portal: GET $PORTAL_BASE/logs/{source}[/stream]
    # (partner keys with log access). HMAC covers the path only: "ts:GET:/logs/api:".

    proc uri_escape {v} {
        set out ""
        foreach b [split [encoding convertto utf-8 $v] ""] {
            if {[string match {[A-Za-z0-9._~-]} $b]} {
                append out $b
            } else {
                binary scan $b cu n
                append out [format "%%%02X" $n]
            }
        }
        return $out
    }

    proc logs_query {args} {
        set q {}
        foreach {k v} $args {
            if {$v ne ""} { lappend q "$k=[uri_escape $v]" }
        }
        if {[llength $q] == 0} { return "" }
        return "?[join $q &]"
    }

    proc portal_headers {path public_key secret_key} {
        lassign [get_credentials $public_key $secret_key] pk sk
        set headers [list Authorization "Bearer $pk"]
        if {$sk ne ""} {
            set timestamp [clock seconds]
            lappend headers X-Timestamp $timestamp X-Signature [hmac_sign $sk "${timestamp}:GET:${path}:"]
        }
        return $headers
    }

    # Raw portal fetch: returns {ncode body}; raises on network errors.
    proc logs_fetch_raw {source lines since grep level public_key secret_key} {
        variable PORTAL_BASE
        set path "/logs/$source"
        set headers [portal_headers $path $public_key $secret_key]
        set url "${PORTAL_BASE}${path}[logs_query lines $lines since $since grep $grep level $level]"
        set token [::http::geturl $url -headers [clean_headers $headers] -timeout 120000 -binary 1]
        set status [::http::status $token]
        set ncode [::http::ncode $token]
        set body [encoding convertfrom utf-8 [::http::data $token]]
        ::http::cleanup $token
        if {$status ne "ok"} { error "request $status" }
        return [list $ncode $body]
    }

    # Library: fetch logs; returns the decoded dict (raises on non-200).
    proc logs_fetch {{source "all"} {lines 100} {since "5m"} {grep ""} {public_key ""} {secret_key ""} {level ""}} {
        lassign [logs_fetch_raw $source $lines $since $grep $level $public_key $secret_key] ncode body
        if {$ncode != 200} {
            set_error "API error ($ncode): $body"
            error "API error ($ncode): $body"
        }
        return [::json::json2dict $body]
    }

    proc print_log_row {src line} {
        if {$src ne ""} {
            puts [format "\033\[36m%-12s\033\[0m %s" $src $line]
        } else {
            puts $line
        }
        flush stdout
    }

    # Cursor path: a non-empty custom cursor_file (--cursor-file) is used
    # as-is, relative to CWD, and never consults HOME; "" falls back to our
    # default ~/.unsandbox/paas_log_cursor.
    proc log_cursor_path {{cursor_file ""}} {
        if {$cursor_file ne ""} { return $cursor_file }
        if {[unsandbox_dir] eq ""} { return "" }
        return [file join [unsandbox_dir] "paas_log_cursor"]
    }

    # open_private_read refuses symlinks before any read.
    proc read_log_cursor {{cursor_file ""}} {
        set path [log_cursor_path $cursor_file]
        if {$path eq ""} { return "" }
        if {[catch {set fh [open_private_read $path]}]} { return "" }
        set ts [string trim [gets $fh]]
        close $fh
        if {![string is digit -strict $ts] || $ts <= 0} { return "" }
        set ago [expr {[clock seconds] - $ts}]
        if {$ago < 5} { set ago 5 }
        return "${ago}s"
    }

    # Only our default ~/.unsandbox is created (0700); a custom cursor_file
    # never creates or chmods its parent directory.
    proc write_log_cursor {{cursor_file ""}} {
        if {$cursor_file eq ""} {
            set dir [unsandbox_dir]
            if {$dir eq ""} { return }
            catch {
                if {![file isdirectory $dir]} { file mkdir $dir; file attributes $dir -permissions 0700 }
            }
        }
        catch {
            write_private_atomic [log_cursor_path $cursor_file] "[clock seconds]\n"
        }
    }

    # SSE body handler: reads what arrived, emits complete events.
    proc stream_handler {cb sock token} {
        variable stream_buf
        variable stream_last
        variable stream_seen
        set data [read $sock]
        set stream_seen [clock seconds]
        if {[::http::ncode $token] != 200} { return [string length $data] }
        append stream_buf $data
        set stream_buf [string map {"\r\n" "\n"} $stream_buf]
        while {[set i [string first "\n\n" $stream_buf]] >= 0} {
            set event [string range $stream_buf 0 [expr {$i - 1}]]
            set stream_buf [string range $stream_buf [expr {$i + 2}] end]
            foreach line [split [encoding convertfrom utf-8 $event] "\n"] {
                if {![string match "data: *" $line]} continue
                set payload [string range $line 6 end]
                if {$payload eq ":keepalive"} continue
                set stream_last [clock seconds]
                if {![catch {::json::json2dict $payload} ev] && [string index [string trimleft $payload] 0] eq "\{"} {
                    if {[dict exists $ev line]} {
                        set src [expr {[dict exists $ev source] ? [dict get $ev source] : ""}]
                        {*}$cb $src [dict get $ev line]
                    }
                } else {
                    {*}$cb "" $payload
                }
            }
        }
        return [string length $data]
    }

    proc stream_watchdog {token} {
        variable stream_seen
        variable stream_watch
        if {[clock seconds] - $stream_seen > 120} {
            ::http::reset $token timeout
            return
        }
        set stream_watch [after 5000 [list ::Un::stream_watchdog $token]]
    }

    # Library + CLI: stream /logs/{source}/stream (SSE), reconnecting on drops
    # (2 s backoff doubling to 30 s, since=<gap>s). Returns 0 on stop, 1 on error.
    proc logs_stream {{source "all"} {grep ""} {level ""} {public_key ""} {secret_key ""} {callback ::Un::print_log_row} {cursor_file ""}} {
        variable PORTAL_BASE
        variable stream_buf
        variable stream_last 0
        variable stream_seen
        variable stream_watch
        set path "/logs/$source/stream"
        puts stderr "Streaming $source logs... (Ctrl+C to stop)"
        set delay 2; set reconnect 0
        while {1} {
            set since ""
            if {$reconnect && $stream_last > 0} {
                set gap [expr {[clock seconds] - $stream_last + 5}]
                if {$gap < 10} { set gap 10 }
                set since "${gap}s"
            }
            set url "${PORTAL_BASE}${path}[logs_query grep $grep level $level since $since]"
            set headers [portal_headers $path $public_key $secret_key]
            lappend headers Accept text/event-stream
            set stream_buf ""
            set stream_seen [clock seconds]
            set started [clock seconds]
            # HTTP/1.0 so the stream arrives unchunked, closed by the server.
            if {[catch {::http::geturl $url -headers [clean_headers $headers] -protocol 1.0 -binary 1 \
                    -handler [list ::Un::stream_handler $callback] -command ::Un::stream_done} token]} {
                puts stderr "Error: Stream error: $token"
                return 1
            }
            set stream_watch [after 5000 [list ::Un::stream_watchdog $token]]
            ::http::wait $token
            after cancel $stream_watch
            set status [::http::status $token]
            set ncode [::http::ncode $token]
            ::http::cleanup $token
            if {[clock seconds] - $started > 30} { set delay 2 }
            if {$ncode == 401 || $ncode == 403} {
                puts stderr "Error: HTTP $ncode (auth failed)"
                return 1
            }
            if {$ncode eq "" && $status eq "error"} {
                puts stderr "Error: Stream error: connection failed"
                return 1
            }
            if {$ncode == 200 || ($ncode ne "" && $ncode >= 500) || $status in {eof timeout error}} {
                after [expr {$delay * 1000}]
                set delay [expr {min($delay * 2, 30)}]
                set reconnect 1
                continue
            }
            break
        }
        write_log_cursor $cursor_file
        puts stderr "\nStream stopped."
        return 0
    }

    proc stream_done {token} {}

    proc paas_logs_help {} {
        set p "tclsh un.tcl"
        puts stderr "Usage: $p paas logs \[options\]

Fetch or stream PaaS production logs.

Sources:
  --all              All sources (default)
  --api              API server logs
  --portal           Portal server logs
  --pool NODE        Pool node logs (e.g., cammy, ai)
  --source SOURCE    Source string (api, portal, pool/cammy, all)

Options:
  --lines N, -n N    Number of lines (default: 100, max: 10000)
  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)
  --grep PATTERN     Filter log lines by pattern
  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
  --follow, -f       Follow logs in real-time (Ctrl+C to stop)
  --json             Output raw JSON response
  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
  -p KEY             Public key
  -k KEY             Secret key
  -h                 Show this help

Examples:
  $p paas logs                             # last 100 lines from all sources
  $p paas logs --api --lines 500           # last 500 API log lines
  $p paas logs --portal --grep error       # portal logs matching 'error'
  $p paas logs --pool cammy --since 1h     # cammy pool logs from last hour
  $p paas logs -l warning                  # warnings and above from all sources
  $p paas logs --follow                    # follow all logs in real-time
  $p paas logs --follow -l warning         # follow warnings+ in real-time

Requires a partner API key with log access enabled."
    }

    proc cmd_paas {args} {
        variable ACCOUNT_INDEX
        if {[llength $args] == 0} {
            puts stderr "Usage: tclsh un.tcl paas <command> \[options\]\n\nCommands:\n  logs    Fetch or stream production logs"
            puts stderr "\nRun 'tclsh un.tcl paas <command> -h' for help on a specific command."
            return 1
        }
        set sub [lindex $args 0]
        if {$sub ne "logs"} {
            puts stderr "Error: Unknown paas command '$sub'\nRun 'tclsh un.tcl paas' for available commands."
            return 1
        }
        set source all; set lines 100; set since ""; set since_explicit 0
        set grep ""; set level ""; set follow 0; set json 0; set help 0
        set pk ""; set sk ""; set cursor_file ""
        set n [llength $args]
        for {set i 1} {$i < $n} {incr i} {
            set a [lindex $args $i]
            set has [expr {$i + 1 < $n}]
            set next [lindex $args [expr {$i + 1}]]
            if {$a eq "-p" && $has} { set pk $next; incr i
            } elseif {$a eq "-k" && $has} { set sk $next; incr i
            } elseif {$a eq "--account" || [string match "--account=*" $a]} {
                if {$a eq "--account"} {
                    if {!$has} {
                        puts stderr "Error: --account requires a non-negative integer"
                        exit 1
                    }
                    set acct_val $next; incr i
                } else {
                    set acct_val [string range $a 10 end]
                }
                if {![string is integer -strict $acct_val] || $acct_val < 0 || [string match "-*" [string trim $acct_val]]} {
                    puts stderr "Error: --account requires a non-negative integer, got: $acct_val"
                    exit 1
                }
                set ACCOUNT_INDEX $acct_val
            } elseif {$a eq "--source" && $has} { set source $next; incr i
            } elseif {$a eq "--all"} { set source all
            } elseif {$a eq "--api"} { set source api
            } elseif {$a eq "--portal"} { set source portal
            } elseif {$a eq "--pool" && $has} { set source "pool/$next"; incr i
            } elseif {($a eq "--lines" || $a eq "-n") && $has} {
                incr i
                if {![regexp {^\s*([-+]?[0-9]+)} $next -> v]} { set v 0 }
                scan $v %d v
                set lines [expr {max(1, min(10000, $v))}]
            } elseif {$a eq "--since" && $has} { set since $next; set since_explicit 1; incr i
            } elseif {$a eq "--grep" && $has} { set grep $next; incr i
            } elseif {($a eq "--level" || $a eq "-l") && $has} { set level $next; incr i
            } elseif {$a eq "--follow" || $a eq "-f"} { set follow 1
            } elseif {$a eq "--json"} { set json 1
            } elseif {$a eq "--cursor-file" && $has} { set cursor_file $next; incr i
            } elseif {[string match "--cursor-file=*" $a]} { set cursor_file [string range $a 14 end]
            } elseif {$a eq "-h" || $a eq "--help"} { set help 1
            }
        }
        if {$help} { paas_logs_help; return 0 }
        if {[catch {get_credentials $pk $sk} creds] || [lindex $creds 0] eq ""} {
            puts stderr "Error: API credentials required."
            puts stderr "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or"
            puts stderr "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or"
            puts stderr "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key"
            return 1
        }
        if {!$since_explicit} {
            set since [read_log_cursor $cursor_file]
            if {$since eq ""} { set since 5m }
        }
        if {$follow} { return [logs_stream $source $grep $level $pk $sk ::Un::print_log_row $cursor_file] }

        if {[catch {logs_fetch_raw $source $lines $since $grep $level $pk $sk} r]} {
            puts stderr "Error: Network error fetching logs: $r"
            return 1
        }
        lassign $r ncode body
        if {$ncode != 200} {
            set err ""
            catch { set err [dict get [::json::json2dict $body] error] }
            puts stderr "Error: HTTP $ncode[expr {$err ne "" ? " — $err" : ""}]"
            return 1
        }
        write_log_cursor $cursor_file
        if {$json} { puts $body; return 0 }
        if {[catch {::json::json2dict $body} data] || ![dict exists $data lines]} {
            puts stderr "Error: Invalid response format"
            return 1
        }
        set is_all [dict exists $data sources]
        foreach l [dict get $data lines] {
            if {$is_all} {
                set src [expr {[dict exists $l source] ? [dict get $l source] : ""}]
                set ln [expr {[dict exists $l line] ? [dict get $l line] : ""}]
                print_log_row $src $ln
            } else {
                puts $l
            }
        }
        return 0
    }

    # ============================================================================
    # Key Validation
    # ============================================================================

    proc validate_keys {{public_key ""} {secret_key ""}} {
        lassign [validate_keys_raw $public_key $secret_key] ncode response
        if {$ncode == 200} {
            return [::json::json2dict $response]
        }
        set_error "Key validation failed ($ncode)"
        error "Key validation failed"
    }

    # POST /keys/validate; returns {http_code body} whatever the status.
    proc validate_keys_raw {{public_key ""} {secret_key ""}} {
        variable API_BASE

        lassign [get_credentials $public_key $secret_key] pk sk

        set headers [list Authorization "Bearer $pk" Content-Type "application/json"]

        if {$sk ne ""} {
            set timestamp [clock seconds]
            set sig_input "${timestamp}:POST:/keys/validate:"
            set signature [hmac_sign $sk $sig_input]
            lappend headers X-Timestamp $timestamp
            lappend headers X-Signature $signature
        }

        set token [::http::geturl "$API_BASE/keys/validate" -method POST -headers [clean_headers $headers] -timeout 30000]
        set ncode [::http::ncode $token]
        set response [::http::data $token]
        ::http::cleanup $token
        return [list $ncode $response]
    }

    # ============================================================================
    # CLI Commands
    # ============================================================================

    proc cmd_languages {args} {
        variable BLUE; variable RESET
        set json_output 0
        foreach arg $args {
            if {$arg eq "--json"} { set json_output 1 }
        }

        set langs [get_languages]

        if {$json_output} {
            puts $langs
        } else {
            foreach lang $langs {
                puts $lang
            }
        }
    }

    proc cmd_key {args} {
        variable GREEN; variable RED; variable YELLOW; variable PORTAL_BASE; variable RESET

        set buy_credit 0
        set rotate 0
        set otp_given 0
        set otp ""
        for {set i 0} {$i < [llength $args]} {incr i} {
            set arg [lindex $args $i]
            if {$arg eq "--buy-credit"} { set buy_credit 1 }
            if {$arg eq "--rotate"} { set rotate 1 }
            if {$arg eq "--otp" && $i + 1 < [llength $args]} {
                set otp_given 1
                set otp [lindex $args [incr i]]
            }
        }

        if {$rotate} {
            cmd_key_rotate $otp_given $otp
            return
        }

        if {[catch {get_credentials} creds]} {
            puts stderr "${RED}Error: no credentials found${RESET}"
            exit 3
        }
        set pk [lindex $creds 0]

        if {$buy_credit} {
            set url "$PORTAL_BASE/buy-credit?key=$pk"
            puts "Opening buy credit page in browser..."
            puts "If browser doesn't open, visit: $url"
            if {[regexp {^https?://[^\s\x00-\x1f\x7f]+$} $url]} {
                catch {exec -- xdg-open $url >/dev/null 2>/dev/null}
            } else {
                puts stderr "${RED}Error: refusing to open unsafe URL${RESET}"
            }
            return
        }

        if {[catch {validate_keys_raw} raw]} {
            puts stderr "${RED}Error: $raw${RESET}"
            exit 1
        }
        lassign $raw ncode response
        set result {}
        catch {set result [::json::json2dict $response]}

        if {$ncode == 200} {
            if {[dict exists $result status]} {
                set state [dict get $result status]
            } elseif {[dict exists $result valid] && [dict get $result valid]} {
                set state active
            } else {
                set state invalid
            }
            set reason "status $state"
        } elseif {$ncode == 401} {
            set reason unauthorized
            if {[dict exists $result error]} { set reason [dict get $result error] }
            switch -exact -- $reason {
                :expired - expired { set state expired }
                :suspended - suspended { set state suspended }
                default { set state invalid }
            }
        } elseif {$ncode == 402 || $ncode == 403 || $ncode == 429} {
            puts stderr "${RED}Error: [describe_http_error $ncode $response]${RESET}"
            exit 4
        } else {
            set msg ""
            if {[dict exists $result error]} { set msg " [dict get $result error]" } elseif {[dict exists $result message]} { set msg " [dict get $result message]" }
            puts stderr "${RED}Error: HTTP $ncode$msg${RESET}"
            exit 4
        }

        switch -exact -- $state {
            active {}
            expired {
                puts "${RED}Expired${RESET}"
                puts "Public Key: $pk"
                puts "${YELLOW}To buy credit: Visit $PORTAL_BASE/buy-credit?key=$pk${RESET}"
                exit 3
            }
            suspended {
                puts "${RED}Suspended${RESET}"
                puts "Public Key: $pk"
                exit 3
            }
            default {
                puts "${RED}Invalid${RESET}"
                puts "Public Key: $pk"
                puts "Reason: $reason"
                exit 3
            }
        }

        # Billing (ticket #155): billing, else derived from deprecated tier
        # (-1 free, 0 demo, other credit). Tier itself is never printed.
        set billing "N/A"; set concurrency "N/A"; set credit ""
        set status "N/A"; set expires "N/A"; set remaining "N/A"
        if {[dict exists $result billing] && [dict get $result billing] ni {"" null}} {
            set billing [dict get $result billing]
        } elseif {[dict exists $result tier] && [string is integer -strict [dict get $result tier]]} {
            set t [dict get $result tier]
            set billing [expr {$t == -1 ? "free" : $t == 0 ? "demo" : "credit"}]
        }
        if {[dict exists $result concurrency] && [dict get $result concurrency] ne "null"} {
            set concurrency [dict get $result concurrency]
        }
        if {[dict exists $result credit_balance_usd] && [dict get $result credit_balance_usd] ne "null"} {
            set credit [dict get $result credit_balance_usd]
        }
        if {[dict exists $result status]} { set status [dict get $result status] }
        if {[dict exists $result valid_through] && [string is double -strict [dict get $result valid_through]]} {
            set secs [expr {wide([dict get $result valid_through]) / 1000}]
            set expires [clock format $secs -format "%Y-%m-%dT%H:%M:%SZ" -gmt 1]
            set left [expr {$secs - [clock seconds]}]
            if {$left <= 0} {
                set remaining "expired"
            } else {
                set remaining "[expr {$left / 86400}]d [expr {$left % 86400 / 3600}]h [expr {$left % 3600 / 60}]m"
            }
        }

        puts "${GREEN}Valid${RESET}"
        puts "Public Key: $pk"
        puts "Billing: $billing"
        puts "Concurrency: $concurrency"
        if {$billing eq "credit" && $credit ne ""} { puts "Credit: \$$credit" }
        puts "Status: $status"
        puts "Expires: $expires"
        puts "Time Remaining: $remaining"
    }

    proc require_arg {args_list idx flag} {
        variable RED; variable RESET
        if {$idx >= [llength $args_list]} {
            puts stderr "${RED}Error: $flag requires a value${RESET}"
            exit 1
        }
        return [lindex $args_list $idx]
    }

    proc cmd_session {args} {
        variable GREEN; variable RED; variable RESET; variable TARGET_OS
        set action ""
        set target ""
        set snap_name ""
        set hot false
        set vcpu ""
        set shell ""
        set network ""
        set multiplexer ""
        set input_files {}

        for {set i 0} {$i < [llength $args]} {incr i} {
            set arg [lindex $args $i]
            switch -exact -- $arg {
                --list - -l { set action "list" }
                --shell {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --shell requires a shell name${RESET}"
                        exit 1
                    }
                    incr i
                    set shell [lindex $args $i]
                }
                --tmux { set multiplexer "tmux" }
                --screen { set multiplexer "screen" }
                -n - --network {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: $arg requires a network mode${RESET}"
                        exit 1
                    }
                    incr i
                    set network [lindex $args $i]
                }
                --snapshot { set action "snapshot"; incr i; set target [require_arg $args $i $arg] }
                --snapshot-name { incr i; set snap_name [require_arg $args $i $arg] }
                --hot { set hot true }
                --info { set action "info"; incr i; set target [require_arg $args $i $arg] }
                --kill { set action "kill"; incr i; set target [require_arg $args $i $arg] }
                --freeze { set action "freeze"; incr i; set target [require_arg $args $i $arg] }
                --unfreeze { set action "unfreeze"; incr i; set target [require_arg $args $i $arg] }
                --boost {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --boost requires a session ID${RESET}"
                        exit 1
                    }
                    set action "boost"; incr i; set target [lindex $args $i]
                }
                --unboost {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --unboost requires a session ID${RESET}"
                        exit 1
                    }
                    set action "unboost"; incr i; set target [lindex $args $i]
                }
                -v - --vcpu {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: $arg requires an integer 1-8${RESET}"
                        exit 1
                    }
                    incr i
                    set val [lindex $args $i]
                    if {![string is integer -strict $val] || $val < 1 || $val > 8} {
                        puts stderr "${RED}Error: $arg requires an integer 1-8, got: $val${RESET}"
                        exit 1
                    }
                    set vcpu $val
                }
                -f - --file {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: $arg requires a file path${RESET}"
                        exit 1
                    }
                    incr i
                    set fpath [lindex $args $i]
                    if {[catch {encode_input_file $fpath} encoded]} {
                        puts stderr "${RED}Error: Failed to read input file '$fpath': $encoded${RESET}"
                        exit 1
                    }
                    lappend input_files $encoded
                }
            }
        }

        switch -exact -- $action {
            list {
                set result [session_list]
                if {[dict exists $result sessions]} {
                    foreach s [dict get $result sessions] {
                        puts "[dict get $s id]\t[dict get $s shell]\t[dict get $s status]\t[dict get $s created_at]"
                    }
                }
            }
            info { puts [session_get $target] }
            kill {
                session_destroy $target
                puts "${GREEN}Session terminated: $target${RESET}"
            }
            freeze {
                session_freeze $target
                puts "${GREEN}Session frozen: $target${RESET}"
            }
            unfreeze {
                session_unfreeze $target
                puts "${GREEN}Session unfreezing: $target${RESET}"
            }
            boost {
                set boost_vcpu [expr {$vcpu ne "" ? $vcpu : 2}]
                session_boost $target $boost_vcpu
                puts "${GREEN}Session boosted: $target${RESET}"
            }
            unboost {
                session_unboost $target
                puts "${GREEN}Session unboosted: $target${RESET}"
            }
            snapshot {
                set result [snapshot_session $target $snap_name $hot]
                puts "${GREEN}Snapshot created${RESET}"
                puts $result
            }
            default {
                if {$shell ne "" || $multiplexer ne ""} {
                    set effective_shell [expr {$shell ne "" ? $shell : "bash"}]
                    set result [session_create $effective_shell $network $vcpu "" "" $TARGET_OS $input_files $multiplexer]
                    puts "${GREEN}Session created${RESET}"
                    puts $result
                } else {
                    puts stderr "Usage: un.tcl session --list|--shell SHELL \[--tmux|--screen\] \[--vcpu N\] \[--network M\] \[-f FILE\]|--info ID|--kill ID|--freeze ID|--unfreeze ID|--boost ID \[--vcpu N\]|--unboost ID|--snapshot ID \[--snapshot-name NAME\] \[--hot\]"
                    exit 1
                }
            }
        }
    }

    proc cmd_service {args} {
        variable GREEN; variable RED; variable RESET
        set action ""
        set target ""
        set name ""
        set ports ""
        set ports_set 0
        set domains ""
        set domains_set 0
        set no_start 0
        set as_json 0
        set cron_schedule ""
        set cron_command ""
        set max_unattended ""
        set max_unattended_set 0
        set exclusive_count 0
        set service_type ""
        set bootstrap ""
        set bootstrap_file ""
        set bootstrap_content ""
        set snap_name ""
        set hot false
        set svc_vcpu ""
        set exec_cmd ""
        set dump_bootstrap_file ""
        set dump_file ""
        set env_pairs [dict create]
        set env_file ""
        set env_file_content ""
        set network_mode ""
        set input_files {}
        set unfreeze_on_demand ""
        set uod_enabled ""
        set sfp_enabled ""

        for {set i 0} {$i < [llength $args]} {incr i} {
            set arg [lindex $args $i]
            switch -exact -- $arg {
                --list - -l { set action "list" }
                --snapshot { set action "snapshot"; incr i; set target [require_arg $args $i $arg] }
                --snapshot-name { incr i; set snap_name [require_arg $args $i $arg] }
                --hot { set hot true }
                --info { set action "info"; incr i; set target [require_arg $args $i $arg] }
                --destroy { set action "destroy"; incr i; set target [require_arg $args $i $arg] }
                --redeploy { set action "redeploy"; incr i; set target [require_arg $args $i $arg] }
                --freeze { set action "freeze"; incr i; set target [require_arg $args $i $arg] }
                --unfreeze { set action "unfreeze"; incr i; set target [require_arg $args $i $arg] }
                --lock { set action "lock"; incr i; set target [require_arg $args $i $arg] }
                --unlock { set action "unlock"; incr i; set target [require_arg $args $i $arg] }
                --add-domain {
                    incr i
                    set id [require_arg $args $i $arg]
                    if {$id eq "" || [string index $id 0] eq "-"} {
                        puts stderr "${RED}Error: --add-domain requires a service ID${RESET}"
                        exit 1
                    }
                    set action "add-domain"
                    set target $id
                }
                --remove-domain {
                    incr i
                    set id [require_arg $args $i $arg]
                    if {$id eq "" || [string index $id 0] eq "-"} {
                        puts stderr "${RED}Error: --remove-domain requires a service ID${RESET}"
                        exit 1
                    }
                    set action "remove-domain"
                    set target $id
                }
                --set-domains {
                    incr i
                    set id [require_arg $args $i $arg]
                    if {$id eq "" || [string index $id 0] eq "-"} {
                        puts stderr "${RED}Error: --set-domains requires a service ID${RESET}"
                        exit 1
                    }
                    set action "set-domains"
                    set target $id
                }
                --logs { set action "logs"; incr i; set target [require_arg $args $i $arg] }
                --tail { set action "tail"; incr i; set target [require_arg $args $i $arg] }
                --execute {
                    if {$i + 2 >= [llength $args]} {
                        puts stderr "${RED}Error: --execute requires service ID and command${RESET}"
                        exit 1
                    }
                    set action "execute"
                    incr i
                    set target [lindex $args $i]
                    incr i
                    set exec_cmd [lindex $args $i]
                }
                --dump-bootstrap {
                    incr i
                    set id [require_arg $args $i $arg]
                    if {$id eq ""} {
                        puts stderr "${RED}Error: --dump-bootstrap requires a service ID${RESET}"
                        exit 1
                    }
                    set action "dump-bootstrap"
                    set target $id
                    if {$i + 1 < [llength $args]} {
                        set next_arg [lindex $args [expr {$i + 1}]]
                        if {$next_arg ne "" && [string index $next_arg 0] ne "-"} {
                            incr i
                            set dump_bootstrap_file $next_arg
                        }
                    }
                }
                --dump-file {
                    incr i
                    set df [require_arg $args $i $arg]
                    if {$df eq ""} {
                        puts stderr "${RED}Error: --dump-file requires a file path${RESET}"
                        exit 1
                    }
                    set dump_file $df
                }
                --resize { set action "resize"; incr i; set target [require_arg $args $i $arg] }
                --vcpu - -v {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: $arg requires an integer 1-8${RESET}"
                        exit 1
                    }
                    incr i
                    set val [lindex $args $i]
                    if {![string is integer -strict $val] || $val < 1 || $val > 8} {
                        puts stderr "${RED}Error: $arg requires an integer 1-8, got: $val${RESET}"
                        exit 1
                    }
                    set svc_vcpu $val
                }
                -e - --env {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: $arg requires KEY=VAL${RESET}"
                        exit 1
                    }
                    incr i
                    set pair [lindex $args $i]
                    set eq [string first "=" $pair]
                    if {$eq < 1} {
                        puts stderr "${RED}Error: Invalid env format '$pair' (expected KEY=VAL)${RESET}"
                        exit 1
                    }
                    dict set env_pairs [string range $pair 0 [expr {$eq - 1}]] [string range $pair [expr {$eq + 1}] end]
                }
                --env-file {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --env-file requires a file path${RESET}"
                        exit 1
                    }
                    incr i
                    set env_file [lindex $args $i]
                }
                -n - --network {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: $arg requires a network mode${RESET}"
                        exit 1
                    }
                    incr i
                    set network_mode [lindex $args $i]
                }
                -f {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: -f requires a file path${RESET}"
                        exit 1
                    }
                    incr i
                    set fpath [lindex $args $i]
                    if {[catch {encode_input_file $fpath} encoded]} {
                        puts stderr "${RED}Error: Failed to read input file '$fpath': $encoded${RESET}"
                        exit 1
                    }
                    lappend input_files $encoded
                }
                --name { incr i; set name [require_arg $args $i $arg] }
                --ports { incr i; set ports [require_arg $args $i $arg]; set ports_set 1 }
                --domains { incr i; set domains [require_arg $args $i $arg]; set domains_set 1 }
                --type { incr i; set service_type [require_arg $args $i $arg] }
                --bootstrap { incr i; set bootstrap [require_arg $args $i $arg] }
                --bootstrap-file { incr i; set bootstrap_file [require_arg $args $i $arg] }
                --unfreeze-on-demand { set unfreeze_on_demand "true" }
                --set-unfreeze-on-demand {
                    if {$i + 2 >= [llength $args]} {
                        puts stderr "${RED}Error: --set-unfreeze-on-demand requires service ID and true|false${RESET}"
                        exit 1
                    }
                    incr i
                    set svc_id [lindex $args $i]
                    incr i
                    set raw_val [lindex $args $i]
                    if {$svc_id eq "" || $raw_val eq ""} {
                        puts stderr "${RED}Error: --set-unfreeze-on-demand requires service ID and true|false${RESET}"
                        exit 1
                    }
                    set lower_val [string tolower $raw_val]
                    if {$lower_val eq "true" || $lower_val eq "1"} {
                        set uod_enabled "true"
                    } elseif {$lower_val eq "false" || $lower_val eq "0"} {
                        set uod_enabled "false"
                    } else {
                        puts stderr "${RED}Error: --set-unfreeze-on-demand requires true/false or 1/0, got: $raw_val${RESET}"
                        exit 1
                    }
                    set action "set-unfreeze-on-demand"
                    set target $svc_id
                }
                --show-freeze-page - --no-show-freeze-page - --auto-unfreeze - --no-auto-unfreeze {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: $arg requires a service ID${RESET}"
                        exit 1
                    }
                    incr i
                    set svc_id [lindex $args $i]
                    if {$svc_id eq ""} {
                        puts stderr "${RED}Error: $arg requires a service ID${RESET}"
                        exit 1
                    }
                    set target $svc_id
                    if {$arg eq "--show-freeze-page"} {
                        set action "set-show-freeze-page"
                        set sfp_enabled "true"
                    } elseif {$arg eq "--no-show-freeze-page"} {
                        set action "set-show-freeze-page"
                        set sfp_enabled "false"
                    } elseif {$arg eq "--auto-unfreeze"} {
                        set action "set-unfreeze-on-demand"
                        set uod_enabled "true"
                    } else {
                        set action "set-unfreeze-on-demand"
                        set uod_enabled "false"
                    }
                }
                --fork {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --fork requires a service ID${RESET}"
                        exit 1
                    }
                    incr i
                    set svc_id [lindex $args $i]
                    if {$svc_id eq "" || [string index $svc_id 0] eq "-"} {
                        puts stderr "${RED}Error: --fork requires a service ID${RESET}"
                        exit 1
                    }
                    incr exclusive_count
                    set action "fork"
                    set target $svc_id
                }
                --cron {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --cron requires a service ID${RESET}"
                        exit 1
                    }
                    incr i
                    set svc_id [lindex $args $i]
                    if {$svc_id eq "" || [string index $svc_id 0] eq "-"} {
                        puts stderr "${RED}Error: --cron requires a service ID${RESET}"
                        exit 1
                    }
                    incr exclusive_count
                    set action "cron-get"
                    set target $svc_id
                }
                --cron-set {
                    if {$i + 3 >= [llength $args]} {
                        puts stderr "${RED}Error: --cron-set requires <service_id> <schedule> <command>${RESET}"
                        exit 1
                    }
                    set svc_id [lindex $args [expr {$i + 1}]]
                    set sched [lindex $args [expr {$i + 2}]]
                    set cmd [lindex $args [expr {$i + 3}]]
                    if {$svc_id eq "" || [string index $svc_id 0] eq "-"} {
                        puts stderr "${RED}Error: --cron-set requires <service_id> <schedule> <command>${RESET}"
                        exit 1
                    }
                    if {[string trim $sched] eq ""} {
                        puts stderr "${RED}Error: --cron-set schedule must not be empty${RESET}"
                        exit 1
                    }
                    if {[string trim $cmd] eq ""} {
                        puts stderr "${RED}Error: --cron-set command must not be empty${RESET}"
                        exit 1
                    }
                    incr i 3
                    incr exclusive_count
                    set action "cron-set"
                    set target $svc_id
                    set cron_schedule $sched
                    set cron_command $cmd
                }
                --cron-sync {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --cron-sync requires a service ID${RESET}"
                        exit 1
                    }
                    incr i
                    set svc_id [lindex $args $i]
                    if {$svc_id eq "" || [string index $svc_id 0] eq "-"} {
                        puts stderr "${RED}Error: --cron-sync requires a service ID${RESET}"
                        exit 1
                    }
                    incr exclusive_count
                    set action "cron-sync"
                    set target $svc_id
                }
                --cron-clear {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --cron-clear requires a service ID${RESET}"
                        exit 1
                    }
                    incr i
                    set svc_id [lindex $args $i]
                    if {$svc_id eq "" || [string index $svc_id 0] eq "-"} {
                        puts stderr "${RED}Error: --cron-clear requires a service ID${RESET}"
                        exit 1
                    }
                    incr exclusive_count
                    set action "cron-clear"
                    set target $svc_id
                }
                --max-unattended {
                    if {$i + 1 >= [llength $args]} {
                        puts stderr "${RED}Error: --max-unattended requires an integer 1-100${RESET}"
                        exit 1
                    }
                    incr i
                    set raw_mu [lindex $args $i]
                    if {[catch {set max_unattended [validate_max_unattended $raw_mu]} err]} {
                        puts stderr "${RED}Error: $err${RESET}"
                        exit 1
                    }
                    set max_unattended_set 1
                }
                --no-start { set no_start 1 }
                --json { set as_json 1 }
            }
        }

        if {$exclusive_count > 1} {
            puts stderr "${RED}Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified${RESET}"
            exit 1
        }

        if {$no_start && $action ne "fork"} {
            puts stderr "${RED}Error: --no-start applies to --fork${RESET}"
            exit 1
        }

        if {$max_unattended_set && $action ne "cron-set" && $action ne "cron-sync"} {
            puts stderr "${RED}Error: --max-unattended applies only to --cron-set or --cron-sync${RESET}"
            exit 1
        }

        if {$bootstrap_file ne ""} {
            if {[catch {
                set fh [open $bootstrap_file r]
                fconfigure $fh -encoding utf-8
                set bootstrap_content [read $fh]
                close $fh
            } err]} {
                puts stderr "${RED}Error: cannot read bootstrap file: $bootstrap_file${RESET}"
                exit 1
            }
        }
        if {$env_file ne ""} {
            if {[catch {
                set fh [open $env_file r]
                fconfigure $fh -encoding utf-8
                set env_file_content [read $fh]
                close $fh
            } err]} {
                puts stderr "${RED}Error: cannot read env file: $env_file${RESET}"
                exit 1
            }
        }

        switch -exact -- $action {
            list {
                set result [service_list]
                if {[dict exists $result services]} {
                    foreach s [dict get $result services] {
                        puts "[dict get $s id]\t[dict get $s name]\t[dict get $s status]"
                    }
                }
            }
            info { puts [service_get $target] }
            destroy {
                service_destroy $target
                puts "${GREEN}Service destroyed: $target${RESET}"
            }
            redeploy {
                service_redeploy $target $bootstrap "" "" $bootstrap_content $input_files
                puts "${GREEN}Service redeploying: $target${RESET}"
            }
            freeze {
                service_freeze $target
                puts "${GREEN}Service frozen: $target${RESET}"
            }
            unfreeze {
                service_unfreeze $target
                puts "${GREEN}Service unfreezing: $target${RESET}"
            }
            lock {
                service_lock $target
                puts "${GREEN}Service locked: $target${RESET}"
            }
            unlock {
                service_unlock $target
                puts "${GREEN}Service unlocked: $target${RESET}"
            }
            add-domain {
                if {!$domains_set} {
                    puts stderr "${RED}Error: --domains required with --add-domain${RESET}"
                    exit 1
                }
                set dom_list {}
                foreach d [split $domains ","] {
                    set d [string trim $d]
                    if {$d ne ""} { lappend dom_list $d }
                }
                if {[llength $dom_list] == 0} {
                    puts stderr "${RED}Error: --domains must specify at least one domain with --add-domain${RESET}"
                    exit 1
                }
                set result [service_update_domains $target $dom_list "add"]
                puts "${GREEN}Domains added to $target${RESET}"
                if {![catch {dict exists $result custom_domains} has] && $has} {
                    puts "Domains: [join [dict get $result custom_domains] {, }]"
                }
            }
            remove-domain {
                if {!$domains_set} {
                    puts stderr "${RED}Error: --domains required with --remove-domain${RESET}"
                    exit 1
                }
                set dom_list {}
                foreach d [split $domains ","] {
                    set d [string trim $d]
                    if {$d ne ""} { lappend dom_list $d }
                }
                if {[llength $dom_list] == 0} {
                    puts stderr "${RED}Error: --domains must specify at least one domain with --remove-domain${RESET}"
                    exit 1
                }
                set result [service_update_domains $target $dom_list "remove"]
                puts "${GREEN}Domains removed from $target${RESET}"
                if {![catch {dict exists $result custom_domains} has] && $has} {
                    puts "Domains: [join [dict get $result custom_domains] {, }]"
                }
            }
            set-domains {
                if {!$domains_set} {
                    puts stderr "${RED}Error: --domains required with --set-domains${RESET}"
                    exit 1
                }
                set dom_list {}
                foreach d [split $domains ","] {
                    set d [string trim $d]
                    if {$d ne ""} { lappend dom_list $d }
                }
                set result [service_update_domains $target $dom_list "custom_domains"]
                puts "${GREEN}Domains set for $target${RESET}"
                if {![catch {dict exists $result custom_domains} has] && $has} {
                    puts "Domains: [join [dict get $result custom_domains] {, }]"
                }
            }
            logs {
                set result [service_logs $target]
                if {[dict exists $result log]} {
                    puts [dict get $result log]
                } elseif {[dict exists $result logs]} {
                    puts [dict get $result logs]
                }
            }
            tail {
                set result [service_tail $target]
                if {[dict exists $result log]} {
                    puts [dict get $result log]
                } elseif {[dict exists $result logs]} {
                    puts [dict get $result logs]
                }
            }
            execute {
                if {$target eq "" || $exec_cmd eq ""} {
                    puts stderr "${RED}Error: --execute requires service ID and command${RESET}"
                    exit 1
                }
                set result [service_execute $target $exec_cmd "" "" 1]
                if {![catch {dict size $result}] && (![dict exists $result stdout] || [dict get $result stdout] eq "null") && [dict exists $result result]} {
                    set nested [dict get $result result]
                    if {![catch {dict size $nested} n] && $n > 0} {
                        set keep_status ""
                        if {[dict exists $result status]} { set keep_status [dict get $result status] }
                        set result [dict merge $result $nested]
                        if {$keep_status ne ""} { dict set result status $keep_status }
                    }
                }
                if {![catch {dict size $result}]} {
                    if {[dict exists $result stdout] && [dict get $result stdout] ne "" && [dict get $result stdout] ne "null"} {
                        puts -nonewline [dict get $result stdout]
                    }
                    if {[dict exists $result stderr] && [dict get $result stderr] ne "" && [dict get $result stderr] ne "null"} {
                        puts -nonewline stderr [dict get $result stderr]
                    }
                    if {[dict exists $result status] && [dict get $result status] in {failed timeout cancelled}} {
                        puts stderr "${RED}Error: job [dict get $result status]${RESET}"
                    }
                    set rc [exec_exit_code $result]
                    if {$rc != 0} {
                        exit $rc
                    }
                } else {
                    puts stderr "${RED}Error: unexpected execute response${RESET}"
                    exit 1
                }
            }
            dump-bootstrap {
                if {[catch {path_id $target "service id"} svc_id]} {
                    puts stderr "${RED}Error: $svc_id${RESET}"
                    exit 1
                }
                puts stderr "Fetching bootstrap script from $svc_id..."
                if {[catch {service_execute $svc_id "cat /tmp/bootstrap.sh" "" "" 1} exec_result]} {
                    puts stderr "${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}"
                    exit 1
                }
                if {![catch {dict size $exec_result}] && (![dict exists $exec_result stdout] || [dict get $exec_result stdout] eq "null") && [dict exists $exec_result result]} {
                    set nested [dict get $exec_result result]
                    if {![catch {dict size $nested} n] && $n > 0} {
                        set keep_status ""
                        if {[dict exists $exec_result status]} { set keep_status [dict get $exec_result status] }
                        set exec_result [dict merge $exec_result $nested]
                        if {$keep_status ne ""} { dict set exec_result status $keep_status }
                    }
                }
                set ok 0
                set bootstrap ""
                if {![catch {dict size $exec_result}]} {
                    set status ""
                    if {[dict exists $exec_result status]} { set status [dict get $exec_result status] }
                    set rc [exec_exit_code $exec_result]
                    if {$status ni {failed timeout cancelled} && $rc == 0 && [dict exists $exec_result stdout]} {
                        set bootstrap [dict get $exec_result stdout]
                        if {$bootstrap ne "" && $bootstrap ne "null"} {
                            set ok 1
                        }
                    }
                }
                if {!$ok} {
                    puts stderr "${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}"
                    exit 1
                }
                set out_file [expr {$dump_file ne "" ? $dump_file : $dump_bootstrap_file}]
                if {$out_file ne ""} {
                    if {[catch {write_private_atomic $out_file [encoding convertto utf-8 $bootstrap] binary 0700} err]} {
                        puts stderr "${RED}Error: Could not write to $out_file: $err${RESET}"
                        exit 1
                    }
                    puts "Bootstrap saved to $out_file"
                } else {
                    puts -nonewline $bootstrap
                }
            }
            resize {
                if {$svc_vcpu eq ""} {
                    puts stderr "${RED}Error: --resize requires --vcpu N (1-8)${RESET}"
                    exit 1
                }
                if {![string is integer -strict $svc_vcpu] || $svc_vcpu < 1 || $svc_vcpu > 8} {
                    puts stderr "${RED}Error: --vcpu must be between 1 and 8, got: $svc_vcpu${RESET}"
                    exit 1
                }
                service_resize $target $svc_vcpu
                puts "${GREEN}Service resized to $svc_vcpu vCPU, [expr {$svc_vcpu * 2}] GB RAM: $target${RESET}"
            }
            set-unfreeze-on-demand {
                service_set_unfreeze_on_demand $target $uod_enabled
                puts "${GREEN}Service unfreeze_on_demand set to $uod_enabled: $target${RESET}"
            }
            set-show-freeze-page {
                service_set_show_freeze_page $target $sfp_enabled
                puts "${GREEN}Service show_freeze_page set to $sfp_enabled: $target${RESET}"
            }
            fork {
                if {$ports_set} {
                    validate_ports_csv $ports
                }
                if {$network_mode ne "" && $network_mode ne "zerotrust" && $network_mode ne "semitrusted"} {
                    puts stderr "${RED}Error: invalid --network '$network_mode' (expected zerotrust or semitrusted)${RESET}"
                    exit 1
                }
                set start_arg [expr {$no_start ? "false" : ""}]
                if {$as_json} {
                    puts [service_fork $target $name $ports $svc_vcpu $network_mode $start_arg "" "" 1]
                } else {
                    set result [service_fork $target $name $ports $svc_vcpu $network_mode $start_arg]
                    set new_id ""
                    if {[dict exists $result id]} {
                        set new_id [dict get $result id]
                    } elseif {[dict exists $result service_id]} {
                        set new_id [dict get $result service_id]
                    }
                    puts "${GREEN}Service forked: $new_id${RESET}"
                    if {[dict exists $result name]} { puts "Name: [dict get $result name]" }
                    if {[dict exists $result forked_from]} { puts "Forked from: [dict get $result forked_from]" }
                    if {[dict exists $result url]} { puts "URL: [dict get $result url]" }
                    if {[dict exists $result status]} { puts "Status: [dict get $result status]" }
                }
            }
            cron-get {
                if {$as_json} {
                    puts [service_cron_get $target "" "" 1]
                } else {
                    set result [service_cron_get $target]
                    if {[dict exists $result entries]} {
                        set entries [dict get $result entries]
                        if {[llength $entries] == 0} {
                            puts "No cron entries configured for service: $target"
                        } else {
                            foreach e $entries {
                                set sched [expr {[dict exists $e schedule] ? [dict get $e schedule] : ""}]
                                set cmd [expr {[dict exists $e command] ? [dict get $e command] : ""}]
                                puts "  $sched  $cmd"
                            }
                        }
                    } else {
                        puts $result
                    }
                }
            }
            cron-set {
                if {$as_json} {
                    puts [service_cron_set $target $cron_schedule $cron_command $max_unattended "" "" 1]
                } else {
                    service_cron_set $target $cron_schedule $cron_command $max_unattended
                    puts "${GREEN}Cron schedule updated: $target${RESET}"
                }
            }
            cron-sync {
                if {$as_json} {
                    puts [service_cron_sync $target $max_unattended "" "" 1]
                } else {
                    service_cron_sync $target $max_unattended
                    puts "${GREEN}Crontab synced: $target${RESET}"
                }
            }
            cron-clear {
                if {$as_json} {
                    puts [service_cron_clear $target "" "" 1]
                } else {
                    service_cron_clear $target
                    puts "${GREEN}Cron schedule cleared: $target${RESET}"
                }
            }
            snapshot {
                set result [snapshot_service $target $snap_name $hot]
                puts "${GREEN}Snapshot created${RESET}"
                puts $result
            }
            default {
                if {$name ne ""} {
                    if {$svc_vcpu ne "" && (![string is integer -strict $svc_vcpu] || $svc_vcpu < 1 || $svc_vcpu > 8)} {
                        puts stderr "${RED}Error: --vcpu must be between 1 and 8, got: $svc_vcpu${RESET}"
                        exit 1
                    }
                    set result [service_create $name $ports $bootstrap "" "" "" $domains $service_type $bootstrap_content $svc_vcpu $env_pairs $env_file_content $network_mode $input_files $unfreeze_on_demand]
                    puts "${GREEN}Service created${RESET}"
                    puts $result
                } else {
                    puts stderr "Usage: un.tcl service --list|--info ID|--destroy ID|--add-domain ID --domains D|--remove-domain ID --domains D|--set-domains ID --domains D|--logs ID|--tail ID|--redeploy ID \[--bootstrap CMD\] \[--bootstrap-file FILE\] \[-f FILE\]|--execute ID CMD|--dump-bootstrap ID \[FILE\] \[--dump-file FILE\]|--resize ID -v N|--set-unfreeze-on-demand ID true|false|--show-freeze-page ID|--no-show-freeze-page ID|--auto-unfreeze ID|--no-auto-unfreeze ID|--fork ID \[--name NAME\] \[--ports P\] \[-v N\] \[-n MODE\] \[--no-start\] \[--json\]|--cron ID \[--json\]|--cron-set ID SCHEDULE COMMAND \[--max-unattended N\] \[--json\]|--cron-sync ID \[--max-unattended N\] \[--json\]|--cron-clear ID \[--json\]|--snapshot ID \[--snapshot-name NAME\] \[--hot\]|--name NAME \[--ports P\] \[--domains D\] \[--type T\] \[--vcpu N\] \[-n MODE\] \[--unfreeze-on-demand\] \[-f FILE\] \[-e KEY=VAL\] \[--env-file FILE\] \[--bootstrap CMD\] \[--bootstrap-file FILE\]"
                    exit 1
                }
            }
        }
    }

    proc cmd_snapshot {args} {
        variable GREEN; variable RED; variable RESET
        set action ""
        set target ""
        set clone_type "session"
        set name ""
        set ports ""
        set shell ""

        for {set i 0} {$i < [llength $args]} {incr i} {
            set arg [lindex $args $i]
            switch -exact -- $arg {
                --list - -l { set action "list" }
                --info { set action "info"; incr i; set target [require_arg $args $i $arg] }
                --delete { set action "delete"; incr i; set target [require_arg $args $i $arg] }
                --restore { set action "restore"; incr i; set target [require_arg $args $i $arg] }
                --lock { set action "lock"; incr i; set target [require_arg $args $i $arg] }
                --unlock { set action "unlock"; incr i; set target [require_arg $args $i $arg] }
                --clone { set action "clone"; incr i; set target [require_arg $args $i $arg] }
                --type - --clone-type { incr i; set clone_type [require_arg $args $i $arg] }
                --name { incr i; set name [require_arg $args $i $arg] }
                --ports { incr i; set ports [require_arg $args $i $arg] }
                --shell { incr i; set shell [require_arg $args $i $arg] }
            }
        }

        switch -exact -- $action {
            list {
                set result [snapshot_list]
                if {[dict exists $result snapshots]} {
                    foreach s [dict get $result snapshots] {
                        puts "[dict get $s id]\t[dict get $s name]\t[dict get $s type]"
                    }
                }
            }
            info { puts [snapshot_get $target] }
            delete {
                snapshot_delete $target
                puts "${GREEN}Snapshot deleted: $target${RESET}"
            }
            restore {
                snapshot_restore $target
                puts "${GREEN}Snapshot restored${RESET}"
            }
            lock {
                snapshot_lock $target
                puts "${GREEN}Snapshot locked: $target${RESET}"
            }
            unlock {
                snapshot_unlock $target
                puts "${GREEN}Snapshot unlocked: $target${RESET}"
            }
            clone {
                set result [snapshot_clone $target $clone_type $name "" "" $ports $shell]
                puts "${GREEN}Snapshot cloned${RESET}"
                puts $result
            }
            default {
                puts stderr "Usage: un.tcl snapshot --list|--info ID|--delete ID|--restore ID|--lock ID|--unlock ID|--clone ID \[--type session|service\] \[--name NAME\] \[--ports PORTS\] \[--shell SHELL\]"
                exit 1
            }
        }
    }

    proc cmd_image {args} {
        variable GREEN; variable RESET
        set action ""
        set target ""
        set source_type ""
        set visibility_mode ""
        set name ""
        set ports ""
        set description ""
        set filter ""
        set key_arg ""

        for {set i 0} {$i < [llength $args]} {incr i} {
            set arg [lindex $args $i]
            switch -exact -- $arg {
                --list - -l { set action "list" }
                --owned - --shared - --public {
                    set action "list"
                    set filter [string range $arg 2 end]
                }
                --grant - --revoke - --transfer {
                    set action [string range $arg 2 end]
                    incr i; set target [require_arg $args $i $arg]
                    incr i; set key_arg [require_arg $args $i $arg]
                }
                --trusted { set action "trusted"; incr i; set target [require_arg $args $i $arg] }
                --description { incr i; set description [require_arg $args $i $arg] }
                --info { set action "info"; incr i; set target [require_arg $args $i $arg] }
                --delete { set action "delete"; incr i; set target [require_arg $args $i $arg] }
                --lock { set action "lock"; incr i; set target [require_arg $args $i $arg] }
                --unlock { set action "unlock"; incr i; set target [require_arg $args $i $arg] }
                --publish { set action "publish"; incr i; set target [require_arg $args $i $arg] }
                --source-type { incr i; set source_type [require_arg $args $i $arg] }
                --visibility {
                    set action "visibility"
                    incr i; set target [require_arg $args $i $arg]
                    incr i; set visibility_mode [require_arg $args $i $arg]
                }
                --spawn { set action "spawn"; incr i; set target [require_arg $args $i $arg] }
                --clone { set action "clone"; incr i; set target [require_arg $args $i $arg] }
                --name { incr i; set name [require_arg $args $i $arg] }
                --ports { incr i; set ports [require_arg $args $i $arg] }
            }
        }

        switch -exact -- $action {
            list {
                set result [image_list $filter]
                if {[dict exists $result images]} {
                    foreach img [dict get $result images] {
                        set img_name "-"
                        if {[dict exists $img name]} { set img_name [dict get $img name] }
                        puts "[dict get $img id]\t$img_name\t[dict get $img visibility]"
                    }
                }
            }
            info { puts [image_get $target] }
            delete {
                image_delete $target
                puts "${GREEN}Image deleted: $target${RESET}"
            }
            lock {
                image_lock $target
                puts "${GREEN}Image locked: $target${RESET}"
            }
            unlock {
                image_unlock $target
                puts "${GREEN}Image unlocked: $target${RESET}"
            }
            publish {
                if {$source_type eq ""} {
                    puts stderr "Error: --source-type required"
                    exit 1
                }
                set result [image_publish $source_type $target $name "" "" $description]
                puts "${GREEN}Image published${RESET}"
                puts $result
            }
            visibility {
                image_set_visibility $target $visibility_mode
                puts "${GREEN}Visibility set to $visibility_mode${RESET}"
            }
            spawn {
                set result [image_spawn $target $name $ports]
                puts "${GREEN}Service spawned from image${RESET}"
                puts $result
            }
            clone {
                set result [image_clone $target $name]
                puts "${GREEN}Image cloned${RESET}"
                puts $result
            }
            grant - revoke - transfer {
                if {$key_arg eq ""} {
                    puts stderr "Error: --$action requires ID KEY"
                    exit 1
                }
                switch -exact -- $action {
                    grant {
                        image_grant_access $target $key_arg
                        puts "${GREEN}Image $target access granted to $key_arg${RESET}"
                    }
                    revoke {
                        image_revoke_access $target $key_arg
                        puts "${GREEN}Image $target access revoked from $key_arg${RESET}"
                    }
                    transfer {
                        image_transfer $target $key_arg
                        puts "${GREEN}Image $target transferred to $key_arg${RESET}"
                    }
                }
            }
            trusted {
                set result [image_list_trusted $target]
                set keys {}
                if {![catch {dict size $result}]} {
                    if {[dict exists $result trusted_keys]} {
                        set keys [dict get $result trusted_keys]
                    } elseif {[dict exists $result trusted]} {
                        set keys [dict get $result trusted]
                    }
                }
                if {[llength $keys] == 0} {
                    puts "No trusted API keys."
                }
                foreach k $keys {
                    if {![catch {dict size $k}] && [dict exists $k api_key]} {
                        puts [dict get $k api_key]
                    } else {
                        puts $k
                    }
                }
            }
            default {
                puts stderr "Usage: un.tcl image --list|--owned|--shared|--public|--info ID|--delete ID|--publish ID|--spawn ID|--clone ID"
                puts stderr "       un.tcl image --grant ID KEY|--revoke ID KEY|--trusted ID|--transfer ID KEY"
                exit 1
            }
        }
    }

    proc is_safe_artifact_name {name} {
        if {$name eq "" || $name eq "." || $name eq ".."} { return 0 }
        if {[string index $name 0] eq "-"} { return 0 }
        if {[string first "/" $name] >= 0 || [string first "\\" $name] >= 0} { return 0 }
        if {[regexp {[\x00-\x1f\x7f]} $name]} { return 0 }
        if {[string length [encoding convertto utf-8 $name]] > 255} { return 0 }
        return 1
    }

    proc save_artifacts {result out_dir} {
        variable RED; variable YELLOW; variable RESET
        if {![dict exists $result artifacts]} { return 0 }
        set artifacts [dict get $result artifacts]
        if {[llength $artifacts] == 0} { return 0 }
        if {$out_dir eq ""} { set out_dir "." }
        if {![file exists $out_dir]} {
            if {[catch {file mkdir $out_dir} err]} {
                puts stderr "${RED}Error: cannot create artifact directory $out_dir: $err${RESET}"
                return [llength $artifacts]
            }
        } elseif {![file isdirectory $out_dir]} {
            puts stderr "${RED}Error: artifact output path is not a directory: $out_dir${RESET}"
            return [llength $artifacts]
        }

        set failures 0
        foreach item $artifacts {
            set fname ""
            set b64 ""
            if {![catch {dict exists $item filename}] && [dict exists $item filename]} {
                set fname [dict get $item filename]
            }
            if {![is_safe_artifact_name $fname]} {
                puts stderr "${YELLOW}Warning: skipping artifact with unsafe filename: $fname${RESET}"
                incr failures
                continue
            }
            if {[dict exists $item content_base64]} {
                set b64 [dict get $item content_base64]
            } elseif {[dict exists $item content]} {
                set b64 [dict get $item content]
            }
            if {$b64 eq ""} {
                puts stderr "${YELLOW}Warning: skipping artifact $fname with no content${RESET}"
                incr failures
                continue
            }
            if {[catch {binary decode base64 $b64} raw]} {
                puts stderr "${YELLOW}Warning: skipping artifact $fname: invalid base64${RESET}"
                incr failures
                continue
            }
            set target [file join $out_dir $fname]
            if {![catch {file lstat $target st}] && $st(type) eq "link"} {
                puts stderr "${RED}Error: refusing to write artifact through symlink: $target${RESET}"
                incr failures
                continue
            }
            set tmp [file join $out_dir ".un-artifact.[pid].[clock clicks].tmp"]
            if {[catch {
                set fp [open $tmp wb]
                puts -nonewline $fp $raw
                close $fp
                file rename -force -- $tmp $target
                catch {file attributes $target -permissions 0755}
                puts stderr "Saved: $target"
            } err]} {
                catch {file delete -force -- $tmp}
                puts stderr "${RED}Error: could not write artifact $target: $err${RESET}"
                incr failures
            }
        }
        return $failures
    }

    proc run_file {file {want_artifacts 0} {out_dir "."} {network "zerotrust"} {public_key ""} {secret_key ""} {extra {}}} {
        variable BLUE; variable RED; variable RESET

        if {![file exists $file]} {
            puts stderr "${RED}Error: File not found: $file${RESET}"
            exit 1
        }

        set fp [open $file r]
        set code [read $fp]
        close $fp

        set lang [detect_language $file]
        if {$lang eq ""} {
            puts stderr "${RED}Error: Cannot detect language${RESET}"
            exit 1
        }

        set result [execute $lang $code $network $public_key $secret_key "" $want_artifacts $extra]
        finish_execute $result $want_artifacts $out_dir 1
    }

    # Exit code for an execute / job result: exit_code clamped into 1..255
    # when non-zero; 1 for a failed / timeout / cancelled job (even with
    # exit_code 0) or a response with neither stdout nor exit_code (nothing
    # verified); else 0.
    proc exec_exit_code {result} {
        if {[dict exists $result exit_code]} {
            set ec [dict get $result exit_code]
            if {![string is integer -strict $ec]} { return 1 }
            if {$ec != 0} {
                if {$ec < 1 || $ec > 255} { return 1 }
                return $ec
            }
            # exit_code 0 falls through: a failed / timeout / cancelled job is never success
        }
        if {[dict exists $result status] && [dict get $result status] in {failed timeout cancelled}} {
            return 1
        }
        if {![dict exists $result stdout] && ![dict exists $result exit_code]} { return 1 }
        return 0
    }

    # Print an execute result, save artifacts when requested, and exit.
    proc finish_execute {result want_artifacts out_dir {color 0}} {
        variable BLUE; variable RED; variable RESET
        if {[dict exists $result stdout]} {
            if {$color} {
                puts -nonewline "${BLUE}[dict get $result stdout]${RESET}"
            } else {
                puts -nonewline [dict get $result stdout]
            }
        }
        if {[dict exists $result stderr]} {
            if {$color} {
                puts -nonewline stderr "${RED}[dict get $result stderr]${RESET}"
            } else {
                puts -nonewline stderr [dict get $result stderr]
            }
        }
        if {[dict exists $result status] && [dict get $result status] in {failed timeout cancelled}} {
            puts stderr "${RED}Error: job [dict get $result status]${RESET}"
        }

        set artifact_failures 0
        if {$want_artifacts} {
            set artifact_failures [save_artifacts $result $out_dir]
        }

        set exit_code [exec_exit_code $result]
        if {$exit_code != 0} {
            exit $exit_code
        }
        if {$artifact_failures > 0} {
            exit 1
        }
        exit 0
    }

    proc show_help {} {
        puts {Unsandbox CLI - Execute code in secure sandboxes

Usage:
  tclsh un.tcl [options] <source_file>
  tclsh un.tcl -s <language> '<code>'
  tclsh un.tcl session [--list|--info ID|--kill ID|--freeze ID|--unfreeze ID|--boost ID [--vcpu N]|--unboost ID|--snapshot ID]
  tclsh un.tcl service [options]
  tclsh un.tcl snapshot [options]
  tclsh un.tcl image [options]
  tclsh un.tcl languages [--json]
  tclsh un.tcl key [--buy-credit]    (buy credit)
  tclsh un.tcl key --rotate [--otp CODE]

Global options:
  --os OS       Target OS: linux (default) or freebsd (execute, session, service)
  --account N   Use account N from accounts.csv

Commands:
  languages     List available programming languages
  key           Validate API key
  session       Manage interactive sessions
  service       Manage persistent services
  snapshot      Manage snapshots
  image         Manage images

Service options:
  --add-domain ID             Add custom domains (requires --domains)
  --remove-domain ID          Remove custom domains (requires --domains)
  --set-domains ID            Replace all custom domains (requires --domains)
  --domains DOMAINS           Custom domains (comma-separated)
  --logs ID                   Get all service logs
  --tail ID                   Get last 9000 lines of service logs
  --dump-bootstrap ID [FILE]  Dump bootstrap script from service
  --dump-file FILE            Output file path for --dump-bootstrap
  --show-freeze-page ID       Show freeze page when service is frozen
  --no-show-freeze-page ID    Hide freeze page when service is frozen
  --fork ID                   Fork service (optional: --name, --ports, -v/--vcpu, -n/--network, --no-start, --json)
  --no-start                  Create forked service without starting it (with --fork)
  --cron ID                   Show service cron schedule (optional: --json)
  --cron-set ID SCHED CMD     Set service cron entry (optional: --max-unattended N, --json)
  --cron-sync ID              Sync crontab from service (optional: --max-unattended N, --json)
  --cron-clear ID             Clear service cron schedule (optional: --json)
  --max-unattended N          Max consecutive unattended cron wakes 1-100 (with --cron-set or --cron-sync)
  --json                      Output raw JSON response
  --auto-unfreeze ID          Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID       Disable auto-unfreeze on HTTP request
  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service

Image options:
  --list               List all images
  --owned              List images owned by this key
  --shared             List images shared with this key
  --public             List public images
  --info ID            Get image details
  --delete ID          Delete image
  --lock ID            Lock image
  --unlock ID          Unlock image
  --publish ID         Publish from service/snapshot (needs --source-type)
  --source-type TYPE   Source type (service or snapshot)
  --description TEXT   Description for published image
  --visibility ID MODE Set visibility (private|unlisted|public)
  --spawn ID           Spawn service from image
  --clone ID           Clone image
  --name NAME          Name for spawned service or cloned image
  --ports PORTS        Ports for spawned service
  --grant ID KEY       Grant an API key access to an image
  --revoke ID KEY      Revoke an API key's access to an image
  --trusted ID         List API keys with access to an image
  --transfer ID KEY    Transfer image ownership to another API key

Environment:
  UNSANDBOX_PUBLIC_KEY  API public key
  UNSANDBOX_SECRET_KEY  API secret key}
    }

    # Build execute's extra key / JSON-value list from parsed CLI options.
    proc exec_extra {env files vcpu} {
        set extra {}
        if {[dict size $env] > 0} {
            set members {}
            dict for {k v} $env { lappend members $k [::json::write string $v] }
            lappend extra env [::json::write object {*}$members]
        }
        if {[llength $files] > 0} {
            lappend extra input_files [::json::write array {*}$files]
        }
        if {$vcpu ne ""} {
            lappend extra vcpu $vcpu
        }
        return $extra
    }

    proc main {argv} {
        variable CLI_MODE
        set CLI_MODE 1
        variable BLUE; variable RED; variable RESET; variable ACCOUNT_INDEX; variable TARGET_OS

        # Pre-scan for --account N, --os OS, and execute -a/-o; strip them from argv before dispatch
        set filtered {}
        set want_artifacts 0
        set out_dir "."
        set in_subcmd 0
        # Execute options: -e/-f/-F/-n/-v/-p/-k
        set exec_env [dict create]
        set exec_files {}
        set exec_network "zerotrust"
        set exec_vcpu ""
        set exec_pk ""
        set exec_sk ""
        for {set i 0} {$i < [llength $argv]} {incr i} {
            if {!$in_subcmd && [llength $filtered] > 0} {
                set first0 [lindex $filtered 0]
                if {$first0 in {languages key session service snapshot image paas}} {
                    set in_subcmd 1
                }
            }
            set a [lindex $argv $i]
            if {$a eq "--account" || [string match "--account=*" $a]} {
                if {$a eq "--account"} {
                    incr i
                    set acct_val [require_arg $argv $i "--account"]
                } else {
                    set acct_val [string range $a 10 end]
                }
                if {![string is integer -strict $acct_val] || $acct_val < 0 || [string match "-*" [string trim $acct_val]]} {
                    puts stderr "${RED}Error: --account requires a non-negative integer, got: $acct_val${RESET}"
                    exit 1
                }
                set ACCOUNT_INDEX $acct_val
            } elseif {$a eq "--os" || [string match "--os=*" $a]} {
                if {$a eq "--os"} {
                    if {$i + 1 >= [llength $argv]} {
                        puts stderr "${RED}Error: --os requires a value: linux or freebsd${RESET}"
                        exit 1
                    }
                    incr i
                    set os_value [lindex $argv $i]
                } else {
                    set os_value [string range $a 5 end]
                }
                if {[catch {set TARGET_OS [normalize_os $os_value]}]} {
                    puts stderr "${RED}Error: invalid --os '$os_value' (expected linux or freebsd)${RESET}"
                    exit 1
                }
            } elseif {!$in_subcmd && ($a eq "-a" || $a eq "--artifacts")} {
                set want_artifacts 1
            } elseif {!$in_subcmd && ($a eq "-o" || $a eq "--output")} {
                # -o DIR implies -a
                set want_artifacts 1
                if {$i + 1 >= [llength $argv]} {
                    puts stderr "${RED}Error: $a requires a directory${RESET}"
                    exit 1
                }
                incr i
                set out_dir [lindex $argv $i]
            } elseif {!$in_subcmd && $a in {-e --env -f --file -F --file-path -n --network -v --vcpu -p --public-key -k --secret-key}} {
                if {$i + 1 >= [llength $argv]} {
                    puts stderr "${RED}Error: $a requires a value${RESET}"
                    exit 1
                }
                incr i
                set val [lindex $argv $i]
                switch -exact -- $a {
                    -e - --env {
                        set eq [string first "=" $val]
                        if {$eq < 1} {
                            puts stderr "${RED}Error: Invalid env format '$val' (expected KEY=VAL)${RESET}"
                            exit 2
                        }
                        dict set exec_env [string range $val 0 [expr {$eq - 1}]] [string range $val [expr {$eq + 1}] end]
                    }
                    -f - --file - -F - --file-path {
                        if {[catch {encode_input_file $val [expr {$a in {-F --file-path}}]} encoded]} {
                            puts stderr "${RED}Error: Failed to read input file '$val': $encoded${RESET}"
                            exit 1
                        }
                        lappend exec_files $encoded
                    }
                    -n - --network { set exec_network $val }
                    -v - --vcpu {
                        if {![string is integer -strict $val] || $val < 1 || $val > 8} {
                            puts stderr "${RED}Error: invalid vcpu '$val' (expected integer 1-8)${RESET}"
                            exit 1
                        }
                        set exec_vcpu $val
                    }
                    -p - --public-key { set exec_pk $val }
                    -k - --secret-key { set exec_sk $val }
                }
            } else {
                lappend filtered $a
            }
        }
        set argv $filtered

        if {[llength $argv] == 0} {
            show_help
            exit 1
        }

        set first_arg [lindex $argv 0]

        switch -exact -- $first_arg {
            languages { cmd_languages {*}[lrange $argv 1 end] }
            key { cmd_key {*}[lrange $argv 1 end] }
            session { cmd_session {*}[lrange $argv 1 end] }
            service { cmd_service {*}[lrange $argv 1 end] }
            snapshot { cmd_snapshot {*}[lrange $argv 1 end] }
            image { cmd_image {*}[lrange $argv 1 end] }
            paas { exit [cmd_paas {*}[lrange $argv 1 end]] }
            --help - -h { show_help }
            -s {
                set lang [lindex $argv 1]
                set code [lindex $argv 2]
                if {$lang eq "" || $code eq ""} {
                    puts stderr "${RED}Error: -s requires language and code${RESET}"
                    exit 1
                }
                set result [execute $lang $code $exec_network $exec_pk $exec_sk "" $want_artifacts [exec_extra $exec_env $exec_files $exec_vcpu]]
                finish_execute $result $want_artifacts $out_dir
            }
            default {
                run_file $first_arg $want_artifacts $out_dir $exec_network $exec_pk $exec_sk [exec_extra $exec_env $exec_files $exec_vcpu]
            }
        }
    }
}

# CLI entry point
if {[info script] eq $argv0} {
    Un::main $argv
}
