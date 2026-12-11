#!/usr/bin/env Rscript
# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# This is free public domain software for the public good of a permacomputer hosted
# at permacomputer.com - an always-on computer by the people, for the people. One
# which is durable, easy to repair, and distributed like tap water for machine
# learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around four values:
#
#   TRUTH    - First principles, math & science, open source code freely distributed
#   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE     - Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across 42+
# programming languages through a unified interface, accessible to all. Code is
# seeds to sprout on any abandoned technology.
#
# Learn more: https://www.permacomputer.com
#
# Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
# software, either in source code form or as a compiled binary, for any purpose,
# commercial or non-commercial, and by any means.
#
# NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
#
# That said, our permacomputer's digital membrane stratum continuously runs unit,
# integration, and functional tests on all of it's own software - with our
# permacomputer monitoring itself, repairing itself, with minimal human in the
# loop guidance. Our agents do their best.
#
# Copyright 2025 TimeHexOn & foxhop & russell@unturf
# https://www.timehexon.com
# https://www.foxhop.net
# https://www.unturf.com/software

#!/usr/bin/env Rscript

#' @title Unsandbox R SDK
#' @description R client library and CLI for the Unsandbox code execution platform.
#' Provides both a programmatic API for library usage and a command-line interface.
#' @details
#' The Unsandbox SDK enables secure code execution across 42+ programming languages
#' through a unified interface. It supports synchronous and asynchronous execution,
#' job management, session handling, and persistent services.
#'
#' Authentication uses HMAC-SHA256 signatures with the format:
#' \code{HMAC(secret_key, "timestamp:METHOD:path:body")}
#'
#' Credentials are loaded in priority order:
#' \enumerate{
#'   \item Function arguments (public_key, secret_key)
#'   \item Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
#'   \item Accounts file (~/.unsandbox/accounts.csv)
#' }
#' @name unsandbox
#' @docType package
invisible(NULL)  # roxygen anchor; a bare NULL prints "NULL" on every Rscript run

library(httr)
library(jsonlite)
library(digest)

# Extension to language mapping, kept in sync with
# detect_language_from_extension() in clients/c/src/un.c
ext_map <- list(
    ".py" = "python", ".js" = "javascript", ".mjs" = "javascript", ".cjs" = "javascript",
    ".ts" = "typescript", ".rb" = "ruby", ".php" = "php",
    ".pl" = "perl", ".pm" = "perl",
    ".raku" = "raku", ".rakumod" = "raku", ".p6" = "raku", ".pl6" = "raku",
    ".sh" = "bash", ".bash" = "bash", ".r" = "r", ".lua" = "lua",
    ".go" = "go", ".rs" = "rust", ".c" = "c",
    ".cpp" = "cpp", ".cc" = "cpp", ".cxx" = "cpp", ".java" = "java",
    ".kt" = "kotlin", ".kts" = "kotlin", ".m" = "objc", ".cs" = "csharp",
    ".fs" = "fsharp", ".fsx" = "fsharp", ".hs" = "haskell", ".ml" = "ocaml",
    ".clj" = "clojure", ".scm" = "scheme", ".ss" = "scheme",
    ".erl" = "erlang", ".ex" = "elixir", ".exs" = "elixir", ".jl" = "julia",
    ".d" = "d", ".nim" = "nim", ".zig" = "zig", ".v" = "v", ".cr" = "crystal",
    ".dart" = "dart", ".groovy" = "groovy",
    ".f" = "fortran", ".f90" = "fortran", ".f95" = "fortran", ".f03" = "fortran", ".f08" = "fortran",
    ".lisp" = "commonlisp", ".cl" = "commonlisp", ".lsp" = "lumbda",
    ".cob" = "cobol", ".cbl" = "cobol", ".tcl" = "tcl", ".awk" = "awk",
    ".pro" = "prolog", ".p" = "prolog",
    ".4th" = "forth", ".forth" = "forth", ".fth" = "forth",
    ".ps1" = "powershell"
)

# Never follow HTTP redirects: the signed Authorization / X-Signature headers
# must not be replayed to another origin. Passed to every httr request.
NO_REDIRECT <- httr::config(followlocation = FALSE)

# Describe an HTTP 402 / 403 / 429 response: API message, buy-credit URL
# (buy_credit_url, fund.card_url, topup_url) and Retry-After / retry_after(_s),
# matching print_http_error() in clients/c/src/un.c. NULL for other statuses.
format_http_error <- function(status, response_text, response = NULL) {
    if (!(status %in% c(402L, 403L, 429L))) return(NULL)
    data <- tryCatch(fromJSON(response_text, simplifyVector = FALSE), error = function(e) list())
    if (!is.list(data)) data <- list()
    str_of <- function(v) {
        if (is.null(v) || is.list(v) || length(v) != 1 || is.na(v)) return("")
        as.character(v)
    }
    err <- str_of(data$error)
    msg <- str_of(data$message)
    lines <- character(0)
    if (status == 402) {
        lines <- c(lines, if (err == "deep_freeze") "Account in deep freeze (HTTP 402)"
                          else if (err == "out_of_credit") "Out of credit (HTTP 402)"
                          else "Payment required (HTTP 402)")
        if (msg != "") lines <- c(lines, paste0("  ", msg)) else if (err != "") lines <- c(lines, paste0("  ", err))
        bal <- str_of(data$credit_balance_usd)
        if (bal == "") bal <- str_of(data$balance)
        if (bal != "") lines <- c(lines, paste0("  Balance: ", if (startsWith(bal, "$")) "" else "$", bal))
    } else if (status == 429) {
        lines <- c(lines, if (msg != "") paste0("Rate limit exceeded (HTTP 429): ", msg)
                          else if (err != "") paste0("Rate limit exceeded (HTTP 429): ", err)
                          else "Too many requests (HTTP 429). Please wait and try again.")
        # A numeric Retry-After header wins, then body retry_after_s / retry_after
        # (matching clients/c/src/un.c)
        is_num <- function(v) grepl("^[0-9]+(\\.[0-9]+)?$", v)
        ra <- if (!is.null(response)) trimws(str_of(httr::headers(response)[["retry-after"]])) else ""
        if (!is_num(ra)) ra <- str_of(data$retry_after_s)
        if (!is_num(ra)) ra <- str_of(data$retry_after)
        if (!is_num(ra)) ra <- ""
        if (ra != "" && ra != "0") lines <- c(lines, paste0("  Retry after ", ra, " seconds."))
    } else {
        lines <- c(lines, paste0("HTTP 403: ", if (msg != "") msg else if (err != "") err else "Forbidden"))
    }
    url <- str_of(data$buy_credit_url)
    if (url == "" && is.list(data$fund)) url <- str_of(data$fund$card_url)
    if (url == "") url <- str_of(data$topup_url)
    if (url != "") {
        lines <- c(lines, paste0("  Buy credit: ", url),
                   paste0("Hint: add credit with 'un key --buy-credit' or open ", url))
    }
    lines
}

# TRUE for HTTP 402, 429, or a 403 whose body says credit is required (error
# credit_required / out_of_credit / payment_required / insufficient_credit, or
# a buy_credit_url / fund.card_url / topup_url).
is_payment_rate <- function(status, response_text) {
    if (status %in% c(402L, 429L)) return(TRUE)
    if (status != 403L) return(FALSE)
    data <- tryCatch(fromJSON(response_text, simplifyVector = FALSE), error = function(e) list())
    if (!is.list(data)) return(FALSE)
    nz <- function(v) !is.null(v) && !is.list(v) && length(v) == 1 && !is.na(v) && nzchar(as.character(v))
    if (nz(data$error) && as.character(data$error) %in%
        c("credit_required", "out_of_credit", "payment_required", "insufficient_credit")) return(TRUE)
    nz(data$buy_credit_url) || (is.list(data$fund) && nz(data$fund$card_url)) || nz(data$topup_url)
}

# API error message from a JSON body (error / message), else the raw text.
api_error_message <- function(response_text) {
    data <- tryCatch(fromJSON(response_text, simplifyVector = FALSE), error = function(e) NULL)
    if (is.list(data)) {
        for (k in c("error", "message")) {
            v <- data[[k]]
            if (!is.null(v) && !is.list(v) && length(v) == 1 && !is.na(v) && nzchar(as.character(v))) return(as.character(v))
        }
    }
    if (is.null(response_text) || is.na(response_text)) "" else response_text
}

# Print a 402 / 403 / 429 error and exit; no-op for any other status.
stop_on_http_error <- function(status, response_text, response = NULL, exit_status = 1) {
    lines <- format_http_error(status, response_text, response)
    if (is.null(lines)) return(invisible(FALSE))
    cat(sprintf("%sError: %s%s\n", RED, lines[1], RESET), file = stderr())
    if (length(lines) > 1) cat(paste0(lines[-1], "\n"), sep = "", file = stderr())
    quit(status = exit_status)
}

# ANSI color codes
BLUE <- "\033[34m"
RED <- "\033[31m"
GREEN <- "\033[32m"
YELLOW <- "\033[33m"
RESET <- "\033[0m"

#' @title API Base URL
#' @description Base URL for the Unsandbox API
#' @export
API_BASE <- sub("/+$", "", if (nzchar(Sys.getenv("UNSANDBOX_API_URL"))) Sys.getenv("UNSANDBOX_API_URL") else "https://api.unsandbox.com")

#' @title Portal Base URL
#' @description Base URL for the Unsandbox web portal
#' @export
PORTAL_BASE <- sub("/+$", "", if (nzchar(Sys.getenv("UNSANDBOX_PORTAL_URL"))) Sys.getenv("UNSANDBOX_PORTAL_URL") else "https://unsandbox.com")

#' @title Languages Cache TTL
#' @description Cache time-to-live in seconds (1 hour)
#' @export
LANGUAGES_CACHE_TTL <- 3600

MAX_ENV_CONTENT_SIZE <- 65536

# =============================================================================
# Credential Management
# =============================================================================

# ~/.unsandbox, or NULL when HOME is unset or empty (never "/.unsandbox").
unsandbox_home_dir <- function() {
    home <- Sys.getenv("HOME")
    if (!nzchar(home)) return(NULL)
    file.path(home, ".unsandbox")
}

# TRUE when path is a symlink (dangling included). Base R has no lstat or
# O_NOFOLLOW; Sys.readlink returns "" for anything that is not a symlink.
is_symlink <- function(path) {
    isTRUE(nzchar(Sys.readlink(path)))
}

#' Get Credentials
#'
#' Retrieves API credentials from multiple sources in priority order:
#' arguments, environment variables, or accounts file.
#'
#' @param public_key Optional public key override
#' @param secret_key Optional secret key override
#' @return A list with public_key and secret_key
#' @export
#' @examples
#' \dontrun{
#' creds <- get_credentials()
#' creds <- get_credentials(public_key = "unsb-pk-xxxx", secret_key = "unsb-sk-xxxx")
#' }
parse_env_account_index <- function() {
    env_account <- trimws(Sys.getenv("UNSANDBOX_ACCOUNT", ""))
    if (!nzchar(env_account) || !grepl("^[0-9]+$", env_account)) {
        return(0L)
    }
    parsed <- suppressWarnings(as.integer(env_account))
    if (is.na(parsed) || parsed < 0L) {
        return(0L)
    }
    return(parsed)
}

get_credentials <- function(public_key = NULL, secret_key = NULL, account_index = -1) {
    has_pk <- !is.null(public_key) && length(public_key) == 1 && !is.na(public_key) && nzchar(public_key)
    has_sk <- !is.null(secret_key) && length(secret_key) == 1 && !is.na(secret_key) && nzchar(secret_key)
    explicit_empty_sk <- !is.null(secret_key) && length(secret_key) == 1 && !is.na(secret_key) && !nzchar(secret_key)

    # Priority 1: Function arguments
    if (has_pk && (has_sk || explicit_empty_sk)) {
        return(list(public_key = public_key, secret_key = secret_key))
    }
    if (has_pk) {
        env_secret <- Sys.getenv("UNSANDBOX_SECRET_KEY")
        if (nzchar(env_secret)) {
            return(list(public_key = public_key, secret_key = env_secret))
        }
        return(list(public_key = public_key, secret_key = ""))
    }
    if (has_sk) {
        env_public <- Sys.getenv("UNSANDBOX_PUBLIC_KEY")
        if (nzchar(env_public)) {
            return(list(public_key = env_public, secret_key = secret_key))
        }
        stop("Secret key provided without public key. Set UNSANDBOX_PUBLIC_KEY or pass -p/--public-key.")
    }

    # Priority 2: --account N => accounts.csv row N (bypasses env vars)
    load_account_from_csv <- function(idx) {
        home_dir <- unsandbox_home_dir()
        search_paths <- c(
            if (!is.null(home_dir)) file.path(home_dir, "accounts.csv"),
            "accounts.csv"
        )
        for (accounts_file in search_paths) {
            # Refuse symlinked credential files
            if (is_symlink(accounts_file)) next
            if (file.exists(accounts_file)) {
                lines <- readLines(accounts_file, warn = FALSE)
                valid <- list()
                for (line in lines) {
                    trimmed <- trimws(line)
                    if (nchar(trimmed) == 0 || startsWith(trimmed, "#")) next
                    parts <- strsplit(trimmed, ",")[[1]]
                    if (length(parts) >= 2 &&
                        startsWith(parts[1], "unsb-pk-") &&
                        startsWith(parts[2], "unsb-sk-")) {
                        valid <- c(valid, list(list(public_key = parts[1], secret_key = parts[2])))
                    }
                }
                if (!is.na(idx) && idx >= 0L && length(valid) > idx) {
                    return(valid[[idx + 1]])
                }
            }
        }
        return(NULL)
    }

    if (!is.na(account_index) && account_index >= 0) {
        result <- load_account_from_csv(account_index)
        if (!is.null(result)) {
            return(result)
        }
        stop(sprintf("No account at index %d in accounts.csv", account_index))
    }

    # Priority 3: Environment variables
    env_public <- Sys.getenv("UNSANDBOX_PUBLIC_KEY")
    env_secret <- Sys.getenv("UNSANDBOX_SECRET_KEY")
    if (env_public != "" && env_secret != "") {
        return(list(public_key = env_public, secret_key = env_secret))
    }

    # Priority 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
    default_idx <- parse_env_account_index()
    result <- load_account_from_csv(default_idx)
    if (!is.null(result)) {
        return(result)
    }

    # Fallback to legacy UNSANDBOX_API_KEY
    legacy_key <- Sys.getenv("UNSANDBOX_API_KEY")
    if (legacy_key != "") {
        return(list(public_key = legacy_key, secret_key = ""))
    }

    stop("No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY environment variables or provide as arguments.")
}

resolve_cli_credentials <- function(args) {
    account_index <- if (!is.null(args$account_index)) args$account_index else -1L
    public_key <- if (!is.null(args$public_key) && length(args$public_key) == 1 && !is.na(args$public_key) && nzchar(args$public_key)) args$public_key else NULL
    api_key <- if (!is.null(args$api_key) && length(args$api_key) == 1 && !is.na(args$api_key) && nzchar(args$api_key)) args$api_key else NULL

    if (!is.null(public_key) && !is.null(api_key)) {
        return(get_credentials(public_key = public_key, secret_key = api_key, account_index = account_index))
    }
    if (!is.null(public_key)) {
        return(get_credentials(public_key = public_key, secret_key = NULL, account_index = account_index))
    }
    if (!is.null(api_key)) {
        env_public <- Sys.getenv("UNSANDBOX_PUBLIC_KEY")
        env_secret <- Sys.getenv("UNSANDBOX_SECRET_KEY")
        if (nzchar(env_public)) {
            return(get_credentials(public_key = env_public, secret_key = api_key, account_index = account_index))
        }
        if (nzchar(env_secret)) {
            if (startsWith(api_key, "unsb-sk-")) {
                return(get_credentials(public_key = NULL, secret_key = api_key, account_index = account_index))
            }
            return(get_credentials(public_key = api_key, secret_key = env_secret, account_index = account_index))
        }
        if (startsWith(api_key, "unsb-sk-")) {
            return(get_credentials(public_key = NULL, secret_key = api_key, account_index = account_index))
        }
        return(get_credentials(public_key = api_key, secret_key = "", account_index = account_index))
    }

    get_credentials(account_index = account_index)
}

# =============================================================================
# Internal API Functions
# =============================================================================

detect_language <- function(filename) {
    # Compound extensions win over our single-extension lookup
    lower_name <- tolower(basename(filename))
    if (endsWith(lower_name, ".deno.ts")) return("deno")
    if (endsWith(lower_name, ".dotnet.cs")) return("dotnet")
    ext <- tolower(sub(".*(\\..*)$", "\\1", filename))
    lang <- ext_map[[ext]]
    if (is.null(lang)) {
        return("unknown")
    }
    return(lang)
}

get_api_keys <- function(args_key = NULL) {
    public_key <- Sys.getenv("UNSANDBOX_PUBLIC_KEY")
    secret_key <- Sys.getenv("UNSANDBOX_SECRET_KEY")

    # Fallback to old UNSANDBOX_API_KEY for backwards compat
    if (public_key == "" && Sys.getenv("UNSANDBOX_API_KEY") != "") {
        public_key <- Sys.getenv("UNSANDBOX_API_KEY")
        secret_key <- ""
    }

    if (public_key == "") {
        cat(sprintf("%sError: UNSANDBOX_PUBLIC_KEY or UNSANDBOX_API_KEY not set%s\n", RED, RESET), file = stderr())
        quit(status = 1)
    }
    return(list(public_key = public_key, secret_key = secret_key))
}

check_clock_drift <- function(response_text) {
    response_lower <- tolower(response_text)
    has_timestamp <- grepl("timestamp", response_lower, fixed = TRUE)
    has_401 <- grepl("401", response_lower, fixed = TRUE)
    has_expired <- grepl("expired", response_lower, fixed = TRUE)
    has_invalid <- grepl("invalid", response_lower, fixed = TRUE)
    has_error <- has_401 || has_expired || has_invalid

    if (has_timestamp && has_error) {
        cat(sprintf("%sError: Request timestamp expired (must be within 5 minutes of server time)%s\n", RED, RESET), file = stderr())
        cat(sprintf("%sYour computer's clock may have drifted.\n", YELLOW), file = stderr())
        cat("Check your system time and sync with NTP if needed:\n", file = stderr())
        cat("  Linux:   sudo ntpdate -s time.nist.gov\n", file = stderr())
        cat("  macOS:   sudo sntp -sS time.apple.com\n", file = stderr())
        cat(sprintf("  Windows: w32tm /resync%s\n", RESET), file = stderr())
        quit(status = 1)
    }
}

#' Compute HMAC-SHA256 Signature
#'
#' Computes the HMAC-SHA256 signature for API authentication.
#'
#' @param secret_key The secret key
#' @param message The message to sign (timestamp:METHOD:path:body)
#' @return Hexadecimal signature string
#' @keywords internal
compute_signature <- function(secret_key, message) {
    return(hmac(secret_key, message, algo = "sha256"))
}

#' Build Authentication Headers
#'
#' Constructs HTTP headers with HMAC authentication.
#'
#' @param method HTTP method (GET, POST, etc.)
#' @param endpoint API endpoint path
#' @param body Request body (empty string if none)
#' @param public_key Public API key
#' @param secret_key Secret API key
#' @return httr headers object
#' @keywords internal
build_auth_headers <- function(method, endpoint, body, public_key, secret_key) {
    if (secret_key != "") {
        timestamp <- as.integer(Sys.time())
        # The server verifies against the path without its query string
        # (conn.request_path), so sign only the part before '?'.
        sig_path <- sub("\\?.*$", "", endpoint)
        sig_input <- paste0(timestamp, ":", method, ":", sig_path, ":", body)
        signature <- compute_signature(secret_key, sig_input)
        return(add_headers(
            `Content-Type` = "application/json",
            `Authorization` = paste("Bearer", public_key),
            `X-Timestamp` = as.character(timestamp),
            `X-Signature` = signature
        ))
    } else {
        return(add_headers(
            `Content-Type` = "application/json",
            `Authorization` = paste("Bearer", public_key)
        ))
    }
}

api_request <- function(endpoint, public_key, secret_key, method = "GET", data = NULL,
                        sudo_otp = NULL, sudo_challenge = NULL) {
    url <- paste0(API_BASE, endpoint)

    # Sign exactly the body we send: a GET sends none
    body_content <- ""
    if (!is.null(data) && method != "GET") {
        # An empty list is the object {} (toJSON(list()) gives [])
        body_content <- if (length(data) == 0) "{}" else as.character(toJSON(data, auto_unbox = TRUE))
    }

    headers <- build_auth_headers(method, endpoint, body_content, public_key, secret_key)

    # Add sudo headers if provided
    if (!is.null(sudo_otp)) {
        headers <- c(headers, add_headers(`X-Sudo-OTP` = sudo_otp))
    }
    if (!is.null(sudo_challenge)) {
        headers <- c(headers, add_headers(`X-Sudo-Challenge` = sudo_challenge))
    }

    tryCatch({
        if (method == "GET") {
            response <- GET(url, headers, timeout(300), NO_REDIRECT)
        } else if (method == "POST") {
            response <- POST(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else if (method == "DELETE") {
            response <- DELETE(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else if (method == "PUT") {
            response <- PUT(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else if (method == "PATCH") {
            response <- PATCH(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else {
            stop(paste("Unsupported method:", method))
        }

        response_text <- content(response, "text", encoding = "UTF-8")
        status <- status_code(response)
        stop_on_http_error(status, response_text, response)
        check_clock_drift(response_text)
        if (status < 200L || status >= 300L) {
            stop(sprintf("HTTP %d - %s", status, api_error_message(response_text)))
        }
        result <- fromJSON(response_text)
        return(result)
    }, error = function(e) {
        cat(sprintf("%sError: Request failed: %s%s\n", RED, e$message, RESET), file = stderr())
        quit(status = 1)
    })
}

# Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
handle_sudo_challenge <- function(endpoint, public_key, secret_key, method, data, response_body) {
    # Extract challenge_id from response
    parsed <- fromJSON(response_body)
    challenge_id <- parsed$challenge_id

    # Never read an OTP from piped stdin: refuse rather than hang or
    # consume script input as the code. Rscript's interactive() is always
    # FALSE, so ask the shell whether fd 0 is a terminal.
    if (system("test -t 0") != 0) {
        cat(sprintf("%sError: sudo OTP required but stdin is not a terminal; re-run interactively%s\n",
                    RED, RESET), file = stderr())
        quit(status = 1)
    }

    cat(sprintf("%sConfirmation required. Check your email for a one-time code.%s\n", YELLOW, RESET), file = stderr())
    cat("Enter OTP: ", file = stderr())
    otp <- trimws(readLines(stdin(), n = 1))

    if (nchar(otp) == 0) {
        cat(sprintf("%sError: Operation cancelled%s\n", RED, RESET), file = stderr())
        quit(status = 1)
    }

    # Retry the request with sudo headers
    return(api_request(endpoint, public_key, secret_key, method = method, data = data,
                       sudo_otp = otp, sudo_challenge = challenge_id))
}

# API request that handles 428 sudo challenges for destructive operations
api_request_with_sudo <- function(endpoint, public_key, secret_key, method = "DELETE", data = NULL) {
    url <- paste0(API_BASE, endpoint)

    # Sign exactly the body we send: a GET sends none
    body_content <- ""
    if (!is.null(data) && method != "GET") {
        # An empty list is the object {} (toJSON(list()) gives [])
        body_content <- if (length(data) == 0) "{}" else as.character(toJSON(data, auto_unbox = TRUE))
    }

    headers <- build_auth_headers(method, endpoint, body_content, public_key, secret_key)

    tryCatch({
        if (method == "GET") {
            response <- GET(url, headers, timeout(300), NO_REDIRECT)
        } else if (method == "POST") {
            response <- POST(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else if (method == "DELETE") {
            response <- DELETE(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else if (method == "PUT") {
            response <- PUT(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else if (method == "PATCH") {
            response <- PATCH(url, headers, body = body_content, encode = "raw", timeout(300), NO_REDIRECT)
        } else {
            stop(paste("Unsupported method:", method))
        }

        response_text <- content(response, "text", encoding = "UTF-8")
        status <- status_code(response)

        # Handle 428 - sudo OTP required
        if (status == 428) {
            return(handle_sudo_challenge(endpoint, public_key, secret_key, method, data, response_text))
        }

        # Handle any other non-2xx status
        if (status < 200L || status >= 300L) {
            stop_on_http_error(status, response_text, response)
            check_clock_drift(response_text)
            cat(sprintf("%sError: HTTP %d - %s%s\n", RED, status, api_error_message(response_text), RESET), file = stderr())
            quit(status = 1)
        }

        result <- fromJSON(response_text)
        return(result)
    }, error = function(e) {
        cat(sprintf("%sError: Request failed: %s%s\n", RED, e$message, RESET), file = stderr())
        quit(status = 1)
    })
}

api_request_text <- function(endpoint, public_key, secret_key, body) {
    url <- paste0(API_BASE, endpoint)
    headers <- add_headers(
        `Content-Type` = "text/plain",
        `Authorization` = paste("Bearer", public_key)
    )

    # Add HMAC signature if secret_key is present
    if (secret_key != "") {
        timestamp <- as.integer(Sys.time())
        sig_input <- paste0(timestamp, ":PUT:", sub("\\?.*$", "", endpoint), ":", body)
        signature <- hmac(secret_key, sig_input, algo = "sha256")
        headers <- add_headers(
            `Content-Type` = "text/plain",
            `Authorization` = paste("Bearer", public_key),
            `X-Timestamp` = as.character(timestamp),
            `X-Signature` = signature
        )
    }

    tryCatch({
        response <- PUT(url, headers, body = body, encode = "raw", timeout(300), NO_REDIRECT)
        status_code <- status_code(response)
        return(status_code >= 200 && status_code < 300)
    }, error = function(e) {
        return(FALSE)
    })
}

# =============================================================================
# Library API Functions
# =============================================================================

# Validate a resource ID (job/session/service/snapshot/image) before it is
# interpolated into a URL path: non-empty, at most 256 chars, only
# [A-Za-z0-9._-], and never "..". Blocks /, \, ?, #, %, whitespace, controls.
validate_resource_id <- function(id) {
    ok <- is.character(id) && length(id) == 1 && !is.na(id) &&
          nchar(id) >= 1 && nchar(id) <= 256 &&
          grepl("^[A-Za-z0-9._-]+$", id) && !grepl("..", id, fixed = TRUE)
    if (!ok) {
        stop(sprintf("invalid resource ID '%s' (expected 1-256 chars of [A-Za-z0-9._-], no '..')",
                     paste(as.character(id), collapse = " ")), call. = FALSE)
    }
    id
}

# Parse and validate ports (comma-separated string or integer vector/list) into
# a list of integers 1..65535. Returning a list ensures jsonlite::toJSON(...,
# auto_unbox = TRUE) always serializes even a single port as [80], never 80.
parse_ports_list <- function(ports) {
    if (is.null(ports)) return(NULL)
    if (is.character(ports)) {
        if (length(ports) != 1L || is.na(ports) || !nzchar(trimws(ports)) || grepl(",\\s*$", ports)) {
            stop(sprintf("invalid ports '%s' (expected comma-separated integers 1-65535)",
                         paste(as.character(ports), collapse = ",")), call. = FALSE)
        }
        raw_tokens <- trimws(strsplit(ports, ",", fixed = TRUE)[[1]])
        if (length(raw_tokens) == 0L || any(!grepl("^[0-9]+$", raw_tokens)) || any(nchar(raw_tokens) > 5L)) {
            stop(sprintf("invalid ports '%s' (expected comma-separated integers 1-65535)", ports), call. = FALSE)
        }
        nums <- suppressWarnings(as.integer(raw_tokens))
    } else if (is.numeric(ports) || is.list(ports)) {
        if (is.list(ports) && any(vapply(ports, is.logical, logical(1)))) {
            stop("invalid ports: expected integers 1-65535", call. = FALSE)
        }
        flat <- unlist(ports, use.names = FALSE)
        if (length(flat) == 0L || !is.numeric(flat) || any(is.na(flat)) || any(!is.finite(flat)) || any(flat != floor(flat))) {
            stop("invalid ports: expected integers 1-65535", call. = FALSE)
        }
        nums <- as.integer(flat)
    } else {
        stop("invalid ports: expected comma-separated integers 1-65535", call. = FALSE)
    }
    if (length(nums) == 0L || any(is.na(nums)) || any(nums < 1L | nums > 65535L)) {
        stop("invalid ports: each port must be an integer between 1 and 65535", call. = FALSE)
    }
    as.list(nums)
}

#' Normalize Target OS
#'
#' @param value Target OS name, case-insensitive
#' @return "linux" or "freebsd"; stops with an error for any other value
#' @export
normalize_os <- function(value) {
    v <- tolower(as.character(value))
    if (length(v) == 1 && v %in% c("linux", "freebsd")) return(v)
    stop(sprintf("invalid os '%s' (expected linux or freebsd)", paste(value, collapse = " ")), call. = FALSE)
}

# Add "os" to a request payload when a target OS is given (NULL = API default, linux)
with_os <- function(payload, os) {
    if (!is.null(os)) payload$os <- normalize_os(os)
    payload
}

#' Execute Code Synchronously
#'
#' Executes code in a specified language and waits for completion.
#'
#' @param code The source code to execute
#' @param language The programming language (e.g., "python", "javascript")
#' @param env Named list of environment variables (optional)
#' @param input_files List of input files with filename and content (base64) (optional)
#' @param network Network mode: "zerotrust" (default) or "semitrusted"
#' @param timeout Maximum execution time in seconds (optional)
#' @param os Target OS: "linux" or "freebsd" (optional, API default linux)
#' @param public_key API public key (optional, uses credentials chain)
#' @param secret_key API secret key (optional, uses credentials chain)
#' @return A list containing stdout, stderr, exit_code, and optionally artifacts
#' @export
#' @examples
#' \dontrun{
#' result <- execute("print('Hello, World!')", "python")
#' cat(result$stdout)
#'
#' result <- execute("console.log(process.env.NAME)", "javascript",
#'                   env = list(NAME = "Alice"))
#' }
execute <- function(code, language, env = NULL, input_files = NULL,
                    network = "zerotrust", timeout = NULL,
                    public_key = NULL, secret_key = NULL, os = NULL) {
    payload <- with_os(list(language = language, code = code), os)
    creds <- get_credentials(public_key, secret_key)

    if (!is.null(env)) payload$env <- env
    if (!is.null(input_files)) payload$input_files <- input_files
    if (network != "zerotrust") payload$network_mode <- network
    if (!is.null(timeout)) payload$timeout <- timeout

    result <- api_request("/execute", creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result)
}

#' Execute Code Asynchronously
#'
#' Submits code for execution and returns immediately with a job ID.
#' Use \code{get_job} or \code{wait} to retrieve results.
#'
#' @param code The source code to execute
#' @param language The programming language
#' @param env Named list of environment variables (optional)
#' @param input_files List of input files (optional)
#' @param network Network mode: "zerotrust" or "semitrusted"
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @param os Target OS: "linux" or "freebsd" (optional, API default linux)
#' @return A list containing job_id for tracking the execution
#' @export
#' @examples
#' \dontrun{
#' job <- execute_async("import time; time.sleep(10); print('Done')", "python")
#' result <- wait(job$job_id)
#' }
execute_async <- function(code, language, env = NULL, input_files = NULL,
                          network = "zerotrust",
                          public_key = NULL, secret_key = NULL, os = NULL) {
    payload <- with_os(list(language = language, code = code), os)
    creds <- get_credentials(public_key, secret_key)

    if (!is.null(env)) payload$env <- env
    if (!is.null(input_files)) payload$input_files <- input_files
    if (network != "zerotrust") payload$network_mode <- network

    result <- api_request("/execute/async", creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result)
}

#' Get Job Status
#'
#' Retrieves the current status and results of an asynchronous job.
#'
#' @param job_id The job ID returned by execute_async
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list containing status, and if completed: stdout, stderr, exit_code
#' @export
#' @examples
#' \dontrun{
#' job <- execute_async("print('Hello')", "python")
#' status <- get_job(job$job_id)
#' if (status$status == "completed") {
#'     cat(status$stdout)
#' }
#' }
get_job <- function(job_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request(paste0("/jobs/", validate_resource_id(job_id)), creds$public_key, creds$secret_key)
    return(result)
}

#' Wait for Job Completion
#'
#' Polls a job until it completes or times out.
#'
#' @param job_id The job ID to wait for
#' @param poll_interval Seconds between status checks (default: 1)
#' @param max_wait Maximum seconds to wait (default: 300)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return The completed job result
#' @export
#' @examples
#' \dontrun{
#' job <- execute_async("import time; time.sleep(5); print('Done')", "python")
#' result <- wait(job$job_id, poll_interval = 2)
#' }
wait <- function(job_id, poll_interval = 1, max_wait = 300,
                 public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    start_time <- Sys.time()

    repeat {
        result <- get_job(job_id, creds$public_key, creds$secret_key)

        if (!is.null(result$status) && result$status %in% c("completed", "failed", "timeout", "cancelled")) {
            # Some responses nest output under $result; flatten it when top-level
            # stdout is absent, keeping top-level status/job_id authoritative
            if (is.list(result$result) && is.null(result$stdout)) {
                for (k in c("stdout", "stderr", "exit_code", "error", "artifacts")) {
                    if (is.null(result[[k]]) && !is.null(result$result[[k]])) result[[k]] <- result$result[[k]]
                }
            }
            return(result)
        }

        elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
        if (elapsed >= max_wait) {
            stop(paste("Job", job_id, "did not complete within", max_wait, "seconds"))
        }

        Sys.sleep(poll_interval)
    }
}

#' Cancel a Job
#'
#' Cancels a running asynchronous job.
#'
#' @param job_id The job ID to cancel
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list with cancellation status
#' @export
#' @examples
#' \dontrun{
#' job <- execute_async("import time; time.sleep(60)", "python")
#' cancel_job(job$job_id)
#' }
cancel_job <- function(job_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request(paste0("/jobs/", validate_resource_id(job_id)), creds$public_key, creds$secret_key,
                          method = "DELETE")
    return(result)
}

#' List Jobs
#'
#' Lists recent jobs for the authenticated account.
#'
#' @param status Filter by status (optional): "pending", "running", "completed", "failed"
#' @param limit Maximum number of jobs to return (default: 50)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list containing jobs array
#' @export
#' @examples
#' \dontrun{
#' jobs <- list_jobs()
#' running <- list_jobs(status = "running")
#' }
list_jobs <- function(status = NULL, limit = 50, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    endpoint <- paste0("/jobs?limit=", limit)
    if (!is.null(status)) endpoint <- paste0(endpoint, "&status=", status)
    result <- api_request(endpoint, creds$public_key, creds$secret_key)
    return(result)
}

#' Run Code from File
#'
#' Convenience function to execute code from a file with auto-detected language.
#'
#' @param filepath Path to the source file
#' @param env Named list of environment variables (optional)
#' @param network Network mode (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Execution result
#' @export
#' @examples
#' \dontrun{
#' result <- run("script.py")
#' result <- run("app.js", env = list(NODE_ENV = "production"))
#' }
run <- function(filepath, env = NULL, network = "zerotrust",
                public_key = NULL, secret_key = NULL) {
    if (!file.exists(filepath)) {
        stop(paste("File not found:", filepath))
    }

    language <- detect_language(filepath)
    if (language == "unknown") {
        stop(paste("Cannot detect language for:", filepath))
    }

    code <- paste(readLines(filepath, warn = FALSE), collapse = "\n")
    return(execute(code, language, env = env, network = network,
                   public_key = public_key, secret_key = secret_key))
}

#' Run Code from File Asynchronously
#'
#' Convenience function to execute code from a file asynchronously.
#'
#' @param filepath Path to the source file
#' @param env Named list of environment variables (optional)
#' @param network Network mode (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list containing job_id
#' @export
#' @examples
#' \dontrun{
#' job <- run_async("long_script.py")
#' result <- wait(job$job_id)
#' }
run_async <- function(filepath, env = NULL, network = "zerotrust",
                      public_key = NULL, secret_key = NULL) {
    if (!file.exists(filepath)) {
        stop(paste("File not found:", filepath))
    }

    language <- detect_language(filepath)
    if (language == "unknown") {
        stop(paste("Cannot detect language for:", filepath))
    }

    code <- paste(readLines(filepath, warn = FALSE), collapse = "\n")
    return(execute_async(code, language, env = env, network = network,
                         public_key = public_key, secret_key = secret_key))
}

#' List Supported Languages
#'
#' Retrieves the list of supported programming languages.
#'
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list containing supported languages with their details
#' @export
#' @examples
#' \dontrun{
#' langs <- languages()
#' print(names(langs$languages))
#' }
languages <- function(public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request("/languages", creds$public_key, creds$secret_key)
    return(result)
}

# =============================================================================
# Session Library Functions
# =============================================================================

#' List Sessions
#'
#' Retrieves a list of all active sessions.
#'
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list containing sessions
#' @export
session_list <- function(public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request("/sessions", creds$public_key, creds$secret_key)
    return(result$sessions %||% list())
}

#' Get Session Details
#'
#' @param session_id Session ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Session details
#' @export
session_get <- function(session_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/sessions/", validate_resource_id(session_id)), creds$public_key, creds$secret_key))
}

#' Create Session
#'
#' @param shell Shell type (default: "bash")
#' @param network Network mode (default: "zerotrust")
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @param os Target OS: "linux" or "freebsd" (optional, API default linux)
#' @param vcpu Number of vCPUs 1-8 (optional)
#' @param input_files List of input file objects (optional)
#' @param multiplexer Terminal multiplexer: "tmux" or "screen" (optional)
#' @param tmux Start session with tmux multiplexer (optional, default: FALSE)
#' @param screen Start session with screen multiplexer (optional, default: FALSE)
#' @return Created session details
#' @export
session_create <- function(shell = "bash", network = "zerotrust",
                           public_key = NULL, secret_key = NULL, os = NULL,
                           vcpu = NULL, input_files = NULL,
                           multiplexer = NULL, tmux = FALSE, screen = FALSE) {
    payload <- with_os(list(shell = shell), os)
    creds <- get_credentials(public_key, secret_key)
    if (network != "zerotrust") payload$network_mode <- network
    if (!is.null(vcpu)) payload$vcpu <- vcpu
    mux <- if (!is.null(multiplexer) && nzchar(multiplexer)) {
        multiplexer
    } else if (isTRUE(tmux)) {
        "tmux"
    } else if (isTRUE(screen)) {
        "screen"
    } else {
        NULL
    }
    if (!is.null(mux)) payload$multiplexer <- mux
    if (!is.null(input_files) && length(input_files) > 0) payload$input_files <- input_files
    return(api_request("/sessions", creds$public_key, creds$secret_key,
                       method = "POST", data = payload))
}

#' Destroy Session
#'
#' @param session_id Session ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
session_destroy <- function(session_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/sessions/", validate_resource_id(session_id)), creds$public_key, creds$secret_key,
                method = "DELETE")
    return(TRUE)
}

#' Freeze Session
#'
#' @param session_id Session ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
session_freeze <- function(session_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/sessions/", validate_resource_id(session_id), "/freeze"), creds$public_key, creds$secret_key,
                method = "POST")
    return(TRUE)
}

#' Unfreeze Session
#'
#' @param session_id Session ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
session_unfreeze <- function(session_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/sessions/", validate_resource_id(session_id), "/unfreeze"), creds$public_key, creds$secret_key,
                method = "POST")
    return(TRUE)
}

#' Boost Session
#'
#' @param session_id Session ID
#' @param vcpu vCPU count
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
session_boost <- function(session_id, vcpu, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/sessions/", validate_resource_id(session_id), "/boost"), creds$public_key, creds$secret_key,
                method = "POST", data = list(vcpu = vcpu))
    return(TRUE)
}

#' Unboost Session
#'
#' @param session_id Session ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
session_unboost <- function(session_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    # An empty list() is sent (and signed) as the object {}
    api_request(paste0("/sessions/", validate_resource_id(session_id), "/unboost"), creds$public_key, creds$secret_key,
                method = "POST", data = list())
    return(TRUE)
}

#' Execute Command in Session
#'
#' @param session_id Session ID
#' @param command Command to execute
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Execution result
#' @export
session_execute <- function(session_id, command, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request(paste0("/sessions/", validate_resource_id(session_id), "/execute"), creds$public_key, creds$secret_key,
                          method = "POST", data = list(language = "bash", code = command))
    return(resolve_service_execute(result, creds$public_key, creds$secret_key))
}

# =============================================================================
# Service Library Functions
# =============================================================================

#' List Services
#'
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list of services
#' @export
service_list <- function(public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request("/services", creds$public_key, creds$secret_key)
    return(result$services %||% list())
}

#' Get Service Details
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Service details
#' @export
service_get <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/services/", validate_resource_id(service_id)), creds$public_key, creds$secret_key))
}

#' Create Service
#'
#' @param name Service name
#' @param ports Comma-separated ports
#' @param domains Comma-separated custom domains (sent as custom_domains array)
#' @param bootstrap Bootstrap command
#' @param network Network mode
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @param os Target OS: "linux" or "freebsd" (optional, API default linux)
#' @return Created service details
#' @export
service_create <- function(name, ports = NULL, domains = NULL, bootstrap = NULL,
                           network = "semitrusted", public_key = NULL, secret_key = NULL,
                           os = NULL) {
    payload <- with_os(list(name = name), os)
    creds <- get_credentials(public_key, secret_key)
    if (!is.null(ports)) payload$ports <- parse_ports_list(ports)
    # as.list keeps a single domain a JSON array under auto_unbox
    if (!is.null(domains)) {
        d_vec <- trimws(strsplit(domains, ",", fixed = TRUE)[[1]])
        d_vec <- d_vec[nzchar(d_vec)]
        if (length(d_vec) > 0) payload$custom_domains <- as.list(d_vec)
    }
    if (!is.null(bootstrap)) payload$bootstrap <- bootstrap
    if (network != "semitrusted") payload$network_mode <- network
    return(api_request("/services", creds$public_key, creds$secret_key,
                       method = "POST", data = payload))
}

#' Destroy Service
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_destroy <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request_with_sudo(paste0("/services/", validate_resource_id(service_id)), creds$public_key, creds$secret_key,
                          method = "DELETE")
    return(TRUE)
}

#' Freeze Service
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_freeze <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/services/", validate_resource_id(service_id), "/freeze"), creds$public_key, creds$secret_key,
                method = "POST")
    return(TRUE)
}

#' Unfreeze Service
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_unfreeze <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/services/", validate_resource_id(service_id), "/unfreeze"), creds$public_key, creds$secret_key,
                method = "POST")
    return(TRUE)
}

#' Lock Service
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_lock <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/services/", validate_resource_id(service_id), "/lock"), creds$public_key, creds$secret_key,
                method = "POST")
    return(TRUE)
}

#' Unlock Service
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_unlock <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request_with_sudo(paste0("/services/", validate_resource_id(service_id), "/unlock"), creds$public_key, creds$secret_key,
                          method = "POST", data = list())
    return(TRUE)
}

#' Update Custom Domains for a Service
#'
#' @param service_id Service ID
#' @param domains Character vector or list of domain strings
#' @param action "custom_domains" (replace), "add" (merge), or "remove" (subtract)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return API response list with updated domains
#' @export
service_update_domains <- function(service_id, domains = character(0), action = "custom_domains",
                                   public_key = NULL, secret_key = NULL) {
    if (!(action %in% c("custom_domains", "add", "remove"))) {
        stop(sprintf("Invalid action '%s': must be 'custom_domains', 'add', or 'remove'", action))
    }
    creds <- get_credentials(public_key, secret_key)
    domain_vec <- trimws(as.character(unlist(domains)))
    domain_vec <- domain_vec[nzchar(domain_vec)]
    payload <- list()
    # as.list keeps a single or empty domain vector a JSON array under auto_unbox
    payload[[action]] <- as.list(domain_vec)
    return(api_request(paste0("/services/", validate_resource_id(service_id), "/domains"),
                       creds$public_key, creds$secret_key,
                       method = "PUT", data = payload))
}

#' Set Unfreeze On Demand
#'
#' @param service_id Service ID
#' @param enabled TRUE to enable
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_set_unfreeze_on_demand <- function(service_id, enabled, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/services/", validate_resource_id(service_id)), creds$public_key, creds$secret_key,
                method = "PATCH", data = list(unfreeze_on_demand = enabled))
    return(TRUE)
}

#' Set Show-Freeze-Page for Service
#'
#' @param service_id Service ID
#' @param enabled TRUE to show freeze page
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_set_show_freeze_page <- function(service_id, enabled, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/services/", validate_resource_id(service_id)), creds$public_key, creds$secret_key,
                method = "PATCH", data = list(show_freeze_page = enabled))
    return(TRUE)
}

#' Redeploy Service
#'
#' @param service_id Service ID
#' @param bootstrap New bootstrap command (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_redeploy <- function(service_id, bootstrap = NULL, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    payload <- if (!is.null(bootstrap)) list(bootstrap = bootstrap) else list()
    api_request(paste0("/services/", validate_resource_id(service_id), "/redeploy"), creds$public_key, creds$secret_key,
                method = "POST", data = payload)
    return(TRUE)
}

#' Get Service Logs
#'
#' @param service_id Service ID
#' @param all_logs Get all logs (default: FALSE)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Logs string
#' @export
service_logs <- function(service_id, all_logs = FALSE, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    endpoint <- if (all_logs) paste0("/services/", validate_resource_id(service_id), "/logs?all=true")
                else paste0("/services/", validate_resource_id(service_id), "/logs")
    result <- api_request(endpoint, creds$public_key, creds$secret_key)
    return(result$log %||% result$logs %||% "")
}

#' Execute Command in Service
#'
#' @param service_id Service ID
#' @param command Command to execute
#' @param timeout_ms Timeout in milliseconds (positive integer, sent as timeout)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Execution result
#' @export
service_execute <- function(service_id, command, timeout_ms = 30000,
                            public_key = NULL, secret_key = NULL) {
    if (!is.numeric(timeout_ms) || length(timeout_ms) != 1 || is.na(timeout_ms) ||
        timeout_ms < 1 || timeout_ms != floor(timeout_ms)) {
        stop(sprintf("invalid timeout '%s' (expected a positive integer)",
                     paste(as.character(timeout_ms), collapse = " ")), call. = FALSE)
    }
    creds <- get_credentials(public_key, secret_key)
    result <- api_request(paste0("/services/", validate_resource_id(service_id), "/execute"), creds$public_key, creds$secret_key,
                          method = "POST", data = list(command = command, timeout = as.integer(timeout_ms)))
    return(resolve_service_execute(result, creds$public_key, creds$secret_key))
}

# POST /services/:id/execute may answer 202 with only a job_id (no stdout).
# Poll GET /jobs/:job_id (1s backoff growing to 5s, capped at max_wait
# seconds) until our job reaches a terminal status, then return its result.
# Stops loudly on timeout; never fabricates output.
resolve_service_execute <- function(result, public_key, secret_key, max_wait = 600) {
    in_flight <- is.list(result) && !is.null(result$status) && length(result$status) == 1 &&
        !is.na(result$status) && (as.character(result$status) %in% c("pending", "running", "queued"))
    if (!is.list(result) || is.null(result$job_id) || length(result$job_id) != 1 ||
        is.na(result$job_id) || !nzchar(as.character(result$job_id)) ||
        (!is.null(result$stdout) && !in_flight)) {
        return(result)
    }
    job_id <- validate_resource_id(as.character(result$job_id))
    terminal <- c("completed", "failed", "timeout", "cancelled")
    start_time <- Sys.time()
    delay <- 1
    repeat {
        job <- get_job(job_id, public_key, secret_key)
        if (is.list(job) && !is.null(job$status) && job$status %in% terminal) {
            # Some responses nest output under $result; flatten it for callers
            if (is.list(job$result)) {
                for (k in c("stdout", "stderr", "exit_code", "error", "artifacts")) {
                    if (is.null(job[[k]]) && !is.null(job$result[[k]])) job[[k]] <- job$result[[k]]
                }
            }
            return(job)
        }
        elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
        if (elapsed >= max_wait) {
            stop(sprintf("service execute job %s did not finish within %d seconds", job_id, as.integer(max_wait)),
                 call. = FALSE)
        }
        Sys.sleep(min(delay, max(0, max_wait - elapsed)))
        delay <- min(delay * 1.5, 5)
    }
}

#' Get Service Environment
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Environment content
#' @export
service_env_get <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request(paste0("/services/", validate_resource_id(service_id), "/env"), creds$public_key, creds$secret_key)
    return(result$env %||% "")
}

#' Set Service Environment
#'
#' @param service_id Service ID
#' @param env_content Environment content
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_env_set <- function(service_id, env_content, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    # PUT /services/{id}/env takes the .env text as text/plain
    return(api_request_text(paste0("/services/", validate_resource_id(service_id), "/env"), creds$public_key, creds$secret_key,
                            env_content))
}

#' Delete Service Environment
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_env_delete <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/services/", validate_resource_id(service_id), "/env"), creds$public_key, creds$secret_key,
                method = "DELETE")
    return(TRUE)
}

#' Export Service Environment
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Exported environment
#' @export
service_env_export <- function(service_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request(paste0("/services/", validate_resource_id(service_id), "/env/export"), creds$public_key, creds$secret_key,
                          method = "POST", data = list())
    return(result$env %||% result$content %||% result$export %||% "")
}

#' Resize Service
#'
#' @param service_id Service ID
#' @param vcpu vCPU count
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
service_resize <- function(service_id, vcpu, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/services/", validate_resource_id(service_id)), creds$public_key, creds$secret_key,
                method = "PATCH", data = list(vcpu = vcpu))
    return(TRUE)
}

#' Fork Service
#'
#' Fork a service into a new service (POST /services/{id}/fork).
#'
#' @param service_id Service ID to fork
#' @param name Optional name for the forked service
#' @param ports Optional comma-separated ports string or integer vector/list (1..65535)
#' @param vcpu Optional vCPU count (1..8)
#' @param network_mode Optional network mode ("zerotrust" or "semitrusted")
#' @param start Optional logical (FALSE to create without starting)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Forked service details
#' @export
service_fork <- function(service_id, name = NULL, ports = NULL, vcpu = NULL,
                         network_mode = NULL, start = NULL,
                         public_key = NULL, secret_key = NULL) {
    sid <- validate_resource_id(service_id)
    payload <- list()
    if (!is.null(name) && nzchar(as.character(name))) {
        payload$name <- as.character(name)
    }
    if (!is.null(ports)) {
        if (is.character(ports)) {
            if (length(ports) != 1L || is.na(ports) || nzchar(ports)) {
                payload$ports <- parse_ports_list(ports)
            }
        } else if (length(ports) > 0L) {
            payload$ports <- parse_ports_list(ports)
        }
    }
    if (!is.null(vcpu)) {
        if (is.logical(vcpu) || !is.numeric(vcpu) || length(vcpu) != 1L ||
            is.na(vcpu) || !is.finite(vcpu) || vcpu != floor(vcpu) ||
            vcpu < 1 || vcpu > 8) {
            stop("vcpu must be an integer between 1 and 8", call. = FALSE)
        }
        payload$vcpu <- as.integer(vcpu)
    }
    if (!is.null(network_mode)) {
        if (!is.character(network_mode) || length(network_mode) != 1L || is.na(network_mode)) {
            stop("network_mode must be zerotrust or semitrusted", call. = FALSE)
        }
        if (nzchar(network_mode)) {
            if (!(network_mode %in% c("zerotrust", "semitrusted"))) {
                stop("network_mode must be zerotrust or semitrusted", call. = FALSE)
            }
            payload$network_mode <- network_mode
        }
    }
    if (!is.null(start)) {
        if (!is.logical(start) || length(start) != 1L || is.na(start)) {
            stop("start must be a boolean", call. = FALSE)
        }
        payload[["start"]] <- isTRUE(start)
    }
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/services/", sid, "/fork"), creds$public_key, creds$secret_key,
                       method = "POST", data = payload))
}

validate_max_unattended <- function(max_unattended) {
    if (is.null(max_unattended)) return(NULL)
    if (is.logical(max_unattended) || !is.numeric(max_unattended) || length(max_unattended) != 1L ||
        is.na(max_unattended) || !is.finite(max_unattended) || max_unattended != floor(max_unattended) ||
        max_unattended < 1 || max_unattended > 100) {
        stop("max_unattended must be an integer between 1 and 100", call. = FALSE)
    }
    return(as.integer(max_unattended))
}

#' Get Service Cron Entries
#'
#' Get a service's cron entries (GET /services/{id}/cron).
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Cron state and entries
#' @export
service_cron_get <- function(service_id, public_key = NULL, secret_key = NULL) {
    sid <- validate_resource_id(service_id)
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/services/", sid, "/cron"), creds$public_key, creds$secret_key,
                       method = "GET"))
}

#' Set Service Cron Entries
#'
#' Set a service's cron entries (PUT /services/{id}/cron).
#'
#' @param service_id Service ID
#' @param schedule Cron schedule string or list of list(schedule=..., command=...) entries
#' @param command Command string (when schedule is a string)
#' @param max_unattended Optional max_unattended integer (1..100)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Updated cron state
#' @export
service_cron_set <- function(service_id, schedule, command = NULL, max_unattended = NULL,
                             public_key = NULL, secret_key = NULL) {
    sid <- validate_resource_id(service_id)
    entries <- list()
    if (is.list(schedule)) {
        for (e in schedule) {
            if (!is.list(e) || is.null(e$schedule) || is.null(e$command) ||
                !nzchar(as.character(e$schedule)[1]) || !nzchar(as.character(e$command)[1])) {
                stop("Schedule and command are required", call. = FALSE)
            }
            entries[[length(entries) + 1L]] <- list(
                schedule = as.character(e$schedule)[1],
                command = as.character(e$command)[1]
            )
        }
    } else {
        if (is.null(schedule) || is.null(command) || length(schedule) != 1L || length(command) != 1L ||
            is.na(schedule) || is.na(command) || !nzchar(as.character(schedule)) || !nzchar(as.character(command))) {
            stop("Schedule and command are required", call. = FALSE)
        }
        entries[[1L]] <- list(
            schedule = as.character(schedule),
            command = as.character(command)
        )
    }
    if (length(entries) == 0L) {
        stop("Schedule and command are required", call. = FALSE)
    }
    # Unnamed list of named lists ensures jsonlite::toJSON(..., auto_unbox = TRUE)
    # always serializes even a single entry as a JSON array [{"schedule":...,"command":...}].
    payload <- list(entries = unname(entries))
    mu <- validate_max_unattended(max_unattended)
    if (!is.null(mu)) {
        payload$max_unattended <- mu
    }
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/services/", sid, "/cron"), creds$public_key, creds$secret_key,
                       method = "PUT", data = payload))
}

#' Sync Service Cron Entries
#'
#' Sync cron entries from /etc/crontabs/root (PUT /services/{id}/cron with {"sync_crontab": true}).
#'
#' @param service_id Service ID
#' @param max_unattended Optional max_unattended integer (1..100)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Updated cron state
#' @export
service_cron_sync <- function(service_id, max_unattended = NULL,
                              public_key = NULL, secret_key = NULL) {
    sid <- validate_resource_id(service_id)
    payload <- list(sync_crontab = TRUE)
    mu <- validate_max_unattended(max_unattended)
    if (!is.null(mu)) {
        payload$max_unattended <- mu
    }
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/services/", sid, "/cron"), creds$public_key, creds$secret_key,
                       method = "PUT", data = payload))
}

#' Clear Service Cron Entries
#'
#' Remove all cron entries for a service (DELETE /services/{id}/cron).
#'
#' @param service_id Service ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Response
#' @export
service_cron_clear <- function(service_id, public_key = NULL, secret_key = NULL) {
    sid <- validate_resource_id(service_id)
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/services/", sid, "/cron"), creds$public_key, creds$secret_key,
                       method = "DELETE"))
}

# =============================================================================
# Snapshot Library Functions
# =============================================================================

#' List Snapshots
#'
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list of snapshots
#' @export
snapshot_list <- function(public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request("/snapshots", creds$public_key, creds$secret_key)
    return(result$snapshots %||% list())
}

#' Get Snapshot Details
#'
#' @param snapshot_id Snapshot ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Snapshot details
#' @export
snapshot_get <- function(snapshot_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/snapshots/", validate_resource_id(snapshot_id)), creds$public_key, creds$secret_key))
}

#' Snapshot Session
#'
#' @param session_id Session ID
#' @param name Snapshot name (optional)
#' @param hot Hot snapshot (default: FALSE)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Snapshot ID
#' @export
snapshot_session <- function(session_id, name = NULL, hot = FALSE,
                             public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    payload <- list()
    if (!is.null(name)) payload$name <- name
    if (hot) payload$hot <- TRUE
    result <- api_request(paste0("/sessions/", validate_resource_id(session_id), "/snapshot"), creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result$id %||% "")
}

#' Snapshot Service
#'
#' @param service_id Service ID
#' @param name Snapshot name (optional)
#' @param hot Hot snapshot (default: FALSE)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Snapshot ID
#' @export
snapshot_service <- function(service_id, name = NULL, hot = FALSE,
                             public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    payload <- list()
    if (!is.null(name)) payload$name <- name
    if (hot) payload$hot <- TRUE
    result <- api_request(paste0("/services/", validate_resource_id(service_id), "/snapshot"), creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result$id %||% "")
}

#' Restore Snapshot
#'
#' @param snapshot_id Snapshot ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
snapshot_restore <- function(snapshot_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/snapshots/", validate_resource_id(snapshot_id), "/restore"), creds$public_key, creds$secret_key,
                method = "POST", data = list())
    return(TRUE)
}

#' Delete Snapshot
#'
#' @param snapshot_id Snapshot ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
snapshot_delete <- function(snapshot_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request_with_sudo(paste0("/snapshots/", validate_resource_id(snapshot_id)), creds$public_key, creds$secret_key,
                          method = "DELETE")
    return(TRUE)
}

#' Lock Snapshot
#'
#' @param snapshot_id Snapshot ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
snapshot_lock <- function(snapshot_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/snapshots/", validate_resource_id(snapshot_id), "/lock"), creds$public_key, creds$secret_key,
                method = "POST")
    return(TRUE)
}

#' Unlock Snapshot
#'
#' @param snapshot_id Snapshot ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
snapshot_unlock <- function(snapshot_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request_with_sudo(paste0("/snapshots/", validate_resource_id(snapshot_id), "/unlock"), creds$public_key, creds$secret_key,
                          method = "POST", data = list())
    return(TRUE)
}

#' Clone Snapshot
#'
#' @param snapshot_id Snapshot ID
#' @param clone_type "session" or "service"
#' @param name Name for cloned resource (optional)
#' @param ports Ports for service (optional)
#' @param shell Shell for session (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Cloned resource ID
#' @export
snapshot_clone <- function(snapshot_id, clone_type, name = NULL, ports = NULL, shell = NULL,
                           public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    payload <- list(type = clone_type)
    if (!is.null(name)) payload$name <- name
    if (!is.null(ports)) payload$ports <- parse_ports_list(ports)
    if (!is.null(shell)) payload$shell <- shell
    result <- api_request(paste0("/snapshots/", validate_resource_id(snapshot_id), "/clone"), creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result$service_id %||% result$session_id %||% result$id %||% "")
}

# =============================================================================
# Image Library Functions
# =============================================================================

#' List Images
#'
#' @param filter Filter type (optional: "owned", "shared", "public")
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return A list of images
#' @export
image_list <- function(filter = NULL, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    endpoint <- "/images"
    if (!is.null(filter) && nzchar(filter)) {
        if (!(filter %in% c("owned", "shared", "public"))) {
            stop(sprintf("invalid image filter '%s' (expected owned, shared, or public)",
                         paste(as.character(filter), collapse = " ")), call. = FALSE)
        }
        endpoint <- paste0("/images/", validate_resource_id(filter))
    }
    result <- api_request(endpoint, creds$public_key, creds$secret_key)
    return(result$images %||% list())
}

#' Get Image Details
#'
#' @param image_id Image ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Image details
#' @export
image_get <- function(image_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    return(api_request(paste0("/images/", validate_resource_id(image_id)), creds$public_key, creds$secret_key))
}

#' Publish Image
#'
#' @param source_type "service" or "snapshot"
#' @param source_id Source ID
#' @param name Image name (optional)
#' @param description Image description (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Image ID
#' @export
image_publish <- function(source_type, source_id, name = NULL, description = NULL,
                          public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    payload <- list(source_type = source_type, source_id = source_id)
    if (!is.null(name)) payload$name <- name
    if (!is.null(description)) payload$description <- description
    result <- api_request("/images", creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result$job_id %||% result$id %||% "")
}

#' Delete Image
#'
#' @param image_id Image ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
image_delete <- function(image_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request_with_sudo(paste0("/images/", validate_resource_id(image_id)), creds$public_key, creds$secret_key,
                          method = "DELETE")
    return(TRUE)
}

#' Lock Image
#'
#' @param image_id Image ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
image_lock <- function(image_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/images/", validate_resource_id(image_id), "/lock"), creds$public_key, creds$secret_key,
                method = "POST")
    return(TRUE)
}

#' Unlock Image
#'
#' @param image_id Image ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
image_unlock <- function(image_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request_with_sudo(paste0("/images/", validate_resource_id(image_id), "/unlock"), creds$public_key, creds$secret_key,
                          method = "POST", data = list())
    return(TRUE)
}

#' Set Image Visibility
#'
#' @param image_id Image ID
#' @param visibility "private", "unlisted", or "public"
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
image_set_visibility <- function(image_id, visibility, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/images/", validate_resource_id(image_id), "/visibility"), creds$public_key, creds$secret_key,
                method = "POST", data = list(visibility = visibility))
    return(TRUE)
}

#' Grant Image Access
#'
#' @param image_id Image ID
#' @param trusted_api_key API key to grant access
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
image_grant_access <- function(image_id, trusted_api_key, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/images/", validate_resource_id(image_id), "/grant"), creds$public_key, creds$secret_key,
                method = "POST", data = list(api_key = trusted_api_key))
    return(TRUE)
}

#' Revoke Image Access
#'
#' @param image_id Image ID
#' @param trusted_api_key API key to revoke access
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
image_revoke_access <- function(image_id, trusted_api_key, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request(paste0("/images/", validate_resource_id(image_id), "/revoke"), creds$public_key, creds$secret_key,
                method = "POST", data = list(api_key = trusted_api_key))
    return(TRUE)
}

#' List Trusted Keys for Image
#'
#' @param image_id Image ID
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return List of trusted API keys
#' @export
image_list_trusted <- function(image_id, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    result <- api_request(paste0("/images/", validate_resource_id(image_id), "/trusted"), creds$public_key, creds$secret_key)
    return(result$trusted_keys %||% result$trusted %||% list())
}

#' Transfer Image
#'
#' @param image_id Image ID
#' @param to_api_key Target API key
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return TRUE on success
#' @export
image_transfer <- function(image_id, to_api_key, public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    api_request_with_sudo(paste0("/images/", validate_resource_id(image_id), "/transfer"), creds$public_key, creds$secret_key,
                          method = "POST", data = list(to_api_key = to_api_key))
    return(TRUE)
}

#' Spawn Service from Image
#'
#' @param image_id Image ID
#' @param name Service name (optional)
#' @param ports Comma-separated ports (optional)
#' @param bootstrap Bootstrap command (optional)
#' @param network Network mode (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Service ID
#' @export
image_spawn <- function(image_id, name = NULL, ports = NULL, bootstrap = NULL, network = NULL,
                        public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    payload <- list()
    if (!is.null(name)) payload$name <- name
    if (!is.null(ports)) payload$ports <- parse_ports_list(ports)
    if (!is.null(bootstrap)) payload$bootstrap <- bootstrap
    if (!is.null(network)) payload$network_mode <- network
    result <- api_request(paste0("/images/", validate_resource_id(image_id), "/spawn"), creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result$service_id %||% result$id %||% "")
}

#' Clone Image
#'
#' @param image_id Image ID
#' @param name Clone name (optional)
#' @param description Clone description (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Cloned image ID
#' @export
image_clone <- function(image_id, name = NULL, description = NULL,
                        public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    payload <- list()
    if (!is.null(name)) payload$name <- name
    if (!is.null(description)) payload$description <- description
    result <- api_request(paste0("/images/", validate_resource_id(image_id), "/clone"), creds$public_key, creds$secret_key,
                          method = "POST", data = payload)
    return(result$id %||% "")
}

# =============================================================================
# PaaS Logs Functions
# =============================================================================

# =============================================================================
# PaaS Logs — portal: GET {PORTAL}/logs/{source}[/stream]
# =============================================================================

logs_query <- function(params) {
    keep <- params[!vapply(params, function(v) is.null(v) || identical(v, ""), logical(1))]
    if (length(keep) == 0) return("")
    parts <- vapply(names(keep), function(k) paste0(k, "=", URLencode(as.character(keep[[k]]), reserved = TRUE)), character(1))
    paste0("?", paste(parts, collapse = "&"))
}

# Signed headers for a portal GET. HMAC covers "ts:GET:<path>:" (path only,
# no query) - the portal verifies conn.request_path.
portal_headers <- function(path, public_key, secret_key, extra = list()) {
    h <- list(`Authorization` = paste("Bearer", public_key), `User-Agent` = "un-cli/2.0")
    if (!is.null(secret_key) && secret_key != "") {
        timestamp <- as.character(as.integer(Sys.time()))
        h$`X-Timestamp` <- timestamp
        h$`X-Signature` <- compute_signature(secret_key, paste0(timestamp, ":GET:", path, ":"))
    }
    do.call(add_headers, c(h, extra))
}

# Batch logs request: list(status, body); status 0 on network failure
portal_logs_get <- function(source, lines, since, grep, level, public_key, secret_key) {
    path <- paste0("/logs/", source)
    url <- paste0(PORTAL_BASE, path, logs_query(list(lines = as.character(lines), since = since, grep = grep, level = level)))
    tryCatch({
        response <- GET(url, portal_headers(path, public_key, secret_key), timeout(300), NO_REDIRECT)
        list(status = status_code(response), body = content(response, "text", encoding = "UTF-8"))
    }, error = function(e) list(status = 0L, body = conditionMessage(e)))
}

#' Fetch PaaS Logs (portal /logs/{source})
#'
#' @param source Log source ("all", "api", "portal", "pool/cammy", "pool/ai")
#' @param lines Number of lines
#' @param since Time window ("1m", "5m", "1h", "1d")
#' @param grep Filter pattern (optional)
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @param level Minimum log level (optional)
#' @return Parsed JSON response (list), or NULL on error
#' @export
logs_fetch <- function(source = "all", lines = 100, since = "5m", grep = NULL,
                       public_key = NULL, secret_key = NULL, level = NULL) {
    creds <- get_credentials(public_key, secret_key)
    r <- portal_logs_get(source, lines, since, grep, level, creds$public_key, creds$secret_key)
    if (r$status != 200) return(NULL)
    tryCatch(fromJSON(r$body, simplifyVector = FALSE), error = function(e) NULL)
}

#' Stream PaaS Logs over SSE (portal /logs/{source}/stream)
#'
#' Calls callback(source, line) per log line; reconnects with backoff
#' (2s doubling to 30s) adding since=<gap>s. Returns the HTTP status that
#' ended the stream (401/403 = auth failed).
#' @export
logs_stream <- function(source = "all", grep = NULL, level = NULL, callback = NULL,
                        public_key = NULL, secret_key = NULL, reconnect = TRUE) {
    creds <- get_credentials(public_key, secret_key)
    if (is.null(callback)) callback <- function(src, line) cat(line, "\n", sep = "")
    path <- paste0("/logs/", source, "/stream")
    delay <- 2; is_reconnect <- FALSE; last_recv <- 0
    repeat {
        since <- if (is_reconnect && last_recv > 0) paste0(max(10, as.integer(Sys.time()) - last_recv + 5), "s") else NULL
        url <- paste0(PORTAL_BASE, path, logs_query(list(grep = grep, level = level, since = since)))
        buf <- ""
        t0 <- as.integer(Sys.time())
        handle_chunk <- function(x) {
            buf <<- paste0(buf, rawToChar(x))
            repeat {
                pos <- regexpr("\n\n", buf, fixed = TRUE)
                if (pos < 0) break
                event <- substr(buf, 1, pos - 1)
                buf <<- substr(buf, pos + 2, nchar(buf))
                for (ln in strsplit(event, "\n", fixed = TRUE)[[1]]) {
                    if (!startsWith(ln, "data: ")) next
                    payload <- substring(ln, 7)
                    if (payload == ":keepalive") next
                    obj <- tryCatch(fromJSON(payload, simplifyVector = FALSE), error = function(e) NULL)
                    if (is.list(obj)) {
                        if (!is.null(obj$line)) { callback(obj$source, obj$line); last_recv <<- as.integer(Sys.time()) }
                    } else {
                        callback(NULL, payload); last_recv <<- as.integer(Sys.time())
                    }
                }
            }
        }
        status <- tryCatch({
            response <- GET(url, portal_headers(path, creds$public_key, creds$secret_key,
                                                list(`Accept` = "text/event-stream")),
                            write_stream(handle_chunk), config(http_version = 2L, low_speed_limit = 1L, low_speed_time = 120L, followlocation = FALSE))
            status_code(response)
        }, error = function(e) 0L)
        if (as.integer(Sys.time()) - t0 > 30) delay <- 2
        if (status %in% c(401L, 403L)) return(status)
        if (!(status == 200 || status == 0 || status >= 500)) return(status)
        if (!reconnect) return(status)
        Sys.sleep(delay)
        delay <- min(30, delay * 2)
        is_reconnect <- TRUE
    }
}

# Cursor path: a non-empty custom cursor_file (--cursor-file) is used as-is,
# relative to CWD, and never consults HOME; NULL/"" falls back to our default.
paas_cursor_custom <- function(cursor_file) {
    is.character(cursor_file) && length(cursor_file) == 1 && !is.na(cursor_file) && nzchar(cursor_file)
}

paas_cursor_path <- function(cursor_file = NULL) {
    if (paas_cursor_custom(cursor_file)) return(cursor_file)
    home_dir <- unsandbox_home_dir()
    if (is.null(home_dir)) return(NULL)
    file.path(home_dir, "paas_log_cursor")
}

paas_read_cursor <- function(cursor_file = NULL) {
    p <- paas_cursor_path(cursor_file)
    if (is.null(p) || is_symlink(p) || !file.exists(p)) return(NULL)
    ts <- suppressWarnings(as.numeric(trimws(readLines(p, n = 1, warn = FALSE))))
    if (length(ts) == 0 || is.na(ts) || ts <= 0) return(NULL)
    paste0(max(5, as.integer(Sys.time()) - ts), "s")
}

# Strict basename check for server-supplied artifact filenames (matches C's
# is_safe_artifact_filename): rejects NULL/NA/non-strings, empty, ".", "..", a
# leading "-", path separators ("/", "\\"), control characters (< 0x20, 0x7F)
# and names longer than 255 bytes.
is_safe_artifact_filename <- function(name) {
    if (!is.character(name) || length(name) != 1 || is.na(name)) return(FALSE)
    if (name == "" || name == "." || name == "..") return(FALSE)
    if (startsWith(name, "-")) return(FALSE)
    b <- as.integer(charToRaw(enc2utf8(name)))
    if (length(b) > 255) return(FALSE)
    if (any(b == 0x2f | b == 0x5c | b < 0x20 | b == 0x7f)) return(FALSE)
    TRUE
}

# Atomic private write: refuse symlinks (dangling ones too); exclusively
# create a random 0700 staging dir in our target's directory (mkdir is
# O_EXCL-atomic, retried on collision), create our 0600 temp inside it BEFORE
# any content is written, then rename over our target. Staging is removed on
# any error. Base R has no O_EXCL open, so our private dir provides exclusivity.
# Returns TRUE / FALSE.
write_private_atomic <- function(path, content, mode = "0600") {
    if (is_symlink(path)) return(FALSE)
    old_umask <- Sys.umask("077")
    on.exit(Sys.umask(old_umask), add = TRUE)
    stage <- NULL
    for (i in 1:10) {
        cand <- tempfile(pattern = paste0(".", basename(path), "."), tmpdir = dirname(path), fileext = ".tmp")
        if (dir.create(cand, showWarnings = FALSE, mode = "0700")) { stage <- cand; break }
    }
    if (is.null(stage)) return(FALSE)
    on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)
    tmp <- file.path(stage, "data")
    ok <- tryCatch({
        if (!file.create(tmp, showWarnings = FALSE)) stop("create failed")
        if (!Sys.chmod(tmp, mode, use_umask = FALSE)) stop("chmod failed")
        con <- file(tmp, open = "wb")
        tryCatch(if (is.raw(content)) writeBin(content, con) else writeChar(content, con, eos = NULL, useBytes = TRUE),
                 finally = close(con))
        file.rename(tmp, path)
    }, error = function(e) FALSE)
    isTRUE(ok)
}

# Only our default ~/.unsandbox is created & tightened to 0700; a custom
# cursor_file never creates or chmods its parent directory.
paas_write_cursor <- function(cursor_file = NULL) {
    p <- paas_cursor_path(cursor_file)
    if (is.null(p)) return(invisible(NULL))
    if (!paas_cursor_custom(cursor_file)) {
        d <- dirname(p)
        if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
        if (!is_symlink(d)) Sys.chmod(d, "0700", use_umask = FALSE)
    }
    tryCatch(write_private_atomic(p, paste0(as.integer(Sys.time()), "\n")), error = function(e) NULL)
}

paas_print_tagged <- function(src, line) {
    if (is.null(src)) { cat(line, "\n", sep = ""); return(invisible()) }
    tag <- formatC(src, width = -12, flag = "-")
    if (nzchar(Sys.getenv("NO_COLOR"))) cat(tag, " ", line, "\n", sep = "")
    else cat("\033[36m", tag, "\033[0m ", line, "\n", sep = "")
    flush(stdout())
}

PAAS_LOGS_HELP <- "Usage: un.r paas logs [options]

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

Portal: UNSANDBOX_PORTAL_URL (default https://unsandbox.com)
Requires a partner API key with log access enabled.
"

# `paas logs` CLI (mirrors the C client). args: argv after "logs".
cmd_paas_logs <- function(args, account_index = -1) {
    o <- list(source = "all", lines = 100L, follow = FALSE, json = FALSE, help = FALSE)
    i <- 1
    nxt <- function() if (i + 1 <= length(args)) args[i + 1] else NULL
    while (i <= length(args)) {
        a <- args[i]; v <- nxt(); used <- FALSE
        if (a == "-p" && !is.null(v)) { o$pk <- v; used <- TRUE }
        else if (a == "-k" && !is.null(v)) { o$sk <- v; used <- TRUE }
        else if (a == "--source" && !is.null(v)) { o$source <- v; used <- TRUE }
        else if (a == "--all") o$source <- "all"
        else if (a == "--api") o$source <- "api"
        else if (a == "--portal") o$source <- "portal"
        else if (a == "--pool" && !is.null(v)) { o$source <- paste0("pool/", v); used <- TRUE }
        else if (a %in% c("--lines", "-n") && !is.null(v)) {
            n <- suppressWarnings(as.integer(v)); if (is.na(n)) n <- 0L
            o$lines <- max(1L, min(10000L, n)); used <- TRUE
        }
        else if (a == "--since" && !is.null(v)) { o$since <- v; used <- TRUE }
        else if (a == "--grep" && !is.null(v)) { o$grep <- v; used <- TRUE }
        else if (a %in% c("--level", "-l") && !is.null(v)) { o$level <- v; used <- TRUE }
        else if (a %in% c("--follow", "-f")) o$follow <- TRUE
        else if (a == "--json") o$json <- TRUE
        else if (a == "--cursor-file" && !is.null(v)) { o$cursor_file <- v; used <- TRUE }
        else if (startsWith(a, "--cursor-file=")) o$cursor_file <- substring(a, nchar("--cursor-file=") + 1)
        else if (a %in% c("-h", "--help")) o$help <- TRUE
        i <- i + (if (used) 2 else 1)
    }
    if (o$help) { cat(PAAS_LOGS_HELP, file = stderr()); quit(status = 0) }
    creds <- tryCatch(
        if (!is.null(o$pk) && !is.null(o$sk)) list(public_key = o$pk, secret_key = o$sk)
        else get_credentials(account_index = account_index),
        error = function(e) { cat("Error: API credentials required.\n", file = stderr()); quit(status = 1) })
    if (o$follow) {
        cat(sprintf("Streaming %s logs... (Ctrl+C to stop)\n", o$source), file = stderr())
        st <- tryCatch(
            logs_stream(o$source, o$grep, o$level, paas_print_tagged, creds$public_key, creds$secret_key),
            interrupt = function(e) {
                paas_write_cursor(o$cursor_file)
                cat("\nStream stopped.\n", file = stderr())
                quit(status = 0)
            })
        if (st %in% c(401L, 403L)) cat(sprintf("Error: HTTP %d (auth failed)\n", st), file = stderr())
        else cat(sprintf("Error: HTTP %d\n", st), file = stderr())
        quit(status = 1)
    }
    since <- if (!is.null(o$since)) o$since else { cur <- paas_read_cursor(o$cursor_file); if (is.null(cur)) "5m" else cur }
    r <- portal_logs_get(o$source, o$lines, since, o$grep, o$level, creds$public_key, creds$secret_key)
    if (r$status == 0) { cat(sprintf("Error: Network error fetching logs: %s\n", r$body), file = stderr()); quit(status = 1) }
    if (r$status != 200) {
        obj <- tryCatch(fromJSON(r$body, simplifyVector = FALSE), error = function(e) NULL)
        msg <- if (is.list(obj) && is.character(obj$error) && nzchar(obj$error)) paste0(" — ", obj$error) else ""
        cat(sprintf("Error: HTTP %d%s\n", r$status, msg), file = stderr())
        quit(status = 1)
    }
    paas_write_cursor(o$cursor_file)
    if (o$json) { cat(r$body, "\n", sep = ""); quit(status = 0) }
    obj <- tryCatch(fromJSON(r$body, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(obj) || is.null(obj$lines)) { cat("Error: Invalid response format\n", file = stderr()); quit(status = 1) }
    is_all <- !is.null(obj$sources)
    for (e in obj$lines) {
        if (is.list(e)) {
            if (is_all) paas_print_tagged(e$source, e$line) else cat(e$line, "\n", sep = "")
        } else cat(e, "\n", sep = "")
    }
    quit(status = 0)
}

cmd_paas <- function(args, account_index = -1) {
    if (length(args) == 0) {
        cat("Usage: un.r paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n", file = stderr())
        quit(status = 1)
    }
    if (args[1] == "logs") cmd_paas_logs(args[-1], account_index)
    cat(sprintf("Error: Unknown paas command '%s'\n", args[1]), file = stderr())
    quit(status = 1)
}

# =============================================================================
# Utility Functions
# =============================================================================

#' Validate API Keys
#'
#' @param public_key API public key (optional)
#' @param secret_key API secret key (optional)
#' @return Validation result
#' @export
validate_keys <- function(public_key = NULL, secret_key = NULL) {
    creds <- get_credentials(public_key, secret_key)
    timestamp <- as.integer(Sys.time())
    body <- ""
    message <- paste(timestamp, "POST", "/keys/validate", body, sep = ":")
    signature <- compute_signature(creds$secret_key, message)

    response <- tryCatch({
        POST(
            paste0(API_BASE, "/keys/validate"),
            add_headers(
                "Authorization" = paste("Bearer", creds$public_key),
                "X-Timestamp" = as.character(timestamp),
                "X-Signature" = signature,
                "Content-Type" = "application/json"
            ),
            body = body,
            encode = "raw",
            NO_REDIRECT
        )
    }, error = function(e) {
        return(list(valid = FALSE, error = conditionMessage(e)))
    })

    if (inherits(response, "list")) return(response)
    return(content(response, as = "parsed"))
}

#' Health Check
#'
#' @return TRUE if API is healthy
#' @export
health_check <- function() {
    tryCatch({
        response <- GET(paste0(API_BASE, "/health"), NO_REDIRECT, timeout(10))
        return(status_code(response) == 200)
    }, error = function(e) {
        return(FALSE)
    })
}

#' Get SDK Version
#'
#' @return Version string
#' @export
sdk_version <- function() {
    return("4.4.0")
}

#' HMAC Sign
#'
#' @param secret_key Secret key
#' @param message Message to sign
#' @return HMAC-SHA256 signature
#' @export
hmac_sign <- function(secret_key, message) {
    return(hmac(secret_key, message, algo = "sha256"))
}

# Null coalescing operator
`%||%` <- function(a, b) if (is.null(a)) b else a

# =============================================================================
# Client Class (R6)
# =============================================================================

#' Unsandbox Client Class
#'
#' An R6 class providing an object-oriented interface to the Unsandbox API.
#' Stores credentials for reuse across multiple API calls.
#'
#' @description
#' The Client class provides a convenient way to interact with the Unsandbox API
#' when making multiple calls. It stores credentials and provides methods for
#' all API operations.
#'
#' @export
#' @examples
#' \dontrun{
#' # Create client with environment credentials
#' client <- Client$new()
#'
#' # Create client with explicit credentials
#' client <- Client$new(public_key = "unsb-pk-xxxx", secret_key = "unsb-sk-xxxx")
#'
#' # Execute code
#' result <- client$execute("print('Hello')", "python")
#'
#' # Async execution
#' job <- client$execute_async("import time; time.sleep(10)", "python")
#' result <- client$wait(job$job_id)
#' }
Client <- NULL

# Only create if R6 is available
if (requireNamespace("R6", quietly = TRUE)) {
    Client <- R6::R6Class("Client",
        public = list(
            #' @field public_key The API public key
            public_key = NULL,
            #' @field secret_key The API secret key
            secret_key = NULL,

            #' @description
            #' Create a new Unsandbox client
            #' @param public_key Optional public key (uses credential chain if not provided)
            #' @param secret_key Optional secret key (uses credential chain if not provided)
            initialize = function(public_key = NULL, secret_key = NULL) {
                creds <- get_credentials(public_key, secret_key)
                self$public_key <- creds$public_key
                self$secret_key <- creds$secret_key
            },

            #' @description Execute code synchronously
            #' @param code Source code to execute
            #' @param language Programming language
            #' @param env Environment variables
            #' @param input_files Input files
            #' @param network Network mode
            #' @param timeout Execution timeout
            execute = function(code, language, env = NULL, input_files = NULL,
                               network = "zerotrust", timeout = NULL) {
                execute(code, language, env, input_files, network, timeout,
                        self$public_key, self$secret_key)
            },

            #' @description Execute code asynchronously
            #' @param code Source code to execute
            #' @param language Programming language
            #' @param env Environment variables
            #' @param input_files Input files
            #' @param network Network mode
            execute_async = function(code, language, env = NULL, input_files = NULL,
                                     network = "zerotrust") {
                execute_async(code, language, env, input_files, network,
                              self$public_key, self$secret_key)
            },

            #' @description Get job status
            #' @param job_id Job ID
            get_job = function(job_id) {
                get_job(job_id, self$public_key, self$secret_key)
            },

            #' @description Wait for job completion
            #' @param job_id Job ID
            #' @param poll_interval Poll interval in seconds
            #' @param max_wait Maximum wait time
            wait = function(job_id, poll_interval = 1, max_wait = 300) {
                wait(job_id, poll_interval, max_wait, self$public_key, self$secret_key)
            },

            #' @description Cancel a job
            #' @param job_id Job ID
            cancel_job = function(job_id) {
                cancel_job(job_id, self$public_key, self$secret_key)
            },

            #' @description List jobs
            #' @param status Filter by status
            #' @param limit Maximum number of jobs
            list_jobs = function(status = NULL, limit = 50) {
                list_jobs(status, limit, self$public_key, self$secret_key)
            },

            #' @description Run code from file
            #' @param filepath Path to source file
            #' @param env Environment variables
            #' @param network Network mode
            run = function(filepath, env = NULL, network = "zerotrust") {
                run(filepath, env, network, self$public_key, self$secret_key)
            },

            #' @description Run code from file asynchronously
            #' @param filepath Path to source file
            #' @param env Environment variables
            #' @param network Network mode
            run_async = function(filepath, env = NULL, network = "zerotrust") {
                run_async(filepath, env, network, self$public_key, self$secret_key)
            },

            #' @description List supported languages
            languages = function() {
                languages(self$public_key, self$secret_key)
            }
        )
    )
}

# =============================================================================
# CLI Helper Functions
# =============================================================================

read_env_file <- function(path) {
    if (!file.exists(path)) {
        cat(sprintf("%sError: Env file not found: %s%s\n", RED, path, RESET), file = stderr())
        quit(status = 1)
    }
    return(paste(readLines(path, warn = FALSE), collapse = "\n"))
}

build_env_content <- function(envs, env_file) {
    lines <- c()
    if (!is.null(envs)) {
        lines <- c(lines, envs)
    }
    if (!is.null(env_file) && env_file != "") {
        content <- read_env_file(env_file)
        for (line in strsplit(content, "\n")[[1]]) {
            trimmed <- trimws(line)
            if (nchar(trimmed) > 0 && !startsWith(trimmed, "#")) {
                lines <- c(lines, trimmed)
            }
        }
    }
    return(paste(lines, collapse = "\n"))
}

cmd_service_env <- function(args) {
    keys <- resolve_cli_credentials(args)
    public_key <- keys$public_key
    secret_key <- keys$secret_key

    action <- args$env_action
    target <- args$env_target

    if (action == "status") {
        if (is.null(target) || target == "") {
            cat(sprintf("%sError: service env status requires service ID%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/services/", validate_resource_id(target), "/env"), public_key, secret_key)
        if (!is.null(result$has_vault) && result$has_vault) {
            cat(sprintf("%sVault: configured%s\n", GREEN, RESET))
            if (!is.null(result$env_count)) {
                cat(sprintf("Variables: %s\n", result$env_count))
            }
            if (!is.null(result$updated_at)) {
                cat(sprintf("Updated: %s\n", result$updated_at))
            }
        } else {
            cat(sprintf("%sVault: not configured%s\n", YELLOW, RESET))
        }
        return()
    }

    if (action == "set") {
        if (is.null(target) || target == "") {
            cat(sprintf("%sError: service env set requires service ID%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        if ((is.null(args$svc_envs) || length(args$svc_envs) == 0) && (is.null(args$svc_env_file) || args$svc_env_file == "")) {
            cat(sprintf("%sError: service env set requires -e or --env-file%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        env_content <- build_env_content(args$svc_envs, args$svc_env_file)
        if (nchar(env_content) > MAX_ENV_CONTENT_SIZE) {
            cat(sprintf("%sError: Env content exceeds maximum size of 64KB%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        if (api_request_text(paste0("/services/", validate_resource_id(target), "/env"), public_key, secret_key, env_content)) {
            cat(sprintf("%sVault updated for service %s%s\n", GREEN, target, RESET))
        } else {
            cat(sprintf("%sError: Failed to update vault%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        return()
    }

    if (action == "export") {
        if (is.null(target) || target == "") {
            cat(sprintf("%sError: service env export requires service ID%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/services/", validate_resource_id(target), "/env/export"), public_key, secret_key, method = "POST", data = list())
        exported <- if (!is.null(result$env)) result$env else result$content
        if (!is.null(exported)) {
            cat(exported)
        }
        return()
    }

    if (action == "delete") {
        if (is.null(target) || target == "") {
            cat(sprintf("%sError: service env delete requires service ID%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/services/", validate_resource_id(target), "/env"), public_key, secret_key, method = "DELETE")
        cat(sprintf("%sVault deleted for service %s%s\n", GREEN, target, RESET))
        return()
    }

    cat(sprintf("%sError: Unknown env action: %s%s\n", RED, action, RESET), file = stderr())
    cat("Usage: un.r service env <status|set|export|delete> <service_id>\n", file = stderr())
    quit(status = 1)
}

cmd_execute <- function(args) {
    keys <- resolve_cli_credentials(args)
    public_key <- keys$public_key
    secret_key <- keys$secret_key

    if (!is.null(args$language)) {
        # -s LANGUAGE CODE: inline code
        language <- args$language
        code <- args$source_file
    } else {
        filename <- args$source_file
        if (!file.exists(filename)) {
            cat(sprintf("%sError: File not found: %s%s\n", RED, filename, RESET), file = stderr())
            quit(status = 1)
        }

        language <- detect_language(filename)
        if (language == "unknown") {
            cat(sprintf("%sError: Cannot detect language for %s%s\n", RED, filename, RESET), file = stderr())
            quit(status = 1)
        }

        code <- paste(readLines(filename, warn = FALSE), collapse = "\n")
    }

    # Build request payload
    payload <- with_os(list(language = language, code = code), args$os)

    # Add environment variables
    if (!is.null(args$env)) {
        env_vars <- list()
        for (e in args$env) {
            if (grepl("=", e)) {
                parts <- strsplit(e, "=", fixed = TRUE)[[1]]
                k <- parts[1]
                v <- paste(parts[-1], collapse = "=")
                env_vars[[k]] <- v
            }
        }
        if (length(env_vars) > 0) {
            payload$env <- env_vars
        }
    }

    # Add input files
    input_files <- collect_input_files(args$files, args$file_paths)
    if (length(input_files) > 0) {
        payload$input_files <- input_files
    }

    # Add options (-o DIR implies -a)
    want_artifacts <- (!is.null(args$artifacts) && isTRUE(args$artifacts)) || !is.null(args$output_dir)
    if (want_artifacts) {
        payload$return_artifact <- TRUE
    }
    if (!is.null(args$network)) {
        payload$network_mode <- args$network
    }

    # Execute
    result <- api_request("/execute", public_key, secret_key, method = "POST", data = payload)
    # HTTP 202 Accepted: our code runs as a job; poll its job_id until done
    result <- resolve_service_execute(result, public_key, secret_key)

    # Print output
    if (!is.null(result$stdout) && result$stdout != "") {
        cat(BLUE, result$stdout, RESET, sep = "")
    }
    if (!is.null(result$stderr) && result$stderr != "") {
        cat(RED, result$stderr, RESET, sep = "", file = stderr())
    }

    # Save artifacts
    if (want_artifacts && !is.null(result$artifacts)) {
        out_dir <- if (!is.null(args$output_dir)) args$output_dir else "."
        dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
        for (artifact in result$artifacts) {
            filename <- artifact$filename
            if (!is_safe_artifact_filename(filename)) {
                shown <- if (is.character(filename) && length(filename) == 1) filename else "(null)"
                cat(sprintf("%sError: refusing unsafe artifact filename '%s'%s\n", RED, shown, RESET), file = stderr())
                quit(status = 1)
            }
            content <- base64enc::base64decode(what = artifact$content_base64)
            # filename is a validated basename, so our path stays inside out_dir
            path <- file.path(out_dir, filename)
            # Refuse symlinks; private staging temp + rename, owner-only rwx (0700)
            if (!write_private_atomic(path, content, mode = "0700")) {
                cat(sprintf("%sError: could not write artifact %s (symlink or unwritable)%s\n", RED, path, RESET), file = stderr())
                quit(status = 1)
            }
            cat(sprintf("%sSaved: %s%s\n", GREEN, path, RESET), file = stderr())
        }
    }

    raw_code <- result$exit_code
    exit_code <- if (is.null(raw_code) || length(raw_code) != 1) {
        0L
    } else {
        parsed <- suppressWarnings(as.numeric(raw_code))
        if (is.na(parsed) || parsed != floor(parsed)) 1L
        else if (parsed < 0 || parsed > 255) 1L
        else as.integer(parsed)
    }
    if (exit_code == 0L && !is.null(result$status) && length(result$status) == 1 &&
        result$status %in% c("failed", "timeout", "cancelled")) {
        exit_code <- 1L
    }
    final_code <- if (exit_code == 0L) 0L else if (exit_code >= 1L && exit_code <= 255L) as.integer(exit_code) else 1L
    quit(status = final_code)
}

cmd_session <- function(args) {
    keys <- resolve_cli_credentials(args)
    public_key <- keys$public_key
    secret_key <- keys$secret_key

    if (!is.null(args$list) && args$list) {
        result <- api_request("/sessions", public_key, secret_key)
        sessions <- if (!is.null(result$sessions)) result$sessions else list()
        if (length(sessions) == 0) {
            cat("No active sessions\n")
        } else {
            cat(sprintf("%-40s %-10s %-10s %s\n", "ID", "Shell", "Status", "Created"))
            for (s in sessions) {
                cat(sprintf("%-40s %-10s %-10s %s\n",
                    if (!is.null(s$id)) s$id else "N/A",
                    if (!is.null(s$shell)) s$shell else "N/A",
                    if (!is.null(s$status)) s$status else "N/A",
                    if (!is.null(s$created_at)) s$created_at else "N/A"))
            }
        }
        return()
    }

    if (!is.null(args$kill)) {
        result <- api_request(paste0("/sessions/", validate_resource_id(args$kill)), public_key, secret_key, method = "DELETE")
        cat(sprintf("%sSession terminated: %s%s\n", GREEN, args$kill, RESET))
        return()
    }

    if (!is.null(args$sleep)) {
        session_freeze(args$sleep, public_key = public_key, secret_key = secret_key)
        cat(sprintf("%sSession frozen: %s%s\n", GREEN, args$sleep, RESET))
        return()
    }

    if (!is.null(args$wake)) {
        session_unfreeze(args$wake, public_key = public_key, secret_key = secret_key)
        cat(sprintf("%sSession unfreezing: %s%s\n", GREEN, args$wake, RESET))
        return()
    }

    if (!is.null(args$boost)) {
        vcpu <- if (!is.null(args$vcpu)) args$vcpu else 2L
        if (is.na(vcpu) || vcpu < 1L || vcpu > 8L) {
            cat(sprintf("%sError: vCPU must be between 1 and 8%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        session_boost(args$boost, vcpu, public_key = public_key, secret_key = secret_key)
        cat(sprintf("%sSession boosted: %s%s\n", GREEN, args$boost, RESET))
        return()
    }

    if (!is.null(args$unboost)) {
        session_unboost(args$unboost, public_key = public_key, secret_key = secret_key)
        cat(sprintf("%sSession unboosted: %s%s\n", GREEN, args$unboost, RESET))
        return()
    }

    if (!is.null(args$snapshot_id)) {
        payload <- list()
        if (!is.null(args$snapshot_name)) {
            payload$name <- args$snapshot_name
        }
        if (!is.null(args$hot) && args$hot) {
            payload$hot <- TRUE
        }

        cat(sprintf("%sCreating snapshot of session %s...%s\n", YELLOW, args$snapshot_id, RESET), file = stderr())
        result <- api_request(paste0("/sessions/", validate_resource_id(args$snapshot_id), "/snapshot"), public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sSnapshot created successfully%s\n", GREEN, RESET))
        cat(sprintf("Snapshot ID: %s\n", if (!is.null(result$id)) result$id else "N/A"))
        return()
    }

    if (!is.null(args$restore_id)) {
        # --restore takes snapshot ID directly, calls /snapshots/:id/restore
        cat(sprintf("%sRestoring from snapshot %s...%s\n", YELLOW, args$restore_id, RESET), file = stderr())
        result <- api_request(paste0("/snapshots/", validate_resource_id(args$restore_id), "/restore"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sSession restored from snapshot%s\n", GREEN, RESET))
        return()
    }

    # Create new session
    shell_val <- if (!is.null(args$shell)) args$shell else "bash"
    payload <- with_os(list(shell = shell_val), args$os)

    if (!is.null(args$network)) {
        payload$network_mode <- args$network
    }

    if (!is.null(args$vcpu)) {
        payload$vcpu <- args$vcpu
    }

    if (!is.null(args$multiplexer) && nzchar(args$multiplexer)) {
        payload$multiplexer <- args$multiplexer
    }

    # Add input files
    input_files <- collect_input_files(args$files, args$file_paths)
    if (length(input_files) > 0) {
        payload$input_files <- input_files
    }

    cat(sprintf("%sCreating session...%s\n", YELLOW, RESET))
    result <- api_request("/sessions", public_key, secret_key, method = "POST", data = payload)
    cat(sprintf("%sSession created: %s%s\n", GREEN, result$session_id %||% result$id %||% "N/A", RESET))
    cat(sprintf("%s(Interactive sessions require WebSocket - use un2 for full support)%s\n", YELLOW, RESET))
}

#' Get Languages Cache Path
#'
#' Returns the path to the languages cache file.
#'
#' @return Path to ~/.unsandbox/languages.json, or NULL when HOME is unset or
#'   empty (no cache then: never fall back to "." or a shared directory)
#' @keywords internal
get_languages_cache_path <- function() {
    dir <- unsandbox_home_dir()
    if (is.null(dir)) return(NULL)
    return(file.path(dir, "languages.json"))
}

#' Load Languages Cache
#'
#' Loads languages from the cache file if it exists and is not expired.
#'
#' @return Vector of language names, or NULL if cache is missing/expired
#' @keywords internal
load_languages_cache <- function() {
    cache_path <- get_languages_cache_path()

    if (is.null(cache_path) || !file.exists(cache_path)) {
        return(NULL)
    }
    # Refuse symlinks (base R has no O_NOFOLLOW) and anything but a regular file
    if (is_symlink(cache_path) || isTRUE(file.info(cache_path)$isdir)) {
        return(NULL)
    }

    tryCatch({
        content <- paste(readLines(cache_path, warn = FALSE), collapse = "\n")
        data <- fromJSON(content)
        timestamp <- data$timestamp
        now <- as.integer(Sys.time())

        if (!is.null(timestamp) && (now - timestamp) < LANGUAGES_CACHE_TTL) {
            return(data$languages)
        } else {
            return(NULL)
        }
    }, error = function(e) {
        return(NULL)
    })
}

#' Save Languages Cache
#'
#' Saves languages to the cache file.
#'
#' @param languages Vector of language names
#' @keywords internal
save_languages_cache <- function(languages) {
    cache_path <- get_languages_cache_path()
    if (is.null(cache_path)) return(invisible(NULL))
    cache_dir <- dirname(cache_path)

    # Ensure our private (0700) directory exists
    if (!dir.exists(cache_dir)) {
        dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE, mode = "0700")
        Sys.chmod(cache_dir, "0700", use_umask = FALSE)
    }

    timestamp <- as.integer(Sys.time())
    data <- list(languages = languages, timestamp = timestamp)

    # Atomic 0600 temp + rename; refuses a symlink at cache_path
    tryCatch({
        write_private_atomic(cache_path, paste0(toJSON(data, auto_unbox = TRUE), "\n"))
    }, error = function(e) {
        # Ignore write errors
    })
}

cmd_languages <- function(args) {
    # Try to load from cache first
    langs <- load_languages_cache()

    if (is.null(langs)) {
        # Cache miss or expired, fetch from API
        keys <- resolve_cli_credentials(args)
        public_key <- keys$public_key
        secret_key <- keys$secret_key

        result <- api_request("/languages", public_key, secret_key)
        langs <- result$languages
        save_languages_cache(langs)
    }

    if (!is.null(args$json_output) && args$json_output) {
        # JSON output - print as JSON array
        cat(toJSON(langs, auto_unbox = TRUE), "\n")
    } else {
        # Default output - one language per line
        for (lang in langs) {
            cat(lang, "\n")
        }
    }
}

# The accounts.csv our credentials came from, or NULL (arguments / env vars).
# Mirrors get_credentials' tiers and its row counting.
credentials_csv_path <- function(account_index = -1) {
    idx <- account_index
    if (is.na(idx) || idx < 0) {
        if (Sys.getenv("UNSANDBOX_PUBLIC_KEY") != "" && Sys.getenv("UNSANDBOX_SECRET_KEY") != "") {
            return(NULL)
        }
        idx <- parse_env_account_index()
    }
    home_dir <- unsandbox_home_dir()
    for (accounts_file in c(if (!is.null(home_dir)) file.path(home_dir, "accounts.csv"), "accounts.csv")) {
        if (is_symlink(accounts_file) || !file.exists(accounts_file)) next
        n <- 0
        for (line in readLines(accounts_file, warn = FALSE)) {
            trimmed <- trimws(line)
            if (nchar(trimmed) == 0 || startsWith(trimmed, "#")) next
            parts <- strsplit(trimmed, ",")[[1]]
            if (length(parts) >= 2 && startsWith(parts[1], "unsb-pk-") && startsWith(parts[2], "unsb-sk-")) {
                n <- n + 1
            }
        }
        if (!is.na(idx) && idx >= 0L && n > idx) return(accounts_file)
    }
    return(NULL)
}

# Replace our secret (2nd field) on the line whose 1st field equals public_key.
# Every other line, field, comment and our order stay as they are.
# Refuses symlinks; private 0600 temp in our same directory, then rename.
rewrite_accounts_csv <- function(path, public_key, new_secret) {
    if (is_symlink(path)) return(FALSE)
    size <- file.info(path)$size
    if (is.na(size)) return(FALSE)
    txt <- if (size > 0) readChar(path, size, useBytes = TRUE) else ""
    lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
    changed <- FALSE
    for (i in seq_along(lines)) {
        line <- lines[i]
        if (startsWith(trimws(line), "#")) next
        fields <- strsplit(line, ",", fixed = TRUE)[[1]]
        if (length(fields) >= 2 && trimws(fields[1]) == public_key) {
            # strsplit drops a trailing empty field; keep it.
            trailing <- if (endsWith(line, ",")) "," else ""
            cr <- if (length(fields) == 2 && endsWith(fields[2], "\r")) "\r" else ""
            fields[2] <- paste0(new_secret, cr)
            lines[i] <- paste0(paste(fields, collapse = ","), trailing)
            changed <- TRUE
            break
        }
    }
    if (!changed) return(FALSE)
    out <- paste(lines, collapse = "\n")
    if (endsWith(txt, "\n")) out <- paste0(out, "\n")
    return(write_private_atomic(path, out))
}

# POST /keys/self/rotate-secret, body {}, signed. Returns list(status, data).
rotate_secret_request <- function(public_key, secret_key, otp = NULL, challenge = NULL) {
    endpoint <- "/keys/self/rotate-secret"
    body <- "{}"
    timestamp <- as.integer(Sys.time())
    hdrs <- c(
        `Content-Type` = "application/json",
        `Authorization` = paste("Bearer", public_key),
        `X-Timestamp` = as.character(timestamp),
        `X-Signature` = compute_signature(secret_key, paste0(timestamp, ":POST:", endpoint, ":", body))
    )
    if (!is.null(otp)) {
        hdrs <- c(hdrs, `X-Sudo-OTP` = otp, `X-Sudo-Challenge` = if (is.null(challenge)) "" else challenge)
    }
    tryCatch({
        response <- POST(paste0(API_BASE, endpoint), add_headers(.headers = hdrs),
                         body = body, encode = "raw", timeout(120), NO_REDIRECT)
        text <- content(response, "text", encoding = "UTF-8")
        data <- tryCatch(fromJSON(text), error = function(e) list())
        if (!is.list(data)) data <- list()
        list(status = status_code(response), data = data, text = text, response = response)
    }, error = function(e) {
        list(status = 0, data = list(error = conditionMessage(e)), text = "", response = NULL)
    })
}

# un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
cmd_key_rotate <- function(args) {
    account_index <- if (!is.null(args$account_index)) args$account_index else -1
    keys <- tryCatch(resolve_cli_credentials(args), error = function(e) NULL)
    if (is.null(keys) || keys$secret_key == "") {
        cat(sprintf("%sError: no credentials found%s\n", RED, RESET), file = stderr())
        quit(status = 3)
    }
    public_key <- keys$public_key
    secret_key <- keys$secret_key
    unsandbox_dir <- unsandbox_home_dir()
    if (is.null(unsandbox_dir)) {
        cat(sprintf("%sError: HOME is not set; cannot store rotation challenge%s\n", RED, RESET), file = stderr())
        quit(status = 2)
    }
    challenge_file <- file.path(unsandbox_dir, paste0(
        "rotate-", substr(digest(public_key, algo = "sha256", serialize = FALSE), 1, 16), ".challenge"))

    if (!is.null(args$otp)) {
        if (is_symlink(challenge_file)) {
            cat(sprintf("%sError: refusing to read symlinked challenge file %s%s\n", RED, challenge_file, RESET), file = stderr())
            quit(status = 2)
        }
        if (!file.exists(challenge_file)) {
            cat(sprintf("%sError: no rotation in progress; run: un key --rotate%s\n", RED, RESET), file = stderr())
            quit(status = 2)
        }
        challenge <- trimws(paste(readLines(challenge_file, warn = FALSE), collapse = ""))
        resp <- rotate_secret_request(public_key, secret_key, trimws(args$otp), challenge)
        # Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx so a
        # mistyped code or a rate limit can be retried.
        if ((resp$status >= 200 && resp$status < 300) || resp$status %in% c(404L, 410L)) {
            unlink(challenge_file)
        }
    } else {
        resp <- rotate_secret_request(public_key, secret_key)
        if (resp$status == 428) {
            challenge <- if (!is.null(resp$data$challenge_id)) resp$data$challenge_id else ""
            if (isatty(stdin())) {
                cat("One-time code emailed to the key owner.\n", file = stderr())
                cat("Code: ", file = stderr())
                con <- file("stdin")
                otp <- trimws(readLines(con, n = 1, warn = FALSE))
                close(con)
                if (length(otp) == 0 || otp == "") {
                    cat(sprintf("%sError: cancelled%s\n", RED, RESET), file = stderr())
                    quit(status = 1)
                }
                resp <- rotate_secret_request(public_key, secret_key, otp, challenge)
            } else {
                # Refuses symlinks; private 0600 temp in our same directory,
                # then rename into place: the challenge is never
                # world-readable, even briefly.
                old_umask <- Sys.umask("077")
                dir.create(unsandbox_dir, showWarnings = FALSE, recursive = TRUE, mode = "0700")
                Sys.umask(old_umask)
                Sys.chmod(unsandbox_dir, "700", use_umask = FALSE)
                if (!write_private_atomic(challenge_file, challenge)) {
                    cat(sprintf("%sError: could not save rotation challenge to %s%s\n", RED, challenge_file, RESET), file = stderr())
                    quit(status = 1)
                }
                cat("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n")
                return(invisible())
            }
        }
    }

    if (resp$status != 200) {
        err <- resp$data$error
        if (resp$status == 403 && identical(err, "email_required")) {
            cat(sprintf("%sError: this key has no email; add one or use POST /keys/recover%s\n", RED, RESET), file = stderr())
            quit(status = 3)
        }
        if (resp$status == 401) {
            cat(sprintf("%sError: authentication failed%s\n", RED, RESET), file = stderr())
            quit(status = 3)
        }
        if (is_payment_rate(resp$status, resp$text)) {
            stop_on_http_error(resp$status, resp$text, resp$response, exit_status = 4)
        }
        msg <- if (!is.null(resp$data$message)) resp$data$message else if (!is.null(err)) err else paste("HTTP", resp$status)
        cat(sprintf("%sError: %s%s\n", RED, msg, RESET), file = stderr())
        quit(status = 4)
    }
    new_secret <- resp$data$secret
    if (is.null(new_secret) || new_secret == "") {
        cat(sprintf("%sError: API returned no secret%s\n", RED, RESET), file = stderr())
        quit(status = 4)
    }

    csv_path <- credentials_csv_path(account_index)
    if (!is.null(csv_path) && rewrite_accounts_csv(csv_path, public_key, new_secret)) {
        cat(sprintf("Secret rotated. Updated %s (public key %s).\n", csv_path, public_key))
    } else {
        cat(sprintf("New secret (shown once, store it now): %s\n", new_secret))
        cat("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n")
    }
    invisible(NULL)
}

# Strict browser-launch check: http(s) scheme, non-empty host, no userinfo,
# and no whitespace or control characters anywhere in the URL.
is_safe_browser_url <- function(url) {
    if (!is.character(url) || length(url) != 1 || is.na(url)) return(FALSE)
    if (grepl("[[:cntrl:][:space:]]", url) || grepl("\x7f", url, useBytes = TRUE)) return(FALSE)
    m <- regmatches(url, regexec("^[Hh][Tt][Tt][Pp][Ss]?://([^/?#]*)", url))[[1]]
    if (length(m) < 2) return(FALSE)
    authority <- m[2]
    if (grepl("@", authority, fixed = TRUE)) return(FALSE)
    host <- sub(":[0-9]*$", "", authority)
    nzchar(host)
}

cmd_key <- function(args) {
    if (!is.null(args$rotate) && args$rotate) {
        return(invisible(cmd_key_rotate(args)))
    }
    keys <- resolve_cli_credentials(args)
    public_key <- keys$public_key
    secret_key <- keys$secret_key

    # --buy-credit: open our portal's buy credit page
    if (!is.null(args$buy_credit) && args$buy_credit) {
        buy_credit_url <- paste0(PORTAL_BASE, "/buy-credit?key=",
                                 URLencode(as.character(public_key %||% ""), reserved = TRUE))
        if (!is_safe_browser_url(buy_credit_url)) {
            cat(sprintf("%sError: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        cat("Opening buy credit page in browser...\n")
        cat(sprintf("If browser doesn't open, visit: %s\n", buy_credit_url))
        # system2() pastes args into a /bin/sh command line unquoted, so the
        # URL (built from UNSANDBOX_PORTAL_URL + key) always goes through
        # shQuote(); quotes, ;, $(...) stay inert. Windows: rundll32's
        # url.dll FileProtocolHandler (no ShellExecute verb/file guessing).
        if (.Platform$OS.type == "windows") {
            try(suppressWarnings(system2("rundll32", args = c("url.dll,FileProtocolHandler", buy_credit_url),
                                         stdout = FALSE, stderr = FALSE, wait = FALSE)), silent = TRUE)
        } else {
            rc <- suppressWarnings(system2("xdg-open", args = shQuote(buy_credit_url),
                                           stdout = FALSE, stderr = FALSE))
            if (!identical(as.integer(rc), 0L)) {
                suppressWarnings(system2("open", args = shQuote(buy_credit_url),
                                         stdout = FALSE, stderr = FALSE))
            }
        }
        return(invisible(NULL))
    }

    # Validate key
    url <- paste0(API_BASE, "/keys/validate")
    headers <- add_headers(
        `Content-Type` = "application/json",
        `Authorization` = paste("Bearer", public_key)
    )

    # Add HMAC signature if secret_key is present
    if (secret_key != "") {
        timestamp <- as.integer(Sys.time())
        sig_input <- paste0(timestamp, ":POST:/keys/validate:")
        signature <- hmac(secret_key, sig_input, algo = "sha256")
        headers <- add_headers(
            `Content-Type` = "application/json",
            `Authorization` = paste("Bearer", public_key),
            `X-Timestamp` = as.character(timestamp),
            `X-Signature` = signature
        )
    }

    response <- tryCatch(POST(url, headers, timeout(10), NO_REDIRECT), error = function(e) {
        cat(sprintf("%sError: Request failed: %s%s\n", RED, e$message, RESET), file = stderr())
        quit(status = 1)
    })
    code <- status_code(response)
    response_text <- content(response, "text", encoding = "UTF-8")
    result <- tryCatch(fromJSON(response_text), error = function(e) list())
    if (!is.list(result)) result <- list()

    if (code == 200) {
        state <- if (!is.null(result$status)) result$status else if (isTRUE(result$valid)) "active" else "invalid"
        reason <- paste("status", state)
    } else if (code == 401) {
        reason <- if (!is.null(result$error)) result$error else "unauthorized"
        state <- if (reason %in% c(":expired", "expired")) "expired" else if (reason %in% c(":suspended", "suspended")) "suspended" else "invalid"
    } else {
        stop_on_http_error(code, response_text, response, exit_status = 4)
        msg <- if (!is.null(result$error)) paste0(" ", result$error) else if (!is.null(result$message)) paste0(" ", result$message) else ""
        cat(sprintf("%sError: HTTP %d%s%s\n", RED, code, msg, RESET), file = stderr())
        quit(status = 4)
    }

    if (state == "expired") {
        cat(sprintf("%sExpired%s\n", RED, RESET))
        cat(sprintf("Public Key: %s\n", public_key))
        cat(sprintf("%sTo buy credit: Visit %s/buy-credit?key=%s%s\n", YELLOW, PORTAL_BASE, public_key, RESET))
        quit(status = 3)
    } else if (state == "suspended") {
        cat(sprintf("%sSuspended%s\n", RED, RESET))
        cat(sprintf("Public Key: %s\n", public_key))
        quit(status = 3)
    } else if (state != "active") {
        cat(sprintf("%sInvalid%s\n", RED, RESET))
        cat(sprintf("Public Key: %s\n", public_key))
        cat(sprintf("Reason: %s\n", reason))
        quit(status = 3)
    }

    expires <- "N/A"
    remaining <- "N/A"
    if (is.numeric(result$valid_through)) {
        secs <- floor(result$valid_through / 1000)
        expires <- format(as.POSIXct(secs, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        left <- secs - floor(as.numeric(Sys.time()))
        if (left <= 0) {
            remaining <- "expired"
        } else {
            remaining <- sprintf("%dd %dh %dm", as.integer(left %/% 86400), as.integer((left %% 86400) %/% 3600), as.integer((left %% 3600) %/% 60))
        }
    }
    cat(sprintf("%sValid%s\n", GREEN, RESET))
    cat(sprintf("Public Key: %s\n", public_key))
    # Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
    billing <- "N/A"
    if (is.character(result$billing) && length(result$billing) == 1 && nzchar(result$billing)) {
        billing <- result$billing
    } else if (is.numeric(result$tier) && length(result$tier) == 1) {
        billing <- if (result$tier == -1) "free" else if (result$tier == 0) "demo" else "credit"
    }
    cat(sprintf("Billing: %s\n", billing))
    cat(sprintf("Concurrency: %s\n", if (is.numeric(result$concurrency)) format(result$concurrency) else "N/A"))
    if (billing == "credit" && is.character(result$credit_balance_usd)) {
        cat(sprintf("Credit: $%s\n", result$credit_balance_usd))
    }
    cat(sprintf("Status: %s\n", if (!is.null(result$status)) result$status else "N/A"))
    cat(sprintf("Expires: %s\n", expires))
    cat(sprintf("Time Remaining: %s\n", remaining))
    invisible(NULL)
}

cmd_snapshot <- function(args) {
    keys <- resolve_cli_credentials(args)
    public_key <- keys$public_key
    secret_key <- keys$secret_key

    if (!is.null(args$list) && args$list) {
        result <- api_request("/snapshots", public_key, secret_key)
        snapshots <- if (!is.null(result$snapshots)) result$snapshots else list()
        if (length(snapshots) == 0) {
            cat("No snapshots found\n")
        } else {
            cat(sprintf("%-40s %-20s %-12s %-30s %s\n", "ID", "Name", "Type", "Source ID", "Size"))
            for (s in snapshots) {
                cat(sprintf("%-40s %-20s %-12s %-30s %s\n",
                    if (!is.null(s$id)) s$id else "N/A",
                    if (!is.null(s$name)) s$name else "-",
                    if (!is.null(s$source_type)) s$source_type else "N/A",
                    if (!is.null(s$source_id)) s$source_id else "N/A",
                    if (!is.null(s$size)) s$size else "N/A"))
            }
        }
        return()
    }

    if (!is.null(args$info)) {
        result <- api_request(paste0("/snapshots/", validate_resource_id(args$info)), public_key, secret_key)
        cat(sprintf("%sSnapshot Details%s\n\n", BLUE, RESET))
        cat(sprintf("Snapshot ID: %s\n", if (!is.null(result$id)) result$id else "N/A"))
        cat(sprintf("Name: %s\n", if (!is.null(result$name)) result$name else "-"))
        cat(sprintf("Source Type: %s\n", if (!is.null(result$source_type)) result$source_type else "N/A"))
        cat(sprintf("Source ID: %s\n", if (!is.null(result$source_id)) result$source_id else "N/A"))
        cat(sprintf("Size: %s\n", if (!is.null(result$size)) result$size else "N/A"))
        cat(sprintf("Created: %s\n", if (!is.null(result$created_at)) result$created_at else "N/A"))
        return()
    }

    if (!is.null(args$delete)) {
        result <- api_request_with_sudo(paste0("/snapshots/", validate_resource_id(args$delete)), public_key, secret_key, method = "DELETE")
        cat(sprintf("%sSnapshot deleted successfully%s\n", GREEN, RESET))
        return()
    }

    if (!is.null(args$snapshot_lock)) {
        result <- api_request(paste0("/snapshots/", validate_resource_id(args$snapshot_lock), "/lock"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sSnapshot locked: %s%s\n", GREEN, args$snapshot_lock, RESET))
        return()
    }

    if (!is.null(args$snapshot_unlock)) {
        result <- api_request_with_sudo(paste0("/snapshots/", validate_resource_id(args$snapshot_unlock), "/unlock"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sSnapshot unlocked: %s%s\n", GREEN, args$snapshot_unlock, RESET))
        return()
    }

    if (!is.null(args$clone)) {
        if (is.null(args$type)) {
            cat(sprintf("%sError: --type required for --clone (session or service)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        if (!(args$type %in% c("session", "service"))) {
            cat(sprintf("%sError: --type must be 'session' or 'service'%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }

        payload <- list(type = args$type)
        clone_name <- args$clone_name %||% args$name
        if (!is.null(clone_name)) {
            payload$name <- clone_name
        }
        if (!is.null(args$shell)) {
            payload$shell <- args$shell
        }
        if (!is.null(args$ports)) {
            payload$ports <- parse_ports_list(args$ports)
        }

        result <- api_request(paste0("/snapshots/", validate_resource_id(args$clone), "/clone"), public_key, secret_key, method = "POST", data = payload)

        if (args$type == "session") {
            cat(sprintf("%sSession created from snapshot%s\n", GREEN, RESET))
            cat(sprintf("Session ID: %s\n", result$session_id %||% result$id %||% "N/A"))
        } else {
            cat(sprintf("%sService created from snapshot%s\n", GREEN, RESET))
            cat(sprintf("Service ID: %s\n", result$service_id %||% result$id %||% "N/A"))
        }
        return()
    }

    cat(sprintf("%sError: Specify --list, --info ID, --delete ID, --lock ID, --unlock ID, or --clone ID --type TYPE%s\n", RED, RESET), file = stderr())
    quit(status = 1)
}

cmd_image <- function(args) {
    keys <- resolve_cli_credentials(args)
    public_key <- keys$public_key
    secret_key <- keys$secret_key

    if ((!is.null(args$list) && args$list) || !is.null(args$image_filter)) {
        endpoint <- "/images"
        if (!is.null(args$image_filter)) {
            if (!(args$image_filter %in% c("owned", "shared", "public"))) {
                cat(sprintf("%sError: image filter must be owned, shared, or public%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            endpoint <- paste0("/images/", args$image_filter)
        }
        result <- api_request(endpoint, public_key, secret_key)
        images <- if (!is.null(result$images)) result$images else list()
        if (length(images) == 0) {
            cat("No images found\n")
        } else {
            cat(sprintf("%-40s %-20s %-12s %s\n", "ID", "Name", "Visibility", "Created"))
            for (img in images) {
                cat(sprintf("%-40s %-20s %-12s %s\n",
                    if (!is.null(img$id)) img$id else "N/A",
                    if (!is.null(img$name)) img$name else "-",
                    if (!is.null(img$visibility)) img$visibility else "N/A",
                    if (!is.null(img$created_at)) img$created_at else "N/A"))
            }
        }
        return()
    }

    if (!is.null(args$image_info)) {
        result <- api_request(paste0("/images/", validate_resource_id(args$image_info)), public_key, secret_key)
        cat(sprintf("%sImage Details%s\n\n", BLUE, RESET))
        cat(sprintf("Image ID: %s\n", if (!is.null(result$id)) result$id else "N/A"))
        cat(sprintf("Name: %s\n", if (!is.null(result$name)) result$name else "-"))
        cat(sprintf("Visibility: %s\n", if (!is.null(result$visibility)) result$visibility else "N/A"))
        cat(sprintf("Created: %s\n", if (!is.null(result$created_at)) result$created_at else "N/A"))
        return()
    }

    if (!is.null(args$image_delete)) {
        result <- api_request_with_sudo(paste0("/images/", validate_resource_id(args$image_delete)), public_key, secret_key, method = "DELETE")
        cat(sprintf("%sImage deleted successfully%s\n", GREEN, RESET))
        return()
    }

    if (!is.null(args$image_lock)) {
        result <- api_request(paste0("/images/", validate_resource_id(args$image_lock), "/lock"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sImage locked successfully%s\n", GREEN, RESET))
        return()
    }

    if (!is.null(args$image_unlock)) {
        result <- api_request_with_sudo(paste0("/images/", validate_resource_id(args$image_unlock), "/unlock"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sImage unlocked successfully%s\n", GREEN, RESET))
        return()
    }

    if (!is.null(args$image_publish)) {
        if (is.null(args$source_type)) {
            cat(sprintf("%sError: --source-type required for --publish (service or snapshot)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        payload <- list(source_type = args$source_type, source_id = args$image_publish)
        if (!is.null(args$name)) {
            payload$name <- args$name
        }
        if (!is.null(args$description)) {
            payload$description <- args$description
        }
        result <- api_request("/images", public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sImage published successfully%s\n", GREEN, RESET))
        cat(sprintf("Job ID: %s\n", result$job_id %||% result$id %||% "N/A"))
        return()
    }

    if (!is.null(args$image_visibility)) {
        if (is.null(args$visibility_mode)) {
            cat(sprintf("%sError: visibility mode required (private, unlisted, or public)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        payload <- list(visibility = args$visibility_mode)
        result <- api_request(paste0("/images/", validate_resource_id(args$image_visibility), "/visibility"), public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sImage visibility set to %s%s\n", GREEN, args$visibility_mode, RESET))
        return()
    }

    if (!is.null(args$image_spawn)) {
        payload <- list()
        if (!is.null(args$name)) {
            payload$name <- args$name
        }
        if (!is.null(args$ports)) {
            payload$ports <- parse_ports_list(args$ports)
        }
        result <- api_request(paste0("/images/", validate_resource_id(args$image_spawn), "/spawn"), public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sService spawned from image%s\n", GREEN, RESET))
        cat(sprintf("Service ID: %s\n", result$service_id %||% result$id %||% "N/A"))
        return()
    }

    if (!is.null(args$image_clone)) {
        payload <- list()
        if (!is.null(args$name)) {
            payload$name <- args$name
        }
        if (!is.null(args$description)) {
            payload$description <- args$description
        }
        result <- api_request(paste0("/images/", validate_resource_id(args$image_clone), "/clone"), public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sImage cloned successfully%s\n", GREEN, RESET))
        cat(sprintf("Image ID: %s\n", if (!is.null(result$id)) result$id else "N/A"))
        return()
    }

    if (!is.null(args$image_grant)) {
        if (!nzchar(args$image_grant) || is.null(args$image_target_key)) {
            cat(sprintf("%sError: --grant requires ID and API key (--grant ID KEY)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/images/", validate_resource_id(args$image_grant), "/grant"), public_key, secret_key, method = "POST", data = list(api_key = args$image_target_key))
        cat(sprintf("%sImage %s access granted to %s%s\n", GREEN, args$image_grant, args$image_target_key, RESET))
        return()
    }

    if (!is.null(args$image_revoke)) {
        if (!nzchar(args$image_revoke) || is.null(args$image_target_key)) {
            cat(sprintf("%sError: --revoke requires ID and API key (--revoke ID KEY)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/images/", validate_resource_id(args$image_revoke), "/revoke"), public_key, secret_key, method = "POST", data = list(api_key = args$image_target_key))
        cat(sprintf("%sImage %s access revoked from %s%s\n", GREEN, args$image_revoke, args$image_target_key, RESET))
        return()
    }

    if (!is.null(args$image_trusted)) {
        if (!nzchar(args$image_trusted)) {
            cat(sprintf("%sError: --trusted requires image ID (--trusted ID)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/images/", validate_resource_id(args$image_trusted), "/trusted"), public_key, secret_key)
        trusted <- if (!is.null(result$trusted_keys)) result$trusted_keys else result$trusted
        # fromJSON simplifies an array of objects into a data.frame
        if (is.data.frame(trusted)) {
            trusted <- if (!is.null(trusted$api_key)) as.list(trusted$api_key) else list()
        }
        if (length(trusted) == 0) {
            cat("No trusted API keys.\n")
        } else {
            for (k in trusted) {
                if (is.list(k)) {
                    cat(sprintf("%s\n", if (!is.null(k$api_key)) k$api_key else "N/A"))
                } else {
                    cat(sprintf("%s\n", k))
                }
            }
        }
        return()
    }

    if (!is.null(args$image_transfer)) {
        if (!nzchar(args$image_transfer) || is.null(args$image_target_key)) {
            cat(sprintf("%sError: --transfer requires ID and API key (--transfer ID KEY)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request_with_sudo(paste0("/images/", validate_resource_id(args$image_transfer), "/transfer"), public_key, secret_key, method = "POST", data = list(to_api_key = args$image_target_key))
        cat(sprintf("%sImage %s transferred to %s%s\n", GREEN, args$image_transfer, args$image_target_key, RESET))
        return()
    }

    cat(sprintf("%sError: Specify --list, --owned, --shared, --public, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY%s\n", RED, RESET), file = stderr())
    quit(status = 1)
}

cmd_service <- function(args) {
    # Handle env subcommand
    if (!is.null(args$env_action) && args$env_action != "") {
        cmd_service_env(args)
        return()
    }

    if (!is.null(args$fork_cron_count) && args$fork_cron_count > 1L) {
        cat(sprintf("%sError: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear%s\n", RED, RESET), file = stderr())
        quit(status = 1)
    }
    if (!is.null(args$max_unattended) && is.null(args$cron_set) && is.null(args$cron_sync)) {
        cat(sprintf("%sError: --max-unattended applies to --cron-set or --cron-sync%s\n", RED, RESET), file = stderr())
        quit(status = 1)
    }
    if (isTRUE(args$no_start) && is.null(args$fork)) {
        cat(sprintf("%sError: --no-start applies to --fork%s\n", RED, RESET), file = stderr())
        quit(status = 1)
    }

    print_cron_state <- function(result, service_id) {
        c <- if (is.list(result) && is.list(result$cron)) result$cron else if (is.list(result)) result else list()
        cat(sprintf("Cron for %s\n", service_id))
        if (!is.null(c$paused)) {
            paused <- isTRUE(c$paused)
            why <- if (!is.null(c$pause_reason)) c$pause_reason else if (!is.null(c$paused_reason)) c$paused_reason else ""
            if (paused && nzchar(as.character(why))) {
                cat(sprintf("  Paused: yes (%s)\n", as.character(why)))
            } else {
                cat(sprintf("  Paused: %s\n", if (paused) "yes" else "no"))
            }
        }
        if (!is.null(c$unattended_runs) || !is.null(c$max_unattended)) {
            runs <- if (!is.null(c$unattended_runs)) c$unattended_runs else 0
            max_u <- if (!is.null(c$max_unattended)) c$max_unattended else "N/A"
            cat(sprintf("  Unattended runs: %s/%s\n", as.character(runs), as.character(max_u)))
        }
        nxt <- if (!is.null(c$next_run_at)) c$next_run_at else c$next_run
        nxt_str <- if (!is.null(nxt) && nzchar(as.character(nxt))) as.character(nxt) else "N/A"
        cat(sprintf("  Next run: %s\n", nxt_str))
        entries <- c$entries
        if (is.data.frame(entries) && nrow(entries) > 0L) {
            cat("  Entries:\n")
            for (idx in seq_len(nrow(entries))) {
                sched <- if ("schedule" %in% names(entries) && !is.na(entries$schedule[idx])) as.character(entries$schedule[idx]) else "?"
                cmd <- if ("command" %in% names(entries) && !is.na(entries$command[idx])) as.character(entries$command[idx]) else ""
                enext <- if ("next_run_at" %in% names(entries) && !is.na(entries$next_run_at[idx]) && nzchar(as.character(entries$next_run_at[idx]))) paste0("   (next ", entries$next_run_at[idx], ")") else ""
                cat(sprintf("    %-16s %s%s\n", sched, cmd, enext))
            }
        } else if (is.list(entries) && length(entries) > 0L) {
            cat("  Entries:\n")
            for (e in entries) {
                if (!is.list(e)) next
                sched <- if (!is.null(e$schedule)) as.character(e$schedule) else "?"
                cmd <- if (!is.null(e$command)) as.character(e$command) else ""
                enext <- if (!is.null(e$next_run_at) && nzchar(as.character(e$next_run_at))) paste0("   (next ", e$next_run_at, ")") else ""
                cat(sprintf("    %-16s %s%s\n", sched, cmd, enext))
            }
        } else {
            cat("  Entries: none\n")
        }
    }

    if (!is.null(args$fork)) {
        tryCatch({
            validate_resource_id(args$fork)
            if (!is.null(args$ports)) {
                parse_ports_list(args$ports)
            }
        }, error = function(e) {
            cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
            quit(status = 1)
        })
        if (!is.null(args$network) && !(args$network %in% c("zerotrust", "semitrusted"))) {
            cat(sprintf("%sError: --network must be zerotrust or semitrusted%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        keys <- resolve_cli_credentials(args)
        result <- tryCatch(
            service_fork(
                args$fork,
                name = args$name,
                ports = args$ports,
                vcpu = args$vcpu,
                network_mode = args$network,
                start = if (isTRUE(args$no_start)) FALSE else NULL,
                public_key = keys$public_key,
                secret_key = keys$secret_key
            ),
            error = function(e) {
                cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
                quit(status = 1)
            }
        )
        if (isTRUE(args$json_output)) {
            cat(as.character(toJSON(result, auto_unbox = TRUE)), "\n", sep = "")
        } else {
            new_id <- if (!is.null(result$service_id)) result$service_id else if (!is.null(result$id)) result$id else "N/A"
            cat(sprintf("%sService forked: %s%s\n", GREEN, new_id, RESET))
            if (!is.null(result$name)) cat(sprintf("Name: %s\n", result$name))
            if (!is.null(result$forked_from)) cat(sprintf("Forked from: %s\n", result$forked_from))
            if (!is.null(result$status)) cat(sprintf("Status: %s\n", result$status))
            if (!is.null(result$url)) cat(sprintf("URL: %s\n", result$url))
        }
        return()
    }

    if (!is.null(args$cron)) {
        tryCatch(validate_resource_id(args$cron), error = function(e) {
            cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
            quit(status = 1)
        })
        keys <- resolve_cli_credentials(args)
        result <- tryCatch(
            service_cron_get(args$cron, public_key = keys$public_key, secret_key = keys$secret_key),
            error = function(e) {
                cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
                quit(status = 1)
            }
        )
        if (isTRUE(args$json_output)) {
            cat(as.character(toJSON(result, auto_unbox = TRUE)), "\n", sep = "")
        } else {
            print_cron_state(result, args$cron)
        }
        return()
    }

    if (!is.null(args$cron_set)) {
        tryCatch({
            validate_resource_id(args$cron_set)
            if (is.null(args$cron_schedule) || !nzchar(args$cron_schedule) ||
                is.null(args$cron_command) || !nzchar(args$cron_command)) {
                stop("--cron-set needs a non-empty schedule and command", call. = FALSE)
            }
            validate_max_unattended(args$max_unattended)
        }, error = function(e) {
            cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
            quit(status = 1)
        })
        keys <- resolve_cli_credentials(args)
        result <- tryCatch(
            service_cron_set(args$cron_set, args$cron_schedule, args$cron_command,
                             max_unattended = args$max_unattended,
                             public_key = keys$public_key, secret_key = keys$secret_key),
            error = function(e) {
                cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
                quit(status = 1)
            }
        )
        if (isTRUE(args$json_output)) {
            cat(as.character(toJSON(result, auto_unbox = TRUE)), "\n", sep = "")
        } else {
            cat(sprintf("%sCron updated%s\n", GREEN, RESET))
            print_cron_state(result, args$cron_set)
        }
        return()
    }

    if (!is.null(args$cron_sync)) {
        tryCatch({
            validate_resource_id(args$cron_sync)
            validate_max_unattended(args$max_unattended)
        }, error = function(e) {
            cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
            quit(status = 1)
        })
        keys <- resolve_cli_credentials(args)
        result <- tryCatch(
            service_cron_sync(args$cron_sync, max_unattended = args$max_unattended,
                              public_key = keys$public_key, secret_key = keys$secret_key),
            error = function(e) {
                cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
                quit(status = 1)
            }
        )
        if (isTRUE(args$json_output)) {
            cat(as.character(toJSON(result, auto_unbox = TRUE)), "\n", sep = "")
        } else {
            cat(sprintf("%sCron updated%s\n", GREEN, RESET))
            print_cron_state(result, args$cron_sync)
        }
        return()
    }

    if (!is.null(args$cron_clear)) {
        tryCatch(validate_resource_id(args$cron_clear), error = function(e) {
            cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
            quit(status = 1)
        })
        keys <- resolve_cli_credentials(args)
        result <- tryCatch(
            service_cron_clear(args$cron_clear, public_key = keys$public_key, secret_key = keys$secret_key),
            error = function(e) {
                cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
                quit(status = 1)
            }
        )
        if (isTRUE(args$json_output)) {
            cat(as.character(toJSON(result, auto_unbox = TRUE)), "\n", sep = "")
        } else {
            cat(sprintf("%sCron cleared for %s%s\n", GREEN, args$cron_clear, RESET))
        }
        return()
    }

    keys <- resolve_cli_credentials(args)
    public_key <- keys$public_key
    secret_key <- keys$secret_key

    if (!is.null(args$list) && args$list) {
        result <- api_request("/services", public_key, secret_key)
        services <- if (!is.null(result$services)) result$services else list()
        if (length(services) == 0) {
            cat("No services\n")
        } else {
            cat(sprintf("%-20s %-15s %-10s %-15s %s\n", "ID", "Name", "Status", "Ports", "Domains"))
            for (s in services) {
                ports <- if (!is.null(s$ports)) paste(s$ports, collapse = ",") else ""
                domains <- if (!is.null(s$domains)) paste(s$domains, collapse = ",") else ""
                cat(sprintf("%-20s %-15s %-10s %-15s %s\n",
                    if (!is.null(s$id)) s$id else "N/A",
                    if (!is.null(s$name)) s$name else "N/A",
                    if (!is.null(s$status)) s$status else "N/A",
                    ports, domains))
            }
        }
        return()
    }

    if (!is.null(args$info)) {
        result <- api_request(paste0("/services/", validate_resource_id(args$info)), public_key, secret_key)
        cat(toJSON(result, pretty = TRUE, auto_unbox = TRUE), "\n")
        return()
    }

    if (!is.null(args$logs)) {
        result <- api_request(paste0("/services/", validate_resource_id(args$logs), "/logs?all=true"), public_key, secret_key)
        cat(if (!is.null(result$log)) result$log else if (!is.null(result$logs)) result$logs else "", "\n")
        return()
    }

    if (!is.null(args$tail)) {
        result <- api_request(paste0("/services/", validate_resource_id(args$tail), "/logs"), public_key, secret_key)
        cat(if (!is.null(result$log)) result$log else if (!is.null(result$logs)) result$logs else "", "\n")
        return()
    }

    if (!is.null(args$sleep)) {
        result <- api_request(paste0("/services/", validate_resource_id(args$sleep), "/freeze"), public_key, secret_key, method = "POST")
        cat(sprintf("%sService frozen: %s%s\n", GREEN, args$sleep, RESET))
        return()
    }

    if (!is.null(args$wake)) {
        result <- api_request(paste0("/services/", validate_resource_id(args$wake), "/unfreeze"), public_key, secret_key, method = "POST")
        cat(sprintf("%sService unfreezing: %s%s\n", GREEN, args$wake, RESET))
        return()
    }

    if (!is.null(args$destroy)) {
        result <- api_request_with_sudo(paste0("/services/", validate_resource_id(args$destroy)), public_key, secret_key, method = "DELETE")
        cat(sprintf("%sService destroyed: %s%s\n", GREEN, args$destroy, RESET))
        return()
    }

    if (!is.null(args$service_lock)) {
        result <- api_request(paste0("/services/", validate_resource_id(args$service_lock), "/lock"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sService locked: %s%s\n", GREEN, args$service_lock, RESET))
        return()
    }

    if (!is.null(args$service_unlock)) {
        result <- api_request_with_sudo(paste0("/services/", validate_resource_id(args$service_unlock), "/unlock"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sService unlocked: %s%s\n", GREEN, args$service_unlock, RESET))
        return()
    }

    if (!is.null(args$add_domain)) {
        if (is.null(args$domains)) {
            cat(sprintf("%sError: --domains required with --add-domain%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        domains_vec <- trimws(strsplit(args$domains, ",", fixed = TRUE)[[1]])
        domains_vec <- domains_vec[nzchar(domains_vec)]
        if (length(domains_vec) == 0) {
            cat(sprintf("%sError: --domains must specify at least one domain with --add-domain%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/services/", validate_resource_id(args$add_domain), "/domains"),
                              public_key, secret_key, method = "PUT", data = list(add = as.list(domains_vec)))
        cat(sprintf("%sDomains added to %s%s\n", GREEN, args$add_domain, RESET))
        cat(sprintf("Domains: %s\n", paste(unlist(result$custom_domains), collapse = ", ")))
        return()
    }

    if (!is.null(args$remove_domain)) {
        if (is.null(args$domains)) {
            cat(sprintf("%sError: --domains required with --remove-domain%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        domains_vec <- trimws(strsplit(args$domains, ",", fixed = TRUE)[[1]])
        domains_vec <- domains_vec[nzchar(domains_vec)]
        if (length(domains_vec) == 0) {
            cat(sprintf("%sError: --domains must specify at least one domain with --remove-domain%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- api_request(paste0("/services/", validate_resource_id(args$remove_domain), "/domains"),
                              public_key, secret_key, method = "PUT", data = list(remove = as.list(domains_vec)))
        cat(sprintf("%sDomains removed from %s%s\n", GREEN, args$remove_domain, RESET))
        cat(sprintf("Domains: %s\n", paste(unlist(result$custom_domains), collapse = ", ")))
        return()
    }

    if (!is.null(args$set_domains)) {
        if (is.null(args$domains)) {
            cat(sprintf("%sError: --domains required with --set-domains%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        domains_vec <- trimws(strsplit(args$domains, ",", fixed = TRUE)[[1]])
        domains_vec <- domains_vec[nzchar(domains_vec)]
        result <- api_request(paste0("/services/", validate_resource_id(args$set_domains), "/domains"),
                              public_key, secret_key, method = "PUT", data = list(custom_domains = as.list(domains_vec)))
        cat(sprintf("%sDomains set for %s%s\n", GREEN, args$set_domains, RESET))
        cat(sprintf("Domains: %s\n", paste(unlist(result$custom_domains), collapse = ", ")))
        return()
    }

    if (!is.null(args$redeploy)) {
        payload <- list()
        if (!is.null(args$bootstrap)) {
            payload$bootstrap <- args$bootstrap
        }
        if (!is.null(args$bootstrap_file)) {
            if (file.exists(args$bootstrap_file)) {
                payload$bootstrap_content <- paste(readLines(args$bootstrap_file, warn = FALSE), collapse = "\n")
            } else {
                cat(sprintf("%sError: Bootstrap file not found: %s%s\n", RED, args$bootstrap_file, RESET), file = stderr())
                quit(status = 1)
            }
        }
        input_files <- collect_input_files(args$files, args$file_paths)
        if (length(input_files) > 0) {
            payload$input_files <- input_files
        }
        result <- api_request(paste0("/services/", validate_resource_id(args$redeploy), "/redeploy"), public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sService redeploying: %s%s\n", GREEN, args$redeploy, RESET))
        return()
    }

    if (!is.null(args$resize)) {
        if (is.null(args$vcpu) || args$vcpu < 1 || args$vcpu > 8) {
            cat(sprintf("%sError: --resize requires --vcpu N (1-8)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        payload <- list(vcpu = args$vcpu)
        result <- api_request(paste0("/services/", validate_resource_id(args$resize)), public_key, secret_key, method = "PATCH", data = payload)
        ram <- args$vcpu * 2
        cat(sprintf("%sService resized to %d vCPU, %d GB RAM%s\n", GREEN, args$vcpu, ram, RESET))
        return()
    }

    if (!is.null(args$set_unfreeze_on_demand)) {
        if (!nzchar(args$set_unfreeze_on_demand) || is.null(args$set_unfreeze_on_demand_val) || !nzchar(args$set_unfreeze_on_demand_val)) {
            cat(sprintf("%sError: --set-unfreeze-on-demand requires service ID and true|false%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        uod_val <- tolower(args$set_unfreeze_on_demand_val)
        if (uod_val %in% c("true", "1")) {
            enabled <- TRUE
        } else if (uod_val %in% c("false", "0")) {
            enabled <- FALSE
        } else {
            cat(sprintf("%sError: --set-unfreeze-on-demand requires true/false or 1/0, got: %s%s\n", RED, args$set_unfreeze_on_demand_val, RESET), file = stderr())
            quit(status = 1)
        }
        payload <- list(unfreeze_on_demand = enabled)
        result <- api_request(paste0("/services/", validate_resource_id(args$set_unfreeze_on_demand)), public_key, secret_key, method = "PATCH", data = payload)
        status_msg <- if (enabled) "enabled" else "disabled"
        cat(sprintf("%sUnfreeze-on-demand %s for service: %s%s\n", GREEN, status_msg, args$set_unfreeze_on_demand, RESET))
        return()
    }

    if (!is.null(args$set_show_freeze_page)) {
        if (!nzchar(args$set_show_freeze_page)) {
            cat(sprintf("%sError: --show-freeze-page requires a service ID%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        enabled <- isTRUE(args$set_show_freeze_page_val)
        payload <- list(show_freeze_page = enabled)
        result <- api_request(paste0("/services/", validate_resource_id(args$set_show_freeze_page)), public_key, secret_key, method = "PATCH", data = payload)
        status_msg <- if (enabled) "enabled" else "disabled"
        cat(sprintf("%sShow-freeze-page %s for service: %s%s\n", GREEN, status_msg, args$set_show_freeze_page, RESET))
        return()
    }

    if (!is.null(args$snapshot_svc)) {
        payload <- list()
        if (!is.null(args$snapshot_name)) {
            payload$name <- args$snapshot_name
        }
        if (!is.null(args$hot) && args$hot) {
            payload$hot <- TRUE
        }

        cat(sprintf("%sCreating snapshot of service %s...%s\n", YELLOW, args$snapshot_svc, RESET), file = stderr())
        result <- api_request(paste0("/services/", validate_resource_id(args$snapshot_svc), "/snapshot"), public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sSnapshot created successfully%s\n", GREEN, RESET))
        cat(sprintf("Snapshot ID: %s\n", if (!is.null(result$id)) result$id else "N/A"))
        return()
    }

    if (!is.null(args$restore_svc)) {
        # --restore takes snapshot ID directly, calls /snapshots/:id/restore
        cat(sprintf("%sRestoring from snapshot %s...%s\n", YELLOW, args$restore_svc, RESET), file = stderr())
        result <- api_request(paste0("/snapshots/", validate_resource_id(args$restore_svc), "/restore"), public_key, secret_key, method = "POST", data = list())
        cat(sprintf("%sService restored from snapshot%s\n", GREEN, RESET))
        return()
    }

    if (!is.null(args$execute_id)) {
        if (!nzchar(args$execute_id) || is.null(args$execute_cmd) || !nzchar(args$execute_cmd)) {
            cat(sprintf("%sError: --execute requires service ID and command (--execute ID CMD)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        result <- tryCatch(
            service_execute(args$execute_id, args$execute_cmd, public_key = public_key, secret_key = secret_key),
            error = function(e) {
                cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
                quit(status = 1)
            }
        )
        if (is.list(result) && is.list(result$result)) {
            for (k in c("stdout", "stderr", "exit_code", "error")) {
                if (is.null(result[[k]]) && !is.null(result$result[[k]])) result[[k]] <- result$result[[k]]
            }
        }
        if (is.list(result) && !is.null(result$stdout)) {
            out <- paste(as.character(result$stdout), collapse = "")
            if (nzchar(out)) cat(out)
        }
        if (is.list(result) && !is.null(result$stderr)) {
            err <- paste(as.character(result$stderr), collapse = "")
            if (nzchar(err)) cat(err, file = stderr())
        }
        exit_code <- 0L
        if (is.list(result) && !is.null(result$exit_code)) {
            ec <- suppressWarnings(as.integer(result$exit_code))
            exit_code <- if (length(ec) == 1 && !is.na(ec)) ec else 1L
        }
        status <- if (is.list(result) && !is.null(result$status)) as.character(result$status) else ""
        if (length(status) == 1 && status %in% c("failed", "timeout", "cancelled")) {
            cat(sprintf("%sError: job %s%s\n", RED, status, RESET), file = stderr())
            if (exit_code == 0L) exit_code <- 1L
        }
        final_code <- if (exit_code == 0L) 0L else if (exit_code >= 1L && exit_code <= 255L) exit_code else 1L
        quit(status = final_code)
    }

    if (!is.null(args$dump_bootstrap)) {
        cat(sprintf("Fetching bootstrap script from %s...\n", args$dump_bootstrap), file = stderr())
        payload <- list(command = "cat /tmp/bootstrap.sh")
        result <- api_request(paste0("/services/", validate_resource_id(args$dump_bootstrap), "/execute"), public_key, secret_key, method = "POST", data = payload)
        result <- tryCatch(resolve_service_execute(result, public_key, secret_key), error = function(e) {
            cat(sprintf("%sError: %s%s\n", RED, conditionMessage(e), RESET), file = stderr())
            quit(status = 1)
        })
        if (!is.null(result$stderr) && nzchar(result$stderr)) {
            cat(result$stderr, file = stderr())
        }
        exit_code <- suppressWarnings(as.integer(result$exit_code))
        if ((!is.null(result$status) && result$status %in% c("failed", "timeout", "cancelled")) ||
            (length(exit_code) == 1 && !is.na(exit_code) && exit_code != 0)) {
            cat(sprintf("%sError: Bootstrap fetch failed (status %s, exit code %s)%s\n", RED,
                        if (is.null(result$status)) "n/a" else result$status,
                        if (length(exit_code) == 1 && !is.na(exit_code)) exit_code else "n/a", RESET), file = stderr())
            # clamp into 1..255: a negative / >255 code must never wrap to 0
            final_code <- if (length(exit_code) == 1 && !is.na(exit_code) && exit_code >= 1 && exit_code <= 255) as.integer(exit_code) else 1L
            quit(status = final_code)
        }

        if (!is.null(result$stdout) && result$stdout != "") {
            bootstrap <- result$stdout
            if (!is.null(args$dump_file)) {
                # Atomic 0700 temp + rename; refuses a symlink at our target
                tryCatch({
                    if (is_symlink(args$dump_file)) stop("refusing to write through symlink")
                    if (!write_private_atomic(args$dump_file, paste0(bootstrap, "\n"), mode = "0700")) stop("atomic write failed")
                    cat(sprintf("Bootstrap saved to %s\n", args$dump_file))
                }, error = function(e) {
                    cat(sprintf("%sError: Could not write to %s: %s%s\n", RED, args$dump_file, e$message, RESET), file = stderr())
                    quit(status = 1)
                })
            } else {
                # Print to stdout
                cat(bootstrap)
            }
        } else {
            cat(sprintf("%sError: Failed to fetch bootstrap (service not running or no bootstrap file)%s\n", RED, RESET), file = stderr())
            quit(status = 1)
        }
        return()
    }

    if (!is.null(args$name)) {
        payload <- with_os(list(name = args$name), args$os)

        if (!is.null(args$ports)) {
            payload$ports <- parse_ports_list(args$ports)
        }

        if (!is.null(args$domains)) {
            # as.list keeps a single domain a JSON array under auto_unbox
            d_vec <- trimws(strsplit(args$domains, ",", fixed = TRUE)[[1]])
            d_vec <- d_vec[nzchar(d_vec)]
            if (length(d_vec) > 0) payload$custom_domains <- as.list(d_vec)
        }

        if (!is.null(args$type)) {
            payload$service_type <- args$type
        }

        if (!is.null(args$bootstrap)) {
            payload$bootstrap <- args$bootstrap
        }

        if (!is.null(args$bootstrap_file)) {
            if (file.exists(args$bootstrap_file)) {
                payload$bootstrap_content <- paste(readLines(args$bootstrap_file, warn = FALSE), collapse = "\n")
            } else {
                cat(sprintf("%sError: Bootstrap file not found: %s%s\n", RED, args$bootstrap_file, RESET), file = stderr())
                quit(status = 1)
            }
        }

        if (!is.null(args$network)) {
            payload$network_mode <- args$network
        }

        if (!is.null(args$vcpu)) {
            payload$vcpu <- args$vcpu
        }

        if (!is.null(args$unfreeze_on_demand) && args$unfreeze_on_demand) {
            payload$unfreeze_on_demand <- TRUE
        }

        # Add input files
        input_files <- collect_input_files(args$files, args$file_paths)
        if (length(input_files) > 0) {
            payload$input_files <- input_files
        }

        result <- api_request("/services", public_key, secret_key, method = "POST", data = payload)
        cat(sprintf("%sService created: %s%s\n", GREEN, result$service_id %||% result$id %||% "N/A", RESET))
        cat(sprintf("Name: %s\n", if (!is.null(result$name)) result$name else "N/A"))
        if (!is.null(result$url)) {
            cat(sprintf("URL: %s\n", result$url))
        }

        # Auto-set vault if -e or --env-file provided
        if ((!is.null(args$svc_envs) && length(args$svc_envs) > 0) || (!is.null(args$svc_env_file) && args$svc_env_file != "")) {
            service_id <- result$service_id %||% result$id
            if (!is.null(service_id)) {
                env_content <- build_env_content(args$svc_envs, args$svc_env_file)
                if (api_request_text(paste0("/services/", validate_resource_id(service_id), "/env"), public_key, secret_key, env_content)) {
                    cat(sprintf("%sVault configured for service %s%s\n", GREEN, service_id, RESET))
                } else {
                    cat(sprintf("%sWarning: Failed to set vault%s\n", YELLOW, RESET), file = stderr())
                }
            }
        }
        return()
    }

    cat(sprintf("%sError: Use --name to create, or --list, --info, --logs, --tail, --execute ID CMD, --freeze, --unfreeze, --lock, --unlock, --destroy%s\n", RED, RESET), file = stderr())
    quit(status = 1)
}

require_arg <- function(args, idx, flag) {
    if (idx > length(args)) {
        cat(paste0(RED, "Error: ", flag, " requires a value", RESET, "\n"), file = stderr())
        quit(status = 1)
    }
    args[idx]
}

collect_input_files <- function(files, file_paths) {
    input_files <- list()
    if (!is.null(files)) {
        for (filepath in files) {
            if (!file.exists(filepath)) {
                cat(sprintf("%sError: Input file not found: %s%s\n", RED, filepath, RESET), file = stderr())
                quit(status = 1)
            }
            input_files[[length(input_files) + 1]] <- list(
                filename = basename(filepath),
                content = base64enc::base64encode(filepath)
            )
        }
    }
    if (!is.null(file_paths)) {
        for (filepath in file_paths) {
            if (!file.exists(filepath)) {
                cat(sprintf("%sError: Input file not found: %s%s\n", RED, filepath, RESET), file = stderr())
                quit(status = 1)
            }
            input_files[[length(input_files) + 1]] <- list(
                filename = filepath,
                content = base64enc::base64encode(filepath)
            )
        }
    }
    input_files
}

parse_args <- function() {
    args <- commandArgs(trailingOnly = TRUE)

    result <- list(
        source_file = NULL,
        public_key = NULL,
        api_key = NULL,
        account_index = -1L,
        network = NULL,
        env = NULL,
        files = NULL,
        file_paths = NULL,
        artifacts = FALSE,
        output_dir = NULL,
        command = NULL,
        list = FALSE,
        kill = NULL,
        snapshot_id = NULL,
        snapshot_svc = NULL,
        restore_id = NULL,
        restore_svc = NULL,
        from_snapshot = NULL,
        snapshot_name = NULL,
        hot = FALSE,
        info = NULL,
        logs = NULL,
        tail = NULL,
        execute_id = NULL,
        execute_cmd = NULL,
        sleep = NULL,
        wake = NULL,
        destroy = NULL,
        redeploy = NULL,
        resize = NULL,
        fork = NULL,
        no_start = FALSE,
        cron = NULL,
        cron_set = NULL,
        cron_schedule = NULL,
        cron_command = NULL,
        cron_sync = NULL,
        cron_clear = NULL,
        max_unattended = NULL,
        fork_cron_count = 0L,
        delete = NULL,
        clone = NULL,
        clone_name = NULL,
        shell = NULL,
        multiplexer = NULL,
        dump_bootstrap = NULL,
        dump_file = NULL,
        set_unfreeze_on_demand = NULL,
        set_unfreeze_on_demand_val = NULL,
        set_show_freeze_page = NULL,
        set_show_freeze_page_val = NULL,
        unfreeze_on_demand = FALSE,
        name = NULL,
        ports = NULL,
        domains = NULL,
        type = NULL,
        bootstrap = NULL,
        bootstrap_file = NULL,
        vcpu = NULL,
        boost = NULL,
        unboost = NULL,
        buy_credit = FALSE,
        svc_envs = NULL,
        svc_env_file = NULL,
        env_action = NULL,
        env_target = NULL,
        json_output = FALSE,
        image_info = NULL,
        image_delete = NULL,
        image_lock = NULL,
        image_unlock = NULL,
        snapshot_lock = NULL,
        snapshot_unlock = NULL,
        service_lock = NULL,
        service_unlock = NULL,
        add_domain = NULL,
        remove_domain = NULL,
        set_domains = NULL,
        image_publish = NULL,
        source_type = NULL,
        image_visibility = NULL,
        visibility_mode = NULL,
        image_spawn = NULL,
        image_clone = NULL,
        image_filter = NULL,
        image_grant = NULL,
        image_revoke = NULL,
        image_trusted = NULL,
        image_transfer = NULL,
        image_target_key = NULL,
        description = NULL
    )

    i <- 1
    while (i <= length(args)) {
        arg <- args[i]

        if (arg == "session") {
            result$command <- "session"
            i <- i + 1
        } else if (arg == "service") {
            result$command <- "service"
            i <- i + 1
            # Check for env subcommand
            if (i <= length(args) && args[i] == "env") {
                i <- i + 1
                if (i <= length(args)) {
                    result$env_action <- args[i]
                    i <- i + 1
                }
                if (i <= length(args) && !startsWith(args[i], "-")) {
                    result$env_target <- args[i]
                    i <- i + 1
                }
            }
        } else if (arg == "key") {
            result$command <- "key"
            i <- i + 1
        } else if (arg == "languages") {
            result$command <- "languages"
            i <- i + 1
        } else if (arg == "--json") {
            result$json_output <- TRUE
            i <- i + 1
        } else if (arg == "snapshot") {
            result$command <- "snapshot"
            i <- i + 1
        } else if (arg == "image") {
            result$command <- "image"
            i <- i + 1
        } else if (arg %in% c("-p", "--public-key")) {
            result$public_key <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg %in% c("-k", "--api-key")) {
            result$api_key <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--account") {
            val <- require_arg(args, i + 1, arg)
            parsed <- suppressWarnings(as.integer(val))
            if (!grepl("^[0-9]+$", val) || is.na(parsed) || parsed < 0L) {
                cat(paste0(RED, "Error: --account requires a non-negative integer, got: ", val, RESET, "\n"), file = stderr())
                quit(status = 1)
            }
            result$account_index <- parsed
            i <- i + 2
        } else if (arg == "--os" || startsWith(arg, "--os=")) {
            if (arg == "--os") {
                if (i + 1 > length(args)) {
                    cat(sprintf("%sError: --os requires a value: linux or freebsd%s\n", RED, RESET), file = stderr())
                    quit(status = 1)
                }
                os_value <- args[i + 1]
                i <- i + 2
            } else {
                os_value <- substring(arg, 6)
                i <- i + 1
            }
            if (!(tolower(os_value) %in% c("linux", "freebsd"))) {
                cat(sprintf("%sError: invalid --os '%s' (expected linux or freebsd)%s\n", RED, os_value, RESET), file = stderr())
                quit(status = 1)
            }
            result$os <- tolower(os_value)
        } else if (arg %in% c("-s", "--language") && is.null(result$command)) {
            result$language <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg %in% c("-n", "--network")) {
            result$network <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg %in% c("-e", "--env")) {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "service") {
                result$svc_envs <- c(result$svc_envs, val)
            } else {
                result$env <- c(result$env, val)
            }
            i <- i + 2
        } else if (arg == "--env-file") {
            result$svc_env_file <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg %in% c("-f", "--file", "--files")) {
            result$files <- c(result$files, require_arg(args, i + 1, arg))
            i <- i + 2
        } else if (arg %in% c("-F", "--file-path")) {
            result$file_paths <- c(result$file_paths, require_arg(args, i + 1, arg))
            i <- i + 2
        } else if (arg %in% c("-a", "--artifacts")) {
            result$artifacts <- TRUE
            i <- i + 1
        } else if (arg %in% c("-o", "--output", "--output-dir")) {
            result$output_dir <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg %in% c("-l", "--list")) {
            result$list <- TRUE
            i <- i + 1
        } else if (arg == "--kill") {
            result$kill <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--boost") {
            if (i + 1 > length(args)) {
                cat(sprintf("%sError: --boost requires a session ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$boost <- args[i + 1]
            i <- i + 2
        } else if (arg == "--unboost") {
            if (i + 1 > length(args)) {
                cat(sprintf("%sError: --unboost requires a session ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$unboost <- args[i + 1]
            i <- i + 2
        } else if (arg == "--info") {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "image") {
                result$image_info <- val
            } else {
                result$info <- val
            }
            i <- i + 2
        } else if (arg == "--logs") {
            result$logs <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--tail") {
            result$tail <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--execute") {
            result$execute_id <- require_arg(args, i + 1, arg)
            result$execute_cmd <- require_arg(args, i + 2, arg)
            i <- i + 3
        } else if (arg == "--freeze") {
            result$sleep <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--unfreeze") {
            result$wake <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--destroy") {
            result$destroy <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--redeploy") {
            result$redeploy <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--resize") {
            result$resize <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--fork") {
            if (i + 1 > length(args) || !nzchar(args[i + 1]) || startsWith(args[i + 1], "-")) {
                cat(sprintf("%sError: --fork requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$fork <- args[i + 1]
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 2
        } else if (startsWith(arg, "--fork=")) {
            fork_val <- substring(arg, 8)
            if (!nzchar(fork_val)) {
                cat(sprintf("%sError: --fork requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$fork <- fork_val
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 1
        } else if (arg == "--no-start") {
            result$no_start <- TRUE
            i <- i + 1
        } else if (arg == "--cron") {
            if (i + 1 > length(args) || !nzchar(args[i + 1]) || startsWith(args[i + 1], "-")) {
                cat(sprintf("%sError: --cron requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron <- args[i + 1]
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 2
        } else if (startsWith(arg, "--cron=")) {
            val <- substring(arg, 8)
            if (!nzchar(val)) {
                cat(sprintf("%sError: --cron requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron <- val
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 1
        } else if (arg == "--cron-set") {
            if (i + 3 > length(args) || !nzchar(args[i + 1]) || startsWith(args[i + 1], "-")) {
                cat(sprintf("%sError: --cron-set requires ID, SCHEDULE, and COMMAND%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron_set <- args[i + 1]
            result$cron_schedule <- args[i + 2]
            result$cron_command <- args[i + 3]
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 4
        } else if (startsWith(arg, "--cron-set=")) {
            val <- substring(arg, 12)
            if (!nzchar(val) || i + 2 > length(args)) {
                cat(sprintf("%sError: --cron-set requires ID, SCHEDULE, and COMMAND%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron_set <- val
            result$cron_schedule <- args[i + 1]
            result$cron_command <- args[i + 2]
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 3
        } else if (arg == "--cron-sync") {
            if (i + 1 > length(args) || !nzchar(args[i + 1]) || startsWith(args[i + 1], "-")) {
                cat(sprintf("%sError: --cron-sync requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron_sync <- args[i + 1]
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 2
        } else if (startsWith(arg, "--cron-sync=")) {
            val <- substring(arg, 13)
            if (!nzchar(val)) {
                cat(sprintf("%sError: --cron-sync requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron_sync <- val
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 1
        } else if (arg == "--cron-clear") {
            if (i + 1 > length(args) || !nzchar(args[i + 1]) || startsWith(args[i + 1], "-")) {
                cat(sprintf("%sError: --cron-clear requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron_clear <- args[i + 1]
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 2
        } else if (startsWith(arg, "--cron-clear=")) {
            val <- substring(arg, 14)
            if (!nzchar(val)) {
                cat(sprintf("%sError: --cron-clear requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$cron_clear <- val
            result$fork_cron_count <- result$fork_cron_count + 1L
            i <- i + 1
        } else if (arg == "--max-unattended" || startsWith(arg, "--max-unattended=")) {
            if (arg == "--max-unattended") {
                if (i + 1 > length(args)) {
                    cat(sprintf("%sError: --max-unattended requires an integer between 1 and 100%s\n", RED, RESET), file = stderr())
                    quit(status = 1)
                }
                raw_mu <- args[i + 1]
                i <- i + 2
            } else {
                raw_mu <- substring(arg, 18)
                i <- i + 1
            }
            mu_val <- if (grepl("^[0-9]+$", raw_mu)) suppressWarnings(as.integer(raw_mu)) else NA_integer_
            if (is.na(mu_val) || mu_val < 1L || mu_val > 100L) {
                cat(sprintf("%sError: --max-unattended must be an integer between 1 and 100 (got '%s')%s\n", RED, raw_mu, RESET), file = stderr())
                quit(status = 1)
            }
            result$max_unattended <- mu_val
        } else if (startsWith(arg, "--name=")) {
            result$name <- substring(arg, 8)
            i <- i + 1
        } else if (startsWith(arg, "--ports=")) {
            result$ports <- substring(arg, 9)
            i <- i + 1
        } else if (startsWith(arg, "--network=")) {
            result$network <- substring(arg, 11)
            i <- i + 1
        } else if (startsWith(arg, "--vcpu=")) {
            vraw <- substring(arg, 8)
            if (!grepl("^[0-9]+$", vraw)) {
                cat(sprintf("%sError: --vcpu requires an integer 1-8%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            val <- suppressWarnings(as.integer(vraw))
            if (is.na(val) || val < 1L || val > 8L) {
                cat(sprintf("%sError: --vcpu requires an integer 1-8, got: %s%s\n", RED, vraw, RESET), file = stderr())
                quit(status = 1)
            }
            result$vcpu <- val
            i <- i + 1
        } else if (arg == "--add-domain") {
            val <- require_arg(args, i + 1, arg)
            if (!nzchar(val) || startsWith(val, "-")) {
                cat(sprintf("%sError: --add-domain requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$add_domain <- val
            i <- i + 2
        } else if (arg == "--remove-domain") {
            val <- require_arg(args, i + 1, arg)
            if (!nzchar(val) || startsWith(val, "-")) {
                cat(sprintf("%sError: --remove-domain requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$remove_domain <- val
            i <- i + 2
        } else if (arg == "--set-domains") {
            val <- require_arg(args, i + 1, arg)
            if (!nzchar(val) || startsWith(val, "-")) {
                cat(sprintf("%sError: --set-domains requires a service ID%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$set_domains <- val
            i <- i + 2
        } else if (arg == "--dump-bootstrap") {
            result$dump_bootstrap <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--dump-file") {
            result$dump_file <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--set-unfreeze-on-demand") {
            if (i + 2 > length(args) || !nzchar(args[i + 1]) || !nzchar(args[i + 2])) {
                cat(sprintf("%sError: --set-unfreeze-on-demand requires service ID and true|false%s\n", RED, RESET), file = stderr())
                quit(status = 1)
            }
            result$set_unfreeze_on_demand <- args[i + 1]
            result$set_unfreeze_on_demand_val <- args[i + 2]
            i <- i + 3
        } else if (arg == "--unfreeze-on-demand") {
            result$unfreeze_on_demand <- TRUE
            i <- i + 1
        } else if (arg %in% c("--show-freeze-page", "--no-show-freeze-page", "--auto-unfreeze", "--no-auto-unfreeze")) {
            if (i + 1 > length(args) || !nzchar(args[i + 1])) {
                cat(sprintf("%sError: %s requires a service ID%s\n", RED, arg, RESET), file = stderr())
                quit(status = 1)
            }
            svc_id <- args[i + 1]
            if (arg == "--show-freeze-page") {
                result$set_show_freeze_page <- svc_id
                result$set_show_freeze_page_val <- TRUE
            } else if (arg == "--no-show-freeze-page") {
                result$set_show_freeze_page <- svc_id
                result$set_show_freeze_page_val <- FALSE
            } else if (arg == "--auto-unfreeze") {
                result$set_unfreeze_on_demand <- svc_id
                result$set_unfreeze_on_demand_val <- "true"
            } else {
                result$set_unfreeze_on_demand <- svc_id
                result$set_unfreeze_on_demand_val <- "false"
            }
            i <- i + 2
        } else if (arg == "--name") {
            result$name <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--ports") {
            result$ports <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--domains") {
            result$domains <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--type") {
            result$type <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--bootstrap") {
            result$bootstrap <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--bootstrap-file") {
            result$bootstrap_file <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg %in% c("-v", "--vcpu")) {
            if (i + 1 > length(args) || !grepl("^[0-9]+$", args[i + 1])) {
                cat(sprintf("%sError: %s requires an integer 1-8%s\n", RED, arg, RESET), file = stderr())
                quit(status = 1)
            }
            val <- suppressWarnings(as.integer(args[i + 1]))
            if (is.na(val) || val < 1L || val > 8L) {
                cat(sprintf("%sError: %s requires an integer 1-8, got: %s%s\n", RED, arg, args[i + 1], RESET), file = stderr())
                quit(status = 1)
            }
            result$vcpu <- val
            i <- i + 2
        } else if (arg == "--snapshot") {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "session") {
                result$snapshot_id <- val
            } else if (!is.null(result$command) && result$command == "service") {
                result$snapshot_svc <- val
            }
            i <- i + 2
        } else if (arg == "--restore") {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "session") {
                result$restore_id <- val
            } else if (!is.null(result$command) && result$command == "service") {
                result$restore_svc <- val
            }
            i <- i + 2
        } else if (arg == "--from") {
            result$from_snapshot <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--snapshot-name") {
            result$snapshot_name <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--hot") {
            result$hot <- TRUE
            i <- i + 1
        } else if (arg == "--delete") {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "image") {
                result$image_delete <- val
            } else {
                result$delete <- val
            }
            i <- i + 2
        } else if (arg == "--lock") {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "snapshot") {
                result$snapshot_lock <- val
            } else if (!is.null(result$command) && result$command == "service") {
                result$service_lock <- val
            } else {
                result$image_lock <- val
            }
            i <- i + 2
        } else if (arg == "--unlock") {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "snapshot") {
                result$snapshot_unlock <- val
            } else if (!is.null(result$command) && result$command == "service") {
                result$service_unlock <- val
            } else {
                result$image_unlock <- val
            }
            i <- i + 2
        } else if (arg == "--clone") {
            val <- require_arg(args, i + 1, arg)
            if (!is.null(result$command) && result$command == "image") {
                result$image_clone <- val
            } else {
                result$clone <- val
            }
            i <- i + 2
        } else if (arg == "--shell" || (arg == "-s" && !is.null(result$command) && result$command == "session")) {
            result$shell <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--tmux") {
            result$multiplexer <- "tmux"
            i <- i + 1
        } else if (arg == "--screen") {
            result$multiplexer <- "screen"
            i <- i + 1
        } else if (arg == "--buy-credit") {
            result$buy_credit <- TRUE
            i <- i + 1
        } else if (arg == "--rotate") {
            result$rotate <- TRUE
            i <- i + 1
        } else if (arg == "--otp") {
            result$otp <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--source-type") {
            result$source_type <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--visibility") {
            result$image_visibility <- require_arg(args, i + 1, arg)
            result$visibility_mode <- require_arg(args, i + 2, arg)
            i <- i + 3
        } else if (arg == "--publish") {
            result$image_publish <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--spawn") {
            result$image_spawn <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg %in% c("--owned", "--shared", "--public")) {
            result$image_filter <- substring(arg, 3)
            i <- i + 1
        } else if (arg %in% c("--grant", "--revoke", "--transfer")) {
            field <- paste0("image_", substring(arg, 3))
            result[[field]] <- require_arg(args, i + 1, arg)
            result$image_target_key <- require_arg(args, i + 2, arg)
            i <- i + 3
        } else if (arg == "--trusted") {
            result$image_trusted <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (arg == "--description") {
            result$description <- require_arg(args, i + 1, arg)
            i <- i + 2
        } else if (!startsWith(arg, "-")) {
            result$source_file <- arg
            i <- i + 1
        } else {
            cat(sprintf("Unknown option: %s\n", arg), file = stderr())
            cat("Usage: un.r [options] <source_file>\n", file = stderr())
            cat("       un.r session [--list|--kill ID|--boost ID [--vcpu N]|--unboost ID|--tmux|--screen]\n", file = stderr())
            cat("       un.r service [options]\n", file = stderr())
            cat("       un.r service env <action> <service_id> [options]\n", file = stderr())
            cat("       un.r snapshot [options]\n", file = stderr())
            cat("       un.r key [options]\n", file = stderr())
            cat("\nService commands:\n", file = stderr())
            cat("  --list              List services\n", file = stderr())
            cat("  --fork ID           Fork service into a new service\n", file = stderr())
            cat("  --no-start          Create fork without starting it (with --fork)\n", file = stderr())
            cat("  --cron ID           Show service cron schedule and entries\n", file = stderr())
            cat("  --cron-set ID \"SCHEDULE\" \"COMMAND\"  Replace cron entries\n", file = stderr())
            cat("  --cron-sync ID      Sync cron entries from /etc/crontabs/root\n", file = stderr())
            cat("  --cron-clear ID     Remove all service cron entries\n", file = stderr())
            cat("  --max-unattended N  Max unattended runs 1-100 (--cron-set/--cron-sync)\n", file = stderr())
            cat("  --json              Output raw JSON (with --fork/--cron*)\n", file = stderr())
            cat("  --info ID           Get service details\n", file = stderr())
            cat("  --logs ID           Get all service logs\n", file = stderr())
            cat("  --tail ID           Get last 9000 lines of service logs\n", file = stderr())
            cat("\nService env commands:\n", file = stderr())
            cat("  env status <id>     Show vault status\n", file = stderr())
            cat("  env set <id>        Set vault (-e KEY=VALUE or --env-file FILE)\n", file = stderr())
            cat("  env export <id>     Export vault contents\n", file = stderr())
            cat("  env delete <id>     Delete vault\n", file = stderr())
            quit(status = 1)
        }
    }

    return(result)
}

main <- function() {
    raw <- commandArgs(trailingOnly = TRUE)
    acct <- -1L
    ai <- which(raw == "--account")
    if (length(ai) > 0) {
        val <- require_arg(raw, ai[1] + 1, "--account")
        parsed <- suppressWarnings(as.integer(val))
        if (!grepl("^[0-9]+$", val) || is.na(parsed) || parsed < 0L) {
            cat(paste0(RED, "Error: --account requires a non-negative integer, got: ", val, RESET, "\n"), file = stderr())
            quit(status = 1)
        }
        acct <- parsed
        raw <- raw[-c(ai[1], ai[1] + 1)]
    }
    if (length(raw) > 0 && raw[1] == "paas") {
        cmd_paas(raw[-1], acct)
    }
    args <- parse_args()

    if (!is.null(args$command) && args$command == "session") {
        cmd_session(args)
    } else if (!is.null(args$command) && args$command == "service") {
        cmd_service(args)
    } else if (!is.null(args$command) && args$command == "snapshot") {
        cmd_snapshot(args)
    } else if (!is.null(args$command) && args$command == "image") {
        cmd_image(args)
    } else if (!is.null(args$command) && args$command == "key") {
        cmd_key(args)
    } else if (!is.null(args$command) && args$command == "languages") {
        cmd_languages(args)
    } else if (!is.null(args$source_file)) {
        cmd_execute(args)
    } else {
        cat("Usage: un.r [options] <source_file>\n", file = stderr())
        cat("       un.r -s <language> '<code>'\n", file = stderr())
        cat("       un.r session [--list|--kill ID|--boost ID [--vcpu N]|--unboost ID]\n", file = stderr())
        cat("       un.r service [options]\n", file = stderr())
        cat("       un.r service env <action> <service_id> [options]\n", file = stderr())
        cat("       un.r snapshot [options]\n", file = stderr())
        cat("       un.r image [options]\n", file = stderr())
        cat("       un.r key [options]\n", file = stderr())
        cat("       un.r key --buy-credit         # buy credit\n", file = stderr())
        cat("       un.r key --rotate [--otp CODE]\n", file = stderr())
        cat("       un.r languages [--json]\n", file = stderr())
        cat("       un.r paas logs [options]\n", file = stderr())
        cat("\nGlobal options:\n", file = stderr())
        cat("  --os OS             Target OS: linux (default) or freebsd (execute, session, service)\n", file = stderr())
        cat("\nLanguages options:\n", file = stderr())
        cat("  --json              Output as JSON array\n", file = stderr())
        cat("\nService commands:\n", file = stderr())
        cat("  --list              List services\n", file = stderr())
        cat("  --fork ID           Fork service into a new service\n", file = stderr())
        cat("  --no-start          Create fork without starting it (with --fork)\n", file = stderr())
        cat("  --cron ID           Show service cron schedule and entries\n", file = stderr())
        cat("  --cron-set ID \"SCHEDULE\" \"COMMAND\"  Replace cron entries\n", file = stderr())
        cat("  --cron-sync ID      Sync cron entries from /etc/crontabs/root\n", file = stderr())
        cat("  --cron-clear ID     Remove all service cron entries\n", file = stderr())
        cat("  --max-unattended N  Max unattended runs 1-100 (--cron-set/--cron-sync)\n", file = stderr())
        cat("  --json              Output raw JSON (with --fork/--cron*)\n", file = stderr())
        cat("  --info ID           Get service details\n", file = stderr())
        cat("  --logs ID           Get all service logs\n", file = stderr())
        cat("  --tail ID           Get last 9000 lines of service logs\n", file = stderr())
        cat("  --add-domain ID     Add custom domains (requires --domains)\n", file = stderr())
        cat("  --remove-domain ID  Remove custom domains (requires --domains)\n", file = stderr())
        cat("  --set-domains ID    Replace all custom domains (requires --domains)\n", file = stderr())
        cat("  --domains DOMAINS   Custom domains (comma-separated)\n", file = stderr())
        cat("  --show-freeze-page ID     Show freeze page when service is frozen\n", file = stderr())
        cat("  --no-show-freeze-page ID  Hide freeze page when service is frozen\n", file = stderr())
        cat("  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request\n", file = stderr())
        cat("  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request\n", file = stderr())
        cat("  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service\n", file = stderr())
        cat("\nService env commands:\n", file = stderr())
        cat("  env status <id>     Show vault status\n", file = stderr())
        cat("  env set <id>        Set vault (-e KEY=VALUE or --env-file FILE)\n", file = stderr())
        cat("  env export <id>     Export vault contents\n", file = stderr())
        cat("  env delete <id>     Delete vault\n", file = stderr())
        cat("\nImage commands:\n", file = stderr())
        cat("  --list              List all images\n", file = stderr())
        cat("  --owned             List only images you own\n", file = stderr())
        cat("  --shared            List images shared with you\n", file = stderr())
        cat("  --public            List public images\n", file = stderr())
        cat("  --info ID           Get image details\n", file = stderr())
        cat("  --delete ID         Delete an image\n", file = stderr())
        cat("  --lock ID           Lock image to prevent deletion\n", file = stderr())
        cat("  --unlock ID         Unlock image\n", file = stderr())
        cat("  --publish ID        Publish image from service/snapshot\n", file = stderr())
        cat("  --source-type TYPE  Source type: service or snapshot\n", file = stderr())
        cat("  --visibility ID MODE  Set visibility: private, unlisted, public\n", file = stderr())
        cat("  --spawn ID          Spawn new service from image\n", file = stderr())
        cat("  --clone ID          Clone an image\n", file = stderr())
        cat("  --name NAME         Name for spawned service or cloned image\n", file = stderr())
        cat("  --ports PORTS       Ports for spawned service\n", file = stderr())
        cat("  --description TEXT  Description for published or cloned image\n", file = stderr())
        cat("  --grant ID KEY      Grant API key access to an image\n", file = stderr())
        cat("  --revoke ID KEY     Revoke API key access to an image\n", file = stderr())
        cat("  --trusted ID        List API keys trusted for an image\n", file = stderr())
        cat("  --transfer ID KEY   Transfer image ownership to API key\n", file = stderr())
        quit(status = 1)
    }
}

# Only run main if executed as a script (not when sourced as a library)
if (!interactive() && identical(environment(), globalenv())) {
    main()
}
