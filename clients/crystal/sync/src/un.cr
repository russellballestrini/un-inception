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


#!/usr/bin/env crystal

require "http/client"
require "json"
require "base64"
require "option_parser"
require "openssl"
require "openssl/hmac"
require "random/secure"

# Extension to language mapping
EXT_MAP = {
  ".py" => "python", ".js" => "javascript", ".mjs" => "javascript", ".cjs" => "javascript",
  ".ts" => "typescript", ".rb" => "ruby", ".php" => "php", ".pl" => "perl", ".pm" => "perl",
  ".raku" => "raku", ".rakumod" => "raku", ".p6" => "raku", ".pl6" => "raku",
  ".sh" => "bash", ".bash" => "bash", ".r" => "r", ".R" => "r", ".lua" => "lua",
  ".go" => "go", ".rs" => "rust", ".c" => "c",
  ".cpp" => "cpp", ".cc" => "cpp", ".cxx" => "cpp",
  ".java" => "java", ".kt" => "kotlin", ".kts" => "kotlin", ".m" => "objc", ".cs" => "csharp",
  ".fs" => "fsharp", ".fsx" => "fsharp", ".hs" => "haskell", ".ml" => "ocaml", ".clj" => "clojure",
  ".scm" => "scheme", ".ss" => "scheme", ".erl" => "erlang", ".ex" => "elixir", ".exs" => "elixir",
  ".jl" => "julia", ".d" => "d", ".nim" => "nim", ".zig" => "zig", ".v" => "v", ".cr" => "crystal",
  ".dart" => "dart", ".groovy" => "groovy",
  ".f" => "fortran", ".f90" => "fortran", ".f95" => "fortran", ".f03" => "fortran", ".f08" => "fortran",
  ".lisp" => "commonlisp", ".cl" => "commonlisp", ".lsp" => "lumbda",
  ".cob" => "cobol", ".cbl" => "cobol", ".tcl" => "tcl", ".awk" => "awk",
  ".pro" => "prolog", ".p" => "prolog", ".4th" => "forth", ".forth" => "forth", ".fth" => "forth",
  ".ps1" => "powershell",
}

# ANSI color codes
BLUE = "\033[34m"
RED = "\033[31m"
GREEN = "\033[32m"
YELLOW = "\033[33m"
RESET = "\033[0m"

# API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com, no trailing slash)
API_BASE = (ENV["UNSANDBOX_API_URL"]?.presence || "https://api.unsandbox.com").rstrip('/')
# Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash)
PORTAL_BASE = (ENV["UNSANDBOX_PORTAL_URL"]?.presence || "https://unsandbox.com").rstrip('/')
MAX_ENV_CONTENT_SIZE = 65536
LANGUAGES_CACHE_TTL = 3600  # 1 hour in seconds

def detect_language(filename : String) : String
  # Compound extensions win over their single-extension suffix (.ts / .cs)
  lower = filename.downcase
  return "deno" if lower.ends_with?(".deno.ts")
  return "dotnet" if lower.ends_with?(".dotnet.cs")
  ext = File.extname(filename)
  EXT_MAP.fetch(ext, "unknown")
end

def get_languages_cache_path : String?
  home = ENV["HOME"]?
  return nil if home.nil? || home.empty?
  File.join(home, ".unsandbox", "languages.json")
end

# Read a private file without following symlinks. lstat must show a regular
# file (a symlink, dangling or not, is refused), and the opened descriptor must
# be that same inode, so a swap between lstat and open is caught too.
# Returns nil if missing, not a regular file, a symlink, or unreadable.
def read_private_nofollow(path : String) : String?
  linfo = File.info?(path, follow_symlinks: false)
  return nil unless linfo && linfo.type.file?
  File.open(path, "r") do |f|
    finfo = f.info
    return nil unless finfo.type.file? && finfo.same_file?(linfo)
    f.gets_to_end
  end
rescue
  nil
end

def load_languages_cache : String?
  cache_path = get_languages_cache_path
  return nil if cache_path.nil?

  begin
    content = read_private_nofollow(cache_path)
    return nil if content.nil?
    # Parse timestamp from JSON
    parsed = JSON.parse(content)
    cached_time = parsed["timestamp"]?.try(&.as_i64?)
    return nil if cached_time.nil?

    current_time = Time.utc.to_unix

    # Check if cache is still valid (within TTL)
    if current_time - cached_time < LANGUAGES_CACHE_TTL
      return content
    end
  rescue
    # Cache read failed, return nil to fetch fresh
  end

  nil
end

def save_languages_cache(response : JSON::Any)
  cache_path = get_languages_cache_path
  return if cache_path.nil?

  begin
    # Ensure directory exists
    cache_dir = File.dirname(cache_path)
    return if File.symlink?(cache_dir)
    Dir.mkdir_p(cache_dir, 0o700) unless Dir.exists?(cache_dir)

    # Extract languages array from response
    languages = response["languages"]?
    return if languages.nil?

    # Build cache JSON with timestamp
    timestamp = Time.utc.to_unix
    cache_data = {
      "languages" => languages,
      "timestamp" => timestamp
    }
    # Refuses a symlinked target; atomic 0600 temp + rename
    write_private_atomic(cache_path, cache_data.to_json)
  rescue
    # Cache write failed, ignore
  end
end

def load_accounts_csv(path : String, index : Int32) : {String, String}?
  content = read_private_nofollow(path)
  return nil if content.nil?
  begin
    lines = content.split('\n').select do |l|
      t = l.strip
      !t.empty? && !t.starts_with?('#')
    end
    return nil if index < 0 || index >= lines.size
    parts = lines[index].split(',')
    return nil if parts.size < 2
    pk = parts[0].strip
    sk = parts[1].strip
    return nil if pk.empty? || sk.empty?
    {pk, sk}
  rescue
    nil
  end
end

def get_api_keys(args_key : String?, args_public_key : String? = nil, account : Int32? = nil) : {String, String?}
  # Tier 1: explicit -p/-k flags
  if args_public_key && !args_public_key.empty? && args_key && !args_key.empty?
    return {args_public_key, args_key}
  end

  # Tier 2: --account N → accounts.csv row N (bypasses env vars)
  if !account.nil?
    idx = account.not_nil!
    home = ENV["HOME"]?
    if home && !home.empty?
      result = load_accounts_csv(File.join(home, ".unsandbox", "accounts.csv"), idx)
      return {result[0], result[1]} if result
    end
    result = load_accounts_csv("accounts.csv", idx)
    return {result[0], result[1]} if result
    STDERR.puts "#{RED}Error: --account #{idx} not found in accounts.csv#{RESET}"
    exit 1
  end

  # Tier 3: env vars
  env_pk = ENV["UNSANDBOX_PUBLIC_KEY"]?
  env_sk = ENV["UNSANDBOX_SECRET_KEY"]?
  if env_pk && !env_pk.empty? && env_sk && !env_sk.empty?
    return {env_pk, env_sk}
  end

  # Tier 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
  home = ENV["HOME"]?
  def_index = (ENV["UNSANDBOX_ACCOUNT"]?.try(&.to_i?) || 0).to_i32
  if home && !home.empty?
    result = load_accounts_csv(File.join(home, ".unsandbox", "accounts.csv"), def_index)
    return {result[0], result[1]} if result
  end

  # Tier 5: ./accounts.csv row 0
  result = load_accounts_csv("accounts.csv", def_index)
  return {result[0], result[1]} if result

  # Legacy UNSANDBOX_API_KEY fallback
  legacy_key = args_key || ENV["UNSANDBOX_API_KEY"]?
  if legacy_key && !legacy_key.empty?
    return {legacy_key, nil}
  end

  STDERR.puts "#{RED}Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set#{RESET}"
  exit 1
end

def extract_challenge_id(response_body : String) : String?
  begin
    parsed = JSON.parse(response_body)
    parsed["challenge_id"]?.try(&.as_s?)
  rescue
    nil
  end
end

def json_str_field(h : Hash(String, JSON::Any)?, key : String) : String?
  return nil unless h
  v = h[key]?.try(&.as_s?)
  v && !v.empty? ? v : nil
end

def json_int_field(h : Hash(String, JSON::Any)?, key : String) : Int64?
  return nil unless h
  v = h[key]?
  return nil unless v
  v.as_i64? || v.as_f?.try(&.to_i64)
end

CREDIT_REQUIRED_ERRORS = ["credit_required", "out_of_credit", "payment_required", "insufficient_credit"]

# Print 402 (payment) / 429 (rate limit) / credit-required 403 errors like our
# C print_http_error. A 403 counts when its error is credit_required,
# out_of_credit, payment_required or insufficient_credit, or its body carries
# buy_credit_url / fund.card_url / topup_url.
# Returns true when status was 402, 429 or a credit-required 403.
def print_payment_rate_error(status : Int32, body : String, retry_after_header : String? = nil) : Bool
  return false unless status == 402 || status == 429 || status == 403
  j = begin
    JSON.parse(body).as_h?
  rescue
    nil
  end
  error = json_str_field(j, "error")
  message = json_str_field(j, "message")
  detail = message || error
  fund = j ? j["fund"]?.try(&.as_h?) : nil
  buy_url = json_str_field(j, "buy_credit_url") || json_str_field(fund, "card_url") || json_str_field(j, "topup_url")
  if status == 403
    return false unless buy_url || (error && CREDIT_REQUIRED_ERRORS.includes?(error))
    if error == "out_of_credit"
      STDERR.puts "Error: Out of credit (HTTP 403)"
    else
      STDERR.puts "Error: Credit required (HTTP 403)"
    end
    STDERR.puts "  #{detail}" if detail
  elsif status == 402
    if error == "out_of_credit"
      STDERR.puts "Error: Out of credit (HTTP 402)"
    elsif error == "deep_freeze"
      STDERR.puts "Error: Account in deep freeze (HTTP 402)"
    else
      STDERR.puts "Error: Payment required (HTTP 402)"
    end
    STDERR.puts "  #{detail}" if detail
  else
    if detail
      STDERR.puts "Error: Rate limit exceeded (HTTP 429): #{detail}"
    else
      STDERR.puts "Error: Too many requests (HTTP 429). Please wait and try again."
    end
    retry_s = retry_after_header.try(&.strip.to_i64?) || 0_i64
    retry_s = json_int_field(j, "retry_after_s") || json_int_field(j, "retry_after") || 0_i64 if retry_s <= 0
    STDERR.puts "  Retry after #{retry_s} seconds." if retry_s > 0
  end
  STDERR.puts "  Buy credit: #{buy_url}" if buy_url
  true
end

# One-shot request through a fresh HTTP::Client with bounded timeouts
# (connect 30s, read 120s) so a stalled API cannot hang us; closed in ensure.
def http_request(method : String, url : URI, headers : HTTP::Headers? = nil, body : String? = nil) : HTTP::Client::Response
  client = HTTP::Client.new(url)
  client.connect_timeout = 30.seconds
  client.read_timeout = 120.seconds
  begin
    client.exec(method, url.request_target, headers: headers, body: body)
  ensure
    client.close
  end
end

# Crystal's HTTP::Client never follows redirects, so HMAC headers cannot leak
# cross-origin; a 3xx is surfaced as an error instead of being followed.
# 402/429/credit-403 are reported via print_payment_rate_error. Both exit non-zero.
def check_http_response(response : HTTP::Client::Response)
  code = response.status_code
  if code >= 300 && code < 400
    location = response.headers["Location"]? || "(none)"
    STDERR.puts "#{RED}Error: Unexpected redirect (HTTP #{code}) to #{location}; not followed#{RESET}"
    exit 1
  end
  exit 1 if print_payment_rate_error(code, response.body, response.headers["Retry-After"]?)
end

# Any non-2xx status (other than a 428 sudo challenge when allowed) is an
# error, never a result: print status + API error message and exit 1.
def exit_on_non_2xx(response : HTTP::Client::Response, allow_428 = false)
  code = response.status_code
  return if code >= 200 && code < 300
  return if allow_428 && code == 428
  detail = begin
    j = JSON.parse(response.body)
    j["error"]?.try(&.as_s?) || j["message"]?.try(&.as_s?) || response.body
  rescue
    response.body
  end
  STDERR.puts "#{RED}Error: HTTP #{code} - #{detail}#{RESET}"
  exit 1
end

def handle_sudo_challenge(response_body : String, public_key : String, secret_key : String?, method : String, endpoint : String, body : String?) : JSON::Any
  challenge_id = extract_challenge_id(response_body)

  # Never read an OTP from piped stdin: refuse rather than hang or
  # consume script input as the code.
  unless STDIN.tty?
    STDERR.puts "#{RED}Error: sudo OTP required but stdin is not a terminal; re-run interactively#{RESET}"
    exit 1
  end

  STDERR.puts "#{YELLOW}Confirmation required. Check your email for a one-time code.#{RESET}"
  STDERR.print "Enter OTP: "

  otp = STDIN.gets
  if otp.nil? || otp.strip.empty?
    STDERR.puts "#{RED}Error: Operation cancelled#{RESET}"
    exit 1
  end
  otp = otp.strip

  url = URI.parse(API_BASE + endpoint)
  headers = HTTP::Headers{
    "Content-Type" => "application/json"
  }

  request_body = body || ""

  # Add HMAC authentication headers
  if secret_key && !secret_key.empty?
    timestamp = Time.utc.to_unix.to_s
    # Server verifies HMAC against our path without its query string
    message = "#{timestamp}:#{method}:#{endpoint.split('?', 2).first}:#{request_body}"
    signature = OpenSSL::HMAC.hexdigest(:sha256, secret_key, message)

    headers["Authorization"] = "Bearer #{public_key}"
    headers["X-Timestamp"] = timestamp
    headers["X-Signature"] = signature
  else
    headers["Authorization"] = "Bearer #{public_key}"
  end

  # Add sudo headers
  headers["X-Sudo-OTP"] = otp
  if challenge_id
    headers["X-Sudo-Challenge"] = challenge_id
  end

  begin
    response = case method
    when "GET"
      http_request("GET", url, headers)
    when "POST"
      http_request("POST", url, headers, request_body)
    when "PATCH"
      http_request("PATCH", url, headers, request_body)
    when "DELETE"
      http_request("DELETE", url, headers)
    else
      STDERR.puts "#{RED}Error: Unsupported method: #{method}#{RESET}"
      exit 1
    end

    check_http_response(response)
    if response.status_code >= 200 && response.status_code < 300
      STDERR.puts "#{GREEN}Operation completed successfully#{RESET}"
      JSON.parse(response.body)
    else
      STDERR.puts "#{RED}Error: HTTP #{response.status_code}#{RESET}"
      begin
        error_json = JSON.parse(response.body)
        if error_msg = error_json["error"]?.try(&.as_s?)
          STDERR.puts error_msg
        else
          STDERR.puts response.body
        end
      rescue
        STDERR.puts response.body
      end
      exit 1
    end
  rescue ex
    STDERR.puts "#{RED}Error: #{ex.message}#{RESET}"
    exit 1
  end
end

# Validate a resource ID before interpolating it into a URL path segment.
# Rejects empty, >256 chars, "..", or any char outside [A-Za-z0-9._-]
# (so "/", "\\", "?", "#", "%", whitespace and control chars all fail).
def path_id(id : String, label = "resource ID") : String
  if id.empty? || id.size > 256 || id.includes?("..") || !id.matches?(/\A[A-Za-z0-9._\-]+\z/)
    STDERR.puts "#{RED}Error: invalid #{label}: #{id.inspect}#{RESET}"
    exit 1
  end
  id
end

def parse_ports(ports_str : String) : Array(Int32)
  parts = ports_str.split(',')
  ports = [] of Int32
  parts.each do |raw|
    token = raw.strip
    unless token.matches?(/\A[0-9]+\z/)
      STDERR.puts "#{RED}Error: invalid port '#{token}' (expected integer in 1..65535)#{RESET}"
      exit 1
    end
    port = token.to_i32?
    if port.nil? || port < 1 || port > 65535
      STDERR.puts "#{RED}Error: invalid port '#{token}' (expected integer in 1..65535)#{RESET}"
      exit 1
    end
    ports << port
  end
  if ports.empty?
    STDERR.puts "#{RED}Error: invalid ports list '#{ports_str}' (expected comma-separated integers in 1..65535)#{RESET}"
    exit 1
  end
  ports
end

def api_request_with_sudo(endpoint : String, public_key : String, secret_key : String?, method = "GET", data : JSON::Any? = nil) : {Int32, JSON::Any}
  url = URI.parse(API_BASE + endpoint)
  headers = HTTP::Headers{
    "Content-Type" => "application/json"
  }

  body = data ? data.to_json : ""

  # Add HMAC authentication headers if secret_key is provided
  if secret_key && !secret_key.empty?
    timestamp = Time.utc.to_unix.to_s
    # Server verifies HMAC against our path without its query string
    message = "#{timestamp}:#{method}:#{endpoint.split('?', 2).first}:#{body}"

    signature = OpenSSL::HMAC.hexdigest(:sha256, secret_key, message)

    headers["Authorization"] = "Bearer #{public_key}"
    headers["X-Timestamp"] = timestamp
    headers["X-Signature"] = signature
  else
    # Legacy API key authentication
    headers["Authorization"] = "Bearer #{public_key}"
  end

  begin
    response = case method
    when "GET"
      http_request("GET", url, headers)
    when "POST"
      http_request("POST", url, headers, body)
    when "PATCH"
      http_request("PATCH", url, headers, body)
    when "PUT"
      http_request("PUT", url, headers, body)
    when "DELETE"
      http_request("DELETE", url, headers)
    else
      STDERR.puts "#{RED}Error: Unsupported method: #{method}#{RESET}"
      exit 1
    end

    check_http_response(response)
    exit_on_non_2xx(response, allow_428: true)
    {response.status_code, JSON.parse(response.body)}
  rescue ex
    error_msg = ex.message || ""
    if error_msg.downcase.includes?("timestamp")
      STDERR.puts "#{RED}Error: Request timestamp expired (must be within 5 minutes of server time)#{RESET}"
      STDERR.puts "#{YELLOW}Your computer's clock may have drifted.#{RESET}"
      STDERR.puts "Check your system time and sync with NTP if needed:"
      STDERR.puts "  Linux:   sudo ntpdate -s time.nist.gov"
      STDERR.puts "  macOS:   sudo sntp -sS time.apple.com"
      STDERR.puts "  Windows: w32tm /resync"
    else
      STDERR.puts "#{RED}Error: Request failed: #{ex.message}#{RESET}"
    end
    exit 1
  end
end

def api_request(endpoint : String, public_key : String, secret_key : String?, method = "GET", data : JSON::Any? = nil)
  url = URI.parse(API_BASE + endpoint)
  headers = HTTP::Headers{
    "Content-Type" => "application/json"
  }

  body = data ? data.to_json : ""

  # Add HMAC authentication headers if secret_key is provided
  if secret_key && !secret_key.empty?
    timestamp = Time.utc.to_unix.to_s
    # Server verifies HMAC against our path without its query string
    message = "#{timestamp}:#{method}:#{endpoint.split('?', 2).first}:#{body}"

    signature = OpenSSL::HMAC.hexdigest(:sha256, secret_key, message)

    headers["Authorization"] = "Bearer #{public_key}"
    headers["X-Timestamp"] = timestamp
    headers["X-Signature"] = signature
  else
    # Legacy API key authentication
    headers["Authorization"] = "Bearer #{public_key}"
  end

  begin
    response = case method
    when "GET"
      http_request("GET", url, headers)
    when "POST"
      http_request("POST", url, headers, body)
    when "PATCH"
      http_request("PATCH", url, headers, body)
    when "PUT"
      http_request("PUT", url, headers, body)
    when "DELETE"
      http_request("DELETE", url, headers)
    else
      STDERR.puts "#{RED}Error: Unsupported method: #{method}#{RESET}"
      exit 1
    end

    check_http_response(response)
    exit_on_non_2xx(response)
    JSON.parse(response.body)
  rescue ex
    error_msg = ex.message || ""
    if error_msg.downcase.includes?("timestamp") || (response && response.status_code == 401 && response.body.downcase.includes?("timestamp"))
      STDERR.puts "#{RED}Error: Request timestamp expired (must be within 5 minutes of server time)#{RESET}"
      STDERR.puts "#{YELLOW}Your computer's clock may have drifted.#{RESET}"
      STDERR.puts "Check your system time and sync with NTP if needed:"
      STDERR.puts "  Linux:   sudo ntpdate -s time.nist.gov"
      STDERR.puts "  macOS:   sudo sntp -sS time.apple.com"
      STDERR.puts "  Windows: w32tm /resync"
    else
      STDERR.puts "#{RED}Error: Request failed: #{ex.message}#{RESET}"
    end
    exit 1
  end
end

# First non-empty string value among keys in a JSON object response, or nil.
def first_id(result : JSON::Any, *keys : String) : String?
  h = result.as_h?
  return nil unless h
  keys.each do |k|
    if v = h[k]?.try(&.as_s?)
      return v unless v.empty?
    end
  end
  nil
end

JOB_TERMINAL_STATUSES = ["completed", "failed", "timeout", "cancelled"]

# POST /services/:id/execute may answer 202 with only a job_id; poll
# GET /jobs/:job_id until a terminal status before reading stdout/stderr.
def await_service_exec_job(result : JSON::Any, public_key : String, secret_key : String?) : JSON::Any
  h = result.as_h?
  return result unless h
  return result if h.has_key?("stdout")
  job_id = first_id(result, "job_id")
  return result unless job_id
  path = "/jobs/#{path_id(job_id, "job ID")}"
  delays = [0.3, 0.45, 0.7, 0.9, 0.65, 1.6, 2.0]
  polls = 0
  deadline = Time.monotonic + 600.seconds
  loop do
    if Time.monotonic >= deadline
      STDERR.puts "#{RED}Error: timed out waiting for job #{job_id} after 600s#{RESET}"
      exit 1
    end
    delay = delays[Math.min(polls, delays.size - 1)]
    sleep delay.seconds
    polls += 1
    job = api_request(path, public_key, secret_key)
    status = first_id(job, "status")
    if status && JOB_TERMINAL_STATUSES.includes?(status)
      # Some job payloads nest stdout/stderr/exit_code under "result";
      # flatten them to top level, keeping our job's status & job_id.
      if (job_h = job.as_h?) && !job_h.has_key?("stdout") && (nested = job_h["result"]?.try(&.as_h?))
        merged = {} of String => JSON::Any
        job_h.each { |k, v| merged[k] = v }
        nested.each { |k, v| merged[k] = v }
        if st = job_h["status"]?
          merged["status"] = st
        end
        if jid = job_h["job_id"]?
          merged["job_id"] = jid
        end
        return JSON::Any.new(merged)
      end
      return job
    end
  end
end

def execute_async(language : String, code : String, public_key : String, secret_key : String?, network_mode : String? = nil, target_os : String? = nil) : JSON::Any
  payload = JSON.parse({language: language, code: code}.to_json)
  if network_mode && !network_mode.empty?
    payload.as_h["network_mode"] = JSON::Any.new(network_mode)
  end
  if target_os && !target_os.empty?
    payload.as_h["os"] = JSON::Any.new(target_os)
  end
  api_request("/execute/async", public_key, secret_key, method: "POST", data: payload)
end

def get_job(job_id : String, public_key : String, secret_key : String?) : JSON::Any
  api_request("/jobs/#{path_id(job_id, "job ID")}", public_key, secret_key)
end

def cancel_job(job_id : String, public_key : String, secret_key : String?) : JSON::Any
  api_request("/jobs/#{path_id(job_id, "job ID")}", public_key, secret_key, method: "DELETE")
end

def parse_strict_ports(raw : String) : Array(Int32)
  if raw.strip.empty?
    STDERR.puts "#{RED}Error: --ports must be comma-separated port numbers 1-65535 (got '#{raw}')#{RESET}"
    exit 1
  end
  result = [] of Int32
  raw.split(',').each do |part|
    tok = part.strip
    if tok.empty? || !tok.matches?(/\A[0-9]+\z/)
      STDERR.puts "#{RED}Error: --ports must be comma-separated port numbers 1-65535 (got '#{raw}')#{RESET}"
      exit 1
    end
    n = tok.to_i32?
    if n.nil? || n < 1 || n > 65535
      STDERR.puts "#{RED}Error: --ports must be comma-separated port numbers 1-65535 (got '#{raw}')#{RESET}"
      exit 1
    end
    result << n
  end
  result
end

def build_service_fork_payload(name : String? = nil, ports : String? = nil, vcpu : Int32? = nil,
                               network : String? = nil, start : Bool? = nil) : JSON::Any
  if v = vcpu
    if v < 1 || v > 8
      STDERR.puts "#{RED}Error: --vcpu must be between 1 and 8#{RESET}"
      exit 1
    end
  end
  if net = network
    if net != "zerotrust" && net != "semitrusted"
      STDERR.puts "#{RED}Error: --network must be zerotrust or semitrusted#{RESET}"
      exit 1
    end
  end
  hash = Hash(String, JSON::Any).new
  if n = name
    hash["name"] = JSON::Any.new(n) unless n.empty?
  end
  if p = ports
    port_nums = parse_strict_ports(p)
    hash["ports"] = JSON::Any.new(port_nums.map { |x| JSON::Any.new(x.to_i64) })
  end
  if v = vcpu
    hash["vcpu"] = JSON::Any.new(v.to_i64)
  end
  if net = network
    hash["network_mode"] = JSON::Any.new(net)
  end
  unless start.nil?
    hash["start"] = JSON::Any.new(start)
  end
  JSON::Any.new(hash)
end

def service_fork(service_id : String, public_key : String, secret_key : String?,
                 name : String? = nil, ports : String? = nil, vcpu : Int32? = nil,
                 network : String? = nil, start : Bool? = nil) : JSON::Any
  sid = path_id(service_id, "service ID")
  payload = build_service_fork_payload(name: name, ports: ports, vcpu: vcpu, network: network, start: start)
  api_request("/services/#{sid}/fork", public_key, secret_key, method: "POST", data: payload)
end

def validate_max_unattended(max_unattended : Int32?) : Int32?
  if mu = max_unattended
    if mu < 1 || mu > 100
      STDERR.puts "#{RED}Error: --max-unattended must be an integer between 1 and 100#{RESET}"
      exit 1
    end
    return mu
  end
  nil
end

def build_cron_set_payload(schedule : String, command : String, max_unattended : Int32? = nil) : JSON::Any
  if schedule.empty? || command.empty?
    STDERR.puts "#{RED}Error: --cron-set needs a non-empty schedule and command#{RESET}"
    exit 1
  end
  entry = Hash(String, JSON::Any).new
  entry["schedule"] = JSON::Any.new(schedule)
  entry["command"] = JSON::Any.new(command)
  entries = [JSON::Any.new(entry)]
  hash = Hash(String, JSON::Any).new
  hash["entries"] = JSON::Any.new(entries)
  if mu = validate_max_unattended(max_unattended)
    hash["max_unattended"] = JSON::Any.new(mu.to_i64)
  end
  JSON::Any.new(hash)
end

def build_cron_sync_payload(max_unattended : Int32? = nil) : JSON::Any
  hash = Hash(String, JSON::Any).new
  hash["sync_crontab"] = JSON::Any.new(true)
  if mu = validate_max_unattended(max_unattended)
    hash["max_unattended"] = JSON::Any.new(mu.to_i64)
  end
  JSON::Any.new(hash)
end

def service_cron_get(service_id : String, public_key : String, secret_key : String?) : JSON::Any
  sid = path_id(service_id, "service ID")
  api_request("/services/#{sid}/cron", public_key, secret_key, method: "GET")
end

def service_cron_set(service_id : String, schedule : String, command : String, public_key : String, secret_key : String?,
                     max_unattended : Int32? = nil) : JSON::Any
  sid = path_id(service_id, "service ID")
  payload = build_cron_set_payload(schedule, command, max_unattended: max_unattended)
  api_request("/services/#{sid}/cron", public_key, secret_key, method: "PUT", data: payload)
end

def service_cron_sync(service_id : String, public_key : String, secret_key : String?,
                      max_unattended : Int32? = nil) : JSON::Any
  sid = path_id(service_id, "service ID")
  payload = build_cron_sync_payload(max_unattended: max_unattended)
  api_request("/services/#{sid}/cron", public_key, secret_key, method: "PUT", data: payload)
end

def service_cron_clear(service_id : String, public_key : String, secret_key : String?) : JSON::Any
  sid = path_id(service_id, "service ID")
  api_request("/services/#{sid}/cron", public_key, secret_key, method: "DELETE")
end

def print_cron_state(result : JSON::Any, service_id : String)
  c = result["cron"]?.try(&.as_h?) ? result["cron"] : result
  puts "Cron for #{service_id}"
  if paused_any = c["paused"]?
    paused = paused_any.as_bool? == true
    why = c["pause_reason"]?.try(&.as_s?) || c["paused_reason"]?.try(&.as_s?) || ""
    if paused && !why.empty?
      puts "  Paused: yes (#{why})"
    else
      puts "  Paused: #{paused ? "yes" : "no"}"
    end
  end
  if c["unattended_runs"]? || c["max_unattended"]?
    runs_str = c["unattended_runs"]?.try { |v| v.raw.nil? ? "0" : v.to_s } || "0"
    max_str = c["max_unattended"]?.try { |v| v.raw.nil? ? "N/A" : v.to_s } || "N/A"
    puts "  Unattended runs: #{runs_str}/#{max_str}"
  end
  nxt = c["next_run_at"]?.try(&.as_s?) || c["next_run"]?.try(&.as_s?)
  puts "  Next run: #{(nxt && !nxt.empty?) ? nxt : "N/A"}"
  if entries = c["entries"]?.try(&.as_a?)
    if entries.empty?
      puts "  Entries: none"
    else
      puts "  Entries:"
      entries.each do |e|
        sched = e["schedule"]?.try(&.as_s?) || "?"
        cmd = e["command"]?.try(&.as_s?) || ""
        enext = e["next_run_at"]?.try(&.as_s?)
        suffix = (enext && !enext.empty?) ? "   (next #{enext})" : ""
        printf "    %-16s %s%s\n", sched, cmd, suffix
      end
    end
  else
    puts "  Entries: none"
  end
end

def update_service_domains(service_id : String, action : String, domains : String, public_key : String, secret_key : String?) : JSON::Any
  unless action == "custom_domains" || action == "add" || action == "remove"
    STDERR.puts "#{RED}Error: invalid domain action '#{action}' (allowed: custom_domains, add, remove)#{RESET}"
    exit 1
  end
  sid = path_id(service_id, "service ID")
  domain_list = domains.split(',').map(&.strip).reject(&.empty?)
  if domain_list.empty? && action != "custom_domains"
    STDERR.puts "#{RED}Error: --domains must contain at least one domain#{RESET}"
    exit 1
  end
  payload = JSON.parse({action => domain_list}.to_json)
  api_request("/services/#{sid}/domains", public_key, secret_key, method: "PUT", data: payload)
end

def api_request_text(endpoint : String, public_key : String, secret_key : String?, body : String) : Bool
  url = URI.parse(API_BASE + endpoint)
  headers = HTTP::Headers{
    "Content-Type" => "text/plain"
  }

  # Add HMAC authentication headers if secret_key is provided
  if secret_key && !secret_key.empty?
    timestamp = Time.utc.to_unix.to_s
    # Server verifies HMAC against our path without its query string
    message = "#{timestamp}:PUT:#{endpoint.split('?', 2).first}:#{body}"
    signature = OpenSSL::HMAC.hexdigest(:sha256, secret_key, message)
    headers["Authorization"] = "Bearer #{public_key}"
    headers["X-Timestamp"] = timestamp
    headers["X-Signature"] = signature
  else
    headers["Authorization"] = "Bearer #{public_key}"
  end

  begin
    response = http_request("PUT", url, headers, body)
    check_http_response(response)
    return response.status_code >= 200 && response.status_code < 300
  rescue
    return false
  end
end

def read_env_file(path : String) : String
  unless File.exists?(path)
    STDERR.puts "#{RED}Error: Env file not found: #{path}#{RESET}"
    exit 1
  end
  File.read(path)
end

def build_env_content(envs : Array(String), env_file : String?) : String
  lines = envs.dup
  if env_file && !env_file.empty?
    content = read_env_file(env_file)
    content.split('\n').each do |line|
      trimmed = line.strip
      if !trimmed.empty? && !trimmed.starts_with?('#')
        lines << trimmed
      end
    end
  end
  lines.join('\n')
end

def cmd_service_env(args)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  action = args[:env_action]?.as?(String) || ""
  target = args[:env_target]?.as?(String) || ""

  case action
  when "status"
    if target.empty?
      STDERR.puts "#{RED}Error: service env status requires service ID#{RESET}"
      exit 1
    end
    result = api_request("/services/#{path_id(target)}/env", public_key, secret_key)
    if result["has_vault"]?.try(&.as_bool?) == true
      puts "#{GREEN}Vault: configured#{RESET}"
      if env_count = result["env_count"]?
        puts "Variables: #{env_count}"
      end
      if updated_at = result["updated_at"]?.try(&.as_s?)
        puts "Updated: #{updated_at}"
      end
    else
      puts "#{YELLOW}Vault: not configured#{RESET}"
    end
  when "set"
    if target.empty?
      STDERR.puts "#{RED}Error: service env set requires service ID#{RESET}"
      exit 1
    end
    svc_envs = args[:svc_envs]?.as?(Array(String)) || [] of String
    svc_env_file = args[:svc_env_file]?.as?(String)
    if svc_envs.empty? && (svc_env_file.nil? || svc_env_file.empty?)
      STDERR.puts "#{RED}Error: service env set requires -e or --env-file#{RESET}"
      exit 1
    end
    env_content = build_env_content(svc_envs, svc_env_file)
    if env_content.size > MAX_ENV_CONTENT_SIZE
      STDERR.puts "#{RED}Error: Env content exceeds maximum size of 64KB#{RESET}"
      exit 1
    end
    if api_request_text("/services/#{path_id(target)}/env", public_key, secret_key, env_content)
      puts "#{GREEN}Vault updated for service #{target}#{RESET}"
    else
      STDERR.puts "#{RED}Error: Failed to update vault#{RESET}"
      exit 1
    end
  when "export"
    if target.empty?
      STDERR.puts "#{RED}Error: service env export requires service ID#{RESET}"
      exit 1
    end
    result = api_request("/services/#{path_id(target)}/env/export", public_key, secret_key, method: "POST", data: JSON.parse("{}"))
    if content = result["env"]?.try(&.as_s?)
      print content
    end
  when "delete"
    if target.empty?
      STDERR.puts "#{RED}Error: service env delete requires service ID#{RESET}"
      exit 1
    end
    api_request("/services/#{path_id(target)}/env", public_key, secret_key, method: "DELETE")
    puts "#{GREEN}Vault deleted for service #{target}#{RESET}"
  else
    STDERR.puts "#{RED}Error: Unknown env action: #{action}#{RESET}"
    STDERR.puts "Usage: un.cr service env <status|set|export|delete> <service_id>"
    exit 1
  end
end

def build_input_files(args) : Array(JSON::Any)
  input_files = [] of JSON::Any
  if files = args[:files]?.as?(Array(String))
    files.each do |filepath|
      unless File.exists?(filepath)
        STDERR.puts "#{RED}Error: Input file not found: #{filepath}#{RESET}"
        exit 1
      end
      content = Base64.strict_encode(File.read(filepath))
      input_files << JSON.parse({
        filename: File.basename(filepath),
        content: content
      }.to_json)
    end
  end
  if files_path = args[:files_path]?.as?(Array(String))
    files_path.each do |filepath|
      unless File.exists?(filepath)
        STDERR.puts "#{RED}Error: Input file not found: #{filepath}#{RESET}"
        exit 1
      end
      content = Base64.strict_encode(File.read(filepath))
      input_files << JSON.parse({
        filename: filepath,
        content: content
      }.to_json)
    end
  end
  input_files
end

def cmd_execute(args)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  filename = args[:source_file].as(String)
  unless File.exists?(filename)
    STDERR.puts "#{RED}Error: File not found: #{filename}#{RESET}"
    exit 1
  end

  language = detect_language(filename)
  if language == "unknown"
    STDERR.puts "#{RED}Error: Cannot detect language for #{filename}#{RESET}"
    exit 1
  end

  code = File.read(filename)

  # Build request payload
  payload = JSON.parse({language: language, code: code}.to_json)

  # Add environment variables
  if env_vars = args[:env]?.as?(Array(String))
    env_hash = {} of String => String
    env_vars.each do |e|
      if e.includes?('=')
        k, v = e.split('=', 2)
        env_hash[k] = v
      end
    end
    unless env_hash.empty?
      payload.as_h["env"] = JSON.parse(env_hash.to_json)
    end
  end

  # Add input files
  input_files = build_input_files(args)
  unless input_files.empty?
    payload.as_h["input_files"] = JSON.parse(input_files.to_json)
  end

  # Add options (-o DIR implies -a)
  want_artifacts = args[:artifacts]?.as?(Bool) || !args[:output_dir]?.as?(String).nil?
  if want_artifacts
    payload.as_h["return_artifact"] = JSON::Any.new(true)
  end
  if network = args[:network]?.as?(String)
    payload.as_h["network_mode"] = JSON::Any.new(network)
  end
  if target_os = args[:target_os]?.as?(String)
    payload.as_h["os"] = JSON::Any.new(target_os)
  end

  # Execute
  result = api_request("/execute", public_key, secret_key, method: "POST", data: payload)
  # HTTP 202 Accepted: our code runs as a job; poll its job_id until done
  result = await_service_exec_job(result, public_key, secret_key)

  # Print output
  if stdout = result["stdout"]?.try(&.as_s?)
    print BLUE, stdout, RESET
  end
  if stderr = result["stderr"]?.try(&.as_s?)
    STDERR.print RED, stderr, RESET
  end

  # Save artifacts
  if want_artifacts && (artifacts = result["artifacts"]?.try(&.as_a?))
    out_dir = args[:output_dir]?.as?(String) || "."
    Dir.mkdir_p(out_dir)
    artifacts.each do |artifact|
      filename = artifact["filename"]?.try(&.as_s?) || ""
      unless safe_artifact_filename?(filename)
        STDERR.puts "#{RED}Error: refusing unsafe artifact filename #{filename.inspect}#{RESET}"
        exit 1
      end
      content = Base64.decode(artifact["content_base64"].as_s)
      path = File.join(out_dir, filename)
      # Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
      unless write_private_atomic(path, content, 0o700)
        STDERR.puts "#{RED}Error: could not write artifact #{path} (symlink or unwritable)#{RESET}"
        exit 1
      end
      STDERR.puts "#{GREEN}Saved: #{path}#{RESET}"
    end
  end

  raw_code = result["exit_code"]?
  exit_code = if raw_code.nil? || raw_code.raw.nil?
                0
              elsif (i = raw_code.as_i64?)
                (i >= 0 && i <= 255) ? i.to_i32 : 1
              elsif (f = raw_code.as_f?)
                (f == f.floor && f >= 0 && f <= 255) ? f.to_i32 : 1
              elsif (str = raw_code.as_s?)
                (n = str.to_i32?) ? n : 1
              else
                1
              end
  status = result["status"]?.try(&.as_s?)
  if exit_code == 0 && status && ["failed", "timeout", "cancelled"].includes?(status)
    exit_code = 1
  end
  final_code = exit_code == 0 ? 0 : ((1..255).includes?(exit_code) ? exit_code : 1)
  exit final_code
end

def cmd_session(args)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  if args[:list]?.as?(Bool)
    result = api_request("/sessions", public_key, secret_key)
    sessions = result["sessions"]?.try(&.as_a?) || [] of JSON::Any
    if sessions.empty?
      puts "No active sessions"
    else
      printf "%-40s %-10s %-10s %s\n", "ID", "Shell", "Status", "Created"
      sessions.each do |s|
        printf "%-40s %-10s %-10s %s\n",
          s["id"]?.try(&.as_s?) || "N/A",
          s["shell"]?.try(&.as_s?) || "N/A",
          s["status"]?.try(&.as_s?) || "N/A",
          s["created_at"]?.try(&.as_s?) || "N/A"
      end
    end
    return
  end

  if info_id = args[:session_info]?.as?(String)
    result = api_request("/sessions/#{path_id(info_id)}", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if kill_id = args[:kill]?.as?(String)
    api_request("/sessions/#{path_id(kill_id)}", public_key, secret_key, method: "DELETE")
    puts "#{GREEN}Session terminated: #{kill_id}#{RESET}"
    return
  end

  if freeze_id = args[:session_freeze]?.as?(String)
    api_request("/sessions/#{path_id(freeze_id)}/freeze", public_key, secret_key, method: "POST")
    puts "#{GREEN}Session frozen: #{freeze_id}#{RESET}"
    return
  end

  if unfreeze_id = args[:session_unfreeze]?.as?(String)
    api_request("/sessions/#{path_id(unfreeze_id)}/unfreeze", public_key, secret_key, method: "POST")
    puts "#{GREEN}Session unfreezing: #{unfreeze_id}#{RESET}"
    return
  end

  if boost_id = args[:session_boost]?.as?(String)
    vcpu = args[:vcpu]?.as?(Int32) || 2
    payload = JSON.parse({vcpu: vcpu}.to_json)
    api_request("/sessions/#{path_id(boost_id)}/boost", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Session boosted to #{vcpu} vCPU: #{boost_id}#{RESET}"
    return
  end

  if unboost_id = args[:session_unboost]?.as?(String)
    api_request("/sessions/#{path_id(unboost_id)}/unboost", public_key, secret_key, method: "POST")
    puts "#{GREEN}Session unboosted: #{unboost_id}#{RESET}"
    return
  end

  if execute_id = args[:session_execute]?.as?(String)
    command = args[:command]?.as?(String) || ""
    payload = JSON.parse({language: "bash", code: command}.to_json)
    result = api_request("/sessions/#{path_id(execute_id)}/execute", public_key, secret_key, method: "POST", data: payload)
    # HTTP 202 Accepted: poll our job_id until it finishes
    result = await_service_exec_job(result, public_key, secret_key)
    if stdout = result["stdout"]?.try(&.as_s?)
      print BLUE, stdout, RESET
    end
    if stderr = result["stderr"]?.try(&.as_s?)
      STDERR.print RED, stderr, RESET
    end
    rc = result["exit_code"]?.try(&.as_i?) || 0
    status = result["status"]?.try(&.as_s?)
    if rc == 0 && status && ["failed", "timeout", "cancelled"].includes?(status)
      rc = 1
    end
    exit(rc > 0 && rc < 256 ? rc : 1) if rc != 0
    return
  end

  if snapshot_id = args[:snapshot]?.as?(String)
    payload = JSON.parse("{}")
    if name = args[:snapshot_name]?.as?(String)
      payload.as_h["name"] = JSON::Any.new(name)
    end
    if args[:snapshot_hot]?.as?(Bool)
      payload.as_h["hot"] = JSON::Any.new(true)
    end
    result = api_request("/sessions/#{path_id(snapshot_id)}/snapshot", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Snapshot created#{RESET}"
    puts result.to_pretty_json
    return
  end

  # Create new session
  payload = JSON.parse({shell: "bash"}.to_json)

  if network = args[:network]?.as?(String)
    payload.as_h["network_mode"] = JSON::Any.new(network)
  end
  if target_os = args[:target_os]?.as?(String)
    payload.as_h["os"] = JSON::Any.new(target_os)
  end
  if vcpu = args[:vcpu]?.as?(Int32)
    if vcpu < 1 || vcpu > 8
      STDERR.puts "#{RED}Error: --vcpu must be between 1 and 8#{RESET}"
      exit 1
    end
    payload.as_h["vcpu"] = JSON::Any.new(vcpu.to_i64)
  end

  if shell = args[:shell]?.as?(String)
    payload.as_h["shell"] = JSON::Any.new(shell)
  end
  if args[:tmux]?.as?(Bool)
    payload.as_h["multiplexer"] = JSON::Any.new("tmux")
  elsif args[:screen]?.as?(Bool)
    payload.as_h["multiplexer"] = JSON::Any.new("screen")
  end

  # Add input files
  input_files = build_input_files(args)
  unless input_files.empty?
    payload.as_h["input_files"] = JSON.parse(input_files.to_json)
  end

  puts "#{YELLOW}Creating session...#{RESET}"
  result = api_request("/sessions", public_key, secret_key, method: "POST", data: payload)
  puts "#{GREEN}Session created: #{first_id(result, "session_id", "id") || "N/A"}#{RESET}"
  puts "#{YELLOW}(Interactive sessions require WebSocket - use un2 for full support)#{RESET}"
end

def cmd_languages(args)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  # Try to load from cache first
  cached_response = load_languages_cache
  result : JSON::Any

  if cached_response
    result = JSON.parse(cached_response)
  else
    # Fetch from API
    result = api_request("/languages", public_key, secret_key)

    # Save to cache
    save_languages_cache(result)
  end

  languages = result["languages"]?.try(&.as_a?) || [] of JSON::Any

  if args[:json]?.as?(Bool)
    # Output as JSON array of language names
    names = languages.map { |l| l["name"]?.try(&.as_s?) || "" }.reject(&.empty?)
    puts names.to_json
  else
    # Output one language per line
    languages.each do |lang|
      if name = lang["name"]?.try(&.as_s?)
        puts name
      end
    end
  end
end

# ---------------------------------------------------------------------------
# un key --rotate [--otp CODE] — rotate this key's secret (see CLI_SPEC.md)
# ---------------------------------------------------------------------------

# The accounts.csv the credentials came from, or nil (flags / env vars).
# Mirrors get_api_keys' tiers.
def credentials_csv_path(args_key : String?, args_public_key : String?, account : Int32?) : String?
  return nil if args_public_key && !args_public_key.empty? && args_key && !args_key.empty?
  if account.nil?
    env_pk = ENV["UNSANDBOX_PUBLIC_KEY"]?
    env_sk = ENV["UNSANDBOX_SECRET_KEY"]?
    return nil if env_pk && !env_pk.empty? && env_sk && !env_sk.empty?
  end
  idx = account || (ENV["UNSANDBOX_ACCOUNT"]?.try(&.to_i?) || 0).to_i32
  home = ENV["HOME"]?
  if home && !home.empty?
    path = File.join(home, ".unsandbox", "accounts.csv")
    return path if load_accounts_csv(path, idx)
  end
  return "accounts.csv" if load_accounts_csv("accounts.csv", idx)
  nil
end

# Replace the secret (2nd field) on the line whose 1st field equals public_key.
# Every other line, field, comment and the order stay as they are.
# Temp file (0600) in the same directory, then rename.
def rewrite_accounts_csv(path : String, public_key : String, new_secret : String) : Bool
  content = read_private_nofollow(path)
  return false if content.nil?
  lines = content.split('\n')
  changed = false
  lines.each_with_index do |line, i|
    t = line.strip
    next if t.empty? || t.starts_with?('#')
    fields = line.split(',')
    if fields.size >= 2 && fields[0].strip == public_key
      fields[1] = new_secret
      lines[i] = fields.join(',')
      changed = true
      break
    end
  end
  return false unless changed
  write_private_atomic(path, lines.join('\n'))
end

# Strict basename check for server-supplied artifact filenames (matches C's
# is_safe_artifact_filename): rejects empty, ".", "..", a leading "-", path
# separators ("/", "\"), control characters (< 0x20, 0x7F) and names longer
# than 255 bytes.
def safe_artifact_filename?(name : String) : Bool
  return false if name.empty? || name == "." || name == ".."
  return false if name.starts_with?('-')
  return false if name.bytesize > 255
  name.each_byte do |b|
    return false if b == '/'.ord || b == '\\'.ord || b < 0x20 || b == 0x7f
  end
  true
end

# Write content to path atomically and privately. Refuses a symlink at path
# (File.symlink? uses lstat, so dangling links too), creates a random temp
# file in the same directory with O_CREAT|O_EXCL (which never follows a
# symlink at the temp name) and mode 0600 before any byte is written, then
# chmods it to mode (0600 default, 0700 for executables) and renames it over
# path. The temp file is removed on any failure. Returns true on success.
def write_private_atomic(path : String, content : String | Bytes, mode : Int32 = 0o600) : Bool
  return false if File.symlink?(path)
  tmp = File.join(File.dirname(path), ".#{File.basename(path)}.#{Random::Secure.hex(16)}.tmp")
  fd = LibC.open(tmp.check_no_null_byte, LibC::O_WRONLY | LibC::O_CREAT | LibC::O_EXCL | LibC::O_CLOEXEC, 0o600)
  return false if fd < 0
  begin
    io = IO::FileDescriptor.new(fd)
    begin
      if content.is_a?(Bytes)
        io.write(content)
      else
        io.print(content)
      end
      io.flush
    ensure
      io.close
    end
    File.chmod(tmp, mode)
    File.rename(tmp, path)
  rescue
    begin
      File.delete(tmp)
    rescue
    end
    return false
  end
  true
end

def rotate_secret_post(public_key : String, secret_key : String, otp : String? = nil, challenge : String? = nil) : HTTP::Client::Response
  path = "/keys/self/rotate-secret"
  body = "{}"
  timestamp = Time.utc.to_unix.to_s
  signature = OpenSSL::HMAC.hexdigest(:sha256, secret_key, "#{timestamp}:POST:#{path}:#{body}")
  headers = HTTP::Headers{
    "Authorization" => "Bearer #{public_key}",
    "X-Timestamp"   => timestamp,
    "X-Signature"   => signature,
    "Content-Type"  => "application/json",
  }
  if otp
    headers["X-Sudo-OTP"] = otp
    headers["X-Sudo-Challenge"] = challenge || ""
  end
  http_request("POST", URI.parse(API_BASE + path), headers, body)
end

def rotate_json_field(body : String, field : String) : String?
  JSON.parse(body)[field]?.try(&.as_s?)
rescue
  nil
end

def rotate_fail(response : HTTP::Client::Response)
  error = rotate_json_field(response.body, "error")
  message = rotate_json_field(response.body, "message")
  if response.status_code == 403 && error == "email_required"
    STDERR.puts "Error: this key has no email; add one or use POST /keys/recover"
    exit 3
  end
  if response.status_code == 401
    STDERR.puts "Error: authentication failed"
    exit 3
  end
  # 402 / 429 / credit-403: structured hint with Retry-After & buy-credit URL.
  exit 4 if print_payment_rate_error(response.status_code, response.body, response.headers["Retry-After"]?)
  STDERR.puts "Error: #{message || error || "HTTP #{response.status_code}"}"
  exit 4
end

def cmd_key_rotate(args)
  api_key = args[:api_key]?.as?(String)
  args_pk = args[:public_key]?.as?(String)
  account = args[:account]?.as?(Int32)
  public_key, secret_key = get_api_keys(api_key, args_public_key: args_pk, account: account)
  if secret_key.nil? || secret_key.empty?
    STDERR.puts "Error: API credentials required"
    exit 3
  end
  sk = secret_key.not_nil!

  home = ENV["HOME"]?
  if home.nil? || home.empty?
    STDERR.puts "Error: HOME is not set; cannot store our rotation challenge"
    exit 2
  end
  dir = File.join(home, ".unsandbox")
  digest = OpenSSL::Digest.new("SHA256")
  digest.update(public_key)
  challenge_file = File.join(dir, "rotate-#{digest.final.hexstring[0, 16]}.challenge")

  otp_arg = args[:otp]?.as?(String)
  begin
    if otp_arg
      if File.symlink?(challenge_file)
        STDERR.puts "Error: refusing to read #{challenge_file}: it is a symlink"
        exit 2
      end
      challenge_raw = read_private_nofollow(challenge_file)
      if challenge_raw.nil?
        STDERR.puts "Error: no rotation in progress; run: un key --rotate"
        exit 2
      end
      challenge = challenge_raw.strip
      response = rotate_secret_post(public_key, sk, otp_arg.strip, challenge)
      # Drop the challenge only once spent (2xx) or gone (404 / 410); keep it
      # on 400/401/403/429/5xx so the user can retry.
      code = response.status_code
      if ((code >= 200 && code < 300) || code == 404 || code == 410) && File.info?(challenge_file, follow_symlinks: false)
        File.delete(challenge_file)
      end
    else
      response = rotate_secret_post(public_key, sk)
      if response.status_code == 428
        challenge = rotate_json_field(response.body, "challenge_id") || ""
        if STDIN.tty?
          STDERR.puts "One-time code emailed to the key owner."
          STDERR.print "Code: "
          STDERR.flush
          otp = (STDIN.gets || "").strip
          if otp.empty?
            STDERR.puts "Error: cancelled"
            exit 1
          end
          response = rotate_secret_post(public_key, sk, otp, challenge)
        else
          unless Dir.exists?(dir)
            Dir.mkdir_p(dir)
            File.chmod(dir, 0o700)
          end
          unless write_private_atomic(challenge_file, challenge)
            STDERR.puts "Error: cannot save challenge to #{challenge_file}"
            exit 1
          end
          puts "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
          return
        end
      end
    end
  rescue ex : Socket::Error | IO::Error
    STDERR.puts "Error: #{ex.message}"
    exit 4
  end

  response = response.not_nil!
  rotate_fail(response) unless response.status_code == 200
  new_secret = rotate_json_field(response.body, "secret")
  if new_secret.nil? || new_secret.empty?
    STDERR.puts "Error: API returned no secret"
    exit 4
  end

  csv_path = credentials_csv_path(api_key, args_pk, account)
  if csv_path && rewrite_accounts_csv(csv_path, public_key, new_secret)
    puts "Secret rotated. Updated #{csv_path} (public key #{public_key})."
  else
    puts "New secret (shown once, store it now): #{new_secret}"
    puts "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."
  end
end

def cmd_key(args)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  # Validate key
  url = URI.parse(API_BASE + "/keys/validate")
  headers = HTTP::Headers{
    "Content-Type" => "application/json"
  }

  body = ""

  # --buy-credit: open our portal's buy credit page
  if args[:buy_credit]?.as?(Bool)
    buy_credit_url = "#{PORTAL_BASE}/buy-credit?key=#{public_key}"
    puts "Opening buy credit page in browser..."
    puts "If browser doesn't open, visit: #{buy_credit_url}"
    # Spawn our opener directly (argv, no shell): our URL is one argument.
    ["xdg-open", "open"].each do |browser|
      next unless Process.find_executable(browser)
      Process.new(browser, [buy_credit_url],
        output: Process::Redirect::Close, error: Process::Redirect::Close)
      break
    end
    return
  end

  # Add HMAC authentication headers if secret_key is provided
  if secret_key && !secret_key.empty?
    timestamp = Time.utc.to_unix.to_s
    message = "#{timestamp}:POST:/keys/validate:#{body}"

    signature = OpenSSL::HMAC.hexdigest(:sha256, secret_key, message)

    headers["Authorization"] = "Bearer #{public_key}"
    headers["X-Timestamp"] = timestamp
    headers["X-Signature"] = signature
  else
    # Legacy API key authentication
    headers["Authorization"] = "Bearer #{public_key}"
  end

  # Display per CLI_SPEC.md "`un key` output": the API returns no public key,
  # so we print ours; expiry derives from valid_through (ms since epoch).
  response = begin
    http_request("POST", url, headers, body)
  rescue ex
    STDERR.puts "#{RED}Error: Failed to validate key: #{ex.message}#{RESET}"
    exit 1
  end
  check_http_response(response)
  result = (JSON.parse(response.body) rescue JSON.parse("{}"))
  result = JSON.parse("{}") unless result.as_h?

  state = "invalid"
  reason = ""
  case response.status_code
  when 200
    state = result["status"]?.try(&.as_s?) || (result["valid"]?.try(&.as_bool?) ? "active" : "invalid")
    reason = "status #{state}"
  when 401
    reason = result["error"]?.try(&.as_s?) || "unauthorized"
    state = case reason
            when ":expired", "expired"     then "expired"
            when ":suspended", "suspended" then "suspended"
            else                                "invalid"
            end
  else
    msg = result["error"]?.try(&.as_s?) || result["message"]?.try(&.as_s?) || ""
    STDERR.puts "#{RED}Error: HTTP #{response.status_code} #{msg}#{RESET}"
    exit 4
  end

  case state
  when "active"
    # fall through to the details below
  when "expired"
    puts "#{RED}Expired#{RESET}"
    puts "Public Key: #{public_key}"
    puts "#{YELLOW}To buy credit: Visit #{PORTAL_BASE}/buy-credit?key=#{public_key}#{RESET}"
    exit 3
  when "suspended"
    puts "#{RED}Suspended#{RESET}"
    puts "Public Key: #{public_key}"
    exit 3
  else
    puts "#{RED}Invalid#{RESET}"
    puts "Public Key: #{public_key}"
    puts "Reason: #{reason}"
    exit 3
  end

  # Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
  billing = result["billing"]?.try(&.as_s?).presence
  billing ||= result["tier"]?.try { |t| t.as_i64? || t.as_f?.try(&.to_i64) }.try { |t| t == -1 ? "free" : t == 0 ? "demo" : "credit" }
  billing ||= "N/A"
  concurrency = result["concurrency"]?.try { |c| c.as_i64? || c.as_f?.try(&.to_i64) }.try(&.to_s) || "N/A"
  credit = result["credit_balance_usd"]?.try(&.as_s?)
  status = result["status"]?.try(&.as_s?) || "N/A"
  expires = "N/A"
  remaining = "N/A"
  if vt = result["valid_through"]?.try { |v| v.as_i64? || v.as_f?.try(&.to_i64) }
    secs = vt // 1000
    expires = Time.unix(secs).to_utc.to_s("%Y-%m-%dT%H:%M:%SZ")
    left = secs - Time.utc.to_unix
    remaining = left <= 0 ? "expired" : "#{left // 86400}d #{left % 86400 // 3600}h #{left % 3600 // 60}m"
  end

  puts "#{GREEN}Valid#{RESET}"
  puts "Public Key: #{public_key}"
  puts "Billing: #{billing}"
  puts "Concurrency: #{concurrency}"
  puts "Credit: $#{credit}" if billing == "credit" && credit
  puts "Status: #{status}"
  puts "Expires: #{expires}"
  puts "Time Remaining: #{remaining}"
end

def cmd_image(args)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  if args[:list]?.as?(Bool)
    result = api_request("/images", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if args[:image_owned]?.as?(Bool)
    result = api_request("/images/owned", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if args[:image_shared]?.as?(Bool)
    result = api_request("/images/shared", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if args[:image_public]?.as?(Bool)
    result = api_request("/images/public", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if info_id = args[:image_info]?.as?(String)
    result = api_request("/images/#{path_id(info_id)}", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if del_id = args[:image_delete]?.as?(String)
    status_code, response = api_request_with_sudo("/images/#{path_id(del_id)}", public_key, secret_key, method: "DELETE")
    if status_code == 428
      handle_sudo_challenge(response.to_json, public_key, secret_key, "DELETE", "/images/#{path_id(del_id)}", nil)
    elsif status_code >= 200 && status_code < 300
      puts "#{GREEN}Image deleted: #{del_id}#{RESET}"
    else
      STDERR.puts "#{RED}Error: HTTP #{status_code}#{RESET}"
      STDERR.puts response.to_json
      exit 1
    end
    return
  end

  if lock_id = args[:image_lock]?.as?(String)
    payload = JSON.parse("{}")
    api_request("/images/#{path_id(lock_id)}/lock", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Image locked: #{lock_id}#{RESET}"
    return
  end

  if unlock_id = args[:image_unlock]?.as?(String)
    payload = JSON.parse("{}")
    body = "{}"
    status_code, response = api_request_with_sudo("/images/#{path_id(unlock_id)}/unlock", public_key, secret_key, method: "POST", data: payload)
    if status_code == 428
      handle_sudo_challenge(response.to_json, public_key, secret_key, "POST", "/images/#{path_id(unlock_id)}/unlock", body)
    elsif status_code >= 200 && status_code < 300
      puts "#{GREEN}Image unlocked: #{unlock_id}#{RESET}"
    else
      STDERR.puts "#{RED}Error: HTTP #{status_code}#{RESET}"
      STDERR.puts response.to_json
      exit 1
    end
    return
  end

  if publish_id = args[:image_publish]?.as?(String)
    source_type = args[:image_source_type]?.as?(String)
    if source_type.nil? || source_type.empty?
      STDERR.puts "#{RED}Error: --publish requires --source-type (service or snapshot)#{RESET}"
      exit 1
    end
    payload = JSON.parse({source_type: source_type, source_id: publish_id}.to_json)
    if name = args[:image_name]?.as?(String)
      payload.as_h["name"] = JSON::Any.new(name)
    end
    if description = args[:image_description]?.as?(String)
      payload.as_h["description"] = JSON::Any.new(description)
    end
    result = api_request("/images", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Image published#{RESET}"
    puts result.to_pretty_json
    return
  end

  if visibility_id = args[:image_visibility_id]?.as?(String)
    visibility = args[:image_visibility]?.as?(String)
    if visibility.nil? || visibility.empty?
      STDERR.puts "#{RED}Error: --visibility requires visibility mode (private, unlisted, public)#{RESET}"
      exit 1
    end
    payload = JSON.parse({visibility: visibility}.to_json)
    api_request("/images/#{path_id(visibility_id)}/visibility", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Image visibility set to: #{visibility}#{RESET}"
    return
  end

  if spawn_id = args[:image_spawn]?.as?(String)
    payload = JSON.parse("{}")
    if name = args[:image_name]?.as?(String)
      payload.as_h["name"] = JSON::Any.new(name)
    end
    if ports_str = args[:image_ports]?.as?(String)
      ports = parse_ports(ports_str)
      payload.as_h["ports"] = JSON.parse(ports.to_json)
    end
    result = api_request("/images/#{path_id(spawn_id)}/spawn", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Service spawned from image#{RESET}"
    puts result.to_pretty_json
    return
  end

  if clone_id = args[:image_clone]?.as?(String)
    payload = JSON.parse("{}")
    if name = args[:image_name]?.as?(String)
      payload.as_h["name"] = JSON::Any.new(name)
    end
    result = api_request("/images/#{path_id(clone_id)}/clone", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Image cloned#{RESET}"
    puts result.to_pretty_json
    return
  end

  if grant_id = args[:image_grant]?.as?(String)
    trusted_key = args[:image_trusted_key]?.as?(String)
    if trusted_key.nil? || trusted_key.empty?
      STDERR.puts "#{RED}Error: --grant requires --trusted-key#{RESET}"
      exit 1
    end
    payload = JSON.parse({api_key: trusted_key}.to_json)
    api_request("/images/#{path_id(grant_id)}/grant", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Access granted to #{trusted_key}#{RESET}"
    return
  end

  if revoke_id = args[:image_revoke]?.as?(String)
    trusted_key = args[:image_trusted_key]?.as?(String)
    if trusted_key.nil? || trusted_key.empty?
      STDERR.puts "#{RED}Error: --revoke requires --trusted-key#{RESET}"
      exit 1
    end
    payload = JSON.parse({api_key: trusted_key}.to_json)
    api_request("/images/#{path_id(revoke_id)}/revoke", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Access revoked from #{trusted_key}#{RESET}"
    return
  end

  if trusted_id = args[:image_trusted]?.as?(String)
    result = api_request("/images/#{path_id(trusted_id)}/trusted", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if transfer_id = args[:image_transfer]?.as?(String)
    to_key = args[:image_to_key]?.as?(String)
    if to_key.nil? || to_key.empty?
      STDERR.puts "#{RED}Error: --transfer requires --to-key#{RESET}"
      exit 1
    end
    payload = JSON.parse({to_api_key: to_key}.to_json)
    status_code, response = api_request_with_sudo("/images/#{path_id(transfer_id)}/transfer", public_key, secret_key, method: "POST", data: payload)
    if status_code == 428
      handle_sudo_challenge(response.to_json, public_key, secret_key, "POST", "/images/#{path_id(transfer_id)}/transfer", payload.to_json)
    elsif status_code >= 200 && status_code < 300
      puts "#{GREEN}Image transferred to #{to_key}#{RESET}"
    else
      STDERR.puts "#{RED}Error: HTTP #{status_code}#{RESET}"
      STDERR.puts response.to_json
      exit 1
    end
    return
  end

  # Default: list images
  result = api_request("/images", public_key, secret_key)
  puts result.to_pretty_json
end

def cmd_snapshot(args)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  if args[:list]?.as?(Bool)
    result = api_request("/snapshots", public_key, secret_key)
    snapshots = result["snapshots"]?.try(&.as_a?) || [] of JSON::Any
    if snapshots.empty?
      puts "No snapshots"
    else
      printf "%-20s %-20s %-10s %-10s %-10s %s\n", "ID", "Name", "Type", "Hot", "Locked", "Created"
      snapshots.each do |s|
        printf "%-20s %-20s %-10s %-10s %-10s %s\n",
          s["id"]?.try(&.as_s?) || "N/A",
          s["name"]?.try(&.as_s?) || "N/A",
          s["type"]?.try(&.as_s?) || "N/A",
          s["hot"]?.try(&.as_bool?) ? "yes" : "no",
          s["locked"]?.try(&.as_bool?) ? "yes" : "no",
          s["created_at"]?.try(&.as_s?) || "N/A"
      end
    end
    return
  end

  if info_id = args[:snapshot_info]?.as?(String)
    result = api_request("/snapshots/#{path_id(info_id)}", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if session_id = args[:snapshot_session]?.as?(String)
    payload = JSON.parse("{}")
    if name = args[:snapshot_name]?.as?(String)
      payload.as_h["name"] = JSON::Any.new(name)
    end
    if args[:snapshot_hot]?.as?(Bool)
      payload.as_h["hot"] = JSON::Any.new(true)
    end
    result = api_request("/sessions/#{path_id(session_id)}/snapshot", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Snapshot created#{RESET}"
    puts result.to_pretty_json
    return
  end

  if service_id = args[:snapshot_service]?.as?(String)
    payload = JSON.parse("{}")
    if name = args[:snapshot_name]?.as?(String)
      payload.as_h["name"] = JSON::Any.new(name)
    end
    if args[:snapshot_hot]?.as?(Bool)
      payload.as_h["hot"] = JSON::Any.new(true)
    end
    result = api_request("/services/#{path_id(service_id)}/snapshot", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Snapshot created#{RESET}"
    puts result.to_pretty_json
    return
  end

  if restore_id = args[:snapshot_restore]?.as?(String)
    payload = JSON.parse("{}")
    result = api_request("/snapshots/#{path_id(restore_id)}/restore", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Snapshot restored#{RESET}"
    puts result.to_pretty_json
    return
  end

  if del_id = args[:snapshot_delete]?.as?(String)
    status_code, response = api_request_with_sudo("/snapshots/#{path_id(del_id)}", public_key, secret_key, method: "DELETE")
    if status_code == 428
      handle_sudo_challenge(response.to_json, public_key, secret_key, "DELETE", "/snapshots/#{path_id(del_id)}", nil)
    elsif status_code >= 200 && status_code < 300
      puts "#{GREEN}Snapshot deleted: #{del_id}#{RESET}"
    else
      STDERR.puts "#{RED}Error: HTTP #{status_code}#{RESET}"
      STDERR.puts response.to_json
      exit 1
    end
    return
  end

  if lock_id = args[:snapshot_lock]?.as?(String)
    payload = JSON.parse("{}")
    api_request("/snapshots/#{path_id(lock_id)}/lock", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Snapshot locked: #{lock_id}#{RESET}"
    return
  end

  if unlock_id = args[:snapshot_unlock]?.as?(String)
    payload = JSON.parse("{}")
    body = "{}"
    status_code, response = api_request_with_sudo("/snapshots/#{path_id(unlock_id)}/unlock", public_key, secret_key, method: "POST", data: payload)
    if status_code == 428
      handle_sudo_challenge(response.to_json, public_key, secret_key, "POST", "/snapshots/#{path_id(unlock_id)}/unlock", body)
    elsif status_code >= 200 && status_code < 300
      puts "#{GREEN}Snapshot unlocked: #{unlock_id}#{RESET}"
    else
      STDERR.puts "#{RED}Error: HTTP #{status_code}#{RESET}"
      STDERR.puts response.to_json
      exit 1
    end
    return
  end

  if clone_id = args[:snapshot_clone]?.as?(String)
    clone_type = args[:snapshot_clone_type]?.as?(String) || args[:service_type]?.as?(String) || "session"
    payload = JSON.parse({type: clone_type}.to_json)
    if name = (args[:snapshot_name]?.as?(String) || args[:name]?.as?(String))
      payload.as_h["name"] = JSON::Any.new(name)
    end
    if ports_str = (args[:snapshot_ports]?.as?(String) || args[:ports]?.as?(String))
      ports = parse_ports(ports_str)
      payload.as_h["ports"] = JSON.parse(ports.to_json)
    end
    if shell = (args[:snapshot_shell]?.as?(String) || args[:shell]?.as?(String))
      payload.as_h["shell"] = JSON::Any.new(shell)
    end
    result = api_request("/snapshots/#{path_id(clone_id)}/clone", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Snapshot cloned#{RESET}"
    puts result.to_pretty_json
    return
  end

  # Default: list snapshots
  result = api_request("/snapshots", public_key, secret_key)
  puts result.to_pretty_json
end

def cmd_logs(args)
  opts = PaasLogsOpts.new
  opts.source = args[:logs_source]?.as?(String) || "all"
  if n = args[:logs_lines]?.as?(Int32)
    opts.lines = n.clamp(1, 10000)
  end
  opts.since = args[:logs_since]?.as?(String)
  opts.grep = args[:logs_grep]?.as?(String)
  opts.follow = args[:logs_follow]?.as?(Bool) || false
  opts.cursor_file = args[:logs_cursor_file]?.as?(String)
  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))
  exit paas_logs_run(opts, public_key, secret_key || "")
end

# ---- un paas logs: portal GET /logs/{source}[/stream] (partner log access) ----

class PaasLogsOpts
  property source = "all"
  property lines = 100
  property since : String? = nil
  property grep : String? = nil
  property level : String? = nil
  property follow = false
  property json = false
  property public_key : String? = nil
  property secret_key : String? = nil
  property account : Int32? = nil
  property cursor_file : String? = nil
  property help = false
end

def paas_logs_parse(argv : Array(String)) : PaasLogsOpts
  o = PaasLogsOpts.new
  i = 0
  nxt = ->{ i + 1 < argv.size ? (i += 1; argv[i]) : nil }
  while i < argv.size
    case argv[i]
    when "-p"             then (v = nxt.call) && (o.public_key = v)
    when "-k"             then (v = nxt.call) && (o.secret_key = v)
    when "--account"
      v = nxt.call
      unless v
        STDERR.puts "#{RED}Error: --account requires a non-negative integer#{RESET}"
        exit 1
      end
      parsed = v.matches?(/\A[0-9]+\z/) ? v.to_i32? : nil
      if parsed
        o.account = parsed
      else
        STDERR.puts "#{RED}Error: --account must be a non-negative integer#{RESET}"
        exit 1
      end
    when "--source"       then (v = nxt.call) && (o.source = v)
    when "--all"          then o.source = "all"
    when "--api"          then o.source = "api"
    when "--portal"       then o.source = "portal"
    when "--pool"         then (v = nxt.call) && (o.source = "pool/#{v}")
    when "--lines", "-n"  then (v = nxt.call) && (o.lines = (v.to_i? || 1).clamp(1, 10000))
    when "--since"        then (v = nxt.call) && (o.since = v)
    when "--grep"         then (v = nxt.call) && (o.grep = v)
    when "--level", "-l"  then (v = nxt.call) && (o.level = v)
    when "--follow", "-f" then o.follow = true
    when "--json"         then o.json = true
    when "--cursor-file"  then (v = nxt.call) && (o.cursor_file = v)
    when "-h", "--help"   then o.help = true
    else
      if argv[i].starts_with?("--account=")
        v = argv[i]["--account=".size..]
        parsed = v.matches?(/\A[0-9]+\z/) ? v.to_i32? : nil
        if parsed
          o.account = parsed
        else
          STDERR.puts "#{RED}Error: --account must be a non-negative integer#{RESET}"
          exit 1
        end
      elsif argv[i].starts_with?("--cursor-file=")
        o.cursor_file = argv[i]["--cursor-file=".size..]
      end
    end
    i += 1
  end
  o
end

def paas_logs_help
  STDERR.puts <<-HELP
  Usage: un paas logs [options]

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

  Requires a partner API key with log access enabled.
  HELP
end

def paas_logs_query(lines : Int32?, since : String?, grep : String?, level : String?) : String
  parts = [] of String
  parts << "lines=#{lines}" if lines
  {"since" => since, "grep" => grep, "level" => level}.each do |k, v|
    parts << "#{k}=#{URI.encode_www_form(v, space_to_plus: false)}" if v && !v.empty?
  end
  parts.empty? ? "" : "?" + parts.join("&")
end

def paas_logs_headers(path : String, public_key : String, secret_key : String) : HTTP::Headers
  timestamp = Time.utc.to_unix.to_s
  HTTP::Headers{
    "Authorization" => "Bearer #{public_key}",
    "X-Timestamp"   => timestamp,
    "X-Signature"   => OpenSSL::HMAC.hexdigest(:sha256, secret_key, "#{timestamp}:GET:#{path}:"),
  }
end

# A non-empty --cursor-file wins and never consults HOME; an empty value
# falls back to the default ~/.unsandbox/paas_log_cursor.
def paas_log_cursor_path(cursor_file : String? = nil) : String?
  return cursor_file if cursor_file && !cursor_file.empty?
  home = ENV["HOME"]?
  home && !home.empty? ? File.join(home, ".unsandbox", "paas_log_cursor") : nil
end

def paas_log_cursor_read(cursor_file : String? = nil) : String?
  path = paas_log_cursor_path(cursor_file)
  return nil unless path
  content = read_private_nofollow(path)
  return nil unless content
  ts = content.strip.to_i64?
  return nil unless ts && ts > 0
  "#{Math.max(Time.utc.to_unix - ts, 5)}s"
rescue
  nil
end

def paas_log_cursor_write(cursor_file : String? = nil)
  path = paas_log_cursor_path(cursor_file)
  return unless path
  if cursor_file.nil? || cursor_file.empty?
    # Default path only: create/chmod ~/.unsandbox as 0700. A custom
    # --cursor-file never creates or chmods its parent directory.
    dir = File.dirname(path)
    Dir.mkdir_p(dir, 0o700)
    File.chmod(dir, 0o700)
  end
  write_private_atomic(path, "#{Time.utc.to_unix}\n")
rescue
end

def paas_logs_tagged(source : String, line : String)
  STDOUT.puts "\e[36m#{source.ljust(12)}\e[0m #{line}"
  STDOUT.flush
end

def paas_logs_run(o : PaasLogsOpts, public_key : String, secret_key : String) : Int32
  return paas_logs_stream(o, public_key, secret_key) if o.follow
  path = "/logs/#{o.source}"
  since = o.since || paas_log_cursor_read(o.cursor_file) || "5m"
  begin
    response = http_request("GET", URI.parse(PORTAL_BASE + path + paas_logs_query(o.lines, since, o.grep, o.level)), paas_logs_headers(path, public_key, secret_key))
  rescue ex
    STDERR.puts "Error: Network error fetching logs: #{ex.message}"
    return 1
  end
  if response.status_code != 200
    err = (JSON.parse(response.body)["error"]?.try(&.as_s?) rescue nil)
    STDERR.puts "Error: HTTP #{response.status_code}#{err ? " \u2014 #{err}" : ""}"
    return 1
  end
  paas_log_cursor_write(o.cursor_file)
  if o.json
    puts response.body
    return 0
  end
  lines = (JSON.parse(response.body)["lines"]?.try(&.as_a?) rescue nil)
  unless lines
    STDERR.puts "Error: Invalid response format"
    return 1
  end
  lines.each do |entry|
    if str = entry.as_s?
      puts str
    elsif (h = entry.as_h?) && (line = h["line"]?.try(&.as_s?))
      if src = h["source"]?.try(&.as_s?)
        paas_logs_tagged(src, line)
      else
        puts line
      end
    end
  end
  0
end

def paas_logs_stream(o : PaasLogsOpts, public_key : String, secret_key : String) : Int32
  path = "/logs/#{o.source}/stream"
  STDERR.puts "Streaming #{o.source} logs... (Ctrl+C to stop)"
  delay = 2
  last_recv : Time? = nil
  reconnect = false
  loop do
    since = nil
    if reconnect && (lr = last_recv)
      since = "#{Math.max((Time.utc - lr).total_seconds.to_i + 5, 10)}s"
    end
    uri = URI.parse(PORTAL_BASE + path + paas_logs_query(nil, since, o.grep, o.level))
    headers = paas_logs_headers(path, public_key, secret_key) # fresh signature per connection
    headers["Accept"] = "text/event-stream"
    status = 0
    started = Time.utc
    begin
      client = HTTP::Client.new(uri)
      client.connect_timeout = 30.seconds
      client.read_timeout = 120.seconds
      client.get(uri.request_target, headers: headers) do |response|
        status = response.status_code
        if status == 200
          response.body_io.each_line do |line|
            next unless line.starts_with?("data: ")
            payload = line[6..]
            next if payload == ":keepalive"
            last_recv = Time.utc
            parsed = (JSON.parse(payload) rescue nil)
            if parsed && (h = parsed.as_h?)
              if msg = h["line"]?.try(&.as_s?)
                if src = h["source"]?.try(&.as_s?)
                  paas_logs_tagged(src, msg)
                else
                  puts msg
                  STDOUT.flush
                end
              end
            else
              puts payload
              STDOUT.flush
            end
          end
        end
      end
    rescue ex
      status = 0 if status == 200 || status == 0
    end
    delay = 2 if (Time.utc - started).total_seconds > 30
    if status == 401 || status == 403
      STDERR.puts "Error: HTTP #{status} (auth failed)"
      return 1
    end
    if status == 200 || status == 0 || status >= 500
      sleep delay.seconds
      delay = Math.min(delay * 2, 30)
      reconnect = true
      next
    end
    STDERR.puts "Error: HTTP #{status}"
    return 1
  end
  0
end

def paas_main(argv : Array(String))
  rest = argv[0] == "paas" ? argv[1..] : argv
  unless rest.first? == "logs"
    STDERR.puts "Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs"
    exit 1
  end
  o = paas_logs_parse(rest[1..])
  if o.help
    paas_logs_help
    exit 0
  end
  public_key, secret_key = get_api_keys(o.secret_key, args_public_key: o.public_key, account: o.account)
  exit paas_logs_run(o, public_key, secret_key || "")
end

def cmd_health(args)
  begin
    url = URI.parse(API_BASE + "/health")
    response = http_request("GET", url)
    if response.status_code == 200
      puts "#{GREEN}API is healthy#{RESET}"
      result = JSON.parse(response.body)
      puts result.to_pretty_json
    else
      puts "#{RED}API is unhealthy: HTTP #{response.status_code}#{RESET}"
      exit 1
    end
  rescue ex
    puts "#{RED}API is unreachable: #{ex.message}#{RESET}"
    exit 1
  end
end

def cmd_version(args)
  puts "un.cr version 4.4.0"
  puts "API: #{API_BASE}"
  puts "Portal: #{PORTAL_BASE}"
end

def cmd_service(args)
  # Validate --fork / --no-start / --cron* / --max-unattended before credential resolution or network calls
  no_start = args[:no_start]?.as?(Bool) || false
  fork_id = args[:fork]?.as?(String)
  cron_id = args[:cron]?.as?(String)
  cron_set_id = args[:cron_set]?.as?(String)
  cron_schedule = args[:cron_schedule]?.as?(String) || ""
  cron_command = args[:cron_command]?.as?(String) || ""
  cron_sync_id = args[:cron_sync]?.as?(String)
  cron_clear_id = args[:cron_clear]?.as?(String)
  max_unattended = args[:max_unattended]?.as?(Int32)
  fork_cron_count = args[:fork_cron_count]?.as?(Int32) || 0

  if fork_cron_count > 1
    STDERR.puts "#{RED}Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear#{RESET}"
    exit 1
  end
  if !max_unattended.nil? && cron_set_id.nil? && cron_sync_id.nil?
    STDERR.puts "#{RED}Error: --max-unattended applies to --cron-set or --cron-sync#{RESET}"
    exit 1
  end
  if no_start && fork_id.nil?
    STDERR.puts "#{RED}Error: --no-start applies to --fork#{RESET}"
    exit 1
  end
  fork_payload : JSON::Any? = nil
  fork_sid : String? = nil
  if fid = fork_id
    fork_sid = path_id(fid, "service ID")
    fork_payload = build_service_fork_payload(
      name: args[:name]?.as?(String),
      ports: args[:ports]?.as?(String),
      vcpu: args[:vcpu]?.as?(Int32),
      network: args[:network]?.as?(String),
      start: no_start ? false : nil
    )
  end
  cron_sid : String? = nil
  cron_payload : JSON::Any? = nil
  if cid = cron_id
    cron_sid = path_id(cid, "service ID")
  elsif csid = cron_set_id
    cron_sid = path_id(csid, "service ID")
    cron_payload = build_cron_set_payload(cron_schedule, cron_command, max_unattended: max_unattended)
  elsif csyid = cron_sync_id
    cron_sid = path_id(csyid, "service ID")
    cron_payload = build_cron_sync_payload(max_unattended: max_unattended)
  elsif cclid = cron_clear_id
    cron_sid = path_id(cclid, "service ID")
  end

  # Handle env subcommand
  if env_action = args[:env_action]?.as?(String)
    if !env_action.empty?
      cmd_service_env(args)
      return
    end
  end

  public_key, secret_key = get_api_keys(args[:api_key]?.as?(String), args_public_key: args[:public_key]?.as?(String), account: args[:account]?.as?(Int32))

  if (fid = fork_id) && (sid = fork_sid) && (payload = fork_payload)
    result = api_request("/services/#{sid}/fork", public_key, secret_key, method: "POST", data: payload)
    if args[:json]?.as?(Bool)
      puts result.to_json
      return
    end
    svc = result["service"]?.try(&.as_h?) ? result["service"] : result
    puts "#{GREEN}Service forked#{RESET}"
    if id_val = svc["id"]?.try(&.as_s?) || svc["service_id"]?.try(&.as_s?)
      puts "Service ID: #{id_val}" unless id_val.empty?
    end
    if name_val = svc["name"]?.try(&.as_s?)
      puts "Name: #{name_val}" unless name_val.empty?
    end
    from_val = svc["forked_from"]?.try(&.as_s?) || result["forked_from"]?.try(&.as_s?) || fid
    puts "Forked from: #{from_val}"
    if state_val = svc["state"]?.try(&.as_s?) || svc["status"]?.try(&.as_s?)
      puts "State: #{state_val}" unless state_val.empty?
    end
    if url_val = svc["url"]?.try(&.as_s?)
      puts "URL: #{url_val}" unless url_val.empty?
    end
    if ms_val = svc["fork_ms"]? || result["fork_ms"]?
      puts "Fork time: #{ms_val} ms" unless ms_val.raw.nil?
    end
    return
  end

  if (cid = cron_id) && (sid = cron_sid)
    result = api_request("/services/#{sid}/cron", public_key, secret_key, method: "GET")
    if args[:json]?.as?(Bool)
      puts result.to_json
    else
      print_cron_state(result, cid)
    end
    return
  end

  if (csid = cron_set_id) && (sid = cron_sid) && (payload = cron_payload)
    result = api_request("/services/#{sid}/cron", public_key, secret_key, method: "PUT", data: payload)
    if args[:json]?.as?(Bool)
      puts result.to_json
    else
      puts "#{GREEN}Cron updated#{RESET}"
      print_cron_state(result, csid)
    end
    return
  end

  if (csyid = cron_sync_id) && (sid = cron_sid) && (payload = cron_payload)
    result = api_request("/services/#{sid}/cron", public_key, secret_key, method: "PUT", data: payload)
    if args[:json]?.as?(Bool)
      puts result.to_json
    else
      puts "#{GREEN}Cron updated#{RESET}"
      print_cron_state(result, csyid)
    end
    return
  end

  if (cclid = cron_clear_id) && (sid = cron_sid)
    result = api_request("/services/#{sid}/cron", public_key, secret_key, method: "DELETE")
    if args[:json]?.as?(Bool)
      puts result.to_json
    else
      puts "#{GREEN}Cron cleared for #{cclid}#{RESET}"
    end
    return
  end

  if args[:list]?.as?(Bool)
    result = api_request("/services", public_key, secret_key)
    services = result["services"]?.try(&.as_a?) || [] of JSON::Any
    if services.empty?
      puts "No services"
    else
      printf "%-20s %-15s %-10s %-15s %s\n", "ID", "Name", "Status", "Ports", "Domains"
      services.each do |s|
        ports = s["ports"]?.try(&.as_a?).try(&.map(&.as_i).join(',')) || ""
        domains = (s["custom_domains"]? || s["domains"]?).try(&.as_a?).try(&.map(&.as_s).join(',')) || ""
        printf "%-20s %-15s %-10s %-15s %s\n",
          s["id"]?.try(&.as_s?) || "N/A",
          s["name"]?.try(&.as_s?) || "N/A",
          s["status"]?.try(&.as_s?) || "N/A",
          ports, domains
      end
    end
    return
  end

  if info_id = args[:info]?.as?(String)
    result = api_request("/services/#{path_id(info_id)}", public_key, secret_key)
    puts result.to_pretty_json
    return
  end

  if logs_id = args[:logs]?.as?(String)
    result = api_request("/services/#{path_id(logs_id)}/logs?all=true", public_key, secret_key)
    puts result["log"]?.try(&.as_s?) || result["logs"]?.try(&.as_s?) || ""
    return
  end

  if tail_id = args[:tail]?.as?(String)
    result = api_request("/services/#{path_id(tail_id)}/logs", public_key, secret_key)
    puts result["log"]?.try(&.as_s?) || result["logs"]?.try(&.as_s?) || ""
    return
  end

  if sleep_id = args[:sleep]?.as?(String)
    api_request("/services/#{path_id(sleep_id)}/freeze", public_key, secret_key, method: "POST")
    puts "#{GREEN}Service frozen: #{sleep_id}#{RESET}"
    return
  end

  if wake_id = args[:wake]?.as?(String)
    api_request("/services/#{path_id(wake_id)}/unfreeze", public_key, secret_key, method: "POST")
    puts "#{GREEN}Service unfreezing: #{wake_id}#{RESET}"
    return
  end

  if unfreeze_on_demand_id = args[:unfreeze_on_demand]?.as?(String)
    raw_enabled = args[:unfreeze_on_demand_enabled]?.as?(Bool)
    enabled = raw_enabled.nil? ? true : raw_enabled
    payload = JSON.parse({unfreeze_on_demand: enabled}.to_json)
    api_request("/services/#{path_id(unfreeze_on_demand_id)}", public_key, secret_key, method: "PATCH", data: payload)
    status = enabled ? "enabled" : "disabled"
    puts "#{GREEN}Unfreeze-on-demand #{status} for service: #{unfreeze_on_demand_id}#{RESET}"
    return
  end

  if show_freeze_page_id = args[:show_freeze_page]?.as?(String)
    raw_enabled = args[:show_freeze_page_enabled]?.as?(Bool)
    enabled = raw_enabled.nil? ? true : raw_enabled
    payload = JSON.parse({show_freeze_page: enabled}.to_json)
    api_request("/services/#{path_id(show_freeze_page_id)}", public_key, secret_key, method: "PATCH", data: payload)
    status = enabled ? "enabled" : "disabled"
    puts "#{GREEN}Show-freeze-page #{status} for service: #{show_freeze_page_id}#{RESET}"
    return
  end

  if destroy_id = args[:destroy]?.as?(String)
    status_code, response = api_request_with_sudo("/services/#{path_id(destroy_id)}", public_key, secret_key, method: "DELETE")
    if status_code == 428
      handle_sudo_challenge(response.to_json, public_key, secret_key, "DELETE", "/services/#{path_id(destroy_id)}", nil)
    elsif status_code >= 200 && status_code < 300
      puts "#{GREEN}Service destroyed: #{destroy_id}#{RESET}"
    else
      STDERR.puts "#{RED}Error: HTTP #{status_code}#{RESET}"
      STDERR.puts response.to_json
      exit 1
    end
    return
  end

  if execute_id = args[:execute]?.as?(String)
    command = args[:command]?.as?(String) || ""
    payload = JSON.parse({command: command}.to_json)
    result = api_request("/services/#{path_id(execute_id)}/execute", public_key, secret_key, method: "POST", data: payload)
    result = await_service_exec_job(result, public_key, secret_key)
    if stdout = result["stdout"]?.try(&.as_s?)
      print BLUE, stdout, RESET
    end
    if stderr = result["stderr"]?.try(&.as_s?)
      STDERR.print RED, stderr, RESET
    end
    rc = result["exit_code"]?.try(&.as_i?) || 0
    status = result["status"]?.try(&.as_s?)
    if rc == 0 && status && ["failed", "timeout", "cancelled"].includes?(status)
      rc = 1
    end
    exit(rc > 0 && rc < 256 ? rc : 1) if rc != 0
    return
  end

  if dump_id = args[:dump_bootstrap]?.as?(String)
    STDERR.puts "Fetching bootstrap script from #{dump_id}..."
    payload = JSON.parse({command: "cat /tmp/bootstrap.sh"}.to_json)
    result = api_request("/services/#{path_id(dump_id)}/execute", public_key, secret_key, method: "POST", data: payload)
    result = await_service_exec_job(result, public_key, secret_key)

    if bootstrap = result["stdout"]?.try(&.as_s?)
      if file_path = args[:dump_file]?.as?(String)
        # Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
        unless write_private_atomic(file_path, bootstrap, 0o700)
          STDERR.puts "#{RED}Error: Could not write to #{file_path} (symlink or unwritable)#{RESET}"
          exit 1
        end
        puts "Bootstrap saved to #{file_path}"
      else
        print bootstrap
      end
    else
      STDERR.puts "#{RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)#{RESET}"
      exit 1
    end
    return
  end

  if resize_id = args[:resize]?.as?(String)
    vcpu = args[:vcpu]?.as?(Int32)
    if vcpu.nil? || vcpu < 1 || vcpu > 8
      STDERR.puts "#{RED}Error: --resize requires -v N (1-8)#{RESET}"
      exit 1
    end
    payload = JSON.parse({vcpu: vcpu}.to_json)
    api_request("/services/#{path_id(resize_id)}", public_key, secret_key, method: "PATCH", data: payload)
    ram = vcpu * 2
    puts "#{GREEN}Service resized to #{vcpu} vCPU, #{ram} GB RAM#{RESET}"
    return
  end

  if lock_id = args[:service_lock]?.as?(String)
    payload = JSON.parse("{}")
    api_request("/services/#{path_id(lock_id)}/lock", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Service locked: #{lock_id}#{RESET}"
    return
  end

  if unlock_id = args[:service_unlock]?.as?(String)
    payload = JSON.parse("{}")
    body = "{}"
    status_code, response = api_request_with_sudo("/services/#{path_id(unlock_id)}/unlock", public_key, secret_key, method: "POST", data: payload)
    if status_code == 428
      handle_sudo_challenge(response.to_json, public_key, secret_key, "POST", "/services/#{path_id(unlock_id)}/unlock", body)
    elsif status_code >= 200 && status_code < 300
      puts "#{GREEN}Service unlocked: #{unlock_id}#{RESET}"
    else
      STDERR.puts "#{RED}Error: HTTP #{status_code}#{RESET}"
      STDERR.puts response.to_json
      exit 1
    end
    return
  end

  if add_domain_id = args[:add_domain]?.as?(String)
    domains_str = args[:domains]?.as?(String)
    if domains_str.nil?
      STDERR.puts "#{RED}Error: --domains required with --add-domain#{RESET}"
      exit 1
    end
    result = update_service_domains(add_domain_id, "add", domains_str, public_key, secret_key)
    puts "#{GREEN}Custom domains updated#{RESET}"
    puts result.to_pretty_json
    return
  end

  if remove_domain_id = args[:remove_domain]?.as?(String)
    domains_str = args[:domains]?.as?(String)
    if domains_str.nil?
      STDERR.puts "#{RED}Error: --domains required with --remove-domain#{RESET}"
      exit 1
    end
    result = update_service_domains(remove_domain_id, "remove", domains_str, public_key, secret_key)
    puts "#{GREEN}Custom domains updated#{RESET}"
    puts result.to_pretty_json
    return
  end

  if set_domains_id = args[:set_domains]?.as?(String)
    domains_str = args[:domains]?.as?(String)
    if domains_str.nil?
      STDERR.puts "#{RED}Error: --domains required with --set-domains#{RESET}"
      exit 1
    end
    result = update_service_domains(set_domains_id, "custom_domains", domains_str, public_key, secret_key)
    puts "#{GREEN}Custom domains updated#{RESET}"
    puts result.to_pretty_json
    return
  end

  if redeploy_id = args[:redeploy]?.as?(String)
    payload = JSON.parse("{}")
    if bootstrap = args[:bootstrap]?.as?(String)
      payload.as_h["bootstrap"] = JSON::Any.new(bootstrap)
    end
    if bootstrap_file = args[:bootstrap_file]?.as?(String)
      if File.exists?(bootstrap_file)
        payload.as_h["bootstrap_content"] = JSON::Any.new(File.read(bootstrap_file))
      else
        STDERR.puts "#{RED}Error: Bootstrap file not found: #{bootstrap_file}#{RESET}"
        exit 1
      end
    end
    input_files = build_input_files(args)
    unless input_files.empty?
      payload.as_h["input_files"] = JSON.parse(input_files.to_json)
    end
    result = api_request("/services/#{path_id(redeploy_id)}/redeploy", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Service redeployed: #{redeploy_id}#{RESET}"
    puts result.to_pretty_json
    return
  end

  if snapshot_id = args[:snapshot]?.as?(String)
    payload = JSON.parse("{}")
    if name = args[:snapshot_name]?.as?(String)
      payload.as_h["name"] = JSON::Any.new(name)
    end
    if args[:snapshot_hot]?.as?(Bool)
      payload.as_h["hot"] = JSON::Any.new(true)
    end
    result = api_request("/services/#{path_id(snapshot_id)}/snapshot", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Snapshot created#{RESET}"
    puts result.to_pretty_json
    return
  end

  # Create new service
  if name = args[:name]?.as?(String)
    payload = JSON.parse({name: name}.to_json)

    # Add ports
    if ports_str = args[:ports]?.as?(String)
      ports = parse_ports(ports_str)
      payload.as_h["ports"] = JSON.parse(ports.to_json)
    end

    # Add domains
    if domains_str = args[:domains]?.as?(String)
      domains = domains_str.split(',')
      payload.as_h["custom_domains"] = JSON.parse(domains.to_json)
    end

    # Add service_type
    if service_type = args[:service_type]?.as?(String)
      payload.as_h["service_type"] = JSON::Any.new(service_type)
    end

    # Add bootstrap
    if bootstrap = args[:bootstrap]?.as?(String)
      payload.as_h["bootstrap"] = JSON::Any.new(bootstrap)
    end

    # Add bootstrap_file
    if bootstrap_file = args[:bootstrap_file]?.as?(String)
      if File.exists?(bootstrap_file)
        payload.as_h["bootstrap_content"] = JSON::Any.new(File.read(bootstrap_file))
      else
        STDERR.puts "#{RED}Error: Bootstrap file not found: #{bootstrap_file}#{RESET}"
        exit 1
      end
    end

    # Add network
    if network = args[:network]?.as?(String)
      payload.as_h["network_mode"] = JSON::Any.new(network)
    end

    # Add target OS (only when --os was given)
    if target_os = args[:target_os]?.as?(String)
      payload.as_h["os"] = JSON::Any.new(target_os)
    end

    # Add vcpu
    if vcpu = args[:vcpu]?.as?(Int32)
      if vcpu < 1 || vcpu > 8
        STDERR.puts "#{RED}Error: --vcpu must be between 1 and 8#{RESET}"
        exit 1
      end
      payload.as_h["vcpu"] = JSON::Any.new(vcpu.to_i64)
    end

    # Add unfreeze_on_demand
    if args[:create_unfreeze_on_demand]?.as?(Bool)
      payload.as_h["unfreeze_on_demand"] = JSON::Any.new(true)
    end

    # Add input files
    input_files = build_input_files(args)
    unless input_files.empty?
      payload.as_h["input_files"] = JSON.parse(input_files.to_json)
    end

    # Create service
    result = api_request("/services", public_key, secret_key, method: "POST", data: payload)
    puts "#{GREEN}Service created: #{first_id(result, "service_id", "id") || "N/A"}#{RESET}"
    puts "Name: #{result["name"]?.try(&.as_s?) || "N/A"}"
    if url = result["url"]?.try(&.as_s?)
      puts "URL: #{url}"
    end

    # Auto-set vault if -e or --env-file provided
    svc_envs = args[:svc_envs]?.as?(Array(String)) || [] of String
    svc_env_file = args[:svc_env_file]?.as?(String)
    if !svc_envs.empty? || (svc_env_file && !svc_env_file.empty?)
      if service_id = first_id(result, "service_id", "id")
        env_content = build_env_content(svc_envs, svc_env_file)
        if api_request_text("/services/#{path_id(service_id)}/env", public_key, secret_key, env_content)
          puts "#{GREEN}Vault configured for service #{service_id}#{RESET}"
        else
          STDERR.puts "#{YELLOW}Warning: Failed to set vault#{RESET}"
        end
      end
    end
    return
  end

  STDERR.puts "#{RED}Error: Use --list, --info, --logs, --tail, --freeze, --unfreeze, --destroy, --resize, --show-freeze-page, --no-show-freeze-page, --auto-unfreeze, --no-auto-unfreeze, or --name to create#{RESET}"
  exit 1
end

# Normalize a --os value: linux or freebsd (case-insensitive), else error and exit
def normalize_target_os(value : String) : String
  os = value.downcase
  unless os == "linux" || os == "freebsd"
    STDERR.puts "#{RED}Error: invalid --os '#{value}' (expected linux or freebsd)#{RESET}"
    exit 1
  end
  os
end

# Remove the global --os OS / --os=OS flag from argv (any position) and validate
# it before any request is made. Returns nil when the flag is absent.
def extract_os_flag(argv : Array(String)) : String?
  target_os = nil
  rest = [] of String
  i = 0
  while i < argv.size
    arg = argv[i]
    if arg == "--os"
      if i + 1 >= argv.size
        STDERR.puts "#{RED}Error: --os requires a value: linux or freebsd#{RESET}"
        exit 1
      end
      target_os = normalize_target_os(argv[i + 1])
      i += 2
    elsif arg.starts_with?("--os=")
      target_os = normalize_target_os(arg[5..])
      i += 1
    else
      rest << arg
      i += 1
    end
  end
  argv.replace(rest)
  target_os
end

def main
  target_os = extract_os_flag(ARGV)
  paas_idx = 0
  pre_account : String? = nil
  while paas_idx < ARGV.size
    tok = ARGV[paas_idx]
    if tok == "--account"
      if paas_idx + 1 >= ARGV.size
        STDERR.puts "#{RED}Error: --account requires a non-negative integer#{RESET}"
        exit 1
      end
      raw = ARGV[paas_idx + 1]
      parsed = raw.matches?(/\A[0-9]+\z/) ? raw.to_i32? : nil
      unless parsed
        STDERR.puts "#{RED}Error: --account must be a non-negative integer#{RESET}"
        exit 1
      end
      pre_account = raw
      paas_idx += 2
    elsif tok.starts_with?("--account=")
      raw = tok["--account=".size..]
      parsed = raw.matches?(/\A[0-9]+\z/) ? raw.to_i32? : nil
      unless parsed
        STDERR.puts "#{RED}Error: --account must be a non-negative integer#{RESET}"
        exit 1
      end
      pre_account = raw
      paas_idx += 1
    else
      break
    end
  end
  if paas_idx < ARGV.size && (ARGV[paas_idx] == "paas" || ARGV[paas_idx] == "logs")
    paas_argv = ARGV[paas_idx..].to_a
    if acct = pre_account
      if paas_argv[0] == "paas"
        if paas_argv.size >= 2 && paas_argv[1] == "logs"
          paas_argv = [paas_argv[0], paas_argv[1], "--account", acct] + paas_argv[2..]
        end
      else
        paas_argv = [paas_argv[0], "--account", acct] + paas_argv[1..]
      end
    end
    paas_main(paas_argv)
  end
  args = {
    :source_file => nil,
    :api_key => nil,
    :public_key => nil,
    :account => nil,
    :network => nil,
    :env => [] of String,
    :files => [] of String,
    :files_path => [] of String,
    :artifacts => false,
    :output_dir => nil,
    :command => nil,
    :list => false,
    :kill => nil,
    :info => nil,
    :logs => nil,
    :tail => nil,
    :sleep => nil,
    :wake => nil,
    :destroy => nil,
    :execute => nil,
    :dump_bootstrap => nil,
    :dump_file => nil,
    :resize => nil,
    :vcpu => nil,
    :unfreeze_on_demand => nil,
    :unfreeze_on_demand_enabled => true,
    :show_freeze_page => nil,
    :show_freeze_page_enabled => true,
    :create_unfreeze_on_demand => false,
    :name => nil,
    :ports => nil,
    :domains => nil,
    :service_type => nil,
    :bootstrap => nil,
    :bootstrap_file => nil,
    :buy_credit => false,
    :svc_envs => [] of String,
    :svc_env_file => nil,
    :env_action => nil,
    :env_target => nil,
    :json => false,
    :shell => nil,
    :tmux => false,
    :screen => false,
    # Session options
    :session_info => nil,
    :session_freeze => nil,
    :session_unfreeze => nil,
    :session_boost => nil,
    :session_unboost => nil,
    :session_execute => nil,
    # Service options
    :service_lock => nil,
    :service_unlock => nil,
    :add_domain => nil,
    :remove_domain => nil,
    :set_domains => nil,
    :redeploy => nil,
    :fork => nil,
    :no_start => false,
    :cron => nil,
    :cron_set => nil,
    :cron_schedule => nil,
    :cron_command => nil,
    :cron_sync => nil,
    :cron_clear => nil,
    :max_unattended => nil,
    :fork_cron_count => 0,
    # Image options
    :image_info => nil,
    :image_delete => nil,
    :image_lock => nil,
    :image_unlock => nil,
    :image_publish => nil,
    :image_source_type => nil,
    :image_visibility_id => nil,
    :image_visibility => nil,
    :image_spawn => nil,
    :image_clone => nil,
    :image_name => nil,
    :image_ports => nil,
    :image_grant => nil,
    :image_revoke => nil,
    :image_trusted => nil,
    :image_trusted_key => nil,
    :image_transfer => nil,
    :image_to_key => nil,
    :image_owned => false,
    :image_shared => false,
    :image_public => false,
    :image_description => nil,
    # Snapshot options
    :snapshot => nil,
    :snapshot_info => nil,
    :snapshot_session => nil,
    :snapshot_service => nil,
    :snapshot_restore => nil,
    :snapshot_delete => nil,
    :snapshot_lock => nil,
    :snapshot_unlock => nil,
    :snapshot_clone => nil,
    :snapshot_clone_type => nil,
    :snapshot_name => nil,
    :snapshot_hot => false,
    :snapshot_ports => nil,
    :snapshot_shell => nil,
    # Logs options
    :logs_source => nil,
    :logs_lines => nil,
    :logs_since => nil,
    :logs_grep => nil,
    :logs_follow => false,
    :logs_cursor_file => nil,
    :target_os => target_os
  } of Symbol => (String | Array(String) | Bool | Int32 | Nil)

  parser = OptionParser.new do |opts|
    opts.banner = "Usage: un.cr [options] <source_file>\n       un.cr languages [--json]\n       un.cr session [options]\n       un.cr service [options]\n       un.cr service env <action> <service_id> [options]\n       un.cr snapshot [options]\n       un.cr image [options]\n       un.cr paas logs [options]\n       un.cr key [options]\n       un.cr health\n       un.cr version\n\nService env commands:\n  env status <id>     Show vault status\n  env set <id>        Set vault (-e KEY=VALUE or --env-file FILE)\n  env export <id>     Export vault contents\n  env delete <id>     Delete vault\n\nImage commands:\n  image --list                List all accessible images\n  image --owned               List only images you own\n  image --shared              List images shared with you\n  image --public              List public images\n  image --publish ID --source-type TYPE [--name NAME] [--description TEXT]\n                              Publish image (description optional)"

    opts.on("-k API_KEY", "--api-key=API_KEY", "Secret/API key") { |k| args[:api_key] = k }
    opts.on("-p PUBLIC_KEY", "--public-key=PUBLIC_KEY", "Public key (use with -k for secret key)") { |k| args[:public_key] = k }
    opts.on("--account=N", "Use row N from accounts.csv (0-based)") { |n|
      v = n.matches?(/\A[0-9]+\z/) ? n.to_i32? : nil
      if v
        args[:account] = v
      else
        STDERR.puts "#{RED}Error: --account must be a non-negative integer#{RESET}"
        exit 1
      end
    }
    opts.on("--rotate", "key: rotate this key's secret (sudo OTP), update accounts.csv") { args[:rotate] = true }
    opts.on("--otp=CODE", "key --rotate: finish a rotation started without a terminal") { |c| args[:otp] = c }
    opts.on("-n NETWORK", "--network=NETWORK", "Network mode") { |n| args[:network] = n }
    opts.on("--os=OS", "Target OS: linux (default) or freebsd (execute, session, service)") { |o| args[:target_os] = normalize_target_os(o) }
    opts.on("-e ENV", "--env=ENV", "Environment variable (KEY=VALUE)") { |e|
      args[:env].as(Array(String)) << e
      args[:svc_envs].as(Array(String)) << e
    }
    opts.on("-f FILE", "--file=FILE", "Input file") { |f|
      if f.empty?
        STDERR.puts "#{RED}Error: --file requires a file path#{RESET}"
        exit 1
      end
      args[:files].as(Array(String)) << f
    }
    opts.on("-F FILE", "--file-path=FILE", "Input file preserving relative path") { |f|
      if f.empty?
        STDERR.puts "#{RED}Error: --file-path requires a file path#{RESET}"
        exit 1
      end
      args[:files_path].as(Array(String)) << f
    }
    opts.on("-a", "--artifacts", "Return artifacts") { args[:artifacts] = true }
    opts.on("-o DIR", "--output-dir=DIR", "Output directory") { |d| args[:output_dir] = d }
    opts.on("--output=DIR", "Output directory (alias of --output-dir)") { |d| args[:output_dir] = d }
    opts.on("-l", "--list", "List items") { args[:list] = true }
    opts.on("--kill=ID", "Kill session") { |id| args[:kill] = id }
    opts.on("--info=ID", "Get service/session info") { |id| args[:info] = id }
    opts.on("--logs=ID", "Get all service logs") { |id| args[:logs] = id }
    opts.on("--tail=ID", "Get last 9000 lines of service logs") { |id| args[:tail] = id }
    opts.on("--freeze=ID", "Freeze service/session") { |id| args[:sleep] = id }
    opts.on("--unfreeze=ID", "Unfreeze service/session") { |id| args[:wake] = id }
    opts.on("--unfreeze-on-demand", "Enable unfreeze-on-demand when creating service") { args[:create_unfreeze_on_demand] = true }
    opts.on("--with-unfreeze-on-demand", "Enable unfreeze-on-demand when creating service (alias)") { args[:create_unfreeze_on_demand] = true }
    opts.on("--set-unfreeze-on-demand=ID", "Set unfreeze-on-demand for service (ID true|false)") { |_id| }
    opts.on("--show-freeze-page=ID", "Show freeze page when service is frozen") { |id|
      if id.empty?
        STDERR.puts "#{RED}Error: --show-freeze-page requires a service ID#{RESET}"
        exit 1
      end
      args[:show_freeze_page] = id
      args[:show_freeze_page_enabled] = true
    }
    opts.on("--no-show-freeze-page=ID", "Hide freeze page when service is frozen") { |id|
      if id.empty?
        STDERR.puts "#{RED}Error: --no-show-freeze-page requires a service ID#{RESET}"
        exit 1
      end
      args[:show_freeze_page] = id
      args[:show_freeze_page_enabled] = false
    }
    opts.on("--auto-unfreeze=ID", "Enable auto-unfreeze on HTTP request") { |id|
      if id.empty?
        STDERR.puts "#{RED}Error: --auto-unfreeze requires a service ID#{RESET}"
        exit 1
      end
      args[:unfreeze_on_demand] = id
      args[:unfreeze_on_demand_enabled] = true
    }
    opts.on("--no-auto-unfreeze=ID", "Disable auto-unfreeze on HTTP request") { |id|
      if id.empty?
        STDERR.puts "#{RED}Error: --no-auto-unfreeze requires a service ID#{RESET}"
        exit 1
      end
      args[:unfreeze_on_demand] = id
      args[:unfreeze_on_demand_enabled] = false
    }
    opts.on("--destroy=ID", "Destroy service") { |id| args[:destroy] = id }
    opts.on("--execute=ID", "Execute command in service/session") { |id| args[:execute] = id }
    opts.on("--command=CMD", "Command to execute (with --execute)") { |cmd| args[:command] = cmd }
    opts.on("--dump-bootstrap=ID", "Dump bootstrap script") { |id| args[:dump_bootstrap] = id }
    opts.on("--dump-file=FILE", "File to save bootstrap (with --dump-bootstrap)") { |file| args[:dump_file] = file }
    opts.on("--resize=ID", "Resize service vCPU") { |id| args[:resize] = id }
    opts.on("-v VCPU", "--vcpu=VCPU", "vCPU count (1-8) for resize/boost") { |v|
      n = v.matches?(/\A[0-9]+\z/) ? v.to_i? : nil
      if n && n >= 1 && n <= 8
        args[:vcpu] = n
      else
        STDERR.puts "#{RED}Error: --vcpu must be an integer between 1 and 8#{RESET}"
        exit 1
      end
    }
    opts.on("--name=NAME", "Service/snapshot name") { |n| args[:name] = n }
    opts.on("--ports=PORTS", "Comma-separated ports") { |p| args[:ports] = p }
    opts.on("--domains=DOMAINS", "Comma-separated domains") { |d| args[:domains] = d }
    opts.on("--type=TYPE", "Service type for SRV records") { |t| args[:service_type] = t }
    opts.on("--bootstrap=CMD", "Bootstrap command or URI") { |b| args[:bootstrap] = b }
    opts.on("--bootstrap-file=FILE", "Upload local file as bootstrap script") { |f| args[:bootstrap_file] = f }
    opts.on("--env-file=FILE", "Load env vars from file (for vault)") { |f| args[:svc_env_file] = f }
    opts.on("--buy-credit", "Open browser to buy credit") { args[:buy_credit] = true }
    opts.on("--json", "Output as JSON array (for languages command)") { args[:json] = true }
    opts.on("-s SHELL", "--shell=SHELL", "Shell for session (bash, python3, etc.)") { |s| args[:shell] = s }
    opts.on("--tmux", "Enable tmux persistence for session") { args[:tmux] = true }
    opts.on("--screen", "Enable screen persistence for session") { args[:screen] = true }
    opts.on("--lock=ID", "Lock service/snapshot/image") { |id| args[:service_lock] = id }
    opts.on("--unlock=ID", "Unlock service/snapshot/image") { |id| args[:service_unlock] = id }
    opts.on("--add-domain=ID", "Add custom domains to service (requires --domains)") { |id| args[:add_domain] = id }
    opts.on("--remove-domain=ID", "Remove custom domains from service (requires --domains)") { |id| args[:remove_domain] = id }
    opts.on("--set-domains=ID", "Replace all custom domains on service (requires --domains)") { |id| args[:set_domains] = id }
    opts.on("--redeploy=ID", "Redeploy service") { |id| args[:redeploy] = id }
    opts.on("--fork=ID", "Fork a running service into a new service") { |id| args[:fork] = id }
    opts.on("--no-start", "Create the fork without starting it (with --fork)") { args[:no_start] = true }
    opts.on("--cron=ID", "Show service cron schedule and entries") { |id| args[:cron] = id }
    opts.on("--cron-set=ID", "Replace service cron entries (ID SCHEDULE COMMAND)") { |id| args[:cron_set] = id }
    opts.on("--cron-sync=ID", "Sync service cron entries from /etc/crontabs/root") { |id| args[:cron_sync] = id }
    opts.on("--cron-clear=ID", "Remove all service cron entries") { |id| args[:cron_clear] = id }
    opts.on("--max-unattended=N", "Max unattended cron runs 1-100 (--cron-set/--cron-sync)") { |n| args[:max_unattended] = n.to_i32? }
    opts.on("--boost=ID", "Boost session vCPU") { |id| args[:session_boost] = id }
    opts.on("--unboost=ID", "Unboost session") { |id| args[:session_unboost] = id }
    # Snapshot options
    opts.on("--snapshot=ID", "Create snapshot from session/service") { |id| args[:snapshot] = id }
    opts.on("--snapshot-name=NAME", "Snapshot name (with --snapshot)") { |n| args[:snapshot_name] = n }
    opts.on("--snapshot-session=ID", "Create snapshot from session") { |id| args[:snapshot_session] = id }
    opts.on("--snapshot-service=ID", "Create snapshot from service") { |id| args[:snapshot_service] = id }
    opts.on("--restore=ID", "Restore snapshot") { |id| args[:snapshot_restore] = id }
    opts.on("--delete=ID", "Delete snapshot") { |id| args[:snapshot_delete] = id }
    opts.on("--clone=ID", "Clone snapshot") { |id| args[:snapshot_clone] = id }
    opts.on("--clone-type=TYPE", "Clone type (session or service)") { |t| args[:snapshot_clone_type] = t }
    opts.on("--hot", "Create hot snapshot") { args[:snapshot_hot] = true }
    # Logs options
    opts.on("--source=SOURCE", "Log source (all, api, portal, pool/cammy, pool/ai)") { |s| args[:logs_source] = s }
    opts.on("--lines=N", "Number of log lines") { |n|
      v = n.to_i?
      if v
        args[:logs_lines] = v.clamp(1, 10000)
      else
        STDERR.puts "#{RED}Error: --lines must be an integer#{RESET}"
        exit 1
      end
    }
    opts.on("--since=TIME", "Time window (1m, 5m, 1h, 1d)") { |t| args[:logs_since] = t }
    opts.on("--grep=PATTERN", "Filter pattern") { |p| args[:logs_grep] = p }
    opts.on("--follow", "Follow log stream") { args[:logs_follow] = true }
    opts.on("--cursor-file=PATH", "PaaS logs cursor file") { |c| args[:logs_cursor_file] = c }
    # Image access options
    opts.on("--grant=ID", "Grant image access") { |id| args[:image_grant] = id }
    opts.on("--revoke=ID", "Revoke image access") { |id| args[:image_revoke] = id }
    opts.on("--trusted=ID", "List trusted keys for image") { |id| args[:image_trusted] = id }
    opts.on("--trusted-key=KEY", "API key to grant/revoke access") { |k| args[:image_trusted_key] = k }
    opts.on("--transfer=ID", "Transfer image ownership") { |id| args[:image_transfer] = id }
    opts.on("--to-key=KEY", "Target API key for transfer") { |k| args[:image_to_key] = k }
    opts.on("--owned", "image: list only images you own") { args[:image_owned] = true }
    opts.on("--shared", "image: list images shared with you") { args[:image_shared] = true }
    opts.on("--public", "image: list public images") { args[:image_public] = true }
    opts.on("--description=TEXT", "image --publish: image description") { |d| args[:image_description] = d }

    opts.unknown_args do |before, after|
      if before.size > 0
        case before[0]
        when "session"
          args[:command] = "session"
          # Parse session subcommand options
          i = 1
          while i < before.size
            case before[i]
            when "--list", "-l"
              args[:list] = true
              i += 1
            when "--info"
              if i + 1 < before.size
                args[:session_info] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--freeze"
              if i + 1 < before.size
                args[:session_freeze] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--unfreeze"
              if i + 1 < before.size
                args[:session_unfreeze] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--boost"
              if i + 1 < before.size
                args[:session_boost] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--unboost"
              if i + 1 < before.size
                args[:session_unboost] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--execute"
              if i + 1 < before.size
                args[:session_execute] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--command"
              if i + 1 < before.size
                args[:command] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--snapshot"
              if i + 1 < before.size
                args[:snapshot] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--snapshot-name"
              if i + 1 < before.size
                args[:snapshot_name] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--hot"
              args[:snapshot_hot] = true
              i += 1
            when "--tmux"
              args[:tmux] = true
              i += 1
            when "--screen"
              args[:screen] = true
              i += 1
            else
              i += 1
            end
          end
        when "service"
          args[:command] = "service"
          # Check for env subcommand
          if before.size > 1 && before[1] == "env"
            if before.size > 2
              args[:env_action] = before[2]
            end
            if before.size > 3 && !before[3].starts_with?("-")
              args[:env_target] = before[3]
            end
            # Parse remaining args for -e
            i = 4
            while i < before.size
              if (before[i] == "-e" || before[i] == "--env") && i + 1 < before.size
                args[:svc_envs].as(Array(String)) << before[i + 1]
                i += 2
              else
                i += 1
              end
            end
          else
            # Parse service subcommand options
            i = 1
            while i < before.size
              case before[i]
              when "--lock"
                if i + 1 < before.size
                  args[:service_lock] = before[i + 1]
                  i += 2
                else
                  i += 1
                end
              when "--unlock"
                if i + 1 < before.size
                  args[:service_unlock] = before[i + 1]
                  i += 2
                else
                  i += 1
                end
              when "--redeploy"
                if i + 1 < before.size
                  args[:redeploy] = before[i + 1]
                  i += 2
                else
                  i += 1
                end
              when "--snapshot"
                if i + 1 < before.size
                  args[:snapshot] = before[i + 1]
                  i += 2
                else
                  i += 1
                end
              when "--snapshot-name"
                if i + 1 < before.size
                  args[:snapshot_name] = before[i + 1]
                  i += 2
                else
                  i += 1
                end
              when "--hot"
                args[:snapshot_hot] = true
                i += 1
              else
                i += 1
              end
            end
          end
        when "key"
          args[:command] = "key"
        when "languages"
          args[:command] = "languages"
        when "snapshot"
          args[:command] = "snapshot"
          # Parse snapshot subcommand options
          i = 1
          while i < before.size
            case before[i]
            when "--list", "-l"
              args[:list] = true
              i += 1
            when "--info"
              if i + 1 < before.size
                args[:snapshot_info] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--session"
              if i + 1 < before.size
                args[:snapshot_session] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--service"
              if i + 1 < before.size
                args[:snapshot_service] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--restore"
              if i + 1 < before.size
                args[:snapshot_restore] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--delete"
              if i + 1 < before.size
                args[:snapshot_delete] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--lock"
              if i + 1 < before.size
                args[:snapshot_lock] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--unlock"
              if i + 1 < before.size
                args[:snapshot_unlock] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--clone"
              if i + 1 < before.size
                args[:snapshot_clone] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--type", "--clone-type"
              if i + 1 < before.size
                args[:snapshot_clone_type] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--name"
              if i + 1 < before.size
                args[:snapshot_name] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--hot"
              args[:snapshot_hot] = true
              i += 1
            when "--ports"
              if i + 1 < before.size
                args[:snapshot_ports] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--shell", "-s"
              if i + 1 < before.size
                args[:snapshot_shell] = before[i + 1]
                i += 2
              else
                i += 1
              end
            else
              i += 1
            end
          end
        when "logs"
          args[:command] = "logs"
          # Parse logs subcommand options
          i = 1
          while i < before.size
            case before[i]
            when "--source"
              if i + 1 < before.size
                args[:logs_source] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--lines"
              if i + 1 < before.size
                v = before[i + 1].to_i?
                if v
                  args[:logs_lines] = v.clamp(1, 10000)
                else
                  STDERR.puts "#{RED}Error: --lines must be an integer#{RESET}"
                  exit 1
                end
                i += 2
              else
                STDERR.puts "#{RED}Error: --lines requires a value#{RESET}"
                exit 1
              end
            when "--since"
              if i + 1 < before.size
                args[:logs_since] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--grep"
              if i + 1 < before.size
                args[:logs_grep] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--follow", "-f"
              args[:logs_follow] = true
              i += 1
            when "--cursor-file"
              if i + 1 < before.size
                args[:logs_cursor_file] = before[i + 1]
                i += 2
              else
                i += 1
              end
            else
              if before[i].starts_with?("--cursor-file=")
                args[:logs_cursor_file] = before[i]["--cursor-file=".size..]
              end
              i += 1
            end
          end
        when "health"
          args[:command] = "health"
        when "version"
          args[:command] = "version"
        when "image"
          args[:command] = "image"
          # Parse image subcommand options
          i = 1
          while i < before.size
            case before[i]
            when "--list", "-l"
              args[:list] = true
              i += 1
            when "--info"
              if i + 1 < before.size
                args[:image_info] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--delete"
              if i + 1 < before.size
                args[:image_delete] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--lock"
              if i + 1 < before.size
                args[:image_lock] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--unlock"
              if i + 1 < before.size
                args[:image_unlock] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--publish"
              if i + 1 < before.size
                args[:image_publish] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--source-type"
              if i + 1 < before.size
                args[:image_source_type] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--visibility"
              if i + 2 < before.size
                args[:image_visibility_id] = before[i + 1]
                args[:image_visibility] = before[i + 2]
                i += 3
              else
                i += 1
              end
            when "--spawn"
              if i + 1 < before.size
                args[:image_spawn] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--clone"
              if i + 1 < before.size
                args[:image_clone] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--name"
              if i + 1 < before.size
                args[:image_name] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--ports"
              if i + 1 < before.size
                args[:image_ports] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--grant"
              if i + 1 < before.size
                args[:image_grant] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--revoke"
              if i + 1 < before.size
                args[:image_revoke] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--trusted"
              if i + 1 < before.size
                args[:image_trusted] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--trusted-key"
              if i + 1 < before.size
                args[:image_trusted_key] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--transfer"
              if i + 1 < before.size
                args[:image_transfer] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--to-key"
              if i + 1 < before.size
                args[:image_to_key] = before[i + 1]
                i += 2
              else
                i += 1
              end
            when "--owned"
              args[:image_owned] = true
              i += 1
            when "--shared"
              args[:image_shared] = true
              i += 1
            when "--public"
              args[:image_public] = true
              i += 1
            when "--description"
              if i + 1 < before.size
                args[:image_description] = before[i + 1]
                i += 2
              else
                i += 1
              end
            else
              i += 1
            end
          end
        else
          if before[0].starts_with?("-")
            STDERR.puts "#{RED}Unknown option: #{before[0]}#{RESET}"
            exit 1
          else
            args[:source_file] = before[0]
          end
        end
      end
    end
  end

  parse_argv = [] of String
  pre_i = 0
  while pre_i < ARGV.size
    tok = ARGV[pre_i]
    if tok == "--"
      while pre_i < ARGV.size
        parse_argv << ARGV[pre_i]
        pre_i += 1
      end
    elsif tok == "--fork"
      if pre_i + 1 >= ARGV.size || ARGV[pre_i + 1].empty? || ARGV[pre_i + 1].starts_with?("-")
        STDERR.puts "#{RED}Error: --fork requires a service ID#{RESET}"
        exit 1
      end
      args[:fork] = ARGV[pre_i + 1]
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 2
    elsif tok.starts_with?("--fork=")
      fork_val = tok["--fork=".size..]
      if fork_val.empty?
        STDERR.puts "#{RED}Error: --fork requires a service ID#{RESET}"
        exit 1
      end
      args[:fork] = fork_val
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 1
    elsif tok == "--no-start"
      args[:no_start] = true
      pre_i += 1
    elsif tok == "--cron"
      if pre_i + 1 >= ARGV.size || ARGV[pre_i + 1].empty? || ARGV[pre_i + 1].starts_with?("-")
        STDERR.puts "#{RED}Error: --cron requires a service ID#{RESET}"
        exit 1
      end
      args[:cron] = ARGV[pre_i + 1]
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 2
    elsif tok.starts_with?("--cron=")
      val = tok["--cron=".size..]
      if val.empty?
        STDERR.puts "#{RED}Error: --cron requires a service ID#{RESET}"
        exit 1
      end
      args[:cron] = val
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 1
    elsif tok == "--cron-set"
      if pre_i + 3 >= ARGV.size || ARGV[pre_i + 1].empty? || ARGV[pre_i + 1].starts_with?("-")
        STDERR.puts "#{RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND#{RESET}"
        exit 1
      end
      args[:cron_set] = ARGV[pre_i + 1]
      args[:cron_schedule] = ARGV[pre_i + 2]
      args[:cron_command] = ARGV[pre_i + 3]
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 4
    elsif tok.starts_with?("--cron-set=")
      val = tok["--cron-set=".size..]
      if val.empty? || pre_i + 2 >= ARGV.size
        STDERR.puts "#{RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND#{RESET}"
        exit 1
      end
      args[:cron_set] = val
      args[:cron_schedule] = ARGV[pre_i + 1]
      args[:cron_command] = ARGV[pre_i + 2]
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 3
    elsif tok == "--cron-sync"
      if pre_i + 1 >= ARGV.size || ARGV[pre_i + 1].empty? || ARGV[pre_i + 1].starts_with?("-")
        STDERR.puts "#{RED}Error: --cron-sync requires a service ID#{RESET}"
        exit 1
      end
      args[:cron_sync] = ARGV[pre_i + 1]
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 2
    elsif tok.starts_with?("--cron-sync=")
      val = tok["--cron-sync=".size..]
      if val.empty?
        STDERR.puts "#{RED}Error: --cron-sync requires a service ID#{RESET}"
        exit 1
      end
      args[:cron_sync] = val
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 1
    elsif tok == "--cron-clear"
      if pre_i + 1 >= ARGV.size || ARGV[pre_i + 1].empty? || ARGV[pre_i + 1].starts_with?("-")
        STDERR.puts "#{RED}Error: --cron-clear requires a service ID#{RESET}"
        exit 1
      end
      args[:cron_clear] = ARGV[pre_i + 1]
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 2
    elsif tok.starts_with?("--cron-clear=")
      val = tok["--cron-clear=".size..]
      if val.empty?
        STDERR.puts "#{RED}Error: --cron-clear requires a service ID#{RESET}"
        exit 1
      end
      args[:cron_clear] = val
      args[:fork_cron_count] = args[:fork_cron_count].as(Int32) + 1
      pre_i += 1
    elsif tok == "--max-unattended" || tok.starts_with?("--max-unattended=")
      raw_mu = if tok == "--max-unattended"
        if pre_i + 1 >= ARGV.size
          STDERR.puts "#{RED}Error: --max-unattended requires an integer between 1 and 100#{RESET}"
          exit 1
        end
        pre_i += 1
        ARGV[pre_i]
      else
        tok["--max-unattended=".size..]
      end
      mu_val = raw_mu.matches?(/\A[0-9]+\z/) ? raw_mu.to_i32? : nil
      if mu_val.nil? || mu_val < 1 || mu_val > 100
        STDERR.puts "#{RED}Error: --max-unattended must be an integer between 1 and 100 (got '#{raw_mu}')#{RESET}"
        exit 1
      end
      args[:max_unattended] = mu_val
      pre_i += 1
    elsif tok == "--set-unfreeze-on-demand"
      if pre_i + 2 >= ARGV.size
        STDERR.puts "#{RED}Error: --set-unfreeze-on-demand requires ID and true|false#{RESET}"
        exit 1
      end
      args[:unfreeze_on_demand] = ARGV[pre_i + 1]
      raw_uod = ARGV[pre_i + 2]
      case raw_uod.downcase
      when "true", "1"
        args[:unfreeze_on_demand_enabled] = true
      when "false", "0"
        args[:unfreeze_on_demand_enabled] = false
      else
        STDERR.puts "#{RED}Error: --set-unfreeze-on-demand requires true|false (or 1|0), got: #{raw_uod}#{RESET}"
        exit 1
      end
      pre_i += 3
    elsif tok.starts_with?("--set-unfreeze-on-demand=")
      uod_id = tok["--set-unfreeze-on-demand=".size..]
      if uod_id.empty? || pre_i + 1 >= ARGV.size
        STDERR.puts "#{RED}Error: --set-unfreeze-on-demand requires ID and true|false#{RESET}"
        exit 1
      end
      args[:unfreeze_on_demand] = uod_id
      raw_uod = ARGV[pre_i + 1]
      case raw_uod.downcase
      when "true", "1"
        args[:unfreeze_on_demand_enabled] = true
      when "false", "0"
        args[:unfreeze_on_demand_enabled] = false
      else
        STDERR.puts "#{RED}Error: --set-unfreeze-on-demand requires true|false (or 1|0), got: #{raw_uod}#{RESET}"
        exit 1
      end
      pre_i += 2
    else
      parse_argv << tok
      pre_i += 1
    end
  end

  begin
    parser.parse(parse_argv)
  rescue ex : OptionParser::MissingOption
    STDERR.puts "#{RED}Error: #{ex.message}#{RESET}"
    exit 1
  end

  if args[:command] == "session"
    cmd_session(args)
  elsif args[:command] == "service"
    cmd_service(args)
  elsif args[:command] == "key"
    if args[:rotate]?.as?(Bool)
      cmd_key_rotate(args)
    else
      cmd_key(args)
    end
  elsif args[:command] == "languages"
    cmd_languages(args)
  elsif args[:command] == "image"
    cmd_image(args)
  elsif args[:command] == "snapshot"
    cmd_snapshot(args)
  elsif args[:command] == "logs"
    cmd_logs(args)
  elsif args[:command] == "health"
    cmd_health(args)
  elsif args[:command] == "version"
    cmd_version(args)
  elsif args[:source_file]
    cmd_execute(args)
  else
    STDERR.puts parser
    exit 1
  end
end

main
