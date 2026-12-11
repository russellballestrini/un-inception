#!/usr/bin/env ruby
# frozen_string_literal: true

# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# unsandbox.com Ruby SDK (Asynchronous)
#
# Library Usage:
#     require_relative 'un_async'
#
#     # Execute code asynchronously with concurrent gem
#     result = UnAsync.execute_code("python", 'print("hello")').value
#
#     # Execute and get future for job_id
#     job_future = UnAsync.execute_async("javascript", 'console.log("hello")')
#     job_id = job_future.value
#
#     # Wait for job completion with exponential backoff
#     result = UnAsync.wait_for_job(job_id).value
#
#     # List all jobs
#     jobs = UnAsync.list_jobs.value
#
#     # Get supported languages (cached for 1 hour)
#     languages = UnAsync.get_languages.value
#
#     # Snapshot operations
#     snapshot_future = UnAsync.session_snapshot(session_id)
#     snapshot_id = snapshot_future.value
#
# CLI Usage:
#     ruby un_async.rb script.py                  # Execute Python script
#     ruby un_async.rb -s bash 'echo hello'       # Inline bash command
#     ruby un_async.rb session --list             # List sessions
#     ruby un_async.rb service --list             # List services
#     ruby un_async.rb snapshot --list            # List snapshots
#     ruby un_async.rb key                        # Check API key
#     ruby un_async.rb key --buy-credit           # Open portal buy credit page
#
# Authentication Priority (4-tier):
#     1. Method arguments (public_key:, secret_key:)
#     2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
#     3. Config file (~/.unsandbox/accounts.csv, line 0 by default)
#     4. Local directory (./accounts.csv, line 0 by default)
#
# Request Authentication (HMAC-SHA256):
#     Authorization: Bearer <public_key>
#     X-Timestamp: <unix_seconds>
#     X-Signature: HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
#
# Languages Cache:
#     - Cached in ~/.unsandbox/languages.json
#     - TTL: 1 hour
#     - Updated on successful API calls
#
# Dependencies:
#     This async implementation uses Ruby's built-in Thread class for concurrency.
#     For production use, consider using the 'concurrent-ruby' gem for better
#     thread pool management and future/promise patterns.

require 'net/http'
require 'uri'
require 'time'
require 'json'
require 'openssl'
require 'fileutils'
require 'securerandom'
require 'thread'
require 'optparse'

# Unsandbox Ruby SDK module (asynchronous)
# Returns Future objects that can be awaited with .value
module UnAsync
  # API base URL
  API_BASE = ENV.fetch('UNSANDBOX_API_URL', 'https://api.unsandbox.com').sub(%r{/+\z}, '')

  # Portal base URL (platform logs live on the portal, not the API host)
  PORTAL_BASE = (ENV['UNSANDBOX_PORTAL_URL'].to_s.empty? ? 'https://unsandbox.com' : ENV['UNSANDBOX_PORTAL_URL']).sub(%r{/+\z}, '')

  # Coins POST {portal}/api/invoices accepts, with each one's minimum in USD
  INVOICE_COIN_MINIMUMS = { 'CARD' => 20, 'BTC' => 20, 'LTC' => 10, 'XMR' => 10, 'DOGE' => 10 }.freeze

  # Largest whole-USD invoice amount accepted
  INVOICE_MAX_USD = 1_000_000

  # Polling delays in milliseconds for exponential backoff
  POLL_DELAYS_MS = [300, 450, 700, 900, 650, 1600, 2000].freeze

  # Max consecutive HTTP 429 responses tolerated in poll loops before failing
  MAX_RATE_LIMIT_RETRIES = 10

  # Languages cache TTL in seconds (1 hour)
  LANGUAGES_CACHE_TTL = 3600

  # HTTP request timeout in seconds
  REQUEST_TIMEOUT = 120

  # Error raised when credentials cannot be found or are invalid
  class CredentialsError < StandardError; end

  # Error raised for API request failures
  #
  # Carries HTTP status, our API's human message, an upgrade (top-up) URL
  # for credit/payment failures, and a retry hint (seconds) for 429s.
  class APIError < StandardError
    attr_reader :status_code, :response_body, :api_message, :upgrade_url, :retry_after

    # @param message [String] Error message
    # @param status_code [Integer, nil] HTTP status code
    # @param response_body [String, nil] Response body
    # @param api_message [String, nil] Message reported by our API
    # @param upgrade_url [String, nil] Top-up / upgrade link (402, credit 403)
    # @param retry_after [Integer, nil] Seconds to wait before retrying (429)
    def initialize(message, status_code: nil, response_body: nil, api_message: nil,
                   upgrade_url: nil, retry_after: nil)
      super(message)
      @status_code = status_code
      @response_body = response_body
      @api_message = api_message
      @upgrade_url = upgrade_url
      @retry_after = retry_after
    end

    # Seconds to wait from a Retry-After value: delta-seconds (header string
    # or JSON number) or an HTTP-date; nil when absent or unparseable.
    #
    # @param value [String, Numeric, nil]
    # @return [Integer, nil]
    def self.parse_retry_after(value)
      return nil if value.nil? || value == true || value == false
      return (value.negative? ? nil : value.ceil) if value.is_a?(Numeric)

      text = value.to_s.strip
      return nil if text.empty?
      return text.to_i if text.match?(/\A\d+\z/)
      return text.to_f.ceil if text.match?(/\A\d+\.\d+\z/)

      [(Time.httpdate(text) - Time.now).ceil, 0].max
    rescue ArgumentError
      nil
    end

    # Build an APIError from a non-2xx Net::HTTPResponse (or status/body/header)
    #
    # @param status [Integer] HTTP status code
    # @param body [String, nil] Response body
    # @param reason [String, nil] HTTP reason phrase
    # @param retry_after_header [String, nil] Retry-After header value
    # @param prefix [String] Message prefix
    # @return [APIError]
    def self.from_http(status, body, reason: nil, retry_after_header: nil, prefix: 'API request failed')
      status = status.to_i
      data = begin
        parsed = JSON.parse(body.to_s)
        parsed.is_a?(Hash) ? parsed : {}
      rescue StandardError
        {}
      end
      msg = [data['message'], data['error'], reason].find { |v| v.is_a?(String) && !v.strip.empty? }
      msg ||= "HTTP #{status}"
      fund = data['fund'].is_a?(Hash) ? data['fund'] : {}
      url = [data['buy_credit_url'], fund['card_url'], data['topup_url']].find do |v|
        v.is_a?(String) && !v.empty?
      end
      retry_after = parse_retry_after(retry_after_header)
      retry_after = parse_retry_after(data['retry_after_s']) if retry_after.nil?
      retry_after = parse_retry_after(data['retry_after']) if retry_after.nil?
      new("#{prefix}: #{status} #{msg}", status_code: status, response_body: body,
                                          api_message: msg, upgrade_url: url, retry_after: retry_after)
    end

    # Build from a Net::HTTPResponse
    def self.from_response(response, body: nil, prefix: 'API request failed')
      from_http(response.code, body || response.body, reason: response.message,
                                                      retry_after_header: response['Retry-After'], prefix: prefix)
    end

    # True when this failure means our account needs credit / payment
    def credit_required?
      return true if status_code == 402
      return false unless status_code == 403
      return true if upgrade_url

      data = begin
        parsed = JSON.parse(response_body.to_s)
        parsed.is_a?(Hash) ? parsed : {}
      rescue StandardError
        {}
      end
      text = "#{data['error']} #{data['code']}".downcase
      %w[credit payment insufficient].any? { |w| text.include?(w) }
    end

    # True for HTTP 429
    def rate_limited?
      status_code == 429
    end

    # Clean, human stderr lines for CLI paths (402 / credit 403 / 429)
    #
    # @return [Array<String>]
    def cli_lines
      return ["Error: #{message}"] unless credit_required? || rate_limited?

      lines = ["Error: #{api_message || message}"]
      lines << "Top up credit: #{upgrade_url}" if upgrade_url
      lines << "Retry after #{retry_after}s" if rate_limited? && retry_after
      lines
    end
  end

  # Simple Future implementation for async operations
  # Wraps a thread and provides value/wait semantics
  class Future
    # @param block [Proc] Block to execute asynchronously
    def initialize(&block)
      @mutex = Mutex.new
      @condition = ConditionVariable.new
      @completed = false
      @value = nil
      @error = nil

      @thread = Thread.new do
        begin
          result = block.call
          @mutex.synchronize do
            @value = result
            @completed = true
            @condition.broadcast
          end
        rescue StandardError => e
          @mutex.synchronize do
            @error = e
            @completed = true
            @condition.broadcast
          end
        end
      end
    end

    # Wait for and return the result
    # @param timeout [Numeric, nil] Maximum time to wait in seconds
    # @return [Object] The result of the async operation
    # @raise [StandardError] If the async operation raised an error
    # @raise [Timeout::Error] If timeout is reached
    def value(timeout: nil)
      @mutex.synchronize do
        unless @completed
          if timeout
            deadline = Time.now + timeout
            until @completed
              remaining = deadline - Time.now
              raise Timeout::Error, 'Future timed out' if remaining <= 0

              @condition.wait(@mutex, remaining)
            end
          else
            @condition.wait(@mutex) until @completed
          end
        end

        raise @error if @error

        @value
      end
    end

    # Alias for value for compatibility
    alias wait value

    # Check if the future has completed
    # @return [Boolean] True if completed (success or error)
    def completed?
      @mutex.synchronize { @completed }
    end

    # Check if the future completed successfully
    # @return [Boolean] True if completed without error
    def success?
      @mutex.synchronize { @completed && @error.nil? }
    end

    # Check if the future completed with an error
    # @return [Boolean] True if completed with error
    def failed?
      @mutex.synchronize { @completed && !@error.nil? }
    end

    # Get the error if any
    # @return [StandardError, nil] The error or nil
    def error
      @mutex.synchronize { @error }
    end

    # Chain another operation to run after this one completes
    # @param block [Proc] Block that receives the result
    # @return [Future] New future for the chained operation
    def then(&block)
      Future.new { block.call(value) }
    end
  end

  # Target OS values accepted by the API (omitted = API default, linux)
  OS_CHOICES = %w[linux freebsd].freeze

  class << self
    # Normalize a target OS name: "linux" or "freebsd", case-insensitive
    #
    # @param os [String] Target OS name
    # @return [String] Lowercase OS name
    # @raise [ArgumentError] If the value is not linux or freebsd
    def normalize_os(os)
      value = os.to_s.downcase
      raise ArgumentError, "invalid os '#{os}' (expected linux or freebsd)" unless OS_CHOICES.include?(value)

      value
    end

    # Add "os" to a request body when a target OS is given
    def with_os(data, os)
      data[:os] = normalize_os(os) unless os.nil?
      data
    end

    # Add optional /execute fields (env, input_files, network_mode, vcpu)
    # to a request body, skipping nil/empty values.
    def apply_execute_extras(data, env: nil, input_files: nil, network_mode: nil, vcpu: nil)
      data[:env] = env if env && !env.empty?
      data[:input_files] = input_files if input_files && !input_files.empty?
      data[:network_mode] = network_mode if network_mode && !network_mode.to_s.empty?
      data[:vcpu] = vcpu if vcpu
      data
    end

    # Execute code asynchronously (returns Future, awaits until completion)
    #
    # @param language [String] Programming language (e.g., "python", "javascript", "go")
    # @param code [String] Source code to execute
    # @param public_key [String, nil] Optional API key (uses credentials resolution if not provided)
    # @param secret_key [String, nil] Optional API secret (uses credentials resolution if not provided)
    # @param os [String, nil] Target OS: "linux" or "freebsd" (nil = API default, linux)
    # @return [Future<Hash>] Future resolving to response hash containing stdout, stderr, exit code, etc.
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     future = UnAsync.execute_code("python", 'print("hello")')
    #     # Do other work...
    #     result = future.value
    #     puts result["stdout"]  # => "hello\n"
    def execute_code(language, code, public_key: nil, secret_key: nil, os: nil,
                     env: nil, input_files: nil, network_mode: nil, vcpu: nil)
      data = with_os({ language: language, code: code }, os)
      apply_execute_extras(data, env: env, input_files: input_files, network_mode: network_mode, vcpu: vcpu)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync(
          'POST',
          '/execute',
          pk,
          sk,
          data
        )

        # If we got a job_id, poll until completion
        job_id = response['job_id']
        status = response['status']

        if job_id &&
           ((!response.key?('stdout') && !%w[completed failed timeout cancelled].include?(status)) ||
            %w[pending running queued].include?(status))
          wait_for_job_sync(job_id, pk, sk)
        else
          response
        end
      end
    end

    # Execute code asynchronously (returns Future with job_id immediately)
    #
    # @param language [String] Programming language (e.g., "python", "javascript")
    # @param code [String] Source code to execute
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<String>] Future resolving to job ID string
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     future = UnAsync.execute_async("python", 'import time; time.sleep(10); print("done")')
    #     job_id = future.value
    #     # Later...
    #     result = UnAsync.wait_for_job(job_id).value
    def execute_async(language, code, public_key: nil, secret_key: nil, os: nil)
      data = with_os({ language: language, code: code }, os)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync(
          'POST',
          '/execute/async',
          pk,
          sk,
          data
        )
        response['job_id']
      end
    end

    # Get current status/result of a job (single poll, no waiting)
    #
    # @param job_id [String] Job ID from execute_async
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to job response hash
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     job = UnAsync.get_job(job_id).value
    #     puts job["status"]  # => "running" or "completed"
    def get_job(job_id, public_key: nil, secret_key: nil)
      Future.new do
        jid = validate_path_segment(job_id, 'job_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', "/jobs/#{jid}", pk, sk)
      end
    end

    # Wait for job completion with exponential backoff polling
    #
    # Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
    # Cumulative: 300, 750, 1450, 2350, 3000, 4600, 6600ms+
    #
    # @param job_id [String] Job ID from execute_async
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param timeout [Integer] Maximum time to wait in seconds (default: 3600)
    # @return [Future<Hash>] Future resolving to final job result when status is terminal
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails or timeout reached (on .value)
    #
    # @example
    #     result = UnAsync.wait_for_job(job_id, timeout: 60).value
    #     puts result["stdout"]
    def wait_for_job(job_id, public_key: nil, secret_key: nil, timeout: 3600)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        wait_for_job_sync(job_id, pk, sk, timeout)
      end
    end

    # Cancel a running job
    #
    # @param job_id [String] Job ID to cancel
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with cancellation confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.cancel_job(job_id).value
    def cancel_job(job_id, public_key: nil, secret_key: nil)
      Future.new do
        jid = validate_path_segment(job_id, 'job_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('DELETE', "/jobs/#{jid}", pk, sk)
      end
    end

    # List all jobs for the authenticated account
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Array<Hash>>] Future resolving to list of job hashes
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     jobs = UnAsync.list_jobs.value
    #     jobs.each { |job| puts "#{job['job_id']}: #{job['status']}" }
    def list_jobs(public_key: nil, secret_key: nil)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync('GET', '/jobs', pk, sk)
        response.is_a?(Array) ? response : (response['jobs'] || [])
      end
    end

    # Get list of supported programming languages
    #
    # Results are cached for 1 hour in ~/.unsandbox/languages.json
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Array<String>>] Future resolving to list of language identifiers
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     languages = UnAsync.get_languages.value
    #     puts languages.join(", ")
    def get_languages(public_key: nil, secret_key: nil)
      Future.new do
        # Try cache first (synchronous check)
        cached = load_languages_cache
        if cached
          cached
        else
          pk, sk = resolve_credentials(public_key, secret_key)
          response = make_request_sync('GET', '/languages', pk, sk)
          languages = response['languages'] || []

          # Cache the result
          save_languages_cache(languages)
          languages
        end
      end
    end

    # Detect programming language from filename extension
    # This is a synchronous operation (no I/O)
    #
    # @param filename [String] Filename to detect language from (e.g., "script.py")
    # @return [String, nil] Language identifier (e.g., "python") or nil if unknown
    #
    # @example
    #     UnAsync.detect_language("hello.py")   # => "python"
    #     UnAsync.detect_language("script.js")  # => "javascript"
    #     UnAsync.detect_language("main.go")    # => "go"
    #     UnAsync.detect_language("unknown")    # => nil
    def detect_language(filename)
      return nil if filename.nil? || !filename.include?('.')

      # Compound extensions first (case-insensitive): ".deno.ts" and
      # ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
      lower = filename.downcase
      return 'deno' if lower.end_with?('.deno.ts')
      return 'dotnet' if lower.end_with?('.dotnet.cs')

      ext = filename.split('.').last.to_s
      # A dot in a directory name ("pkg.d/run") is not an extension
      return nil if ext.include?('/')

      LANGUAGE_MAP[ext] || LANGUAGE_MAP[ext.downcase]
    end

    # Create a snapshot of a session
    #
    # @param session_id [String] Session ID to snapshot
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param name [String, nil] Optional snapshot name
    # @param ephemeral [Boolean] If true, create ephemeral snapshot (default: false)
    # @return [Future<String>] Future resolving to snapshot ID
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     snapshot_id = UnAsync.session_snapshot(session_id, name: "my-snapshot").value
    def session_snapshot(session_id, public_key: nil, secret_key: nil, name: nil, ephemeral: false)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        xid = validate_path_segment(session_id, 'session_id')
        data = { hot: ephemeral }
        data[:name] = name if name

        response = make_request_sync('POST', "/sessions/#{xid}/snapshot", pk, sk, data)
        response['snapshot_id'] || response['id']
      end
    end

    # Create a snapshot of a service
    #
    # @param service_id [String] Service ID to snapshot
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param name [String, nil] Optional snapshot name
    # @param hot [Boolean] Live snapshot without freezing the service (default false)
    # @return [Future<String>] Future resolving to snapshot ID
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     snapshot_id = UnAsync.service_snapshot(service_id, name: "production-backup").value
    def service_snapshot(service_id, public_key: nil, secret_key: nil, name: nil, hot: false)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        xid = validate_path_segment(service_id, 'service_id')
        data = { hot: hot ? true : false }
        data[:name] = name if name

        response = make_request_sync('POST', "/services/#{xid}/snapshot", pk, sk, data)
        response['snapshot_id'] || response['id']
      end
    end

    # Get snapshot details by ID
    #
    # @param snapshot_id [String] Snapshot ID to retrieve
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to snapshot details hash
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     snapshot = UnAsync.get_snapshot(snapshot_id).value
    def get_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(snapshot_id, 'snapshot_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', "/snapshots/#{sid}", pk, sk)
      end
    end

    # List all snapshots
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Array<Hash>>] Future resolving to list of snapshot hashes
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     snapshots = UnAsync.list_snapshots.value
    #     snapshots.each { |s| puts "#{s['snapshot_id']}: #{s['name']}" }
    def list_snapshots(public_key: nil, secret_key: nil)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync('GET', '/snapshots', pk, sk)
        response['snapshots'] || []
      end
    end

    # Restore a snapshot
    #
    # @param snapshot_id [String] Snapshot ID to restore
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with restored resource info
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     result = UnAsync.restore_snapshot(snapshot_id).value
    #     puts result["session_id"]  # or result["service_id"]
    def restore_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(snapshot_id, 'snapshot_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/snapshots/#{sid}/restore", pk, sk, {})
      end
    end

    # Delete a snapshot
    #
    # @param snapshot_id [String] Snapshot ID to delete
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.delete_snapshot(snapshot_id).value
    def delete_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(snapshot_id, 'snapshot_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_with_sudo_sync('DELETE', "/snapshots/#{sid}", pk, sk)
      end
    end

    # Lock a snapshot to prevent deletion
    #
    # @param snapshot_id [String] Snapshot ID to lock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with lock confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.lock_snapshot(snapshot_id).value
    def lock_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(snapshot_id, 'snapshot_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/snapshots/#{sid}/lock", pk, sk, {})
      end
    end

    # Unlock a snapshot to allow deletion
    #
    # @param snapshot_id [String] Snapshot ID to unlock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with unlock confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.unlock_snapshot(snapshot_id).value
    def unlock_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(snapshot_id, 'snapshot_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_with_sudo_sync('POST', "/snapshots/#{sid}/unlock", pk, sk, {})
      end
    end

    # Clone a snapshot to create a new session or service
    #
    # @param snapshot_id [String] Snapshot ID to clone
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param name [String, nil] Optional name for the cloned resource
    # @param type [String] Type of resource to create ("session" or "service")
    # @param shell [String, nil] Optional shell for session clones
    # @param ports [Array<Integer>, nil] Optional ports for service clones
    # @return [Future<Hash>] Future resolving to response hash with cloned resource info
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example Clone to session
    #     result = UnAsync.clone_snapshot(snapshot_id, type: "session").value
    #     puts result["session_id"]
    def clone_snapshot(snapshot_id, public_key: nil, secret_key: nil, name: nil, type: 'session', shell: nil, ports: nil)
      Future.new do
        sid = validate_path_segment(snapshot_id, 'snapshot_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        data = { type: type }
        data[:name] = name if name
        data[:shell] = shell if shell
        data[:ports] = ports if ports
        make_request_sync('POST', "/snapshots/#{sid}/clone", pk, sk, data)
      end
    end

    # ============================================================================
    # Image Functions (LXD container images)
    # ============================================================================

    # Publish an image from a service or snapshot
    #
    # @param source_type [String] "service" or "snapshot"
    # @param source_id [String] ID of the source service or snapshot
    # @param name [String, nil] Optional image name
    # @param description [String, nil] Optional image description
    # @return [Future<Hash>] Future resolving to response hash with image_id
    #
    # @example
    #     result = UnAsync.image_publish('service', service_id, name: 'my-image').value
    #     puts result['image_id']
    def image_publish(source_type, source_id, name: nil, description: nil, public_key: nil, secret_key: nil)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        data = { source_type: source_type, source_id: source_id }
        data[:name] = name if name
        data[:description] = description if description
        make_request_sync('POST', '/images', pk, sk, data)
      end
    end

    # List images, optionally filtered by "owned", "shared", or "public"
    #
    # @return [Future<Array<Hash>>] Future resolving to list of image hashes
    #
    # @example
    #     UnAsync.list_images(filter_type: 'owned').value.each { |i| puts i['image_id'] }
    def list_images(filter_type: nil, public_key: nil, secret_key: nil)
      Future.new do
        ft = filter_type ? validate_path_segment(filter_type, 'filter_type') : nil
        pk, sk = resolve_credentials(public_key, secret_key)
        path = ft ? "/images/#{ft}" : '/images'
        response = make_request_sync('GET', path, pk, sk)
        response['images'] || []
      end
    end

    # List images owned by this API key (GET /images/owned)
    #
    # @return [Future<Array<Hash>>] Future resolving to list of image hashes
    def list_owned_images(public_key: nil, secret_key: nil)
      list_images(filter_type: 'owned', public_key: public_key, secret_key: secret_key)
    end

    # List images shared with this API key (GET /images/shared)
    #
    # @return [Future<Array<Hash>>] Future resolving to list of image hashes
    def list_shared_images(public_key: nil, secret_key: nil)
      list_images(filter_type: 'shared', public_key: public_key, secret_key: secret_key)
    end

    # List images marked public (GET /images/public)
    #
    # @return [Future<Array<Hash>>] Future resolving to list of image hashes
    def list_public_images(public_key: nil, secret_key: nil)
      list_images(filter_type: 'public', public_key: public_key, secret_key: secret_key)
    end

    # Get image details by ID
    #
    # @return [Future<Hash>] Future resolving to image details hash
    def get_image(image_id, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', "/images/#{iid}", pk, sk)
      end
    end

    # Delete an image (may require sudo OTP confirmation via HTTP 428)
    #
    # @return [Future<Hash>] Future resolving to deletion confirmation
    def delete_image(image_id, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_with_sudo_sync('DELETE', "/images/#{iid}", pk, sk)
      end
    end

    # Lock an image to prevent deletion
    #
    # @return [Future<Hash>] Future resolving to lock confirmation
    def lock_image(image_id, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/images/#{iid}/lock", pk, sk, {})
      end
    end

    # Unlock an image to allow deletion (may require sudo OTP confirmation via HTTP 428)
    #
    # @return [Future<Hash>] Future resolving to unlock confirmation
    def unlock_image(image_id, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_with_sudo_sync('POST', "/images/#{iid}/unlock", pk, sk, {})
      end
    end

    # Set image visibility: "private", "unlisted", or "public"
    #
    # @return [Future<Hash>] Future resolving to visibility confirmation
    def set_image_visibility(image_id, visibility, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/images/#{iid}/visibility", pk, sk, { visibility: visibility })
      end
    end

    # Grant another API key access to an image
    #
    # @return [Future<Hash>] Future resolving to grant confirmation
    def grant_image_access(image_id, trusted_api_key, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/images/#{iid}/grant", pk, sk, { api_key: trusted_api_key })
      end
    end

    # Revoke another API key's access to an image
    #
    # @return [Future<Hash>] Future resolving to revoke confirmation
    def revoke_image_access(image_id, trusted_api_key, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/images/#{iid}/revoke", pk, sk, { api_key: trusted_api_key })
      end
    end

    # List API keys trusted to access an image
    #
    # @return [Future<Array>] Future resolving to list of trusted keys
    def list_image_trusted(image_id, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync('GET', "/images/#{iid}/trusted", pk, sk)
        response['trusted_keys'] || response['trusted'] || []
      end
    end

    # Transfer image ownership to another API key
    #
    # @return [Future<Hash>] Future resolving to transfer confirmation
    def transfer_image(image_id, to_api_key, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_with_sudo_sync('POST', "/images/#{iid}/transfer", pk, sk, { to_api_key: to_api_key })
      end
    end

    # Spawn a new service from an image
    #
    # @return [Future<Hash>] Future resolving to response hash with service_id
    #
    # @example
    #     UnAsync.spawn_from_image(image_id, name: 'web', ports: [80]).value['service_id']
    def spawn_from_image(image_id, name: nil, ports: nil, bootstrap: nil, network_mode: 'zerotrust', public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        data = { network_mode: network_mode }
        data[:name] = name if name
        data[:ports] = ports if ports
        data[:bootstrap] = bootstrap if bootstrap
        make_request_sync('POST', "/images/#{iid}/spawn", pk, sk, data)
      end
    end

    # Clone an image into a new image
    #
    # @return [Future<Hash>] Future resolving to response hash with new image_id
    def clone_image(image_id, name: nil, description: nil, public_key: nil, secret_key: nil)
      Future.new do
        iid = validate_path_segment(image_id, 'image_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        data = {}
        data[:name] = name if name
        data[:description] = description if description
        make_request_sync('POST', "/images/#{iid}/clone", pk, sk, data)
      end
    end

    # ============================================================================
    # Session Functions
    # ============================================================================

    # List all sessions for the authenticated account
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Array<Hash>>] Future resolving to list of session hashes
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     sessions = UnAsync.list_sessions.value
    #     sessions.each { |s| puts "#{s['id']}: #{s['status']}" }
    def list_sessions(public_key: nil, secret_key: nil)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync('GET', '/sessions', pk, sk)
        response['sessions'] || []
      end
    end

    # Get session details by ID
    #
    # @param session_id [String] Session ID to retrieve
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to session details hash
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     session = UnAsync.get_session(session_id).value
    #     puts session["status"]
    def get_session(session_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(session_id, 'session_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', "/sessions/#{sid}", pk, sk)
      end
    end

    # Create a new interactive session
    #
    # @param language [String] Shell or language for the session (e.g., "bash", "python3")
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param network_mode [String] Network mode ("zerotrust" or "semitrusted")
    # @param ttl [Integer] Time-to-live in seconds (default: 3600)
    # @param multiplexer [String, nil] Terminal multiplexer ("tmux" or "screen")
    # @param vcpu [Integer] Number of vCPUs (1-8)
    # @return [Future<Hash>] Future resolving to response hash with session_id and container_name
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     result = UnAsync.create_session("bash", network_mode: "semitrusted").value
    #     puts result["session_id"]
    def create_session(language, public_key: nil, secret_key: nil, network_mode: 'zerotrust', ttl: 3600, multiplexer: nil, vcpu: 1, os: nil, audit: false, input_files: nil)
      os = normalize_os(os) unless os.nil?
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        data = {
          network_mode: network_mode,
          ttl: ttl
        }
        data[:shell] = language if language
        data[:multiplexer] = multiplexer if multiplexer
        data[:vcpu] = vcpu if vcpu > 1
        data[:audit] = true if audit
        data[:input_files] = input_files if input_files && !input_files.empty?
        with_os(data, os)
        make_request_sync('POST', '/sessions', pk, sk, data)
      end
    end

    # Delete (terminate) a session
    #
    # @param session_id [String] Session ID to delete
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.delete_session(session_id).value
    def delete_session(session_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(session_id, 'session_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('DELETE', "/sessions/#{sid}", pk, sk)
      end
    end

    # Freeze a session (pause execution, reduce resource usage)
    #
    # @param session_id [String] Session ID to freeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with freeze confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.freeze_session(session_id).value
    def freeze_session(session_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(session_id, 'session_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/sessions/#{sid}/freeze", pk, sk, {})
      end
    end

    # Unfreeze a session (resume execution)
    #
    # @param session_id [String] Session ID to unfreeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with unfreeze confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.unfreeze_session(session_id).value
    def unfreeze_session(session_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(session_id, 'session_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/sessions/#{sid}/unfreeze", pk, sk, {})
      end
    end

    # Boost a session (increase vCPU allocation)
    #
    # @param session_id [String] Session ID to boost
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param vcpu [Integer, nil] Optional target vCPU count (1-8)
    # @return [Future<Hash>] Future resolving to response hash with boost confirmation
    # @raise [ArgumentError] If vcpu is out of range (1-8)
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.boost_session(session_id).value
    def boost_session(session_id, public_key: nil, secret_key: nil, vcpu: nil)
      payload = {}
      unless vcpu.nil?
        vcpu_int = vcpu.to_i
        raise ArgumentError, "vcpu must be between 1 and 8 (got #{vcpu})" unless vcpu_int >= 1 && vcpu_int <= 8

        payload[:vcpu] = vcpu_int
      end
      Future.new do
        sid = validate_path_segment(session_id, 'session_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/sessions/#{sid}/boost", pk, sk, payload)
      end
    end

    # Unboost a session (reduce vCPU allocation)
    #
    # @param session_id [String] Session ID to unboost
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with unboost confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.unboost_session(session_id).value
    def unboost_session(session_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(session_id, 'session_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/sessions/#{sid}/unboost", pk, sk, {})
      end
    end

    # Execute a shell command in an existing session
    #
    # @param session_id [String] Session ID to execute command in
    # @param command [String] Command to execute
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with command output
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     result = UnAsync.shell_session(session_id, "ls -la").value
    #     puts result["stdout"]
    def shell_session(session_id, command, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(session_id, 'session_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync('POST', "/sessions/#{sid}/execute", pk, sk, { language: 'bash', code: command })

        job_id = response.is_a?(Hash) ? response['job_id'] : nil
        status = response.is_a?(Hash) ? response['status'] : nil
        if job_id && !job_id.to_s.empty? &&
           ((!response.key?('stdout') && !response.key?('output') &&
             !%w[completed failed timeout cancelled].include?(status)) ||
            %w[pending running queued].include?(status))
          validate_path_segment(job_id, 'job_id')
          wait_for_job_sync(job_id, pk, sk)
        else
          response
        end
      end
    end

    # ============================================================================
    # Service Functions
    # ============================================================================

    # List all services for the authenticated account
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Array<Hash>>] Future resolving to list of service hashes
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     services = UnAsync.list_services.value
    #     services.each { |s| puts "#{s['id']}: #{s['name']} (#{s['state']})" }
    def list_services(public_key: nil, secret_key: nil)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        response = make_request_sync('GET', '/services', pk, sk)
        response['services'] || []
      end
    end

    # Create a new persistent service
    #
    # @param name [String] Service name
    # @param ports [Array<Integer>] Ports to expose
    # @param bootstrap [String] Bootstrap script content or URL
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param network_mode [String] Network mode ("zerotrust" or "semitrusted")
    # @param vcpu [Integer] Number of vCPUs (1-8)
    # @param custom_domains [Array<String>, nil] Custom domains for the service
    # @param service_type [String, nil] Service type for SRV records
    # @param unfreeze_on_demand [Boolean] If true, service will auto-wake on HTTP request (default: false)
    # @param input_files [Array<Hash>, nil] Optional list of hashes with "filename" and "content" (base64)
    # @return [Future<Hash>] Future resolving to response hash with service_id
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     result = UnAsync.create_service("web", [80, 443], "apt install -y nginx && nginx").value
    #     puts result["service_id"]
    def create_service(name, ports, bootstrap, public_key: nil, secret_key: nil, network_mode: 'semitrusted', vcpu: 1, custom_domains: nil, service_type: nil, unfreeze_on_demand: false, input_files: nil, os: nil)
      os = normalize_os(os) unless os.nil?
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        data = {
          name: name,
          ports: ports,
          bootstrap: bootstrap,
          network_mode: network_mode
        }
        data[:vcpu] = vcpu if vcpu > 1
        data[:custom_domains] = custom_domains if custom_domains
        data[:service_type] = service_type if service_type
        data[:unfreeze_on_demand] = unfreeze_on_demand if unfreeze_on_demand
        data[:input_files] = input_files if input_files && !input_files.empty?
        with_os(data, os)
        make_request_sync('POST', '/services', pk, sk, data)
      end
    end

    # Get service details by ID
    #
    # @param service_id [String] Service ID to retrieve
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to service details hash
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     service = UnAsync.get_service(service_id).value
    #     puts service["status"]
    def get_service(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', "/services/#{sid}", pk, sk)
      end
    end

    # Update a service (e.g., resize vCPU)
    #
    # @param service_id [String] Service ID to update
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param vcpu [Integer, nil] New vCPU count (1-8)
    # @param name [String, nil] New service name
    # @return [Future<Hash>] Future resolving to response hash with update confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.update_service(service_id, vcpu: 4).value
    def update_service(service_id, public_key: nil, secret_key: nil, vcpu: nil, name: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        data = {}
        data[:vcpu] = vcpu if vcpu
        data[:name] = name if name
        make_request_sync('PATCH', "/services/#{sid}", pk, sk, data)
      end
    end

    # Resize a service's vCPU allocation (PATCH /services/{id})
    #
    # @param service_id [String] Service ID to resize
    # @param vcpu [Integer] Number of vCPUs (1-8 typically)
    # @return [Future<Hash>] Future resolving to response hash with updated service info
    #
    # @example
    #     UnAsync.resize_service(service_id, 4).value
    def resize_service(service_id, vcpu, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('PATCH', "/services/#{sid}", pk, sk, { vcpu: vcpu })
      end
    end

    # Delete (destroy) a service
    #
    # @param service_id [String] Service ID to delete
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.delete_service(service_id).value
    def delete_service(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_with_sudo_sync('DELETE', "/services/#{sid}", pk, sk)
      end
    end

    # Freeze a service (stop container, reduce resource usage)
    #
    # @param service_id [String] Service ID to freeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with freeze confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.freeze_service(service_id).value
    def freeze_service(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/services/#{sid}/freeze", pk, sk, {})
      end
    end

    # Unfreeze a service (start container)
    #
    # @param service_id [String] Service ID to unfreeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with unfreeze confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.unfreeze_service(service_id).value
    def unfreeze_service(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/services/#{sid}/unfreeze", pk, sk, {})
      end
    end

    # Lock a service to prevent deletion
    #
    # @param service_id [String] Service ID to lock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with lock confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.lock_service(service_id).value
    def lock_service(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/services/#{sid}/lock", pk, sk, {})
      end
    end

    # Unlock a service to allow deletion
    #
    # @param service_id [String] Service ID to unlock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with unlock confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.unlock_service(service_id).value
    def unlock_service(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_with_sudo_sync('POST', "/services/#{sid}/unlock", pk, sk, {})
      end
    end

    # Update custom domains for a service
    #
    # @param service_id [String] Service ID
    # @param domains [Array<String>] List of domain strings
    # @param action [String] 'custom_domains' (replace), 'add' (merge), or 'remove' (subtract)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with updated domains
    # @raise [ArgumentError] If action is invalid
    def update_service_domains(service_id, domains, action: 'custom_domains', public_key: nil, secret_key: nil)
      action_str = action.to_s
      unless %w[custom_domains add remove].include?(action_str)
        raise ArgumentError, "Invalid action '#{action}': must be 'custom_domains', 'add', or 'remove'"
      end
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        clean_domains = Array(domains).map { |d| d.to_s.strip }.reject(&:empty?)
        make_request_sync('PUT', "/services/#{sid}/domains", pk, sk, { action_str => clean_domains })
      end
    end

    # Set unfreeze-on-demand for a service
    #
    # When enabled, a frozen service will automatically wake when it receives an HTTP request.
    #
    # @param service_id [String] Service ID to update
    # @param enabled [Boolean] Whether to enable unfreeze-on-demand
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with update confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.set_unfreeze_on_demand(service_id, true).value
    def set_unfreeze_on_demand(service_id, enabled, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('PATCH', "/services/#{sid}", pk, sk, { unfreeze_on_demand: enabled })
      end
    end

    # Set show-freeze-page for a service
    #
    # When enabled, frozen services show a freeze page instead of 502 error.
    #
    # @param service_id [String] Service ID to update
    # @param enabled [Boolean] Whether to enable show-freeze-page
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with update confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.set_show_freeze_page(service_id, true).value
    def set_show_freeze_page(service_id, enabled, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('PATCH', "/services/#{sid}", pk, sk, { show_freeze_page: enabled })
      end
    end

    # Get service logs (bootstrap output)
    #
    # @param service_id [String] Service ID to get logs for
    # @param all [Boolean] If true, get all logs; if false, get last 9000 lines
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with log content
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     logs = UnAsync.get_service_logs(service_id).value
    #     puts logs["log"]
    def get_service_logs(service_id, all: false, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        path = "/services/#{sid}/logs"
        path += '?all=true' if all
        make_request_sync('GET', path, pk, sk)
      end
    end

    # Get service environment vault status
    #
    # @param service_id [String] Service ID to get env status for
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with vault status
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     status = UnAsync.get_service_env(service_id).value
    #     puts "Variables: #{status['count']}"
    def get_service_env(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', "/services/#{sid}/env", pk, sk)
      end
    end

    # Set service environment variables (replaces existing vault)
    #
    # @param service_id [String] Service ID to set env for
    # @param env [String] Environment content in .env format (KEY=VALUE per line)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.set_service_env(service_id, "API_KEY=secret\nDEBUG=true").value
    def set_service_env(service_id, env, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_text_sync('PUT', "/services/#{sid}/env", pk, sk, env)
      end
    end

    # Delete service environment vault
    #
    # @param service_id [String] Service ID to delete env for
    # @param keys [Array<String>, nil] Specific keys to delete (nil = delete entire vault)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example Delete entire vault
    #     UnAsync.delete_service_env(service_id).value
    def delete_service_env(service_id, keys: nil, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        if keys
          make_request_sync('DELETE', "/services/#{sid}/env", pk, sk, { keys: keys })
        else
          make_request_sync('DELETE', "/services/#{sid}/env", pk, sk)
        end
      end
    end

    # Export service environment vault (returns .env format)
    #
    # @param service_id [String] Service ID to export env from
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with env content
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     result = UnAsync.export_service_env(service_id).value
    #     puts result["env"]
    def export_service_env(service_id, public_key: nil, secret_key: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/services/#{sid}/env/export", pk, sk, {})
      end
    end

    # Redeploy a service (re-run bootstrap script)
    #
    # @param service_id [String] Service ID to redeploy
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param bootstrap [String, nil] New bootstrap script (optional)
    # @param input_files [Array<Hash>, nil] Files ({filename:, content: base64}) placed in /tmp/
    # @return [Future<Hash>] Future resolving to response hash with redeploy confirmation
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     UnAsync.redeploy_service(service_id).value
    def redeploy_service(service_id, public_key: nil, secret_key: nil, bootstrap: nil, input_files: nil)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)
        data = {}
        data[:bootstrap] = bootstrap if bootstrap
        data[:input_files] = input_files if input_files && !input_files.empty?
        make_request_sync('POST', "/services/#{sid}/redeploy", pk, sk, data)
      end
    end

    # Execute a command in a running service
    #
    # @param service_id [String] Service ID to execute command in
    # @param command [String] Command to execute
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param timeout [Integer] Command timeout in milliseconds (default: 30000)
    # @return [Future<Hash>] Future resolving to response hash with command output
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails (on .value)
    #
    # @example
    #     result = UnAsync.execute_in_service(service_id, "ls -la").value
    #     puts result["stdout"]
    def execute_in_service(service_id, command, public_key: nil, secret_key: nil, timeout: 30_000)
      Future.new do
        sid = validate_path_segment(service_id, 'service_id')
        pk, sk = resolve_credentials(public_key, secret_key)

        # Start async execution
        response = make_request_sync('POST', "/services/#{sid}/execute", pk, sk, {
                                       command: command,
                                       timeout: timeout
                                     })

        job_id = response['job_id']
        if job_id
          # Poll for completion
          wait_for_job_sync(job_id, pk, sk, (timeout / 1000) + 10)
        else
          response
        end
      end
    end

    # ============================================================================
    # Service Fork & Cron (parity with un.c / un.h)
    # ============================================================================

    # Fork a running service into a new service (POST /services/{id}/fork)
    #
    # Only the fields given are sent.
    #
    # @param service_id [String] Service ID to fork
    # @param name [String, nil] Name for the fork
    # @param ports [Array<Integer>, String, nil] Ports (array or "80,443")
    # @param vcpu [Integer, nil] vCPU count (1-8)
    # @param network [String, nil] Network mode ("zerotrust" or "semitrusted")
    # @param start [Boolean, nil] false creates the fork without starting it
    # @return [Future<Hash>] New service (id, forked_from, fork_ms, ...)
    #
    # @example
    #     Un.service_fork('myapp', name: 'myapp-staging')
    def service_fork(service_id, name: nil, ports: nil, vcpu: nil, network: nil, start: nil,
                     public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      body = build_fork_body(name: name, ports: ports, vcpu: vcpu, network: network, start: start)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', "/services/#{sid}/fork", pk, sk, body)
      end
    end

    # Get a service's cron entries (GET /services/{id}/cron)
    #
    # @return [Future<Hash>] Cron state and entries
    def service_cron_get(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', "/services/#{sid}/cron", pk, sk)
      end
    end

    # Set a service's cron entries (PUT /services/{id}/cron)
    #
    # Body: {"entries": [{"schedule", "command"}]} plus "max_unattended" when given.
    # schedule may instead be an Array of {schedule:, command:} hashes (command ignored).
    #
    # @param service_id [String] Service ID
    # @param schedule [String, Array<Hash>] Cron schedule (e.g. "*/5 * * * *") or entries
    # @param command [String, nil] Command to run
    # @param max_unattended [Integer, nil] Optional max_unattended
    # @return [Future<Hash>] Updated cron state
    def service_cron_set(service_id, schedule, command = nil, max_unattended = nil,
                         public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      body = build_cron_set_body(schedule, command, max_unattended)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('PUT', "/services/#{sid}/cron", pk, sk, body)
      end
    end

    # Load cron entries from /etc/crontabs/root in the service
    # (PUT /services/{id}/cron with {"sync_crontab": true})
    #
    # @return [Future<Hash>] Updated cron state
    def service_cron_sync(service_id, max_unattended = nil, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      body = with_max_unattended({ 'sync_crontab' => true }, max_unattended)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('PUT', "/services/#{sid}/cron", pk, sk, body)
      end
    end

    # Remove all of a service's cron entries (DELETE /services/{id}/cron)
    #
    # @return [Future<Hash>] Response hash
    def service_cron_clear(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('DELETE', "/services/#{sid}/cron", pk, sk)
      end
    end

    # Body for POST /services/{id}/fork carrying only the fields given
    def build_fork_body(name: nil, ports: nil, vcpu: nil, network: nil, start: nil)
      body = {}
      body['name'] = name if name && !name.to_s.empty?
      unless ports.nil? || (ports.respond_to?(:empty?) && ports.empty?)
        body['ports'] = parse_fork_ports(ports)
      end
      unless vcpu.nil?
        v = if vcpu.is_a?(Integer)
              vcpu
            elsif vcpu.to_s.strip =~ /\A-?\d+\z/
              Integer(vcpu.to_s.strip, 10)
            else
              raise ArgumentError, "Invalid vcpu: #{vcpu.inspect} (expected integer 1-8)"
            end
        raise ArgumentError, "Invalid vcpu: #{vcpu.inspect} (expected integer 1-8)" unless v.between?(1, 8)

        body['vcpu'] = v
      end
      if network && !network.to_s.empty?
        unless %w[zerotrust semitrusted].include?(network.to_s)
          raise ArgumentError, "Invalid network_mode: #{network.inspect} (expected zerotrust or semitrusted)"
        end
        body['network_mode'] = network.to_s
      end
      body['start'] = start ? true : false unless start.nil?
      body
    end

    # Ports as an Array of Integers from an Array or a comma-separated String
    def parse_fork_ports(ports)
      items = ports.is_a?(Array) ? ports : ports.to_s.split(',', -1).map(&:strip)
      if items.empty? || items.any? { |p| !p.is_a?(Integer) && p.to_s.strip.empty? }
        raise ArgumentError, "Invalid ports list: #{ports.inspect}"
      end

      items.map do |p|
        unless p.is_a?(Integer) || p.to_s.strip =~ /\A\d+\z/
          raise ArgumentError, "Invalid ports list: #{ports.inspect}"
        end
        n = p.is_a?(Integer) ? p : Integer(p.to_s.strip, 10)
        raise ArgumentError, "Invalid ports list: #{ports.inspect}" if n < 1 || n > 65_535

        n
      end
    end

    # Body for PUT /services/{id}/cron (single entry or Array of entries)
    def build_cron_set_body(schedule, command = nil, max_unattended = nil)
      entries = if schedule.is_a?(Array)
                  schedule.map do |e|
                    s = e.is_a?(Hash) ? (e[:schedule] || e['schedule']) : nil
                    c = e.is_a?(Hash) ? (e[:command] || e['command']) : nil
                    raise ArgumentError, 'Schedule and command are required' if s.to_s.empty? || c.to_s.empty?

                    { 'schedule' => s, 'command' => c }
                  end
                else
                  if schedule.to_s.empty? || command.to_s.empty?
                    raise ArgumentError, 'Schedule and command are required'
                  end

                  [{ 'schedule' => schedule, 'command' => command }]
                end
      raise ArgumentError, 'Schedule and command are required' if entries.empty?

      with_max_unattended({ 'entries' => entries }, max_unattended)
    end

    # Add "max_unattended" to a cron body when given (integer 1..100)
    def with_max_unattended(body, max_unattended)
      unless max_unattended.nil?
        val = if max_unattended.is_a?(Integer)
                max_unattended
              elsif max_unattended.is_a?(String) && max_unattended.match?(/\A\d+\z/)
                Integer(max_unattended, 10)
              else
                raise ArgumentError, "max_unattended must be an integer between 1 and 100 (got #{max_unattended.inspect})"
              end
        unless val.between?(1, 100)
          raise ArgumentError, "max_unattended must be an integer between 1 and 100 (got #{max_unattended.inspect})"
        end

        body['max_unattended'] = val
      end
      body
    end

    # ============================================================================
    # Key Validation
    # ============================================================================

    # Validate API keys
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Future<Hash>] Future resolving to response hash with validation result
    # @raise [CredentialsError] If no credentials found (on .value)
    # @raise [APIError] If API request fails or keys invalid (on .value)
    #
    # @example
    #     result = UnAsync.validate_keys.value
    #     puts result["valid"]
    def validate_keys(public_key: nil, secret_key: nil)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('POST', '/keys/validate', pk, sk, nil)
      end
    end

    # ============================================================================
    # Key Self, Buy Credit & Invoices (parity with un.c)
    # ============================================================================

    # Get our key's account details (GET /keys/self, HMAC-signed)
    #
    # @return [Future<Hash>] paid, billing, balance_usd, concurrency_max, features,
    #   free_allowance, buy_credit_url, fund, ...
    def keys_self(public_key: nil, secret_key: nil)
      Future.new do
        pk, sk = resolve_credentials(public_key, secret_key)
        make_request_sync('GET', '/keys/self', pk, sk)
      end
    end

    # Portal base: explicit arg, else UNSANDBOX_PORTAL_URL, else https://unsandbox.com
    #
    # @raise [ArgumentError] If not http(s):// or contains unsafe characters
    def portal_base_url(portal_base = nil)
      base = portal_base.to_s
      base = ENV['UNSANDBOX_PORTAL_URL'].to_s if base.empty?
      base = 'https://unsandbox.com' if base.empty?
      if base !~ %r{\Ahttps?://} || base =~ /[\x00-\x20\x7f'"<>]/
        raise ArgumentError, "Invalid portal URL: #{base.inspect} (must start with http:// or https://)"
      end

      base.sub(%r{/+\z}, '')
    end

    # Build the portal buy-credit URL for a public key (pure helper, no network)
    #
    # @param public_key [String, nil] Public key (percent-encoded into ?key=)
    # @param portal_base [String, nil] Portal URL (default UNSANDBOX_PORTAL_URL or https://unsandbox.com)
    # @return [String] "{portal}/buy-credit?key=..." or "{portal}/buy-credit" when key is empty
    def buy_credit_url(public_key = nil, portal_base = nil)
      base = portal_base_url(portal_base)
      return "#{base}/buy-credit" if public_key.nil? || public_key.to_s.empty?

      key = public_key.to_s.b.gsub(/[^A-Za-z0-9\-_.~]/n) { |c| format('%%%02X', c.ord) }
      "#{base}/buy-credit?key=#{key}"
    end

    # Create a credit invoice: POST {portal}/api/invoices (portal host, no HMAC;
    # the public key only names whose credit to fund, the secret key is never sent)
    #
    # @param amount_usd [Integer] Whole USD (min $20 CARD/BTC, $10 LTC/XMR/DOGE)
    # @param payment_method [String] CARD (default), BTC, LTC, XMR or DOGE
    # @param public_key [String, nil] Key to credit (defaults to resolved key; required for CARD)
    # @param portal_base [String, nil] Portal URL
    # @return [Future<Hash>] id/invoice_id, checkout_url or payment_address, status_url, handoff_message, ...
    # @raise [ArgumentError] Unsupported coin, invalid amount, below minimum, or CARD without key
    def create_invoice(amount_usd, payment_method = 'CARD', public_key: nil, portal_base: nil)
      base = portal_base_url(portal_base)
      body = build_invoice_body(amount_usd, payment_method, invoice_public_key(public_key))
      Future.new do
        portal_post_json("#{base}/api/invoices", body)
      end
    end

    # Validate an invoice request and build its body
    def build_invoice_body(amount_usd, payment_method, public_key)
      coin = (payment_method.nil? || payment_method.to_s.strip.empty? ? 'CARD' : payment_method.to_s.strip.upcase)
      min_usd = INVOICE_COIN_MINIMUMS[coin]
      unless min_usd
        raise ArgumentError, "payment_method must be one of CARD, LTC, XMR, DOGE, BTC (got #{payment_method.inspect})"
      end

      amount = amount_usd
      amount = amount.strip.to_i if amount.is_a?(String) && amount.strip =~ /\A\d+\z/
      amount = amount.to_i if amount.is_a?(Float) && amount == amount.floor
      if !amount.is_a?(Integer) || amount <= 0 || amount > INVOICE_MAX_USD
        raise ArgumentError, "amount_usd must be a positive whole USD amount (got #{amount_usd.inspect})"
      end
      raise ArgumentError, "minimum purchase with #{coin} is $#{min_usd} (got $#{amount})" if amount < min_usd

      has_pk = !public_key.nil? && !public_key.to_s.empty?
      raise ArgumentError, 'payment_method CARD needs a public key to credit' if coin == 'CARD' && !has_pk

      body = { 'amount_usd' => amount, 'payment_method' => coin }
      body['public_key'] = public_key.to_s if has_pk
      body
    end

    # Explicit public key, else the resolved one when credentials exist, else nil
    def invoice_public_key(public_key)
      return public_key if public_key && !public_key.to_s.empty?

      pk, = resolve_credentials
      pk
    rescue StandardError
      env = ENV['UNSANDBOX_PUBLIC_KEY'].to_s
      env.empty? ? nil : env
    end

    # Unauthenticated JSON POST to the portal; parsed JSON on 2xx
    def portal_post_json(url, data)
      uri = URI.parse(url)
      http = Net::HTTP.new(uri.host, uri.port)
      http.use_ssl = (uri.scheme == 'https')
      http.open_timeout = 60
      http.read_timeout = 60
      headers = { 'Content-Type' => 'application/json', 'Accept' => 'application/json' }
      response = http.post(uri.request_uri, JSON.generate(data), headers)
      unless response.is_a?(Net::HTTPSuccess)
        raise APIError.from_response(response, prefix: 'Portal request failed')
      end

      JSON.parse(response.body)
    rescue JSON::ParserError => e
      raise APIError, "Invalid JSON response: #{e.message}"
    rescue Net::OpenTimeout, Net::ReadTimeout => e
      raise APIError, "Request timeout: #{e.message}"
    rescue StandardError => e
      raise APIError, "Request failed: #{e.message}" unless e.is_a?(APIError)

      raise
    end

    # Execute multiple futures concurrently and wait for all to complete
    #
    # @param futures [Array<Future>] Array of futures to wait for
    # @param timeout [Numeric, nil] Maximum time to wait in seconds
    # @return [Array] Array of results in same order as input futures
    # @raise [StandardError] If any future raises an error
    #
    # @example
    #     futures = [
    #       UnAsync.execute_code("python", 'print(1)'),
    #       UnAsync.execute_code("python", 'print(2)'),
    #       UnAsync.execute_code("python", 'print(3)')
    #     ]
    #     results = UnAsync.all(futures)
    def all(futures, timeout: nil)
      futures.map { |f| f.value(timeout: timeout) }
    end

    # Execute multiple futures concurrently and return when first completes
    #
    # @param futures [Array<Future>] Array of futures
    # @param timeout [Numeric, nil] Maximum time to wait in seconds
    # @return [Object] Result of first completed future
    # @raise [StandardError] If the first completed future raised an error
    #
    # @example
    #     futures = [
    #       UnAsync.execute_code("python", 'import time; time.sleep(5); print("slow")'),
    #       UnAsync.execute_code("python", 'print("fast")')
    #     ]
    #     result = UnAsync.race(futures)  # Returns result of faster one
    def race(futures, timeout: nil)
      return nil if futures.empty?

      mutex = Mutex.new
      condition = ConditionVariable.new
      result = nil
      error = nil
      completed = false

      futures.each do |future|
        Thread.new do
          begin
            val = future.value
            mutex.synchronize do
              unless completed
                result = val
                completed = true
                condition.broadcast
              end
            end
          rescue StandardError => e
            mutex.synchronize do
              unless completed
                error = e
                completed = true
                condition.broadcast
              end
            end
          end
        end
      end

      mutex.synchronize do
        unless completed
          if timeout
            deadline = Time.now + timeout
            until completed
              remaining = deadline - Time.now
              raise Timeout::Error, 'Race timed out' if remaining <= 0

              condition.wait(mutex, remaining)
            end
          else
            condition.wait(mutex) until completed
          end
        end

        raise error if error

        result
      end
    end

    # ==========================================================================
    # Utility Functions (sync parity)
    # ==========================================================================

    SDK_VERSION = '4.4.0'

    # Last error message recorded by utility calls (e.g. health_check)
    attr_accessor :last_error_value

    # Get the SDK version string
    #
    # @return [String] Version string (e.g., "4.4.0")
    def version
      SDK_VERSION
    end

    # Check if the API is healthy and responding
    #
    # @return [Future<Boolean>] Future resolving to true if healthy, false otherwise
    #
    # @example
    #     puts 'API is healthy' if UnAsync.health_check.value
    def health_check
      Future.new do
        begin
          uri = URI("#{API_BASE}/health")
          http = Net::HTTP.new(uri.host, uri.port)
          http.use_ssl = (uri.scheme == 'https')
          http.open_timeout = 10
          http.read_timeout = 10
          response = http.request(Net::HTTP::Get.new(uri.request_uri))
          response.code == '200'
        rescue StandardError => e
          UnAsync.last_error_value = "Health check failed: #{e.message}"
          false
        end
      end
    end

    # Get the last error message
    #
    # @return [String, nil] Last error message or nil
    def last_error
      UnAsync.last_error_value
    end

    # Sign a message using HMAC-SHA256 (exposed for testing/debugging)
    #
    # @param secret_key [String] The secret key for signing
    # @param message [String] The message to sign
    # @return [String] 64-character lowercase hex string
    def hmac_sign(secret_key, message)
      OpenSSL::HMAC.hexdigest('SHA256', secret_key, message)
    end

    private

    # Seconds to wait after a 429: Retry-After / retry_after_s when known,
    # else exponential backoff from 2s; always capped at 60s
    def rate_limit_delay(err, attempt)
      hint = err.respond_to?(:retry_after) ? err.retry_after : nil
      delay = hint && hint.positive? ? hint : 2**[attempt, 6].min
      delay.clamp(1, 60)
    end

    # Language detection mapping (file extension -> language)
    # Mirrors clients/c/src/un.c detect_language_from_extension exactly
    LANGUAGE_MAP = {
      'py' => 'python',
      'js' => 'javascript',
      'mjs' => 'javascript',
      'cjs' => 'javascript',
      'ts' => 'typescript',
      'rb' => 'ruby',
      'php' => 'php',
      'pl' => 'perl',
      'pm' => 'perl',
      'raku' => 'raku',
      'rakumod' => 'raku',
      'p6' => 'raku',
      'pl6' => 'raku',
      'sh' => 'bash',
      'bash' => 'bash',
      'r' => 'r',
      'R' => 'r',
      'lua' => 'lua',
      'go' => 'go',
      'rs' => 'rust',
      'c' => 'c',
      'cpp' => 'cpp',
      'cc' => 'cpp',
      'cxx' => 'cpp',
      'java' => 'java',
      'kt' => 'kotlin',
      'kts' => 'kotlin',
      'm' => 'objc',
      'cs' => 'csharp',
      'fs' => 'fsharp',
      'fsx' => 'fsharp',
      'hs' => 'haskell',
      'ml' => 'ocaml',
      'clj' => 'clojure',
      'scm' => 'scheme',
      'ss' => 'scheme',
      'erl' => 'erlang',
      'ex' => 'elixir',
      'exs' => 'elixir',
      'jl' => 'julia',
      'd' => 'd',
      'nim' => 'nim',
      'zig' => 'zig',
      'v' => 'v',
      'cr' => 'crystal',
      'dart' => 'dart',
      'groovy' => 'groovy',
      'f' => 'fortran',
      'f90' => 'fortran',
      'f95' => 'fortran',
      'f03' => 'fortran',
      'f08' => 'fortran',
      'lisp' => 'commonlisp',
      'cl' => 'commonlisp',
      'lsp' => 'lumbda',
      'cob' => 'cobol',
      'cbl' => 'cobol',
      'tcl' => 'tcl',
      'awk' => 'awk',
      'pro' => 'prolog',
      'p' => 'prolog',
      '4th' => 'forth',
      'forth' => 'forth',
      'fth' => 'forth',
      'ps1' => 'powershell'
    }.freeze

    attr_writer :cli_account_index

    def cli_account_index
      @cli_account_index || -1
    end

    # Validate a single URL path segment (resource ID or filter type).
    # Rejects empty values, traversal ('..'), '/', '?', '#', whitespace, and control chars.
    def validate_path_segment(value, name = 'id')
      s = value.to_s
      if s.empty? || s == '.' || s == '..' || s !~ /\A[A-Za-z0-9._-]+\z/
        raise ArgumentError, "Invalid #{name}: must match ^[A-Za-z0-9._-]+$"
      end
      URI.encode_www_form_component(s)
    end

    # Get ~/.unsandbox directory path, creating if necessary
    #
    # @return [String] Path to unsandbox config directory
    def unsandbox_dir
      dir = File.join(Dir.home, '.unsandbox')
      FileUtils.mkdir_p(dir, mode: 0o700) unless Dir.exist?(dir)
      File.chmod(0o700, dir)
      dir
    end

    # Atomically write sensitive file contents with private permissions using an
    # unpredictable temp filename opened with O_CREAT|O_EXCL|O_NOFOLLOW.
    def write_file_atomic_0600(path, content, mode: 0o600)
      raise Errno::ELOOP, "Refusing to follow symlink: #{path}" if File.symlink?(path)

      dir = File.dirname(path)
      base = File.basename(path)
      tmp = File.join(dir, ".#{base}.#{SecureRandom.hex(16)}.tmp")
      flags = File::WRONLY | File::CREAT | File::EXCL
      flags |= File::NOFOLLOW if defined?(File::NOFOLLOW)
      begin
        File.open(tmp, flags, mode) do |f|
          f.chmod(mode)
          f.write(content)
          f.flush
        end
        raise Errno::ELOOP, "Refusing to follow symlink: #{path}" if File.symlink?(path)

        File.rename(tmp, path)
      rescue StandardError
        File.delete(tmp) if File.exist?(tmp)
        raise
      end
    end

    # Platform logs live on the portal (RequireLogAccess, partner keys), not the API host:
    # GET {PORTAL_BASE}/logs/{api|portal|pool/NODE|all}[/stream]. HMAC signs the path only.
    #
    # @return [String] "/logs/<source>" (+ "/stream")
    def logs_path(source, stream = false)
      raw = source.to_s
      return "/logs/all#{stream ? '/stream' : ''}" if raw.empty?

      parts = raw.split('/', -1)
      if parts.length == 1
        seg = validate_path_segment(parts[0], 'source')
        return "/logs/#{seg}#{stream ? '/stream' : ''}"
      elsif parts.length == 2 && parts[0] == 'pool'
        node = validate_path_segment(parts[1], 'pool node')
        return "/logs/pool/#{node}#{stream ? '/stream' : ''}"
      end

      raise ArgumentError, "Invalid log source '#{raw}'"
    end

    # @return [String] "?k=v&..." with values percent-encoded, empty ones omitted
    def logs_query(params)
      parts = params.reject { |_, v| v.nil? || v.to_s.empty? }.map do |k, v|
        "#{k}=#{v.to_s.b.gsub(/[^A-Za-z0-9\-_.~]/n) { |c| format('%%%02X', c.ord) }}"
      end
      parts.empty? ? '' : "?#{parts.join('&')}"
    end

    # Signed GET to the portal. Without a block returns the Net::HTTPResponse;
    # with a block yields the streaming response. Redirects are not followed.
    def portal_logs_get(path, query, public_key, secret_key, stream: false, &block)
      uri = URI.parse("#{PORTAL_BASE}#{path}#{query}")
      timestamp = Time.now.to_i
      http = Net::HTTP.new(uri.host, uri.port)
      http.use_ssl = (uri.scheme == 'https')
      http.open_timeout = 30
      http.read_timeout = stream ? 120 : REQUEST_TIMEOUT
      req = Net::HTTP::Get.new(uri.request_uri)
      req['Authorization'] = "Bearer #{public_key}"
      req['X-Timestamp'] = timestamp.to_s
      req['X-Signature'] = sign_request(secret_key, timestamp, 'GET', path)
      req['Accept'] = 'text/event-stream' if stream
      http.start { |h| block ? h.request(req, &block) : h.request(req) }
    end

    # Feed SSE text into buf; yields [source, line] per data event (comments yield nothing)
    def sse_feed(buf, chunk)
      buf << chunk
      while (idx = buf.index("\n"))
        line = buf.slice!(0..idx).chomp
        next unless line.start_with?('data: ')

        data = line[6..]
        next if data == ':keepalive'

        begin
          entry = JSON.parse(data)
          if entry.is_a?(Hash)
            yield entry['source'], entry['line'] if entry.key?('line')
          else
            yield nil, data
          end
        rescue JSON::ParserError
          yield nil, data
        end
      end
    end

    # Read a private file (credentials, cursor, cache, challenge) without
    # following symlinks. Raises Errno::ELOOP for a symlink, Errno::ENOENT /
    # Errno::EINVAL for a missing or non-regular file, and Errno::EINVAL when
    # our opened handle's dev/ino differ from lstat of our path (swapped).
    def read_private_nofollow(path)
      raise Errno::ELOOP, "Refusing to follow symlink: #{path}" if File.symlink?(path)
      raise Errno::ENOENT, path unless File.exist?(path)
      raise Errno::EINVAL, "Not a regular file: #{path}" unless File.file?(path)

      flags = File::RDONLY
      flags |= File::NOFOLLOW if defined?(File::NOFOLLOW)
      File.open(path, flags) do |f|
        st = f.stat
        lst = File.lstat(path)
        unless st.file? && lst.file? && st.dev == lst.dev && st.ino == lst.ino
          raise Errno::EINVAL, "File changed while opening: #{path}"
        end

        f.read
      end
    end

    # Load credentials from CSV file (public_key,secret_key per line)
    #
    # @param csv_path [String] Path to CSV file
    # @param account_index [Integer] Account index (0-based)
    # @return [Array<String>, nil] [public_key, secret_key] or nil if not found
    def load_credentials_from_csv(csv_path, account_index = 0)
      return nil unless File.exist?(csv_path)

      current_index = 0
      read_private_nofollow(csv_path).each_line do |line|
        line = line.strip
        next if line.empty? || line.start_with?('#')

        if current_index == account_index
          parts = line.split(',')
          return [parts[0].strip, parts[1].strip] if parts.length >= 2
        end
        current_index += 1
      end

      nil
    rescue StandardError
      nil
    end

    # Resolve credentials from 4-tier priority system
    #
    # Priority:
    #   1. Method arguments
    #   2. Environment variables
    #   3. ~/.unsandbox/accounts.csv
    #   4. ./accounts.csv
    #
    # @param public_key [String, nil] Explicit public key
    # @param secret_key [String, nil] Explicit secret key
    # @param account_index [Integer, nil] Account index for CSV files
    # @return [Array<String>] [public_key, secret_key]
    # @raise [CredentialsError] If no credentials found
    def resolve_credentials(public_key = nil, secret_key = nil, account_index = nil)
      # Tier 1: Method arguments
      return [public_key, secret_key] if public_key && secret_key

      # Resolve effective account_index: parameter takes precedence, then CLI-set value
      effective_index = account_index
      effective_index = UnAsync.cli_account_index if effective_index.nil?

      # Tier 2: Explicit account_index (--account N) -> load from CSV row N before env vars
      if effective_index && effective_index >= 0
        creds = load_credentials_from_csv(File.join(unsandbox_dir, 'accounts.csv'), effective_index)
        return creds if creds

        creds = load_credentials_from_csv('accounts.csv', effective_index)
        return creds if creds

        raise CredentialsError,
              "Account index #{effective_index} not found in #{File.join(unsandbox_dir, 'accounts.csv')} or ./accounts.csv"
      end

      # Tier 3: Environment variables
      env_pk = ENV['UNSANDBOX_PUBLIC_KEY']
      env_sk = ENV['UNSANDBOX_SECRET_KEY']
      return [env_pk, env_sk] if env_pk && env_sk

      # Tier 4: Default CSV lookup (UNSANDBOX_ACCOUNT env or row 0)
      default_index = ENV.fetch('UNSANDBOX_ACCOUNT', '0').to_i

      creds = load_credentials_from_csv(File.join(unsandbox_dir, 'accounts.csv'), default_index)
      return creds if creds

      creds = load_credentials_from_csv('accounts.csv', default_index)
      return creds if creds

      raise CredentialsError, <<~MSG
        No credentials found. Please provide via:
          1. Method arguments (public_key:, secret_key:)
          2. --account N flag (CSV row N)
          3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
          4. ~/.unsandbox/accounts.csv
          5. ./accounts.csv
      MSG
    end

    # Sign a request using HMAC-SHA256
    #
    # Message format: "timestamp:METHOD:path:body"
    #
    # @param secret_key [String] Secret key for signing
    # @param timestamp [Integer] Unix timestamp
    # @param method [String] HTTP method (GET, POST, DELETE)
    # @param path [String] API path
    # @param body [String, nil] Request body (JSON string)
    # @return [String] 64-character lowercase hex signature
    def sign_request(secret_key, timestamp, method, path, body = nil)
      body_str = body || ''
      # The server verifies against the path without its query string
      # (conn.request_path), so sign only the part before '?'.
      sign_path = path.split('?', 2).first
      message = "#{timestamp}:#{method}:#{sign_path}:#{body_str}"
      OpenSSL::HMAC.hexdigest('SHA256', secret_key, message)
    end

    # Make a synchronous authenticated HTTP request to the API
    # (Used internally by async methods running in threads)
    #
    # @param method [String] HTTP method (GET, POST, DELETE)
    # @param path [String] API path
    # @param public_key [String] API public key
    # @param secret_key [String] API secret key
    # @param data [Hash, nil] Request body data
    # @return [Hash] Parsed JSON response
    # @raise [APIError] If request fails
    def make_request_sync(method, path, public_key, secret_key, data = nil)
      uri = URI.parse("#{API_BASE}#{path}")
      timestamp = Time.now.to_i
      body = data ? JSON.generate(data) : ''

      signature = sign_request(secret_key, timestamp, method, path, data ? body : nil)

      http = Net::HTTP.new(uri.host, uri.port)
      http.use_ssl = (uri.scheme == 'https')
      http.open_timeout = REQUEST_TIMEOUT
      http.read_timeout = REQUEST_TIMEOUT

      headers = {
        'Authorization' => "Bearer #{public_key}",
        'X-Timestamp' => timestamp.to_s,
        'X-Signature' => signature,
        'Content-Type' => 'application/json'
      }

      response = case method
                 when 'GET'
                   http.get(uri.request_uri, headers)
                 when 'POST'
                   http.post(uri.request_uri, body, headers)
                 when 'PATCH'
                   http.patch(uri.request_uri, body, headers)
                 when 'PUT'
                   http.put(uri.request_uri, body, headers)
                 when 'DELETE'
                   req = Net::HTTP::Delete.new(uri.request_uri, headers)
                   req.body = body if data
                   http.request(req)
                 else
                   raise APIError, "Unsupported HTTP method: #{method}"
                 end

      unless response.is_a?(Net::HTTPSuccess)
        raise APIError.from_response(response)
      end

      JSON.parse(response.body)
    rescue JSON::ParserError => e
      raise APIError, "Invalid JSON response: #{e.message}"
    rescue Net::OpenTimeout, Net::ReadTimeout => e
      raise APIError, "Request timeout: #{e.message}"
    rescue StandardError => e
      raise APIError, "Request failed: #{e.message}" unless e.is_a?(APIError)

      raise
    end

    # Send one signed JSON request (Net::HTTP never follows redirects) and
    # return the raw response. extra_headers carries X-Sudo-* on a retry.
    def send_signed_request_sync(method, path, public_key, secret_key, data, extra_headers = {})
      uri = URI.parse("#{API_BASE}#{path}")
      timestamp = Time.now.to_i
      body = data ? JSON.generate(data) : ''
      signature = sign_request(secret_key, timestamp, method, path, data ? body : nil)

      http = Net::HTTP.new(uri.host, uri.port)
      http.use_ssl = (uri.scheme == 'https')
      http.open_timeout = REQUEST_TIMEOUT
      http.read_timeout = REQUEST_TIMEOUT

      headers = {
        'Authorization' => "Bearer #{public_key}",
        'X-Timestamp' => timestamp.to_s,
        'X-Signature' => signature,
        'Content-Type' => 'application/json'
      }.merge(extra_headers)

      case method
      when 'GET'
        http.get(uri.request_uri, headers)
      when 'POST'
        http.post(uri.request_uri, body, headers)
      when 'PATCH'
        http.patch(uri.request_uri, body, headers)
      when 'PUT'
        http.put(uri.request_uri, body, headers)
      when 'DELETE'
        req = Net::HTTP::Delete.new(uri.request_uri, headers)
        req.body = body if data
        http.request(req)
      else
        raise APIError, "Unsupported HTTP method: #{method}"
      end
    end

    # Make a synchronous authenticated request with sudo OTP challenge handling.
    #
    # If our server answers 428 (Precondition Required), read a one-time code
    # (prompting only on a terminal; a piped stdin may carry our code) and retry
    # once with fresh X-Timestamp/X-Signature plus X-Sudo-OTP/X-Sudo-Challenge.
    # Fails loudly (APIError 428) when no code is available on a non-TTY stdin.
    #
    # Used for destructive operations: service destroy/unlock, snapshot
    # delete/unlock, image delete/unlock.
    #
    # @return [Hash] Parsed JSON response
    # @raise [APIError] If request fails or is cancelled
    def make_request_with_sudo_sync(method, path, public_key, secret_key, data = nil)
      response = send_signed_request_sync(method, path, public_key, secret_key, data)

      if response.code.to_i == 428
        challenge_id = ''
        begin
          challenge_data = JSON.parse(response.body.to_s)
          challenge_id = challenge_data['challenge_id'].to_s if challenge_data.is_a?(Hash)
        rescue JSON::ParserError
          # No challenge id in body; retry with an empty one
        end

        $stderr.puts "\e[33mConfirmation required. Check your email for a one-time code.\e[0m"
        if $stdin.tty?
          $stderr.print 'Enter OTP: '
          $stderr.flush
        end
        otp = begin
          $stdin.gets&.strip
        rescue IOError, SystemCallError
          nil
        end
        if (otp.nil? || otp.empty?) && !$stdin.tty?
          raise APIError.new('Confirmation required: one-time code needed but stdin is not a terminal ' \
                             '(pipe our emailed code on stdin)', status_code: 428, response_body: response.body)
        end
        raise APIError.new('Operation cancelled', status_code: 428, response_body: response.body) if otp.nil? || otp.empty?

        response = send_signed_request_sync(method, path, public_key, secret_key, data,
                                            'X-Sudo-OTP' => otp, 'X-Sudo-Challenge' => challenge_id)
      end

      raise APIError.from_response(response) unless response.is_a?(Net::HTTPSuccess)

      body = response.body.to_s
      body.strip.empty? ? {} : JSON.parse(body)
    rescue JSON::ParserError => e
      raise APIError, "Invalid JSON response: #{e.message}"
    rescue Net::OpenTimeout, Net::ReadTimeout => e
      raise APIError, "Request timeout: #{e.message}"
    rescue StandardError => e
      raise APIError, "Request failed: #{e.message}" unless e.is_a?(APIError)

      raise
    end

    # Make a synchronous authenticated HTTP request with text/plain content type
    #
    # @param method [String] HTTP method (PUT)
    # @param path [String] API path
    # @param public_key [String] API public key
    # @param secret_key [String] API secret key
    # @param body [String] Plain text request body
    # @return [Hash] Parsed JSON response
    # @raise [APIError] If request fails
    def make_request_text_sync(method, path, public_key, secret_key, body)
      uri = URI.parse("#{API_BASE}#{path}")
      timestamp = Time.now.to_i

      signature = sign_request(secret_key, timestamp, method, path, body)

      http = Net::HTTP.new(uri.host, uri.port)
      http.use_ssl = (uri.scheme == 'https')
      http.open_timeout = REQUEST_TIMEOUT
      http.read_timeout = REQUEST_TIMEOUT

      headers = {
        'Authorization' => "Bearer #{public_key}",
        'X-Timestamp' => timestamp.to_s,
        'X-Signature' => signature,
        'Content-Type' => 'text/plain'
      }

      response = case method
                 when 'PUT'
                   http.put(uri.request_uri, body, headers)
                 else
                   raise APIError, "Unsupported HTTP method for text: #{method}"
                 end

      unless response.is_a?(Net::HTTPSuccess)
        raise APIError.from_response(response)
      end

      JSON.parse(response.body)
    rescue JSON::ParserError => e
      raise APIError, "Invalid JSON response: #{e.message}"
    rescue Net::OpenTimeout, Net::ReadTimeout => e
      raise APIError, "Request timeout: #{e.message}"
    rescue StandardError => e
      raise APIError, "Request failed: #{e.message}" unless e.is_a?(APIError)

      raise
    end

    # Wait for job completion synchronously (used internally)
    #
    # @param job_id [String] Job ID
    # @param public_key [String] API public key
    # @param secret_key [String] API secret key
    # @param timeout [Integer] Maximum wait time in seconds
    # @return [Hash] Final job result
    # @raise [APIError] If timeout reached
    def wait_for_job_sync(job_id, public_key, secret_key, timeout = 3600)
      jid = validate_path_segment(job_id, 'job_id')
      poll_count = 0
      rate_limited = 0
      start_time = Time.now

      loop do
        # Check timeout
        elapsed = Time.now - start_time
        raise APIError, "Job wait timeout after #{timeout} seconds" if elapsed > timeout

        # Sleep before polling
        delay_idx = [poll_count, POLL_DELAYS_MS.length - 1].min
        sleep(POLL_DELAYS_MS[delay_idx] / 1000.0)
        poll_count += 1

        begin
          response = make_request_sync('GET', "/jobs/#{jid}", public_key, secret_key)
        rescue APIError => e
          raise unless e.rate_limited?

          rate_limited += 1
          raise if rate_limited > MAX_RATE_LIMIT_RETRIES

          sleep(rate_limit_delay(e, rate_limited))
          next
        end
        rate_limited = 0
        status = response['status']

        if %w[completed failed timeout cancelled].include?(status)
          # Terminal jobs may nest stdout/stderr/exit_code under "result":
          # flatten it, keeping top-level status/job_id.
          if !response.key?('stdout') && response['result'].is_a?(Hash)
            nested = response['result'].reject { |k, _| %w[status job_id].include?(k.to_s) }
            response = response.merge(nested)
          end
          return response
        end

        # Still running, continue polling
      end
    end

    # Get path to languages cache file
    #
    # @return [String] Path to languages.json
    def languages_cache_path
      File.join(unsandbox_dir, 'languages.json')
    end

    # Load languages from cache if valid (< 1 hour old)
    #
    # @return [Array<String>, nil] Cached languages or nil if cache invalid/missing
    def load_languages_cache
      cache_path = languages_cache_path
      return nil unless File.exist?(cache_path)

      # Check if cache is fresh
      age_seconds = Time.now - File.mtime(cache_path)
      return nil if age_seconds >= LANGUAGES_CACHE_TTL

      data = JSON.parse(read_private_nofollow(cache_path))
      data['languages']
    rescue StandardError
      nil
    end

    # Save languages to cache
    #
    # @param languages [Array<String>] Languages to cache
    # @return [void]
    def save_languages_cache(languages)
      cache_path = languages_cache_path
      # Refuses symlinks; random O_EXCL 0600 temp + atomic rename
      write_file_atomic_0600(cache_path, JSON.generate({
                                                         languages: languages,
                                                         timestamp: Time.now.to_i
                                                       }))
    rescue StandardError
      # Cache failures are non-fatal
      nil
    end
  end

  # ============================================================================
  # CLI Implementation
  # ============================================================================

  # Exit codes
  EXIT_SUCCESS = 0
  EXIT_ERROR = 1
  EXIT_INVALID_ARGS = 2
  EXIT_AUTH_ERROR = 3
  EXIT_API_ERROR = 4
  EXIT_TIMEOUT = 5

  class << self
    # Main CLI entry point
    def cli_main
      # Global options
      options = {
        shell: nil,
        env: [],
        files: [],
        file_paths: [],
        public_key: nil,
        secret_key: nil,
        account_index: -1,
        network: 'zerotrust',
        network_set: false,
        vcpu: 1,
        vcpu_set: false,
        yes: false,
        artifacts: false,
        output: nil
      }

      # --account N / --account=N is global: extract and remove from ARGV before
      # subcommand dispatch so `--account 1 key` dispatches to `key` cleanly.
      cli_extract_account(options)
      UnAsync.cli_account_index = options[:account_index]

      # --os OS / --os=OS is global: take it out of ARGV before dispatch,
      # validate it before any credentials or HTTP request.
      cli_extract_os(options)

      # Check for subcommands first
      if ARGV.empty?
        cli_show_help
        exit(EXIT_INVALID_ARGS)
      end

      case ARGV[0]
      when 'session'
        ARGV.shift
        cli_session(options)
      when 'service'
        ARGV.shift
        cli_service(options)
      when 'snapshot'
        ARGV.shift
        cli_snapshot(options)
      when 'image'
        ARGV.shift
        cli_image(options)
      when 'key'
        ARGV.shift
        cli_key(options)
      when 'languages'
        ARGV.shift
        cli_languages(options)
      when 'paas'
        ARGV.shift
        exit(cli_paas(ARGV.dup))
      when '-h', '--help', 'help'
        cli_show_help
        exit(EXIT_SUCCESS)
      else
        cli_execute(options)
      end
    rescue CredentialsError => e
      $stderr.puts "Error: #{e.message}"
      exit(EXIT_AUTH_ERROR)
    rescue APIError => e
      e.cli_lines.each { |l| $stderr.puts l }
      exit(EXIT_API_ERROR)
    rescue OptionParser::InvalidOption, OptionParser::MissingArgument, ArgumentError => e
      $stderr.puts "Error: #{e.message}"
      exit(EXIT_INVALID_ARGS)
    rescue Interrupt
      $stderr.puts "\nInterrupted"
      exit(EXIT_ERROR)
    end

    private

    # Parse and validate comma-separated CLI --ports values (each integer 1..65535).
    def parse_cli_ports(v)
      parts = v.to_s.split(',', -1).map(&:strip)
      if parts.empty? || parts.any?(&:empty?)
        $stderr.puts "Error: invalid port in '#{v}' (must be integer 1-65535)"
        exit(EXIT_INVALID_ARGS)
      end
      parts.map do |p|
        unless p =~ /\A[0-9]+\z/
          $stderr.puts "Error: invalid port '#{p}' (must be integer 1-65535)"
          exit(EXIT_INVALID_ARGS)
        end
        n = Integer(p, 10)
        unless (1..65_535).cover?(n)
          $stderr.puts "Error: invalid port '#{p}' (must be integer 1-65535)"
          exit(EXIT_INVALID_ARGS)
        end
        n
      rescue ArgumentError
        $stderr.puts "Error: invalid port '#{p}' (must be integer 1-65535)"
        exit(EXIT_INVALID_ARGS)
      end
    end

    # Remove --account N / --account=N from ARGV into options[:account_index].
    # Exits with an error on a missing or invalid value.
    def cli_extract_account(options)
      i = 0
      while i < ARGV.length
        arg = ARGV[i]
        break if arg == '--'

        if arg == '--account'
          if i + 1 >= ARGV.length
            $stderr.puts 'Error: --account requires a non-negative integer value'
            exit(EXIT_INVALID_ARGS)
          end
          value = ARGV[i + 1]
          ARGV.slice!(i, 2)
        elsif arg.start_with?('--account=')
          value = arg.sub('--account=', '')
          ARGV.slice!(i, 1)
        else
          i += 1
          next
        end
        unless value =~ /\A\d+\z/
          $stderr.puts "Error: invalid --account '#{value}' (expected non-negative integer)"
          exit(EXIT_INVALID_ARGS)
        end
        options[:account_index] = value.to_i
      end
    end

    # Remove --os OS / --os=OS from ARGV into options[:os] (normalized).
    # Exits with an error on a missing or invalid value.
    def cli_extract_os(options)
      i = 0
      while i < ARGV.length
        arg = ARGV[i]
        break if arg == '--'

        if arg == '--os'
          if i + 1 >= ARGV.length
            $stderr.puts 'Error: --os requires a value: linux or freebsd'
            exit(EXIT_INVALID_ARGS)
          end
          value = ARGV[i + 1]
          ARGV.slice!(i, 2)
        elsif arg.start_with?('--os=')
          value = arg.sub('--os=', '')
          ARGV.slice!(i, 1)
        else
          i += 1
          next
        end
        begin
          options[:os] = normalize_os(value)
        rescue ArgumentError
          $stderr.puts "Error: invalid --os '#{value}' (expected linux or freebsd)"
          exit(EXIT_INVALID_ARGS)
        end
      end
    end

    # Show main help
    def cli_show_help
      puts <<~HELP
        unsandbox.com Ruby SDK (Async) - Secure Code Execution

        Usage:
          ruby un_async.rb [options] <source_file>      Execute code file
          ruby un_async.rb [options] -s LANG 'code'     Execute inline code
          ruby un_async.rb session [options]            Manage sessions
          ruby un_async.rb service [options]            Manage services
          ruby un_async.rb snapshot [options]           Manage snapshots
          ruby un_async.rb image [options]              Manage images
          ruby un_async.rb key                          Check API key
          ruby un_async.rb key --buy-credit             Buy credit in browser
          ruby un_async.rb key --rotate [--otp CODE]    Rotate key secret (sudo OTP)
          ruby un_async.rb paas logs [options]          Platform logs (partner keys; -h for options)
          ruby un_async.rb languages [--json]           List available languages

        Global Options:
          -s, --shell LANG       Language for inline code
          -e, --env KEY=VAL      Set environment variable (can repeat)
          -f, --file FILE        Add input file to /tmp/
          -F, --file-path FILE   Add input file with path preserved
          -a, --artifacts        Return compiled artifacts
          -o, --output DIR       Output directory for artifacts
          -p, --public-key KEY   API public key
          -k, --secret-key KEY   API secret key
              --account N        Use accounts.csv row N (overrides env vars)
          -n, --network MODE     Network mode: zerotrust or semitrusted
              --os OS            Target OS: linux (default) or freebsd (execute, session, service)
          -v, --vcpu N           vCPU count (1-8)
          -y, --yes              Skip confirmation prompts
          -h, --help             Show this help

        Examples:
          ruby un_async.rb script.py
          ruby un_async.rb -s python 'print("hello")'
          ruby un_async.rb -n semitrusted crawler.py
          ruby un_async.rb session --list
          ruby un_async.rb image --list
          ruby un_async.rb service --name web --ports 80 --bootstrap "python -m http.server 80"
      HELP
    end

    PAAS_LOGS_HELP = <<~HELP
      Usage: un_async.rb paas logs [options]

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

    # Cursor file path (+override+ when given), or nil when no home directory
    # can be determined (an empty HOME must never resolve to
    # '/.unsandbox/paas_log_cursor').
    def log_cursor_path(override = nil)
      return override unless override.nil? || override.empty?

      home = ENV['HOME']
      if home.nil? || home.empty?
        home = begin
          Dir.home
        rescue StandardError
          nil
        end
      end
      return nil if home.nil? || home.empty?

      File.join(home, '.unsandbox', 'paas_log_cursor')
    end

    # Read cursor file +path+ as a since= window, or nil. Refuses symlinks
    # (treated as no cursor).
    def read_log_cursor(path = log_cursor_path)
      return nil if path.nil? || path.empty?

      ts = read_private_nofollow(path).strip.to_i
      return nil unless ts.positive?

      "#{[Time.now.to_i - ts, 5].max}s"
    rescue StandardError
      nil
    end

    # Record now in cursor file +path+. ~/.unsandbox is created 0700 only for
    # our default path; the parent of a user-specified --cursor-file is never
    # created or chmodded.
    def write_log_cursor(path = log_cursor_path, default_path: true)
      return nil if path.nil? || path.empty?

      FileUtils.mkdir_p(File.dirname(path), mode: 0o700) if default_path
      # Refuses symlinks; random O_EXCL 0600 temp + atomic rename
      write_file_atomic_0600(path, "#{Time.now.to_i}\n")
    rescue StandardError
      nil
    end

    def http_error_text(code, body, retry_after_header = nil)
      e = APIError.from_http(code, body, retry_after_header: retry_after_header)
      return e.cli_lines.join("\n") if e.credit_required? || e.rate_limited?

      "Error: HTTP #{code}" + (e.api_message == "HTTP #{code.to_i}" ? '' : " — #{e.api_message}")
    end

    # `un paas logs` - mirrors the C client's flags, output and exit codes
    def cli_paas(args)
      if args.empty?
        $stderr.puts "Usage: un_async.rb paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs"
        return 1
      end
      unless args[0] == 'logs'
        $stderr.puts "Error: Unknown paas command '#{args[0]}'"
        return 1
      end
      source = 'all'
      lines = 100
      since = grep = level = pk = sk = account = cursor_file = nil
      follow = as_json = false
      a = args[1..]
      i = 0
      while i < a.length
        x = a[i]
        has = i + 1 < a.length
        case x
        when '-p' then (pk = a[i += 1]) if has
        when '-k' then (sk = a[i += 1]) if has
        when '--account'
          unless has
            $stderr.puts 'Error: --account requires a non-negative integer value'
            return 1
          end
          v = a[i += 1].to_s
          unless v =~ /\A[0-9]+\z/
            $stderr.puts "Error: invalid --account '#{v}' (expected non-negative integer)"
            return 1
          end
          account = v.to_i
        when /\A--account=(.*)\z/m
          v = Regexp.last_match(1)
          unless v =~ /\A[0-9]+\z/
            $stderr.puts "Error: invalid --account '#{v}' (expected non-negative integer)"
            return 1
          end
          account = v.to_i
        when '--source' then (source = a[i += 1]) if has
        when '--all' then source = 'all'
        when '--api' then source = 'api'
        when '--portal' then source = 'portal'
        when '--pool' then (source = "pool/#{a[i += 1]}") if has
        when '--lines', '-n' then (lines = a[i += 1].to_i.clamp(1, 10_000)) if has
        when '--since' then (since = a[i += 1]) if has
        when '--grep' then (grep = a[i += 1]) if has
        when '--level', '-l' then (level = a[i += 1]) if has
        when '--follow', '-f' then follow = true
        when '--json' then as_json = true
        when '--cursor-file'
          if has
            v = a[i += 1].to_s
            cursor_file = File.absolute_path(v) unless v.empty?
          end
        when /\A--cursor-file=(.+)\z/m then cursor_file = File.absolute_path(Regexp.last_match(1))
        when '-h', '--help'
          $stderr.puts PAAS_LOGS_HELP
          return 0
        end
        i += 1
      end
      begin
        public_key, secret_key = resolve_credentials(pk, sk, account)
      rescue CredentialsError => e
        $stderr.puts "Error: #{e.message}"
        return 1
      end
      cursor_default = cursor_file.nil?
      cursor_path = cursor_default ? log_cursor_path : cursor_file
      since ||= read_log_cursor(cursor_path) || '5m'
      if follow
        return paas_logs_follow(source, grep, level, public_key, secret_key,
                                cursor_path: cursor_path, cursor_default: cursor_default)
      end

      begin
        response = portal_logs_get(logs_path(source), logs_query(lines: lines, since: since, grep: grep, level: level),
                                   public_key, secret_key)
      rescue StandardError => e
        $stderr.puts "Error: Network error fetching logs: #{e.message}"
        return 1
      end
      unless response.code.to_i == 200
        $stderr.puts http_error_text(response.code, response.body, response['Retry-After'])
        return 1
      end
      write_log_cursor(cursor_path, default_path: cursor_default)
      if as_json
        puts response.body
        return 0
      end
      entries = begin
        JSON.parse(response.body)['lines']
      rescue StandardError
        nil
      end
      unless entries.is_a?(Array)
        $stderr.puts 'Error: Invalid response format'
        return 1
      end
      entries.each do |e|
        if e.is_a?(Hash)
          puts(e['source'].nil? ? e['line'].to_s : format('%-12s %s', e['source'], e['line']))
        else
          puts e
        end
      end
      0
    end

    def paas_logs_follow(source, grep, level, public_key, secret_key, cursor_path: log_cursor_path,
                         cursor_default: true)
      $stderr.puts "Streaming #{source} logs... (Ctrl+C to stop)"
      path = logs_path(source, true)
      delay = 2
      last_recv = nil
      reconnect = false
      rate_limited = 0
      loop do
        since = reconnect && last_recv ? "#{[(Time.now - last_recv).to_i + 5, 10].max}s" : nil
        connected = Time.now
        status = nil
        body = nil
        retry_after_header = nil
        begin
          # fresh signature each connection (timestamps expire)
          portal_logs_get(path, logs_query(grep: grep, level: level, since: since), public_key, secret_key,
                          stream: true) do |response|
            status = response.code.to_i
            if status == 200
              buf = +''
              response.read_body do |chunk|
                sse_feed(buf, chunk) do |src, line|
                  puts(src.nil? ? line.to_s : format('%-12s %s', src, line))
                  $stdout.flush
                  last_recv = Time.now
                end
              end
            else
              retry_after_header = response['Retry-After']
              body = response.read_body
            end
          end
        rescue Interrupt
          write_log_cursor(cursor_path, default_path: cursor_default)
          return 0
        rescue StandardError
          nil # dropped connection: reconnect silently
        end
        if status == 401
          $stderr.puts "Error: HTTP #{status} (auth failed)"
          return 1
        end
        if status == 429
          rate_limited += 1
          if rate_limited > MAX_RATE_LIMIT_RETRIES
            $stderr.puts http_error_text(status, body, retry_after_header)
            return 1
          end
          sleep rate_limit_delay(APIError.from_http(status, body, retry_after_header: retry_after_header), rate_limited)
          reconnect = true
          next
        end
        rate_limited = 0
        # 403 may mean credit required (show top-up link) or a real denial:
        # either way surface our API's message, not a hardcoded label
        if status && status != 200 && status < 500
          $stderr.puts http_error_text(status, body, retry_after_header)
          return 1
        end
        delay = 2 if Time.now - connected > 30
        sleep delay
        delay = [delay * 2, 30].min
        reconnect = true
      end
    rescue Interrupt
      # Ctrl+C anywhere (streaming, 429 backoff, reconnect sleep): save cursor, exit cleanly
      write_log_cursor(cursor_path, default_path: cursor_default)
      0
    end

    # Parse global options from ARGV
    def parse_global_options(options)
      OptionParser.new do |opts|
        opts.on('-s', '--shell LANG', 'Language for inline code') do |v|
          options[:shell] = v
        end
        opts.on('-e', '--env KEY=VAL', 'Set environment variable') do |v|
          options[:env] << v
        end
        opts.on('-f', '--file FILE', 'Add input file to /tmp/') do |v|
          options[:files] << v
        end
        opts.on('-F', '--file-path FILE', 'Add input file with path preserved') do |v|
          options[:file_paths] << v
        end
        opts.on('-a', '--artifacts', 'Return compiled artifacts') do
          options[:artifacts] = true
        end
        opts.on('-o', '--output DIR', 'Output directory for artifacts') do |v|
          options[:output] = v
        end
        opts.on('-p', '--public-key KEY', 'API public key') do |v|
          options[:public_key] = v
        end
        opts.on('-k', '--secret-key KEY', 'API secret key') do |v|
          options[:secret_key] = v
        end
        opts.on('-n', '--network MODE', 'Network mode') do |v|
          options[:network] = v
          options[:network_set] = true
        end
        opts.on('-v', '--vcpu N', Integer, 'vCPU count (1-8)') do |v|
          unless v.between?(1, 8)
            $stderr.puts "Error: invalid --vcpu '#{v}' (expected integer 1-8)"
            exit(EXIT_INVALID_ARGS)
          end
          options[:vcpu] = v
          options[:vcpu_set] = true
        end
        opts.on('-y', '--yes', 'Skip confirmation prompts') do
          options[:yes] = true
        end
        opts.on('-h', '--help', 'Show help') do
          yield if block_given?
          exit(EXIT_SUCCESS)
        end
      end
    end

    # Execute code command
    # Strict basename check for a server-supplied artifact filename: non-empty,
    # <= 255 bytes, not '.'/'..', no leading '-', no '/' or '\\', and no
    # NUL/control bytes (< 0x20) or DEL (0x7F).
    def safe_artifact_filename?(name)
      return false unless name.is_a?(String) && !name.empty?
      return false if name == '.' || name == '..' || name.start_with?('-')

      bytes = name.b
      return false if bytes.bytesize > 255

      bytes.each_byte.none? { |b| b == 0x2F || b == 0x5C || b < 0x20 || b == 0x7F }
    end

    # Write execute-response artifacts into out_dir (created 0700 if missing).
    # Unsafe filenames are skipped with a warning, a symlink at our target path
    # is refused, and each file goes to an O_EXCL|O_NOFOLLOW temp file that is
    # then renamed into place. Returns our count of artifacts not saved.
    def save_artifacts(artifacts, out_dir)
      return 0 unless artifacts.is_a?(Array) && !artifacts.empty?

      dir = out_dir.nil? || out_dir.to_s.empty? ? '.' : out_dir.to_s
      if File.exist?(dir)
        unless File.directory?(dir)
          $stderr.puts "Error: artifact output path is not a directory: #{dir}"
          return artifacts.length
        end
      else
        begin
          FileUtils.mkdir_p(dir, mode: 0o700)
        rescue SystemCallError => e
          $stderr.puts "Error: cannot create artifact directory #{dir}: #{e.message}"
          return artifacts.length
        end
      end

      nofollow = defined?(File::NOFOLLOW) ? File::NOFOLLOW : 0
      failures = 0
      artifacts.each do |artifact|
        filename = artifact.is_a?(Hash) ? artifact['filename'] : nil
        unless safe_artifact_filename?(filename)
          $stderr.puts "Warning: skipping artifact with unsafe filename #{filename.inspect}"
          failures += 1
          next
        end
        encoded = artifact['content_base64']
        encoded = artifact['content'] unless encoded.is_a?(String)
        unless encoded.is_a?(String)
          $stderr.puts "Warning: skipping artifact #{filename.inspect} with no content"
          failures += 1
          next
        end

        target = File.join(dir, filename)
        tmp = File.join(dir, ".un-artifact.#{SecureRandom.hex(8)}.tmp")
        begin
          raise IOError, 'refusing to write through symlink' if File.symlink?(target)

          File.open(tmp, File::WRONLY | File::CREAT | File::EXCL | nofollow | File::BINARY, 0o700) do |f|
            f.write(encoded.unpack1('m'))
            f.flush
            f.fsync
          end
          File.chmod(0o700, tmp)
          File.rename(tmp, target)
          $stderr.puts "Saved: #{target}"
        rescue SystemCallError, IOError => e
          begin
            File.unlink(tmp) if File.exist?(tmp)
          rescue SystemCallError
            nil
          end
          $stderr.puts "Error: could not write artifact #{target}: #{e.message}"
          failures += 1
        end
      end
      failures
    end

    def cli_execute(options)
      parser = parse_global_options(options) do
        cli_show_help
      end
      parser.parse!(ARGV)

      if ARGV.empty?
        $stderr.puts 'Error: No source file or code provided'
        exit(EXIT_INVALID_ARGS)
      end

      code = nil
      language = nil

      if options[:shell]
        # Inline code mode: -s LANG 'code'
        language = options[:shell]
        code = ARGV.join(' ')
      else
        # File mode: script.py
        filename = ARGV[0]
        unless File.exist?(filename)
          $stderr.puts "Error: File not found: #{filename}"
          exit(EXIT_INVALID_ARGS)
        end
        code = File.read(filename)
        language = detect_language(filename)
        unless language
          $stderr.puts "Error: Cannot detect language for: #{filename}"
          $stderr.puts 'Use -s/--shell to specify language'
          exit(EXIT_INVALID_ARGS)
        end
      end

      # Execute the code (async call, await result). -a requests artifacts;
      # -o DIR implies -a.
      want_artifacts = options[:artifacts] || options[:output]
      extras = cli_execute_extras(options)
      result = if want_artifacts
                 pk, sk = resolve_credentials(options[:public_key], options[:secret_key])
                 data = with_os({ language: language, code: code, return_artifact: true }, options[:os])
                 apply_execute_extras(data, **extras)
                 response = make_request_sync('POST', '/execute', pk, sk, data)
                 if response['job_id'] &&
                    ((!response.key?('stdout') && !%w[completed failed timeout cancelled].include?(response['status'])) ||
                     %w[pending running queued].include?(response['status']))
                   wait_for_job_sync(response['job_id'], pk, sk)
                 else
                   response
                 end
               else
                 execute_code(
                   language,
                   code,
                   public_key: options[:public_key],
                   secret_key: options[:secret_key],
                   os: options[:os],
                   **extras
                 ).value
               end

      # Output results
      cli_print_execute_result(result)

      failures = want_artifacts ? save_artifacts(result['artifacts'], options[:output]) : 0
      exit(1) if failures.positive?

      # Propagate the remote exit code (clamped to 1..255 so e.g. 256 never
      # wraps to a false success); a failed/timed-out/cancelled job never exits 0.
      rc = result['exit_code'].to_i
      exit(1) if rc.zero? && %w[failed timeout cancelled].include?(result['status'])
      exit(rc.between?(1, 255) ? rc : 1) if rc != 0
    end

    # Build env / input_files / network_mode / vcpu for POST /execute from
    # CLI options: -e KEY=VAL, -f FILE (basename in /tmp/), -F FILE (path
    # preserved), -n MODE, -v N.
    def cli_execute_extras(options)
      env = {}
      (options[:env] || []).each do |pair|
        key, value = pair.split('=', 2)
        if key.nil? || key.empty? || value.nil?
          $stderr.puts "Error: invalid --env '#{pair}' (expected KEY=VALUE)"
          exit(EXIT_INVALID_ARGS)
        end
        env[key] = value
      end

      input_files = []
      [[options[:files] || [], true], [options[:file_paths] || [], false]].each do |paths, basename_only|
        paths.each do |fpath|
          unless File.file?(fpath)
            $stderr.puts "Error: File not found: #{fpath}"
            exit(EXIT_INVALID_ARGS)
          end
          input_files << {
            filename: basename_only ? File.basename(fpath) : fpath,
            content: [File.binread(fpath)].pack('m0')
          }
        end
      end

      {
        env: env.empty? ? nil : env,
        input_files: input_files.empty? ? nil : input_files,
        network_mode: options[:network],
        vcpu: options[:vcpu]
      }
    end

    # Print execution result
    def cli_print_execute_result(result)
      puts result['stdout'] if result['stdout'] && !result['stdout'].empty?
      $stderr.puts result['stderr'] if result['stderr'] && !result['stderr'].empty?
      puts '---'
      puts "Exit code: #{result['exit_code'] || 0}"
      if result['execution_time_ms']
        puts "Execution time: #{result['execution_time_ms']}ms"
      end
    end

    # Session subcommand
    def cli_session(options)
      session_opts = {
        list: false,
        attach: nil,
        kill: nil,
        freeze: nil,
        unfreeze: nil,
        boost: nil,
        unboost: nil,
        snapshot: nil,
        snapshot_name: nil,
        hot: false,
        tmux: false,
        screen: false,
        shell: 'bash',
        audit: false
      }

      parser = parse_global_options(options) do
        cli_session_help
      end

      parser.on('-l', '--list', 'List active sessions') do
        session_opts[:list] = true
      end
      parser.on('--attach ID', 'Reconnect to existing session') do |v|
        session_opts[:attach] = v
      end
      parser.on('--kill ID', 'Terminate a session') do |v|
        session_opts[:kill] = v
      end
      parser.on('--freeze ID', 'Pause session') do |v|
        session_opts[:freeze] = v
      end
      parser.on('--unfreeze ID', 'Resume session') do |v|
        session_opts[:unfreeze] = v
      end
      parser.on('--boost ID', 'Add vCPUs/RAM') do |v|
        session_opts[:boost] = v
      end
      parser.on('--unboost ID', 'Remove boost') do |v|
        session_opts[:unboost] = v
      end
      parser.on('--snapshot ID', 'Create snapshot') do |v|
        session_opts[:snapshot] = v
      end
      parser.on('--snapshot-name NAME', 'Name for snapshot') do |v|
        session_opts[:snapshot_name] = v
      end
      parser.on('--hot', 'Live snapshot (no freeze)') do
        session_opts[:hot] = true
      end
      parser.on('--tmux', 'Enable persistence with tmux') do
        session_opts[:tmux] = true
      end
      parser.on('--screen', 'Enable persistence with screen') do
        session_opts[:screen] = true
      end
      parser.on('--shell SHELL', 'Shell/REPL to use') do |v|
        session_opts[:shell] = v
      end
      parser.on('--audit', 'Record session') do
        session_opts[:audit] = true
      end

      parser.parse!(ARGV)

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }

      if session_opts[:list]
        sessions = list_sessions(**creds).value
        cli_print_sessions_table(sessions)
      elsif session_opts[:kill]
        delete_session(session_opts[:kill], **creds).value
        puts "Session #{session_opts[:kill]} terminated"
      elsif session_opts[:freeze]
        freeze_session(session_opts[:freeze], **creds).value
        puts "Session #{session_opts[:freeze]} frozen"
      elsif session_opts[:unfreeze]
        unfreeze_session(session_opts[:unfreeze], **creds).value
        puts "Session #{session_opts[:unfreeze]} unfrozen"
      elsif session_opts[:boost]
        boost_vcpu = options[:vcpu_set] ? options[:vcpu] : nil
        boost_session(session_opts[:boost], vcpu: boost_vcpu, **creds).value
        puts "Session #{session_opts[:boost]} boosted"
      elsif session_opts[:unboost]
        unboost_session(session_opts[:unboost], **creds).value
        puts "Session #{session_opts[:unboost]} unboosted"
      elsif session_opts[:snapshot]
        snapshot_id = session_snapshot(
          session_opts[:snapshot],
          name: session_opts[:snapshot_name],
          ephemeral: session_opts[:hot],
          **creds
        ).value
        puts "Snapshot created: #{snapshot_id}"
      elsif session_opts[:attach]
        # Attach to existing session - show info
        session = get_session(session_opts[:attach], **creds).value
        puts "Session: #{session['id']}"
        puts "Status: #{session['status']}"
        puts "WebSocket URL: #{session['websocket_url']}" if session['websocket_url']
        puts "\nNote: Use a WebSocket client to connect interactively"
      else
        # Create new session
        multiplexer = nil
        multiplexer = 'tmux' if session_opts[:tmux]
        multiplexer = 'screen' if session_opts[:screen]

        session_input_files = []
        (options[:files] || []).each do |fpath|
          session_input_files << {
            filename: File.basename(fpath),
            content: [File.binread(fpath)].pack('m0')
          }
        end
        (options[:file_paths] || []).each do |fpath|
          session_input_files << {
            filename: fpath,
            content: [File.binread(fpath)].pack('m0')
          }
        end
        session_input_files = nil if session_input_files.empty?

        result = create_session(
          session_opts[:shell],
          network_mode: options[:network],
          vcpu: options[:vcpu],
          multiplexer: multiplexer,
          os: options[:os],
          audit: session_opts[:audit],
          input_files: session_input_files,
          **creds
        ).value
        puts "Session created: #{result['session_id']}"
        puts "Container: #{result['container_name']}" if result['container_name']
        puts "WebSocket URL: #{result['websocket_url']}" if result['websocket_url']
        puts "\nNote: Use a WebSocket client to connect interactively"
      end
    end

    # Print sessions table
    def cli_print_sessions_table(sessions)
      if sessions.empty?
        puts 'No active sessions'
        return
      end

      # Header
      puts format('%-38s %-20s %-10s %-20s', 'ID', 'NAME', 'STATUS', 'CREATED')
      sessions.each do |s|
        puts format('%-38s %-20s %-10s %-20s',
                    s['id'] || s['session_id'] || '-',
                    s['name'] || '-',
                    s['status'] || s['state'] || '-',
                    s['created_at'] || '-')
      end
    end

    # Session help
    def cli_session_help
      puts <<~HELP
        Session Management

        Usage:
          ruby un_async.rb session [options]

        Options:
          --shell SHELL          Shell/REPL to use (default: bash)
          -l, --list             List active sessions
          --attach ID            Reconnect to existing session
          --kill ID              Terminate a session
          --freeze ID            Pause session
          --unfreeze ID          Resume session
          --boost ID             Add vCPUs/RAM
          --unboost ID           Remove boost
          --tmux                 Enable persistence with tmux
          --screen               Enable persistence with screen
          --snapshot ID          Create snapshot
          --snapshot-name NAME   Name for snapshot
          --hot                  Live snapshot (no freeze)
          --audit                Record session

        Examples:
          ruby un_async.rb session                          # New bash session
          ruby un_async.rb session --shell python3          # Python REPL
          ruby un_async.rb session --tmux                   # Persistent session
          ruby un_async.rb session --list                   # List sessions
          ruby un_async.rb session --kill abc123            # Kill session
      HELP
    end

    # Service subcommand
    def cli_service(options)
      service_opts = {
        list: false,
        name: nil,
        ports: nil,
        domains: nil,
        type: nil,
        bootstrap: nil,
        bootstrap_file: nil,
        env_file: nil,
        info: nil,
        logs: nil,
        tail: nil,
        freeze: nil,
        unfreeze: nil,
        set_unfreeze_on_demand: nil,
        auto_unfreeze: nil,
        no_auto_unfreeze: nil,
        show_freeze_page: nil,
        no_show_freeze_page: nil,
        unfreeze_on_demand: false,
        destroy: nil,
        lock: nil,
        unlock: nil,
        add_domain: nil,
        remove_domain: nil,
        set_domains: nil,
        resize: nil,
        redeploy: nil,
        execute: nil,
        execute_cmd: nil,
        snapshot: nil,
        snapshot_name: nil,
        hot: false,
        fork: nil,
        no_start: false,
        cron: nil,
        cron_set: nil,
        cron_schedule: nil,
        cron_command: nil,
        cron_sync: nil,
        cron_clear: nil,
        max_unattended: nil,
        json: false
      }

      # Pre-extract 3-arg --cron-set ID SCHEDULE COMMAND before OptionParser
      rest = []
      i = 0
      while i < ARGV.length
        arg = ARGV[i]
        if arg == '--cron-set'
          if i + 3 >= ARGV.length || ARGV[i + 1].to_s.empty? || ARGV[i + 1].start_with?('-')
            $stderr.puts 'Error: --cron-set requires ID, SCHEDULE, and COMMAND'
            exit(EXIT_INVALID_ARGS)
          end
          unless service_opts[:cron_set].nil?
            $stderr.puts 'Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear'
            exit(EXIT_INVALID_ARGS)
          end
          service_opts[:cron_set] = ARGV[i + 1]
          service_opts[:cron_schedule] = ARGV[i + 2]
          service_opts[:cron_command] = ARGV[i + 3]
          i += 4
        elsif arg.start_with?('--cron-set=')
          val = arg.delete_prefix('--cron-set=')
          if val.empty? || i + 2 >= ARGV.length
            $stderr.puts 'Error: --cron-set requires ID, SCHEDULE, and COMMAND'
            exit(EXIT_INVALID_ARGS)
          end
          unless service_opts[:cron_set].nil?
            $stderr.puts 'Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear'
            exit(EXIT_INVALID_ARGS)
          end
          service_opts[:cron_set] = val
          service_opts[:cron_schedule] = ARGV[i + 1]
          service_opts[:cron_command] = ARGV[i + 2]
          i += 3
        else
          rest << arg
          i += 1
        end
      end
      ARGV.replace(rest)

      parser = parse_global_options(options) do
        cli_service_help
      end

      parser.on('-l', '--list', 'List all services') do
        service_opts[:list] = true
      end
      parser.on('--name NAME', 'Service name (creates new)') do |v|
        service_opts[:name] = v
      end
      parser.on('--ports PORTS', 'Comma-separated ports') do |v|
        service_opts[:ports] = parse_cli_ports(v)
      end
      parser.on('--domains DOMAINS', 'Custom domains') do |v|
        service_opts[:domains] = v.split(',').map(&:strip).reject(&:empty?)
      end
      parser.on('--type TYPE', 'Service type (minecraft, tcp, udp)') do |v|
        service_opts[:type] = v
      end
      parser.on('--bootstrap CMD', 'Bootstrap command') do |v|
        service_opts[:bootstrap] = v
      end
      parser.on('--bootstrap-file FILE', 'Bootstrap from file') do |v|
        service_opts[:bootstrap_file] = v
      end
      parser.on('--env-file FILE', 'Load env from .env file') do |v|
        service_opts[:env_file] = v
      end
      parser.on('--info ID', 'Get service details') do |v|
        service_opts[:info] = v
      end
      parser.on('--logs ID', 'Get all logs') do |v|
        service_opts[:logs] = v
      end
      parser.on('--tail ID', 'Get last 9000 lines') do |v|
        service_opts[:tail] = v
      end
      parser.on('--freeze ID', 'Pause service') do |v|
        service_opts[:freeze] = v
      end
      parser.on('--unfreeze ID', 'Resume service') do |v|
        service_opts[:unfreeze] = v
      end
      parser.on('--unfreeze-on-demand', 'Enable auto-unfreeze on HTTP request') do
        service_opts[:unfreeze_on_demand] = true
      end
      parser.on('--set-unfreeze-on-demand ID', 'Set auto-unfreeze on HTTP request (ID true|false)') do |v|
        service_opts[:set_unfreeze_on_demand] = v
      end
      parser.on('--auto-unfreeze ID', 'Enable auto-unfreeze on HTTP request') do |v|
        service_opts[:auto_unfreeze] = v
      end
      parser.on('--no-auto-unfreeze ID', 'Disable auto-unfreeze on HTTP request') do |v|
        service_opts[:no_auto_unfreeze] = v
      end
      parser.on('--show-freeze-page ID', 'Show freeze page when frozen') do |v|
        service_opts[:show_freeze_page] = v
      end
      parser.on('--no-show-freeze-page ID', 'Return JSON error when frozen') do |v|
        service_opts[:no_show_freeze_page] = v
      end
      parser.on('--destroy ID', 'Delete service') do |v|
        service_opts[:destroy] = v
      end
      parser.on('--lock ID', 'Prevent deletion') do |v|
        service_opts[:lock] = v
      end
      parser.on('--unlock ID', 'Allow deletion') do |v|
        service_opts[:unlock] = v
      end
      parser.on('--add-domain ID', 'Add custom domains (with --domains)') do |v|
        service_opts[:add_domain] = v
      end
      parser.on('--remove-domain ID', 'Remove custom domains (with --domains)') do |v|
        service_opts[:remove_domain] = v
      end
      parser.on('--set-domains ID', 'Replace all custom domains (with --domains)') do |v|
        service_opts[:set_domains] = v
      end
      parser.on('--resize ID', 'Resize (with --vcpu)') do |v|
        service_opts[:resize] = v
      end
      parser.on('--redeploy ID', 'Re-run bootstrap') do |v|
        service_opts[:redeploy] = v
      end
      parser.on('--execute ID', 'Run command in service') do |v|
        service_opts[:execute] = v
      end
      parser.on('--dump-bootstrap ID', 'Dump bootstrap script from service') do |v|
        service_opts[:dump_bootstrap] = v
      end
      parser.on('--dump-file FILE', 'Output file for --dump-bootstrap') do |v|
        service_opts[:dump_file] = v
      end
      parser.on('--snapshot ID', 'Create snapshot') do |v|
        service_opts[:snapshot] = v
      end
      parser.on('--snapshot-name NAME', 'Name for snapshot') do |v|
        service_opts[:snapshot_name] = v
      end
      parser.on('--hot', 'Live snapshot (no freeze)') do
        service_opts[:hot] = true
      end
      parser.on('--fork ID', 'Fork service') do |v|
        service_opts[:fork] = v
      end
      parser.on('--no-start', 'Create forked service without starting it') do
        service_opts[:no_start] = true
      end
      parser.on('--cron ID', 'Show cron schedule and entries') do |v|
        service_opts[:cron] = v
      end
      parser.on('--cron-sync ID', 'Sync cron entries from /etc/crontabs/root') do |v|
        service_opts[:cron_sync] = v
      end
      parser.on('--cron-clear ID', 'Remove all cron entries') do |v|
        service_opts[:cron_clear] = v
      end
      parser.on('--max-unattended N', 'Max unattended runs 1-100 (--cron-set/--cron-sync)') do |v|
        service_opts[:max_unattended] = v
      end
      parser.on('--json', 'Output raw JSON') do
        service_opts[:json] = true
      end

      begin
        parser.parse!(ARGV)
      rescue OptionParser::MissingArgument => e
        %w[--fork --cron --cron-sync --cron-clear].each do |flag|
          if e.args.include?(flag)
            $stderr.puts "Error: #{flag} requires a service ID"
            exit(EXIT_INVALID_ARGS)
          end
        end
        if e.args.include?('--max-unattended')
          $stderr.puts 'Error: --max-unattended requires an integer between 1 and 100'
          exit(EXIT_INVALID_ARGS)
        end
        raise
      end

      unless service_opts[:max_unattended].nil?
        raw_mu = service_opts[:max_unattended].to_s
        unless raw_mu.match?(/\A\d+\z/) && raw_mu.to_i.between?(1, 100)
          $stderr.puts "Error: --max-unattended must be an integer between 1 and 100 (got '#{raw_mu}')"
          exit(EXIT_INVALID_ARGS)
        end
        service_opts[:max_unattended] = Integer(raw_mu, 10)
      end

      fork_cron_count = %i[fork cron cron_set cron_sync cron_clear].count { |k| !service_opts[k].nil? }
      if fork_cron_count > 1
        $stderr.puts 'Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear'
        exit(EXIT_INVALID_ARGS)
      end
      if !service_opts[:max_unattended].nil? && service_opts[:cron_set].nil? && service_opts[:cron_sync].nil?
        $stderr.puts 'Error: --max-unattended applies to --cron-set or --cron-sync'
        exit(EXIT_INVALID_ARGS)
      end
      if service_opts[:no_start] && !service_opts[:fork]
        $stderr.puts 'Error: --no-start applies to --fork'
        exit(EXIT_INVALID_ARGS)
      end

      # Check for env subcommand
      if ARGV[0] == 'env'
        ARGV.shift
        cli_service_env(options, service_opts)
        return
      end

      # Get command argument for execute
      service_opts[:execute_cmd] = ARGV.join(' ') if service_opts[:execute] && !ARGV.empty?

      # Optional positional output file for --dump-bootstrap
      if service_opts[:dump_bootstrap] && !ARGV.empty? && !service_opts.key?(:dump_file)
        service_opts[:dump_file] = ARGV[0] unless ARGV[0].start_with?('-')
      end

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }

      if service_opts[:list]
        services = list_services(**creds).value
        cli_print_services_table(services)
      elsif service_opts[:info]
        service = get_service(service_opts[:info], **creds).value
        cli_print_service_info(service)
      elsif service_opts[:logs]
        result = get_service_logs(service_opts[:logs], all: true, **creds).value
        puts result['log'] || result['logs'] || ''
      elsif service_opts[:tail]
        result = get_service_logs(service_opts[:tail], all: false, **creds).value
        puts result['log'] || result['logs'] || ''
      elsif service_opts[:freeze]
        freeze_service(service_opts[:freeze], **creds).value
        puts "Service #{service_opts[:freeze]} frozen"
      elsif service_opts[:unfreeze]
        unfreeze_service(service_opts[:unfreeze], **creds).value
        puts "Service #{service_opts[:unfreeze]} unfrozen"
      elsif service_opts[:set_unfreeze_on_demand]
        service_id = service_opts[:set_unfreeze_on_demand]
        raw_enabled = ARGV[0]
        if raw_enabled.nil? || raw_enabled.empty?
          $stderr.puts 'Error: --set-unfreeze-on-demand requires ID and true|false'
          exit(EXIT_INVALID_ARGS)
        end
        enabled = case raw_enabled.downcase
                  when 'true', '1' then true
                  when 'false', '0' then false
                  else
                    $stderr.puts "Error: --set-unfreeze-on-demand requires true or false, got '#{raw_enabled}'"
                    exit(EXIT_INVALID_ARGS)
                  end
        set_unfreeze_on_demand(service_id, enabled, **creds).value
        puts "Service #{service_id} unfreeze_on_demand set to #{enabled}"
      elsif service_opts[:auto_unfreeze]
        service_id = service_opts[:auto_unfreeze]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --auto-unfreeze requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_unfreeze_on_demand(service_id, true, **creds).value
        puts "Service #{service_id} auto-unfreeze enabled"
      elsif service_opts[:no_auto_unfreeze]
        service_id = service_opts[:no_auto_unfreeze]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --no-auto-unfreeze requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_unfreeze_on_demand(service_id, false, **creds).value
        puts "Service #{service_id} auto-unfreeze disabled"
      elsif service_opts[:show_freeze_page]
        service_id = service_opts[:show_freeze_page]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --show-freeze-page requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_show_freeze_page(service_id, true, **creds).value
        puts "Service #{service_id} show_freeze_page enabled"
      elsif service_opts[:no_show_freeze_page]
        service_id = service_opts[:no_show_freeze_page]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --no-show-freeze-page requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_show_freeze_page(service_id, false, **creds).value
        puts "Service #{service_id} show_freeze_page disabled"
      elsif service_opts[:destroy]
        delete_service(service_opts[:destroy], **creds).value
        puts "Service #{service_opts[:destroy]} destroyed"
      elsif service_opts[:lock]
        lock_service(service_opts[:lock], **creds).value
        puts "Service #{service_opts[:lock]} locked"
      elsif service_opts[:unlock]
        unlock_service(service_opts[:unlock], **creds).value
        puts "Service #{service_opts[:unlock]} unlocked"
      elsif service_opts[:add_domain]
        service_id = service_opts[:add_domain]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --add-domain requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        if service_opts[:domains].nil?
          $stderr.puts 'Error: --domains required with --add-domain'
          exit(EXIT_INVALID_ARGS)
        end
        if service_opts[:domains].empty?
          $stderr.puts 'Error: --domains must specify at least one domain with --add-domain'
          exit(EXIT_INVALID_ARGS)
        end
        result = update_service_domains(service_id, service_opts[:domains], action: 'add', **creds).value
        puts "Domains added to #{service_id}"
        puts "Domains: #{(result['custom_domains'] || []).join(', ')}"
      elsif service_opts[:remove_domain]
        service_id = service_opts[:remove_domain]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --remove-domain requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        if service_opts[:domains].nil?
          $stderr.puts 'Error: --domains required with --remove-domain'
          exit(EXIT_INVALID_ARGS)
        end
        if service_opts[:domains].empty?
          $stderr.puts 'Error: --domains must specify at least one domain with --remove-domain'
          exit(EXIT_INVALID_ARGS)
        end
        result = update_service_domains(service_id, service_opts[:domains], action: 'remove', **creds).value
        puts "Domains removed from #{service_id}"
        puts "Domains: #{(result['custom_domains'] || []).join(', ')}"
      elsif service_opts[:set_domains]
        service_id = service_opts[:set_domains]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --set-domains requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        if service_opts[:domains].nil?
          $stderr.puts 'Error: --domains required with --set-domains'
          exit(EXIT_INVALID_ARGS)
        end
        result = update_service_domains(service_id, service_opts[:domains], action: 'custom_domains', **creds).value
        puts "Domains set for #{service_id}"
        puts "Domains: #{(result['custom_domains'] || []).join(', ')}"
      elsif service_opts[:resize]
        update_service(service_opts[:resize], vcpu: options[:vcpu], **creds).value
        puts "Service #{service_opts[:resize]} resized to #{options[:vcpu]} vCPUs"
      elsif service_opts[:redeploy]
        bootstrap = nil
        if service_opts[:bootstrap_file]
          bootstrap = File.read(service_opts[:bootstrap_file])
        elsif service_opts[:bootstrap]
          bootstrap = service_opts[:bootstrap]
        end
        # Build input_files from -f args
        service_input_files = nil
        unless (options[:files] || []).empty?
          service_input_files = options[:files].map do |fpath|
            {
              filename: File.basename(fpath),
              content: [File.binread(fpath)].pack('m0')
            }
          end
        end
        redeploy_service(service_opts[:redeploy], bootstrap: bootstrap, input_files: service_input_files, **creds).value
        puts "Service #{service_opts[:redeploy]} redeployed"
      elsif service_opts[:execute]
        cmd = service_opts[:execute_cmd]
        if cmd.nil? || cmd.empty?
          $stderr.puts 'Error: No command provided for --execute'
          exit(EXIT_INVALID_ARGS)
        end
        result = execute_in_service(service_opts[:execute], cmd, **creds).value
        cli_print_execute_result(result)
        # Propagate the remote exit code (clamped to 1..255 so e.g. 256 never
        # wraps to a false success), matching CLI execute.
        rc = result['exit_code'].to_i
        rc = 1 if rc.zero? && %w[failed timeout cancelled].include?(result['status'])
        exit(rc.between?(1, 255) ? rc : 1) if rc != 0
      elsif service_opts[:dump_bootstrap]
        service_id = service_opts[:dump_bootstrap]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --dump-bootstrap requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        validate_path_segment(service_id, 'service_id')
        if service_opts.key?(:dump_file) && service_opts[:dump_file].to_s.empty?
          $stderr.puts 'Error: --dump-file requires a file path'
          exit(EXIT_INVALID_ARGS)
        end
        dump_file = service_opts[:dump_file]
        $stderr.puts "Fetching bootstrap script from #{service_id}..."
        exec_result = execute_in_service(service_id, 'cat /tmp/bootstrap.sh', **creds).value
        nested = exec_result.is_a?(Hash) && exec_result['result'].is_a?(Hash) ? exec_result['result'] : {}
        bootstrap = exec_result.is_a?(Hash) ? exec_result['stdout'] : nil
        bootstrap = nested['stdout'] if bootstrap.nil?
        status = (exec_result.is_a?(Hash) ? exec_result['status'] : nil) || nested['status']
        raw_rc = exec_result.is_a?(Hash) && !exec_result['exit_code'].nil? ? exec_result['exit_code'] : nested['exit_code']
        rc = begin
          raw_rc.nil? ? 0 : Integer(raw_rc)
        rescue ArgumentError, TypeError
          1
        end
        failed = %w[failed timeout cancelled].include?(status) || rc != 0
        if bootstrap.is_a?(String) && !bootstrap.empty? && !failed
          if dump_file
            begin
              write_file_atomic_0600(dump_file, bootstrap, mode: 0o700)
            rescue StandardError => e
              $stderr.puts "Error: Could not write to #{dump_file}: #{e.message}"
              exit(EXIT_ERROR)
            end
            puts "Bootstrap saved to #{dump_file}"
          else
            $stdout.write(bootstrap)
          end
        else
          $stderr.puts 'Error: Failed to fetch bootstrap (service not running or no bootstrap file)'
          exit(EXIT_ERROR)
        end
      elsif service_opts[:snapshot]
        snapshot_id = service_snapshot(
          service_opts[:snapshot],
          name: service_opts[:snapshot_name],
          hot: service_opts[:hot],
          **creds
        ).value
        puts "Snapshot created: #{snapshot_id}"
      elsif service_opts[:fork]
        service_id = service_opts[:fork]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --fork requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        result = service_fork(
          service_id,
          name: service_opts[:name],
          ports: service_opts[:ports],
          vcpu: options[:vcpu_set] ? options[:vcpu] : nil,
          network: options[:network_set] ? options[:network] : nil,
          start: service_opts[:no_start] ? false : nil,
          **creds
        ).value
        if service_opts[:json]
          puts JSON.generate(result)
        else
          new_id = result['id'] || result['service_id'] || ''
          puts "Service forked: #{new_id}"
          puts "Name: #{result['name']}" if result['name']
          puts "Forked from: #{result['forked_from']}" if result['forked_from']
          puts "URL: #{result['url']}" if result['url']
          puts "Status: #{result['status']}" if result['status']
        end
      elsif service_opts[:cron]
        service_id = service_opts[:cron]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --cron requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        result = service_cron_get(service_id, **creds).value
        if service_opts[:json]
          puts JSON.generate(result)
        else
          cli_print_cron_state(result, service_id)
        end
      elsif service_opts[:cron_set]
        service_id = service_opts[:cron_set]
        sched = service_opts[:cron_schedule].to_s
        cmd = service_opts[:cron_command].to_s
        if sched.empty? || cmd.empty?
          $stderr.puts 'Error: --cron-set needs a non-empty schedule and command'
          exit(EXIT_INVALID_ARGS)
        end
        result = service_cron_set(service_id, sched, cmd, service_opts[:max_unattended], **creds).value
        if service_opts[:json]
          puts JSON.generate(result)
        else
          puts 'Cron updated'
          cli_print_cron_state(result, service_id)
        end
      elsif service_opts[:cron_sync]
        service_id = service_opts[:cron_sync]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --cron-sync requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        result = service_cron_sync(service_id, service_opts[:max_unattended], **creds).value
        if service_opts[:json]
          puts JSON.generate(result)
        else
          puts 'Cron updated'
          cli_print_cron_state(result, service_id)
        end
      elsif service_opts[:cron_clear]
        service_id = service_opts[:cron_clear]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --cron-clear requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        result = service_cron_clear(service_id, **creds).value
        if service_opts[:json]
          puts JSON.generate(result)
        else
          puts "Cron cleared for #{service_id}"
        end
      elsif service_opts[:name]
        # Create new service
        bootstrap = service_opts[:bootstrap]
        if service_opts[:bootstrap_file]
          bootstrap = File.read(service_opts[:bootstrap_file])
        end

        unless bootstrap
          $stderr.puts 'Error: --bootstrap or --bootstrap-file required'
          exit(EXIT_INVALID_ARGS)
        end
        unless service_opts[:ports]
          $stderr.puts 'Error: --ports required'
          exit(EXIT_INVALID_ARGS)
        end

        # Build input_files from -f/-F args
        service_input_files = []
        (options[:files] || []).each do |fpath|
          service_input_files << {
            filename: File.basename(fpath),
            content: [File.binread(fpath)].pack('m0')
          }
        end
        (options[:file_paths] || []).each do |fpath|
          service_input_files << {
            filename: fpath,
            content: [File.binread(fpath)].pack('m0')
          }
        end
        service_input_files = nil if service_input_files.empty?

        # Build .env content from --env-file and -e/--env (applied after creation)
        env_parts = []
        if service_opts[:env_file]
          unless File.exist?(service_opts[:env_file])
            $stderr.puts "Error: Env file not found: #{service_opts[:env_file]}"
            exit(EXIT_INVALID_ARGS)
          end
          file_env = File.read(service_opts[:env_file]).sub(/[\r\n]+\z/, '')
          env_parts << file_env unless file_env.empty?
        end
        (options[:env] || []).each do |pair|
          env_parts << pair
        end

        result = create_service(
          service_opts[:name],
          service_opts[:ports],
          bootstrap,
          network_mode: options[:network],
          vcpu: options[:vcpu],
          custom_domains: (service_opts[:domains] && !service_opts[:domains].empty?) ? service_opts[:domains] : nil,
          service_type: service_opts[:type],
          unfreeze_on_demand: service_opts[:unfreeze_on_demand],
          os: options[:os],
          input_files: service_input_files,
          **creds
        ).value
        service_id = result['service_id'] || result['id']
        if !env_parts.empty? && service_id && !service_id.empty?
          set_service_env(service_id, env_parts.join("\n"), **creds).value
        end
        puts "Service created: #{result['service_id']}"
        puts "URL: #{result['url']}" if result['url']
      else
        cli_service_help
        exit(EXIT_INVALID_ARGS)
      end
    end

    # Print services table
    def cli_print_services_table(services)
      if services.empty?
        puts 'No services'
        return
      end

      puts format('%-38s %-20s %-10s %-20s', 'ID', 'NAME', 'STATUS', 'CREATED')
      services.each do |s|
        puts format('%-38s %-20s %-10s %-20s',
                    s['id'] || s['service_id'] || '-',
                    s['name'] || '-',
                    s['status'] || s['state'] || '-',
                    s['created_at'] || '-')
      end
    end

    # Print service info
    def cli_print_service_info(service)
      puts "ID: #{service['id'] || service['service_id']}"
      puts "Name: #{service['name']}"
      puts "Status: #{service['status'] || service['state']}"
      puts "URL: #{service['url']}" if service['url']
      puts "Ports: #{service['ports']&.join(', ')}" if service['ports']
      puts "vCPU: #{service['vcpu']}" if service['vcpu']
      puts "Network: #{service['network_mode']}" if service['network_mode']
      puts "Created: #{service['created_at']}" if service['created_at']
      puts "Locked: #{service['locked']}" if service.key?('locked')
    end

    # Print service cron state
    def cli_print_cron_state(result, service_id)
      c = result.is_a?(Hash) && result['cron'].is_a?(Hash) ? result['cron'] : (result.is_a?(Hash) ? result : {})
      puts "Cron for #{service_id}"
      if c.key?('paused')
        paused = c['paused'] ? true : false
        why = c['pause_reason'] || c['paused_reason']
        if paused && why && !why.to_s.empty?
          puts "  Paused: yes (#{why})"
        else
          puts "  Paused: #{paused ? 'yes' : 'no'}"
        end
      end
      if c.key?('unattended_runs') || c.key?('max_unattended')
        runs = c.key?('unattended_runs') && !c['unattended_runs'].nil? ? c['unattended_runs'] : 0
        max = c.key?('max_unattended') && !c['max_unattended'].nil? ? c['max_unattended'] : 'N/A'
        puts "  Unattended runs: #{runs}/#{max}"
      end
      nxt = c['next_run_at'] || c['next_run']
      puts "  Next run: #{nxt && !nxt.to_s.empty? ? nxt : 'N/A'}"
      entries = c['entries']
      if entries.is_a?(Array) && !entries.empty?
        puts '  Entries:'
        entries.each do |e|
          next unless e.is_a?(Hash)

          sched = e['schedule'] || '?'
          cmd = e['command'] || ''
          enext = e['next_run_at']
          suffix = enext && !enext.to_s.empty? ? "   (next #{enext})" : ''
          puts format('    %-16s %s%s', sched, cmd, suffix)
        end
      else
        puts '  Entries: none'
      end
    end

    # Service help
    def cli_service_help
      puts <<~HELP
        Service Management

        Usage:
          ruby un_async.rb service [options]
          ruby un_async.rb service env <command> <id>

        Options:
          --name NAME            Service name (creates new)
          --ports PORTS          Comma-separated ports
          --domains DOMAINS      Custom domains
          --type TYPE            Service type (minecraft, tcp, udp)
          --bootstrap CMD        Bootstrap command
          --bootstrap-file FILE  Bootstrap from file
          --unfreeze-on-demand   Enable auto-unfreeze on HTTP request (create)
          --env-file FILE        Load env from .env file
          -l, --list             List all services
          --info ID              Get service details
          --logs ID              Get all logs
          --tail ID              Get last 9000 lines
          --freeze ID            Pause service
          --unfreeze ID          Resume service
          --set-unfreeze-on-demand ID true|false  Set auto-unfreeze on HTTP request
          --auto-unfreeze ID     Enable auto-unfreeze on HTTP request
          --no-auto-unfreeze ID  Disable auto-unfreeze on HTTP request
          --show-freeze-page ID  Show freeze page when frozen
          --no-show-freeze-page ID  Return JSON error when frozen
          --destroy ID           Delete service
          --lock ID              Prevent deletion
          --unlock ID            Allow deletion
          --add-domain ID        Add custom domains (with --domains)
          --remove-domain ID     Remove custom domains (with --domains)
          --set-domains ID       Replace all custom domains (with --domains)
          --resize ID            Resize (with --vcpu)
          --redeploy ID          Re-run bootstrap
          --execute ID 'cmd'     Run command in service
          --dump-bootstrap ID [FILE]  Dump bootstrap script from service
          --dump-file FILE       Output file for --dump-bootstrap
          --snapshot ID          Create snapshot
          --snapshot-name NAME   Name for snapshot
          --hot                  Live snapshot (no freeze)
          --fork ID              Fork service (optional: --name, --ports, --vcpu, -n, --no-start, --json)
          --no-start             Create forked service without starting it
          --cron ID              Show cron schedule and entries
          --cron-set ID "SCHEDULE" "COMMAND"  Replace entries with one schedule + command
          --cron-sync ID         Sync cron entries from /etc/crontabs/root
          --cron-clear ID        Remove all cron entries
          --max-unattended N     Max unattended runs 1-100 (--cron-set/--cron-sync)
          --json                 Output raw JSON response

        Env Subcommands:
          ruby un_async.rb service env status ID    Show vault status
          ruby un_async.rb service env set ID       Set from --env-file or stdin
          ruby un_async.rb service env export ID    Export to stdout
          ruby un_async.rb service env delete ID    Delete vault

        Examples:
          ruby un_async.rb service --name web --ports 80 --bootstrap "python -m http.server 80"
          ruby un_async.rb service --list
          ruby un_async.rb service --logs abc123
          ruby un_async.rb service --execute abc123 'ls -la'
          ruby un_async.rb service env status abc123
      HELP
    end

    # Service env subcommand
    def cli_service_env(options, service_opts)
      if ARGV.empty?
        $stderr.puts 'Error: env subcommand requires: status, set, export, or delete'
        exit(EXIT_INVALID_ARGS)
      end

      cmd = ARGV.shift
      service_id = ARGV.shift

      unless service_id
        $stderr.puts 'Error: Service ID required'
        exit(EXIT_INVALID_ARGS)
      end

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }

      case cmd
      when 'status'
        result = get_service_env(service_id, **creds).value
        puts "Has vault: #{result['has_vault'] || false}"
        puts "Variables: #{result['count'] || 0}"
        puts "Updated: #{result['updated_at']}" if result['updated_at']
      when 'set'
        env_content = nil
        if service_opts[:env_file]
          env_content = File.read(service_opts[:env_file])
        elsif !$stdin.tty?
          env_content = $stdin.read
        else
          $stderr.puts 'Error: Provide --env-file or pipe content to stdin'
          exit(EXIT_INVALID_ARGS)
        end
        set_service_env(service_id, env_content, **creds).value
        puts "Environment vault updated for #{service_id}"
      when 'export'
        result = export_service_env(service_id, **creds).value
        puts result['env'] || ''
      when 'delete'
        delete_service_env(service_id, **creds).value
        puts "Environment vault deleted for #{service_id}"
      else
        $stderr.puts "Error: Unknown env command: #{cmd}"
        exit(EXIT_INVALID_ARGS)
      end
    end

    # Snapshot subcommand
    def cli_snapshot(options)
      snapshot_opts = {
        list: false,
        info: nil,
        restore: nil,
        delete: nil,
        lock: nil,
        unlock: nil,
        clone: nil,
        clone_type: 'session',
        clone_name: nil,
        clone_shell: nil,
        clone_ports: nil
      }

      parser = parse_global_options(options) do
        cli_snapshot_help
      end

      parser.on('-l', '--list', 'List all snapshots') do
        snapshot_opts[:list] = true
      end
      parser.on('--info ID', 'Get snapshot details') do |v|
        snapshot_opts[:info] = v
      end
      parser.on('--restore ID', 'Restore snapshot') do |v|
        snapshot_opts[:restore] = v
      end
      parser.on('--delete ID', 'Delete snapshot') do |v|
        snapshot_opts[:delete] = v
      end
      parser.on('--lock ID', 'Prevent deletion') do |v|
        snapshot_opts[:lock] = v
      end
      parser.on('--unlock ID', 'Allow deletion') do |v|
        snapshot_opts[:unlock] = v
      end
      parser.on('--clone ID', 'Clone snapshot') do |v|
        snapshot_opts[:clone] = v
      end
      parser.on('--type TYPE', 'Clone type: session or service') do |v|
        snapshot_opts[:clone_type] = v
      end
      parser.on('--name NAME', 'Name for cloned resource') do |v|
        snapshot_opts[:clone_name] = v
      end
      parser.on('--shell SHELL', 'Shell for cloned session') do |v|
        snapshot_opts[:clone_shell] = v
      end
      parser.on('--ports PORTS', 'Ports for cloned service') do |v|
        snapshot_opts[:clone_ports] = parse_cli_ports(v)
      end

      parser.parse!(ARGV)

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }

      if snapshot_opts[:list]
        snapshots = list_snapshots(**creds).value
        cli_print_snapshots_table(snapshots)
      elsif snapshot_opts[:info]
        # Get snapshot details via restore endpoint or list
        snapshots = list_snapshots(**creds).value
        snapshot = snapshots.find { |s| s['snapshot_id'] == snapshot_opts[:info] || s['id'] == snapshot_opts[:info] }
        if snapshot
          cli_print_snapshot_info(snapshot)
        else
          $stderr.puts "Error: Snapshot not found: #{snapshot_opts[:info]}"
          exit(EXIT_ERROR)
        end
      elsif snapshot_opts[:restore]
        result = restore_snapshot(snapshot_opts[:restore], **creds).value
        puts "Snapshot #{snapshot_opts[:restore]} restored"
        puts JSON.pretty_generate(result) if result.is_a?(Hash) && !result.empty?
      elsif snapshot_opts[:delete]
        delete_snapshot(snapshot_opts[:delete], **creds).value
        puts "Snapshot #{snapshot_opts[:delete]} deleted"
      elsif snapshot_opts[:lock]
        lock_snapshot(snapshot_opts[:lock], **creds).value
        puts "Snapshot #{snapshot_opts[:lock]} locked"
      elsif snapshot_opts[:unlock]
        unlock_snapshot(snapshot_opts[:unlock], **creds).value
        puts "Snapshot #{snapshot_opts[:unlock]} unlocked"
      elsif snapshot_opts[:clone]
        result = clone_snapshot(
          snapshot_opts[:clone],
          type: snapshot_opts[:clone_type],
          name: snapshot_opts[:clone_name],
          shell: snapshot_opts[:clone_shell],
          ports: snapshot_opts[:clone_ports],
          **creds
        ).value
        if result['session_id']
          puts "Session created: #{result['session_id']}"
        elsif result['service_id']
          puts "Service created: #{result['service_id']}"
        else
          puts 'Clone completed'
          puts JSON.pretty_generate(result)
        end
      else
        cli_snapshot_help
        exit(EXIT_INVALID_ARGS)
      end
    end

    # Print snapshots table
    def cli_print_snapshots_table(snapshots)
      if snapshots.empty?
        puts 'No snapshots'
        return
      end

      puts format('%-38s %-20s %-10s %-20s', 'ID', 'NAME', 'TYPE', 'CREATED')
      snapshots.each do |s|
        puts format('%-38s %-20s %-10s %-20s',
                    s['snapshot_id'] || s['id'] || '-',
                    s['name'] || '-',
                    s['type'] || s['source_type'] || '-',
                    s['created_at'] || '-')
      end
    end

    # Print snapshot info
    def cli_print_snapshot_info(snapshot)
      puts "ID: #{snapshot['snapshot_id'] || snapshot['id']}"
      puts "Name: #{snapshot['name']}" if snapshot['name']
      puts "Type: #{snapshot['type'] || snapshot['source_type']}"
      puts "Source ID: #{snapshot['source_id']}" if snapshot['source_id']
      puts "Size: #{snapshot['size']}" if snapshot['size']
      puts "Locked: #{snapshot['locked']}" if snapshot.key?('locked')
      puts "Created: #{snapshot['created_at']}" if snapshot['created_at']
    end

    # Snapshot help
    def cli_snapshot_help
      puts <<~HELP
        Snapshot Management

        Usage:
          ruby un_async.rb snapshot [options]

        Options:
          -l, --list             List all snapshots
          --info ID              Get snapshot details
          --restore ID           Restore snapshot
          --delete ID            Delete snapshot
          --lock ID              Prevent deletion
          --unlock ID            Allow deletion
          --clone ID             Clone snapshot
          --type TYPE            Clone type: session or service
          --name NAME            Name for cloned resource
          --shell SHELL          Shell for cloned session
          --ports PORTS          Ports for cloned service

        Examples:
          ruby un_async.rb snapshot --list
          ruby un_async.rb snapshot --clone abc123 --type service --name myapp --ports 80
      HELP
    end

    # Two-argument image flags (--visibility ID MODE, --grant ID KEY, ...)
    IMAGE_PAIR_FLAGS = %w[--visibility --grant --revoke --transfer].freeze

    # Image subcommand
    def cli_image(options)
      image_opts = {
        list: false, filter: nil, info: nil, delete: nil, lock: nil, unlock: nil,
        publish: nil, source_type: nil, trusted: nil, spawn: nil, clone: nil,
        name: nil, description: nil, ports: nil, bootstrap: nil,
        visibility: nil, grant: nil, revoke: nil, transfer: nil
      }

      # Pull two-argument flags out of ARGV before OptionParser sees them.
      rest = []
      i = 0
      while i < ARGV.length
        arg = ARGV[i]
        if IMAGE_PAIR_FLAGS.include?(arg)
          id = ARGV[i + 1]
          val = ARGV[i + 2]
          if id.nil? || val.nil? || id.start_with?('-') || val.start_with?('-')
            $stderr.puts "Error: #{arg} requires ID and #{arg == '--visibility' ? 'MODE' : 'KEY'}"
            exit(EXIT_INVALID_ARGS)
          end
          image_opts[arg.delete_prefix('--').to_sym] = [id, val]
          i += 3
        else
          rest << arg
          i += 1
        end
      end
      ARGV.replace(rest)

      parser = parse_global_options(options) do
        cli_image_help
      end

      parser.on('-l', '--list', 'List all images') { image_opts[:list] = true }
      parser.on('--owned', 'List owned images') { image_opts[:list] = true; image_opts[:filter] = 'owned' }
      parser.on('--shared', 'List images shared with you') { image_opts[:list] = true; image_opts[:filter] = 'shared' }
      parser.on('--public', 'List public images') { image_opts[:list] = true; image_opts[:filter] = 'public' }
      parser.on('--info ID', 'Get image details') { |v| image_opts[:info] = v }
      parser.on('--publish ID', 'Publish image from service/snapshot') { |v| image_opts[:publish] = v }
      parser.on('--source-type TYPE', 'Source type: service or snapshot') { |v| image_opts[:source_type] = v }
      parser.on('--delete ID', 'Delete image') { |v| image_opts[:delete] = v }
      parser.on('--lock ID', 'Prevent deletion') { |v| image_opts[:lock] = v }
      parser.on('--unlock ID', 'Allow deletion') { |v| image_opts[:unlock] = v }
      parser.on('--trusted ID', 'List trusted keys') { |v| image_opts[:trusted] = v }
      parser.on('--spawn ID', 'Spawn new service from image') { |v| image_opts[:spawn] = v }
      parser.on('--clone ID', 'Clone an image') { |v| image_opts[:clone] = v }
      parser.on('--name NAME', 'Name for published/cloned image or spawned service') { |v| image_opts[:name] = v }
      parser.on('--description DESC', 'Description for published/cloned image') { |v| image_opts[:description] = v }
      parser.on('--ports PORTS', 'Ports for spawned service (comma-separated)') do |v|
        image_opts[:ports] = parse_cli_ports(v)
      end
      parser.on('--bootstrap CMD', 'Bootstrap command for spawned service') { |v| image_opts[:bootstrap] = v }

      parser.parse!(ARGV)

      unless ARGV.empty?
        $stderr.puts "Error: unexpected argument: #{ARGV.first}"
        exit(EXIT_INVALID_ARGS)
      end

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }

      if image_opts[:list]
        cli_print_images_table(list_images(filter_type: image_opts[:filter], **creds).value)
      elsif image_opts[:info]
        cli_print_image_info(get_image(image_opts[:info], **creds).value)
      elsif image_opts[:publish]
        unless image_opts[:source_type]
          $stderr.puts 'Error: --source-type required for --publish (service or snapshot)'
          exit(EXIT_INVALID_ARGS)
        end
        result = image_publish(image_opts[:source_type], image_opts[:publish],
                               name: image_opts[:name], description: image_opts[:description], **creds).value
        puts "Image published: #{result['job_id'] || result['id'] || result['image_id']}"
      elsif image_opts[:delete]
        delete_image(image_opts[:delete], **creds).value
        puts "Image #{image_opts[:delete]} deleted"
      elsif image_opts[:lock]
        lock_image(image_opts[:lock], **creds).value
        puts "Image #{image_opts[:lock]} locked"
      elsif image_opts[:unlock]
        unlock_image(image_opts[:unlock], **creds).value
        puts "Image #{image_opts[:unlock]} unlocked"
      elsif image_opts[:visibility]
        id, mode = image_opts[:visibility]
        unless %w[private unlisted public].include?(mode)
          $stderr.puts 'Error: visibility must be private, unlisted, or public'
          exit(EXIT_INVALID_ARGS)
        end
        set_image_visibility(id, mode, **creds).value
        puts "Image #{id} visibility set to #{mode}"
      elsif image_opts[:grant]
        id, key = image_opts[:grant]
        grant_image_access(id, key, **creds).value
        puts "Access granted to #{key} for image #{id}"
      elsif image_opts[:revoke]
        id, key = image_opts[:revoke]
        revoke_image_access(id, key, **creds).value
        puts "Access revoked from #{key} for image #{id}"
      elsif image_opts[:trusted]
        trusted = list_image_trusted(image_opts[:trusted], **creds).value
        if trusted.empty?
          puts 'No trusted keys'
        else
          trusted.each { |t| puts(t.is_a?(Hash) ? (t['api_key'] || t['public_key'] || t.to_json) : t.to_s) }
        end
      elsif image_opts[:transfer]
        id, key = image_opts[:transfer]
        transfer_image(id, key, **creds).value
        puts "Image #{id} transferred to #{key}"
      elsif image_opts[:spawn]
        result = spawn_from_image(image_opts[:spawn], name: image_opts[:name], ports: image_opts[:ports],
                                  bootstrap: image_opts[:bootstrap], network_mode: options[:network], **creds).value
        puts "Service spawned: #{result['service_id'] || result['id']}"
      elsif image_opts[:clone]
        result = clone_image(image_opts[:clone], name: image_opts[:name],
                             description: image_opts[:description], **creds).value
        puts "Image cloned: #{result['image_id'] || result['id']}"
      else
        cli_image_help
        exit(EXIT_INVALID_ARGS)
      end
    end

    # Print images table
    def cli_print_images_table(images)
      if images.empty?
        puts 'No images'
        return
      end

      puts format('%-38s %-20s %-10s %-10s %-20s', 'ID', 'NAME', 'VISIBILITY', 'SOURCE', 'CREATED')
      images.each do |img|
        puts format('%-38s %-20s %-10s %-10s %-20s',
                    img['image_id'] || img['id'] || '-',
                    (img['name'] || '-').to_s[0..19],
                    img['visibility'] || 'private',
                    (img['source_type'] || '-').to_s[0..9],
                    img['created_at'] || '-')
      end
    end

    # Print image info
    def cli_print_image_info(image)
      puts "ID: #{image['image_id'] || image['id']}"
      puts "Name: #{image['name']}" if image['name']
      puts "Description: #{image['description']}" if image['description']
      puts "Visibility: #{image['visibility']}" if image['visibility']
      puts "Source Type: #{image['source_type']}" if image['source_type']
      puts "Source ID: #{image['source_id']}" if image['source_id']
      puts "Size: #{image['size']}" if image['size']
      puts "Locked: #{image['locked']}" if image.key?('locked')
      puts "Created: #{image['created_at']}" if image['created_at']
    end

    # Image help
    def cli_image_help
      puts <<~HELP
        Image Management

        Usage:
          ruby un_async.rb image [options]

        Options:
          -l, --list                 List all images
          --owned                    List images you own
          --shared                   List images shared with you
          --public                   List public images
          --info ID                  Get image details
          --publish ID               Publish image (requires --source-type)
          --source-type TYPE         Source type: service or snapshot
          --delete ID                Delete image (sudo OTP)
          --lock ID                  Prevent deletion
          --unlock ID                Allow deletion (sudo OTP)
          --visibility ID MODE       Set visibility (private, unlisted, public)
          --grant ID KEY             Grant access to another API key
          --revoke ID KEY            Revoke access from an API key
          --trusted ID               List API keys with access
          --transfer ID KEY          Transfer ownership to another API key
          --spawn ID                 Spawn new service from image
          --clone ID                 Clone an image
          --name NAME                Name for published/cloned image or spawned service
          --description DESC         Description for published/cloned image
          --ports PORTS              Ports for spawned service (e.g. 80,443)
          --bootstrap CMD            Bootstrap command for spawned service
          -n, --network MODE         Network mode for spawned service

        Examples:
          ruby un_async.rb image --list
          ruby un_async.rb image --owned
          ruby un_async.rb image --publish svc123 --source-type service --name myimage
          ruby un_async.rb image --spawn img123 --name myservice --ports 80,443
          ruby un_async.rb image --visibility img123 public
          ruby un_async.rb image --grant img123 unsb-pk-xxxx-xxxx-xxxx-xxxx
      HELP
    end

    # True only for an absolute http(s) URL with a host and no control or
    # whitespace characters (safe to hand to a browser opener as one argv item)
    def safe_browser_url?(url)
      str = url.to_s
      return false if str.empty? || str =~ /[[:cntrl:][:space:]\x7f]/

      uri = URI.parse(str)
      %w[http https].include?(uri.scheme.to_s.downcase) && !uri.host.to_s.empty?
    rescue URI::InvalidURIError, ArgumentError
      false
    end

    # key --buy-credit: open our portal's buy credit page
    def cli_key_buy_credit(options)
      pk, = resolve_credentials(options[:public_key], options[:secret_key])
      url = begin
        buy_credit_url(pk, PORTAL_BASE)
      rescue ArgumentError => e
        $stderr.puts "Error: #{e.message}"
        exit(EXIT_INVALID_ARGS)
      end
      unless safe_browser_url?(url)
        $stderr.puts "Error: refusing to open unsafe buy credit URL: #{url.inspect}"
        exit(EXIT_INVALID_ARGS)
      end

      puts 'Opening buy credit page in browser...'
      puts "If browser doesn't open, visit: #{url}"
      # argv-form only: never a shell string, backticks, or `cmd /c start`
      argv = if RUBY_PLATFORM =~ /darwin/ then ['open', url]
             elsif RUBY_PLATFORM =~ /mswin|mingw|cygwin/ then ['rundll32', 'url.dll,FileProtocolHandler', url]
             else ['xdg-open', url]
             end
      begin
        pid = Process.spawn(*argv, in: File::NULL, out: File::NULL, err: File::NULL)
        Process.detach(pid)
      rescue StandardError
        nil # launch failure is not fatal; URL already printed
      end
      exit(EXIT_SUCCESS)
    end

    # Key command
    def cli_key(options)
      parser = parse_global_options(options) do
        puts 'Usage: ruby un_async.rb key [-p PUBLIC_KEY] [-k SECRET_KEY] [--buy-credit] [--rotate [--otp CODE]]'
        puts
        puts 'Check API key validity and show account info'
        puts '  --buy-credit  Open our portal to buy credit'
        puts '  --rotate      Rotate this key\'s secret (sudo OTP); updates accounts.csv'
        puts '  --otp CODE    Finish a rotation started without a terminal'
      end
      parser.on('--buy-credit', 'Buy credit') do
        options[:buy_credit] = true
      end
      parser.on('--rotate', 'Rotate this key\'s secret') do
        options[:rotate] = true
      end
      parser.on('--otp CODE', 'Finish a rotation started without a terminal') do |v|
        options[:otp] = v
      end
      parser.parse!(ARGV)

      return cli_key_rotate(options) if options[:rotate]
      return cli_key_buy_credit(options) if options[:buy_credit]

      # `un key` output per CLI_SPEC.md: no public key in the payload, so print
      # the one we signed with; expiry comes from valid_through (ms).
      pk, sk = resolve_credentials(options[:public_key], options[:secret_key])
      code = 200
      api_err = nil
      result = begin
        make_request_sync('POST', '/keys/validate', pk, sk, nil)
      rescue APIError => e
        raise if e.status_code.nil? || e.status_code.zero?
        code = e.status_code
        api_err = e
        begin
          JSON.parse(e.response_body.to_s)
        rescue JSON::ParserError
          {}
        end
      end
      result = {} unless result.is_a?(Hash)

      if code == 200
        state = result['status'] || (result['valid'] ? 'active' : 'invalid')
        reason = "status #{state}"
      elsif code == 401
        reason = (result['error'] || 'unauthorized').to_s
        state = case reason
                when ':expired', 'expired' then 'expired'
                when ':suspended', 'suspended' then 'suspended'
                else 'invalid'
                end
      elsif api_err && (api_err.credit_required? || api_err.rate_limited?)
        api_err.cli_lines.each { |l| $stderr.puts l }
        exit(EXIT_API_ERROR)
      else
        $stderr.puts "Error: HTTP #{code} #{result['message'] || result['error']}"
        exit(EXIT_API_ERROR)
      end

      if state != 'active'
        case state
        when 'expired'
          puts 'Expired'
          puts "Public Key: #{pk}"
          puts "To buy credit: Visit #{buy_credit_url(pk, PORTAL_BASE)}"
        when 'suspended'
          puts 'Suspended'
          puts "Public Key: #{pk}"
        else
          puts 'Invalid'
          puts "Public Key: #{pk}"
          puts "Reason: #{reason}"
        end
        exit(EXIT_AUTH_ERROR)
      end

      expires = 'N/A'
      remaining = 'N/A'
      if result['valid_through'].is_a?(Numeric)
        secs = (result['valid_through'] / 1000).floor
        expires = Time.at(secs).utc.strftime('%Y-%m-%dT%H:%M:%SZ')
        left = secs - Time.now.to_i
        remaining = left <= 0 ? 'expired' : "#{left / 86_400}d #{left % 86_400 / 3600}h #{left % 3600 / 60}m"
      end
      puts 'Valid'
      puts "Public Key: #{pk}"
      billing = key_billing(result)
      puts "Billing: #{billing}"
      puts "Concurrency: #{result['concurrency'].nil? ? 'N/A' : result['concurrency']}"
      puts "Credit: $#{result['credit_balance_usd']}" if billing == 'credit' && !result['credit_balance_usd'].nil?
      puts "Status: #{result['status'] || 'N/A'}"
      puts "Expires: #{expires}"
      puts "Time Remaining: #{remaining}"
    end

    # Billing from a /keys/validate payload: "billing" when set, else derived
    # from the deprecated "tier" (-1 free, 0 demo, other credit), else N/A.
    def key_billing(result)
      billing = result['billing']
      return billing if billing.is_a?(String) && !billing.empty?

      tier = result['tier']
      return 'N/A' unless tier.is_a?(Numeric)

      case tier
      when -1 then 'free'
      when 0 then 'demo'
      else 'credit'
      end
    end

    # The accounts.csv the CLI's credentials came from, or nil (flags / env vars).
    # Mirrors resolve_credentials' tiers.
    def credentials_csv_path(options)
      return nil if options[:public_key] && options[:secret_key]

      account = options[:account_index]
      has_account = account && account >= 0
      return nil if !has_account && ENV['UNSANDBOX_PUBLIC_KEY'] && ENV['UNSANDBOX_SECRET_KEY']

      index = has_account ? account : ENV.fetch('UNSANDBOX_ACCOUNT', '0').to_i
      [File.join(unsandbox_dir, 'accounts.csv'), 'accounts.csv'].find do |path|
        load_credentials_from_csv(path, index)
      end
    end

    # Replace the secret on the line whose first field is public_key. Every other
    # line, field, comment and the order stay as they are. Temp file (0600) + rename.
    def rewrite_accounts_csv(path, public_key, new_secret)
      lines = read_private_nofollow(path).split("\n", -1)
      idx = lines.index do |line|
        stripped = line.strip
        next false if stripped.empty? || stripped.start_with?('#')

        fields = line.split(',', -1)
        fields.length >= 2 && fields[0].strip == public_key
      end
      return false unless idx

      fields = lines[idx].split(',', -1)
      fields[1] = new_secret
      lines[idx] = fields.join(',')
      write_file_atomic_0600(path, lines.join("\n"))
      true
    end

    # POST /keys/self/rotate-secret with body {}, optionally with sudo headers.
    # @return [Array] [status_code, parsed_body_hash, raw_body, retry_after_header]
    def rotate_post(public_key, secret_key, otp = nil, challenge = nil)
      path = '/keys/self/rotate-secret'
      body = '{}'
      uri = URI.parse("#{API_BASE}#{path}")
      timestamp = Time.now.to_i
      headers = {
        'Authorization' => "Bearer #{public_key}",
        'X-Timestamp' => timestamp.to_s,
        'X-Signature' => sign_request(secret_key, timestamp, 'POST', path, body),
        'Content-Type' => 'application/json'
      }
      if otp
        headers['X-Sudo-OTP'] = otp
        headers['X-Sudo-Challenge'] = challenge.to_s
      end
      http = Net::HTTP.new(uri.host, uri.port)
      http.use_ssl = (uri.scheme == 'https')
      http.open_timeout = REQUEST_TIMEOUT
      http.read_timeout = REQUEST_TIMEOUT
      response = http.post(uri.request_uri, body, headers)
      data = begin
        JSON.parse(response.body.to_s)
      rescue JSON::ParserError
        {}
      end
      [response.code.to_i, data.is_a?(Hash) ? data : {}, response.body.to_s, response['Retry-After']]
    end

    # key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
    def cli_key_rotate(options)
      pk, sk = resolve_credentials(options[:public_key], options[:secret_key])
      dir = unsandbox_dir
      challenge_file = File.join(dir, "rotate-#{OpenSSL::Digest::SHA256.hexdigest(pk)[0, 16]}.challenge")

      if options[:otp]
        challenge = begin
          read_private_nofollow(challenge_file).strip
        rescue SystemCallError
          $stderr.puts 'Error: no rotation in progress; run: un key --rotate'
          exit(EXIT_INVALID_ARGS)
        end
        status, data, raw_body, retry_after = rotate_post(pk, sk, options[:otp].strip, challenge)
        # Keep the challenge on 400/401/403/429/5xx so the user can retry; it is
        # only spent on success or when the server says it is gone (404/410).
        if (status >= 200 && status < 300) || status == 404 || status == 410
          File.delete(challenge_file) if File.exist?(challenge_file)
        end
      else
        status, data, raw_body, retry_after = rotate_post(pk, sk)
        if status == 428
          challenge = data['challenge_id'].to_s
          if $stdin.tty?
            $stderr.puts 'One-time code emailed to the key owner.'
            $stderr.print 'Code: '
            $stderr.flush
            otp = $stdin.gets.to_s.strip
            if otp.empty?
              $stderr.puts 'Error: cancelled'
              exit(EXIT_ERROR)
            end
            status, data, raw_body, retry_after = rotate_post(pk, sk, otp, challenge)
          else
            FileUtils.mkdir_p(dir, mode: 0o700)
            File.chmod(0o700, dir)
            write_file_atomic_0600(challenge_file, challenge)
            puts 'One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE'
            return
          end
        end
      end

      if status != 200
        if status == 403 && data['error'] == 'email_required'
          $stderr.puts 'Error: this key has no email; add one or use POST /keys/recover'
          exit(EXIT_AUTH_ERROR)
        end
        if status == 401
          $stderr.puts 'Error: authentication failed'
          exit(EXIT_AUTH_ERROR)
        end
        err = APIError.from_http(status, raw_body, retry_after_header: retry_after, prefix: 'Key rotation failed')
        if err.credit_required? || err.rate_limited?
          err.cli_lines.each { |line| $stderr.puts line }
          exit(EXIT_API_ERROR)
        end
        $stderr.puts "Error: #{data['message'] || data['error'] || "HTTP #{status}"}"
        exit(EXIT_API_ERROR)
      end

      new_secret = data['secret']
      if new_secret.nil? || new_secret.empty?
        $stderr.puts 'Error: API returned no secret'
        exit(EXIT_API_ERROR)
      end

      csv_path = credentials_csv_path(options)
      if csv_path && rewrite_accounts_csv(csv_path, pk, new_secret)
        puts "Secret rotated. Updated #{csv_path} (public key #{pk})."
      else
        puts "New secret (shown once, store it now): #{new_secret}"
        puts 'Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.'
      end
    end

    # Languages command - list available languages
    def cli_languages(options)
      json_output = false
      parser = parse_global_options(options) do
        puts 'Usage: ruby un_async.rb languages [--json]'
        puts
        puts 'List available programming languages'
      end
      parser.on('--json', 'Output as JSON array') do
        json_output = true
      end
      parser.parse!(ARGV)

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }
      languages = get_languages(**creds).value

      if json_output
        puts JSON.generate(languages)
      else
        # One language per line (pipe-friendly)
        languages.each { |lang| puts lang }
      end
    end
  end
end

# CLI entry point
if __FILE__ == $0
  UnAsync.cli_main
end
