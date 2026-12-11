#!/usr/bin/env ruby
# frozen_string_literal: true

# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# unsandbox.com Ruby SDK (Synchronous)
#
# Library Usage:
#     require_relative 'un'
#
#     # Execute code synchronously
#     result = Un.execute_code("python", 'print("hello")')
#
#     # Execute asynchronously and get job_id
#     job_id = Un.execute_async("javascript", 'console.log("hello")')
#
#     # Wait for job completion with exponential backoff
#     result = Un.wait_for_job(job_id)
#
#     # List all jobs
#     jobs = Un.list_jobs
#
#     # Get supported languages (cached for 1 hour)
#     languages = Un.get_languages
#
#     # Snapshot operations
#     snapshot_id = Un.session_snapshot(session_id)
#
# CLI Usage:
#     ruby un.rb script.py                  # Execute Python script
#     ruby un.rb -s bash 'echo hello'       # Inline bash command
#     ruby un.rb session --list             # List sessions
#     ruby un.rb service --list             # List services
#     ruby un.rb snapshot --list            # List snapshots
#     ruby un.rb key                        # Check API key
#
# Authentication Priority (4-tier):
#     1. Method arguments (public_key:, secret_key:)
#     2. --account N flag (accounts.csv row N, overrides env vars)
#     3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
#     4. Config file (~/.unsandbox/accounts.csv, line 0 by default)
#     5. Local directory (./accounts.csv, line 0 by default)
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

require 'net/http'
require 'uri'
require 'time'
require 'json'
require 'openssl'
require 'fileutils'
require 'optparse'
require 'cgi'
require 'base64'
require 'securerandom'

# Unsandbox Ruby SDK module (synchronous)
module Un
  # API base URL
  API_BASE = ENV.fetch('UNSANDBOX_API_URL', 'https://api.unsandbox.com').sub(%r{/+\z}, '')

  # Portal base URL (platform logs, key renewal)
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

    # Execute code synchronously (blocks until completion)
    #
    # @param language [String] Programming language (e.g., "python", "javascript", "go")
    # @param code [String] Source code to execute
    # @param public_key [String, nil] Optional API key (uses credentials resolution if not provided)
    # @param secret_key [String, nil] Optional API secret (uses credentials resolution if not provided)
    # @param os [String, nil] Target OS: "linux" or "freebsd" (nil = API default, linux)
    # @param env [Hash, nil] Environment variables for the run ({ 'KEY' => 'VAL' })
    # @param input_files [Array<Hash>, nil] Files placed in /tmp/ ({ filename:, content: base64 })
    # @param network_mode [String, nil] "zerotrust" or "semitrusted"
    # @param vcpu [Integer, nil] vCPU count (1-8)
    # @return [Hash] Response hash containing stdout, stderr, exit code, etc.
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.execute_code("python", 'print("hello")')
    #     puts result["stdout"]  # => "hello\n"
    def execute_code(language, code, public_key: nil, secret_key: nil, os: nil,
                     env: nil, input_files: nil, network_mode: nil, vcpu: nil)
      data = with_os({ language: language, code: code }, os)
      apply_execute_extras(data, env: env, input_files: input_files, network_mode: network_mode, vcpu: vcpu)
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request(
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
        return wait_for_job(job_id, public_key: pk, secret_key: sk)
      end

      response
    end

    # Execute code asynchronously (returns immediately with job_id)
    #
    # @param language [String] Programming language (e.g., "python", "javascript")
    # @param code [String] Source code to execute
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [String] Job ID string
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     job_id = Un.execute_async("python", 'import time; time.sleep(10); print("done")')
    #     # Later...
    #     result = Un.wait_for_job(job_id)
    def execute_async(language, code, public_key: nil, secret_key: nil, os: nil)
      data = with_os({ language: language, code: code }, os)
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request(
        'POST',
        '/execute/async',
        pk,
        sk,
        data
      )
      response['job_id']
    end

    # Get current status/result of a job (single poll, no waiting)
    #
    # @param job_id [String] Job ID from execute_async
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Job response hash
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     job = Un.get_job(job_id)
    #     puts job["status"]  # => "running" or "completed"
    def get_job(job_id, public_key: nil, secret_key: nil)
      jid = validate_path_segment(job_id, 'job_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', "/jobs/#{jid}", pk, sk)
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
    # @return [Hash] Final job result when status is terminal (completed, failed, timeout, cancelled)
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails or timeout reached
    #
    # @example
    #     result = Un.wait_for_job(job_id, timeout: 60)
    #     puts result["stdout"]
    def wait_for_job(job_id, public_key: nil, secret_key: nil, timeout: 3600)
      pk, sk = resolve_credentials(public_key, secret_key)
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
          response = get_job(job_id, public_key: pk, secret_key: sk)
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
          # Some API versions nest stdout/stderr/exit_code/artifacts under
          # 'result'; flatten them, keeping status & job_id.
          if !response.key?('stdout') && response['result'].is_a?(Hash)
            response = response.merge(response['result']).merge(
              'status' => response['status'],
              'job_id' => response['job_id'] || job_id
            )
          end
          return response
        end

        # Still running, continue polling
      end
    end

    # Cancel a running job
    #
    # @param job_id [String] Job ID to cancel
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with cancellation confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.cancel_job(job_id)
    def cancel_job(job_id, public_key: nil, secret_key: nil)
      jid = validate_path_segment(job_id, 'job_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('DELETE', "/jobs/#{jid}", pk, sk)
    end

    # List all jobs for the authenticated account
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of job hashes
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     jobs = Un.list_jobs
    #     jobs.each { |job| puts "#{job['job_id']}: #{job['status']}" }
    def list_jobs(public_key: nil, secret_key: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request('GET', '/jobs', pk, sk)
      response.is_a?(Array) ? response : (response['jobs'] || [])
    end

    # Get list of supported programming languages
    #
    # Results are cached for 1 hour in ~/.unsandbox/languages.json
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<String>] List of language identifiers (e.g., ["python", "javascript", "go", ...])
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     languages = Un.get_languages
    #     puts languages.join(", ")
    def get_languages(public_key: nil, secret_key: nil)
      # Try cache first
      cached = load_languages_cache
      return cached if cached

      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request('GET', '/languages', pk, sk)
      languages = response['languages'] || []

      # Cache the result
      save_languages_cache(languages)
      languages
    end

    # Detect programming language from filename extension
    #
    # @param filename [String] Filename to detect language from (e.g., "script.py")
    # @return [String, nil] Language identifier (e.g., "python") or nil if unknown
    #
    # @example
    #     Un.detect_language("hello.py")   # => "python"
    #     Un.detect_language("script.js")  # => "javascript"
    #     Un.detect_language("main.go")    # => "go"
    #     Un.detect_language("unknown")    # => nil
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
    # @return [String] Snapshot ID
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     snapshot_id = Un.session_snapshot(session_id, name: "my-snapshot")
    def session_snapshot(session_id, public_key: nil, secret_key: nil, name: nil, ephemeral: false)
      pk, sk = resolve_credentials(public_key, secret_key)
      xid = validate_path_segment(session_id, 'session_id')
      data = { hot: ephemeral }
      data[:name] = name if name

      response = make_request('POST', "/sessions/#{xid}/snapshot", pk, sk, data)
      response['snapshot_id'] || response['id']
    end

    # Create a snapshot of a service
    #
    # @param service_id [String] Service ID to snapshot
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param name [String, nil] Optional snapshot name
    # @param hot [Boolean] Live snapshot without freezing the service (default false)
    # @return [String] Snapshot ID
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     snapshot_id = Un.service_snapshot(service_id, name: "production-backup")
    def service_snapshot(service_id, public_key: nil, secret_key: nil, name: nil, hot: false)
      pk, sk = resolve_credentials(public_key, secret_key)
      xid = validate_path_segment(service_id, 'service_id')
      data = { hot: hot ? true : false }
      data[:name] = name if name

      response = make_request('POST', "/services/#{xid}/snapshot", pk, sk, data)
      response['snapshot_id'] || response['id']
    end

    # List all snapshots
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of snapshot hashes
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     snapshots = Un.list_snapshots
    #     snapshots.each { |s| puts "#{s['snapshot_id']}: #{s['name']}" }
    def list_snapshots(public_key: nil, secret_key: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request('GET', '/snapshots', pk, sk)
      response['snapshots'] || []
    end

    # Get details of a specific snapshot
    #
    # @param snapshot_id [String] Snapshot ID to get details for
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Snapshot details hash containing:
    #   - id: Snapshot ID
    #   - name: Snapshot name
    #   - type: "session" or "service"
    #   - source_id: Original resource ID
    #   - hot: Whether snapshot preserves running state
    #   - locked: Whether snapshot is locked
    #   - created_at: Creation timestamp
    #   - size_bytes: Size in bytes
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     snapshot = Un.get_snapshot(snapshot_id)
    #     puts "Snapshot: #{snapshot['name']} (#{snapshot['type']})"
    def get_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(snapshot_id, 'snapshot_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', "/snapshots/#{sid}", pk, sk)
    end

    # Restore a snapshot
    #
    # @param snapshot_id [String] Snapshot ID to restore
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with restored resource info
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.restore_snapshot(snapshot_id)
    #     puts result["session_id"]  # or result["service_id"]
    def restore_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(snapshot_id, 'snapshot_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/snapshots/#{sid}/restore", pk, sk, {})
    end

    # Delete a snapshot
    #
    # @param snapshot_id [String] Snapshot ID to delete
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.delete_snapshot(snapshot_id)
    def delete_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(snapshot_id, 'snapshot_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request_with_sudo('DELETE', "/snapshots/#{sid}", pk, sk)
    end

    # Lock a snapshot to prevent deletion
    #
    # @param snapshot_id [String] Snapshot ID to lock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with lock confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.lock_snapshot(snapshot_id)
    def lock_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(snapshot_id, 'snapshot_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/snapshots/#{sid}/lock", pk, sk, {})
    end

    # Unlock a snapshot to allow deletion
    #
    # @param snapshot_id [String] Snapshot ID to unlock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with unlock confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.unlock_snapshot(snapshot_id)
    def unlock_snapshot(snapshot_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(snapshot_id, 'snapshot_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request_with_sudo('POST', "/snapshots/#{sid}/unlock", pk, sk, {})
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
    # @return [Hash] Response hash with cloned resource info (session_id or service_id)
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example Clone to session
    #     result = Un.clone_snapshot(snapshot_id, type: "session")
    #     puts result["session_id"]
    #
    # @example Clone to service
    #     result = Un.clone_snapshot(snapshot_id, type: "service", ports: [80, 443])
    #     puts result["service_id"]
    def clone_snapshot(snapshot_id, public_key: nil, secret_key: nil, name: nil, type: 'session', shell: nil, ports: nil)
      sid = validate_path_segment(snapshot_id, 'snapshot_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      data = { type: type }
      data[:name] = name if name
      data[:shell] = shell if shell
      data[:ports] = ports if ports
      make_request('POST', "/snapshots/#{sid}/clone", pk, sk, data)
    end

    # ============================================================================
    # Image Functions (LXD Container Images)
    # ============================================================================

    # Publish an LXD container image from a service or snapshot
    #
    # @param source_type [String] Source type ("service" or "snapshot")
    # @param source_id [String] ID of the service or snapshot to publish
    # @param name [String, nil] Optional name for the image
    # @param description [String, nil] Optional description for the image
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with image_id and other metadata
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example Publish from session
    #     result = Un.image_publish("session", session_id, name: "my-image")
    #     puts result["image_id"]
    #
    # @example Publish from service
    #     result = Un.image_publish("service", service_id, description: "Production snapshot")
    #     puts result["image_id"]
    def image_publish(source_type, source_id, name: nil, description: nil, public_key: nil, secret_key: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      data = { source_type: source_type, source_id: source_id }
      data[:name] = name if name
      data[:description] = description if description
      make_request('POST', '/images', pk, sk, data)
    end

    # List all images for the authenticated account
    #
    # @param filter_type [String, nil] Optional filter: "own", "shared", or "public"
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of image hashes
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example List all images
    #     images = Un.list_images
    #     images.each { |img| puts "#{img['image_id']}: #{img['name']}" }
    #
    # @example List only owned images
    #     owned = Un.list_images(filter_type: "owned")
    #
    # @example List shared images
    #     shared = Un.list_images(filter_type: "shared")
    def list_images(filter_type: nil, public_key: nil, secret_key: nil)
      ft = filter_type ? validate_path_segment(filter_type, 'filter_type') : nil
      pk, sk = resolve_credentials(public_key, secret_key)
      path = ft ? "/images/#{ft}" : '/images'
      response = make_request('GET', path, pk, sk)
      response['images'] || []
    end

    # List images owned by this API key (GET /images/owned)
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of image hashes
    def list_owned_images(public_key: nil, secret_key: nil)
      list_images(filter_type: 'owned', public_key: public_key, secret_key: secret_key)
    end

    # List images shared with this API key (GET /images/shared)
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of image hashes
    def list_shared_images(public_key: nil, secret_key: nil)
      list_images(filter_type: 'shared', public_key: public_key, secret_key: secret_key)
    end

    # List images marked public (GET /images/public)
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of image hashes
    def list_public_images(public_key: nil, secret_key: nil)
      list_images(filter_type: 'public', public_key: public_key, secret_key: secret_key)
    end

    # Get image details by ID
    #
    # @param image_id [String] Image ID to retrieve
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Image details hash
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     image = Un.get_image(image_id)
    #     puts "#{image['name']}: #{image['description']}"
    def get_image(image_id, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', "/images/#{iid}", pk, sk)
    end

    # Delete an image
    #
    # @param image_id [String] Image ID to delete
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.delete_image(image_id)
    def delete_image(image_id, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request_with_sudo('DELETE', "/images/#{iid}", pk, sk)
    end

    # Lock an image to prevent deletion
    #
    # @param image_id [String] Image ID to lock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with lock confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.lock_image(image_id)
    def lock_image(image_id, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/images/#{iid}/lock", pk, sk, {})
    end

    # Unlock an image to allow deletion
    #
    # @param image_id [String] Image ID to unlock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with unlock confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.unlock_image(image_id)
    def unlock_image(image_id, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request_with_sudo('POST', "/images/#{iid}/unlock", pk, sk, {})
    end

    # Set image visibility (private, unlisted, or public)
    #
    # @param image_id [String] Image ID to update
    # @param visibility [String] Visibility level: "private", "unlisted", or "public"
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with visibility confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example Make image public
    #     Un.set_image_visibility(image_id, "public")
    #
    # @example Make image private
    #     Un.set_image_visibility(image_id, "private")
    def set_image_visibility(image_id, visibility, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/images/#{iid}/visibility", pk, sk, { visibility: visibility })
    end

    # Grant access to an image for another API key
    #
    # @param image_id [String] Image ID to share
    # @param trusted_api_key [String] Public API key to grant access to
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with grant confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.grant_image_access(image_id, "unsb-pk-xxxxx-xxxxx-xxxxx-xxxxx")
    def grant_image_access(image_id, trusted_api_key, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/images/#{iid}/grant", pk, sk, { api_key: trusted_api_key })
    end

    # Revoke access to an image from another API key
    #
    # @param image_id [String] Image ID to revoke access from
    # @param trusted_api_key [String] Public API key to revoke access from
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with revoke confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.revoke_image_access(image_id, "unsb-pk-xxxxx-xxxxx-xxxxx-xxxxx")
    def revoke_image_access(image_id, trusted_api_key, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/images/#{iid}/revoke", pk, sk, { api_key: trusted_api_key })
    end

    # List API keys with access to an image
    #
    # @param image_id [String] Image ID to list trusted keys for
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of trusted API key hashes
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     trusted = Un.list_image_trusted(image_id)
    #     trusted.each { |t| puts t["api_key"] }
    def list_image_trusted(image_id, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request('GET', "/images/#{iid}/trusted", pk, sk)
      response['trusted_keys'] || response['trusted'] || []
    end

    # Transfer image ownership to another API key
    #
    # @param image_id [String] Image ID to transfer
    # @param to_api_key [String] Public API key to transfer ownership to
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with transfer confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.transfer_image(image_id, "unsb-pk-xxxxx-xxxxx-xxxxx-xxxxx")
    def transfer_image(image_id, to_api_key, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request_with_sudo('POST', "/images/#{iid}/transfer", pk, sk, { to_api_key: to_api_key })
    end

    # Spawn a new service from an image
    #
    # @param image_id [String] Image ID to spawn from
    # @param name [String, nil] Optional name for the service
    # @param ports [Array<Integer>, nil] Optional ports to expose
    # @param bootstrap [String, nil] Optional bootstrap script
    # @param network_mode [String] Network mode ("zerotrust" or "semitrusted", default: "zerotrust")
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with service_id and other metadata
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example Spawn with defaults
    #     result = Un.spawn_from_image(image_id)
    #     puts result["service_id"]
    #
    # @example Spawn with custom config
    #     result = Un.spawn_from_image(image_id, name: "web", ports: [80, 443], network_mode: "semitrusted")
    #     puts result["service_id"]
    def spawn_from_image(image_id, name: nil, ports: nil, bootstrap: nil, network_mode: 'zerotrust', public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      data = { network_mode: network_mode }
      data[:name] = name if name
      data[:ports] = ports if ports
      data[:bootstrap] = bootstrap if bootstrap
      make_request('POST', "/images/#{iid}/spawn", pk, sk, data)
    end

    # Clone an image to create a new image
    #
    # @param image_id [String] Image ID to clone
    # @param name [String, nil] Optional name for the cloned image
    # @param description [String, nil] Optional description for the cloned image
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with new image_id
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.clone_image(image_id, name: "my-clone", description: "Cloned from production")
    #     puts result["image_id"]
    def clone_image(image_id, name: nil, description: nil, public_key: nil, secret_key: nil)
      iid = validate_path_segment(image_id, 'image_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      data = {}
      data[:name] = name if name
      data[:description] = description if description
      make_request('POST', "/images/#{iid}/clone", pk, sk, data)
    end

    # ============================================================================
    # Session Functions
    # ============================================================================

    # List all sessions for the authenticated account
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of session hashes
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     sessions = Un.list_sessions
    #     sessions.each { |s| puts "#{s['id']}: #{s['status']}" }
    def list_sessions(public_key: nil, secret_key: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request('GET', '/sessions', pk, sk)
      response['sessions'] || []
    end

    # Get session details by ID
    #
    # @param session_id [String] Session ID to retrieve
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Session details hash
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     session = Un.get_session(session_id)
    #     puts session["status"]
    def get_session(session_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(session_id, 'session_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', "/sessions/#{sid}", pk, sk)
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
    # @param os [String, nil] Target OS: "linux" or "freebsd" (nil = API default, linux)
    # @return [Hash] Response hash with session_id and container_name
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.create_session("bash", network_mode: "semitrusted")
    #     puts result["session_id"]
    def create_session(language, public_key: nil, secret_key: nil, network_mode: 'zerotrust', ttl: 3600, multiplexer: nil, vcpu: 1, os: nil, audit: false, input_files: nil)
      os = normalize_os(os) unless os.nil?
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
      make_request('POST', '/sessions', pk, sk, data)
    end

    # Delete (terminate) a session
    #
    # @param session_id [String] Session ID to delete
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.delete_session(session_id)
    def delete_session(session_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(session_id, 'session_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('DELETE', "/sessions/#{sid}", pk, sk)
    end

    # Freeze a session (pause execution, reduce resource usage)
    #
    # @param session_id [String] Session ID to freeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with freeze confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.freeze_session(session_id)
    def freeze_session(session_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(session_id, 'session_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/sessions/#{sid}/freeze", pk, sk, {})
    end

    # Unfreeze a session (resume execution)
    #
    # @param session_id [String] Session ID to unfreeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with unfreeze confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.unfreeze_session(session_id)
    def unfreeze_session(session_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(session_id, 'session_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/sessions/#{sid}/unfreeze", pk, sk, {})
    end

    # Boost a session (increase vCPU allocation)
    #
    # @param session_id [String] Session ID to boost
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param vcpu [Integer, nil] Optional target vCPU count (1-8)
    # @return [Hash] Response hash with boost confirmation
    # @raise [ArgumentError] If vcpu is out of range (1-8)
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.boost_session(session_id)
    def boost_session(session_id, public_key: nil, secret_key: nil, vcpu: nil)
      sid = validate_path_segment(session_id, 'session_id')
      payload = {}
      unless vcpu.nil?
        vcpu_int = vcpu.to_i
        raise ArgumentError, "vcpu must be between 1 and 8 (got #{vcpu})" unless vcpu_int >= 1 && vcpu_int <= 8

        payload[:vcpu] = vcpu_int
      end
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/sessions/#{sid}/boost", pk, sk, payload)
    end

    # Unboost a session (reduce vCPU allocation)
    #
    # @param session_id [String] Session ID to unboost
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with unboost confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.unboost_session(session_id)
    def unboost_session(session_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(session_id, 'session_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/sessions/#{sid}/unboost", pk, sk, {})
    end

    # Execute a shell command in an existing session
    # Note: This is for non-interactive command execution, not for WebSocket shell access
    #
    # @param session_id [String] Session ID to execute command in
    # @param command [String] Command to execute
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with command output
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.shell_session(session_id, "ls -la")
    #     puts result["stdout"]
    def shell_session(session_id, command, public_key: nil, secret_key: nil)
      sid = validate_path_segment(session_id, 'session_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request('POST', "/sessions/#{sid}/execute", pk, sk, { language: 'bash', code: command })

      job_id = response.is_a?(Hash) ? response['job_id'] : nil
      status = response.is_a?(Hash) ? response['status'] : nil
      if job_id && !job_id.to_s.empty? &&
         ((!response.key?('stdout') && !response.key?('output') &&
           !%w[completed failed timeout cancelled].include?(status)) ||
          %w[pending running queued].include?(status))
        validate_path_segment(job_id, 'job_id')
        return wait_for_job(job_id, public_key: pk, secret_key: sk)
      end

      response
    end

    # ============================================================================
    # Service Functions
    # ============================================================================

    # List all services for the authenticated account
    #
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Array<Hash>] List of service hashes
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     services = Un.list_services
    #     services.each { |s| puts "#{s['id']}: #{s['name']} (#{s['state']})" }
    def list_services(public_key: nil, secret_key: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      response = make_request('GET', '/services', pk, sk)
      response['services'] || []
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
    # @param service_type [String, nil] Service type for SRV records (e.g., "minecraft")
    # @param unfreeze_on_demand [Boolean] If true, service will auto-wake on HTTP request (default: false)
    # @param input_files [Array<Hash>, nil] Optional list of hashes with "filename" and "content" (base64)
    # @param os [String, nil] Target OS: "linux" or "freebsd" (nil = API default, linux)
    # @return [Hash] Response hash with service_id
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.create_service("web", [80, 443], "apt install -y nginx && nginx")
    #     puts result["service_id"]
    def create_service(name, ports, bootstrap, public_key: nil, secret_key: nil, network_mode: 'semitrusted', vcpu: 1, custom_domains: nil, service_type: nil, unfreeze_on_demand: false, input_files: nil, os: nil)
      os = normalize_os(os) unless os.nil?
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
      make_request('POST', '/services', pk, sk, data)
    end

    # Get service details by ID
    #
    # @param service_id [String] Service ID to retrieve
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Service details hash
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     service = Un.get_service(service_id)
    #     puts service["status"]
    def get_service(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', "/services/#{sid}", pk, sk)
    end

    # Update a service (e.g., resize vCPU)
    #
    # @param service_id [String] Service ID to update
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param vcpu [Integer, nil] New vCPU count (1-8)
    # @param name [String, nil] New service name
    # @return [Hash] Response hash with update confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.update_service(service_id, vcpu: 4)
    def update_service(service_id, public_key: nil, secret_key: nil, vcpu: nil, name: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      data = {}
      data[:vcpu] = vcpu if vcpu
      data[:name] = name if name
      make_request('PATCH', "/services/#{sid}", pk, sk, data)
    end

    # Delete (destroy) a service
    #
    # @param service_id [String] Service ID to delete
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.delete_service(service_id)
    def delete_service(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request_with_sudo('DELETE', "/services/#{sid}", pk, sk)
    end

    # Freeze a service (stop container, reduce resource usage)
    #
    # @param service_id [String] Service ID to freeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with freeze confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.freeze_service(service_id)
    def freeze_service(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/services/#{sid}/freeze", pk, sk, {})
    end

    # Unfreeze a service (start container)
    #
    # @param service_id [String] Service ID to unfreeze
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with unfreeze confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.unfreeze_service(service_id)
    def unfreeze_service(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/services/#{sid}/unfreeze", pk, sk, {})
    end

    # Lock a service to prevent deletion
    #
    # @param service_id [String] Service ID to lock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with lock confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.lock_service(service_id)
    def lock_service(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/services/#{sid}/lock", pk, sk, {})
    end

    # Unlock a service to allow deletion
    #
    # @param service_id [String] Service ID to unlock
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with unlock confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.unlock_service(service_id)
    def unlock_service(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request_with_sudo('POST', "/services/#{sid}/unlock", pk, sk, {})
    end

    # Update custom domains for a service
    #
    # @param service_id [String] Service ID
    # @param domains [Array<String>] List of domain strings
    # @param action [String] 'custom_domains' (replace), 'add' (merge), or 'remove' (subtract)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with updated domains
    # @raise [ArgumentError] If action is invalid
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    def update_service_domains(service_id, domains, action: 'custom_domains', public_key: nil, secret_key: nil)
      action_str = action.to_s
      unless %w[custom_domains add remove].include?(action_str)
        raise ArgumentError, "Invalid action '#{action}': must be 'custom_domains', 'add', or 'remove'"
      end
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      clean_domains = Array(domains).map { |d| d.to_s.strip }.reject(&:empty?)
      make_request('PUT', "/services/#{sid}/domains", pk, sk, { action_str => clean_domains })
    end

    # Set unfreeze-on-demand for a service
    #
    # When enabled, a frozen service will automatically wake when it receives an HTTP request.
    #
    # @param service_id [String] Service ID to update
    # @param enabled [Boolean] Whether to enable unfreeze-on-demand
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with update confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.set_unfreeze_on_demand(service_id, true)
    def set_unfreeze_on_demand(service_id, enabled, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('PATCH', "/services/#{sid}", pk, sk, { unfreeze_on_demand: enabled })
    end

    # Set show-freeze-page for a service
    #
    # When enabled, frozen services show a freeze page instead of 502 error.
    #
    # @param service_id [String] Service ID to update
    # @param enabled [Boolean] Whether to enable show-freeze-page
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with update confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.set_show_freeze_page(service_id, true)
    def set_show_freeze_page(service_id, enabled, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('PATCH', "/services/#{sid}", pk, sk, { show_freeze_page: enabled })
    end

    # Get service logs (bootstrap output)
    #
    # @param service_id [String] Service ID to get logs for
    # @param all [Boolean] If true, get all logs; if false, get last 9000 lines (default: false)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with log content
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     logs = Un.get_service_logs(service_id)
    #     puts logs["log"]
    def get_service_logs(service_id, all: false, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      path = "/services/#{sid}/logs"
      path += '?all=true' if all
      make_request('GET', path, pk, sk)
    end

    # Get service environment vault status
    #
    # @param service_id [String] Service ID to get env status for
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with vault status (has_vault, count, updated_at)
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     status = Un.get_service_env(service_id)
    #     puts "Variables: #{status['count']}"
    def get_service_env(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', "/services/#{sid}/env", pk, sk)
    end

    # Set service environment variables (replaces existing vault)
    #
    # @param service_id [String] Service ID to set env for
    # @param env [String] Environment content in .env format (KEY=VALUE per line)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.set_service_env(service_id, "API_KEY=secret\nDEBUG=true")
    def set_service_env(service_id, env, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      # This endpoint uses text/plain content type and PUT method
      make_request_text('PUT', "/services/#{sid}/env", pk, sk, env)
    end

    # Delete service environment vault
    #
    # @param service_id [String] Service ID to delete env for
    # @param keys [Array<String>, nil] Specific keys to delete (nil = delete entire vault)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with deletion confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example Delete entire vault
    #     Un.delete_service_env(service_id)
    #
    # @example Delete specific keys (if API supports it)
    #     Un.delete_service_env(service_id, keys: ["API_KEY", "DEBUG"])
    def delete_service_env(service_id, keys: nil, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      if keys
        make_request('DELETE', "/services/#{sid}/env", pk, sk, { keys: keys })
      else
        make_request('DELETE', "/services/#{sid}/env", pk, sk)
      end
    end

    # Export service environment vault (returns .env format)
    #
    # @param service_id [String] Service ID to export env from
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with env content
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.export_service_env(service_id)
    #     puts result["env"]  # API_KEY=secret\nDEBUG=true
    def export_service_env(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/services/#{sid}/env/export", pk, sk, {})
    end

    # Redeploy a service (re-run bootstrap script)
    #
    # @param service_id [String] Service ID to redeploy
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param bootstrap [String, nil] New bootstrap script (optional)
    # @param input_files [Array<Hash>, nil] Optional list of hashes with "filename" and "content" (base64)
    # @return [Hash] Response hash with redeploy confirmation
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.redeploy_service(service_id)
    def redeploy_service(service_id, public_key: nil, secret_key: nil, bootstrap: nil, input_files: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      data = {}
      data[:bootstrap] = bootstrap if bootstrap
      data[:input_files] = input_files if input_files && !input_files.empty?
      make_request('POST', "/services/#{sid}/redeploy", pk, sk, data)
    end

    # Execute a command in a running service
    #
    # @param service_id [String] Service ID to execute command in
    # @param command [String] Command to execute
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @param timeout [Integer] Command timeout in milliseconds (default: 30000)
    # @return [Hash] Response hash with command output (stdout, stderr, exit_code)
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     result = Un.execute_in_service(service_id, "ls -la")
    #     puts result["stdout"]
    def execute_in_service(service_id, command, public_key: nil, secret_key: nil, timeout: 30_000)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)

      # Start async execution
      response = make_request('POST', "/services/#{sid}/execute", pk, sk, {
                                command: command,
                                timeout: timeout
                              })

      job_id = response['job_id']
      return response unless job_id

      # Poll for completion
      wait_for_job(job_id, public_key: pk, secret_key: sk, timeout: (timeout / 1000) + 10)
    end

    # Resize a service's vCPU allocation
    #
    # @param service_id [String] Service ID to resize
    # @param vcpu [Integer] Number of vCPUs (1-8 typically)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] Response hash with updated service info
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails
    #
    # @example
    #     Un.resize_service(service_id, 4)
    def resize_service(service_id, vcpu, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('PATCH', "/services/#{sid}", pk, sk, { vcpu: vcpu })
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
    # @return [Hash] New service (id, forked_from, fork_ms, ...)
    #
    # @example
    #     Un.service_fork('myapp', name: 'myapp-staging')
    def service_fork(service_id, name: nil, ports: nil, vcpu: nil, network: nil, start: nil,
                     public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      body = build_fork_body(name: name, ports: ports, vcpu: vcpu, network: network, start: start)
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('POST', "/services/#{sid}/fork", pk, sk, body)
    end

    # Get a service's cron entries (GET /services/{id}/cron)
    #
    # @return [Hash] Cron state and entries
    def service_cron_get(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', "/services/#{sid}/cron", pk, sk)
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
    # @return [Hash] Updated cron state
    def service_cron_set(service_id, schedule, command = nil, max_unattended = nil,
                         public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      body = build_cron_set_body(schedule, command, max_unattended)
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('PUT', "/services/#{sid}/cron", pk, sk, body)
    end

    # Load cron entries from /etc/crontabs/root in the service
    # (PUT /services/{id}/cron with {"sync_crontab": true})
    #
    # @return [Hash] Updated cron state
    def service_cron_sync(service_id, max_unattended = nil, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      body = with_max_unattended({ 'sync_crontab' => true }, max_unattended)
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('PUT', "/services/#{sid}/cron", pk, sk, body)
    end

    # Remove all of a service's cron entries (DELETE /services/{id}/cron)
    #
    # @return [Hash] Response hash
    def service_cron_clear(service_id, public_key: nil, secret_key: nil)
      sid = validate_path_segment(service_id, 'service_id')
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('DELETE', "/services/#{sid}/cron", pk, sk)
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
    # @return [Hash] Response hash with validation result and account info
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If API request fails or keys invalid
    #
    # @example
    #     result = Un.validate_keys
    #     puts result["valid"]  # true or false
    def validate_keys(public_key: nil, secret_key: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      # Note: This endpoint is on the portal, not API, but we use same auth
      make_request('POST', '/keys/validate', pk, sk, nil)
    end

    # ============================================================================
    # Key Self, Buy Credit & Invoices (parity with un.c)
    # ============================================================================

    # Get our key's account details (GET /keys/self, HMAC-signed)
    #
    # @return [Hash] paid, billing, balance_usd, concurrency_max, features,
    #   free_allowance, buy_credit_url, fund, ...
    def keys_self(public_key: nil, secret_key: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      make_request('GET', '/keys/self', pk, sk)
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
    # @return [Hash] id/invoice_id, checkout_url or payment_address, status_url, handoff_message, ...
    # @raise [ArgumentError] Unsupported coin, invalid amount, below minimum, or CARD without key
    def create_invoice(amount_usd, payment_method = 'CARD', public_key: nil, portal_base: nil)
      base = portal_base_url(portal_base)
      body = build_invoice_body(amount_usd, payment_method, invoice_public_key(public_key))
      portal_post_json("#{base}/api/invoices", body)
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

    # ============================================================================
    # PaaS Logs Functions
    # ============================================================================

    # Platform logs live on the portal (RequireLogAccess, partner keys), not the API host:
    # GET {PORTAL_BASE}/logs/{api|portal|pool/NODE|all}[/stream]. HMAC signs the path only.

    # Validate a single URL path segment (resource ID or filter type).
    # Rejects empty values, traversal ('..'), '/', '?', '#', whitespace, and control chars.
    def validate_path_segment(value, name = 'id')
      s = value.to_s
      if s.empty? || s == '.' || s == '..' || s !~ /\A[A-Za-z0-9._-]+\z/
        raise ArgumentError, "Invalid #{name}: must match ^[A-Za-z0-9._-]+$"
      end
      URI.encode_www_form_component(s)
    end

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
        "#{k}=#{v.to_s.b.gsub(/[^A-Za-z0-9\-_.~]/) { |c| format('%%%02X', c.ord) }}"
      end
      parts.empty? ? '' : "?#{parts.join('&')}"
    end

    # Signed GET to the portal. Without a block returns the Net::HTTPResponse;
    # with a block yields the streaming response.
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

    # Fetch batch logs from the portal (partner log access)
    #
    # @param source [String] Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
    # @param lines [Integer] Number of lines to fetch (1-10000)
    # @param since [String] Time window - "1m", "5m", "1h", "1d"
    # @param grep [String, nil] Optional filter pattern
    # @param level [String, nil] Optional minimum level (debug, info, notice, warning, err, crit)
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @return [Hash] {"source","lines"=>[...]} or, for "all", {"sources","lines"=>[{"source","line"}]}
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If the request fails
    #
    # @example
    #     logs = Un.logs_fetch(source: 'api', lines: 50, since: '5m')
    def logs_fetch(source: 'all', lines: 100, since: '5m', grep: nil,
                   public_key: nil, secret_key: nil, level: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      n = lines.to_i.clamp(1, 10_000)
      response = portal_logs_get(logs_path(source), logs_query(lines: n, since: since, grep: grep, level: level), pk, sk)
      unless response.code.to_i == 200
        raise APIError.from_response(response)
      end
      JSON.parse(response.body)
    end

    # Stream logs from the portal via Server-Sent Events (one connection)
    #
    # Blocks until interrupted or server closes connection.
    #
    # @param source [String] Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
    # @param grep [String, nil] Optional filter pattern
    # @param level [String, nil] Optional minimum level
    # @param public_key [String, nil] Optional API key
    # @param secret_key [String, nil] Optional API secret
    # @yield [source, line] Called for each log line received
    # @raise [CredentialsError] If no credentials found
    # @raise [APIError] If the request fails
    #
    # @example
    #     Un.logs_stream(source: 'api') do |src, line|
    #       puts "[#{src}] #{line}"
    #     end
    def logs_stream(source: 'all', grep: nil, public_key: nil, secret_key: nil, level: nil)
      pk, sk = resolve_credentials(public_key, secret_key)
      portal_logs_get(logs_path(source, true), logs_query(grep: grep, level: level), pk, sk, stream: true) do |response|
        unless response.code.to_i == 200
          raise APIError.from_response(response, body: response.read_body)
        end
        buf = +''
        response.read_body do |chunk|
          sse_feed(buf, chunk) do |src, line|
            src ||= source
            if block_given?
              yield src, line
            else
              puts format('%-12s %s', src, line)
              $stdout.flush
            end
          end
        end
      end
    end

    # ============================================================================
    # Utility Functions
    # ============================================================================

    SDK_VERSION = '4.4.0'

    # Thread-local storage for last error
    @last_error = nil

    # Already inside `class << self`, so these define Un.last_error_value and
    # Un.cli_account_index directly (a nested `class << self` would not).
    attr_accessor :last_error_value
    # CLI-set account index (-1 means not specified). When >= 0, takes
    # priority over env vars in resolve_credentials.
    attr_writer :cli_account_index

    def cli_account_index
      @cli_account_index || -1
    end

    # Get the SDK version string
    #
    # @return [String] Version string (e.g., "4.4.0")
    #
    # @example
    #     puts Un.version  # "4.4.0"
    def version
      SDK_VERSION
    end

    # Check if the API is healthy and responding
    #
    # @return [Boolean] true if API is healthy, false otherwise
    #
    # @example
    #     if Un.health_check
    #       puts "API is healthy"
    #     end
    def health_check
      uri = URI("#{API_BASE}/health")
      http = Net::HTTP.new(uri.host, uri.port)
      http.use_ssl = (uri.scheme == 'https')
      http.open_timeout = 10
      http.read_timeout = 10
      response = http.request(Net::HTTP::Get.new(uri.request_uri))
      response.code == '200'
    rescue StandardError => e
      Un.last_error_value = "Health check failed: #{e.message}"
      false
    end

    # Get the last error message
    #
    # @return [String, nil] Last error message or nil
    #
    # @example
    #     result = Un.health_check
    #     puts Un.last_error unless result
    def last_error
      Un.last_error_value
    end

    # Sign a message using HMAC-SHA256
    #
    # This is the underlying signing function used for request authentication.
    # Exposed for testing and debugging purposes.
    #
    # @param secret_key [String] The secret key for signing
    # @param message [String] The message to sign
    # @return [String] 64-character lowercase hex string
    #
    # @example
    #     signature = Un.hmac_sign("secret", "message")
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
    #   2. account_index >= 0 (explicit --account N flag) → CSV row N
    #   3. Environment variables
    #   4. Default CSV lookup (account 0 or UNSANDBOX_ACCOUNT env)
    #
    # @param public_key [String, nil] Explicit public key
    # @param secret_key [String, nil] Explicit secret key
    # @param account_index [Integer, nil] Account index for CSV files (-1 means not specified)
    # @return [Array<String>] [public_key, secret_key]
    # @raise [CredentialsError] If no credentials found
    def resolve_credentials(public_key = nil, secret_key = nil, account_index = nil)
      # Tier 1: Method arguments
      return [public_key, secret_key] if public_key && secret_key

      # Resolve effective account_index: parameter takes precedence, then CLI-set value
      effective_index = account_index
      effective_index = Un.cli_account_index if effective_index.nil?

      # Tier 2: Explicit account_index (--account N) → load from CSV row N before env vars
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

    # Make an authenticated HTTP request to the API
    #
    # @param method [String] HTTP method (GET, POST, DELETE)
    # @param path [String] API path
    # @param public_key [String] API public key
    # @param secret_key [String] API secret key
    # @param data [Hash, nil] Request body data
    # @return [Hash] Parsed JSON response
    # @raise [APIError] If request fails
    def make_request(method, path, public_key, secret_key, data = nil)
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

    # Make an authenticated HTTP request with sudo OTP challenge handling.
    #
    # If the server returns 428 (Precondition Required), prompts for OTP
    # and retries the request with X-Sudo-OTP and X-Sudo-Challenge headers.
    #
    # Used for destructive operations: service destroy/unlock, snapshot delete/unlock,
    # image delete/unlock.
    #
    # @param method [String] HTTP method (GET, POST, DELETE)
    # @param path [String] API path
    # @param public_key [String] API public key
    # @param secret_key [String] API secret key
    # @param data [Hash, nil] Request body data
    # @return [Hash] Parsed JSON response
    # @raise [APIError] If request fails
    def make_request_with_sudo(method, path, public_key, secret_key, data = nil)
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

      # Handle 428 sudo OTP challenge
      if response.code.to_i == 428
        challenge_id = ''
        begin
          challenge_data = JSON.parse(response.body)
          challenge_id = challenge_data['challenge_id'] || ''
        rescue JSON::ParserError
          # Ignore JSON parse errors
        end

        $stderr.puts "\e[33mConfirmation required. Check your email for a one-time code.\e[0m"
        # Only prompt on a real terminal; a piped stdin may still carry our code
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

        raise APIError, 'Operation cancelled' if otp.nil? || otp.empty?

        # Retry with sudo headers
        retry_timestamp = Time.now.to_i
        retry_signature = sign_request(secret_key, retry_timestamp, method, path, data ? body : nil)

        retry_headers = {
          'Authorization' => "Bearer #{public_key}",
          'X-Timestamp' => retry_timestamp.to_s,
          'X-Signature' => retry_signature,
          'Content-Type' => 'application/json',
          'X-Sudo-OTP' => otp,
          'X-Sudo-Challenge' => challenge_id
        }

        response = case method
                   when 'GET'
                     http.get(uri.request_uri, retry_headers)
                   when 'POST'
                     http.post(uri.request_uri, body, retry_headers)
                   when 'PATCH'
                     http.patch(uri.request_uri, body, retry_headers)
                   when 'PUT'
                     http.put(uri.request_uri, body, retry_headers)
                   when 'DELETE'
                     req = Net::HTTP::Delete.new(uri.request_uri, retry_headers)
                     req.body = body if data
                     http.request(req)
                   else
                     raise APIError, "Unsupported HTTP method: #{method}"
                   end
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

    # Make an authenticated HTTP request with text/plain content type
    #
    # @param method [String] HTTP method (PUT)
    # @param path [String] API path
    # @param public_key [String] API public key
    # @param secret_key [String] API secret key
    # @param body [String] Plain text request body
    # @return [Hash] Parsed JSON response
    # @raise [APIError] If request fails
    def make_request_text(method, path, public_key, secret_key, body)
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
      Un.cli_account_index = options[:account_index]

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
        unsandbox.com Ruby SDK - Secure Code Execution

        Usage:
          ruby un.rb [options] <source_file>      Execute code file
          ruby un.rb [options] -s LANG 'code'     Execute inline code
          ruby un.rb session [options]            Manage sessions
          ruby un.rb service [options]            Manage services
          ruby un.rb snapshot [options]           Manage snapshots
          ruby un.rb key                          Check API key
          ruby un.rb key --buy-credit             Buy credit in browser
          ruby un.rb key --rotate [--otp CODE]    Rotate key secret (sudo OTP)
          ruby un.rb paas logs [options]          Platform logs (partner keys; -h for options)
          ruby un.rb languages [--json]           List available languages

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
          ruby un.rb script.py
          ruby un.rb -s python 'print("hello")'
          ruby un.rb -n semitrusted crawler.py
          ruby un.rb session --list
          ruby un.rb service --name web --ports 80 --bootstrap "python -m http.server 80"
      HELP
    end

    PAAS_LOGS_HELP = <<~HELP
      Usage: un.rb paas logs [options]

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

    # Cursor file path, or nil when no home directory can be determined
    # (an empty HOME must never resolve to '/.unsandbox/paas_log_cursor').
    def log_cursor_path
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

    # Read cursor file +path+ (symlinks refused) as a since= window, or nil.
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
        $stderr.puts "Usage: un.rb paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs"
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
      cursor_default = cursor_file.nil?
      cursor_path = cursor_default ? log_cursor_path : cursor_file
      begin
        public_key, secret_key = resolve_credentials(pk, sk, account)
      rescue CredentialsError => e
        $stderr.puts "Error: #{e.message}"
        return 1
      end
      begin
        url_path = logs_path(source, follow)
      rescue ArgumentError => e
        $stderr.puts "Error: #{e.message}"
        return 1
      end
      since ||= read_log_cursor(cursor_path) || '5m'
      if follow
        return paas_logs_follow(source, grep, level, public_key, secret_key,
                                cursor_path: cursor_path, cursor_default: cursor_default)
      end

      begin
        response = portal_logs_get(url_path, logs_query(lines: lines, since: since, grep: grep, level: level),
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
      begin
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
            err = APIError.from_http(status, body, retry_after_header: retry_after_header)
            sleep rate_limit_delay(err, rate_limited)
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
        # Ctrl+C anywhere (streaming, 429 backoff, reconnect sleep): exit cleanly
        write_log_cursor(cursor_path, default_path: cursor_default)
        0
      end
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
        opts.on('--account N', Integer, 'Use credentials from accounts.csv row N') do |v|
          options[:account_index] = v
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

      # Execute the code. -a requests artifacts; -o DIR implies -a.
      want_artifacts = options[:artifacts] || options[:output]
      extras = cli_execute_extras(options)
      result = if want_artifacts
                 pk, sk = resolve_credentials(options[:public_key], options[:secret_key])
                 data = with_os({ language: language, code: code, return_artifact: true }, options[:os])
                 apply_execute_extras(data, **extras)
                 make_request('POST', '/execute', pk, sk, data)
               else
                 execute_code(
                   language,
                   code,
                   public_key: options[:public_key],
                   secret_key: options[:secret_key],
                   os: options[:os],
                   **extras
                 )
               end

      # HTTP 202 / queued job: poll until terminal (bounded) before reporting.
      if !result['job_id'].to_s.empty? &&
         (!result.key?('stdout') || %w[pending running queued].include?(result['status']))
        pk, sk = resolve_credentials(options[:public_key], options[:secret_key])
        result = wait_for_job(result['job_id'], public_key: pk, secret_key: sk, timeout: 600)
      end

      # Output results
      cli_print_execute_result(result)

      failures = want_artifacts ? save_artifacts(result['artifacts'], options[:output]) : 0
      exit(1) if failures.positive?

      # Propagate the remote exit code (clamped to 1..255 so e.g. 256 never
      # wraps to a false success).
      rc = result['exit_code'].to_i
      rc = 1 if rc.zero? && %w[failed timeout cancelled].include?(result['status'])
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
            content: Base64.strict_encode64(File.binread(fpath))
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
        sessions = list_sessions(**creds)
        cli_print_sessions_table(sessions)
      elsif session_opts[:kill]
        result = delete_session(session_opts[:kill], **creds)
        puts "Session #{session_opts[:kill]} terminated"
      elsif session_opts[:freeze]
        result = freeze_session(session_opts[:freeze], **creds)
        puts "Session #{session_opts[:freeze]} frozen"
      elsif session_opts[:unfreeze]
        result = unfreeze_session(session_opts[:unfreeze], **creds)
        puts "Session #{session_opts[:unfreeze]} unfrozen"
      elsif session_opts[:boost]
        boost_vcpu = options[:vcpu_set] ? options[:vcpu] : nil
        result = boost_session(session_opts[:boost], vcpu: boost_vcpu, **creds)
        puts "Session #{session_opts[:boost]} boosted"
      elsif session_opts[:unboost]
        result = unboost_session(session_opts[:unboost], **creds)
        puts "Session #{session_opts[:unboost]} unboosted"
      elsif session_opts[:snapshot]
        snapshot_id = session_snapshot(
          session_opts[:snapshot],
          name: session_opts[:snapshot_name],
          ephemeral: session_opts[:hot],
          **creds
        )
        puts "Snapshot created: #{snapshot_id}"
      elsif session_opts[:attach]
        # Attach to existing session - show info
        session = get_session(session_opts[:attach], **creds)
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
            content: Base64.strict_encode64(File.binread(fpath))
          }
        end
        (options[:file_paths] || []).each do |fpath|
          session_input_files << {
            filename: fpath,
            content: Base64.strict_encode64(File.binread(fpath))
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
        )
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
          ruby un.rb session [options]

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
          ruby un.rb session                          # New bash session
          ruby un.rb session --shell python3          # Python REPL
          ruby un.rb session --tmux                   # Persistent session
          ruby un.rb session --list                   # List sessions
          ruby un.rb session --kill abc123            # Kill session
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
        services = list_services(**creds)
        cli_print_services_table(services)
      elsif service_opts[:info]
        service = get_service(service_opts[:info], **creds)
        cli_print_service_info(service)
      elsif service_opts[:logs]
        result = get_service_logs(service_opts[:logs], all: true, **creds)
        puts result['log'] || result['logs'] || ''
      elsif service_opts[:tail]
        result = get_service_logs(service_opts[:tail], all: false, **creds)
        puts result['log'] || result['logs'] || ''
      elsif service_opts[:freeze]
        freeze_service(service_opts[:freeze], **creds)
        puts "Service #{service_opts[:freeze]} frozen"
      elsif service_opts[:unfreeze]
        unfreeze_service(service_opts[:unfreeze], **creds)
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
        set_unfreeze_on_demand(service_id, enabled, **creds)
        puts "Service #{service_id} unfreeze_on_demand set to #{enabled}"
      elsif service_opts[:auto_unfreeze]
        service_id = service_opts[:auto_unfreeze]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --auto-unfreeze requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_unfreeze_on_demand(service_id, true, **creds)
        puts "Service #{service_id} auto-unfreeze enabled"
      elsif service_opts[:no_auto_unfreeze]
        service_id = service_opts[:no_auto_unfreeze]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --no-auto-unfreeze requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_unfreeze_on_demand(service_id, false, **creds)
        puts "Service #{service_id} auto-unfreeze disabled"
      elsif service_opts[:show_freeze_page]
        service_id = service_opts[:show_freeze_page]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --show-freeze-page requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_show_freeze_page(service_id, true, **creds)
        puts "Service #{service_id} show_freeze_page enabled"
      elsif service_opts[:no_show_freeze_page]
        service_id = service_opts[:no_show_freeze_page]
        if service_id.empty? || service_id.start_with?('-')
          $stderr.puts 'Error: --no-show-freeze-page requires a service ID'
          exit(EXIT_INVALID_ARGS)
        end
        set_show_freeze_page(service_id, false, **creds)
        puts "Service #{service_id} show_freeze_page disabled"
      elsif service_opts[:destroy]
        delete_service(service_opts[:destroy], **creds)
        puts "Service #{service_opts[:destroy]} destroyed"
      elsif service_opts[:lock]
        lock_service(service_opts[:lock], **creds)
        puts "Service #{service_opts[:lock]} locked"
      elsif service_opts[:unlock]
        unlock_service(service_opts[:unlock], **creds)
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
        result = update_service_domains(service_id, service_opts[:domains], action: 'add', **creds)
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
        result = update_service_domains(service_id, service_opts[:domains], action: 'remove', **creds)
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
        result = update_service_domains(service_id, service_opts[:domains], action: 'custom_domains', **creds)
        puts "Domains set for #{service_id}"
        puts "Domains: #{(result['custom_domains'] || []).join(', ')}"
      elsif service_opts[:resize]
        update_service(service_opts[:resize], vcpu: options[:vcpu], **creds)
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
        unless options[:files].empty?
          service_input_files = options[:files].map do |fpath|
            {
              filename: File.basename(fpath),
              content: Base64.strict_encode64(File.binread(fpath))
            }
          end
        end
        redeploy_service(service_opts[:redeploy], bootstrap: bootstrap, input_files: service_input_files, **creds)
        puts "Service #{service_opts[:redeploy]} redeployed"
      elsif service_opts[:execute]
        cmd = service_opts[:execute_cmd]
        if cmd.nil? || cmd.empty?
          $stderr.puts 'Error: No command provided for --execute'
          exit(EXIT_INVALID_ARGS)
        end
        result = execute_in_service(service_opts[:execute], cmd, **creds)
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
        exec_result = execute_in_service(service_id, 'cat /tmp/bootstrap.sh', **creds)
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
        )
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
        )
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
        result = service_cron_get(service_id, **creds)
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
        result = service_cron_set(service_id, sched, cmd, service_opts[:max_unattended], **creds)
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
        result = service_cron_sync(service_id, service_opts[:max_unattended], **creds)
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
        result = service_cron_clear(service_id, **creds)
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
            content: Base64.strict_encode64(File.binread(fpath))
          }
        end
        (options[:file_paths] || []).each do |fpath|
          service_input_files << {
            filename: fpath,
            content: Base64.strict_encode64(File.binread(fpath))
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
        )
        service_id = result['service_id'] || result['id']
        if !env_parts.empty? && service_id && !service_id.empty?
          set_service_env(service_id, env_parts.join("\n"), **creds)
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
          ruby un.rb service [options]
          ruby un.rb service env <command> <id>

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
          ruby un.rb service env status ID    Show vault status
          ruby un.rb service env set ID       Set from --env-file or stdin
          ruby un.rb service env export ID    Export to stdout
          ruby un.rb service env delete ID    Delete vault

        Examples:
          ruby un.rb service --name web --ports 80 --bootstrap "python -m http.server 80"
          ruby un.rb service --list
          ruby un.rb service --logs abc123
          ruby un.rb service --execute abc123 'ls -la'
          ruby un.rb service env status abc123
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
        result = get_service_env(service_id, **creds)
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
        set_service_env(service_id, env_content, **creds)
        puts "Environment vault updated for #{service_id}"
      when 'export'
        result = export_service_env(service_id, **creds)
        puts result['env'] || ''
      when 'delete'
        delete_service_env(service_id, **creds)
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
        snapshots = list_snapshots(**creds)
        cli_print_snapshots_table(snapshots)
      elsif snapshot_opts[:info]
        # Get snapshot details via restore endpoint or list
        snapshots = list_snapshots(**creds)
        snapshot = snapshots.find { |s| s['snapshot_id'] == snapshot_opts[:info] || s['id'] == snapshot_opts[:info] }
        if snapshot
          cli_print_snapshot_info(snapshot)
        else
          $stderr.puts "Error: Snapshot not found: #{snapshot_opts[:info]}"
          exit(EXIT_ERROR)
        end
      elsif snapshot_opts[:restore]
        result = restore_snapshot(snapshot_opts[:restore], **creds)
        puts "Snapshot #{snapshot_opts[:restore]} restored"
        puts JSON.pretty_generate(result) if result.is_a?(Hash) && !result.empty?
      elsif snapshot_opts[:delete]
        delete_snapshot(snapshot_opts[:delete], **creds)
        puts "Snapshot #{snapshot_opts[:delete]} deleted"
      elsif snapshot_opts[:lock]
        lock_snapshot(snapshot_opts[:lock], **creds)
        puts "Snapshot #{snapshot_opts[:lock]} locked"
      elsif snapshot_opts[:unlock]
        unlock_snapshot(snapshot_opts[:unlock], **creds)
        puts "Snapshot #{snapshot_opts[:unlock]} unlocked"
      elsif snapshot_opts[:clone]
        result = clone_snapshot(
          snapshot_opts[:clone],
          type: snapshot_opts[:clone_type],
          name: snapshot_opts[:clone_name],
          shell: snapshot_opts[:clone_shell],
          ports: snapshot_opts[:clone_ports],
          **creds
        )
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
          ruby un.rb snapshot [options]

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
          ruby un.rb snapshot --list
          ruby un.rb snapshot --clone abc123 --type service --name myapp --ports 80
      HELP
    end

    # Image subcommand
    def cli_image(options)
      image_opts = {
        list: false,
        info: nil,
        delete: nil,
        lock: nil,
        unlock: nil,
        publish: nil,
        source_type: nil,
        visibility: nil,
        visibility_mode: nil,
        spawn: nil,
        clone: nil,
        name: nil,
        ports: nil,
        filter: nil,
        description: nil,
        grant: nil,
        revoke: nil,
        trusted: nil,
        transfer: nil
      }

      # Pull two-argument flags (--grant ID KEY, --revoke ID KEY, --transfer ID KEY)
      # out of ARGV before OptionParser sees them.
      rest = []
      i = 0
      while i < ARGV.length
        arg = ARGV[i]
        if %w[--grant --revoke --transfer].include?(arg)
          id = ARGV[i + 1]
          key = ARGV[i + 2]
          if id.nil? || key.nil? || id.start_with?('-') || key.start_with?('-')
            $stderr.puts "Error: #{arg} requires ID and KEY"
            exit(EXIT_INVALID_ARGS)
          end
          image_opts[arg.delete_prefix('--').to_sym] = [id, key]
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

      parser.on('-l', '--list', 'List all images') do
        image_opts[:list] = true
      end
      parser.on('--info ID', 'Get image details') do |v|
        image_opts[:info] = v
      end
      parser.on('--delete ID', 'Delete image') do |v|
        image_opts[:delete] = v
      end
      parser.on('--lock ID', 'Prevent deletion') do |v|
        image_opts[:lock] = v
      end
      parser.on('--unlock ID', 'Allow deletion') do |v|
        image_opts[:unlock] = v
      end
      parser.on('--publish ID', 'Publish image from service/snapshot') do |v|
        image_opts[:publish] = v
      end
      parser.on('--source-type TYPE', 'Source type: service or snapshot') do |v|
        image_opts[:source_type] = v
      end
      parser.on('--visibility ID MODE', 'Set visibility (private, unlisted, public)') do |v|
        image_opts[:visibility] = v
      end
      parser.on('--spawn ID', 'Spawn new service from image') do |v|
        image_opts[:spawn] = v
      end
      parser.on('--clone ID', 'Clone an image') do |v|
        image_opts[:clone] = v
      end
      parser.on('--name NAME', 'Name for spawned service or cloned image') do |v|
        image_opts[:name] = v
      end
      parser.on('--ports PORTS', 'Ports for spawned service') do |v|
        image_opts[:ports] = parse_cli_ports(v)
      end
      parser.on('--owned', 'List images owned by this key') do
        image_opts[:filter] = 'owned'
      end
      parser.on('--shared', 'List images shared with this key') do
        image_opts[:filter] = 'shared'
      end
      parser.on('--public', 'List public images') do
        image_opts[:filter] = 'public'
      end
      parser.on('--description DESC', 'Description for published or cloned image') do |v|
        image_opts[:description] = v
      end
      parser.on('--trusted ID', 'List API keys with access to an image') do |v|
        image_opts[:trusted] = v
      end

      parser.parse!(ARGV)

      # Get visibility mode from remaining args if --visibility was used
      if image_opts[:visibility] && ARGV.length > 0 && !ARGV[0].start_with?('-')
        image_opts[:visibility_mode] = ARGV.shift
      end

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }

      other_action = %i[info delete lock unlock publish visibility spawn clone
                        grant revoke trusted transfer].any? { |k| image_opts[k] }

      if image_opts[:list] || (image_opts[:filter] && !other_action)
        images = list_images(filter_type: image_opts[:filter], **creds)
        cli_print_images_table(images)
      elsif image_opts[:info]
        image = get_image(image_opts[:info], **creds)
        cli_print_image_info(image)
      elsif image_opts[:delete]
        delete_image(image_opts[:delete], **creds)
        puts "Image #{image_opts[:delete]} deleted"
      elsif image_opts[:lock]
        lock_image(image_opts[:lock], **creds)
        puts "Image #{image_opts[:lock]} locked"
      elsif image_opts[:unlock]
        unlock_image(image_opts[:unlock], **creds)
        puts "Image #{image_opts[:unlock]} unlocked"
      elsif image_opts[:publish]
        unless image_opts[:source_type]
          $stderr.puts 'Error: --source-type required for --publish'
          exit(EXIT_INVALID_ARGS)
        end
        result = image_publish(
          image_opts[:source_type],
          image_opts[:publish],
          name: image_opts[:name],
          description: image_opts[:description],
          **creds
        )
        image_id = result['job_id'] || result['id'] || result['image_id']
        puts "Image published: #{image_id}"
      elsif image_opts[:visibility] && image_opts[:visibility_mode]
        unless %w[private unlisted public].include?(image_opts[:visibility_mode])
          $stderr.puts 'Error: visibility must be private, unlisted, or public'
          exit(EXIT_INVALID_ARGS)
        end
        set_image_visibility(image_opts[:visibility], image_opts[:visibility_mode], **creds)
        puts "Image #{image_opts[:visibility]} visibility set to #{image_opts[:visibility_mode]}"
      elsif image_opts[:spawn]
        unless image_opts[:name]
          $stderr.puts 'Error: --name required for --spawn'
          exit(EXIT_INVALID_ARGS)
        end
        result = spawn_from_image(
          image_opts[:spawn],
          name: image_opts[:name],
          ports: image_opts[:ports],
          **creds
        )
        service_id = result['service_id'] || result['id']
        puts "Service spawned: #{service_id}"
      elsif image_opts[:clone]
        result = clone_image(
          image_opts[:clone],
          name: image_opts[:name],
          description: image_opts[:description],
          **creds
        )
        image_id = result['image_id'] || result['id']
        puts "Image cloned: #{image_id}"
      elsif image_opts[:grant]
        image_id, key = image_opts[:grant]
        grant_image_access(image_id, key, **creds)
        puts "Image #{image_id} access granted to #{key}"
      elsif image_opts[:revoke]
        image_id, key = image_opts[:revoke]
        revoke_image_access(image_id, key, **creds)
        puts "Image #{image_id} access revoked from #{key}"
      elsif image_opts[:trusted]
        keys = list_image_trusted(image_opts[:trusted], **creds)
        puts 'No trusted API keys.' if keys.empty?
        keys.each do |k|
          puts(k.is_a?(Hash) ? (k['api_key'] || k['trusted_api_key'] || k.to_json) : k)
        end
      elsif image_opts[:transfer]
        image_id, key = image_opts[:transfer]
        transfer_image(image_id, key, **creds)
        puts "Image #{image_id} transferred to #{key}"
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
                    (img['name'] || '-')[0..19],
                    img['visibility'] || 'private',
                    (img['source_type'] || '-')[0..9],
                    img['created_at'] || '-')
      end
    end

    # Print image info
    def cli_print_image_info(image)
      puts "ID: #{image['image_id'] || image['id']}"
      puts "Name: #{image['name']}" if image['name']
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
          ruby un.rb image [options]

        Options:
          -l, --list             List all images
          --owned                List images owned by this key
          --shared               List images shared with this key
          --public               List public images
          --info ID              Get image details
          --delete ID            Delete image
          --lock ID              Prevent deletion
          --unlock ID            Allow deletion
          --publish ID           Publish image (requires --source-type)
          --source-type TYPE     Source type: service or snapshot
          --visibility ID MODE   Set visibility (private, unlisted, public)
          --spawn ID             Spawn new service from image
          --clone ID             Clone an image
          --grant ID KEY         Grant an API key access to an image
          --revoke ID KEY        Revoke an API key's access to an image
          --trusted ID           List API keys with access to an image
          --transfer ID KEY      Transfer image ownership to another API key
          --name NAME            Name for spawned service or cloned image
          --description DESC     Description for published or cloned image
          --ports PORTS          Ports for spawned service

        Examples:
          ruby un.rb image --list
          ruby un.rb image --owned
          ruby un.rb image --grant img123 unsb-pk-xxxx-xxxx-xxxx-xxxx
          ruby un.rb image --publish svc123 --source-type service --name myimage
          ruby un.rb image --spawn img123 --name myservice --ports 80,443
          ruby un.rb image --visibility img123 public
      HELP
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
        puts 'Usage: ruby un.rb key [-p PUBLIC_KEY] [-k SECRET_KEY] [--buy-credit] [--rotate [--otp CODE]]'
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
        make_request('POST', '/keys/validate', pk, sk, nil)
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
        puts 'Usage: ruby un.rb languages [--json]'
        puts
        puts 'List available programming languages'
      end
      parser.on('--json', 'Output as JSON array') do
        json_output = true
      end
      parser.parse!(ARGV)

      creds = { public_key: options[:public_key], secret_key: options[:secret_key] }
      languages = get_languages(**creds)

      if json_output
        # Output as JSON array
        require 'json'
        puts JSON.generate(languages)
      else
        # Output one language per line (pipe-friendly)
        languages.each { |lang| puts lang }
      end
    end
  end
end

# CLI entry point
if __FILE__ == $0
  Un.cli_main
end
