#!/usr/bin/env ruby
# frozen_string_literal: true

# Async job pattern example for unsandbox Ruby SDK
#
# Demonstrates our real async job pattern against our API:
# 1. Submit a job (Un.execute_async returns a job_id)
# 2. Poll for completion (Un.wait_for_job, retries 429s with backoff)
# 3. Retrieve results
#
# Exits non-zero on any error or if our expected output is missing.
#
# Expected output:
# === Async Job Pattern Demo ===
# Step 1: Submit job
#   job_id: <job id>
# Step 2: Poll status until complete
#   status: completed
# Step 3: Retrieve results
#   stdout: 42
# Pattern: submit -> poll -> retrieve
# Demo complete!

require_relative '../src/un'

def main
  puts '=== Async Job Pattern Demo ==='

  puts 'Step 1: Submit job'
  job_id = Un.execute_async('python', 'print(6 * 7)')
  if job_id.nil? || job_id.to_s.empty?
    warn 'Error: API returned no job_id'
    return 1
  end
  puts "  job_id: #{job_id}"

  puts 'Step 2: Poll status until complete'
  result = Un.wait_for_job(job_id, timeout: 300)
  puts "  status: #{result['status']}"

  puts 'Step 3: Retrieve results'
  stdout = result['stdout'].to_s.strip
  puts "  stdout: #{stdout}"
  puts "  exit_code: #{result['exit_code']}" unless result['exit_code'].nil?

  unless result['status'] == 'completed' && stdout == '42'
    warn "Error: expected completed job with stdout '42', got status=#{result['status'].inspect} stdout=#{stdout.inspect}"
    warn "stderr: #{result['stderr']}" unless result['stderr'].to_s.empty?
    return 1
  end

  puts "\nPattern: submit -> poll -> retrieve"
  puts 'Demo complete!'
  0
rescue Un::CredentialsError => e
  warn "Credentials error: #{e.message}"
  1
rescue Un::APIError => e
  e.cli_lines.each { |l| warn l }
  1
end

exit(main)
