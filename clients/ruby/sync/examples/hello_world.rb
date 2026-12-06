#!/usr/bin/env ruby
# frozen_string_literal: true

# Hello World example for unsandbox Ruby SDK
#
# Executes real code through our API via Un.execute_code and verifies
# our expected output. Exits non-zero on any error or mismatch.
#
# Requires credentials (UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY or
# ~/.unsandbox/accounts.csv).
#
# To run:
#     ruby hello_world.rb
#
# Expected output:
#     Exit code: 0
#     Output: Hello from unsandbox!

require_relative '../src/un'

EXPECTED = 'Hello from unsandbox!'

begin
  result = Un.execute_code('python', "print('#{EXPECTED}')")
  stdout = result['stdout'].to_s.strip
  puts "Status: #{result['status']}" if result['status']
  puts "Exit code: #{result['exit_code']}" unless result['exit_code'].nil?
  puts "Output: #{stdout}"

  unless stdout == EXPECTED && [nil, 0].include?(result['exit_code'])
    warn "Error: expected stdout #{EXPECTED.inspect} and exit 0, got #{stdout.inspect} (exit #{result['exit_code'].inspect})"
    warn "stderr: #{result['stderr']}" unless result['stderr'].to_s.empty?
    exit 1
  end
rescue Un::CredentialsError => e
  warn "Credentials error: #{e.message}"
  exit 1
rescue Un::APIError => e
  e.cli_lines.each { |l| warn l }
  exit 1
end
