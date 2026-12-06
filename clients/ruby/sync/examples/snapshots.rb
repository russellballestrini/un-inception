#!/usr/bin/env ruby
# frozen_string_literal: true

# Snapshot operations example for unsandbox Ruby SDK
#
# Runs a real lifecycle against our API:
# 1. Create a session
# 2. Snapshot it
# 3. Verify our snapshot appears in list_snapshots
# 4. Clean up: delete our snapshot and destroy our session (always, via ensure)
#
# Exits 1 on any error, including cleanup failures.
#
# Note: deleting a snapshot may require a one-time code (sudo) on keys
# with sudo enabled; without a terminal that cleanup fails loudly.
#
# Expected output:
# Creating session...
# Session created: <session id>
# Creating session snapshot...
# Snapshot created: <snapshot id>
# Listing snapshots...
# Found our snapshot in N snapshot(s)
# Deleting snapshot <snapshot id>...
# Destroying session <session id>...
# Done

require_relative '../src/un'

session_id = nil
snapshot_id = nil
failed = false

begin
  puts 'Creating session...'
  session = Un.create_session('bash', ttl: 600)
  session_id = session['session_id'] || session['id']
  raise Un::APIError, 'API returned no session_id' if session_id.to_s.empty?

  puts "Session created: #{session_id}"

  puts 'Creating session snapshot...'
  snapshot_id = Un.session_snapshot(session_id, name: "ruby-example-#{Time.now.to_i}")
  raise Un::APIError, 'API returned no snapshot_id' if snapshot_id.to_s.empty?

  puts "Snapshot created: #{snapshot_id}"

  puts 'Listing snapshots...'
  snapshots = Un.list_snapshots
  found = snapshots.any? { |snap| (snap['snapshot_id'] || snap['id']) == snapshot_id }
  raise Un::APIError, "Snapshot #{snapshot_id} not found in list_snapshots" unless found

  puts "Found our snapshot in #{snapshots.length} snapshot(s)"
rescue Un::CredentialsError => e
  warn "Credentials error: #{e.message}"
  failed = true
rescue Un::APIError => e
  e.cli_lines.each { |l| warn l }
  failed = true
rescue StandardError => e
  warn "Error: #{e.class}: #{e.message}"
  failed = true
ensure
  if snapshot_id
    begin
      puts "Deleting snapshot #{snapshot_id}..."
      Un.delete_snapshot(snapshot_id)
    rescue StandardError => e
      warn "Cleanup error (snapshot #{snapshot_id}): #{e.message}"
      failed = true
    end
  end
  if session_id
    begin
      puts "Destroying session #{session_id}..."
      Un.delete_session(session_id)
    rescue StandardError => e
      warn "Cleanup error (session #{session_id}): #{e.message}"
      failed = true
    end
  end
end

exit 1 if failed

puts 'Done'
