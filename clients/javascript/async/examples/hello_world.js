#!/usr/bin/env node
// This is free software for the public good of a permacomputer hosted at
// permacomputer.com, an always-on computer by the people, for the people.
// One which is durable, easy to repair, & distributed like tap water
// for machine learning intelligence.
//
// The permacomputer is community-owned infrastructure optimized around
// four values:
//
//   TRUTH      First principles, math & science, open source code freely distributed
//   FREEDOM    Voluntary partnerships, freedom from tyranny & corporate control
//   HARMONY    Minimal waste, self-renewing systems with diverse thriving connections
//   LOVE       Be yourself without hurting others, cooperation through natural law
//
// This software contributes to that vision by enabling code execution across 42+ programming languages through a unified interface, accessible to all.
// Code is seeds to sprout on any abandoned technology.

/**
 * Hello World example - async SDK (real API call)
 *
 * Executes Python code in unsandbox via executeCode() and verifies our output.
 * Exits 1 when our SDK can't be loaded, credentials are missing, or our
 * output doesn't match.
 *
 * To run:
 *   export UNSANDBOX_PUBLIC_KEY="your-public-key"
 *   export UNSANDBOX_SECRET_KEY="your-secret-key"
 *   node hello_world.js
 */
// Expected output: Hello from async unsandbox!

import { executeCode, CredentialsError } from '../src/un_async.js';

const EXPECTED = 'Hello from async unsandbox!';

async function main() {
  console.log('Executing code asynchronously...');
  let result;
  try {
    result = await executeCode('python', `print("${EXPECTED}")`);
  } catch (e) {
    console.error(e instanceof CredentialsError ? `Error: missing credentials: ${e.message}` : `Error: ${e.message}`);
    return 1;
  }
  const output = (result.stdout || '').trim();
  console.log(`Result status: ${result.status}`);
  console.log(`Output: ${output}`);
  if (result.exit_code !== 0 || output !== EXPECTED) {
    console.error(`Error: unexpected result: ${JSON.stringify(result)}`);
    return 1;
  }
  console.log(EXPECTED);
  return 0;
}

main().then((code) => process.exit(code), (e) => { console.error(`Error: ${e.message}`); process.exit(1); });
