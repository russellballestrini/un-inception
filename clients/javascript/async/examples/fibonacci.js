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
 * Fibonacci example - async SDK (real API calls)
 *
 * Runs three fibonacci calculations concurrently in unsandbox with
 * Promise.all() & executeCode(), checking each against our local fib().
 *
 * To run:
 *   export UNSANDBOX_PUBLIC_KEY="your-public-key"
 *   export UNSANDBOX_SECRET_KEY="your-secret-key"
 *   node fibonacci.js
 *
 * Expected output:
 *   Starting 3 concurrent fibonacci calculations...
 *   [fib-10] Result: fib(10) = 55
 *   [fib-15] Result: fib(15) = 610
 *   [fib-12] Result: fib(12) = 144
 *   All calculations completed!
 */

import { executeCode, CredentialsError } from '../src/un_async.js';

/** Our local reference answer. */
function fib(n) {
  if (n <= 1) return n;
  return fib(n - 1) + fib(n - 2);
}

async function runFibonacci(n, label) {
  const code = `
def fib(n):
    if n <= 1:
        return n
    return fib(n - 1) + fib(n - 2)

print(f"fib(${n}) = {fib(${n})}")
`;
  const result = await executeCode('python', code);
  const output = (result.stdout || '').trim();
  const expected = `fib(${n}) = ${fib(n)}`;
  console.log(`[${label}] Result: ${output}`);
  const ok = result.exit_code === 0 && output === expected;
  if (!ok) console.error(`[${label}] expected "${expected}", got: ${JSON.stringify(result)}`);
  return ok;
}

async function main() {
  console.log('Starting 3 concurrent fibonacci calculations...');
  let results;
  try {
    results = await Promise.all([
      runFibonacci(10, 'fib-10'),
      runFibonacci(15, 'fib-15'),
      runFibonacci(12, 'fib-12'),
    ]);
  } catch (e) {
    console.error(e instanceof CredentialsError ? `Error: missing credentials: ${e.message}` : `Error: ${e.message}`);
    return 1;
  }
  if (!results.every(Boolean)) return 1;
  console.log('All calculations completed!');
  return 0;
}

main().then((code) => process.exit(code), (e) => { console.error(`Error: ${e.message}`); process.exit(1); });
