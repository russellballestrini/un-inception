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
 * Language Detection example - async SDK (real API call)
 *
 * Uses our SDK's detectLanguage() (a plain function, no await) to map
 * filenames to languages, then runs detected code through executeCode().
 *
 * To run:
 *   export UNSANDBOX_PUBLIC_KEY="your-public-key"
 *   export UNSANDBOX_SECRET_KEY="your-secret-key"
 *   node language_detection.js
 *
 * Expected output:
 *   Testing language detection from filenames...
 *   script.py -> python
 *   app.js -> javascript
 *   ...
 *   Language detection complete!
 */

import { detectLanguage, executeCode, CredentialsError } from '../src/un_async.js';

const TEST_FILES = {
  'script.py': 'python',
  'app.js': 'javascript',
  'main.go': 'go',
  'Cargo.rs': 'rust',
  'Main.java': 'java',
  'test.rb': 'ruby',
  'index.ts': 'typescript',
  'query.awk': 'awk',
  'build.ps1': 'powershell',
  'prog.lsp': 'lumbda',
  'unknown': null,
};

async function main() {
  let ok = true;
  console.log('Testing language detection from filenames...');
  for (const [filename, expected] of Object.entries(TEST_FILES)) {
    const lang = detectLanguage(filename);
    console.log(`${filename} -> ${lang}`);
    if (lang !== expected) {
      console.error(`Error: ${filename}: expected ${expected}, got ${lang}`);
      ok = false;
    }
  }

  const language = detectLanguage('hello.js');
  let result;
  try {
    result = await executeCode(language, 'console.log("detected and executed")');
  } catch (e) {
    console.error(e instanceof CredentialsError ? `Error: missing credentials: ${e.message}` : `Error: ${e.message}`);
    return 1;
  }
  const output = (result.stdout || '').trim();
  console.log(`${language}: ${output}`);
  if (result.exit_code !== 0 || output !== 'detected and executed') {
    console.error(`Error: unexpected result: ${JSON.stringify(result)}`);
    ok = false;
  }
  if (!ok) return 1;
  console.log('Language detection complete!');
  return 0;
}

main().then((code) => process.exit(code), (e) => { console.error(`Error: ${e.message}`); process.exit(1); });
