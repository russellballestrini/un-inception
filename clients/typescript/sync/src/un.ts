#!/usr/bin/env ts-node
// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// This is free public domain software for the public good of a permacomputer hosted
// at permacomputer.com - an always-on computer by the people, for the people. One
// which is durable, easy to repair, and distributed like tap water for machine
// learning intelligence.
//
// The permacomputer is community-owned infrastructure optimized around four values:
//
//   TRUTH    - First principles, math & science, open source code freely distributed
//   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
//   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
//   LOVE     - Be yourself without hurting others, cooperation through natural law
//
// This software contributes to that vision by enabling code execution across 42+
// programming languages through a unified interface, accessible to all. Code is
// seeds to sprout on any abandoned technology.
//
// Learn more: https://www.permacomputer.com
//
// Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
// software, either in source code form or as a compiled binary, for any purpose,
// commercial or non-commercial, and by any means.
//
// NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
//
// That said, our permacomputer's digital membrane stratum continuously runs unit,
// integration, and functional tests on all of it's own software - with our
// permacomputer monitoring itself, repairing itself, with minimal human in the
// loop guidance. Our agents do their best.
//
// Copyright 2025 TimeHexOn & foxhop & russell@unturf
// https://www.timehexon.com
// https://www.foxhop.net
// https://www.unturf.com/software

/**
 * un.ts - Unsandbox CLI Client (TypeScript Implementation)
 *
 * Full-featured CLI matching un.c capabilities:
 * - Execute code with env vars, input files, artifacts
 * - Interactive sessions with shell/REPL support
 * - Persistent services with domains and ports
 *
 * Usage:
 *   un.ts [options] <source_file>
 *   un.ts session [options]
 *   un.ts service [options]
 *
 * Requires: UNSANDBOX_API_KEY environment variable
 */

import * as fs from 'node:fs';
import * as http from 'node:http';
import * as https from 'node:https';
import * as path from 'node:path';
import * as crypto from 'node:crypto';
import * as child_process from 'node:child_process';
import * as readline from 'node:readline';

const API_BASE = (process.env.UNSANDBOX_API_URL || "https://api.unsandbox.com").replace(/\/+$/, "");
const PORTAL_BASE = (process.env.UNSANDBOX_PORTAL_URL || "https://unsandbox.com").replace(/\/+$/, "");
const LANGUAGES_CACHE_TTL = 3600;  // 1 hour in seconds
const SDK_VERSION = "4.4.0";

// Thread-local error storage
let _lastError: string | null = null;

/** http for a plain http:// API base (local / staging), https otherwise. */
function transport(url: URL): typeof https | typeof http {
  return url.protocol === 'http:' ? http : https;
}

// =============================================================================
// Exported Utility Functions (for library usage)
// =============================================================================

/**
 * Get the SDK version string.
 */
export function version(): string {
  return SDK_VERSION;
}

/**
 * Get the last error message.
 */
export function lastError(): string | null {
  return _lastError;
}

/**
 * Sign a message using HMAC-SHA256.
 * Exposed for testing and debugging purposes.
 */
export function hmacSign(secretKey: string, message: string): string {
  return crypto.createHmac('sha256', secretKey).update(message).digest('hex');
}

/**
 * Check if the API is healthy and responding.
 */
export async function healthCheck(): Promise<boolean> {
  return new Promise((resolve) => {
    const url = new URL(`${API_BASE}/health`);
    const req = transport(url).get(url, (res) => {
      res.resume();
      resolve(res.statusCode === 200);
    });
    req.on('error', (e) => {
      _lastError = `Health check failed: ${e.message}`;
      resolve(false);
    });
    req.setTimeout(10000, () => {
      _lastError = 'Health check failed: timeout';
      req.destroy();
      resolve(false);
    });
  });
}
const BLUE = "\x1b[34m";
const RED = "\x1b[31m";
const GREEN = "\x1b[32m";
const YELLOW = "\x1b[33m";
const RESET = "\x1b[0m";

// Kept in sync with detect_language_from_extension() in clients/c/src/un.c
const EXT_MAP: Record<string, string> = {
  ".py": "python", ".js": "javascript", ".mjs": "javascript", ".cjs": "javascript",
  ".ts": "typescript", ".rb": "ruby", ".php": "php",
  ".pl": "perl", ".pm": "perl",
  ".raku": "raku", ".rakumod": "raku", ".p6": "raku", ".pl6": "raku",
  ".sh": "bash", ".bash": "bash", ".r": "r", ".lua": "lua",
  ".go": "go", ".rs": "rust", ".c": "c",
  ".cpp": "cpp", ".cc": "cpp", ".cxx": "cpp", ".java": "java",
  ".kt": "kotlin", ".kts": "kotlin", ".m": "objc", ".cs": "csharp",
  ".fs": "fsharp", ".fsx": "fsharp", ".hs": "haskell", ".ml": "ocaml",
  ".clj": "clojure", ".scm": "scheme", ".ss": "scheme",
  ".erl": "erlang", ".ex": "elixir", ".exs": "elixir", ".jl": "julia",
  ".d": "d", ".nim": "nim", ".zig": "zig", ".v": "v", ".cr": "crystal",
  ".dart": "dart", ".groovy": "groovy",
  ".f": "fortran", ".f90": "fortran", ".f95": "fortran", ".f03": "fortran", ".f08": "fortran",
  ".lisp": "commonlisp", ".cl": "commonlisp", ".lsp": "lumbda",
  ".cob": "cobol", ".cbl": "cobol", ".tcl": "tcl", ".awk": "awk",
  ".pro": "prolog", ".p": "prolog",
  ".4th": "forth", ".forth": "forth", ".fth": "forth",
  ".ps1": "powershell",
};

// Shebang interpreter basename -> language, kept in sync with
// shebang_interpreter_language() in clients/c/src/un.c
const SHEBANG_MAP: Record<string, string> = {
  "perl6": "raku", "raku": "raku", "rakudo": "raku",
  "perl": "perl",
  "python": "python", "python2": "python", "python3": "python",
  "pypy": "python", "pypy3": "python",
  "node": "javascript", "nodejs": "javascript",
  "tsx": "typescript", "ts-node": "typescript",
  "deno": "deno",
  "lumbda": "lumbda", "lumbda-py": "lumbda", "lumbda-asm": "lumbda",
  "pwsh": "powershell", "powershell": "powershell",
  "Rscript": "r",
  "escript": "erlang",
  "elixir": "elixir",
  "ruby": "ruby",
  "php": "php",
  "lua": "lua", "luajit": "lua",
  "bash": "bash", "sh": "bash",
  "tclsh": "tcl", "wish": "tcl",
  "guile": "scheme", "scheme": "scheme",
  "sbcl": "commonlisp", "clisp": "commonlisp",
  "clojure": "clojure", "bb": "clojure",
  "crystal": "crystal",
  "groovy": "groovy",
  "awk": "awk", "gawk": "awk", "mawk": "awk", "nawk": "awk",
  "julia": "julia",
  "dart": "dart",
  "kotlin": "kotlin",
  "swipl": "prolog",
  "gforth": "forth",
  "ocaml": "ocaml",
  "runhaskell": "haskell", "runghc": "haskell",
};

/**
 * Detect language from a "#!" first line, like detect_language_from_shebang()
 * in clients/c/src/un.c: direct paths ("#!/usr/bin/python3") and env style
 * ("#!/usr/bin/env python3", "#!/usr/bin/env -S deno run").
 */
function detectLanguageFromShebang(code: string): string | null {
  if (!code.startsWith('#!')) return null;
  const line = code.slice(2).split(/[\r\n]/, 1)[0];
  let viaEnv = false;
  for (let tok of line.split(/[ \t]+/).filter(t => t !== '')) {
    if (viaEnv) {
      if (tok.startsWith('-')) {
        // "-S" may be glued to its command: "-Sdeno"
        if (tok.length > 2 && tok[1] === 'S') tok = tok.slice(2);
        else continue;
      } else if (tok.includes('=')) {
        continue;  // env VAR=value assignment
      }
    }
    const base = tok.slice(tok.lastIndexOf('/') + 1);
    if (base === '') return null;
    if (!viaEnv && base === 'env') {
      viaEnv = true;
      continue;
    }
    if (Object.prototype.hasOwnProperty.call(SHEBANG_MAP, base)) return SHEBANG_MAP[base];
    // Strip a version suffix: "python3.12" -> python, "gforth-0.7" -> gforth
    const stripped = base.replace(/[0-9.-]+$/, '');
    if (stripped !== '' && stripped !== base && Object.prototype.hasOwnProperty.call(SHEBANG_MAP, stripped)) {
      return SHEBANG_MAP[stripped];
    }
    return null;
  }
  return null;
}

/**
 * Print a 402 / 403 / 429 error: API message, buy-credit URL (buy_credit_url,
 * fund.card_url, topup_url) and Retry-After / retry_after(_s), matching
 * print_http_error() in clients/c/src/un.c. Returns true when it printed.
 */
function printHttpError(status: number | undefined, body: string, retryAfterHeader?: string | string[]): boolean {
  if (status !== 402 && status !== 403 && status !== 429) return false;
  let data: any = {};
  try {
    const parsed = JSON.parse(body);
    if (parsed && typeof parsed === 'object' && !Array.isArray(parsed)) data = parsed;
  } catch (e) { /* non-JSON body */ }
  const str = (v: any): string => (v === undefined || v === null || typeof v === 'object') ? '' : String(v);
  const err = str(data.error);
  const msg = str(data.message);
  if (status === 402) {
    if (err === 'deep_freeze') console.error(`${RED}Error: Account in deep freeze (HTTP 402)${RESET}`);
    else if (err === 'out_of_credit') console.error(`${RED}Error: Out of credit (HTTP 402)${RESET}`);
    else console.error(`${RED}Error: Payment required (HTTP 402)${RESET}`);
    if (msg) console.error(`  ${msg}`);
    else if (err) console.error(`  ${err}`);
    const bal = str(data.credit_balance_usd) || str(data.balance);
    if (bal) console.error(`  Balance: ${bal.startsWith('$') ? '' : '$'}${bal}`);
  } else if (status === 429) {
    if (msg) console.error(`${RED}Error: Rate limit exceeded (HTTP 429): ${msg}${RESET}`);
    else if (err) console.error(`${RED}Error: Rate limit exceeded (HTTP 429): ${err}${RESET}`);
    else console.error(`${RED}Error: Too many requests (HTTP 429). Please wait and try again.${RESET}`);
    const hdr = Array.isArray(retryAfterHeader) ? retryAfterHeader[0] : retryAfterHeader;
    // A numeric Retry-After header wins, then body retry_after_s / retry_after
    // (matching clients/c/src/un.c)
    const num = (v: string): string => (/^\d+(\.\d+)?$/.test(v) ? v : '');
    const ra = num(str(hdr).trim()) || num(str(data.retry_after_s).trim()) || num(str(data.retry_after).trim());
    if (ra && ra !== '0') console.error(`  Retry after ${ra} seconds.`);
  } else {
    console.error(`${RED}Error: HTTP 403: ${msg || err || 'Forbidden'}${RESET}`);
  }
  let url = str(data.buy_credit_url);
  if (!url && data.fund && typeof data.fund === 'object') url = str(data.fund.card_url);
  if (!url) url = str(data.topup_url);
  if (url) {
    console.error(`  Buy credit: ${url}`);
    console.error(`Hint: add credit with 'un key --buy-credit' or open ${url}`);
  }
  return true;
}

interface InputFileSpec {
  filepath: string;
  preservePath: boolean;
}

function encodeInputFiles(files: InputFileSpec[]): Array<{ filename: string; content: string }> {
  return files.map(({ filepath, preservePath }) => {
    try {
      const content = fs.readFileSync(filepath);
      return {
        filename: preservePath ? filepath : path.basename(filepath),
        content: content.toString('base64')
      };
    } catch (e) {
      console.error(`${RED}Error: Input file not found: ${filepath}${RESET}`);
      process.exit(1);
    }
  });
}

interface Args {
  command: string | null;
  sourceFile: string | null;
  env: string[];
  files: InputFileSpec[];
  artifacts: boolean;
  outputDir: string | null;
  network: string | null;
  vcpu: number | null;
  apiKey: string | null;
  publicKey: string | null;
  account: number | null;
  shell: string | null;
  list: boolean;
  attach: string | null;
  kill: string | null;
  boost: string | null;
  unboost: string | null;
  audit: boolean;
  tmux: boolean;
  screen: boolean;
  name: string | null;
  ports: string | null;
  domains: string | null;
  addDomain: string | null;
  removeDomain: string | null;
  setDomains: string | null;
  type: string | null;
  bootstrap: string | null;
  bootstrapFile: string | null;
  info: string | null;
  logs: string | null;
  tail: string | null;
  sleep: string | null;
  wake: string | null;
  destroy: string | null;
  serviceLock: string | null;
  serviceUnlock: string | null;
  resize: string | null;
  execute: string | null;
  command_arg: string | null;
  buyCredit: boolean;
  snapshot: string | null;
  restore: string | null;
  snapshotName: string | null;
  hot: boolean;
  deleteSnapshot: string | null;
  snapshotLock: string | null;
  snapshotUnlock: string | null;
  clone: string | null;
  dumpBootstrap: string | null;
  dumpFile: string | null;
  envFile: string | null;
  envAction: string | null;
  envTarget: string | null;
  jsonOutput: boolean;
  imageInfo: string | null;
  imageDelete: string | null;
  imageLock: string | null;
  imageUnlock: string | null;
  imagePublish: string | null;
  sourceType: string | null;
  imageDescription: string | null;
  imageVisibility: string | null;
  visibilityMode: string | null;
  imageSpawn: string | null;
  imageClone: string | null;
  imageFilter: string | null;
  imageGrant: string | null;
  imageRevoke: string | null;
  imageAccessKey: string | null;
  imageTrusted: string | null;
  imageTransfer: string | null;
  unfreezeOnDemand: boolean | null;
  setUnfreezeOnDemand: string | null;
  setUnfreezeOnDemandValue: boolean | null;
  showFreezePage: boolean | null;
  setShowFreezePage: string | null;
  redeploy: string | null;
  rotate: boolean;
  otp: string | null;
  os: string | null;
  fork: string | null;
  noStart: boolean;
  cron: string | null;
  cronSet: string | null;
  cronSchedule: string | null;
  cronCommand: string | null;
  cronSync: string | null;
  cronClear: string | null;
  maxUnattended: string | null;
}

interface ApiKeys {
  publicKey: string;
  secretKey: string;
}

const JOB_TERMINAL_STATUSES = new Set(['completed', 'failed', 'timeout', 'cancelled']);

/**
 * Poll GET /jobs/:job_id until our job reaches a terminal status, then return
 * its final payload. Exits non-zero on an invalid job_id, a non-completed
 * terminal status, or when our job does not finish within ~10 minutes.
 */
async function waitServiceExecuteJob(jobId: unknown, keys: ApiKeys): Promise<any> {
  if (typeof jobId !== 'string' || !/^[A-Za-z0-9_-]{1,128}$/.test(jobId)) {
    console.error(`${RED}Error: Invalid job_id in service execute response: ${JSON.stringify(jobId)}${RESET}`);
    process.exit(1);
  }
  const path = `/jobs/${validatePathSegment(jobId as string, 'job_id')}`;
  const delays = [300, 450, 700, 900, 650, 1600, 2000];
  const deadline = Date.now() + 600000;
  for (let attempt = 0; ; attempt++) {
    await new Promise<void>((r) => setTimeout(r, delays[Math.min(attempt, delays.length - 1)]));
    const job = await apiRequest(path, "GET", null, keys);
    const status = job && typeof job === 'object' ? String(job.status || '') : '';
    if (JOB_TERMINAL_STATUSES.has(status)) {
      if (status !== 'completed') {
        const detail = job.error || job.stderr || '';
        console.error(`${RED}Error: Job ${jobId} ${status}${detail ? `: ${detail}` : ''}${RESET}`);
        process.exit(1);
      }
      // Some job payloads nest our execution output under "result"
      if (job.stdout === undefined && job.result && typeof job.result === 'object') {
        return { ...job, ...job.result };
      }
      return job;
    }
    if (Date.now() > deadline) {
      console.error(`${RED}Error: Job ${jobId} did not finish within 600 seconds (last status: ${status || 'unknown'})${RESET}`);
      process.exit(1);
    }
  }
}

/**
 * Validate a resource ID before interpolating it into an API path. Rejects
 * empty, ".", "..", path/query/fragment separators, whitespace and control
 * characters; returns our URL-encoded segment.
 */
function validatePathSegment(value: string | null | undefined, label: string = 'resource ID'): string {
  if (typeof value !== 'string' || !value || value === '.' || value === '..') {
    throw new Error(`Invalid ${label}: ${JSON.stringify(value)}`);
  }
  for (let i = 0; i < value.length; i++) {
    const ch = value[i];
    const code = value.charCodeAt(i);
    if (ch === '/' || ch === '\\' || ch === '?' || ch === '#' || /\s/.test(ch) || code < 0x20 || code === 0x7f) {
      throw new Error(`Invalid ${label}: ${JSON.stringify(value)}`);
    }
  }
  return encodeURIComponent(value);
}

/**
 * Parse a comma-separated list of ports, validating each is an integer in 1..65535.
 */
function parsePorts(raw: string): number[] {
  return raw.split(',').map(p => {
    const trimmed = p.trim();
    if (!/^\d+$/.test(trimmed)) {
      console.error(`${RED}Error: invalid port '${trimmed}' (must be 1-65535)${RESET}`);
      process.exit(1);
    }
    const port = parseInt(trimmed, 10);
    if (port < 1 || port > 65535) {
      console.error(`${RED}Error: invalid port '${trimmed}' (must be 1-65535)${RESET}`);
      process.exit(1);
    }
    return port;
  });
}

/**
 * Read a private file as utf8 without following symlinks. Throws when our
 * path is a symlink or not a regular file, or when it was swapped between
 * lstat and open (dev/ino mismatch).
 */
function readFileNofollow(p: string): string {
  const st = fs.lstatSync(p);
  if (st.isSymbolicLink() || !st.isFile()) {
    throw new Error(`Refusing to read non-regular file: ${p}`);
  }
  const fd = fs.openSync(p, fs.constants.O_RDONLY | (fs.constants.O_NOFOLLOW || 0));
  try {
    const fst = fs.fstatSync(fd);
    if (fst.dev !== st.dev || fst.ino !== st.ino) {
      throw new Error(`File changed while opening: ${p}`);
    }
    return fs.readFileSync(fd, 'utf-8');
  } finally {
    fs.closeSync(fd);
  }
}

function loadAccountsCSV(filePath: string, index: number): { pk: string; sk: string } | null {
  try {
    const content = readFileNofollow(filePath);
    const lines = content.split('\n').filter(l => {
      const t = l.trim();
      return t.length > 0 && !t.startsWith('#');
    });
    if (index < 0 || index >= lines.length) return null;
    const parts = lines[index].split(',');
    if (parts.length < 2) return null;
    const pk = parts[0].trim();
    const sk = parts[1].trim();
    if (!pk || !sk) return null;
    return { pk, sk };
  } catch (e) {
    return null;
  }
}

/** Home directory ($HOME, then %USERPROFILE%), or null when neither is set (never "."). */
function getHomeDir(): string | null {
  return process.env.HOME || process.env.USERPROFILE || null;
}

function getApiKeys(argsPublicKey: string | null, argsSecretKey: string | null, account: number | null): ApiKeys {
  // Tier 1: explicit -p/-k flags
  if (argsPublicKey && argsSecretKey) {
    return { publicKey: argsPublicKey, secretKey: argsSecretKey };
  }

  // Tier 2: --account N → accounts.csv row N (bypasses env vars)
  if (account !== null) {
    const homeDir = getHomeDir();
    const localCsv = './accounts.csv';
    const fromHome = homeDir ? loadAccountsCSV(path.join(homeDir, '.unsandbox', 'accounts.csv'), account) : null;
    if (fromHome) return { publicKey: fromHome.pk, secretKey: fromHome.sk };
    const fromLocal = loadAccountsCSV(localCsv, account);
    if (fromLocal) return { publicKey: fromLocal.pk, secretKey: fromLocal.sk };
    console.error(`${RED}Error: --account ${account} not found in accounts.csv${RESET}`);
    process.exit(1);
  }

  // Tier 3: env vars
  let publicKey = process.env.UNSANDBOX_PUBLIC_KEY;
  let secretKey = process.env.UNSANDBOX_SECRET_KEY;
  if (publicKey && secretKey) {
    return { publicKey, secretKey };
  }

  // Tier 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
  const homeDir = getHomeDir();
  const envAcc = process.env.UNSANDBOX_ACCOUNT;
  const accountIndex = (envAcc && /^\d+$/.test(envAcc)) ? parseInt(envAcc, 10) : 0;
  const fromHome = homeDir ? loadAccountsCSV(path.join(homeDir, '.unsandbox', 'accounts.csv'), accountIndex) : null;
  if (fromHome) return { publicKey: fromHome.pk, secretKey: fromHome.sk };

  // Tier 5: ./accounts.csv row 0
  const fromLocal = loadAccountsCSV('./accounts.csv', accountIndex);
  if (fromLocal) return { publicKey: fromLocal.pk, secretKey: fromLocal.sk };

  // Legacy UNSANDBOX_API_KEY fallback
  const oldKey = process.env.UNSANDBOX_API_KEY;
  if (oldKey) {
    return { publicKey: oldKey, secretKey: oldKey };
  }

  console.error(`${RED}Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set${RESET}`);
  console.error(`${RED}       (or legacy UNSANDBOX_API_KEY for backwards compatibility)${RESET}`);
  process.exit(1);
}

function detectLanguage(filename: string): string {
  // Compound extensions first (case-insensitive): ".deno.ts" and
  // ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
  const lower = filename.toLowerCase();
  if (lower.endsWith('.deno.ts')) return 'deno';
  if (lower.endsWith('.dotnet.cs')) return 'dotnet';
  const ext = path.extname(filename).toLowerCase();
  const lang = EXT_MAP[ext];
  if (!lang) {
    try {
      const firstLine = fs.readFileSync(filename, 'utf-8').split('\n')[0];
      const fromShebang = detectLanguageFromShebang(firstLine);
      if (fromShebang) return fromShebang;
    } catch (e) {}
    console.error(`${RED}Error: Cannot detect language for ${filename}${RESET}`);
    process.exit(1);
  }
  return lang;
}

function apiRequest(endpoint: string, method: string = "GET", data: any = null, keys: ApiKeys): Promise<any> {
  return new Promise((resolve, reject) => {
    const url = new URL(API_BASE + endpoint);
    const timestamp = Math.floor(Date.now() / 1000).toString();
    const body = data ? JSON.stringify(data) : '';
    // Sign the path without its query string: the server verifies against conn.request_path.
    const message = `${timestamp}:${method}:${url.pathname}:${body}`;
    const signature = crypto.createHmac('sha256', keys.secretKey).update(message).digest('hex');

    const options: https.RequestOptions = {
      hostname: url.hostname,
      port: url.port || undefined,
      path: url.pathname + url.search,
      method: method,
      headers: {
        'Authorization': `Bearer ${keys.publicKey}`,
        'X-Timestamp': timestamp,
        'X-Signature': signature,
        'Content-Type': 'application/json',
        'Content-Length': Buffer.byteLength(body)
      },
      timeout: 300000
    };

    const req = transport(url).request(options, (res) => {
      const bodyChunks: Buffer[] = [];
      res.on('data', (chunk: Buffer | string) => { bodyChunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk)); });
      res.on('end', () => {
        const body = Buffer.concat(bodyChunks).toString('utf8');
        if (res.statusCode && res.statusCode >= 200 && res.statusCode < 300) {
          try {
            resolve(JSON.parse(body));
          } catch (e) {
            resolve(body);
          }
        } else {
          if (res.statusCode === 401 && body.toLowerCase().includes('timestamp')) {
            console.error(`${RED}Error: Request timestamp expired (must be within 5 minutes of server time)${RESET}`);
            console.error(`${YELLOW}Your computer's clock may have drifted.${RESET}`);
            console.error("Check your system time and sync with NTP if needed:");
            console.error("  Linux:   sudo ntpdate -s time.nist.gov");
            console.error("  macOS:   sudo sntp -sS time.apple.com");
            console.error("  Windows: w32tm /resync");
          } else if (!printHttpError(res.statusCode, body, res.headers['retry-after'])) {
            console.error(`${RED}Error: HTTP ${res.statusCode} - ${body}${RESET}`);
          }
          process.exit(1);
        }
      });
    });

    req.on('timeout', () => {
      req.destroy(new Error('Request timed out'));
    });
    req.on('error', (e) => {
      console.error(`${RED}Error: ${e.message}${RESET}`);
      process.exit(1);
    });

    if (data) {
      req.write(body);
    }
    req.end();
  });
}

/**
 * Make an authenticated HTTP request with sudo OTP challenge handling.
 * If the server returns 428, prompts for OTP and retries with sudo headers.
 */
function apiRequestWithSudo(endpoint: string, method: string = "GET", data: any = null, keys: ApiKeys): Promise<any> {
  return new Promise((resolve, reject) => {
    const url = new URL(API_BASE + endpoint);
    const timestamp = Math.floor(Date.now() / 1000).toString();
    const body = data ? JSON.stringify(data) : '';
    // Sign the path without its query string: the server verifies against conn.request_path.
    const message = `${timestamp}:${method}:${url.pathname}:${body}`;
    const signature = crypto.createHmac('sha256', keys.secretKey).update(message).digest('hex');

    const options: https.RequestOptions = {
      hostname: url.hostname,
      port: url.port || undefined,
      path: url.pathname + url.search,
      method: method,
      headers: {
        'Authorization': `Bearer ${keys.publicKey}`,
        'X-Timestamp': timestamp,
        'X-Signature': signature,
        'Content-Type': 'application/json'
      },
      timeout: 300000
    };

    const req = transport(url).request(options, (res) => {
      const responseBodyChunks: Buffer[] = [];
      res.on('data', (chunk: Buffer | string) => { responseBodyChunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk)); });
      res.on('end', async () => {
        const responseBody = Buffer.concat(responseBodyChunks).toString('utf8');
        // Handle 428 sudo OTP challenge
        if (res.statusCode === 428) {
          let challengeId = '';
          try {
            const challengeData = JSON.parse(responseBody);
            challengeId = challengeData.challenge_id || '';
          } catch (e) {
            // Ignore JSON parse errors
          }

          // Never read an OTP from piped stdin: refuse rather than hang or
          // consume script input as the code.
          if (!process.stdin.isTTY) {
            console.error(`${RED}Error: sudo OTP required but stdin is not a terminal; re-run interactively${RESET}`);
            process.exit(1);
          }

          console.error(`${YELLOW}Confirmation required. Check your email for a one-time code.${RESET}`);

          const rl = readline.createInterface({
            input: process.stdin,
            output: process.stderr
          });

          rl.question('Enter OTP: ', (otp: string) => {
            rl.close();
            otp = otp.trim();

            if (!otp) {
              console.error(`${RED}Error: Operation cancelled${RESET}`);
              process.exit(1);
            }

            // Retry with sudo headers
            const retryTimestamp = Math.floor(Date.now() / 1000).toString();
            // Sign the path without its query string: the server verifies against conn.request_path.
            const retryMessage = `${retryTimestamp}:${method}:${url.pathname}:${body}`;
            const retrySignature = crypto.createHmac('sha256', keys.secretKey).update(retryMessage).digest('hex');

            const retryOptions: https.RequestOptions = {
              hostname: url.hostname,
              port: url.port || undefined,
              path: url.pathname + url.search,
              method: method,
              headers: {
                'Authorization': `Bearer ${keys.publicKey}`,
                'X-Timestamp': retryTimestamp,
                'X-Signature': retrySignature,
                'Content-Type': 'application/json',
                'X-Sudo-OTP': otp,
                'X-Sudo-Challenge': challengeId
              },
              timeout: 300000
            };

            const retryReq = transport(url).request(retryOptions, (retryRes) => {
              const retryBodyChunks: Buffer[] = [];
              retryRes.on('data', (chunk: Buffer | string) => { retryBodyChunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk)); });
              retryRes.on('end', () => {
                const retryBody = Buffer.concat(retryBodyChunks).toString('utf8');
                if (retryRes.statusCode && retryRes.statusCode >= 200 && retryRes.statusCode < 300) {
                  try {
                    resolve(JSON.parse(retryBody));
                  } catch (e) {
                    resolve(retryBody);
                  }
                } else {
                  if (!printHttpError(retryRes.statusCode, retryBody, retryRes.headers['retry-after'])) {
                    console.error(`${RED}Error: HTTP ${retryRes.statusCode} - ${retryBody}${RESET}`);
                  }
                  process.exit(1);
                }
              });
            });

            retryReq.on('timeout', () => {
              retryReq.destroy(new Error('Request timed out'));
            });
            retryReq.on('error', (e) => {
              console.error(`${RED}Error: ${e.message}${RESET}`);
              process.exit(1);
            });

            if (data) {
              retryReq.write(body);
            }
            retryReq.end();
          });
          return;
        }

        if (res.statusCode && res.statusCode >= 200 && res.statusCode < 300) {
          try {
            resolve(JSON.parse(responseBody));
          } catch (e) {
            resolve(responseBody);
          }
        } else {
          if (res.statusCode === 401 && responseBody.toLowerCase().includes('timestamp')) {
            console.error(`${RED}Error: Request timestamp expired (must be within 5 minutes of server time)${RESET}`);
            console.error(`${YELLOW}Your computer's clock may have drifted.${RESET}`);
            console.error("Check your system time and sync with NTP if needed:");
            console.error("  Linux:   sudo ntpdate -s time.nist.gov");
            console.error("  macOS:   sudo sntp -sS time.apple.com");
            console.error("  Windows: w32tm /resync");
          } else if (!printHttpError(res.statusCode, responseBody, res.headers['retry-after'])) {
            console.error(`${RED}Error: HTTP ${res.statusCode} - ${responseBody}${RESET}`);
          }
          process.exit(1);
        }
      });
    });

    req.on('timeout', () => {
      req.destroy(new Error('Request timed out'));
    });
    req.on('error', (e) => {
      console.error(`${RED}Error: ${e.message}${RESET}`);
      process.exit(1);
    });

    if (data) {
      req.write(body);
    }
    req.end();
  });
}

// Signed API request that resolves non-2xx bodies instead of exiting (key validation).
function apiRequestSoft(endpoint: string, method: string = "GET", data: any = null, keys: ApiKeys): Promise<any> {
  return new Promise((resolve, reject) => {
    const url = new URL(API_BASE + endpoint);
    const timestamp = Math.floor(Date.now() / 1000).toString();
    const body = data ? JSON.stringify(data) : '';
    // Sign the path without its query string: the server verifies against conn.request_path.
    const message = `${timestamp}:${method}:${url.pathname}:${body}`;
    const signature = crypto.createHmac('sha256', keys.secretKey).update(message).digest('hex');

    const options: https.RequestOptions = {
      hostname: url.hostname,
      port: url.port || undefined,
      path: url.pathname + url.search,
      method: method,
      headers: {
        'Authorization': `Bearer ${keys.publicKey}`,
        'X-Timestamp': timestamp,
        'X-Signature': signature,
        'Content-Type': 'application/json',
        'Content-Length': String(Buffer.byteLength(body))
      },
      timeout: 30000
    };

    const req = transport(url).request(options, (res) => {
      const bodyChunks: Buffer[] = [];
      res.on('data', (chunk: Buffer | string) => { bodyChunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk)); });
      res.on('end', () => {
        const body = Buffer.concat(bodyChunks).toString('utf8');
        try {
          const parsed = JSON.parse(body);
          resolve(parsed);
        } catch (e) {
          resolve({ error: body, status: res.statusCode });
        }
      });
    });

    req.on('timeout', () => {
      req.destroy(new Error('Request timed out'));
    });
    req.on('error', (e) => {
      reject(e);
    });

    if (data) {
      req.write(body);
    }
    req.end();
  });
}

function apiRequestText(endpoint: string, method: string, body: string, keys: ApiKeys): Promise<any> {
  return new Promise((resolve, reject) => {
    const url = new URL(API_BASE + endpoint);
    const timestamp = Math.floor(Date.now() / 1000).toString();
    const message = `${timestamp}:${method}:${url.pathname}:${body}`;
    const signature = crypto.createHmac('sha256', keys.secretKey).update(message).digest('hex');

    const options: https.RequestOptions = {
      hostname: url.hostname,
      port: url.port || undefined,
      path: url.pathname,
      method: method,
      headers: {
        'Authorization': `Bearer ${keys.publicKey}`,
        'X-Timestamp': timestamp,
        'X-Signature': signature,
        'Content-Type': 'text/plain'
      },
      timeout: 300000
    };

    const req = transport(url).request(options, (res) => {
      const responseBodyChunks: Buffer[] = [];
      res.on('data', (chunk: Buffer | string) => { responseBodyChunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk)); });
      res.on('end', () => {
        const responseBody = Buffer.concat(responseBodyChunks).toString('utf8');
        if (res.statusCode && res.statusCode >= 200 && res.statusCode < 300) {
          try {
            resolve(JSON.parse(responseBody));
          } catch (e) {
            resolve({ error: responseBody });
          }
        } else {
          printHttpError(res.statusCode, responseBody, res.headers['retry-after']);
          resolve({ error: `HTTP ${res.statusCode} - ${responseBody}` });
        }
      });
    });

    req.on('timeout', () => {
      req.destroy(new Error('Request timed out'));
    });
    req.on('error', (e) => {
      resolve({ error: e.message });
    });

    req.write(body);
    req.end();
  });
}

// ============================================================================
// Environment Secrets Vault Functions
// ============================================================================

const MAX_ENV_CONTENT_SIZE = 64 * 1024; // 64KB max

async function serviceEnvStatus(serviceId: string, keys: ApiKeys): Promise<void> {
  const result = await apiRequest(`/services/${validatePathSegment(serviceId)}/env`, "GET", null, keys);
  const hasVault = result.has_vault;

  if (!hasVault) {
    console.log("Vault exists: no");
    console.log("Variable count: 0");
  } else {
    console.log("Vault exists: yes");
    console.log(`Variable count: ${result.count || 0}`);
    if (result.updated_at) {
      const date = new Date(result.updated_at * 1000);
      console.log(`Last updated: ${date.toISOString().replace('T', ' ').split('.')[0]}`);
    }
  }
}

async function serviceEnvSet(serviceId: string, envContent: string, keys: ApiKeys): Promise<boolean> {
  if (!envContent) {
    console.error(`${RED}Error: No environment content provided${RESET}`);
    return false;
  }

  if (envContent.length > MAX_ENV_CONTENT_SIZE) {
    console.error(`${RED}Error: Environment content too large (max ${MAX_ENV_CONTENT_SIZE} bytes)${RESET}`);
    return false;
  }

  const result = await apiRequestText(`/services/${validatePathSegment(serviceId)}/env`, "PUT", envContent, keys);

  if (result.error) {
    console.error(`${RED}Error: ${result.error}${RESET}`);
    return false;
  }

  const count = result.count || 0;
  const plural = count === 1 ? '' : 's';
  console.log(`${GREEN}Environment vault updated: ${count} variable${plural}${RESET}`);
  if (result.message) console.log(result.message);
  return true;
}

async function serviceEnvExport(serviceId: string, keys: ApiKeys): Promise<void> {
  const result = await apiRequest(`/services/${validatePathSegment(serviceId)}/env/export`, "POST", {}, keys);
  const envContent = result.env || '';
  if (envContent) {
    process.stdout.write(envContent);
    if (!envContent.endsWith('\n')) console.log();
  }
}

async function serviceEnvDelete(serviceId: string, keys: ApiKeys): Promise<void> {
  await apiRequest(`/services/${validatePathSegment(serviceId)}/env`, "DELETE", null, keys);
  console.log(`${GREEN}Environment vault deleted${RESET}`);
}

function readEnvFile(filepath: string): string {
  try {
    return fs.readFileSync(filepath, 'utf-8');
  } catch (e) {
    console.error(`${RED}Error: Env file not found: ${filepath}${RESET}`);
    process.exit(1);
  }
}

function getLanguagesCachePath(): string | null {
  const homeDir = process.env.HOME || process.env.USERPROFILE;
  if (!homeDir) return null;
  return path.join(homeDir, '.unsandbox', 'languages.json');
}

function loadLanguagesCache(): string[] | null {
  try {
    const cachePath = getLanguagesCachePath();
    if (!cachePath) return null;
    const stat = fs.lstatSync(cachePath);
    if (stat.isSymbolicLink() || !stat.isFile()) {
      return null;
    }
    const ageSeconds = (Date.now() - stat.mtimeMs) / 1000;
    if (ageSeconds >= LANGUAGES_CACHE_TTL) {
      return null;
    }
    const data = JSON.parse(readFileNofollow(cachePath));
    return data.languages || null;
  } catch (e) {
    return null;
  }
}

function saveLanguagesCache(languages: string[]): void {
  try {
    const cachePath = getLanguagesCachePath();
    if (!cachePath) return;
    const cacheDir = path.dirname(cachePath);
    if (!fs.existsSync(cacheDir)) {
      fs.mkdirSync(cacheDir, { recursive: true, mode: 0o700 });
    }
    const data = { languages: languages, timestamp: Math.floor(Date.now() / 1000) };
    writeFileAtomic0600(cachePath, JSON.stringify(data));
  } catch (e) {
    // Cache failures are non-fatal
  }
}

function buildEnvContent(envs: string[], envFile: string | null): string {
  const parts: string[] = [];

  // Read from env file first
  if (envFile) {
    parts.push(readEnvFile(envFile));
  }

  // Add -e flags
  envs.forEach(e => {
    if (e.includes('=')) {
      parts.push(e);
    }
  });

  return parts.join('\n');
}

async function cmdServiceEnv(action: string, target: string, envs: string[], envFile: string | null, keys: ApiKeys): Promise<void> {
  if (!action) {
    console.error(`${RED}Error: env action required (status, set, export, delete)${RESET}`);
    process.exit(1);
  }

  if (!target) {
    console.error(`${RED}Error: Service ID required for env command${RESET}`);
    process.exit(1);
  }

  switch (action) {
    case 'status':
      await serviceEnvStatus(target, keys);
      break;
    case 'set':
      const envContent = buildEnvContent(envs, envFile);
      if (!envContent) {
        console.error(`${RED}Error: No env content provided. Use -e KEY=VAL or --env-file${RESET}`);
        process.exit(1);
      }
      await serviceEnvSet(target, envContent, keys);
      break;
    case 'export':
      await serviceEnvExport(target, keys);
      break;
    case 'delete':
      await serviceEnvDelete(target, keys);
      break;
    default:
      console.error(`${RED}Error: Unknown env action '${action}'. Use: status, set, export, delete${RESET}`);
      process.exit(1);
  }
}


// Process exit code for a finished execute/service exec job: failed/timeout/
// cancelled never exit 0, and codes outside 1..255 (or non-integral) map to 1.
function jobExitCode(result: any): number {
  let raw: any = result && typeof result === 'object' ? result.exit_code : undefined;
  if ((raw === undefined || raw === null) && result && typeof result.result === 'object' && result.result !== null) {
    raw = result.result.exit_code;
  }
  let rc = 0;
  if (raw !== undefined && raw !== null) {
    const n = Number(raw);
    rc = Number.isInteger(n) ? n : 1;
  }
  const status = result && typeof result === 'object' ? result.status : undefined;
  if (rc === 0 && (status === 'failed' || status === 'timeout' || status === 'cancelled')) rc = 1;
  return rc;
}
async function cmdExecute(args: Args): Promise<void> {
  const keys = getApiKeys(args.publicKey, args.apiKey, args.account);

  let code: string;
  let language: string;
  if (args.shell) {
    // Inline code: un.ts -s LANG 'code'
    language = args.shell;
    code = args.sourceFile!;
  } else {
    try {
      code = fs.readFileSync(args.sourceFile!, 'utf-8');
    } catch (e) {
      console.error(`${RED}Error: File not found: ${args.sourceFile}${RESET}`);
      process.exit(1);
    }
    language = detectLanguage(args.sourceFile!);
  }
  const payload: any = { language, code };

  if (args.env && args.env.length > 0) {
    payload.env = {};
    args.env.forEach(e => {
      const idx = e.indexOf('=');
      if (idx > 0) {
        payload.env[e.substring(0, idx)] = e.substring(idx + 1);
      }
    });
  }

  if (args.files && args.files.length > 0) {
    payload.input_files = encodeInputFiles(args.files);
  }

  // -a requests artifacts; -o DIR implies -a
  if (args.artifacts || args.outputDir) payload.return_artifact = true;
  if (args.network) payload.network_mode = args.network;
  if (args.vcpu) payload.vcpu = args.vcpu;
  if (args.os) payload.os = args.os;

  let result = await apiRequest("/execute", "POST", payload, keys);
  // POST /execute may return 202 {"job_id", "status": "pending"|"running"}; poll until terminal
  if (result && typeof result === 'object' && result.stdout === undefined && result.job_id !== undefined &&
      (result.status === undefined || result.status === 'pending' || result.status === 'running' || result.status === 'queued')) {
    result = await waitServiceExecuteJob(result.job_id, keys);
  }

  if (result.stdout) process.stdout.write(`${BLUE}${result.stdout}${RESET}`);
  if (result.stderr) process.stderr.write(`${RED}${result.stderr}${RESET}`);

  if ((args.artifacts || args.outputDir) && result.artifacts) {
    const outDir = args.outputDir || '.';
    if (!fs.existsSync(outDir)) fs.mkdirSync(outDir, { recursive: true, mode: 0o700 });
    result.artifacts.forEach((artifact: any) => {
      const filename = artifact ? artifact.filename : undefined;
      if (!isSafeArtifactFilename(filename)) {
        console.error(`${RED}Error: refusing unsafe artifact filename '${typeof filename === 'string' ? filename : '(null)'}'${RESET}`);
        process.exit(1);
      }
      const content = Buffer.from(artifact.content_base64, 'base64');
      // filename is a validated basename, so our path stays inside outDir
      const filepath = path.join(outDir, filename);
      try {
        // Refuse symlinks; O_EXCL temp + rename, owner-only rwx (0700)
        writeFileAtomic0600(filepath, content, 0o700);
      } catch (e: any) {
        console.error(`${RED}Error: could not write artifact ${filepath}: ${e && e.message ? e.message : e}${RESET}`);
        process.exit(1);
      }
      console.error(`${GREEN}Saved: ${filepath}${RESET}`);
    });
  }

  const rc = jobExitCode(result);
  const finalCode = rc === 0 ? 0 : (rc >= 1 && rc <= 255 ? rc : 1);
  process.exit(finalCode);
}

async function cmdSession(args: Args): Promise<void> {
  const keys = getApiKeys(args.publicKey, args.apiKey, args.account);

  if (args.list) {
    const result = await apiRequest("/sessions", "GET", null, keys);
    const sessions = result.sessions || [];
    if (sessions.length === 0) {
      console.log("No active sessions");
    } else {
      console.log(`${'ID'.padEnd(40)} ${'Shell'.padEnd(10)} ${'Status'.padEnd(10)} Created`);
      sessions.forEach((s: any) => {
        console.log(`${(s.id || 'N/A').padEnd(40)} ${(s.shell || 'N/A').padEnd(10)} ${(s.status || 'N/A').padEnd(10)} ${s.created_at || 'N/A'}`);
      });
    }
    return;
  }

  if (args.snapshot) {
    const payload: any = { hot: args.hot };
    if (args.snapshotName) payload.name = args.snapshotName;
    const result = await apiRequest(`/sessions/${validatePathSegment(args.snapshot)}/snapshot`, "POST", payload, keys);
    console.log(`${GREEN}Snapshot created: ${result.id || result.snapshot_id || 'N/A'}${RESET}`);
    return;
  }

  if (args.kill) {
    await apiRequest(`/sessions/${validatePathSegment(args.kill)}`, "DELETE", null, keys);
    console.log(`${GREEN}Session terminated: ${args.kill}${RESET}`);
    return;
  }

  if (args.boost) {
    const payload: any = {};
    if (args.vcpu !== null) {
      if (args.vcpu < 1 || args.vcpu > 8) {
        console.error(`${RED}Error: vCPU must be between 1 and 8${RESET}`);
        process.exit(1);
      }
      payload.vcpu = args.vcpu;
    }
    await apiRequest(`/sessions/${validatePathSegment(args.boost)}/boost`, "POST", payload, keys);
    console.log(`${GREEN}Session boosted: ${args.boost}${RESET}`);
    return;
  }

  if (args.unboost) {
    await apiRequest(`/sessions/${validatePathSegment(args.unboost)}/unboost`, "POST", {}, keys);
    console.log(`${GREEN}Session unboosted: ${args.unboost}${RESET}`);
    return;
  }

  if (args.execute) {
    if (!args.command_arg) {
      console.error(`${RED}Error: --execute requires ID and CMD${RESET}`);
      process.exit(1);
    }
    const payload = { language: "bash", code: args.command_arg };
    let result = await apiRequest(`/sessions/${validatePathSegment(args.execute)}/execute`, "POST", payload, keys);
    // POST /sessions/:id/execute returns 202 {"job_id": ...}; poll until terminal
    if (result && typeof result === 'object' &&
        (result.stdout === undefined || result.status === 'pending' || result.status === 'running' || result.status === 'queued') &&
        result.job_id !== undefined) {
      result = await waitServiceExecuteJob(result.job_id, keys);
    }
    if (result.stdout) process.stdout.write(`${BLUE}${result.stdout}${RESET}`);
    if (result.stderr) process.stderr.write(`${RED}${result.stderr}${RESET}`);
    const rc = jobExitCode(result);
    const finalCode = rc === 0 ? 0 : (rc >= 1 && rc <= 255 ? rc : 1);
    if (finalCode !== 0) process.exit(finalCode);
    return;
  }

  if (args.sleep) {
    await apiRequest(`/sessions/${validatePathSegment(args.sleep)}/freeze`, "POST", null, keys);
    console.log(`${GREEN}Session frozen: ${args.sleep}${RESET}`);
    return;
  }

  if (args.wake) {
    await apiRequest(`/sessions/${validatePathSegment(args.wake)}/unfreeze`, "POST", null, keys);
    console.log(`${GREEN}Session unfreezing: ${args.wake}${RESET}`);
    return;
  }

  if (args.attach) {
    console.log(`${YELLOW}Attaching to session ${args.attach}...${RESET}`);
    console.log(`${YELLOW}(Interactive sessions require WebSocket - use un2 for full support)${RESET}`);
    return;
  }

  const payload: any = { shell: args.shell || "bash" };
  if (args.network) payload.network_mode = args.network;
  if (args.vcpu) payload.vcpu = args.vcpu;
  if (args.tmux) payload.multiplexer = "tmux";
  if (args.screen) payload.multiplexer = "screen";
  if (args.audit) payload.audit = true;
  if (args.os) payload.os = args.os;

  // Add input files
  if (args.files && args.files.length > 0) {
    payload.input_files = encodeInputFiles(args.files);
  }

  console.log(`${YELLOW}Creating session...${RESET}`);
  const result = await apiRequest("/sessions", "POST", payload, keys);
  console.log(`${GREEN}Session created: ${result.session_id || result.id || 'N/A'}${RESET}`);
  console.log(`${YELLOW}(Interactive sessions require WebSocket - use un2 for full support)${RESET}`);
}

export async function executeAsync(
  language: string,
  code: string,
  options: Record<string, any> = {},
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null
): Promise<any> {
  const keys = getApiKeys(publicKey, secretKey, account);
  const payload: Record<string, any> = { ...options, language, code };
  return apiRequest("/execute/async", "POST", payload, keys);
}

export async function getJob(
  jobId: string,
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null
): Promise<any> {
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/jobs/${validatePathSegment(jobId, 'job ID')}`, "GET", null, keys);
}

export async function cancelJob(
  jobId: string,
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null
): Promise<any> {
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/jobs/${validatePathSegment(jobId, 'job ID')}`, "DELETE", null, keys);
}

export async function serviceLock(serviceId: string, publicKey: string | null = null, secretKey: string | null = null, account: number | null = null): Promise<any> {
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/services/${validatePathSegment(serviceId)}/lock`, "POST", {}, keys);
}

export async function serviceUnlock(serviceId: string, publicKey: string | null = null, secretKey: string | null = null, account: number | null = null): Promise<any> {
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequestWithSudo(`/services/${validatePathSegment(serviceId)}/unlock`, "POST", {}, keys);
}

export async function updateServiceDomains(serviceId: string, domains: string[], action: string = 'custom_domains', publicKey: string | null = null, secretKey: string | null = null, account: number | null = null): Promise<any> {
  const key = action || 'custom_domains';
  if (key !== 'custom_domains' && key !== 'add' && key !== 'remove') {
    throw new Error('action must be custom_domains, add, or remove');
  }
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/services/${validatePathSegment(serviceId)}/domains`, "PUT", { [key]: Array.isArray(domains) ? domains : [] }, keys);
}

export interface ServiceForkOptions {
  name?: string | null;
  ports?: number[] | string | null;
  vcpu?: number | null;
  network?: string | null;
  start?: boolean | null;
}

function forkPorts(ports: number[] | string): number[] {
  let items: unknown[];
  if (Array.isArray(ports)) {
    items = ports;
  } else if (typeof ports === 'string') {
    items = ports.split(',').map((p) => p.trim());
  } else {
    throw new Error(`Invalid ports list: ${JSON.stringify(ports)}`);
  }
  if (items.length === 0) {
    throw new Error(`Invalid ports list: ${JSON.stringify(ports)}`);
  }
  return items.map((p) => {
    if (typeof p === 'boolean') {
      throw new Error(`Invalid ports list: ${JSON.stringify(ports)}`);
    }
    let n: number;
    if (typeof p === 'number') {
      n = p;
    } else if (typeof p === 'string') {
      const s = p.trim();
      n = /^\d+$/.test(s) ? parseInt(s, 10) : NaN;
    } else {
      n = NaN;
    }
    if (!Number.isInteger(n) || n < 1 || n > 65535) {
      throw new Error(`Invalid ports list: ${JSON.stringify(ports)}`);
    }
    return n;
  });
}

function buildForkBody(opts: ServiceForkOptions = {}): Record<string, any> {
  const body: Record<string, any> = {};
  if (opts.name) body.name = opts.name;
  if (opts.ports !== undefined && opts.ports !== null && opts.ports !== '' &&
      !(Array.isArray(opts.ports) && opts.ports.length === 0)) {
    body.ports = forkPorts(opts.ports);
  }
  if (opts.vcpu !== undefined && opts.vcpu !== null) {
    if (typeof opts.vcpu !== 'number' || !Number.isInteger(opts.vcpu) || opts.vcpu < 1 || opts.vcpu > 8) {
      throw new Error(`vcpu must be an integer 1-8 (got ${JSON.stringify(opts.vcpu)})`);
    }
    body.vcpu = opts.vcpu;
  }
  if (opts.network !== undefined && opts.network !== null && opts.network !== '') {
    if (opts.network !== 'zerotrust' && opts.network !== 'semitrusted') {
      throw new Error(`network must be 'zerotrust' or 'semitrusted' (got ${JSON.stringify(opts.network)})`);
    }
    body.network_mode = opts.network;
  }
  if (opts.start !== undefined && opts.start !== null) body.start = Boolean(opts.start);
  return body;
}

export async function serviceFork(
  serviceId: string,
  opts: ServiceForkOptions = {},
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null,
): Promise<any> {
  const sid = validatePathSegment(serviceId);
  const body = buildForkBody(opts || {});
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/services/${sid}/fork`, "POST", body, keys);
}

function validateMaxUnattended(maxUnattended: number | string | null | undefined): number | null {
  if (maxUnattended === undefined || maxUnattended === null) {
    return null;
  }
  if (typeof maxUnattended === 'boolean') {
    throw new Error('max_unattended must be an integer between 1 and 100');
  }
  let parsed: number;
  if (typeof maxUnattended === 'number') {
    if (!Number.isInteger(maxUnattended)) {
      throw new Error('max_unattended must be an integer between 1 and 100');
    }
    parsed = maxUnattended;
  } else if (typeof maxUnattended === 'string') {
    const trimmed = maxUnattended.trim();
    if (!/^[0-9]+$/.test(trimmed)) {
      throw new Error('max_unattended must be an integer between 1 and 100');
    }
    parsed = Number(trimmed);
  } else {
    throw new Error('max_unattended must be an integer between 1 and 100');
  }
  if (!Number.isSafeInteger(parsed) || parsed < 1 || parsed > 100) {
    throw new Error('max_unattended must be an integer between 1 and 100');
  }
  return parsed;
}

function buildCronSetBody(
  schedule: string,
  command: string,
  maxUnattended: number | string | null | undefined = null,
): Record<string, any> {
  if (typeof schedule !== 'string' || !schedule.trim() || typeof command !== 'string' || !command.trim()) {
    throw new Error('Schedule and command are required');
  }
  const body: Record<string, any> = { entries: [{ schedule, command }] };
  const validatedMax = validateMaxUnattended(maxUnattended);
  if (validatedMax !== null) {
    body.max_unattended = validatedMax;
  }
  return body;
}

function buildCronSyncBody(
  maxUnattended: number | string | null | undefined = null,
): Record<string, any> {
  const body: Record<string, any> = { sync_crontab: true };
  const validatedMax = validateMaxUnattended(maxUnattended);
  if (validatedMax !== null) {
    body.max_unattended = validatedMax;
  }
  return body;
}

export async function serviceCronGet(
  serviceId: string,
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null,
): Promise<any> {
  const sid = validatePathSegment(serviceId, 'serviceId');
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/services/${sid}/cron`, "GET", null, keys);
}

export async function serviceCronSet(
  serviceId: string,
  schedule: string,
  command: string,
  maxUnattended: number | string | null | undefined = null,
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null,
): Promise<any> {
  const sid = validatePathSegment(serviceId, 'serviceId');
  const body = buildCronSetBody(schedule, command, maxUnattended);
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/services/${sid}/cron`, "PUT", body, keys);
}

export async function serviceCronSync(
  serviceId: string,
  maxUnattended: number | string | null | undefined = null,
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null,
): Promise<any> {
  const sid = validatePathSegment(serviceId, 'serviceId');
  const body = buildCronSyncBody(maxUnattended);
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/services/${sid}/cron`, "PUT", body, keys);
}

export async function serviceCronClear(
  serviceId: string,
  publicKey: string | null = null,
  secretKey: string | null = null,
  account: number | null = null,
): Promise<any> {
  const sid = validatePathSegment(serviceId, 'serviceId');
  const keys = getApiKeys(publicKey, secretKey, account);
  return apiRequest(`/services/${sid}/cron`, "DELETE", null, keys);
}

function printCronResult(result: any, actionLabel: string, asJson: boolean): void {
  if (asJson) {
    console.log(JSON.stringify(result));
    return;
  }
  console.log(`${GREEN}${actionLabel}${RESET}`);
  if (!result || typeof result !== 'object') return;
  const sid = result.service_id || result.id;
  if (sid) console.log(`Service ID: ${sid}`);
  if (Array.isArray(result.entries)) {
    if (result.entries.length === 0) {
      console.log('Entries: (none)');
    } else {
      console.log(`Entries (${result.entries.length}):`);
      for (const entry of result.entries) {
        if (entry && typeof entry === 'object') {
          console.log(`  ${entry.schedule || ''}  ${entry.command || ''}`);
        } else {
          console.log(`  ${entry}`);
        }
      }
    }
  }
  if (result.next_run !== undefined && result.next_run !== null) console.log(`Next run: ${result.next_run}`);
  if (result.unattended_runs !== undefined && result.unattended_runs !== null) console.log(`Unattended runs: ${result.unattended_runs}`);
  if (result.max_unattended !== undefined && result.max_unattended !== null) console.log(`Max unattended: ${result.max_unattended}`);
  if (result.paused !== undefined && result.paused !== null) console.log(`Paused: ${result.paused}`);
  if (result.status !== undefined && result.status !== null) console.log(`Status: ${result.status}`);
  if (result.message !== undefined && result.message !== null) console.log(`Message: ${result.message}`);
}

function printForkResult(result: any, sourceId: string, asJson: boolean): void {
  if (asJson) {
    console.log(JSON.stringify(result));
    return;
  }
  const svc = (result && typeof result.service === 'object' && result.service !== null) ? result.service : (result || {});
  console.log(`${GREEN}Service forked${RESET}`);
  const sid = svc.id || svc.service_id;
  if (sid) console.log(`Service ID: ${sid}`);
  if (svc.name) console.log(`Name: ${svc.name}`);
  const from = svc.forked_from || (result && result.forked_from) || sourceId;
  console.log(`Forked from: ${from}`);
  const state = svc.state || svc.status;
  if (state) console.log(`State: ${state}`);
  if (svc.url) console.log(`URL: ${svc.url}`);
  const forkMs = svc.fork_ms !== undefined ? svc.fork_ms : (result ? result.fork_ms : undefined);
  if (forkMs !== undefined && forkMs !== null) console.log(`Fork time: ${forkMs} ms`);
}

async function cmdService(args: Args): Promise<void> {
  const forkCronOps = [args.fork, args.cron, args.cronSet, args.cronSync, args.cronClear].filter(Boolean);
  if (forkCronOps.length > 1) {
    console.error(`${RED}Error: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive${RESET}`);
    process.exit(2);
  }
  if (args.maxUnattended !== null) {
    if (!args.cronSet && !args.cronSync) {
      console.error(`${RED}Error: --max-unattended applies only to --cron-set or --cron-sync${RESET}`);
      process.exit(2);
    }
    try {
      validateMaxUnattended(args.maxUnattended);
    } catch (e: any) {
      console.error(`${RED}Error: ${e.message}${RESET}`);
      process.exit(2);
    }
  }
  if (args.noStart && !args.fork) {
    console.error(`${RED}Error: --no-start applies to --fork${RESET}`);
    process.exit(2);
  }
  if (args.cron || args.cronSet || args.cronSync || args.cronClear) {
    const targetId = (args.cron || args.cronSet || args.cronSync || args.cronClear) as string;
    try {
      validatePathSegment(targetId, 'serviceId');
      if (args.cronSet) {
        buildCronSetBody(args.cronSchedule || '', args.cronCommand || '', args.maxUnattended);
      } else if (args.cronSync) {
        buildCronSyncBody(args.maxUnattended);
      }
    } catch (e: any) {
      console.error(`${RED}Error: ${e.message}${RESET}`);
      process.exit(2);
    }
    const cronKeys = getApiKeys(args.publicKey, args.apiKey, args.account);
    if (args.cron) {
      const result = await serviceCronGet(args.cron, cronKeys.publicKey, cronKeys.secretKey, null);
      printCronResult(result, 'Service cron', args.jsonOutput);
    } else if (args.cronSet) {
      const result = await serviceCronSet(
        args.cronSet,
        args.cronSchedule as string,
        args.cronCommand as string,
        args.maxUnattended,
        cronKeys.publicKey,
        cronKeys.secretKey,
        null,
      );
      printCronResult(result, 'Service cron updated', args.jsonOutput);
    } else if (args.cronSync) {
      const result = await serviceCronSync(args.cronSync, args.maxUnattended, cronKeys.publicKey, cronKeys.secretKey, null);
      printCronResult(result, 'Service cron synced', args.jsonOutput);
    } else {
      const result = await serviceCronClear(args.cronClear as string, cronKeys.publicKey, cronKeys.secretKey, null);
      printCronResult(result, 'Service cron cleared', args.jsonOutput);
    }
    return;
  }
  const keys = getApiKeys(args.publicKey, args.apiKey, args.account);

  if (args.list) {
    const result = await apiRequest("/services", "GET", null, keys);
    const services = result.services || [];
    if (services.length === 0) {
      console.log("No services");
    } else {
      console.log(`${'ID'.padEnd(20)} ${'Name'.padEnd(15)} ${'Status'.padEnd(10)} ${'Ports'.padEnd(15)} Domains`);
      services.forEach((s: any) => {
        const ports = (s.ports || []).join(',');
        const domains = (s.domains || []).join(',');
        console.log(`${(s.id || 'N/A').padEnd(20)} ${(s.name || 'N/A').padEnd(15)} ${(s.status || 'N/A').padEnd(10)} ${ports.padEnd(15)} ${domains}`);
      });
    }
    return;
  }

  if (args.snapshot) {
    const payload: any = { hot: args.hot };
    if (args.snapshotName) payload.name = args.snapshotName;
    const result = await apiRequest(`/services/${validatePathSegment(args.snapshot)}/snapshot`, "POST", payload, keys);
    console.log(`${GREEN}Snapshot created: ${result.id || result.snapshot_id || 'N/A'}${RESET}`);
    return;
  }

  if (args.info) {
    const result = await apiRequest(`/services/${validatePathSegment(args.info)}`, "GET", null, keys);
    console.log(JSON.stringify(result, null, 2));
    return;
  }

  if (args.logs) {
    const result = await apiRequest(`/services/${validatePathSegment(args.logs)}/logs?all=true`, "GET", null, keys);
    console.log(result.log || result.logs || "");
    return;
  }

  if (args.tail) {
    const result = await apiRequest(`/services/${validatePathSegment(args.tail)}/logs`, "GET", null, keys);
    console.log(result.log || result.logs || "");
    return;
  }

  if (args.sleep) {
    await apiRequest(`/services/${validatePathSegment(args.sleep)}/freeze`, "POST", null, keys);
    console.log(`${GREEN}Service frozen: ${args.sleep}${RESET}`);
    return;
  }

  if (args.wake) {
    await apiRequest(`/services/${validatePathSegment(args.wake)}/unfreeze`, "POST", null, keys);
    console.log(`${GREEN}Service unfreezing: ${args.wake}${RESET}`);
    return;
  }

  if (args.destroy) {
    await apiRequestWithSudo(`/services/${validatePathSegment(args.destroy)}`, "DELETE", null, keys);
    console.log(`${GREEN}Service destroyed: ${args.destroy}${RESET}`);
    return;
  }

  if (args.serviceLock) {
    await apiRequest(`/services/${validatePathSegment(args.serviceLock)}/lock`, "POST", {}, keys);
    console.log(`${GREEN}Service locked: ${args.serviceLock}${RESET}`);
    return;
  }

  if (args.serviceUnlock) {
    await apiRequestWithSudo(`/services/${validatePathSegment(args.serviceUnlock)}/unlock`, "POST", {}, keys);
    console.log(`${GREEN}Service unlocked: ${args.serviceUnlock}${RESET}`);
    return;
  }

  if (args.resize) {
    if (!args.vcpu) {
      console.error(`${RED}Error: --vcpu required with --resize${RESET}`);
      process.exit(1);
    }
    const payload = { vcpu: args.vcpu };
    await apiRequest(`/services/${validatePathSegment(args.resize)}`, "PATCH", payload, keys);
    console.log(`${GREEN}Service resized to ${args.vcpu} vCPU, ${args.vcpu * 2}GB RAM${RESET}`);
    return;
  }

  if (args.addDomain !== null || args.removeDomain !== null || args.setDomains !== null) {
    const targetId = args.addDomain !== null ? args.addDomain
      : (args.removeDomain !== null ? args.removeDomain : args.setDomains!);
    const flag = args.addDomain !== null ? '--add-domain'
      : (args.removeDomain !== null ? '--remove-domain' : '--set-domains');
    const action = args.addDomain !== null ? 'add'
      : (args.removeDomain !== null ? 'remove' : 'custom_domains');
    if (args.domains === null) {
      console.error(`${RED}Error: --domains required with ${flag}${RESET}`);
      process.exit(1);
    }
    const domainList = args.domains.split(',').map((d) => d.trim()).filter((d) => d.length > 0);
    if (action !== 'custom_domains' && domainList.length === 0) {
      console.error(`${RED}Error: --domains requires at least one domain with ${flag}${RESET}`);
      process.exit(1);
    }
    const result = await apiRequest(`/services/${validatePathSegment(targetId)}/domains`, "PUT", { [action]: domainList }, keys);
    console.log(`${GREEN}Service domains updated: ${targetId}${RESET}`);
    console.log(JSON.stringify(result, null, 2));
    return;
  }

  if (args.setUnfreezeOnDemand) {
    const enabled = args.setUnfreezeOnDemandValue !== null
      ? args.setUnfreezeOnDemandValue
      : args.unfreezeOnDemand;
    if (enabled === null) {
      console.error(`${RED}Error: --set-unfreeze-on-demand requires true|false|1|0${RESET}`);
      process.exit(1);
    }
    const payload = { unfreeze_on_demand: enabled };
    await apiRequest(`/services/${validatePathSegment(args.setUnfreezeOnDemand)}`, "PATCH", payload, keys);
    console.log(`${GREEN}Unfreeze on demand ${enabled ? 'enabled' : 'disabled'} for service ${args.setUnfreezeOnDemand}${RESET}`);
    return;
  }

  if (args.setShowFreezePage) {
    const enabled = args.showFreezePage === true;
    const payload = { show_freeze_page: enabled };
    await apiRequest(`/services/${validatePathSegment(args.setShowFreezePage)}`, "PATCH", payload, keys);
    console.log(`${GREEN}Show freeze page ${enabled ? 'enabled' : 'disabled'} for service ${args.setShowFreezePage}${RESET}`);
    return;
  }

  if (args.redeploy) {
    const payload: any = {};
    if (args.bootstrap) {
      payload.bootstrap = args.bootstrap;
    }
    if (args.bootstrapFile) {
      if (!fs.existsSync(args.bootstrapFile)) {
        console.error(`${RED}Error: Bootstrap file not found: ${args.bootstrapFile}${RESET}`);
        process.exit(1);
      }
      payload.bootstrap_content = fs.readFileSync(args.bootstrapFile, 'utf-8');
    }
    if (args.files && args.files.length > 0) {
      payload.input_files = encodeInputFiles(args.files);
    }
    await apiRequest(`/services/${validatePathSegment(args.redeploy)}/redeploy`, "POST", payload, keys);
    console.log(`${GREEN}Service redeployed: ${args.redeploy}${RESET}`);
    return;
  }

  if (args.execute) {
    const payload = { command: args.command_arg };
    let result = await apiRequest(`/services/${validatePathSegment(args.execute)}/execute`, "POST", payload, keys);
    // POST /services/:id/execute returns 202 {"job_id": ...}; poll until terminal
    if (result && typeof result === 'object' && result.stdout === undefined && result.job_id !== undefined) {
      result = await waitServiceExecuteJob(result.job_id, keys);
    }
    if (result.stdout) process.stdout.write(`${BLUE}${result.stdout}${RESET}`);
    if (result.stderr) process.stderr.write(`${RED}${result.stderr}${RESET}`);
    const rc = jobExitCode(result);
    const finalCode = rc === 0 ? 0 : (rc >= 1 && rc <= 255 ? rc : 1);
    if (finalCode !== 0) process.exit(finalCode);
    return;
  }

  if (args.dumpBootstrap) {
    console.error(`Fetching bootstrap script from ${args.dumpBootstrap}...`);
    const payload = { command: "cat /tmp/bootstrap.sh" };
    let result = await apiRequest(`/services/${validatePathSegment(args.dumpBootstrap)}/execute`, "POST", payload, keys);
    // Service execute may run asynchronously: a job_id without stdout means
    // we must poll GET /jobs/:job_id until our job reaches a terminal state.
    if (result && typeof result === 'object' && result.stdout === undefined && result.job_id !== undefined) {
      result = await waitServiceExecuteJob(result.job_id, keys);
    }

    if (result.stdout) {
      const bootstrap = result.stdout;
      if (args.dumpFile) {
        // Write to file
        try {
          writeFileAtomic0600(args.dumpFile, bootstrap, 0o700);
          console.log(`Bootstrap saved to ${args.dumpFile}`);
        } catch (e: any) {
          console.error(`${RED}Error: Could not write to ${args.dumpFile}: ${e.message}${RESET}`);
          process.exit(1);
        }
      } else {
        // Print to stdout
        process.stdout.write(bootstrap);
      }
    } else {
      console.error(`${RED}Error: Failed to fetch bootstrap (service not running or no bootstrap file)${RESET}`);
      process.exit(1);
    }
    return;
  }

  if (args.fork) {
    const forkOpts: ServiceForkOptions = {};
    if (args.name) forkOpts.name = args.name;
    if (args.ports !== null) forkOpts.ports = forkPorts(args.ports);
    if (args.vcpu !== null) forkOpts.vcpu = args.vcpu;
    if (args.network !== null) forkOpts.network = args.network;
    if (args.noStart) forkOpts.start = false;
    const result = await serviceFork(args.fork, forkOpts, keys.publicKey, keys.secretKey, null);
    printForkResult(result, args.fork, args.jsonOutput);
    return;
  }

  if (args.name) {
    const payload: any = { name: args.name };
    if (args.ports) payload.ports = parsePorts(args.ports);
    if (args.domains) payload.custom_domains = args.domains.split(',');
    if (args.type) payload.service_type = args.type;
    if (args.bootstrap) {
      payload.bootstrap = args.bootstrap;
    }
    if (args.bootstrapFile) {
      if (!fs.existsSync(args.bootstrapFile)) {
        console.error(`${RED}Error: Bootstrap file not found: ${args.bootstrapFile}${RESET}`);
        process.exit(1);
      }
      payload.bootstrap_content = fs.readFileSync(args.bootstrapFile, 'utf-8');
    }
    // Add input files
    if (args.files && args.files.length > 0) {
      payload.input_files = encodeInputFiles(args.files);
    }
    if (args.network) payload.network_mode = args.network;
    if (args.vcpu) payload.vcpu = args.vcpu;
    if (args.unfreezeOnDemand) payload.unfreeze_on_demand = true;
    if (args.os) payload.os = args.os;

    const result = await apiRequest("/services", "POST", payload, keys);
    const serviceId = result.service_id || result.id;
    console.log(`${GREEN}Service created: ${serviceId || 'N/A'}${RESET}`);
    console.log(`Name: ${result.name || 'N/A'}`);
    if (result.url) console.log(`URL: ${result.url}`);

    // Auto-set vault if -e or --env-file provided
    const envContent = buildEnvContent(args.env || [], args.envFile);
    if (envContent && serviceId) {
      await serviceEnvSet(serviceId, envContent, keys);
    }
    return;
  }

  console.error(`${RED}Error: Specify --name to create a service, or use --list, --info, etc.${RESET}`);
  process.exit(1);
}

/**
 * Strict browser-launch check: http(s) scheme, non-empty host, no userinfo,
 * and no whitespace or control characters anywhere in the URL.
 */
function isSafeBrowserUrl(url: string): boolean {
  if (/[\x00-\x20\x7f]/.test(url)) return false;
  let parsed: URL;
  try {
    parsed = new URL(url);
  } catch (_err) {
    return false;
  }
  if (parsed.protocol !== 'http:' && parsed.protocol !== 'https:') return false;
  if (!parsed.hostname || parsed.username || parsed.password) return false;
  return /^https?:\/\/[^/?#@]+/i.test(url);
}

function openBrowser(url: string): void {
  // argv arrays only, never a shell: our URL carries the public key and must
  // not be interpreted by sh / cmd.exe.
  if (!isSafeBrowserUrl(url)) {
    console.error(`${RED}Error: refusing to open unsafe URL (must be http(s)://host with no whitespace/control characters)${RESET}`);
    process.exit(1);
  }
  const platform = process.platform;
  let cmd: string;
  let argv: string[];

  if (platform === 'darwin') {
    cmd = 'open';
    argv = [url];
  } else if (platform === 'win32') {
    cmd = 'rundll32';
    argv = ['url.dll,FileProtocolHandler', url];
  } else {
    cmd = 'xdg-open';
    argv = [url];
  }

  const child = child_process.spawn(cmd, argv, { stdio: 'ignore', shell: false });
  child.on('error', (error: any) => {
    console.error(`${RED}Error opening browser: ${error.message}${RESET}`);
    console.log(`Please visit: ${url}`);
  });
  child.on('exit', (code: number | null) => {
    if (code !== null && code !== 0) {
      console.error(`${RED}Error opening browser: ${cmd} exited with ${code}${RESET}`);
      console.log(`Please visit: ${url}`);
    }
  });
}

function keyValidatePost(keys: ApiKeys): Promise<{ status: number; data: any; retryAfter?: string | string[] }> {
  return new Promise((resolve) => {
    const endpoint = '/keys/validate';
    const url = new URL(API_BASE + endpoint);
    const timestamp = Math.floor(Date.now() / 1000).toString();
    const signature = crypto.createHmac('sha256', keys.secretKey)
      .update(`${timestamp}:POST:${endpoint}:`).digest('hex');
    const req = transport(url).request({
      hostname: url.hostname,
      port: url.port || undefined,
      path: url.pathname,
      method: 'POST',
      headers: {
        'Authorization': `Bearer ${keys.publicKey}`,
        'X-Timestamp': timestamp,
        'X-Signature': signature,
        'Content-Type': 'application/json',
        'Content-Length': '0',
      },
      timeout: 30000,
    }, (res) => {
      const textChunks: Buffer[] = [];
      res.on('data', (chunk: Buffer | string) => { textChunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk)); });
      res.on('end', () => {
        const text = Buffer.concat(textChunks).toString('utf8');
        let data: any = {};
        try { data = JSON.parse(text) || {}; } catch (e) { data = {}; }
        resolve({ status: res.statusCode || 0, data, retryAfter: res.headers['retry-after'] });
      });
    });
    req.on('timeout', () => {
      req.destroy(new Error('Request timed out'));
    });
    req.on('error', (e) => {
      console.error(`${RED}Error: ${e.message}${RESET}`);
      process.exit(1);
    });
    req.end();
  });
}

// `un key` output per CLI_SPEC.md: the payload carries no public key, so we
// print the one we signed with; expiry comes from valid_through (ms).
async function validateKey(keys: ApiKeys, shouldBuyCredit: boolean): Promise<void> {
  const pk = keys.publicKey;
  if (shouldBuyCredit) {
    const buyCreditUrl = `${PORTAL_BASE}/buy-credit?key=${encodeURIComponent(pk)}`;
    console.log('Opening buy credit page in browser...');
    console.log(`If browser doesn't open, visit: ${buyCreditUrl}`);
    openBrowser(buyCreditUrl);
    return;
  }

  const { status, data, retryAfter } = await keyValidatePost(keys);
  let state: string;
  let reason: string;
  if (status === 200) {
    state = data.status || (data.valid ? 'active' : 'invalid');
    reason = `status ${state}`;
  } else if (status === 401) {
    reason = String(data.error || 'unauthorized');
    const map: Record<string, string> = { ':expired': 'expired', 'expired': 'expired', ':suspended': 'suspended', 'suspended': 'suspended' };
    state = map[reason] || 'invalid';
  } else {
    if (!printHttpError(status, JSON.stringify(data), retryAfter)) {
      console.error(`${RED}Error: HTTP ${status} ${data.error || data.message || ''}${RESET}`);
    }
    process.exit(4);
  }

  if (state !== 'active') {
    if (state === 'expired') {
      console.log(`${RED}Expired${RESET}`);
      console.log(`Public Key: ${pk}`);
      console.log(`${YELLOW}To buy credit: Visit ${PORTAL_BASE}/buy-credit?key=${pk}${RESET}`);
    } else if (state === 'suspended') {
      console.log(`${RED}Suspended${RESET}`);
      console.log(`Public Key: ${pk}`);
    } else {
      console.log(`${RED}Invalid${RESET}`);
      console.log(`Public Key: ${pk}`);
      console.log(`Reason: ${reason}`);
    }
    process.exit(3);
  }

  let expires = 'N/A';
  let remaining = 'N/A';
  if (typeof data.valid_through === 'number') {
    const secs = Math.floor(data.valid_through / 1000);
    expires = new Date(secs * 1000).toISOString().replace(/\.\d{3}Z$/, 'Z');
    const left = secs - Math.floor(Date.now() / 1000);
    remaining = left <= 0 ? 'expired'
      : `${Math.floor(left / 86400)}d ${Math.floor((left % 86400) / 3600)}h ${Math.floor((left % 3600) / 60)}m`;
  }
  console.log(`${GREEN}Valid${RESET}`);
  console.log(`Public Key: ${pk}`);
  // Billing (ticket #155): `billing`, else derived from deprecated `tier`.
  let billing = 'N/A';
  if (typeof data.billing === 'string' && data.billing) billing = data.billing;
  else if (typeof data.tier === 'number') billing = data.tier === -1 ? 'free' : data.tier === 0 ? 'demo' : 'credit';
  console.log(`Billing: ${billing}`);
  console.log(`Concurrency: ${data.concurrency !== undefined && data.concurrency !== null ? data.concurrency : 'N/A'}`);
  if (billing === 'credit' && data.credit_balance_usd !== undefined && data.credit_balance_usd !== null) {
    console.log(`Credit: $${data.credit_balance_usd}`);
  }
  console.log(`Status: ${data.status || 'N/A'}`);
  console.log(`Expires: ${expires}`);
  console.log(`Time Remaining: ${remaining}`);
}

async function cmdLanguages(args: Args): Promise<void> {
  const keys = getApiKeys(args.publicKey, args.apiKey, args.account);

  // Try cache first
  let langs = loadLanguagesCache();
  if (!langs) {
    const result = await apiRequest("/languages", "GET", null, keys);
    langs = result.languages || [];
    // Save to cache
    saveLanguagesCache(langs);
  }

  if (args.jsonOutput) {
    // JSON array output
    console.log(JSON.stringify(langs));
  } else {
    // One language per line (default)
    langs.forEach((lang: string) => {
      console.log(lang);
    });
  }
}

async function cmdImage(args: Args): Promise<void> {
  const keys = getApiKeys(args.publicKey, args.apiKey, args.account);

  if (args.list || args.imageFilter) {
    if (args.imageFilter && !['owned', 'shared', 'public'].includes(args.imageFilter)) {
      console.error(`${RED}Error: invalid image filter (expected owned, shared, or public)${RESET}`);
      process.exit(1);
    }
    const listPath = args.imageFilter ? `/images/${args.imageFilter}` : "/images";
    const result = await apiRequest(listPath, "GET", null, keys);
    const images = result.images || [];
    if (images.length === 0) {
      console.log("No images found");
    } else {
      console.log(`${'ID'.padEnd(40)} ${'Name'.padEnd(20)} ${'Visibility'.padEnd(12)} Created`);
      images.forEach((img: any) => {
        console.log(`${(img.id || 'N/A').padEnd(40)} ${(img.name || '-').padEnd(20)} ${(img.visibility || 'N/A').padEnd(12)} ${img.created_at || 'N/A'}`);
      });
    }
    return;
  }

  if (args.imageInfo) {
    const result = await apiRequest(`/images/${validatePathSegment(args.imageInfo)}`, "GET", null, keys);
    console.log(`${BLUE}Image Details${RESET}`);
    console.log("");
    console.log(`Image ID: ${result.id || 'N/A'}`);
    console.log(`Name: ${result.name || '-'}`);
    console.log(`Visibility: ${result.visibility || 'N/A'}`);
    console.log(`Created: ${result.created_at || 'N/A'}`);
    return;
  }

  if (args.imageDelete) {
    await apiRequestWithSudo(`/images/${validatePathSegment(args.imageDelete)}`, "DELETE", null, keys);
    console.log(`${GREEN}Image deleted successfully${RESET}`);
    return;
  }

  if (args.imageLock) {
    await apiRequest(`/images/${validatePathSegment(args.imageLock)}/lock`, "POST", {}, keys);
    console.log(`${GREEN}Image locked successfully${RESET}`);
    return;
  }

  if (args.imageUnlock) {
    await apiRequestWithSudo(`/images/${validatePathSegment(args.imageUnlock)}/unlock`, "POST", {}, keys);
    console.log(`${GREEN}Image unlocked successfully${RESET}`);
    return;
  }

  if (args.imagePublish) {
    if (!args.sourceType) {
      console.error(`${RED}Error: --source-type required for --publish (service or snapshot)${RESET}`);
      process.exit(1);
    }
    const payload: any = { source_type: args.sourceType, source_id: args.imagePublish };
    if (args.name) payload.name = args.name;
    if (args.imageDescription) payload.description = args.imageDescription;
    const result = await apiRequest("/images", "POST", payload, keys);
    console.log(`${GREEN}Image published successfully${RESET}`);
    console.log(`Image ID: ${result.job_id || result.id || result.image_id || 'N/A'}`);
    return;
  }

  if (args.imageVisibility) {
    if (!args.visibilityMode) {
      console.error(`${RED}Error: visibility mode required (private, unlisted, or public)${RESET}`);
      process.exit(1);
    }
    const payload = { visibility: args.visibilityMode };
    await apiRequest(`/images/${validatePathSegment(args.imageVisibility)}/visibility`, "POST", payload, keys);
    console.log(`${GREEN}Image visibility set to ${args.visibilityMode}${RESET}`);
    return;
  }

  if (args.imageGrant || args.imageRevoke) {
    const action = args.imageGrant ? 'grant' : 'revoke';
    const imageId = (args.imageGrant || args.imageRevoke) as string;
    if (!args.imageAccessKey) {
      console.error(`${RED}Error: --${action} requires ID and KEY${RESET}`);
      process.exit(1);
    }
    const payload = { api_key: args.imageAccessKey };
    await apiRequest(`/images/${validatePathSegment(imageId)}/${action}`, "POST", payload, keys);
    console.log(`${GREEN}Access ${action === 'grant' ? 'granted' : 'revoked'} for image ${imageId}${RESET}`);
    return;
  }

  if (args.imageTrusted) {
    const result = await apiRequest(`/images/${validatePathSegment(args.imageTrusted)}/trusted`, "GET", null, keys);
    const trusted: any[] = result.trusted_keys || result.trusted || [];
    if (trusted.length === 0) {
      console.log("No trusted keys");
    } else {
      trusted.forEach((k: any) => console.log(typeof k === 'string' ? k : (k.api_key || JSON.stringify(k))));
    }
    return;
  }

  if (args.imageTransfer) {
    if (!args.imageAccessKey) {
      console.error(`${RED}Error: --transfer requires ID and KEY${RESET}`);
      process.exit(1);
    }
    const payload = { to_api_key: args.imageAccessKey };
    await apiRequestWithSudo(`/images/${validatePathSegment(args.imageTransfer)}/transfer`, "POST", payload, keys);
    console.log(`${GREEN}Image ${args.imageTransfer} transferred${RESET}`);
    return;
  }

  if (args.imageSpawn) {
    const payload: any = {};
    if (args.name) payload.name = args.name;
    if (args.ports) payload.ports = parsePorts(args.ports);
    const result = await apiRequest(`/images/${validatePathSegment(args.imageSpawn)}/spawn`, "POST", payload, keys);
    console.log(`${GREEN}Service spawned from image${RESET}`);
    console.log(`Service ID: ${result.service_id || result.id || 'N/A'}`);
    return;
  }

  if (args.imageClone) {
    const payload: any = {};
    if (args.name) payload.name = args.name;
    const result = await apiRequest(`/images/${validatePathSegment(args.imageClone)}/clone`, "POST", payload, keys);
    console.log(`${GREEN}Image cloned successfully${RESET}`);
    console.log(`Image ID: ${result.id || 'N/A'}`);
    return;
  }

  console.error(`${RED}Error: Specify --list, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --owned, --shared, --public, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY${RESET}`);
  process.exit(1);
}

/**
 * un snapshot --list | --info ID | --restore ID | --delete ID | --lock ID |
 * --unlock ID | --clone ID [--type T] [--name N] [--shell S] [--ports P]
 * Mirrors clients/javascript/sync/src/un.js handleSnapshot (plus --restore).
 */
async function cmdSnapshot(args: Args): Promise<void> {
  const keys = getApiKeys(args.publicKey, args.apiKey, args.account);
  const seg = (id: string): string => validatePathSegment(id);

  if (args.list) {
    const result = await apiRequest("/snapshots", "GET", null, keys);
    const snapshots = result.snapshots || [];
    if (snapshots.length === 0) {
      console.log("No snapshots found");
    } else {
      console.log(`${'ID'.padEnd(40)} ${'Name'.padEnd(20)} ${'Type'.padEnd(10)} Created`);
      snapshots.forEach((snap: any) => {
        const id = snap.snapshot_id || snap.id || 'N/A';
        console.log(`${String(id).padEnd(40)} ${(snap.name || '-').padEnd(20)} ${(snap.type || 'N/A').padEnd(10)} ${snap.created_at || 'N/A'}`);
      });
    }
    return;
  }

  if (args.info) {
    const result = await apiRequest(`/snapshots/${seg(args.info)}`, "GET", null, keys);
    console.log(JSON.stringify(result, null, 2));
    return;
  }

  if (args.restore) {
    const result = await apiRequest(`/snapshots/${seg(args.restore)}/restore`, "POST", {}, keys);
    console.log(`${GREEN}Snapshot ${args.restore} restored${RESET}`);
    console.log(JSON.stringify(result, null, 2));
    return;
  }

  if (args.deleteSnapshot) {
    await apiRequestWithSudo(`/snapshots/${seg(args.deleteSnapshot)}`, "DELETE", null, keys);
    console.log(`${GREEN}Snapshot ${args.deleteSnapshot} deleted${RESET}`);
    return;
  }

  if (args.snapshotLock) {
    await apiRequest(`/snapshots/${seg(args.snapshotLock)}/lock`, "POST", {}, keys);
    console.log(`${GREEN}Snapshot ${args.snapshotLock} locked${RESET}`);
    return;
  }

  if (args.snapshotUnlock) {
    await apiRequestWithSudo(`/snapshots/${seg(args.snapshotUnlock)}/unlock`, "POST", {}, keys);
    console.log(`${GREEN}Snapshot ${args.snapshotUnlock} unlocked${RESET}`);
    return;
  }

  if (args.clone) {
    const payload: any = {};
    if (args.name) payload.name = args.name;
    if (args.type) payload.type = args.type;
    if (args.shell) payload.shell = args.shell;
    if (args.ports) payload.ports = parsePorts(args.ports);
    const result = await apiRequest(`/snapshots/${seg(args.clone)}/clone`, "POST", payload, keys);
    console.log(`${GREEN}Snapshot cloned${RESET}`);
    console.log(JSON.stringify(result, null, 2));
    return;
  }

  console.error(`${RED}Error: Specify --list, --info ID, --restore ID, --delete ID, --lock ID, --unlock ID, or --clone ID${RESET}`);
  process.exit(2);
}

async function cmdKey(args: Args): Promise<void> {
  const keys = getApiKeys(args.publicKey, args.apiKey, args.account);
  if (args.rotate) {
    await keyRotate(args, keys);
    return;
  }
  await validateKey(keys, args.buyCredit);
}

/**
 * The accounts.csv the CLI's credentials came from, or null (flags / env vars).
 * Mirrors getApiKeys' tiers.
 */
function credentialsCsvPath(args: Args): string | null {
  if (args.publicKey && args.apiKey) return null;
  if (args.account === null && process.env.UNSANDBOX_PUBLIC_KEY && process.env.UNSANDBOX_SECRET_KEY) return null;
  const envAcc = process.env.UNSANDBOX_ACCOUNT;
  const index = args.account !== null ? args.account
    : ((envAcc && /^\d+$/.test(envAcc)) ? parseInt(envAcc, 10) : 0);
  const homeDir = getHomeDir();
  const candidates = homeDir ? [path.join(homeDir, '.unsandbox', 'accounts.csv'), './accounts.csv'] : ['./accounts.csv'];
  for (const p of candidates) {
    if (loadAccountsCSV(p, index)) return p;
  }
  return null;
}

/**
 * Replace the secret on the line whose first field is publicKey. Every other
 * line, field, comment and the order stay as they are. Temp file (0600) + rename.
 */
function rewriteAccountsCsv(csvPath: string, publicKey: string, newSecret: string): boolean {
  const lines = readFileNofollow(csvPath).split('\n');
  let changed = false;
  for (let i = 0; i < lines.length; i++) {
    const t = lines[i].trim();
    if (!t || t.startsWith('#')) continue;
    const fields = lines[i].split(',');
    if (fields.length >= 2 && fields[0].trim() === publicKey) {
      fields[1] = newSecret;
      lines[i] = fields.join(',');
      changed = true;
      break;
    }
  }
  if (!changed) return false;
  writeFileAtomic0600(csvPath, lines.join('\n'));
  return true;
}

/**
 * Strict basename check for server-supplied artifact filenames (matches C's
 * is_safe_artifact_filename): rejects non-strings/empty, '.', '..', a leading
 * '-', path separators ('/', '\\'), control characters (< 0x20, 0x7F) and
 * names longer than 255 bytes. path.join would otherwise resolve '..'.
 */
function isSafeArtifactFilename(name: unknown): name is string {
  if (typeof name !== 'string' || name.length === 0) return false;
  if (name === '.' || name === '..') return false;
  if (name.startsWith('-')) return false;
  const bytes = Buffer.from(name, 'utf8');
  if (bytes.length > 255) return false;
  for (let i = 0; i < bytes.length; i++) {
    const b = bytes[i];
    if (b === 0x2f || b === 0x5c || b < 0x20 || b === 0x7f) return false;
  }
  return true;
}

/**
 * Write content to targetPath atomically with mode 0600: refuse a symlink at
 * the target, write a fresh temp file (O_EXCL, random suffix) in the same
 * directory, then rename() it into place. The temp file is removed on error.
 */
function writeFileAtomic0600(targetPath: string, content: string | Buffer, mode: number = 0o600): void {
  let st: fs.Stats | null = null;
  try {
    st = fs.lstatSync(targetPath);
  } catch (e: any) {
    if (!e || e.code !== 'ENOENT') throw e;
  }
  if (st && st.isSymbolicLink()) {
    throw new Error(`Refusing to write through symlink: ${targetPath}`);
  }
  const tmp = path.join(path.dirname(targetPath),
    `.${path.basename(targetPath)}.${crypto.randomBytes(8).toString('hex')}.tmp`);
  try {
    fs.writeFileSync(tmp, content, { mode, flag: 'wx' });
    fs.chmodSync(tmp, mode);
    fs.renameSync(tmp, targetPath);
  } catch (e) {
    try { fs.unlinkSync(tmp); } catch (_) { /* never created or already moved */ }
    throw e;
  }
}

/** POST /keys/self/rotate-secret with body {}, optionally with sudo headers. */
function rotatePost(keys: ApiKeys, otp: string | null, challenge: string | null): Promise<{ status: number; data: any; retryAfter?: string | string[] }> {
  return new Promise((resolve) => {
    const endpoint = '/keys/self/rotate-secret';
    const body = '{}';
    const url = new URL(API_BASE + endpoint);
    const timestamp = Math.floor(Date.now() / 1000).toString();
    const signature = crypto.createHmac('sha256', keys.secretKey)
      .update(`${timestamp}:POST:${endpoint}:${body}`).digest('hex');
    const headers: Record<string, string> = {
      'Authorization': `Bearer ${keys.publicKey}`,
      'X-Timestamp': timestamp,
      'X-Signature': signature,
      'Content-Type': 'application/json',
      'Content-Length': String(Buffer.byteLength(body)),
    };
    if (otp) {
      headers['X-Sudo-OTP'] = otp;
      headers['X-Sudo-Challenge'] = challenge || '';
    }
    const req = transport(url).request({
      hostname: url.hostname,
      port: url.port || undefined,
      path: url.pathname,
      method: 'POST',
      headers,
      timeout: 120000,
    }, (res) => {
      const textChunks: Buffer[] = [];
      res.on('data', (chunk: Buffer | string) => { textChunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk)); });
      res.on('end', () => {
        const text = Buffer.concat(textChunks).toString('utf8');
        let data: any = {};
        try { data = JSON.parse(text) || {}; } catch (e) { data = {}; }
        resolve({ status: res.statusCode || 0, data, retryAfter: res.headers['retry-after'] });
      });
    });
    req.on('timeout', () => {
      req.destroy(new Error('Request timed out'));
    });
    req.on('error', (e) => {
      console.error(`${RED}Error: ${e.message}${RESET}`);
      process.exit(1);
    });
    req.write(body);
    req.end();
  });
}

/** un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md). */
async function keyRotate(args: Args, keys: ApiKeys): Promise<void> {
  const homeDir = getHomeDir();
  if (!homeDir) {
    console.error('Error: HOME is not set; cannot store our rotation challenge in ~/.unsandbox');
    process.exit(2);
  }
  const unsandboxDir = path.join(homeDir, '.unsandbox');
  const challengeFile = path.join(unsandboxDir,
    'rotate-' + crypto.createHash('sha256').update(keys.publicKey).digest('hex').slice(0, 16) + '.challenge');

  const fail = (resp: { status: number; data: any; retryAfter?: string | string[] }): never => {
    if (resp.status === 403 && resp.data.error === 'email_required') {
      console.error('Error: this key has no email; add one or use POST /keys/recover');
      process.exit(3);
    }
    if (resp.status === 401) {
      console.error('Error: authentication failed');
      process.exit(3);
    }
    if (printHttpError(resp.status, JSON.stringify(resp.data), resp.retryAfter)) process.exit(4);
    console.error(`Error: ${resp.data.message || resp.data.error || 'HTTP ' + resp.status}`);
    process.exit(4);
  };

  let resp: { status: number; data: any; retryAfter?: string | string[] };
  if (args.otp) {
    let challenge: string;
    try {
      // Refuse to follow a symlink planted at the challenge path (lstat +
      // O_NOFOLLOW open + dev/ino recheck, no lstat/read race)
      challenge = readFileNofollow(challengeFile).trim();
    } catch (e) {
      console.error('Error: no rotation in progress; run: un key --rotate');
      process.exit(2);
    }
    resp = await rotatePost(keys, args.otp.trim(), challenge);
    // Keep the challenge on 400/401/403/429/5xx so the user can retry; only
    // drop it on success or when the server says it is gone (404/410).
    if ((resp.status >= 200 && resp.status < 300) || resp.status === 404 || resp.status === 410) {
      try { fs.unlinkSync(challengeFile); } catch (e) { /* already gone */ }
    }
  } else {
    resp = await rotatePost(keys, null, null);
    if (resp.status === 428) {
      const challenge: string = resp.data.challenge_id || '';
      if (process.stdin.isTTY) {
        console.error('One-time code emailed to the key owner.');
        const rl = readline.createInterface({ input: process.stdin, output: process.stderr });
        const otp: string = await new Promise((resolve) => {
          rl.question('Code: ', (answer: string) => { rl.close(); resolve(answer.trim()); });
        });
        if (!otp) {
          console.error('Error: cancelled');
          process.exit(1);
        }
        resp = await rotatePost(keys, otp, challenge);
      } else {
        fs.mkdirSync(unsandboxDir, { recursive: true, mode: 0o700 });
        try {
          writeFileAtomic0600(challengeFile, challenge);
        } catch (e: any) {
          console.error(`Error: cannot save challenge to ${challengeFile}: ${e && e.message ? e.message : e}`);
          process.exit(1);
        }
        console.log('One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE');
        return;
      }
    }
  }

  if (resp.status !== 200) fail(resp);
  const newSecret = resp.data.secret;
  if (!newSecret) {
    console.error('Error: API returned no secret');
    process.exit(4);
  }

  const csvPath = credentialsCsvPath(args);
  let rewritten = false;
  try {
    rewritten = csvPath !== null && rewriteAccountsCsv(csvPath, keys.publicKey, newSecret);
  } catch (e: any) {
    console.error(`Warning: could not update ${csvPath}: ${e && e.message ? e.message : e}`);
  }
  if (rewritten) {
    console.log(`Secret rotated. Updated ${csvPath} (public key ${keys.publicKey}).`);
  } else {
    console.log(`New secret (shown once, store it now): ${newSecret}`);
    console.log('Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.');
  }
}

// =============================================================================
// PaaS logs (portal, partner keys): GET {PORTAL_BASE}/logs/{source}[/stream]
// HMAC signs our path only ("ts:GET:path:"), never our query string.
// =============================================================================

const CREDIT_REQUIRED_ERRORS = ['credit_required', 'out_of_credit', 'payment_required', 'insufficient_credit'];

const PAAS_LOGS_HELP = `Usage: un.ts paas logs [options]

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

Requires a partner API key with log access enabled.`;

/** Validate a log source and return our request path; throws on anything else. */
function logsPath(source: string | null | undefined, stream: boolean): string {
  const raw = (source === null || source === undefined || source === '') ? 'all' : source;
  let normalized: string;
  if (raw === 'all' || raw === 'api' || raw === 'portal') {
    normalized = raw;
  } else if (raw.startsWith('pool/')) {
    const node = raw.slice(5);
    if (!/^[A-Za-z0-9._-]+$/.test(node) || node === '.' || node === '..') {
      throw new Error(`Invalid log source: ${raw}`);
    }
    normalized = `pool/${node}`;
  } else {
    throw new Error(`Invalid log source: ${raw}`);
  }
  return `/logs/${normalized}` + (stream ? '/stream' : '');
}

/** RFC 3986 percent-encoding (unreserved A-Z a-z 0-9 - _ . ~ kept). */
function rfc3986(v: string): string {
  return encodeURIComponent(v).replace(/[!'()*]/g, (c) => '%' + c.charCodeAt(0).toString(16).toUpperCase());
}

function logsQuery(params: Array<[string, string | number | null | undefined]>): string {
  const parts = params
    .filter(([, v]) => v !== null && v !== undefined && v !== '')
    .map(([k, v]) => `${k}=${rfc3986(String(v))}`);
  return parts.length ? '?' + parts.join('&') : '';
}

function clampLines(v: any): number {
  const n = parseInt(String(v), 10);
  if (!Number.isFinite(n)) return 1;
  return Math.max(1, Math.min(10000, n));
}

/**
 * Open a signed GET to our portal. Connect timeout 30s; socket idle timeout
 * 120s (for SSE this is our low-speed detection, never an overall max-time).
 * Redirects are never followed (node's http(s) never does).
 */
function portalLogsOpen(logPath: string, query: string, keys: ApiKeys, stream: boolean,
                        lastEventId: string | null): Promise<{ req: http.ClientRequest; res: http.IncomingMessage }> {
  return new Promise((resolve, reject) => {
    let url: URL;
    try {
      url = new URL(PORTAL_BASE + logPath + query);
    } catch (e: any) {
      reject(new Error(`Invalid UNSANDBOX_PORTAL_URL: ${PORTAL_BASE}`));
      return;
    }
    if (url.protocol !== 'https:' && url.protocol !== 'http:') {
      reject(new Error(`Invalid UNSANDBOX_PORTAL_URL: ${PORTAL_BASE}`));
      return;
    }
    const timestamp = Math.floor(Date.now() / 1000).toString();
    const signature = hmacSign(keys.secretKey, `${timestamp}:GET:${logPath}:`);
    const headers: Record<string, string> = {
      'Authorization': `Bearer ${keys.publicKey}`,
      'X-Timestamp': timestamp,
      'X-Signature': signature,
    };
    if (stream) {
      headers['Accept'] = 'text/event-stream';
      if (lastEventId) headers['Last-Event-ID'] = lastEventId;
    }
    const req = transport(url).request({
      hostname: url.hostname,
      port: url.port || undefined,
      path: url.pathname + url.search,
      method: 'GET',
      headers,
      timeout: 120000,
    }, (res) => {
      clearTimeout(connectTimer);
      resolve({ req, res });
    });
    const connectTimer = setTimeout(() => req.destroy(new Error('Connection timed out')), 30000);
    req.on('socket', (sock: any) => {
      if (!sock.connecting) {
        clearTimeout(connectTimer);
        return;
      }
      sock.once(url.protocol === 'https:' ? 'secureConnect' : 'connect', () => clearTimeout(connectTimer));
    });
    req.on('timeout', () => req.destroy(new Error('Read timed out')));
    req.on('error', (e) => {
      clearTimeout(connectTimer);
      reject(e);
    });
    req.end();
  });
}

/** Batch GET: whole body with a 120s total deadline. */
async function portalLogsGet(logPath: string, query: string, keys: ApiKeys): Promise<{ status: number; body: string; retryAfter?: string | string[] }> {
  const { req, res } = await portalLogsOpen(logPath, query, keys, false, null);
  return new Promise((resolve, reject) => {
    const total = setTimeout(() => req.destroy(new Error('Request timed out')), 120000);
    let body = '';
    res.setEncoding('utf8');
    res.on('data', (chunk: string) => { body += chunk; });
    res.on('end', () => {
      clearTimeout(total);
      resolve({ status: res.statusCode || 0, body, retryAfter: res.headers['retry-after'] });
    });
    res.on('error', (e) => { clearTimeout(total); reject(e); });
    req.on('error', (e) => { clearTimeout(total); reject(e); });
  });
}

function isCredit403(body: string): boolean {
  try {
    const d = JSON.parse(body);
    if (!d || typeof d !== 'object' || Array.isArray(d)) return false;
    if (typeof d.error === 'string' && CREDIT_REQUIRED_ERRORS.includes(d.error)) return true;
    if (typeof d.buy_credit_url === 'string' && d.buy_credit_url) return true;
    if (d.fund && typeof d.fund === 'object' && typeof d.fund.card_url === 'string' && d.fund.card_url) return true;
    return typeof d.topup_url === 'string' && d.topup_url !== '';
  } catch (e) {
    return false;
  }
}

function errorField(body: string): string {
  try {
    const d = JSON.parse(body);
    if (d && typeof d === 'object') {
      const v = d.message || d.error;
      if (typeof v === 'string' && v) return v;
    }
  } catch (e) { /* non-JSON body */ }
  return body.trim().slice(0, 500);
}

/** Print our error for a non-200 logs response (to stderr). */
function printLogsHttpError(status: number, body: string, retryAfter?: string | string[]): void {
  if (status === 401) {
    console.error(`${RED}Error: HTTP 401 (auth failed)${RESET}`);
  } else if (status === 402 || (status === 403 && isCredit403(body))) {
    printHttpError(status, body, retryAfter);
    console.error(`To buy credit: Visit ${PORTAL_BASE}/buy-credit`);
  } else if (status === 403) {
    console.error(`${RED}Error: HTTP 403: forbidden (log access not enabled for this key)${RESET}`);
  } else if (status === 429) {
    const hdr = Array.isArray(retryAfter) ? retryAfter[0] : retryAfter;
    console.error(`${RED}Error: HTTP 429: rate limited, retry later${RESET}`);
    if (hdr && /^\d+$/.test(hdr.trim())) console.error(`  Retry after ${hdr.trim()} seconds.`);
  } else {
    console.error(`${RED}Error: HTTP ${status} — ${errorField(body) || 'request failed'}${RESET}`);
  }
}

/** null when there is no home directory: our cursor is then skipped. */
function defaultLogCursorPath(): string | null {
  const homeDir = getHomeDir();
  return homeDir ? path.join(homeDir, '.unsandbox', 'paas_log_cursor') : null;
}

/** "<now - cursor>s" (at least 5s) from our cursor file, or null. */
function readLogCursor(cursorPath: string | null): string | null {
  if (!cursorPath) return null;
  try {
    const ts = parseInt(readFileNofollow(cursorPath).trim(), 10);
    if (!Number.isFinite(ts) || ts <= 0) return null;
    return `${Math.max(5, Math.floor(Date.now() / 1000) - ts)}s`;
  } catch (e) {
    return null;
  }
}

/** Best effort: atomic 0600 write (symlink refused), ~/.unsandbox at 0700. */
function writeLogCursor(cursorPath: string | null): void {
  if (!cursorPath) return;
  try {
    const dir = path.dirname(cursorPath);
    if (cursorPath === defaultLogCursorPath()) {
      fs.mkdirSync(dir, { recursive: true, mode: 0o700 });
      try { fs.chmodSync(dir, 0o700); } catch (e) { /* not ours to chmod */ }
    }
    writeFileAtomic0600(cursorPath, `${Math.floor(Date.now() / 1000)}\n`);
  } catch (e) {
    // cursor write failure is silent
  }
}

function printLogEntry(entry: any): void {
  if (entry !== null && typeof entry === 'object' && !Array.isArray(entry)) {
    const line = entry.line === undefined || entry.line === null ? '' : String(entry.line);
    if (entry.source !== undefined && entry.source !== null) {
      console.log(`${String(entry.source).padEnd(12)} ${line}`);
    } else {
      console.log(line);
    }
  } else {
    console.log(typeof entry === 'string' ? entry : JSON.stringify(entry));
  }
}

/**
 * Fetch batch logs from our portal (partner log access).
 * source: "all" | "api" | "portal" | "pool/NODE"; lines clamped to 1..10000.
 * Resolves with our parsed JSON body; rejects with an Error on non-200.
 */
export async function logsFetch(source: string = 'all', lines: number = 100, since: string = '5m',
                                grep: string | null = null, level: string | null = null,
                                publicKey: string | null = null, secretKey: string | null = null): Promise<any> {
  const keys: ApiKeys = (publicKey && secretKey)
    ? { publicKey, secretKey }
    : getApiKeys(publicKey, secretKey, null);
  const logPath = logsPath(source, false);
  const resp = await portalLogsGet(logPath,
    logsQuery([['lines', clampLines(lines)], ['since', since], ['grep', grep], ['level', level]]), keys);
  if (resp.status !== 200) {
    _lastError = `HTTP ${resp.status}: ${errorField(resp.body)}`;
    throw new Error(_lastError);
  }
  return JSON.parse(resp.body);
}

const sleepMs = (ms: number): Promise<void> => new Promise((r) => setTimeout(r, ms));

async function paasLogsFollow(source: string, grep: string | null, level: string | null,
                              keys: ApiKeys, cursorPath: string | null): Promise<number> {
  console.error(`Streaming ${source} logs... (Ctrl+C to stop)`);
  const logPath = logsPath(source, true);
  let delay = 2;
  let lastRecv = 0;
  let lastId: string | null = null;
  let reconnect = false;
  let current: http.ClientRequest | null = null;
  process.once('SIGINT', () => {
    if (current) current.destroy();
    if (lastRecv > 0) writeLogCursor(cursorPath);
    process.exit(0);
  });
  for (;;) {
    let since: string | null = null;
    if (reconnect && lastRecv > 0) {
      since = `${Math.max(10, Math.floor((Date.now() - lastRecv) / 1000) + 5)}s`;
    }
    const connected = Date.now();
    try {
      // fresh signature each connection (timestamps expire)
      const { req, res } = await portalLogsOpen(logPath,
        logsQuery([['grep', grep], ['level', level], ['since', since], ['since_id', since ? lastId : null]]),
        keys, true, lastId);
      current = req;
      const status = res.statusCode || 0;
      if (status !== 200) {
        let body = '';
        res.setEncoding('utf8');
        await new Promise<void>((r) => {
          res.on('data', (c: string) => { if (body.length < 65536) body += c; });
          res.on('end', () => r());
          res.on('error', () => r());
          req.on('error', () => r());
        });
        if (status === 401 || status === 403) {
          if (status === 403 && isCredit403(body)) printLogsHttpError(status, body, res.headers['retry-after']);
          else console.error(`${RED}Error: HTTP ${status} (auth failed)${RESET}`);
          return 1;
        }
        if (status < 500 && status !== 429) {
          printLogsHttpError(status, body, res.headers['retry-after']);
          return 1;
        }
      } else {
        await new Promise<void>((r) => {
          const rl = readline.createInterface({ input: res, crlfDelay: Infinity });
          rl.on('line', (raw: string) => {
            if (raw.startsWith('id:')) {
              const id = raw.slice(3).trim();
              if (id) lastId = id;
              return;
            }
            if (!raw.startsWith('data: ')) return;
            const data = raw.slice(6);
            if (data === ':keepalive') return;
            lastRecv = Date.now();
            let entry: any;
            try {
              entry = JSON.parse(data);
            } catch (e) {
              console.log(data);
              return;
            }
            if (entry !== null && typeof entry === 'object' && !Array.isArray(entry)) {
              if ('line' in entry) printLogEntry(entry);
            } else {
              console.log(data);
            }
          });
          rl.on('close', () => r());
          res.on('error', () => { rl.close(); r(); });
          req.on('error', () => { rl.close(); r(); });
        });
        if (lastRecv > 0) writeLogCursor(cursorPath);
      }
    } catch (e) {
      // dropped / timed out / refused: reconnect
    }
    current = null;
    if (Date.now() - connected > 30000) delay = 2;
    await sleepMs(delay * 1000);
    delay = Math.min(30, delay * 2);
    reconnect = true;
  }
}

/** `un paas logs ...` - flags, output and exit codes match our other SDKs. */
async function cmdPaas(argv: string[], pre: { pk: string | null; sk: string | null; account: number | null }): Promise<number> {
  if (argv.length === 0) {
    console.error('Usage: un.ts paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs');
    return 1;
  }
  if (argv[0] !== 'logs') {
    console.error(`Error: Unknown paas command '${argv[0]}'`);
    return 1;
  }
  let source = 'all';
  let lines = 100;
  let since: string | null = null;
  let grep: string | null = null;
  let level: string | null = null;
  let follow = false;
  let asJson = false;
  let cursorPath: string | null = null;
  let pk = pre.pk;
  let sk = pre.sk;
  let account = pre.account;
  const a = argv.slice(1);
  for (let i = 0; i < a.length; i++) {
    const arg = a[i];
    const has = i + 1 < a.length;
    if (arg === '-p' && has) pk = a[++i];
    else if (arg === '-k' && has) sk = a[++i];
    else if (arg === '--account') {
      if (!has) { console.error('Error: --account requires a non-negative integer'); process.exit(1); }
      const raw = a[++i];
      if (!/^\d+$/.test(raw)) { console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`); process.exit(1); }
      account = parseInt(raw, 10);
    }
    else if (arg.startsWith('--account=')) {
      const raw = arg.slice('--account='.length);
      if (!/^\d+$/.test(raw)) { console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`); process.exit(1); }
      account = parseInt(raw, 10);
    }
    else if (arg === '--source' && has) source = a[++i];
    else if (arg === '--all') source = 'all';
    else if (arg === '--api') source = 'api';
    else if (arg === '--portal') source = 'portal';
    else if (arg === '--pool' && has) source = `pool/${a[++i]}`;
    else if ((arg === '--lines' || arg === '-n') && has) lines = clampLines(a[++i]);
    else if (arg === '--since' && has) since = a[++i];
    else if (arg === '--grep' && has) grep = a[++i];
    else if ((arg === '--level' || arg === '-l') && has) level = a[++i];
    else if (arg === '--cursor-file' && has) cursorPath = a[++i];
    else if (arg.startsWith('--cursor-file=')) cursorPath = arg.slice('--cursor-file='.length); // empty -> default
    else if (arg === '--follow' || arg === '-f') follow = true;
    else if (arg === '--json') asJson = true;
    else if (arg === '-h' || arg === '--help') {
      console.error(PAAS_LOGS_HELP);
      return 0;
    } else if (!arg.startsWith('-')) source = arg;
  }
  let logPath: string;
  try {
    logPath = logsPath(source, follow);
  } catch (e: any) {
    console.error(`${RED}Error: ${e.message}${RESET}`);
    return 1;
  }
  const keys = getApiKeys(pk, sk, account);
  const cursor = cursorPath || defaultLogCursorPath();
  if (follow) return paasLogsFollow(source, grep, level, keys, cursor);
  if (since === null) since = readLogCursor(cursor) || '5m';
  let resp: { status: number; body: string; retryAfter?: string | string[] };
  try {
    resp = await portalLogsGet(logPath,
      logsQuery([['lines', lines], ['since', since], ['grep', grep], ['level', level]]), keys);
  } catch (e: any) {
    console.error(`${RED}Error: Network error fetching logs: ${e && e.message ? e.message : e}${RESET}`);
    return 1;
  }
  if (resp.status !== 200) {
    printLogsHttpError(resp.status, resp.body, resp.retryAfter);
    return 1;
  }
  writeLogCursor(cursor);
  if (asJson) {
    console.log(resp.body);
    return 0;
  }
  let entries: any;
  try {
    entries = JSON.parse(resp.body).lines;
  } catch (e) {
    entries = undefined;
  }
  if (!Array.isArray(entries)) {
    console.error(`${RED}Error: Invalid response format${RESET}`);
    return 1;
  }
  for (const e of entries) printLogEntry(e);
  return 0;
}

/**
 * Return the value following a CLI flag, or exit(2) with a clear error when
 * the flag is the last argument (instead of silently consuming undefined).
 */
function requireArg(args: string[], i: number, flag: string): string {
  if (i + 1 >= args.length) {
    console.error(`Error: ${flag} requires a value`);
    process.exit(2);
  }
  return args[i + 1];
}

/**
 * Like requireArg(), but the value must be a base-10 integer.
 */
function requireIntArg(args: string[], i: number, flag: string): number {
  const raw = requireArg(args, i, flag);
  if (!/^-?\d+$/.test(String(raw).trim())) {
    console.error(`Error: ${flag} requires an integer value (got '${raw}')`);
    process.exit(2);
  }
  return parseInt(raw, 10);
}

function parseArgs(argv: string[]): Args {
  const args: Args = {
    command: null,
    sourceFile: null,
    env: [],
    files: [],
    artifacts: false,
    outputDir: null,
    network: null,
    vcpu: null,
    apiKey: null,
    publicKey: null,
    account: null,
    shell: null,
    list: false,
    attach: null,
    kill: null,
    boost: null,
    unboost: null,
    audit: false,
    tmux: false,
    screen: false,
    name: null,
    ports: null,
    domains: null,
    addDomain: null,
    removeDomain: null,
    setDomains: null,
    type: null,
    bootstrap: null,
    bootstrapFile: null,
    info: null,
    logs: null,
    tail: null,
    sleep: null,
    wake: null,
    destroy: null,
    serviceLock: null,
    serviceUnlock: null,
    resize: null,
    execute: null,
    command_arg: null,
    dumpBootstrap: null,
    dumpFile: null,
    buyCredit: false,
    envFile: null,
    envAction: null,
    envTarget: null,
    jsonOutput: false,
    imageInfo: null,
    imageDelete: null,
    imageLock: null,
    imageUnlock: null,
    imagePublish: null,
    sourceType: null,
    imageDescription: null,
    imageVisibility: null,
    visibilityMode: null,
    imageSpawn: null,
    imageClone: null,
    imageFilter: null,
    imageGrant: null,
    imageRevoke: null,
    imageAccessKey: null,
    imageTrusted: null,
    imageTransfer: null,
    unfreezeOnDemand: null,
    setUnfreezeOnDemand: null,
    setUnfreezeOnDemandValue: null,
    showFreezePage: null,
    setShowFreezePage: null,
    redeploy: null,
    rotate: false,
    otp: null,
    os: null,
    snapshot: null,
    restore: null,
    snapshotName: null,
    hot: false,
    deleteSnapshot: null,
    snapshotLock: null,
    snapshotUnlock: null,
    clone: null,
    fork: null,
    noStart: false,
    cron: null,
    cronSet: null,
    cronSchedule: null,
    cronCommand: null,
    cronSync: null,
    cronClear: null,
    maxUnattended: null,
  };

  let i = 2;
  while (i < argv.length) {
    const arg = argv[i];

    if (args.command === null && (arg === 'session' || arg === 'service' || arg === 'snapshot' || arg === 'key' || arg === 'languages' || arg === 'image')) {
      args.command = arg;
      i++;
    } else if (arg === '--json') {
      args.jsonOutput = true;
      i++;
    } else if (arg === '--os' || arg.startsWith('--os=')) {
      const value = arg === '--os' ? requireArg(argv, i++, arg) : arg.slice(5);
      if (value === undefined) {
        console.error(`${RED}Error: --os requires a value: linux or freebsd${RESET}`);
        process.exit(2);
      }
      const os = value.toLowerCase();
      if (os !== 'linux' && os !== 'freebsd') {
        console.error(`${RED}Error: invalid --os '${value}' (expected linux or freebsd)${RESET}`);
        process.exit(2);
      }
      args.os = os;
      i++;
    } else if (arg === '-e' || arg === '--env') {
      args.env.push(requireArg(argv, i++, arg));
      i++;
    } else if (arg === '-f' || arg === '--file') {
      args.files.push({ filepath: requireArg(argv, i++, arg), preservePath: false });
      i++;
    } else if (arg === '-F' || arg === '--file-path') {
      args.files.push({ filepath: requireArg(argv, i++, arg), preservePath: true });
      i++;
    } else if (arg === '-a' || arg === '--artifacts') {
      args.artifacts = true;
      i++;
    } else if (arg === '-o' || arg === '--output' || arg === '--output-dir') {
      args.outputDir = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '-n' || arg === '--network') {
      args.network = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '-v' || arg === '--vcpu') {
      const v = requireIntArg(argv, i++, arg);
      if (v < 1 || v > 8) {
        console.error(`Error: invalid ${arg} '${v}' (expected integer 1-8)`);
        process.exit(2);
      }
      args.vcpu = v;
      i++;
    } else if (arg === '-k') {
      args.apiKey = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '-p') {
      args.publicKey = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--account' || arg.startsWith('--account=')) {
      const raw = arg === '--account' ? requireArg(argv, i++, arg) : arg.slice('--account='.length);
      if (!/^\d+$/.test(String(raw))) {
        console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`);
        process.exit(1);
      }
      args.account = parseInt(raw, 10);
      i++;
    } else if (arg === '-s' || arg === '--shell') {
      args.shell = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '-l' || arg === '--list') {
      args.list = true;
      i++;
    } else if (arg === '--attach') {
      args.attach = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--kill') {
      args.kill = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--boost') {
      args.boost = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--unboost') {
      args.unboost = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--audit') {
      args.audit = true;
      i++;
    } else if (arg === '--tmux') {
      args.tmux = true;
      i++;
    } else if (arg === '--screen') {
      args.screen = true;
      i++;
    } else if (arg === '--name') {
      args.name = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--ports') {
      args.ports = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--domains') {
      args.domains = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--type') {
      args.type = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--bootstrap') {
      args.bootstrap = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--bootstrap-file') {
      args.bootstrapFile = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--env-file') {
      args.envFile = requireArg(argv, i++, arg);
      i++;
    } else if (arg === 'env') {
      // Handle "service env <action> <target>" subcommand
      if (args.command === 'service') {
        if (i + 1 < argv.length) {
          args.envAction = argv[++i];
        }
        if (i + 1 < argv.length && !argv[i + 1].startsWith('-')) {
          args.envTarget = argv[++i];
        }
      }
      i++;
    } else if (arg === '--info') {
      if (args.command === 'image') {
        args.imageInfo = requireArg(argv, i++, arg);
      } else {
        args.info = requireArg(argv, i++, arg);
      }
      i++;
    } else if (arg === '--delete') {
      if (args.command === 'image') {
        args.imageDelete = requireArg(argv, i++, arg);
      } else if (args.command === 'snapshot') {
        args.deleteSnapshot = requireArg(argv, i++, arg);
      } else {
        i++;
      }
      i++;
    } else if (arg === '--lock') {
      if (args.command === 'snapshot') {
        args.snapshotLock = requireArg(argv, i++, arg);
      } else if (args.command === 'service') {
        args.serviceLock = requireArg(argv, i++, arg);
      } else {
        args.imageLock = requireArg(argv, i++, arg);
      }
      i++;
    } else if (arg === '--unlock') {
      if (args.command === 'snapshot') {
        args.snapshotUnlock = requireArg(argv, i++, arg);
      } else if (args.command === 'service') {
        args.serviceUnlock = requireArg(argv, i++, arg);
      } else {
        args.imageUnlock = requireArg(argv, i++, arg);
      }
      i++;
    } else if (arg === '--restore') {
      args.restore = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--snapshot') {
      args.snapshot = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--fork') {
      if (i + 1 >= argv.length || !argv[i + 1] || argv[i + 1].startsWith('-')) {
        console.error(`${RED}Error: --fork requires a service ID${RESET}`);
        process.exit(2);
      }
      args.fork = argv[++i];
      i++;
    } else if (arg === '--no-start') {
      args.noStart = true;
      i++;
    } else if (arg === '--cron') {
      if (i + 1 >= argv.length || !argv[i + 1] || argv[i + 1].startsWith('-')) {
        console.error(`${RED}Error: --cron requires a service ID${RESET}`);
        process.exit(2);
      }
      args.cron = argv[++i];
      i++;
    } else if (arg.startsWith('--cron=')) {
      const val = arg.slice('--cron='.length);
      if (!val) {
        console.error(`${RED}Error: --cron requires a service ID${RESET}`);
        process.exit(2);
      }
      args.cron = val;
      i++;
    } else if (arg === '--cron-set') {
      if (i + 3 >= argv.length || !argv[i + 1] || argv[i + 1].startsWith('-')) {
        console.error(`${RED}Error: --cron-set requires ID, SCHEDULE, and COMMAND${RESET}`);
        process.exit(2);
      }
      args.cronSet = argv[i + 1];
      args.cronSchedule = argv[i + 2];
      args.cronCommand = argv[i + 3];
      i += 4;
    } else if (arg === '--cron-sync') {
      if (i + 1 >= argv.length || !argv[i + 1] || argv[i + 1].startsWith('-')) {
        console.error(`${RED}Error: --cron-sync requires a service ID${RESET}`);
        process.exit(2);
      }
      args.cronSync = argv[++i];
      i++;
    } else if (arg.startsWith('--cron-sync=')) {
      const val = arg.slice('--cron-sync='.length);
      if (!val) {
        console.error(`${RED}Error: --cron-sync requires a service ID${RESET}`);
        process.exit(2);
      }
      args.cronSync = val;
      i++;
    } else if (arg === '--cron-clear') {
      if (i + 1 >= argv.length || !argv[i + 1] || argv[i + 1].startsWith('-')) {
        console.error(`${RED}Error: --cron-clear requires a service ID${RESET}`);
        process.exit(2);
      }
      args.cronClear = argv[++i];
      i++;
    } else if (arg.startsWith('--cron-clear=')) {
      const val = arg.slice('--cron-clear='.length);
      if (!val) {
        console.error(`${RED}Error: --cron-clear requires a service ID${RESET}`);
        process.exit(2);
      }
      args.cronClear = val;
      i++;
    } else if (arg === '--max-unattended') {
      if (i + 1 >= argv.length || argv[i + 1] === '') {
        console.error(`${RED}Error: --max-unattended requires an integer between 1 and 100${RESET}`);
        process.exit(2);
      }
      args.maxUnattended = argv[++i];
      i++;
    } else if (arg.startsWith('--max-unattended=')) {
      const val = arg.slice('--max-unattended='.length);
      if (!val) {
        console.error(`${RED}Error: --max-unattended requires an integer between 1 and 100${RESET}`);
        process.exit(2);
      }
      args.maxUnattended = val;
      i++;
    } else if (arg === '--snapshot-name') {
      args.snapshotName = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--hot') {
      args.hot = true;
      i++;
    } else if (arg === '--publish') {
      args.imagePublish = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--source-type') {
      args.sourceType = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--description') {
      args.imageDescription = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--visibility') {
      args.imageVisibility = requireArg(argv, i++, arg);
      i++;
      if (i < argv.length && !argv[i].startsWith('-')) {
        args.visibilityMode = argv[i];
        i++;
      }
    } else if (arg === '--spawn') {
      args.imageSpawn = requireArg(argv, i++, arg);
      i++;
    } else if (args.command === 'image' && (arg === '--owned' || arg === '--shared' || arg === '--public')) {
      args.imageFilter = arg.slice(2);
      i++;
    } else if (args.command === 'image' && (arg === '--grant' || arg === '--revoke' || arg === '--transfer') && i + 2 < argv.length) {
      if (arg === '--grant') args.imageGrant = argv[i + 1];
      else if (arg === '--revoke') args.imageRevoke = argv[i + 1];
      else args.imageTransfer = argv[i + 1];
      args.imageAccessKey = argv[i + 2];
      i += 3;
    } else if (args.command === 'image' && arg === '--trusted') {
      args.imageTrusted = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--logs') {
      args.logs = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--tail') {
      args.tail = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--freeze') {
      args.sleep = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--unfreeze') {
      args.wake = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--destroy') {
      args.destroy = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--resize') {
      args.resize = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--add-domain') {
      args.addDomain = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--remove-domain') {
      args.removeDomain = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--set-domains') {
      args.setDomains = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--execute') {
      args.execute = requireArg(argv, i++, arg);
      i++;
      if (args.command === 'session') {
        if (args.execute === '--command') {
          console.error(`${RED}Error: --execute requires ID and CMD${RESET}`);
          process.exit(1);
        }
        if (i < argv.length && !argv[i].startsWith('-')) {
          args.command_arg = argv[i];
          i++;
        }
      }
    } else if (arg === '--command') {
      args.command_arg = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--dump-bootstrap') {
      args.dumpBootstrap = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--dump-file') {
      args.dumpFile = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--buy-credit') {
      args.buyCredit = true;
      i++;
    } else if (arg === '--clone') {
      if (args.command === 'image') {
        args.imageClone = requireArg(argv, i++, arg);
      } else {
        args.clone = requireArg(argv, i++, arg);
      }
      i++;
    } else if (arg === '--unfreeze-on-demand') {
      args.unfreezeOnDemand = true;
      i++;
    } else if (arg === '--set-unfreeze-on-demand') {
      args.setUnfreezeOnDemand = requireArg(argv, i++, arg);
      if (i + 1 < argv.length && !argv[i + 1].startsWith('-')) {
        const rawBool = argv[++i];
        const lower = rawBool.toLowerCase();
        if (lower === 'true' || lower === '1') {
          args.setUnfreezeOnDemandValue = true;
        } else if (lower === 'false' || lower === '0') {
          args.setUnfreezeOnDemandValue = false;
        } else {
          console.error(`${RED}Error: --set-unfreeze-on-demand requires true|false|1|0 (got '${rawBool}')${RESET}`);
          process.exit(1);
        }
      }
      i++;
    } else if (arg === '--auto-unfreeze') {
      args.setUnfreezeOnDemand = requireArg(argv, i++, arg);
      args.setUnfreezeOnDemandValue = true;
      i++;
    } else if (arg === '--no-auto-unfreeze') {
      args.setUnfreezeOnDemand = requireArg(argv, i++, arg);
      args.setUnfreezeOnDemandValue = false;
      i++;
    } else if (arg === '--show-freeze-page') {
      args.setShowFreezePage = requireArg(argv, i++, arg);
      args.showFreezePage = true;
      i++;
    } else if (arg === '--no-show-freeze-page') {
      args.setShowFreezePage = requireArg(argv, i++, arg);
      args.showFreezePage = false;
      i++;
    } else if (arg === '--rotate') {
      args.rotate = true;
      i++;
    } else if (arg === '--otp') {
      args.otp = requireArg(argv, i++, arg);
      i++;
    } else if (arg === '--redeploy') {
      args.redeploy = requireArg(argv, i++, arg);
      i++;
    } else if (!arg.startsWith('-')) {
      args.sourceFile = arg;
      i++;
    } else {
      console.error(`${RED}Unknown option: ${arg}${RESET}`);
      process.exit(1);
    }
  }

  return args;
}

async function main(): Promise<void> {
  // `paas` has its own flag set (-n, -l, -f mean other things there): route it
  // before our general parser. Leading -p/-k/--account are honoured.
  {
    const pre = { pk: null as string | null, sk: null as string | null, account: null as number | null };
    let i = 2;
    const av = process.argv;
    while (i < av.length) {
      if ((av[i] === '-p' || av[i] === '-k') && i + 1 < av.length) {
        if (av[i] === '-p') pre.pk = av[i + 1];
        else pre.sk = av[i + 1];
        i += 2;
      } else if (av[i] === '--account') {
        if (i + 1 >= av.length) {
          console.error('Error: --account requires a non-negative integer');
          process.exit(1);
        }
        const raw = av[i + 1];
        if (!/^\d+$/.test(raw)) {
          console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`);
          process.exit(1);
        }
        pre.account = parseInt(raw, 10);
        i += 2;
      } else if (av[i].startsWith('--account=')) {
        const raw = av[i].slice('--account='.length);
        if (!/^\d+$/.test(raw)) {
          console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`);
          process.exit(1);
        }
        pre.account = parseInt(raw, 10);
        i += 1;
      } else {
        break;
      }
    }
    if (av[i] === 'paas') {
      process.exit(await cmdPaas(av.slice(i + 1), pre));
    }
  }

  const args = parseArgs(process.argv);

  if (args.command === 'session') {
    await cmdSession(args);
  } else if (args.command === 'service') {
    // Check for "service env" subcommand
    if (args.envAction) {
      const keys = getApiKeys(args.publicKey, args.apiKey, args.account);
      await cmdServiceEnv(args.envAction, args.envTarget!, args.env, args.envFile, keys);
    } else {
      await cmdService(args);
    }
  } else if (args.command === 'snapshot') {
    await cmdSnapshot(args);
  } else if (args.command === 'image') {
    await cmdImage(args);
  } else if (args.command === 'key') {
    await cmdKey(args);
  } else if (args.command === 'languages') {
    await cmdLanguages(args);
  } else if (args.sourceFile) {
    await cmdExecute(args);
  } else {
    console.log(`Unsandbox CLI - Execute code in secure sandboxes

Usage:
  ${process.argv[1]} [options] <source_file>
  ${process.argv[1]} session [options]
  ${process.argv[1]} service [options]
  ${process.argv[1]} snapshot [options]
  ${process.argv[1]} image [options]
  ${process.argv[1]} key [options]
  ${process.argv[1]} languages [--json]
  ${process.argv[1]} paas logs [options]

Commands:
  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)

Execute options:
  -e KEY=VALUE      Environment variable (multiple allowed)
  -f, --file FILE  Input file (basename, multiple allowed)
  -F, --file-path FILE  Input file (preserve relative path, multiple allowed)
  -a               Return artifacts
  -o DIR           Output directory for artifacts
  -n MODE          Network mode (zerotrust|semitrusted)
  -v N             vCPU count (1-8)
  -p KEY           Public key (use with -k for secret key)
  -k KEY           Secret/API key
  --account N      Use row N from accounts.csv (0-based)
  --os OS          Target OS: linux (default) or freebsd (execute, session, service)
  -s LANG CODE     Execute inline code

Session options:
  -s, --shell NAME  Shell/REPL (default: bash)
  -l, --list       List sessions
  --attach ID      Attach to session
  --kill ID        Terminate session
  --audit          Record session
  --tmux           Enable tmux persistence
  --screen         Enable screen persistence
  --snapshot ID    Create snapshot of session (with --snapshot-name, --hot)

Service options:
  --name NAME      Service name
  --ports PORTS    Comma-separated ports
  --domains DOMAINS Custom domains
  --type TYPE      Service type (minecraft|mumble|teamspeak|source|tcp|udp)
  --bootstrap CMD  Bootstrap command or URI
  --bootstrap-file FILE  Upload local file as bootstrap script
  -l, --list       List services
  --info ID        Get service details
  --logs ID        Get all logs
  --tail ID        Get last 9000 lines
  --freeze ID       Freeze service
  --unfreeze ID        Unfreeze service
  --destroy ID     Destroy service
  --lock ID        Lock service to prevent deletion
  --unlock ID      Unlock service
  --resize ID      Resize service (requires -v)
  --add-domain ID  Add custom domains (requires --domains)
  --remove-domain ID  Remove custom domains (requires --domains)
  --set-domains ID Replace all custom domains (requires --domains)
  --redeploy ID    Re-run bootstrap (with optional --bootstrap, --bootstrap-file, -f)
  --execute ID     Execute command in service
  --command CMD    Command to execute (with --execute)
  --dump-bootstrap ID  Dump bootstrap script
  --dump-file FILE     File to save bootstrap (with --dump-bootstrap)
  --unfreeze-on-demand Enable unfreeze on demand (with --name or --set-unfreeze-on-demand)
  --set-unfreeze-on-demand ID true|false  Set unfreeze on demand for service
  --auto-unfreeze ID  Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID  Disable auto-unfreeze on HTTP request
  --show-freeze-page ID  Show freeze page when service is frozen
  --no-show-freeze-page ID  Return JSON error instead of freeze page when frozen
  --snapshot ID    Create snapshot of service (with --snapshot-name, --hot)
  --snapshot-name NAME  Name for snapshot
  --hot            Live snapshot (no freeze)
  --fork ID        Fork a service into a new service (with --name, --ports, -v, -n, --no-start, --json)
  --no-start       Create forked service without starting it (with --fork)
  --cron ID        Get service cron configuration and recent runs
  --cron-set ID SCHEDULE COMMAND  Set service cron entry
  --cron-sync ID   Sync cron entries from /etc/crontabs/root
  --cron-clear ID  Clear all cron entries for service
  --max-unattended N  Max unattended cron runs 1-100 (with --cron-set/--cron-sync)
  --json           Output raw JSON response (with --fork/--cron*)

Snapshot options:
  -l, --list       List all snapshots
  --info ID        Get snapshot details
  --restore ID     Restore snapshot
  --delete ID      Delete snapshot
  --lock ID        Prevent deletion
  --unlock ID      Allow deletion
  --clone ID       Clone snapshot to new session/service
  --type TYPE      Clone type: session or service
  --name NAME      Name for cloned service
  -s, --shell SHELL  Shell for cloned session
  --ports PORTS    Ports for cloned service

Image options:
  --list           List all images
  --info ID        Get image details
  --delete ID      Delete an image
  --lock ID        Lock image to prevent deletion
  --unlock ID      Unlock image
  --publish ID     Publish image from service/snapshot
  --source-type TYPE  Source type: service or snapshot
  --description TEXT  Image description (with --publish)
  --visibility ID MODE  Set visibility: private, unlisted, public
  --spawn ID       Spawn new service from image
  --clone ID       Clone an image
  --owned          List images you own
  --shared         List images shared with you
  --public         List public images
  --grant ID KEY   Grant API key access to image
  --revoke ID KEY  Revoke API key access to image
  --trusted ID     List API keys trusted on image
  --transfer ID KEY  Transfer image ownership to API key
  --name NAME      Name for spawned service or cloned image
  --ports PORTS    Ports for spawned service

Key options:
  --buy-credit     Open portal to buy credit
  --rotate         Rotate this key's secret (sudo OTP); updates accounts.csv
  --otp CODE       Finish a rotation started without a terminal (with --rotate)

Languages options:
  --json           Output as JSON array
`);
    process.exit(1);
  }
}

main().catch(err => {
  console.error(`${RED}${err}${RESET}`);
  process.exit(1);
});
