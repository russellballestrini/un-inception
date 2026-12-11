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

// Environment detection for isomorphic support (Node.js + Browser)
const IS_BROWSER = typeof window !== 'undefined' && typeof window.document !== 'undefined';
const IS_NODE = typeof process !== 'undefined' && process.versions != null && process.versions.node != null;

// Conditional imports for Node.js (null in browser)
let crypto = null;
let fs = null;
let path = null;

if (IS_NODE) {
  // Dynamic imports for Node.js
  crypto = await import('crypto').then(m => m.default || m);
  fs = await import('fs').then(m => m.default || m);
  path = await import('path').then(m => m.default || m);
}

const API_BASE = ((IS_NODE && process.env.UNSANDBOX_API_URL) || 'https://api.unsandbox.com').replace(/\/+$/, '');
const PORTAL_BASE = ((IS_NODE && process.env.UNSANDBOX_PORTAL_URL) || 'https://unsandbox.com').replace(/\/+$/, '');
const POLL_DELAYS_MS = [300, 450, 700, 900, 650, 1600, 2000];
const LANGUAGES_CACHE_TTL = 3600; // 1 hour

// ============================================================================
// Vault System for Encrypted Credential Storage [Browser only]
// Requires CryptoJS library for AES encryption
// ============================================================================

/**
 * UnsandboxVault - Encrypted credential storage using AES-256
 * Compatible with unsandbox.com portal vault format
 */
const UnsandboxVault = {
  /**
   * Check if CryptoJS is available for encryption
   */
  isAvailable() {
    return IS_BROWSER && typeof CryptoJS !== 'undefined';
  },

  /**
   * Get or create stable device salt (32 bytes, stored in localStorage)
   */
  getDeviceSalt() {
    if (!IS_BROWSER) return null;
    let salt = localStorage.getItem('unsandbox_device_salt');
    if (!salt) {
      const randomBytes = CryptoJS.lib.WordArray.random(32);
      salt = randomBytes.toString();
      localStorage.setItem('unsandbox_device_salt', salt);
    }
    return salt;
  },

  /**
   * Encrypt data with password using AES-256
   */
  encrypt(data, password) {
    if (!this.isAvailable()) return null;
    try {
      return CryptoJS.AES.encrypt(JSON.stringify(data), password).toString();
    } catch (e) {
      return null;
    }
  },

  /**
   * Decrypt data with password
   */
  decrypt(encryptedData, password) {
    if (!this.isAvailable()) return null;
    try {
      const bytes = CryptoJS.AES.decrypt(encryptedData, password);
      const decryptedStr = bytes.toString(CryptoJS.enc.Utf8);
      if (!decryptedStr) return null;
      return JSON.parse(decryptedStr);
    } catch (e) {
      return null;
    }
  },

  /**
   * Generate vault ID from password (deterministic per device)
   */
  getVaultId(password) {
    if (!this.isAvailable()) return null;
    const salt = this.getDeviceSalt();
    return CryptoJS.SHA256(password + salt).toString();
  },

  /**
   * Get all vaults from localStorage
   */
  getAllVaults() {
    if (!IS_BROWSER) return {};
    try {
      const vaultsJson = localStorage.getItem('unsandbox_vaults');
      return vaultsJson ? JSON.parse(vaultsJson) : {};
    } catch (e) {
      return {};
    }
  },

  /**
   * Save all vaults to localStorage
   */
  saveAllVaults(vaults) {
    if (!IS_BROWSER) return;
    localStorage.setItem('unsandbox_vaults', JSON.stringify(vaults));
  },

  /**
   * Check if any vaults exist
   */
  hasVaults() {
    return Object.keys(this.getAllVaults()).length > 0;
  },

  /**
   * Unlock vault with password
   * Returns: { success, vaultId, keys, activeKeyIndex, error }
   */
  unlockVault(password) {
    if (!this.isAvailable()) {
      return { success: false, error: 'CryptoJS not available' };
    }

    const vaultId = this.getVaultId(password);
    const vaults = this.getAllVaults();

    if (!vaults[vaultId]) {
      return { success: false, error: 'No vault found for this password' };
    }

    const decrypted = this.decrypt(vaults[vaultId].encrypted_keys, password);
    if (!decrypted) {
      return { success: false, error: 'Failed to decrypt vault' };
    }

    const activeIndex = vaults[vaultId].active_key_index || 0;
    return { success: true, vaultId, keys: decrypted, activeKeyIndex: activeIndex };
  },

  /**
   * Create new vault with password
   * Returns: { success, vaultId, error }
   */
  createVault(password) {
    if (!this.isAvailable()) {
      return { success: false, error: 'CryptoJS not available' };
    }
    if (password.length < 8) {
      return { success: false, error: 'Password must be at least 8 characters' };
    }

    const vaultId = this.getVaultId(password);
    const vaults = this.getAllVaults();

    if (vaults[vaultId]) {
      // Vault exists, try to unlock instead
      const decrypted = this.decrypt(vaults[vaultId].encrypted_keys, password);
      if (decrypted) {
        return { success: true, vaultId, keys: decrypted, unlocked: true };
      }
      return { success: false, error: 'Vault exists but failed to decrypt' };
    }

    const encrypted = this.encrypt([], password);
    if (!encrypted) {
      return { success: false, error: 'Failed to encrypt vault' };
    }

    vaults[vaultId] = {
      encrypted_keys: encrypted,
      created_at: new Date().toISOString(),
      active_key_index: 0
    };

    this.saveAllVaults(vaults);
    return { success: true, vaultId };
  },

  /**
   * Save keys to vault
   */
  saveKeysToVault(vaultId, keys, password, activeIndex = 0) {
    if (!this.isAvailable()) return false;

    const vaults = this.getAllVaults();
    if (!vaults[vaultId]) return false;

    const encrypted = this.encrypt(keys, password);
    if (!encrypted) return false;

    vaults[vaultId].encrypted_keys = encrypted;
    vaults[vaultId].active_key_index = activeIndex;
    vaults[vaultId].updated_at = new Date().toISOString();

    this.saveAllVaults(vaults);
    return true;
  },

  /**
   * Get active key from unlocked vault via global helper (if available)
   * This integrates with unsandbox.com portal's vault UI
   */
  getActiveKey() {
    if (!IS_BROWSER) return null;
    // Check if portal's getActiveApiKey function is available
    if (typeof window.getActiveApiKey === 'function') {
      return window.getActiveApiKey();
    }
    return null;
  }
};

// Make vault available globally in browser
if (IS_BROWSER) {
  window.UnsandboxVault = UnsandboxVault;
}

class CredentialsError extends Error {
  constructor(message) {
    super(message);
    this.name = 'CredentialsError';
  }
}

class SudoChallengeError extends Error {
  constructor(message, challengeId = '') {
    super(message);
    this.name = 'SudoChallengeError';
    this.challengeId = challengeId;
  }
}

// ---------------------------------------------------------------------------
// Typed HTTP errors (mirrors print_http_error / print_upgrade_hint in un.c)
// ---------------------------------------------------------------------------

/** 403 bodies whose `error` means "buy credit", not "bad credentials". */
const CREDIT_REQUIRED_ERRORS = ['credit_required', 'out_of_credit', 'payment_required', 'insufficient_credit'];

/** Bounded retry of HTTP 429 while polling a job (waitForJob). */
const WAIT_JOB_MAX_429_RETRIES = 10;
const WAIT_JOB_429_BACKOFF_CAP_MS = 60000;

/**
 * A non-2xx API response with its body kept & parsed.
 * Fields: status, statusCode, error, apiMessage, buyCreditUrl, retryAfter (seconds),
 * balance, body (raw text), data (parsed JSON object), jobId.
 */
class UnsandboxAPIError extends Error {
  constructor(message, fields = {}) {
    super(message);
    this.name = 'UnsandboxAPIError';
    this.status = fields.status || 0;
    this.statusCode = this.status;
    this.error = fields.error || null;
    this.apiMessage = fields.apiMessage || null;
    this.buyCreditUrl = fields.buyCreditUrl || null;
    this.retryAfter = fields.retryAfter == null ? null : fields.retryAfter;
    this.balance = fields.balance == null ? null : fields.balance;
    this.body = fields.body || '';
    this.data = fields.data || {};
    this.jobId = null;
  }
}

/** HTTP 402, or a 403 that says credit is required. See buyCreditUrl & balance. */
class PaymentRequiredError extends UnsandboxAPIError {
  constructor(message, fields) {
    super(message, fields);
    this.name = 'PaymentRequiredError';
  }
}

/** HTTP 429. See retryAfter (seconds, from Retry-After or retry_after_s) & buyCreditUrl. */
class RateLimitedError extends UnsandboxAPIError {
  constructor(message, fields) {
    super(message, fields);
    this.name = 'RateLimitedError';
  }
}

function headerValue(headers, name) {
  if (!headers) return null;
  if (typeof headers.get === 'function') return headers.get(name);
  const lname = name.toLowerCase();
  for (const key of Object.keys(headers)) {
    if (key.toLowerCase() === lname) return headers[key];
  }
  return null;
}

/** Seconds to wait from a Retry-After value (delta-seconds or HTTP-date), else null. */
function parseRetryAfter(value) {
  if (value === null || value === undefined || typeof value === 'boolean') return null;
  if (typeof value === 'number') return Number.isFinite(value) && value >= 0 ? value : null;
  const text = String(value).trim();
  if (!text) return null;
  if (/^\d+(\.\d+)?$/.test(text)) return parseFloat(text);
  const when = Date.parse(text);
  if (Number.isNaN(when)) return null;
  return Math.max(0, (when - Date.now()) / 1000);
}

function jsonText(value) {
  return typeof value === 'string' && value ? value : null;
}

/** buy_credit_url, else fund.card_url, else topup_url. */
function buyCreditUrlFrom(data) {
  let url = jsonText(data.buy_credit_url);
  if (!url && data.fund && typeof data.fund === 'object') url = jsonText(data.fund.card_url);
  if (!url) url = jsonText(data.topup_url);
  return url;
}

/** Build our typed error for a non-2xx response from its status, headers & body text. */
function apiErrorFromParts(status, headers, text) {
  text = text || '';
  let data = {};
  try {
    const parsed = text.trim() ? JSON.parse(text) : {};
    if (parsed && typeof parsed === 'object' && !Array.isArray(parsed)) data = parsed;
  } catch (e) { /* not JSON */ }
  const error = jsonText(data.error);
  const apiMessage = jsonText(data.message);
  const buyUrl = buyCreditUrlFrom(data);
  let balance = data.credit_balance_usd;
  if (balance === undefined || balance === null || balance === '') balance = data.balance;
  if (balance === undefined || balance === '' || typeof balance === 'boolean') balance = null;
  let retryAfter = parseRetryAfter(headerValue(headers, 'Retry-After'));
  if (retryAfter === null) retryAfter = parseRetryAfter(data.retry_after_s);
  if (retryAfter === null) retryAfter = parseRetryAfter(data.retry_after);

  let detail = apiMessage || error || '';
  let Cls = UnsandboxAPIError;
  let label = 'API error';
  if (status === 402 || (status === 403 && (CREDIT_REQUIRED_ERRORS.includes(error) || buyUrl))) {
    Cls = PaymentRequiredError;
    if (status === 402 && error === 'deep_freeze') label = 'Account in deep freeze';
    else if (error === 'out_of_credit') label = 'Out of credit';
    else if (status === 403) label = 'Credit required';
    else label = 'Payment required';
  } else if (status === 429) {
    Cls = RateLimitedError;
    label = 'Rate limit exceeded';
  } else if (status === 401) {
    label = 'Authentication failed';
  } else if (status === 409) {
    label = 'Conflict';
  } else if (status === 503) {
    label = 'Service unavailable';
  } else if (status >= 300 && status < 400 || status === 0) {
    label = 'Unexpected redirect';
    const location = headerValue(headers, 'Location');
    detail = (location ? `to ${location}; ` : '') + 'redirects are not followed so signed credentials stay with our API host';
  }
  const message = `${label} (HTTP ${status})` + (detail ? `: ${detail}` : '');
  return new Cls(message, {
    status, error, apiMessage, buyCreditUrl: buyUrl, retryAfter, balance, body: text, data,
  });
}

/** Build our typed error from a fetch Response (reads its body). */
async function apiErrorFromResponse(response) {
  let text = '';
  try { text = await response.text(); } catch (e) { /* body unavailable */ }
  return apiErrorFromParts(response.status, response.headers, text);
}

/**
 * Parse a fetch Response as JSON. Redirects (3xx / opaqueredirect) & 4xx/5xx throw
 * our typed errors; 204 & empty bodies resolve to {} instead of a JSON.parse error.
 */
async function readJsonResponse(response) {
  if (response.type === 'opaqueredirect' || response.status >= 300 || response.status === 0) {
    throw await apiErrorFromResponse(response);
  }
  if (response.status === 204) return {};
  const text = await response.text();
  if (!text || !text.trim()) return {};
  return JSON.parse(text);
}

/** One-line hint naming where to buy credit (402/403/429 bodies with a buy URL), else null. */
function upgradeHint(err) {
  if (!(err instanceof UnsandboxAPIError) || ![402, 403, 429].includes(err.status)) return null;
  const data = err.data || {};
  let url = jsonText(data.buy_credit_url);
  if (!url && data.fund && typeof data.fund === 'object') url = jsonText(data.fund.card_url);
  if (!url) return null;
  return `Hint: add credit with 'un.js key --buy-credit' or open ${url}`;
}

/** Multi-line CLI text for an API error, matching un.c's print_http_error. */
function formatHttpError(err) {
  if (!(err instanceof UnsandboxAPIError)) return `Error: ${err && err.message ? err.message : err}`;
  const status = err.status;
  const error = err.error;
  const message = err.apiMessage;
  const out = [];
  if (status === 402 || err instanceof PaymentRequiredError) {
    if (error === 'deep_freeze') out.push(`Error: Account in deep freeze (HTTP ${status})`);
    else if (error === 'out_of_credit') out.push(`Error: Out of credit (HTTP ${status})`);
    else if (status === 403) out.push('Error: Credit required (HTTP 403)');
    else out.push(`Error: Payment required (HTTP ${status})`);
    if (message || error) out.push(`  ${message || error}`);
    if (err.balance !== null) {
      const bal = String(err.balance);
      out.push(`  Balance: ${bal.startsWith('$') ? '' : '$'}${bal}`);
    }
    if (err.buyCreditUrl) out.push(`  Buy credit: ${err.buyCreditUrl}`);
  } else if (status === 409) {
    const known = {
      service_busy: 'Service is busy with another operation. Try again shortly.',
      invalid_transition: 'Invalid state transition for this resource.',
      locked: 'Resource is locked. Unlock it first.',
      name_taken: 'Service name is already taken.',
      domain_taken: 'Custom domain is already in use.',
    };
    if (message) out.push(error && error !== message ? `Error (${error}): ${message}` : `Error: ${message}`);
    else if (error) out.push(`Error: ${known[error] || `Conflict (${error})`}`);
    else {
      out.push('Error: HTTP 409 Conflict');
      if (err.body) out.push(err.body);
    }
  } else if (status === 429) {
    if (message || error) out.push(`Error: Rate limit exceeded (HTTP 429): ${message || error}`);
    else out.push('Error: Too many requests (HTTP 429). Please wait and try again.');
    if (err.retryAfter) out.push(`  Retry after ${Math.ceil(err.retryAfter)} seconds.`);
  } else if (status === 503) {
    if (message || error) out.push(`Error: Service unavailable (HTTP 503): ${message || error}`);
    else out.push('Error: Service temporarily unavailable (HTTP 503). Please try again shortly.');
  } else if ((status >= 300 && status < 400) || status === 0) {
    out.push(`Error: ${err.message}`);
  } else {
    out.push(`Error: HTTP ${status}`);
    if (message || error || err.body) out.push(message || error || err.body);
  }
  const hint = upgradeHint(err);
  if (hint) out.push(hint);
  if (err.jobId) out.push(`  Job ${err.jobId} may still be running.`);
  return out.join('\n');
}

/** Sleep for a transient 429 while polling: Retry-After, else 2^n seconds, capped. */
function rateLimitBackoffMs(err, attempt) {
  const seconds = err.retryAfter && err.retryAfter > 0 ? err.retryAfter : 2 ** attempt;
  return Math.min(seconds * 1000, WAIT_JOB_429_BACKOFF_CAP_MS);
}

function validatePathSegment(value, label = 'resource ID') {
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
 * Strict basename check for server-supplied artifact filenames: non-empty,
 * <= 255 UTF-8 bytes, not '.'/'..', no leading '-', no '/' or '\\', and no
 * NUL/control bytes (< 0x20) or DEL (0x7F).
 */
function isSafeArtifactFilename(name) {
  if (typeof name !== 'string' || name.length === 0) return false;
  if (name === '.' || name === '..') return false;
  if (name.startsWith('-')) return false;
  const bytes = Buffer.from(name, 'utf8');
  if (bytes.length > 255) return false;
  for (const b of bytes) {
    if (b === 0x2f || b === 0x5c || b < 0x20 || b === 0x7f) return false;
  }
  return true;
}

/**
 * Save execute-response artifacts into outDir (created 0700 if missing).
 * Unsafe filenames are skipped with a warning; symlinks at our target path
 * are refused; each file is written to an O_EXCL temp file and renamed into
 * place. Returns our number of artifacts that could not be saved.
 */
function saveArtifacts(artifacts, outDir) {
  if (!Array.isArray(artifacts) || artifacts.length === 0) return 0;
  const dir = outDir || '.';
  let dst;
  try { dst = fs.statSync(dir); } catch (err) { if (err.code !== 'ENOENT') throw err; }
  if (!dst) {
    fs.mkdirSync(dir, { recursive: true, mode: 0o700 });
  } else if (!dst.isDirectory()) {
    console.error(`Error: artifact output path is not a directory: ${dir}`);
    return artifacts.length;
  }
  let failures = 0;
  for (const artifact of artifacts) {
    const filename = artifact && typeof artifact === 'object' ? artifact.filename : undefined;
    if (!isSafeArtifactFilename(filename)) {
      console.error(`Warning: skipping artifact with unsafe filename ${JSON.stringify(filename === undefined ? null : filename)}`);
      failures++;
      continue;
    }
    const encoded = typeof artifact.content_base64 === 'string' ? artifact.content_base64
      : (typeof artifact.content === 'string' ? artifact.content : null);
    if (encoded === null) {
      console.error(`Warning: skipping artifact ${JSON.stringify(filename)} with no content`);
      failures++;
      continue;
    }
    const target = path.join(dir, filename);
    const tmp = path.join(dir, `.un-artifact.${crypto.randomBytes(8).toString('hex')}.tmp`);
    try {
      let st = null;
      try { st = fs.lstatSync(target); } catch (err) { if (err.code !== 'ENOENT') throw err; }
      if (st && st.isSymbolicLink()) throw new Error('refusing to write through symlink');
      fs.writeFileSync(tmp, Buffer.from(encoded, 'base64'), { flag: 'wx', mode: 0o700 });
      fs.chmodSync(tmp, 0o700);
      fs.renameSync(tmp, target);
      console.error(`Saved: ${target}`);
    } catch (err) {
      try { fs.unlinkSync(tmp); } catch (_) { /* never created or already moved */ }
      console.error(`Error: could not write artifact ${target}: ${err && err.message ? err.message : err}`);
      failures++;
    }
  }
  return failures;
}

function writePrivateAtomic(targetPath, content, mode = 0o600) {
  // Refuse to replace a symlink (dangling ones included) at our target path
  let st = null;
  try { st = fs.lstatSync(targetPath); } catch (err) { if (err.code !== 'ENOENT') throw err; }
  if (st && st.isSymbolicLink()) throw new Error('Refusing to follow symlink: ' + targetPath);
  const rand = crypto.randomBytes(8).toString('hex');
  const tmp = path.join(path.dirname(targetPath), `.${path.basename(targetPath)}.${rand}.tmp`);
  try {
    fs.writeFileSync(tmp, content, { flag: 'wx', mode });
    fs.chmodSync(tmp, mode);
    fs.renameSync(tmp, targetPath);
  } catch (err) {
    try { fs.unlinkSync(tmp); } catch (_) { /* ignore cleanup error */ }
    throw err;
  }
}

/**
 * Read a private file as utf8 without following symlinks. Throws when the path
 * is a symlink or not a regular file, or when it was swapped between lstat and
 * open (dev/ino mismatch). Callers treat a throw as "missing/unreadable".
 */
function readPrivateNoFollow(p) {
  const st = fs.lstatSync(p);
  if (st.isSymbolicLink() || !st.isFile()) {
    throw new Error('Refusing to read non-regular file: ' + p);
  }
  const fd = fs.openSync(p, fs.constants.O_RDONLY | (fs.constants.O_NOFOLLOW || 0));
  try {
    const fst = fs.fstatSync(fd);
    if (fst.dev !== st.dev || fst.ino !== st.ino) {
      throw new Error('File changed while opening: ' + p);
    }
    return fs.readFileSync(fd, 'utf8');
  } finally {
    fs.closeSync(fd);
  }
}

/**
 * Get ~/.unsandbox directory path, creating if necessary. [Node.js only]
 * Returns null (never throws) when not on Node.js or HOME/USERPROFILE is
 * unset/empty, so callers skip the home tier instead of crashing.
 */
function getUnsandboxDir() {
  if (!IS_NODE) return null;
  const home = process.env.HOME || process.env.USERPROFILE;
  if (!home) return null;
  const dir = path.join(home, '.unsandbox');
  try {
    if (!fs.existsSync(dir)) {
      fs.mkdirSync(dir, { recursive: true, mode: 0o700 });
    }
  } catch (e) {
    // Best effort: reads below fail harmlessly if the dir is missing
  }
  return dir;
}

/**
 * Path to ~/.unsandbox/accounts.csv, or null when there is no home dir.
 */
function homeAccountsCsvPath() {
  const dir = getUnsandboxDir();
  return dir ? path.join(dir, 'accounts.csv') : null;
}

/**
 * Load credentials from CSV file (public_key,secret_key per line). [Node.js only]
 */
function loadCredentialsFromCsv(csvPath, accountIndex = 0) {
  if (!IS_NODE || !fs || !csvPath) return null;
  if (!fs.existsSync(csvPath)) {
    return null;
  }

  try {
    const lines = readPrivateNoFollow(csvPath).split('\n');
    let currentIndex = 0;
    for (const line of lines) {
      const trimmed = line.trim();
      if (!trimmed || trimmed.startsWith('#')) {
        continue;
      }
      if (currentIndex === accountIndex) {
        const parts = trimmed.split(',');
        if (parts.length >= 2) {
          return [parts[0].trim(), parts[1].trim()];
        }
      }
      currentIndex++;
    }
  } catch (e) {
    // Ignore read errors
  }

  return null;
}

/**
 * Load credentials from vault. [Browser only]
 * Priority:
 *   1. UnsandboxVault (own encrypted vault, requires unlocked via portal UI)
 *   2. External vaults (window.UncloseVault for uncloseai.com integration)
 */
function loadCredentialsFromStorage() {
  if (!IS_BROWSER) return null;

  // Priority 1: Get active key from UnsandboxVault (requires portal UI to unlock)
  try {
    const activeKey = UnsandboxVault.getActiveKey();
    if (activeKey && activeKey.publicKey && (activeKey.secretKey || activeKey.key)) {
      return [activeKey.publicKey, activeKey.secretKey || activeKey.key];
    }
  } catch (e) {
    // Vault not available or not unlocked
  }

  // Priority 2: Check external vaults (e.g., UncloseVault from uncloseai.com)
  try {
    if (window.UncloseVault && window.UncloseVault.isUnlocked()) {
      const useUnsandbox = window.UncloseVault.get('useUnsandbox', false);
      if (useUnsandbox) {
        const publicKey = window.UncloseVault.get('unsandboxPublicKey');
        const secretKey = window.UncloseVault.get('unsandboxSecretKey');
        if (publicKey && secretKey) {
          return [publicKey, secretKey];
        }
      }
    }
  } catch (e) {
    // External vault not available
  }

  return null;
}

/**
 * Resolve credentials from 5-tier priority system.
 *
 * Priority:
 *   1. Function arguments
 *   2. accountIndex >= 0 → load from accounts.csv row N
 *   3. Environment variables (Node.js)
 *   4. localStorage (Browser)
 *   5. ~/.unsandbox/accounts.csv (default row, Node.js)
 *   6. ./accounts.csv (default row, Node.js)
 */
function resolveCredentials(publicKey, secretKey, accountIndex) {
  // Tier 1: Function arguments
  if (publicKey && secretKey) {
    return [publicKey, secretKey];
  }

  // Tier 2: Explicit accountIndex → load from accounts.csv row N (Node.js only)
  if (IS_NODE && fs && path && accountIndex !== undefined && accountIndex >= 0) {
    // ~/.unsandbox/accounts.csv first
    try {
      const creds = loadCredentialsFromCsv(homeAccountsCsvPath(), accountIndex);
      if (creds) {
        return creds;
      }
    } catch (e) {
      // Continue to next location
    }
    // ./accounts.csv fallback
    const creds = loadCredentialsFromCsv('accounts.csv', accountIndex);
    if (creds) {
      return creds;
    }
  }

  // Tier 3: Environment variables (Node.js only)
  if (IS_NODE) {
    const envPk = process.env.UNSANDBOX_PUBLIC_KEY;
    const envSk = process.env.UNSANDBOX_SECRET_KEY;
    if (envPk && envSk) {
      return [envPk, envSk];
    }
  }

  // Tier 4: localStorage (Browser only)
  if (IS_BROWSER) {
    const storageCreds = loadCredentialsFromStorage();
    if (storageCreds) {
      return storageCreds;
    }
  }

  // Tier 5 & 6: File-based credentials with default index (Node.js only)
  if (IS_NODE && fs && path) {
    const envAcc = process.env.UNSANDBOX_ACCOUNT;
    const defaultIndex = (envAcc && /^\d+$/.test(envAcc)) ? parseInt(envAcc, 10) : 0;

    // Tier 5: ~/.unsandbox/accounts.csv
    try {
      const creds = loadCredentialsFromCsv(homeAccountsCsvPath(), defaultIndex);
      if (creds) {
        return creds;
      }
    } catch (e) {
      // Continue to next tier
    }

    // Tier 6: ./accounts.csv
    const creds = loadCredentialsFromCsv('accounts.csv', defaultIndex);
    if (creds) {
      return creds;
    }
  }

  const envHint = IS_NODE
    ? '  2. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)\n' +
      '  3. ~/.unsandbox/accounts.csv\n' +
      '  4. ./accounts.csv'
    : '  2. localStorage (enable "Use unsandbox.com API keys" in settings)';

  throw new CredentialsError(
    'No credentials found. Please provide via:\n' +
    '  1. Function arguments (publicKey, secretKey)\n' +
    envHint
  );
}

/**
 * Sign a request using HMAC-SHA256.
 * Isomorphic: uses Node.js crypto or Web Crypto API.
 *
 * Message format: "timestamp:METHOD:path:body"
 * Returns: 64-character hex string
 */
async function signRequest(secretKey, timestamp, method, urlPath, body) {
  const bodyStr = body || '';
  // Server verifies against the request path without its query string (conn.request_path)
  const signPath = urlPath.split('?')[0];
  const message = `${timestamp}:${method}:${signPath}:${bodyStr}`;

  if (IS_NODE && crypto) {
    // Node.js: synchronous HMAC
    return crypto
      .createHmac('sha256', secretKey)
      .update(message)
      .digest('hex');
  } else {
    // Browser: Web Crypto API (async)
    const encoder = new TextEncoder();
    const keyData = encoder.encode(secretKey);
    const messageData = encoder.encode(message);

    const cryptoKey = await window.crypto.subtle.importKey(
      'raw',
      keyData,
      { name: 'HMAC', hash: 'SHA-256' },
      false,
      ['sign']
    );

    const signature = await window.crypto.subtle.sign('HMAC', cryptoKey, messageData);
    const hashArray = Array.from(new Uint8Array(signature));
    return hashArray.map(b => b.toString(16).padStart(2, '0')).join('');
  }
}

/**
 * Sleep for a specified number of milliseconds.
 */
function sleep(ms) {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

/**
 * Make an authenticated HTTP request to the API using native fetch.
 *
 * Returns: Promise<Object> (parsed JSON response)
 * Throws: Error on network errors or non-JSON response
 */
async function makeRequest(method, urlPath, publicKey, secretKey, data) {
  const url = `${API_BASE}${urlPath}`;
  const timestamp = Math.floor(Date.now() / 1000);
  // A string is sent as-is (text/plain); anything else as JSON. A GET carries no
  // body, so it signs none: the bytes we sign are always the bytes we send.
  const isText = typeof data === 'string';
  const sendsBody = method !== 'GET' && data !== undefined && data !== null && (!isText || data !== '');
  const body = sendsBody ? (isText ? data : JSON.stringify(data)) : '';

  const signature = await signRequest(secretKey, timestamp, method, urlPath, body || null);

  const headers = {
    'Authorization': `Bearer ${publicKey}`,
    'X-Timestamp': timestamp.toString(),
    'X-Signature': signature,
    'Content-Type': isText ? 'text/plain' : 'application/json',
    'User-Agent': 'un-js/2.0',
  };

  const options = {
    method,
    headers,
    redirect: 'manual', // never replay signed auth headers to another origin
    signal: AbortSignal.timeout(120000), // 120 seconds timeout
  };

  if (sendsBody) {
    options.body = body;
  }

  const response = await fetch(url, options);

  return readJsonResponse(response);
}

/**
 * Make an authenticated HTTP request with sudo OTP challenge handling.
 *
 * If the server returns 428 (Precondition Required), prompts for OTP
 * and retries the request with X-Sudo-OTP and X-Sudo-Challenge headers.
 *
 * Used for destructive operations: service destroy/unlock, snapshot delete/unlock,
 * image delete/unlock.
 */
async function makeRequestWithSudo(method, urlPath, publicKey, secretKey, data) {
  const url = `${API_BASE}${urlPath}`;
  const timestamp = Math.floor(Date.now() / 1000);
  const body = data ? JSON.stringify(data) : '';

  const signature = await signRequest(secretKey, timestamp, method, urlPath, body || null);

  const headers = {
    'Authorization': `Bearer ${publicKey}`,
    'X-Timestamp': timestamp.toString(),
    'X-Signature': signature,
    'Content-Type': 'application/json',
    'User-Agent': 'un-js/2.0',
  };

  const options = {
    method,
    headers,
    redirect: 'manual',
    signal: AbortSignal.timeout(120000),
  };

  if (['POST', 'PUT', 'PATCH', 'DELETE'].includes(method) && body) {
    options.body = body;
  }

  let response = await fetch(url, options);

  // Handle 428 sudo OTP challenge
  if (response.status === 428) {
    let challengeId = '';
    try {
      const challengeData = await response.json();
      challengeId = challengeData.challenge_id || '';
    } catch (e) {
      // Ignore JSON parse errors
    }

    console.error('\x1b[33mConfirmation required. Check your email for a one-time code.\x1b[0m');

    // Prompt for OTP (Node.js interactive TTY only)
    if (!IS_NODE) {
      throw new SudoChallengeError('Sudo OTP challenge not supported in browser environment', challengeId);
    }
    if (!process.stdin || !process.stdin.isTTY) {
      throw new SudoChallengeError('Sudo OTP confirmation required in a non-interactive environment', challengeId);
    }

    const readline = await import('readline');
    const rl = readline.createInterface({
      input: process.stdin,
      output: process.stderr
    });

    const otp = await new Promise((resolve) => {
      let settled = false;
      const finish = (val) => {
        if (!settled) {
          settled = true;
          resolve(val);
        }
      };
      rl.once('close', () => finish(''));
      rl.question('Enter OTP: ', (answer) => {
        rl.close();
        finish(answer.trim());
      });
    });

    if (!otp) {
      throw new Error('Operation cancelled');
    }

    // Retry with sudo headers
    const retryTimestamp = Math.floor(Date.now() / 1000);
    const retrySignature = await signRequest(secretKey, retryTimestamp, method, urlPath, body || null);

    const retryHeaders = {
      'Authorization': `Bearer ${publicKey}`,
      'X-Timestamp': retryTimestamp.toString(),
      'X-Signature': retrySignature,
      'Content-Type': 'application/json',
      'User-Agent': 'un-js/2.0',
      'X-Sudo-OTP': otp,
      'X-Sudo-Challenge': challengeId,
    };

    const retryOptions = {
      method,
      headers: retryHeaders,
      redirect: 'manual',
      signal: AbortSignal.timeout(120000),
    };

    if (['POST', 'PUT', 'PATCH', 'DELETE'].includes(method) && body) {
      retryOptions.body = body;
    }

    response = await fetch(url, retryOptions);
  }

  return readJsonResponse(response);
}

/**
 * Get path to languages cache file. [Node.js only]
 */
function getLanguagesCachePath() {
  if (!IS_NODE) return null;
  const dir = getUnsandboxDir();
  if (!dir) return null;
  return path.join(dir, 'languages.json');
}

/**
 * Load languages from cache if valid (< 1 hour old). [Node.js only]
 */
function loadLanguagesCache() {
  if (!IS_NODE || !fs) return null;
  try {
    const cachePath = getLanguagesCachePath();
    if (!cachePath || !fs.existsSync(cachePath)) {
      return null;
    }

    const stat = fs.lstatSync(cachePath);
    const ageSeconds = (Date.now() - stat.mtimeMs) / 1000;
    if (ageSeconds >= LANGUAGES_CACHE_TTL) {
      return null;
    }

    const data = JSON.parse(readPrivateNoFollow(cachePath));
    return data.languages || null;
  } catch (e) {
    return null;
  }
}

/**
 * Save languages to cache. [Node.js only]
 */
function saveLanguagesCache(languages) {
  if (!IS_NODE || !fs) return;
  try {
    const cachePath = getLanguagesCachePath();
    if (!cachePath) return;
    const data = {
      languages,
      timestamp: Math.floor(Date.now() / 1000),
    };
    writePrivateAtomic(cachePath, JSON.stringify(data, null, 2));
  } catch (e) {
    // Cache failures are non-fatal
  }
}

const OS_CHOICES = ['linux', 'freebsd'];

/**
 * Normalize a target OS ("linux" or "freebsd", case-insensitive).
 * Throws on any other value, including the empty string.
 */
function normalizeOS(value) {
  const os = String(value).toLowerCase();
  if (!OS_CHOICES.includes(os)) {
    throw new Error(`invalid os '${value}' (expected linux or freebsd)`);
  }
  return os;
}

/**
 * Add "os" to a request body only when a target OS was given, so bodies
 * stay unchanged for API versions that predate the field.
 */
function withOS(data, os) {
  if (os !== undefined && os !== null) data.os = normalizeOS(os);
  return data;
}

/**
 * Execute code synchronously (awaits until completion).
 *
 * Args:
 *   language: Programming language (e.g., "python", "javascript", "go")
 *   code: Source code to execute
 *   publicKey: Optional API key (uses credentials resolution if not provided)
 *   secretKey: Optional API secret (uses credentials resolution if not provided)
 *   opts: Optional { os: "linux" | "freebsd" } (omitted = API default, linux)
 *
 * Returns: Promise<Object> with stdout, stderr, exit code, etc.
 */
async function executeCode(language, code, publicKey, secretKey, opts = {}) {
  const data = withOS({ language, code }, opts.os);
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('POST', '/execute', publicKey, secretKey, data);

  // If we got a job_id, poll until completion
  const jobId = response.job_id;
  const status = response.status;

  const terminal = ['completed', 'failed', 'timeout', 'cancelled'];
  if (jobId && ((response.stdout === undefined && !terminal.includes(status)) ||
      ['pending', 'running', 'queued'].includes(status))) {
    return waitForJob(jobId, publicKey, secretKey);
  }

  return response;
}

/**
 * Execute code asynchronously (returns immediately with job_id).
 * opts: Optional { os: "linux" | "freebsd" } (omitted = API default, linux)
 *
 * Returns: Promise<string> (job ID)
 */
async function executeAsync(language, code, publicKey, secretKey, opts = {}) {
  const data = withOS({ language, code }, opts.os);
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('POST', '/execute/async', publicKey, secretKey, data);
  return response.job_id;
}

/**
 * Get current status/result of a job (single poll, no waiting).
 *
 * Returns: Promise<Object> (job response)
 */
async function getJob(jobId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', `/jobs/${validatePathSegment(jobId, 'jobId')}`, publicKey, secretKey);
}

/**
 * Wait for job completion with exponential backoff polling.
 *
 * Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
 * Cumulative: 300, 750, 1450, 2350, 3000, 4600, 6600ms+
 *
 * timeout: maximum wait in seconds (default 600) so polling never hangs forever.
 *
 * Returns: Promise<Object> (final job result when status is terminal)
 */
async function waitForJob(jobId, publicKey, secretKey, timeout = 600) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  if (!Number.isFinite(timeout) || timeout <= 0) timeout = 600;
  const deadline = Date.now() + timeout * 1000;
  let pollCount = 0;
  let rateLimited = 0; // consecutive HTTP 429 responses

  while (true) {
    if (Date.now() >= deadline) {
      const err = new Error(`Timeout waiting for job ${jobId} after ${timeout} seconds`);
      err.jobId = jobId;
      throw err;
    }
    // Sleep before polling
    const delayIdx = Math.min(pollCount, POLL_DELAYS_MS.length - 1);
    await new Promise((resolve) => setTimeout(resolve, POLL_DELAYS_MS[delayIdx]));
    pollCount++;

    let response;
    try {
      response = await getJob(jobId, publicKey, secretKey);
    } catch (err) {
      if (!(err instanceof RateLimitedError)) throw err;
      // Transient 429: back off (Retry-After, else exponential) & poll again, up to
      // WAIT_JOB_MAX_429_RETRIES in a row; then surface it with our job ID attached.
      rateLimited++;
      if (rateLimited > WAIT_JOB_MAX_429_RETRIES) {
        err.jobId = jobId;
        err.message += ` (job ${jobId} may still be running; poll it with getJob)`;
        throw err;
      }
      await sleep(rateLimitBackoffMs(err, rateLimited));
      continue;
    }
    rateLimited = 0;
    const status = response.status;

    if (['completed', 'failed', 'timeout', 'cancelled'].includes(status)) {
      // Merge a nested "result" object up to top level when "stdout" is absent
      if (response.stdout === undefined && response.result && typeof response.result === 'object') {
        return {
          ...response,
          ...response.result,
          status: response.status,
          job_id: response.job_id !== undefined ? response.job_id : jobId,
        };
      }
      return response;
    }

    // Still running, continue polling
  }
}

/**
 * Cancel a running job.
 *
 * Returns: Promise<Object> (cancellation confirmation)
 */
async function cancelJob(jobId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('DELETE', `/jobs/${validatePathSegment(jobId, 'jobId')}`, publicKey, secretKey);
}

/**
 * List all jobs for the authenticated account.
 *
 * Returns: Promise<Array> (list of job dicts)
 */
async function listJobs(publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('GET', '/jobs', publicKey, secretKey);
  return Array.isArray(response) ? response : (response.jobs || []);
}

/**
 * Get list of supported programming languages.
 *
 * Results are cached for 1 hour in ~/.unsandbox/languages.json
 *
 * Returns: Promise<Array> (list of language identifiers)
 */
async function getLanguages(publicKey, secretKey) {
  // Try cache first
  const cached = loadLanguagesCache();
  if (cached) {
    return cached;
  }

  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('GET', '/languages', publicKey, secretKey);
  const languages = response.languages || [];

  // Cache the result
  saveLanguagesCache(languages);
  return languages;
}

/**
 * Language detection mapping (file extension -> language).
 */
const LANGUAGE_MAP = {
  // Matches detect_language_from_extension() in clients/c/src/un.c
  py: 'python',
  js: 'javascript', mjs: 'javascript', cjs: 'javascript',
  ts: 'typescript',
  rb: 'ruby',
  php: 'php',
  pl: 'perl', pm: 'perl',
  raku: 'raku', rakumod: 'raku', p6: 'raku', pl6: 'raku',
  sh: 'bash', bash: 'bash',
  r: 'r',
  lua: 'lua',
  go: 'go',
  rs: 'rust',
  c: 'c',
  cpp: 'cpp', cc: 'cpp', cxx: 'cpp',
  java: 'java',
  kt: 'kotlin', kts: 'kotlin',
  m: 'objc',
  cs: 'csharp',
  fs: 'fsharp', fsx: 'fsharp',
  hs: 'haskell',
  ml: 'ocaml',
  clj: 'clojure',
  scm: 'scheme', ss: 'scheme',
  erl: 'erlang',
  ex: 'elixir', exs: 'elixir',
  jl: 'julia',
  d: 'd',
  nim: 'nim',
  zig: 'zig',
  v: 'v',
  cr: 'crystal',
  dart: 'dart',
  groovy: 'groovy',
  f: 'fortran', f90: 'fortran', f95: 'fortran', f03: 'fortran', f08: 'fortran',
  lisp: 'commonlisp', cl: 'commonlisp',
  lsp: 'lumbda',
  cob: 'cobol', cbl: 'cobol',
  tcl: 'tcl',
  awk: 'awk',
  pro: 'prolog', p: 'prolog',
  '4th': 'forth', forth: 'forth', fth: 'forth',
  ps1: 'powershell',
};

/**
 * Detect programming language from filename extension.
 *
 * Args:
 *   filename: Filename to detect language from (e.g., "script.py")
 *
 * Returns:
 *   Language identifier (e.g., "python") or null if unknown
 *
 * Examples:
 *   detectLanguage("hello.py")   // -> "python"
 *   detectLanguage("script.js")  // -> "javascript"
 *   detectLanguage("main.go")    // -> "go"
 *   detectLanguage("unknown")    // -> null
 */
function detectLanguage(filename) {
  if (!filename || !filename.includes('.')) {
    return null;
  }

  // Compound extensions first (case-insensitive): ".deno.ts" and
  // ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
  const lower = filename.toLowerCase();
  if (lower.endsWith('.deno.ts')) return 'deno';
  if (lower.endsWith('.dotnet.cs')) return 'dotnet';

  const ext = filename.split('.').pop().toLowerCase();
  // A dot in a directory name ("pkg.d/run") is not an extension
  if (ext.includes('/') || ext.includes('\\')) return null;
  return Object.prototype.hasOwnProperty.call(LANGUAGE_MAP, ext) ? LANGUAGE_MAP[ext] : null;
}

/**
 * Create a snapshot of a session (NEW).
 *
 * Returns: Promise<string> (snapshot ID)
 */
async function sessionSnapshot(sessionId, publicKey, secretKey, name, hot = false) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const sid = validatePathSegment(sessionId, 'sessionId');
  const data = { hot };
  if (name) {
    data.name = name;
  }

  const response = await makeRequest('POST', `/sessions/${sid}/snapshot`, publicKey, secretKey, data);
  return response.id || response.snapshot_id;
}

/**
 * Create a snapshot of a service (NEW).
 *
 * Returns: Promise<string> (snapshot ID)
 */
async function serviceSnapshot(serviceId, publicKey, secretKey, name, hot = false) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const sid = validatePathSegment(serviceId, 'serviceId');
  const data = { hot };
  if (name) {
    data.name = name;
  }

  const response = await makeRequest('POST', `/services/${sid}/snapshot`, publicKey, secretKey, data);
  return response.id || response.snapshot_id;
}

/**
 * List all snapshots.
 *
 * Returns: Promise<Array> (list of snapshot dicts)
 */
async function listSnapshots(publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('GET', '/snapshots', publicKey, secretKey);
  return response.snapshots || [];
}

/**
 * Get details of a specific snapshot.
 *
 * Args:
 *   snapshotId: Snapshot ID to get details for
 *
 * Returns: Promise<Object> (snapshot details with id, name, type, source_id, etc.)
 */
async function getSnapshot(snapshotId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', `/snapshots/${validatePathSegment(snapshotId, 'snapshotId')}`, publicKey, secretKey);
}

/**
 * Restore a snapshot.
 *
 * Returns: Promise<Object> (response with restored resource info)
 */
async function restoreSnapshot(snapshotId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/snapshots/${validatePathSegment(snapshotId, 'snapshotId')}/restore`, publicKey, secretKey, {});
}

/**
 * Delete a snapshot (NEW).
 *
 * Returns: Promise<Object> (deletion confirmation)
 */
async function deleteSnapshot(snapshotId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequestWithSudo('DELETE', `/snapshots/${validatePathSegment(snapshotId, 'snapshotId')}`, publicKey, secretKey);
}

// ============================================================================
// Session Management Functions
// ============================================================================

/**
 * List all active sessions.
 *
 * Returns: Promise<Array> (list of session objects)
 */
async function listSessions(publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('GET', '/sessions', publicKey, secretKey);
  return response.sessions || [];
}

/**
 * Get details of a specific session.
 *
 * Args:
 *   sessionId: Session ID to retrieve
 *
 * Returns: Promise<Object> (session details)
 */
async function getSession(sessionId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', `/sessions/${validatePathSegment(sessionId, 'sessionId')}`, publicKey, secretKey);
}

/**
 * Create a new interactive session.
 *
 * Args:
 *   language: Optional programming language/shell (default: "bash")
 *   opts: Optional settings:
 *     - networkMode: "zerotrust" (default) or "semitrusted"
 *     - shell: Shell to use (e.g., "python3", "bash")
 *     - multiplexer: "tmux", "screen", or null
 *     - vcpu: Number of vCPUs (1-8)
 *     - ttl: Time-to-live in seconds
 *     - os: Target OS, "linux" or "freebsd" (omitted = API default, linux)
 *
 * Returns: Promise<Object> (session info with session_id, container_name)
 */
async function createSession(language, opts = {}, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const data = {
    network_mode: opts.networkMode || 'zerotrust',
    ttl: opts.ttl || 3600,
  };
  if (language) data.shell = language;
  if (opts.shell) data.shell = opts.shell;
  if (opts.multiplexer) data.multiplexer = opts.multiplexer;
  if (opts.vcpu && opts.vcpu > 1) data.vcpu = opts.vcpu;
  if (opts.audit) data.audit = true;
  if (opts.inputFiles && opts.inputFiles.length > 0) data.input_files = opts.inputFiles;
  withOS(data, opts.os);

  return makeRequest('POST', '/sessions', publicKey, secretKey, data);
}

/**
 * Delete/terminate a session.
 *
 * Args:
 *   sessionId: Session ID to terminate
 *
 * Returns: Promise<Object> (deletion confirmation)
 */
async function deleteSession(sessionId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('DELETE', `/sessions/${validatePathSegment(sessionId, 'sessionId')}`, publicKey, secretKey);
}

/**
 * Freeze a session (pause execution, preserve state).
 *
 * Args:
 *   sessionId: Session ID to freeze
 *
 * Returns: Promise<Object> (freeze confirmation)
 */
async function freezeSession(sessionId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/sessions/${validatePathSegment(sessionId, 'sessionId')}/freeze`, publicKey, secretKey, {});
}

/**
 * Unfreeze a session (resume execution).
 *
 * Args:
 *   sessionId: Session ID to unfreeze
 *
 * Returns: Promise<Object> (unfreeze confirmation)
 */
async function unfreezeSession(sessionId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/sessions/${validatePathSegment(sessionId, 'sessionId')}/unfreeze`, publicKey, secretKey, {});
}

/**
 * Boost a session's resources (increase vCPU, memory).
 *
 * Args:
 *   sessionId: Session ID to boost
 *   vcpu: Number of vCPUs (default: 2)
 *
 * Returns: Promise<Object> (boost confirmation)
 */
async function boostSession(sessionId, vcpu = 2, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/sessions/${validatePathSegment(sessionId, 'sessionId')}/boost`, publicKey, secretKey, { vcpu });
}

/**
 * Unboost a session (return to base resources).
 *
 * Args:
 *   sessionId: Session ID to unboost
 *
 * Returns: Promise<Object> (unboost confirmation)
 */
async function unboostSession(sessionId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/sessions/${validatePathSegment(sessionId, 'sessionId')}/unboost`, publicKey, secretKey, {});
}

/**
 * Execute a shell command in a session.
 *
 * Note: This initiates a WebSocket connection for interactive shell.
 * For simple command execution, this sends the command via the shell endpoint.
 *
 * Args:
 *   sessionId: Session ID
 *   command: Command to execute
 *
 * Returns: Promise<Object> (command result)
 */
async function shellSession(sessionId, command, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('POST', `/sessions/${validatePathSegment(sessionId, 'sessionId')}/execute`, publicKey, secretKey, {
    language: 'bash',
    code: command,
  });

  // If we got a job_id without inline output (or non-terminal status), poll until completion
  const jobId = response && response.job_id;
  const status = response && response.status;
  const terminal = ['completed', 'failed', 'timeout', 'cancelled'];
  if (jobId && (
    (response.stdout === undefined && response.output === undefined && !terminal.includes(status)) ||
    ['pending', 'running', 'queued'].includes(status)
  )) {
    validatePathSegment(jobId, 'jobId');
    return waitForJob(jobId, publicKey, secretKey);
  }

  return response;
}

// ============================================================================
// Service Management Functions
// ============================================================================

/**
 * List all services.
 *
 * Returns: Promise<Array> (list of service objects)
 */
async function listServices(publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('GET', '/services', publicKey, secretKey);
  return response.services || [];
}

/**
 * Create a new service (persistent container).
 *
 * Args:
 *   name: Service name
 *   ports: Array of port numbers to expose (e.g., [80, 443])
 *   bootstrap: Bootstrap script content or URL
 *   opts: Optional settings:
 *     - networkMode: "zerotrust" or "semitrusted"
 *     - vcpu: Number of vCPUs (1-8)
 *     - domains: Array of custom domains
 *     - serviceType: Service type for SRV records (minecraft, mumble, etc.)
 *     - unfreezeOnDemand: If true, frozen services wake automatically on HTTP traffic
 *     - inputFiles: Array of {filename, content} objects (content is base64-encoded)
 *     - os: Target OS, "linux" or "freebsd" (omitted = API default, linux)
 *
 * Returns: Promise<Object> (service info with service_id)
 */
async function createService(name, ports, bootstrap, opts = {}, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const data = {};
  if (name) data.name = name;
  if (ports && ports.length > 0) data.ports = ports;
  if (bootstrap) {
    // If bootstrap starts with http, treat as URL, otherwise as content
    if (bootstrap.startsWith('http://') || bootstrap.startsWith('https://')) {
      data.bootstrap = bootstrap;
    } else {
      data.bootstrap_content = bootstrap;
    }
  }
  if (opts.networkMode) data.network_mode = opts.networkMode;
  if (opts.vcpu && opts.vcpu > 1) data.vcpu = opts.vcpu;
  if (opts.domains) data.custom_domains = opts.domains;
  if (opts.serviceType) data.service_type = opts.serviceType;
  if (opts.unfreezeOnDemand) data.unfreeze_on_demand = true;
  if (opts.inputFiles && opts.inputFiles.length > 0) data.input_files = opts.inputFiles;
  withOS(data, opts.os);

  return makeRequest('POST', '/services', publicKey, secretKey, data);
}

/**
 * Get details of a specific service.
 *
 * Args:
 *   serviceId: Service ID to retrieve
 *
 * Returns: Promise<Object> (service details)
 */
async function getService(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', `/services/${validatePathSegment(serviceId, 'serviceId')}`, publicKey, secretKey);
}

/**
 * Update a service (resize vCPU/memory).
 *
 * Args:
 *   serviceId: Service ID to update
 *   opts: Update options:
 *     - vcpu: New vCPU count (1-8)
 *
 * Returns: Promise<Object> (update confirmation)
 */
async function updateService(serviceId, opts = {}, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const data = {};
  if (opts.vcpu) data.vcpu = opts.vcpu;
  return makeRequest('PATCH', `/services/${validatePathSegment(serviceId, 'serviceId')}`, publicKey, secretKey, data);
}

/**
 * Delete/destroy a service.
 *
 * Args:
 *   serviceId: Service ID to destroy
 *
 * Returns: Promise<Object> (deletion confirmation)
 */
async function deleteService(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequestWithSudo('DELETE', `/services/${validatePathSegment(serviceId, 'serviceId')}`, publicKey, secretKey);
}

/**
 * Freeze a service (stop container, preserve disk).
 *
 * Args:
 *   serviceId: Service ID to freeze
 *
 * Returns: Promise<Object> (freeze confirmation)
 */
async function freezeService(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/services/${validatePathSegment(serviceId, 'serviceId')}/freeze`, publicKey, secretKey, {});
}

/**
 * Unfreeze a service (restart container).
 *
 * Args:
 *   serviceId: Service ID to unfreeze
 *
 * Returns: Promise<Object> (unfreeze confirmation)
 */
async function unfreezeService(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/services/${validatePathSegment(serviceId, 'serviceId')}/unfreeze`, publicKey, secretKey, {});
}

/**
 * Lock a service to prevent deletion.
 *
 * Args:
 *   serviceId: Service ID to lock
 *
 * Returns: Promise<Object> (lock confirmation)
 */
async function lockService(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/services/${validatePathSegment(serviceId, 'serviceId')}/lock`, publicKey, secretKey, {});
}

/**
 * Unlock a service to allow deletion.
 *
 * Args:
 *   serviceId: Service ID to unlock
 *
 * Returns: Promise<Object> (unlock confirmation)
 */
async function unlockService(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequestWithSudo('POST', `/services/${validatePathSegment(serviceId, 'serviceId')}/unlock`, publicKey, secretKey, {});
}

/**
 * Set unfreeze-on-demand for a service.
 *
 * When enabled, frozen services will automatically wake when HTTP traffic arrives.
 *
 * Args:
 *   serviceId: Service ID to update
 *   enabled: true to enable, false to disable
 *
 * Returns: Promise<Object> (update confirmation)
 */
async function setUnfreezeOnDemand(serviceId, enabled, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('PATCH', `/services/${validatePathSegment(serviceId, 'serviceId')}`, publicKey, secretKey, { unfreeze_on_demand: enabled });
}

/**
 * Set show-freeze-page for a service.
 *
 * When enabled, frozen services will show a "frozen" page to visitors instead of an error.
 *
 * Args:
 *   serviceId: Service ID to update
 *   enabled: true to enable, false to disable
 *
 * Returns: Promise<Object> (update confirmation)
 */
async function setShowFreezePage(serviceId, enabled, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('PATCH', `/services/${validatePathSegment(serviceId, 'serviceId')}`, publicKey, secretKey, { show_freeze_page: enabled });
}

/**
 * Get service logs.
 *
 * Args:
 *   serviceId: Service ID
 *   all: If true, get all logs; if false, get last ~9000 lines (default: false)
 *
 * Returns: Promise<Object> (log data)
 */
async function getServiceLogs(serviceId, all = false, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const path = all ? `/services/${validatePathSegment(serviceId, 'serviceId')}/logs?all=true` : `/services/${validatePathSegment(serviceId, 'serviceId')}/logs`;
  return makeRequest('GET', path, publicKey, secretKey);
}

/**
 * Get service environment vault status.
 *
 * Args:
 *   serviceId: Service ID
 *
 * Returns: Promise<Object> (vault status with has_vault, count, updated_at)
 */
async function getServiceEnv(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', `/services/${validatePathSegment(serviceId, 'serviceId')}/env`, publicKey, secretKey);
}

/**
 * Set service environment vault.
 *
 * Args:
 *   serviceId: Service ID
 *   env: Environment content as string (KEY=VALUE format, newline separated)
 *        or object { KEY: "value", KEY2: "value2" }
 *
 * Returns: Promise<Object> (set confirmation)
 */
async function setServiceEnv(serviceId, env, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  // Convert object to KEY=VALUE format if needed
  let envContent = env;
  if (typeof env === 'object' && !Array.isArray(env)) {
    envContent = Object.entries(env)
      .map(([key, value]) => `${key}=${value}`)
      .join('\n');
  }
  // PUT /services/{id}/env takes a raw .env body as text/plain
  return makeRequest('PUT', `/services/${validatePathSegment(serviceId, 'serviceId')}/env`, publicKey, secretKey, String(envContent));
}

/**
 * Delete service environment vault.
 *
 * Args:
 *   serviceId: Service ID
 *   keys: Optional array of specific keys to delete (deletes all if not specified)
 *
 * Returns: Promise<Object> (deletion confirmation)
 */
async function deleteServiceEnv(serviceId, keys = null, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const data = keys ? { keys } : {};
  return makeRequest('DELETE', `/services/${validatePathSegment(serviceId, 'serviceId')}/env`, publicKey, secretKey, data);
}

/**
 * Export service environment vault.
 *
 * Args:
 *   serviceId: Service ID
 *
 * Returns: Promise<Object> (exported environment data)
 */
async function exportServiceEnv(serviceId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/services/${validatePathSegment(serviceId, 'serviceId')}/env/export`, publicKey, secretKey, {});
}

/**
 * Redeploy a service with new bootstrap script.
 *
 * Args:
 *   serviceId: Service ID to redeploy
 *   bootstrap: Optional new bootstrap script content or URL
 *   inputFiles: Optional array of {filename, content} objects (content is base64-encoded)
 *
 * Returns: Promise<Object> (redeploy confirmation)
 */
async function redeployService(serviceId, bootstrap = null, inputFiles = null, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const data = {};
  if (bootstrap) {
    if (bootstrap.startsWith('http://') || bootstrap.startsWith('https://')) {
      data.bootstrap = bootstrap;
    } else {
      data.bootstrap_content = bootstrap;
    }
  }
  if (inputFiles && inputFiles.length > 0) data.input_files = inputFiles;
  return makeRequest('POST', `/services/${validatePathSegment(serviceId, 'serviceId')}/redeploy`, publicKey, secretKey, data);
}

/**
 * Execute a command in a running service container.
 *
 * Args:
 *   serviceId: Service ID
 *   command: Command to execute
 *   timeout: Optional timeout in milliseconds (default: 30000)
 *
 * Returns: Promise<Object> (execution result with stdout, stderr, exit_code)
 */
async function executeInService(serviceId, command, timeout = 30000, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('POST', `/services/${validatePathSegment(serviceId, 'serviceId')}/execute`, publicKey, secretKey, {
    command,
    timeout,
  });

  // If we got a job_id, poll until completion
  const jobId = response.job_id;
  if (jobId) {
    return waitForJob(jobId, publicKey, secretKey);
  }

  return response;
}

/**
 * Resize a service's vCPU allocation.
 *
 * Args:
 *   serviceId: Service ID to resize
 *   vcpu: Number of vCPUs (1-8 typically)
 *
 * Returns: Promise<Object> (updated service info)
 */
async function resizeService(serviceId, vcpu, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('PATCH', `/services/${validatePathSegment(serviceId, 'serviceId')}`, publicKey, secretKey, { vcpu });
}

/**
 * Update a service's custom domains (PUT /services/{id}/domains).
 *
 * @param {string} serviceId - Service ID
 * @param {string[]} domains - Domain names
 * @param {string} [action='custom_domains'] - 'custom_domains' (replace), 'add', or 'remove'
 * Returns: Promise<Object>
 */
async function updateServiceDomains(serviceId, domains, action = 'custom_domains', publicKey, secretKey) {
  const key = action || 'custom_domains';
  if (key !== 'custom_domains' && key !== 'add' && key !== 'remove') {
    throw new Error('action must be custom_domains, add, or remove');
  }
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('PUT', `/services/${validatePathSegment(serviceId, 'serviceId')}/domains`, publicKey, secretKey, {
    [key]: Array.isArray(domains) ? domains : [],
  });
}

// ============================================================================
// Service Fork & Cron (parity with un.c / un.h)
// ============================================================================

/** Ports as an array of ints from an array or a comma-separated string. */
function forkPorts(ports) {
  let items;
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
    let n;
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

/** Body for POST /services/{id}/fork carrying only the fields given. */
function buildForkBody(opts = {}) {
  const body = {};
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

/** Validate max_unattended as an integer in 1..100 and attach to body when given. */
function withMaxUnattended(body, maxUnattended) {
  if (maxUnattended === undefined || maxUnattended === null) {
    return body;
  }
  if (typeof maxUnattended === 'boolean') {
    throw new Error('max_unattended must be an integer between 1 and 100');
  }
  let parsed;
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
  body.max_unattended = parsed;
  return body;
}

/**
 * Body for PUT /services/{id}/cron. schedule may be an array of
 * {schedule, command} entries instead of a single schedule string.
 */
function buildCronSetBody(schedule, command, maxUnattended) {
  let entries;
  if (Array.isArray(schedule)) {
    entries = schedule.map((e) => {
      if (!e || typeof e.schedule !== 'string' || !e.schedule.trim()
          || typeof e.command !== 'string' || !e.command.trim()) {
        throw new Error('Schedule and command are required');
      }
      return { schedule: e.schedule, command: e.command };
    });
    if (entries.length === 0) throw new Error('Schedule and command are required');
  } else {
    if (typeof schedule !== 'string' || !schedule.trim()
        || typeof command !== 'string' || !command.trim()) {
      throw new Error('Schedule and command are required');
    }
    entries = [{ schedule, command }];
  }
  return withMaxUnattended({ entries }, maxUnattended);
}

/**
 * Fork a running service into a new service (POST /services/{id}/fork).
 *
 * Args:
 *   serviceId: Service ID to fork
 *   opts: { name, ports (array of ints or "80,443"), vcpu, network, start (false = don't start) }
 *
 * Returns: Promise<Object> (new service: id, forked_from, fork_ms, ...)
 */
async function serviceFork(serviceId, opts = {}, publicKey, secretKey) {
  const sid = validatePathSegment(serviceId, 'serviceId');
  const body = buildForkBody(opts || {});
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/services/${sid}/fork`, publicKey, secretKey, body);
}

/** Get a service's cron entries (GET /services/{id}/cron). */
async function serviceCronGet(serviceId, publicKey, secretKey) {
  const sid = validatePathSegment(serviceId, 'serviceId');
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', `/services/${sid}/cron`, publicKey, secretKey);
}

/**
 * Set a service's cron entries (PUT /services/{id}/cron).
 * Body: {"entries": [{"schedule", "command"}]} plus "max_unattended" when given.
 * schedule may be an array of {schedule, command} entries (command then ignored).
 */
async function serviceCronSet(serviceId, schedule, command, maxUnattended = null, publicKey, secretKey) {
  const sid = validatePathSegment(serviceId, 'serviceId');
  const body = buildCronSetBody(schedule, command, maxUnattended);
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('PUT', `/services/${sid}/cron`, publicKey, secretKey, body);
}

/** Load cron entries from /etc/crontabs/root in the service (PUT {"sync_crontab": true}). */
async function serviceCronSync(serviceId, maxUnattended = null, publicKey, secretKey) {
  const sid = validatePathSegment(serviceId, 'serviceId');
  const body = withMaxUnattended({ sync_crontab: true }, maxUnattended);
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('PUT', `/services/${sid}/cron`, publicKey, secretKey, body);
}

/** Remove all of a service's cron entries (DELETE /services/{id}/cron). */
async function serviceCronClear(serviceId, publicKey, secretKey) {
  const sid = validatePathSegment(serviceId, 'serviceId');
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('DELETE', `/services/${sid}/cron`, publicKey, secretKey);
}

// ============================================================================
// Additional Snapshot Functions
// ============================================================================

/**
 * Lock a snapshot to prevent deletion.
 *
 * Args:
 *   snapshotId: Snapshot ID to lock
 *
 * Returns: Promise<Object> (lock confirmation)
 */
async function lockSnapshot(snapshotId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/snapshots/${validatePathSegment(snapshotId, 'snapshotId')}/lock`, publicKey, secretKey, {});
}

/**
 * Unlock a snapshot to allow deletion.
 *
 * Args:
 *   snapshotId: Snapshot ID to unlock
 *
 * Returns: Promise<Object> (unlock confirmation)
 */
async function unlockSnapshot(snapshotId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequestWithSudo('POST', `/snapshots/${validatePathSegment(snapshotId, 'snapshotId')}/unlock`, publicKey, secretKey, {});
}

/**
 * Clone a snapshot to create a new session or service.
 *
 * Args:
 *   snapshotId: Snapshot ID to clone
 *   name: Name for the new resource
 *   opts: Optional settings:
 *     - type: "session" or "service" (default: inferred from snapshot)
 *     - shell: Shell for session clones
 *     - ports: Ports array for service clones
 *
 * Returns: Promise<Object> (clone result with new session_id or service_id)
 */
async function cloneSnapshot(snapshotId, name, opts = {}, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const data = {};
  if (name) data.name = name;
  if (opts.type) data.type = opts.type;
  if (opts.shell) data.shell = opts.shell;
  if (opts.ports) data.ports = opts.ports;
  return makeRequest('POST', `/snapshots/${validatePathSegment(snapshotId, 'snapshotId')}/clone`, publicKey, secretKey, data);
}

// ============================================================================
// Images API (LXD Container Images)
// ============================================================================

/**
 * Publish an LXD container image from a session or service.
 *
 * Args:
 *   sourceType: Source type - "session" or "service"
 *   sourceId: Session ID or Service ID to publish from
 *   options: Optional settings:
 *     - name: Image name/alias
 *     - description: Image description
 *     - publicKey: API public key
 *     - secretKey: API secret key
 *
 * Returns: Promise<Object> (image info with image_id, fingerprint, etc.)
 */
async function imagePublish(sourceType, sourceId, options = {}) {
  const { name, description, publicKey, secretKey } = options;
  const [pk, sk] = resolveCredentials(publicKey, secretKey);

  const data = {
    source_type: sourceType,
    source_id: sourceId,
  };
  if (name) data.name = name;
  if (description) data.description = description;

  return makeRequest('POST', '/images', pk, sk, data);
}

/**
 * List LXD container images.
 *
 * Args:
 *   filterType: Optional filter - "owned", "shared", "public", or null for all accessible
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Array> (list of image objects)
 */
async function listImages(filterType, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const path = filterType ? `/images/${validatePathSegment(filterType, 'filterType')}` : '/images';
  const response = await makeRequest('GET', path, publicKey, secretKey);
  return response.images || [];
}

/**
 * List images owned by this API key (GET /images/owned).
 *
 * Returns: Promise<Array> (list of image objects)
 */
async function listOwnedImages(publicKey, secretKey) {
  return listImages('owned', publicKey, secretKey);
}

/**
 * List images shared with this API key (GET /images/shared).
 *
 * Returns: Promise<Array> (list of image objects)
 */
async function listSharedImages(publicKey, secretKey) {
  return listImages('shared', publicKey, secretKey);
}

/**
 * List images marked public (GET /images/public).
 *
 * Returns: Promise<Array> (list of image objects)
 */
async function listPublicImages(publicKey, secretKey) {
  return listImages('public', publicKey, secretKey);
}

/**
 * Get details of a specific image.
 *
 * Args:
 *   imageId: Image ID to retrieve
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (image details)
 */
async function getImage(imageId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', `/images/${validatePathSegment(imageId, 'imageId')}`, publicKey, secretKey);
}

/**
 * Delete an image.
 *
 * Args:
 *   imageId: Image ID to delete
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (deletion confirmation)
 */
async function deleteImage(imageId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequestWithSudo('DELETE', `/images/${validatePathSegment(imageId, 'imageId')}`, publicKey, secretKey);
}

/**
 * Lock an image to prevent deletion.
 *
 * Args:
 *   imageId: Image ID to lock
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (lock confirmation)
 */
async function lockImage(imageId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/images/${validatePathSegment(imageId, 'imageId')}/lock`, publicKey, secretKey, {});
}

/**
 * Unlock an image to allow deletion.
 *
 * Args:
 *   imageId: Image ID to unlock
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (unlock confirmation)
 */
async function unlockImage(imageId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequestWithSudo('POST', `/images/${validatePathSegment(imageId, 'imageId')}/unlock`, publicKey, secretKey, {});
}

/**
 * Set image visibility (public/private).
 *
 * Args:
 *   imageId: Image ID to update
 *   visibility: "public" or "private"
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (visibility update confirmation)
 */
async function setImageVisibility(imageId, visibility, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/images/${validatePathSegment(imageId, 'imageId')}/visibility`, publicKey, secretKey, { visibility });
}

/**
 * Grant access to an image for another API key (share with trusted user).
 *
 * Args:
 *   imageId: Image ID to share
 *   trustedApiKey: Public key of the user to grant access to
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (grant confirmation)
 */
async function grantImageAccess(imageId, trustedApiKey, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/images/${validatePathSegment(imageId, 'imageId')}/grant`, publicKey, secretKey, { api_key: trustedApiKey });
}

/**
 * Revoke access to an image for another API key.
 *
 * Args:
 *   imageId: Image ID to revoke access from
 *   trustedApiKey: Public key of the user to revoke access from
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (revoke confirmation)
 */
async function revokeImageAccess(imageId, trustedApiKey, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('POST', `/images/${validatePathSegment(imageId, 'imageId')}/revoke`, publicKey, secretKey, { api_key: trustedApiKey });
}

/**
 * List users who have been granted access to an image.
 *
 * Args:
 *   imageId: Image ID to list trusted users for
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Array> (list of trusted API keys)
 */
async function listImageTrusted(imageId, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await makeRequest('GET', `/images/${validatePathSegment(imageId, 'imageId')}/trusted`, publicKey, secretKey);
  return response.trusted_keys || response.trusted || [];
}

/**
 * Transfer ownership of an image to another API key.
 *
 * Args:
 *   imageId: Image ID to transfer
 *   toApiKey: Public key of the new owner
 *   publicKey: API public key
 *   secretKey: API secret key
 *
 * Returns: Promise<Object> (transfer confirmation)
 */
async function transferImage(imageId, toApiKey, publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequestWithSudo('POST', `/images/${validatePathSegment(imageId, 'imageId')}/transfer`, publicKey, secretKey, { to_api_key: toApiKey });
}

/**
 * Spawn a new session or service from an image.
 *
 * Args:
 *   imageId: Image ID to spawn from
 *   options: Spawn options:
 *     - type: "session" or "service" (default: "session")
 *     - name: Name for the new resource
 *     - shell: Shell for session (e.g., "bash", "python3")
 *     - ports: Ports array for service
 *     - networkMode: "zerotrust" or "semitrusted"
 *     - vcpu: Number of vCPUs (1-8)
 *     - publicKey: API public key
 *     - secretKey: API secret key
 *
 * Returns: Promise<Object> (spawn result with session_id or service_id)
 */
async function spawnFromImage(imageId, options = {}) {
  const { type, name, shell, ports, networkMode, vcpu, publicKey, secretKey } = options;
  const [pk, sk] = resolveCredentials(publicKey, secretKey);

  const data = {};
  if (type) data.type = type;
  if (name) data.name = name;
  if (shell) data.shell = shell;
  if (ports) data.ports = ports;
  if (networkMode) data.network_mode = networkMode;
  if (vcpu) data.vcpu = vcpu;

  return makeRequest('POST', `/images/${validatePathSegment(imageId, 'imageId')}/spawn`, pk, sk, data);
}

/**
 * Clone an image to create a copy owned by the caller.
 *
 * Args:
 *   imageId: Image ID to clone
 *   options: Clone options:
 *     - name: Name for the cloned image
 *     - description: Description for the cloned image
 *     - publicKey: API public key
 *     - secretKey: API secret key
 *
 * Returns: Promise<Object> (clone result with new image_id)
 */
async function cloneImage(imageId, options = {}) {
  const { name, description, publicKey, secretKey } = options;
  const [pk, sk] = resolveCredentials(publicKey, secretKey);

  const data = {};
  if (name) data.name = name;
  if (description) data.description = description;

  return makeRequest('POST', `/images/${validatePathSegment(imageId, 'imageId')}/clone`, pk, sk, data);
}

// ============================================================================
// Key Validation
// ============================================================================

/**
 * Validate API keys.
 *
 * Returns: Promise<Object> (validation result with valid, tier, expires_at, etc.)
 */
async function validateKeys(publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  // Note: This endpoint is on the portal (unsandbox.com), not the API
  // For SDK purposes, we'll call the API endpoint if available
  return makeRequest('POST', '/keys/validate', publicKey, secretKey, null);
}

// ============================================================================
// Key Self, Buy Credit & Invoices (parity with un.c)
// ============================================================================

/** Coins POST {portal}/api/invoices accepts, with each one's minimum in USD. */
const INVOICE_COIN_MINIMUMS = Object.freeze({ CARD: 20, BTC: 20, LTC: 10, XMR: 10, DOGE: 10 });
const INVOICE_MAX_USD = 1000000;

/**
 * Portal base: explicit arg, else UNSANDBOX_PORTAL_URL, else https://unsandbox.com.
 * Must be http(s)://; trailing slashes stripped.
 */
function portalBaseUrl(portalBase) {
  const base = portalBase || (IS_NODE && process.env.UNSANDBOX_PORTAL_URL) || 'https://unsandbox.com';
  if (typeof base !== 'string' || !/^https?:\/\//.test(base) || /[\x00-\x20\x7f'"<>]/.test(base)) {
    throw new Error(`Invalid portal URL: ${JSON.stringify(base)} (must start with http:// or https://)`);
  }
  return base.replace(/\/+$/, '');
}

/** Percent-encode everything but RFC 3986 unreserved characters (matches un.c). */
function percentEncode(value) {
  return encodeURIComponent(String(value)).replace(/[!'()*]/g, (c) => '%' + c.charCodeAt(0).toString(16).toUpperCase());
}

/**
 * Build the portal buy-credit URL for a public key (pure helper, no network).
 *
 * Returns "{portalBase}/buy-credit?key={percent-encoded key}", or
 * "{portalBase}/buy-credit" when publicKey is empty.
 */
function buyCreditUrl(publicKey, portalBase) {
  const base = portalBaseUrl(portalBase);
  if (!publicKey) return `${base}/buy-credit`;
  return `${base}/buy-credit?key=${percentEncode(publicKey)}`;
}

/**
 * Get our key's account details (GET /keys/self, HMAC-signed).
 *
 * Returns: Promise<Object> (paid, billing, balance_usd, concurrency_max, features,
 *          free_allowance, buy_credit_url, fund, ...)
 */
async function keysSelf(publicKey, secretKey) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  return makeRequest('GET', '/keys/self', publicKey, secretKey);
}

/** Validate an invoice request and build its body (throws on bad coin/amount/key). */
function buildInvoiceBody(amountUsd, paymentMethod, publicKey) {
  const coin = String(paymentMethod || 'CARD').trim().toUpperCase();
  const minUsd = Object.prototype.hasOwnProperty.call(INVOICE_COIN_MINIMUMS, coin) ? INVOICE_COIN_MINIMUMS[coin] : 0;
  if (!minUsd) {
    throw new Error(`paymentMethod must be one of CARD, LTC, XMR, DOGE, BTC (got ${JSON.stringify(paymentMethod)})`);
  }
  let amount = amountUsd;
  if (typeof amount === 'string' && /^\d+$/.test(amount.trim())) amount = parseInt(amount.trim(), 10);
  if (typeof amount !== 'number' || !Number.isInteger(amount) || amount <= 0 || amount > INVOICE_MAX_USD) {
    throw new Error(`amountUsd must be a positive whole USD amount (got ${JSON.stringify(amountUsd)})`);
  }
  if (amount < minUsd) {
    throw new Error(`minimum purchase with ${coin} is $${minUsd} (got $${amount})`);
  }
  if (coin === 'CARD' && !publicKey) {
    throw new Error('paymentMethod CARD needs a public key to credit');
  }
  const body = { amount_usd: amount, payment_method: coin };
  if (publicKey) body.public_key = publicKey;
  return body;
}

/**
 * Create a credit invoice: POST {portalBase}/api/invoices (portal host, no HMAC;
 * the public key only names whose credit to fund, the secret key is never sent).
 *
 * Args:
 *   amountUsd: Whole USD amount (min $20 CARD/BTC, $10 LTC/XMR/DOGE)
 *   paymentMethod: CARD (default), BTC, LTC, XMR or DOGE (case-insensitive)
 *   publicKey: Key to credit; defaults to the resolved public key when available (required for CARD)
 *   portalBase: Portal URL; defaults to UNSANDBOX_PORTAL_URL, else https://unsandbox.com
 *
 * Returns: Promise<Object> (id/invoice_id, checkout_url or payment_address, status_url, handoff_message, ...)
 */
async function createInvoice(amountUsd, paymentMethod = 'CARD', publicKey = null, portalBase = null) {
  const base = portalBaseUrl(portalBase);
  let pk = publicKey;
  if (!pk) {
    try {
      [pk] = resolveCredentials();
    } catch (e) {
      pk = (IS_NODE && process.env.UNSANDBOX_PUBLIC_KEY) || null;
    }
  }
  const body = buildInvoiceBody(amountUsd, paymentMethod, pk);
  const response = await fetch(`${base}/api/invoices`, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', 'Accept': 'application/json' },
    body: JSON.stringify(body),
    redirect: 'manual',
    signal: AbortSignal.timeout(60000),
  });
  return readJsonResponse(response);
}

// ============================================================================
// Image Generation
// ============================================================================


// ============================================================================
// PaaS Logs Functions
// ============================================================================

let _lastError = null;

// Platform logs live on the portal (RequireLogAccess, partner keys), not the API host:
// GET {PORTAL_BASE}/logs/{api|portal|pool/NODE|all}[/stream]. HMAC signs the path only.

function logsPath(source, stream = false) {
  const raw = (source === null || source === undefined || source === '') ? 'all' : source;
  if (typeof raw !== 'string') {
    throw new Error(`Invalid log source: ${JSON.stringify(source)}`);
  }
  let normalized;
  if (raw === 'all' || raw === 'api' || raw === 'portal') {
    normalized = raw;
  } else if (raw.startsWith('pool/')) {
    const node = validatePathSegment(raw.slice(5), 'pool node');
    normalized = `pool/${node}`;
  } else {
    throw new Error(`Invalid log source: ${JSON.stringify(source)}`);
  }
  return `/logs/${normalized}${stream ? '/stream' : ''}`;
}

function logsQuery(params) {
  const enc = (v) => encodeURIComponent(String(v)).replace(/[!'()*]/g, (c) => '%' + c.charCodeAt(0).toString(16).toUpperCase());
  const parts = Object.entries(params)
    .filter(([, v]) => v !== null && v !== undefined && v !== '')
    .map(([k, v]) => `${k}=${enc(v)}`);
  return parts.length ? `?${parts.join('&')}` : '';
}

const STREAM_CONNECT_TIMEOUT_MS = 30000;
const STREAM_IDLE_TIMEOUT_MS = 120000;

/**
 * Signed GET to the portal; resolves to the fetch Response (caller checks status).
 *
 * In stream mode our request is aborted when response headers take longer than
 * 30s, or when our body goes quiet for 120s (sseEntries re-arms our idle timer
 * on every chunk) so a half-open connection reconnects instead of hanging.
 */
async function portalLogsGet(urlPath, query, publicKey, secretKey, stream = false) {
  const timestamp = Math.floor(Date.now() / 1000);
  const headers = {
    'Authorization': `Bearer ${publicKey}`,
    'X-Timestamp': timestamp.toString(),
    'X-Signature': await signRequest(secretKey, timestamp, 'GET', urlPath, null),
    'User-Agent': 'un-js/2.0',
  };
  if (stream) headers['Accept'] = 'text/event-stream';
  const options = { method: 'GET', headers, redirect: 'manual' };
  if (!stream) {
    options.signal = AbortSignal.timeout(120000);
    return fetch(`${PORTAL_BASE}${urlPath}${query}`, options);
  }
  const controller = new AbortController();
  options.signal = controller.signal;
  let timer = null;
  const arm = (ms, why) => {
    if (timer) clearTimeout(timer);
    timer = setTimeout(() => controller.abort(new Error(why)), ms);
    if (timer && typeof timer.unref === 'function') timer.unref();
  };
  const clear = () => {
    if (timer) clearTimeout(timer);
    timer = null;
  };
  arm(STREAM_CONNECT_TIMEOUT_MS, 'stream connect timeout');
  let response;
  try {
    response = await fetch(`${PORTAL_BASE}${urlPath}${query}`, options);
  } catch (e) {
    clear();
    throw e;
  }
  arm(STREAM_IDLE_TIMEOUT_MS, 'stream idle timeout');
  response.unTouchIdle = () => arm(STREAM_IDLE_TIMEOUT_MS, 'stream idle timeout');
  response.unClearIdle = clear;
  return response;
}

/**
 * Fetch batch logs from the portal (partner log access).
 *
 * Args:
 *   source: Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
 *   lines: Number of lines to fetch (1-10000)
 *   since: Time window - "1m", "5m", "1h", "1d"
 *   grep: Optional filter pattern
 *   publicKey: API public key
 *   secretKey: API secret key
 *   level: Optional minimum level (debug, info, notice, warning, err, crit)
 *
 * Returns: Promise<Object> ({source, lines:[...]} or, for "all", {sources, lines:[{source,line}]})
 */
async function logsFetch(source = 'all', lines = 100, since = '5m', grep = null, publicKey, secretKey, level = null) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const n = Math.max(1, Math.min(10000, parseInt(lines, 10) || 1));
  const response = await portalLogsGet(logsPath(source), logsQuery({ lines: n, since, grep, level }), publicKey, secretKey);
  if (!response.ok) {
    const text = await response.text();
    throw new Error(`HTTP ${response.status}: ${text}`);
  }
  return response.json();
}

/** Yield {source, line} per SSE data event from a fetch Response body; comments yield nothing. */
async function* sseEntries(response) {
  const decoder = new TextDecoder();
  let buf = '';
  try {
    for await (const chunk of response.body) {
      if (typeof response.unTouchIdle === 'function') response.unTouchIdle();
      buf += decoder.decode(chunk, { stream: true });
      let idx;
      while ((idx = buf.indexOf('\n')) >= 0) {
        const line = buf.slice(0, idx).replace(/\r$/, '');
        buf = buf.slice(idx + 1);
        if (!line.startsWith('data: ')) continue;
        const data = line.substring(6);
        if (data === ':keepalive') continue;
        let entry;
        try { entry = JSON.parse(data); } catch (e) { yield { source: null, line: data }; continue; }
        if (entry && typeof entry === 'object') {
          if ('line' in entry) yield { source: entry.source ?? null, line: entry.line };
        } else {
          yield { source: null, line: data };
        }
      }
    }
  } finally {
    if (typeof response.unClearIdle === 'function') response.unClearIdle();
  }
}

/**
 * Stream logs from the portal via Server-Sent Events (one connection).
 *
 * Args:
 *   source: Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
 *   grep: Optional filter pattern
 *   callback: Function called for each log line (signature: callback(source, line))
 *   publicKey: API public key
 *   secretKey: API secret key
 *   level: Optional minimum level
 *
 * Returns: Promise<void> (blocks until interrupted or server closes)
 */
async function logsStream(source = 'all', grep = null, callback = null, publicKey, secretKey, level = null) {
  [publicKey, secretKey] = resolveCredentials(publicKey, secretKey);
  const response = await portalLogsGet(logsPath(source, true), logsQuery({ grep, level }), publicKey, secretKey, true);
  if (!response.ok) {
    const text = await response.text();
    throw new Error(`HTTP ${response.status}: ${text}`);
  }
  for await (const e of sseEntries(response)) {
    const src = e.source || source;
    if (callback) callback(src, e.line);
    else console.log(`${src.padEnd(12)} ${e.line}`);
  }
}

// ============================================================================
// Utility Functions
// ============================================================================

const SDK_VERSION = '4.4.0';

/**
 * Get the SDK version string.
 *
 * Returns: string (e.g., "4.4.0")
 */
function sdkVersion() {
  return SDK_VERSION;
}

/**
 * Check if the API is healthy and responding.
 *
 * Returns: Promise<boolean>
 */
async function healthCheck() {
  try {
    const url = new URL(`${API_BASE}/health`);
    if (IS_NODE) {
      // http: for a plain http:// API base (local / staging), https: otherwise.
      const mod = await import(url.protocol === 'http:' ? 'node:http' : 'node:https');
      const transport = mod.default || mod;
      return new Promise((resolve) => {
        let settled = false;
        const finish = (ok, err) => {
          if (settled) return;
          settled = true;
          if (err) _lastError = err;
          resolve(ok);
        };
        const req = transport.get(url, (res) => {
          res.resume();
          finish(res.statusCode === 200);
        });
        req.on('error', (e) => {
          finish(false, `Health check failed: ${e && e.message ? e.message : 'network error'}`);
        });
        req.setTimeout(10000, () => {
          finish(false, 'Health check failed: timeout');
          req.destroy();
        });
      });
    } else {
      const response = await fetch(url, { redirect: 'manual', signal: AbortSignal.timeout(10000) });
      return response.status === 200;
    }
  } catch (e) {
    _lastError = `Health check failed: ${e.message}`;
    return false;
  }
}

/**
 * Get the last error message.
 *
 * Returns: string|null
 */
function lastError() {
  return _lastError;
}

/**
 * Sign a message using HMAC-SHA256.
 *
 * This is the underlying signing function used for request authentication.
 * Exposed for testing and debugging purposes.
 *
 * Args:
 *   secretKey: The secret key for signing
 *   message: The message to sign
 *
 * Returns: Promise<string> (64-character lowercase hex string)
 */
async function hmacSign(secretKey, message) {
  if (IS_NODE) {
    return crypto.createHmac('sha256', secretKey).update(message).digest('hex');
  } else {
    // Browser Web Crypto API
    const encoder = new TextEncoder();
    const keyData = encoder.encode(secretKey);
    const msgData = encoder.encode(message);
    const cryptoKey = await window.crypto.subtle.importKey(
      'raw', keyData, { name: 'HMAC', hash: 'SHA-256' }, false, ['sign']
    );
    const signature = await window.crypto.subtle.sign('HMAC', cryptoKey, msgData);
    return Array.from(new Uint8Array(signature))
      .map(b => b.toString(16).padStart(2, '0'))
      .join('');
  }
}

// ES Module exports
export {
  UnsandboxAPIError,
  PaymentRequiredError,
  RateLimitedError,
  formatHttpError,
  upgradeHint,
  parseRetryAfter,
  apiErrorFromParts,
  readJsonResponse,
  // Code execution (8)
  executeCode,
  executeAsync,
  getJob,
  waitForJob,
  cancelJob,
  listJobs,
  getLanguages,
  detectLanguage,
  // Session management (9)
  listSessions,
  getSession,
  createSession,
  deleteSession,
  freezeSession,
  unfreezeSession,
  boostSession,
  unboostSession,
  shellSession,
  // Service management (17)
  listServices,
  createService,
  getService,
  updateService,
  deleteService,
  freezeService,
  unfreezeService,
  lockService,
  unlockService,
  setUnfreezeOnDemand,
  setShowFreezePage,
  getServiceLogs,
  getServiceEnv,
  setServiceEnv,
  deleteServiceEnv,
  exportServiceEnv,
  redeployService,
  executeInService,
  resizeService,
  updateServiceDomains,
  // Snapshot management (9)
  sessionSnapshot,
  serviceSnapshot,
  listSnapshots,
  getSnapshot,
  restoreSnapshot,
  deleteSnapshot,
  lockSnapshot,
  unlockSnapshot,
  cloneSnapshot,
  // Images API (16)
  imagePublish,
  listImages,
  listOwnedImages,
  listSharedImages,
  listPublicImages,
  getImage,
  deleteImage,
  lockImage,
  unlockImage,
  setImageVisibility,
  grantImageAccess,
  revokeImageAccess,
  listImageTrusted,
  transferImage,
  spawnFromImage,
  cloneImage,
  // PaaS Logs (2)
  logsFetch,
  logsStream,
  // Service fork & cron
  serviceFork,
  serviceCronGet,
  serviceCronSet,
  serviceCronSync,
  serviceCronClear,
  // Key validation
  validateKeys,
  keysSelf,
  buyCreditUrl,
  createInvoice,
  INVOICE_COIN_MINIMUMS,
  // Utilities
  sdkVersion,
  healthCheck,
  lastError,
  hmacSign,
  // Errors
  CredentialsError,
  SudoChallengeError,
  // CLI
  cliMain,
  // Vault (browser only)
  UnsandboxVault,
};

// Default export for convenience
export default {
  // Typed API errors
  UnsandboxAPIError,
  PaymentRequiredError,
  RateLimitedError,
  formatHttpError,
  upgradeHint,
  // Code execution (8)
  executeCode,
  executeAsync,
  getJob,
  waitForJob,
  cancelJob,
  listJobs,
  getLanguages,
  detectLanguage,
  // Session management (9)
  listSessions,
  getSession,
  createSession,
  deleteSession,
  freezeSession,
  unfreezeSession,
  boostSession,
  unboostSession,
  shellSession,
  // Service management (17)
  listServices,
  createService,
  getService,
  updateService,
  deleteService,
  freezeService,
  unfreezeService,
  lockService,
  unlockService,
  setUnfreezeOnDemand,
  setShowFreezePage,
  getServiceLogs,
  getServiceEnv,
  setServiceEnv,
  deleteServiceEnv,
  exportServiceEnv,
  redeployService,
  executeInService,
  resizeService,
  updateServiceDomains,
  // Snapshot management (9)
  sessionSnapshot,
  serviceSnapshot,
  listSnapshots,
  getSnapshot,
  restoreSnapshot,
  deleteSnapshot,
  lockSnapshot,
  unlockSnapshot,
  cloneSnapshot,
  // Images API (16)
  imagePublish,
  listImages,
  listOwnedImages,
  listSharedImages,
  listPublicImages,
  getImage,
  deleteImage,
  lockImage,
  unlockImage,
  setImageVisibility,
  grantImageAccess,
  revokeImageAccess,
  listImageTrusted,
  transferImage,
  spawnFromImage,
  cloneImage,
  // PaaS Logs (2)
  logsFetch,
  logsStream,
  // Service fork & cron
  serviceFork,
  serviceCronGet,
  serviceCronSet,
  serviceCronSync,
  serviceCronClear,
  // Key validation
  validateKeys,
  keysSelf,
  buyCreditUrl,
  createInvoice,
  INVOICE_COIN_MINIMUMS,
  // Utilities
  sdkVersion,
  healthCheck,
  lastError,
  hmacSign,
  // Errors
  CredentialsError,
  SudoChallengeError,
  // CLI
  cliMain,
  // Vault (browser only)
  UnsandboxVault,
};

// ============================================================================
// CLI Implementation
// ============================================================================

const HELP_TEXT = `
unsandbox CLI - Secure code execution platform

USAGE:
  node un.js [options] <source_file>     Execute code file
  node un.js -s <lang> '<code>'          Execute inline code
  node un.js session [options]           Interactive session management
  node un.js service [options]           Service management
  node un.js snapshot [options]          Snapshot management
  node un.js key                         Check API key validity
  node un.js key --buy-credit            Open portal to buy credit
  node un.js key --rotate                Rotate this key's secret (sudo OTP); updates accounts.csv
  node un.js key --rotate --otp CODE     Finish a rotation started without a terminal
  node un.js languages [--json]          List available languages
  node un.js paas logs [options]         Platform logs (partner keys; -h for options)

GLOBAL OPTIONS:
  -s, --shell <lang>      Language for inline code execution
  -e, --env <KEY=VAL>     Set environment variable (can be repeated)
  -f, --file <path>       Add input file to /tmp/ (can be repeated)
  -F, --file-path <path>  Add input file with path preserved
  -a, --artifacts         Return compiled artifacts
  -o, --output <dir>      Output directory for artifacts
  -p, --public-key <key>  API public key
  -k, --secret-key <key>  API secret key
  -n, --network <mode>    Network mode: zerotrust (default) or semitrusted
  -v, --vcpu <n>          vCPU count (1-8)
  -y, --yes               Skip confirmation prompts
  --os <os>               Target OS: linux (default) or freebsd (execute, session, service)
  -h, --help              Show this help message

SESSION COMMANDS:
  node un.js session                     Start interactive bash session
  node un.js session --shell python3     Start Python REPL
  node un.js session --tmux              Persistent session with tmux
  node un.js session --screen            Persistent session with screen
  node un.js session --list              List active sessions
  node un.js session --attach <id>       Reconnect to session
  node un.js session --kill <id>         Terminate session
  node un.js session --freeze <id>       Pause session
  node un.js session --unfreeze <id>     Resume session
  node un.js session --boost <id>        Add resources
  node un.js session --unboost <id>      Remove boost
  node un.js session --snapshot <id>     Create snapshot

SERVICE COMMANDS:
  node un.js service --list              List all services
  node un.js service --name <n> --ports <p> --bootstrap <cmd> [--unfreeze-on-demand]
                                         Create new service
  node un.js service --info <id>         Get service details
  node un.js service --logs <id>         Get service logs
  node un.js service --tail <id>         Get last 9000 lines
  node un.js service --freeze <id>       Pause service
  node un.js service --unfreeze <id>     Resume service
  node un.js service --set-unfreeze-on-demand <id> <true|false>
                                         Set auto-unfreeze on HTTP request
  node un.js service --auto-unfreeze <id>
                                         Enable auto-unfreeze on HTTP request
  node un.js service --no-auto-unfreeze <id>
                                         Disable auto-unfreeze on HTTP request
  node un.js service --show-freeze-page <id>
                                         Show freeze page when frozen
  node un.js service --no-show-freeze-page <id>
                                         Return JSON error when frozen
  node un.js service --destroy <id>      Delete service
  node un.js service --lock <id>         Prevent deletion
  node un.js service --unlock <id>       Allow deletion
  node un.js service --execute <id> <cmd> Run command in service
  node un.js service --dump-bootstrap <id> [file]
                                         Dump bootstrap script (--dump-file)
  node un.js service --redeploy <id>     Re-run bootstrap (supports -f)
  node un.js service --resize <id> -v N  Resize service (vCPU 1-8)
  node un.js service --add-domain <id> --domains <d>
                                         Add custom domains
  node un.js service --remove-domain <id> --domains <d>
                                         Remove custom domains
  node un.js service --set-domains <id> --domains <d>
                                         Replace all custom domains
  node un.js service --snapshot <id>     Create snapshot
  node un.js service --fork <id> [--name <n>] [--ports <p>] [-v N] [-n MODE] [--no-start] [--json]
                                         Fork service into a new service
  node un.js service --cron <id> [--json]
                                         Get service cron configuration and recent runs
  node un.js service --cron-set <id> "<schedule>" "<command>" [--max-unattended N] [--json]
                                         Set service cron entry
  node un.js service --cron-sync <id> [--max-unattended N] [--json]
                                         Sync cron entries from /etc/crontabs/root
  node un.js service --cron-clear <id> [--json]
                                         Clear all cron entries for service

SERVICE ENV COMMANDS:
  node un.js service env status <id>     Show vault status
  node un.js service env set <id>        Set from --env-file or stdin
  node un.js service env export <id>     Export to stdout
  node un.js service env delete <id>     Delete vault

SNAPSHOT COMMANDS:
  node un.js snapshot --list             List all snapshots
  node un.js snapshot --info <id>        Get snapshot details
  node un.js snapshot --restore <id>     Restore snapshot
  node un.js snapshot --delete <id>      Delete snapshot
  node un.js snapshot --lock <id>        Prevent deletion
  node un.js snapshot --unlock <id>      Allow deletion
  node un.js snapshot --clone <id>       Clone snapshot to new resource

IMAGE COMMANDS:
  node un.js image --list                List all accessible images
  node un.js image --list --owned        List images we own (also --shared, --public)
  node un.js image --info <id>           Get image details
  node un.js image --publish <id> --source-type <service|snapshot>
                   [--name <n>] [--description <d>]
                                         Publish image from service/snapshot
  node un.js image --delete <id>         Delete image
  node un.js image --lock <id>           Prevent deletion
  node un.js image --unlock <id>         Allow deletion
  node un.js image --visibility <id> <mode>
                                         Set visibility (private, unlisted, public)
  node un.js image --grant <id> <key>    Grant an API key access
  node un.js image --revoke <id> <key>   Revoke an API key's access
  node un.js image --trusted <id>        List API keys with access
  node un.js image --transfer <id> <key> Transfer ownership to an API key
  node un.js image --spawn <id> --name <n> [--ports <p>]
                                         Spawn new service from image
  node un.js image --clone <id> [--name <n>] [--description <d>]
                                         Clone an image

EXAMPLES:
  node un.js script.py                   Execute Python script
  node un.js -s bash 'echo hello'        Run bash command
  node un.js -e DEBUG=1 script.py        Execute with env var
  node un.js -n semitrusted crawler.py   Execute with network access
  node un.js session --tmux              Start persistent session
  node un.js service --list              List all services
`;

/**
 * Parse command line arguments manually.
 * Returns object with parsed options and positional args.
 */
/**
 * Return the value following a CLI flag, or exit(2) with a clear error when
 * the flag is the last argument (instead of silently consuming undefined).
 */
function requireArg(args, i, flag) {
  if (i + 1 >= args.length) {
    console.error(`Error: ${flag} requires a value`);
    process.exit(2);
  }
  return args[i + 1];
}

/**
 * Like requireArg(), but the value must be a base-10 integer.
 */
function requireIntArg(args, i, flag) {
  const raw = requireArg(args, i, flag);
  if (!/^-?\d+$/.test(String(raw).trim())) {
    console.error(`Error: ${flag} requires an integer value (got '${raw}')`);
    process.exit(2);
  }
  return parseInt(raw, 10);
}

function parseArgs(args) {
  const result = {
    command: null,        // session, service, snapshot, key, or null (execute)
    subcommand: null,     // env (for service env commands)
    positional: [],
    shell: null,
    env: [],
    files: [],
    filesWithPath: [],
    artifacts: false,
    output: null,
    publicKey: null,
    secretKey: null,
    accountIndex: undefined,
    network: 'zerotrust',
    networkSet: false,
    vcpu: 1,
    vcpuSet: false,
    yes: false,
    os: null,
    help: false,
    // Session options
    list: false,
    attach: null,
    kill: null,
    freeze: null,
    unfreeze: null,
    boost: null,
    unboost: null,
    snapshot: null,
    snapshotName: null,
    hot: false,
    audit: false,
    tmux: false,
    screen: false,
    // Service options
    name: null,
    ports: null,
    domains: null,
    addDomain: null,
    removeDomain: null,
    setDomains: null,
    type: null,
    bootstrap: null,
    bootstrapFile: null,
    unfreezeOnDemand: false,
    setUnfreezeOnDemand: null,
    setUnfreezeOnDemandVal: null,
    autoUnfreeze: null,
    noAutoUnfreeze: null,
    showFreezePage: null,
    noShowFreezePage: null,
    envFile: null,
    info: null,
    logs: null,
    tail: null,
    destroy: null,
    lock: null,
    unlock: null,
    resize: null,
    redeploy: null,
    execute: null,
    executeCmd: null,
    dumpBootstrap: null,
    dumpFile: null,
    fork: null,
    noStart: false,
    cron: null,
    cronSet: null,
    cronSchedule: null,
    cronCommand: null,
    cronSync: null,
    cronClear: null,
    maxUnattended: null,
    // Snapshot options
    restore: null,
    delete: null,
    clone: null,
    // Image options
    publish: null,
    sourceType: null,
    visibility: null,
    visibilityMode: null,
    spawn: null,
    imageFilter: null,
    description: null,
    grant: null,
    revoke: null,
    trusted: null,
    transfer: null,
    trustedKey: null,
    // Languages options
    json: false,
  };

  let i = 0;
  while (i < args.length) {
    const arg = args[i];

    // Check for subcommands first
    if (arg === 'session' && result.command === null) {
      result.command = 'session';
      i++;
      continue;
    }
    if (arg === 'service' && result.command === null) {
      result.command = 'service';
      i++;
      continue;
    }
    if (arg === 'snapshot' && result.command === null) {
      result.command = null;
      // Check for snapshot subcommand
      result.command = 'snapshot';
      i++;
      continue;
    }
    if (arg === 'key' && result.command === null) {
      result.command = 'key';
      i++;
      continue;
    }
    if (arg === 'languages' && result.command === null) {
      result.command = 'languages';
      i++;
      continue;
    }
    if (arg === 'image' && result.command === null) {
      result.command = 'image';
      i++;
      continue;
    }
    // Service env subcommand
    if (arg === 'env' && result.command === 'service') {
      result.subcommand = 'env';
      i++;
      continue;
    }
    // Service env operations (status, set, export, delete)
    if (result.command === 'service' && result.subcommand === 'env') {
      if (['status', 'set', 'export', 'delete'].includes(arg)) {
        result.envOperation = arg;
        i++;
        continue;
      }
    }

    // Parse options
    if (arg === '-h' || arg === '--help') {
      result.help = true;
      i++;
    } else if (arg === '-s' || arg === '--shell') {
      result.shell = requireArg(args, i++, arg);
      i++;
    } else if (arg === '-e' || arg === '--env') {
      result.env.push(requireArg(args, i++, arg));
      i++;
    } else if (arg === '-f' || arg === '--file') {
      result.files.push(requireArg(args, i++, arg));
      i++;
    } else if (arg === '-F' || arg === '--file-path') {
      result.filesWithPath.push(requireArg(args, i++, arg));
      i++;
    } else if (arg === '-a' || arg === '--artifacts') {
      result.artifacts = true;
      i++;
    } else if (arg === '-o' || arg === '--output') {
      result.output = requireArg(args, i++, arg);
      i++;
    } else if (arg === '-p' || arg === '--public-key') {
      result.publicKey = requireArg(args, i++, arg);
      i++;
    } else if (arg === '-k' || arg === '--secret-key') {
      result.secretKey = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--account' || arg.startsWith('--account=')) {
      const raw = arg === '--account' ? requireArg(args, i++, arg) : arg.slice('--account='.length);
      if (!/^\d+$/.test(String(raw))) {
        console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`);
        process.exit(1);
      }
      result.accountIndex = parseInt(raw, 10);
      i++;
    } else if (arg === '-n' || arg === '--network') {
      result.network = requireArg(args, i++, arg);
      result.networkSet = true;
      i++;
    } else if (arg === '-v' || arg === '--vcpu') {
      const v = requireIntArg(args, i++, arg);
      if (v < 1 || v > 8) {
        console.error(`Error: invalid ${arg} '${v}' (expected integer 1-8)`);
        process.exit(2);
      }
      result.vcpu = v;
      result.vcpuSet = true;
      i++;
    } else if (arg === '-y' || arg === '--yes') {
      result.yes = true;
      i++;
    } else if (arg === '--os' || arg.startsWith('--os=')) {
      const value = arg === '--os' ? requireArg(args, i++, arg) : arg.slice(5);
      if (value === undefined) {
        console.error('Error: --os requires a value: linux or freebsd');
        process.exit(2);
      }
      try {
        result.os = normalizeOS(value);
      } catch (e) {
        console.error(`Error: invalid --os '${value}' (expected linux or freebsd)`);
        process.exit(2);
      }
      i++;
    } else if (arg === '--json') {
      result.json = true;
      i++;
    } else if (arg === '-l' || arg === '--list') {
      result.list = true;
      i++;
    } else if (arg === '--attach') {
      result.attach = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--kill') {
      result.kill = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--freeze') {
      result.freeze = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--unfreeze') {
      result.unfreeze = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--unfreeze-on-demand') {
      result.unfreezeOnDemand = true;
      i++;
    } else if (arg === '--set-unfreeze-on-demand') {
      if (i + 2 >= args.length || !args[i + 1]) {
        console.error('Error: --set-unfreeze-on-demand requires ID and true|false');
        process.exit(2);
      }
      result.setUnfreezeOnDemand = args[i + 1];
      const rawVal = String(args[i + 2]).toLowerCase();
      if (rawVal === 'true' || rawVal === '1') {
        result.setUnfreezeOnDemandVal = true;
      } else if (rawVal === 'false' || rawVal === '0') {
        result.setUnfreezeOnDemandVal = false;
      } else {
        console.error(`Error: --set-unfreeze-on-demand requires true or false, got '${args[i + 2]}'`);
        process.exit(2);
      }
      i += 3;
    } else if (arg === '--auto-unfreeze') {
      result.autoUnfreeze = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--no-auto-unfreeze') {
      result.noAutoUnfreeze = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--show-freeze-page') {
      result.showFreezePage = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--no-show-freeze-page') {
      result.noShowFreezePage = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--boost') {
      result.boost = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--unboost') {
      result.unboost = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--snapshot') {
      result.snapshot = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--fork') {
      if (i + 1 >= args.length || !args[i + 1] || args[i + 1].startsWith('-')) {
        console.error('Error: --fork requires a service ID');
        process.exit(2);
      }
      result.fork = args[++i];
      i++;
    } else if (arg === '--no-start') {
      result.noStart = true;
      i++;
    } else if (arg === '--cron') {
      if (i + 1 >= args.length || !args[i + 1] || args[i + 1].startsWith('-')) {
        console.error('Error: --cron requires a service ID');
        process.exit(2);
      }
      result.cron = args[++i];
      i++;
    } else if (arg.startsWith('--cron=')) {
      const val = arg.slice('--cron='.length);
      if (!val) {
        console.error('Error: --cron requires a service ID');
        process.exit(2);
      }
      result.cron = val;
      i++;
    } else if (arg === '--cron-set') {
      if (i + 3 >= args.length || !args[i + 1] || args[i + 1].startsWith('-')) {
        console.error('Error: --cron-set requires ID, SCHEDULE, and COMMAND');
        process.exit(2);
      }
      result.cronSet = args[i + 1];
      result.cronSchedule = args[i + 2];
      result.cronCommand = args[i + 3];
      i += 4;
    } else if (arg === '--cron-sync') {
      if (i + 1 >= args.length || !args[i + 1] || args[i + 1].startsWith('-')) {
        console.error('Error: --cron-sync requires a service ID');
        process.exit(2);
      }
      result.cronSync = args[++i];
      i++;
    } else if (arg.startsWith('--cron-sync=')) {
      const val = arg.slice('--cron-sync='.length);
      if (!val) {
        console.error('Error: --cron-sync requires a service ID');
        process.exit(2);
      }
      result.cronSync = val;
      i++;
    } else if (arg === '--cron-clear') {
      if (i + 1 >= args.length || !args[i + 1] || args[i + 1].startsWith('-')) {
        console.error('Error: --cron-clear requires a service ID');
        process.exit(2);
      }
      result.cronClear = args[++i];
      i++;
    } else if (arg.startsWith('--cron-clear=')) {
      const val = arg.slice('--cron-clear='.length);
      if (!val) {
        console.error('Error: --cron-clear requires a service ID');
        process.exit(2);
      }
      result.cronClear = val;
      i++;
    } else if (arg === '--max-unattended') {
      if (i + 1 >= args.length || args[i + 1] === '') {
        console.error('Error: --max-unattended requires an integer between 1 and 100');
        process.exit(2);
      }
      result.maxUnattended = args[++i];
      i++;
    } else if (arg.startsWith('--max-unattended=')) {
      const val = arg.slice('--max-unattended='.length);
      if (!val) {
        console.error('Error: --max-unattended requires an integer between 1 and 100');
        process.exit(2);
      }
      result.maxUnattended = val;
      i++;
    } else if (arg === '--snapshot-name') {
      result.snapshotName = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--hot') {
      result.hot = true;
      i++;
    } else if (arg === '--audit') {
      result.audit = true;
      i++;
    } else if (arg === '--tmux') {
      result.tmux = true;
      i++;
    } else if (arg === '--screen') {
      result.screen = true;
      i++;
    } else if (arg === '--name') {
      result.name = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--ports') {
      result.ports = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--domains') {
      result.domains = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--type') {
      result.type = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--bootstrap') {
      result.bootstrap = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--bootstrap-file') {
      result.bootstrapFile = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--env-file') {
      result.envFile = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--info') {
      result.info = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--logs') {
      result.logs = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--tail') {
      result.tail = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--destroy') {
      result.destroy = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--lock') {
      result.lock = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--unlock') {
      result.unlock = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--resize') {
      result.resize = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--add-domain') {
      result.addDomain = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--remove-domain') {
      result.removeDomain = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--set-domains') {
      result.setDomains = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--redeploy') {
      result.redeploy = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--execute') {
      result.execute = requireArg(args, i++, arg);
      // Next arg is the command to execute
      if (i + 1 < args.length && !args[i + 1].startsWith('-')) {
        result.executeCmd = args[++i];
      }
      i++;
    } else if (arg === '--dump-bootstrap') {
      const id = requireArg(args, i++, arg);
      if (!id || id.startsWith('-')) {
        console.error('Error: --dump-bootstrap requires a service ID');
        process.exit(2);
      }
      result.dumpBootstrap = id;
      if (i + 1 < args.length && args[i + 1] && !args[i + 1].startsWith('-')) {
        if (!result.dumpFile) {
          result.dumpFile = args[++i];
        } else {
          i++;
        }
      }
      i++;
    } else if (arg === '--dump-file') {
      const file = requireArg(args, i++, arg);
      if (!file) {
        console.error('Error: --dump-file requires a file path');
        process.exit(2);
      }
      result.dumpFile = file;
      i++;
    } else if (arg === '--restore') {
      result.restore = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--delete') {
      result.delete = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--clone') {
      result.clone = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--publish') {
      result.publish = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--source-type') {
      result.sourceType = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--visibility') {
      result.visibility = requireArg(args, i++, arg);
      // Next arg might be the mode
      if (i + 1 < args.length && !args[i + 1].startsWith('-')) {
        result.visibilityMode = args[++i];
      }
      i++;
    } else if (arg === '--rotate') {
      result.rotate = true;
      i++;
    } else if (arg === '--buy-credit') {
      result.buyCredit = true;
      i++;
    } else if (arg === '--otp') {
      result.otp = requireArg(args, i++, arg);
      i++;
    } else if (arg === '--spawn') {
      result.spawn = requireArg(args, i++, arg);
      i++;
    } else if (result.command === 'image' && (arg === '--owned' || arg === '--shared' || arg === '--public')) {
      result.imageFilter = arg.slice(2);
      i++;
    } else if (result.command === 'image' && arg === '--description') {
      result.description = requireArg(args, i++, arg);
      i++;
    } else if (result.command === 'image' && (arg === '--grant' || arg === '--revoke' || arg === '--transfer')) {
      result[arg.slice(2)] = requireArg(args, i++, arg);
      // Next arg is the API key
      if (i + 1 < args.length && !args[i + 1].startsWith('-')) {
        result.trustedKey = args[++i];
      }
      i++;
    } else if (result.command === 'image' && arg === '--trusted') {
      result.trusted = requireArg(args, i++, arg);
      i++;
    } else if (arg.startsWith('-')) {
      console.error(`Error: Unknown option: ${arg}`);
      process.exit(2);
    } else {
      result.positional.push(arg);
      i++;
    }
  }

  return result;
}

/**
 * Format timestamp for display.
 */
function formatTimestamp(ts) {
  if (ts === null || ts === undefined || ts === '') return '-';
  let date;
  if (typeof ts === 'number') {
    date = new Date(ts * 1000);
  } else if (typeof ts === 'string' && /^\s*-?\d+(\.\d+)?\s*$/.test(ts)) {
    date = new Date(Number(ts) * 1000);
  } else {
    date = new Date(ts);
  }
  if (Number.isNaN(date.getTime())) return String(ts);
  return date.toISOString().replace('T', ' ').substring(0, 19);
}

/**
 * Format list output in table format.
 */
function formatTable(items, columns) {
  if (!items || items.length === 0) {
    console.log('No items found.');
    return;
  }

  // Calculate column widths
  const widths = {};
  for (const col of columns) {
    widths[col.key] = col.label.length;
    for (const item of items) {
      const val = String(col.getter ? col.getter(item) : (item[col.key] || 'N/A'));
      widths[col.key] = Math.max(widths[col.key], val.length);
    }
  }

  // Print header
  let header = '';
  for (const col of columns) {
    header += col.label.padEnd(widths[col.key] + 2);
  }
  console.log(header);

  // Print rows
  for (const item of items) {
    let row = '';
    for (const col of columns) {
      const val = String(col.getter ? col.getter(item) : (item[col.key] || 'N/A'));
      row += val.padEnd(widths[col.key] + 2);
    }
    console.log(row);
  }
}

/**
 * Parse and strictly validate comma-separated port numbers (1..65535).
 */
function parsePorts(csv) {
  const parts = String(csv).split(',').map((p) => p.trim());
  const ports = [];
  for (const part of parts) {
    if (!/^\d+$/.test(part)) {
      console.error(`Error: invalid --ports '${csv}' (expected comma-separated integers 1-65535)`);
      process.exit(2);
    }
    const port = Number(part);
    if (!Number.isInteger(port) || port < 1 || port > 65535) {
      console.error(`Error: invalid --ports '${csv}' (expected comma-separated integers 1-65535)`);
      process.exit(2);
    }
    ports.push(port);
  }
  return ports;
}

/**
 * Handle session commands.
 */
async function handleSession(opts) {
  let [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);

  // List sessions
  if (opts.list) {
    const sessions = await listSessions(pk, sk);
    formatTable(sessions, [
      { key: 'session_id', label: 'ID' },
      { key: 'name', label: 'NAME' },
      { key: 'status', label: 'STATUS' },
      { key: 'created_at', label: 'CREATED', getter: (s) => formatTimestamp(s.created_at) },
    ]);
    return;
  }

  // Attach to session
  if (opts.attach) {
    const session = await getSession(opts.attach, pk, sk);
    console.log(`Session ${opts.attach}:`);
    console.log(JSON.stringify(session, null, 2));
    console.log('\nNote: Interactive attach requires WebSocket connection (not supported in this CLI)');
    return;
  }

  // Kill session
  if (opts.kill) {
    await deleteSession(opts.kill, pk, sk);
    console.log(`Session ${opts.kill} terminated.`);
    return;
  }

  // Freeze session
  if (opts.freeze) {
    await freezeSession(opts.freeze, pk, sk);
    console.log(`Session ${opts.freeze} frozen.`);
    return;
  }

  // Unfreeze session
  if (opts.unfreeze) {
    await unfreezeSession(opts.unfreeze, pk, sk);
    console.log(`Session ${opts.unfreeze} unfrozen.`);
    return;
  }

  // Boost session
  if (opts.boost) {
    await boostSession(opts.boost, opts.vcpu || 2, pk, sk);
    console.log(`Session ${opts.boost} boosted.`);
    return;
  }

  // Unboost session
  if (opts.unboost) {
    await unboostSession(opts.unboost, pk, sk);
    console.log(`Session ${opts.unboost} unboosted.`);
    return;
  }

  // Snapshot session
  if (opts.snapshot) {
    const snapshotId = await sessionSnapshot(opts.snapshot, pk, sk, opts.snapshotName, opts.hot);
    console.log(`Snapshot created: ${snapshotId}`);
    return;
  }

  // Create new session
  const sessionOpts = {
    networkMode: opts.network,
    vcpu: opts.vcpu,
  };
  if (opts.os) sessionOpts.os = opts.os;
  if (opts.tmux) sessionOpts.multiplexer = 'tmux';
  if (opts.screen) sessionOpts.multiplexer = 'screen';
  if (opts.audit) sessionOpts.audit = true;
  const sessionInputFiles = [];
  for (const fpath of opts.files || []) {
    sessionInputFiles.push({
      filename: path.basename(fpath),
      content: fs.readFileSync(fpath).toString('base64'),
    });
  }
  for (const fpath of opts.filesWithPath || []) {
    sessionInputFiles.push({
      filename: fpath,
      content: fs.readFileSync(fpath).toString('base64'),
    });
  }
  if (sessionInputFiles.length > 0) sessionOpts.inputFiles = sessionInputFiles;

  const session = await createSession(opts.shell || 'bash', sessionOpts, pk, sk);
  console.log(`Session created: ${session.session_id}`);
  console.log(JSON.stringify(session, null, 2));
  console.log('\nNote: Interactive session requires WebSocket connection (not supported in this CLI)');
}

/**
 * Print service fork result (raw JSON with --json, or concise summary).
 */
function printForkResult(result, sourceId, asJson) {
  if (asJson) {
    console.log(JSON.stringify(result));
    return;
  }
  const svc = (result && typeof result.service === 'object' && result.service !== null) ? result.service : (result || {});
  console.log('Service forked');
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

/**
 * Print service cron result (raw JSON with --json, or concise summary).
 */
function printCronResult(result, actionLabel, asJson) {
  if (asJson) {
    console.log(JSON.stringify(result));
    return;
  }
  console.log(actionLabel);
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

/**
 * Handle service commands.
 */
async function handleService(opts) {
  const forkCronOps = [opts.fork, opts.cron, opts.cronSet, opts.cronSync, opts.cronClear].filter(Boolean);
  if (forkCronOps.length > 1) {
    console.error('Error: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive');
    process.exit(2);
  }
  if (opts.maxUnattended !== null) {
    if (!opts.cronSet && !opts.cronSync) {
      console.error('Error: --max-unattended applies only to --cron-set or --cron-sync');
      process.exit(2);
    }
    try {
      withMaxUnattended({}, opts.maxUnattended);
    } catch (err) {
      console.error(`Error: ${err.message}`);
      process.exit(2);
    }
  }
  if (opts.noStart && !opts.fork) {
    console.error('Error: --no-start applies to --fork');
    process.exit(2);
  }
  if (opts.cron || opts.cronSet || opts.cronSync || opts.cronClear) {
    const targetId = opts.cron || opts.cronSet || opts.cronSync || opts.cronClear;
    try {
      validatePathSegment(targetId, 'serviceId');
      if (opts.cronSet) {
        buildCronSetBody(opts.cronSchedule, opts.cronCommand, opts.maxUnattended);
      } else if (opts.cronSync) {
        withMaxUnattended({ sync_crontab: true }, opts.maxUnattended);
      }
    } catch (err) {
      console.error(`Error: ${err.message}`);
      process.exit(2);
    }
    const [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);
    if (opts.cron) {
      const result = await serviceCronGet(opts.cron, pk, sk);
      printCronResult(result, 'Service cron:', opts.json);
    } else if (opts.cronSet) {
      const result = await serviceCronSet(opts.cronSet, opts.cronSchedule, opts.cronCommand, opts.maxUnattended, pk, sk);
      printCronResult(result, 'Service cron updated:', opts.json);
    } else if (opts.cronSync) {
      const result = await serviceCronSync(opts.cronSync, opts.maxUnattended, pk, sk);
      printCronResult(result, 'Service cron synced:', opts.json);
    } else {
      const result = await serviceCronClear(opts.cronClear, pk, sk);
      printCronResult(result, 'Service cron cleared:', opts.json);
    }
    return;
  }
  let [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);

  // Handle env subcommand
  if (opts.subcommand === 'env') {
    const serviceId = opts.positional[0];
    if (!serviceId) {
      console.error('Error: Service ID required for env commands');
      process.exit(2);
    }

    switch (opts.envOperation) {
      case 'status': {
        const status = await getServiceEnv(serviceId, pk, sk);
        console.log(JSON.stringify(status, null, 2));
        break;
      }
      case 'set': {
        let envContent;
        if (opts.envFile) {
          envContent = fs.readFileSync(opts.envFile, 'utf-8');
        } else {
          // Read from stdin
          envContent = fs.readFileSync(0, 'utf-8');
        }
        await setServiceEnv(serviceId, envContent, pk, sk);
        console.log('Environment vault updated.');
        break;
      }
      case 'export': {
        const exported = await exportServiceEnv(serviceId, pk, sk);
        const text = exported.env ?? exported.content;
        if (typeof text === 'string') {
          process.stdout.write(text);
        } else {
          console.log(JSON.stringify(exported, null, 2));
        }
        break;
      }
      case 'delete': {
        await deleteServiceEnv(serviceId, null, pk, sk);
        console.log('Environment vault deleted.');
        break;
      }
      default:
        console.error('Error: Unknown env operation. Use: status, set, export, delete');
        process.exit(2);
    }
    return;
  }

  // List services
  if (opts.list) {
    const services = await listServices(pk, sk);
    formatTable(services, [
      { key: 'service_id', label: 'ID' },
      { key: 'name', label: 'NAME' },
      { key: 'status', label: 'STATUS' },
      { key: 'created_at', label: 'CREATED', getter: (s) => formatTimestamp(s.created_at) },
    ]);
    return;
  }

  // Get service info
  if (opts.info) {
    const service = await getService(opts.info, pk, sk);
    console.log(JSON.stringify(service, null, 2));
    return;
  }

  // Get service logs
  if (opts.logs) {
    const logs = await getServiceLogs(opts.logs, true, pk, sk);
    if (logs.log !== undefined) {
      console.log(logs.log);
    } else if (logs.logs !== undefined) {
      console.log(logs.logs);
    } else if (logs.stdout !== undefined) {
      console.log(logs.stdout);
    } else {
      console.log(JSON.stringify(logs, null, 2));
    }
    return;
  }

  // Get service tail
  if (opts.tail) {
    const logs = await getServiceLogs(opts.tail, false, pk, sk);
    if (logs.log !== undefined) {
      console.log(logs.log);
    } else if (logs.logs !== undefined) {
      console.log(logs.logs);
    } else if (logs.stdout !== undefined) {
      console.log(logs.stdout);
    } else {
      console.log(JSON.stringify(logs, null, 2));
    }
    return;
  }

  // Freeze service
  if (opts.freeze) {
    await freezeService(opts.freeze, pk, sk);
    console.log(`Service ${opts.freeze} frozen.`);
    return;
  }

  // Unfreeze service
  if (opts.unfreeze) {
    await unfreezeService(opts.unfreeze, pk, sk);
    console.log(`Service ${opts.unfreeze} unfrozen.`);
    return;
  }

  // Set unfreeze-on-demand
  if (opts.setUnfreezeOnDemand) {
    await setUnfreezeOnDemand(opts.setUnfreezeOnDemand, opts.setUnfreezeOnDemandVal, pk, sk);
    console.log(`Service ${opts.setUnfreezeOnDemand} unfreeze_on_demand set to ${opts.setUnfreezeOnDemandVal}.`);
    return;
  }

  // Enable auto-unfreeze
  if (opts.autoUnfreeze) {
    await setUnfreezeOnDemand(opts.autoUnfreeze, true, pk, sk);
    console.log(`Service ${opts.autoUnfreeze} auto-unfreeze enabled.`);
    return;
  }

  // Disable auto-unfreeze
  if (opts.noAutoUnfreeze) {
    await setUnfreezeOnDemand(opts.noAutoUnfreeze, false, pk, sk);
    console.log(`Service ${opts.noAutoUnfreeze} auto-unfreeze disabled.`);
    return;
  }

  // Enable show-freeze-page
  if (opts.showFreezePage) {
    await setShowFreezePage(opts.showFreezePage, true, pk, sk);
    console.log(`Service ${opts.showFreezePage} show_freeze_page enabled.`);
    return;
  }

  // Disable show-freeze-page
  if (opts.noShowFreezePage) {
    await setShowFreezePage(opts.noShowFreezePage, false, pk, sk);
    console.log(`Service ${opts.noShowFreezePage} show_freeze_page disabled.`);
    return;
  }

  // Destroy service
  if (opts.destroy) {
    await deleteService(opts.destroy, pk, sk);
    console.log(`Service ${opts.destroy} destroyed.`);
    return;
  }

  // Lock service
  if (opts.lock) {
    await lockService(opts.lock, pk, sk);
    console.log(`Service ${opts.lock} locked.`);
    return;
  }

  // Unlock service
  if (opts.unlock) {
    await unlockService(opts.unlock, pk, sk);
    console.log(`Service ${opts.unlock} unlocked.`);
    return;
  }

  // Resize service
  if (opts.resize) {
    await updateService(opts.resize, { vcpu: opts.vcpu }, pk, sk);
    console.log(`Service ${opts.resize} resized.`);
    return;
  }

  // Update service domains
  if (opts.addDomain !== null || opts.removeDomain !== null || opts.setDomains !== null) {
    const targetId = opts.addDomain !== null ? opts.addDomain
      : (opts.removeDomain !== null ? opts.removeDomain : opts.setDomains);
    const flag = opts.addDomain !== null ? '--add-domain'
      : (opts.removeDomain !== null ? '--remove-domain' : '--set-domains');
    const action = opts.addDomain !== null ? 'add'
      : (opts.removeDomain !== null ? 'remove' : 'custom_domains');
    if (opts.domains === null || opts.domains === undefined) {
      console.error(`Error: --domains required with ${flag}`);
      process.exit(2);
    }
    const domainList = opts.domains.split(',').map((d) => d.trim()).filter((d) => d.length > 0);
    if (action !== 'custom_domains' && domainList.length === 0) {
      console.error(`Error: --domains requires at least one domain with ${flag}`);
      process.exit(2);
    }
    const result = await updateServiceDomains(targetId, domainList, action, pk, sk);
    console.log(`Service domains updated: ${targetId}`);
    console.log(JSON.stringify(result, null, 2));
    return;
  }

  // Redeploy service
  if (opts.redeploy) {
    let bootstrap = opts.bootstrap;
    if (opts.bootstrapFile) {
      bootstrap = fs.readFileSync(opts.bootstrapFile, 'utf-8');
    }
    // Build input_files from -f args
    let inputFiles = null;
    if (opts.files && opts.files.length > 0) {
      inputFiles = [];
      for (const fpath of opts.files) {
        const content = fs.readFileSync(fpath);
        inputFiles.push({
          filename: path.basename(fpath),
          content: content.toString('base64'),
        });
      }
    }
    await redeployService(opts.redeploy, bootstrap, inputFiles, pk, sk);
    console.log(`Service ${opts.redeploy} redeployed.`);
    return;
  }

  // Execute command in service
  if (opts.execute) {
    if (!opts.executeCmd) {
      console.error('Error: Command required for --execute');
      process.exit(2);
    }
    const result = await executeInService(opts.execute, opts.executeCmd, 30000, pk, sk);
    if (result.stdout) {
      process.stdout.write(result.stdout);
    }
    if (result.stderr) {
      process.stderr.write(result.stderr);
    }
    if (result.exit_code !== undefined) {
      console.log('---');
      console.log(`Exit code: ${result.exit_code}`);
    }
    // Propagate non-zero exit codes clamped into 1..255 (1 on failed/timeout/cancelled)
    const svcCode = Number(result.exit_code);
    let svcExit = 0;
    if (Number.isFinite(svcCode) && svcCode !== 0) {
      const truncated = Math.trunc(svcCode);
      svcExit = (truncated >= 1 && truncated <= 255) ? truncated : 1;
    } else if (['failed', 'timeout', 'cancelled'].includes(result.status)) {
      svcExit = 1;
    }
    if (svcExit !== 0) {
      process.exit(svcExit);
    }
    return;
  }

  // Dump bootstrap script from service
  if (opts.dumpBootstrap) {
    try {
      validatePathSegment(opts.dumpBootstrap, 'serviceId');
    } catch (err) {
      console.error(`Error: ${err.message}`);
      process.exit(2);
    }
    console.error(`Fetching bootstrap script from ${opts.dumpBootstrap}...`);
    const execResult = await executeInService(opts.dumpBootstrap, 'cat /tmp/bootstrap.sh', 30000, pk, sk);
    const nested = execResult && execResult.result && typeof execResult.result === 'object' ? execResult.result : null;
    const bootstrap = (typeof execResult.stdout === 'string' && execResult.stdout.length > 0)
      ? execResult.stdout
      : (nested && typeof nested.stdout === 'string' ? nested.stdout : '');
    const rawCode = execResult.exit_code !== undefined
      ? execResult.exit_code
      : (nested && nested.exit_code !== undefined ? nested.exit_code : 0);
    const exitCode = Number(rawCode);
    const jobFailed = ['failed', 'timeout', 'cancelled', 'error'].includes(execResult.status) ||
      (Number.isFinite(exitCode) && exitCode !== 0);
    if (!jobFailed && bootstrap) {
      const dumpFile = opts.dumpFile;
      if (dumpFile) {
        try {
          writePrivateAtomic(dumpFile, bootstrap, 0o700);
        } catch (err) {
          console.error(`Error: Could not write to ${dumpFile}: ${err.message}`);
          process.exit(1);
        }
        console.log(`Bootstrap saved to ${dumpFile}`);
      } else {
        process.stdout.write(bootstrap);
      }
      return;
    }
    console.error('Error: Failed to fetch bootstrap (service not running or no bootstrap file)');
    process.exit(1);
  }

  // Snapshot service
  if (opts.snapshot) {
    const snapshotId = await serviceSnapshot(opts.snapshot, pk, sk, opts.snapshotName, opts.hot);
    console.log(`Snapshot created: ${snapshotId}`);
    return;
  }

  // Fork service (must dispatch before --name service-create)
  if (opts.fork) {
    const forkOpts = {};
    if (opts.name) forkOpts.name = opts.name;
    if (opts.ports !== null) forkOpts.ports = forkPorts(opts.ports);
    if (opts.vcpuSet) forkOpts.vcpu = opts.vcpu;
    if (opts.networkSet) forkOpts.network = opts.network;
    if (opts.noStart) forkOpts.start = false;
    const result = await serviceFork(opts.fork, forkOpts, pk, sk);
    printForkResult(result, opts.fork, opts.json);
    return;
  }

  // Create new service
  if (opts.name) {
    let ports = [];
    if (opts.ports) {
      ports = parsePorts(opts.ports);
    }

    let bootstrap = opts.bootstrap;
    if (opts.bootstrapFile) {
      bootstrap = fs.readFileSync(opts.bootstrapFile, 'utf-8');
    }

    const serviceOpts = {
      networkMode: opts.network,
      vcpu: opts.vcpu,
    };
    if (opts.domains) {
      serviceOpts.domains = opts.domains.split(',').map((d) => d.trim());
    }
    if (opts.type) {
      serviceOpts.serviceType = opts.type;
    }
    if (opts.os) serviceOpts.os = opts.os;
    if (opts.unfreezeOnDemand) serviceOpts.unfreezeOnDemand = true;
    // Build input_files from -f/-F args
    const serviceInputFiles = [];
    for (const fpath of opts.files || []) {
      serviceInputFiles.push({
        filename: path.basename(fpath),
        content: fs.readFileSync(fpath).toString('base64'),
      });
    }
    for (const fpath of opts.filesWithPath || []) {
      serviceInputFiles.push({
        filename: fpath,
        content: fs.readFileSync(fpath).toString('base64'),
      });
    }
    if (serviceInputFiles.length > 0) serviceOpts.inputFiles = serviceInputFiles;

    // Build .env content from --env-file and -e/--env (applied after creation)
    const envParts = [];
    if (opts.envFile) {
      const fileEnv = fs.readFileSync(opts.envFile, 'utf-8').replace(/[\r\n]+$/, '');
      if (fileEnv) envParts.push(fileEnv);
    }
    if (opts.env && opts.env.length > 0) {
      for (const e of opts.env) {
        envParts.push(e);
      }
    }

    const service = await createService(opts.name, ports, bootstrap, serviceOpts, pk, sk);
    const serviceId = service.service_id || service.id;
    if (envParts.length > 0 && serviceId) {
      await setServiceEnv(serviceId, envParts.join('\n'), pk, sk);
    }
    console.log(`Service created: ${service.service_id}`);
    console.log(JSON.stringify(service, null, 2));
    return;
  }

  // No action specified
  console.error('Error: No service action specified. Use --list, --name, --info, etc.');
  process.exit(2);
}

/**
 * Handle snapshot commands.
 */
async function handleSnapshot(opts) {
  let [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);

  // List snapshots
  if (opts.list) {
    const snapshots = await listSnapshots(pk, sk);
    formatTable(snapshots, [
      { key: 'snapshot_id', label: 'ID' },
      { key: 'name', label: 'NAME' },
      { key: 'type', label: 'TYPE' },
      { key: 'created_at', label: 'CREATED', getter: (s) => formatTimestamp(s.created_at) },
    ]);
    return;
  }

  // Get snapshot info
  if (opts.info) {
    // Use GET /snapshots/{id} - need to add this function or use makeRequest directly
    const [resolvedPk, resolvedSk] = resolveCredentials(pk, sk);
    const snapshot = await makeRequest('GET', `/snapshots/${validatePathSegment(opts.info, 'snapshotId')}`, resolvedPk, resolvedSk);
    console.log(JSON.stringify(snapshot, null, 2));
    return;
  }

  // Restore snapshot
  if (opts.restore) {
    const result = await restoreSnapshot(opts.restore, pk, sk);
    console.log(`Snapshot ${opts.restore} restored.`);
    if (result && Object.keys(result).length > 0) {
      console.log(JSON.stringify(result, null, 2));
    }
    return;
  }

  // Delete snapshot
  if (opts.delete) {
    await deleteSnapshot(opts.delete, pk, sk);
    console.log(`Snapshot ${opts.delete} deleted.`);
    return;
  }

  // Lock snapshot
  if (opts.lock) {
    await lockSnapshot(opts.lock, pk, sk);
    console.log(`Snapshot ${opts.lock} locked.`);
    return;
  }

  // Unlock snapshot
  if (opts.unlock) {
    await unlockSnapshot(opts.unlock, pk, sk);
    console.log(`Snapshot ${opts.unlock} unlocked.`);
    return;
  }

  // Clone snapshot
  if (opts.clone) {
    const cloneOpts = {};
    if (opts.type) cloneOpts.type = opts.type;
    if (opts.shell) cloneOpts.shell = opts.shell;
    if (opts.ports) {
      cloneOpts.ports = parsePorts(opts.ports);
    }

    const result = await cloneSnapshot(opts.clone, opts.name, cloneOpts, pk, sk);
    console.log('Snapshot cloned:');
    console.log(JSON.stringify(result, null, 2));
    return;
  }

  // No action specified
  console.error('Error: No snapshot action specified. Use --list, --info, --restore, --delete, --clone, etc.');
  process.exit(2);
}

/**
 * Handle image command.
 */
async function handleImage(opts) {
  let [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);

  // List images (optionally filtered with --owned, --shared, --public)
  const otherImageAction = opts.info || opts.delete || opts.lock || opts.unlock || opts.publish ||
    opts.visibility || opts.spawn || opts.clone || opts.grant || opts.revoke || opts.trusted || opts.transfer;
  if (opts.list || (opts.imageFilter && !otherImageAction)) {
    const images = await listImages(opts.imageFilter, pk, sk);
    formatTable(images, [
      { key: 'image_id', label: 'ID', getter: (s) => s.id || s.image_id || 'N/A' },
      { key: 'name', label: 'NAME' },
      { key: 'visibility', label: 'VISIBILITY' },
      { key: 'source_type', label: 'SOURCE' },
      { key: 'created_at', label: 'CREATED', getter: (s) => formatTimestamp(s.created_at) },
    ]);
    return;
  }

  // Get image info
  if (opts.info) {
    const image = await getImage(opts.info, pk, sk);
    console.log(JSON.stringify(image, null, 2));
    return;
  }

  // Delete image
  if (opts.delete) {
    await deleteImage(opts.delete, pk, sk);
    console.log(`Image ${opts.delete} deleted.`);
    return;
  }

  // Lock image
  if (opts.lock) {
    await lockImage(opts.lock, pk, sk);
    console.log(`Image ${opts.lock} locked.`);
    return;
  }

  // Unlock image
  if (opts.unlock) {
    await unlockImage(opts.unlock, pk, sk);
    console.log(`Image ${opts.unlock} unlocked.`);
    return;
  }

  // Publish image
  if (opts.publish) {
    if (!opts.sourceType) {
      console.error('Error: --source-type required for --publish');
      process.exit(2);
    }
    const pubOpts = { publicKey: pk, secretKey: sk };
    if (opts.name) pubOpts.name = opts.name;
    if (opts.description) pubOpts.description = opts.description;
    const result = await imagePublish(opts.sourceType, opts.publish, pubOpts);
    // POST /images is async and returns job_id; fall back to id/image_id.
    const imageId = result.job_id || result.id || result.image_id;
    console.log(`Image published: ${imageId}`);
    return;
  }

  // Set visibility
  if (opts.visibility && opts.visibilityMode) {
    if (!['private', 'unlisted', 'public'].includes(opts.visibilityMode)) {
      console.error('Error: visibility must be private, unlisted, or public');
      process.exit(2);
    }
    await setImageVisibility(opts.visibility, opts.visibilityMode, pk, sk);
    console.log(`Image ${opts.visibility} visibility set to ${opts.visibilityMode}.`);
    return;
  }

  // Spawn from image
  if (opts.spawn) {
    if (!opts.name) {
      console.error('Error: --name required for --spawn');
      process.exit(2);
    }
    const spawnOpts = { publicKey: pk, secretKey: sk, name: opts.name };
    if (opts.ports) {
      spawnOpts.ports = parsePorts(opts.ports);
    }
    const result = await spawnFromImage(opts.spawn, spawnOpts);
    const serviceId = result.service_id || result.id;
    console.log(`Service spawned: ${serviceId}`);
    return;
  }

  // Clone image
  if (opts.clone) {
    const cloneOpts = { publicKey: pk, secretKey: sk };
    if (opts.name) cloneOpts.name = opts.name;
    if (opts.description) cloneOpts.description = opts.description;
    const result = await cloneImage(opts.clone, cloneOpts);
    const imageId = result.id || result.image_id;
    console.log(`Image cloned: ${imageId}`);
    return;
  }

  const needKey = (flag, key) => {
    if (!key) {
      console.error(`Error: ${flag} requires <id> <api_key>`);
      process.exit(2);
    }
  };

  // Grant image access
  if (opts.grant) {
    needKey('--grant', opts.trustedKey);
    await grantImageAccess(opts.grant, opts.trustedKey, pk, sk);
    console.log(`Image ${opts.grant} access granted to ${opts.trustedKey}.`);
    return;
  }

  // Revoke image access
  if (opts.revoke) {
    needKey('--revoke', opts.trustedKey);
    await revokeImageAccess(opts.revoke, opts.trustedKey, pk, sk);
    console.log(`Image ${opts.revoke} access revoked from ${opts.trustedKey}.`);
    return;
  }

  // List trusted API keys
  if (opts.trusted) {
    const keys = await listImageTrusted(opts.trusted, pk, sk);
    if (!keys || keys.length === 0) {
      console.log('No trusted API keys.');
    } else {
      for (const k of keys) {
        console.log(typeof k === 'string' ? k : (k.api_key || k.trusted_api_key || JSON.stringify(k)));
      }
    }
    return;
  }

  // Transfer image ownership
  if (opts.transfer) {
    needKey('--transfer', opts.trustedKey);
    await transferImage(opts.transfer, opts.trustedKey, pk, sk);
    console.log(`Image ${opts.transfer} transferred to ${opts.trustedKey}.`);
    return;
  }

  // No action specified
  console.error('Error: No image action specified. Use --list [--owned|--shared|--public], --info, --delete, --publish,');
  console.error('       --visibility, --grant, --revoke, --trusted, --transfer, --spawn, or --clone.');
  process.exit(2);
}

/**
 * Handle key command.
 */
/**
 * Billing from a /keys/validate payload: `billing` when set, else derived from the
 * deprecated `tier` (-1 free, 0 demo, other credit), else 'N/A'.
 */
function keyBilling(data) {
  if (typeof data.billing === 'string' && data.billing) return data.billing;
  if (typeof data.tier === 'number') return data.tier === -1 ? 'free' : data.tier === 0 ? 'demo' : 'credit';
  return 'N/A';
}

/**
 * True only for an absolute http:// or https:// URL with a host and no
 * control or whitespace characters (safe to hand to a browser launcher as a
 * single argv element).
 */
function isSafeBrowserUrl(url) {
  if (typeof url !== 'string' || !url || /[\s\x00-\x1f\x7f-\x9f]/.test(url)) return false;
  let parsed;
  try { parsed = new URL(url); } catch (e) { return false; }
  return (parsed.protocol === 'http:' || parsed.protocol === 'https:') && !!parsed.hostname;
}

/**
 * Handle key --buy-credit: open our portal's buy credit page.
 * Launches the opener with an argv array (no shell): rundll32 on Windows,
 * never explorer or `cmd /c start`.
 */
async function handleKeyBuyCredit(opts) {
  const [pk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);
  const url = buyCreditUrl(pk, PORTAL_BASE);
  if (!isSafeBrowserUrl(url)) {
    console.error(`Error: refusing to open unsafe buy credit URL (must be http(s) with a host, no whitespace or control characters): ${JSON.stringify(url)}`);
    process.exit(1);
  }
  console.log('Opening buy credit page in browser...');
  console.log(`If browser doesn't open, visit: ${url}`);
  try {
    const { spawn } = await import('child_process');
    const [opener, ...openerArgs] = process.platform === 'darwin' ? ['open', url]
      : process.platform === 'win32' ? ['rundll32', 'url.dll,FileProtocolHandler', url]
      : ['xdg-open', url];
    const child = spawn(opener, openerArgs, { stdio: 'ignore', detached: true, shell: false, windowsHide: true });
    child.on('error', () => {});
    child.unref();
  } catch (e) {
    // no browser: the URL above is enough
  }
}

async function handleKey(opts) {
  const [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);
  const urlPath = '/keys/validate';
  const timestamp = Math.floor(Date.now() / 1000);
  let status;
  let data = {};
  let headers = null;
  let text = '';
  try {
    const response = await fetch(`${API_BASE}${urlPath}`, {
      method: 'POST',
      headers: {
        'Authorization': `Bearer ${pk}`,
        'X-Timestamp': timestamp.toString(),
        'X-Signature': await signRequest(sk, timestamp, 'POST', urlPath, ''),
        'Content-Type': 'application/json',
        'User-Agent': 'un-js/2.0',
      },
      body: '',
      redirect: 'manual',
      signal: AbortSignal.timeout(30000),
    });
    status = response.status;
    headers = response.headers;
    text = await response.text();
    try { data = JSON.parse(text) || {}; } catch (e) { data = {}; }
  } catch (err) {
    console.error(`Error: ${err.message}`);
    process.exit(1);
  }
  printKeyResult(status, data, pk, headers, text);
}

/**
 * Print a /keys/validate answer per CLI_SPEC.md (`un key` output); exits non-zero
 * unless our key validated.
 */
function printKeyResult(status, data, pk, headers = null, text = '') {
  let state;
  let reason;
  if (status === 200) {
    state = data.status || (data.valid ? 'active' : 'invalid');
    reason = `status ${state}`;
  } else if (status === 401) {
    reason = String(data.error || 'unauthorized');
    state = { ':expired': 'expired', 'expired': 'expired', ':suspended': 'suspended', 'suspended': 'suspended' }[reason] || 'invalid';
  } else if (status === 402 || status === 403 || status === 429) {
    // Payment required / credit-403 / rate limit: name our buy URL & Retry-After.
    console.error(formatHttpError(apiErrorFromParts(status, headers, text)));
    process.exit(4);
  } else {
    console.error(`Error: HTTP ${status} ${data.error || data.message || ''}`.trim());
    process.exit(4);
  }
  if (state !== 'active') {
    if (state === 'expired') {
      console.log('Expired');
      console.log(`Public Key: ${pk}`);
      console.log(`To buy credit: Visit ${buyCreditUrl(pk, PORTAL_BASE)}`);
    } else if (state === 'suspended') {
      console.log('Suspended');
      console.log(`Public Key: ${pk}`);
    } else {
      console.log('Invalid');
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
  console.log('Valid');
  console.log(`Public Key: ${pk}`);
  const billing = keyBilling(data);
  console.log(`Billing: ${billing}`);
  console.log(`Concurrency: ${data.concurrency !== undefined && data.concurrency !== null ? data.concurrency : 'N/A'}`);
  if (billing === 'credit' && data.credit_balance_usd !== undefined && data.credit_balance_usd !== null) {
    console.log(`Credit: $${data.credit_balance_usd}`);
  }
  console.log(`Status: ${data.status || 'N/A'}`);
  console.log(`Expires: ${expires}`);
  console.log(`Time Remaining: ${remaining}`);
}

/**
 * The accounts.csv the CLI's credentials came from, or null (flags / env vars).
 * Mirrors resolveCredentials' tiers.
 */
function credentialsCsvPath(opts) {
  if (opts.publicKey && opts.secretKey) return null;
  const hasAccount = opts.accountIndex !== undefined && opts.accountIndex >= 0;
  if (!hasAccount && process.env.UNSANDBOX_PUBLIC_KEY && process.env.UNSANDBOX_SECRET_KEY) return null;
  const envAcc = process.env.UNSANDBOX_ACCOUNT;
  const index = hasAccount ? opts.accountIndex : ((envAcc && /^\d+$/.test(envAcc)) ? parseInt(envAcc, 10) : 0);
  for (const p of [homeAccountsCsvPath(), 'accounts.csv']) {
    if (p && loadCredentialsFromCsv(p, index)) return p;
  }
  return null;
}

/**
 * Replace the secret on the line whose first field is publicKey. Every other
 * line, field, comment and the order stay as they are. Temp file (0600) + rename.
 */
function rewriteAccountsCsv(csvPath, publicKey, newSecret) {
  const lines = readPrivateNoFollow(csvPath).split('\n');
  let changed = false;
  for (let i = 0; i < lines.length; i++) {
    const trimmed = lines[i].trim();
    if (!trimmed || trimmed.startsWith('#')) continue;
    const fields = lines[i].split(',');
    if (fields.length >= 2 && fields[0].trim() === publicKey) {
      fields[1] = newSecret;
      lines[i] = fields.join(',');
      changed = true;
      break;
    }
  }
  if (!changed) return false;
  writePrivateAtomic(csvPath, lines.join('\n'));
  return true;
}

/**
 * Handle key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
 */
async function handleKeyRotate(opts) {
  const [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);
  const urlPath = '/keys/self/rotate-secret';
  const body = '{}';
  // null when HOME is unset/empty: no challenge file can be stored or read
  const unsandboxDir = getUnsandboxDir();
  const challengeFile = unsandboxDir && path.join(unsandboxDir,
    'rotate-' + crypto.createHash('sha256').update(pk).digest('hex').slice(0, 16) + '.challenge');

  const post = async (otp, challenge) => {
    const timestamp = Math.floor(Date.now() / 1000);
    const headers = {
      'Authorization': `Bearer ${pk}`,
      'X-Timestamp': timestamp.toString(),
      'X-Signature': await signRequest(sk, timestamp, 'POST', urlPath, body),
      'Content-Type': 'application/json',
      'User-Agent': 'un-js/2.0',
    };
    if (otp) {
      headers['X-Sudo-OTP'] = otp;
      headers['X-Sudo-Challenge'] = challenge || '';
    }
    const response = await fetch(`${API_BASE}${urlPath}`, {
      method: 'POST', headers, body, redirect: 'manual', signal: AbortSignal.timeout(120000),
    });
    const text = await response.text();
    let data = {};
    try { data = JSON.parse(text) || {}; } catch (e) { data = {}; }
    return { status: response.status, data, headers: response.headers, text };
  };

  const fail = (resp) => {
    if (resp.status === 403 && resp.data.error === 'email_required') {
      console.error('Error: this key has no email; add one or use POST /keys/recover');
      process.exit(3);
    }
    if (resp.status === 401) {
      console.error('Error: authentication failed');
      process.exit(3);
    }
    if (resp.status === 402 || resp.status === 403 || resp.status === 429) {
      console.error(formatHttpError(apiErrorFromParts(resp.status, resp.headers, resp.text)));
      process.exit(4);
    }
    console.error(`Error: ${resp.data.message || resp.data.error || 'HTTP ' + resp.status}`);
    process.exit(4);
  };

  let resp;
  if (opts.otp) {
    let challenge;
    try {
      if (!challengeFile) throw new Error('No home directory');
      // Refuse to follow a symlink planted at the challenge path
      challenge = readPrivateNoFollow(challengeFile).trim();
    } catch (e) {
      console.error('Error: no rotation in progress; run: un key --rotate');
      process.exit(2);
    }
    resp = await post(opts.otp.trim(), challenge);
    // Keep the challenge on 400/401/403/429/5xx so the user can retry; only
    // drop it on success or when the server says it is gone (404/410).
    if ((resp.status >= 200 && resp.status < 300) || resp.status === 404 || resp.status === 410) {
      try { fs.unlinkSync(challengeFile); } catch (e) { /* already gone */ }
    }
  } else {
    resp = await post();
    if (resp.status === 428) {
      const challenge = resp.data.challenge_id || '';
      if (process.stdin.isTTY) {
        console.error('One-time code emailed to the key owner.');
        const readline = await import('readline');
        const rl = readline.createInterface({ input: process.stdin, output: process.stderr });
        const otp = await new Promise((resolve) => {
          let settled = false;
          const finish = (val) => {
            if (!settled) {
              settled = true;
              resolve(val);
            }
          };
          rl.once('close', () => finish(''));
          rl.question('Code: ', (answer) => { rl.close(); finish(answer.trim()); });
        });
        if (!otp) {
          console.error('Error: cancelled');
          process.exit(1);
        }
        resp = await post(otp, challenge);
      } else {
        if (!challengeFile) {
          console.error('Error: HOME is not set; cannot store the rotation challenge. Re-run from a terminal to enter the code.');
          process.exit(2);
        }
        fs.mkdirSync(unsandboxDir, { recursive: true, mode: 0o700 });
        fs.chmodSync(unsandboxDir, 0o700);
        writePrivateAtomic(challengeFile, challenge);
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

  let updatedPath = null;
  try {
    const csvPath = credentialsCsvPath(opts);
    if (csvPath && rewriteAccountsCsv(csvPath, pk, newSecret)) {
      updatedPath = csvPath;
    }
  } catch (err) {
    console.error(`Warning: failed to update accounts.csv: ${err.message}`);
  }
  if (updatedPath) {
    console.log(`Secret rotated. Updated ${updatedPath} (public key ${pk}).`);
  } else {
    console.log(`New secret (shown once, store it now): ${newSecret}`);
    console.log('Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.');
  }
}

/**
 * Handle languages command.
 */
async function handleLanguages(opts) {
  const [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);
  const languages = await getLanguages(pk, sk);

  if (opts.json) {
    // Output as JSON array
    console.log(JSON.stringify(languages));
  } else {
    // Output one language per line (pipe-friendly)
    for (const lang of languages) {
      console.log(lang);
    }
  }
}

/**
 * Handle execute command (default).
 */
async function handleExecute(opts) {
  let [pk, sk] = resolveCredentials(opts.publicKey, opts.secretKey, opts.accountIndex);

  let code;
  let language;

  // Inline code with -s flag
  if (opts.shell && opts.positional.length > 0) {
    language = opts.shell;
    code = opts.positional[0];
  }
  // File execution
  else if (opts.positional.length > 0) {
    const filePath = opts.positional[0];
    language = detectLanguage(filePath);
    if (!language) {
      console.error(`Error: Could not detect language for file: ${filePath}`);
      console.error('Use -s <language> to specify explicitly.');
      process.exit(2);
    }
    code = fs.readFileSync(filePath, 'utf-8');
  } else {
    console.error('Error: No source file or inline code provided.');
    console.error('Use: node un.js <file> or node un.js -s <lang> "<code>"');
    process.exit(2);
  }

  // Build execution options
  const execPayload = {
    language,
    code,
  };

  // Add environment variables
  if (opts.env.length > 0) {
    execPayload.env = {};
    for (const e of opts.env) {
      const idx = e.indexOf('=');
      if (idx > 0) {
        execPayload.env[e.substring(0, idx)] = e.substring(idx + 1);
      }
    }
  }

  // Add network mode if not default
  if (opts.network !== 'zerotrust') {
    execPayload.network_mode = opts.network;
  }
  // Add input files: -f places basename in /tmp/, -F preserves our relative path
  const inputFiles = [];
  for (const fpath of opts.files || []) {
    inputFiles.push({
      filename: path.basename(fpath),
      content: fs.readFileSync(fpath).toString('base64'),
    });
  }
  for (const fpath of opts.filesWithPath || []) {
    inputFiles.push({
      filename: fpath,
      content: fs.readFileSync(fpath).toString('base64'),
    });
  }
  if (inputFiles.length > 0) execPayload.input_files = inputFiles;

  // Add vCPU count when above our default of 1
  if (opts.vcpu && opts.vcpu > 1) execPayload.vcpu = opts.vcpu;
  if (opts.os) execPayload.os = opts.os;
  // -a requests artifacts; -o DIR implies -a
  const wantArtifacts = Boolean(opts.artifacts || opts.output);
  if (wantArtifacts) execPayload.return_artifact = true;

  // Execute code
  const [resolvedPk, resolvedSk] = resolveCredentials(pk, sk);
  const result = await makeRequest('POST', '/execute', resolvedPk, resolvedSk, execPayload);

  // If job_id returned, wait for completion
  let finalResult = result;
  const terminalStates = ['completed', 'failed', 'timeout', 'cancelled'];
  if (result.job_id && ((result.stdout === undefined && !terminalStates.includes(result.status)) ||
      ['pending', 'running', 'queued'].includes(result.status))) {
    finalResult = await waitForJob(result.job_id, resolvedPk, resolvedSk);
  }

  // Output results
  if (finalResult.stdout) {
    process.stdout.write(finalResult.stdout);
  }
  if (finalResult.stderr) {
    process.stderr.write(finalResult.stderr);
  }

  // Print summary
  console.log('---');
  if (finalResult.exit_code !== undefined) {
    console.log(`Exit code: ${finalResult.exit_code}`);
  }
  if (finalResult.execution_time_ms !== undefined) {
    console.log(`Execution time: ${finalResult.execution_time_ms}ms`);
  } else if (finalResult.duration_ms !== undefined) {
    console.log(`Execution time: ${finalResult.duration_ms}ms`);
  }

  let artifactFailures = 0;
  if (wantArtifacts && Array.isArray(finalResult.artifacts)) {
    artifactFailures = saveArtifacts(finalResult.artifacts, opts.output);
  }

  // Propagate non-zero exit codes clamped into 1..255 (1 on failed/timeout/cancelled)
  const execCode = Number(finalResult.exit_code);
  let execExit = 0;
  if (Number.isFinite(execCode) && execCode !== 0) {
    const truncated = Math.trunc(execCode);
    execExit = (truncated >= 1 && truncated <= 255) ? truncated : 1;
  } else if (['failed', 'timeout', 'cancelled'].includes(finalResult.status)) {
    execExit = 1;
  }
  if (execExit !== 0) {
    process.exit(execExit);
  }
  if (artifactFailures > 0) {
    process.exit(1);
  }
}

/**
 * Main CLI entry point.
 */
// ============================================================================
// `un paas logs` - mirrors the C client's flags, output and exit codes
// ============================================================================

const PAAS_LOGS_HELP = `Usage: un.js paas logs [options]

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

/** Default cursor file path, or null when HOME is unset/empty (never write into CWD). */
function logCursorPath() {
  const home = process.env.HOME;
  if (!home) return null;
  return path.join(home, '.unsandbox', 'paas_log_cursor');
}

/** Read cursor file cursorPath (symlinks refused) as a since= window, or null. */
function readLogCursor(cursorPath) {
  if (!cursorPath) return null;
  try {
    const ts = parseInt(readPrivateNoFollow(cursorPath).trim(), 10);
    if (!(ts > 0)) return null;
    return `${Math.max(5, Math.floor(Date.now() / 1000) - ts)}s`;
  } catch (e) {
    return null;
  }
}

/**
 * Record now in cursor file cursorPath (atomic 0600, symlinks refused).
 * ~/.unsandbox is created 0700 only for our default path; the parent of a
 * user-specified --cursor-file is never created or chmodded.
 */
function writeLogCursor(cursorPath, isDefault) {
  if (!cursorPath) return;
  try {
    if (isDefault) fs.mkdirSync(path.dirname(cursorPath), { recursive: true, mode: 0o700 });
    writePrivateAtomic(cursorPath, `${Math.floor(Date.now() / 1000)}\n`);
  } catch (e) { /* best effort */ }
}

async function httpErrorText(response) {
  return formatHttpError(await apiErrorFromResponse(response));
}

async function paasCommand(argv) {
  if (argv.length === 0) {
    console.error('Usage: un.js paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs');
    return 1;
  }
  if (argv[0] !== 'logs') {
    console.error(`Error: Unknown paas command '${argv[0]}'`);
    return 1;
  }
  let source = 'all', lines = 100, since = null, grep = null, level = null;
  let follow = false, asJson = false, pk = null, sk = null, account;
  let cursorFile = null;
  const a = argv.slice(1);
  const clamp = (v) => Math.max(1, Math.min(10000, parseInt(v, 10) || 0));
  for (let i = 0; i < a.length; i++) {
    const has = i + 1 < a.length;
    const x = a[i];
    if (x === '-p' && has) pk = a[++i];
    else if (x === '-k' && has) sk = a[++i];
    else if (x === '--account') {
      if (!has) { console.error('Error: --account requires a non-negative integer'); process.exit(1); }
      const raw = a[++i];
      if (!/^\d+$/.test(raw)) { console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`); process.exit(1); }
      account = parseInt(raw, 10);
    }
    else if (x.startsWith('--account=')) {
      const raw = x.slice('--account='.length);
      if (!/^\d+$/.test(raw)) { console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`); process.exit(1); }
      account = parseInt(raw, 10);
    }
    else if (x === '--source' && has) source = a[++i];
    else if (x === '--all') source = 'all';
    else if (x === '--api') source = 'api';
    else if (x === '--portal') source = 'portal';
    else if (x === '--pool' && has) source = `pool/${a[++i]}`;
    else if ((x === '--lines' || x === '-n') && has) lines = clamp(a[++i]);
    else if (x === '--since' && has) since = a[++i];
    else if (x === '--grep' && has) grep = a[++i];
    else if ((x === '--level' || x === '-l') && has) level = a[++i];
    else if (x === '--follow' || x === '-f') follow = true;
    else if (x === '--json') asJson = true;
    else if (x === '--cursor-file' && has) { const v = a[++i]; if (v) cursorFile = path.resolve(v); }
    else if (x.startsWith('--cursor-file=')) { const v = x.slice('--cursor-file='.length); if (v) cursorFile = path.resolve(v); }
    else if (x === '-h' || x === '--help') { console.error(PAAS_LOGS_HELP); return 0; }
  }
  const cursorDefault = cursorFile === null;
  const cursorPath = cursorDefault ? logCursorPath() : cursorFile;
  let publicKey, secretKey;
  try {
    [publicKey, secretKey] = resolveCredentials(pk, sk, account);
  } catch (e) {
    console.error(`Error: ${e.message}`);
    return 1;
  }
  let urlPath;
  try {
    urlPath = logsPath(source, follow);
  } catch (e) {
    console.error(`Error: ${e.message}`);
    return 1;
  }
  if (since === null) since = readLogCursor(cursorPath) || '5m';
  if (follow) return paasLogsFollow(source, grep, level, publicKey, secretKey);

  let response;
  try {
    response = await portalLogsGet(urlPath, logsQuery({ lines, since, grep, level }), publicKey, secretKey);
  } catch (e) {
    console.error(`Error: Network error fetching logs: ${e.cause ? e.cause.message : e.message}`);
    return 1;
  }
  if (response.status !== 200) {
    console.error(await httpErrorText(response));
    return 1;
  }
  const text = await response.text();
  writeLogCursor(cursorPath, cursorDefault);
  if (asJson) {
    console.log(text);
    return 0;
  }
  let entries;
  try {
    entries = JSON.parse(text).lines;
    if (!Array.isArray(entries)) throw new Error('no lines');
  } catch (e) {
    console.error('Error: Invalid response format');
    return 1;
  }
  for (const e of entries) {
    if (e && typeof e === 'object') {
      if (e.source != null) console.log(`${String(e.source).padEnd(12)} ${e.line ?? ''}`);
      else console.log(e.line ?? '');
    } else {
      console.log(e);
    }
  }
  return 0;
}

async function paasLogsFollow(source, grep, level, publicKey, secretKey) {
  let urlPath;
  try {
    urlPath = logsPath(source, true);
  } catch (e) {
    console.error(`Error: ${e.message}`);
    return 1;
  }
  console.error(`Streaming ${source} logs... (Ctrl+C to stop)`);
  process.on('SIGINT', () => process.exit(0));
  let delay = 2, lastRecv = 0, reconnect = false;
  for (;;) {
    let since = null;
    if (reconnect && lastRecv > 0) since = `${Math.max(10, Math.floor(Date.now() / 1000 - lastRecv) + 5)}s`;
    const connected = Date.now();
    try {
      // fresh signature each connection (timestamps expire)
      const response = await portalLogsGet(urlPath, logsQuery({ grep, level, since }), publicKey, secretKey, true);
      const status = response.status;
      if (status === 401 || status === 403) {
        const err = await apiErrorFromResponse(response);
        console.error(err instanceof PaymentRequiredError ? formatHttpError(err) : `Error: HTTP ${status} (auth failed)`);
        return 1;
      }
      if (status === 200) {
        for await (const e of sseEntries(response)) {
          console.log(e.source != null ? `${String(e.source).padEnd(12)} ${e.line}` : e.line);
          lastRecv = Date.now() / 1000;
        }
      } else if (status < 500) {
        console.error(await httpErrorText(response));
        return 1;
      }
    } catch (e) { /* dropped connection: reconnect silently */ }
    if (Date.now() - connected > 30000) delay = 2;
    await sleep(delay * 1000);
    delay = Math.min(30, delay * 2);
    reconnect = true;
  }
}

async function cliMain() {
  const args = process.argv.slice(2);

  let paasIdx = 0;
  let preAccount = null;
  while (paasIdx < args.length) {
    if (args[paasIdx] === '--account') {
      if (paasIdx + 1 >= args.length) {
        console.error('Error: --account requires a non-negative integer');
        process.exit(1);
      }
      const raw = args[paasIdx + 1];
      if (!/^\d+$/.test(raw)) {
        console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`);
        process.exit(1);
      }
      preAccount = raw;
      paasIdx += 2;
    } else if (args[paasIdx].startsWith('--account=')) {
      const raw = args[paasIdx].slice('--account='.length);
      if (!/^\d+$/.test(raw)) {
        console.error(`Error: invalid --account '${raw}' (expected non-negative integer)`);
        process.exit(1);
      }
      preAccount = raw;
      paasIdx += 1;
    } else {
      break;
    }
  }

  if (args[paasIdx] === 'paas') {
    const paasRest = args.slice(paasIdx + 1);
    const paasArgs = (preAccount !== null && paasRest[0] === 'logs')
      ? [paasRest[0], '--account', preAccount, ...paasRest.slice(1)]
      : paasRest;
    process.exitCode = await paasCommand(paasArgs);
    return;
  }

  if (args.length === 0) {
    console.log(HELP_TEXT);
    process.exit(0);
  }

  const opts = parseArgs(args);

  if (opts.help) {
    console.log(HELP_TEXT);
    process.exit(0);
  }

  try {
    switch (opts.command) {
      case 'session':
        await handleSession(opts);
        break;
      case 'service':
        await handleService(opts);
        break;
      case 'snapshot':
        await handleSnapshot(opts);
        break;
      case 'image':
        await handleImage(opts);
        break;
      case 'key':
        if (opts.rotate) {
          await handleKeyRotate(opts);
        } else if (opts.buyCredit) {
          await handleKeyBuyCredit(opts);
        } else {
          await handleKey(opts);
        }
        break;
      case 'languages':
        await handleLanguages(opts);
        break;
      default:
        await handleExecute(opts);
    }
  } catch (err) {
    if (err instanceof CredentialsError) {
      console.error(`Error: ${err.message}`);
      process.exit(3);
    } else if (err instanceof UnsandboxAPIError) {
      if (err.status === 401) {
        console.error('Error: Authentication failed. Check your API keys.');
        process.exit(3);
      }
      console.error(formatHttpError(err));
      process.exit(err.status === 403 && !(err instanceof PaymentRequiredError) ? 3 : 4);
    } else if (err.message && err.message.includes('HTTP 401')) {
      console.error('Error: Authentication failed. Check your API keys.');
      process.exit(3);
    } else if (err.message && err.message.includes('HTTP 403')) {
      console.error('Error: Access denied.');
      process.exit(3);
    } else if (err.message && err.message.includes('HTTP 404')) {
      console.error('Error: Resource not found.');
      process.exit(4);
    } else if (err.message && err.message.includes('timeout')) {
      console.error('Error: Request timeout.');
      process.exit(5);
    } else {
      console.error(`Error: ${err.message}`);
      process.exit(1);
    }
  }
}

// CLI entry point - detect if running as main module (ESM) [Node.js only]
// In ESM, we use import.meta.url to check if this is the main module
if (IS_NODE) {
  const isMain = process.argv[1] && (
    process.argv[1].endsWith('/un.js') ||
    process.argv[1].endsWith('\\un.js') ||
    import.meta.url === `file://${process.argv[1]}`
  );

  if (isMain) {
    cliMain().catch((err) => {
      console.error('Error:', err.message);
      process.exit(1);
    });
  }
}
