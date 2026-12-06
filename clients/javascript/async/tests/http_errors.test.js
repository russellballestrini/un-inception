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
 * Offline tests: typed 402/403/429 errors, upgrade hints, bounded 429 retry in
 * waitForJob, redirect: 'manual' on every signed request, 204 / empty bodies,
 * & un.c extension parity. No network: globalThis.fetch is a scripted fake.
 */

import * as un from '../src/un_async.js';

// Extension map from clients/c/src/un.c detect_language_from_extension()
const UN_C_EXTENSIONS = {
  '4th': 'forth',
  'awk': 'awk',
  'bash': 'bash',
  'cbl': 'cobol',
  'c': 'c',
  'cc': 'cpp',
  'cjs': 'javascript',
  'cl': 'commonlisp',
  'clj': 'clojure',
  'cob': 'cobol',
  'cpp': 'cpp',
  'cr': 'crystal',
  'cs': 'csharp',
  'cxx': 'cpp',
  'dart': 'dart',
  'd': 'd',
  'erl': 'erlang',
  'ex': 'elixir',
  'exs': 'elixir',
  'f03': 'fortran',
  'f08': 'fortran',
  'f90': 'fortran',
  'f95': 'fortran',
  'f': 'fortran',
  'forth': 'forth',
  'fs': 'fsharp',
  'fsx': 'fsharp',
  'fth': 'forth',
  'go': 'go',
  'groovy': 'groovy',
  'hs': 'haskell',
  'java': 'java',
  'jl': 'julia',
  'js': 'javascript',
  'kt': 'kotlin',
  'kts': 'kotlin',
  'lisp': 'commonlisp',
  'lsp': 'lumbda',
  'lua': 'lua',
  'mjs': 'javascript',
  'ml': 'ocaml',
  'm': 'objc',
  'nim': 'nim',
  'p6': 'raku',
  'php': 'php',
  'pl6': 'raku',
  'pl': 'perl',
  'pm': 'perl',
  'p': 'prolog',
  'pro': 'prolog',
  'ps1': 'powershell',
  'py': 'python',
  'rakumod': 'raku',
  'raku': 'raku',
  'rb': 'ruby',
  'r': 'r',
  'rs': 'rust',
  'scm': 'scheme',
  'sh': 'bash',
  'ss': 'scheme',
  'tcl': 'tcl',
  'ts': 'typescript',
  'v': 'v',
  'zig': 'zig',
};

const PK = 'unsb-pk-test-test-test-test';
const SK = 'unsb-sk-test0-test0-test0-test0';

function fakeResponse(status, body = '', headers = {}) {
  const text = typeof body === 'string' ? body : JSON.stringify(body);
  return {
    status,
    type: 'basic',
    headers: new Headers(headers),
    text: async () => text,
    json: async () => JSON.parse(text),
  };
}

let realFetch;
let realSetTimeout;
let calls;
let queue;
let sleeps;

beforeEach(() => {
  calls = [];
  queue = [];
  sleeps = [];
  realFetch = globalThis.fetch;
  realSetTimeout = globalThis.setTimeout;
  globalThis.fetch = async (url, options) => {
    calls.push({ url, options });
    return queue.shift();
  };
  // Run timers immediately, recording requested delays (polling + 429 backoff).
  globalThis.setTimeout = (fn, ms) => {
    sleeps.push(ms);
    return realSetTimeout(fn, 0);
  };
});

afterEach(() => {
  globalThis.fetch = realFetch;
  globalThis.setTimeout = realSetTimeout;
});

describe('typed HTTP errors', () => {
  test('402 carries message, error, buy_credit_url & balance', () => {
    const body = { error: 'out_of_credit', message: 'No credit left',
      buy_credit_url: 'https://unsandbox.com/buy', balance: 0 };
    const err = un.apiErrorFromParts(402, {}, JSON.stringify(body));
    expect(err).toBeInstanceOf(un.PaymentRequiredError);
    expect(err).toBeInstanceOf(un.UnsandboxAPIError);
    expect(err.status).toBe(402);
    expect(err.error).toBe('out_of_credit');
    expect(err.buyCreditUrl).toBe('https://unsandbox.com/buy');
    expect(err.balance).toBe(0);
    expect(err.body).toBe(JSON.stringify(body));
  });

  test('credit-required 403 is PaymentRequiredError via fund.card_url', () => {
    const err = un.apiErrorFromParts(403, {},
      JSON.stringify({ error: 'credit_required', fund: { card_url: 'https://unsandbox.com/card' } }));
    expect(err).toBeInstanceOf(un.PaymentRequiredError);
    expect(err.buyCreditUrl).toBe('https://unsandbox.com/card');
  });

  test('plain 403 is not collapsed into a payment error', () => {
    const err = un.apiErrorFromParts(403, {}, JSON.stringify({ error: 'forbidden', message: 'nope' }));
    expect(err).not.toBeInstanceOf(un.PaymentRequiredError);
    expect(err.status).toBe(403);
    expect(un.formatHttpError(err)).toContain('nope');
  });

  test('topup_url fallback', () => {
    const err = un.apiErrorFromParts(402, {}, JSON.stringify({ topup_url: 'https://t.example/u' }));
    expect(err.buyCreditUrl).toBe('https://t.example/u');
  });

  test('429 Retry-After header wins over retry_after_s', () => {
    const err = un.apiErrorFromParts(429, { 'Retry-After': '7' }, JSON.stringify({ retry_after_s: 3 }));
    expect(err).toBeInstanceOf(un.RateLimitedError);
    expect(err.retryAfter).toBe(7);
  });

  test('429 retry_after_s from JSON body', () => {
    const err = un.apiErrorFromParts(429, {}, JSON.stringify({ retry_after_s: 3 }));
    expect(err.retryAfter).toBe(3);
  });

  test('formatHttpError prints our buy-credit URL', () => {
    const err = un.apiErrorFromParts(402, {},
      JSON.stringify({ message: 'Out', buy_credit_url: 'https://unsandbox.com/buy' }));
    const text = un.formatHttpError(err);
    expect(text).toContain('https://unsandbox.com/buy');
    expect(text).not.toContain('auth failed');
  });

  test('getJob surfaces typed error with body', async () => {
    queue.push(fakeResponse(402, { error: 'out_of_credit', buy_credit_url: 'https://unsandbox.com/buy' }));
    await expect(un.getJob('j0', PK, SK)).rejects.toBeInstanceOf(un.PaymentRequiredError);
  });
});

describe('redirects & empty bodies', () => {
  test("every signed request uses redirect: 'manual'", async () => {
    queue.push(fakeResponse(200, { status: 'running' }));
    queue.push(fakeResponse(200, { job_id: 'x' }));
    await un.getJob('j1', PK, SK);
    expect(await un.executeAsync('python', 'print(1)', PK, SK)).toBe('x');
    expect(calls.length).toBeGreaterThanOrEqual(2);
    for (const c of calls) expect(c.options.redirect).toBe('manual');
  });

  test('3xx raises instead of following', async () => {
    queue.push(fakeResponse(302, '', { Location: 'https://evil.example/' }));
    const err = await un.getJob('j1', PK, SK).catch((e) => e);
    expect(err).toBeInstanceOf(un.UnsandboxAPIError);
    expect(err.status).toBe(302);
    expect(calls.length).toBe(1);
  });

  test('opaqueredirect raises', async () => {
    await expect(un.readJsonResponse({ type: 'opaqueredirect', status: 0, headers: new Headers(),
      text: async () => '' })).rejects.toBeInstanceOf(un.UnsandboxAPIError);
  });

  test('204 & empty bodies resolve to {}', async () => {
    expect(await un.readJsonResponse(fakeResponse(204, ''))).toEqual({});
    expect(await un.readJsonResponse(fakeResponse(200, '  '))).toEqual({});
  });
});

describe('waitForJob bounded 429 retry', () => {
  test('retries 429 using Retry-After then completes', async () => {
    queue.push(fakeResponse(429, { retry_after_s: 1 }));
    queue.push(fakeResponse(429, '', { 'Retry-After': '2' }));
    queue.push(fakeResponse(200, { job_id: 'j1', status: 'completed', stdout: 'ok' }));
    const result = await un.waitForJob('j1', PK, SK);
    expect(result.status).toBe('completed');
    expect(sleeps).toContain(1000);
    expect(sleeps).toContain(2000);
  });

  test('gives up after bounded retries with our job ID attached', async () => {
    for (let i = 0; i < 11; i++) queue.push(fakeResponse(429, { error: 'rate_limited' }));
    const err = await un.waitForJob('j2', PK, SK).catch((e) => e);
    expect(err).toBeInstanceOf(un.RateLimitedError);
    expect(err.jobId).toBe('j2');
    expect(err.message).toContain('j2');
    expect(calls.length).toBe(11);
    expect(Math.max(...sleeps)).toBeLessThanOrEqual(60000);
  });

  test('non-429 errors are not retried', async () => {
    queue.push(fakeResponse(402, { error: 'out_of_credit' }));
    await expect(un.waitForJob('j3', PK, SK)).rejects.toBeInstanceOf(un.PaymentRequiredError);
    expect(calls.length).toBe(1);
  });
});

describe('language detection parity with un.c', () => {
  test.each(Object.entries(UN_C_EXTENSIONS))('.%s -> %s', (ext, lang) => {
    expect(un.detectLanguage(`file.${ext}`)).toBe(lang);
  });

  test('.lsp is lumbda', () => {
    expect(un.detectLanguage('prog.lsp')).toBe('lumbda');
  });
});
