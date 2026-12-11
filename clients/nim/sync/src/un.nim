# PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
#
# This is free public domain software for the public good of a permacomputer hosted
# at permacomputer.com - an always-on computer by the people, for the people. One
# which is durable, easy to repair, and distributed like tap water for machine
# learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around four values:
#
#   TRUTH    - First principles, math & science, open source code freely distributed
#   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE     - Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across 42+
# programming languages through a unified interface, accessible to all. Code is
# seeds to sprout on any abandoned technology.
#
# Learn more: https://www.permacomputer.com
#
# Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
# software, either in source code form or as a compiled binary, for any purpose,
# commercial or non-commercial, and by any means.
#
# NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
#
# That said, our permacomputer's digital membrane stratum continuously runs unit,
# integration, and functional tests on all of it's own software - with our
# permacomputer monitoring itself, repairing itself, with minimal human in the
# loop guidance. Our agents do their best.
#
# Copyright 2025 TimeHexOn & foxhop & russell@unturf
# https://www.timehexon.com
# https://www.foxhop.net
# https://www.unturf.com/software


# UN CLI - Nim Implementation (using curl subprocess)
# Compile: nim c -d:release un.nim
# Usage:
#   un.nim script.py
#   un.nim -e KEY=VALUE script.py
#   un.nim session --list
#   un.nim service --name web --ports 8080

import os, strutils, osproc, strformat, times, terminal, tables, json, streams, base64
from posix import nil

const
  BLUE = "\x1b[34m"
  RED = "\x1b[31m"
  GREEN = "\x1b[32m"
  YELLOW = "\x1b[33m"
  RESET = "\x1b[0m"
  LANGUAGES_CACHE_TTL = 3600  # 1 hour in seconds

# API base URL: UNSANDBOX_API_URL (trailing slash stripped), default https://api.unsandbox.com
let API_BASE = block:
  let v = getEnv("UNSANDBOX_API_URL", "").strip(leading = false, chars = {'/'})
  if v.len > 0: v else: "https://api.unsandbox.com"

proc apiUrl(path: string): string =
  ## Shell-quoted API_BASE & path for our curl command lines: a hostile
  ## UNSANDBOX_API_URL or path id can never inject shell syntax.
  quoteShell(API_BASE & path)

# Portal base URL: UNSANDBOX_PORTAL_URL (trailing slash stripped), default https://unsandbox.com.
# Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
let PORTAL_BASE = block:
  let v = getEnv("UNSANDBOX_PORTAL_URL", "").strip(leading = false, chars = {'/'})
  if v.len > 0: v else: "https://unsandbox.com"

# Mirrors C detect_language_from_extension (clients/c/src/un.c)
let langMap = {
  ".py": "python", ".js": "javascript", ".mjs": "javascript", ".cjs": "javascript",
  ".ts": "typescript", ".rb": "ruby", ".php": "php", ".pl": "perl", ".pm": "perl",
  ".raku": "raku", ".rakumod": "raku", ".p6": "raku", ".pl6": "raku",
  ".sh": "bash", ".bash": "bash", ".r": "r", ".R": "r", ".lua": "lua",
  ".go": "go", ".rs": "rust", ".c": "c", ".cpp": "cpp", ".cc": "cpp", ".cxx": "cpp",
  ".java": "java", ".kt": "kotlin", ".kts": "kotlin", ".m": "objc", ".cs": "csharp",
  ".fs": "fsharp", ".fsx": "fsharp", ".hs": "haskell", ".ml": "ocaml",
  ".clj": "clojure", ".scm": "scheme", ".ss": "scheme", ".erl": "erlang",
  ".ex": "elixir", ".exs": "elixir", ".jl": "julia", ".d": "d", ".nim": "nim",
  ".zig": "zig", ".v": "v", ".cr": "crystal", ".dart": "dart", ".groovy": "groovy",
  ".f": "fortran", ".f90": "fortran", ".f95": "fortran", ".f03": "fortran", ".f08": "fortran",
  ".lisp": "commonlisp", ".cl": "commonlisp", ".lsp": "lumbda",
  ".cob": "cobol", ".cbl": "cobol", ".tcl": "tcl", ".awk": "awk",
  ".pro": "prolog", ".p": "prolog", ".4th": "forth", ".forth": "forth", ".fth": "forth",
  ".ps1": "powershell"
}.toTable

# Compound suffixes, checked before the single extension (mirrors C
# detect_language_from_extension): "x.deno.ts" -> deno, "x.ts" -> typescript.
const compoundLangSuffixes = [(".deno.ts", "deno"), (".dotnet.cs", "dotnet")]

proc detectLanguage(filename: string): string =
  let base = extractFilename(filename)
  let lowerBase = base.toLowerAscii()
  for (suffix, lang) in compoundLangSuffixes:
    # Require a stem before the suffix: "x.deno.ts", not ".deno.ts" alone
    if base.len > suffix.len and lowerBase.endsWith(suffix):
      return lang
  let ext = splitFile(filename).ext
  result = langMap.getOrDefault(ext, "")

proc escapeJson(s: string): string =
  result = ""
  for c in s:
    case c
    of '"': result.add("\\\"")
    of '\\': result.add("\\\\")
    of '\n': result.add("\\n")
    of '\r': result.add("\\r")
    of '\t': result.add("\\t")
    of '\b': result.add("\\b")
    of '\f': result.add("\\f")
    of '\x00'..'\x07', '\x0b', '\x0e'..'\x1f', '\x7f':
      result.add("\\u00" & toHex(ord(c), 2).toLowerAscii())
    else: result.add(c)

proc portsCsv(ports: string): string =
  ## Ports go into JSON unquoted, so every CSV token must be an integer
  ## 1..65535; anything else exits 1 before a request body is built.
  var nums: seq[string] = @[]
  for raw in ports.split(','):
    let tok = raw.strip()
    var ok = tok.len >= 1 and tok.len <= 5 and tok.allCharsInSet({'0'..'9'})
    if ok:
      let n = parseInt(tok)
      ok = n >= 1 and n <= 65535
      if ok: nums.add($n)
    if not ok:
      stderr.writeLine(RED & "Error: invalid --ports value (expected comma-separated integers 1-65535)" & RESET)
      quit(1)
  if nums.len == 0:
    stderr.writeLine(RED & "Error: invalid --ports value (expected comma-separated integers 1-65535)" & RESET)
    quit(1)
  result = nums.join(",")

proc pathId(id: string, label = "resource ID"): string =
  ## Validate a resource ID before it becomes a URL path segment: 1..256
  ## chars of [A-Za-z0-9._-] and no "..", so "/", "\", "?", "#", "%",
  ## whitespace and control chars can never reshape our request path.
  if id.len == 0 or id.len > 256 or id.contains("..") or
      not id.allCharsInSet({'A'..'Z', 'a'..'z', '0'..'9', '.', '_', '-'}):
    stderr.writeLine(RED & "Error: invalid " & label & " (expected 1-256 chars of A-Z a-z 0-9 . _ -, no '..')" & RESET)
    quit(1)
  result = id

proc base64EncodeFile(filename: string): string =
  ## Base64-encode a file in-process (no shell, no base64 subprocess).
  try:
    result = base64.encode(readFile(filename))
  except IOError:
    stderr.writeLine("Error: cannot read file: " & filename)
    result = ""

proc buildInputFilesJson(files: seq[string], filesPath: seq[string] = @[]): string =
  if files.len == 0 and filesPath.len == 0:
    return ""
  var entries: seq[string] = @[]
  for f in files:
    let basename = extractFilename(f)
    let content = base64EncodeFile(f)
    entries.add(fmt"""{{"filename":"{escapeJson(basename)}","content":"{content}"}}""")
  for f in filesPath:
    let content = base64EncodeFile(f)
    entries.add(fmt"""{{"filename":"{escapeJson(f)}","content":"{content}"}}""")
  result = fmt""","input_files":[{entries.join(",")}]"""

# SHA-256 / HMAC-SHA256 computed in-process (FIPS 180-4, RFC 2104). Never shell
# out for this: a subprocess would expose the secret key in argv (ps) and
# interpolate the message into a shell.
const sha256K: array[64, uint32] = [
  0x428a2f98'u32, 0x71374491'u32, 0xb5c0fbcf'u32, 0xe9b5dba5'u32, 0x3956c25b'u32, 0x59f111f1'u32, 0x923f82a4'u32, 0xab1c5ed5'u32,
  0xd807aa98'u32, 0x12835b01'u32, 0x243185be'u32, 0x550c7dc3'u32, 0x72be5d74'u32, 0x80deb1fe'u32, 0x9bdc06a7'u32, 0xc19bf174'u32,
  0xe49b69c1'u32, 0xefbe4786'u32, 0x0fc19dc6'u32, 0x240ca1cc'u32, 0x2de92c6f'u32, 0x4a7484aa'u32, 0x5cb0a9dc'u32, 0x76f988da'u32,
  0x983e5152'u32, 0xa831c66d'u32, 0xb00327c8'u32, 0xbf597fc7'u32, 0xc6e00bf3'u32, 0xd5a79147'u32, 0x06ca6351'u32, 0x14292967'u32,
  0x27b70a85'u32, 0x2e1b2138'u32, 0x4d2c6dfc'u32, 0x53380d13'u32, 0x650a7354'u32, 0x766a0abb'u32, 0x81c2c92e'u32, 0x92722c85'u32,
  0xa2bfe8a1'u32, 0xa81a664b'u32, 0xc24b8b70'u32, 0xc76c51a3'u32, 0xd192e819'u32, 0xd6990624'u32, 0xf40e3585'u32, 0x106aa070'u32,
  0x19a4c116'u32, 0x1e376c08'u32, 0x2748774c'u32, 0x34b0bcb5'u32, 0x391c0cb3'u32, 0x4ed8aa4a'u32, 0x5b9cca4f'u32, 0x682e6ff3'u32,
  0x748f82ee'u32, 0x78a5636f'u32, 0x84c87814'u32, 0x8cc70208'u32, 0x90befffa'u32, 0xa4506ceb'u32, 0xbef9a3f7'u32, 0xc67178f2'u32]

proc rotr32(x: uint32, n: int): uint32 {.inline.} = (x shr n) or (x shl (32 - n))

proc sha256Raw(data: string): string =
  ## Raw 32-byte SHA-256 digest of data.
  var h: array[8, uint32] = [0x6a09e667'u32, 0xbb67ae85'u32, 0x3c6ef372'u32, 0xa54ff53a'u32,
                             0x510e527f'u32, 0x9b05688c'u32, 0x1f83d9ab'u32, 0x5be0cd19'u32]
  var msg = data
  let bitLen = uint64(data.len) * 8
  msg.add('\x80')
  while msg.len mod 64 != 56:
    msg.add('\x00')
  for i in countdown(7, 0):
    msg.add(char((bitLen shr (i * 8)) and 0xff))
  var w: array[64, uint32]
  var chunk = 0
  while chunk < msg.len:
    for t in 0 ..< 16:
      let o = chunk + t * 4
      w[t] = (uint32(ord(msg[o])) shl 24) or (uint32(ord(msg[o+1])) shl 16) or
             (uint32(ord(msg[o+2])) shl 8) or uint32(ord(msg[o+3]))
    for t in 16 ..< 64:
      let s0 = rotr32(w[t-15], 7) xor rotr32(w[t-15], 18) xor (w[t-15] shr 3)
      let s1 = rotr32(w[t-2], 17) xor rotr32(w[t-2], 19) xor (w[t-2] shr 10)
      w[t] = w[t-16] + s0 + w[t-7] + s1
    var a = h[0]; var b = h[1]; var c = h[2]; var d = h[3]
    var e = h[4]; var f = h[5]; var g = h[6]; var hh = h[7]
    for t in 0 ..< 64:
      let S1 = rotr32(e, 6) xor rotr32(e, 11) xor rotr32(e, 25)
      let ch = (e and f) xor ((not e) and g)
      let temp1 = hh + S1 + ch + sha256K[t] + w[t]
      let S0 = rotr32(a, 2) xor rotr32(a, 13) xor rotr32(a, 22)
      let maj = (a and b) xor (a and c) xor (b and c)
      let temp2 = S0 + maj
      hh = g; g = f; f = e; e = d + temp1
      d = c; c = b; b = a; a = temp1 + temp2
    h[0] += a; h[1] += b; h[2] += c; h[3] += d
    h[4] += e; h[5] += f; h[6] += g; h[7] += hh
    chunk += 64
  result = newStringOfCap(32)
  for v in h:
    for i in countdown(3, 0):
      result.add(char((v shr (i * 8)) and 0xff))

proc sha256Hex(data: string): string =
  result = sha256Raw(data).toHex().toLowerAscii()

proc computeHmac(secretKey: string, message: string): string =
  var key = secretKey
  if key.len > 64:
    key = sha256Raw(key)
  key.setLen(64)  # zero-padded
  var ipad = newString(64)
  var opad = newString(64)
  for i in 0 ..< 64:
    ipad[i] = char(ord(key[i]) xor 0x36)
    opad[i] = char(ord(key[i]) xor 0x5c)
  result = sha256Raw(opad & sha256Raw(ipad & message)).toHex().toLowerAscii()

proc getTimestamp(): string =
  result = $toUnix(getTime())

proc writePrivateFile(path, content: string, mode = 0o600): bool =
  ## Atomic, symlink-safe, private write. Refuses a symlink at path (lstat, so
  ## dangling links too), creates a random 0600 temp file in the same directory
  ## with mkstemp (O_CREAT|O_EXCL) before any byte is written, fsyncs, then
  ## renames it over path. The temp file is removed on any failure. mode is
  ## owner-only (0600 default; 0700 for an executable dump).
  var st: posix.Stat
  if posix.lstat(path.cstring, st) == 0 and posix.S_ISLNK(st.st_mode):
    return false
  var tmp = path & ".XXXXXX"
  let oldMask = posix.umask(posix.Mode(0o077))
  let fd = posix.mkstemp(tmp.cstring)
  discard posix.umask(oldMask)
  if fd < 0:
    return false
  var ok = posix.fchmod(fd, posix.Mode(mode and 0o700)) == 0
  var written = 0
  while ok and written < content.len:
    let n = posix.write(fd, unsafeAddr content[written], content.len - written)
    if n <= 0:
      ok = false
    else:
      written += n
  if ok and posix.fsync(fd) != 0:
    ok = false
  if posix.close(fd) != 0:
    ok = false
  if ok:
    try:
      moveFile(tmp, path)
    except OSError:
      ok = false
  if not ok:
    discard posix.unlink(tmp.cstring)
  return ok

proc getLanguagesCachePath(): string =
  let home = getEnv("HOME", "")
  if home == "":
    return ""
  return joinPath(home, ".unsandbox", "languages.json")

proc loadLanguagesCache(): string =
  let cachePath = getLanguagesCachePath()
  # symlinkExists uses lstat: refuse a (possibly dangling) link at our path.
  if cachePath == "" or symlinkExists(cachePath) or not fileExists(cachePath):
    return ""

  try:
    let content = readFile(cachePath)
    # Parse timestamp from JSON
    let tsStart = content.find("\"timestamp\":")
    if tsStart < 0:
      return ""

    let numStart = tsStart + 12  # Length of "\"timestamp\":"
    var numEnd = numStart
    while numEnd < content.len and content[numEnd] in {'0'..'9'}:
      inc numEnd

    if numEnd == numStart:
      return ""

    let cachedTime = parseInt(content[numStart..<numEnd])
    let currentTime = toUnix(getTime())

    # Check if cache is still valid (within TTL)
    if currentTime - cachedTime < LANGUAGES_CACHE_TTL:
      return content
  except:
    # Cache read failed, return empty to fetch fresh
    discard

  return ""

proc saveLanguagesCache(response: string) =
  let cachePath = getLanguagesCachePath()
  if cachePath == "":
    return

  try:
    # Ensure directory exists
    let cacheDir = parentDir(cachePath)
    if not dirExists(cacheDir):
      createDir(cacheDir)

    # Find the languages array in response
    let langStart = response.find("\"languages\":")
    if langStart < 0:
      return

    var bracketStart = response.find("[", langStart)
    if bracketStart < 0:
      return

    # Find matching closing bracket
    var depth = 1
    var bracketEnd = bracketStart + 1
    while bracketEnd < response.len and depth > 0:
      if response[bracketEnd] == '[': inc depth
      elif response[bracketEnd] == ']': dec depth
      inc bracketEnd

    let languagesArray = response[bracketStart..<bracketEnd]

    # Build cache JSON with timestamp
    let timestamp = toUnix(getTime())
    let cacheJson = fmt"""{{"languages":{languagesArray},"timestamp":{timestamp}}}"""
    # Atomic 0600 write; refuses a symlink at cachePath.
    discard writePrivateFile(cachePath, cacheJson)
  except:
    # Cache write failed, ignore
    discard

proc curlCfgQuote(s: string): string =
  ## Double-quote a value for a curl -K config file. Every control char
  ## (< 0x20, incl. CR/LF, and 0x7f) is dropped so a value can never start a
  ## new directive; backslash and double quote are escaped.
  result = "\""
  for c in s:
    case c
    of '\\': result.add("\\\\")
    of '"': result.add("\\\"")
    of '\x00' .. '\x1f', '\x7f': discard
    else: result.add(c)
  result.add('"')

const AUTH_CFG_OPEN = "@@UNSB_AUTHCFG:"
const AUTH_CFG_CLOSE = ":UNSB_AUTHCFG@@"

proc authCfgLines(meth: string, path: string, body: string, publicKey: string, secretKey: string): string =
  ## curl -K config lines carrying our auth headers (never placed on argv).
  result = "header = " & curlCfgQuote("Authorization: Bearer " & publicKey) & "\n"
  if secretKey == "":
    # Legacy mode: public_key as bearer token only
    return
  # HMAC mode
  let timestamp = getTimestamp()
  # The server verifies against the request path without the query string
  # (conn.request_path), so sign only the part before '?'.
  let signPath = path.split('?', 1)[0]
  let message = fmt"{timestamp}:{meth}:{signPath}:{body}"
  let signature = computeHmac(secretKey, message)
  result.add("header = " & curlCfgQuote("X-Timestamp: " & $timestamp) & "\n")
  result.add("header = " & curlCfgQuote("X-Signature: " & signature) & "\n")

proc buildAuthHeaders(meth: string, path: string, body: string, publicKey: string, secretKey: string): string =
  ## Returns an opaque placeholder (hex-encoded curl config between markers)
  ## for a curl command string. curlCapture strips it and moves our auth
  ## headers into its private 0600 -K config file, so the bearer key,
  ## timestamp and signature never reach curl's argv.
  return " " & AUTH_CFG_OPEN & toHex(authCfgLines(meth, path, body, publicKey, secretKey)) & AUTH_CFG_CLOSE & " "

proc jsonInt(n: JsonNode): int =
  if n.isNil: 0
  elif n.kind == JInt: n.getInt()
  elif n.kind == JFloat: int(n.getFloat())
  else: 0

const CREDIT_REQUIRED_ERRORS = ["credit_required", "out_of_credit",
                                "payment_required", "insufficient_credit"]

proc isPaymentRate(status: int, body: string): bool =
  ## HTTP 402, 429, or a 403 whose body says credit is required (an `error`
  ## in CREDIT_REQUIRED_ERRORS, or a buy_credit_url / fund.card_url / topup_url).
  if status == 402 or status == 429: return true
  if status != 403: return false
  var j: JsonNode = nil
  try:
    j = parseJson(body)
  except CatchableError:
    return false
  if j.isNil or j.kind != JObject: return false
  if j{"error"}.getStr() in CREDIT_REQUIRED_ERRORS: return true
  result = j{"buy_credit_url"}.getStr() != "" or
           j{"fund", "card_url"}.getStr() != "" or
           j{"topup_url"}.getStr() != ""

proc printPaymentRateError(status: int, body: string, retryAfterHeader = "") =
  ## HTTP 402 / credit-403 / 429 report on stderr (mirrors C print_http_error).
  var j: JsonNode = nil
  try:
    j = parseJson(body)
  except CatchableError:
    j = nil
  let err = j{"error"}.getStr()
  var msg = j{"message"}.getStr()
  if msg == "": msg = err
  var buyUrl = j{"buy_credit_url"}.getStr()
  if buyUrl == "": buyUrl = j{"fund", "card_url"}.getStr()
  if buyUrl == "": buyUrl = j{"topup_url"}.getStr()
  if status == 402 or (status == 403 and isPaymentRate(status, body)):
    let title =
      if err == "out_of_credit": "Out of credit"
      elif status == 402 and err == "deep_freeze": "Account in deep freeze"
      elif status == 403: "Credit required"
      else: "Payment required"
    stderr.writeLine("Error: " & title & " (HTTP " & $status & ")")
    if msg != "": stderr.writeLine("  " & msg)
  elif status == 429:
    if msg != "":
      stderr.writeLine("Error: Rate limit exceeded (HTTP 429): " & msg)
    else:
      stderr.writeLine("Error: Too many requests (HTTP 429). Please wait and try again.")
    var retryAfter = 0
    try:
      retryAfter = parseInt(retryAfterHeader.strip())
    except ValueError:
      retryAfter = 0
    if retryAfter <= 0: retryAfter = jsonInt(j{"retry_after_s"})
    if retryAfter <= 0: retryAfter = jsonInt(j{"retry_after"})
    if retryAfter > 0: stderr.writeLine("  Retry after " & $retryAfter & " seconds.")
  else:
    return
  if buyUrl != "": stderr.writeLine("  Buy credit: " & buyUrl)

const CURL_STATUS_MARK = "__UNSB_CURL_STATUS__"
const CURL_MAX_TIME = " --connect-timeout 30 --max-time 120"

proc c_mkdtemp(tmpl: cstring): cstring {.importc: "mkdtemp", header: "<stdlib.h>".}

proc makePrivateDir(): string =
  ## Fresh 0700 temp dir via mkdtemp(3): unpredictable name, owner-only.
  var tmpl = getTempDir() / "un_nim_XXXXXX"
  let res = c_mkdtemp(tmpl.cstring)
  if res.isNil:
    stderr.writeLine(RED & "Error: cannot create private temp dir" & RESET)
    quit(1)
  result = $res

type CurlResult = object
  status: int        ## HTTP status; 0 = curl never got a response
  body: string       ## response body without our status trailer
  retryAfter: string ## Retry-After header value ("" when absent)

proc parseRetryAfter(headers: string): string =
  for line in headers.splitLines():
    if line.toLowerAscii().startsWith("retry-after:"):
      result = line.split(':', 1)[1].strip()

proc curlCapture(cmd: string, body = "", bodyFile = false, cfg = ""): CurlResult =
  ## Run one plain curl invocation inside a fresh 0700 temp dir (removed on
  ## return). We append --connect-timeout/--max-time, a header dump (-D, for
  ## Retry-After) and a status trailer (-w). With bodyFile, our request body
  ## goes to a 0600 file there and replaces the @BODYFILE placeholder in cmd.
  ## Auth headers (buildAuthHeaders placeholder) plus any non-empty cfg (e.g.
  ## sudo OTP headers) are written to one 0600 file there and passed with -K,
  ## so secrets never appear on curl's argv.
  let dir = makePrivateDir()
  defer:
    try: removeDir(dir)
    except OSError: discard
  let hdrFile = dir / "headers"
  var full = cmd
  # Pull our auth placeholder (from buildAuthHeaders) out of the command line
  # and merge its headers with any caller cfg (e.g. sudo OTP headers).
  var allCfg = ""
  let mOpen = full.find(AUTH_CFG_OPEN)
  if mOpen >= 0:
    let hexStart = mOpen + AUTH_CFG_OPEN.len
    let mClose = full.find(AUTH_CFG_CLOSE, hexStart)
    if mClose < 0:
      stderr.writeLine(RED & "Error: malformed auth placeholder" & RESET)
      quit(1)
    try:
      allCfg = parseHexStr(full[hexStart ..< mClose])
    except ValueError:
      stderr.writeLine(RED & "Error: malformed auth placeholder" & RESET)
      quit(1)
    full = full[0 ..< mOpen] & full[mClose + AUTH_CFG_CLOSE.len .. ^1]
  allCfg.add(cfg)
  if bodyFile:
    let bf = dir / "body"
    if not writePrivateFile(bf, body):
      stderr.writeLine(RED & "Error: cannot write private request body file" & RESET)
      quit(1)
    full = full.replace("@BODYFILE", "@" & quoteShell(bf))
  if allCfg != "":
    let cf = dir / "config"
    if not writePrivateFile(cf, allCfg):
      stderr.writeLine(RED & "Error: cannot write private curl config" & RESET)
      quit(1)
    full = full & " -K " & quoteShell(cf)
  let raw = execProcess(full & CURL_MAX_TIME & " -D " & quoteShell(hdrFile) &
                        " -w '\\n" & CURL_STATUS_MARK & "%{http_code}'")
  result.body = raw
  let idx = raw.rfind("\n" & CURL_STATUS_MARK)
  if idx >= 0:
    result.status = try: parseInt(raw[idx + 1 + CURL_STATUS_MARK.len .. ^1].strip()) except ValueError: 0
    result.body = raw[0 ..< idx]
  if fileExists(hdrFile):
    try:
      result.retryAfter = parseRetryAfter(readFile(hdrFile))
    except CatchableError:
      discard

proc quitOnPaymentRate(r: CurlResult) =
  ## Report HTTP 402 / credit-403 / 429 (honoring Retry-After) and exit non-zero.
  if isPaymentRate(r.status, r.body):
    printPaymentRateError(r.status, r.body, r.retryAfter)
    quit(1)

proc isOk(r: CurlResult): bool = r.status >= 200 and r.status < 300

proc reportHttpFailure(r: CurlResult) =
  if r.status == 0:
    stderr.writeLine(RED & "Error: request failed (no HTTP response)" & RESET)
  else:
    stderr.writeLine(RED & "Error: HTTP " & $r.status & RESET)
  if r.body.strip() != "": stderr.writeLine(r.body.strip())

proc execCurl(cmd: string, body = "", bodyFile = false): string =
  # Every caller passes one plain curl invocation; 402/429 are reported via
  # printPaymentRateError and exit non-zero.
  let r = curlCapture(cmd, body, bodyFile)
  quitOnPaymentRate(r)
  result = r.body

  # Check for timestamp authentication errors
  if result.contains("timestamp") and
     (result.contains("401") or result.contains("expired") or result.contains("invalid")):
    stderr.writeLine(RED & "Error: Request timestamp expired (must be within 5 minutes of server time)" & RESET)
    stderr.writeLine(YELLOW & "Your computer's clock may have drifted." & RESET)
    stderr.writeLine("Check your system time and sync with NTP if needed:")
    stderr.writeLine("  Linux:   sudo ntpdate -s time.nist.gov")
    stderr.writeLine("  macOS:   sudo sntp -sS time.apple.com")
    stderr.writeLine("  Windows: w32tm /resync")
    quit(1)

  # Fail loudly on any non-2xx (including status 0 = no HTTP response).
  if not r.isOk:
    reportHttpFailure(r)
    quit(1)

proc execCurlBody(cmd, body: string): string =
  ## POST/PATCH helper: cmd carries `--data-binary @BODYFILE`; our body is
  ## written to a private 0600 file (never curl's argv, never a shell arg).
  execCurl(cmd, body, bodyFile = true)

proc execCurlPut(endpoint, body, publicKey, secretKey: string): bool =
  # Our body travels through a 0600 file inside a private mkdtemp dir.
  let authHeaders = buildAuthHeaders("PUT", endpoint, body, publicKey, secretKey)
  let cmd = fmt"""curl -s -X PUT {apiUrl(endpoint)} -H 'Content-Type: text/plain' {authHeaders} --data-binary @BODYFILE"""
  let r = curlCapture(cmd, body, bodyFile = true)
  quitOnPaymentRate(r)
  if not r.isOk:
    reportHttpFailure(r)
    return false
  return true

const MAX_ENV_CONTENT_SIZE = 65536

# Target OS from the global --os flag: "" (field omitted, API default linux),
# "linux" or "freebsd". Sent as "os" in /execute, /sessions and /services bodies.
var targetOs = ""

proc readEnvFile(path: string): string =
  if not fileExists(path):
    stderr.writeLine(RED & "Error: Env file not found: " & path & RESET)
    quit(1)
  return readFile(path)

proc buildEnvContent(envs: seq[string], envFile: string): string =
  var lines: seq[string] = envs
  if envFile != "":
    let content = readEnvFile(envFile)
    for line in content.splitLines():
      let trimmed = line.strip()
      if trimmed.len > 0 and not trimmed.startsWith("#"):
        lines.add(trimmed)
  return lines.join("\n")

proc serviceEnvStatus(serviceId, publicKey, secretKey: string): string =
  let path = fmt"/services/{pathId(serviceId)}/env"
  let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
  let cmd = fmt"""curl -s -X GET {apiUrl("/services/" & pathId(serviceId) & "/env")} {authHeaders}"""
  return execCurl(cmd)

proc serviceEnvSet(serviceId, envContent, publicKey, secretKey: string): bool =
  if envContent.len > MAX_ENV_CONTENT_SIZE:
    stderr.writeLine(RED & "Error: Env content exceeds maximum size of 64KB" & RESET)
    return false
  return execCurlPut(fmt"/services/{pathId(serviceId)}/env", envContent, publicKey, secretKey)

proc serviceEnvExport(serviceId, publicKey, secretKey: string): string =
  let path = fmt"/services/{pathId(serviceId)}/env/export"
  let authHeaders = buildAuthHeaders("POST", path, "{}", publicKey, secretKey)
  let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(serviceId) & "/env/export")} -H 'Content-Type: application/json' {authHeaders} -d '{{}}'"""
  return execCurl(cmd)

proc serviceEnvDelete(serviceId, publicKey, secretKey: string): bool =
  let path = fmt"/services/{pathId(serviceId)}/env"
  let authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey)
  let cmd = fmt"""curl -s -X DELETE {apiUrl("/services/" & pathId(serviceId) & "/env")} {authHeaders}"""
  let r = curlCapture(cmd)
  quitOnPaymentRate(r)
  if not r.isOk:
    reportHttpFailure(r)
    return false
  return true

proc extractJsonField(response, field: string): string =
  let fieldStart = response.find("\"" & field & "\":\"")
  if fieldStart >= 0:
    let start = fieldStart + field.len + 4
    var endPos = start
    while endPos < response.len:
      if response[endPos] == '"' and (endPos == 0 or response[endPos-1] != '\\'):
        break
      inc endPos
    if endPos > start:
      return response[start..<endPos]
  return ""

proc execCurlWithStatus(cmd: string): (int, string) =
  # Execute curl and capture HTTP status code and response body
  let result = execProcess(cmd)
  return (0, result)  # For non-status commands, we parse response

proc handleSudoChallenge(responseData, meth, endpoint, body, publicKey, secretKey: string): bool =
  # Extract challenge_id from response
  let challengeId = extractJsonField(responseData, "challenge_id")

  # Never read an OTP from piped / redirected stdin: a non-interactive caller
  # cannot see the emailed code, and stdin may carry unrelated data.
  if not isatty(stdin):
    stderr.writeLine(RED & "Error: Confirmation required (HTTP 428) but stdin is not a TTY; re-run interactively to enter the one-time code" & RESET)
    return false

  stderr.writeLine(YELLOW & "Confirmation required. Check your email for a one-time code." & RESET)
  stderr.write("Enter OTP: ")

  var otp = ""
  try:
    otp = stdin.readLine().strip()
  except:
    stderr.writeLine(RED & "Error: Failed to read OTP" & RESET)
    return false

  if otp.len == 0:
    stderr.writeLine(RED & "Error: Operation cancelled" & RESET)
    return false

  # Sudo headers go into a private curl -K config (never on argv)
  var sudoCfg = "header = " & curlCfgQuote("X-Sudo-OTP: " & otp) & "\n"
  if challengeId != "":
    sudoCfg.add("header = " & curlCfgQuote("X-Sudo-Challenge: " & challengeId) & "\n")

  let authHeaders = buildAuthHeaders(meth, endpoint, body, publicKey, secretKey)
  var cmd: string
  if meth == "DELETE":
    cmd = fmt"""curl -s -X DELETE {apiUrl(endpoint)} {authHeaders}"""
  elif meth == "POST":
    let contentType = if body != "": "-H 'Content-Type: application/json'" else: ""
    cmd = fmt"""curl -s -X POST {apiUrl(endpoint)} {contentType} {authHeaders} --data-binary @BODYFILE"""
  else:
    return false

  let r = curlCapture(cmd, body, bodyFile = (meth == "POST"), cfg = sudoCfg)
  quitOnPaymentRate(r)
  if r.isOk:
    echo GREEN & "Operation completed successfully" & RESET
    return true
  reportHttpFailure(r)
  return false

proc execCurlDeleteWithSudo(endpoint, publicKey, secretKey: string): int =
  let authHeaders = buildAuthHeaders("DELETE", endpoint, "", publicKey, secretKey)
  let cmd = fmt"""curl -s -X DELETE {apiUrl(endpoint)} {authHeaders}"""
  let r = curlCapture(cmd)
  quitOnPaymentRate(r)
  if r.status == 0:
    return 500
  if r.status == 428:
    if handleSudoChallenge(r.body, "DELETE", endpoint, "", publicKey, secretKey):
      return 200
    else:
      return 428
  return r.status

proc execCurlPostWithSudo(endpoint, body, publicKey, secretKey: string): int =
  let authHeaders = buildAuthHeaders("POST", endpoint, body, publicKey, secretKey)
  let cmd = fmt"""curl -s -X POST {apiUrl(endpoint)} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  let r = curlCapture(cmd, body, bodyFile = true)
  quitOnPaymentRate(r)
  if r.status == 0:
    return 500
  if r.status == 428:
    if handleSudoChallenge(r.body, "POST", endpoint, body, publicKey, secretKey):
      return 200
    else:
      return 428
  return r.status

proc cmdServiceEnv(action, target: string, envs: seq[string], envFile, publicKey, secretKey: string) =
  case action
  of "status":
    if target == "":
      stderr.writeLine(RED & "Error: service env status requires service ID" & RESET)
      quit(1)
    let response = serviceEnvStatus(target, publicKey, secretKey)
    if response.contains("\"has_vault\":true"):
      echo GREEN & "Vault: configured" & RESET
      let envCount = extractJsonField(response, "env_count")
      if envCount != "": echo "Variables: " & envCount
      let updatedAt = extractJsonField(response, "updated_at")
      if updatedAt != "": echo "Updated: " & updatedAt
    else:
      echo YELLOW & "Vault: not configured" & RESET
  of "set":
    if target == "":
      stderr.writeLine(RED & "Error: service env set requires service ID" & RESET)
      quit(1)
    if envs.len == 0 and envFile == "":
      stderr.writeLine(RED & "Error: service env set requires -e or --env-file" & RESET)
      quit(1)
    let envContent = buildEnvContent(envs, envFile)
    if serviceEnvSet(target, envContent, publicKey, secretKey):
      echo GREEN & "Vault updated for service " & target & RESET
    else:
      stderr.writeLine(RED & "Error: Failed to update vault" & RESET)
      quit(1)
  of "export":
    if target == "":
      stderr.writeLine(RED & "Error: service env export requires service ID" & RESET)
      quit(1)
    let response = serviceEnvExport(target, publicKey, secretKey)
    # Decode with std/json so every escape (\\, \n, \r, \t, \", \uXXXX) is
    # handled in a single pass; chained .replace() calls corrupt literal "\\n".
    # API returns the vault under "env"; "content" is a legacy fallback.
    var content = ""
    try:
      let node = parseJson(response)
      if node.kind == JObject:
        for key in ["env", "content"]:
          if node.hasKey(key) and node[key].kind == JString and node[key].getStr() != "":
            content = node[key].getStr()
            break
    except CatchableError:
      stderr.writeLine(RED & "Error: invalid JSON from env export" & RESET)
      quit(1)
    if content != "":
      stdout.write(content)
  of "delete":
    if target == "":
      stderr.writeLine(RED & "Error: service env delete requires service ID" & RESET)
      quit(1)
    if serviceEnvDelete(target, publicKey, secretKey):
      echo GREEN & "Vault deleted for service " & target & RESET
    else:
      stderr.writeLine(RED & "Error: Failed to delete vault" & RESET)
      quit(1)
  else:
    stderr.writeLine(RED & "Error: Unknown env action: " & action & RESET)
    stderr.writeLine("Usage: un.nim service env <status|set|export|delete> <service_id>")
    quit(1)

proc artifactNameError(name: string): string =
  ## Strict basename rules for server-supplied artifact filenames; returns
  ## "" when safe, otherwise our reason for refusing it.
  if name.len == 0: return "empty filename"
  if name.len > 255: return "filename longer than 255 bytes"
  if name == "." or name == "..": return "filename is a dot entry"
  if name.contains('/') or name.contains('\\'): return "filename contains a path separator"
  if name[0] == '-': return "filename starts with '-'"
  for c in name:
    if ord(c) < 0x20 or ord(c) == 0x7f: return "filename contains control bytes"
  return ""

proc saveArtifacts(res: JsonNode, outDir: string): int =
  ## Decode result["artifacts"] (filename + base64 content) into outDir
  ## (cwd when empty). Unsafe names, symlinked or non-regular destinations
  ## and undecodable content are warned about and skipped. Files are written
  ## atomically with mode 0700. Returns our count of artifacts that failed.
  result = 0
  if res.isNil or res.kind != JObject or not res.hasKey("artifacts"): return
  let arts = res["artifacts"]
  if arts.kind != JArray or arts.len == 0: return
  let dir = if outDir == "": "." else: outDir
  if not dirExists(dir):
    if fileExists(dir) or symlinkExists(dir):
      stderr.writeLine(RED & "Error: artifact output path is not a directory: " & dir & RESET)
      return arts.len
    try:
      createDir(dir)
    except OSError:
      stderr.writeLine(RED & "Error: cannot create artifact directory: " & dir & RESET)
      return arts.len
  for art in arts:
    if art.kind != JObject:
      stderr.writeLine(YELLOW & "Warning: skipping malformed artifact entry" & RESET)
      inc result
      continue
    var name = ""
    if art.hasKey("filename") and art["filename"].kind == JString:
      name = art["filename"].getStr()
    elif art.hasKey("name") and art["name"].kind == JString:
      name = art["name"].getStr()
    let why = artifactNameError(name)
    if why != "":
      stderr.writeLine(YELLOW & "Warning: skipping unsafe artifact filename " & escapeJson(name) & ": " & why & RESET)
      inc result
      continue
    var b64 = ""
    var hasContent = false
    for key in ["content_base64", "content"]:
      if art.hasKey(key) and art[key].kind == JString:
        b64 = art[key].getStr()
        hasContent = true
        break
    if not hasContent:
      stderr.writeLine(YELLOW & "Warning: skipping artifact " & name & ": no content" & RESET)
      inc result
      continue
    var data = ""
    try:
      data = base64.decode(b64)
    except CatchableError:
      stderr.writeLine(YELLOW & "Warning: skipping artifact " & name & ": invalid base64" & RESET)
      inc result
      continue
    let dest = dir / name
    var st: posix.Stat
    if posix.lstat(dest.cstring, st) == 0:
      if posix.S_ISLNK(st.st_mode):
        stderr.writeLine(YELLOW & "Warning: skipping artifact " & name & ": destination is a symlink" & RESET)
        inc result
        continue
      if not posix.S_ISREG(st.st_mode):
        stderr.writeLine(YELLOW & "Warning: skipping artifact " & name & ": destination is not a regular file" & RESET)
        inc result
        continue
    if not writePrivateFile(dest, data, 0o700):
      stderr.writeLine(RED & "Error: failed saving artifact " & name & RESET)
      inc result
      continue
    stderr.writeLine("Saved: " & dest)

proc isSafeJobId(id: string): bool =
  id.len > 0 and id.len <= 128 and
    id.allCharsInSet({'A'..'Z', 'a'..'z', '0'..'9', '_', '-'})

const JOB_TERMINAL_STATUSES = ["completed", "failed", "timeout", "cancelled"]
const JOB_POLL_MAX_SECONDS = 900.0

proc resolveServiceExec(response, publicKey, secretKey: string, what = "service execute"): JsonNode =
  ## POST /services/:id/execute answers a synchronous run with stdout, but
  ## an async run (HTTP 202) with only {job_id}. In that case poll
  ## GET /jobs/:job_id until a terminal status and return our job result.
  ## Exits non-zero on an unparseable reply, an unsafe job id, a non-retryable
  ## HTTP error or when polling exceeds JOB_POLL_MAX_SECONDS.
  var j: JsonNode = nil
  try: j = parseJson(response)
  except CatchableError: j = nil
  if j.isNil or j.kind != JObject:
    stderr.writeLine(RED & "Error: unexpected " & what & " response" & RESET)
    if response.strip() != "": stderr.writeLine(response.strip())
    quit(1)
  if j.hasKey("stdout"):
    return j
  if not j.hasKey("job_id"):
    if j.hasKey("error"):
      stderr.writeLine(RED & "Error: " & what & " failed" & RESET)
      stderr.writeLine(response.strip())
      quit(1)
    return j
  let jobId = if j["job_id"].kind == JString: j["job_id"].getStr() else: ""
  if not isSafeJobId(jobId):
    stderr.writeLine(RED & "Error: invalid job_id in " & what & " response (expected 1-128 chars of A-Z a-z 0-9 _ -)" & RESET)
    quit(1)
  let path = "/jobs/" & jobId
  let deadline = epochTime() + JOB_POLL_MAX_SECONDS
  var delayMs = 500
  while true:
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl(path)} {authHeaders}"""
    let r = curlCapture(cmd)
    quitOnPaymentRate(r)
    if r.isOk:
      var job: JsonNode = nil
      try: job = parseJson(r.body)
      except CatchableError: job = nil
      if not job.isNil and job.kind == JObject and job.hasKey("status") and
          job["status"].kind == JString and job["status"].getStr() in JOB_TERMINAL_STATUSES:
        # Some servers nest our run output under "result"
        if not job.hasKey("stdout") and job.hasKey("result") and job["result"].kind == JObject:
          for k, v in job["result"].pairs:
            if not job.hasKey(k): job[k] = v
        return job
    elif r.status >= 400 and r.status < 500:
      # Not transient (402/403-credit/429 already exited above)
      stderr.writeLine(RED & "Error: polling job " & jobId & " failed" & RESET)
      reportHttpFailure(r)
      quit(1)
    if epochTime() >= deadline:
      stderr.writeLine(RED & "Error: job " & jobId & " did not finish within " & $int(JOB_POLL_MAX_SECONDS) & "s; giving up" & RESET)
      quit(1)
    sleep(delayMs)
    delayMs = min(delayMs * 2, 5000)

proc jobOutStr(j: JsonNode, key: string): string =
  if not j.isNil and j.kind == JObject and j.hasKey(key) and j[key].kind == JString:
    j[key].getStr()
  else: ""

proc jobExitCode(res: JsonNode): int =
  ## exit_code of a finished job: top-level, else nested under "result".
  ## Non-integral or string codes that do not parse count as failure (1).
  proc codeOf(n: JsonNode): int =
    if n.isNil or n.kind == JNull:
      return 0
    if n.kind == JInt:
      return n.getInt()
    if n.kind == JFloat:
      let f = n.getFloat()
      if f >= 0.0 and f <= 255.0 and f == float(int(f)):
        return int(f)
      return 1
    if n.kind == JString:
      try:
        return parseInt(n.getStr().strip())
      except ValueError:
        return 1
    return 1
  if res.isNil or res.kind != JObject: return 0
  if res.hasKey("exit_code"): return codeOf(res["exit_code"])
  if res.hasKey("result") and res["result"].kind == JObject and
      res["result"].hasKey("exit_code"):
    return codeOf(res["result"]["exit_code"])
  0

proc jobFailedStatus(res: JsonNode): string =
  ## "failed"/"timeout"/"cancelled" when our job ended that way, else "".
  if res.isNil or res.kind != JObject: return ""
  if res.hasKey("status") and res["status"].kind == JString and
      res["status"].getStr() in ["failed", "timeout", "cancelled"]:
    return res["status"].getStr()
  ""

proc executeAsync*(language, code, publicKey, secretKey: string,
                   network = "", vcpu = 0, osName = "", returnArtifact = false,
                   envs: seq[string] = @[], inputFiles: seq[string] = @[],
                   ttl = 0): JsonNode =
  ## Execute code asynchronously via POST /execute/async. Returns response JSON containing job_id.
  var payload = fmt"""{{"language":"{escapeJson(language)}","code":"{escapeJson(code)}""""
  if envs.len > 0:
    payload.add(""","env":{""")
    var firstEnv = true
    for e in envs:
      let parts = e.split('=', 1)
      if parts.len == 2:
        if not firstEnv: payload.add(",")
        firstEnv = false
        payload.add(fmt""""{escapeJson(parts[0])}":"{escapeJson(parts[1])}"""")
    payload.add("}")
  if returnArtifact: payload.add(""","return_artifact":true""")
  if network != "": payload.add(fmt""","network_mode":"{escapeJson(network)}"""")
  if vcpu > 0: payload.add(fmt""","vcpu":{vcpu}""")
  let effectiveOs = if osName != "": osName else: targetOs
  if effectiveOs != "": payload.add(fmt""","os":"{escapeJson(effectiveOs)}"""")
  if ttl > 0: payload.add(fmt""","ttl":{ttl}""")
  payload.add(buildInputFilesJson(inputFiles))
  payload.add("}")
  let authHeaders = buildAuthHeaders("POST", "/execute/async", payload, publicKey, secretKey)
  let cmd = fmt"""curl -s -X POST {apiUrl("/execute/async")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  let response = execCurlBody(cmd, payload)
  return parseJson(response)

proc getJob*(jobId, publicKey, secretKey: string): JsonNode =
  ## Get status and result of an async execution job via GET /jobs/:id.
  let safeId = pathId(jobId, "job ID")
  let path = "/jobs/" & safeId
  let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
  let cmd = fmt"""curl -s -X GET {apiUrl(path)} {authHeaders}"""
  let response = execCurl(cmd)
  return parseJson(response)

proc cancelJob*(jobId, publicKey, secretKey: string): JsonNode =
  ## Cancel a running async execution job via DELETE /jobs/:id.
  let safeId = pathId(jobId, "job ID")
  let path = "/jobs/" & safeId
  let authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey)
  let cmd = fmt"""curl -s -X DELETE {apiUrl(path)} {authHeaders}"""
  let response = execCurl(cmd)
  if response.strip() == "":
    return %*{"cancelled": true}
  return parseJson(response)

proc cmdExecute(sourceFile: string, envs: seq[string], artifacts: bool, outDir: string, network: string, vcpu: int, publicKey: string, secretKey: string, inputFiles: seq[string] = @[], inputFilesPath: seq[string] = @[]) =
  let lang = detectLanguage(sourceFile)
  if lang == "":
    stderr.writeLine(RED & "Error: Cannot detect language" & RESET)
    quit(1)

  let code = readFile(sourceFile)
  var json = fmt"""{{"language":"{escapeJson(lang)}","code":"{escapeJson(code)}""""

  if envs.len > 0:
    json.add(""","env":{""")
    var firstEnv = true
    for e in envs:
      let parts = e.split('=', 1)
      if parts.len == 2:
        if not firstEnv: json.add(",")
        firstEnv = false
        json.add(fmt""""{escapeJson(parts[0])}":"{escapeJson(parts[1])}"""")
    json.add("}")

  if artifacts: json.add(""","return_artifact":true""")
  if network != "": json.add(fmt""","network_mode":"{escapeJson(network)}"""")
  if vcpu > 0: json.add(fmt""","vcpu":{vcpu}""")
  if targetOs != "": json.add(fmt""","os":"{escapeJson(targetOs)}"""")
  json.add(buildInputFilesJson(inputFiles, inputFilesPath))
  json.add("}")

  let authHeaders = buildAuthHeaders("POST", "/execute", json, publicKey, secretKey)
  let cmd = fmt"""curl -s -X POST {apiUrl("/execute")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  let response = execCurlBody(cmd, json)
  # HTTP 202 answers {job_id, status: pending}; poll GET /jobs/:id until done.
  let res = resolveServiceExec(response, publicKey, secretKey, "execute")
  stdout.write(jobOutStr(res, "stdout"))
  stderr.write(jobOutStr(res, "stderr"))
  var artifactFailures = 0
  if artifacts:
    artifactFailures = saveArtifacts(res, outDir)
  var exitCode = jobExitCode(res)
  let failedStatus = jobFailedStatus(res)
  if exitCode == 0 and failedStatus != "":
    stderr.writeLine(RED & "Error: job " & failedStatus & RESET)
    exitCode = 1
  let finalCode = if exitCode == 0: 0 elif exitCode >= 1 and exitCode <= 255: exitCode else: 1
  if finalCode != 0:
    quit(finalCode)
  if artifactFailures > 0:
    stderr.writeLine(RED & "Error: " & $artifactFailures & " artifact(s) could not be saved" & RESET)
    quit(1)

proc cmdSession(list: bool, kill, info, freeze, unfreeze, boost, unboost, execute, command, shell, network: string, vcpu: int, tmux, screen: bool, inputFiles: seq[string], publicKey: string, secretKey: string, inputFilesPath: seq[string] = @[]) =
  if list:
    let authHeaders = buildAuthHeaders("GET", "/sessions", "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/sessions")} {authHeaders}"""
    echo execCurl(cmd)
    return

  if info != "":
    let path = fmt"/sessions/{pathId(info)}"
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/sessions/" & pathId(info))} {authHeaders}"""
    echo execCurl(cmd)
    return

  if kill != "":
    let path = fmt"/sessions/{pathId(kill)}"
    let authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X DELETE {apiUrl("/sessions/" & pathId(kill))} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Session terminated: " & kill & RESET
    return

  if freeze != "":
    let path = fmt"/sessions/{pathId(freeze)}/freeze"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/sessions/" & pathId(freeze) & "/freeze")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Session frozen: " & freeze & RESET
    return

  if unfreeze != "":
    let path = fmt"/sessions/{pathId(unfreeze)}/unfreeze"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/sessions/" & pathId(unfreeze) & "/unfreeze")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Session unfreezing: " & unfreeze & RESET
    return

  if boost != "":
    let boostVcpu = if vcpu > 0: vcpu else: 2
    let json = fmt"""{{"vcpu":{boostVcpu}}}"""
    let path = fmt"/sessions/{pathId(boost)}/boost"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/sessions/" & pathId(boost) & "/boost")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    discard execCurlBody(cmd, json)
    echo GREEN & "Session boosted to " & $boostVcpu & " vCPU: " & boost & RESET
    return

  if unboost != "":
    let path = fmt"/sessions/{pathId(unboost)}/unboost"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/sessions/" & pathId(unboost) & "/unboost")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Session unboosted: " & unboost & RESET
    return

  if execute != "":
    let json = fmt"""{{"language":"bash","code":"{escapeJson(command)}"}}"""
    let path = fmt"/sessions/{pathId(execute)}/execute"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/sessions/" & pathId(execute) & "/execute")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    let res = resolveServiceExec(response, publicKey, secretKey, "session execute")
    stdout.write(jobOutStr(res, "stdout"))
    stderr.write(jobOutStr(res, "stderr"))
    var exitCode = jobExitCode(res)
    let failedStatus = jobFailedStatus(res)
    if exitCode == 0 and failedStatus != "":
      stderr.writeLine(RED & "Error: job " & failedStatus & RESET)
      exitCode = 1
    let finalCode = if exitCode == 0: 0 elif exitCode >= 1 and exitCode <= 255: exitCode else: 1
    if finalCode != 0:
      quit(finalCode)
    return

  let shellName = if shell != "": shell else: "bash"
  var json = fmt"""{{"shell":"{escapeJson(shellName)}""""
  if network != "": json.add(fmt""","network_mode":"{escapeJson(network)}"""")
  if vcpu > 0: json.add(fmt""","vcpu":{vcpu}""")
  if targetOs != "": json.add(fmt""","os":"{escapeJson(targetOs)}"""")
  if tmux: json.add(""","multiplexer":"tmux"""")
  elif screen: json.add(""","multiplexer":"screen"""")
  json.add(buildInputFilesJson(inputFiles, inputFilesPath))
  json.add("}")

  echo YELLOW & "Creating session..." & RESET
  let authHeaders = buildAuthHeaders("POST", "/sessions", json, publicKey, secretKey)
  let cmd = fmt"""curl -s -X POST {apiUrl("/sessions")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  echo execCurlBody(cmd, json)

proc setServiceUnfreezeOnDemand(serviceId: string, enabled: bool, publicKey: string, secretKey: string): bool =
  let enabledStr = if enabled: "true" else: "false"
  let json = fmt"""{{"unfreeze_on_demand":{enabledStr}}}"""
  let path = fmt"/services/{pathId(serviceId)}"
  let authHeaders = buildAuthHeaders("PATCH", path, json, publicKey, secretKey)
  let cmd = fmt"""curl -s -X PATCH {apiUrl("/services/" & pathId(serviceId))} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  let r = curlCapture(cmd, json, bodyFile = true)
  quitOnPaymentRate(r)
  if not r.isOk:
    reportHttpFailure(r)
    return false
  return true

proc setServiceShowFreezePage(serviceId: string, enabled: bool, publicKey: string, secretKey: string): bool =
  let enabledStr = if enabled: "true" else: "false"
  let json = fmt"""{{"show_freeze_page":{enabledStr}}}"""
  let path = fmt"/services/{pathId(serviceId)}"
  let authHeaders = buildAuthHeaders("PATCH", path, json, publicKey, secretKey)
  let cmd = fmt"""curl -s -X PATCH {apiUrl("/services/" & pathId(serviceId))} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  let r = curlCapture(cmd, json, bodyFile = true)
  quitOnPaymentRate(r)
  if not r.isOk:
    reportHttpFailure(r)
    return false
  return true

proc updateServiceDomains(serviceId, action, domains, publicKey, secretKey: string): string =
  if action != "custom_domains" and action != "add" and action != "remove":
    stderr.writeLine(RED & "Error: invalid domain action '" & action & "' (allowed: custom_domains, add, remove)" & RESET)
    quit(1)
  let sid = pathId(serviceId)
  var domainItems: seq[string] = @[]
  for d in domains.split(','):
    let dd = d.strip()
    if dd != "":
      domainItems.add("\"" & escapeJson(dd) & "\"")
  if (action == "add" or action == "remove") and domainItems.len == 0:
    stderr.writeLine(RED & "Error: --domains must contain at least one domain" & RESET)
    quit(1)
  let json = "{\"" & action & "\":[" & domainItems.join(",") & "]}"
  let path = fmt"/services/{sid}/domains"
  let authHeaders = buildAuthHeaders("PUT", path, json, publicKey, secretKey)
  let cmd = fmt"""curl -s -X PUT {apiUrl("/services/" & sid & "/domains")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  return execCurlBody(cmd, json)

proc parseStrictPortsJson(ports: string): string =
  if ports.strip().len == 0:
    stderr.writeLine(RED & "Error: --ports must be comma-separated port numbers 1-65535 (got '" & ports & "')" & RESET)
    quit(1)
  var nums: seq[string] = @[]
  for raw in ports.split(','):
    let tok = raw.strip()
    if tok.len == 0 or tok.len > 5:
      stderr.writeLine(RED & "Error: --ports must be comma-separated port numbers 1-65535 (got '" & ports & "')" & RESET)
      quit(1)
    for ch in tok:
      if ch < '0' or ch > '9':
        stderr.writeLine(RED & "Error: --ports must be comma-separated port numbers 1-65535 (got '" & ports & "')" & RESET)
        quit(1)
    let v = parseInt(tok)
    if v < 1 or v > 65535:
      stderr.writeLine(RED & "Error: --ports must be comma-separated port numbers 1-65535 (got '" & ports & "')" & RESET)
      quit(1)
    nums.add($v)
  return "[" & nums.join(",") & "]"

proc buildServiceForkBody(name = "", ports = "", vcpu = 0, network = "", start = -1,
                          portsSet = false, networkSet = false): string =
  if vcpu != 0 and (vcpu < 1 or vcpu > 8):
    stderr.writeLine(RED & "Error: --vcpu must be between 1 and 8" & RESET)
    quit(1)
  if (networkSet or network != "") and network != "zerotrust" and network != "semitrusted":
    stderr.writeLine(RED & "Error: --network must be zerotrust or semitrusted" & RESET)
    quit(1)
  var fields: seq[string] = @[]
  if name != "":
    fields.add("\"name\":\"" & escapeJson(name) & "\"")
  if portsSet or ports != "":
    fields.add("\"ports\":" & parseStrictPortsJson(ports))
  if vcpu > 0:
    fields.add("\"vcpu\":" & $vcpu)
  if network != "":
    fields.add("\"network_mode\":\"" & escapeJson(network) & "\"")
  if start == 0:
    fields.add("\"start\":false")
  elif start == 1:
    fields.add("\"start\":true")
  return "{" & fields.join(",") & "}"

proc serviceFork*(serviceId: string, name = "", ports = "", vcpu = 0, network = "", start = -1,
                  publicKey = "", secretKey = ""): string =
  let sid = pathId(serviceId)
  let body = buildServiceForkBody(name, ports, vcpu, network, start)
  let path = fmt"/services/{sid}/fork"
  let authHeaders = buildAuthHeaders("POST", path, body, publicKey, secretKey)
  let cmd = fmt"""curl -s -X POST {apiUrl(path)} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  return execCurlBody(cmd, body)

proc cmdServiceFork(serviceId, name, ports: string, portsSet: bool, vcpu: int,
                    network: string, networkSet: bool, start: int, jsonOut: bool,
                    publicKey, secretKey: string) =
  let sid = pathId(serviceId)
  let body = buildServiceForkBody(name, ports, vcpu, network, start, portsSet, networkSet)
  let path = fmt"/services/{sid}/fork"
  let authHeaders = buildAuthHeaders("POST", path, body, publicKey, secretKey)
  let cmd = fmt"""curl -s -X POST {apiUrl(path)} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  let resp = execCurlBody(cmd, body)
  if jsonOut:
    echo resp
    return
  echo GREEN & "Service forked" & RESET
  try:
    let root = parseJson(resp)
    let svc = if root.kind == JObject and root.hasKey("service") and root["service"].kind == JObject:
                root["service"]
              else:
                root
    if svc.kind == JObject:
      var fid = ""
      if svc.hasKey("id") and svc["id"].kind == JString: fid = svc["id"].getStr()
      elif svc.hasKey("service_id") and svc["service_id"].kind == JString: fid = svc["service_id"].getStr()
      if fid != "": echo "Service ID: " & fid
      if svc.hasKey("name") and svc["name"].kind == JString and svc["name"].getStr() != "":
        echo "Name: " & svc["name"].getStr()
      var fromId = serviceId
      if svc.hasKey("forked_from") and svc["forked_from"].kind == JString and svc["forked_from"].getStr() != "":
        fromId = svc["forked_from"].getStr()
      elif root.kind == JObject and root.hasKey("forked_from") and root["forked_from"].kind == JString and root["forked_from"].getStr() != "":
        fromId = root["forked_from"].getStr()
      echo "Forked from: " & fromId
      var st = ""
      if svc.hasKey("state") and svc["state"].kind == JString: st = svc["state"].getStr()
      elif svc.hasKey("status") and svc["status"].kind == JString: st = svc["status"].getStr()
      if st != "": echo "State: " & st
      if svc.hasKey("url") and svc["url"].kind == JString and svc["url"].getStr() != "":
        echo "URL: " & svc["url"].getStr()
      if svc.hasKey("fork_ms") and svc["fork_ms"].kind == JInt:
        echo "Fork time: " & $svc["fork_ms"].getInt() & " ms"
      elif root.kind == JObject and root.hasKey("fork_ms") and root["fork_ms"].kind == JInt:
        echo "Fork time: " & $root["fork_ms"].getInt() & " ms"
    else:
      echo "Forked from: " & serviceId
  except CatchableError:
    echo "Forked from: " & serviceId

proc parseMaxUnattendedNim(raw: string): int =
  if raw.len == 0:
    stderr.writeLine(RED & "Error: --max-unattended must be an integer between 1 and 100 (got '')" & RESET)
    quit(1)
  for ch in raw:
    if ch < '0' or ch > '9':
      stderr.writeLine(RED & "Error: --max-unattended must be an integer between 1 and 100 (got '" & raw & "')" & RESET)
      quit(1)
  var v = 0
  try:
    v = parseInt(raw)
  except CatchableError:
    stderr.writeLine(RED & "Error: --max-unattended must be an integer between 1 and 100 (got '" & raw & "')" & RESET)
    quit(1)
  if v < 1 or v > 100:
    stderr.writeLine(RED & "Error: --max-unattended must be an integer between 1 and 100 (got '" & raw & "')" & RESET)
    quit(1)
  return v

proc validateMaxUnattendedNim(maxUnattended: int) =
  if maxUnattended >= 0 and (maxUnattended < 1 or maxUnattended > 100):
    stderr.writeLine(RED & "Error: max_unattended must be between 1 and 100 (got " & $maxUnattended & ")" & RESET)
    quit(1)

proc buildCronSetBody(schedule, command: string, maxUnattended = -1): string =
  if schedule == "" or command == "":
    stderr.writeLine(RED & "Error: --cron-set needs a non-empty schedule and command" & RESET)
    quit(1)
  validateMaxUnattendedNim(maxUnattended)
  var body = "{\"entries\":[{\"schedule\":\"" & escapeJson(schedule) & "\",\"command\":\"" & escapeJson(command) & "\"}]"
  if maxUnattended >= 1:
    body &= ",\"max_unattended\":" & $maxUnattended
  body &= "}"
  return body

proc buildCronSyncBody(maxUnattended = -1): string =
  validateMaxUnattendedNim(maxUnattended)
  var body = "{\"sync_crontab\":true"
  if maxUnattended >= 1:
    body &= ",\"max_unattended\":" & $maxUnattended
  body &= "}"
  return body

proc serviceCronGet*(serviceId: string, publicKey = "", secretKey = ""): string =
  let sid = pathId(serviceId)
  let path = fmt"/services/{sid}/cron"
  let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
  let cmd = fmt"""curl -s -X GET {apiUrl(path)} {authHeaders}"""
  return execCurl(cmd)

proc serviceCronSet*(serviceId, schedule, command: string, maxUnattended = -1,
                     publicKey = "", secretKey = ""): string =
  let sid = pathId(serviceId)
  let body = buildCronSetBody(schedule, command, maxUnattended)
  let path = fmt"/services/{sid}/cron"
  let authHeaders = buildAuthHeaders("PUT", path, body, publicKey, secretKey)
  let cmd = fmt"""curl -s -X PUT {apiUrl(path)} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  return execCurlBody(cmd, body)

proc serviceCronSync*(serviceId: string, maxUnattended = -1,
                      publicKey = "", secretKey = ""): string =
  let sid = pathId(serviceId)
  let body = buildCronSyncBody(maxUnattended)
  let path = fmt"/services/{sid}/cron"
  let authHeaders = buildAuthHeaders("PUT", path, body, publicKey, secretKey)
  let cmd = fmt"""curl -s -X PUT {apiUrl(path)} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
  return execCurlBody(cmd, body)

proc serviceCronClear*(serviceId: string, publicKey = "", secretKey = ""): string =
  let sid = pathId(serviceId)
  let path = fmt"/services/{sid}/cron"
  let authHeaders = buildAuthHeaders("DELETE", path, "", publicKey, secretKey)
  let cmd = fmt"""curl -s -X DELETE {apiUrl(path)} {authHeaders}"""
  return execCurl(cmd)

proc printServiceCronState(resp, serviceId: string, updated: bool) =
  if updated:
    echo GREEN & "Cron updated" & RESET
  try:
    let root = parseJson(resp)
    var hasNested = false
    var c = root
    if root.kind == JObject and root.hasKey("cron") and root["cron"].kind == JObject:
      c = root["cron"]
      hasNested = true
    if updated and not hasNested and (c.kind != JObject or not c.hasKey("entries")):
      return
    echo "Cron for " & serviceId
    if c.kind != JObject:
      return
    if c.hasKey("paused") and c["paused"].kind == JBool:
      if c["paused"].getBool():
        var why = ""
        if c.hasKey("pause_reason") and c["pause_reason"].kind == JString:
          why = c["pause_reason"].getStr()
        elif c.hasKey("paused_reason") and c["paused_reason"].kind == JString:
          why = c["paused_reason"].getStr()
        if why != "":
          echo "  Paused: yes (" & why & ")"
        else:
          echo "  Paused: yes"
      else:
        echo "  Paused: no"
    let hasRuns = c.hasKey("unattended_runs") and c["unattended_runs"].kind != JNull
    let hasMax = c.hasKey("max_unattended") and c["max_unattended"].kind != JNull
    if hasRuns or hasMax:
      let rStr = if hasRuns: $c["unattended_runs"] else: "0"
      let mStr = if hasMax: $c["max_unattended"] else: "N/A"
      echo "  Unattended runs: " & rStr & "/" & mStr
    var nextRun = ""
    if c.hasKey("next_run_at") and c["next_run_at"].kind == JString:
      nextRun = c["next_run_at"].getStr()
    elif c.hasKey("next_run") and c["next_run"].kind == JString:
      nextRun = c["next_run"].getStr()
    echo "  Next run: " & (if nextRun != "": nextRun else: "N/A")
    if c.hasKey("entries") and c["entries"].kind == JArray and c["entries"].len > 0:
      echo "  Entries:"
      for e in c["entries"]:
        if e.kind != JObject: continue
        let sched = if e.hasKey("schedule") and e["schedule"].kind == JString and e["schedule"].getStr() != "": e["schedule"].getStr() else: "?"
        let cmdS = if e.hasKey("command") and e["command"].kind == JString: e["command"].getStr() else: ""
        var enext = ""
        if e.hasKey("next_run_at") and e["next_run_at"].kind == JString:
          enext = e["next_run_at"].getStr()
        if enext != "":
          echo "    " & sched & "  " & cmdS & "   (next " & enext & ")"
        else:
          echo "    " & sched & "  " & cmdS
    else:
      echo "  Entries: none"
    var recKey = ""
    if c.hasKey("recent_runs") and c["recent_runs"].kind == JArray and c["recent_runs"].len > 0:
      recKey = "recent_runs"
    elif c.hasKey("runs") and c["runs"].kind == JArray and c["runs"].len > 0:
      recKey = "runs"
    if recKey != "":
      echo "  Recent runs:"
      for e in c[recKey]:
        if e.kind != JObject: continue
        var at = ""
        if e.hasKey("started_at") and e["started_at"].kind == JString: at = e["started_at"].getStr()
        elif e.hasKey("ran_at") and e["ran_at"].kind == JString: at = e["ran_at"].getStr()
        elif e.hasKey("at") and e["at"].kind == JString: at = e["at"].getStr()
        if at == "": at = "?"
        var line = "    " & at
        if e.hasKey("status") and e["status"].kind == JString and e["status"].getStr() != "":
          line &= "  " & e["status"].getStr()
        if e.hasKey("exit_code") and e["exit_code"].kind != JNull:
          line &= "  exit " & $e["exit_code"]
        if e.hasKey("duration_ms") and e["duration_ms"].kind != JNull:
          line &= "  " & $e["duration_ms"] & "ms"
        elif e.hasKey("ms") and e["ms"].kind != JNull:
          line &= "  " & $e["ms"] & "ms"
        if e.hasKey("command") and e["command"].kind == JString and e["command"].getStr() != "":
          line &= "  " & e["command"].getStr()
        echo line
  except CatchableError:
    echo "Cron for " & serviceId

proc cmdServiceCronGet(serviceId: string, jsonOut: bool, publicKey, secretKey: string) =
  let resp = serviceCronGet(serviceId, publicKey, secretKey)
  if jsonOut:
    echo resp
    return
  printServiceCronState(resp, serviceId, false)

proc cmdServiceCronSet(serviceId, schedule, command: string, maxUnattended: int,
                       jsonOut: bool, publicKey, secretKey: string) =
  let resp = serviceCronSet(serviceId, schedule, command, maxUnattended, publicKey, secretKey)
  if jsonOut:
    echo resp
    return
  printServiceCronState(resp, serviceId, true)

proc cmdServiceCronSync(serviceId: string, maxUnattended: int,
                        jsonOut: bool, publicKey, secretKey: string) =
  let resp = serviceCronSync(serviceId, maxUnattended, publicKey, secretKey)
  if jsonOut:
    echo resp
    return
  printServiceCronState(resp, serviceId, true)

proc cmdServiceCronClear(serviceId: string, jsonOut: bool, publicKey, secretKey: string) =
  let resp = serviceCronClear(serviceId, publicKey, secretKey)
  if jsonOut:
    echo (if resp != "": resp else: "{}")
    return
  echo GREEN & "Cron cleared for " & serviceId & RESET

proc cmdService(name, ports, bootstrap, bootstrapFile, serviceType: string, list: bool, info, logs, tail, sleep, wake, destroy, resize: string, resizeVcpu: int, execute, command, dumpBootstrap, dumpFile, network: string, vcpu: int, unfreezeOnDemand: bool, setUnfreezeOnDemand, setUnfreezeOnDemandEnabled, lock, unlock, redeploy: string, inputFiles: seq[string], svcEnvs: seq[string], svcEnvFile, envAction, envTarget: string, publicKey: string, secretKey: string, domains = "", inputFilesPath: seq[string] = @[], addDomain = "", removeDomain = "", setDomains = "", domainsSet = false, setShowFreezePage = "", setShowFreezePageEnabled = false) =
  # Handle env subcommand
  if envAction != "":
    cmdServiceEnv(envAction, envTarget, svcEnvs, svcEnvFile, publicKey, secretKey)
    return

  if list:
    let authHeaders = buildAuthHeaders("GET", "/services", "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/services")} {authHeaders}"""
    echo execCurl(cmd)
    return

  if info != "":
    let path = fmt"/services/{pathId(info)}"
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/services/" & pathId(info))} {authHeaders}"""
    echo execCurl(cmd)
    return

  if logs != "":
    let path = fmt"/services/{pathId(logs)}/logs"
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/services/" & pathId(logs) & "/logs?all=true")} {authHeaders}"""
    stdout.write(execCurl(cmd))
    return

  if tail != "":
    let path = fmt"/services/{pathId(tail)}/logs"
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/services/" & pathId(tail) & "/logs")} {authHeaders}"""
    stdout.write(execCurl(cmd))
    return

  if sleep != "":
    let path = fmt"/services/{pathId(sleep)}/freeze"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(sleep) & "/freeze")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Service frozen: " & sleep & RESET
    return

  if wake != "":
    let path = fmt"/services/{pathId(wake)}/unfreeze"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(wake) & "/unfreeze")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Service unfreezing: " & wake & RESET
    return

  if destroy != "":
    let path = fmt"/services/{pathId(destroy)}"
    let status = execCurlDeleteWithSudo(path, publicKey, secretKey)
    if status >= 200 and status < 300:
      echo GREEN & "Service destroyed: " & destroy & RESET
    elif status != 428:  # 428 already handled in execCurlDeleteWithSudo
      stderr.writeLine(RED & "Error: Failed to destroy service" & RESET)
      quit(1)
    return

  if resize != "":
    if resizeVcpu <= 0:
      stderr.writeLine(RED & "Error: --resize requires --vcpu or -v" & RESET)
      quit(1)
    if resizeVcpu < 1 or resizeVcpu > 8:
      stderr.writeLine(RED & "Error: vCPU must be between 1 and 8" & RESET)
      quit(1)
    let json = fmt"""{{"vcpu":{resizeVcpu}}}"""
    let path = fmt"/services/{pathId(resize)}"
    let authHeaders = buildAuthHeaders("PATCH", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X PATCH {apiUrl("/services/" & pathId(resize))} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    discard execCurlBody(cmd, json)
    let ram = resizeVcpu * 2
    echo GREEN & "Service resized to " & $resizeVcpu & " vCPU, " & $ram & " GB RAM" & RESET
    return

  if setUnfreezeOnDemand != "":
    let enabledLower = setUnfreezeOnDemandEnabled.toLowerAscii()
    var enabled = false
    if enabledLower == "true" or enabledLower == "1":
      enabled = true
    elif enabledLower == "false" or enabledLower == "0":
      enabled = false
    else:
      stderr.writeLine(RED & "Error: --set-unfreeze-on-demand requires true or false, got: " & setUnfreezeOnDemandEnabled & RESET)
      quit(1)
    if setServiceUnfreezeOnDemand(setUnfreezeOnDemand, enabled, publicKey, secretKey):
      let status = if enabled: "enabled" else: "disabled"
      echo GREEN & "Unfreeze-on-demand " & status & " for service: " & setUnfreezeOnDemand & RESET
    else:
      stderr.writeLine(RED & "Error: Failed to update unfreeze-on-demand setting" & RESET)
      quit(1)
    return

  if setShowFreezePage != "":
    if setServiceShowFreezePage(setShowFreezePage, setShowFreezePageEnabled, publicKey, secretKey):
      let status = if setShowFreezePageEnabled: "enabled" else: "disabled"
      echo GREEN & "Show-freeze-page " & status & " for service: " & setShowFreezePage & RESET
    else:
      stderr.writeLine(RED & "Error: Failed to update show-freeze-page setting" & RESET)
      quit(1)
    return

  if lock != "":
    let path = fmt"/services/{pathId(lock)}/lock"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(lock) & "/lock")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Service locked: " & lock & RESET
    return

  if unlock != "":
    let path = fmt"/services/{pathId(unlock)}/unlock"
    let status = execCurlPostWithSudo(path, "{}", publicKey, secretKey)
    if status >= 200 and status < 300:
      echo GREEN & "Service unlocked: " & unlock & RESET
    elif status != 428:
      stderr.writeLine(RED & "Error: Failed to unlock service" & RESET)
      quit(1)
    return

  if addDomain != "":
    if not domainsSet:
      stderr.writeLine(RED & "Error: --domains required with --add-domain" & RESET)
      quit(1)
    let response = updateServiceDomains(addDomain, "add", domains, publicKey, secretKey)
    echo GREEN & "Custom domains updated" & RESET
    echo response
    return

  if removeDomain != "":
    if not domainsSet:
      stderr.writeLine(RED & "Error: --domains required with --remove-domain" & RESET)
      quit(1)
    let response = updateServiceDomains(removeDomain, "remove", domains, publicKey, secretKey)
    echo GREEN & "Custom domains updated" & RESET
    echo response
    return

  if setDomains != "":
    if not domainsSet:
      stderr.writeLine(RED & "Error: --domains required with --set-domains" & RESET)
      quit(1)
    let response = updateServiceDomains(setDomains, "custom_domains", domains, publicKey, secretKey)
    echo GREEN & "Custom domains updated" & RESET
    echo response
    return

  if redeploy != "":
    var json = "{"
    var hasContent = false
    if bootstrap != "":
      json.add(fmt""""bootstrap":"{escapeJson(bootstrap)}"""")
      hasContent = true
    if bootstrapFile != "":
      if fileExists(bootstrapFile):
        let bootCode = readFile(bootstrapFile)
        if hasContent: json.add(",")
        json.add(fmt""""bootstrap_content":"{escapeJson(bootCode)}"""")
        hasContent = true
      else:
        stderr.writeLine(RED & "Error: Bootstrap file not found: " & bootstrapFile & RESET)
        quit(1)
    let inputFilesJson = buildInputFilesJson(inputFiles, inputFilesPath)
    if inputFilesJson.len > 0:
      if hasContent:
        json.add(inputFilesJson)
      else:
        json.add(inputFilesJson[1 .. ^1])
    json.add("}")
    let path = fmt"/services/{pathId(redeploy)}/redeploy"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(redeploy) & "/redeploy")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo GREEN & "Service redeployed: " & redeploy & RESET
    echo response
    return

  if execute != "":
    let json = fmt"""{{"command":"{escapeJson(command)}"}}"""
    let path = fmt"/services/{pathId(execute)}/execute"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(execute) & "/execute")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    let res = resolveServiceExec(response, publicKey, secretKey)
    stdout.write(jobOutStr(res, "stdout"))
    stderr.write(jobOutStr(res, "stderr"))
    var exitCode = jobExitCode(res)
    let failedStatus = jobFailedStatus(res)
    if exitCode == 0 and failedStatus != "":
      stderr.writeLine(RED & "Error: job " & failedStatus & RESET)
      exitCode = 1
    let finalCode = if exitCode == 0: 0 elif exitCode >= 1 and exitCode <= 255: exitCode else: 1
    if finalCode != 0:
      quit(finalCode)
    return

  if dumpBootstrap != "":
    stderr.writeLine("Fetching bootstrap script from " & dumpBootstrap & "...")
    let json = """{"command":"cat /tmp/bootstrap.sh"}"""
    let path = fmt"/services/{pathId(dumpBootstrap)}/execute"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(dumpBootstrap) & "/execute")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    let res = resolveServiceExec(response, publicKey, secretKey)

    let bootstrapScript = jobOutStr(res, "stdout")
    if bootstrapScript.len > 0:
      if dumpFile != "":
        # Atomic, symlink-refusing, owner-only (0700: script stays executable).
        if symlinkExists(dumpFile) or not writePrivateFile(dumpFile, bootstrapScript, 0o700):
          stderr.writeLine(RED & "Error: Could not write to " & dumpFile & " (symlink or write failure)" & RESET)
          quit(1)
        echo "Bootstrap saved to " & dumpFile
      else:
        stdout.write(bootstrapScript)
    else:
      stderr.writeLine(RED & "Error: Failed to fetch bootstrap (service not running or no bootstrap file)" & RESET)
      quit(1)
    return

  if name != "":
    var json = fmt"""{{"name":"{escapeJson(name)}""""
    if ports != "": json.add(fmt""","ports":[{portsCsv(ports)}]""")
    if domains != "":
      var domainItems: seq[string] = @[]
      for d in domains.split(','):
        let dd = d.strip()
        if dd != "": domainItems.add("\"" & escapeJson(dd) & "\"")
      if domainItems.len > 0:
        json.add(""","custom_domains":[""" & domainItems.join(",") & "]")
    if bootstrap != "":
      json.add(fmt""","bootstrap":"{escapeJson(bootstrap)}"""")
    if bootstrapFile != "":
      if fileExists(bootstrapFile):
        let bootCode = readFile(bootstrapFile)
        json.add(fmt""","bootstrap_content":"{escapeJson(bootCode)}"""")
      else:
        stderr.writeLine(RED & "Error: Bootstrap file not found: " & bootstrapFile & RESET)
        quit(1)
    if serviceType != "": json.add(fmt""","service_type":"{escapeJson(serviceType)}"""")
    if network != "": json.add(fmt""","network_mode":"{escapeJson(network)}"""")
    if vcpu > 0: json.add(fmt""","vcpu":{vcpu}""")
    if targetOs != "": json.add(fmt""","os":"{escapeJson(targetOs)}"""")
    if unfreezeOnDemand: json.add(""","unfreeze_on_demand":true""")
    json.add(buildInputFilesJson(inputFiles, inputFilesPath))
    json.add("}")

    echo YELLOW & "Creating service..." & RESET
    let authHeaders = buildAuthHeaders("POST", "/services", json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo response

    # Auto-set vault if -e or --env-file provided
    if svcEnvs.len > 0 or svcEnvFile != "":
      var serviceId = extractJsonField(response, "service_id")
      if serviceId == "": serviceId = extractJsonField(response, "id")
      if serviceId != "":
        let envContent = buildEnvContent(svcEnvs, svcEnvFile)
        if serviceEnvSet(serviceId, envContent, publicKey, secretKey):
          echo GREEN & "Vault configured for service " & serviceId & RESET
        else:
          stderr.writeLine(YELLOW & "Warning: Failed to set vault" & RESET)
    return

  stderr.writeLine(RED & "Error: Specify --name to create a service" & RESET)
  quit(1)

proc pctEncode(v: string): string =
  for c in v:
    if c in {'A'..'Z', 'a'..'z', '0'..'9', '-', '_', '.', '~'}: result.add(c)
    else: result.add('%' & toHex(ord(c), 2))

proc isSafeBrowserUrl(url: string): bool =
  ## Strict browser-launch URL check: http(s) scheme, non-empty host, no
  ## userinfo, and no whitespace or control characters anywhere.
  for c in url:
    if ord(c) <= 0x20 or ord(c) == 0x7f: return false
  var rest: string
  if url.startsWith("https://"): rest = url[8 .. ^1]
  elif url.startsWith("http://"): rest = url[7 .. ^1]
  else: return false
  var hostEnd = rest.len
  for i, c in rest:
    if c in {'/', '?', '#'}:
      hostEnd = i
      break
  var authority = rest[0 ..< hostEnd]
  if '@' in authority: return false
  let colon = authority.rfind(':')
  if colon >= 0: authority = authority[0 ..< colon]
  return authority.len > 0

proc cmdKey(buyCredit: bool, publicKey: string, secretKey: string) =
  if buyCredit:
    # --buy-credit: open our portal's buy credit page
    let buyCreditUrl = PORTAL_BASE & "/buy-credit?key=" & pctEncode(publicKey)
    if not isSafeBrowserUrl(buyCreditUrl):
      stderr.writeLine(RED & "Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)" & RESET)
      quit(1)
    echo "Opening buy credit page in browser..."
    echo "If browser doesn't open, visit: " & buyCreditUrl
    # Direct argv (no shell): our URL is a single argument to xdg-open.
    try:
      discard execProcess("xdg-open", args = @[buyCreditUrl], options = {poUsePath, poStdErrToStdOut})
    except OSError:
      try:
        discard execProcess("open", args = @[buyCreditUrl], options = {poUsePath, poStdErrToStdOut})
      except OSError:
        discard
    return
  # Display per CLI_SPEC.md "`un key` output": the API returns no public key,
  # so we print ours; expiry derives from valid_through (ms since epoch).
  let authHeaders = buildAuthHeaders("POST", "/keys/validate", "", publicKey, secretKey)
  let cmd = "curl -s -X POST " & apiUrl("/keys/validate") & " " & authHeaders
  let r = curlCapture(cmd)
  if r.status == 0:
    stderr.writeLine(RED & "Error: request to " & API_BASE & "/keys/validate failed" & RESET)
    quit(1)
  quitOnPaymentRate(r)
  let code = $r.status
  var kr = newJObject()
  try:
    let parsed = parseJson(r.body)
    if parsed.kind == JObject: kr = parsed
  except CatchableError:
    discard
  var state = "invalid"
  var reason = ""
  if code == "200":
    state = if kr.hasKey("status"): kr["status"].getStr() elif kr{"valid"}.getBool(): "active" else: "invalid"
    reason = "status " & state
  elif code == "401":
    reason = if kr.hasKey("error"): kr["error"].getStr() else: "unauthorized"
    state = case reason
      of ":expired", "expired": "expired"
      of ":suspended", "suspended": "suspended"
      else: "invalid"
  else:
    stderr.writeLine(RED & "Error: HTTP " & code & " " & kr{"error"}.getStr() & RESET)
    quit(4)
  case state
  of "active": discard
  of "expired":
    echo RED & "Expired" & RESET
    echo "Public Key: " & publicKey
    echo YELLOW & "To buy credit: Visit " & PORTAL_BASE & "/buy-credit?key=" & publicKey & RESET
    quit(3)
  of "suspended":
    echo RED & "Suspended" & RESET
    echo "Public Key: " & publicKey
    quit(3)
  else:
    echo RED & "Invalid" & RESET
    echo "Public Key: " & publicKey
    echo "Reason: " & reason
    quit(3)
  # Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
  var billing = "N/A"
  if kr.hasKey("billing") and kr["billing"].kind == JString and kr["billing"].getStr() != "":
    billing = kr["billing"].getStr()
  elif kr.hasKey("tier") and kr["tier"].kind in {JInt, JFloat}:
    let t = if kr["tier"].kind == JInt: kr["tier"].getBiggestInt() else: int64(kr["tier"].getFloat())
    billing = if t == -1: "free" elif t == 0: "demo" else: "credit"
  let concurrency = if kr.hasKey("concurrency") and kr["concurrency"].kind in {JInt, JFloat}: ($kr["concurrency"]) else: "N/A"
  let status = if kr.hasKey("status"): kr["status"].getStr() else: "N/A"
  var expires = "N/A"
  var remaining = "N/A"
  if kr.hasKey("valid_through") and kr["valid_through"].kind in {JInt, JFloat}:
    let vt = if kr["valid_through"].kind == JInt: kr["valid_through"].getBiggestInt() else: int64(kr["valid_through"].getFloat())
    let secs = vt div 1000
    expires = fromUnix(secs).utc.format("yyyy-MM-dd'T'HH:mm:ss'Z'")
    let left = secs - getTime().toUnix()
    remaining = if left <= 0: "expired" else: $(left div 86400) & "d " & $(left mod 86400 div 3600) & "h " & $(left mod 3600 div 60) & "m"
  echo GREEN & "Valid" & RESET
  echo "Public Key: " & publicKey
  echo "Billing: " & billing
  echo "Concurrency: " & concurrency
  if billing == "credit" and kr.hasKey("credit_balance_usd") and kr["credit_balance_usd"].kind == JString:
    echo "Credit: $" & kr["credit_balance_usd"].getStr()
  echo "Status: " & status
  echo "Expires: " & expires
  echo "Time Remaining: " & remaining

proc cmdLanguages(jsonOutput: bool, publicKey: string, secretKey: string) =
  # Try to load from cache first
  var response = loadLanguagesCache()

  if response == "":
    # Fetch from API
    let authHeaders = buildAuthHeaders("GET", "/languages", "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/languages")} {authHeaders}"""
    response = execCurl(cmd)

    # Save to cache
    saveLanguagesCache(response)

  if jsonOutput:
    # Extract languages array and output as JSON
    let langStart = response.find("\"languages\":")
    if langStart >= 0:
      var bracketStart = response.find("[", langStart)
      if bracketStart >= 0:
        var depth = 1
        var bracketEnd = bracketStart + 1
        while bracketEnd < response.len and depth > 0:
          if response[bracketEnd] == '[': inc depth
          elif response[bracketEnd] == ']': dec depth
          inc bracketEnd
        if bracketEnd <= response.len:
          echo response[bracketStart..<bracketEnd]
        else:
          echo "[]"
      else:
        echo "[]"
    else:
      echo "[]"
  else:
    # Extract each language and print one per line
    let langStart = response.find("\"languages\":")
    if langStart >= 0:
      var bracketStart = response.find("[", langStart)
      if bracketStart >= 0:
        var pos = bracketStart + 1
        while pos < response.len:
          # Skip whitespace
          while pos < response.len and response[pos] in {' ', '\n', '\r', '\t', ','}: inc pos
          if pos >= response.len or response[pos] == ']': break
          # Find quoted string
          if response[pos] == '"':
            let start = pos + 1
            var endPos = start
            while endPos < response.len and response[endPos] != '"':
              inc endPos
            if endPos > start:
              echo response[start..<endPos]
            pos = endPos + 1
          else:
            inc pos

proc cmdSnapshot(list: bool, infoId, sessionId, serviceId, restoreId, deleteId, lockId, unlockId, cloneId, cloneType, name, ports, shell: string, hot: bool, publicKey, secretKey: string) =
  if list:
    let authHeaders = buildAuthHeaders("GET", "/snapshots", "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/snapshots")} {authHeaders}"""
    echo execCurl(cmd)
    return

  if infoId != "":
    let path = fmt"/snapshots/{pathId(infoId)}"
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/snapshots/" & pathId(infoId))} {authHeaders}"""
    echo execCurl(cmd)
    return

  if sessionId != "":
    var json = "{"
    var hasContent = false
    if name != "":
      json.add(fmt""""name":"{escapeJson(name)}"""")
      hasContent = true
    if hot:
      if hasContent: json.add(",")
      json.add(""""hot":true""")
    json.add("}")
    let path = fmt"/sessions/{pathId(sessionId)}/snapshot"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/sessions/" & pathId(sessionId) & "/snapshot")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo GREEN & "Snapshot created" & RESET
    echo response
    return

  if serviceId != "":
    var json = "{"
    var hasContent = false
    if name != "":
      json.add(fmt""""name":"{escapeJson(name)}"""")
      hasContent = true
    if hot:
      if hasContent: json.add(",")
      json.add(""""hot":true""")
    json.add("}")
    let path = fmt"/services/{pathId(serviceId)}/snapshot"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/services/" & pathId(serviceId) & "/snapshot")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo GREEN & "Snapshot created" & RESET
    echo response
    return

  if restoreId != "":
    let path = fmt"/snapshots/{pathId(restoreId)}/restore"
    let authHeaders = buildAuthHeaders("POST", path, "{}", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/snapshots/" & pathId(restoreId) & "/restore")} -H 'Content-Type: application/json' {authHeaders} -d '{{}}'"""
    let response = execCurl(cmd)
    echo GREEN & "Snapshot restored" & RESET
    echo response
    return

  if deleteId != "":
    let path = fmt"/snapshots/{pathId(deleteId)}"
    let status = execCurlDeleteWithSudo(path, publicKey, secretKey)
    if status >= 200 and status < 300:
      echo GREEN & "Snapshot deleted: " & deleteId & RESET
    elif status != 428:
      stderr.writeLine(RED & "Error: Failed to delete snapshot" & RESET)
      quit(1)
    return

  if lockId != "":
    let path = fmt"/snapshots/{pathId(lockId)}/lock"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/snapshots/" & pathId(lockId) & "/lock")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Snapshot locked: " & lockId & RESET
    return

  if unlockId != "":
    let path = fmt"/snapshots/{pathId(unlockId)}/unlock"
    let status = execCurlPostWithSudo(path, "{}", publicKey, secretKey)
    if status >= 200 and status < 300:
      echo GREEN & "Snapshot unlocked: " & unlockId & RESET
    elif status != 428:
      stderr.writeLine(RED & "Error: Failed to unlock snapshot" & RESET)
      quit(1)
    return

  if cloneId != "":
    let cloneTypeName = if cloneType != "": cloneType else: "session"
    var json = fmt"""{{"type":"{escapeJson(cloneTypeName)}""""
    if name != "": json.add(fmt""","name":"{escapeJson(name)}"""")
    if ports != "": json.add(fmt""","ports":[{portsCsv(ports)}]""")
    if shell != "": json.add(fmt""","shell":"{escapeJson(shell)}"""")
    json.add("}")
    let path = fmt"/snapshots/{pathId(cloneId)}/clone"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/snapshots/" & pathId(cloneId) & "/clone")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo GREEN & "Snapshot cloned" & RESET
    echo response
    return

  stderr.writeLine(RED & "Error: Use --list, --info, --session, --service, --restore, --delete, --lock, --unlock, or --clone" & RESET)
  quit(1)

# ---------------------------------------------------------------------------
# PaaS logs (CLI_SPEC.md "PaaS Logs Command"): GET {PORTAL}/logs/{source}[/stream].
# HMAC covers "ts:GET:/logs/{source}:" (path only). curl runs from an argv list
# (no shell); the secret never leaves this process, only its signature does.
# ---------------------------------------------------------------------------

proc addQuery(url: var string, key, val: string) =
  if val == "": return
  url.add(if '?' in url: '&' else: '?')
  url.add(key & "=" & pctEncode(val))

proc logsPath(source: string, stream: bool): string =
  let src = if source == "": "all" else: source
  result = "/logs/" & src
  if stream: result.add("/stream")

proc portalAuthArgs(dir, path, publicKey, secretKey: string): seq[string] =
  ## Writes our auth headers to a 0600 curl config inside private dir and
  ## returns the -K args, so keys and signatures never reach curl's argv.
  let cf = dir / "auth.cfg"
  if not writePrivateFile(cf, authCfgLines("GET", path, "", publicKey, secretKey)):
    stderr.writeLine("Error: cannot write private curl config")
    quit(1)
  result = @["-K", cf]

const STATUS_MARK = "__UNSB_HTTP_STATUS__"

# Raw fetch: (status, body); status 0 = curl never got a response.
proc logsFetchRaw(source: string, lines: int, since, grep, level, publicKey, secretKey: string): (int, string) =
  let path = logsPath(source, false)
  var url = PORTAL_BASE & path & "?lines=" & $lines
  url.addQuery("since", since)
  url.addQuery("grep", grep)
  url.addQuery("level", level)
  let dir = makePrivateDir()
  defer:
    try: removeDir(dir)
    except OSError: discard
  let args = @["-s", "--connect-timeout", "30", "--max-time", "120", "-X", "GET", url] & portalAuthArgs(dir, path, publicKey, secretKey) &
             @["-A", "un-cli/2.0", "-w", "\n" & STATUS_MARK & "%{http_code}"]
  var output = ""
  try:
    output = execProcess("curl", args = args, options = {poUsePath, poStdErrToStdOut})
  except OSError:
    return (0, "")
  let idx = output.rfind("\n" & STATUS_MARK)
  if idx < 0: return (0, output)
  let status = try: parseInt(output[idx + 1 + STATUS_MARK.len .. ^1].strip()) except ValueError: 0
  return (status, output[0 ..< idx])

proc paasCursorPath(): string =
  let home = getEnv("HOME", "")
  if home == "": "" else: home / ".unsandbox" / "paas_log_cursor"

proc resolvePaasCursorPath(cursorFile: string): string =
  ## A non-empty --cursor-file wins and never consults HOME; an empty value
  ## falls back to the default ~/.unsandbox/paas_log_cursor.
  if cursorFile != "": cursorFile else: paasCursorPath()

proc readPaasCursor(cursorFile = ""): string =
  let p = resolvePaasCursorPath(cursorFile)
  # symlinkExists uses lstat: refuse a (possibly dangling) symlinked cursor.
  if p == "" or symlinkExists(p) or not fileExists(p): return ""
  try:
    let ts = parseBiggestInt(readFile(p).strip())
    if ts <= 0: return ""
    var ago = epochTime().int64 - ts
    if ago < 5: ago = 5
    return $ago & "s"
  except CatchableError:
    return ""

proc writePaasCursor(cursorFile = "") =
  let p = resolvePaasCursorPath(cursorFile)
  if p == "": return
  try:
    if cursorFile == "":
      # Default path only: create/chmod ~/.unsandbox as 0700. A custom
      # --cursor-file never creates or chmods its parent directory.
      let dir = parentDir(p)
      if symlinkExists(dir): return
      createDir(dir)
      discard posix.chmod(dir.cstring, posix.Mode(0o700))
    discard writePrivateFile(p, $epochTime().int64 & "\n")
  except CatchableError:
    discard

proc jStr(n: JsonNode, key: string): string =
  if n != nil and n.kind == JObject and n.hasKey(key) and n[key].kind == JString: n[key].getStr() else: ""

proc printPaasError(status: int, body: string) =
  var msg = ""
  try: msg = jStr(parseJson(body), "error")
  except CatchableError: discard
  if msg != "": stderr.writeLine("Error: HTTP " & $status & " — " & msg)
  else: stderr.writeLine("Error: HTTP " & $status)

proc fetchPaasLogs(source: string, lines: int, since, grep: string, jsonOut: bool, level, publicKey, secretKey: string, cursorFile = ""): int =
  let (status, body) = logsFetchRaw(source, lines, since, grep, level, publicKey, secretKey)
  if status == 0:
    stderr.writeLine("Error: Network error fetching logs")
    return 1
  if status != 200:
    printPaasError(status, body)
    return 1
  writePaasCursor(cursorFile)
  if jsonOut:
    echo body
    return 0
  var root: JsonNode
  try: root = parseJson(body)
  except CatchableError:
    stderr.writeLine("Error: Invalid response format")
    return 1
  if root.kind != JObject or not root.hasKey("lines") or root["lines"].kind != JArray:
    stderr.writeLine("Error: Invalid response format")
    return 1
  let isAll = root.hasKey("sources")
  for item in root["lines"]:
    if item.kind == JString:
      echo item.getStr()
    elif item.kind == JObject:
      let src = jStr(item, "source")
      if isAll and src != "": echo "\x1b[36m" & src.alignLeft(12) & "\x1b[0m " & jStr(item, "line")
      else: echo jStr(item, "line")
  return 0

# Follow {PORTAL}/logs/{source}/stream; reconnect (2s doubling to 30s) with
# since= covering the gap and a fresh signature. 401/403 is fatal.
proc streamPaasLogs(source, grep, level, publicKey, secretKey: string): int =
  let path = logsPath(source, true)
  var base = PORTAL_BASE & path
  base.addQuery("grep", grep)
  base.addQuery("level", level)
  stderr.writeLine("Streaming " & source & " logs... (Ctrl+C to stop)")
  var delay = 2
  var lastRecv: int64 = 0
  var reconnect = false
  let dir = makePrivateDir()
  defer:
    try: removeDir(dir)
    except OSError: discard
  while true:
    var url = base
    if reconnect and lastRecv > 0:
      let gap = max(epochTime().int64 - lastRecv + 5, 10)
      url.add((if '?' in url: "&" else: "?") & "since=" & $gap & "s")
    let args = @["-s", "-N", "--http1.1", "-H", "Accept: text/event-stream"] &
               portalAuthArgs(dir, path, publicKey, secretKey) &
               @["-A", "un-cli/2.0", "-w", "\n" & STATUS_MARK & "%{http_code}\n", url]
    let connectedAt = epochTime().int64
    var status = 0
    var p: Process
    try:
      p = startProcess("curl", args = args, options = {poUsePath})
    except OSError:
      stderr.writeLine("Error: Stream error: cannot run curl")
      return 1
    let outp = p.outputStream
    var line = ""
    while outp.readLine(line):
      if line.startsWith(STATUS_MARK):
        status = try: parseInt(line[STATUS_MARK.len .. ^1].strip()) except ValueError: 0
        continue
      if not line.startsWith("data:"): continue
      let data = line[5 .. ^1].strip(trailing = false)
      if data == "" or data == ":keepalive": continue
      try:
        let n = parseJson(data)
        if n.kind == JObject and n.hasKey("line"):
          let src = if jStr(n, "source") != "": jStr(n, "source") else: source
          stdout.writeLine("\x1b[36m" & src.alignLeft(12) & "\x1b[0m " & jStr(n, "line"))
        else:
          stdout.writeLine(data)
      except CatchableError:
        stdout.writeLine(data)
      stdout.flushFile()
      lastRecv = epochTime().int64
    discard p.waitForExit()
    p.close()
    if status == 401 or status == 403:
      stderr.writeLine("Error: HTTP " & $status & " (auth failed)")
      return 1
    if status != 0 and status != 200 and status < 500:
      stderr.writeLine("Error: HTTP " & $status)
      return 1
    if status == 0 and not reconnect and lastRecv == 0:
      stderr.writeLine("Error: Stream error: could not connect")
      return 1
    if epochTime().int64 - connectedAt > 30: delay = 2
    sleep(delay * 1000)
    delay = min(delay * 2, 30)
    reconnect = true

proc paasLogsHelp() =
  stderr.write("""Usage: un paas logs [options]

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

Examples:
  un paas logs                             # last 100 lines from all sources
  un paas logs --api --lines 500           # last 500 API log lines
  un paas logs --portal --grep error       # portal logs matching 'error'
  un paas logs --pool cammy --since 1h     # cammy pool logs from last hour
  un paas logs -l warning                  # warnings and above from all sources
  un paas logs --follow                    # follow all logs in real-time
  un paas logs --follow -l warning         # follow warnings+ in real-time

Requires a partner API key with log access enabled.
""")

# `un paas logs ...` (args after "logs"); -p/-k/--account come from main's pre-scan.
proc cmdPaasLogs(args: seq[string], publicKey, secretKey: string): int =
  var source = "all"
  var lines = 100
  var since, grep, level, cursorFile = ""
  var follow, jsonOut = false
  var i = 0
  while i < args.len:
    let a = args[i]
    let hasNext = i + 1 < args.len
    if a in ["-p", "-k", "--account"] and hasNext: inc i
    elif a == "--source" and hasNext: source = args[i+1]; inc i
    elif a == "--all": source = "all"
    elif a == "--api": source = "api"
    elif a == "--portal": source = "portal"
    elif a == "--pool" and hasNext: source = "pool/" & args[i+1]; inc i
    elif a in ["--lines", "-n"] and hasNext:
      lines = try: parseInt(args[i+1]) except ValueError: 0
      lines = max(1, min(lines, 10000)); inc i
    elif a == "--since" and hasNext: since = args[i+1]; inc i
    elif a == "--grep" and hasNext: grep = args[i+1]; inc i
    elif a in ["--level", "-l"] and hasNext: level = args[i+1]; inc i
    elif a in ["--follow", "-f"]: follow = true
    elif a == "--json": jsonOut = true
    elif a == "--cursor-file" and hasNext: cursorFile = args[i+1]; inc i
    elif a.startsWith("--cursor-file="): cursorFile = a["--cursor-file=".len .. ^1]
    elif a in ["-h", "--help"]:
      paasLogsHelp()
      return 0
    inc i
  if publicKey == "":
    stderr.writeLine("Error: API credentials required.\n  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n  Create ~/.unsandbox/accounts.csv with: public_key,secret_key")
    return 1
  if follow: return streamPaasLogs(source, grep, level, publicKey, secretKey)
  if since == "":
    since = readPaasCursor(cursorFile)
    if since == "": since = "5m"
  return fetchPaasLogs(source, lines, since, grep, jsonOut, level, publicKey, secretKey, cursorFile)

proc cmdLogs(source: string, lines: int, since, grep: string, follow: bool, publicKey, secretKey: string) =
  ## Library-style entry kept for compatibility: portal /logs/{source}.
  let src = if source != "": source else: "all"
  let rc = if follow: streamPaasLogs(src, grep, "", publicKey, secretKey)
           else: fetchPaasLogs(src, (if lines > 0: min(lines, 10000) else: 100), (if since != "": since else: "5m"), grep, false, "", publicKey, secretKey)
  if rc != 0: quit(rc)

proc cmdHealth() =
  let cmd = fmt"""curl -s --connect-timeout 30 --max-time 120 -X GET {apiUrl("/health")}"""
  let response = execProcess(cmd)
  if response.contains("\"status\":\"healthy\"") or response.contains("\"ok\":true"):
    echo GREEN & "API is healthy" & RESET
  else:
    echo RED & "API may be unhealthy" & RESET
  echo response

proc cmdVersion() =
  echo "un.nim version 4.4.0"
  echo "API: " & API_BASE
  echo "Portal: " & PORTAL_BASE

proc cmdImage(list: bool, listFilter: string, infoId, deleteId, lockId, unlockId, publishId, sourceType, visibilityId, visibilityMode, spawnId, cloneId, name, ports, grantId, revokeId, trustedId, trustedKey, transferId, toKey, description, publicKey, secretKey: string) =
  if listFilter != "":
    let path = "/images/" & pathId(listFilter)
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl(path)} {authHeaders}"""
    echo execCurl(cmd)
    return

  if list:
    let authHeaders = buildAuthHeaders("GET", "/images", "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/images")} {authHeaders}"""
    echo execCurl(cmd)
    return

  if infoId != "":
    let path = fmt"/images/{pathId(infoId)}"
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/images/" & pathId(infoId))} {authHeaders}"""
    echo execCurl(cmd)
    return

  if deleteId != "":
    let path = fmt"/images/{pathId(deleteId)}"
    let status = execCurlDeleteWithSudo(path, publicKey, secretKey)
    if status >= 200 and status < 300:
      echo GREEN & "Image deleted: " & deleteId & RESET
    elif status != 428:  # 428 already handled
      stderr.writeLine(RED & "Error: Failed to delete image" & RESET)
      quit(1)
    return

  if lockId != "":
    let path = fmt"/images/{pathId(lockId)}/lock"
    let authHeaders = buildAuthHeaders("POST", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/images/" & pathId(lockId) & "/lock")} {authHeaders}"""
    discard execCurl(cmd)
    echo GREEN & "Image locked: " & lockId & RESET
    return

  if unlockId != "":
    let path = fmt"/images/{pathId(unlockId)}/unlock"
    let status = execCurlPostWithSudo(path, "{}", publicKey, secretKey)
    if status >= 200 and status < 300:
      echo GREEN & "Image unlocked: " & unlockId & RESET
    elif status != 428:  # 428 already handled
      stderr.writeLine(RED & "Error: Failed to unlock image" & RESET)
      quit(1)
    return

  if publishId != "":
    if sourceType == "":
      stderr.writeLine(RED & "Error: --publish requires --source-type (service or snapshot)" & RESET)
      quit(1)
    let body = %*{"source_type": sourceType, "source_id": publishId}
    if name != "": body["name"] = %name
    if description != "": body["description"] = %description
    let json = $body
    let authHeaders = buildAuthHeaders("POST", "/images", json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/images")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo GREEN & "Image published" & RESET
    echo response
    return

  if visibilityId != "" and visibilityMode != "":
    let json = fmt"""{{"visibility":"{escapeJson(visibilityMode)}"}}"""
    let path = fmt"/images/{pathId(visibilityId)}/visibility"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/images/" & pathId(visibilityId) & "/visibility")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    discard execCurlBody(cmd, json)
    echo GREEN & "Image visibility set to " & visibilityMode & ": " & visibilityId & RESET
    return

  if spawnId != "":
    var json = "{"
    var hasContent = false
    if name != "":
      json.add(fmt""""name":"{escapeJson(name)}"""")
      hasContent = true
    if ports != "":
      if hasContent: json.add(",")
      json.add(fmt""""ports":[{portsCsv(ports)}]""")
    json.add("}")
    let path = fmt"/images/{pathId(spawnId)}/spawn"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/images/" & pathId(spawnId) & "/spawn")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo GREEN & "Service spawned from image" & RESET
    echo response
    return

  if cloneId != "":
    var json = "{"
    if name != "":
      json.add(fmt""""name":"{escapeJson(name)}"""")
    json.add("}")
    let path = fmt"/images/{pathId(cloneId)}/clone"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/images/" & pathId(cloneId) & "/clone")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    let response = execCurlBody(cmd, json)
    echo GREEN & "Image cloned" & RESET
    echo response
    return

  if grantId != "":
    if trustedKey == "":
      stderr.writeLine(RED & "Error: --grant requires --trusted-key" & RESET)
      quit(1)
    let json = $(%*{"api_key": trustedKey})
    let path = fmt"/images/{pathId(grantId)}/grant"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/images/" & pathId(grantId) & "/grant")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    discard execCurlBody(cmd, json)
    echo GREEN & "Access granted to " & trustedKey & RESET
    return

  if revokeId != "":
    if trustedKey == "":
      stderr.writeLine(RED & "Error: --revoke requires --trusted-key" & RESET)
      quit(1)
    let json = $(%*{"api_key": trustedKey})
    let path = fmt"/images/{pathId(revokeId)}/revoke"
    let authHeaders = buildAuthHeaders("POST", path, json, publicKey, secretKey)
    let cmd = fmt"""curl -s -X POST {apiUrl("/images/" & pathId(revokeId) & "/revoke")} -H 'Content-Type: application/json' {authHeaders} --data-binary @BODYFILE"""
    discard execCurlBody(cmd, json)
    echo GREEN & "Access revoked from " & trustedKey & RESET
    return

  if trustedId != "":
    let path = fmt"/images/{pathId(trustedId)}/trusted"
    let authHeaders = buildAuthHeaders("GET", path, "", publicKey, secretKey)
    let cmd = fmt"""curl -s -X GET {apiUrl("/images/" & pathId(trustedId) & "/trusted")} {authHeaders}"""
    echo execCurl(cmd)
    return

  if transferId != "":
    if toKey == "":
      stderr.writeLine(RED & "Error: --transfer requires --to-key" & RESET)
      quit(1)
    let json = fmt"""{{"to_api_key":"{escapeJson(toKey)}"}}"""
    let path = fmt"/images/{pathId(transferId)}/transfer"
    let status = execCurlPostWithSudo(path, json, publicKey, secretKey)
    if status >= 200 and status < 300:
      echo GREEN & "Image transferred to " & toKey & RESET
    elif status != 428:
      stderr.writeLine(RED & "Error: Failed to transfer image" & RESET)
      quit(1)
    return

  stderr.writeLine(RED & "Error: Use --list, --owned, --shared, --public, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --grant, --revoke, --trusted, or --transfer" & RESET)
  quit(1)

proc loadCredentialsFromCsv(csvPath: string, accountIndex: int): tuple[pk: string, sk: string] =
  ## Load public_key,secret_key from CSV at given row index (0-based, skipping comments/blanks).
  result = ("", "")
  if not fileExists(csvPath):
    return
  try:
    let content = readFile(csvPath)
    var dataIndex = 0
    for line in content.splitLines():
      let trimmed = line.strip()
      if trimmed.len == 0 or trimmed.startsWith("#"):
        continue
      if dataIndex == accountIndex:
        let parts = trimmed.split(',')
        if parts.len >= 2:
          result = (parts[0].strip(), parts[1].strip())
        return
      dataIndex.inc
  except:
    discard

proc parseEnvAccount(): int =
  let raw = getEnv("UNSANDBOX_ACCOUNT", "")
  if raw.len == 0:
    return 0
  for ch in raw:
    if ch < '0' or ch > '9':
      return 0
  try:
    let parsed = parseInt(raw)
    if parsed >= 0:
      return parsed
  except ValueError:
    discard
  return 0

proc credentialsCsvPath(argPk, argSk: string, accountIndex: int): string =
  ## The accounts.csv the credentials came from, or "" (flags / env vars).
  ## Mirrors resolveCredentials' tiers.
  if argPk != "" and argSk != "":
    return ""
  var index = accountIndex
  if index < 0:
    if getEnv("UNSANDBOX_PUBLIC_KEY", "") != "" and getEnv("UNSANDBOX_SECRET_KEY", "") != "":
      return ""
    index = parseEnvAccount()
  for path in [getHomeDir() / ".unsandbox" / "accounts.csv", "accounts.csv"]:
    if loadCredentialsFromCsv(path, index).pk != "":
      return path
  return ""

proc rewriteAccountsCsv(path, publicKey, newSecret: string): bool =
  ## Replace the secret on the line whose first field is publicKey. Every other
  ## line, field, comment and the order stay as they are. Temp file (0600) + rename.
  var content: string
  try:
    content = readFile(path)
  except IOError:
    return false
  var lines = content.split('\n')
  var changed = false
  for i in 0 ..< lines.len:
    let stripped = lines[i].strip()
    if stripped.len == 0 or stripped.startsWith("#"):
      continue
    var fields = lines[i].split(',')
    if fields.len >= 2 and fields[0].strip() == publicKey:
      fields[1] = newSecret
      lines[i] = fields.join(",")
      changed = true
      break
  if not changed:
    return false
  return writePrivateFile(path, lines.join("\n"))

proc isSafeToken(v: string): bool =
  ## Only [A-Za-z0-9_-] may reach the curl command line (OTP / challenge id).
  if v.len == 0:
    return false
  for c in v:
    if not (c.isAlphaNumeric or c == '-' or c == '_'):
      return false
  return true

proc jsonStringField(json, field: string): string =
  ## String value of "field" in a flat JSON object, tolerating whitespace around ':'.
  var pos = 0
  let key = "\"" & field & "\""
  while true:
    let k = json.find(key, pos)
    if k < 0:
      return ""
    var i = k + key.len
    while i < json.len and json[i] in Whitespace: inc i
    if i < json.len and json[i] == ':':
      inc i
      while i < json.len and json[i] in Whitespace: inc i
      if i >= json.len or json[i] != '"':
        return ""
      inc i
      var value = ""
      while i < json.len and json[i] != '"':
        if json[i] == '\\' and i + 1 < json.len:
          inc i
        value.add(json[i])
        inc i
      return value
    pos = k + 1

proc postRotateSecret(publicKey, secretKey, otp, challenge: string): (int, string, string) =
  ## Returns (status, body, Retry-After); 402 / credit-403 / 429 are reported
  ## by cmdKeyRotate so our OTP challenge file is handled first.
  ## POST /keys/self/rotate-secret, body {}, fresh in-process signature per call.
  let path = "/keys/self/rotate-secret"
  let authHeaders = buildAuthHeaders("POST", path, "{}", publicKey, secretKey)
  var sudoCfg = ""
  if otp != "":
    if not isSafeToken(otp) or not isSafeToken(challenge):
      stderr.writeLine("Error: invalid one-time code or challenge")
      quit(2)
    sudoCfg = "header = " & curlCfgQuote("X-Sudo-OTP: " & otp) & "\n" &
              "header = " & curlCfgQuote("X-Sudo-Challenge: " & challenge) & "\n"
  let cmd = fmt"""curl -s -X POST {apiUrl(path)} -H 'Content-Type: application/json' {authHeaders} -d '{{}}'"""
  let r = curlCapture(cmd, cfg = sudoCfg)
  return (r.status, r.body, r.retryAfter)

proc cmdKeyRotate(otpFlag, publicKey, secretKey, credsCsv: string) =
  ## un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
  let unsandboxDir = getHomeDir() / ".unsandbox"
  let challengeFile = unsandboxDir / ("rotate-" & sha256Hex(publicKey)[0 ..< 16] & ".challenge")
  var status: int
  var body: string
  var retryAfter: string
  if otpFlag != "":
    var challenge: string
    if symlinkExists(challengeFile):
      stderr.writeLine("Error: refusing symlinked " & challengeFile)
      quit(2)
    try:
      challenge = readFile(challengeFile).strip()
    except IOError:
      stderr.writeLine("Error: no rotation in progress; run: un key --rotate")
      quit(2)
    (status, body, retryAfter) = postRotateSecret(publicKey, secretKey, otpFlag.strip(), challenge)
    # Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx so a
    # mistyped code or a rate limit can be retried.
    if (status >= 200 and status < 300) or status == 404 or status == 410:
      discard tryRemoveFile(challengeFile)
  else:
    (status, body, retryAfter) = postRotateSecret(publicKey, secretKey, "", "")
    if status == 428:
      let challenge = jsonStringField(body, "challenge_id")
      if isatty(stdin):
        stderr.writeLine("One-time code emailed to the key owner.")
        stderr.write("Code: ")
        stderr.flushFile()
        var otp = ""
        try:
          otp = stdin.readLine().strip()
        except EOFError:
          otp = ""
        if otp == "":
          stderr.writeLine("Error: cancelled")
          quit(1)
        (status, body, retryAfter) = postRotateSecret(publicKey, secretKey, otp, challenge)
      else:
        if not dirExists(unsandboxDir):
          try:
            createDir(unsandboxDir)
            setFilePermissions(unsandboxDir, {fpUserRead, fpUserWrite, fpUserExec})
          except OSError:
            stderr.writeLine("Error: cannot create " & unsandboxDir)
            quit(1)
        if not writePrivateFile(challengeFile, challenge):
          stderr.writeLine("Error: cannot write " & challengeFile)
          quit(1)
        echo "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
        return

  if status != 200:
    let errField = jsonStringField(body, "error")
    if status == 403 and errField == "email_required":
      stderr.writeLine("Error: this key has no email; add one or use POST /keys/recover")
      quit(3)
    if status == 401:
      stderr.writeLine("Error: authentication failed")
      quit(3)
    if isPaymentRate(status, body):
      printPaymentRateError(status, body, retryAfter)
      quit(4)
    var msg = jsonStringField(body, "message")
    if msg == "": msg = errField
    if msg == "": msg = "HTTP " & $status
    stderr.writeLine("Error: " & msg)
    quit(4)
  let newSecret = jsonStringField(body, "secret")
  if newSecret == "":
    stderr.writeLine("Error: API returned no secret")
    quit(4)

  if credsCsv != "" and rewriteAccountsCsv(credsCsv, publicKey, newSecret):
    echo fmt"Secret rotated. Updated {credsCsv} (public key {publicKey})."
  else:
    echo fmt"New secret (shown once, store it now): {newSecret}"
    echo "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."

proc resolveCredentials(argPk: string, argSk: string, accountIndex: int): tuple[pk: string, sk: string] =
  ## Resolve credentials using 5-tier priority:
  ##   1. Explicit -p/-k flags (argPk/argSk)
  ##   2. --account N -> accounts.csv row N (bypasses env vars)
  ##   3. UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY env vars
  ##   4. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
  ##   5. ./accounts.csv row 0
  # Tier 1: explicit key flags
  if argPk != "" and argSk != "":
    return (argPk, argSk)
  # Tier 2: --account N bypasses env vars
  let homeDir = getHomeDir()
  if accountIndex >= 0:
    let homeCsv2 = homeDir / ".unsandbox" / "accounts.csv"
    var creds2 = loadCredentialsFromCsv(homeCsv2, accountIndex)
    if creds2.pk != "":
      return creds2
    creds2 = loadCredentialsFromCsv("accounts.csv", accountIndex)
    if creds2.pk != "":
      return creds2
    stderr.writeLine(RED & fmt"Error: No credentials found for account index {accountIndex} in accounts.csv" & RESET)
    quit(1)
  # Tier 3: env vars
  let envPk = getEnv("UNSANDBOX_PUBLIC_KEY", "")
  let envSk = getEnv("UNSANDBOX_SECRET_KEY", "")
  if envPk != "" and envSk != "":
    return (envPk, envSk)
  # Tier 4: ~/.unsandbox/accounts.csv (default row or UNSANDBOX_ACCOUNT)
  let defaultIndex = parseEnvAccount()
  let homeCsv = homeDir / ".unsandbox" / "accounts.csv"
  var creds = loadCredentialsFromCsv(homeCsv, defaultIndex)
  if creds.pk != "":
    return creds
  # Tier 5: ./accounts.csv
  creds = loadCredentialsFromCsv("accounts.csv", defaultIndex)
  if creds.pk != "":
    return creds
  # Legacy UNSANDBOX_API_KEY
  let legacyKey = getEnv("UNSANDBOX_API_KEY", "")
  if legacyKey != "":
    return (legacyKey, legacyKey)
  stderr.writeLine(RED & "Error: No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY" & RESET)
  quit(1)

# Remove the global --os OS / --os=OS flag from params (any position) and validate it
# before any request is made. Quits non-zero on a missing or invalid value.
proc extractOsFlag(params: seq[string]): seq[string] =
  result = @[]
  var i = 0
  while i < params.len:
    var val: string
    if params[i] == "--os":
      if i + 1 >= params.len:
        stderr.writeLine("Error: --os requires a value: linux or freebsd")
        quit(1)
      inc i
      val = params[i]
    elif params[i].startsWith("--os="):
      val = params[i][5 .. ^1]
    else:
      result.add(params[i])
      inc i
      continue
    case val.toLowerAscii()
    of "linux", "freebsd": targetOs = val.toLowerAscii()
    else:
      stderr.writeLine("Error: invalid --os '" & val & "' (expected linux or freebsd)")
      quit(1)
    inc i

proc parseVcpuArg(args: seq[string], i: var int): int =
  if i + 1 >= args.len:
    stderr.writeLine(RED & "Error: " & args[i] & " requires an integer between 1 and 8" & RESET)
    quit(1)
  inc i
  let raw = args[i]
  if raw.len == 0:
    stderr.writeLine(RED & "Error: --vcpu must be an integer between 1 and 8" & RESET)
    quit(1)
  for ch in raw:
    if ch < '0' or ch > '9':
      stderr.writeLine(RED & "Error: --vcpu must be an integer between 1 and 8" & RESET)
      quit(1)
  var val = 0
  try:
    val = parseInt(raw)
  except ValueError:
    stderr.writeLine(RED & "Error: --vcpu must be an integer between 1 and 8" & RESET)
    quit(1)
  if val < 1 or val > 8:
    stderr.writeLine(RED & "Error: --vcpu must be between 1 and 8" & RESET)
    quit(1)
  return val

proc parseAccountIndex(raw: string): int =
  if raw.len == 0:
    stderr.writeLine(RED & "Error: --account requires a non-negative integer" & RESET)
    quit(1)
  for ch in raw:
    if ch < '0' or ch > '9':
      stderr.writeLine(RED & "Error: --account requires a non-negative integer, got: " & raw & RESET)
      quit(1)
  var val = 0
  try:
    val = parseInt(raw)
  except ValueError:
    stderr.writeLine(RED & "Error: --account requires a non-negative integer, got: " & raw & RESET)
    quit(1)
  if val < 0:
    stderr.writeLine(RED & "Error: --account requires a non-negative integer, got: " & raw & RESET)
    quit(1)
  return val

proc requireArg(args: seq[string], i: var int, flag: string): string =
  if i + 1 >= args.len:
    stderr.writeLine(RED & "Error: " & flag & " requires a value" & RESET)
    quit(1)
  inc i
  return args[i]

proc main() =
  let cliParams = extractOsFlag(commandLineParams())
  var argPublicKey = ""
  var argSecretKey = ""
  var accountIndex = -1  # -1 means not set

  # Pre-scan for --account (stripped & validated), -p, and -k before subcommand dispatch
  let rawArgs = cliParams
  var filteredArgs: seq[string] = @[]
  var i = 0
  while i < rawArgs.len:
    if rawArgs[i] == "--account":
      if i + 1 >= rawArgs.len:
        stderr.writeLine(RED & "Error: --account requires a non-negative integer" & RESET)
        quit(1)
      accountIndex = parseAccountIndex(rawArgs[i + 1])
      i.inc
    elif rawArgs[i].startsWith("--account="):
      accountIndex = parseAccountIndex(rawArgs[i][10 .. ^1])
    elif rawArgs[i] == "-p" and i + 1 < rawArgs.len:
      argPublicKey = rawArgs[i + 1]
      filteredArgs.add(rawArgs[i])
      filteredArgs.add(rawArgs[i + 1])
      i.inc
    elif rawArgs[i] == "-k" and i + 1 < rawArgs.len:
      argSecretKey = rawArgs[i + 1]
      filteredArgs.add(rawArgs[i])
      filteredArgs.add(rawArgs[i + 1])
      i.inc
    else:
      filteredArgs.add(rawArgs[i])
    i.inc

  let args = filteredArgs

  if args.len < 1:
    stderr.writeLine("Usage: un.nim [options] <source_file>")
    stderr.writeLine("       un.nim session [options]")
    stderr.writeLine("       un.nim service [options]")
    stderr.writeLine("       un.nim image [options]")
    stderr.writeLine("       un.nim service env <action> <service_id> [options]")
    stderr.writeLine("       un.nim languages [--json]")
    stderr.writeLine("       un.nim key [options]")
    stderr.writeLine("       un.nim key --buy-credit        (buy credit)")
    stderr.writeLine("       un.nim key --rotate [--otp CODE]")
    stderr.writeLine("")
    stderr.writeLine("Global options:")
    stderr.writeLine("  --os OS             Target OS: linux (default) or freebsd (execute, session, service)")
    stderr.writeLine("")
    stderr.writeLine("Languages options:")
    stderr.writeLine("  --json              Output as JSON array")
    stderr.writeLine("")
    stderr.writeLine("Image options:")
    stderr.writeLine("  --list, -l          List all images")
    stderr.writeLine("  --owned             List images we own")
    stderr.writeLine("  --shared            List images shared with us")
    stderr.writeLine("  --public            List public images")
    stderr.writeLine("  --info ID           Get image details")
    stderr.writeLine("  --delete ID         Delete an image")
    stderr.writeLine("  --lock ID           Lock image to prevent deletion")
    stderr.writeLine("  --unlock ID         Unlock image")
    stderr.writeLine("  --publish ID        Publish image from service/snapshot")
    stderr.writeLine("  --source-type TYPE  Source type: service or snapshot")
    stderr.writeLine("  --description TEXT  Description for published image (with --publish)")
    stderr.writeLine("  --visibility ID MODE  Set visibility: private, unlisted, or public")
    stderr.writeLine("  --spawn ID          Spawn new service from image")
    stderr.writeLine("  --clone ID          Clone an image")
    stderr.writeLine("  --name NAME         Name for spawned service or cloned image")
    stderr.writeLine("  --ports PORTS       Ports for spawned service")
    stderr.writeLine("")
    stderr.writeLine("Service env commands:")
    stderr.writeLine("  env status <id>     Show vault status")
    stderr.writeLine("  env set <id>        Set vault (-e KEY=VALUE or --env-file FILE)")
    stderr.writeLine("  env export <id>     Export vault contents")
    stderr.writeLine("  env delete <id>     Delete vault")
    stderr.writeLine("")
    stderr.writeLine("Service options:")
    stderr.writeLine("  --domains DOMAINS   Comma-separated custom domains")
    stderr.writeLine("  --add-domain ID     Add custom domains (requires --domains)")
    stderr.writeLine("  --remove-domain ID  Remove custom domains (requires --domains)")
    stderr.writeLine("  --set-domains ID    Replace all custom domains (requires --domains)")
    stderr.writeLine("  --show-freeze-page ID     Show freeze page when service is frozen")
    stderr.writeLine("  --no-show-freeze-page ID  Hide freeze page when service is frozen")
    stderr.writeLine("  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request")
    stderr.writeLine("  --no-auto-unfreeze ID     Disable auto-unfreeze on HTTP request")
    stderr.writeLine("  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service")
    stderr.writeLine("  --fork ID                 Fork a running service into a new service")
    stderr.writeLine("  --no-start                Create the fork without starting it (with --fork)")
    stderr.writeLine("  --cron ID                 Show cron entries and run state for a service")
    stderr.writeLine("  --cron-set ID SCHED CMD   Set a service's cron entry")
    stderr.writeLine("  --cron-sync ID            Sync cron entries from /etc/crontabs/root")
    stderr.writeLine("  --cron-clear ID           Remove all cron entries from a service")
    stderr.writeLine("  --max-unattended N        Max unattended cron runs (1-100, with --cron-set/--cron-sync)")
    stderr.writeLine("  --json                    Output raw JSON (with --fork or --cron*)")
    stderr.writeLine("  -e KEY=VALUE        Set environment variable (for vault)")
    stderr.writeLine("  --env-file FILE     Load env vars from file (for vault)")
    stderr.writeLine("")
    stderr.writeLine("Credential options (global):")
    stderr.writeLine("  -p PUBLIC_KEY       Explicit public key")
    stderr.writeLine("  -k SECRET_KEY       Explicit secret key")
    stderr.writeLine("  --account N         Use row N from accounts.csv (bypasses env vars)")
    quit(1)

  # Pre-validate service --fork / --cron* / --no-start / --max-unattended flags before credential resolution
  if args[0] == "service":
    var preFork = ""
    var preNoStart = false
    var preCron = ""
    var preCronSet = false
    var preCronSetId = ""
    var preCronSched = ""
    var preCronCmd = ""
    var preCronSync = ""
    var preCronClear = ""
    var preMaxU = -1
    var preMaxUSet = false
    var prePorts = ""
    var prePortsSet = false
    var preNet = ""
    var preNetSet = false
    var preVcpu = 0
    var pi = 1
    while pi < args.len:
      let a = args[pi]
      if a == "--fork":
        if pi + 1 >= args.len or args[pi + 1].len == 0 or args[pi + 1][0] == '-':
          stderr.writeLine(RED & "Error: --fork requires a service ID" & RESET)
          quit(1)
        inc pi
        preFork = args[pi]
      elif a.startsWith("--fork="):
        let val = a[7 .. ^1]
        if val.len == 0:
          stderr.writeLine(RED & "Error: --fork requires a service ID" & RESET)
          quit(1)
        preFork = val
      elif a == "--no-start":
        preNoStart = true
      elif a == "--cron":
        if pi + 1 >= args.len or args[pi + 1].len == 0 or args[pi + 1][0] == '-':
          stderr.writeLine(RED & "Error: --cron requires a service ID" & RESET)
          quit(1)
        inc pi
        preCron = args[pi]
      elif a.startsWith("--cron="):
        let val = a[7 .. ^1]
        if val.len == 0:
          stderr.writeLine(RED & "Error: --cron requires a service ID" & RESET)
          quit(1)
        preCron = val
      elif a == "--cron-set":
        if pi + 3 >= args.len:
          stderr.writeLine(RED & "Error: usage: un service --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N]" & RESET)
          quit(1)
        preCronSet = true
        preCronSetId = args[pi + 1]
        preCronSched = args[pi + 2]
        preCronCmd = args[pi + 3]
        pi += 3
      elif a == "--cron-sync":
        if pi + 1 >= args.len or args[pi + 1].len == 0 or args[pi + 1][0] == '-':
          stderr.writeLine(RED & "Error: --cron-sync requires a service ID" & RESET)
          quit(1)
        inc pi
        preCronSync = args[pi]
      elif a.startsWith("--cron-sync="):
        let val = a[12 .. ^1]
        if val.len == 0:
          stderr.writeLine(RED & "Error: --cron-sync requires a service ID" & RESET)
          quit(1)
        preCronSync = val
      elif a == "--cron-clear":
        if pi + 1 >= args.len or args[pi + 1].len == 0 or args[pi + 1][0] == '-':
          stderr.writeLine(RED & "Error: --cron-clear requires a service ID" & RESET)
          quit(1)
        inc pi
        preCronClear = args[pi]
      elif a.startsWith("--cron-clear="):
        let val = a[13 .. ^1]
        if val.len == 0:
          stderr.writeLine(RED & "Error: --cron-clear requires a service ID" & RESET)
          quit(1)
        preCronClear = val
      elif a == "--max-unattended":
        if pi + 1 >= args.len:
          stderr.writeLine(RED & "Error: --max-unattended must be an integer between 1 and 100 (got '')" & RESET)
          quit(1)
        inc pi
        preMaxU = parseMaxUnattendedNim(args[pi])
        preMaxUSet = true
      elif a.startsWith("--max-unattended="):
        preMaxU = parseMaxUnattendedNim(a[17 .. ^1])
        preMaxUSet = true
      elif a == "--ports":
        prePorts = requireArg(args, pi, a)
        prePortsSet = true
      elif a.startsWith("--ports="):
        prePorts = a[8 .. ^1]
        prePortsSet = true
      elif a == "-n" or a == "--network":
        preNet = requireArg(args, pi, a)
        preNetSet = true
      elif a.startsWith("--network="):
        preNet = a[10 .. ^1]
        preNetSet = true
      elif a == "-v" or a == "--vcpu":
        preVcpu = parseVcpuArg(args, pi)
      elif a.startsWith("--vcpu="):
        let rawV = a[7 .. ^1]
        var ok = rawV.len > 0
        for ch in rawV:
          if ch < '0' or ch > '9': ok = false
        if not ok:
          stderr.writeLine(RED & "Error: --vcpu must be an integer between 1 and 8" & RESET)
          quit(1)
        let pv = parseInt(rawV)
        if pv < 1 or pv > 8:
          stderr.writeLine(RED & "Error: --vcpu must be between 1 and 8" & RESET)
          quit(1)
        preVcpu = pv
      inc pi
    var preActions = 0
    if preFork != "": inc preActions
    if preCron != "": inc preActions
    if preCronSet: inc preActions
    if preCronSync != "": inc preActions
    if preCronClear != "": inc preActions
    if preActions > 1:
      stderr.writeLine(RED & "Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear" & RESET)
      quit(1)
    if preMaxUSet and not preCronSet and preCronSync == "":
      stderr.writeLine(RED & "Error: --max-unattended applies to --cron-set or --cron-sync" & RESET)
      quit(1)
    if preNoStart and preFork == "":
      stderr.writeLine(RED & "Error: --no-start applies to --fork" & RESET)
      quit(1)
    if preFork != "":
      discard pathId(preFork)
      discard buildServiceForkBody("", prePorts, preVcpu, preNet, if preNoStart: 0 else: -1, prePortsSet, preNetSet)
    if preCron != "":
      discard pathId(preCron)
    if preCronSet:
      discard pathId(preCronSetId)
      discard buildCronSetBody(preCronSched, preCronCmd, preMaxU)
    if preCronSync != "":
      discard pathId(preCronSync)
      discard buildCronSyncBody(preMaxU)
    if preCronClear != "":
      discard pathId(preCronClear)

  let credsCsv = credentialsCsvPath(argPublicKey, argSecretKey, accountIndex)
  let resolved = resolveCredentials(argPublicKey, argSecretKey, accountIndex)
  var publicKey = resolved.pk
  var secretKey = resolved.sk

  if args[0] == "languages":
    var jsonOutput = false
    var i = 1
    while i < args.len:
      case args[i]
      of "--json": jsonOutput = true
      of "-k":
        let val = requireArg(args, i, args[i])
        if secretKey == "": publicKey = val
      else: discard
      inc i
    cmdLanguages(jsonOutput, publicKey, secretKey)
    return

  if args[0] == "image":
    var list = false
    var listFilter, description = ""
    var infoId, deleteId, lockId, unlockId, publishId, sourceType = ""
    var visibilityId, visibilityMode, spawnId, cloneId, name, ports = ""
    var grantId, revokeId, trustedId, trustedKey, transferId, toKey = ""
    var i = 1
    while i < args.len:
      case args[i]
      of "--list", "-l": list = true
      of "--owned": listFilter = "owned"
      of "--shared": listFilter = "shared"
      of "--public": listFilter = "public"
      of "--description": description = requireArg(args, i, args[i])
      of "--info": infoId = requireArg(args, i, args[i])
      of "--delete": deleteId = requireArg(args, i, args[i])
      of "--lock": lockId = requireArg(args, i, args[i])
      of "--unlock": unlockId = requireArg(args, i, args[i])
      of "--publish": publishId = requireArg(args, i, args[i])
      of "--source-type": sourceType = requireArg(args, i, args[i])
      of "--visibility":
        let flag = args[i]
        if i + 2 >= args.len:
          stderr.writeLine(RED & "Error: " & flag & " requires ID and MODE" & RESET)
          quit(1)
        visibilityId = requireArg(args, i, flag)
        visibilityMode = requireArg(args, i, flag)
      of "--spawn": spawnId = requireArg(args, i, args[i])
      of "--clone": cloneId = requireArg(args, i, args[i])
      of "--name": name = requireArg(args, i, args[i])
      of "--ports": ports = requireArg(args, i, args[i])
      of "--grant": grantId = requireArg(args, i, args[i])
      of "--revoke": revokeId = requireArg(args, i, args[i])
      of "--trusted": trustedId = requireArg(args, i, args[i])
      of "--trusted-key": trustedKey = requireArg(args, i, args[i])
      of "--transfer": transferId = requireArg(args, i, args[i])
      of "--to-key": toKey = requireArg(args, i, args[i])
      of "-k":
        let val = requireArg(args, i, args[i])
        if secretKey == "": publicKey = val
      else: discard
      inc i
    cmdImage(list, listFilter, infoId, deleteId, lockId, unlockId, publishId, sourceType, visibilityId, visibilityMode, spawnId, cloneId, name, ports, grantId, revokeId, trustedId, trustedKey, transferId, toKey, description, publicKey, secretKey)
    return

  if args[0] == "snapshot":
    var list = false
    var infoId, sessionId, serviceId, restoreId, deleteId, lockId, unlockId = ""
    var cloneId, cloneType, name, ports, shell = ""
    var hot = false
    var i = 1
    while i < args.len:
      case args[i]
      of "--list", "-l": list = true
      of "--info": infoId = requireArg(args, i, args[i])
      of "--session": sessionId = requireArg(args, i, args[i])
      of "--service": serviceId = requireArg(args, i, args[i])
      of "--restore": restoreId = requireArg(args, i, args[i])
      of "--delete": deleteId = requireArg(args, i, args[i])
      of "--lock": lockId = requireArg(args, i, args[i])
      of "--unlock": unlockId = requireArg(args, i, args[i])
      of "--clone": cloneId = requireArg(args, i, args[i])
      of "--type", "--clone-type": cloneType = requireArg(args, i, args[i])
      of "--name": name = requireArg(args, i, args[i])
      of "--ports": ports = requireArg(args, i, args[i])
      of "--shell", "-s": shell = requireArg(args, i, args[i])
      of "--hot": hot = true
      of "-k":
        let val = requireArg(args, i, args[i])
        if secretKey == "": publicKey = val
      else: discard
      inc i
    cmdSnapshot(list, infoId, sessionId, serviceId, restoreId, deleteId, lockId, unlockId, cloneId, cloneType, name, ports, shell, hot, publicKey, secretKey)
    return

  if args[0] == "paas":
    if args.len < 2:
      stderr.writeLine("Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\nRun 'un paas <command> -h' for help on a specific command.")
      quit(1)
    if args[1] != "logs":
      stderr.writeLine("Error: Unknown paas command '" & args[1] & "'\nRun 'un paas' for available commands.")
      quit(1)
    quit(cmdPaasLogs(args[2 .. ^1], publicKey, secretKey))

  if args[0] == "logs":
    # Alias for `paas logs`
    quit(cmdPaasLogs(args[1 .. ^1], publicKey, secretKey))

  if args[0] == "health":
    cmdHealth()
    return

  if args[0] == "version":
    cmdVersion()
    return

  if args[0] == "key":
    var buyCredit = false
    var rotate = false
    var otpFlag = ""
    var i = 1
    while i < args.len:
      case args[i]
      of "--buy-credit": buyCredit = true
      of "--rotate": rotate = true
      of "--otp": otpFlag = requireArg(args, i, args[i])
      of "-k":
        let val = requireArg(args, i, args[i])
        if secretKey == "": publicKey = val
      else: discard
      inc i
    if rotate:
      cmdKeyRotate(otpFlag, publicKey, secretKey, credsCsv)
      return
    cmdKey(buyCredit, publicKey, secretKey)
    return

  if args[0] == "session":
    var list = false
    var kill, info, freeze, unfreeze, boost, unboost, execute, command, shell, network = ""
    var snapshotId, snapshotName = ""
    var hot = false
    var vcpu = 0
    var tmux, screen = false
    var inputFiles: seq[string] = @[]
    var inputFilesPath: seq[string] = @[]
    var i = 1
    while i < args.len:
      case args[i]
      of "--list": list = true
      of "--kill": kill = requireArg(args, i, args[i])
      of "--info": info = requireArg(args, i, args[i])
      of "--freeze": freeze = requireArg(args, i, args[i])
      of "--unfreeze": unfreeze = requireArg(args, i, args[i])
      of "--boost": boost = requireArg(args, i, args[i])
      of "--unboost": unboost = requireArg(args, i, args[i])
      of "--execute": execute = requireArg(args, i, args[i])
      of "--command": command = requireArg(args, i, args[i])
      of "--snapshot": snapshotId = requireArg(args, i, args[i])
      of "--snapshot-name": snapshotName = requireArg(args, i, args[i])
      of "--hot": hot = true
      of "--shell": shell = requireArg(args, i, args[i])
      of "-n", "--network": network = requireArg(args, i, args[i])
      of "-v", "--vcpu": vcpu = parseVcpuArg(args, i)
      of "--tmux": tmux = true
      of "--screen": screen = true
      of "-k":
        let val = requireArg(args, i, args[i])
        if secretKey == "": publicKey = val
      of "-f", "--file":
        let file = requireArg(args, i, args[i])
        if fileExists(file):
          inputFiles.add(file)
        else:
          stderr.writeLine("Error: File not found: " & file)
          quit(1)
      of "-F", "--file-path":
        let file = requireArg(args, i, args[i])
        if fileExists(file):
          inputFilesPath.add(file)
        else:
          stderr.writeLine("Error: File not found: " & file)
          quit(1)
      else: discard
      inc i
    if snapshotId != "":
      cmdSnapshot(false, "", snapshotId, "", "", "", "", "", "", "", snapshotName, "", "", hot, publicKey, secretKey)
      return
    cmdSession(list, kill, info, freeze, unfreeze, boost, unboost, execute, command, shell, network, vcpu, tmux, screen, inputFiles, publicKey, secretKey, inputFilesPath)
    return

  if args[0] == "service":
    var name, ports, bootstrap, bootstrapFile, serviceType = ""
    var list = false
    var info, logs, tail, sleep, wake, destroy, resize, execute, command, dumpBootstrap, dumpFile, network = ""
    var lock, unlock, redeploy = ""
    var addDomain, removeDomain, setDomains = ""
    var snapshotId, snapshotName = ""
    var hot = false
    var vcpu = 0
    var resizeVcpu = 0
    var unfreezeOnDemand = false
    var setUnfreezeOnDemand, setUnfreezeOnDemandEnabled = ""
    var setShowFreezePage = ""
    var setShowFreezePageEnabled = false
    var forkId = ""
    var noStart = false
    var cronId = ""
    var doCronSet = false
    var cronSetId = ""
    var cronSchedule = ""
    var cronCommand = ""
    var cronSyncId = ""
    var cronClearId = ""
    var maxUnattended = -1
    var maxUnattendedSet = false
    var serviceJson = false
    var portsSet = false
    var networkSet = false
    var inputFiles: seq[string] = @[]
    var inputFilesPath: seq[string] = @[]
    var svcEnvs: seq[string] = @[]
    var svcEnvFile = ""
    var envAction, envTarget = ""
    var domains = ""
    var domainsSet = false
    var i = 1

    # Check for env subcommand
    if args.len > 1 and args[1] == "env":
      if args.len > 2:
        envAction = args[2]
      if args.len > 3:
        envTarget = args[3]
      i = 4
      while i < args.len:
        case args[i]
        of "-e", "--env": svcEnvs.add(requireArg(args, i, args[i]))
        of "--env-file": svcEnvFile = requireArg(args, i, args[i])
        of "-k":
          let val = requireArg(args, i, args[i])
          if secretKey == "": publicKey = val
        else: discard
        inc i
      cmdService(name, ports, bootstrap, bootstrapFile, serviceType, list, info, logs, tail, sleep, wake, destroy, resize, resizeVcpu, execute, command, dumpBootstrap, dumpFile, network, vcpu, unfreezeOnDemand, setUnfreezeOnDemand, setUnfreezeOnDemandEnabled, lock, unlock, redeploy, inputFiles, svcEnvs, svcEnvFile, envAction, envTarget, publicKey, secretKey)
      return

    while i < args.len:
      case args[i]
      of "--name": name = requireArg(args, i, args[i])
      of "--ports":
        ports = requireArg(args, i, args[i])
        portsSet = true
      of "--fork":
        if i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-':
          stderr.writeLine(RED & "Error: --fork requires a service ID" & RESET)
          quit(1)
        inc i
        forkId = args[i]
      of "--no-start": noStart = true
      of "--cron":
        if i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-':
          stderr.writeLine(RED & "Error: --cron requires a service ID" & RESET)
          quit(1)
        inc i
        cronId = args[i]
      of "--cron-set":
        if i + 3 >= args.len:
          stderr.writeLine(RED & "Error: usage: un service --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N]" & RESET)
          quit(1)
        doCronSet = true
        cronSetId = args[i + 1]
        cronSchedule = args[i + 2]
        cronCommand = args[i + 3]
        i += 3
      of "--cron-sync":
        if i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-':
          stderr.writeLine(RED & "Error: --cron-sync requires a service ID" & RESET)
          quit(1)
        inc i
        cronSyncId = args[i]
      of "--cron-clear":
        if i + 1 >= args.len or args[i + 1].len == 0 or args[i + 1][0] == '-':
          stderr.writeLine(RED & "Error: --cron-clear requires a service ID" & RESET)
          quit(1)
        inc i
        cronClearId = args[i]
      of "--max-unattended":
        if i + 1 >= args.len:
          stderr.writeLine(RED & "Error: --max-unattended must be an integer between 1 and 100 (got '')" & RESET)
          quit(1)
        inc i
        maxUnattended = parseMaxUnattendedNim(args[i])
        maxUnattendedSet = true
      of "--json": serviceJson = true
      of "--domains":
        domains = requireArg(args, i, args[i])
        domainsSet = true
      of "--bootstrap": bootstrap = requireArg(args, i, args[i])
      of "--bootstrap-file": bootstrapFile = requireArg(args, i, args[i])
      of "--type": serviceType = requireArg(args, i, args[i])
      of "--list": list = true
      of "--info": info = requireArg(args, i, args[i])
      of "--logs": logs = requireArg(args, i, args[i])
      of "--tail": tail = requireArg(args, i, args[i])
      of "--freeze": sleep = requireArg(args, i, args[i])
      of "--unfreeze": wake = requireArg(args, i, args[i])
      of "--destroy": destroy = requireArg(args, i, args[i])
      of "--resize": resize = requireArg(args, i, args[i])
      of "--execute": execute = requireArg(args, i, args[i])
      of "--command": command = requireArg(args, i, args[i])
      of "--dump-bootstrap": dumpBootstrap = requireArg(args, i, args[i])
      of "--dump-file": dumpFile = requireArg(args, i, args[i])
      of "--lock": lock = requireArg(args, i, args[i])
      of "--unlock": unlock = requireArg(args, i, args[i])
      of "--add-domain": addDomain = requireArg(args, i, args[i])
      of "--remove-domain": removeDomain = requireArg(args, i, args[i])
      of "--set-domains": setDomains = requireArg(args, i, args[i])
      of "--redeploy": redeploy = requireArg(args, i, args[i])
      of "--snapshot": snapshotId = requireArg(args, i, args[i])
      of "--snapshot-name": snapshotName = requireArg(args, i, args[i])
      of "--hot": hot = true
      of "-n", "--network":
        network = requireArg(args, i, args[i])
        networkSet = true
      of "-v", "--vcpu": vcpu = parseVcpuArg(args, i); resizeVcpu = vcpu
      of "-k":
        let val = requireArg(args, i, args[i])
        if secretKey == "": publicKey = val
      of "-e", "--env": svcEnvs.add(requireArg(args, i, args[i]))
      of "--env-file": svcEnvFile = requireArg(args, i, args[i])
      of "--unfreeze-on-demand": unfreezeOnDemand = true
      of "--set-unfreeze-on-demand":
        let flag = args[i]
        if i + 2 >= args.len:
          stderr.writeLine(RED & "Error: " & flag & " requires <service_id> <true|false>" & RESET)
          quit(1)
        setUnfreezeOnDemand = requireArg(args, i, flag)
        setUnfreezeOnDemandEnabled = requireArg(args, i, flag)
        if setUnfreezeOnDemand.len == 0 or setUnfreezeOnDemand[0] == '-' or setUnfreezeOnDemandEnabled.len == 0:
          stderr.writeLine(RED & "Error: " & flag & " requires <service_id> <true|false>" & RESET)
          quit(1)
      of "--show-freeze-page", "--no-show-freeze-page", "--auto-unfreeze", "--no-auto-unfreeze":
        let flag = args[i]
        if i + 1 >= args.len or args[i + 1].len == 0:
          stderr.writeLine(RED & "Error: " & flag & " requires a service ID" & RESET)
          quit(1)
        inc i
        let svcId = args[i]
        case flag
        of "--show-freeze-page":
          setShowFreezePage = svcId
          setShowFreezePageEnabled = true
        of "--no-show-freeze-page":
          setShowFreezePage = svcId
          setShowFreezePageEnabled = false
        of "--auto-unfreeze":
          setUnfreezeOnDemand = svcId
          setUnfreezeOnDemandEnabled = "true"
        else:
          setUnfreezeOnDemand = svcId
          setUnfreezeOnDemandEnabled = "false"
      of "-f", "--file":
        let file = requireArg(args, i, args[i])
        if fileExists(file):
          inputFiles.add(file)
        else:
          stderr.writeLine("Error: File not found: " & file)
          quit(1)
      of "-F", "--file-path":
        let file = requireArg(args, i, args[i])
        if fileExists(file):
          inputFilesPath.add(file)
        else:
          stderr.writeLine("Error: File not found: " & file)
          quit(1)
      else:
        if args[i].startsWith("--fork="):
          let val = args[i][7 .. ^1]
          if val.len == 0:
            stderr.writeLine(RED & "Error: --fork requires a service ID" & RESET)
            quit(1)
          forkId = val
        elif args[i].startsWith("--cron="):
          let val = args[i][7 .. ^1]
          if val.len == 0:
            stderr.writeLine(RED & "Error: --cron requires a service ID" & RESET)
            quit(1)
          cronId = val
        elif args[i].startsWith("--cron-sync="):
          let val = args[i][12 .. ^1]
          if val.len == 0:
            stderr.writeLine(RED & "Error: --cron-sync requires a service ID" & RESET)
            quit(1)
          cronSyncId = val
        elif args[i].startsWith("--cron-clear="):
          let val = args[i][13 .. ^1]
          if val.len == 0:
            stderr.writeLine(RED & "Error: --cron-clear requires a service ID" & RESET)
            quit(1)
          cronClearId = val
        elif args[i].startsWith("--max-unattended="):
          maxUnattended = parseMaxUnattendedNim(args[i][17 .. ^1])
          maxUnattendedSet = true
        elif args[i].startsWith("--ports="):
          ports = args[i][8 .. ^1]
          portsSet = true
        elif args[i].startsWith("--network="):
          network = args[i][10 .. ^1]
          networkSet = true
        elif args[i].startsWith("--vcpu="):
          let rawV = args[i][7 .. ^1]
          var ok = rawV.len > 0
          for ch in rawV:
            if ch < '0' or ch > '9': ok = false
          if not ok:
            stderr.writeLine(RED & "Error: --vcpu must be an integer between 1 and 8" & RESET)
            quit(1)
          let pv = parseInt(rawV)
          if pv < 1 or pv > 8:
            stderr.writeLine(RED & "Error: --vcpu must be between 1 and 8" & RESET)
            quit(1)
          vcpu = pv
          resizeVcpu = pv
      inc i
    var forkCronActions = 0
    if forkId != "": inc forkCronActions
    if cronId != "": inc forkCronActions
    if doCronSet: inc forkCronActions
    if cronSyncId != "": inc forkCronActions
    if cronClearId != "": inc forkCronActions
    if forkCronActions > 1:
      stderr.writeLine(RED & "Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear" & RESET)
      quit(1)
    if maxUnattendedSet and not doCronSet and cronSyncId == "":
      stderr.writeLine(RED & "Error: --max-unattended applies to --cron-set or --cron-sync" & RESET)
      quit(1)
    if noStart and forkId == "":
      stderr.writeLine(RED & "Error: --no-start applies to --fork" & RESET)
      quit(1)
    if forkId != "":
      cmdServiceFork(forkId, name, ports, portsSet, vcpu, network, networkSet,
                     if noStart: 0 else: -1, serviceJson, publicKey, secretKey)
      return
    if cronId != "":
      cmdServiceCronGet(cronId, serviceJson, publicKey, secretKey)
      return
    if doCronSet:
      cmdServiceCronSet(cronSetId, cronSchedule, cronCommand, maxUnattended, serviceJson, publicKey, secretKey)
      return
    if cronSyncId != "":
      cmdServiceCronSync(cronSyncId, maxUnattended, serviceJson, publicKey, secretKey)
      return
    if cronClearId != "":
      cmdServiceCronClear(cronClearId, serviceJson, publicKey, secretKey)
      return
    if snapshotId != "":
      cmdSnapshot(false, "", "", snapshotId, "", "", "", "", "", "", snapshotName, "", "", hot, publicKey, secretKey)
      return
    cmdService(name, ports, bootstrap, bootstrapFile, serviceType, list, info, logs, tail, sleep, wake, destroy, resize, resizeVcpu, execute, command, dumpBootstrap, dumpFile, network, vcpu, unfreezeOnDemand, setUnfreezeOnDemand, setUnfreezeOnDemandEnabled, lock, unlock, redeploy, inputFiles, svcEnvs, svcEnvFile, envAction, envTarget, publicKey, secretKey, domains = domains, inputFilesPath = inputFilesPath, addDomain = addDomain, removeDomain = removeDomain, setDomains = setDomains, domainsSet = domainsSet, setShowFreezePage = setShowFreezePage, setShowFreezePageEnabled = setShowFreezePageEnabled)
    return

  # Execute mode
  var envs: seq[string] = @[]
  var inputFiles: seq[string] = @[]
  var inputFilesPath: seq[string] = @[]
  var artifacts = false
  var outDir = ""
  var network, sourceFile = ""
  var vcpu = 0
  i = 0
  while i < args.len:
    case args[i]
    of "-e", "--env": envs.add(requireArg(args, i, args[i]))
    of "-f", "--file":
      let file = requireArg(args, i, args[i])
      if fileExists(file):
        inputFiles.add(file)
      else:
        stderr.writeLine("Error: File not found: " & file)
        quit(1)
    of "-F", "--file-path":
      let file = requireArg(args, i, args[i])
      if fileExists(file):
        inputFilesPath.add(file)
      else:
        stderr.writeLine("Error: File not found: " & file)
        quit(1)
    of "-a", "--artifacts": artifacts = true
    of "-o", "--output":
      if i + 1 >= args.len:
        stderr.writeLine(RED & "Error: " & args[i] & " requires a directory" & RESET)
        quit(1)
      inc i
      outDir = args[i]
      artifacts = true
    of "-n", "--network": network = requireArg(args, i, args[i])
    of "-v", "--vcpu": vcpu = parseVcpuArg(args, i)
    of "-k":
      let val = requireArg(args, i, args[i])
      if secretKey == "": publicKey = val
    of "-p": inc i  # already handled in pre-scan
    of "--account": inc i  # already handled in pre-scan
    else:
      if args[i].startsWith("-"):
        stderr.writeLine(RED & "Unknown option: " & args[i] & RESET)
        quit(1)
      else:
        sourceFile = args[i]
    inc i

  if sourceFile == "":
    stderr.writeLine(RED & "Error: No source file specified" & RESET)
    quit(1)

  cmdExecute(sourceFile, envs, artifacts, outDir, network, vcpu, publicKey, secretKey, inputFiles, inputFilesPath)

when isMainModule:
  main()
