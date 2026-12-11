#!/usr/bin/env lua
-- PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
--
-- unsandbox.com Lua SDK (Synchronous)
-- Full API with execution, sessions, services, snapshots, and images.
--
-- Library Usage:
--     local Un = require("un")
--     local result = Un.execute("python", "print(42)")
--     print(result.stdout)
--
-- CLI Usage:
--     lua un.lua script.py
--     lua un.lua -s python 'print(42)'
--     lua un.lua session --list
--     lua un.lua service --list
--
-- Copyright 2025 TimeHexOn & foxhop & russell@unturf

-- ============================================================================
-- Dependency loading
-- ============================================================================
-- JSON: prefer an installed library (json -> cjson -> dkjson), otherwise fall
-- back to our minimal embedded pure-Lua codec so un.lua runs in bare sandboxes.
-- Network modules (socket.http, ssl.https, ltn12, mime) load lazily on first
-- use, raising a clear error only when network transport is actually invoked.

local function embedded_json()
    local J = {}

    local escapes = {
        ['"'] = '\\"', ["\\"] = "\\\\", ["\b"] = "\\b", ["\f"] = "\\f",
        ["\n"] = "\\n", ["\r"] = "\\r", ["\t"] = "\\t",
    }

    local function encode_string(s)
        return '"' .. s:gsub('[%c"\\]', function(c)
            return escapes[c] or string.format("\\u%04x", c:byte())
        end) .. '"'
    end

    local function is_array(t)
        local n = 0
        for k in pairs(t) do
            if type(k) ~= "number" or k <= 0 or k % 1 ~= 0 then return false end
            n = n + 1
        end
        for i = 1, n do
            if t[i] == nil then return false end
        end
        return n > 0, n
    end

    local function encode(v, seen)
        local tv = type(v)
        if v == nil then
            return "null"
        elseif tv == "boolean" then
            return tostring(v)
        elseif tv == "number" then
            if v ~= v or v == math.huge or v == -math.huge then
                error("json: cannot encode non-finite number")
            end
            if math.type and math.type(v) == "integer" then return tostring(v) end
            if v % 1 == 0 and math.abs(v) < 1e15 then return string.format("%d", v) end
            return string.format("%.14g", v)
        elseif tv == "string" then
            return encode_string(v)
        elseif tv == "table" then
            seen = seen or {}
            if seen[v] then error("json: circular reference") end
            seen[v] = true
            local out = {}
            local arr, n = is_array(v)
            if arr then
                for i = 1, n do out[i] = encode(v[i], seen) end
                seen[v] = nil
                return "[" .. table.concat(out, ",") .. "]"
            end
            for k, val in pairs(v) do
                if type(k) ~= "string" and type(k) ~= "number" then
                    error("json: invalid key type " .. type(k))
                end
                out[#out + 1] = encode_string(tostring(k)) .. ":" .. encode(val, seen)
            end
            seen[v] = nil
            return "{" .. table.concat(out, ",") .. "}"
        end
        error("json: cannot encode type " .. tv)
    end

    function J.encode(v) return encode(v) end

    local function utf8_char(cp)
        if cp < 0x80 then return string.char(cp) end
        if cp < 0x800 then
            return string.char(0xC0 + math.floor(cp / 0x40), 0x80 + cp % 0x40)
        end
        if cp < 0x10000 then
            return string.char(0xE0 + math.floor(cp / 0x1000),
                0x80 + math.floor(cp / 0x40) % 0x40, 0x80 + cp % 0x40)
        end
        return string.char(0xF0 + math.floor(cp / 0x40000),
            0x80 + math.floor(cp / 0x1000) % 0x40,
            0x80 + math.floor(cp / 0x40) % 0x40, 0x80 + cp % 0x40)
    end

    function J.decode(str)
        if type(str) ~= "string" then error("json: expected string") end
        local pos = 1
        local parse_value

        local function fail(msg) error("json: " .. msg .. " at position " .. pos) end
        local function skip()
            pos = str:find("[^ \t\r\n]", pos) or (#str + 1)
        end

        local function parse_string()
            pos = pos + 1
            local buf = {}
            while true do
                local c = str:sub(pos, pos)
                if c == "" then fail("unterminated string") end
                if c == '"' then pos = pos + 1; break end
                if c == "\\" then
                    local e = str:sub(pos + 1, pos + 1)
                    local map = { b = "\b", f = "\f", n = "\n", r = "\r", t = "\t",
                                  ['"'] = '"', ["\\"] = "\\", ["/"] = "/" }
                    if map[e] then
                        buf[#buf + 1] = map[e]; pos = pos + 2
                    elseif e == "u" then
                        local hex = str:sub(pos + 2, pos + 5)
                        local cp = tonumber(hex, 16)
                        if not cp or #hex ~= 4 then fail("invalid unicode escape") end
                        pos = pos + 6
                        if cp >= 0xD800 and cp <= 0xDBFF and str:sub(pos, pos + 1) == "\\u" then
                            local lo = tonumber(str:sub(pos + 2, pos + 5), 16)
                            if lo and lo >= 0xDC00 and lo <= 0xDFFF then
                                cp = 0x10000 + (cp - 0xD800) * 0x400 + (lo - 0xDC00)
                                pos = pos + 6
                            end
                        end
                        buf[#buf + 1] = utf8_char(cp)
                    else
                        fail("invalid escape")
                    end
                else
                    local s, e2 = str:find('^[^"\\]+', pos)
                    buf[#buf + 1] = str:sub(s, e2)
                    pos = e2 + 1
                end
            end
            return table.concat(buf)
        end

        local function parse_array()
            pos = pos + 1
            local res, n = {}, 0
            skip()
            if str:sub(pos, pos) == "]" then pos = pos + 1; return res end
            while true do
                n = n + 1
                res[n] = parse_value()
                skip()
                local c = str:sub(pos, pos)
                pos = pos + 1
                if c == "]" then return res end
                if c ~= "," then fail("expected ',' or ']'") end
            end
        end

        local function parse_object()
            pos = pos + 1
            local res = {}
            skip()
            if str:sub(pos, pos) == "}" then pos = pos + 1; return res end
            while true do
                skip()
                if str:sub(pos, pos) ~= '"' then fail("expected string key") end
                local k = parse_string()
                skip()
                if str:sub(pos, pos) ~= ":" then fail("expected ':'") end
                pos = pos + 1
                res[k] = parse_value()
                skip()
                local c = str:sub(pos, pos)
                pos = pos + 1
                if c == "}" then return res end
                if c ~= "," then fail("expected ',' or '}'") end
            end
        end

        parse_value = function()
            skip()
            local c = str:sub(pos, pos)
            if c == "{" then return parse_object() end
            if c == "[" then return parse_array() end
            if c == '"' then return parse_string() end
            if str:sub(pos, pos + 3) == "true" then pos = pos + 4; return true end
            if str:sub(pos, pos + 4) == "false" then pos = pos + 5; return false end
            if str:sub(pos, pos + 3) == "null" then pos = pos + 4; return nil end
            local num = str:match("^-?%d+%.?%d*[eE]?[-+]?%d*", pos)
            if num and num ~= "" and num ~= "-" then
                local v = tonumber(num)
                if v == nil then fail("invalid number") end
                pos = pos + #num
                return v
            end
            fail("unexpected character '" .. c .. "'")
        end

        local result = parse_value()
        skip()
        if pos <= #str then fail("trailing garbage") end
        return result
    end

    return J
end

local function load_json()
    local ok, lib = pcall(require, "json")
    if ok and type(lib) == "table" and lib.encode and lib.decode then return lib end

    ok, lib = pcall(require, "cjson")
    if ok and type(lib) == "table" and lib.encode and lib.decode then
        local null = lib.null
        local function strip(v)
            if v == null then return nil end
            if type(v) == "table" then
                for k, val in pairs(v) do v[k] = strip(val) end
            end
            return v
        end
        return {
            encode = lib.encode,
            decode = function(s) return strip(lib.decode(s)) end,
        }
    end

    ok, lib = pcall(require, "dkjson")
    if ok and type(lib) == "table" and lib.encode and lib.decode then
        return {
            encode = function(v) return lib.encode(v) end,
            decode = function(s)
                local obj, _, err = lib.decode(s, 1, nil)
                if err then error("json: " .. tostring(err)) end
                return obj
            end,
        }
    end

    return embedded_json()
end

local json = load_json()

-- Lazy module proxy: requires our real module on first field access.
local function lazy_module(name, hint)
    local mod
    return setmetatable({}, {
        __index = function(_, key)
            if not mod then
                local ok, m = pcall(require, name)
                if not ok then
                    error("un.lua: network transport requires Lua module '" .. name ..
                        "' (" .. hint .. "): " .. tostring(m), 2)
                end
                mod = m
            end
            return mod[key]
        end,
    })
end

local http = lazy_module("socket.http", "luarocks install luasocket")
local https = lazy_module("ssl.https", "luarocks install luasec")
local ltn12 = lazy_module("ltn12", "luarocks install luasocket")
local mime = lazy_module("mime", "luarocks install luasocket")

local Un = {}
local _api_url = os.getenv("UNSANDBOX_API_URL")
if not _api_url or _api_url == "" then _api_url = "https://api.unsandbox.com" end
Un.API_BASE = (_api_url:gsub("/+$", ""))
local _portal_url = os.getenv("UNSANDBOX_PORTAL_URL")
if not _portal_url or _portal_url == "" then _portal_url = "https://unsandbox.com" end
Un.PORTAL_BASE = (_portal_url:gsub("/+$", ""))
Un.VERSION = "4.4.0"
Un.LAST_ERROR = ""
Un.ACCOUNT_INDEX = -1  -- -1 means not set; set to N to use accounts.csv row N
Un.CLI_MODE = false  -- set by the CLI: 402 / 403 / 429 print details and exit 1
Un.LAST_RETRY_AFTER = ""  -- seconds to wait from the last 429 (header first, then body)

-- Colors
local BLUE = "\027[34m"
local RED = "\027[31m"
local GREEN = "\027[32m"
local YELLOW = "\027[33m"
local RESET = "\027[0m"

-- Extension to language mapping, kept in sync with
-- detect_language_from_extension() in clients/c/src/un.c
local EXT_MAP = {
    py = "python", js = "javascript", mjs = "javascript", cjs = "javascript",
    ts = "typescript", rb = "ruby", php = "php",
    pl = "perl", pm = "perl",
    raku = "raku", rakumod = "raku", p6 = "raku", pl6 = "raku",
    sh = "bash", bash = "bash", r = "r", lua = "lua",
    go = "go", rs = "rust", c = "c",
    cpp = "cpp", cc = "cpp", cxx = "cpp", java = "java",
    kt = "kotlin", kts = "kotlin", m = "objc", cs = "csharp",
    fs = "fsharp", fsx = "fsharp", hs = "haskell", ml = "ocaml",
    clj = "clojure", scm = "scheme", ss = "scheme",
    erl = "erlang", ex = "elixir", exs = "elixir", jl = "julia",
    d = "d", nim = "nim", zig = "zig", v = "v", cr = "crystal",
    dart = "dart", groovy = "groovy",
    f = "fortran", f90 = "fortran", f95 = "fortran", f03 = "fortran", f08 = "fortran",
    lisp = "commonlisp", cl = "commonlisp", lsp = "lumbda",
    cob = "cobol", cbl = "cobol", tcl = "tcl", awk = "awk",
    pro = "prolog", p = "prolog",
    ["4th"] = "forth", forth = "forth", fth = "forth",
    ps1 = "powershell"
}

-- ============================================================================
-- Utility Functions
-- ============================================================================

function Un.version()
    return Un.VERSION
end

function Un.last_error()
    return Un.LAST_ERROR
end

function Un.set_error(msg)
    Un.LAST_ERROR = msg or ""
end

function Un.detect_language(filename)
    if not filename then return nil end
    -- Compound suffixes are checked before the single extension, and need
    -- a stem before them ("x.deno.ts", not ".deno.ts" alone).
    local base = (filename:match("([^/]*)$") or filename):lower()
    for _, c in ipairs({ { ".deno.ts", "deno" }, { ".dotnet.cs", "dotnet" } }) do
        local suffix = c[1]
        if #base > #suffix and base:sub(-#suffix) == suffix then
            return c[2]
        end
    end
    local ext = filename:match("%.([^%.]+)$")
    return ext and EXT_MAP[ext:lower()] or nil
end

-- ============================================================================
-- SHA-256 / HMAC-SHA256, computed in-process (Lua 5.1 - 5.4)
-- ============================================================================

local MOD32 = 4294967296
local band, bxor, rshift
do
    -- Lua 5.3+: native integer bit operators (compiled at runtime so 5.1 still parses this file)
    local native = (loadstring or load)([[
        return function(a, b) return a & b end,
               function(a, b) return a ~ b end,
               function(a, n) return (a & 0xFFFFFFFF) >> n end
    ]])
    if native then
        band, bxor, rshift = native()
    else
        -- Lua 5.1 / 5.2 / LuaJIT: plain arithmetic, bit by bit
        band = function(a, b)
            local r, p = 0, 1
            for _ = 1, 32 do
                local x, y = a % 2, b % 2
                if x == 1 and y == 1 then r = r + p end
                a, b, p = (a - x) / 2, (b - y) / 2, p * 2
            end
            return r
        end
        bxor = function(a, b)
            local r, p = 0, 1
            for _ = 1, 32 do
                local x, y = a % 2, b % 2
                if x ~= y then r = r + p end
                a, b, p = (a - x) / 2, (b - y) / 2, p * 2
            end
            return r
        end
        rshift = function(a, n)
            return math.floor((a % MOD32) / 2 ^ n)
        end
    end
end

local function rrot(x, n)
    -- the two halves share no bits, so + acts as |
    return rshift(x, n) + (x * 2 ^ (32 - n)) % MOD32
end

local SHA256_K = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
}

-- Raw 32-byte SHA-256 digest of msg
local function sha256(msg)
    local H = { 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19 }
    local len = #msg
    local bits, tail = len * 8, {}
    for i = 8, 1, -1 do
        tail[i] = string.char(bits % 256)
        bits = math.floor(bits / 256)
    end
    msg = msg .. "\128" .. string.rep("\0", (55 - len) % 64) .. table.concat(tail)

    for chunk = 1, #msg, 64 do
        local w = {}
        for i = 0, 15 do
            local b1, b2, b3, b4 = msg:byte(chunk + i * 4, chunk + i * 4 + 3)
            w[i] = ((b1 * 256 + b2) * 256 + b3) * 256 + b4
        end
        for i = 16, 63 do
            local x, y = w[i - 15], w[i - 2]
            local s0 = bxor(bxor(rrot(x, 7), rrot(x, 18)), rshift(x, 3))
            local s1 = bxor(bxor(rrot(y, 17), rrot(y, 19)), rshift(y, 10))
            w[i] = (w[i - 16] + s0 + w[i - 7] + s1) % MOD32
        end
        local a, b, c, d, e, f, g, h = H[1], H[2], H[3], H[4], H[5], H[6], H[7], H[8]
        for i = 0, 63 do
            local S1 = bxor(bxor(rrot(e, 6), rrot(e, 11)), rrot(e, 25))
            local ch = bxor(band(e, f), band(MOD32 - 1 - e, g))
            local t1 = (h + S1 + ch + SHA256_K[i + 1] + w[i]) % MOD32
            local S0 = bxor(bxor(rrot(a, 2), rrot(a, 13)), rrot(a, 22))
            local maj = bxor(bxor(band(a, b), band(a, c)), band(b, c))
            local t2 = (S0 + maj) % MOD32
            h, g, f, e, d, c, b, a = g, f, e, (d + t1) % MOD32, c, b, a, (t1 + t2) % MOD32
        end
        H[1], H[2], H[3], H[4] = (H[1] + a) % MOD32, (H[2] + b) % MOD32, (H[3] + c) % MOD32, (H[4] + d) % MOD32
        H[5], H[6], H[7], H[8] = (H[5] + e) % MOD32, (H[6] + f) % MOD32, (H[7] + g) % MOD32, (H[8] + h) % MOD32
    end

    local out = {}
    for i = 1, 8 do
        local v = H[i]
        out[i] = string.char(math.floor(v / 16777216) % 256, math.floor(v / 65536) % 256,
                             math.floor(v / 256) % 256, v % 256)
    end
    return table.concat(out)
end

local function to_hex(raw)
    return (raw:gsub(".", function(c) return string.format("%02x", c:byte()) end))
end

function Un.sha256_hex(message)
    return to_hex(sha256(message))
end

function Un.hmac_sign(secret, message)
    if not secret or not message then return nil end
    local key = secret
    if #key > 64 then key = sha256(key) end
    key = key .. string.rep("\0", 64 - #key)
    local ipad, opad = {}, {}
    for i = 1, 64 do
        local k = key:byte(i)
        ipad[i] = string.char(bxor(k, 0x36))
        opad[i] = string.char(bxor(k, 0x5c))
    end
    return to_hex(sha256(table.concat(opad) .. sha256(table.concat(ipad) .. message)))
end

-- Drop every control char (NUL..0x1f, 0x7f) from a header value so a key,
-- OTP or challenge id can never inject CR/LF into extra HTTP headers.
local function strip_header_ctl(s)
    return (tostring(s or ""):gsub("[%z\1-\31\127]", ""))
end
Un.strip_header_ctl = strip_header_ctl

-- Plain http:// for a local / staging UNSANDBOX_API_URL, https otherwise.
-- Redirects are never followed, so signed auth headers cannot leak cross-origin.
-- Every outgoing header value is stripped of control chars before LuaSocket
-- writes it to our wire.
local function transport_request(req)
    req.redirect = false
    if req.headers then
        local clean = {}
        for k, v in pairs(req.headers) do
            clean[strip_header_ctl(k)] = strip_header_ctl(v)
        end
        req.headers = clean
    end
    if req.url:match("^http://") then
        return http.request(req)
    end
    return https.request(req)
end

-- ============================================================================
-- Credential Management
-- ============================================================================

-- $HOME, or nil when unset or empty (never resolve to "/.unsandbox/...")
local function home_dir()
    local home = os.getenv("HOME")
    if home == nil or home == "" then return nil end
    return home
end

-- Quote s as one /bin/sh word (defined before every os.execute caller).
local function shell_quote(s)
    return "'" .. s:gsub("'", "'\\''") .. "'"
end

-- True when path is a symlink (dangling included). Stock Lua has no lstat, so
-- ask /bin/sh; only the path (never a secret) goes on argv.
local function is_symlink(path)
    local r = os.execute("test -L " .. shell_quote(path))
    return r == true or r == 0
end

function Un.load_accounts_csv(path)
    if not path then
        local home = home_dir()
        if not home then return {} end
        path = home .. "/.unsandbox/accounts.csv"
    end
    -- Refuse symlinked credential files
    if is_symlink(path) then return {} end
    local file = io.open(path, "r")
    if not file then return {} end

    local accounts = {}
    for line in file:lines() do
        line = line:match("^%s*(.-)%s*$")
        if line ~= "" and not line:match("^#") then
            -- public_key,secret_key[,label...]
            local pk, sk = line:match("^([^,]+),([^,]+)")
            if pk and sk then
                table.insert(accounts, {pk:match("^%s*(.-)%s*$"), sk:match("^%s*(.-)%s*$")})
            end
        end
    end
    file:close()
    return accounts
end

function Un.parse_env_account_index()
    local raw = os.getenv("UNSANDBOX_ACCOUNT")
    if type(raw) == "string" and string.match(raw, "^%d+$") then
        local n = tonumber(raw)
        if n and n >= 0 and n < math.huge and n == math.floor(n) then
            return n
        end
    end
    return 0
end

function Un.get_credentials(opts)
    opts = opts or {}

    -- Tier 1: Arguments
    if opts.public_key and opts.secret_key then
        return opts.public_key, opts.secret_key
    end

    -- Tier 2: --account N flag → bypass env vars, load CSV row N directly
    local ai = opts.account_index
    if (ai == nil) and Un.ACCOUNT_INDEX >= 0 then ai = Un.ACCOUNT_INDEX end
    if ai and ai >= 0 and ai == math.floor(ai) then
        local row = ai + 1  -- Lua tables are 1-indexed
        local accounts = Un.load_accounts_csv()
        if row >= 1 and #accounts >= row then return accounts[row][1], accounts[row][2] end
        accounts = Un.load_accounts_csv("./accounts.csv")
        if row >= 1 and #accounts >= row then return accounts[row][1], accounts[row][2] end
        Un.set_error("Account index " .. ai .. " not found in accounts.csv")
        return nil, nil
    end

    -- Tier 3: Environment
    local pk = os.getenv("UNSANDBOX_PUBLIC_KEY")
    local sk = os.getenv("UNSANDBOX_SECRET_KEY")
    if pk and sk then return pk, sk end

    -- Legacy fallback
    if os.getenv("UNSANDBOX_API_KEY") then
        return os.getenv("UNSANDBOX_API_KEY"), ""
    end

    -- Tier 4: Home directory (row UNSANDBOX_ACCOUNT, default 0)
    local row = Un.parse_env_account_index() + 1
    local accounts = Un.load_accounts_csv()
    if row >= 1 and #accounts >= row then return accounts[row][1], accounts[row][2] end

    -- Tier 5: Local directory
    accounts = Un.load_accounts_csv("./accounts.csv")
    if row >= 1 and #accounts >= row then return accounts[row][1], accounts[row][2] end

    Un.set_error("No credentials found")
    return nil, nil
end

-- ============================================================================
-- API Communication
-- ============================================================================

-- Seconds to wait from a 429: a numeric Retry-After header wins, then the
-- body's retry_after_s / retry_after (matching clients/c/src/un.c). "" if none.
local function retry_after_of(data, resp_headers)
    local function num(v)
        if v == nil or type(v) == "table" then return "" end
        local t = tostring(v):match("^%s*(.-)%s*$")
        if t:match("^%d+$") or t:match("^%d+%.%d+$") then return t end
        return ""
    end
    if type(resp_headers) == "table" then
        local h = num(resp_headers["retry-after"] or resp_headers["Retry-After"])
        if h ~= "" then return h end
    end
    if type(data) == "table" then
        local b = num(data.retry_after_s)
        if b == "" then b = num(data.retry_after) end
        return b
    end
    return ""
end
Un.retry_after_of = retry_after_of

-- Describe an HTTP error. For 402 / 403 / 429 this surfaces the API message,
-- the buy-credit URL (buy_credit_url, fund.card_url, topup_url) and
-- Retry-After / retry_after(_s), matching print_http_error() in clients/c/src/un.c.
function Un.describe_http_error(status, response_text, resp_headers)
    local data = {}
    if response_text and response_text ~= "" then
        local ok, decoded = pcall(json.decode, response_text)
        if ok and type(decoded) == "table" then data = decoded end
    end
    local function str(v)
        if v == nil or type(v) == "table" then return "" end
        return tostring(v)
    end
    local err, msg = str(data.error), str(data.message)
    local lines = {}
    if status == 402 then
        if err == "deep_freeze" then lines[#lines + 1] = "Account in deep freeze (HTTP 402)"
        elseif err == "out_of_credit" then lines[#lines + 1] = "Out of credit (HTTP 402)"
        else lines[#lines + 1] = "Payment required (HTTP 402)" end
        if msg ~= "" then lines[#lines + 1] = "  " .. msg
        elseif err ~= "" then lines[#lines + 1] = "  " .. err end
        local bal = str(data.credit_balance_usd)
        if bal == "" then bal = str(data.balance) end
        if bal ~= "" then
            lines[#lines + 1] = "  Balance: " .. (bal:sub(1, 1) == "$" and "" or "$") .. bal
        end
    elseif status == 429 then
        if msg ~= "" then lines[#lines + 1] = "Rate limit exceeded (HTTP 429): " .. msg
        elseif err ~= "" then lines[#lines + 1] = "Rate limit exceeded (HTTP 429): " .. err
        else lines[#lines + 1] = "Too many requests (HTTP 429). Please wait and try again." end
        local ra = retry_after_of(data, resp_headers)
        if ra ~= "" and ra ~= "0" then lines[#lines + 1] = "  Retry after " .. ra .. " seconds." end
    elseif status == 403 then
        lines[#lines + 1] = "HTTP 403: " .. (msg ~= "" and msg or (err ~= "" and err or "Forbidden"))
    else
        if msg ~= "" then return "API error (" .. tostring(status) .. "): " .. msg end
        if err ~= "" then return "API error (" .. tostring(status) .. "): " .. err end
        return "API error (" .. tostring(status) .. ")"
    end
    local url = str(data.buy_credit_url)
    if url == "" and type(data.fund) == "table" then url = str(data.fund.card_url) end
    if url == "" then url = str(data.topup_url) end
    if url ~= "" then
        lines[#lines + 1] = "  Buy credit: " .. url
        lines[#lines + 1] = "Hint: add credit with 'un key --buy-credit' or open " .. url
    end
    return table.concat(lines, "\n")
end

-- Record an HTTP error; in CLI mode a 402 / 403 / 429 is final: print and exit.
local function fail_http(status, resp_body, resp_headers)
    local text = table.concat(resp_body)
    Un.LAST_RETRY_AFTER = ""
    if status == 429 then
        local ok, decoded = pcall(json.decode, text)
        Un.LAST_RETRY_AFTER = retry_after_of(ok and decoded or nil, resp_headers)
    end
    Un.set_error(Un.describe_http_error(status, text, resp_headers))
    if Un.CLI_MODE and (status == 402 or status == 403 or status == 429) then
        io.stderr:write(RED .. "Error: " .. Un.LAST_ERROR .. RESET .. "\n")
        os.exit(1)
    end
end

function Un.api_request(method, endpoint, body, opts, extra_headers)
    opts = opts or {}
    extra_headers = extra_headers or {}
    local pk, sk = Un.get_credentials(opts)

    if not pk then
        Un.set_error("No credentials available")
        return nil
    end

    local timestamp = tostring(os.time())
    local url = Un.API_BASE .. endpoint
    local body_str = ""
    if body then
        if type(body) == "table" then
            body_str = json.encode(body)
        else
            body_str = body
        end
    end

    local content_type = opts.content_type or "application/json"
    local signature = nil
    if sk and sk ~= "" then
        -- The server verifies against the request path without the query string
        -- (conn.request_path), so sign only the part before '?'.
        signature = Un.hmac_sign(sk, timestamp .. ":" .. method .. ":" .. endpoint:match("^[^?]*") .. ":" .. body_str)
    end

    local headers = {
        ["Authorization"] = "Bearer " .. strip_header_ctl(pk),
        ["Content-Type"] = content_type
    }
    -- Explicit length: without it LuaSocket sends a chunked body
    if body_str ~= "" then
        headers["Content-Length"] = tostring(#body_str)
    end

    if signature and signature ~= "" then
        headers["X-Timestamp"] = timestamp
        headers["X-Signature"] = signature
    end

    -- Add extra headers
    for k, v in pairs(extra_headers) do
        headers[k] = strip_header_ctl(v)
    end

    local resp_body = {}
    local resp, status, resp_headers = transport_request({
        url = url,
        method = method,
        headers = headers,
        source = body_str ~= "" and ltn12.source.string(body_str) or nil,
        sink = ltn12.sink.table(resp_body)
    })

    if type(status) ~= "number" or status < 200 or status >= 300 then
        if type(status) == "number" then
            fail_http(status, resp_body, resp_headers)
        else
            Un.set_error("API error (" .. tostring(status) .. ")")
        end
        return nil, status
    end

    local response_text = table.concat(resp_body)
    if response_text and response_text ~= "" then
        local ok, result = pcall(json.decode, response_text)
        if ok then return result, status end
    end
    return { success = true }, status
end

function Un.api_request_with_sudo(method, endpoint, body, opts)
    opts = opts or {}
    local pk, sk = Un.get_credentials(opts)

    local timestamp = tostring(os.time())
    local body_str = body and json.encode(body) or ""

    local signature = nil
    if sk and sk ~= "" then
        -- The server verifies against the request path without the query string
        -- (conn.request_path), so sign only the part before '?'.
        signature = Un.hmac_sign(sk, timestamp .. ":" .. method .. ":" .. endpoint:match("^[^?]*") .. ":" .. body_str)
    end

    local headers = {
        ["Authorization"] = "Bearer " .. strip_header_ctl(pk),
        ["Content-Type"] = "application/json"
    }

    if signature and signature ~= "" then
        headers["X-Timestamp"] = timestamp
        headers["X-Signature"] = signature
    end

    local resp_body = {}
    local resp, status, resp_headers = transport_request({
        url = Un.API_BASE .. endpoint,
        method = method,
        headers = headers,
        source = body_str ~= "" and ltn12.source.string(body_str) or nil,
        sink = ltn12.sink.table(resp_body)
    })

    -- Handle 428 - Sudo OTP required
    if status == 428 then
        local response_text = table.concat(resp_body)
        local response_data = {}
        pcall(function() response_data = json.decode(response_text) end)
        local challenge_id = response_data.challenge_id or ""

        -- Never read an OTP from piped stdin: refuse rather than hang or
        -- consume script input as the code. Lua 5.1 returns 0, 5.2+ true.
        local tty = os.execute("test -t 0")
        if tty ~= true and tty ~= 0 then
            local msg = "sudo OTP required but stdin is not a terminal; re-run interactively"
            io.stderr:write(RED .. "Error: " .. msg .. RESET .. "\n")
            Un.set_error(msg)
            return nil
        end

        io.stderr:write(YELLOW .. "Confirmation required. Check your email for a one-time code." .. RESET .. "\n")
        io.stderr:write("Enter OTP: ")
        io.stderr:flush()

        local otp = io.read("*line")
        if not otp or otp == "" then
            Un.set_error("Operation cancelled")
            return nil
        end

        local extra = { ["X-Sudo-OTP"] = strip_header_ctl(otp) }
        if challenge_id ~= "" then
            extra["X-Sudo-Challenge"] = strip_header_ctl(challenge_id)
        end

        return Un.api_request(method, endpoint, body, opts, extra)
    end

    if type(status) ~= "number" or status < 200 or status >= 300 then
        if type(status) == "number" then
            fail_http(status, resp_body, resp_headers)
        else
            Un.set_error("API error (" .. tostring(status) .. ")")
        end
        return nil
    end

    local response_text = table.concat(resp_body)
    if response_text and response_text ~= "" then
        local ok, result = pcall(json.decode, response_text)
        if ok then return result end
    end
    return { success = true }
end

-- Target OS (--os): returns "linux" or "freebsd" (lowercased), or nil with
-- last_error set for any other value
function Un.normalize_os(value)
    local v = string.lower(tostring(value or ""))
    if v == "linux" or v == "freebsd" then return v end
    Un.set_error("invalid os '" .. tostring(value or "") .. "' (expected linux or freebsd)")
    return nil
end

-- Resource ID used as a URL path segment: returns id unchanged when it is a
-- non-empty string of at most 256 chars from [A-Za-z0-9._-] without "..";
-- otherwise nil with last_error set (blocks /, \, ?, #, %, whitespace, ctl);
-- in CLI mode prints the error and exits 1 so no success message follows
function Un.path_id(id, label)
    if type(id) == "string" and #id > 0 and #id <= 256
        and id:find("^[A-Za-z0-9%._%-]+$") and not id:find("..", 1, true) then
        return id
    end
    Un.set_error("invalid " .. (label or "resource id") .. " '" .. (tostring(id or ""):gsub("%c", "?")) ..
        "' (expected 1-256 chars of A-Za-z0-9._- without '..')")
    if Un.CLI_MODE then
        io.stderr:write(RED .. "Error: " .. Un.LAST_ERROR .. RESET .. "\n")
        os.exit(1)
    end
    return nil
end

-- Add "os" to a request body when opts.os is given; false when it is invalid
local function with_os(body, opts)
    if opts.os == nil then return true end
    local v = Un.normalize_os(opts.os)
    if not v then return false end
    body.os = v
    return true
end

-- ============================================================================
-- Execution Functions (8)
-- ============================================================================

function Un.execute(language, code, opts)
    opts = opts or {}
    local body = {
        language = language,
        code = code,
        network_mode = opts.network_mode or "zerotrust",
        ttl = opts.ttl or 60
    }
    if opts.env then body.env = opts.env end
    if opts.input_files then body.input_files = opts.input_files end
    if opts.return_artifact or opts.return_artifacts then body.return_artifact = true end
    if not with_os(body, opts) then return nil end
    local res = Un.api_request("POST", "/execute", body, opts)
    -- 202 Accepted: our code runs as a job; poll until it finishes
    if type(res) == "table" and type(res.job_id) == "string" and res.job_id ~= "" and res.stdout == nil then
        if not Un.path_id(res.job_id, "job id") then return nil end
        return Un.wait_job(res.job_id, opts)
    end
    return res
end

function Un.execute_async(language, code, opts)
    opts = opts or {}
    local body = {
        language = language,
        code = code,
        network_mode = opts.network_mode or "zerotrust",
        ttl = opts.ttl or 300
    }
    if not with_os(body, opts) then return nil end
    return Un.api_request("POST", "/execute/async", body, opts)
end

function Un.wait_job(job_id, opts)
    opts = opts or {}
    local delays = {300, 450, 700, 900, 650, 1600, 2000}

    local cli = Un.CLI_MODE
    local rate_limited, max_429 = 0, 6
    local function cli_fail()
        if cli then
            io.stderr:write(RED .. "Error: " .. Un.LAST_ERROR .. RESET .. "\n")
            os.exit(1)
        end
        return nil
    end
    -- Fail fast on a malformed job id instead of polling it 120 times
    if not Un.path_id(job_id, "job id") then return nil end

    for i = 0, 119 do
        -- Suppress the CLI's immediate exit so a transient 429 can be retried.
        Un.CLI_MODE = false
        local ok, job, status = pcall(Un.get_job, job_id, opts)
        Un.CLI_MODE = cli
        if not ok then error(job, 0) end
        if not job and (status == 402 or status == 403) then return cli_fail() end
        if not job and status == 429 then
            rate_limited = rate_limited + 1
            if rate_limited > max_429 then
                Un.set_error(Un.LAST_ERROR .. "\n  Giving up after " .. max_429 .. " rate-limit retries.")
                return cli_fail()
            end
            local wait = tonumber(Un.LAST_RETRY_AFTER) or (2 ^ rate_limited)
            if wait < 1 then wait = 1 end
            if wait > 30 then wait = 30 end
            require("socket").sleep(wait)
        else
            if job then rate_limited = 0 end
            local jstatus = type(job) == "table" and job.status or nil
            if jstatus == "completed" or jstatus == "failed"
                or jstatus == "timeout" or jstatus == "cancelled" then
                -- Some job responses nest stdout / stderr / exit_code /
                -- artifacts under "result": lift them to our top level.
                if job.stdout == nil and type(job.result) == "table" then
                    for k, v in pairs(job.result) do job[k] = v end
                end
                if jstatus == "completed" then return job end
                Un.set_error("Job " .. jstatus)
                return nil
            end

            local delay = delays[(i % 7) + 1] or 2000
            require("socket").sleep(delay / 1000)
        end
    end

    Un.set_error("Max polls exceeded")
    return nil
end

function Un.get_job(job_id, opts)
    if not Un.path_id(job_id, "job id") then return nil end
    return Un.api_request("GET", "/jobs/" .. job_id, nil, opts)
end

function Un.cancel_job(job_id, opts)
    if not Un.path_id(job_id, "job id") then return nil end
    return Un.api_request("DELETE", "/jobs/" .. job_id, nil, opts)
end

function Un.list_jobs(opts)
    return Un.api_request("GET", "/jobs", nil, opts)
end

-- Write content to path as a private (0600) file, atomically: refuse a symlink
-- (or directory) at path, mktemp an unguessable 0600 file in the same
-- directory, write it, chmod to mode (default 600, 700 for executables), then
-- mv -f over path. The temp is removed on failure.
-- Returns true on success, false otherwise.
local function write_private_file(path, content, mode)
    mode = mode or "600"
    if not tostring(mode):match("^[0-7]+$") then return false end
    local dir = path:match("^(.*)/[^/]*$") or "."
    if dir == "" then dir = "/" end
    local qp = shell_quote(path)
    local p = io.popen("if [ -L " .. qp .. " ] || [ -d " .. qp .. " ]; then exit 1; fi; " ..
                       "umask 077; t=$(mktemp " .. shell_quote(dir .. "/.un.XXXXXX") .. ") || exit 1; " ..
                       "chmod 600 \"$t\" && printf '%s' \"$t\"")
    if not p then return false end
    local tmp = p:read("*a") or ""
    p:close()
    if tmp == "" then return false end
    local f = io.open(tmp, "wb")
    if not f then os.remove(tmp); return false end
    local wok = f:write(content)
    local cok = f:close()
    if not wok or not cok then os.remove(tmp); return false end
    if tostring(mode) ~= "600" then
        local cr = os.execute("chmod " .. shell_quote(tostring(mode)) .. " " .. shell_quote(tmp))
        if cr ~= true and cr ~= 0 then os.remove(tmp); return false end
    end
    local r = os.execute("mv -f " .. shell_quote(tmp) .. " " .. qp)
    if r == true or r == 0 then return true end
    os.remove(tmp)
    return false
end

-- LuaSocket / LuaSec have no curl-style --max-time / --speed-time: their
-- TIMEOUT is per operation (connect and each send / receive). Set it on both
-- modules for the duration of fn, then restore. Returns fn's results.
local function with_net_timeout(secs, fn)
    local saved = {}
    for _, name in ipairs({ "socket.http", "ssl.https" }) do
        local ok, m = pcall(require, name)
        if ok and type(m) == "table" then
            saved[#saved + 1] = { m, m.TIMEOUT }
            m.TIMEOUT = secs
        end
    end
    local ok, a, b, c, d = pcall(fn)
    for _, e in ipairs(saved) do e[1].TIMEOUT = e[2] end
    if not ok then error(a, 0) end
    return a, b, c, d
end

function Un.get_languages(opts)
    opts = opts or {}
    local cache_ttl = opts.cache_ttl or 3600
    local home = home_dir()
    -- No HOME: no cache (never a shared path)
    local cache_path = home and (home .. "/.unsandbox/languages.json")

    -- Try cache (refuse a symlink at cache_path)
    local file = cache_path and not is_symlink(cache_path) and io.open(cache_path, "r")
    if file then
        local content = file:read("*a")
        file:close()
        local ok, cached = pcall(json.decode, content)
        if ok and cached and cached.timestamp then
            if os.time() - cached.timestamp < cache_ttl then
                return cached.languages
            end
        end
    end

    -- Fetch from API
    local result = Un.api_request("GET", "/languages", nil, opts)
    local langs = result and result.languages or {}

    -- Save to cache
    if not cache_path then return langs end
    os.execute("mkdir -p -m 700 " .. shell_quote(home .. "/.unsandbox"))
    -- Atomic 0600 temp + rename; refuses a symlink at cache_path
    write_private_file(cache_path, json.encode({ languages = langs, timestamp = os.time() }))

    return langs
end

-- ============================================================================
-- Session Functions (9)
-- ============================================================================

function Un.session_list(opts)
    return Un.api_request("GET", "/sessions", nil, opts)
end

function Un.session_get(session_id, opts)
    if not Un.path_id(session_id, "session id") then return nil end
    return Un.api_request("GET", "/sessions/" .. session_id, nil, opts)
end

function Un.session_create(opts)
    opts = opts or {}
    local body = { shell = opts.shell or "bash" }
    if opts.network then body.network_mode = opts.network end
    if opts.vcpu then body.vcpu = opts.vcpu end
    if opts.input_files then body.input_files = opts.input_files end
    local mux = opts.multiplexer or opts.persistence
    if mux then body.multiplexer = mux end
    if not with_os(body, opts) then return nil end
    return Un.api_request("POST", "/sessions", body, opts)
end

function Un.session_destroy(session_id, opts)
    if not Un.path_id(session_id, "session id") then return nil end
    return Un.api_request("DELETE", "/sessions/" .. session_id, nil, opts)
end

function Un.session_freeze(session_id, opts)
    if not Un.path_id(session_id, "session id") then return nil end
    return Un.api_request("POST", "/sessions/" .. session_id .. "/freeze", {}, opts)
end

function Un.session_unfreeze(session_id, opts)
    if not Un.path_id(session_id, "session id") then return nil end
    return Un.api_request("POST", "/sessions/" .. session_id .. "/unfreeze", {}, opts)
end

function Un.session_boost(session_id, vcpu, opts)
    if not Un.path_id(session_id, "session id") then return nil end
    return Un.api_request("POST", "/sessions/" .. session_id .. "/boost", { vcpu = vcpu }, opts)
end

function Un.session_unboost(session_id, opts)
    if not Un.path_id(session_id, "session id") then return nil end
    return Un.api_request("POST", "/sessions/" .. session_id .. "/unboost", {}, opts)
end

function Un.session_execute(session_id, command, opts)
    if not Un.path_id(session_id, "session id") then return nil end
    local res = Un.api_request("POST", "/sessions/" .. session_id .. "/execute", { language = "bash", code = command }, opts)
    -- 202 Accepted: our command runs as a job; poll until it finishes
    if type(res) == "table" and type(res.job_id) == "string" and res.job_id ~= "" and
       (res.stdout == nil or res.status == "pending" or res.status == "running" or res.status == "queued") then
        if not Un.path_id(res.job_id, "job id") then return nil end
        return Un.wait_job(res.job_id, opts)
    end
    return res
end

-- ============================================================================
-- Service Functions (17)
-- ============================================================================

function Un.service_list(opts)
    return Un.api_request("GET", "/services", nil, opts)
end

function Un.service_get(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("GET", "/services/" .. service_id, nil, opts)
end

function Un.service_create(opts)
    opts = opts or {}
    local body = { name = opts.name }
    if opts.ports then body.ports = opts.ports end
    if opts.custom_domains or opts.domains then body.custom_domains = opts.custom_domains or opts.domains end
    if opts.bootstrap then body.bootstrap = opts.bootstrap end
    if opts.bootstrap_content then body.bootstrap_content = opts.bootstrap_content end
    if opts.network then body.network_mode = opts.network end
    if opts.vcpu then body.vcpu = opts.vcpu end
    if opts.service_type then body.service_type = opts.service_type end
    if opts.input_files then body.input_files = opts.input_files end
    if opts.unfreeze_on_demand then body.unfreeze_on_demand = true end
    if opts.env and next(opts.env) ~= nil then body.env = opts.env end
    if opts.env_file then body.env_file = opts.env_file end
    if not with_os(body, opts) then return nil end
    return Un.api_request("POST", "/services", body, opts)
end

function Un.service_destroy(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request_with_sudo("DELETE", "/services/" .. service_id, nil, opts)
end

function Un.service_freeze(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("POST", "/services/" .. service_id .. "/freeze", {}, opts)
end

function Un.service_unfreeze(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("POST", "/services/" .. service_id .. "/unfreeze", {}, opts)
end

function Un.service_lock(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("POST", "/services/" .. service_id .. "/lock", {}, opts)
end

function Un.service_unlock(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request_with_sudo("POST", "/services/" .. service_id .. "/unlock", {}, opts)
end

function Un.service_update_domains(service_id, domains, action, opts)
    action = action or "custom_domains"
    if action ~= "custom_domains" and action ~= "add" and action ~= "remove" then
        Un.set_error("Invalid domains action: " .. tostring(action))
        return nil
    end
    if not Un.path_id(service_id, "service id") then return nil end
    local payload
    if type(domains) == "table" and #domains > 0 then
        payload = { [action] = domains }
    else
        payload = '{"' .. action .. '":[]}'
    end
    return Un.api_request("PUT", "/services/" .. service_id .. "/domains", payload, opts)
end

function Un.service_set_unfreeze_on_demand(service_id, enabled, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("PATCH", "/services/" .. service_id, { unfreeze_on_demand = enabled }, opts)
end

function Un.service_set_show_freeze_page(service_id, enabled, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("PATCH", "/services/" .. service_id, { show_freeze_page = enabled }, opts)
end

function Un.service_redeploy(service_id, opts)
    opts = opts or {}
    local body = {}
    if opts.bootstrap then body.bootstrap = opts.bootstrap end
    if opts.bootstrap_content then body.bootstrap_content = opts.bootstrap_content end
    if opts.input_files then body.input_files = opts.input_files end
    if not Un.path_id(service_id, "service id") then return nil end
    local payload = next(body) == nil and "{}" or body
    return Un.api_request("POST", "/services/" .. service_id .. "/redeploy", payload, opts)
end

function Un.service_logs(service_id, opts)
    opts = opts or {}
    if not Un.path_id(service_id, "service id") then return nil end
    local endpoint = "/services/" .. service_id .. "/logs"
    if opts.lines then
        endpoint = endpoint .. "?lines=" .. opts.lines
    elseif opts.all ~= false and not opts.tail then
        endpoint = endpoint .. "?all=true"
    end
    return Un.api_request("GET", endpoint, nil, opts)
end

function Un.service_execute(service_id, command, opts)
    opts = opts or {}
    local body = { command = command }
    if opts.timeout then body.timeout = opts.timeout end
    if not Un.path_id(service_id, "service id") then return nil end
    local res = Un.api_request("POST", "/services/" .. service_id .. "/execute", body, opts)
    -- 202 Accepted: our command runs as a job; poll until it finishes
    if type(res) == "table" and type(res.job_id) == "string" and res.job_id ~= "" and res.stdout == nil then
        if not Un.path_id(res.job_id, "job id") then return nil end
        return Un.wait_job(res.job_id, opts)
    end
    return res
end

function Un.service_env_get(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("GET", "/services/" .. service_id .. "/env", nil, opts)
end

function Un.service_env_set(service_id, env_content, opts)
    opts = opts or {}
    opts.content_type = "text/plain"
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("PUT", "/services/" .. service_id .. "/env", env_content, opts)
end

function Un.service_env_delete(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("DELETE", "/services/" .. service_id .. "/env", nil, opts)
end

function Un.service_env_export(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("POST", "/services/" .. service_id .. "/env/export", {}, opts)
end

function Un.service_resize(service_id, vcpu, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("PATCH", "/services/" .. service_id, { vcpu = vcpu }, opts)
end

function Un._fork_ports(ports)
    local items = {}
    if type(ports) == "table" then
        for idx = 1, #ports do
            table.insert(items, ports[idx])
        end
    elseif type(ports) == "string" then
        local start_idx = 1
        while true do
            local comma = ports:find(",", start_idx, true)
            if comma then
                table.insert(items, ports:sub(start_idx, comma - 1))
                start_idx = comma + 1
            else
                table.insert(items, ports:sub(start_idx))
                break
            end
        end
    else
        Un.set_error("Invalid ports list")
        return nil
    end
    if #items == 0 then
        Un.set_error("Invalid ports list")
        return nil
    end
    local out = {}
    for _, p in ipairs(items) do
        local n = nil
        if type(p) == "number" then
            if p == math.floor(p) then n = p end
        elseif type(p) == "string" then
            local s = p:match("^%s*(.-)%s*$")
            if s:match("^[0-9]+$") then
                n = tonumber(s)
            end
        end
        if not n or n < 1 or n > 65535 then
            Un.set_error("Invalid ports list")
            return nil
        end
        table.insert(out, n)
    end
    return out
end

function Un.service_fork(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    opts = opts or {}
    local body = {}
    if opts.name and opts.name ~= "" then
        body.name = tostring(opts.name)
    end
    if opts.ports ~= nil and opts.ports ~= "" and not (type(opts.ports) == "table" and next(opts.ports) == nil) then
        local parsed = Un._fork_ports(opts.ports)
        if not parsed then return nil end
        body.ports = parsed
    end
    if opts.vcpu ~= nil then
        if type(opts.vcpu) ~= "number" or opts.vcpu ~= math.floor(opts.vcpu) or opts.vcpu < 1 or opts.vcpu > 8 then
            Un.set_error("vcpu must be an integer 1-8")
            return nil
        end
        body.vcpu = opts.vcpu
    end
    if opts.network ~= nil and opts.network ~= "" then
        if opts.network ~= "zerotrust" and opts.network ~= "semitrusted" then
            Un.set_error("network must be 'zerotrust' or 'semitrusted'")
            return nil
        end
        body.network_mode = tostring(opts.network)
    end
    if opts.start ~= nil then
        body.start = (opts.start == true)
    end
    local payload = (next(body) == nil) and "{}" or body
    return Un.api_request("POST", "/services/" .. service_id .. "/fork", payload, opts)
end

function Un._with_max_unattended(body, max_unattended)
    if max_unattended ~= nil then
        if type(max_unattended) ~= "number" or max_unattended ~= math.floor(max_unattended)
            or max_unattended < 1 or max_unattended > 100 then
            Un.set_error("max_unattended must be an integer between 1 and 100")
            return false
        end
        body.max_unattended = max_unattended
    end
    return true
end

function Un.service_cron_get(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("GET", "/services/" .. service_id .. "/cron", nil, opts)
end

function Un.service_cron_set(service_id, schedule, command, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    local max_unattended = nil
    local req_opts = opts
    if type(schedule) == "table" then
        if type(command) == "number" then
            max_unattended = command
        elseif type(command) == "table" then
            req_opts = command
            max_unattended = command.max_unattended
        end
        if type(req_opts) == "table" and req_opts.max_unattended ~= nil then
            max_unattended = req_opts.max_unattended
        end
    else
        if type(opts) == "number" then
            max_unattended = opts
            req_opts = nil
        elseif type(opts) == "table" then
            max_unattended = opts.max_unattended
        end
    end
    local entries = {}
    if type(schedule) == "table" then
        for _, e in ipairs(schedule) do
            if type(e) ~= "table" or not e.schedule or tostring(e.schedule) == ""
                or not e.command or tostring(e.command) == "" then
                Un.set_error("Schedule and command are required")
                return nil
            end
            table.insert(entries, { schedule = tostring(e.schedule), command = tostring(e.command) })
        end
    else
        if not schedule or tostring(schedule) == "" or not command or tostring(command) == "" then
            Un.set_error("Schedule and command are required")
            return nil
        end
        entries = { { schedule = tostring(schedule), command = tostring(command) } }
    end
    if #entries == 0 then
        Un.set_error("Schedule and command are required")
        return nil
    end
    local body = { entries = entries }
    if not Un._with_max_unattended(body, max_unattended) then return nil end
    return Un.api_request("PUT", "/services/" .. service_id .. "/cron", body, req_opts)
end

function Un.service_cron_sync(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    local max_unattended = nil
    local req_opts = opts
    if type(opts) == "number" then
        max_unattended = opts
        req_opts = nil
    elseif type(opts) == "table" then
        max_unattended = opts.max_unattended
    end
    local body = { sync_crontab = true }
    if not Un._with_max_unattended(body, max_unattended) then return nil end
    return Un.api_request("PUT", "/services/" .. service_id .. "/cron", body, req_opts)
end

function Un.service_cron_clear(service_id, opts)
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("DELETE", "/services/" .. service_id .. "/cron", nil, opts)
end

-- ============================================================================
-- Snapshot Functions (9)
-- ============================================================================

function Un.snapshot_list(opts)
    return Un.api_request("GET", "/snapshots", nil, opts)
end

function Un.snapshot_get(snapshot_id, opts)
    if not Un.path_id(snapshot_id, "snapshot id") then return nil end
    return Un.api_request("GET", "/snapshots/" .. snapshot_id, nil, opts)
end

function Un.snapshot_session(session_id, opts)
    opts = opts or {}
    local body = {}
    if opts.name then body.name = opts.name end
    if opts.hot then body["hot"] = true end
    if not Un.path_id(session_id, "session id") then return nil end
    return Un.api_request("POST", "/sessions/" .. session_id .. "/snapshot", body, opts)
end

function Un.snapshot_service(service_id, opts)
    opts = opts or {}
    local body = {}
    if opts.name then body.name = opts.name end
    if opts.hot then body["hot"] = true end
    if not Un.path_id(service_id, "service id") then return nil end
    return Un.api_request("POST", "/services/" .. service_id .. "/snapshot", body, opts)
end

function Un.snapshot_restore(snapshot_id, opts)
    if not Un.path_id(snapshot_id, "snapshot id") then return nil end
    return Un.api_request("POST", "/snapshots/" .. snapshot_id .. "/restore", {}, opts)
end

function Un.snapshot_delete(snapshot_id, opts)
    if not Un.path_id(snapshot_id, "snapshot id") then return nil end
    return Un.api_request_with_sudo("DELETE", "/snapshots/" .. snapshot_id, nil, opts)
end

function Un.snapshot_lock(snapshot_id, opts)
    if not Un.path_id(snapshot_id, "snapshot id") then return nil end
    return Un.api_request("POST", "/snapshots/" .. snapshot_id .. "/lock", {}, opts)
end

function Un.snapshot_unlock(snapshot_id, opts)
    if not Un.path_id(snapshot_id, "snapshot id") then return nil end
    return Un.api_request_with_sudo("POST", "/snapshots/" .. snapshot_id .. "/unlock", {}, opts)
end

function Un.snapshot_clone(snapshot_id, opts)
    opts = opts or {}
    local body = { type = opts.clone_type or "session" }
    if opts.name then body.name = opts.name end
    if opts.ports then body.ports = opts.ports end
    if opts.shell then body.shell = opts.shell end
    if not Un.path_id(snapshot_id, "snapshot id") then return nil end
    return Un.api_request("POST", "/snapshots/" .. snapshot_id .. "/clone", body, opts)
end

-- Percent-encode every byte outside [A-Za-z0-9._~-] (path segments, query
-- values and the buy-credit key).
local function pct_encode(s)
    return (tostring(s):gsub("[^%w%-_%.~]", function(c) return string.format("%%%02X", c:byte()) end))
end

-- ============================================================================
-- Image Functions (13)
-- ============================================================================

function Un.image_list(opts)
    opts = opts or {}
    local endpoint = "/images"
    local filter = opts.filter
    if filter ~= nil and filter ~= "" then
        if filter ~= "owned" and filter ~= "shared" and filter ~= "public" then
            Un.set_error("invalid image filter '" .. tostring(filter) .. "' (expected owned, shared or public)")
            if Un.CLI_MODE then
                io.stderr:write(RED .. "Error: " .. Un.LAST_ERROR .. RESET .. "\n")
                os.exit(1)
            end
            return nil
        end
        endpoint = endpoint .. "/" .. pct_encode(filter)
    end
    return Un.api_request("GET", endpoint, nil, opts)
end

function Un.image_get(image_id, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("GET", "/images/" .. image_id, nil, opts)
end

function Un.image_publish(opts)
    opts = opts or {}
    local body = {
        source_type = opts.source_type,
        source_id = opts.source_id
    }
    if opts.name then body.name = opts.name end
    if opts.description then body.description = opts.description end
    return Un.api_request("POST", "/images", body, opts)
end

function Un.image_delete(image_id, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request_with_sudo("DELETE", "/images/" .. image_id, nil, opts)
end

function Un.image_lock(image_id, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("POST", "/images/" .. image_id .. "/lock", {}, opts)
end

function Un.image_unlock(image_id, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request_with_sudo("POST", "/images/" .. image_id .. "/unlock", {}, opts)
end

function Un.image_set_visibility(image_id, visibility, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("POST", "/images/" .. image_id .. "/visibility", { visibility = visibility }, opts)
end

function Un.image_grant_access(image_id, trusted_api_key, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("POST", "/images/" .. image_id .. "/grant", { api_key = trusted_api_key }, opts)
end

function Un.image_revoke_access(image_id, trusted_api_key, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("POST", "/images/" .. image_id .. "/revoke", { api_key = trusted_api_key }, opts)
end

function Un.image_list_trusted(image_id, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("GET", "/images/" .. image_id .. "/trusted", nil, opts)
end

function Un.image_transfer(image_id, to_api_key, opts)
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("POST", "/images/" .. image_id .. "/transfer", { to_api_key = to_api_key }, opts)
end

function Un.image_spawn(image_id, opts)
    opts = opts or {}
    local body = {}
    if opts.name then body.name = opts.name end
    if opts.ports then body.ports = opts.ports end
    if opts.bootstrap then body.bootstrap = opts.bootstrap end
    if opts.network_mode then body.network_mode = opts.network_mode end
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("POST", "/images/" .. image_id .. "/spawn", body, opts)
end

function Un.image_clone(image_id, opts)
    opts = opts or {}
    local body = {}
    if opts.name then body.name = opts.name end
    if opts.description then body.description = opts.description end
    if not Un.path_id(image_id, "image id") then return nil end
    return Un.api_request("POST", "/images/" .. image_id .. "/clone", body, opts)
end

-- ============================================================================
-- PaaS Logs Functions (2) — portal: GET {PORTAL}/logs/{source}[/stream]
-- ============================================================================

local function logs_query(pairs_list)
    local parts = {}
    for _, kv in ipairs(pairs_list) do
        if kv[2] ~= nil and kv[2] ~= "" then parts[#parts + 1] = kv[1] .. "=" .. pct_encode(kv[2]) end
    end
    if #parts == 0 then return "" end
    return "?" .. table.concat(parts, "&")
end

-- Signed headers for a portal GET. HMAC covers "ts:GET:<path>:" (path only, no
-- query) — the portal verifies conn.request_path.
local function portal_headers(path, opts)
    local pk, sk = Un.get_credentials(opts)
    if not pk then return nil end
    local h = { ["Authorization"] = "Bearer " .. strip_header_ctl(pk), ["User-Agent"] = "un-cli/2.0" }
    if sk and sk ~= "" then
        local ts = tostring(os.time())
        h["X-Timestamp"] = ts
        h["X-Signature"] = Un.hmac_sign(sk, ts .. ":GET:" .. path .. ":")
    end
    return h
end

-- Batch fetch: returns body, http status (status nil on network failure).
function Un.portal_logs_get(source, lines, since, grep, level, opts)
    local path = "/logs/" .. source
    local url = Un.PORTAL_BASE .. path .. logs_query({{"lines", tostring(lines)}, {"since", since}, {"grep", grep}, {"level", level}})
    local headers = portal_headers(path, opts)
    if not headers then return nil, nil end
    local resp_body = {}
    -- 30s per connect / read (cf. curl --connect-timeout 30) and a 120s
    -- overall deadline (cf. curl --max-time 120), enforced in the sink.
    local deadline = os.time() + 120
    local table_sink = ltn12.sink.table(resp_body)
    local sink = function(chunk, err)
        if os.time() > deadline then return nil, "timeout (120s)" end
        return table_sink(chunk, err)
    end
    local _, status = with_net_timeout(30, function()
        return transport_request({ url = url, method = "GET", headers = headers, sink = sink })
    end)
    if type(status) ~= "number" then
        Un.set_error("Network error fetching logs: " .. tostring(status))
        return nil, nil
    end
    return table.concat(resp_body), status
end

-- Fetch batch logs from the portal. Returns the decoded JSON table (and status).
-- opts: source ("all"|"api"|"portal"|"pool/NODE"), lines, since, grep, level.
function Un.logs_fetch(opts)
    opts = opts or {}
    local body, status = Un.portal_logs_get(opts.source or "all", opts.lines or 100, opts.since or "5m",
                                            opts.grep, opts.level, opts)
    if status ~= 200 then
        Un.set_error("API error (" .. tostring(status) .. ")")
        return nil, status
    end
    local ok, result = pcall(json.decode, body or "")
    if ok then return result, status end
    return nil, status
end

-- One SSE connection; on_line(source, line) per log line. Returns status, last_recv.
local function stream_once(source, grep, level, since_arg, on_line, opts, last_recv)
    local path = "/logs/" .. source .. "/stream"
    local url = Un.PORTAL_BASE .. path .. logs_query({{"grep", grep}, {"level", level}, {"since", since_arg}})
    local headers = portal_headers(path, opts)
    if not headers then return nil, last_recv end
    headers["Accept"] = "text/event-stream"
    local buf, errbuf, status_seen = "", {}, nil
    local sink = function(chunk)
        if not chunk then return 1 end
        errbuf[#errbuf + 1] = chunk
        if #errbuf > 64 then errbuf = { table.concat(errbuf) } end
        buf = buf .. chunk
        while true do
            local s, e = buf:find("\n\n", 1, true)
            if not s then break end
            local event = buf:sub(1, s - 1)
            buf = buf:sub(e + 1)
            for line in (event .. "\n"):gmatch("(.-)\n") do
                local payload = line:match("^data: (.*)$")
                if payload and payload ~= ":keepalive" then
                    local ok, obj = pcall(json.decode, payload)
                    if ok and type(obj) == "table" then
                        if obj.line then on_line(obj.source, obj.line); last_recv = os.time() end
                    else
                        on_line(nil, payload); last_recv = os.time()
                    end
                end
            end
        end
        return 1
    end
    -- 120s without any bytes (keepalives included) aborts the connection so
    -- the caller reconnects (cf. curl --speed-time 120 --speed-limit 1).
    local _, status = with_net_timeout(120, function()
        return transport_request({ url = url, method = "GET", headers = headers, sink = sink })
    end)
    if type(status) ~= "number" then status = 0 end
    return status, last_recv
end

-- Stream logs over SSE, reconnecting with backoff (2s doubling to 30s) and
-- since=<gap>s. Returns false, status on 401/403 (or another 4xx).
function Un.logs_stream(opts, on_line)
    opts = opts or {}
    on_line = on_line or opts.callback or function(src, line) print((src or "") .. " " .. line) end
    local source = opts.source or "all"
    local delay, reconnect, last_recv = 2, false, 0
    local socket = require("socket")
    while true do
        local since_arg = nil
        if reconnect and last_recv > 0 then
            since_arg = tostring(math.max(10, os.time() - last_recv + 5)) .. "s"
        end
        local t0 = os.time()
        local status
        status, last_recv = stream_once(source, opts.grep, opts.level, since_arg, on_line, opts, last_recv)
        if status == nil then return false, nil end
        if os.time() - t0 > 30 then delay = 2 end
        if status == 401 or status == 403 then return false, status end
        if not (status == 200 or status == 0 or status >= 500) then return false, status end
        if opts.reconnect == false then return true end
        socket.sleep(delay)
        delay = math.min(30, delay * 2)
        reconnect = true
    end
end

-- ~/.unsandbox/paas_log_cursor: Unix time of the last successful fetch.
-- A non-empty custom cursor_file (--cursor-file) is used as-is, relative to
-- CWD, and never consults HOME; nil/"" falls back to our default.
local function paas_cursor_path(cursor_file)
    if cursor_file and cursor_file ~= "" then return cursor_file end
    local home = home_dir()
    if not home then return nil end
    return home .. "/.unsandbox/paas_log_cursor"
end

local function paas_read_cursor(cursor_file)
    local p = paas_cursor_path(cursor_file)
    local f = p and not is_symlink(p) and io.open(p, "r")
    if not f then return nil end
    local ts = tonumber((f:read("*l") or ""):match("^%s*(%d+)"))
    f:close()
    if not ts or ts <= 0 then return nil end
    return tostring(math.max(5, os.time() - ts)) .. "s"
end

-- Only our default ~/.unsandbox is created (0700); a custom cursor_file never
-- creates or chmods its parent directory.
local function paas_write_cursor(cursor_file)
    local custom = cursor_file and cursor_file ~= ""
    local p = paas_cursor_path(cursor_file)
    if not p then return end
    if not custom then
        local dir = p:match("^(.*)/[^/]*$")
        if dir then os.execute("mkdir -p -m 700 " .. shell_quote(dir)) end
    end
    write_private_file(p, tostring(os.time()) .. "\n")
end

local function paas_print_tagged(src, line)
    if src == nil then print(line); return end
    if os.getenv("NO_COLOR") then
        print(string.format("%-12s %s", src, line))
    else
        print(string.format("\027[36m%-12s\027[0m %s", src, line))
    end
    io.stdout:flush()
end

local PAAS_LOGS_HELP = [[
Usage: lua un.lua paas logs [options]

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

Portal: UNSANDBOX_PORTAL_URL (default https://unsandbox.com)
Requires a partner API key with log access enabled.]]

-- `paas logs` CLI (mirrors the C client). args: argv after "logs".
function Un.cli_paas_logs(args)
    local o = { source = "all", lines = 100 }
    local i = 1
    while i <= #args do
        local a, v = args[i], args[i + 1]
        if a == "-p" and v then o.public_key = v; i = i + 1
        elseif a == "-k" and v then o.secret_key = v; i = i + 1
        elseif a == "--source" and v then o.source = v; i = i + 1
        elseif a == "--all" then o.source = "all"
        elseif a == "--api" then o.source = "api"
        elseif a == "--portal" then o.source = "portal"
        elseif a == "--pool" and v then o.source = "pool/" .. v; i = i + 1
        elseif (a == "--lines" or a == "-n") and v then
            o.lines = math.max(1, math.min(10000, math.floor(tonumber(v) or 0))); i = i + 1
        elseif a == "--since" and v then o.since = v; i = i + 1
        elseif a == "--grep" and v then o.grep = v; i = i + 1
        elseif (a == "--level" or a == "-l") and v then o.level = v; i = i + 1
        elseif a == "--follow" or a == "-f" then o.follow = true
        elseif a == "--json" then o.json = true
        elseif a == "--cursor-file" and v then o.cursor_file = v; i = i + 1
        elseif a:sub(1, 14) == "--cursor-file=" then o.cursor_file = a:sub(15)
        elseif a == "-h" or a == "--help" then o.help = true
        end
        i = i + 1
    end
    if o.help then io.stderr:write(PAAS_LOGS_HELP .. "\n"); os.exit(0) end
    local kopts = {}
    if o.public_key and o.secret_key then kopts.public_key, kopts.secret_key = o.public_key, o.secret_key end
    if not Un.get_credentials(kopts) then
        io.stderr:write("Error: API credentials required.\n")
        os.exit(1)
    end
    if o.follow then
        io.stderr:write("Streaming " .. o.source .. " logs... (Ctrl+C to stop)\n")
        kopts.source, kopts.grep, kopts.level = o.source, o.grep, o.level
        local ok, status = Un.logs_stream(kopts, paas_print_tagged)
        if ok then paas_write_cursor(o.cursor_file); os.exit(0) end
        if status == 401 or status == 403 then
            io.stderr:write("Error: HTTP " .. status .. " (auth failed)\n")
        else
            io.stderr:write("Error: HTTP " .. tostring(status) .. "\n")
        end
        os.exit(1)
    end
    local since = o.since or paas_read_cursor(o.cursor_file) or "5m"
    local body, status = Un.portal_logs_get(o.source, o.lines, since, o.grep, o.level, kopts)
    if not status then
        io.stderr:write("Error: " .. Un.LAST_ERROR .. "\n"); os.exit(1)
    end
    if status ~= 200 then
        local ok, obj = pcall(json.decode, body or "")
        local msg = (ok and type(obj) == "table" and type(obj.error) == "string" and obj.error ~= "") and (" — " .. obj.error) or ""
        io.stderr:write("Error: HTTP " .. status .. msg .. "\n")
        os.exit(1)
    end
    paas_write_cursor(o.cursor_file)
    if o.json then print(body); os.exit(0) end
    local ok, obj = pcall(json.decode, body or "")
    if not ok or type(obj) ~= "table" or type(obj.lines) ~= "table" then
        io.stderr:write("Error: Invalid response format\n"); os.exit(1)
    end
    local is_all = obj.sources ~= nil
    for _, e in ipairs(obj.lines) do
        if type(e) == "table" then
            if is_all then paas_print_tagged(e.source, e.line or "") else print(e.line or "") end
        else
            print(tostring(e))
        end
    end
    os.exit(0)
end

-- ============================================================================
-- Key Validation
-- ============================================================================

-- POST /keys/validate; returns HTTP status (or nil) and the raw body.
function Un.validate_keys_raw(opts)
    opts = opts or {}
    local pk, sk = Un.get_credentials(opts)

    local timestamp = tostring(os.time())
    local signature = nil
    if sk and sk ~= "" then
        signature = Un.hmac_sign(sk, timestamp .. ":POST:/keys/validate:")
    end

    local headers = {
        ["Authorization"] = "Bearer " .. strip_header_ctl(pk),
        ["Content-Type"] = "application/json"
    }

    if signature and signature ~= "" then
        headers["X-Timestamp"] = timestamp
        headers["X-Signature"] = signature
    end

    local resp_body = {}
    local resp, status = transport_request({
        url = Un.API_BASE .. "/keys/validate",
        method = "POST",
        headers = headers,
        sink = ltn12.sink.table(resp_body)
    })

    return status, table.concat(resp_body)
end

function Un.validate_keys(opts)
    local status, response_text = Un.validate_keys_raw(opts)
    if status == 200 then
        local ok, result = pcall(json.decode, response_text)
        if ok then return result end
    end
    return nil
end

function Un.health_check(opts)
    local resp_body = {}
    local resp, status = transport_request({
        url = Un.API_BASE .. "/health",
        method = "GET",
        sink = ltn12.sink.table(resp_body)
    })
    return status == 200
end

-- ============================================================================
-- CLI Implementation
-- ============================================================================

-- Decode standard (or URL-safe) base64; returns nil on malformed input.
local B64_ALPHABET = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
local function base64_encode(data)
    if type(data) ~= "string" then return "" end
    local out = {}
    local len = #data
    local idx = 1
    while idx <= len do
        local b1 = data:byte(idx) or 0
        local b2 = data:byte(idx + 1)
        local b3 = data:byte(idx + 2)
        local n = b1 * 65536 + (b2 or 0) * 256 + (b3 or 0)
        local c1 = math.floor(n / 262144) % 64 + 1
        local c2 = math.floor(n / 4096) % 64 + 1
        local c3 = math.floor(n / 64) % 64 + 1
        local c4 = n % 64 + 1
        out[#out + 1] = B64_ALPHABET:sub(c1, c1)
        out[#out + 1] = B64_ALPHABET:sub(c2, c2)
        out[#out + 1] = b2 and B64_ALPHABET:sub(c3, c3) or "="
        out[#out + 1] = b3 and B64_ALPHABET:sub(c4, c4) or "="
        idx = idx + 3
    end
    return table.concat(out)
end

local function base64_decode(data)
    if type(data) ~= "string" then return nil end
    data = data:gsub("%s", ""):gsub("%-", "+"):gsub("_", "/"):gsub("=+$", "")
    if data:find("[^%w%+/]") or #data % 4 == 1 then return nil end
    local lookup = {}
    for k = 1, 64 do lookup[B64_ALPHABET:sub(k, k)] = k - 1 end
    local out = {}
    for k = 1, #data, 4 do
        local chunk = data:sub(k, k + 3)
        local n, bits = 0, 0
        for c in chunk:gmatch(".") do
            n = n * 64 + lookup[c]
            bits = bits + 6
        end
        -- Drop our padding bits so n holds whole bytes only
        local extra = bits % 8
        n = math.floor(n / (2 ^ extra))
        local nbytes = (bits - extra) / 8
        local bytes = {}
        for b = nbytes, 1, -1 do
            bytes[b] = string.char(math.floor(n % 256))
            n = math.floor(n / 256)
        end
        out[#out + 1] = table.concat(bytes)
    end
    return table.concat(out)
end

-- Strict basename check for a server-supplied artifact filename: non-empty,
-- at most 255 bytes, not "." / "..", no leading "-", no "/" or "\\", no
-- control bytes (< 0x20) or DEL.
local function is_safe_artifact_filename(name)
    if type(name) ~= "string" or name == "" or #name > 255 then return false end
    if name == "." or name == ".." or name:sub(1, 1) == "-" then return false end
    if name:find("[/\\%c\127]") then return false end
    return true
end

-- Write data to dir/filename atomically: refuse a symlink (or directory) at
-- our target, mktemp a 0700 file in dir, write it, then mv -f into place.
local function write_artifact_file(dir, filename, data)
    local path = dir .. "/" .. filename
    local qp = shell_quote(path)
    local p = io.popen("if [ -L " .. qp .. " ] || [ -d " .. qp .. " ]; then exit 1; fi; " ..
                       "umask 077; t=$(mktemp " .. shell_quote(dir .. "/.un-artifact.XXXXXX") .. ") || exit 1; " ..
                       "chmod 700 \"$t\" && printf '%s' \"$t\"")
    if not p then return false end
    local tmp = p:read("*a") or ""
    p:close()
    if tmp == "" then return false end
    local f = io.open(tmp, "wb")
    if not f then os.remove(tmp); return false end
    local wok = f:write(data)
    local cok = f:close()
    if not wok or not cok then os.remove(tmp); return false end
    if is_symlink(path) then os.remove(tmp); return false end
    local r = os.execute("mv -f " .. shell_quote(tmp) .. " " .. qp)
    if not (r == true or r == 0) then os.remove(tmp); return false end
    return true
end

-- Save execute-response artifacts into out_dir (created 0700 if missing).
-- Returns our count of artifacts not saved.
local function save_artifacts(artifacts, out_dir)
    if type(artifacts) ~= "table" or #artifacts == 0 then return 0 end
    local dir = out_dir or "."
    if is_symlink(dir) then
        io.stderr:write(RED .. "Error: refusing symlinked artifact directory: " .. dir .. RESET .. "\n")
        return #artifacts
    end
    local r = os.execute("mkdir -p -m 700 " .. shell_quote(dir) .. " && test -d " .. shell_quote(dir))
    if not (r == true or r == 0) then
        io.stderr:write(RED .. "Error: cannot create artifact directory: " .. dir .. RESET .. "\n")
        return #artifacts
    end
    local failures = 0
    for _, artifact in ipairs(artifacts) do
        local filename = type(artifact) == "table" and artifact.filename or nil
        if not is_safe_artifact_filename(filename) then
            io.stderr:write("Warning: skipping artifact with unsafe filename " .. tostring(filename) .. "\n")
            failures = failures + 1
        else
            local encoded = artifact.content_base64
            if type(encoded) ~= "string" then encoded = artifact.content end
            local data = base64_decode(encoded)
            if not data then
                io.stderr:write("Warning: skipping artifact " .. filename .. ": missing or invalid base64\n")
                failures = failures + 1
            elseif write_artifact_file(dir, filename, data) then
                io.stderr:write("Saved: " .. dir .. "/" .. filename .. "\n")
            else
                io.stderr:write(RED .. "Error: could not write artifact " .. dir .. "/" .. filename .. RESET .. "\n")
                failures = failures + 1
            end
        end
    end
    return failures
end

-- Print an execute result, save artifacts when asked, and exit.
local function finish_execute(result, exec_opts)
    if not result then
        io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
        os.exit(1)
    end
    if result.stdout then print(result.stdout) end
    if result.stderr then io.stderr:write(result.stderr) end
    local failures = 0
    if exec_opts.return_artifact then
        failures = save_artifacts(result.artifacts, exec_opts.output_dir)
    end
    local rc = tonumber(result.exit_code) or 0
    local status = result.status
    if rc == 0 and (status == "failed" or status == "timeout" or status == "cancelled") then
        io.stderr:write(RED .. "Error: job " .. tostring(status) .. RESET .. "\n")
        rc = 1
    end
    if rc ~= 0 then os.exit((rc > 0 and rc < 256) and rc or 1) end
    os.exit(failures > 0 and 1 or 0)
end

local function run_file(filename, target_os, exec_opts)
    exec_opts = exec_opts or {}
    local f = io.open(filename, "r")
    if not f then
        io.stderr:write(RED .. "Error: File not found: " .. filename .. RESET .. "\n")
        os.exit(1)
    end
    local code = f:read("*a")
    f:close()

    local lang = Un.detect_language(filename)
    if not lang then
        io.stderr:write(RED .. "Error: Cannot detect language" .. RESET .. "\n")
        os.exit(1)
    end

    local result = Un.execute(lang, code, { os = target_os, return_artifact = exec_opts.return_artifact, input_files = exec_opts.input_files })
    finish_execute(result, exec_opts)
end

local function stdin_is_tty()
    local r = os.execute("test -t 0")
    return r == true or r == 0
end

-- The accounts.csv the CLI's credentials came from, or nil (flags / env vars).
-- Mirrors Un.get_credentials' tiers.
local function credentials_csv_path()
    local home = home_dir()
    local home_csv = home and (home .. "/.unsandbox/accounts.csv")
    local row
    if Un.ACCOUNT_INDEX >= 0 then
        row = Un.ACCOUNT_INDEX + 1
    else
        if os.getenv("UNSANDBOX_PUBLIC_KEY") and os.getenv("UNSANDBOX_SECRET_KEY") then return nil end
        if os.getenv("UNSANDBOX_API_KEY") then return nil end
        row = Un.parse_env_account_index() + 1
    end
    for _, path in ipairs({ home_csv or false, "./accounts.csv" }) do
        if path and row >= 1 and #Un.load_accounts_csv(path) >= row then return path end
    end
    return nil
end

-- Replace the secret on the line whose first field is public_key. Every other
-- line, field, comment and the order stay as they are. Temp file (0600) + rename.
local function rewrite_accounts_csv(path, public_key, new_secret)
    if is_symlink(path) then return false end
    local f = io.open(path, "r")
    if not f then return false end
    local content = f:read("*a")
    f:close()

    local lines, changed = {}, false
    for line in (content .. "\n"):gmatch("(.-)\n") do
        local trimmed = line:match("^%s*(.-)%s*$")
        if not changed and trimmed ~= "" and not trimmed:match("^#") then
            local fields = {}
            for field in (line .. ","):gmatch("(.-),") do table.insert(fields, field) end
            if #fields >= 2 and fields[1]:match("^%s*(.-)%s*$") == public_key then
                fields[2] = new_secret
                line = table.concat(fields, ",")
                changed = true
            end
        end
        table.insert(lines, line)
    end
    if not changed then return false end

    return write_private_file(path, table.concat(lines, "\n"))
end

-- POST /keys/self/rotate-secret with body {}, optionally with sudo headers.
-- Returns status code, decoded body table, raw body text, response headers.
local function rotate_post(pk, sk, otp, challenge)
    local endpoint = "/keys/self/rotate-secret"
    local body = "{}"
    local timestamp = tostring(os.time())
    local headers = {
        ["Authorization"] = "Bearer " .. strip_header_ctl(pk),
        ["X-Timestamp"] = timestamp,
        ["X-Signature"] = Un.hmac_sign(sk, timestamp .. ":POST:" .. endpoint .. ":" .. body),
        ["Content-Type"] = "application/json",
        ["Content-Length"] = tostring(#body),
    }
    if otp then
        headers["X-Sudo-OTP"] = strip_header_ctl(otp)
        headers["X-Sudo-Challenge"] = strip_header_ctl(challenge)
    end
    local resp_body = {}
    local _, status, resp_headers = transport_request({
        url = Un.API_BASE .. endpoint,
        method = "POST",
        headers = headers,
        source = ltn12.source.string(body),
        sink = ltn12.sink.table(resp_body)
    })
    local text = table.concat(resp_body)
    local data = {}
    local ok, decoded = pcall(json.decode, text)
    if ok and type(decoded) == "table" then data = decoded end
    return tonumber(status) or 0, data, text, resp_headers
end

-- HTTP 402, 429, or a 403 whose body says credit is required (error/code in
-- credit_required, out_of_credit, payment_required, insufficient_credit, or a
-- buy_credit_url / fund.card_url / topup_url).
local CREDIT_REQUIRED_ERRORS = {
    credit_required = true, out_of_credit = true,
    payment_required = true, insufficient_credit = true,
}
local function is_payment_rate(status, data)
    if status == 402 or status == 429 then return true end
    if status ~= 403 or type(data) ~= "table" then return false end
    local function nonempty(v) return type(v) == "string" and v ~= "" end
    if CREDIT_REQUIRED_ERRORS[data.error] or CREDIT_REQUIRED_ERRORS[data.code] then return true end
    if nonempty(data.buy_credit_url) or nonempty(data.topup_url) then return true end
    return type(data.fund) == "table" and nonempty(data.fund.card_url)
end

-- key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
local function cli_key_rotate(otp_arg)
    local pk, sk = Un.get_credentials()
    if not pk or not sk or sk == "" then
        io.stderr:write("Error: " .. Un.last_error() .. "\n")
        os.exit(3)
    end
    local home = home_dir()
    if not home then
        io.stderr:write("Error: HOME is not set; cannot store rotation challenge\n")
        os.exit(2)
    end
    local dir = home .. "/.unsandbox"
    local challenge_file = dir .. "/rotate-" .. Un.sha256_hex(pk):sub(1, 16) .. ".challenge"
    local status, data, text, resp_headers

    if otp_arg then
        if is_symlink(challenge_file) then
            io.stderr:write("Error: refusing to read symlinked challenge file " .. challenge_file .. "\n")
            os.exit(2)
        end
        local f = io.open(challenge_file, "r")
        if not f then
            io.stderr:write("Error: no rotation in progress; run: un key --rotate\n")
            os.exit(2)
        end
        local challenge = (f:read("*a") or ""):match("^%s*(.-)%s*$")
        f:close()
        status, data, text, resp_headers = rotate_post(pk, sk, otp_arg:match("^%s*(.-)%s*$"), challenge)
        -- Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx so a
        -- mistyped code or a rate limit can be retried.
        if (status >= 200 and status < 300) or status == 404 or status == 410 then
            os.remove(challenge_file)
        end
    else
        status, data, text, resp_headers = rotate_post(pk, sk)
        if status == 428 then
            local challenge = tostring(data.challenge_id or "")
            if stdin_is_tty() then
                io.stderr:write("One-time code emailed to the key owner.\n")
                io.stderr:write("Code: ")
                io.stderr:flush()
                local otp = (io.read("*line") or ""):match("^%s*(.-)%s*$")
                if otp == "" then
                    io.stderr:write("Error: cancelled\n")
                    os.exit(1)
                end
                status, data, text, resp_headers = rotate_post(pk, sk, otp, challenge)
            else
                os.execute("mkdir -p -m 700 " .. shell_quote(dir))
                write_private_file(challenge_file, challenge)
                print("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
                return
            end
        end
    end

    if status ~= 200 then
        if status == 403 and data.error == "email_required" then
            io.stderr:write("Error: this key has no email; add one or use POST /keys/recover\n")
            os.exit(3)
        end
        if status == 401 then
            io.stderr:write("Error: authentication failed\n")
            os.exit(3)
        end
        if is_payment_rate(status, data) then
            io.stderr:write(RED .. "Error: " .. Un.describe_http_error(status, text, resp_headers) .. RESET .. "\n")
            os.exit(4)
        end
        io.stderr:write("Error: " .. tostring(data.message or data.error or ("HTTP " .. tostring(status))) .. "\n")
        os.exit(4)
    end

    local new_secret = data.secret
    if type(new_secret) ~= "string" or new_secret == "" then
        io.stderr:write("Error: API returned no secret\n")
        os.exit(4)
    end

    local csv_path = credentials_csv_path()
    if csv_path and rewrite_accounts_csv(csv_path, pk, new_secret) then
        print("Secret rotated. Updated " .. csv_path .. " (public key " .. pk .. ").")
    else
        print("New secret (shown once, store it now): " .. new_secret)
        print("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")
    end
end

local function require_arg(args, idx, flag)
    if idx > #args then
        io.stderr:write(RED .. "Error: " .. flag .. " requires a value" .. RESET .. "\n")
        os.exit(1)
    end
    return args[idx]
end

-- CLI entry point
-- CLI only when run as a script, not when loaded with require("un")
if arg and arg[0] and debug.getinfo(1, "S").source == "@" .. arg[0] then
    Un.CLI_MODE = true
    local args = arg
    local i = 1

    -- Pre-scan for --account N and --os OS; strip them from args before dispatch
    local _filtered = {}
    local _j = 1
    local target_os = nil
    while _j <= #args do
        if args[_j] == "--account" then
            local val = require_arg(args, _j + 1, "--account")
            if not string.match(val, "^%d+$") then
                io.stderr:write(RED .. "Error: --account requires a non-negative integer, got: " .. tostring(val) .. RESET .. "\n")
                os.exit(1)
            end
            Un.ACCOUNT_INDEX = tonumber(val)
            _j = _j + 1
        elseif args[_j] == "--os" or string.sub(args[_j], 1, 5) == "--os=" then
            local os_value
            if args[_j] == "--os" then
                if _j + 1 > #args then
                    io.stderr:write(RED .. "Error: --os requires a value: linux or freebsd" .. RESET .. "\n")
                    os.exit(1)
                end
                os_value = args[_j + 1]
                _j = _j + 1
            else
                os_value = string.sub(args[_j], 6)
            end
            target_os = Un.normalize_os(os_value)
            if not target_os then
                io.stderr:write(RED .. "Error: invalid --os '" .. os_value .. "' (expected linux or freebsd)" .. RESET .. "\n")
                os.exit(1)
            end
        else
            table.insert(_filtered, args[_j])
        end
        _j = _j + 1
    end
    for k = 1, #_filtered do args[k] = _filtered[k] end
    for k = #_filtered + 1, #args do args[k] = nil end

    if #args == 0 then
        print("Usage: lua un.lua [options] <source_file>")
        print("       lua un.lua -s <language> '<code>'")
        print("       lua un.lua session [options]")
        print("       lua un.lua service [options]")
        print("       lua un.lua snapshot [options]")
        print("       lua un.lua image [options]")
        print("       lua un.lua languages [--json]")
        print("       lua un.lua key [--buy-credit]          (buy credit)")
        print("       lua un.lua key --rotate [--otp CODE]")
        print("       lua un.lua paas logs [options]")
        os.exit(1)
    end

    -- Execute mode only: -a/--artifacts requests artifacts, -o/--output DIR
    -- saves them there (and implies -a). Subcommands keep their own flags.
    local exec_opts = {}
    local subcommands = { paas = true, session = true, service = true, snapshot = true,
                          image = true, languages = true, key = true }
    if not subcommands[args[1]] then
        local kept, k = {}, 1
        while k <= #args do
            local a = args[k]
            if a == "-a" or a == "--artifacts" then
                exec_opts.return_artifact = true
            elseif a == "-o" or a == "--output" then
                if k + 1 > #args then
                    io.stderr:write(RED .. "Error: " .. a .. " requires a directory" .. RESET .. "\n")
                    os.exit(1)
                end
                exec_opts.output_dir = args[k + 1]
                exec_opts.return_artifact = true
                k = k + 1
            elseif a == "-f" or a == "--file" or a == "--files" or a == "-F" or a == "--file-path" then
                if k + 1 > #args or not args[k + 1] or args[k + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. a .. " requires a file path" .. RESET .. "\n")
                    os.exit(1)
                end
                local fpath = args[k + 1]
                local fh = io.open(fpath, "rb")
                if not fh then
                    io.stderr:write(RED .. "Error: Input file not found: " .. tostring(fpath) .. RESET .. "\n")
                    os.exit(1)
                end
                local fcontent = fh:read("*a")
                fh:close()
                exec_opts.input_files = exec_opts.input_files or {}
                local fname = (a == "-F" or a == "--file-path") and fpath or (fpath:match("([^/\\]+)$") or fpath)
                table.insert(exec_opts.input_files, { filename = fname, content = base64_encode(fcontent) })
                k = k + 1
            else
                table.insert(kept, a)
            end
            k = k + 1
        end
        for m = 1, #kept do args[m] = kept[m] end
        for m = #kept + 1, #args do args[m] = nil end
        if #args == 0 then
            io.stderr:write(RED .. "Error: source file required" .. RESET .. "\n")
            os.exit(1)
        end
    end

    local cmd = args[1]

    if cmd == "paas" then
        if args[2] == "logs" then
            local rest = {}
            for k = 3, #args do rest[#rest + 1] = args[k] end
            Un.cli_paas_logs(rest)
        elseif args[2] == nil then
            io.stderr:write("Usage: lua un.lua paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n")
            os.exit(1)
        else
            io.stderr:write("Error: Unknown paas command '" .. args[2] .. "'\n")
            os.exit(1)
        end
    elseif cmd == "languages" then
        local json_output = args[2] == "--json"
        local langs = Un.get_languages()
        if json_output then
            print(json.encode(langs))
        else
            for _, lang in ipairs(langs) do
                print(lang)
            end
        end
    elseif cmd == "key" then
        local rotate, otp, buyCredit = false, nil, false
        local k = 2
        while k <= #args do
            if args[k] == "--rotate" then
                rotate = true
            elseif args[k] == "--buy-credit" then
                buyCredit = true
            elseif args[k] == "--otp" then
                otp = require_arg(args, k + 1, "--otp")
                k = k + 1
            end
            k = k + 1
        end
        if rotate then
            cli_key_rotate(otp)
            os.exit(0)
        end
        local pk = Un.get_credentials({})
        if buyCredit then
            -- --buy-credit: open our portal's buy credit page
            local url = Un.PORTAL_BASE .. "/buy-credit?key=" .. pct_encode(pk or "")
            print("Opening buy credit page in browser...")
            print("If browser doesn't open, visit: " .. url)
            -- Only plain http(s) URLs with a non-empty host that does not
            -- start with '-' and no whitespace / control characters reach an
            -- opener; os.execute is our only launcher, so our url is also
            -- passed as one single-quoted /bin/sh word.
            local host = url:match("^[Hh][Tt][Tt][Pp][Ss]?://([^/?#]*)")
            if not host or host == "" or host:sub(1, 1) == "-" or url:find("[%s%c\127]") then
                io.stderr:write(RED .. "Error: refusing to open unexpected URL" .. RESET .. "\n")
                os.exit(1)
            end
            os.execute("xdg-open " .. shell_quote(url) .. " >/dev/null 2>&1 || open " .. shell_quote(url) .. " >/dev/null 2>&1")
            os.exit(0)
        end
        local status, text = Un.validate_keys_raw()
        if type(status) ~= "number" then
            io.stderr:write(RED .. "Error: request to " .. Un.API_BASE .. "/keys/validate failed" .. RESET .. "\n")
            os.exit(1)
        end
        local okj, result = pcall(json.decode, text or "")
        if not okj or type(result) ~= "table" then result = {} end
        local function str(v)
            if type(v) == "number" and v == math.floor(v) then return string.format("%d", v) end
            return tostring(v)
        end
        local state, reason
        if status == 200 then
            state = result.status or (result.valid and "active" or "invalid")
            reason = "status " .. str(state)
        elseif status == 401 then
            reason = result.error or "unauthorized"
            if reason == ":expired" or reason == "expired" then state = "expired"
            elseif reason == ":suspended" or reason == "suspended" then state = "suspended"
            else state = "invalid" end
        else
            local msg = result.error or result.message
            io.stderr:write(RED .. "Error: HTTP " .. status .. (msg and (" " .. str(msg)) or "") .. RESET .. "\n")
            os.exit(4)
        end
        if state == "expired" then
            print(RED .. "Expired" .. RESET)
            print("Public Key: " .. pk)
            print(YELLOW .. "To buy credit: Visit " .. Un.PORTAL_BASE .. "/buy-credit?key=" .. pct_encode(pk or "") .. RESET)
            os.exit(3)
        elseif state == "suspended" then
            print(RED .. "Suspended" .. RESET)
            print("Public Key: " .. pk)
            os.exit(3)
        elseif state ~= "active" then
            print(RED .. "Invalid" .. RESET)
            print("Public Key: " .. pk)
            print("Reason: " .. str(reason))
            os.exit(3)
        end
        local expires, remaining = "N/A", "N/A"
        if type(result.valid_through) == "number" then
            local secs = math.floor(result.valid_through / 1000)
            expires = os.date("!%Y-%m-%dT%H:%M:%SZ", secs)
            local left = secs - os.time()
            if left <= 0 then
                remaining = "expired"
            else
                remaining = string.format("%dd %dh %dm", math.floor(left / 86400), math.floor(left % 86400 / 3600), math.floor(left % 3600 / 60))
            end
        end
        print(GREEN .. "Valid" .. RESET)
        print("Public Key: " .. pk)
        -- Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
        local billing = "N/A"
        if type(result.billing) == "string" and result.billing ~= "" then
            billing = result.billing
        elseif type(result.tier) == "number" then
            if result.tier == -1 then billing = "free"
            elseif result.tier == 0 then billing = "demo"
            else billing = "credit" end
        end
        print("Billing: " .. billing)
        print("Concurrency: " .. (type(result.concurrency) == "number" and str(result.concurrency) or "N/A"))
        if billing == "credit" and type(result.credit_balance_usd) == "string" then
            print("Credit: $" .. result.credit_balance_usd)
        end
        print("Status: " .. (result.status ~= nil and str(result.status) or "N/A"))
        print("Expires: " .. expires)
        print("Time Remaining: " .. remaining)
    elseif cmd == "session" then
        i = 2
        local action = nil
        local target = nil
        local vcpu = nil
        local shell = nil
        local network = nil
        local multiplexer = nil
        local input_files = nil
        local snap = {}

        while i <= #args do
            if args[i] == "--list" or args[i] == "-l" then
                action = "list"
            elseif args[i] == "--shell" or args[i] == "-s" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. args[i] .. " requires a shell name" .. RESET .. "\n")
                    os.exit(1)
                end
                shell = args[i + 1]
                i = i + 1
            elseif args[i] == "--tmux" then
                multiplexer = "tmux"
            elseif args[i] == "--screen" then
                multiplexer = "screen"
            elseif args[i] == "-f" or args[i] == "--file" or args[i] == "--files"
                or args[i] == "-F" or args[i] == "--file-path" then
                local flag = args[i]
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. flag .. " requires a file path" .. RESET .. "\n")
                    os.exit(1)
                end
                local fpath = args[i + 1]
                i = i + 1
                local fh = io.open(fpath, "rb")
                if not fh then
                    io.stderr:write(RED .. "Error: Input file not found: " .. tostring(fpath) .. RESET .. "\n")
                    os.exit(1)
                end
                local fcontent = fh:read("*a")
                fh:close()
                input_files = input_files or {}
                local fname = (flag == "-F" or flag == "--file-path") and fpath or (fpath:match("([^/\\]+)$") or fpath)
                table.insert(input_files, { filename = fname, content = base64_encode(fcontent) })
            elseif args[i] == "-n" or args[i] == "--network" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. args[i] .. " requires a network mode" .. RESET .. "\n")
                    os.exit(1)
                end
                network = args[i + 1]
                i = i + 1
            elseif args[i] == "--snapshot" then
                action = "snapshot"
                target = require_arg(args, i + 1, "--snapshot")
                i = i + 1
            elseif args[i] == "--snapshot-name" then
                snap.name = require_arg(args, i + 1, "--snapshot-name")
                i = i + 1
            elseif args[i] == "--hot" then
                snap.hot = true
            elseif args[i] == "--info" then
                action = "info"
                target = require_arg(args, i + 1, "--info")
                i = i + 1
            elseif args[i] == "--kill" then
                action = "kill"
                target = require_arg(args, i + 1, "--kill")
                i = i + 1
            elseif args[i] == "--freeze" then
                action = "freeze"
                target = require_arg(args, i + 1, "--freeze")
                i = i + 1
            elseif args[i] == "--unfreeze" then
                action = "unfreeze"
                target = require_arg(args, i + 1, "--unfreeze")
                i = i + 1
            elseif args[i] == "--boost" then
                action = "boost"
                target = require_arg(args, i + 1, "--boost")
                i = i + 1
            elseif args[i] == "--unboost" then
                action = "unboost"
                target = require_arg(args, i + 1, "--unboost")
                i = i + 1
            elseif args[i] == "-v" or args[i] == "--vcpu" then
                local flag = args[i]
                local raw = require_arg(args, i + 1, flag)
                local n = tonumber(raw)
                if not string.match(raw, "^%d+$") or not n or n ~= math.floor(n) or n < 1 or n > 8 then
                    io.stderr:write(RED .. "Error: " .. flag .. " requires an integer 1-8, got: " .. tostring(raw) .. RESET .. "\n")
                    os.exit(1)
                end
                vcpu = n
                i = i + 1
            end
            i = i + 1
        end

        if action == "list" then
            local result = Un.session_list()
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            if result.sessions then
                if #result.sessions == 0 then
                    print("No active sessions")
                else
                    print(string.format("%-40s %-10s %-10s %s", "ID", "Shell", "Status", "Created"))
                    for _, s in ipairs(result.sessions) do
                        print(string.format("%-40s %-10s %-10s %s",
                            s.id or "N/A", s.shell or "N/A",
                            s.status or "N/A", s.created_at or "N/A"))
                    end
                end
            end
        elseif action == "info" then
            local result = Un.session_get(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(json.encode(result))
        elseif action == "kill" then
            local result = Un.session_destroy(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Session terminated: " .. target .. RESET)
        elseif action == "freeze" then
            local result = Un.session_freeze(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Session frozen: " .. target .. RESET)
        elseif action == "unfreeze" then
            local result = Un.session_unfreeze(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Session unfreezing: " .. target .. RESET)
        elseif action == "boost" then
            if not target or target == "" then
                io.stderr:write(RED .. "Error: --boost requires a session ID" .. RESET .. "\n")
                os.exit(1)
            end
            local result = Un.session_boost(target, vcpu or 2)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "boost failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Session boosted: " .. target .. RESET)
        elseif action == "unboost" then
            if not target or target == "" then
                io.stderr:write(RED .. "Error: --unboost requires a session ID" .. RESET .. "\n")
                os.exit(1)
            end
            local result = Un.session_unboost(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "unboost failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Session unboosted: " .. target .. RESET)
        elseif action == "snapshot" then
            local result = Un.snapshot_session(target, snap)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "snapshot failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Snapshot created" .. RESET)
            print(json.encode(result))
        elseif shell or input_files or multiplexer then
            local result = Un.session_create({ shell = shell or "bash", vcpu = vcpu, network = network, input_files = input_files, multiplexer = multiplexer, os = target_os })
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Session created" .. RESET)
            print(json.encode(result))
        else
            print("Usage: lua un.lua session --list|--shell/-s SHELL [--tmux|--screen] [--vcpu N] [--network M] [-f/--file PATH]|--info ID|--kill ID|--freeze ID|--unfreeze ID|--boost ID [--vcpu N]|--unboost ID|--snapshot ID [--snapshot-name N] [--hot]")
        end
    elseif cmd == "service" then
        i = 2
        local action = nil
        local target = nil
        local exec_cmd = nil
        local dump_bootstrap_file = nil
        local dump_file = nil
        local create = {}
        local env_map = {}
        local has_env = false
        local snap = {}
        local uod_enabled = nil
        local sfp_enabled = nil
        local domains_provided = false
        local domains_list = {}
        local fork_no_start = false
        local service_json = false
        local raw_ports_str = nil
        local cron = { fork_cron_count = 0 }

        while i <= #args do
            if args[i] == "--list" or args[i] == "-l" then
                action = "list"
            elseif args[i] == "--snapshot" then
                action = "snapshot"
                target = require_arg(args, i + 1, "--snapshot")
                i = i + 1
            elseif args[i] == "--snapshot-name" then
                snap.name = require_arg(args, i + 1, "--snapshot-name")
                i = i + 1
            elseif args[i] == "--hot" then
                snap.hot = true
            elseif args[i] == "--fork" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --fork requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "fork"
                target = args[i + 1]
                i = i + 1
            elseif args[i]:sub(1, 7) == "--fork=" then
                local val = args[i]:sub(8)
                if val == "" then
                    io.stderr:write(RED .. "Error: --fork requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "fork"
                target = val
            elseif args[i] == "--no-start" then
                fork_no_start = true
            elseif args[i] == "--cron" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --cron requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron"
                target = args[i + 1]
                i = i + 1
            elseif args[i]:sub(1, 7) == "--cron=" then
                local val = args[i]:sub(8)
                if val == "" then
                    io.stderr:write(RED .. "Error: --cron requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron"
                target = val
            elseif args[i] == "--cron-set" then
                if i + 3 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --cron-set requires ID, SCHEDULE, and COMMAND" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron_set"
                target = args[i + 1]
                cron.schedule = args[i + 2]
                cron.command = args[i + 3]
                i = i + 3
            elseif args[i]:sub(1, 11) == "--cron-set=" then
                local val = args[i]:sub(12)
                if val == "" or i + 2 > #args then
                    io.stderr:write(RED .. "Error: --cron-set requires ID, SCHEDULE, and COMMAND" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron_set"
                target = val
                cron.schedule = args[i + 1]
                cron.command = args[i + 2]
                i = i + 2
            elseif args[i] == "--cron-sync" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --cron-sync requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron_sync"
                target = args[i + 1]
                i = i + 1
            elseif args[i]:sub(1, 12) == "--cron-sync=" then
                local val = args[i]:sub(13)
                if val == "" then
                    io.stderr:write(RED .. "Error: --cron-sync requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron_sync"
                target = val
            elseif args[i] == "--cron-clear" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --cron-clear requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron_clear"
                target = args[i + 1]
                i = i + 1
            elseif args[i]:sub(1, 13) == "--cron-clear=" then
                local val = args[i]:sub(14)
                if val == "" then
                    io.stderr:write(RED .. "Error: --cron-clear requires a service ID" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.fork_cron_count = cron.fork_cron_count + 1
                action = "cron_clear"
                target = val
            elseif args[i] == "--max-unattended" or args[i]:sub(1, 17) == "--max-unattended=" then
                local raw_mu
                if args[i] == "--max-unattended" then
                    if i + 1 > #args or not args[i + 1] then
                        io.stderr:write(RED .. "Error: --max-unattended requires an integer between 1 and 100" .. RESET .. "\n")
                        os.exit(2)
                    end
                    i = i + 1
                    raw_mu = args[i]
                else
                    raw_mu = args[i]:sub(18)
                end
                local mu_n = raw_mu:match("^%d+$") and tonumber(raw_mu) or nil
                if not mu_n or mu_n < 1 or mu_n > 100 then
                    io.stderr:write(RED .. "Error: --max-unattended must be an integer between 1 and 100 (got '" .. tostring(raw_mu) .. "')" .. RESET .. "\n")
                    os.exit(2)
                end
                cron.max_unattended = mu_n
            elseif args[i] == "--json" then
                service_json = true
            elseif args[i] == "--name" then
                create.name = require_arg(args, i + 1, "--name")
                i = i + 1
            elseif args[i] == "--ports" then
                local raw_ports = require_arg(args, i + 1, "--ports")
                raw_ports_str = raw_ports
                create.ports = {}
                for p in raw_ports:gmatch("[^,]+") do
                    local n = tonumber(p)
                    if not n then
                        io.stderr:write(RED .. "Error: invalid port '" .. p .. "'" .. RESET .. "\n")
                        os.exit(1)
                    end
                    table.insert(create.ports, n)
                end
                i = i + 1
            elseif args[i] == "--domains" then
                local raw_domains = require_arg(args, i + 1, "--domains")
                domains_provided = true
                domains_list = {}
                for d in raw_domains:gmatch("[^,]+") do
                    d = d:match("^%s*(.-)%s*$")
                    if d ~= "" then table.insert(domains_list, d) end
                end
                create.custom_domains = (#domains_list > 0) and domains_list or nil
                i = i + 1
            elseif args[i] == "--type" then
                create.service_type = require_arg(args, i + 1, "--type")
                i = i + 1
            elseif args[i] == "--bootstrap" then
                create.bootstrap = require_arg(args, i + 1, "--bootstrap")
                i = i + 1
            elseif args[i] == "--bootstrap-file" then
                local bpath = require_arg(args, i + 1, "--bootstrap-file")
                local fh = io.open(bpath, "rb")
                if not fh then
                    io.stderr:write(RED .. "Error: Bootstrap file not found: " .. tostring(bpath) .. RESET .. "\n")
                    os.exit(1)
                end
                create.bootstrap_content = fh:read("*a")
                fh:close()
                i = i + 1
            elseif args[i] == "--info" then
                action = "info"
                target = require_arg(args, i + 1, "--info")
                i = i + 1
            elseif args[i] == "--destroy" then
                action = "destroy"
                target = require_arg(args, i + 1, "--destroy")
                i = i + 1
            elseif args[i] == "--lock" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --lock requires a service ID" .. RESET .. "\n")
                    os.exit(1)
                end
                action = "lock"
                target = args[i + 1]
                i = i + 1
            elseif args[i] == "--unlock" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --unlock requires a service ID" .. RESET .. "\n")
                    os.exit(1)
                end
                action = "unlock"
                target = args[i + 1]
                i = i + 1
            elseif args[i] == "--add-domain" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --add-domain requires a service ID" .. RESET .. "\n")
                    os.exit(1)
                end
                action = "add-domain"
                target = args[i + 1]
                i = i + 1
            elseif args[i] == "--remove-domain" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --remove-domain requires a service ID" .. RESET .. "\n")
                    os.exit(1)
                end
                action = "remove-domain"
                target = args[i + 1]
                i = i + 1
            elseif args[i] == "--set-domains" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" or args[i + 1]:sub(1, 1) == "-" then
                    io.stderr:write(RED .. "Error: --set-domains requires a service ID" .. RESET .. "\n")
                    os.exit(1)
                end
                action = "set-domains"
                target = args[i + 1]
                i = i + 1
            elseif args[i] == "--redeploy" then
                action = "redeploy"
                target = require_arg(args, i + 1, "--redeploy")
                i = i + 1
            elseif args[i] == "--freeze" then
                action = "freeze"
                target = require_arg(args, i + 1, "--freeze")
                i = i + 1
            elseif args[i] == "--unfreeze" then
                action = "unfreeze"
                target = require_arg(args, i + 1, "--unfreeze")
                i = i + 1
            elseif args[i] == "--logs" then
                action = "logs"
                target = require_arg(args, i + 1, "--logs")
                i = i + 1
            elseif args[i] == "--tail" then
                action = "tail"
                target = require_arg(args, i + 1, "--tail")
                i = i + 1
            elseif args[i] == "--execute" then
                if i + 2 > #args or not args[i + 1] or args[i + 1] == "" or not args[i + 2] or args[i + 2] == "" then
                    io.stderr:write(RED .. "Error: --execute requires service ID and command" .. RESET .. "\n")
                    os.exit(1)
                end
                action = "execute"
                target = args[i + 1]
                exec_cmd = args[i + 2]
                i = i + 2
            elseif args[i] == "--dump-bootstrap" then
                local id = require_arg(args, i + 1, "--dump-bootstrap")
                if id == "" then
                    io.stderr:write(RED .. "Error: --dump-bootstrap requires a service ID" .. RESET .. "\n")
                    os.exit(1)
                end
                action = "dump-bootstrap"
                target = id
                i = i + 1
                if i + 1 <= #args and args[i + 1] and args[i + 1] ~= "" and args[i + 1]:sub(1, 1) ~= "-" then
                    dump_bootstrap_file = args[i + 1]
                    i = i + 1
                end
            elseif args[i] == "--dump-file" then
                local df = require_arg(args, i + 1, "--dump-file")
                if df == "" then
                    io.stderr:write(RED .. "Error: --dump-file requires a file path" .. RESET .. "\n")
                    os.exit(1)
                end
                dump_file = df
                i = i + 1
            elseif args[i] == "--resize" then
                action = "resize"
                target = require_arg(args, i + 1, "--resize")
                i = i + 1
            elseif args[i] == "--unfreeze-on-demand" then
                create.unfreeze_on_demand = true
            elseif args[i] == "--set-unfreeze-on-demand" then
                if i + 2 > #args or not args[i + 1] or args[i + 1] == "" or not args[i + 2] or args[i + 2] == "" then
                    io.stderr:write(RED .. "Error: --set-unfreeze-on-demand requires service ID and true|false" .. RESET .. "\n")
                    os.exit(1)
                end
                local raw_val = args[i + 2]:lower()
                if raw_val == "true" or raw_val == "1" then
                    uod_enabled = true
                elseif raw_val == "false" or raw_val == "0" then
                    uod_enabled = false
                else
                    io.stderr:write(RED .. "Error: --set-unfreeze-on-demand requires true/false or 1/0, got: " .. tostring(args[i + 2]) .. RESET .. "\n")
                    os.exit(1)
                end
                action = "set-unfreeze-on-demand"
                target = args[i + 1]
                i = i + 2
            elseif args[i] == "--show-freeze-page" or args[i] == "--no-show-freeze-page" or
                   args[i] == "--auto-unfreeze" or args[i] == "--no-auto-unfreeze" then
                local flag = args[i]
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. flag .. " requires a service ID" .. RESET .. "\n")
                    os.exit(1)
                end
                target = args[i + 1]
                if flag == "--show-freeze-page" then
                    action = "set-show-freeze-page"
                    sfp_enabled = true
                elseif flag == "--no-show-freeze-page" then
                    action = "set-show-freeze-page"
                    sfp_enabled = false
                elseif flag == "--auto-unfreeze" then
                    action = "set-unfreeze-on-demand"
                    uod_enabled = true
                else
                    action = "set-unfreeze-on-demand"
                    uod_enabled = false
                end
                i = i + 1
            elseif args[i] == "--vcpu" or args[i] == "-v" then
                local flag = args[i]
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. flag .. " requires an integer (1-8)" .. RESET .. "\n")
                    os.exit(1)
                end
                local raw = args[i + 1]
                local n = tonumber(raw)
                if not string.match(raw, "^%d+$") or not n or n ~= math.floor(n) or n < 1 or n > 8 then
                    io.stderr:write(RED .. "Error: " .. flag .. " requires an integer (1-8), got: " .. tostring(raw) .. RESET .. "\n")
                    os.exit(1)
                end
                create.vcpu = n
                i = i + 1
            elseif args[i] == "-n" or args[i] == "--network" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. args[i] .. " requires a network mode" .. RESET .. "\n")
                    os.exit(1)
                end
                create.network = args[i + 1]
                i = i + 1
            elseif args[i] == "-e" or args[i] == "--env" then
                if i + 1 > #args or not args[i + 1] then
                    io.stderr:write(RED .. "Error: " .. args[i] .. " requires KEY=VAL" .. RESET .. "\n")
                    os.exit(1)
                end
                local pair = args[i + 1]
                local eq = pair:find("=", 1, true)
                if not eq or eq < 2 then
                    io.stderr:write(RED .. "Error: invalid env format '" .. tostring(pair) .. "' (expected KEY=VAL)" .. RESET .. "\n")
                    os.exit(1)
                end
                env_map[pair:sub(1, eq - 1)] = pair:sub(eq + 1)
                has_env = true
                i = i + 1
            elseif args[i] == "--env-file" then
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: --env-file requires a file path" .. RESET .. "\n")
                    os.exit(1)
                end
                local epath = args[i + 1]
                local fh = io.open(epath, "rb")
                if not fh then
                    io.stderr:write(RED .. "Error: Env file not found: " .. tostring(epath) .. RESET .. "\n")
                    os.exit(1)
                end
                create.env_file = fh:read("*a")
                fh:close()
                i = i + 1
            elseif args[i] == "-f" or args[i] == "--file" or args[i] == "--files"
                or args[i] == "-F" or args[i] == "--file-path" then
                local flag = args[i]
                if i + 1 > #args or not args[i + 1] or args[i + 1] == "" then
                    io.stderr:write(RED .. "Error: " .. flag .. " requires a file path" .. RESET .. "\n")
                    os.exit(1)
                end
                local fpath = args[i + 1]
                local fh = io.open(fpath, "rb")
                if not fh then
                    io.stderr:write(RED .. "Error: Input file not found: " .. tostring(fpath) .. RESET .. "\n")
                    os.exit(1)
                end
                local fcontent = fh:read("*a")
                fh:close()
                create.input_files = create.input_files or {}
                local fname = (flag == "-F" or flag == "--file-path") and fpath or (fpath:match("([^/\\]+)$") or fpath)
                table.insert(create.input_files, { filename = fname, content = base64_encode(fcontent) })
                i = i + 1
            end
            i = i + 1
        end

        if cron.fork_cron_count > 1 then
            io.stderr:write(RED .. "Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear" .. RESET .. "\n")
            os.exit(2)
        end
        if cron.max_unattended ~= nil and action ~= "cron_set" and action ~= "cron_sync" then
            io.stderr:write(RED .. "Error: --max-unattended applies to --cron-set or --cron-sync" .. RESET .. "\n")
            os.exit(2)
        end
        if fork_no_start and action ~= "fork" then
            io.stderr:write(RED .. "Error: --no-start applies to --fork" .. RESET .. "\n")
            os.exit(2)
        end

        if action == "list" then
            local result = Un.service_list()
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            if result.services then
                if #result.services == 0 then
                    print("No services")
                else
                    print(string.format("%-20s %-15s %-10s %-15s %s", "ID", "Name", "Status", "Ports", "Domains"))
                    for _, s in ipairs(result.services) do
                        local ports = table.concat(s.ports or {}, ",")
                        local domains = table.concat(s.custom_domains or s.domains or {}, ",")
                        print(string.format("%-20s %-15s %-10s %-15s %s",
                            s.id or "N/A", s.name or "N/A",
                            s.status or "N/A", ports, domains))
                    end
                end
            end
        elseif action == "info" then
            local result = Un.service_get(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(json.encode(result))
        elseif action == "destroy" then
            local result = Un.service_destroy(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service destroyed: " .. target .. RESET)
        elseif action == "lock" then
            local result = Un.service_lock(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service locked: " .. target .. RESET)
        elseif action == "unlock" then
            local result = Un.service_unlock(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service unlocked: " .. target .. RESET)
        elseif action == "add-domain" then
            if not domains_provided then
                io.stderr:write(RED .. "Error: --domains required with --add-domain" .. RESET .. "\n")
                os.exit(1)
            end
            if #domains_list == 0 then
                io.stderr:write(RED .. "Error: --domains must specify at least one domain with --add-domain" .. RESET .. "\n")
                os.exit(1)
            end
            local result = Un.service_update_domains(target, domains_list, "add")
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "add-domain failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Domains added to " .. target .. RESET)
            print("Domains: " .. table.concat(result.custom_domains or {}, ", "))
        elseif action == "remove-domain" then
            if not domains_provided then
                io.stderr:write(RED .. "Error: --domains required with --remove-domain" .. RESET .. "\n")
                os.exit(1)
            end
            if #domains_list == 0 then
                io.stderr:write(RED .. "Error: --domains must specify at least one domain with --remove-domain" .. RESET .. "\n")
                os.exit(1)
            end
            local result = Un.service_update_domains(target, domains_list, "remove")
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "remove-domain failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Domains removed from " .. target .. RESET)
            print("Domains: " .. table.concat(result.custom_domains or {}, ", "))
        elseif action == "set-domains" then
            if not domains_provided then
                io.stderr:write(RED .. "Error: --domains required with --set-domains" .. RESET .. "\n")
                os.exit(1)
            end
            local result = Un.service_update_domains(target, domains_list, "custom_domains")
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "set-domains failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Domains set for " .. target .. RESET)
            print("Domains: " .. table.concat(result.custom_domains or {}, ", "))
        elseif action == "redeploy" then
            if not target or target == "" then
                io.stderr:write(RED .. "Error: --redeploy requires a service ID" .. RESET .. "\n")
                os.exit(1)
            end
            local redeploy_opts = {}
            if create.bootstrap then redeploy_opts.bootstrap = create.bootstrap end
            if create.bootstrap_content then redeploy_opts.bootstrap_content = create.bootstrap_content end
            if create.input_files then redeploy_opts.input_files = create.input_files end
            local result = Un.service_redeploy(target, redeploy_opts)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "redeploy failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service redeploying: " .. target .. RESET)
        elseif action == "freeze" then
            local result = Un.service_freeze(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service frozen: " .. target .. RESET)
        elseif action == "unfreeze" then
            local result = Un.service_unfreeze(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service unfreezing: " .. target .. RESET)
        elseif action == "logs" then
            local result = Un.service_logs(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            local log_out = result.log or result.logs
            if log_out then
                print(log_out)
            end
        elseif action == "tail" then
            local result = Un.service_logs(target, { all = false })
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            local log_out = result.log or result.logs
            if log_out then
                print(log_out)
            end
        elseif action == "execute" then
            local result = Un.service_execute(target, exec_cmd)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "execute failed") .. RESET .. "\n")
                os.exit(1)
            end
            if type(result) == "table" and type(result.result) == "table" then
                local nested = result.result
                if result.stdout == nil and nested.stdout ~= nil then result.stdout = nested.stdout end
                if result.stderr == nil and nested.stderr ~= nil then result.stderr = nested.stderr end
                if result.exit_code == nil and nested.exit_code ~= nil then result.exit_code = nested.exit_code end
            end
            if result.stdout and result.stdout ~= "" then io.write(tostring(result.stdout)) end
            if result.stderr and result.stderr ~= "" then io.stderr:write(tostring(result.stderr)) end
            local rc = tonumber(result.exit_code)
            if rc == nil then
                rc = 0
            elseif rc ~= math.floor(rc) then
                rc = 1
            end
            local status = result.status
            if status == "failed" or status == "timeout" or status == "cancelled" then
                io.stderr:write(RED .. "Error: job " .. tostring(status) .. RESET .. "\n")
                if rc == 0 then rc = 1 end
            end
            local final_code = (rc == 0) and 0 or ((rc >= 1 and rc <= 255) and rc or 1)
            os.exit(final_code)
        elseif action == "dump-bootstrap" then
            if not Un.path_id(target, "service id") then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "invalid service ID") .. RESET .. "\n")
                os.exit(1)
            end
            io.stderr:write("Fetching bootstrap script from " .. target .. "...\n")
            local exec_result = Un.service_execute(target, "cat /tmp/bootstrap.sh")
            if type(exec_result) ~= "table" then
                io.stderr:write(RED .. "Error: Failed to fetch bootstrap (service not running or no bootstrap file)" .. RESET .. "\n")
                os.exit(1)
            end
            if type(exec_result.result) == "table" then
                local nested = exec_result.result
                if exec_result.stdout == nil and nested.stdout ~= nil then exec_result.stdout = nested.stdout end
                if exec_result.stderr == nil and nested.stderr ~= nil then exec_result.stderr = nested.stderr end
                if exec_result.exit_code == nil and nested.exit_code ~= nil then exec_result.exit_code = nested.exit_code end
            end
            local status = exec_result.status
            local rc = tonumber(exec_result.exit_code)
            if rc == nil then
                rc = 0
            elseif rc ~= math.floor(rc) then
                rc = 1
            end
            local bootstrap = type(exec_result.stdout) == "string" and exec_result.stdout or nil
            if status == "failed" or status == "timeout" or status == "cancelled" or rc ~= 0 or not bootstrap or bootstrap == "" then
                io.stderr:write(RED .. "Error: Failed to fetch bootstrap (service not running or no bootstrap file)" .. RESET .. "\n")
                os.exit(1)
            end
            local out_file = dump_file or dump_bootstrap_file
            if out_file then
                if not write_private_file(out_file, bootstrap, "700") then
                    io.stderr:write(RED .. "Error: Could not write to " .. out_file .. ": permission denied or symlink refused" .. RESET .. "\n")
                    os.exit(1)
                end
                print("Bootstrap saved to " .. out_file)
                os.exit(0)
            else
                io.write(bootstrap)
                os.exit(0)
            end
        elseif action == "resize" then
            local vcpu = create.vcpu
            if not vcpu then
                io.stderr:write(RED .. "Error: --resize requires --vcpu N (1-8)" .. RESET .. "\n")
                os.exit(1)
            end
            if vcpu ~= math.floor(vcpu) or vcpu < 1 or vcpu > 8 then
                io.stderr:write(RED .. "Error: --vcpu must be between 1 and 8" .. RESET .. "\n")
                os.exit(1)
            end
            local result = Un.service_resize(target, vcpu)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "resize failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service resized to " .. vcpu .. " vCPU, " .. (vcpu * 2) .. " GB RAM: " .. target .. RESET)
        elseif action == "set-unfreeze-on-demand" then
            local result = Un.service_set_unfreeze_on_demand(target, uod_enabled)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "set-unfreeze-on-demand failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service unfreeze_on_demand set to " .. tostring(uod_enabled) .. ": " .. target .. RESET)
        elseif action == "set-show-freeze-page" then
            local result = Un.service_set_show_freeze_page(target, sfp_enabled)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "set-show-freeze-page failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service show_freeze_page set to " .. tostring(sfp_enabled) .. ": " .. target .. RESET)
        elseif action == "snapshot" then
            local result = Un.snapshot_service(target, snap)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "snapshot failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Snapshot created" .. RESET)
            print(json.encode(result))
        elseif action == "fork" then
            local fork_opts = {}
            if create.name then fork_opts.name = create.name end
            if raw_ports_str ~= nil then
                local parsed_ports = Un._fork_ports(raw_ports_str)
                if not parsed_ports then
                    io.stderr:write(RED .. "Error: " .. (Un.last_error() or "Invalid ports list") .. RESET .. "\n")
                    os.exit(2)
                end
                fork_opts.ports = parsed_ports
            end
            if create.vcpu ~= nil then fork_opts.vcpu = create.vcpu end
            if create.network ~= nil then fork_opts.network = create.network end
            if fork_no_start then fork_opts.start = false end
            local result = Un.service_fork(target, fork_opts)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "service fork failed") .. RESET .. "\n")
                os.exit(1)
            end
            if service_json then
                print(json.encode(result))
            else
                local svc = (type(result) == "table" and type(result.service) == "table") and result.service or result
                print(GREEN .. "Service forked" .. RESET)
                local sid = svc.id or svc.service_id
                if sid and sid ~= "" then print("Service ID: " .. tostring(sid)) end
                if svc.name and svc.name ~= "" then print("Name: " .. tostring(svc.name)) end
                local from = svc.forked_from or result.forked_from or target
                print("Forked from: " .. tostring(from))
                local state = svc.state or svc.status
                if state and state ~= "" then print("State: " .. tostring(state)) end
                if svc.url and svc.url ~= "" then print("URL: " .. tostring(svc.url)) end
                local fork_ms = svc.fork_ms
                if fork_ms == nil then fork_ms = result.fork_ms end
                if fork_ms ~= nil then print("Fork time: " .. tostring(fork_ms) .. " ms") end
            end
        elseif action == "cron" or action == "cron_set" or action == "cron_sync" or action == "cron_clear" then
            local function print_cron_state(res, sid)
                local c = (type(res) == "table" and type(res.cron) == "table") and res.cron or (type(res) == "table" and res or {})
                print("Cron for " .. tostring(sid))
                if c.paused ~= nil then
                    local p = (c.paused == true)
                    local why = c.pause_reason or c.paused_reason or ""
                    if p and why ~= "" then
                        print("  Paused: yes (" .. tostring(why) .. ")")
                    else
                        print("  Paused: " .. (p and "yes" or "no"))
                    end
                end
                if c.unattended_runs ~= nil or c.max_unattended ~= nil then
                    local runs = (c.unattended_runs ~= nil) and c.unattended_runs or 0
                    local max_u = (c.max_unattended ~= nil) and c.max_unattended or "N/A"
                    print("  Unattended runs: " .. tostring(runs) .. "/" .. tostring(max_u))
                end
                local nxt = c.next_run_at or c.next_run
                print("  Next run: " .. ((nxt and tostring(nxt) ~= "") and tostring(nxt) or "N/A"))
                if type(c.entries) == "table" and #c.entries > 0 then
                    print("  Entries:")
                    for _, e in ipairs(c.entries) do
                        if type(e) == "table" then
                            local sched = e.schedule or "?"
                            local ecmd = e.command or ""
                            local enext = e.next_run_at
                            local suffix = (enext and tostring(enext) ~= "") and ("   (next " .. tostring(enext) .. ")") or ""
                            print(string.format("    %-16s %s%s", tostring(sched), tostring(ecmd), suffix))
                        end
                    end
                else
                    print("  Entries: none")
                end
            end

            if not Un.path_id(target, "service id") then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "Invalid service ID") .. RESET .. "\n")
                os.exit(2)
            end
            if action == "cron_set" then
                if not cron.schedule or cron.schedule == "" or not cron.command or cron.command == "" then
                    io.stderr:write(RED .. "Error: --cron-set needs a non-empty schedule and command" .. RESET .. "\n")
                    os.exit(2)
                end
            end
            local result
            if action == "cron" then
                result = Un.service_cron_get(target)
            elseif action == "cron_set" then
                result = Un.service_cron_set(target, cron.schedule, cron.command, { max_unattended = cron.max_unattended })
            elseif action == "cron_sync" then
                result = Un.service_cron_sync(target, { max_unattended = cron.max_unattended })
            else
                result = Un.service_cron_clear(target)
            end
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "service cron request failed") .. RESET .. "\n")
                os.exit(1)
            end
            if service_json then
                print(json.encode(result))
            elseif action == "cron" then
                print_cron_state(result, target)
            elseif action == "cron_clear" then
                print(GREEN .. "Cron cleared for " .. tostring(target) .. RESET)
            else
                print(GREEN .. "Cron updated" .. RESET)
                print_cron_state(result, target)
            end
        elseif create.name then
            create.os = target_os
            if has_env then create.env = env_map end
            local result = Un.service_create(create)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "service create failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Service created" .. RESET)
            print(json.encode(result))
        else
            print("Usage: lua un.lua service --list|--info ID|--destroy ID|--lock ID|--unlock ID|--add-domain ID --domains D|--remove-domain ID --domains D|--set-domains ID --domains D|--redeploy ID [--bootstrap CMD|--bootstrap-file F] [-f FILE]|--freeze ID|--unfreeze ID|--logs ID|--tail ID|--execute ID CMD|--dump-bootstrap ID [FILE] [--dump-file FILE]|--resize ID -v N|--set-unfreeze-on-demand ID true|false|--show-freeze-page ID|--no-show-freeze-page ID|--auto-unfreeze ID|--no-auto-unfreeze ID|--snapshot ID [--snapshot-name N] [--hot]|--fork ID [--name NAME] [--ports P] [-v N] [-n MODE] [--no-start] [--json]|--cron ID [--json]|--cron-set ID SCHEDULE COMMAND [--max-unattended N] [--json]|--cron-sync ID [--max-unattended N] [--json]|--cron-clear ID [--json]|--name NAME [--ports P] [--domains D] [--type T] [--unfreeze-on-demand] [-e KEY=VAL] [--env-file F] [-f FILE] [--bootstrap CMD|--bootstrap-file F]")
            os.exit(1)
        end
    elseif cmd == "snapshot" then
        i = 2
        local action = nil
        local target = nil
        local clone_type = nil
        local name = nil
        local ports = nil
        local shell = nil

        while i <= #args do
            if args[i] == "--list" or args[i] == "-l" then
                action = "list"
            elseif args[i] == "--info" then
                action = "info"
                target = require_arg(args, i + 1, "--info")
                i = i + 1
            elseif args[i] == "--delete" then
                action = "delete"
                target = require_arg(args, i + 1, "--delete")
                i = i + 1
            elseif args[i] == "--restore" then
                action = "restore"
                target = require_arg(args, i + 1, "--restore")
                i = i + 1
            elseif args[i] == "--lock" then
                action = "lock"
                target = require_arg(args, i + 1, "--lock")
                i = i + 1
            elseif args[i] == "--unlock" then
                action = "unlock"
                target = require_arg(args, i + 1, "--unlock")
                i = i + 1
            elseif args[i] == "--clone" then
                action = "clone"
                target = require_arg(args, i + 1, "--clone")
                i = i + 1
            elseif args[i] == "--type" or args[i] == "--clone-type" then
                clone_type = require_arg(args, i + 1, args[i])
                i = i + 1
            elseif args[i] == "--name" then
                name = require_arg(args, i + 1, "--name")
                i = i + 1
            elseif args[i] == "--ports" then
                if i + 1 > #args then
                    io.stderr:write(RED .. "Error: --ports requires comma-separated integers 1-65535" .. RESET .. "\n")
                    os.exit(1)
                end
                local raw_ports = args[i + 1] or ""
                if raw_ports:match("^%s*,") or raw_ports:match(",%s*,") or raw_ports:match(",%s*$") then
                    io.stderr:write(RED .. "Error: invalid ports '" .. raw_ports .. "' (expected comma-separated integers 1-65535)" .. RESET .. "\n")
                    os.exit(1)
                end
                ports = {}
                for p in raw_ports:gmatch("[^,]+") do
                    p = p:match("^%s*(.-)%s*$")
                    local n = tonumber(p)
                    if not p:match("^%d+$") or #p > 5 or not n or n < 1 or n > 65535 then
                        io.stderr:write(RED .. "Error: invalid port '" .. p .. "' (expected integer 1-65535)" .. RESET .. "\n")
                        os.exit(1)
                    end
                    table.insert(ports, math.floor(n))
                end
                if #ports == 0 then
                    io.stderr:write(RED .. "Error: --ports requires comma-separated integers 1-65535" .. RESET .. "\n")
                    os.exit(1)
                end
                i = i + 1
            elseif args[i] == "--shell" then
                shell = require_arg(args, i + 1, "--shell")
                i = i + 1
            end
            i = i + 1
        end

        if action == "list" then
            local result = Un.snapshot_list()
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            if result.snapshots then
                if #result.snapshots == 0 then
                    print("No snapshots")
                else
                    print(string.format("%-40s %-20s %-10s %s", "ID", "Name", "Type", "Created"))
                    for _, s in ipairs(result.snapshots) do
                        print(string.format("%-40s %-20s %-10s %s",
                            s.id or "N/A", s.name or "N/A",
                            s.type or "N/A", s.created_at or "N/A"))
                    end
                end
            end
        elseif action == "info" then
            local result = Un.snapshot_get(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(json.encode(result))
        elseif action == "delete" then
            local result = Un.snapshot_delete(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Snapshot deleted: " .. target .. RESET)
        elseif action == "restore" then
            local result = Un.snapshot_restore(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Snapshot restored" .. RESET)
        elseif action == "lock" then
            local result = Un.snapshot_lock(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Snapshot locked: " .. target .. RESET)
        elseif action == "unlock" then
            local result = Un.snapshot_unlock(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Snapshot unlocked: " .. target .. RESET)
        elseif action == "clone" then
            local result = Un.snapshot_clone(target, {
                clone_type = clone_type,
                name = name,
                ports = ports,
                shell = shell,
            })
            if not result then
                io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
                os.exit(1)
            end
            print(GREEN .. "Snapshot cloned" .. RESET)
            print(json.encode(result))
        else
            io.stderr:write("Usage: lua un.lua snapshot --list|--info ID|--delete ID|--restore ID|--lock ID|--unlock ID|--clone ID [--type session|service] [--name NAME] [--ports PORTS] [--shell SHELL]\n")
            os.exit(1)
        end
    elseif cmd == "image" then
        i = 2
        local action = nil
        local target = nil
        local name = nil
        local ports = nil
        local source_type = nil
        local visibility_mode = nil
        local description = nil
        local filter = nil
        local key_arg = nil

        while i <= #args do
            if args[i] == "--list" or args[i] == "-l" then
                action = "list"
            elseif args[i] == "--owned" or args[i] == "--shared" or args[i] == "--public" then
                action = "list"
                filter = args[i]:sub(3)
            elseif args[i] == "--grant" or args[i] == "--revoke" or args[i] == "--transfer" then
                local flag = args[i]
                action = flag:sub(3)
                target = require_arg(args, i + 1, flag)
                key_arg = require_arg(args, i + 2, flag)
                i = i + 2
            elseif args[i] == "--trusted" then
                action = "trusted"
                target = require_arg(args, i + 1, "--trusted")
                i = i + 1
            elseif args[i] == "--description" then
                description = require_arg(args, i + 1, "--description")
                i = i + 1
            elseif args[i] == "--info" then
                action = "info"
                target = require_arg(args, i + 1, "--info")
                i = i + 1
            elseif args[i] == "--delete" then
                action = "delete"
                target = require_arg(args, i + 1, "--delete")
                i = i + 1
            elseif args[i] == "--lock" then
                action = "lock"
                target = require_arg(args, i + 1, "--lock")
                i = i + 1
            elseif args[i] == "--unlock" then
                action = "unlock"
                target = require_arg(args, i + 1, "--unlock")
                i = i + 1
            elseif args[i] == "--publish" then
                action = "publish"
                target = require_arg(args, i + 1, "--publish")
                i = i + 1
            elseif args[i] == "--source-type" then
                source_type = require_arg(args, i + 1, "--source-type")
                i = i + 1
            elseif args[i] == "--visibility" then
                action = "visibility"
                target = require_arg(args, i + 1, "--visibility")
                visibility_mode = require_arg(args, i + 2, "--visibility")
                i = i + 2
            elseif args[i] == "--spawn" then
                action = "spawn"
                target = require_arg(args, i + 1, "--spawn")
                i = i + 1
            elseif args[i] == "--clone" then
                action = "clone"
                target = require_arg(args, i + 1, "--clone")
                i = i + 1
            elseif args[i] == "--name" then
                name = require_arg(args, i + 1, "--name")
                i = i + 1
            elseif args[i] == "--ports" then
                if i + 1 > #args then
                    io.stderr:write(RED .. "Error: --ports requires comma-separated integers 1-65535" .. RESET .. "\n")
                    os.exit(1)
                end
                local raw_ports = args[i + 1] or ""
                if raw_ports:match("^%s*,") or raw_ports:match(",%s*,") or raw_ports:match(",%s*$") then
                    io.stderr:write(RED .. "Error: invalid ports '" .. raw_ports .. "' (expected comma-separated integers 1-65535)" .. RESET .. "\n")
                    os.exit(1)
                end
                ports = {}
                for p in raw_ports:gmatch("[^,]+") do
                    p = p:match("^%s*(.-)%s*$")
                    local n = tonumber(p)
                    if not p:match("^%d+$") or #p > 5 or not n or n < 1 or n > 65535 then
                        io.stderr:write(RED .. "Error: invalid port '" .. p .. "' (expected integer 1-65535)" .. RESET .. "\n")
                        os.exit(1)
                    end
                    table.insert(ports, math.floor(n))
                end
                if #ports == 0 then
                    io.stderr:write(RED .. "Error: --ports requires comma-separated integers 1-65535" .. RESET .. "\n")
                    os.exit(1)
                end
                i = i + 1
            end
            i = i + 1
        end

        local function image_fail()
            io.stderr:write(RED .. "Error: " .. (Un.last_error() or "request failed") .. RESET .. "\n")
            os.exit(1)
        end

        if action == "list" then
            local result = Un.image_list({ filter = filter })
            if not result then
                io.stderr:write(RED .. "Error: " .. Un.last_error() .. RESET .. "\n")
                os.exit(1)
            end
            if result and result.images then
                if #result.images == 0 then
                    print("No images")
                else
                    print(string.format("%-40s %-20s %-10s %s", "ID", "Name", "Visibility", "Created"))
                    for _, img in ipairs(result.images) do
                        print(string.format("%-40s %-20s %-10s %s",
                            img.id or "N/A", img.name or "N/A",
                            img.visibility or "N/A", img.created_at or "N/A"))
                    end
                end
            end
        elseif action == "info" then
            local result = Un.image_get(target)
            if not result then image_fail() end
            print(json.encode(result))
        elseif action == "delete" then
            if not Un.image_delete(target) then image_fail() end
            print(GREEN .. "Image deleted: " .. target .. RESET)
        elseif action == "lock" then
            if not Un.image_lock(target) then image_fail() end
            print(GREEN .. "Image locked: " .. target .. RESET)
        elseif action == "unlock" then
            if not Un.image_unlock(target) then image_fail() end
            print(GREEN .. "Image unlocked: " .. target .. RESET)
        elseif action == "publish" then
            if not source_type then
                io.stderr:write(RED .. "Error: --source-type required" .. RESET .. "\n")
                os.exit(1)
            end
            local result = Un.image_publish({ source_type = source_type, source_id = target, name = name, description = description })
            if not result then image_fail() end
            print(GREEN .. "Image published" .. RESET)
            print(json.encode(result))
        elseif action == "visibility" then
            if not Un.image_set_visibility(target, visibility_mode) then image_fail() end
            print(GREEN .. "Visibility set to " .. visibility_mode .. RESET)
        elseif action == "spawn" then
            local result = Un.image_spawn(target, { name = name, ports = ports })
            if not result then image_fail() end
            print(GREEN .. "Service spawned from image" .. RESET)
            print(json.encode(result))
        elseif action == "clone" then
            local result = Un.image_clone(target, { name = name })
            if not result then image_fail() end
            print(GREEN .. "Image cloned" .. RESET)
            print(json.encode(result))
        elseif action == "grant" or action == "revoke" or action == "transfer" then
            if not key_arg or key_arg == "" then
                io.stderr:write(RED .. "Error: --" .. action .. " requires ID KEY" .. RESET .. "\n")
                os.exit(1)
            end
            local result
            if action == "grant" then
                result = Un.image_grant_access(target, key_arg)
            elseif action == "revoke" then
                result = Un.image_revoke_access(target, key_arg)
            else
                result = Un.image_transfer(target, key_arg)
            end
            if not result then
                io.stderr:write(RED .. "Error: " .. Un.last_error() .. RESET .. "\n")
                os.exit(1)
            end
            if action == "grant" then
                print(GREEN .. "Image " .. target .. " access granted to " .. key_arg .. RESET)
            elseif action == "revoke" then
                print(GREEN .. "Image " .. target .. " access revoked from " .. key_arg .. RESET)
            else
                print(GREEN .. "Image " .. target .. " transferred to " .. key_arg .. RESET)
            end
        elseif action == "trusted" then
            local result = Un.image_list_trusted(target)
            if not result then
                io.stderr:write(RED .. "Error: " .. Un.last_error() .. RESET .. "\n")
                os.exit(1)
            end
            local keys = result
            if type(result) == "table" and (result.trusted_keys or result.trusted) then
                keys = result.trusted_keys or result.trusted
            elseif type(result) == "table" and #result == 0 then
                keys = {}
            end
            if type(keys) ~= "table" or #keys == 0 then
                print("No trusted API keys.")
            else
                for _, k in ipairs(keys) do
                    if type(k) == "table" then
                        print(k.api_key or k.trusted_api_key or json.encode(k))
                    else
                        print(tostring(k))
                    end
                end
            end
        else
            print("Usage: lua un.lua image --list|--owned|--shared|--public|--info ID|--delete ID|--lock ID|--unlock ID")
            print("       lua un.lua image --publish ID --source-type TYPE [--name NAME] [--description TEXT]")
            print("       lua un.lua image --visibility ID MODE|--spawn ID|--clone ID")
            print("       lua un.lua image --grant ID KEY|--revoke ID KEY|--trusted ID|--transfer ID KEY")
        end
    elseif cmd == "-s" then
        -- Inline code execution
        local lang = args[2]
        local code = args[3]
        if not lang or not code then
            io.stderr:write(RED .. "Error: -s requires language and code" .. RESET .. "\n")
            os.exit(1)
        end
        local result = Un.execute(lang, code, { os = target_os, return_artifact = exec_opts.return_artifact, input_files = exec_opts.input_files })
        finish_execute(result, exec_opts)
    elseif cmd == "--help" or cmd == "-h" then
        print("Usage: lua un.lua [options] <source_file>")
        print("       lua un.lua -s <language> '<code>'")
        print("       lua un.lua session [options]")
        print("       lua un.lua service [options]")
        print("       lua un.lua snapshot [options]")
        print("       lua un.lua image [options]")
        print("       lua un.lua languages [--json]")
        print("       lua un.lua key [--buy-credit]          (buy credit)")
        print("       lua un.lua key --rotate [--otp CODE]")
        print("")
        print("Global options:")
        print("  --os OS       Target OS: linux (default) or freebsd (execute, session, service)")
        print("  -a, --artifacts   Return compiled artifacts (execute)")
        print("  -o, --output DIR  Save artifacts to DIR (implies -a)")
        print("  --account N   Use account N from accounts.csv")
        print("")
        print("Service options:")
        print("  --add-domain ID             Add custom domains (requires --domains)")
        print("  --remove-domain ID          Remove custom domains (requires --domains)")
        print("  --set-domains ID            Replace all custom domains (requires --domains)")
        print("  --domains DOMAINS           Custom domains (comma-separated)")
        print("  --logs ID                   Get all service logs")
        print("  --tail ID                   Get last 9000 lines of service logs")
        print("  --dump-bootstrap ID [FILE]  Dump bootstrap script from service")
        print("  --dump-file FILE            Output file path for --dump-bootstrap")
        print("  --show-freeze-page ID       Show freeze page when service is frozen")
        print("  --no-show-freeze-page ID    Hide freeze page when service is frozen")
        print("  --auto-unfreeze ID          Enable auto-unfreeze on HTTP request")
        print("  --no-auto-unfreeze ID       Disable auto-unfreeze on HTTP request")
        print("  --set-unfreeze-on-demand ID true|false  Set unfreeze_on_demand for service")
        print("  --fork ID                   Fork a service into a new service (--name, --ports, -v, -n, --no-start, --json)")
        print("  --no-start                  Create forked service without starting it (with --fork)")
        print("  --cron ID                   Show cron schedule and entries")
        print("  --cron-set ID \"SCHEDULE\" \"COMMAND\"  Replace entries with one schedule + command")
        print("  --cron-sync ID              Sync cron entries from /etc/crontabs/root")
        print("  --cron-clear ID             Remove all cron entries")
        print("  --max-unattended N          Max unattended runs 1-100 (--cron-set/--cron-sync)")
        print("  --json                      Output raw JSON response (with --fork/--cron*)")
        print("")
        print("Image options:")
        print("  --list               List all images")
        print("  --owned              List images owned by this key")
        print("  --shared             List images shared with this key")
        print("  --public             List public images")
        print("  --info ID            Get image details")
        print("  --delete ID          Delete image")
        print("  --lock ID            Lock image")
        print("  --unlock ID          Unlock image")
        print("  --publish ID         Publish from service/snapshot (needs --source-type)")
        print("  --source-type TYPE   Source type (service or snapshot)")
        print("  --description TEXT   Description for published image")
        print("  --visibility ID MODE Set visibility (private|unlisted|public)")
        print("  --spawn ID           Spawn service from image")
        print("  --clone ID           Clone image")
        print("  --name NAME          Name for spawned service or cloned image")
        print("  --ports PORTS        Ports for spawned service")
        print("  --grant ID KEY       Grant an API key access to an image")
        print("  --revoke ID KEY      Revoke an API key's access to an image")
        print("  --trusted ID         List API keys with access to an image")
        print("  --transfer ID KEY    Transfer image ownership to another API key")
    else
        -- Assume it's a file to execute
        run_file(cmd, target_os, exec_opts)
    end
end

return Un
