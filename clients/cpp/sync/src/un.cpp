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


// UN CLI and Library - C++ Implementation (using curl subprocess for simplicity)
// Compile: g++ -o un_cpp un.cpp -std=c++17
//
// Library Usage (C++):
//   std::string execute(const std::string& language, const std::string& code,
//                      const std::string& public_key, const std::string& secret_key)
//   std::string execute_async(const std::string& language, const std::string& code,
//                            const std::string& public_key, const std::string& secret_key)
//   std::string get_job(const std::string& job_id,
//                      const std::string& public_key, const std::string& secret_key)
//   std::string wait_for_job(const std::string& job_id,
//                           const std::string& public_key, const std::string& secret_key)
//   std::string cancel_job(const std::string& job_id,
//                         const std::string& public_key, const std::string& secret_key)
//   std::string list_jobs(const std::string& public_key, const std::string& secret_key)
//   std::string get_languages(const std::string& public_key, const std::string& secret_key)
//   std::string detect_language(const std::string& filename)
//
// CLI Usage:
//   un_cpp script.py
//   un_cpp -e KEY=VALUE -f data.txt script.py
//   un_cpp session --list
//   un_cpp service --name web --ports 8080

#include <iostream>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>
#include <map>
#include <cstdlib>
#include <ctime>
#include <cstdint>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>
#include <fcntl.h>
#include <cctype>
#include <iterator>
#include <cerrno>
#include <cstdio>
#include <cstring>
#include <chrono>

using namespace std;

// API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com, no trailing slash)
static string resolve_api_base() {
    const char* env = getenv("UNSANDBOX_API_URL");
    string base = (env && *env) ? env : "https://api.unsandbox.com";
    while (!base.empty() && base.back() == '/') base.pop_back();
    return base;
}
const string API_BASE = resolve_api_base();
// Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash)
static string resolve_portal_base() {
    const char* env = getenv("UNSANDBOX_PORTAL_URL");
    string base = (env && *env) ? env : "https://unsandbox.com";
    while (!base.empty() && base.back() == '/') base.pop_back();
    return base;
}
const string PORTAL_BASE = resolve_portal_base();
const int LANGUAGES_CACHE_TTL = 3600;  // 1 hour in seconds

// Target OS (--os): validates a name case-insensitively into its canonical
// form, "linux" or "freebsd". Returns false with err set for anything else.
bool normalize_os(const string& value, string& out, string& err) {
    string lower;
    for (char c : value) lower += (char)tolower((unsigned char)c);
    if (lower == "linux" || lower == "freebsd") {
        out = lower;
        return true;
    }
    if (value.empty()) err = "--os requires a value: linux or freebsd";
    else err = "invalid --os '" + value + "' (expected linux or freebsd)";
    return false;
}

// CLI --os value, already normalized ("" = flag not given, field omitted).
static string TARGET_OS;

// JSON fragment ",\"os\":\"...\"" for a request body, "" when os is empty.
// Returns false with err set when os is not linux or freebsd.
bool os_json_field(const string& os, string& field, string& err) {
    field.clear();
    if (os.empty()) return true;
    string normalized;
    if (!normalize_os(os, normalized, err)) return false;
    field = ",\"os\":\"" + normalized + "\"";
    return true;
}
const string BLUE = "\033[34m";
const string RED = "\033[31m";
const string GREEN = "\033[32m";
const string YELLOW = "\033[33m";
const string RESET = "\033[0m";

map<string, string> lang_map = {
    {".py", "python"}, {".js", "javascript"}, {".mjs", "javascript"}, {".cjs", "javascript"},
    {".ts", "typescript"}, {".rb", "ruby"}, {".php", "php"}, {".pl", "perl"}, {".pm", "perl"},
    {".raku", "raku"}, {".rakumod", "raku"}, {".p6", "raku"}, {".pl6", "raku"},
    {".sh", "bash"}, {".bash", "bash"}, {".r", "r"}, {".R", "r"}, {".lua", "lua"},
    {".go", "go"}, {".rs", "rust"}, {".c", "c"},
    {".cpp", "cpp"}, {".cc", "cpp"}, {".cxx", "cpp"}, {".java", "java"},
    {".kt", "kotlin"}, {".kts", "kotlin"}, {".m", "objc"}, {".cs", "csharp"},
    {".fs", "fsharp"}, {".fsx", "fsharp"}, {".hs", "haskell"}, {".ml", "ocaml"},
    {".clj", "clojure"}, {".scm", "scheme"}, {".ss", "scheme"}, {".erl", "erlang"},
    {".ex", "elixir"}, {".exs", "elixir"}, {".jl", "julia"}, {".d", "d"},
    {".nim", "nim"}, {".zig", "zig"}, {".v", "v"}, {".cr", "crystal"},
    {".dart", "dart"}, {".groovy", "groovy"},
    {".f", "fortran"}, {".f90", "fortran"}, {".f95", "fortran"}, {".f03", "fortran"}, {".f08", "fortran"},
    {".lisp", "commonlisp"}, {".cl", "commonlisp"}, {".lsp", "lumbda"},
    {".cob", "cobol"}, {".cbl", "cobol"}, {".tcl", "tcl"}, {".awk", "awk"},
    {".pro", "prolog"}, {".p", "prolog"},
    {".4th", "forth"}, {".forth", "forth"}, {".fth", "forth"}, {".ps1", "powershell"}
};

string detect_language(const string& filename) {
    // Compound extensions first: our single-extension lookup would see .ts / .cs.
    auto ends_with = [&](const string& suf) {
        return filename.size() >= suf.size() &&
               filename.compare(filename.size() - suf.size(), suf.size(), suf) == 0;
    };
    if (ends_with(".deno.ts")) return "deno";
    if (ends_with(".dotnet.cs")) return "dotnet";
    size_t dot = filename.rfind('.');
    if (dot == string::npos) return "";
    string ext = filename.substr(dot);
    return (lang_map.count(ext)) ? lang_map[ext] : "";
}

string read_file(const string& filename) {
    ifstream f(filename);
    stringstream buf;
    buf << f.rdbuf();
    return buf.str();
}

// Read a whole regular file without following a symlink at path
// (O_NOFOLLOW). Returns false when it is missing, a symlink or not a file.
static bool read_file_nofollow(const string& path, string& out) {
    int fd = open(path.c_str(), O_RDONLY | O_NOFOLLOW | O_CLOEXEC);
    if (fd < 0) return false;
    struct stat st;
    if (fstat(fd, &st) != 0 || !S_ISREG(st.st_mode)) {
        close(fd);
        return false;
    }
    out.clear();
    char buf[8192];
    for (;;) {
        ssize_t n = read(fd, buf, sizeof(buf));
        if (n < 0) {
            if (errno == EINTR) continue;
            close(fd);
            return false;
        }
        if (n == 0) break;
        out.append(buf, static_cast<size_t>(n));
    }
    close(fd);
    return true;
}

// Load a row from an accounts.csv file (format: public_key,secret_key per line).
// Lines starting with '#' and blank lines are skipped. Returns the Nth data row.
pair<string,string> loadAccountsCSV(const string& path, int index) {
    string csv_content;
    if (!read_file_nofollow(path, csv_content)) return {"", ""};
    istringstream f(csv_content);
    string line;
    int row = 0;
    while (getline(f, line)) {
        // Trim trailing carriage return
        if (!line.empty() && line.back() == '\r') line.pop_back();
        if (line.empty() || line[0] == '#') continue;
        if (row == index) {
            size_t comma = line.find(',');
            if (comma == string::npos) return {"", ""};
            // Extra columns (e.g. a label) follow the secret; stop at the next comma.
            size_t end = line.find(',', comma + 1);
            return {line.substr(0, comma), line.substr(comma + 1, end == string::npos ? string::npos : end - comma - 1)};
        }
        row++;
    }
    return {"", ""};
}

// Quote a value for a POSIX shell: wrap it in single quotes, '\'' for each
// quote inside. Our request bodies go to curl through the shell; unquoted,
// a ' in code or env would change the bytes sent but not the bytes signed.
string shell_quote(const string& s) {
    string out = "'";
    for (char c : s) {
        if (c == '\'') out += "'\\''";
        else out += c;
    }
    out += "'";
    return out;
}

string escape_json(const string& s) {
    ostringstream o;
    for (char c : s) {
        switch (c) {
            case '"': o << "\\\""; break;
            case '\\': o << "\\\\"; break;
            case '\n': o << "\\n"; break;
            case '\r': o << "\\r"; break;
            case '\t': o << "\\t"; break;
            case '\b': o << "\\b"; break;
            case '\f': o << "\\f"; break;
            default:
                if ((unsigned char)c < 0x20 || c == 0x7f) {
                    char esc[8];
                    snprintf(esc, sizeof(esc), "\\u%04x", (unsigned)(unsigned char)c);
                    o << esc;
                } else {
                    o << c;
                }
                break;
        }
    }
    return o.str();
}

// Reject resource IDs that could change our URL path or query. Only
// [A-Za-z0-9._-] is allowed, max 256 chars, no "..". IDs are spliced into signed paths.
static bool safe_path_id(const string& id) {
    if (id.empty() || id.size() > 256) return false;
    if (id.find("..") != string::npos) return false;
    for (unsigned char c : id) {
        bool ok = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
                  || c == '.' || c == '_' || c == '-';
        if (!ok) return false;
    }
    return true;
}

// CLI guard: exit with an error instead of splicing a bad ID into a URL path.
static void require_path_id(const string& id) {
    if (!safe_path_id(id)) {
        cerr << "\033[31mError: invalid resource ID (allowed: A-Z a-z 0-9 . _ -, max 256, no '..')\033[0m" << endl;
        exit(1);
    }
}

static string invalid_arg_json(const string& msg) {
    return "{\"error\":\"" + escape_json(msg) + "\"}";
}

// Parse a comma-separated port list ("80,443") into a JSON int array
// ("[80,443]"). Every token must be all digits within 1..65535.
static bool ports_json_array(const string& ports, string& out, string& err) {
    string arr = "[";
    size_t start = 0;
    bool first = true;
    while (true) {
        size_t comma = ports.find(',', start);
        string tok = ports.substr(start, comma == string::npos ? string::npos : comma - start);
        while (!tok.empty() && (tok.front() == ' ' || tok.front() == '\t')) tok.erase(0, 1);
        while (!tok.empty() && (tok.back() == ' ' || tok.back() == '\t')) tok.pop_back();
        if (tok.empty() || tok.size() > 5) { err = "invalid port: '" + tok + "'"; return false; }
        for (unsigned char c : tok) {
            if (!isdigit(c)) { err = "invalid port: '" + tok + "'"; return false; }
        }
        long v = strtol(tok.c_str(), nullptr, 10);
        if (v < 1 || v > 65535) { err = "port out of range (1-65535): " + tok; return false; }
        if (!first) arr += ",";
        arr += to_string(v);
        first = false;
        if (comma == string::npos) break;
        start = comma + 1;
    }
    out = arr + "]";
    return true;
}

// Comma-separated custom domains ("a.com, b.com") as a JSON string array
// (["a.com","b.com"]); empty tokens are skipped.
static string domains_json_array(const string& domains) {
    string arr = "[";
    size_t start = 0;
    bool first = true;
    while (start <= domains.size()) {
        size_t comma = domains.find(',', start);
        string tok = domains.substr(start, comma == string::npos ? string::npos : comma - start);
        while (!tok.empty() && isspace((unsigned char)tok.front())) tok.erase(0, 1);
        while (!tok.empty() && isspace((unsigned char)tok.back())) tok.pop_back();
        if (!tok.empty()) {
            if (!first) arr += ",";
            arr += "\"" + escape_json(tok) + "\"";
            first = false;
        }
        if (comma == string::npos) break;
        start = comma + 1;
    }
    return arr + "]";
}

// Base64 encoding
static const char b64_table[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

string base64_encode(const string& input) {
    string output;
    int val = 0, valb = -6;
    for (unsigned char c : input) {
        val = (val << 8) + c;
        valb += 8;
        while (valb >= 0) {
            output.push_back(b64_table[(val >> valb) & 0x3F]);
            valb -= 6;
        }
    }
    if (valb > -6) output.push_back(b64_table[((val << 8) >> (valb + 8)) & 0x3F]);
    while (output.size() % 4) output.push_back('=');
    return output;
}

// Minimal JSON scan: string value of the first "key": "..." in body ("" if absent).
static string json_scan_string(const string& body, const string& key) {
    string needle = "\"" + key + "\"";
    size_t pos = body.find(needle);
    while (pos != string::npos) {
        size_t i = pos + needle.size();
        while (i < body.size() && isspace((unsigned char)body[i])) i++;
        if (i < body.size() && body[i] == ':') {
            i++;
            while (i < body.size() && isspace((unsigned char)body[i])) i++;
            if (i < body.size() && body[i] == '"') {
                string out;
                for (i++; i < body.size() && body[i] != '"'; i++) {
                    if (body[i] == '\\' && i + 1 < body.size()) {
                        char e = body[++i];
                        out += (e == 'n') ? '\n' : (e == 't') ? '\t' : e;
                    } else {
                        out += body[i];
                    }
                }
                return out;
            }
            return "";
        }
        pos = body.find(needle, pos + 1);
    }
    return "";
}

// Minimal JSON scan: integer value of "key": N (0 if absent / not a number).
static long long json_scan_number(const string& body, const string& key) {
    string needle = "\"" + key + "\"";
    size_t pos = body.find(needle);
    if (pos == string::npos) return 0;
    size_t i = pos + needle.size();
    while (i < body.size() && isspace((unsigned char)body[i])) i++;
    if (i >= body.size() || body[i] != ':') return 0;
    i++;
    while (i < body.size() && isspace((unsigned char)body[i])) i++;
    return atoll(body.c_str() + i);
}

// Base64 decode (standard alphabet). Whitespace is skipped, '=' ends our
// input. Returns false on any other non-alphabet byte.
static bool base64_decode(const string& in, string& out) {
    out.clear();
    int val = 0, valb = -8;
    for (unsigned char c : in) {
        if (c == '=') break;
        if (isspace(c)) continue;
        int d;
        if (c >= 'A' && c <= 'Z') d = c - 'A';
        else if (c >= 'a' && c <= 'z') d = c - 'a' + 26;
        else if (c >= '0' && c <= '9') d = c - '0' + 52;
        else if (c == '+') d = 62;
        else if (c == '/') d = 63;
        else return false;
        val = (val << 6) + d;
        valb += 6;
        if (valb >= 0) {
            out.push_back(char((val >> valb) & 0xFF));
            valb -= 8;
        }
    }
    return true;
}

// Decode a JSON string literal starting at body[i] == '"'. Handles all
// escapes including \uXXXX (with surrogate pairs) into UTF-8. On success
// sets out, advances i past our closing quote and returns true.
static bool json_decode_string_at(const string& body, size_t& i, string& out) {
    if (i >= body.size() || body[i] != '"') return false;
    out.clear();
    auto hex4 = [&](size_t p, unsigned& v) -> bool {
        if (p + 4 > body.size()) return false;
        v = 0;
        for (size_t k = p; k < p + 4; k++) {
            char h = body[k];
            v <<= 4;
            if (h >= '0' && h <= '9') v |= h - '0';
            else if (h >= 'a' && h <= 'f') v |= h - 'a' + 10;
            else if (h >= 'A' && h <= 'F') v |= h - 'A' + 10;
            else return false;
        }
        return true;
    };
    for (i++; i < body.size(); i++) {
        char c = body[i];
        if (c == '"') { i++; return true; }
        if (c != '\\') { out += c; continue; }
        if (++i >= body.size()) return false;
        char e = body[i];
        switch (e) {
            case 'n': out += '\n'; break;
            case 't': out += '\t'; break;
            case 'r': out += '\r'; break;
            case 'b': out += '\b'; break;
            case 'f': out += '\f'; break;
            case 'u': {
                unsigned cp;
                if (!hex4(i + 1, cp)) return false;
                i += 4;
                if (cp >= 0xD800 && cp <= 0xDBFF && i + 6 < body.size() &&
                    body[i + 1] == '\\' && body[i + 2] == 'u') {
                    unsigned lo;
                    if (hex4(i + 3, lo) && lo >= 0xDC00 && lo <= 0xDFFF) {
                        cp = 0x10000 + ((cp - 0xD800) << 10) + (lo - 0xDC00);
                        i += 6;
                    }
                }
                if (cp < 0x80) out += char(cp);
                else if (cp < 0x800) { out += char(0xC0 | (cp >> 6)); out += char(0x80 | (cp & 0x3F)); }
                else if (cp < 0x10000) { out += char(0xE0 | (cp >> 12)); out += char(0x80 | ((cp >> 6) & 0x3F)); out += char(0x80 | (cp & 0x3F)); }
                else { out += char(0xF0 | (cp >> 18)); out += char(0x80 | ((cp >> 12) & 0x3F)); out += char(0x80 | ((cp >> 6) & 0x3F)); out += char(0x80 | (cp & 0x3F)); }
                break;
            }
            default: out += e; break;  // \" \\ \/
        }
    }
    return false;
}

// Split our top-level "artifacts":[{...},{...}] array into raw object texts.
// Strings are skipped while tracking depth so braces inside values are safe.
static vector<string> json_scan_object_array(const string& body, const string& key) {
    vector<string> objs;
    string needle = "\"" + key + "\"";
    size_t pos = body.find(needle);
    if (pos == string::npos) return objs;
    size_t i = pos + needle.size();
    while (i < body.size() && isspace((unsigned char)body[i])) i++;
    if (i >= body.size() || body[i] != ':') return objs;
    i++;
    while (i < body.size() && isspace((unsigned char)body[i])) i++;
    if (i >= body.size() || body[i] != '[') return objs;
    i++;
    int depth = 0;
    size_t start = 0;
    while (i < body.size()) {
        char c = body[i];
        if (c == '"') {
            string skip;
            if (!json_decode_string_at(body, i, skip)) break;
            continue;
        }
        if (c == '{' || c == '[') {
            if (depth == 0 && c == '{') start = i;
            depth++;
        } else if (c == '}' || c == ']') {
            if (depth == 0) break;  // end of our array
            depth--;
            if (depth == 0 && c == '}') objs.push_back(body.substr(start, i - start + 1));
        }
        i++;
    }
    return objs;
}

// String value of a top-level key inside one JSON object text. Returns
// false when absent or not a string.
static bool json_object_string(const string& obj, const string& key, string& out) {
    int depth = 0;
    size_t i = 0;
    while (i < obj.size()) {
        char c = obj[i];
        if (c == '"') {
            string s;
            if (!json_decode_string_at(obj, i, s)) return false;
            if (depth == 1 && s == key) {
                size_t j = i;
                while (j < obj.size() && isspace((unsigned char)obj[j])) j++;
                if (j < obj.size() && obj[j] == ':') {
                    j++;
                    while (j < obj.size() && isspace((unsigned char)obj[j])) j++;
                    if (j < obj.size() && obj[j] == '"') return json_decode_string_at(obj, j, out);
                    return false;
                }
            }
            continue;
        }
        if (c == '{' || c == '[') depth++;
        else if (c == '}' || c == ']') depth--;
        i++;
    }
    return false;
}

// Strict basename check for a server-supplied artifact filename: non-empty,
// at most 255 bytes, not "." or "..", no leading '-', no '/' or '\\', and no
// control bytes (< 0x20) or DEL (0x7F).
static bool is_safe_artifact_filename(const string& name) {
    if (name.empty() || name.size() > 255) return false;
    if (name == "." || name == ".." || name[0] == '-') return false;
    for (unsigned char c : name) {
        if (c < 0x20 || c == 0x7F || c == '/' || c == '\\') return false;
    }
    return true;
}

// Write execute-response artifacts into out_dir ("." if empty; created 0700
// if missing). Unsafe names are skipped, a symlink at our target is refused,
// and each file goes to a mkstemp (O_EXCL) temp in our same directory, is
// fchmod 0700 + fsync'd, then renamed into place. Returns our failure count.
static int save_artifacts(const string& response, const string& out_dir) {
    vector<string> objs = json_scan_object_array(response, "artifacts");
    if (objs.empty()) return 0;
    string dir = out_dir.empty() ? string(".") : out_dir;
    struct stat st;
    if (stat(dir.c_str(), &st) != 0) {
        if (mkdir(dir.c_str(), 0700) != 0) {
            cerr << "\033[31mError: cannot create artifact directory " << dir << ": " << strerror(errno) << "\033[0m" << endl;
            return (int)objs.size();
        }
    } else if (!S_ISDIR(st.st_mode)) {
        cerr << "\033[31mError: artifact output path is not a directory: " << dir << "\033[0m" << endl;
        return (int)objs.size();
    }

    int failures = 0;
    for (const string& obj : objs) {
        string filename, encoded, data;
        if (!json_object_string(obj, "filename", filename) || !is_safe_artifact_filename(filename)) {
            cerr << "Warning: skipping artifact with unsafe filename '" << escape_json(filename) << "'" << endl;
            failures++;
            continue;
        }
        if (!json_object_string(obj, "content_base64", encoded) &&
            !json_object_string(obj, "content", encoded)) {
            cerr << "Warning: skipping artifact " << filename << " with no content" << endl;
            failures++;
            continue;
        }
        if (!base64_decode(encoded, data)) {
            cerr << "Warning: skipping artifact " << filename << ": invalid base64" << endl;
            failures++;
            continue;
        }

        string target = dir + "/" + filename;
        struct stat lst;
        if (lstat(target.c_str(), &lst) == 0 && S_ISLNK(lst.st_mode)) {
            cerr << "\033[31mError: refusing to write artifact through symlink: " << target << "\033[0m" << endl;
            failures++;
            continue;
        }
        string tmpl = dir + "/.un-artifact.XXXXXX";
        vector<char> tmp_path(tmpl.begin(), tmpl.end());
        tmp_path.push_back('\0');
        int fd = mkstemp(tmp_path.data());  // O_CREAT|O_EXCL: never follows a symlink
        if (fd < 0) {
            cerr << "\033[31mError: could not create temp file for artifact " << target << ": " << strerror(errno) << "\033[0m" << endl;
            failures++;
            continue;
        }
        bool ok = true;
        size_t written = 0;
        while (ok && written < data.size()) {
            ssize_t n = write(fd, data.data() + written, data.size() - written);
            if (n < 0) {
                if (errno == EINTR) continue;
                ok = false;
            } else {
                written += (size_t)n;
            }
        }
        if (ok && fchmod(fd, 0700) != 0) ok = false;
        if (ok && fsync(fd) != 0) ok = false;
        if (close(fd) != 0) ok = false;
        if (ok && rename(tmp_path.data(), target.c_str()) != 0) ok = false;
        if (!ok) {
            cerr << "\033[31mError: could not write artifact " << target << ": " << strerror(errno) << "\033[0m" << endl;
            unlink(tmp_path.data());
            failures++;
            continue;
        }
        cerr << "Saved: " << target << endl;
    }
    return failures;
}

// buy_credit_url, else fund.card_url, else topup_url ("" if none).
static string scan_buy_credit_url(const string& body) {
    string buy_url = json_scan_string(body, "buy_credit_url");
    if (buy_url.empty()) buy_url = json_scan_string(body, "card_url");  // fund.card_url
    if (buy_url.empty()) buy_url = json_scan_string(body, "topup_url");
    return buy_url;
}

// HTTP 403 whose body says credit is required (credit_required, out_of_credit,
// payment_required, insufficient_credit, or a buy-credit URL is present).
static bool is_credit_403(int status, const string& body) {
    if (status != 403) return false;
    string error = json_scan_string(body, "error");
    if (error == "credit_required" || error == "out_of_credit" ||
        error == "payment_required" || error == "insufficient_credit") return true;
    return !scan_buy_credit_url(body).empty();
}

// 402, 429, or a credit-required 403.
static bool is_payment_rate_status(int status, const string& body) {
    return status == 402 || status == 429 || is_credit_403(status, body);
}

// Print a structured 402 / 429 / credit-403 error to stderr (mirrors C print_http_error).
// retry_after_header is the Retry-After response header value in seconds (0 if unknown).
void print_payment_rate_error(int status, const string& body, long long retry_after_header = 0) {
    if (!is_payment_rate_status(status, body)) return;
    string error = json_scan_string(body, "error");
    string message = json_scan_string(body, "message");
    string buy_url = scan_buy_credit_url(body);

    if (status == 402 || status == 403) {
        string code = status == 402 ? "402" : "403";
        if (error == "out_of_credit") cerr << "Error: Out of credit (HTTP " << code << ")" << endl;
        else if (status == 402 && error == "deep_freeze") cerr << "Error: Account in deep freeze (HTTP 402)" << endl;
        else if (status == 403) cerr << "Error: Credit required (HTTP 403)" << endl;
        else cerr << "Error: Payment required (HTTP 402)" << endl;
        if (!message.empty()) cerr << "  " << message << endl;
        else if (!error.empty()) cerr << "  " << error << endl;
    } else {
        if (!message.empty()) cerr << "Error: Rate limit exceeded (HTTP 429): " << message << endl;
        else if (!error.empty()) cerr << "Error: Rate limit exceeded (HTTP 429): " << error << endl;
        else cerr << "Error: Too many requests (HTTP 429). Please wait and try again." << endl;
        long long retry_after = retry_after_header;
        if (retry_after <= 0) retry_after = json_scan_number(body, "retry_after_s");
        if (retry_after <= 0) retry_after = json_scan_number(body, "retry_after");
        if (retry_after > 0) cerr << "  Retry after " << retry_after << " seconds." << endl;
    }
    if (!buy_url.empty()) cerr << "  Buy credit: " << buy_url << endl;
}

// Marker appended (via curl -w) by curl_capture so it can see the HTTP status.
static const string UN_STATUS_MARKER = "\n__UN_STATUS__";

struct CurlCapture {
    string body;
    int status = 0;               // 0 = curl never got an HTTP response
    long long retry_after = 0;    // Retry-After header in seconds (0 if absent)
};

// Fresh 0700 temp dir via mkdtemp(3) ("" on failure). Our caller removes it.
static string make_private_dir() {
    const char* tmp = getenv("TMPDIR");
    string tmpl = string(tmp && *tmp ? tmp : "/tmp") + "/un-cpp.XXXXXX";
    vector<char> buf(tmpl.begin(), tmpl.end());
    buf.push_back('\0');
    if (!mkdtemp(buf.data())) return "";
    return string(buf.data());
}

// Request bodies (JSON, .env vault secrets) must never reach curl's argv,
// where `ps aux` would show them. Callers splice body_arg(body) after
// --data-binary; that is an opaque token which curl_capture / exec_curl
// replace with @<file> just before running, where <file> is a 0600 file in
// a private 0700 mkdtemp dir that is removed before they return.
static map<unsigned long, string>& pending_bodies() {
    static map<unsigned long, string> bodies;
    return bodies;
}
static const string BODY_TOKEN_PREFIX = "\x1fUNBODY";
static const char BODY_TOKEN_END = '\x1f';

static unsigned long next_pending_id() {
    static unsigned long next_id = 0;
    return ++next_id;
}

static string body_arg(const string& body) {
    unsigned long id = next_pending_id();
    pending_bodies()[id] = body;
    return BODY_TOKEN_PREFIX + to_string(id) + BODY_TOKEN_END;
}

// Secret headers (sudo OTP / challenge) must not reach curl's argv either.
// config_arg(cfg) is an opaque token replaced with -K <0600 file> (a curl
// config file) the same way body_arg() tokens are materialized.
static const string CONF_TOKEN_PREFIX = "\x1fUNCONF";

static string config_arg(const string& config) {
    unsigned long id = next_pending_id();
    pending_bodies()[id] = config;
    return CONF_TOKEN_PREFIX + to_string(id) + BODY_TOKEN_END;
}

// Quote a value for a curl -K config file: "..." with \\ and \" escaped;
// every control char (< 0x20, 0x7f) is dropped so a value can never start a
// new config line or smuggle an escape.
static string curl_config_quote(const string& v) {
    string out = "\"";
    for (char c : v) {
        if ((unsigned char)c < 0x20 || c == 0x7f) continue;
        if (c == '\\' || c == '"') out += '\\';
        out += c;
    }
    out += "\"";
    return out;
}

// curl config text carrying X-Sudo-OTP (and X-Sudo-Challenge when known).
// Callers merge it with auth_headers_config() into ONE config_arg() token.
static string sudo_headers_config(const string& otp, const string& challenge) {
    string cfg = "header = " + curl_config_quote("X-Sudo-OTP: " + otp) + "\n";
    if (!challenge.empty()) {
        cfg += "header = " + curl_config_quote("X-Sudo-Challenge: " + challenge) + "\n";
    }
    return cfg;
}

// RAII guard: unlinks every registered file and removes the private dir.
// exit(3) skips destructors, so call cleanup() explicitly before exit().
struct TempFileGuard {
    string dir;
    vector<string> files;
    TempFileGuard() = default;
    TempFileGuard(const TempFileGuard&) = delete;
    TempFileGuard& operator=(const TempFileGuard&) = delete;
    ~TempFileGuard() { cleanup(); }
    void cleanup() {
        for (const auto& f : files) unlink(f.c_str());
        files.clear();
        if (!dir.empty()) rmdir(dir.c_str());
        dir.clear();
    }
};

// Create path exclusively (no symlink follow), mode 0600, and write data fully.
static bool write_private_file(const string& path, const string& data) {
    int fd = open(path.c_str(), O_CREAT | O_EXCL | O_WRONLY | O_NOFOLLOW | O_CLOEXEC, 0600);
    if (fd < 0) return false;
    const char* p = data.data();
    size_t left = data.size();
    while (left > 0) {
        ssize_t w = write(fd, p, left);
        if (w < 0) {
            if (errno == EINTR) continue;
            close(fd);
            return false;
        }
        p += w;
        left -= (size_t)w;
    }
    return close(fd) == 0;
}

// Replace every body_arg() token in cmd with @<0600 file>. Files are created
// in guard.dir (a fresh private dir is made if it is empty) and registered
// with guard for cleanup. Returns false on any failure.
static bool materialize_bodies(string& cmd, TempFileGuard& guard) {
    size_t pos;
    for (;;) {
        size_t body_pos = cmd.find(BODY_TOKEN_PREFIX);
        size_t conf_pos = cmd.find(CONF_TOKEN_PREFIX);
        bool is_conf = conf_pos != string::npos && (body_pos == string::npos || conf_pos < body_pos);
        pos = is_conf ? conf_pos : body_pos;
        if (pos == string::npos) break;
        size_t id_start = pos + (is_conf ? CONF_TOKEN_PREFIX.size() : BODY_TOKEN_PREFIX.size());
        size_t end = cmd.find(BODY_TOKEN_END, id_start);
        if (end == string::npos) return false;
        unsigned long id = strtoul(cmd.substr(id_start, end - id_start).c_str(), nullptr, 10);
        auto it = pending_bodies().find(id);
        if (it == pending_bodies().end()) return false;
        if (guard.dir.empty()) {
            guard.dir = make_private_dir();
            if (guard.dir.empty()) return false;
        }
        string path = guard.dir + (is_conf ? "/conf" : "/body") + to_string(id);
        if (!write_private_file(path, it->second)) {
            unlink(path.c_str());
            return false;
        }
        guard.files.push_back(path);
        pending_bodies().erase(it);
        cmd.replace(pos, end + 1 - pos, is_conf ? "-K " + shell_quote(path) : shell_quote("@" + path));
    }
    return true;
}

// Retry-After as delta-seconds from a curl -D header dump (0 if absent or an
// HTTP-date). Our last occurrence wins.
static long long parse_retry_after(const string& headers) {
    long long retry = 0;
    istringstream in(headers);
    string line;
    while (getline(in, line)) {
        size_t colon = line.find(':');
        if (colon == string::npos) continue;
        string name = line.substr(0, colon);
        for (auto& c : name) c = (char)tolower((unsigned char)c);
        if (name != "retry-after") continue;
        retry = atoll(line.c_str() + colon + 1);
    }
    return retry > 0 ? retry : 0;
}

// Run one plain curl invocation with --max-time, a status trailer (-w) and a
// header dump (-D) into a private 0700 mkdtemp dir that is removed before we
// return. HTTP 402 / 429 / credit-403 are reported (honoring Retry-After) and
// exit non-zero, unless report_and_exit is false (our caller handles them).
static CurlCapture curl_capture(const string& cmd, bool report_and_exit = true) {
    CurlCapture out;
    TempFileGuard guard;
    guard.dir = make_private_dir();
    if (guard.dir.empty()) {
        cerr << RED << "Error: cannot create a private temp directory" << RESET << endl;
        exit(1);
    }
    string hdr_file = guard.dir + "/headers";
    guard.files.push_back(hdr_file);
    string body_cmd = cmd;
    if (!materialize_bodies(body_cmd, guard)) {
        guard.cleanup();
        cerr << RED << "Error: cannot write request body to a private temp file" << RESET << endl;
        exit(1);
    }
    string run_cmd = body_cmd + " --connect-timeout 30 --max-time 120 -D " + shell_quote(hdr_file) +
                     " -w '\\n__UN_STATUS__%{http_code}'";
    FILE* pipe = popen(run_cmd.c_str(), "r");
    if (pipe) {
        char buffer[4096];
        size_t n;
        while ((n = fread(buffer, 1, sizeof(buffer), pipe)) > 0) out.body.append(buffer, n);
        pclose(pipe);
    }
    size_t m = out.body.rfind(UN_STATUS_MARKER);
    if (m != string::npos) {
        out.status = atoi(out.body.c_str() + m + UN_STATUS_MARKER.size());
        out.body.erase(m);
    }
    {
        ifstream hf(hdr_file, ios::binary);
        if (hf) {
            string headers((istreambuf_iterator<char>(hf)), istreambuf_iterator<char>());
            out.retry_after = parse_retry_after(headers);
        }
    }
    guard.cleanup();
    if (report_and_exit && is_payment_rate_status(out.status, out.body)) {
        print_payment_rate_error(out.status, out.body, out.retry_after);
        exit(1);
    }
    return out;
}

string exec_curl(const string& cmd) {
    // Capture status + headers for API curl calls that don't already set -w.
    bool track_status = cmd.rfind("curl ", 0) == 0 && cmd.find(" -w ") == string::npos;
    string result;
    int status = 200;
    if (track_status) {
        CurlCapture r = curl_capture(cmd);
        result = r.body;
        status = r.status;
    } else {
        TempFileGuard guard;
        string run_cmd = cmd;
        // Non-streaming API calls must never hang forever.
        if (run_cmd.rfind("curl ", 0) == 0 && run_cmd.find("--max-time") == string::npos &&
            run_cmd.find(" -N ") == string::npos) {
            run_cmd.insert(5, "--connect-timeout 30 --max-time 120 ");
        }
        if (!materialize_bodies(run_cmd, guard)) {
            guard.cleanup();
            cerr << RED << "Error: cannot write request body to a private temp file" << RESET << endl;
            exit(1);
        }
        FILE* pipe = popen(run_cmd.c_str(), "r");
        if (!pipe) return "";
        char buffer[4096];
        while (fgets(buffer, sizeof(buffer), pipe)) {
            result += buffer;
        }
        pclose(pipe);
    }

    // Check for timestamp authentication errors
    if (result.find("timestamp") != string::npos &&
        (result.find("401") != string::npos || result.find("expired") != string::npos || result.find("invalid") != string::npos)) {
        cerr << RED << "Error: Request timestamp expired (must be within 5 minutes of server time)" << RESET << endl;
        cerr << YELLOW << "Your computer's clock may have drifted." << RESET << endl;
        cerr << "Check your system time and sync with NTP if needed:" << endl;
        cerr << "  Linux:   sudo ntpdate -s time.nist.gov" << endl;
        cerr << "  macOS:   sudo sntp -sS time.apple.com" << endl;
        cerr << "  Windows: w32tm /resync" << endl;
        exit(1);
    }

    // Fail loudly on any non-2xx (status 0 = no HTTP response at all).
    if (status < 200 || status >= 300) {
        if (status == 0) {
            cerr << RED << "Error: request failed (no HTTP response from server)" << RESET << endl;
        } else {
            cerr << RED << "Error: HTTP " << status << RESET << endl;
        }
        if (!result.empty()) cerr << result << endl;
        exit(1);
    }

    return result;
}

// Defined below; used by the sudo OTP retry helpers.
static string auth_headers_config(const string& method, const string& path, const string& body, const string& public_key, const string& secret_key);
string build_auth_headers(const string& method, const string& path, const string& body, const string& public_key, const string& secret_key);

// Execute curl and get HTTP status code (402/429/credit-403 exit via curl_capture)
pair<string, int> exec_curl_with_status(const string& cmd) {
    CurlCapture r = curl_capture(cmd);
    return {r.body, r.status};
}

// Extract challenge_id from JSON response
string extract_challenge_id(const string& response) {
    size_t pos = response.find("\"challenge_id\":\"");
    if (pos == string::npos) return "";
    pos += 16; // Length of "challenge_id":"
    size_t end = response.find("\"", pos);
    if (end == string::npos) return "";
    return response.substr(pos, end - pos);
}

// Handle 428 sudo OTP challenge - prompts user for OTP and retries request
bool handle_sudo_challenge(const string& method, const string& path, const string& body,
                           const string& public_key, const string& secret_key, const string& response,
                           string* out_response = nullptr) {
    // Extract challenge_id from response
    string challenge_id = extract_challenge_id(response);

    // Never block on (or consume) piped stdin for an OTP: fail cleanly.
    if (!isatty(STDIN_FILENO)) {
        cerr << RED << "Error: Confirmation required but stdin is not a terminal; re-run interactively to enter the OTP" << RESET << endl;
        return false;
    }

    cerr << YELLOW << "Confirmation required. Check your email for a one-time code." << RESET << endl;
    cerr << "Enter OTP: ";

    string otp;
    if (!getline(cin, otp)) {
        cerr << RED << "Error: Failed to read OTP" << RESET << endl;
        return false;
    }

    // Trim whitespace
    while (!otp.empty() && (otp.back() == '\n' || otp.back() == '\r' || otp.back() == ' ')) {
        otp.pop_back();
    }
    while (!otp.empty() && (otp.front() == ' ')) {
        otp.erase(0, 1);
    }

    if (otp.empty()) {
        cerr << RED << "Error: Operation cancelled" << RESET << endl;
        return false;
    }

    // Retry the request with sudo headers
    // Auth + sudo headers go through ONE 0600 curl -K config file, never argv.
    string auth_headers = config_arg(auth_headers_config(method, path, body, public_key, secret_key) +
                                     sudo_headers_config(otp, challenge_id));

    string cmd;
    if (method == "DELETE") {
        cmd = "curl -s -X DELETE " + shell_quote(API_BASE + path) + " " + auth_headers;
    } else if (method == "POST") {
        cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
              "-H 'Content-Type: application/json' "
              + auth_headers + " "
              "--data-binary " + body_arg(body);
    } else {
        cmd = "curl -s -X " + method + " " + shell_quote(API_BASE + path) + " " + auth_headers;
    }

    auto [retry_response, status] = exec_curl_with_status(cmd);
    if (out_response) *out_response = retry_response;

    if (status >= 200 && status < 300) {
        cout << GREEN << "Operation completed successfully" << RESET << endl;
        return true;
    }

    // Extract error message if available
    size_t error_pos = retry_response.find("\"error\":\"");
    if (error_pos != string::npos) {
        error_pos += 9;
        size_t error_end = retry_response.find("\"", error_pos);
        if (error_end != string::npos) {
            cerr << RED << "Error: " << retry_response.substr(error_pos, error_end - error_pos) << RESET << endl;
        } else {
            cerr << RED << "Error: " << retry_response << RESET << endl;
        }
    } else {
        cerr << RED << "Error: HTTP " << status << RESET << endl;
        cerr << retry_response << endl;
    }
    return false;
}

// Execute a destructive operation that may require sudo OTP confirmation
bool exec_destructive_curl(const string& method, const string& path, const string& body,
                           const string& public_key, const string& secret_key, const string& success_msg,
                           string* out_response = nullptr) {
    string auth_headers = build_auth_headers(method, path, body, public_key, secret_key);

    string cmd;
    if (method == "DELETE") {
        cmd = "curl -s -X DELETE " + shell_quote(API_BASE + path) + " " + auth_headers;
    } else if (method == "POST" && !body.empty()) {
        cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
              "-H 'Content-Type: application/json' "
              + auth_headers + " "
              "--data-binary " + body_arg(body);
    } else if (method == "POST") {
        cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    } else {
        cmd = "curl -s -X " + method + " " + shell_quote(API_BASE + path) + " " + auth_headers;
    }

    auto [response, status] = exec_curl_with_status(cmd);
    if (out_response) *out_response = response;

    // Handle 428 sudo challenge
    if (status == 428) {
        return handle_sudo_challenge(method, path, body, public_key, secret_key, response, out_response);
    }

    if (status == 0) {
        cerr << RED << "Error: request failed (no HTTP response from server)" << RESET << endl;
        return false;
    }

    if (status >= 200 && status < 300) {
        if (!success_msg.empty()) {
            cout << GREEN << success_msg << RESET << endl;
        }
        return true;
    }

    if (status == 404) {
        cerr << RED << "Error: Not found" << RESET << endl;
    } else {
        cerr << RED << "Error: HTTP " << status << RESET << endl;
        if (!response.empty()) cerr << response << endl;
    }
    return false;
}

// Library form of exec_destructive_curl: handles 428 sudo OTP, returns our
// final response body on 2xx, and exits non-zero (error already on stderr)
// on any other status.
static string lib_destructive_curl(const string& method, const string& path, const string& body,
                                   const string& public_key, const string& secret_key) {
    string response;
    if (!exec_destructive_curl(method, path, body, public_key, secret_key, "", &response)) exit(1);
    return response;
}

// Self-contained SHA-256 (FIPS 180-4) for in-process HMAC. No external
// dependency, so the documented single-file compile line still works.
static const uint32_t SHA256_K[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
};

static inline uint32_t sha256_rotr(uint32_t x, unsigned n) {
    return (x >> n) | (x << (32 - n));
}

static string sha256_raw(const string& data) {
    uint32_t h[8] = {
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
        0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
    };

    string msg = data;
    uint64_t bit_len = static_cast<uint64_t>(data.size()) * 8;
    msg.push_back(static_cast<char>(0x80));
    while (msg.size() % 64 != 56) msg.push_back('\0');
    for (int i = 7; i >= 0; --i) msg.push_back(static_cast<char>((bit_len >> (i * 8)) & 0xff));

    for (size_t off = 0; off < msg.size(); off += 64) {
        uint32_t w[64];
        for (int i = 0; i < 16; ++i) {
            w[i] = (static_cast<uint32_t>(static_cast<unsigned char>(msg[off + i * 4])) << 24) |
                   (static_cast<uint32_t>(static_cast<unsigned char>(msg[off + i * 4 + 1])) << 16) |
                   (static_cast<uint32_t>(static_cast<unsigned char>(msg[off + i * 4 + 2])) << 8) |
                   static_cast<uint32_t>(static_cast<unsigned char>(msg[off + i * 4 + 3]));
        }
        for (int i = 16; i < 64; ++i) {
            uint32_t s0 = sha256_rotr(w[i - 15], 7) ^ sha256_rotr(w[i - 15], 18) ^ (w[i - 15] >> 3);
            uint32_t s1 = sha256_rotr(w[i - 2], 17) ^ sha256_rotr(w[i - 2], 19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16] + s0 + w[i - 7] + s1;
        }

        uint32_t a = h[0], b = h[1], c = h[2], d = h[3], e = h[4], f = h[5], g = h[6], hh = h[7];
        for (int i = 0; i < 64; ++i) {
            uint32_t S1 = sha256_rotr(e, 6) ^ sha256_rotr(e, 11) ^ sha256_rotr(e, 25);
            uint32_t ch = (e & f) ^ (~e & g);
            uint32_t t1 = hh + S1 + ch + SHA256_K[i] + w[i];
            uint32_t S0 = sha256_rotr(a, 2) ^ sha256_rotr(a, 13) ^ sha256_rotr(a, 22);
            uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
            uint32_t t2 = S0 + maj;
            hh = g; g = f; f = e; e = d + t1;
            d = c; c = b; b = a; a = t1 + t2;
        }
        h[0] += a; h[1] += b; h[2] += c; h[3] += d;
        h[4] += e; h[5] += f; h[6] += g; h[7] += hh;
    }

    string out;
    out.reserve(32);
    for (int i = 0; i < 8; ++i) {
        out.push_back(static_cast<char>((h[i] >> 24) & 0xff));
        out.push_back(static_cast<char>((h[i] >> 16) & 0xff));
        out.push_back(static_cast<char>((h[i] >> 8) & 0xff));
        out.push_back(static_cast<char>(h[i] & 0xff));
    }
    return out;
}

// HMAC-SHA256 (RFC 2104) computed in-process, returned as lowercase hex.
// Never shell out for this: a subprocess would expose secret_key in argv (ps)
// and interpolate message into a shell.
string compute_hmac(const string& secret_key, const string& message) {
    const size_t block_size = 64;
    string key = secret_key.size() > block_size ? sha256_raw(secret_key) : secret_key;
    key.resize(block_size, '\0');

    string ipad(block_size, '\0'), opad(block_size, '\0');
    for (size_t i = 0; i < block_size; ++i) {
        ipad[i] = static_cast<char>(static_cast<unsigned char>(key[i]) ^ 0x36);
        opad[i] = static_cast<char>(static_cast<unsigned char>(key[i]) ^ 0x5c);
    }

    string mac = sha256_raw(opad + sha256_raw(ipad + message));

    static const char hex_chars[] = "0123456789abcdef";
    string result;
    result.reserve(mac.size() * 2);
    for (unsigned char c : mac) {
        result.push_back(hex_chars[c >> 4]);
        result.push_back(hex_chars[c & 0x0f]);
    }
    return result;
}

string get_timestamp() {
    return to_string(time(nullptr));
}

// curl -K config text with Authorization / X-Timestamp / X-Signature.
// These are credentials: they must never appear on curl's argv (ps aux).
static string auth_headers_config(const string& method, const string& path, const string& body, const string& public_key, const string& secret_key) {
    if (secret_key.empty()) {
        // Legacy mode: use public_key as bearer token
        return "header = " + curl_config_quote("Authorization: Bearer " + public_key) + "\n";
    }

    // HMAC mode
    string timestamp = get_timestamp();
    // Server verifies against our path without its query string (conn.request_path)
    string message = timestamp + ":" + method + ":" + path.substr(0, path.find('?')) + ":" + body;
    string signature = compute_hmac(secret_key, message);

    return "header = " + curl_config_quote("Authorization: Bearer " + public_key) + "\n" +
           "header = " + curl_config_quote("X-Timestamp: " + timestamp) + "\n" +
           "header = " + curl_config_quote("X-Signature: " + signature) + "\n";
}

// Opaque config_arg() token (replaced with -K <0600 file> by exec_curl /
// curl_capture) carrying our auth headers.
string build_auth_headers(const string& method, const string& path, const string& body, const string& public_key, const string& secret_key) {
    return config_arg(auth_headers_config(method, path, body, public_key, secret_key));
}

string build_env_content(const vector<string>& envs, const string& env_file) {
    ostringstream parts;
    if (!env_file.empty()) {
        string content = read_file(env_file);
        // Trim trailing whitespace
        while (!content.empty() && (content.back() == '\n' || content.back() == '\r' || content.back() == ' ')) {
            content.pop_back();
        }
        parts << content;
    }
    for (const auto& e : envs) {
        if (e.find('=') != string::npos) {
            if (parts.str().length() > 0) parts << "\n";
            parts << e;
        }
    }
    return parts.str();
}

// "" when HOME is empty or unset: then there is no cache at all (never a
// shared or cwd-relative fallback another user could plant or clobber).
string get_languages_cache_path() {
    const char* home = getenv("HOME");
    if (!home || home[0] == '\0') return "";
    return string(home) + "/.unsandbox/languages.json";
}

static bool write_private_atomic(const string& path, const string& content, mode_t mode = 0600);

vector<string> load_languages_cache() {
    vector<string> empty;
    string cache_path = get_languages_cache_path();
    if (cache_path.empty()) return empty;

    struct stat st;
    if (lstat(cache_path.c_str(), &st) != 0 || !S_ISREG(st.st_mode)) {
        return empty;  // Missing, or a symlink / non-regular file
    }

    // Check if cache is fresh (< 1 hour old)
    time_t now = time(nullptr);
    if (now - st.st_mtime >= LANGUAGES_CACHE_TTL) {
        return empty;  // Cache expired
    }

    string content;
    if (!read_file_nofollow(cache_path, content) || content.empty()) {
        return empty;
    }

    // Parse languages from JSON {"languages": [...], "timestamp": ...}
    vector<string> languages;
    size_t pos = content.find("\"languages\":");
    if (pos == string::npos) return empty;

    pos = content.find('[', pos);
    if (pos == string::npos) return empty;
    pos++;

    while (pos < content.length()) {
        // Skip whitespace
        while (pos < content.length() && (content[pos] == ' ' || content[pos] == '\n' || content[pos] == '\t' || content[pos] == '\r')) pos++;
        if (pos >= content.length() || content[pos] == ']') break;
        if (content[pos] != '"') return empty;  // Malformed cache: never spin
        pos++;
        size_t end = content.find('"', pos);
        if (end == string::npos) return empty;  // Unclosed string: stop, don't loop
        languages.push_back(content.substr(pos, end - pos));
        pos = end + 1;
        // Skip comma
        while (pos < content.length() && (content[pos] == ',' || content[pos] == ' ' || content[pos] == '\n' || content[pos] == '\t')) pos++;
    }

    return languages;
}

void save_languages_cache(const vector<string>& languages) {
    string cache_path = get_languages_cache_path();
    if (cache_path.empty()) return;

    // Create our private directory if needed
    string dir = cache_path.substr(0, cache_path.rfind('/'));
    mkdir(dir.c_str(), 0700);

    ostringstream f;
    f << "{\"languages\":[";
    bool first = true;
    for (const auto& lang : languages) {
        // Language names never contain quotes, backslashes or control bytes;
        // skip anything that would corrupt our cache JSON.
        bool ok = !lang.empty();
        for (char c : lang) {
            if (c == '"' || c == '\\' || static_cast<unsigned char>(c) < 0x20) { ok = false; break; }
        }
        if (!ok) continue;
        if (!first) f << ",";
        first = false;
        f << "\"" << lang << "\"";
    }
    f << "],\"timestamp\":" << time(nullptr) << "}";
    // Atomic 0600 temp + rename; refuses a symlink at cache_path.
    write_private_atomic(cache_path, f.str());
}

string service_env_status(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/env";
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

bool service_env_set(const string& service_id, const string& env_content, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) { cerr << RED << "Error: invalid service_id" << RESET << endl; return false; }
    string path = "/services/" + service_id + "/env";
    // Auth headers go through a 0600 curl -K config file, never argv.
    string auth_headers = build_auth_headers("PUT", path, env_content, public_key, secret_key);

    string cmd = "curl -s -X PUT " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: text/plain' " + auth_headers +
                 " --data-binary " + body_arg(env_content);
    exec_curl(cmd);
    return true;
}

string service_env_export(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/env/export";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

bool service_env_delete(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) { cerr << RED << "Error: invalid service_id" << RESET << endl; return false; }
    string path = "/services/" + service_id + "/env";
    string auth_headers = build_auth_headers("DELETE", path, "", public_key, secret_key);
    string cmd = "curl -s -X DELETE " + shell_quote(API_BASE + path) + " " + auth_headers;
    exec_curl(cmd);
    return true;
}

void set_unfreeze_on_demand(const string& service_id, bool enabled, const string& public_key, const string& secret_key) {
    require_path_id(service_id);
    string path = "/services/" + service_id;
    string enabled_str = enabled ? "true" : "false";
    string body = "{\"unfreeze_on_demand\":" + enabled_str + "}";
    string auth_headers = build_auth_headers("PATCH", path, body, public_key, secret_key);
    string cmd = "curl -s -X PATCH " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " "
                 "--data-binary " + body_arg(body);
    exec_curl(cmd);
    cout << GREEN << "Service unfreeze_on_demand set to " << enabled_str << RESET << endl;
}

void set_show_freeze_page(const string& service_id, bool enabled, const string& public_key, const string& secret_key) {
    require_path_id(service_id);
    string path = "/services/" + service_id;
    string enabled_str = enabled ? "true" : "false";
    string body = "{\"show_freeze_page\":" + enabled_str + "}";
    string auth_headers = build_auth_headers("PATCH", path, body, public_key, secret_key);
    string cmd = "curl -s -X PATCH " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " "
                 "--data-binary " + body_arg(body);
    exec_curl(cmd);
    cout << GREEN << "Service show_freeze_page set to " << enabled_str << RESET << endl;
}

string update_service_domains(const string& service_id, const string& action, const string& domains, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    if (action != "custom_domains" && action != "add" && action != "remove") {
        return invalid_arg_json("invalid domain action (allowed: custom_domains, add, remove)");
    }
    string domains_arr = domains_json_array(domains);
    if ((action == "add" || action == "remove") && domains_arr == "[]") {
        return invalid_arg_json("domains must contain at least one domain");
    }
    string path = "/services/" + service_id + "/domains";
    string body = "{\"" + action + "\":" + domains_arr + "}";
    string auth_headers = build_auth_headers("PUT", path, body, public_key, secret_key);
    string cmd = "curl -s -X PUT " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " "
                 "--data-binary " + body_arg(body);
    return exec_curl(cmd);
}

// ============================================================================
// Library Functions for C++ SDK (matching C reference un.h)
// ============================================================================

const string SDK_VERSION = "4.4.0";

// Execute code synchronously
// os: optional target OS, "linux" or "freebsd" ("" = omitted, API default linux)
string execute(const string& language, const string& code, const string& public_key, const string& secret_key, const string& os = "") {
    string os_field, os_err;
    if (!os_json_field(os, os_field, os_err)) return "{\"error\":\"" + escape_json(os_err) + "\"}";
    string body = "{\"language\":\"" + escape_json(language) + "\",\"code\":\"" + escape_json(code) + "\"" + os_field + "}";
    string auth_headers = build_auth_headers("POST", "/execute", body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/execute") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " "
                 "--data-binary " + body_arg(body);
    return exec_curl(cmd);
}

// Execute code asynchronously (returns job_id)
string execute_async(const string& language, const string& code, const string& public_key, const string& secret_key, const string& os = "") {
    string os_field, os_err;
    if (!os_json_field(os, os_field, os_err)) return "{\"error\":\"" + escape_json(os_err) + "\"}";
    string body = "{\"language\":\"" + escape_json(language) + "\",\"code\":\"" + escape_json(code) + "\"" + os_field + "}";
    string auth_headers = build_auth_headers("POST", "/execute/async", body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/execute/async") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " "
                 "--data-binary " + body_arg(body);
    return exec_curl(cmd);
}

// Get job status
string get_job(const string& job_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(job_id)) return invalid_arg_json("invalid job_id");
    string path = "/jobs/" + job_id;
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

// Wait for job completion
string wait_for_job(const string& job_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(job_id)) return invalid_arg_json("invalid job_id");
    const int poll_delays[] = {300, 450, 700, 900, 650, 1600, 2000};
    const int poll_count = 7;
    int delay_idx = 0;
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(600);

    while (true) {
        if (std::chrono::steady_clock::now() >= deadline) {
            cerr << "Error: timed out waiting for job " << job_id << " after 600 seconds" << endl;
            return "{\"error\":\"timed out waiting for job " + escape_json(job_id) + " after 600 seconds\",\"job_id\":\""
                   + escape_json(job_id) + "\",\"status\":\"timeout\"}";
        }
        string result = get_job(job_id, public_key, secret_key);
        string st;
        if (json_object_string(result, "status", st) &&
            (st == "completed" || st == "failed" || st == "timeout" || st == "cancelled")) {
            return result;
        }

        usleep(poll_delays[delay_idx % poll_count] * 1000);
        if (delay_idx < poll_count - 1) delay_idx++;
    }
}

// Cancel a job
string cancel_job(const string& job_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(job_id)) return invalid_arg_json("invalid job_id");
    // DELETE /jobs/:id cancels a job (there is no POST /jobs/:id/cancel route).
    string path = "/jobs/" + job_id;
    string auth_headers = build_auth_headers("DELETE", path, "", public_key, secret_key);
    string cmd = "curl -s -X DELETE " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

// List all jobs
string list_jobs(const string& public_key, const string& secret_key) {
    string auth_headers = build_auth_headers("GET", "/jobs", "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/jobs") + " " + auth_headers;
    return exec_curl(cmd);
}

// Get supported languages
string get_languages(const string& public_key, const string& secret_key) {
    string auth_headers = build_auth_headers("GET", "/languages", "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/languages") + " " + auth_headers;
    return exec_curl(cmd);
}

// Session functions
string session_list(const string& public_key, const string& secret_key) {
    string auth_headers = build_auth_headers("GET", "/sessions", "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/sessions") + " " + auth_headers;
    return exec_curl(cmd);
}

string session_get(const string& session_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id;
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string session_create(const string& shell, const string& network, const string& public_key, const string& secret_key, const string& os = "") {
    string os_field, os_err;
    if (!os_json_field(os, os_field, os_err)) return "{\"error\":\"" + escape_json(os_err) + "\"}";
    string body = "{\"shell\":\"" + escape_json(shell.empty() ? string("bash") : shell) + "\"";
    if (!network.empty()) body += ",\"network_mode\":\"" + escape_json(network) + "\"";
    body += os_field;
    body += "}";
    string auth_headers = build_auth_headers("POST", "/sessions", body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/sessions") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string session_destroy(const string& session_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id;
    return lib_destructive_curl("DELETE", path, "", public_key, secret_key);
}

string session_freeze(const string& session_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id + "/freeze";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string session_unfreeze(const string& session_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id + "/unfreeze";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string session_boost(const string& session_id, int vcpu, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id + "/boost";
    string body = vcpu > 0 ? "{\"vcpu\":" + to_string(vcpu) + "}" : "{}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string session_unboost(const string& session_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id + "/unboost";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

static string resolve_service_exec_job(const string& initial, const string& public_key,
                                       const string& secret_key, string& job_id, string& status);

string session_execute(const string& session_id, const string& command, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id + "/execute";
    string body = "{\"language\":\"bash\",\"code\":\"" + escape_json(command) + "\"}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    // HTTP 202 {"job_id": ...} without stdout: poll GET /jobs/:id until terminal.
    string job_id, status;
    return resolve_service_exec_job(exec_curl(cmd), public_key, secret_key, job_id, status);
}

// Service functions
string service_list(const string& public_key, const string& secret_key) {
    string auth_headers = build_auth_headers("GET", "/services", "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/services") + " " + auth_headers;
    return exec_curl(cmd);
}

string service_get(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id;
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string service_create(const string& name, const string& ports, const string& bootstrap, const string& network, const string& public_key, const string& secret_key, const string& os = "", const string& domains = "") {
    string os_field, os_err;
    if (!os_json_field(os, os_field, os_err)) return "{\"error\":\"" + escape_json(os_err) + "\"}";
    string body = "{\"name\":\"" + escape_json(name) + "\"";
    if (!ports.empty()) {
        string ports_arr, ports_err;
        if (!ports_json_array(ports, ports_arr, ports_err)) return invalid_arg_json(ports_err);
        body += ",\"ports\":" + ports_arr;
    }
    if (!bootstrap.empty()) body += ",\"bootstrap\":\"" + escape_json(bootstrap) + "\"";
    if (!network.empty()) body += ",\"network_mode\":\"" + escape_json(network) + "\"";
    if (!domains.empty()) body += ",\"custom_domains\":" + domains_json_array(domains);
    body += os_field;
    body += "}";
    string auth_headers = build_auth_headers("POST", "/services", body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/services") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string service_destroy(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id;
    return lib_destructive_curl("DELETE", path, "", public_key, secret_key);
}

string service_freeze(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/freeze";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string service_unfreeze(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/unfreeze";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string service_lock(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/lock";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string service_unlock(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/unlock";
    return lib_destructive_curl("POST", path, "", public_key, secret_key);
}

string service_redeploy(const string& service_id, const string& bootstrap, const vector<string>& input_files, const string& public_key, const string& secret_key, const vector<string>& input_files_path = {}) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/redeploy";
    ostringstream json;
    json << "{";
    bool has_field = false;
    if (!bootstrap.empty()) {
        json << "\"bootstrap\":\"" << escape_json(bootstrap) << "\"";
        has_field = true;
    }
    if (!input_files.empty() || !input_files_path.empty()) {
        if (has_field) json << ",";
        json << "\"input_files\":[";
        bool first_file = true;
        for (size_t i = 0; i < input_files.size(); i++) {
            ifstream file(input_files[i], ios::binary);
            if (!file) continue;
            ostringstream content;
            content << file.rdbuf();
            string b64 = base64_encode(content.str());
            size_t slash = input_files[i].find_last_of("/\\");
            string filename = (slash == string::npos) ? input_files[i] : input_files[i].substr(slash + 1);
            if (!first_file) json << ",";
            first_file = false;
            json << "{\"filename\":\"" << escape_json(filename) << "\",\"content\":\"" << b64 << "\"}";
        }
        for (size_t i = 0; i < input_files_path.size(); i++) {
            ifstream file(input_files_path[i], ios::binary);
            if (!file) continue;
            ostringstream content;
            content << file.rdbuf();
            string b64 = base64_encode(content.str());
            if (!first_file) json << ",";
            first_file = false;
            json << "{\"filename\":\"" << escape_json(input_files_path[i]) << "\",\"content\":\"" << b64 << "\"}";
        }
        json << "]";
    }
    json << "}";
    string body = json.str();
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

static bool build_service_fork_body(const string& name, const string& ports, int vcpu,
                                    const string& network, int start,
                                    string& body_out, string& err_out,
                                    bool ports_specified = false, bool network_specified = false) {
    if (vcpu != 0 && (vcpu < 1 || vcpu > 8)) {
        err_out = "vcpu must be between 1 and 8";
        return false;
    }
    if ((network_specified || !network.empty()) && network != "zerotrust" && network != "semitrusted") {
        err_out = "--network must be zerotrust or semitrusted";
        return false;
    }
    string ports_arr;
    if (ports_specified || !ports.empty()) {
        if (!ports_json_array(ports, ports_arr, err_out)) {
            return false;
        }
    }
    ostringstream json;
    json << "{";
    bool has_field = false;
    if (!name.empty()) {
        json << "\"name\":\"" << escape_json(name) << "\"";
        has_field = true;
    }
    if (!ports_arr.empty()) {
        if (has_field) json << ",";
        json << "\"ports\":" << ports_arr;
        has_field = true;
    }
    if (vcpu > 0) {
        if (has_field) json << ",";
        json << "\"vcpu\":" << vcpu;
        has_field = true;
    }
    if (!network.empty()) {
        if (has_field) json << ",";
        json << "\"network_mode\":\"" << escape_json(network) << "\"";
        has_field = true;
    }
    if (start == 0) {
        if (has_field) json << ",";
        json << "\"start\":false";
        has_field = true;
    } else if (start == 1) {
        if (has_field) json << ",";
        json << "\"start\":true";
        has_field = true;
    }
    json << "}";
    body_out = json.str();
    return true;
}

string service_fork(const string& service_id, const string& name, const string& ports, int vcpu,
                    const string& network, int start, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string body, err;
    if (!build_service_fork_body(name, ports, vcpu, network, start, body, err)) {
        return invalid_arg_json(err);
    }
    string path = "/services/" + service_id + "/fork";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

int cmd_service_fork(const string& service_id, const string& name, const string& ports, bool ports_specified,
                     int vcpu, const string& network, bool network_specified, int start, bool json_out,
                     const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) {
        cerr << RED << "Error: invalid service_id: " << service_id << RESET << endl;
        return 1;
    }
    string body, err;
    if (!build_service_fork_body(name, ports, vcpu, network, start, body, err, ports_specified, network_specified)) {
        cerr << RED << "Error: " << err << RESET << endl;
        return 1;
    }
    string path = "/services/" + service_id + "/fork";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    auto res = exec_curl_with_status(cmd);
    if (res.second < 200 || res.second >= 300) {
        cerr << RED << "Error: HTTP " << res.second << ": " << res.first << RESET << endl;
        return 1;
    }
    if (json_out) {
        cout << res.first << endl;
        return 0;
    }
    cout << GREEN << "Service forked" << RESET << endl;
    string sid = json_scan_string(res.first, "id");
    if (sid.empty()) sid = json_scan_string(res.first, "service_id");
    if (!sid.empty()) cout << "Service ID: " << sid << endl;
    string fname = json_scan_string(res.first, "name");
    if (!fname.empty()) cout << "Name: " << fname << endl;
    string from = json_scan_string(res.first, "forked_from");
    cout << "Forked from: " << (from.empty() ? service_id : from) << endl;
    string st = json_scan_string(res.first, "state");
    if (st.empty()) st = json_scan_string(res.first, "status");
    if (!st.empty()) cout << "State: " << st << endl;
    string url = json_scan_string(res.first, "url");
    if (!url.empty()) cout << "URL: " << url << endl;
    long long ms = json_scan_number(res.first, "fork_ms");
    if (ms > 0) cout << "Fork time: " << ms << " ms" << endl;
    return 0;
}

static bool validate_max_unattended_cpp(int max_unattended, string& err_out) {
    if (max_unattended >= 0 && (max_unattended < 1 || max_unattended > 100)) {
        err_out = "max_unattended must be between 1 and 100";
        return false;
    }
    return true;
}

static string build_cron_set_body(const string& schedule, const string& command, int max_unattended) {
    ostringstream json;
    json << "{\"entries\":[{\"schedule\":\"" << escape_json(schedule)
         << "\",\"command\":\"" << escape_json(command) << "\"}]";
    if (max_unattended >= 1) json << ",\"max_unattended\":" << max_unattended;
    json << "}";
    return json.str();
}

static string build_cron_sync_body(int max_unattended) {
    ostringstream json;
    json << "{\"sync_crontab\":true";
    if (max_unattended >= 1) json << ",\"max_unattended\":" << max_unattended;
    json << "}";
    return json.str();
}

string service_cron_get(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/cron";
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string service_cron_set(const string& service_id, const string& schedule, const string& command,
                        int max_unattended, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    if (schedule.empty() || command.empty()) return invalid_arg_json("schedule and command are required");
    string err;
    if (!validate_max_unattended_cpp(max_unattended, err)) return invalid_arg_json(err);
    string body = build_cron_set_body(schedule, command, max_unattended);
    string path = "/services/" + service_id + "/cron";
    string auth_headers = build_auth_headers("PUT", path, body, public_key, secret_key);
    string cmd = "curl -s -X PUT " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string service_cron_sync(const string& service_id, int max_unattended,
                         const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string err;
    if (!validate_max_unattended_cpp(max_unattended, err)) return invalid_arg_json(err);
    string body = build_cron_sync_body(max_unattended);
    string path = "/services/" + service_id + "/cron";
    string auth_headers = build_auth_headers("PUT", path, body, public_key, secret_key);
    string cmd = "curl -s -X PUT " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string service_cron_clear(const string& service_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/cron";
    string auth_headers = build_auth_headers("DELETE", path, "", public_key, secret_key);
    string cmd = "curl -s -X DELETE " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

static void print_cron_state_cpp(const string& body, const string& service_id, bool updated) {
    if (updated) cout << GREEN << "Cron updated" << RESET << endl;
    cout << "Cron for " << service_id << endl;
    if (body.find("\"paused\":true") != string::npos || body.find("\"paused\": true") != string::npos) {
        string why = json_scan_string(body, "pause_reason");
        if (why.empty()) why = json_scan_string(body, "paused_reason");
        cout << "  Paused: yes";
        if (!why.empty()) cout << " (" << why << ")";
        cout << endl;
    } else if (body.find("\"paused\":false") != string::npos || body.find("\"paused\": false") != string::npos) {
        cout << "  Paused: no" << endl;
    }
    long long runs = json_scan_number(body, "unattended_runs");
    long long max_u = json_scan_number(body, "max_unattended");
    if (body.find("\"unattended_runs\"") != string::npos || body.find("\"max_unattended\"") != string::npos) {
        cout << "  Unattended runs: " << (runs >= 0 ? to_string(runs) : "0")
             << "/" << (max_u >= 0 ? to_string(max_u) : "N/A") << endl;
    }
    string next_run = json_scan_string(body, "next_run_at");
    if (next_run.empty()) next_run = json_scan_string(body, "next_run");
    cout << "  Next run: " << (next_run.empty() ? "N/A" : next_run) << endl;
    vector<string> entries = json_scan_object_array(body, "entries");
    if (entries.empty()) {
        cout << "  Entries: none" << endl;
    } else {
        cout << "  Entries:" << endl;
        for (const auto& e : entries) {
            string sched, cmd_s, enext;
            json_object_string(e, "schedule", sched);
            json_object_string(e, "command", cmd_s);
            json_object_string(e, "next_run_at", enext);
            cout << "    " << (sched.empty() ? "?" : sched) << "  " << cmd_s;
            if (!enext.empty()) cout << "   (next " << enext << ")";
            cout << endl;
        }
    }
    vector<string> recent = json_scan_object_array(body, "recent_runs");
    if (recent.empty()) recent = json_scan_object_array(body, "runs");
    if (!recent.empty()) {
        cout << "  Recent runs:" << endl;
        for (const auto& e : recent) {
            string at, st, cmd_s;
            if (!json_object_string(e, "started_at", at)) {
                if (!json_object_string(e, "ran_at", at)) json_object_string(e, "at", at);
            }
            json_object_string(e, "status", st);
            json_object_string(e, "command", cmd_s);
            long long ex = json_scan_number(e, "exit_code");
            long long dur = json_scan_number(e, "duration_ms");
            if (dur < 0) dur = json_scan_number(e, "ms");
            cout << "    " << (at.empty() ? "?" : at);
            if (!st.empty()) cout << "  " << st;
            if (e.find("\"exit_code\"") != string::npos) cout << "  exit " << ex;
            if (dur >= 0 && (e.find("\"duration_ms\"") != string::npos || e.find("\"ms\"") != string::npos)) {
                cout << "  " << dur << "ms";
            }
            if (!cmd_s.empty()) cout << "  " << cmd_s;
            cout << endl;
        }
    }
}

int cmd_service_cron_get(const string& service_id, bool json_out,
                         const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) {
        cerr << RED << "Error: invalid service_id: " << service_id << RESET << endl;
        return 1;
    }
    string path = "/services/" + service_id + "/cron";
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    auto res = exec_curl_with_status(cmd);
    if (res.second < 200 || res.second >= 300) {
        cerr << RED << "Error: HTTP " << res.second << ": " << res.first << RESET << endl;
        return 1;
    }
    if (json_out) cout << res.first << endl;
    else print_cron_state_cpp(res.first, service_id, false);
    return 0;
}

int cmd_service_cron_put(const string& service_id, const string& body, bool json_out,
                         const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) {
        cerr << RED << "Error: invalid service_id: " << service_id << RESET << endl;
        return 1;
    }
    string path = "/services/" + service_id + "/cron";
    string auth_headers = build_auth_headers("PUT", path, body, public_key, secret_key);
    string cmd = "curl -s -X PUT " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    auto res = exec_curl_with_status(cmd);
    if (res.second < 200 || res.second >= 300) {
        cerr << RED << "Error: HTTP " << res.second << ": " << res.first << RESET << endl;
        return 1;
    }
    if (json_out) cout << res.first << endl;
    else print_cron_state_cpp(res.first, service_id, true);
    return 0;
}

int cmd_service_cron_clear(const string& service_id, bool json_out,
                           const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) {
        cerr << RED << "Error: invalid service_id: " << service_id << RESET << endl;
        return 1;
    }
    string path = "/services/" + service_id + "/cron";
    string auth_headers = build_auth_headers("DELETE", path, "", public_key, secret_key);
    string cmd = "curl -s -X DELETE " + shell_quote(API_BASE + path) + " " + auth_headers;
    auto res = exec_curl_with_status(cmd);
    if (res.second < 200 || res.second >= 300) {
        cerr << RED << "Error: HTTP " << res.second << ": " << res.first << RESET << endl;
        return 1;
    }
    if (json_out) cout << (res.first.empty() ? "{}" : res.first) << endl;
    else cout << GREEN << "Cron cleared for " << service_id << RESET << endl;
    return 0;
}

string service_logs(const string& service_id, bool all, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/logs" + (all ? "?all=true" : "");
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string service_execute(const string& service_id, const string& command, int timeout_ms, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/execute";
    string body = "{\"command\":\"" + escape_json(command) + "\"";
    if (timeout_ms > 0) body += ",\"timeout\":" + to_string(timeout_ms);
    body += "}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    // HTTP 202 {"job_id": ...} without stdout: poll GET /jobs/:id until terminal.
    string job_id, status;
    return resolve_service_exec_job(exec_curl(cmd), public_key, secret_key, job_id, status);
}

string service_resize(const string& service_id, int vcpu, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    // PATCH /services/:id with {"vcpu": N} resizes (there is no /resize route).
    string path = "/services/" + service_id;
    string body = "{\"vcpu\":" + to_string(vcpu) + "}";
    string auth_headers = build_auth_headers("PATCH", path, body, public_key, secret_key);
    string cmd = "curl -s -X PATCH " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

// Snapshot functions
string snapshot_list(const string& public_key, const string& secret_key) {
    string auth_headers = build_auth_headers("GET", "/snapshots", "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/snapshots") + " " + auth_headers;
    return exec_curl(cmd);
}

string snapshot_get(const string& snapshot_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(snapshot_id)) return invalid_arg_json("invalid snapshot_id");
    string path = "/snapshots/" + snapshot_id;
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string snapshot_session(const string& session_id, const string& name, bool hot, const string& public_key, const string& secret_key) {
    if (!safe_path_id(session_id)) return invalid_arg_json("invalid session_id");
    string path = "/sessions/" + session_id + "/snapshot";
    string body = "{";
    if (!name.empty()) body += "\"name\":\"" + escape_json(name) + "\",";
    body += "\"hot\":" + string(hot ? "true" : "false") + "}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string snapshot_service(const string& service_id, const string& name, bool hot, const string& public_key, const string& secret_key) {
    if (!safe_path_id(service_id)) return invalid_arg_json("invalid service_id");
    string path = "/services/" + service_id + "/snapshot";
    string body = "{";
    if (!name.empty()) body += "\"name\":\"" + escape_json(name) + "\",";
    body += "\"hot\":" + string(hot ? "true" : "false") + "}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string snapshot_restore(const string& snapshot_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(snapshot_id)) return invalid_arg_json("invalid snapshot_id");
    string path = "/snapshots/" + snapshot_id + "/restore";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string snapshot_delete(const string& snapshot_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(snapshot_id)) return invalid_arg_json("invalid snapshot_id");
    string path = "/snapshots/" + snapshot_id;
    return lib_destructive_curl("DELETE", path, "", public_key, secret_key);
}

string snapshot_lock(const string& snapshot_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(snapshot_id)) return invalid_arg_json("invalid snapshot_id");
    string path = "/snapshots/" + snapshot_id + "/lock";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string snapshot_unlock(const string& snapshot_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(snapshot_id)) return invalid_arg_json("invalid snapshot_id");
    string path = "/snapshots/" + snapshot_id + "/unlock";
    return lib_destructive_curl("POST", path, "", public_key, secret_key);
}

string snapshot_clone(const string& snapshot_id, const string& clone_type, const string& name, const string& ports, const string& shell, const string& public_key, const string& secret_key) {
    if (!safe_path_id(snapshot_id)) return invalid_arg_json("invalid snapshot_id");
    string path = "/snapshots/" + snapshot_id + "/clone";
    string body = "{\"type\":\"" + escape_json(clone_type) + "\"";
    if (!name.empty()) body += ",\"name\":\"" + escape_json(name) + "\"";
    if (!ports.empty()) {
        string ports_arr, ports_err;
        if (!ports_json_array(ports, ports_arr, ports_err)) return invalid_arg_json(ports_err);
        body += ",\"ports\":" + ports_arr;
    }
    if (!shell.empty()) body += ",\"shell\":\"" + escape_json(shell) + "\"";
    body += "}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

static string pct_encode(const string& s, bool keep_slash);

// Image functions
string image_list(const string& filter, const string& public_key, const string& secret_key) {
    // GET /images or GET /images/{filter} (e.g. "public", "owned", "shared")
    string path = filter.empty() ? string("/images") : "/images/" + pct_encode(filter, false);
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string image_get(const string& image_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id;
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string image_publish(const string& source_type, const string& source_id, const string& name, const string& description, const string& public_key, const string& secret_key) {
    if (!safe_path_id(source_id)) return invalid_arg_json("invalid source_id");
    string body = "{\"source_type\":\"" + escape_json(source_type) + "\",\"source_id\":\"" + escape_json(source_id) + "\"";
    if (!name.empty()) body += ",\"name\":\"" + escape_json(name) + "\"";
    if (!description.empty()) body += ",\"description\":\"" + escape_json(description) + "\"";
    body += "}";
    string auth_headers = build_auth_headers("POST", "/images", body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/images") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string image_delete(const string& image_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id;
    return lib_destructive_curl("DELETE", path, "", public_key, secret_key);
}

string image_lock(const string& image_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/lock";
    string auth_headers = build_auth_headers("POST", path, "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string image_unlock(const string& image_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/unlock";
    return lib_destructive_curl("POST", path, "", public_key, secret_key);
}

string image_set_visibility(const string& image_id, const string& visibility, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/visibility";
    string body = "{\"visibility\":\"" + escape_json(visibility) + "\"}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string image_grant_access(const string& image_id, const string& trusted_key, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/grant";
    string body = "{\"api_key\":\"" + escape_json(trusted_key) + "\"}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string image_revoke_access(const string& image_id, const string& trusted_key, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/revoke";
    string body = "{\"api_key\":\"" + escape_json(trusted_key) + "\"}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string image_list_trusted(const string& image_id, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/trusted";
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    return exec_curl(cmd);
}

string image_transfer(const string& image_id, const string& to_api_key, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/transfer";
    string body = "{\"to_api_key\":\"" + escape_json(to_api_key) + "\"}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string image_spawn(const string& image_id, const string& name, const string& ports, const string& bootstrap, const string& network, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/spawn";
    string body = "{";
    bool has_field = false;
    if (!name.empty()) { body += "\"name\":\"" + escape_json(name) + "\""; has_field = true; }
    if (!ports.empty()) {
        string ports_arr, ports_err;
        if (!ports_json_array(ports, ports_arr, ports_err)) return invalid_arg_json(ports_err);
        body += string(has_field ? "," : "") + "\"ports\":" + ports_arr; has_field = true;
    }
    if (!bootstrap.empty()) { body += string(has_field ? "," : "") + "\"bootstrap\":\"" + escape_json(bootstrap) + "\""; has_field = true; }
    if (!network.empty()) { body += string(has_field ? "," : "") + "\"network_mode\":\"" + escape_json(network) + "\""; }
    body += "}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

string image_clone(const string& image_id, const string& name, const string& description, const string& public_key, const string& secret_key) {
    if (!safe_path_id(image_id)) return invalid_arg_json("invalid image_id");
    string path = "/images/" + image_id + "/clone";
    string body = "{";
    bool has_field = false;
    if (!name.empty()) { body += "\"name\":\"" + escape_json(name) + "\""; has_field = true; }
    if (!description.empty()) { body += string(has_field ? "," : "") + "\"description\":\"" + escape_json(description) + "\""; }
    body += "}";
    string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return exec_curl(cmd);
}

static string json_string_field(const string& json, const string& key);

// PaaS Logs functions: GET {PORTAL_BASE}/logs/{source}[/stream] (partner log access)

// Percent-encode everything outside the unreserved set (keep '/' when keep_slash),
// so the value is safe inside a single-quoted shell word and a URL.
static string pct_encode(const string& s, bool keep_slash = false) {
    static const char* hex = "0123456789ABCDEF";
    string out;
    for (unsigned char c : s) {
        if (isalnum(c) || c == '-' || c == '_' || c == '.' || c == '~' || (keep_slash && c == '/')) out += (char)c;
        else { out += '%'; out += hex[c >> 4]; out += hex[c & 15]; }
    }
    return out;
}

static string logs_path(const string& source, bool stream) {
    return "/logs/" + pct_encode(source.empty() ? "all" : source, true) + (stream ? "/stream" : "");
}

static string logs_query(const vector<pair<string, string>>& kv) {
    string q;
    for (const auto& p : kv) {
        if (p.second.empty()) continue;
        q += (q.empty() ? "?" : "&") + p.first + "=" + pct_encode(p.second);
    }
    return q;
}

// HMAC covers the path only (the server verifies conn.request_path, no query string).
// Auth headers go through a 0600 curl -K config file (config_arg token), never
// argv; callers must run materialize_bodies() on our result before popen().
static string portal_curl_cmd(const string& path, const string& query, const string& public_key, const string& secret_key, bool stream) {
    string pk = public_key;
    for (char c : pk) if (!isalnum((unsigned char)c) && c != '-' && c != '_') { pk = "invalid-public-key"; break; }
    string base = PORTAL_BASE;
    for (char c : base) if (c == '\'') { base = "https://unsandbox.com"; break; }
    return string("curl -s ") + (stream ? "-N --http1.1 --connect-timeout 30 -H 'Accept: text/event-stream' " : "--connect-timeout 30 --max-time 120 ") +
           build_auth_headers("GET", path, "", pk, secret_key) + " "
           "-H 'User-Agent: un-cpp/2.0' -w '\\n__UN_HTTP__%{http_code}\\n' " + shell_quote(base + path + query) + " 2>/dev/null";
}

// GET {portal}/logs/{source}; returns (body, http status; 0 = network error).
static pair<string, int> logs_fetch_raw(const string& source, int lines, const string& since, const string& grep, const string& level,
                                        const string& public_key, const string& secret_key) {
    string q = logs_query({{"lines", to_string(lines > 0 ? lines : 100)}, {"since", since}, {"grep", grep}, {"level", level}});
    TempFileGuard guard;
    string cmd = portal_curl_cmd(logs_path(source, false), q, public_key, secret_key, false);
    if (!materialize_bodies(cmd, guard)) return {"", 0};
    FILE* pipe = popen(cmd.c_str(), "r");
    if (!pipe) return {"", 0};
    string out; char buf[4096]; size_t n;
    while ((n = fread(buf, 1, sizeof(buf), pipe)) > 0) out.append(buf, n);
    pclose(pipe);
    size_t m = out.rfind("\n__UN_HTTP__");
    if (m == string::npos) return {out, 0};
    int code = atoi(out.c_str() + m + 12);
    return {out.substr(0, m), code};
}

// Fetch batch logs from the portal (GET {portal}/logs/{source}); returns the JSON body.
string logs_fetch(const string& source, int lines, const string& since, const string& grep, const string& public_key, const string& secret_key) {
    return logs_fetch_raw(source, lines, since, grep, "", public_key, secret_key).first;
}

// Minimal JSON helpers for the logs response shapes.
static size_t json_skip_ws(const string& s, size_t i) { while (i < s.size() && isspace((unsigned char)s[i])) i++; return i; }

static string json_parse_string(const string& s, size_t& i) {  // s[i] == '"'
    string out;
    for (i++; i < s.size(); i++) {
        char c = s[i];
        if (c == '"') { i++; return out; }
        if (c == '\\' && i + 1 < s.size()) {
            char e = s[++i];
            switch (e) {
                case 'n': out += '\n'; break;
                case 't': out += '\t'; break;
                case 'r': out += '\r'; break;
                case 'b': out += '\b'; break;
                case 'f': out += '\f'; break;
                case 'u':
                    if (i + 4 < s.size()) {
                        unsigned cp = (unsigned)strtoul(s.substr(i + 1, 4).c_str(), nullptr, 16);
                        i += 4;
                        if (cp < 0x80) out += (char)cp;
                        else if (cp < 0x800) { out += (char)(0xC0 | (cp >> 6)); out += (char)(0x80 | (cp & 0x3F)); }
                        else { out += (char)(0xE0 | (cp >> 12)); out += (char)(0x80 | ((cp >> 6) & 0x3F)); out += (char)(0x80 | (cp & 0x3F)); }
                    }
                    break;
                default: out += e;
            }
        } else out += c;
    }
    return out;
}

// Skip any JSON value starting at s[i].
static void json_skip_value(const string& s, size_t& i) {
    i = json_skip_ws(s, i);
    if (i >= s.size()) return;
    if (s[i] == '"') { json_parse_string(s, i); return; }
    if (s[i] == '{' || s[i] == '[') {
        int depth = 0;
        while (i < s.size()) {
            if (s[i] == '"') { json_parse_string(s, i); continue; }
            if (s[i] == '{' || s[i] == '[') depth++;
            else if (s[i] == '}' || s[i] == ']') { depth--; if (depth == 0) { i++; return; } }
            i++;
        }
        return;
    }
    while (i < s.size() && s[i] != ',' && s[i] != '}' && s[i] != ']') i++;
}

// Object at s[i] == '{': string-valued fields.
static map<string, string> json_parse_flat_object(const string& s, size_t& i) {
    map<string, string> m;
    i++;
    while (i < s.size()) {
        i = json_skip_ws(s, i);
        if (i < s.size() && s[i] == '}') { i++; break; }
        if (i >= s.size() || s[i] != '"') { i++; continue; }
        string key = json_parse_string(s, i);
        i = json_skip_ws(s, i);
        if (i < s.size() && s[i] == ':') i++;
        i = json_skip_ws(s, i);
        if (i < s.size() && s[i] == '"') m[key] = json_parse_string(s, i);
        else json_skip_value(s, i);
        i = json_skip_ws(s, i);
        if (i < s.size() && s[i] == ',') i++;
    }
    return m;
}

static void print_source_line(const string& source, const string& line) {
    printf("\033[36m%-12s\033[0m %s\n", source.c_str(), line.c_str());
}

// Print a /logs response: string lines as is, {source,line} entries as "%-12s %s".
static bool print_logs_body(const string& body) {
    size_t p = body.find("\"lines\"");
    if (p == string::npos) return false;
    p = json_skip_ws(body, p + 7);
    if (p >= body.size() || body[p] != ':') return false;
    p = json_skip_ws(body, p + 1);
    if (p >= body.size() || body[p] != '[') return false;
    p++;
    while (p < body.size()) {
        p = json_skip_ws(body, p);
        if (p >= body.size() || body[p] == ']') break;
        if (body[p] == '"') printf("%s\n", json_parse_string(body, p).c_str());
        else if (body[p] == '{') { auto m = json_parse_flat_object(body, p); print_source_line(m["source"], m["line"]); }
        else json_skip_value(body, p);
        p = json_skip_ws(body, p);
        if (p < body.size() && body[p] == ',') p++;
    }
    return true;
}

// One SSE connection; returns HTTP status (0 = network error / dropped before a status).
static int logs_stream_once(const string& source, const string& grep, const string& level, const string& since,
                            const string& public_key, const string& secret_key, time_t& last_recv) {
    string q = logs_query({{"grep", grep}, {"level", level}, {"since", since}});
    TempFileGuard guard;
    string cmd = portal_curl_cmd(logs_path(source, true), q, public_key, secret_key, true);
    if (!materialize_bodies(cmd, guard)) return 0;
    FILE* pipe = popen(cmd.c_str(), "r");
    if (!pipe) return 0;
    int code = 0;
    string line; char buf[8192];
    while (fgets(buf, sizeof(buf), pipe)) {
        line += buf;
        if (line.empty() || line.back() != '\n') continue;
        line.pop_back();
        if (!line.empty() && line.back() == '\r') line.pop_back();
        if (line.rfind("__UN_HTTP__", 0) == 0) code = atoi(line.c_str() + 11);
        else if (line.rfind("data:", 0) == 0) {
            string data = line.substr(5);
            size_t a = data.find_first_not_of(' ');
            data = a == string::npos ? "" : data.substr(a);
            if (!data.empty() && data != ":keepalive") {
                if (data[0] == '{') {
                    size_t i = 0;
                    auto m = json_parse_flat_object(data, i);
                    if (m.count("line")) {
                        if (m["source"].empty()) printf("%s\n", m["line"].c_str());
                        else print_source_line(m["source"], m["line"]);
                        last_recv = time(nullptr);
                    }
                } else { printf("%s\n", data.c_str()); last_recv = time(nullptr); }
                fflush(stdout);
            }
        }
        line.clear();
    }
    pclose(pipe);
    return code;
}

// Stream until a 4xx, reconnecting on drops (2 s backoff doubling to 30 s, since= overlap).
static int logs_follow(const string& source, const string& grep, const string& level, const string& public_key, const string& secret_key) {
    int delay = 2;
    time_t last_recv = 0;
    string since;
    for (;;) {
        time_t start = time(nullptr);
        int code = logs_stream_once(source, grep, level, since, public_key, secret_key, last_recv);
        if (time(nullptr) - start > 30) delay = 2;
        if (code >= 400 && code < 500) return code;
        sleep(delay);
        delay = delay * 2 > 30 ? 30 : delay * 2;
        if (last_recv > 0) {
            long gap = (long)(time(nullptr) - last_recv) + 5;
            since = to_string(gap < 10 ? 10 : gap) + "s";
        }
    }
}

static string log_cursor_path() {
    const char* home = getenv("HOME");
    return (home && home[0] != '\0') ? string(home) + "/.unsandbox/paas_log_cursor" : "";
}

// Resolve the paas logs cursor path: a non-empty --cursor-file wins and never
// consults HOME; otherwise ~/.unsandbox/paas_log_cursor.
static string resolve_log_cursor_path(const string& cursor_file) {
    return cursor_file.empty() ? log_cursor_path() : cursor_file;
}

static string read_log_cursor(const string& cursor_file = "") {
    string p = resolve_log_cursor_path(cursor_file);
    if (p.empty()) return "";
    string txt;
    if (!read_file_nofollow(p, txt)) return "";  // refuses a symlinked cursor
    istringstream f(txt);
    long ts = 0;
    if (!(f >> ts) || ts <= 0) return "";
    long ago = (long)time(nullptr) - ts;
    return to_string(ago < 5 ? 5 : ago) + "s";
}

// Atomic, symlink-safe, private write. Refuses a symlink at path (lstat, so
// dangling links too), creates a random 0600 temp file in the same directory
// with mkstemp (O_CREAT|O_EXCL) before any byte is written, fsyncs, then
// rename()s it over path. The temp file is removed on any failure. mode is
// applied with fchmod before the rename (0600 by default, 0700 for scripts).
static bool write_private_atomic(const string& path, const string& content, mode_t mode) {
    struct stat lst;
    if (lstat(path.c_str(), &lst) == 0 && S_ISLNK(lst.st_mode)) return false;
    string tmpl = path + ".XXXXXX";
    vector<char> tmp(tmpl.begin(), tmpl.end());
    tmp.push_back('\0');
    mode_t old_umask = umask(077);
    int fd = mkstemp(tmp.data());
    umask(old_umask);
    if (fd < 0) return false;
    bool ok = fchmod(fd, mode & 0700) == 0;
    size_t off = 0;
    while (ok && off < content.size()) {
        ssize_t n = write(fd, content.data() + off, content.size() - off);
        if (n <= 0) ok = false;
        else off += static_cast<size_t>(n);
    }
    if (ok && fsync(fd) != 0) ok = false;
    if (close(fd) != 0) ok = false;
    if (ok && rename(tmp.data(), path.c_str()) != 0) ok = false;
    if (!ok) unlink(tmp.data());
    return ok;
}

static void write_log_cursor(const string& cursor_file = "") {
    string p = resolve_log_cursor_path(cursor_file);
    if (p.empty()) return;
    if (cursor_file.empty()) {
        // Default path only: create/chmod ~/.unsandbox as 0700. A custom
        // --cursor-file never touches HOME or its parent directory.
        const char* home = getenv("HOME");
        if (!home || home[0] == '\0') return;
        string dir = string(home) + "/.unsandbox";
        mkdir(dir.c_str(), 0700);
        chmod(dir.c_str(), 0700);
    }
    write_private_atomic(p, to_string((long)time(nullptr)) + "\n");
}

static void print_paas_logs_help() {
    cerr << "Usage: un paas logs [options]\n\n"
            "Fetch or stream PaaS production logs.\n\n"
            "Sources:\n"
            "  --all              All sources (default)\n"
            "  --api              API server logs\n"
            "  --portal           Portal server logs\n"
            "  --pool NODE        Pool node logs (e.g., cammy, ai)\n"
            "  --source SOURCE    Source string (api, portal, pool/cammy, all)\n\n"
            "Options:\n"
            "  --lines N, -n N    Number of lines (default: 100, max: 10000)\n"
            "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)\n"
            "  --grep PATTERN     Filter log lines by pattern\n"
            "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit\n"
            "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)\n"
            "  --json             Output raw JSON response\n"
            "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)\n"
            "  -p KEY             Public key\n"
            "  -k KEY             Secret key\n"
            "  -h                 Show this help\n\n"
            "Requires a partner API key with log access enabled.\n";
}

// `un paas <command>`: currently `logs`. Credentials arrive resolved (env / csv / --account / -p).
static int cmd_paas(int argc, char* argv[], string public_key, string secret_key) {
    if (argc < 3) {
        cerr << "Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n\n"
                "Run 'un paas <command> -h' for help on a specific command.\n";
        return 1;
    }
    if (string(argv[2]) != "logs") {
        cerr << "Error: Unknown paas command '" << argv[2] << "'\nRun 'un paas' for available commands.\n";
        return 1;
    }
    string source = "all", since, grep, level, cursor_file;
    int lines = 100;
    bool follow = false, json = false;
    for (int i = 3; i < argc; i++) {
        string a = argv[i];
        bool more = i + 1 < argc;
        if (a == "-p" && more) public_key = argv[++i];
        else if (a == "-k" && more) secret_key = argv[++i];
        else if (a == "--account" && more) i++;  // handled in the first pass
        else if (a == "--source" && more) source = argv[++i];
        else if (a == "--all") source = "all";
        else if (a == "--api") source = "api";
        else if (a == "--portal") source = "portal";
        else if (a == "--pool" && more) source = string("pool/") + argv[++i];
        else if ((a == "--lines" || a == "-n") && more) { lines = atoi(argv[++i]); if (lines < 1) lines = 1; if (lines > 10000) lines = 10000; }
        else if (a == "--since" && more) since = argv[++i];
        else if (a == "--grep" && more) grep = argv[++i];
        else if ((a == "--level" || a == "-l") && more) level = argv[++i];
        else if (a == "--follow" || a == "-f") follow = true;
        else if (a == "--json") json = true;
        else if (a == "--cursor-file" && more) cursor_file = argv[++i];
        else if (a.rfind("--cursor-file=", 0) == 0) cursor_file = a.substr(14);
        else if (a == "-h" || a == "--help") { print_paas_logs_help(); return 0; }
    }
    if (public_key.empty() || secret_key.empty()) {
        cerr << "Error: API credentials required.\n"
                "  Set UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY env vars, or\n"
                "  Use -p PUBLIC_KEY -k SECRET_KEY flags, or\n"
                "  Create ~/.unsandbox/accounts.csv with: public_key,secret_key\n";
        return 1;
    }
    if (follow) {
        cerr << "Streaming " << source << " logs... (Ctrl+C to stop)" << endl;
        int code = logs_follow(source, grep, level, public_key, secret_key);
        if (code == 401 || code == 403) cerr << "Error: HTTP " << code << " (auth failed)" << endl;
        else cerr << "Error: HTTP " << code << endl;
        return 1;
    }
    if (since.empty()) { since = read_log_cursor(cursor_file); if (since.empty()) since = "5m"; }
    auto res = logs_fetch_raw(source, lines, since, grep, level, public_key, secret_key);
    if (res.second == 0) {
        cerr << "Error: Network error fetching logs" << endl;
        return 1;
    }
    if (res.second != 200) {
        string msg = json_string_field(res.first, "error");
        cerr << "Error: HTTP " << res.second << (msg.empty() ? "" : " — " + msg) << endl;
        return 1;
    }
    write_log_cursor(cursor_file);
    if (json) { printf("%s\n", res.first.c_str()); return 0; }
    if (!print_logs_body(res.first)) {
        cerr << "Error: Invalid response format" << endl;
        return 1;
    }
    return 0;
}

// Key validation
string validate_keys(const string& public_key, const string& secret_key) {
    string auth_headers = build_auth_headers("POST", "/keys/validate", "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/keys/validate") + " " + auth_headers;
    // Status-inspecting caller: return our body for any status (401/403 mean
    // invalid keys); 402 / 429 / credit-403 still exit via curl_capture.
    return curl_capture(cmd).body;
}

// Utility functions
string hmac_sign(const string& secret_key, const string& message) {
    return compute_hmac(secret_key, message);
}

bool health_check() {
    string cmd = "curl -s --connect-timeout 30 --max-time 120 -o /dev/null -w '%{http_code}' " + shell_quote(API_BASE + "/health") + " 2>/dev/null";
    string result = exec_curl(cmd);
    return result.find("200") != string::npos;
}

string version() {
    return SDK_VERSION;
}

static string last_error_msg;

void set_last_error(const string& msg) {
    last_error_msg = msg;
}

string last_error() {
    return last_error_msg;
}

void cmd_service_env(const string& action, const string& target, const vector<string>& envs, const string& env_file, const string& public_key, const string& secret_key) {
    if (action == "status") {
        if (target.empty()) {
            cerr << RED << "Error: Usage: service env status <service_id>" << RESET << endl;
            exit(1);
        }
        string result = service_env_status(target, public_key, secret_key);
        bool has_env = result.find("\"has_env\":true") != string::npos;
        cout << "Service: " << target << endl;
        cout << "Has Vault: " << (has_env ? "Yes" : "No") << endl;
        if (has_env) {
            size_t size_pos = result.find("\"size\":");
            if (size_pos != string::npos) {
                size_pos += 7;
                size_t end = result.find_first_not_of("0123456789", size_pos);
                cout << "Size: " << result.substr(size_pos, end - size_pos) << " bytes" << endl;
            }
            size_t updated_pos = result.find("\"updated_at\":\"");
            if (updated_pos != string::npos) {
                updated_pos += 14;
                size_t end = result.find("\"", updated_pos);
                cout << "Updated: " << result.substr(updated_pos, end - updated_pos) << endl;
            }
        }
    } else if (action == "set") {
        if (target.empty()) {
            cerr << RED << "Error: Usage: service env set <service_id> [-e KEY=VAL] [--env-file FILE]" << RESET << endl;
            exit(1);
        }
        string env_content = build_env_content(envs, env_file);
        if (env_content.empty()) {
            cerr << RED << "Error: No environment variables specified. Use -e KEY=VAL or --env-file FILE" << RESET << endl;
            exit(1);
        }
        if (env_content.length() > 65536) {
            cerr << RED << "Error: Environment content exceeds 64KB limit" << RESET << endl;
            exit(1);
        }
        service_env_set(target, env_content, public_key, secret_key);
        cout << GREEN << "Vault updated for service: " << target << RESET << endl;
    } else if (action == "export") {
        if (target.empty()) {
            cerr << RED << "Error: Usage: service env export <service_id>" << RESET << endl;
            exit(1);
        }
        string result = service_env_export(target, public_key, secret_key);
        // API returns "env"; older servers used "content".
        string content = json_scan_string(result, "env");
        if (content.empty()) content = json_scan_string(result, "content");
        if (!content.empty()) {
            cout << content;
            if (content.back() != '\n') cout << endl;
        } else {
            cerr << YELLOW << "Vault is empty" << RESET << endl;
        }
    } else if (action == "delete") {
        if (target.empty()) {
            cerr << RED << "Error: Usage: service env delete <service_id>" << RESET << endl;
            exit(1);
        }
        service_env_delete(target, public_key, secret_key);
        cout << GREEN << "Vault deleted for service: " << target << RESET << endl;
    } else {
        cerr << RED << "Error: Unknown env action: " << action << ". Use status, set, export, or delete" << RESET << endl;
        exit(1);
    }
}

// Job bodies may nest stdout/stderr/exit_code/artifacts under "result": when
// our body has no top-level "stdout" and a top-level "result" is an object,
// return that object's text; otherwise return body unchanged.
static string unwrap_job_result(const string& body) {
    string tmp;
    if (json_object_string(body, "stdout", tmp)) return body;
    int depth = 0;
    size_t i = 0;
    while (i < body.size()) {
        char c = body[i];
        if (c == '"') {
            string key;
            if (!json_decode_string_at(body, i, key)) return body;
            if (depth == 1 && key == "result") {
                size_t j = json_skip_ws(body, i);
                if (j < body.size() && body[j] == ':') {
                    j = json_skip_ws(body, j + 1);
                    if (j < body.size() && body[j] == '{') {
                        size_t start = j;
                        json_skip_value(body, j);
                        return body.substr(start, j - start);
                    }
                    return body;
                }
            }
            continue;
        }
        if (c == '{' || c == '[') depth++;
        else if (c == '}' || c == ']') depth--;
        i++;
    }
    return body;
}

// Integer value of a top-level key inside one JSON object text. Returns
// false when absent or not a number.
static bool json_top_number(const string& obj, const string& key, long long& out) {
    int depth = 0;
    size_t i = 0;
    while (i < obj.size()) {
        char c = obj[i];
        if (c == '"') {
            string k;
            if (!json_decode_string_at(obj, i, k)) return false;
            if (depth == 1 && k == key) {
                size_t j = json_skip_ws(obj, i);
                if (j < obj.size() && obj[j] == ':') {
                    j = json_skip_ws(obj, j + 1);
                    if (j < obj.size() && (obj[j] == '-' || isdigit((unsigned char)obj[j]))) {
                        out = (long long)strtod(obj.c_str() + j, nullptr);
                        return true;
                    }
                    return false;
                }
            }
            continue;
        }
        if (c == '{' || c == '[') depth++;
        else if (c == '}' || c == ']') depth--;
        i++;
    }
    return false;
}

// Process exit status for a remote exit_code: 0 stays 0, 1..255 pass
// through, anything else (negative, >255) becomes 1 - never a fake 0.
static int clamp_exit_code(long long code) {
    if (code == 0) return 0;
    if (code > 0 && code <= 255) return (int)code;
    return 1;
}

static void append_input_files_json(ostringstream& json, const vector<string>& files, const vector<string>& files_path, bool leading_comma) {
    if (files.empty() && files_path.empty()) return;
    if (leading_comma) json << ",";
    json << "\"input_files\":[";
    bool first = true;
    for (size_t i = 0; i < files.size(); i++) {
        ifstream file(files[i], ios::binary);
        if (!file) {
            cerr << RED << "Error: Input file not found: " << files[i] << RESET << endl;
            exit(1);
        }
        ostringstream content;
        content << file.rdbuf();
        size_t slash = files[i].find_last_of("/\\");
        string filename = (slash == string::npos) ? files[i] : files[i].substr(slash + 1);
        if (!first) json << ",";
        first = false;
        json << "{\"filename\":\"" << escape_json(filename) << "\",\"content\":\"" << base64_encode(content.str()) << "\"}";
    }
    for (size_t i = 0; i < files_path.size(); i++) {
        ifstream file(files_path[i], ios::binary);
        if (!file) {
            cerr << RED << "Error: Input file not found: " << files_path[i] << RESET << endl;
            exit(1);
        }
        ostringstream content;
        content << file.rdbuf();
        if (!first) json << ",";
        first = false;
        json << "{\"filename\":\"" << escape_json(files_path[i]) << "\",\"content\":\"" << base64_encode(content.str()) << "\"}";
    }
    json << "]";
}

static int parse_bool_flag(const string& flag, const string& val) {
    string lower = val;
    for (size_t i = 0; i < lower.size(); i++) {
        if (lower[i] >= 'A' && lower[i] <= 'Z') lower[i] = static_cast<char>(lower[i] - 'A' + 'a');
    }
    if (lower == "true" || lower == "1") return 1;
    if (lower == "false" || lower == "0") return 0;
    cerr << RED << "Error: " << flag << " requires true or false, got: " << val << RESET << endl;
    exit(1);
}

void cmd_execute(const string& source_file, const vector<string>& envs, const vector<string>& files, bool artifacts, const string& out_dir, const string& network, int vcpu, const string& public_key, const string& secret_key, const vector<string>& files_path = {}) {
    string lang = detect_language(source_file);
    if (lang.empty()) {
        cerr << RED << "Error: Cannot detect language" << RESET << endl;
        exit(1);
    }

    string code = read_file(source_file);
    ostringstream json;
    json << "{\"language\":\"" << lang << "\",\"code\":\"" << escape_json(code) << "\"";

    if (!envs.empty()) {
        json << ",\"env\":{";
        bool first_env = true;
        for (size_t i = 0; i < envs.size(); i++) {
            size_t eq = envs[i].find('=');
            if (eq != string::npos) {
                if (!first_env) json << ",";
                first_env = false;
                json << "\"" << escape_json(envs[i].substr(0, eq)) << "\":\""
                     << escape_json(envs[i].substr(eq + 1)) << "\"";
            }
        }
        json << "}";
    }

    // -f/--file and -F/--file-path: send each file (binary, base64) as input_files
    append_input_files_json(json, files, files_path, true);

    if (artifacts) json << ",\"return_artifact\":true";
    if (!network.empty()) json << ",\"network_mode\":\"" << escape_json(network) << "\"";
    if (!TARGET_OS.empty()) json << ",\"os\":\"" << escape_json(TARGET_OS) << "\"";
    if (vcpu > 0) json << ",\"vcpu\":" << vcpu;
    json << "}";

    string auth_headers = build_auth_headers("POST", "/execute", json.str(), public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/execute") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " "
                 "--data-binary " + body_arg(json.str());

    string result = exec_curl(cmd);

    // HTTP 202 {"job_id": ...} without stdout: poll GET /jobs/:id until a
    // terminal status (bounded at 10 minutes, fails loudly), then read our
    // payload - nested under "result" when there is no top-level stdout.
    string job_id, status;
    result = resolve_service_exec_job(result, public_key, secret_key, job_id, status);
    string payload = unwrap_job_result(result);

    string out, err;
    bool has_stdout = json_object_string(payload, "stdout", out);
    bool has_stderr = json_object_string(payload, "stderr", err);
    long long raw_code = 0;
    bool has_exit = json_top_number(payload, "exit_code", raw_code);

    if (!has_stdout && !has_stderr && !has_exit) {
        cerr << RED << "Error: unexpected /execute response: " << result << RESET << endl;
        exit(1);
    }
    if (has_stdout) cout << BLUE << out << RESET << flush;
    if (has_stderr) cerr << RED << err << RESET << flush;

    int exit_code = clamp_exit_code(raw_code);
    if (!status.empty() && status != "completed") {
        string jerr;
        json_object_string(result, "error", jerr);
        cerr << RED << "Error: job " << job_id << " " << status
             << (jerr.empty() ? string("") : ": " + jerr) << RESET << endl;
        if (exit_code == 0) exit_code = 1;
    }
    if (artifacts) {
        int failures = save_artifacts(payload, out_dir);
        if (failures > 0) {
            cerr << RED << "Error: " << failures << " artifact(s) not saved" << RESET << endl;
            if (exit_code == 0) exit_code = 1;
        }
    }
    exit(exit_code == 0 ? 0 : (exit_code >= 1 && exit_code <= 255 ? exit_code : 1));
}

void cmd_session(bool list, const string& kill, const string& shell, const string& network, int vcpu, bool tmux, bool screen, const vector<string>& files, const string& public_key, const string& secret_key, const vector<string>& files_path = {}) {
    if (list) {
        string auth_headers = build_auth_headers("GET", "/sessions", "", public_key, secret_key);
        string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/sessions") + " " + auth_headers;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!kill.empty()) {
        require_path_id(kill);
        if (!exec_destructive_curl("DELETE", "/sessions/" + kill, "", public_key, secret_key,
                                   "Session terminated: " + kill)) exit(1);
        return;
    }

    ostringstream json;
    json << "{\"shell\":\"" << escape_json(shell.empty() ? string("bash") : shell) << "\"";
    if (!network.empty()) json << ",\"network_mode\":\"" << escape_json(network) << "\"";
    if (!TARGET_OS.empty()) json << ",\"os\":\"" << escape_json(TARGET_OS) << "\"";
    if (vcpu > 0) json << ",\"vcpu\":" << vcpu;
    if (tmux) json << ",\"multiplexer\":\"tmux\"";
    if (screen) json << ",\"multiplexer\":\"screen\"";

    // Input files
    append_input_files_json(json, files, files_path, true);

    json << "}";

    cout << YELLOW << "Creating session..." << RESET << endl;
    string auth_headers = build_auth_headers("POST", "/sessions", json.str(), public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/sessions") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " "
                 "--data-binary " + body_arg(json.str());
    cout << exec_curl(cmd) << endl;
}

// POST /services/:id/execute may answer HTTP 202 {"job_id": ...}. When our
// response carries no "stdout" but a "job_id", validate that id and poll
// GET /jobs/:id until terminal, returning our terminal job body. status is
// set to our terminal job status ("" when no polling happened).
static string resolve_service_exec_job(const string& initial, const string& public_key,
                                       const string& secret_key, string& job_id, string& status) {
    string result = initial;
    string out;
    status.clear();
    job_id.clear();
    if (json_object_string(result, "stdout", out) || !json_object_string(result, "job_id", job_id)) {
        return result;
    }
    if (!safe_path_id(job_id) || job_id.size() > 128) {
        cerr << RED << "Error: server returned an invalid job_id" << RESET << endl;
        exit(1);
    }
    const time_t deadline = time(nullptr) + 600;  // cap total wait at 10 minutes
    int delay = 1;
    while (true) {
        result = get_job(job_id, public_key, secret_key);
        json_object_string(result, "status", status);
        if (status == "completed" || status == "failed" ||
            status == "timeout" || status == "cancelled") break;
        if (time(nullptr) + delay > deadline) {
            cerr << RED << "Error: job " << job_id << " did not finish within 10 minutes (last status: "
                 << (status.empty() ? string("unknown") : status) << ")" << RESET << endl;
            exit(1);
        }
        ::sleep(delay);
        if (delay < 5) delay++;
    }
    return result;
}

void cmd_service(const string& name, const string& ports, const string& type, const string& bootstrap, const string& bootstrap_file, const vector<string>& files, bool list, const string& info, const string& logs, const string& tail, const string& sleep, const string& wake, const string& destroy, const string& resize, const string& execute, const string& command, const string& dump_bootstrap, const string& dump_file, const string& redeploy, const string& network, int vcpu, const vector<string>& envs, const string& env_file, const string& env_action, const string& env_target, const string& set_unfreeze_on_demand_id, int set_unfreeze_on_demand_enabled, int unfreeze_on_demand, const string& public_key, const string& secret_key, const string& domains = "", const string& lock = "", const string& unlock = "", const vector<string>& files_path = {}, const string& add_domain = "", const string& remove_domain = "", const string& set_domains = "", bool domains_specified = false, const string& show_freeze_page_id = "", int show_freeze_page_enabled = -1) {
    // Handle service env subcommand
    if (!env_action.empty()) {
        cmd_service_env(env_action, env_target, envs, env_file, public_key, secret_key);
        return;
    }

    if (list) {
        string auth_headers = build_auth_headers("GET", "/services", "", public_key, secret_key);
        string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/services") + " " + auth_headers;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!info.empty()) {
        require_path_id(info);
        string auth_headers = build_auth_headers("GET", "/services/" + info, "", public_key, secret_key);
        string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/services/" + info) + " " + auth_headers;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!logs.empty()) {
        require_path_id(logs);
        string result = service_logs(logs, true, public_key, secret_key);
        string log_text = json_scan_string(result, "log");
        if (log_text.empty()) log_text = json_scan_string(result, "logs");
        cout << log_text;
        if (!log_text.empty() && log_text.back() != '\n') cout << endl;
        return;
    }

    if (!tail.empty()) {
        require_path_id(tail);
        string result = service_logs(tail, false, public_key, secret_key);
        string log_text = json_scan_string(result, "log");
        if (log_text.empty()) log_text = json_scan_string(result, "logs");
        cout << log_text;
        if (!log_text.empty() && log_text.back() != '\n') cout << endl;
        return;
    }

    if (!sleep.empty()) {
        require_path_id(sleep);
        string auth_headers = build_auth_headers("POST", "/services/" + sleep + "/freeze", "", public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/services/" + sleep + "/freeze") + " " + auth_headers;
        exec_curl(cmd);
        cout << GREEN << "Service frozen: " << sleep << RESET << endl;
        return;
    }

    if (!wake.empty()) {
        require_path_id(wake);
        string auth_headers = build_auth_headers("POST", "/services/" + wake + "/unfreeze", "", public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/services/" + wake + "/unfreeze") + " " + auth_headers;
        exec_curl(cmd);
        cout << GREEN << "Service unfreezing: " << wake << RESET << endl;
        return;
    }

    if (!lock.empty()) {
        require_path_id(lock);
        string result = service_lock(lock, public_key, secret_key);
        cout << result << endl;
        string err;
        if (json_object_string(result, "error", err)) exit(1);
        return;
    }

    if (!unlock.empty()) {
        require_path_id(unlock);
        string result = service_unlock(unlock, public_key, secret_key);
        cout << result << endl;
        string err;
        if (json_object_string(result, "error", err)) exit(1);
        return;
    }

    if (!add_domain.empty()) {
        require_path_id(add_domain);
        if (!domains_specified) {
            cerr << RED << "Error: --domains required with --add-domain" << RESET << endl;
            exit(1);
        }
        if (domains_json_array(domains) == "[]") {
            cerr << RED << "Error: --domains must contain at least one domain with --add-domain" << RESET << endl;
            exit(1);
        }
        string result = update_service_domains(add_domain, "add", domains, public_key, secret_key);
        cout << result << endl;
        string err;
        if (json_object_string(result, "error", err)) exit(1);
        return;
    }

    if (!remove_domain.empty()) {
        require_path_id(remove_domain);
        if (!domains_specified) {
            cerr << RED << "Error: --domains required with --remove-domain" << RESET << endl;
            exit(1);
        }
        if (domains_json_array(domains) == "[]") {
            cerr << RED << "Error: --domains must contain at least one domain with --remove-domain" << RESET << endl;
            exit(1);
        }
        string result = update_service_domains(remove_domain, "remove", domains, public_key, secret_key);
        cout << result << endl;
        string err;
        if (json_object_string(result, "error", err)) exit(1);
        return;
    }

    if (!set_domains.empty()) {
        require_path_id(set_domains);
        if (!domains_specified) {
            cerr << RED << "Error: --domains required with --set-domains" << RESET << endl;
            exit(1);
        }
        string result = update_service_domains(set_domains, "custom_domains", domains, public_key, secret_key);
        cout << result << endl;
        string err;
        if (json_object_string(result, "error", err)) exit(1);
        return;
    }

    if (!destroy.empty()) {
        require_path_id(destroy);
        string path = "/services/" + destroy;
        exec_destructive_curl("DELETE", path, "", public_key, secret_key, "Service destroyed: " + destroy);
        return;
    }

    if (!resize.empty()) {
        require_path_id(resize);
        if (vcpu <= 0) {
            cerr << RED << "Error: --resize requires -v/--vcpu <vcpu>" << RESET << endl;
            exit(1);
        }
        ostringstream json;
        json << "{\"vcpu\":" << vcpu << "}";
        string auth_headers = build_auth_headers("PATCH", "/services/" + resize, json.str(), public_key, secret_key);
        string cmd = "curl -s -X PATCH " + shell_quote(API_BASE + "/services/" + resize) + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " "
                     "--data-binary " + body_arg(json.str());
        exec_curl(cmd);
        cout << GREEN << "Service resized to " << vcpu << " vCPU, " << (vcpu * 2) << " GB RAM" << RESET << endl;
        return;
    }

    if (!set_unfreeze_on_demand_id.empty()) {
        if (set_unfreeze_on_demand_enabled < 0) {
            cerr << RED << "Error: --set-unfreeze-on-demand requires ID true|false or --enabled true|false" << RESET << endl;
            exit(1);
        }
        set_unfreeze_on_demand(set_unfreeze_on_demand_id, set_unfreeze_on_demand_enabled == 1, public_key, secret_key);
        return;
    }

    if (!show_freeze_page_id.empty()) {
        set_show_freeze_page(show_freeze_page_id, show_freeze_page_enabled == 1, public_key, secret_key);
        return;
    }

    if (!execute.empty()) {
        require_path_id(execute);
        ostringstream json;
        json << "{\"command\":\"" << escape_json(command) << "\"}";
        string auth_headers = build_auth_headers("POST", "/services/" + execute + "/execute", json.str(), public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/services/" + execute + "/execute") + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " "
                     "--data-binary " + body_arg(json.str());
        string result = exec_curl(cmd);

        // HTTP 202: our command runs as a job; poll GET /jobs/:id until terminal.
        string out, err, job_id, status;
        result = resolve_service_exec_job(result, public_key, secret_key, job_id, status);
        string payload = unwrap_job_result(result);
        bool has_stdout = json_object_string(payload, "stdout", out);
        bool has_stderr = json_object_string(payload, "stderr", err);
        if (!status.empty()) {
            if (status != "completed") {
                if (has_stdout) cout << BLUE << out << RESET;
                if (has_stderr) cerr << RED << err << RESET;
                string jerr;
                json_object_string(result, "error", jerr);
                cerr << RED << "Error: job " << job_id << " " << status
                     << (jerr.empty() ? string("") : ": " + jerr) << RESET << endl;
                long long code = json_scan_number(payload, "exit_code");
                exit(code != 0 ? clamp_exit_code(code) : 1);
            }
        }

        if (!has_stdout && !has_stderr) {
            cerr << RED << "Error: unexpected response from service execute: " << result << RESET << endl;
            exit(1);
        }
        if (has_stdout) cout << BLUE << out << RESET;
        if (has_stderr) cerr << RED << err << RESET;
        long long code = json_scan_number(payload, "exit_code");
        if (code != 0) exit(clamp_exit_code(code));
        return;
    }

    if (!redeploy.empty()) {
        require_path_id(redeploy);
        // Bootstrap is optional for redeploy:
        // - If provided via --bootstrap or --bootstrap-file, use it
        // - If omitted, API will use the stored encrypted bootstrap
        string bootstrap_to_use = bootstrap;
        if (!bootstrap_file.empty()) {
            struct stat st;
            if (stat(bootstrap_file.c_str(), &st) == 0) {
                bootstrap_to_use = read_file(bootstrap_file);
            } else {
                cerr << RED << "Error: Bootstrap file not found: " << bootstrap_file << RESET << endl;
                exit(1);
            }
        }
        cout << YELLOW << "Redeploying service " << redeploy << "..." << RESET << endl;
        ostringstream json;
        json << "{";
        bool has_field = false;
        if (!bootstrap_to_use.empty()) {
            if (!bootstrap_file.empty()) {
                json << "\"bootstrap_content\":\"" << escape_json(bootstrap_to_use) << "\"";
            } else {
                json << "\"bootstrap\":\"" << escape_json(bootstrap_to_use) << "\"";
            }
            has_field = true;
        }
        append_input_files_json(json, files, files_path, has_field);
        json << "}";
        string path = "/services/" + redeploy + "/redeploy";
        string auth_headers = build_auth_headers("POST", path, json.str(), public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " "
                     "--data-binary " + body_arg(json.str());
        string result = exec_curl(cmd);
        cout << result << endl;
        return;
    }

    if (!dump_bootstrap.empty()) {
        require_path_id(dump_bootstrap);
        cerr << "Fetching bootstrap script from " << dump_bootstrap << "..." << endl;
        string json_body = "{\"command\":\"cat /tmp/bootstrap.sh\"}";
        string auth_headers = build_auth_headers("POST", "/services/" + dump_bootstrap + "/execute", json_body, public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/services/" + dump_bootstrap + "/execute") + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " "
                     "--data-binary " + body_arg(json_body);
        string result = exec_curl(cmd);

        // HTTP 202: our command runs as a job; poll GET /jobs/:id until terminal.
        string job_id, status;
        result = resolve_service_exec_job(result, public_key, secret_key, job_id, status);
        if (!status.empty() && status != "completed") {
            string jerr;
            json_object_string(result, "error", jerr);
            cerr << RED << "Error: bootstrap fetch job " << job_id << " " << status
                 << (jerr.empty() ? string("") : ": " + jerr) << RESET << endl;
            exit(1);
        }

        string bootstrap_script;
        if (json_object_string(unwrap_job_result(result), "stdout", bootstrap_script)) {
            if (!dump_file.empty()) {
                // Symlink-safe: refuses a symlink at dump_file, writes a
                // 0700 O_EXCL temp file in the same dir, then rename()s.
                if (write_private_atomic(dump_file, bootstrap_script, 0700)) {
                    cout << "Bootstrap saved to " << dump_file << endl;
                } else {
                    cerr << RED << "Error: Could not write to " << dump_file << RESET << endl;
                    exit(1);
                }
            } else {
                cout << bootstrap_script;
            }
        } else {
            cerr << RED << "Error: Failed to fetch bootstrap (service not running or no bootstrap file)" << RESET << endl;
            exit(1);
        }
        return;
    }

    if (!name.empty()) {
        ostringstream json;
        json << "{\"name\":\"" << escape_json(name) << "\"";
        if (!ports.empty()) {
            string ports_arr, ports_err;
            if (!ports_json_array(ports, ports_arr, ports_err)) {
                cerr << RED << "Error: " << ports_err << RESET << endl;
                exit(1);
            }
            json << ",\"ports\":" << ports_arr;
        }
        if (!type.empty()) json << ",\"service_type\":\"" << escape_json(type) << "\"";
        if (!bootstrap.empty()) {
            json << ",\"bootstrap\":\"" << escape_json(bootstrap) << "\"";
        }
        if (!bootstrap_file.empty()) {
            struct stat st;
            if (stat(bootstrap_file.c_str(), &st) == 0) {
                string boot_code = read_file(bootstrap_file);
                json << ",\"bootstrap_content\":\"" << escape_json(boot_code) << "\"";
            } else {
                cerr << RED << "Error: Bootstrap file not found: " << bootstrap_file << RESET << endl;
                exit(1);
            }
        }
        // Input files
        append_input_files_json(json, files, files_path, true);
        if (!network.empty()) json << ",\"network_mode\":\"" << escape_json(network) << "\"";
        if (!domains.empty()) json << ",\"custom_domains\":" << domains_json_array(domains);
        if (!TARGET_OS.empty()) json << ",\"os\":\"" << escape_json(TARGET_OS) << "\"";
        if (vcpu > 0) json << ",\"vcpu\":" << vcpu;
        if (unfreeze_on_demand >= 0) json << ",\"unfreeze_on_demand\":" << (unfreeze_on_demand ? "true" : "false");
        json << "}";

        cout << YELLOW << "Creating service..." << RESET << endl;
        string auth_headers = build_auth_headers("POST", "/services", json.str(), public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/services") + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " "
                     "--data-binary " + body_arg(json.str());
        string result = exec_curl(cmd);
        cout << result << endl;

        // Auto-set vault if env vars provided
        if (!envs.empty() || !env_file.empty()) {
            // POST /services returns "service_id"; "id" is a legacy fallback.
            string service_id = json_string_field(result, "service_id");
            if (service_id.empty()) service_id = json_string_field(result, "id");
            if (!service_id.empty()) {
                string env_content = build_env_content(envs, env_file);
                if (!env_content.empty() && env_content.length() <= 65536) {
                    if (service_env_set(service_id, env_content, public_key, secret_key))
                        cout << GREEN << "Vault configured with environment variables" << RESET << endl;
                }
            }
        }
        return;
    }

    cerr << RED << "Error: Specify --name to create a service" << RESET << endl;
    exit(1);
}

void cmd_languages(bool json_output, const string& public_key, const string& secret_key) {
    // Try cache first
    vector<string> names = load_languages_cache();

    if (names.empty()) {
        // Fetch from API
        string auth_headers = build_auth_headers("GET", "/languages", "", public_key, secret_key);
        string cmd = "curl -s -X GET " + shell_quote(API_BASE + "/languages") + " " + auth_headers;
        string result = exec_curl(cmd);

        // Extract language names from response
        size_t pos = 0;
        string search = "\"name\":\"";
        while ((pos = result.find(search, pos)) != string::npos) {
            pos += search.length();
            size_t end = result.find("\"", pos);
            if (end != string::npos) {
                names.push_back(result.substr(pos, end - pos));
                pos = end;
            }
        }

        // Save to cache
        if (!names.empty()) {
            save_languages_cache(names);
        }
    }

    if (json_output) {
        cout << "[";
        for (size_t i = 0; i < names.size(); i++) {
            if (i > 0) cout << ",";
            cout << "\"" << names[i] << "\"";
        }
        cout << "]" << endl;
    } else {
        // Output one language per line
        for (const auto& name : names) {
            cout << name << endl;
        }
    }
}

static void print_image_help(const char* prog) {
    cout << "Usage: " << prog << " image [options]" << endl << endl;
    cout << "Image options:" << endl;
    cout << "  -l, --list               List all images" << endl;
    cout << "  --owned                  List images we own (filter; implies --list)" << endl;
    cout << "  --shared                 List images shared with us (filter; implies --list)" << endl;
    cout << "  --public                 List public images (filter; implies --list)" << endl;
    cout << "  --info ID                Get image details" << endl;
    cout << "  --delete ID              Delete an image" << endl;
    cout << "  --lock ID                Lock image to prevent deletion" << endl;
    cout << "  --unlock ID              Unlock image" << endl;
    cout << "  --publish ID             Publish image from service/snapshot (requires --source-type)" << endl;
    cout << "  --source-type TYPE       Source type: service or snapshot" << endl;
    cout << "  --description TEXT       Image description (for --publish / --clone)" << endl;
    cout << "  --visibility ID MODE     Set visibility: private, unlisted, public" << endl;
    cout << "  --spawn ID               Spawn new service from image" << endl;
    cout << "  --clone ID               Clone an image" << endl;
    cout << "  --grant ID KEY           Grant API key access to image" << endl;
    cout << "  --revoke ID KEY          Revoke API key access to image" << endl;
    cout << "  --trusted ID             List API keys trusted for image" << endl;
    cout << "  --transfer ID KEY        Transfer image ownership to API key" << endl;
    cout << "  --name NAME              Name for spawned service, published or cloned image" << endl;
    cout << "  --ports PORTS            Ports for spawned service" << endl;
}

// Collect API keys from "trusted_keys" (fallback "trusted"): entries may be
// strings or objects carrying "api_key" / "trusted_api_key".
static vector<string> parse_trusted_keys(const string& body) {
    vector<string> keys;
    size_t pos = string::npos;
    for (const char* field : {"trusted_keys", "trusted"}) {
        string needle = string("\"") + field + "\"";
        for (size_t p = body.find(needle); p != string::npos; p = body.find(needle, p + 1)) {
            size_t i = p + needle.size();
            while (i < body.size() && isspace((unsigned char)body[i])) i++;
            if (i >= body.size() || body[i] != ':') continue;
            i++;
            while (i < body.size() && isspace((unsigned char)body[i])) i++;
            if (i < body.size() && body[i] == '[') { pos = i + 1; break; }
        }
        if (pos != string::npos) break;
    }
    if (pos == string::npos) return keys;
    size_t i = pos;
    while (i < body.size()) {
        while (i < body.size() && (isspace((unsigned char)body[i]) || body[i] == ',')) i++;
        if (i >= body.size() || body[i] == ']') break;
        if (body[i] == '"') {
            string out;
            for (i++; i < body.size() && body[i] != '"'; i++) {
                if (body[i] == '\\' && i + 1 < body.size()) out += body[++i];
                else out += body[i];
            }
            i++;
            keys.push_back(out);
        } else if (body[i] == '{') {
            size_t start = i;
            int depth = 0;
            bool in_str = false;
            for (; i < body.size(); i++) {
                char c = body[i];
                if (in_str) {
                    if (c == '\\') i++;
                    else if (c == '"') in_str = false;
                } else if (c == '"') in_str = true;
                else if (c == '{') depth++;
                else if (c == '}') { if (--depth == 0) { i++; break; } }
            }
            string obj = body.substr(start, i - start);
            string k = json_scan_string(obj, "api_key");
            if (k.empty()) k = json_scan_string(obj, "trusted_api_key");
            keys.push_back(k.empty() ? obj : k);
        } else {
            // Unexpected scalar; skip to next separator
            while (i < body.size() && body[i] != ',' && body[i] != ']') i++;
        }
    }
    return keys;
}

void cmd_image(bool list, const string& filter, const string& info, const string& del, const string& lock, const string& unlock,
               const string& publish, const string& source_type, const string& visibility_id, const string& visibility,
               const string& spawn, const string& clone, const string& name, const string& ports,
               const string& description,
               const string& grant_id, const string& grant_key,
               const string& revoke_id, const string& revoke_key,
               const string& trusted,
               const string& transfer_id, const string& transfer_key,
               const string& public_key, const string& secret_key) {
    if (!filter.empty() && filter != "owned" && filter != "shared" && filter != "public") {
        cerr << RED << "Error: image list filter must be owned, shared, or public" << RESET << endl;
        exit(1);
    }

    if (list) {
        string path = filter.empty() ? string("/images") : "/images/" + filter;
        string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
        string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!info.empty()) {
        require_path_id(info);
        string path = "/images/" + info;
        string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
        string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!del.empty()) {
        require_path_id(del);
        string path = "/images/" + del;
        exec_destructive_curl("DELETE", path, "", public_key, secret_key, "Image deleted: " + del);
        return;
    }

    if (!lock.empty()) {
        require_path_id(lock);
        string path = "/images/" + lock + "/lock";
        string body = "{}";
        string auth_headers = build_auth_headers("POST", path, body, public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " --data-binary " + body_arg(body);
        exec_curl(cmd);
        cout << GREEN << "Image locked: " << lock << RESET << endl;
        return;
    }

    if (!unlock.empty()) {
        require_path_id(unlock);
        string path = "/images/" + unlock + "/unlock";
        exec_destructive_curl("POST", path, "{}", public_key, secret_key, "Image unlocked: " + unlock);
        return;
    }

    if (!publish.empty()) {
        if (source_type.empty()) {
            cerr << RED << "Error: --publish requires --source-type (service or snapshot)" << RESET << endl;
            exit(1);
        }
        require_path_id(publish);
        ostringstream json;
        json << "{\"source_type\":\"" << escape_json(source_type) << "\",\"source_id\":\"" << escape_json(publish) << "\"";
        if (!name.empty()) {
            json << ",\"name\":\"" << escape_json(name) << "\"";
        }
        if (!description.empty()) {
            json << ",\"description\":\"" << escape_json(description) << "\"";
        }
        json << "}";
        string path = "/images";
        string auth_headers = build_auth_headers("POST", path, json.str(), public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " --data-binary " + body_arg(json.str());
        cout << GREEN << "Image published" << RESET << endl;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!visibility_id.empty()) {
        require_path_id(visibility_id);
        if (visibility.empty()) {
            cerr << RED << "Error: --visibility requires visibility mode (private, unlisted, public)" << RESET << endl;
            exit(1);
        }
        ostringstream json;
        json << "{\"visibility\":\"" << escape_json(visibility) << "\"}";
        string path = "/images/" + visibility_id + "/visibility";
        string auth_headers = build_auth_headers("POST", path, json.str(), public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " --data-binary " + body_arg(json.str());
        exec_curl(cmd);
        cout << GREEN << "Image visibility set to: " << visibility << RESET << endl;
        return;
    }

    if (!spawn.empty()) {
        require_path_id(spawn);
        ostringstream json;
        json << "{";
        bool has_field = false;
        if (!name.empty()) {
            json << "\"name\":\"" << escape_json(name) << "\"";
            has_field = true;
        }
        if (!ports.empty()) {
            string ports_arr, ports_err;
            if (!ports_json_array(ports, ports_arr, ports_err)) {
                cerr << RED << "Error: " << ports_err << RESET << endl;
                exit(1);
            }
            if (has_field) json << ",";
            json << "\"ports\":" << ports_arr;
        }
        json << "}";
        string path = "/images/" + spawn + "/spawn";
        string auth_headers = build_auth_headers("POST", path, json.str(), public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " --data-binary " + body_arg(json.str());
        cout << GREEN << "Service spawned from image" << RESET << endl;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!clone.empty()) {
        require_path_id(clone);
        ostringstream json;
        json << "{";
        if (!name.empty()) {
            json << "\"name\":\"" << escape_json(name) << "\"";
        }
        if (!description.empty()) {
            if (!name.empty()) json << ",";
            json << "\"description\":\"" << escape_json(description) << "\"";
        }
        json << "}";
        string path = "/images/" + clone + "/clone";
        string auth_headers = build_auth_headers("POST", path, json.str(), public_key, secret_key);
        string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                     "-H 'Content-Type: application/json' "
                     + auth_headers + " --data-binary " + body_arg(json.str());
        cout << GREEN << "Image cloned" << RESET << endl;
        cout << exec_curl(cmd) << endl;
        return;
    }

    if (!grant_id.empty()) {
        require_path_id(grant_id);
        string body = "{\"api_key\":\"" + escape_json(grant_key) + "\"}";
        if (!exec_destructive_curl("POST", "/images/" + grant_id + "/grant", body, public_key, secret_key,
                                   "Image " + grant_id + " access granted to " + grant_key)) exit(1);
        return;
    }

    if (!revoke_id.empty()) {
        require_path_id(revoke_id);
        string body = "{\"api_key\":\"" + escape_json(revoke_key) + "\"}";
        if (!exec_destructive_curl("POST", "/images/" + revoke_id + "/revoke", body, public_key, secret_key,
                                   "Image " + revoke_id + " access revoked from " + revoke_key)) exit(1);
        return;
    }

    if (!trusted.empty()) {
        require_path_id(trusted);
        string path = "/images/" + trusted + "/trusted";
        string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
        string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
        auto [response, status] = exec_curl_with_status(cmd);
        if (status < 200 || status >= 300) {
            cerr << RED << "Error: HTTP " << status << RESET << endl;
            if (!response.empty()) cerr << response << endl;
            exit(1);
        }
        vector<string> keys = parse_trusted_keys(response);
        if (keys.empty()) {
            cout << "No trusted API keys." << endl;
        } else {
            for (const auto& k : keys) cout << k << endl;
        }
        return;
    }

    if (!transfer_id.empty()) {
        require_path_id(transfer_id);
        string body = "{\"to_api_key\":\"" + escape_json(transfer_key) + "\"}";
        if (!exec_destructive_curl("POST", "/images/" + transfer_id + "/transfer", body, public_key, secret_key,
                                   "Image " + transfer_id + " transferred to " + transfer_key)) exit(1);
        return;
    }

    // Default: list images (honoring --owned / --shared / --public)
    string path = filter.empty() ? string("/images") : "/images/" + filter;
    string auth_headers = build_auth_headers("GET", path, "", public_key, secret_key);
    string cmd = "curl -s -X GET " + shell_quote(API_BASE + path) + " " + auth_headers;
    cout << exec_curl(cmd) << endl;
}

static string json_string_field(const string& json, const string& key);

// Extract a JSON number (integer part) for key; false when absent or null.
static bool json_number_field(const string& json, const string& key, long long& out) {
    string needle = "\"" + key + "\"";
    for (size_t p = json.find(needle); p != string::npos; p = json.find(needle, p + 1)) {
        size_t q = p + needle.size();
        while (q < json.size() && isspace(static_cast<unsigned char>(json[q]))) q++;
        if (q >= json.size() || json[q] != ':') continue;
        q++;
        while (q < json.size() && isspace(static_cast<unsigned char>(json[q]))) q++;
        if (q >= json.size() || !(isdigit(static_cast<unsigned char>(json[q])) || json[q] == '-')) return false;
        out = atoll(json.c_str() + q);
        return true;
    }
    return false;
}

// Strict browser-launch URL check: http(s) scheme, a non-empty host without
// userinfo, and no whitespace or control bytes anywhere.
static bool is_safe_browser_url(const string& url) {
    for (char c : url) {
        unsigned char uc = static_cast<unsigned char>(c);
        if (uc <= 0x20 || uc == 0x7f) return false;
    }
    size_t start;
    if (url.rfind("https://", 0) == 0) start = 8;
    else if (url.rfind("http://", 0) == 0) start = 7;
    else return false;
    size_t host_end = url.find_first_of("/?#", start);
    string authority = url.substr(start, host_end == string::npos ? string::npos : host_end - start);
    if (authority.find('@') != string::npos) return false;
    size_t colon = authority.rfind(':');
    string host = colon == string::npos ? authority : authority.substr(0, colon);
    return !host.empty();
}

// Run argv directly (fork + execvp, no shell); true when it exits 0.
static bool run_argv_quiet(const vector<string>& args) {
    vector<char*> argv;
    for (const auto& a : args) argv.push_back(const_cast<char*>(a.c_str()));
    argv.push_back(nullptr);
    pid_t pid = fork();
    if (pid < 0) return false;
    if (pid == 0) {
        int devnull = open("/dev/null", O_WRONLY);
        if (devnull >= 0) {
            dup2(devnull, STDOUT_FILENO);
            dup2(devnull, STDERR_FILENO);
            close(devnull);
        }
        execvp(argv[0], argv.data());
        _exit(127);
    }
    int status = 0;
    while (waitpid(pid, &status, 0) < 0) {
        if (errno != EINTR) return false;
    }
    return WIFEXITED(status) && WEXITSTATUS(status) == 0;
}

// un key — response handling per CLI_SPEC.md "`un key` output".
void cmd_validate_key(bool buy_credit, const string& public_key, const string& secret_key) {
    if (buy_credit) {
        string url = PORTAL_BASE + "/buy-credit?key=" + pct_encode(public_key, false);
        if (!is_safe_browser_url(url)) {
            cerr << RED << "Error: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)" << RESET << endl;
            exit(1);
        }
        cout << "Opening buy credit page in browser..." << endl;
        cout << "If browser doesn't open, visit: " << url << endl;
        // argv-only launch: url is a lone argument, never parsed by a shell.
        if (!run_argv_quiet({"xdg-open", url})) {
            run_argv_quiet({"open", url});
        }
        return;
    }

    string auth_headers = build_auth_headers("POST", "/keys/validate", "", public_key, secret_key);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + "/keys/validate") + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers;

    auto res = exec_curl_with_status(cmd);
    const string& body = res.first;
    int code = res.second;

    string state, reason;
    if (code >= 200 && code < 300) {
        state = json_string_field(body, "status");
        if (state.empty()) {
            size_t v = body.find("\"valid\"");
            bool valid = false;
            if (v != string::npos) {
                size_t q = body.find(':', v);
                if (q != string::npos) {
                    q++;
                    while (q < body.size() && isspace(static_cast<unsigned char>(body[q]))) q++;
                    valid = body.compare(q, 4, "true") == 0;
                }
            }
            state = valid ? "active" : "invalid";
        }
        reason = "status " + state;
    } else if (code == 401) {
        reason = json_string_field(body, "error");
        if (reason.empty()) reason = "unauthorized";
        if (reason == ":expired" || reason == "expired") state = "expired";
        else if (reason == ":suspended" || reason == "suspended") state = "suspended";
        else state = "invalid";
    } else if (code == 0) {
        cerr << RED << "Error: request to " << API_BASE << "/keys/validate failed" << RESET << endl;
        exit(1);
    } else {
        string msg = json_string_field(body, "error");
        if (msg.empty()) msg = json_string_field(body, "message");
        if (msg.empty()) msg = body;
        cerr << RED << "Error: HTTP " << code << " " << msg << RESET << endl;
        exit(4);
    }

    if (state == "expired") {
        cout << RED << "Expired" << RESET << endl;
        cout << "Public Key: " << public_key << endl;
        cout << YELLOW << "To buy credit: Visit " << PORTAL_BASE << "/buy-credit?key=" << public_key << RESET << endl;
        exit(3);
    } else if (state == "suspended") {
        cout << RED << "Suspended" << RESET << endl;
        cout << "Public Key: " << public_key << endl;
        exit(3);
    } else if (state != "active") {
        cout << RED << "Invalid" << RESET << endl;
        cout << "Public Key: " << public_key << endl;
        cout << "Reason: " << reason << endl;
        exit(3);
    }

    string status = json_string_field(body, "status"), expires = "N/A", remaining = "N/A";
    if (status.empty()) status = "N/A";
    long long n = 0;
    // Billing (ticket #155): "billing" wins; else derived from deprecated "tier"
    // (-1 free, 0 demo, other credit). Tier itself is never printed.
    string billing = json_string_field(body, "billing");
    if (billing.empty()) {
        if (json_number_field(body, "tier", n)) billing = n == -1 ? "free" : n == 0 ? "demo" : "credit";
        else billing = "N/A";
    }
    string concurrency = "N/A";
    if (json_number_field(body, "concurrency", n)) concurrency = to_string(n);
    string credit = billing == "credit" ? json_string_field(body, "credit_balance_usd") : "";
    if (json_number_field(body, "valid_through", n)) {
        time_t secs = static_cast<time_t>(n / 1000);
        struct tm tmv;
        char buf[32];
        if (gmtime_r(&secs, &tmv) && strftime(buf, sizeof(buf), "%Y-%m-%dT%H:%M:%SZ", &tmv)) expires = buf;
        long long left = static_cast<long long>(secs) - static_cast<long long>(time(nullptr));
        if (left <= 0) remaining = "expired";
        else remaining = to_string(left / 86400) + "d " + to_string(left % 86400 / 3600) + "h " + to_string(left % 3600 / 60) + "m";
    }

    cout << GREEN << "Valid" << RESET << endl;
    cout << "Public Key: " << public_key << endl;
    cout << "Billing: " << billing << endl;
    cout << "Concurrency: " << concurrency << endl;
    if (!credit.empty()) cout << "Credit: $" << credit << endl;
    cout << "Status: " << status << endl;
    cout << "Expires: " << expires << endl;
    cout << "Time Remaining: " << remaining << endl;
}

// ---------------------------------------------------------------------------
// un key --rotate [--otp CODE] — rotate this key's secret (see CLI_SPEC.md)
// ---------------------------------------------------------------------------

// Extract a JSON string value, tolerating whitespace around the colon.
static string json_string_field(const string& json, const string& key) {
    string needle = "\"" + key + "\"";
    for (size_t p = json.find(needle); p != string::npos; p = json.find(needle, p + 1)) {
        size_t q = p + needle.size();
        while (q < json.size() && isspace(static_cast<unsigned char>(json[q]))) q++;
        if (q >= json.size() || json[q] != ':') continue;
        q++;
        while (q < json.size() && isspace(static_cast<unsigned char>(json[q]))) q++;
        if (q >= json.size() || json[q] != '"') continue;
        string out;
        for (size_t i = q + 1; i < json.size(); i++) {
            if (json[i] == '\\' && i + 1 < json.size()) { out += json[++i]; continue; }
            if (json[i] == '"') return out;
            out += json[i];
        }
        return out;
    }
    return "";
}

// Header values go into a curl shell command: allow only a safe alphabet.
static bool safe_header_token(const string& s) {
    if (s.empty() || s.size() > 200) return false;
    for (char c : s) {
        if (!isalnum(static_cast<unsigned char>(c)) && c != '-' && c != '_' && c != '.') return false;
    }
    return true;
}

static string trim_ws(string s) {
    while (!s.empty() && isspace(static_cast<unsigned char>(s.back()))) s.pop_back();
    size_t i = 0;
    while (i < s.size() && isspace(static_cast<unsigned char>(s[i]))) i++;
    return s.substr(i);
}

// POST /keys/self/rotate-secret, body {}, fresh signature each call.
// 402 / 429 / credit-403 come back to our caller (rotate_fail reports them).
static CurlCapture rotate_secret_post(const string& public_key, const string& secret_key,
                                            const string& otp, const string& challenge) {
    const string path = "/keys/self/rotate-secret";
    const string body = "{}";
    // Auth + sudo headers go through ONE 0600 curl -K config file, never argv.
    string cfg = auth_headers_config("POST", path, body, public_key, secret_key);
    if (!otp.empty()) cfg += sudo_headers_config(otp, challenge);
    string auth_headers = config_arg(cfg);
    string cmd = "curl -s -X POST " + shell_quote(API_BASE + path) + " "
                 "-H 'Content-Type: application/json' "
                 + auth_headers + " --data-binary " + body_arg(body);
    return curl_capture(cmd, false);
}

// Replace the secret (2nd field) on the line whose 1st field equals public_key.
// Every other line, field, comment and the order stay as they are.
// Temp file (0600) in the same directory, then rename.
static bool rewrite_accounts_csv(const string& path, const string& public_key, const string& new_secret) {
    ifstream in(path, ios::binary);
    if (!in) return false;
    string content((istreambuf_iterator<char>(in)), istreambuf_iterator<char>());
    in.close();

    string out;
    bool changed = false;
    size_t pos = 0;
    while (pos < content.size()) {
        size_t nl = content.find('\n', pos);
        size_t end = (nl == string::npos) ? content.size() : nl + 1;
        string line = content.substr(pos, end - pos);
        pos = end;
        string t = trim_ws(line);
        if (!changed && !t.empty() && t[0] != '#') {
            size_t c1 = line.find(',');
            if (c1 != string::npos && trim_ws(line.substr(0, c1)) == public_key) {
                size_t c2 = line.find_first_of(",\r\n", c1 + 1);
                string rest = (c2 == string::npos) ? "" : line.substr(c2);
                line = line.substr(0, c1 + 1) + new_secret + rest;
                changed = true;
            }
        }
        out += line;
    }
    if (!changed) return false;

    return write_private_atomic(path, out);
}

static int rotate_fail(int status, const string& response, long long retry_after = 0) {
    if (is_payment_rate_status(status, response)) {
        print_payment_rate_error(status, response, retry_after);
        return 4;
    }
    string error = json_string_field(response, "error");
    string message = json_string_field(response, "message");
    if (status == 403 && error == "email_required") {
        cerr << "Error: this key has no email; add one or use POST /keys/recover" << endl;
        return 3;
    }
    if (status == 401) {
        cerr << "Error: authentication failed" << endl;
        return 3;
    }
    if (!message.empty()) cerr << "Error: " << message << endl;
    else if (!error.empty()) cerr << "Error: " << error << endl;
    else cerr << "Error: HTTP " << status << endl;
    return 4;
}

// csv_path: the accounts.csv the credentials came from ("" for flags / env vars).
int cmd_rotate_key(const string& public_key, const string& secret_key, const string& otp_arg,
                   const string& csv_path) {
    if (public_key.empty() || secret_key.empty()) {
        cerr << "Error: API credentials required" << endl;
        return 3;
    }
    const char* home = getenv("HOME");
    if (!home || home[0] == '\0') {
        cerr << "Error: HOME is not set; cannot store our rotation challenge in ~/.unsandbox" << endl;
        return 2;
    }
    string dir = string(home) + "/.unsandbox";
    string digest = sha256_raw(public_key);
    static const char hex_chars[] = "0123456789abcdef";
    string prefix;
    for (size_t i = 0; i < 8; i++) {
        unsigned char c = static_cast<unsigned char>(digest[i]);
        prefix.push_back(hex_chars[c >> 4]);
        prefix.push_back(hex_chars[c & 0x0f]);
    }
    string challenge_file = dir + "/rotate-" + prefix + ".challenge";

    CurlCapture resp;
    if (!otp_arg.empty()) {
        // O_NOFOLLOW: never read a challenge through a planted symlink.
        string cf_content;
        if (!read_file_nofollow(challenge_file, cf_content)) {
            cerr << "Error: no rotation in progress; run: un key --rotate" << endl;
            return 2;
        }
        string challenge = cf_content.substr(0, cf_content.find('\n'));
        challenge = trim_ws(challenge);
        string otp = trim_ws(otp_arg);
        if (!safe_header_token(otp) || !safe_header_token(challenge)) {
            cerr << "Error: invalid code or challenge" << endl;
            return 2;
        }
        resp = rotate_secret_post(public_key, secret_key, otp, challenge);
        // Drop the challenge only once it is spent (2xx) or gone (404 / 410);
        // keep it on 400/401/403/429/5xx/0 so the user can retry.
        if ((resp.status >= 200 && resp.status < 300) || resp.status == 404 || resp.status == 410) {
            unlink(challenge_file.c_str());
        }
    } else {
        resp = rotate_secret_post(public_key, secret_key, "", "");
        if (resp.status == 428) {
            string challenge = json_string_field(resp.body, "challenge_id");
            if (isatty(STDIN_FILENO)) {
                cerr << "One-time code emailed to the key owner." << endl;
                cerr << "Code: " << flush;
                string otp;
                if (!getline(cin, otp)) otp = "";
                otp = trim_ws(otp);
                if (otp.empty()) {
                    cerr << "Error: cancelled" << endl;
                    return 1;
                }
                if (!safe_header_token(otp) || !safe_header_token(challenge)) {
                    cerr << "Error: invalid code or challenge" << endl;
                    return 2;
                }
                resp = rotate_secret_post(public_key, secret_key, otp, challenge);
            } else {
                mkdir(dir.c_str(), 0700);
                bool ok = write_private_atomic(challenge_file, challenge);
                if (!ok) {
                    cerr << "Error: cannot save challenge to " << challenge_file << endl;
                    return 1;
                }
                cout << "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE" << endl;
                return 0;
            }
        }
    }

    if (resp.status != 200) return rotate_fail(resp.status, resp.body, resp.retry_after);
    string new_secret = json_string_field(resp.body, "secret");
    if (new_secret.empty()) {
        cerr << "Error: API returned no secret" << endl;
        return 4;
    }
    if (!csv_path.empty() && rewrite_accounts_csv(csv_path, public_key, new_secret)) {
        cout << "Secret rotated. Updated " << csv_path << " (public key " << public_key << ")." << endl;
    } else {
        cout << "New secret (shown once, store it now): " << new_secret << endl;
        cout << "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret." << endl;
    }
    return 0;
}

#ifndef UN_NO_MAIN
static int parse_vcpu_arg(const string& flag, const string& val) {
    try {
        size_t pos = 0;
        int parsed = stoi(val, &pos);
        if (pos != val.size() || parsed < 1 || parsed > 8) {
            cerr << RED << "Error: " << flag << " requires an integer 1-8, got: " << val << RESET << endl;
            exit(1);
        }
        return parsed;
    } catch (...) {
        cerr << RED << "Error: " << flag << " requires an integer 1-8, got: " << val << RESET << endl;
        exit(1);
    }
}

static bool parse_account_index(const string& val, int& out) {
    if (val.empty()) return false;
    for (char c : val) {
        if (c < '0' || c > '9') return false;
    }
    try {
        size_t pos = 0;
        int parsed = stoi(val, &pos);
        if (pos != val.size() || parsed < 0) return false;
        out = parsed;
        return true;
    } catch (...) {
        return false;
    }
}

int main(int argc, char* argv[]) {
    // Global --os OS / --os=OS: strip it from argv and validate before any
    // credential lookup or request.
    vector<char*> kept_args;
    for (int i = 0; i < argc; i++) {
        string a = argv[i];
        bool given = false;
        string value;
        if (i > 0 && a == "--os") {
            given = true;
            if (i + 1 < argc) value = argv[++i];
        } else if (i > 0 && a.rfind("--os=", 0) == 0) {
            given = true;
            value = a.substr(5);
        }
        if (!given) {
            kept_args.push_back(argv[i]);
            continue;
        }
        string err;
        if (!normalize_os(value, TARGET_OS, err)) {
            cerr << RED << "Error: " << err << RESET << endl;
            return 1;
        }
    }
    kept_args.push_back(nullptr);
    argc = (int)kept_args.size() - 1;
    argv = kept_args.data();

    string public_key;
    string secret_key;
    int account_index = -1;  // -1 = not set
    string creds_csv_path;   // accounts.csv the credentials came from ("" = flags / env)

    // First pass: strip --account N / --account=N from argv (any position) and scan -p
    vector<char*> filtered_args;
    filtered_args.push_back(argv[0]);
    for (int i = 1; i < argc; i++) {
        string a = argv[i];
        if (a == "--account") {
            if (i + 1 >= argc) {
                cerr << RED << "Error: --account requires a non-negative integer" << RESET << endl;
                return 1;
            }
            string val = argv[++i];
            if (!parse_account_index(val, account_index)) {
                cerr << RED << "Error: --account requires a non-negative integer, got: " << val << RESET << endl;
                return 1;
            }
        } else if (a.rfind("--account=", 0) == 0) {
            string val = a.substr(10);
            if (!parse_account_index(val, account_index)) {
                cerr << RED << "Error: --account requires a non-negative integer, got: " << val << RESET << endl;
                return 1;
            }
        } else if (a == "-p" && i + 1 < argc) {
            filtered_args.push_back(argv[i]);
            public_key = argv[++i];
            filtered_args.push_back(argv[i]);
        } else {
            filtered_args.push_back(argv[i]);
        }
    }
    filtered_args.push_back(nullptr);
    argc = (int)filtered_args.size() - 1;
    argv = filtered_args.data();

    if (account_index >= 0) {
        // --account N: load from ~/.unsandbox/accounts.csv, bypassing env vars
        // Skip our home CSV when HOME is unset/empty (never fall back to ".")
        const char* home = getenv("HOME");
        bool has_home = home && home[0] != '\0';
        string csv_path = has_home ? string(home) + "/.unsandbox/accounts.csv" : string();
        pair<string, string> creds;
        if (has_home) creds = loadAccountsCSV(csv_path, account_index);
        if (creds.first.empty()) {
            // fall back to ./accounts.csv
            csv_path = "accounts.csv";
            creds = loadAccountsCSV(csv_path, account_index);
        }
        if (!creds.first.empty()) {
            if (public_key.empty()) public_key = creds.first;
            secret_key = creds.second;
            creds_csv_path = csv_path;
        }
    } else {
        // Priority: env vars, then ~/.unsandbox/accounts.csv row 0, then ./accounts.csv row 0
        if (public_key.empty()) {
            public_key = getenv("UNSANDBOX_PUBLIC_KEY") ? getenv("UNSANDBOX_PUBLIC_KEY") : "";
        }
        secret_key = getenv("UNSANDBOX_SECRET_KEY") ? getenv("UNSANDBOX_SECRET_KEY") : "";

        // Fall back to UNSANDBOX_API_KEY for backwards compatibility
        if (public_key.empty()) {
            public_key = getenv("UNSANDBOX_API_KEY") ? getenv("UNSANDBOX_API_KEY") : "";
        }

        // Try UNSANDBOX_ACCOUNT env var to pick a row
        int env_account = -1;
        const char* env_acct = getenv("UNSANDBOX_ACCOUNT");
        if (env_acct) {
            int parsed = -1;
            if (parse_account_index(env_acct, parsed)) {
                env_account = parsed;
            }
        }

        if (public_key.empty()) {
            // Skip our home CSV when HOME is unset/empty (never fall back to ".")
            const char* home = getenv("HOME");
            bool has_home = home && home[0] != '\0';
            string csv_path = has_home ? string(home) + "/.unsandbox/accounts.csv" : string();
            pair<string, string> creds;
            if (has_home) creds = loadAccountsCSV(csv_path, env_account >= 0 ? env_account : 0);
            if (creds.first.empty()) {
                csv_path = "accounts.csv";
                creds = loadAccountsCSV(csv_path, env_account >= 0 ? env_account : 0);
            }
            if (!creds.first.empty()) {
                public_key = creds.first;
                secret_key = creds.second;
                creds_csv_path = csv_path;
            }
        }
    }

    if (argc < 2) {
        cerr << "Usage: " << argv[0] << " [options] <source_file>" << endl;
        cerr << "       " << argv[0] << " languages [--json]" << endl;
        cerr << "       " << argv[0] << " session [--list|--kill ID|--freeze ID|--unfreeze ID|--boost ID [--vcpu N]|--unboost ID|--snapshot ID]" << endl;
        cerr << "       " << argv[0] << " service [options]" << endl;
        cerr << "       " << argv[0] << " snapshot [options]" << endl;
        cerr << "       " << argv[0] << " image [options]" << endl;
        cerr << "       " << argv[0] << " key [options]" << endl;
        cerr << "       " << argv[0] << " key --buy-credit (buy credit)" << endl;
        cerr << "  --os OS   Target OS: linux (default) or freebsd (execute, session, service)" << endl;
        return 1;
    }

    string cmd_type = argv[1];

    // paas has its own flags (-n, -l, -f mean lines/level/follow there)
    if (cmd_type == "paas") return cmd_paas(argc, argv, public_key, secret_key);

    if (cmd_type == "snapshot") {
        bool list = false;
        string info_id, delete_id, lock_id, unlock_id, restore_id;
        string clone_id, clone_type, name, ports, shell;

        for (int i = 2; i < argc; i++) {
            string arg = argv[i];
            if (arg == "--help" || arg == "-h") {
                cout << "Usage: " << argv[0] << " snapshot [options]" << endl << endl;
                cout << "Snapshot options:" << endl;
                cout << "  -l, --list               List all snapshots" << endl;
                cout << "  --info ID                Get snapshot details" << endl;
                cout << "  --delete ID              Delete a snapshot" << endl;
                cout << "  --lock ID                Lock snapshot to prevent deletion" << endl;
                cout << "  --unlock ID              Unlock snapshot" << endl;
                cout << "  --restore ID             Restore from snapshot" << endl;
                cout << "  --clone ID               Clone snapshot (requires --type session|service)" << endl;
                cout << "  --type TYPE              Clone target type: session or service" << endl;
                cout << "  --name NAME              Name for cloned session or service" << endl;
                cout << "  --ports PORTS            Comma-separated ports for cloned service" << endl;
                cout << "  --shell SHELL            Shell for cloned session" << endl;
                return 0;
            }
            else if (arg == "--list" || arg == "-l") list = true;
            else if (arg == "--info") {
                if (i+1 >= argc) { cerr << RED << "Error: --info requires a snapshot ID" << RESET << endl; return 1; }
                info_id = argv[++i];
            }
            else if (arg == "--delete") {
                if (i+1 >= argc) { cerr << RED << "Error: --delete requires a snapshot ID" << RESET << endl; return 1; }
                delete_id = argv[++i];
            }
            else if (arg == "--lock") {
                if (i+1 >= argc) { cerr << RED << "Error: --lock requires a snapshot ID" << RESET << endl; return 1; }
                lock_id = argv[++i];
            }
            else if (arg == "--unlock") {
                if (i+1 >= argc) { cerr << RED << "Error: --unlock requires a snapshot ID" << RESET << endl; return 1; }
                unlock_id = argv[++i];
            }
            else if (arg == "--restore") {
                if (i+1 >= argc) { cerr << RED << "Error: --restore requires a snapshot ID" << RESET << endl; return 1; }
                restore_id = argv[++i];
            }
            else if (arg == "--clone") {
                if (i+1 >= argc) { cerr << RED << "Error: --clone requires a snapshot ID" << RESET << endl; return 1; }
                clone_id = argv[++i];
            }
            else if (arg == "--type" || arg == "--clone-type") {
                if (i+1 >= argc) { cerr << RED << "Error: " << arg << " requires a type (session or service)" << RESET << endl; return 1; }
                clone_type = argv[++i];
            }
            else if (arg == "--name") {
                if (i+1 >= argc) { cerr << RED << "Error: --name requires a name" << RESET << endl; return 1; }
                name = argv[++i];
            }
            else if (arg == "--ports") {
                if (i+1 >= argc) { cerr << RED << "Error: --ports requires a port list" << RESET << endl; return 1; }
                ports = argv[++i];
            }
            else if (arg == "--shell") {
                if (i+1 >= argc) { cerr << RED << "Error: --shell requires a shell name" << RESET << endl; return 1; }
                shell = argv[++i];
            }
            else if (arg == "-k" && i+1 < argc) { string kv = argv[++i]; if (secret_key.empty()) public_key = kv; }
            else if (arg == "--account" && i+1 < argc) i++;  // already handled in first pass
        }

        if (list) {
            string result = snapshot_list(public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }
        if (!info_id.empty()) {
            require_path_id(info_id);
            string result = snapshot_get(info_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }
        if (!delete_id.empty()) {
            require_path_id(delete_id);
            string result = snapshot_delete(delete_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }
        if (!lock_id.empty()) {
            require_path_id(lock_id);
            string result = snapshot_lock(lock_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }
        if (!unlock_id.empty()) {
            require_path_id(unlock_id);
            string result = snapshot_unlock(unlock_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }
        if (!restore_id.empty()) {
            require_path_id(restore_id);
            string result = snapshot_restore(restore_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }
        if (!clone_id.empty()) {
            require_path_id(clone_id);
            if (clone_type.empty()) {
                cerr << RED << "Error: --clone requires --type (session or service)" << RESET << endl;
                return 1;
            }
            string result = snapshot_clone(clone_id, clone_type, name, ports, shell, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }

        cerr << RED << "Error: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --restore ID, or --clone ID --type TYPE" << RESET << endl;
        return 1;
    }

    if (cmd_type == "image") {
        bool list = false;
        string filter, info, del, lock, unlock, publish, source_type, visibility_id, visibility;
        string spawn, clone, name, ports, description;
        string grant_id, grant_key, revoke_id, revoke_key, trusted, transfer_id, transfer_key;

        for (int i = 2; i < argc; i++) {
            string arg = argv[i];
            if (arg == "--help" || arg == "-h") { print_image_help(argv[0]); return 0; }
            else if (arg == "--list" || arg == "-l") list = true;
            else if (arg == "--owned") filter = "owned";
            else if (arg == "--shared") filter = "shared";
            else if (arg == "--public") filter = "public";
            else if (arg == "--description" && i+1 < argc) description = argv[++i];
            else if (arg == "--grant" && i+2 < argc) {
                grant_id = argv[++i];
                grant_key = argv[++i];
            }
            else if (arg == "--revoke" && i+2 < argc) {
                revoke_id = argv[++i];
                revoke_key = argv[++i];
            }
            else if (arg == "--trusted" && i+1 < argc) trusted = argv[++i];
            else if (arg == "--transfer" && i+2 < argc) {
                transfer_id = argv[++i];
                transfer_key = argv[++i];
            }
            else if (arg == "--info" && i+1 < argc) info = argv[++i];
            else if (arg == "--delete" && i+1 < argc) del = argv[++i];
            else if (arg == "--lock" && i+1 < argc) lock = argv[++i];
            else if (arg == "--unlock" && i+1 < argc) unlock = argv[++i];
            else if (arg == "--publish" && i+1 < argc) publish = argv[++i];
            else if (arg == "--source-type" && i+1 < argc) source_type = argv[++i];
            else if (arg == "--visibility" && i+2 < argc) {
                visibility_id = argv[++i];
                visibility = argv[++i];
            }
            else if (arg == "--spawn" && i+1 < argc) spawn = argv[++i];
            else if (arg == "--clone" && i+1 < argc) clone = argv[++i];
            else if (arg == "--name" && i+1 < argc) name = argv[++i];
            else if (arg == "--ports" && i+1 < argc) ports = argv[++i];
            else if (arg == "-k" && i+1 < argc) { string kv = argv[++i]; if (secret_key.empty()) public_key = kv; }
            else if (arg == "--account" && i+1 < argc) i++;  // already handled in first pass
        }

        cmd_image(list, filter, info, del, lock, unlock, publish, source_type, visibility_id, visibility, spawn, clone, name, ports,
                  description, grant_id, grant_key, revoke_id, revoke_key, trusted, transfer_id, transfer_key,
                  public_key, secret_key);
        return 0;
    }

    if (cmd_type == "session") {
        bool list = false;
        string kill, shell, network;
        string freeze_id, unfreeze_id;
        string boost_id, unboost_id;
        int vcpu = 0;
        bool vcpu_set = false;
        bool tmux = false, screen = false;
        vector<string> files;
        vector<string> files_path;
        string snapshot_id, snapshot_name;
        bool snapshot_hot = false;

        for (int i = 2; i < argc; i++) {
            string arg = argv[i];
            if (arg == "--list") list = true;
            else if (arg == "--snapshot" && i+1 < argc) snapshot_id = argv[++i];
            else if (arg == "--snapshot-name" && i+1 < argc) snapshot_name = argv[++i];
            else if (arg == "--hot") snapshot_hot = true;
            else if (arg == "--kill" && i+1 < argc) kill = argv[++i];
            else if (arg == "--freeze") {
                if (i+1 >= argc || string(argv[i+1]).empty() || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --freeze requires a session ID" << RESET << endl;
                    return 1;
                }
                freeze_id = argv[++i];
            }
            else if (arg == "--unfreeze") {
                if (i+1 >= argc || string(argv[i+1]).empty() || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --unfreeze requires a session ID" << RESET << endl;
                    return 1;
                }
                unfreeze_id = argv[++i];
            }
            else if (arg == "--boost") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --boost requires a session ID" << RESET << endl;
                    return 1;
                }
                boost_id = argv[++i];
            }
            else if (arg == "--unboost") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --unboost requires a session ID" << RESET << endl;
                    return 1;
                }
                unboost_id = argv[++i];
            }
            else if (arg == "--shell" && i+1 < argc) shell = argv[++i];
            else if (arg == "-f" || arg == "--file") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: " << arg << " requires a file path" << RESET << endl;
                    return 1;
                }
                files.push_back(argv[++i]);
            }
            else if (arg == "-F" || arg == "--file-path") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: " << arg << " requires a file path" << RESET << endl;
                    return 1;
                }
                files_path.push_back(argv[++i]);
            }
            else if ((arg == "-n" || arg == "--network") && i+1 < argc) network = argv[++i];
            else if (arg == "-v" || arg == "--vcpu") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: " << arg << " requires an integer 1-8" << RESET << endl;
                    return 1;
                }
                vcpu = parse_vcpu_arg(arg, argv[++i]);
                vcpu_set = true;
            }
            else if (arg == "--tmux") tmux = true;
            else if (arg == "--screen") screen = true;
            else if (arg == "-k" && i+1 < argc) { string kv = argv[++i]; if (secret_key.empty()) public_key = kv; }
            else if (arg == "--account" && i+1 < argc) i++;  // already handled in first pass
        }

        if (!snapshot_id.empty()) {
            // --hot takes a live snapshot without freezing the session
            string result = snapshot_session(snapshot_id, snapshot_name, snapshot_hot, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }

        if (!freeze_id.empty()) {
            require_path_id(freeze_id);
            string result = session_freeze(freeze_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }

        if (!unfreeze_id.empty()) {
            require_path_id(unfreeze_id);
            string result = session_unfreeze(unfreeze_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }

        if (!boost_id.empty()) {
            require_path_id(boost_id);
            int boost_vcpu = vcpu_set ? vcpu : 2;
            string result = session_boost(boost_id, boost_vcpu, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }

        if (!unboost_id.empty()) {
            require_path_id(unboost_id);
            string result = session_unboost(unboost_id, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }

        cmd_session(list, kill, shell, network, vcpu, tmux, screen, files, public_key, secret_key, files_path);
        return 0;
    }

    if (cmd_type == "service") {
        string name, ports, type, bootstrap, bootstrap_file;
        bool list = false;
        string info, logs, tail, sleep, wake, destroy, resize, execute, command, dump_bootstrap, dump_file, network, redeploy;
        int vcpu = 0;
        vector<string> files;
        vector<string> files_path;
        vector<string> envs;
        string env_file, env_action, env_target;
        string set_unfreeze_on_demand_id;
        int set_unfreeze_on_demand_enabled = -1;  // -1 = not specified, 0 = false, 1 = true
        string show_freeze_page_id;
        int show_freeze_page_enabled = -1;  // -1 = not specified, 0 = false, 1 = true
        int unfreeze_on_demand = -1;  // For service creation
        string domains, snapshot_id, snapshot_name;
        string lock_id, unlock_id;
        string add_domain_id, remove_domain_id, set_domains_id;
        string fork_id;
        string cron_id, cron_set_id, cron_schedule, cron_command, cron_sync_id, cron_clear_id;
        bool do_cron_set = false;
        int max_unattended = -1;
        bool max_unattended_set = false;
        bool domains_specified = false;
        bool ports_specified = false;
        bool network_specified = false;
        bool no_start = false;
        bool service_json = false;
        bool snapshot_hot = false;

        for (int i = 2; i < argc; i++) {
            string arg = argv[i];
            if (arg == "--help" || arg == "-h") {
                cout << "Usage: " << argv[0] << " service [options]" << endl << endl;
                cout << "Service options:" << endl;
                cout << "  --name NAME                    Create new service" << endl;
                cout << "  --ports PORTS                  Comma-separated ports" << endl;
                cout << "  --domains DOMAINS              Comma-separated custom domains" << endl;
                cout << "  -l, --list                     List all services" << endl;
                cout << "  --info ID                      Get service details" << endl;
                cout << "  --logs ID                      Get all bootstrap logs" << endl;
                cout << "  --tail ID                      Get recent bootstrap logs" << endl;
                cout << "  --freeze ID                    Freeze a service" << endl;
                cout << "  --unfreeze ID                  Unfreeze a service" << endl;
                cout << "  --lock ID                      Lock service to prevent deletion" << endl;
                cout << "  --unlock ID                    Unlock service" << endl;
                cout << "  --add-domain ID                Add custom domains (requires --domains)" << endl;
                cout << "  --remove-domain ID             Remove custom domains (requires --domains)" << endl;
                cout << "  --set-domains ID               Replace all custom domains (requires --domains)" << endl;
                cout << "  --destroy ID                   Destroy a service" << endl;
                cout << "  --resize ID                    Resize service (requires -v/--vcpu)" << endl;
                cout << "  --set-unfreeze-on-demand ID true|false  Set auto-unfreeze on HTTP request" << endl;
                cout << "  --auto-unfreeze ID             Enable auto-unfreeze on HTTP request" << endl;
                cout << "  --no-auto-unfreeze ID          Disable auto-unfreeze" << endl;
                cout << "  --show-freeze-page ID          Show freeze page when frozen (default)" << endl;
                cout << "  --no-show-freeze-page ID       Return JSON error when frozen" << endl;
                cout << "  --execute ID --command CMD     Execute command in service" << endl;
                cout << "  --redeploy ID                  Re-run bootstrap script" << endl;
                cout << "  --snapshot ID                  Create snapshot of service" << endl;
                cout << "  --fork ID                      Fork a running service into a new service" << endl;
                cout << "  --no-start                     Create the fork without starting it (with --fork)" << endl;
                cout << "  --cron ID                      Show cron entries and run state for a service" << endl;
                cout << "  --cron-set ID \"SCHED\" \"CMD\"    Set a service's cron entry" << endl;
                cout << "  --cron-sync ID                 Sync cron entries from /etc/crontabs/root" << endl;
                cout << "  --cron-clear ID                Remove all cron entries from a service" << endl;
                cout << "  --max-unattended N             Max unattended cron runs (1-100, with --cron-set/--cron-sync)" << endl;
                cout << "  --json                         Output raw JSON (with --fork or --cron*)" << endl;
                return 0;
            }
            else if (arg == "--name" && i+1 < argc) name = argv[++i];
            else if (arg == "--domains") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --domains requires a value" << RESET << endl;
                    return 1;
                }
                domains = argv[++i];
                domains_specified = true;
            }
            else if (arg == "--snapshot" && i+1 < argc) snapshot_id = argv[++i];
            else if (arg == "--snapshot-name" && i+1 < argc) snapshot_name = argv[++i];
            else if (arg == "--hot") snapshot_hot = true;
            else if (arg == "--ports") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --ports requires a value" << RESET << endl;
                    return 1;
                }
                ports = argv[++i];
                ports_specified = true;
            }
            else if (arg.rfind("--ports=", 0) == 0) {
                ports = arg.substr(8);
                ports_specified = true;
            }
            else if (arg == "--fork") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --fork requires a service ID" << RESET << endl;
                    return 1;
                }
                fork_id = argv[++i];
            }
            else if (arg.rfind("--fork=", 0) == 0) {
                string val = arg.substr(7);
                if (val.empty()) {
                    cerr << RED << "Error: --fork requires a service ID" << RESET << endl;
                    return 1;
                }
                fork_id = val;
            }
            else if (arg == "--no-start") no_start = true;
            else if (arg == "--cron") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --cron requires a service ID" << RESET << endl;
                    return 1;
                }
                cron_id = argv[++i];
            }
            else if (arg.rfind("--cron=", 0) == 0) {
                string val = arg.substr(7);
                if (val.empty()) {
                    cerr << RED << "Error: --cron requires a service ID" << RESET << endl;
                    return 1;
                }
                cron_id = val;
            }
            else if (arg == "--cron-set") {
                if (i+3 >= argc) {
                    cerr << RED << "Error: usage: " << argv[0] << " service --cron-set ID \"SCHEDULE\" \"COMMAND\" [--max-unattended N]" << RESET << endl;
                    return 1;
                }
                do_cron_set = true;
                cron_set_id = argv[++i];
                cron_schedule = argv[++i];
                cron_command = argv[++i];
            }
            else if (arg == "--cron-sync") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --cron-sync requires a service ID" << RESET << endl;
                    return 1;
                }
                cron_sync_id = argv[++i];
            }
            else if (arg.rfind("--cron-sync=", 0) == 0) {
                string val = arg.substr(12);
                if (val.empty()) {
                    cerr << RED << "Error: --cron-sync requires a service ID" << RESET << endl;
                    return 1;
                }
                cron_sync_id = val;
            }
            else if (arg == "--cron-clear") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --cron-clear requires a service ID" << RESET << endl;
                    return 1;
                }
                cron_clear_id = argv[++i];
            }
            else if (arg.rfind("--cron-clear=", 0) == 0) {
                string val = arg.substr(13);
                if (val.empty()) {
                    cerr << RED << "Error: --cron-clear requires a service ID" << RESET << endl;
                    return 1;
                }
                cron_clear_id = val;
            }
            else if (arg == "--max-unattended" || arg.rfind("--max-unattended=", 0) == 0) {
                string val;
                if (arg == "--max-unattended") {
                    if (i+1 >= argc) {
                        cerr << RED << "Error: --max-unattended must be an integer between 1 and 100 (got '')" << RESET << endl;
                        return 1;
                    }
                    val = argv[++i];
                } else {
                    val = arg.substr(17);
                }
                int parsed = -1;
                if (!parse_account_index(val, parsed) || parsed < 1 || parsed > 100) {
                    cerr << RED << "Error: --max-unattended must be an integer between 1 and 100 (got '" << val << "')" << RESET << endl;
                    return 1;
                }
                max_unattended = parsed;
                max_unattended_set = true;
            }
            else if (arg == "--json") service_json = true;
            else if (arg == "--type" && i+1 < argc) type = argv[++i];
            else if (arg == "--bootstrap" && i+1 < argc) bootstrap = argv[++i];
            else if (arg == "--bootstrap-file" && i+1 < argc) bootstrap_file = argv[++i];
            else if (arg == "-f" || arg == "--file") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: " << arg << " requires a file path" << RESET << endl;
                    return 1;
                }
                files.push_back(argv[++i]);
            }
            else if (arg == "-F" || arg == "--file-path") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: " << arg << " requires a file path" << RESET << endl;
                    return 1;
                }
                files_path.push_back(argv[++i]);
            }
            else if ((arg == "-e" || arg == "--env") && i+1 < argc) envs.push_back(argv[++i]);
            else if (arg == "--env-file" && i+1 < argc) env_file = argv[++i];
            else if (arg == "env" && env_action.empty()) {
                // service env <action> <target>
                if (i+1 < argc && string(argv[i+1])[0] != '-') {
                    env_action = argv[++i];
                    if (i+1 < argc && string(argv[i+1])[0] != '-') {
                        env_target = argv[++i];
                    }
                }
            }
            else if (arg == "--list") list = true;
            else if (arg == "--info" && i+1 < argc) info = argv[++i];
            else if (arg == "--logs" && i+1 < argc) logs = argv[++i];
            else if (arg == "--tail" && i+1 < argc) tail = argv[++i];
            else if (arg == "--freeze" && i+1 < argc) sleep = argv[++i];
            else if (arg == "--unfreeze" && i+1 < argc) wake = argv[++i];
            else if (arg == "--lock") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --lock requires a service ID" << RESET << endl;
                    return 1;
                }
                lock_id = argv[++i];
            }
            else if (arg == "--unlock") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --unlock requires a service ID" << RESET << endl;
                    return 1;
                }
                unlock_id = argv[++i];
            }
            else if (arg == "--add-domain") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --add-domain requires a service ID" << RESET << endl;
                    return 1;
                }
                add_domain_id = argv[++i];
            }
            else if (arg == "--remove-domain") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --remove-domain requires a service ID" << RESET << endl;
                    return 1;
                }
                remove_domain_id = argv[++i];
            }
            else if (arg == "--set-domains") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --set-domains requires a service ID" << RESET << endl;
                    return 1;
                }
                set_domains_id = argv[++i];
            }
            else if (arg == "--destroy" && i+1 < argc) destroy = argv[++i];
            else if (arg == "--resize" && i+1 < argc) resize = argv[++i];
            else if (arg == "--execute" && i+1 < argc) execute = argv[++i];
            else if (arg == "--command" && i+1 < argc) command = argv[++i];
            else if (arg == "--redeploy" && i+1 < argc) redeploy = argv[++i];
            else if (arg == "--dump-bootstrap" && i+1 < argc) dump_bootstrap = argv[++i];
            else if (arg == "--dump-file" && i+1 < argc) dump_file = argv[++i];
            else if (arg == "-n" || arg == "--network") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: " << arg << " requires a network mode (zerotrust or semitrusted)" << RESET << endl;
                    return 1;
                }
                network = argv[++i];
                network_specified = true;
            }
            else if (arg.rfind("--network=", 0) == 0) {
                network = arg.substr(10);
                network_specified = true;
            }
            else if (arg == "-v" || arg == "--vcpu") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: " << arg << " requires an integer 1-8" << RESET << endl;
                    return 1;
                }
                vcpu = parse_vcpu_arg(arg, argv[++i]);
            }
            else if (arg.rfind("--vcpu=", 0) == 0) {
                vcpu = parse_vcpu_arg("--vcpu", arg.substr(7));
            }
            else if (arg == "--set-unfreeze-on-demand") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --set-unfreeze-on-demand requires ID true|false or --enabled true|false" << RESET << endl;
                    return 1;
                }
                set_unfreeze_on_demand_id = argv[++i];
                if (i+1 < argc && argv[i+1][0] != '-') {
                    set_unfreeze_on_demand_enabled = parse_bool_flag("--set-unfreeze-on-demand", argv[++i]);
                }
            }
            else if (arg == "--enabled") {
                if (i+1 >= argc) {
                    cerr << RED << "Error: --enabled requires true or false" << RESET << endl;
                    return 1;
                }
                set_unfreeze_on_demand_enabled = parse_bool_flag("--enabled", argv[++i]);
            }
            else if (arg == "--unfreeze-on-demand") {
                if (i+1 < argc && argv[i+1][0] != '-') {
                    unfreeze_on_demand = parse_bool_flag("--unfreeze-on-demand", argv[++i]);
                } else {
                    unfreeze_on_demand = 1;
                }
            }
            else if (arg == "--auto-unfreeze") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --auto-unfreeze requires a service ID" << RESET << endl;
                    return 1;
                }
                set_unfreeze_on_demand_id = argv[++i];
                set_unfreeze_on_demand_enabled = 1;
            }
            else if (arg == "--no-auto-unfreeze") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --no-auto-unfreeze requires a service ID" << RESET << endl;
                    return 1;
                }
                set_unfreeze_on_demand_id = argv[++i];
                set_unfreeze_on_demand_enabled = 0;
            }
            else if (arg == "--show-freeze-page") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --show-freeze-page requires a service ID" << RESET << endl;
                    return 1;
                }
                show_freeze_page_id = argv[++i];
                show_freeze_page_enabled = 1;
            }
            else if (arg == "--no-show-freeze-page") {
                if (i+1 >= argc || argv[i+1][0] == '\0' || argv[i+1][0] == '-') {
                    cerr << RED << "Error: --no-show-freeze-page requires a service ID" << RESET << endl;
                    return 1;
                }
                show_freeze_page_id = argv[++i];
                show_freeze_page_enabled = 0;
            }
            else if (arg == "-k" && i+1 < argc) { string kv = argv[++i]; if (secret_key.empty()) public_key = kv; }
            else if (arg == "--account" && i+1 < argc) i++;  // already handled in first pass
        }

        int fork_cron_actions = (!fork_id.empty() ? 1 : 0) + (!cron_id.empty() ? 1 : 0)
                              + (do_cron_set ? 1 : 0) + (!cron_sync_id.empty() ? 1 : 0)
                              + (!cron_clear_id.empty() ? 1 : 0);
        if (fork_cron_actions > 1) {
            cerr << RED << "Error: use only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear" << RESET << endl;
            return 1;
        }
        if (max_unattended_set && !do_cron_set && cron_sync_id.empty()) {
            cerr << RED << "Error: --max-unattended applies to --cron-set or --cron-sync" << RESET << endl;
            return 1;
        }
        if (no_start && fork_id.empty()) {
            cerr << RED << "Error: --no-start applies to --fork" << RESET << endl;
            return 1;
        }
        if (!fork_id.empty()) {
            return cmd_service_fork(fork_id, name, ports, ports_specified, vcpu, network, network_specified,
                                    no_start ? 0 : -1, service_json, public_key, secret_key);
        }
        if (!cron_id.empty()) {
            return cmd_service_cron_get(cron_id, service_json, public_key, secret_key);
        }
        if (do_cron_set) {
            if (!safe_path_id(cron_set_id)) {
                cerr << RED << "Error: invalid service_id: " << cron_set_id << RESET << endl;
                return 1;
            }
            if (cron_schedule.empty() || cron_command.empty()) {
                cerr << RED << "Error: --cron-set needs a non-empty schedule and command" << RESET << endl;
                return 1;
            }
            string body = build_cron_set_body(cron_schedule, cron_command, max_unattended);
            return cmd_service_cron_put(cron_set_id, body, service_json, public_key, secret_key);
        }
        if (!cron_sync_id.empty()) {
            if (!safe_path_id(cron_sync_id)) {
                cerr << RED << "Error: invalid service_id: " << cron_sync_id << RESET << endl;
                return 1;
            }
            string body = build_cron_sync_body(max_unattended);
            return cmd_service_cron_put(cron_sync_id, body, service_json, public_key, secret_key);
        }
        if (!cron_clear_id.empty()) {
            return cmd_service_cron_clear(cron_clear_id, service_json, public_key, secret_key);
        }

        if (!snapshot_id.empty()) {
            // --hot takes a live snapshot without freezing the service
            string result = snapshot_service(snapshot_id, snapshot_name, snapshot_hot, public_key, secret_key);
            cout << result << endl;
            string err;
            return json_object_string(result, "error", err) ? 1 : 0;
        }

        cmd_service(name, ports, type, bootstrap, bootstrap_file, files, list, info, logs, tail, sleep, wake, destroy, resize, execute, command, dump_bootstrap, dump_file, redeploy, network, vcpu, envs, env_file, env_action, env_target, set_unfreeze_on_demand_id, set_unfreeze_on_demand_enabled, unfreeze_on_demand, public_key, secret_key, domains, lock_id, unlock_id, files_path, add_domain_id, remove_domain_id, set_domains_id, domains_specified, show_freeze_page_id, show_freeze_page_enabled);
        return 0;
    }

    if (cmd_type == "key") {
        bool buy_credit = false;
        bool rotate = false;
        string otp;

        for (int i = 2; i < argc; i++) {
            string arg = argv[i];
            if (arg == "--buy-credit") buy_credit = true;
            else if (arg == "--rotate") rotate = true;
            else if (arg == "--otp" && i+1 < argc) otp = argv[++i];
            else if (arg == "-k" && i+1 < argc) { string kv = argv[++i]; if (secret_key.empty()) { public_key = kv; creds_csv_path.clear(); } }
            else if (arg == "--account" && i+1 < argc) i++;  // already handled in first pass
        }

        if (rotate) return cmd_rotate_key(public_key, secret_key, otp, creds_csv_path);
        cmd_validate_key(buy_credit, public_key, secret_key);
        return 0;
    }

    if (cmd_type == "languages") {
        bool json_output = false;

        for (int i = 2; i < argc; i++) {
            string arg = argv[i];
            if (arg == "--json") json_output = true;
            else if (arg == "-k" && i+1 < argc) { string kv = argv[++i]; if (secret_key.empty()) public_key = kv; }
            else if (arg == "--account" && i+1 < argc) i++;  // already handled in first pass
        }

        cmd_languages(json_output, public_key, secret_key);
        return 0;
    }

    // Execute mode
    vector<string> envs, files, files_path;
    bool artifacts = false;
    string network, source_file, out_dir;
    int vcpu = 0;

    for (int i = 1; i < argc; i++) {
        string arg = argv[i];
        if ((arg == "-e" || arg == "--env") && i+1 < argc) envs.push_back(argv[++i]);
        else if (arg == "-f" || arg == "--file") {
            if (i+1 >= argc) {
                cerr << RED << "Error: " << arg << " requires a file path" << RESET << endl;
                return 1;
            }
            files.push_back(argv[++i]);
        }
        else if (arg == "-F" || arg == "--file-path") {
            if (i+1 >= argc) {
                cerr << RED << "Error: " << arg << " requires a file path" << RESET << endl;
                return 1;
            }
            files_path.push_back(argv[++i]);
        }
        else if (arg == "-a") artifacts = true;
        else if (arg == "--artifacts") artifacts = true;
        else if (arg == "-o" || arg == "--output" || arg.rfind("--output=", 0) == 0) {
            string dir;
            if (arg.rfind("--output=", 0) == 0) dir = arg.substr(9);
            else if (i+1 < argc) dir = argv[++i];
            if (dir.empty()) {
                cerr << RED << "Error: " << (arg.rfind("--output=", 0) == 0 ? string("--output") : arg)
                     << " requires a directory" << RESET << endl;
                return 2;
            }
            out_dir = dir;
            artifacts = true;  // -o/--output implies -a
        }
        else if ((arg == "-n" || arg == "--network") && i+1 < argc) network = argv[++i];
        else if (arg == "-v" || arg == "--vcpu") {
            if (i+1 >= argc) {
                cerr << RED << "Error: " << arg << " requires an integer 1-8" << RESET << endl;
                return 1;
            }
            vcpu = parse_vcpu_arg(arg, argv[++i]);
        }
        else if (arg == "-k" && i+1 < argc) { string kv = argv[++i]; if (secret_key.empty()) public_key = kv; }
        else if (arg == "--account" && i+1 < argc) i++;  // already handled in first pass
        else if (arg[0] == '-') {
            cerr << RED << "Unknown option: " << arg << RESET << endl;
            return 1;
        }
        else source_file = arg;
    }

    if (source_file.empty()) {
        cerr << RED << "Error: No source file specified" << RESET << endl;
        return 1;
    }

    cmd_execute(source_file, envs, files, artifacts, out_dir, network, vcpu, public_key, secret_key, files_path);
    return 0;
}
#endif  // UN_NO_MAIN
